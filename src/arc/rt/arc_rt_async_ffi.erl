-module(arc_rt_async_ffi).
-export([apply_state_machine/5, new_pending/2, resolved/2, kept_cell/2, promise_data/2,
         set_promise/5, quick_await/3, quick_then/3, quick_catch/3, quick_finally/3, quick_adopt/3,
         fulfill_promise/3, quick_resolve/3, resolve/3, then_method/1, makes_promises/1,
         resolves_promises/1, relays/5, relay/4, give_loop/5, loop_step/1, job_for/2]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").
-compile({inline, [made/2, put_promise/3, resumes/2, async_context/1]}).

-define(PROMISE_PROTO(St), element(2, element(?REALM_PROMISE, element(?AGENT_REALM, St)))).
%% what is remembered of the running realm's promises, if it is about them
-define(FACTS(St), element(?CALLEES_PROMISES, ?STORED(?STORE_CALLEES, St))).
-define(HAS_FACTS(St), element(1, ?FACTS(St)) =:= ?PROMISE_PROTO(St)).

%% {the prototype of promises,
%%  its then method, if that and the class and its species are what the engine made,
%%  whether the prototype's constructor is the class still,
%%  whether the class has the engine's resolve}
facts(St) when ?HAS_FACTS(St) -> ?FACTS(St);
facts(St) ->
    Pair = {?BUILTINPAIR_TAG, Proto, Class, _} = element(?REALM_PROMISE, element(?AGENT_REALM, St)),
    {Proto,
     case arc_rt_species_ffi:species_intact(St, Pair) of
         true -> arc_rt_iteration_ffi:engine_method(St, Proto, ?THEN_KEY, ?TOKEN_PROMISE_THEN);
         false -> ?NONE
     end,
     arc_rt_species_ffi:makes(St, Pair),
     arc_rt_iteration_ffi:engine_method(St, Class, ?RESOLVE_KEY, ?TOKEN_PROMISE_RESOLVE) =/= ?NONE}.

%% the agent that remembers them
learnt(St, _) when ?HAS_FACTS(St) -> St;
learnt(St, Facts) ->
    {_, Proto, Class, _} = element(?REALM_PROMISE, element(?AGENT_REALM, St)),
    St1 = arc_rt_store_ffi:watched(Proto, St),
    Callees = arc_rt_callees_ffi:promising(Facts, Class, ?STORED(?STORE_CALLEES, St1)),
    ?SET_STORED(?STORE_CALLEES, St1, Callees).

%% {some, the engine's then}, if calling it on a promise of the running realm's class runs
%% none of the program's code before a job does
then_method(St) -> element(2, facts(St)).

%% whether that class is what such a promise has for a constructor, which awaiting one
%% reads
makes_promises(St) -> element(3, facts(St)).

resolves_promises(St) -> element(4, facts(St)).

%% the agent if there is that then_method, and no otherwise
usual(St) when ?HAS_FACTS(St), element(2, ?FACTS(St)) =/= ?NONE -> St;
usual(St) ->
    case facts(St) of
        {_, ?NONE, _, _} -> no;
        Facts -> learnt(St, Facts)
    end.

%% the agent if makes_promises
making(St) when ?HAS_FACTS(St), element(3, ?FACTS(St)) -> St;
making(St) ->
    case facts(St) of
        {_, _, true, _} = Facts -> learnt(St, Facts);
        _ -> no
    end.

apply_state_machine(St, Machine, ResumePoint, Sent, Locals) ->
    try Machine(St, ResumePoint, Sent, Locals) of
        {StepWire, St2} -> {step(Machine, StepWire), St2}
    catch
        error:?JS_THROW(St2, E) -> {{?STEP_THROW, E}, St2}
    end.

new_pending(St, Proto) -> made(St, {?SPROMISE_TAG, ?STAGE_PENDING, Proto, []}).

%% a new promise that was resolved with V
resolved(St, V) ->
    Proto = ?REALM_SHARES(?REALMSHARED_PROMISE_PROTO, element(?AGENT_REALM, St)),
    case not ?IS_HANDLE(V) orelse lacks_then(St, V) of
        true -> made(St, {?SPROMISE_TAG, ?STAGE_FULFILLED, Proto, V});
        false ->
            {Id, St1} = new_pending(St, Proto),
            {Id, resolve(St1, Id, V)}
    end.

made(St, Cell) ->
    Id = element(?AGENT_NEXT_ID, St),
    {Id, ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, Cell)}.

%% what a call of the function that resolves Promise does, where nothing has to ask V
%% for a then method
quick_resolve(St, Promise, V) when not ?IS_HANDLE(V) ->
    case arena_get(Promise, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, ?STAGE_PENDING, _, _} -> fulfill_promise(St, Promise, V);
        {?SPROMISE_TAG, _, _, _} -> St;
        _ -> miss
    end;
quick_resolve(_, _, _) -> miss.

kept_cell(St, Id) -> arena_get(Id, element(?AGENT_CELLS, St)).

promise_data(St, Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, Stage, _, Held} = Cell ->
            case Stage of
                ?STAGE_PENDING when Held =:= [] ->
                    {promise_record, Cell, {?PROMISEPENDING_TAG, [], 0}, false};
                ?STAGE_PENDING -> {promise_record, Cell, {?PROMISEPENDING_TAG, Held, 0}, true};
                ?STAGE_FULFILLED -> {promise_record, Cell, {?PROMISEFULFILLED_TAG, Held}, true};
                ?STAGE_REJECTED -> {promise_record, Cell, {?PROMISEREJECTED_TAG, Held}, false};
                ?STAGE_CAUGHT -> {promise_record, Cell, {?PROMISEREJECTED_TAG, Held}, true}
            end;
        {?SOBJECT_TAG, {?PROMISEOBJ_TAG, State, Handled}, _, _, _, _} = Cell ->
            {promise_record, Cell, State, Handled}
    end.

set_promise(St, Promise, Cell, State, Handled) ->
    case Cell of
        {?SPROMISE_TAG, _, Proto, _}
          when element(1, State) =/= ?PROMISEPENDING_TAG;
               %% has no place for one that is handled before it is settled or listened to
               element(3, State) =:= 0, not Handled orelse element(2, State) =/= [] ->
            put_promise(St, Promise, arc_rt_store_ffi:small_promise(State, Handled, Proto));
        _ ->
            Cell1 = setelement(?SOBJECT_KIND, arc_rt_store_ffi:opened(Cell),
                               {?PROMISEOBJ_TAG, State, Handled}),
            arc_rt_store_ffi:cell_set(St, Promise, Cell1)
    end.

%% nothing that remembers prototypes could be told by this write: what a promise has
%% is the same after it
put_promise(St, Id, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).

%% has the code at Context go on once what it awaits has settled, for a primitive and
%% for a promise whose constructor is the one it was made by
quick_await(St, Context, Awaited) when ?IS_HANDLE(Awaited) ->
    case arena_get(Awaited, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, Stage, {?SOME, Proto} = Of, Held}
          when Proto =:= ?PROMISE_PROTO(St) ->
            case making(St) of
                no -> ?NONE;
                St1 -> {?SOME, follows(St1, Context, Awaited, Stage, Of, Held)}
            end;
        _ -> ?NONE
    end;
quick_await(St, Context, {?LOOPASKS_TAG, Generator}) ->
    St1 = 'arc@rt@async':loop_asks(St, Context, Generator),
    case makes_promises(St1) andalso in_turn(St1, Context, Generator) of
        true -> {?SOME, St1};
        false -> {?SOME, 'arc@rt@async':loop_asked(St1, Context, Generator)}
    end;
quick_await(St, Context, {?LOOPVALUE_TAG, Done, V, Iterator}) ->
    case makes_promises(St) of
        true -> {?SOME, 'arc@rt@async':loop_value(St, Context, Done, V, Iterator)};
        false -> {?SOME, 'arc@rt@async_loop':value_any(St, Context, Done, V, Iterator)}
    end;
quick_await(St, Context, {?LOOPTHREW_TAG, Reason}) ->
    {?SOME, 'arc@rt@async':loop_threw(St, Context, Reason)};
quick_await(St, Context, V) -> {?SOME, goes_on(St, Context, V)}.

%% whether what the generator has for the `for await` in Context comes after all it did
%% when it was asked: either that waits for its turn still or it is the newest job
in_turn(St, Context, Generator) ->
    case arc_rt_job_queue_ffi:job_queue_newest(?STORED(?STORE_MICROTASKS, St)) of
        {_, Reaction, _} when element(2, Reaction) =:= Context -> true;
        _ ->
            {?SASYNCGEN_TAG, _, _, Front, Back} =
                arena_get(Generator, element(?AGENT_CELLS, St)),
            asks(Front, Context) orelse asks(Back, Context)
    end.

asks([{?LOOPREQUEST_TAG, Context, _} | _], Context) -> true;
asks(_, _) -> false.

job_for(Jobs, Context) ->
    Gives = fun({_, {?LOOPREACTION_TAG, To, _, _}, _}) -> To =:= Context;
               ({_, {?PASSREACTION_TAG, To}, _}) -> To =:= Context;
               ({_, {?PROMISEREACTION_TAG, _, _, To, _, _}, _}) -> To =:= Context;
               (_) -> false
            end,
    case lists:splitwith(fun(Job) -> not Gives(Job) end,
                         arc_rt_job_queue_ffi:job_queue_to_list(Jobs)) of
        {_, []} -> ?NONE;
        {Before, [Job | After]} ->
            {?SOME, {Job, arc_rt_job_queue_ffi:job_queue_of(Before ++ After)}}
    end.

%% gives the `for await` in Context a step, as resolving the promise of one with {value,
%% done} would. That looks for a then method on the result
give_loop(St, Context, V, Done, Mapping) ->
    {?BUILTINPAIR_TAG, Proto, _, _} = element(?REALM_OBJECT, element(?AGENT_REALM, St)),
    case arena_get(Proto, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, _, _, Props, _, _} when not is_map_key(?KEY_ID(?THEN_KEY), Props) ->
            enqueued(St, {?FULFILLEDJOB_TAG, {?LOOPREACTION_TAG, Context, Done, Mapping}, V});
        _ -> 'arc@rt@async':give_loop_any(St, Context, V, Done, Mapping)
    end.

loop_step({?LOOPSTEP_TAG, _, _} = Step) -> {?SOME, Step};
loop_step(_) -> ?NONE.

%% Who is told how the promise Id, which has that in its cell, is settled
follows(St, Who, _, ?STAGE_FULFILLED, _, V) -> goes_on(St, Who, V);
follows(St, Who, Id, ?STAGE_PENDING, Of, Reactions) ->
    put_promise(St, Id, {?SPROMISE_TAG, ?STAGE_PENDING, Of, [resumes(St, Who) | Reactions]});
follows(St, Who, _, ?STAGE_CAUGHT, _, Reason) ->
    enqueued(St, {?REJECTEDJOB_TAG, resumes(St, Who), Reason});
follows(St, Who, Id, ?STAGE_REJECTED, Of, Reason) ->
    St1 = put_promise(St, Id, {?SPROMISE_TAG, ?STAGE_CAUGHT, Of, Reason}),
    enqueued('arc@rt@async':untrack_rejection(St1, Id),
             {?REJECTEDJOB_TAG, resumes(St, Who), Reason}).

goes_on(St, Context, V) -> enqueued(St, {?FULFILLEDJOB_TAG, resumes(St, Context), V}).

enqueued(St, Job) ->
    Jobs = arc_rt_job_queue_ffi:job_queue_push(?STORED(?STORE_MICROTASKS, St), Job),
    ?SET_STORED(?STORE_MICROTASKS, St, Jobs).

resumes(St, Context) ->
    case async_context(St) of
        undefined -> {?PASSREACTION_TAG, Context};
        Snapshot -> {?PROMISEREACTION_TAG, ?IDENTITY_PASS_THROUGH, ?THROWER_PASS_THROUGH,
                     Context, Context, Snapshot}
    end.

%% §27.2.5.4 promise.prototype.then, while the class and its species are what the
%% engine made them
quick_then(St, This, Args) when ?IS_HANDLE(This) ->
    reacts(St, This, then_reaction(St, Args, element(?AGENT_NEXT_ID, St)));
quick_then(_, _, _) -> ?NONE.

%% §27.2.5.1 promise.prototype.catch, for the same
quick_catch(St, This, OnRejected) when ?IS_HANDLE(This) ->
    case usual(St) of
        no -> ?NONE;
        St1 -> quick_then(St1, This, [undefined, OnRejected])
    end;
quick_catch(_, _, _) -> ?NONE.

%% §27.2.5.3 promise.prototype.finally, for the same
quick_finally(St, This, OnFinally) when ?IS_HANDLE(This) ->
    case async_context(St) =:= undefined andalso handler(St, OnFinally, none) of
        {?HANDLER_TAG, Fun} ->
            reacts(St, This, {?FINALLYREACTION_TAG, Fun, element(?AGENT_NEXT_ID, St)});
        _ -> ?NONE
    end;
quick_finally(_, _, _) -> ?NONE.

%% a new promise, which Reaction settles once This has settled
reacts(St0, This, Reaction) ->
    case arena_get(This, element(?AGENT_CELLS, St0)) of
        {?SPROMISE_TAG, Stage, {?SOME, Proto} = Of, Held} when Proto =:= ?PROMISE_PROTO(St0) ->
            case usual(St0) of
                no -> ?NONE;
                St ->
                    Cells = element(?AGENT_CELLS, St),
                    Child = element(?AGENT_NEXT_ID, St),
                    New = {?SPROMISE_TAG, ?STAGE_PENDING, Of, []},
                    {?SOME, {Child, case Stage of
                        ?STAGE_PENDING ->
                            Cell = {?SPROMISE_TAG, Stage, Of, [Reaction | Held]},
                            ?ALLOC_CELL(St, arc_rt_arena_ffi:set(This, Cell, Cells), Child, New);
                        ?STAGE_FULFILLED ->
                            enqueued(?ALLOC_CELL(St, Cells, Child, New),
                                     {?FULFILLEDJOB_TAG, Reaction, Held});
                        ?STAGE_CAUGHT ->
                            enqueued(?ALLOC_CELL(St, Cells, Child, New),
                                     {?REJECTEDJOB_TAG, Reaction, Held});
                        ?STAGE_REJECTED ->
                            Cell = {?SPROMISE_TAG, ?STAGE_CAUGHT, Of, Held},
                            St1 = ?ALLOC_CELL(St, arc_rt_arena_ffi:set(This, Cell, Cells),
                                              Child, New),
                            enqueued('arc@rt@async':untrack_rejection(St1, This),
                                     {?REJECTEDJOB_TAG, Reaction, Held})
                    end}}
            end;
        _ -> ?NONE
    end.

%% §27.2.1.3.2 what the function that resolves the promise Id does, on its first call
resolve(St, Id, V) when not ?IS_HANDLE(V) -> fulfill_promise(St, Id, V);
resolve(St, Id, V) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(V, Cells) of
        {?SPROMISE_TAG, _, {?SOME, Proto}, _} when Proto =:= ?PROMISE_PROTO(St), V =/= Id ->
            case usual(St) of
                no -> 'arc@rt@async':resolve_any(St, Id, V);
                St1 ->
                    {?SOME, Then} = element(2, ?FACTS(St1)),
                    enqueued(St1, {?ADOPTJOB_TAG, V, Id, Then, async_context(St1)})
            end;
        Cell ->
            case arc_rt_obj_ffi:lacks(Cells, Cell, ?THEN_KEY) of
                true -> fulfill_promise(St, Id, V);
                false -> 'arc@rt@async':resolve_any(St, Id, V)
            end
    end.

%% §27.2.2.2 newpromiseresolvethenablejob, where By was resolved with the promise This
%% and the same holds
quick_adopt(St, This, By) ->
    case arena_get(This, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, Stage, {?SOME, Proto} = Of, Held}
          when Proto =:= ?PROMISE_PROTO(St) ->
            case usual(St) of
                no -> ?NONE;
                St1 -> {?SOME, follows(St1, By, This, Stage, Of, Held)}
            end;
        _ -> ?NONE
    end.

%% §27.2.5.3.1 and §27.2.5.3.2 from step 2 on, where the function given to finally made
%% Result: Child gets the outcome V. That takes two promises and a job for each, one right
%% after the other, where Result isn't waited for. One job does for both
relays(St, Result, Fulfills, V, Child) ->
    case async_context(St) =:= undefined andalso is_settled(St, Result) andalso usual(St) of
        false -> ?NONE;
        no -> ?NONE;
        St1 ->
            {?SOME, Then} = element(2, ?FACTS(St1)),
            {?SOME, enqueued(St1, {?RELAYJOB_TAG, Fulfills, V, Child, Then})}
    end.

is_settled(St, Result) when ?IS_HANDLE(Result) ->
    case arena_get(Result, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, ?STAGE_FULFILLED, {?SOME, Proto}, _} -> Proto =:= ?PROMISE_PROTO(St);
        _ -> false
    end;
is_settled(_, _) -> true.

%% runs such a job, unless the promise nobody sees could tell
relay(St, Fulfills, V, Child) ->
    Plain = not (Fulfills andalso ?IS_HANDLE(V)) orelse lacks_then(St, V),
    case Plain andalso then_method(St) of
        {?SOME, _} ->
            Tag = case Fulfills of
                true -> ?FULFILLEDJOB_TAG;
                false -> ?REJECTEDJOB_TAG
            end,
            {?SOME, enqueued(St, {Tag, {?PASSREACTION_TAG, Child}, V})};
        _ -> ?NONE
    end.

lacks_then(St, V) ->
    Cells = element(?AGENT_CELLS, St),
    arc_rt_obj_ffi:lacks(Cells, arena_get(V, Cells), ?THEN_KEY).

%% as arc@rt@async:reaction makes them
then_reaction(St, Args, Child) ->
    {OnFulfilled, OnRejected} = case Args of
        [Fn] -> {handler(St, Fn, ?IDENTITY_PASS_THROUGH), ?THROWER_PASS_THROUGH};
        [Fn, Fn1 | _] -> {handler(St, Fn, ?IDENTITY_PASS_THROUGH),
                          handler(St, Fn1, ?THROWER_PASS_THROUGH)};
        [] -> {?IDENTITY_PASS_THROUGH, ?THROWER_PASS_THROUGH}
    end,
    case async_context(St) of
        undefined when OnRejected =:= ?THROWER_PASS_THROUGH ->
            case OnFulfilled of
                {?HANDLER_TAG, Fun} -> {?THENREACTION_TAG, Fun, Child};
                _ -> {?PASSREACTION_TAG, Child}
            end;
        undefined when OnFulfilled =:= ?IDENTITY_PASS_THROUGH ->
            {?HANDLER_TAG, Fun} = OnRejected,
            {?CATCHREACTION_TAG, Fun, Child};
        Snapshot -> {?PROMISEREACTION_TAG, OnFulfilled, OnRejected, Child, Child, Snapshot}
    end.

handler(St, Fn, Otherwise) when ?IS_HANDLE(Fn) ->
    case element(1, arena_get(Fn, element(?AGENT_CELLS, St))) =:= ?SCLOSURE_TAG
         orelse 'arc@rt@val':is_callable(St, Fn) of
        true -> {?HANDLER_TAG, Fn};
        false -> Otherwise
    end;
handler(_, _, Otherwise) -> Otherwise.

%% §27.2.1.4
fulfill_promise(St, Id, V) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        {?SPROMISE_TAG, ?STAGE_PENDING, Proto, Reactions} ->
            St1 = put_promise(St, Id, {?SPROMISE_TAG, ?STAGE_FULFILLED, Proto, V}),
            case Reactions of
                [] -> St1;
                _ ->
                    Jobs = reacting(Reactions, V, ?STORED(?STORE_MICROTASKS, St1)),
                    ?SET_STORED(?STORE_MICROTASKS, St1, Jobs)
            end;
        _ -> 'arc@rt@async':fulfill_any(St, Id, V)
    end.

%% §27.2.1.8 triggerpromisereactions, oldest first
reacting([], _, Jobs) -> Jobs;
reacting([Reaction | Older], V, Jobs) ->
    arc_rt_job_queue_ffi:job_queue_push(reacting(Older, V, Jobs), {?FULFILLEDJOB_TAG, Reaction, V}).

async_context(St) -> element(?STOREMETA_ASYNC_CONTEXT, ?STORED(?STORE_META, St)).

step(_Machine, {return, V}) -> {?STEP_RETURN, V};
step(_Machine, {throw, V}) -> {?STEP_THROW, V};
step(Machine, {yield, V, Ns, Locals}) -> {?STEP_YIELD, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}};
step(Machine, {hand_on, V, Ns, Locals}) -> {?STEP_HAND_ON, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}};
step(Machine, {await, V, Ns, Locals}) -> {?STEP_AWAIT, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}}.
