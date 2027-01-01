-module(arc_rt_async_ffi).
-export([apply_state_machine/5, new_pending/2, new_fulfilled/3, kept_cell/2, promise_data/2,
         set_promise/5, quick_await/3, quick_then/3, quick_catch/3, quick_finally/3, quick_adopt/3,
         fulfill_promise/3, quick_resolve/3]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").
-compile({inline, [made/2, put_promise/3, resumes/2, async_context/1]}).

apply_state_machine(St, Machine, ResumePoint, Sent, Locals) ->
    try Machine(St, ResumePoint, Sent, Locals) of
        {StepWire, St2} -> {step(Machine, StepWire), St2}
    catch
        error:?JS_THROW(St2, E) -> {{?STEP_THROW, E}, St2}
    end.

new_pending(St, Proto) -> made(St, {?SPROMISE_TAG, ?STAGE_PENDING, Proto, []}).

new_fulfilled(St, Proto, V) -> made(St, {?SPROMISE_TAG, ?STAGE_FULFILLED, Proto, V}).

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
        {?SPROMISE_TAG, _, Proto, _} when element(1, State) =/= ?PROMISEPENDING_TAG;
                                          element(3, State) =:= 0 ->
            put_promise(St, Promise, arc_rt_store_ffi:small_promise(State, Handled, Proto));
        _ ->
            Cell1 = setelement(?SOBJECT_KIND, arc_rt_store_ffi:opened(Cell),
                               {?PROMISEOBJ_TAG, State, Handled}),
            arc_rt_store_ffi:cell_set(St, Promise, Cell1)
    end.

%% nothing that remembers prototypes could be told by this write: what a promise has
%% is the same after it
put_promise(St, Id, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).

%% has the code at Context go on once what it awaits has settled, for a primitive and
%% for a promise whose constructor is the one it was made by, unless that was rejected
quick_await(St, Context, Awaited) when ?IS_HANDLE(Awaited) ->
    Pair = {?BUILTINPAIR_TAG, Proto, _} = element(?REALM_PROMISE, element(?AGENT_REALM, St)),
    case arena_get(Awaited, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, Stage, {?SOME, Proto} = Of, Held}
          when Stage =:= ?STAGE_PENDING; Stage =:= ?STAGE_FULFILLED ->
            case arc_rt_species_ffi:makes(St, Pair) of
                true when Stage =:= ?STAGE_FULFILLED -> {?SOME, goes_on(St, Context, Held)};
                true ->
                    Cell = {?SPROMISE_TAG, Stage, Of, [resumes(St, Context) | Held]},
                    {?SOME, put_promise(St, Awaited, Cell)};
                false -> ?NONE
            end;
        _ -> ?NONE
    end;
quick_await(St, Context, V) -> {?SOME, goes_on(St, Context, V)}.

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

%% §27.2.5.1 promise.prototype.catch, while then is the engine's too
quick_catch(St, This, OnRejected) when ?IS_HANDLE(This) ->
    case then_intact(St) of
        true -> quick_then(St, This, [undefined, OnRejected]);
        false -> ?NONE
    end;
quick_catch(_, _, _) -> ?NONE.

%% §27.2.5.3 promise.prototype.finally, for the same
quick_finally(St, This, OnFinally) when ?IS_HANDLE(This) ->
    case then_intact(St) andalso async_context(St) =:= undefined
         andalso handler(St, OnFinally, none) of
        {?HANDLER_TAG, Fun} ->
            reacts(St, This, {?FINALLYREACTION_TAG, Fun, element(?AGENT_NEXT_ID, St)});
        _ -> ?NONE
    end;
quick_finally(_, _, _) -> ?NONE.

then_intact(St) ->
    {?BUILTINPAIR_TAG, Proto, _} = element(?REALM_PROMISE, element(?AGENT_REALM, St)),
    arc_rt_iteration_ffi:engine_method(St, Proto, ?THEN_KEY, ?TOKEN_PROMISE_THEN) =/= ?NONE.

%% a new promise, which Reaction settles once This has settled
reacts(St, This, Reaction) ->
    Pair = {?BUILTINPAIR_TAG, Proto, _} = element(?REALM_PROMISE, element(?AGENT_REALM, St)),
    Cells = element(?AGENT_CELLS, St),
    case arena_get(This, Cells) of
        {?SPROMISE_TAG, Stage, {?SOME, Proto} = Of, Held} ->
            case arc_rt_species_ffi:species_intact(St, Pair) of
                true ->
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
                    end}};
                false -> ?NONE
            end;
        _ -> ?NONE
    end.

%% §27.2.2.2 newpromiseresolvethenablejob, where By was resolved with the promise This
%% and the same holds
quick_adopt(St, This, By) ->
    Pair = {?BUILTINPAIR_TAG, Proto, _} = element(?REALM_PROMISE, element(?AGENT_REALM, St)),
    case arena_get(This, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, Stage, {?SOME, Proto} = Of, Held}
          when Stage =:= ?STAGE_PENDING; Stage =:= ?STAGE_FULFILLED ->
            case arc_rt_species_ffi:species_intact(St, Pair) andalso
                 arc_rt_iteration_ffi:engine_method(St, Proto, ?THEN_KEY, ?TOKEN_PROMISE_THEN) of
                {?SOME, _} when Stage =:= ?STAGE_FULFILLED -> {?SOME, goes_on(St, By, Held)};
                {?SOME, _} ->
                    Cell = {?SPROMISE_TAG, Stage, Of, [resumes(St, By) | Held]},
                    {?SOME, put_promise(St, This, Cell)};
                _ -> ?NONE
            end;
        _ -> ?NONE
    end.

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
