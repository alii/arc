-module(arc_rt_async_ffi).
-export([apply_state_machine/5, new_pending/2, new_fulfilled/3, kept_cell/2, promise_data/2,
         set_promise/5, quick_await/3]).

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

goes_on(St, Context, V) ->
    Job = {?FULFILLEDJOB_TAG, resumes(St, Context), V},
    Jobs = arc_rt_job_queue_ffi:job_queue_push(?STORED(?STORE_MICROTASKS, St), Job),
    ?SET_STORED(?STORE_MICROTASKS, St, Jobs).

resumes(St, Context) ->
    case async_context(St) of
        undefined -> {?PASSREACTION_TAG, Context};
        Snapshot -> {?PROMISEREACTION_TAG, ?IDENTITY_PASS_THROUGH, ?THROWER_PASS_THROUGH,
                     Context, Context, Snapshot}
    end.

async_context(St) -> element(?STOREMETA_ASYNC_CONTEXT, ?STORED(?STORE_META, St)).

step(_Machine, {return, V}) -> {?STEP_RETURN, V};
step(_Machine, {throw, V}) -> {?STEP_THROW, V};
step(Machine, {yield, V, Ns, Locals}) -> {?STEP_YIELD, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}};
step(Machine, {hand_on, V, Ns, Locals}) -> {?STEP_HAND_ON, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}};
step(Machine, {await, V, Ns, Locals}) -> {?STEP_AWAIT, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}}.
