-module(arc_rt_async_ffi).
-export([apply_state_machine/5, quick_await/3]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

apply_state_machine(St, Machine, ResumePoint, Sent, Locals) ->
    try Machine(St, ResumePoint, Sent, Locals) of
        {StepWire, St2} -> {step(Machine, StepWire), St2}
    catch
        error:?JS_THROW(St2, E) -> {{?STEP_THROW, E}, St2}
    end.

%% has the code at Context go on once what it awaits has settled, for a primitive and
%% for a promise whose constructor is the one it was made by, unless that was rejected
quick_await(St, Context, Awaited) when ?IS_HANDLE(Awaited) ->
    Pair = {?BUILTINPAIR_TAG, Proto, _} = element(?REALM_PROMISE, element(?AGENT_REALM, St)),
    case arena_get(Awaited, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?PROMISEOBJ_TAG, State, _}, {?SOME, Proto} = Of, Props, Els, Extensible}
          when Props =:= #{} ->
            case State of
                {?PROMISEFULFILLED_TAG, V} ->
                    case arc_rt_species_ffi:makes(St, Pair) of
                        true -> {?SOME, goes_on(St, Context, V)};
                        false -> ?NONE
                    end;
                {?PROMISEPENDING_TAG, Reactions, Turn} ->
                    case arc_rt_species_ffi:makes(St, Pair) of
                        true ->
                            Reaction = {?PROMISEREACTION_TAG, ?IDENTITY_PASS_THROUGH,
                                        ?THROWER_PASS_THROUGH, Context, Context,
                                        async_context(St)},
                            State1 = {?PROMISEPENDING_TAG, [Reaction | Reactions], Turn},
                            Cell = {?SOBJECT_TAG, {?PROMISEOBJ_TAG, State1, true}, Of, Props, Els,
                                    Extensible},
                            {?SOME, arc_rt_store_ffi:cell_set(St, Awaited, Cell)};
                        false -> ?NONE
                    end;
                _ -> ?NONE
            end;
        _ -> ?NONE
    end;
quick_await(St, Context, V) -> {?SOME, goes_on(St, Context, V)}.

goes_on(St, Context, V) ->
    Job = {?REACTIONJOB_TAG, ?IDENTITY_PASS_THROUGH, V, Context, Context, async_context(St)},
    Jobs = arc_rt_job_queue_ffi:job_queue_push(?STORED(?STORE_MICROTASKS, St), Job),
    ?SET_STORED(?STORE_MICROTASKS, St, Jobs).

async_context(St) -> element(?STOREMETA_ASYNC_CONTEXT, ?STORED(?STORE_META, St)).

step(_Machine, {return, V}) -> {?STEP_RETURN, V};
step(_Machine, {throw, V}) -> {?STEP_THROW, V};
step(Machine, {yield, V, Ns, Locals}) -> {?STEP_YIELD, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}};
step(Machine, {hand_on, V, Ns, Locals}) -> {?STEP_HAND_ON, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}};
step(Machine, {await, V, Ns, Locals}) -> {?STEP_AWAIT, V, {?RESUMECOMPILED_TAG, Machine, Ns, Locals}}.
