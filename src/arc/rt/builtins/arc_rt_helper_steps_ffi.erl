%% Steps of what map, filter, take and drop of an iterator return. iterator.gleam has the
%% rest of them, and what comes after a throw
-module(arc_rt_helper_steps_ffi).
-export([step/2, pull_for/4]).

-include("../arc_rt_layout.hrl").

-define(ITERATOR, 'arc@rt@builtins@iterator').

%% {{some, the next value} | none, agent} of the iterator helper Id
step(St, Id) ->
    Cell = arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)),
    case element(?SOBJECT_KIND, Cell) of
        {?ITERATORHELPEROBJ_TAG, State, {classic_helper, Kind, Rec, Count}}
          when State =:= gen_suspended_start; State =:= gen_suspended_yield ->
            step_as(Kind, St, Id, Cell, Rec, Count);
        _ -> ?ITERATOR:helper_step_general(St, Id)
    end.

%% A helper is marked as executing only for code that could look, which is most of what a
%% step costs
step_as({helper_map, F} = Kind, St, Id, Cell, Rec, Count) ->
    case pull(St, Id, Cell, Rec) of
        {?NONE, St1, _} -> ?ITERATOR:finish(St1, Id);
        {{?SOME, V}, St1, IsMarked} ->
            {Mapped, St2} = ask(F, marked(St1, Id, IsMarked), Id, Rec, V, Count),
            {{?SOME, Mapped}, waits(St2, Id, Kind, Rec, Count + 1)}
    end;
step_as({helper_filter, F} = Kind, St, Id, Cell, Rec, Count) ->
    case pull(St, Id, Cell, Rec) of
        {?NONE, St1, _} -> ?ITERATOR:finish(St1, Id);
        {{?SOME, V} = Step, St1, IsMarked} ->
            {Chosen, St2} = ask(F, marked(St1, Id, IsMarked), Id, Rec, V, Count),
            case arc_rt_val_ffi:to_boolean(Chosen) of
                true -> {Step, waits(St2, Id, Kind, Rec, Count + 1)};
                false -> step_as(Kind, St2, Id, marked, Rec, Count + 1)
            end
    end;
step_as({helper_take, 0}, St, Id, _, Rec, _) -> ?ITERATOR:close_taken(St, Id, Rec);
step_as({helper_take, Left}, St, Id, Cell, Rec, _) ->
    case pull(St, Id, Cell, Rec) of
        {?NONE, St1, _} -> ?ITERATOR:finish(St1, Id);
        {Step, St1, _} -> {Step, waits(St1, Id, {helper_take, Left - 1}, Rec, 0)}
    end;
step_as({helper_drop, 0} = Kind, St, Id, Cell, Rec, _) ->
    case pull(St, Id, Cell, Rec) of
        {?NONE, St1, _} -> ?ITERATOR:finish(St1, Id);
        {Step, St1, _} -> {Step, waits(St1, Id, Kind, Rec, 0)}
    end;
step_as(_, St, Id, _, _, _) -> ?ITERATOR:helper_step_general(St, Id).

%% what the callback F of the helper Id says of V
ask(F, St, Id, Rec, V, Count) ->
    case 'arc@rt@call':try_call(St, F, undefined, [V, Count]) of
        {{?COMPLETION_NORMAL, Answer}, St1} -> {Answer, St1};
        {{?COMPLETION_THROW, Thrown}, St1} -> ?ITERATOR:close_throw_done(St1, Id, Rec, Thrown)
    end.

%% what the iterator under the helper Id gives, and whether Id is marked. Cell is the
%% helper's, or marked when it is that already
pull(St, Id, Cell, Rec) ->
    case arc_rt_lang_ffi:iter_step(St, Rec) of
        {advanced, false, V, St1} -> {{?SOME, V}, St1, Cell =:= marked};
        {advanced, true, _, St1} -> {?NONE, St1, Cell =:= marked};
        {pair_advanced, K, V, St1} ->
            {Pair, St2} = arc_rt_store_ffi:new_array(St1, [K, V]),
            {{?SOME, Pair}, St2, Cell =:= marked};
        Plan ->
            Step = fun(S) -> iterator_step_value(S, Plan, Rec) end,
            {Pulled, St1} = or_broken(marked(St, Id, Cell =:= marked), Id, Step),
            {Pulled, St1, true}
    end.

iterator_step_value(St, {step_helper, Under}, _) -> step(St, Under);
iterator_step_value(St, _, Rec) ->
    'arc@rt@builtins@iter_protocol':iterator_step_value(St, Rec).

%% the same for a helper that is marked all along. Step does what isn't done at once
pull_for(St, Id, Rec, Step) ->
    case arc_rt_lang_ffi:iter_step(St, Rec) of
        {advanced, false, V, St1} -> {{?SOME, V}, St1};
        {advanced, true, _, St1} -> {?NONE, St1};
        {pair_advanced, K, V, St1} ->
            {Pair, St2} = arc_rt_store_ffi:new_array(St1, [K, V]),
            {{?SOME, Pair}, St2};
        {step_helper, Under} -> or_broken(St, Id, fun(S) -> step(S, Under) end);
        _ -> or_broken(St, Id, Step)
    end.

%% when next throws, the iterator is already broken and isn't closed
or_broken(St, Id, Step) ->
    try
        Step(St)
    catch
        error:?JS_THROW(St1, Thrown) ->
            arc_rt_store_ffi:throw(?ITERATOR:mark_done(St1, Id), Thrown)
    end.

marked(St, _, true) -> St;
marked(St, Id, false) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    Kind = setelement(2, element(?SOBJECT_KIND, Cell), gen_executing),
    with_kind(St, Cells, Id, Cell, Kind).

%% what the next step of the helper Id starts from
waits(St, Id, Kind, Rec, Count) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    with_kind(St, Cells, Id, Cell,
              {?ITERATORHELPEROBJ_TAG, gen_suspended_yield, {classic_helper, Kind, Rec, Count}}).

with_kind(St, Cells, Id, Cell, Kind) ->
    setelement(?AGENT_CELLS, St,
               arc_rt_arena_ffi:set(Id, setelement(?SOBJECT_KIND, Cell, Kind), Cells)).
