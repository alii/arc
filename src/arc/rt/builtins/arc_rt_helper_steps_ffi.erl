%% Steps of what the methods of Iterator.prototype and Iterator.zip return, and all that
%% one has left at once. iterator.gleam has the rest of them, and what comes after a throw
-module(arc_rt_helper_steps_ffi).
-export([step/2, step/4, from/3, rest/2]).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_arena.hrl").

-define(ITERATOR, 'arc@rt@builtins@iterator').
-define(PROTOCOL, 'arc@rt@builtins@iter_protocol').
-define(ITERATE, arc_rt_iterate_ffi).
-define(IS_WAITING(State), (State =:= gen_suspended_start orelse State =:= gen_suspended_yield)).
-define(IS_LIGHT(Walk), (element(1, Walk) =:= ?ARC_ITER)).

%% {{some, the next value} | none, agent} of the iterator helper Id
step(St, Id) -> step(St, Id, none, none).

%% for arc_rt_iterate_ffi, which then steps with what is looked up here
from(St, Id, Rec) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ITERATORHELPEROBJ_TAG, _, {classic_helper, Kind, Under, _}}, _, _, _, _} ->
            Call = case Kind of
                {_, F} when ?IS_HANDLE(F) -> prepared(St, F);
                {helper_flat_map, F, _} -> prepared(St, F);
                _ -> none
            end,
            {helper, Id, Call, ?ITERATE:from(St, Under)};
        {?SOBJECT_TAG, {?ITERATORHELPEROBJ_TAG, _, _}, _, _, _, _} -> {helper, Id, none, none};
        _ -> Rec
    end.

prepared(St, F) -> 'arc@rt@call':prepare_call(St, F, undefined).

%% step/2 with what from/3 found, or none
step(St, Id, Call, Under) ->
    Cell = arena_get(Id, element(?AGENT_CELLS, St)),
    case element(?SOBJECT_KIND, Cell) of
        {?ITERATORHELPEROBJ_TAG, State, {classic_helper, Kind, Rec, Count}}
          when ?IS_WAITING(State) ->
            From = case Under of
                none -> Rec;
                _ -> Under
            end,
            step_as(Kind, St, Id, Cell, Rec, From, Call, Count);
        {?ITERATORHELPEROBJ_TAG, State, {zip_helper, [_ | _] = Members, Mode, Keys}}
          when ?IS_WAITING(State) ->
            zipped(St, Id, State, Members, Mode, Keys);
        {?ITERATORHELPEROBJ_TAG, State, {concat_helper, _, {?SOME, Rec}}}
          when ?IS_WAITING(State) ->
            case ?ITERATE:quiet(St, Rec) of
                {advanced, false, V, St1} -> {{?SOME, V}, suspended(St1, Id, State)};
                _ -> ?ITERATOR:helper_step_general(St, Id)
            end;
        _ -> ?ITERATOR:helper_step_general(St, Id)
    end.

%% A helper is marked as executing only for code that could look, which is most of what a
%% step costs
step_as({helper_map, F} = Kind, St, Id, Cell, Rec, From, Call, Count) ->
    case pull(St, Id, Cell, From) of
        {advanced, true, _, St1} -> ?ITERATOR:finish(St1, Id);
        {advanced, false, V, St1} ->
            {Mapped, St2} = ask(F, Call, marked(St1, Id), Id, Rec, V, Count),
            {{?SOME, Mapped}, waits(St2, Id, Kind, Rec, Count + 1)}
    end;
step_as({helper_filter, F} = Kind, St, Id, Cell, Rec, From, Call, Count) ->
    case pull(St, Id, Cell, From) of
        {advanced, true, _, St1} -> ?ITERATOR:finish(St1, Id);
        {advanced, false, V, St1} ->
            {Chosen, St2} = ask(F, Call, marked(St1, Id), Id, Rec, V, Count),
            case arc_rt_val_ffi:to_boolean(Chosen) of
                true -> {{?SOME, V}, waits(St2, Id, Kind, Rec, Count + 1)};
                false -> step_as(Kind, St2, Id, marked, Rec, From, Call, Count + 1)
            end
    end;
step_as({helper_take, 0}, St, Id, _, Rec, _, _, _) -> ?ITERATOR:close_taken(St, Id, Rec);
step_as({helper_take, Left}, St, Id, Cell, Rec, From, _, _) ->
    passed_on(pull(St, Id, Cell, From), Id, {helper_take, Left - 1}, Rec);
step_as({helper_drop, 0} = Kind, St, Id, Cell, Rec, From, _, _) ->
    passed_on(pull(St, Id, Cell, From), Id, Kind, Rec);
step_as({helper_drop, Count}, St, Id, _, Rec, From, _, _) ->
    case ?ITERATE:skipped(marked(St, Id), Id, Rec, Count) of
        {false, St1} -> ?ITERATOR:finish(St1, Id);
        {true, St1} -> passed_on(pull(St1, Id, marked, From), Id, {helper_drop, 0}, Rec)
    end;
step_as({helper_flat_map, F, {?SOME, Walk}} = Kind, St, Id, Cell, Rec, From, Call, Count)
  when ?IS_LIGHT(Walk) ->
    case arc_rt_lang_ffi:array_iter_next(St, Walk) of
        {iter_step, false, V, Walk1} ->
            {{?SOME, V}, waits(St, Id, {helper_flat_map, F, {?SOME, Walk1}}, Rec, Count)};
        {iter_pair, K, V, Walk1} ->
            {Pair, St1} = arc_rt_store_ffi:new_array(St, [K, V]),
            {{?SOME, Pair}, waits(St1, Id, {helper_flat_map, F, {?SOME, Walk1}}, Rec, Count)};
        {iter_step, true, _, _} ->
            step_as(setelement(3, Kind, ?NONE), St, Id, Cell, Rec, From, Call, Count);
        %% it may have started in this very step
        iter_miss -> ?ITERATOR:helper_step_general(waits(St, Id, Kind, Rec, Count), Id)
    end;
step_as({helper_flat_map, F, ?NONE}, St, Id, Cell, Rec, From, Call, Count) ->
    case pull(St, Id, Cell, From) of
        {advanced, true, _, St1} -> ?ITERATOR:finish(St1, Id);
        {advanced, false, V, St1} ->
            {Inner, St2} = ask(F, Call, marked(St1, Id), Id, Rec, V, Count),
            Started = case ?IS_HANDLE(Inner) of
                true -> arc_rt_lang_ffi:array_iter_start(St2, Inner);
                false -> {miss, St2}
            end,
            case Started of
                {Walk, St3} when ?IS_LIGHT(Walk) ->
                    step_as({helper_flat_map, F, {?SOME, Walk}}, St3, Id, marked, Rec, From, Call,
                            Count + 1);
                {_, St3} ->
                    Waits = waits(St3, Id, {helper_flat_map, F, ?NONE}, Rec, Count + 1),
                    ?ITERATOR:flat_map_opens(Waits, Id, Inner)
            end
    end;
step_as({helper_chunks, Size}, St, Id, _, Rec, From, _, _) ->
    case chunk(St, From, Size, []) of
        {0, Values, St1} ->
            {Chunk, St2} = arc_rt_store_ffi:new_array(St1, lists:reverse(Values)),
            {{?SOME, Chunk}, waits(St2, Id, {helper_chunks, Size}, Rec, 0)};
        {Left, Values, St1} ->
            ?ITERATOR:chunk_goes_on(St1, Id, Rec, Size, Values, Size - Left)
    end;
step_as({helper_windows, Size, Undersized, [_ | Later] = Buffer}, St, Id, _, Rec, From, _, _)
  when length(Buffer) =:= Size ->
    case ?ITERATE:quiet(St, From) of
        {advanced, false, V, St1} ->
            Window = Later ++ [V],
            {Array, St2} = arc_rt_store_ffi:new_array(St1, Window),
            {{?SOME, Array}, waits(St2, Id, {helper_windows, Size, Undersized, Window}, Rec, 0)};
        _ -> ?ITERATOR:helper_step_general(St, Id)
    end;
step_as(_, St, Id, _, _, _, _, _) -> ?ITERATOR:helper_step_general(St, Id).

passed_on({advanced, true, _, St}, Id, _, _) -> ?ITERATOR:finish(St, Id);
passed_on({advanced, false, V, St}, Id, Kind, Rec) -> {{?SOME, V}, waits(St, Id, Kind, Rec, 0)}.

%% what the callback F of the helper Id says of V, by Call if that isn't none
ask(F, none, St, Id, Rec, V, Count) ->
    case 'arc@rt@call':try_call(St, F, undefined, [V, Count]) of
        {{?COMPLETION_NORMAL, Answer}, St1} -> {Answer, St1};
        {{?COMPLETION_THROW, Thrown}, St1} -> ?ITERATOR:close_throw_done(St1, Id, Rec, Thrown)
    end;
ask(_, Call, St, Id, Rec, V, Count) ->
    try
        Call(St, [V, Count])
    catch
        error:?JS_THROW(St1, Thrown) -> ?ITERATOR:close_throw_done(St1, Id, Rec, Thrown)
    end.

%% what the iterator under the helper Id gives, as arc_rt_iterate_ffi:next/2 does. Cell is
%% the helper's, or marked when it is that already
pull(St, Id, Cell, From) ->
    case ?ITERATE:quiet(St, From) of
        miss ->
            St1 = case Cell of
                marked -> St;
                _ -> marked(St, Id)
            end,
            ?ITERATE:or_broken(St1, Id, fun(S) -> ?ITERATE:aloud(S, From) end);
        Step -> Step
    end.

marked(St, Id) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arena_get(Id, Cells),
    case element(?SOBJECT_KIND, Cell) of
        {_, gen_executing, _} -> St;
        Kind -> with_kind(St, Cells, Id, Cell, setelement(2, Kind, gen_executing))
    end.

%% what the next step of the helper Id starts from
waits(St, Id, Kind, Rec, Count) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arena_get(Id, Cells),
    with_kind(St, Cells, Id, Cell,
              {?ITERATORHELPEROBJ_TAG, gen_suspended_yield, {classic_helper, Kind, Rec, Count}}).

with_kind(St, Cells, Id, Cell, Kind) ->
    ?SET_AGENT(?AGENT_CELLS, St,
               arc_rt_arena_ffi:set(Id, setelement(?SOBJECT_KIND, Cell, Kind), Cells)).

%% {how many of Left are missing, the values in front of Acc with the last first, agent}
chunk(St, _, 0, Acc) -> {0, Acc, St};
chunk(St, From, Left, Acc) ->
    case ?ITERATE:quiet(St, From) of
        {advanced, false, V, St1} -> chunk(St1, From, Left - 1, [V | Acc]);
        _ -> {Left, Acc, St}
    end.

%% one value of each, when no code runs for that. What ends or runs some takes its step in
%% iterator.gleam
zipped(St, Id, State, Members, Mode, Keys) ->
    case together(St, Members, []) of
        {all, Values, St1} ->
            {V, St2} = one_of_all(St1, Keys, Values),
            {{?SOME, V}, suspended(St2, Id, State)};
        {Values, St1} ->
            {Stepped, Rest} = lists:split(length(Values), Members),
            ?ITERATOR:zip_goes_on(St1, Id, Mode, Keys, lists:reverse(Stepped), Rest, Values)
    end.

one_of_all(St, ?NONE, Values) -> arc_rt_store_ffi:new_array(St, Values);
one_of_all(St, Keys, Values) -> ?ITERATOR:zip_result(St, Keys, Values).

suspended(St, _, gen_suspended_yield) -> St;
suspended(St, Id, _) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arena_get(Id, Cells),
    Kind = setelement(2, element(?SOBJECT_KIND, Cell), gen_suspended_yield),
    with_kind(St, Cells, Id, Cell, Kind).

%% {all, a value of each, agent}, or {those of the first few with the last first, agent}.
%% Each is a member of the zip or what arc_rt_iterate_ffi:from/2 makes of its record
together(St, [], Values) -> {all, lists:reverse(Values), St};
together(St, [{zip_exhausted, V} | Members], Values) -> together(St, Members, [V | Values]);
together(St, [Member | Members], Values) ->
    From = case Member of
        {zip_open, Rec, _} -> Rec;
        _ -> Member
    end,
    case ?ITERATE:quiet(St, From) of
        {advanced, false, V, St1} -> together(St1, Members, [V | Values]);
        _ -> {Values, St}
    end.

%% {some, {all that the helper Id has yet to give, agent}}, or none when it isn't waiting.
%% It's executing all along then, as nobody gets to see it in between
rest(St, Id) ->
    Cell = arena_get(Id, element(?AGENT_CELLS, St)),
    case element(?SOBJECT_KIND, Cell) of
        {?ITERATORHELPEROBJ_TAG, State, Body} when ?IS_WAITING(State) ->
            {Values, St1} = rest_of(Body, marked(St, Id), Id),
            {?SOME, {Values, ?ITERATOR:mark_done(St1, Id)}};
        _ -> ?NONE
    end.

rest_of({classic_helper, Kind, Rec, Count}, St, Id) ->
    case Kind of
        {helper_map, F} -> in_order(?ITERATE:for_helper(map, St, Id, Rec, F, [], Count));
        {helper_filter, F} -> in_order(?ITERATE:for_helper(filter, St, Id, Rec, F, [], Count));
        {helper_flat_map, F, Inner} ->
            {First, St1} = case Inner of
                ?NONE -> {[], St};
                {?SOME, Walk} -> ?ITERATOR:flat_map_inner_rest(St, Id, Rec, Walk)
            end,
            in_order(?ITERATE:for_helper(flat, St1, Id, Rec, F, lists:reverse(First), Count));
        {helper_take, Limit} ->
            case ?ITERATE:taken(St, Id, Rec, Limit, []) of
                {true, Made, St1} ->
                    {?NONE, St2} = ?ITERATOR:close_taken(St1, Id, Rec),
                    {lists:reverse(Made), St2};
                {false, Made, St1} -> {lists:reverse(Made), St1}
            end;
        {helper_drop, Limit} ->
            case ?ITERATE:skipped(St, Id, Rec, Limit) of
                {true, St1} -> all(St1, Id, Rec);
                {false, St1} -> {[], St1}
            end;
        {helper_chunks, Size} ->
            {Values, St1} = all(St, Id, Rec),
            chunks(St1, Values, Size, []);
        {helper_windows, Size, Undersized, Buffer} ->
            {Values, St1} = all(St, Id, Rec),
            windows(St1, Buffer ++ Values, Size, Undersized, length(Buffer) =:= Size)
    end;
rest_of({concat_helper, Items, Inner}, St, Id) ->
    Watch = 'arc@rt@gc':watch(St),
    {First, St1} = case Inner of
        ?NONE -> {[], St};
        {?SOME, Rec} -> all(St, Id, Rec)
    end,
    concatenated(St1, Id, Items, lists:reverse(First), length(First), Watch);
rest_of({zip_helper, [], _, _}, St, _) -> {[], St};
rest_of({zip_helper, _, _, _} = Zip, St, Id) -> rounds(St, Id, Zip, [], 0, 'arc@rt@gc':watch(St)).

in_order({Made, St}) -> {lists:reverse(Made), St}.

all(St, Id, Rec) -> ?ITERATE:or_broken(St, Id, fun(S) -> ?PROTOCOL:iterator_to_list(S, Rec) end).

chunks(St, [], _, Made) -> {lists:reverse(Made), St};
chunks(St, Values, Size, Made) ->
    {Chunk, Rest} = first(Size, Values, []),
    {Array, St1} = arc_rt_store_ffi:new_array(St, Chunk),
    chunks(St1, Rest, Size, [Array | Made]).

first(N, [V | Rest], Acc) when N > 0 -> first(N - 1, Rest, [V | Acc]);
first(_, Rest, Acc) -> {lists:reverse(Acc), Rest}.

%% Was is whether the first Size values have been given as a window already
windows(St, Values, Size, _, true) -> full_windows(St, tl(Values), Size, []);
windows(St, [_ | _] = Values, Size, allow_partial, false) when length(Values) < Size ->
    {Array, St1} = arc_rt_store_ffi:new_array(St, Values),
    {[Array], St1};
windows(St, Values, Size, _, false) -> full_windows(St, Values, Size, []).

full_windows(St, Values, Size, Made) ->
    case first(Size, Values, []) of
        {Window, Rest} when length(Window) =:= Size ->
            {Array, St1} = arc_rt_store_ffi:new_array(St, Window),
            case Rest of
                [] -> {lists:reverse(Made, [Array]), St1};
                _ -> full_windows(St1, tl(Values), Size, [Array | Made])
            end;
        _ -> {lists:reverse(Made), St}
    end.

concatenated(St, _, [], Made, _, _) -> {lists:reverse(Made), St};
concatenated(St, Id, [{concat_item, Method, Iterable} | Items], Made, Kept, Watch) ->
    Open = fun(S) -> ?ITERATOR:concat_opens(S, Method, Iterable) end,
    {Rec, St1} = ?ITERATE:or_broken(St, Id, Open),
    {Values, St2} = all(St1, Id, Rec),
    Made1 = lists:reverse(Values, Made),
    Kept1 = Kept + length(Values),
    {Watch1, St3} = arc_rt_gc_ffi:between_calls(St2, Watch, Made1, Kept1),
    concatenated(St3, Id, Items, Made1, Kept1, Watch1).

rounds(St, Id, {zip_helper, Members, _, _} = Zip, Made, Kept, Watch) ->
    Sources = [case Member of
                   {zip_open, Rec, _} -> ?ITERATE:from(St, Rec);
                   {zip_exhausted, _} -> Member
               end || Member <- Members],
    rounds(St, Id, Zip, Sources, Made, Kept, Watch).

rounds(St, Id, {zip_helper, Members, Mode, Keys} = Zip, Sources, Made, Kept, Watch) ->
    case together(St, Sources, []) of
        {all, Values, St1} ->
            {V, St2} = one_of_all(St1, Keys, Values),
            Made1 = [V | Made],
            {Watch1, St3} = arc_rt_gc_ffi:between_calls(St2, Watch, Made1, Kept + 1),
            rounds(St3, Id, Zip, Sources, Made1, Kept + 1, Watch1);
        {Values, St1} ->
            {Stepped, Rest} = lists:split(length(Values), Members),
            case ?ITERATOR:zip_round(St1, Id, Mode, Keys, lists:reverse(Stepped), Rest, Values) of
                {?NONE, St2} -> {lists:reverse(Made), St2};
                {{?SOME, V}, St2} ->
                    Made1 = [V | Made],
                    {Watch1, St3} = arc_rt_gc_ffi:between_calls(St2, Watch, Made1, Kept + 1),
                    Cell = arena_get(Id, element(?AGENT_CELLS, St3)),
                    {_, _, Zip1} = element(?SOBJECT_KIND, Cell),
                    case Zip1 of
                        Zip -> rounds(St3, Id, Zip, Sources, Made1, Kept + 1, Watch1);
                        _ -> rounds(St3, Id, Zip1, Made1, Kept + 1, Watch1)
                    end
            end
    end.
