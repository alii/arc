%% element kernels; exports may answer miss
-module(arc_rt_elements_ffi).
-export([flattened/3, flat_onto/3, own_element/3, each/5, map/6, filter/6, reduce/7, until/7,
         from_array/4, from_like/6, has_none/3, arg_list/2, run/3, set/3, set_numbered/3,
         delete_numbered/2, numbered/1, chain_lacks_index/4, index_kind_is_plain/1, elem_has/2]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").
-compile({inline, [own_read/2, elem_at/2, walked/12]}).

-define(HIT(Expr),
        case Expr of
            ?ELEMS_HOLE -> miss;
            V -> {hit, V}
        end).

own_element(St, Id, Idx)
  when ?IS_HANDLE(Id), is_integer(Idx), Idx >= 0, Idx =< ?MAX_ARRAY_INDEX,
       tuple_size(St) =:= ?AGENT_SIZE ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, {?VEC_TAG, Size, Shift, Root, HotIx, _} = Items, _}
          when Idx < Size, Idx bsr 4 =/= HotIx ->
            case Shift of
                4 -> ?HIT(?IN_NODE(Idx, 0, ?IN_NODE(Idx, 4, Root)));
                8 -> ?HIT(?IN_NODE(Idx, 0, ?IN_NODE(Idx, 4, ?IN_NODE(Idx, 8, Root))));
                12 ->
                    ?HIT(?IN_NODE(Idx, 0, ?IN_NODE(Idx, 4, ?IN_NODE(Idx, 8,
                                                                    ?IN_NODE(Idx, 12, Root)))));
                _ -> own_read({?ELEMS_DENSE, Items}, Idx)
            end;
        {?SARRAY_TAG, Items, _} -> own_read({?ELEMS_DENSE, Items}, Idx);
        {?SARGUMENTS_TAG, Items, _, _} -> own_read({?ELEMS_DENSE, Items}, Idx);
        {?SOBJECT_TAG, Kind, _, Props, Els, _}
          when element(1, Kind) =:= ?ARRAYOBJ_TAG;
               element(1, Kind) =:= ?ARGUMENTSOBJ_TAG;
               ?IS_PLAIN_KIND(Kind), Els =/= ?ELEMS_NONE ->
            if
                Props =:= #{} -> own_read(Els, Idx);
                is_map_key(?INDEX_SLOT(Idx), Props) -> miss;
                true -> own_read(Els, Idx)
            end;
        _ -> miss
    end;
own_element(_, _, _) -> miss.

own_read({?ELEMS_DENSE, T}, Idx)
  when element(1, T) =/= ?VEC_TAG, Idx < tuple_size(T) ->
    case element(Idx + 1, T) of
        ?ELEMS_HOLE -> miss;
        V -> {hit, V}
    end;
own_read(Els, Idx) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> miss;
        V -> {hit, V}
    end.

elem_at(Els, Idx) -> ?ELEM_AT(Els, Idx).

%% Values sit in a tuple or a trie of tuples with a word for each slot, or in a map
%% with 4 to 10 words for each value. An array begins as the first. It becomes a map
%% once it would have 8 slots for each value, and a trie again at 4
-define(MOST_SLOTS_PER_VALUE, 8).
-define(FEW_SLOTS_PER_VALUE, 4).
%% a gap this small needs no look at how full the array is
-define(SMALL_GAP, 16).
-define(LEAST_TO_PACK, 64).

set({?ELEMS_DENSE, A}, Idx, V) ->
    case stays_dense(Idx, A) of
        true -> {?ELEMS_DENSE, arc_tree_array_ffi:set(Idx, V, A)};
        false -> {?ELEMS_SPARSE, (sparse(A, 0))#{Idx => V}}
    end;
set({?ELEMS_SPARSE, M}, Idx, V) ->
    M1 = M#{Idx => V},
    case map_size(M1) of
        N when N band (N - 1) =:= 0, N >= ?LEAST_TO_PACK, N > map_size(M) -> packed(M1, N);
        _ -> {?ELEMS_SPARSE, M1}
    end;
set({?ELEMS_SHIFTED, Off, A}, Idx, V) ->
    case stays_dense(Off + Idx, A) of
        true -> {?ELEMS_SHIFTED, Off, arc_tree_array_ffi:set(Off + Idx, V, A)};
        false -> {?ELEMS_SPARSE, (sparse(A, Off))#{Idx => V}}
    end;
set(?ELEMS_NONE, Idx, V) -> set({?ELEMS_DENSE, {}}, Idx, V).

%% The same for a plain object, where a number is often an id or a code. They stay side
%% by side only as long as they come in order, skip one at most and none goes, as ids
%% may go on growing while the old ones are deleted
set_numbered({?ELEMS_SPARSE, M}, Idx, V) -> {?ELEMS_SPARSE, M#{Idx => V}};
set_numbered(?ELEMS_NONE, Idx, V) when Idx > 1 -> {?ELEMS_SPARSE, #{Idx => V}};
set_numbered(?ELEMS_NONE, Idx, V) -> {?ELEMS_DENSE, arc_tree_array_ffi:set(Idx, V, {})};
set_numbered({?ELEMS_DENSE, A}, Idx, V) ->
    case Idx =< arc_tree_array_ffi:size(A) + 1 andalso Idx < ?MAX_DENSE_INDEX of
        true -> {?ELEMS_DENSE, arc_tree_array_ffi:set(Idx, V, A)};
        false -> {?ELEMS_SPARSE, (sparse(A, 0))#{Idx => V}}
    end.

delete_numbered({?ELEMS_SPARSE, M}, Idx) ->
    case maps:remove(Idx, M) of
        M1 when map_size(M1) =:= 0 -> ?ELEMS_NONE;
        M1 -> {?ELEMS_SPARSE, M1}
    end;
delete_numbered({?ELEMS_DENSE, A} = Els, Idx) ->
    case arc_tree_array_ffi:get_or_hole(Idx, A) of
        ?ELEMS_HOLE -> Els;
        _ -> delete_numbered({?ELEMS_SPARSE, sparse(A, 0)}, Idx)
    end;
delete_numbered(?ELEMS_NONE, _) -> ?ELEMS_NONE.

%% {index, value} of each, in order
numbered(?ELEMS_NONE) -> [];
numbered({?ELEMS_SPARSE, M}) -> lists:sort(maps:to_list(M));
numbered({?ELEMS_DENSE, A}) -> numbered(arc_tree_array_ffi:to_list(A), 0);
numbered({?ELEMS_SHIFTED, Off, A}) -> lists:sort(maps:to_list(sparse(A, Off))).

numbered([?ELEMS_HOLE | Vs], I) -> numbered(Vs, I + 1);
numbered([V | Vs], I) -> [{I, V} | numbered(Vs, I + 1)];
numbered([], _) -> [].

%% Counting the values takes long, so for all but the widest gaps that waits until the
%% size gets to the next power of two
stays_dense(I, A) ->
    Size = arc_tree_array_ffi:size(A),
    Gap = I - Size,
    if
        Gap =< 0 -> true;
        I >= ?MAX_DENSE_INDEX -> false;
        Gap =< ?SMALL_GAP; I =< ?MAX_GAP -> true;
        Gap =< ?MAX_GAP, I bxor Size < I band Size -> true;
        Gap =< Size bsr 2, I bxor Size < I band Size -> true;
        true -> arc_tree_array_ffi:holds(A, I div ?MOST_SLOTS_PER_VALUE + 1)
    end.

sparse(A, Off) ->
    maps:from_list(
      arc_tree_array_ffi:sparse_fold(fun(I, V, Acc) -> [{I - Off, V} | Acc] end, [], A)).

packed(M, N) ->
    Most = min(N * ?FEW_SLOTS_PER_VALUE, ?MAX_DENSE_INDEX),
    case highest(maps:next(maps:iterator(M)), Most, 0) of
        none -> {?ELEMS_SPARSE, M};
        Last -> {?ELEMS_DENSE, arc_tree_array_ffi:from_map(M, Last + 1)}
    end.

%% the highest index, unless there is one from Most up
highest({I, _, _}, Most, _) when I >= Most -> none;
highest({I, _, Next}, Most, High) -> highest(maps:next(Next), Most, max(I, High));
highest(none, _, High) -> High.

%% Call on each element from Idx on, for as long as they are there to be read without
%% the caller's help. Answers with where it got to: End, or an element left to the caller
each(St, Obj, Idx, End, Call) ->
    {Idx1, _, St1} = stretches(St, Obj, Idx, End, 1, each, Call, undefined),
    {Idx1, St1}.
map(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, map, Call, Acc).
filter(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, filter, Call, Acc).
reduce(St, Obj, Idx, End, Step, Call, Acc) ->
    stretches(St, Obj, Idx, End, Step, reduce, Call, Acc).
%% ends at the first element for which the truth of what Call answers is Wanted
until(St, Obj, Idx, End, Step, Call, Wanted) ->
    stretches(St, Obj, Idx, End, Step, Wanted, Call, not_found).

%% These two are for Array.from, whose callback isn't given the object. The first goes on
%% with an iterator's record for as long as it gives what an array has or inherits without
%% code of anyone's. Answers with the record it got to too
from_array(St, {?ARC_ITER, Id, From, _, ?VIEW_VALUES} = Record, Call, Acc) when ?IS_HANDLE(Id) ->
    End = case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, _} -> ?ITEM_COUNT(Items);
        {?SARGUMENTS_TAG, Items, _, _} -> ?ITEM_COUNT(Items);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _} -> Len;
        _ -> From
    end,
    %% a throw stops the iterator, for which there is a method to call once somebody adds one
    OrStop = fun(S, [_, Idx] = Args) ->
        try
            Call(S, Args)
        catch
            error:?JS_THROW(S1, Thrown) ->
                S2 = 'arc@rt@lang':iter_close(S1, setelement(3, Record, Idx + 1), true),
                arc_rt_store_ffi:throw(S2, Thrown)
        end
    end,
    {Idx1, Acc1, St1} = stretches(St, Id, From, max(From, End), 1, from, OrStop, Acc),
    {setelement(3, Record, Idx1), Idx1, Acc1, St1};
from_array(St, Record, _, Acc) -> {Record, 0, Acc, St}.
%% and the second goes by an object's indices
from_like(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, like, Call, Acc).

%% whether Obj neither has nor inherits any of its first Len indices, for all anyone could tell
has_none(St, Obj, Len) when ?IS_HANDLE(Obj) ->
    arc_rt_array_ffi:chain_index_range_plain(St, {?SOME, Obj}, 0, Len);
has_none(_, _, _) -> false.

%% between two stretches of a long walk it may collect what the callbacks left behind
-define(STRETCH, 256).

stretches(St, Obj, Idx, End, Step, How, Call, Acc) when (End - Idx) * Step =< ?STRETCH ->
    walk(St, Obj, Idx, End, Step, How, Call, Acc);
stretches(St, Obj, Idx, End, Step, How, Call, Acc) ->
    stretches(St, Obj, Idx, End, Step, How, Call, Acc, 0, 'arc@rt@gc':watch(St)).

stretches(St, Obj, Idx, End, Step, How, Call, Acc, _, _) when (End - Idx) * Step =< ?STRETCH ->
    walk(St, Obj, Idx, End, Step, How, Call, Acc);
stretches(St, Obj, Idx, End, Step, How, Call, Acc, Calls, Watch) ->
    Stop = Idx + Step * ?STRETCH,
    case walk(St, Obj, Idx, Stop, Step, How, Call, Acc) of
        {Stop, Acc1, St1} ->
            Held = case How of
                reduce -> [Acc1];
                _ when is_list(Acc1) -> Acc1;
                _ -> []
            end,
            Calls1 = Calls + ?STRETCH,
            {Watch1, St2} = 'arc@rt@gc':between_calls(St1, Watch, Held, Calls1),
            stretches(St2, Obj, Stop, End, Step, How, Call, Acc1, Calls1, Watch1);
        Stopped -> Stopped
    end.

walk(St, Obj, Idx, End, Step, How, Call, Acc)
  when ?IS_HANDLE(Obj), Idx =/= End, tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Obj, Cells) of
        {?SARRAY_TAG, Items, _} = Cell ->
            case arc_tree_array_ffi:run_at(Idx, Items) of
                {Base, Run} ->
                    walk(St, Obj, Idx, End, Step, How, Call, Acc, Idx - Base + 1, Run, Cells, Cell);
                none -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell)
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, Els, _} = Cell when Props =:= #{} ->
            case run_at(Idx, Els) of
                {Base, Run} ->
                    walk(St, Obj, Idx, End, Step, How, Call, Acc, Idx - Base + 1, Run, Cells, Cell);
                none -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell)
            end;
        %% they have a length of their own, for which an iterator looks
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, _}, _, _, _, _} when How =:= from -> {Idx, Acc, St};
        Cell when ?IS_SHAPED(Cell) -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell);
        Cell ->
            case own_element(St, Obj, Idx) of
                {hit, V} -> walk(St, Obj, Idx, End, Step, How, Call, Acc, 1, {V}, Cells, Cell);
                miss -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell)
            end
    end;
walk(St, _, Idx, _, _, _, _, Acc) -> {Idx, Acc, St}.

%% the object has no such element
absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell) when How =:= from; How =:= like ->
    IsPast = case Cell of
        _ when How =:= like -> false;
        {?SARRAY_TAG, Items, _} -> Idx >= ?ITEM_COUNT(Items);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _} -> Idx >= Len;
        _ -> true
    end,
    Nearest = case Cell of
        _ when ?IS_SHAPED(Cell) -> ?SHAPED_PROTO(Cell);
        _ -> {?SOME, Obj}
    end,
    case not IsPast andalso chain_lacks_index(Cells, Nearest, Idx, ?MAX_PROTO_HOPS) of
        true -> walk(St, Obj, Idx, End, Step, How, Call, Acc, 1, {undefined}, Cells, Cell);
        false -> {Idx, Acc, St}
    end;
absent(St, _, Idx, _, _, _, _, Acc, _, _) -> {Idx, Acc, St}.

%% Run is the part of the array that holds element Idx, in slot K, when the heap is Cells
%% and the array is Cell. A heap is a new tuple after any write
walk(St, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell)
  when Idx =/= End, is_integer(K), 1 =< K, K =< tuple_size(Run) ->
    case element(K, Run) of
        ?ELEMS_HOLE -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell);
        V ->
            {R, St1} = Call(St, case How of
                                    reduce -> [Acc, V, Idx, Obj];
                                    from -> [V, Idx];
                                    like -> [V, Idx];
                                    _ -> [V, Idx, Obj]
                                end),
            case How of
                map -> walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                from -> walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                like -> walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                reduce -> walked(St1, Obj, Idx, End, Step, How, Call, R, K, Run, Cells, Cell);
                each -> walked(St1, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell);
                _ ->
                    case arc_rt_val_ffi:to_boolean(R) of
                        true when How =:= filter ->
                            walked(St1, Obj, Idx, End, Step, How, Call, [V | Acc], K, Run, Cells,
                                   Cell);
                        How -> {Idx, {found, V, Idx}, St1};
                        _ ->
                            walked(St1, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell)
                    end
            end
    end;
walk(St, Obj, Idx, End, Step, How, Call, Acc, _, _, _, _) ->
    walk(St, Obj, Idx, End, Step, How, Call, Acc).

walked(St, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell) ->
    case element(?AGENT_CELLS, St) of
        Cells ->
            walk(St, Obj, Idx + Step, End, Step, How, Call, Acc, K + Step, Run, Cells, Cell);
        Now ->
            case arena_get(Obj, Now) of
                Cell ->
                    walk(St, Obj, Idx + Step, End, Step, How, Call, Acc, K + Step, Run, Now, Cell);
                _ -> walk(St, Obj, Idx + Step, End, Step, How, Call, Acc)
            end
    end.

run_at(Idx, {?ELEMS_DENSE, Slots}) -> arc_tree_array_ffi:run_at(Idx, Slots);
run_at(Idx, {?ELEMS_SHIFTED, Offset, Slots}) when is_integer(Offset) ->
    case arc_tree_array_ffi:run_at(Idx + Offset, Slots) of
        {Base, Run} -> {Base - Offset, Run};
        none -> none
    end;
run_at(_, _) -> none.

-define(IS_ARRAY_OR_PROXY(Kind),
        element(1, Kind) =:= ?ARRAYOBJ_TAG orelse element(1, Kind) =:= ?PROXYOBJ_TAG).
%% an array that holds itself would go on without end
-define(MAX_NESTING, 100).

%% §23.1.3.13.1 flattenintoarray, or none when it comes to anything but plain arrays
%% without holes, as then it could run code
flattened(St, Id, Depth) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        {?SARRAY_TAG, Items, _} ->
            case flat(arc_tree_array_ffi:to_list(Items), Depth, 0, Cells, []) of
                miss -> ?NONE;
                Flat -> {?SOME, lists:reverse(Flat)}
            end;
        _ -> ?NONE
    end;
flattened(_, _, _) -> ?NONE.

flat([V | Vs], Depth, Level, Cells, Acc) when Level < Depth, ?IS_HANDLE(V) ->
    case arena_get(V, Cells) of
        {?SARRAY_TAG, {A, B}, _} when Level + 1 =:= Depth, A =/= ?ELEMS_HOLE, B =/= ?ELEMS_HOLE ->
            flat(Vs, Depth, Level, Cells, [B, A | Acc]);
        {?SARRAY_TAG, Items, _} when Level < ?MAX_NESTING ->
            case flat(arc_tree_array_ffi:to_list(Items), Depth, Level + 1, Cells, Acc) of
                miss -> miss;
                Acc1 -> flat(Vs, Depth, Level, Cells, Acc1)
            end;
        {?SARRAY_TAG, _, _} -> miss;
        {?SOBJECT_TAG, Kind, _, _, _, _} when ?IS_ARRAY_OR_PROXY(Kind) -> miss;
        _ -> flat(Vs, Depth, Level, Cells, [V | Acc])
    end;
flat([?ELEMS_HOLE | _], _, _, _, _) -> miss;
flat([V | Vs], Depth, Level, Cells, Acc) -> flat(Vs, Depth, Level, Cells, [V | Acc]);
flat([], _, _, _, Acc) -> Acc.

%% V, or what it holds as an array, on a reversed list, and how many that is
flat_onto(St, Id, Acc) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, {A, B}, _} when A =/= ?ELEMS_HOLE, B =/= ?ELEMS_HOLE ->
            {?SOME, {[B, A | Acc], 2}};
        {?SARRAY_TAG, Items, _} ->
            case hole_free(arc_tree_array_ffi:to_list(Items)) of
                {?SOME, L} -> {?SOME, {lists:reverse(L, Acc), ?ITEM_COUNT(Items)}};
                ?NONE -> ?NONE
            end;
        {?SOBJECT_TAG, Kind, _, _, _, _} when ?IS_ARRAY_OR_PROXY(Kind) -> ?NONE;
        _ -> {?SOME, {[Id | Acc], 1}}
    end;
flat_onto(_, V, Acc) -> {?SOME, {[V | Acc], 1}}.

%% {the values from Idx on that sit side by side, the index after them}, or none past
%% the end. None are from End on, and a hole is among them as such
run(Els, Idx, End) ->
    case run_at(Idx, Els) of
        {Idx, Run} when tuple_size(Run) =< End - Idx ->
            {tuple_to_list(Run), Idx + tuple_size(Run)};
        {Base, Run} ->
            Last = min(tuple_size(Run), End - Base),
            {slots(Run, Idx - Base, Last, []), Base + Last};
        none -> none
    end.

slots(_, Before, Before, Acc) -> Acc;
slots(Run, Before, K, Acc) -> slots(Run, Before, K - 1, [element(K, Run) | Acc]).

%% §7.3.19 createlistfromarraylike for plain arrays and arguments, else none
arg_list(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, _} -> hole_free(arc_tree_array_ffi:to_list(Items));
        {?SARGUMENTS_TAG, Items, _, _} -> {?SOME, arc_tree_array_ffi:to_list(Items)};
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, Els, _}
          when map_size(Props) =:= 0 ->
            dense_prefix(Els, Len);
        _ -> ?NONE
    end;
arg_list(_, _) -> ?NONE.

dense_prefix(_, 0) -> {?SOME, []};
dense_prefix({?ELEMS_DENSE, A}, Len) when Len > 0 ->
    case arc_tree_array_ffi:size(A) of
        Len -> hole_free(arc_tree_array_ffi:to_list(A));
        Size when Size > Len ->
            hole_free(lists:sublist(arc_tree_array_ffi:to_list(A), Len));
        _ -> ?NONE
    end;
dense_prefix(_, _) -> ?NONE.

hole_free(L) ->
    case lists:member(?ELEMS_HOLE, L) of
        true -> ?NONE;
        false -> {?SOME, L}
    end.

%% nothing from Proto up has the index, nor code that could run to tell
chain_lacks_index(_, ?NONE, _, _) -> true;
chain_lacks_index(_, _, _, 0) -> false;
chain_lacks_index(Cells, {?SOME, P}, Idx, Fuel) ->
    case arena_get(P, Cells) of
        %% a shape holds names only, and no name spells an index
        Cell when ?IS_SHAPED(Cell) ->
            chain_lacks_index(Cells, ?SHAPED_PROTO(Cell), Idx, Fuel - 1);
        {?SARRAY_TAG, Items, Proto} ->
            arc_tree_array_ffi:get_or_hole(Idx, Items) =:= ?ELEMS_HOLE
                andalso chain_lacks_index(Cells, Proto, Idx, Fuel - 1);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, Proto, _, _, _}
          when Idx >= Length ->
            chain_lacks_index(Cells, Proto, Idx, Fuel - 1);
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            index_kind_is_plain(element(?SOBJECT_KIND, Cell))
                andalso (not is_map_key(?INDEX_SLOT(Idx),
                                        element(?SOBJECT_PROPS, Cell)))
                andalso (not elem_has(element(?SOBJECT_ELEMENTS, Cell), Idx))
                andalso chain_lacks_index(Cells, element(?SOBJECT_PROTO, Cell),
                                          Idx, Fuel - 1);
        _ -> false
    end;
chain_lacks_index(_, _, _, _) -> false.

index_kind_is_plain(Kind) when is_atom(Kind) -> true;
index_kind_is_plain(Kind) ->
    case element(1, Kind) of
        ?PROXYOBJ_TAG -> false;
        ?MODULENS_TAG -> false;
        ?TYPEDARRAYOBJ_TAG -> false;
        ?STRINGOBJ_TAG -> element(2, Kind) =:= <<>>;
        _ -> true
    end.

elem_has({?ELEMS_DENSE, A}, Idx) -> arc_tree_array_ffi:get_or_hole(Idx, A) =/= ?ELEMS_HOLE;
elem_has({?ELEMS_SPARSE, M}, Idx) -> is_map_key(Idx, M);
elem_has({?ELEMS_SHIFTED, Off, A}, Idx) ->
    arc_tree_array_ffi:get_or_hole(Off + Idx, A) =/= ?ELEMS_HOLE;
elem_has(_, _) -> false.
