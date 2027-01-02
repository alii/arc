%% element kernels; exports may answer miss
-module(arc_rt_elements_ffi).
-export([plain_items/2, whole/3, own_element/3, each/5, map/6, flat_map/7, filter/6, reduce/7,
         until/7, map_to/7, flat/4, from_array/4, from_walk/5, keyed_array/3, from_like/6, has_none/3,
         arg_list/2, run/3, set/3, set_numbered/3, delete_numbered/2, numbered/1,
         chain_lacks_index/4, index_kind_is_plain/1, elem_has/2, after_gap/5, lacks_index/3, find/7,
         flattened/3, run_at/2, settled/3, read_out/1]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").
-compile({inline, [own_read/2, elem_at/2, walked/12]}).

%% how deep flat goes by itself
-define(DEEP, 500).
%% that are read one at a time
-define(MANY_IN_A_GAP, 1000).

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
numbered({?ELEMS_SHIFTED, Off, A}) -> numbered(arc_tree_array_ffi:list_from(Off, A), 0).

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
highest({I, _, Next}, Most, High) -> highest(?NEXT_ENTRY(Next), Most, max(I, High));
highest(none, _, High) -> High.

%% Call on each element from Idx on, for as long as they are there to be read without
%% the caller's help. Answers with where it got to: End, or an element left to the caller
each(St, Obj, Idx, End, Call) ->
    {Idx1, _, St1} = stretches(St, Obj, Idx, End, 1, each, Call, undefined),
    {Idx1, St1}.
map(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, map, Call, Acc).
%% what a typed array of Kind makes of that, converted after each call
map_to(St, Obj, Idx, End, Kind, Call, Acc) ->
    stretches(St, Obj, Idx, End, 1, {to, Kind}, Call, Acc).
%% Call gives what each element becomes, or an array of that
flat_map(St, Obj, Idx, End, Call, Count, Acc) ->
    case stretches(St, Obj, Idx, End, 1, flat, Call, [Count | Acc]) of
        {left, Value, [Count1 | Acc1], Idx1, St1} ->
            {flat_mapped, Idx1, {?SOME, Value}, Count1, Acc1, St1};
        {Idx1, [Count1 | Acc1], St1} -> {flat_mapped, Idx1, ?NONE, Count1, Acc1, St1}
    end.
filter(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, filter, Call, Acc).
reduce(St, Obj, Idx, End, Step, Call, Acc) ->
    stretches(St, Obj, Idx, End, Step, reduce, Call, Acc).
%% ends at the first element for which the truth of what Call answers is Wanted
until(St, Obj, Idx, End, Step, Call, Wanted) ->
    stretches(St, Obj, Idx, End, Step, Wanted, Call, not_found).
%% and here it is called with undefined where there is none, or it ends there unless Gaps
find(St, Obj, Idx, End, Step, Call, Gaps) ->
    How = case Gaps of true -> find; false -> present end,
    stretches(St, Obj, Idx, End, Step, How, Call, not_found).

%% between two stretches of a long walk it may collect what the callbacks left behind
-define(STRETCH, 256).

%% These two are for Array.from, whose callback isn't given the object. The first goes on
%% with an iterator's record for as long as it gives what an array has or inherits without
%% code of anyone's. Answers with the record it got to too
from_array(St, Record, Call, Acc) -> from_array(St, Record, from, Call, Acc).
%% with each element in front of what Call gave for it
keyed_array(St, Record, Call) -> from_array(St, Record, keyed, Call, []).

from_array(St, {?ARC_ITER, Id, From, _, ?VIEW_VALUES} = Record, How, Call, Acc)
  when ?IS_HANDLE(Id) ->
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
    {Idx1, Acc1, St1} = stretches(St, Id, From, max(From, End), 1, How, OrStop, Acc),
    {setelement(3, Record, Idx1), Idx1, Acc1, St1};
from_array(St, Record, _, _, Acc) -> {Record, 0, Acc, St}.

%% The rest of it, and all there is of maps, sets and strings. Ends in what was made, how
%% much that is, and the agent
from_walk(St, {?ARC_ITER, _, _, _, _} = Record, Idx, Call, Acc) ->
    from_walk(St, Record, Idx, Call, Acc, ?STRETCH, 'arc@rt@gc':watch(St)).

from_walk(St, Record, Idx, Call, Acc, 0, Watch) ->
    {Watch1, St1} = 'arc@rt@gc':between_calls(St, Watch, Acc, Idx),
    from_walk(St1, Record, Idx, Call, Acc, ?STRETCH, Watch1);
from_walk(St, Record, Idx, Call, Acc, Left, Watch) ->
    case arc_rt_lang_ffi:for_of_next(St, Record) of
        {{true, _, _}, St1} -> {Acc, Idx, St1};
        {{false, V, Record1}, St1} ->
            {Made, St2} =
                try
                    Call(St1, [V, Idx])
                catch
                    error:?JS_THROW(S, Thrown) ->
                        arc_rt_store_ffi:throw('arc@rt@lang':iter_close(S, Record1, true), Thrown)
                end,
            from_walk(St2, Record1, Idx + 1, Call, [Made | Acc], Left - 1, Watch)
    end.

%% and the second goes by an object's indices
from_like(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, like, Call, Acc).

%% whether Obj neither has nor inherits any of its first Len indices, for all anyone could tell
has_none(St, Obj, Len) when ?IS_HANDLE(Obj) ->
    arc_rt_array_ffi:chain_index_range_plain(St, {?SOME, Obj}, 0, Len);
has_none(_, _, _) -> false.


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
            Calls1 = Calls + ?STRETCH,
            {Held, Count} = case How of
                reduce -> {[Acc1], Calls1};
                flat -> {tl(Acc1), hd(Acc1)};
                keyed -> {Acc1, 2 * Calls1};
                %% numbers and bigints
                {to, _} -> {[], Calls1};
                _ when is_list(Acc1) -> {Acc1, Calls1};
                _ -> {[], Calls1}
            end,
            {Watch1, St2} = 'arc@rt@gc':between_calls(St1, Watch, Held, Count),
            Next = case How of
                _ when is_boolean(How); How =:= each; How =:= filter; How =:= reduce; How =:= flat ->
                    after_gap(St2, Obj, Stop, End, Step);
                _ -> Stop
            end,
            stretches(St2, Obj, Next, End, Step, How, Call, Acc1, Calls1, Watch1);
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
        %% an index that has a property has no element
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, Els, _} = Cell ->
            case run_at(Idx, Els) of
                {Base, Run} ->
                    walk(St, Obj, Idx, End, Step, How, Call, Acc, Idx - Base + 1, Run, Cells, Cell);
                none -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell)
            end;
        {?STYPEDARRAY_TAG, _, _, _, _, _} = Cell ->
            typed(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell, Cell);
        {?SOBJECT_TAG, Kind, _, _, _, _} = Cell when element(1, Kind) =:= ?TYPEDARRAYOBJ_TAG ->
            typed(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell, Kind);
        %% they have a length of their own, for which an iterator looks
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, _}, _, _, _, _} when How =:= from; How =:= keyed ->
            {Idx, Acc, St};
        Cell when ?IS_SHAPED(Cell) -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell);
        Cell ->
            case own_element(St, Obj, Idx) of
                {hit, V} -> walk(St, Obj, Idx, End, Step, How, Call, Acc, 1, {V}, Cells, Cell);
                miss -> absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell)
            end
    end;
walk(St, _, Idx, _, _, _, _, Acc) -> {Idx, Acc, St}.

typed(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell, View) ->
    case arc_rt_buffer_ffi:numbers_at(Cells, View, Idx) of
        miss -> {Idx, Acc, St};
        {Base, Run} ->
            walk(St, Obj, Idx, End, Step, How, Call, Acc, Idx - Base + 1, Run, Cells, Cell)
    end.

%% the object has no such element
absent(St, Obj, Idx, End, Step, How, Call, Acc, Cells, Cell)
  when How =:= from; How =:= like; How =:= keyed; How =:= find ->
    IsPast = case Cell of
        _ when How =:= like; How =:= find -> false;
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
absent(St, _, Idx, _, _, How, _, Acc, _, _) when How =:= present ->
    {Idx, Acc, St};
absent(St, Obj, Idx, End, Step, map, Call, Acc, _, Cell) ->
    %% a gap among the elements is one in the new array too
    Slots = case Cell of
        {?SARRAY_TAG, Items, _} -> ?ITEM_COUNT(Items);
        {?SOBJECT_TAG, _, _, _, {?ELEMS_DENSE, Items}, _} -> ?ITEM_COUNT(Items);
        _ -> 0
    end,
    case gap_end(St, Cell, Idx, min(End, Slots), Step) of
        Idx -> {Idx, Acc, St};
        Next -> walk(St, Obj, Next, End, Step, map, Call, holes(Next - Idx, Acc))
    end;
absent(St, Obj, Idx, End, Step, How, Call, Acc, _, Cell) ->
    case gap_end(St, Cell, Idx, End, Step) of
        Idx -> {Idx, Acc, St};
        Next -> walk(St, Obj, Next, End, Step, How, Call, Acc)
    end.

holes(0, Acc) -> Acc;
holes(N, Acc) -> holes(N - 1, [?ELEMS_HOLE | Acc]).

%% The first index from Idx on that Obj has an element at, or End. Idx itself when anyone
%% could tell that the ones before it aren't asked for
after_gap(St, Obj, Idx, End, Step) when ?IS_HANDLE(Obj) ->
    gap_end(St, arena_get(Obj, element(?AGENT_CELLS, St)), Idx, End, Step);
after_gap(_, _, Idx, _, _) -> Idx.

%% larger numbers than an index are names, of which the elements say nothing
gap_end(_, _, Idx, End, Step) when (End - Idx) * Step =< 0; Idx > ?MAX_ARRAY_INDEX -> Idx;
gap_end(St, Cell, Idx, End, 1) when End > ?MAX_ARRAY_INDEX + 1 ->
    gap_end(St, Cell, Idx, ?MAX_ARRAY_INDEX + 1, 1);
gap_end(St, {?SARRAY_TAG, Items, Proto}, Idx, End, Step) ->
    gap_end(St, #{}, {?ELEMS_DENSE, Items}, Proto, Idx, End, Step);
gap_end(St, {?SOBJECT_TAG, Kind, Proto, Props, Els, _}, Idx, End, Step)
  when ?IS_PLAIN_KIND(Kind); element(1, Kind) =:= ?ARRAYOBJ_TAG ->
    gap_end(St, Props, Els, Proto, Idx, End, Step);
gap_end(St, Cell, Idx, End, Step) when ?IS_SHAPED(Cell) ->
    gap_end(St, #{}, ?ELEMS_NONE, ?SHAPED_PROTO(Cell), Idx, End, Step);
gap_end(_, _, Idx, _, _) -> Idx.

gap_end(St, Props, Els, Proto, Idx, End, Step) ->
    Next = case Els of
        ?ELEMS_NONE -> End;
        {?ELEMS_DENSE, Items} -> dense_gap(Items, Idx, End, Step);
        {?ELEMS_SHIFTED, By, Items} -> dense_gap(Items, Idx + By, End + By, Step) - By;
        {?ELEMS_SPARSE, M} -> sparse_gap(M, Idx, End, Step, map_size(M))
    end,
    {From, Count} = case Step of
        1 -> {Idx, Next - Idx};
        -1 -> {Next + 1, Idx - Next}
    end,
    case Count > 0 andalso arc_rt_array_ffi:index_range_plain(St, Props, Proto, From, Count) of
        true -> Next;
        false -> Idx
    end.

dense_gap(Items, Idx, End, Step) ->
    Last = ?ITEM_COUNT(Items) - 1,
    if
        Idx =< Last -> dense_gap_end(Items, Idx, End, Step);
        Step =:= 1; End >= Last -> End;
        true -> dense_gap_end(Items, Last, End, Step)
    end.

dense_gap_end(_, End, End, _) -> End;
dense_gap_end(Items, Idx, End, Step) ->
    case arc_tree_array_ffi:get_or_hole(Idx, Items) of
        ?ELEMS_HOLE -> dense_gap_end(Items, Idx + Step, End, Step);
        _ -> Idx
    end.

%% once the gap is wider than there are elements it is quicker to look at all of those
sparse_gap(_, End, End, _, _) -> End;
sparse_gap(M, Idx, _, _, _) when is_map_key(Idx, M) -> Idx;
sparse_gap(M, Idx, End, 1, 0) ->
    maps:fold(fun(I, _, Next) when I >= Idx, I < Next -> I; (_, _, Next) -> Next end, End, M);
sparse_gap(M, Idx, End, -1, 0) ->
    maps:fold(fun(I, _, Next) when I =< Idx, I > Next -> I; (_, _, Next) -> Next end, End, M);
sparse_gap(M, Idx, End, Step, Left) -> sparse_gap(M, Idx + Step, End, Step, Left - 1).

%% whether nothing from Proto up has the index, for all anyone could tell
lacks_index(St, Proto, Idx) ->
    Idx =< ?MAX_ARRAY_INDEX andalso chain_lacks_index(element(?AGENT_CELLS, St), Proto, Idx, ?MAX_PROTO_HOPS).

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
                                    keyed -> [V, Idx];
                                    like -> [V, Idx];
                                    _ -> [V, Idx, Obj]
                                end),
            case How of
                {to, Kind} when ?IS_NUM(R), element(1, Kind) =:= num_kind ->
                    walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                {to, Kind} ->
                    {N, St2} = 'arc@rt@builtins@typed_array':converted_value(St1, Kind, R),
                    walked(St2, Obj, Idx, End, Step, How, Call, [N | Acc], K, Run, Cells, Cell);
                map -> walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                from -> walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                like -> walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                reduce -> walked(St1, Obj, Idx, End, Step, How, Call, R, K, Run, Cells, Cell);
                each -> walked(St1, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell);
                keyed ->
                    walked(St1, Obj, Idx, End, Step, How, Call, [V, R | Acc], K, Run, Cells, Cell);
                flat ->
                    case flattened(St1, R, Acc) of
                        miss -> {left, R, Acc, Idx, St1};
                        Acc1 ->
                            walked(St1, Obj, Idx, End, Step, How, Call, Acc1, K, Run, Cells, Cell)
                    end;
                _ ->
                    Truth = if
                        is_boolean(R) -> R;
                        true -> arc_rt_val_ffi:to_boolean(R)
                    end,
                    case Truth of
                        true when How =:= filter ->
                            walked(St1, Obj, Idx, End, Step, How, Call, [V | Acc], K, Run, Cells,
                                   Cell);
                        true when How =:= find; How =:= present -> {Idx, {found, V, Idx}, St1};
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
        Now when ?IS_TYPED_ARRAY(Cell) ->
            walk_on(St, Obj, Idx + Step, End, Step, How, Call, Acc, Now);
        Now ->
            case arena_get(Obj, Now) of
                Cell ->
                    walk(St, Obj, Idx + Step, End, Step, How, Call, Acc, K + Step, Run, Now, Cell);
                _ -> walk(St, Obj, Idx + Step, End, Step, How, Call, Acc)
            end
    end.

%% a callback that wrote once may well do so each time, so this takes one element only
walk_on(St, Obj, Idx, End, Step, How, Call, Acc, Cells) when Idx =/= End ->
    case arena_get(Obj, Cells) of
        Cell when ?IS_TYPED_ARRAY(Cell) ->
            View = case Cell of
                {?STYPEDARRAY_TAG, _, _, _, _, _} -> Cell;
                _ -> element(?SOBJECT_KIND, Cell)
            end,
            case arc_rt_buffer_ffi:number_at(Cells, View, Idx) of
                miss -> {Idx, Acc, St};
                V -> walk(St, Obj, Idx, End, Step, How, Call, Acc, 1, {V}, Cells, Cell)
            end;
        _ -> walk(St, Obj, Idx, End, Step, How, Call, Acc)
    end;
walk_on(St, _, Idx, _, _, _, _, Acc, _) -> {Idx, Acc, St}.

%% Acc with V, or with all that V holds when that is an array
flattened(St, V, [Count | Values]) when ?IS_HANDLE(V) ->
    case arena_get(V, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, {A}, _} when A =/= ?ELEMS_HOLE -> [Count + 1, A | Values];
        {?SARRAY_TAG, {A, B}, _} when A =/= ?ELEMS_HOLE, B =/= ?ELEMS_HOLE ->
            [Count + 2, B, A | Values];
        {?SARRAY_TAG, {A, B, C}, _}
          when A =/= ?ELEMS_HOLE, B =/= ?ELEMS_HOLE, C =/= ?ELEMS_HOLE ->
            [Count + 3, C, B, A | Values];
        Cell ->
            case held(Cell) of
                alone -> [Count + 1, V | Values];
                {?SOME, L} -> [Count + length(L) | lists:reverse(L, Values)];
                ?NONE -> miss
            end
    end;
flattened(_, V, [Count | Values]) -> [Count + 1, V | Values].

%% {some, what an array holds}, or alone for what is no array
held({?SARRAY_TAG, Items, _}) -> hole_free(arc_tree_array_ffi:to_list(Items));
held({?SOBJECT_TAG, Kind, _, _, _, _})
  when element(1, Kind) =:= ?ARRAYOBJ_TAG; element(1, Kind) =:= ?PROXYOBJ_TAG -> ?NONE;
held(_) -> alone.

%% All that the array Obj of Len elements holds, going into arrays up to Depth deep in it,
%% the last one first, when they are all plain and without holes
flat(St, Obj, Len, Depth) ->
    case whole(St, Obj, Len) of
        {?SOME, {?ELEMS_DENSE, Items}} ->
            case flat(arc_tree_array_ffi:to_list(Items), Depth, element(?AGENT_CELLS, St), [], 0) of
                miss -> ?NONE;
                Values -> {?SOME, Values}
            end;
        ?NONE -> ?NONE
    end.

flat(_, _, _, _, ?DEEP) -> miss;
flat(Values, 0, _, Acc, _) -> lists:reverse(Values, Acc);
flat([V | Values], Left, Cells, Acc, Depth) when ?IS_HANDLE(V) ->
    case arena_get(V, Cells) of
        {?SARRAY_TAG, {A}, _} when Left =:= 1, A =/= ?ELEMS_HOLE ->
            flat(Values, Left, Cells, [A | Acc], Depth);
        {?SARRAY_TAG, {A, B}, _} when Left =:= 1, A =/= ?ELEMS_HOLE, B =/= ?ELEMS_HOLE ->
            flat(Values, Left, Cells, [B, A | Acc], Depth);
        {?SARRAY_TAG, {A, B, C}, _}
          when Left =:= 1, A =/= ?ELEMS_HOLE, B =/= ?ELEMS_HOLE, C =/= ?ELEMS_HOLE ->
            flat(Values, Left, Cells, [C, B, A | Acc], Depth);
        Cell ->
            case held(Cell) of
                alone -> flat(Values, Left, Cells, [V | Acc], Depth);
                {?SOME, L} ->
                    case flat(L, Left - 1, Cells, Acc, Depth + 1) of
                        miss -> miss;
                        Acc1 -> flat(Values, Left, Cells, Acc1, Depth)
                    end;
                ?NONE -> miss
            end
    end;
flat([V | Values], Left, Cells, Acc, Depth) -> flat(Values, Left, Cells, [V | Acc], Depth);
flat([], _, _, Acc, _) -> Acc.

run_at(Idx, {?ELEMS_DENSE, Slots}) -> arc_tree_array_ffi:run_at(Idx, Slots);
run_at(Idx, {?ELEMS_SHIFTED, Offset, Slots}) when is_integer(Offset) ->
    case arc_tree_array_ffi:run_at(Idx + Offset, Slots) of
        {Base, Run} -> {Base - Offset, Run};
        none -> none
    end;
run_at(Idx, {?ELEMS_SPARSE, M}) when is_map_key(Idx, M) -> {Idx, {map_get(Idx, M)}};
run_at(_, _) -> none.

%% An array of the Cell, without holes, that begins after some empty slots, put back to begin
%% with the first for whoever goes through all of it: {its items, agent}, or none
settled(St, Id, {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_SHIFTED, Off, A}, true})
  when Props =:= #{}, ?IS_HANDLE(Id) ->
    case arc_tree_array_ffi:range_list(A, Off, Len) of
        {?SOME, Values} ->
            Items = arc_tree_array_ffi:from_list(Values),
            Cells = arc_rt_arena_ffi:set(Id, {?SARRAY_TAG, Items, Proto},
                                         element(?AGENT_CELLS, St)),
            {Items, ?SET_AGENT(?AGENT_CELLS, St, Cells)};
        ?NONE -> none
    end;
settled(_, _, _) -> none.

%% the elements of an array of length Len without holes, for an array of its own to start
%% with. Nobody could tell them from a copy
whole(St, Id, Len) when ?IS_HANDLE(Id) ->
    Items = case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Slots, _} -> Slots;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, {?ELEMS_DENSE, Slots}, _} -> Slots;
        _ -> {}
    end,
    case ?ITEM_COUNT(Items) =:= Len andalso arc_tree_array_ffi:is_whole(Items) of
        true -> {?SOME, {?ELEMS_DENSE, Items}};
        false -> ?NONE
    end;
whole(_, _, _) -> ?NONE.

plain_items(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_store_ffi:opened(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St))) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, Els, _} -> dense_prefix(Els, Len);
        _ -> ?NONE
    end;
plain_items(_, _) -> ?NONE.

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
        {?SARRAY_TAG, Items, Proto} ->
            listed(St, #{}, Proto, arc_tree_array_ffi:to_list(Items), ?ITEM_COUNT(Items));
        {?SARGUMENTS_TAG, Items, _, _} -> {?SOME, arc_tree_array_ffi:to_list(Items)};
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, Items}, _} ->
            listed(St, Props, Proto, arc_tree_array_ffi:to_list(Items), Len);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_SHIFTED, Off, Items}, _} ->
            listed(St, Props, Proto, arc_tree_array_ffi:list_from(Off, Items), Len);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, 0}, _, _, _, _} -> {?SOME, []};
        _ -> ?NONE
    end;
arg_list(_, _) -> ?NONE.

%% Values for the first Len indices, where a gap among them or after them reads as undefined
listed(St, Props, Proto, Values, Len) ->
    Gap = Len - length(Values),
    case Gap > 0 orelse lists:member(?ELEMS_HOLE, Values) of
        false -> {?SOME, Values};
        true ->
            case Gap < ?MANY_IN_A_GAP
                 andalso arc_rt_array_ffi:index_range_plain(St, Props, Proto, 0, Len) of
                true -> {?SOME, read_out(Values) ++ lists:duplicate(max(Gap, 0), undefined)};
                false -> ?NONE
            end
    end.

read_out(Values) ->
    case lists:member(?ELEMS_HOLE, Values) of
        true -> [if V =:= ?ELEMS_HOLE -> undefined; true -> V end || V <- Values];
        false -> Values
    end.

dense_prefix(_, 0) -> {?SOME, []};
dense_prefix({?ELEMS_DENSE, A}, Len) when Len > 0 ->
    case arc_tree_array_ffi:size(A) of
        Len -> hole_free(arc_tree_array_ffi:to_list(A));
        Size when Size > Len ->
            hole_free(lists:sublist(arc_tree_array_ffi:to_list(A), Len));
        _ -> ?NONE
    end;
dense_prefix({?ELEMS_SHIFTED, Off, A}, Len) -> arc_tree_array_ffi:range_list(A, Off, Len);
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
