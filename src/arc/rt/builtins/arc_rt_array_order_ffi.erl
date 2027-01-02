%% sort and toSorted of a plain array without gaps and without undefined
-module(arc_rt_array_order_ffi).
-export([by_default/3, sortable/1, arranged/6, with_items/5]).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_arena.hrl").

-define(TREE, arc_tree_array_ffi).
-define(MOST_ITEMS, 10000000).

%% the value, and the agent after it, or miss where elements have to be turned into text
by_default(St, Which, Obj) when ?IS_HANDLE(Obj) ->
    Cell = arena_get(Obj, element(?AGENT_CELLS, St)),
    case sortable(Cell) of
        false -> miss;
        Values ->
            case arc_rt_sorting_ffi:plain(Values) of
                {sorted, Sorted} -> arranged(Which, St, Obj, length(Values), Cell, Sorted);
                {unsorted, _} -> miss
            end
    end.

%% what has to be put in order, or false where some are left out of that
sortable({?SARRAY_TAG, Items, _}) ->
    ?ITEM_COUNT(Items) =< ?MOST_ITEMS andalso there(?TREE:to_list(Items));
sortable({?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, {?ELEMS_DENSE, Items}, true}) ->
    ?ITEM_COUNT(Items) =:= Len andalso Len =< ?MOST_ITEMS andalso there(?TREE:to_list(Items));
sortable(_) -> false.

there(Values) -> all_there(Values) andalso Values.

all_there([V | Vs]) when V =/= ?ELEMS_HOLE, V =/= undefined -> all_there(Vs);
all_there(Rest) -> Rest =:= [].

%% Obj was Cell when Values were taken out of it
arranged(array_prototype_to_sorted = Which, St, Obj, _, Cell, Values) ->
    with_items(Which, St, Obj, Cell, ?TREE:from_list(Values));
arranged(array_prototype_sort = Which, St, Obj, Len, Cell, Values) ->
    case arena_get(Obj, element(?AGENT_CELLS, St)) of
        Cell -> with_items(Which, St, Obj, Cell, ?TREE:from_list(Values));
        _ -> {Obj, 'arc@rt@builtins@array_sort':write_sort_result(St, Obj, Values, Len, 0)}
    end.

%% the same where Obj is still Cell, and the items are in order in a tree array
with_items(array_prototype_to_sorted, St, _, _, Items) ->
    Proto = element(?BUILTINPAIR_AS_PROTO, element(?REALM_ARRAY, element(?AGENT_REALM, St))),
    arc_rt_store_ffi:cell_new(St, {?SARRAY_TAG, Items, Proto});
with_items(array_prototype_sort, St, Obj, Cell, Items) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cell1 = case Cell of
        {?SARRAY_TAG, _, Proto} -> {?SARRAY_TAG, Items, Proto};
        {?SOBJECT_TAG, Kind, Proto, Props, _, Ext} ->
            {?SOBJECT_TAG, Kind, Proto, Props, {?ELEMS_DENSE, Items}, Ext}
    end,
    Cells = arc_rt_arena_ffi:set(Obj, Cell1, element(?AGENT_CELLS, St)),
    {Obj, setelement(?AGENT_CELLS, St, Cells)}.
