%% The array methods that take a function, for a plain array and a function that was
%% compiled ahead of time. All that a method would look up before it starts, one thing after
%% the other, can only come out one way for these
-module(arc_rt_array_callbacks_ffi).
-export([call/4]).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_arena.hrl").

-define(ARRAY, 'arc@rt@builtins@array').
-define(MOST_ROUNDS, 10000000).
-define(CELL_AT(St, Id), (arena_get(Id, element(?AGENT_CELLS, St)))).

%% the value, and the agent after it, or miss before anything was called
call(St, Which, Obj, [Fn | More])
  when ?IS_HANDLE(Obj), ?IS_HANDLE(Fn), tuple_size(St) =:= ?AGENT_SIZE ->
    {Len, Proto} = case ?CELL_AT(St, Obj) of
        {?SARRAY_TAG, Items, P} -> {?ITEM_COUNT(Items), P};
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, P, Props, {?ELEMS_DENSE, _}, _}
          when not is_map_key(?KEY_ID(?CONSTRUCTOR_KEY), Props) ->
            {Length, P};
        _ -> {none, none}
    end,
    case ?CELL_AT(St, Fn) of
        {?SOBJECT_TAG, Kind, _, _, _, _} when Len =< ?MOST_ROUNDS ->
            ?COUNTED(St, St1, over(Which, St1, Obj, Len, Proto, Fn, Kind, More));
        _ -> miss
    end;
call(St, Which, Obj, [])
  when ?IS_HANDLE(Obj), Which =:= array_prototype_sort;
       ?IS_HANDLE(Obj), Which =:= array_prototype_to_sorted ->
    arc_rt_array_order_ffi:by_default(St, Which, Obj);
call(_, _, _, _) -> miss.

over(array_prototype_for_each, St, Obj, Len, _, Fn, Kind, More) ->
    case prepared(St, Fn, Kind, More) of
        ?NONE -> miss;
        {?SOME, Call} -> {undefined, ?ARRAY:array_for_each_loop(St, Obj, 0, Len, Call)}
    end;
over(array_prototype_map, St, Obj, Len, Proto, Fn, Kind, More) ->
    case arc_rt_plain_array_ffi:species(St, Proto) of
        no -> miss;
        St1 ->
            case prepared(St1, Fn, Kind, More) of
                ?NONE -> miss;
                {?SOME, Call} ->
                    {Els, St2} = ?ARRAY:map_dense(St1, Obj, 0, Len, Call, []),
                    ?ARRAY:finish_array(St2, Els, Len)
            end
    end;
over(array_prototype_filter, St, Obj, Len, Proto, Fn, Kind, More) ->
    case arc_rt_plain_array_ffi:species(St, Proto) of
        no -> miss;
        St1 ->
            case prepared(St1, Fn, Kind, More) of
                ?NONE -> miss;
                {?SOME, Call} ->
                    {Kept, St2} = ?ARRAY:array_filter_loop(St1, Obj, 0, Len, Call, []),
                    Items = arc_tree_array_ffi:from_list(lists:reverse(Kept)),
                    arc_rt_store_ffi:cell_new(St2, {?SARRAY_TAG, Items, Proto})
            end
    end;
over(array_prototype_reduce, St, Obj, Len, _, Fn, Kind, More) ->
    Start = case More of
        [Init | _] -> {0, Init};
        [] when Len > 0 ->
            case arc_rt_elements_ffi:own_element(St, Obj, 0) of
                {hit, First} -> {1, First};
                miss -> none
            end;
        [] -> none
    end,
    case Start =/= none andalso prepared(St, Fn, Kind, []) of
        {?SOME, Call} ->
            {From, Made} = Start,
            ?ARRAY:reduce_directed_loop(St, Obj, From, Len, Call, Made, 1, ?MOST_ROUNDS);
        _ -> miss
    end;
over(array_prototype_some, St, Obj, Len, _, Fn, Kind, More) ->
    case first(St, Obj, Len, Fn, Kind, More, skip_holes, true) of
        miss -> miss;
        {Found, St1} -> {Found =/= not_found, St1}
    end;
over(array_prototype_every, St, Obj, Len, _, Fn, Kind, More) ->
    case first(St, Obj, Len, Fn, Kind, More, skip_holes, false) of
        miss -> miss;
        {Found, St1} -> {Found =:= not_found, St1}
    end;
over(array_prototype_find, St, Obj, Len, _, Fn, Kind, More) ->
    case first(St, Obj, Len, Fn, Kind, More, visit_holes, true) of
        {{found, V, _}, St1} -> {V, St1};
        {not_found, St1} -> {undefined, St1};
        miss -> miss
    end;
over(array_prototype_find_index, St, Obj, Len, _, Fn, Kind, More) ->
    case first(St, Obj, Len, Fn, Kind, More, visit_holes, true) of
        {{found, _, Idx}, St1} -> {Idx, St1};
        {not_found, St1} -> {-1, St1};
        miss -> miss
    end;
over(Which, St, Obj, Len, _, Fn, Kind, _)
  when element(1, Kind) =:= ?COMPILEDFN_TAG,
       (Which =:= array_prototype_sort orelse Which =:= array_prototype_to_sorted) ->
    Cell = ?CELL_AT(St, Obj),
    case arc_rt_array_order_ffi:sortable(Cell) of
        [_, _ | _] = Values ->
            {Sorted, St1} = 'arc@rt@builtins@sorting':by_calls(St, Values, Fn),
            arc_rt_array_order_ffi:arranged(Which, St1, Obj, Len, Cell, Sorted);
        _ -> miss
    end;
over(_, _, _, _, _, _, _, _) -> miss.

%% for the callback's `this` there is what comes behind it
prepared(St, Fn, Kind, More) ->
    This = case More of
        [V | _] -> V;
        [] -> undefined
    end,
    arc_rt_call_ic_ffi:prepare_compiled_call(St, Fn, Kind, This).

first(St, Obj, Len, Fn, Kind, More, Holes, Wanted) ->
    case prepared(St, Fn, Kind, More) of
        ?NONE -> miss;
        {?SOME, Call} ->
            ?ARRAY:iterate_array_loop(St, Obj, 0, Len, 1, ?MOST_ROUNDS, Call, Holes, Wanted)
    end.
