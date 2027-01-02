%% The methods that call a function for each element of an array, a map or a set, for a
%% plain array and a function that runs as bytecode. What the method itself would look up
%% first, one thing after the other, can only come out one way for these
-module(arc_interp_each_ffi).
-export([call/5, entries/4, each/9, listed/5, length_alone/3, prepared/3]).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").
-include("arc_interp_thread.hrl").
-compile({inline, [length_of/1, called/8, through/8, went/5, back/3, still/3, framed/2]}).

-define(ARRAY, 'arc@rt@builtins@array').
-define(ARRAY_FROM, 'arc@rt@builtins@array_from').
-define(ELEMENTS, arc_rt_elements_ffi).
-define(MOST_ROUNDS, 10000000).
%% between two stretches of a long array it may collect what the calls left behind
-define(STRETCH, 256).
%% in a plain array and in any other
-define(ARRAY_PROTO, 3).
%% a value becomes the same number for each kind of typed array, before it is cut to size
-define(ANY_NUMBERS, {num_kind, float64_kind}).
-define(CONVERTED(A, V),
        'arc@rt@builtins@typed_array':converted_value(A, ?ANY_NUMBERS, V)).
%% how many elements of a typed array it takes at a time
-define(NUMBERS_AHEAD, 16).
%% in a typed array without other properties
-define(VIEW_BUFFER, 2).
-define(VIEW_LENGTH, 5).
%% after so many calls a function is past its draft
-define(DRAFT_CALLS, 9).
%% more numbers than this are sorted outside the heap
-define(LONG_SORT, 32768).

%% what all the calls have in common
-record(calls, {obj, fn, this, env, home, entry, start, code, frame, depth, frames,
                due}).
%% a part of the array whose elements sit side by side. They are still those of the array
%% while the heap is cells, or else while the array is cell. With any it is one element, and
%% cell is where to stop
-record(run, {cells, cell}).
%% what calls give makes a list, that of a long array a part at a time
-define(MAKES_A_LIST(How),
        (How =:= map orelse How =:= filter orelse How =:= flat orelse How =:= from
         orelse How =:= like)).

call(array_from = Which, A, Token, This, [Obj, Fn | More] = Args)
  when ?IS_HANDLE(Obj), ?IS_HANDLE(Fn) ->
    Arrays = element(?REALM_ARRAY, A#agent.realm),
    Cell = arena_get(Obj, ?CELLS(A)),
    Len = case length_of(Cell) of
        none when element(1, Cell) =:= ?STYPEDARRAY_TAG -> element(?VIEW_LENGTH, Cell);
        none -> length_alone(A, Obj, Cell);
        Length -> Length
    end,
    case element(?BUILTINPAIR_CONSTRUCTOR, Arrays) of
        This when is_integer(Len) ->
            called(Which, A, Obj, Len, Cell, Fn, More, {Token, This, Args});
        _ -> generally(A, Token, This, Args)
    end;
call(Which, A, Token, This, [Fn | More] = Args) when ?IS_HANDLE(This), ?IS_HANDLE(Fn) ->
    Cell = arena_get(This, ?CELLS(A)),
    called(Which, A, This, length_of(Cell), Cell, Fn, More, {Token, This, Args});
call(Which, A, Token, This, [])
  when ?IS_HANDLE(This), (Which =:= array_prototype_sort orelse Which =:= array_prototype_to_sorted) ->
    case arc_rt_array_order_ffi:by_default(A, Which, This) of
        miss -> generally(A, Token, This, []);
        Done -> Done
    end;
call(_, A, Token, This, Args) -> generally(A, Token, This, Args).

generally(A, Token, This, Args) -> 'arc@rt@builtins':dispatch_native(A, Token, This, Args).

length_of({?SARRAY_TAG, Items, _}) -> ?ITEM_COUNT(Items);
%% one with names of its own, with more length than elements, or that begins after some
%% empty slots
length_of({?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, _, Props, Els, _})
  when ?IS_DENSE(Els), not is_map_key(?KEY_ID(?CONSTRUCTOR_KEY), Props) ->
    Length;
length_of(_) -> none.

%% whether that is a typed array of Len numbers
is_view_of(A, {?STYPEDARRAY_TAG, _, _, _, Len, _} = View, Len) ->
    arc_rt_buffer_ffi:is_in_bounds(?CELLS(A), View);
is_view_of(_, _, _) -> false.

%% the length of a plain object that can't be gone through any other way, and where nothing
%% but Object.prototype could have elements for it
length_alone(A, Obj, Cell) when ?IS_SHAPED(Cell) ->
    case ?SHAPED_PROTO(Cell) =:= ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, A#agent.realm)
         andalso arc_rt_obj_ffi:get_symbol_data(A, Obj, ?SYMBOL_ITERATOR) of
        undefined ->
            case arc_rt_obj_ffi:get_named_data(A, Obj, ?LENGTH_KEY) of
                Len when ?IS_INT(Len), Len >= 0 -> Len;
                _ -> none
            end;
        _ -> none
    end;
length_alone(_, _, _) -> none.

called(Which, A, Obj, Len, Cell, Fn, More, {Token, This, Args}) ->
    case arc_interp_thread_calls_ffi:closure_in(arena_get(Fn, ?CELLS(A))) of
        #s_closure{} = Closure when Len =< ?MOST_ROUNDS ->
            try over(Which, A, Obj, Len, Cell, {Fn, Closure}, More) of
                miss -> generally(A, Token, This, Args);
                Done -> Done
            catch
                error:?JS_THROW(A1, Thrown) ->
                    erlang:error(
                      ?JS_THROW(A1#agent{gc_at = ?DUE_AFTER(A#agent.gc_at, A1)}, Thrown))
            end;
        _ -> generally(A, Token, This, Args)
    end.

%% going over it ends early at a hole, or where the program changed the array on the way,
%% and the method itself goes on from there
over(array_prototype_for_each, A, Obj, Len, Cell, Fn, More) ->
    This = this(More),
    case each(each, 0, Len, undefined, A, Obj, Cell, Fn, This) of
        {Len, _, A1} -> {undefined, A1};
        {Idx, _, A1} ->
            Call = prepared(A1, Fn, This),
            {undefined, ?ARRAY:array_for_each_loop(A1, Obj, Idx, Len, Call)}
    end;
over(array_prototype_map, A, Obj, Len, Cell, Fn, More) ->
    Proto = element(?ARRAY_PROTO, Cell),
    case arc_rt_plain_array_ffi:species(A, Proto) of
        no -> miss;
        A0 ->
            This = this(More),
            case each(map, 0, Len, [], A0, Obj, Cell, Fn, This) of
                {Len, Made, A1} -> array_of(A1, Made, Proto);
                {Idx, Made, A1} ->
                    Call = prepared(A1, Fn, This),
                    {Els, A2} = ?ARRAY:map_dense(A1, Obj, Idx, Len, Call, from_the_end(Made)),
                    ?ARRAY:finish_array(A2, Els, Len)
            end
    end;
over(array_prototype_filter, A, Obj, Len, Cell, Fn, More) ->
    Proto = element(?ARRAY_PROTO, Cell),
    case arc_rt_plain_array_ffi:species(A, Proto) of
        no -> miss;
        A0 ->
            This = this(More),
            case each(filter, 0, Len, [], A0, Obj, Cell, Fn, This) of
                {Len, Kept, A1} -> array_of(A1, Kept, Proto);
                {Idx, Kept, A1} ->
                    Call = prepared(A1, Fn, This),
                    {Kept1, A2} =
                        ?ARRAY:array_filter_loop(A1, Obj, Idx, Len, Call, from_the_end(Kept)),
                    array_of(A2, Kept1, Proto)
            end
    end;
over(array_prototype_flat_map, A, Obj, Len, Cell, Fn, More) ->
    Proto = element(?ARRAY_PROTO, Cell),
    case arc_rt_plain_array_ffi:species(A, Proto) of
        no -> miss;
        A0 ->
            This = this(More),
            case each(flat, 0, Len, [], A0, Obj, Cell, Fn, This) of
                {Len, Made, A1} -> array_of(A1, Made, Proto);
                {Idx, Made, A1} ->
                    Call = prepared(A1, Fn, This),
                    {Made1, A2} =
                        ?ARRAY:array_flat_map_loop(A1, Obj, Idx, Len, Call, from_the_end(Made), 0,
                                                   'arc@rt@gc':watch(A1)),
                    array_of(A2, Made1, Proto)
            end
    end;
over(array_from, A, Obj, Len, Cell, Fn, More) when ?IS_SHAPED(Cell) ->
    This = this(More),
    case each(like, 0, Len, [], A, Obj, Cell, Fn, This) of
        {Len, Made, A1} -> array_of(A1, Made, arrays_proto(A1));
        {Idx, Made, A1} ->
            Call = prepared(A1, Fn, This),
            ?ARRAY_FROM:from_like_on(A1, Obj, Idx, Len, Call, from_the_end(Made))
    end;
over(array_from, A, Obj, Len, Cell, Fn, More) ->
    case arc_rt_lang_ffi:array_iter_start(A, Obj) of
        {{?ARC_ITER, Obj, 0, _, ?VIEW_VALUES} = Walk, A0} ->
            This = this(More),
            {Idx, Made, A1} = each(from, 0, Len, [], A0, Obj, Cell, Fn, This),
            Now = arena_get(Obj, ?CELLS(A1)),
            case length_of(Now) =:= Idx orelse is_view_of(A1, Now, Idx) of
                true -> array_of(A1, Made, arrays_proto(A1));
                false ->
                    Call = prepared(A1, Fn, This),
                    ?ARRAY_FROM:from_walk_on(A1, setelement(3, Walk, Idx), Idx, Call,
                                             from_the_end(Made))
            end;
        _ -> miss
    end;
over(array_prototype_reduce, A, Obj, Len, Cell, Fn, [Init | _]) ->
    reduce(0, Len, Init, A, Obj, Cell, Fn);
over(array_prototype_reduce, A, Obj, Len, Cell, Fn, []) ->
    case Len > 0 andalso ?ELEMENTS:own_element(A, Obj, 0) of
        {hit, First} -> reduce(1, Len, First, A, Obj, Cell, Fn);
        _ -> miss
    end;
over(array_prototype_some, A, Obj, Len, Cell, Fn, More) ->
    {Found, A1} = found(true, A, Obj, Len, Cell, Fn, More, skip_holes),
    {Found =/= not_found, A1};
over(array_prototype_every, A, Obj, Len, Cell, Fn, More) ->
    {Found, A1} = found(false, A, Obj, Len, Cell, Fn, More, skip_holes),
    {Found =:= not_found, A1};
over(array_prototype_find, A, Obj, Len, Cell, Fn, More) ->
    case found(true, A, Obj, Len, Cell, Fn, More, visit_holes) of
        {{found, V, _}, A1} -> {V, A1};
        {not_found, A1} -> {undefined, A1}
    end;
over(array_prototype_find_index, A, Obj, Len, Cell, Fn, More) ->
    case found(true, A, Obj, Len, Cell, Fn, More, visit_holes) of
        {{found, _, Idx}, A1} -> {Idx, A1};
        {not_found, A1} -> {-1, A1}
    end;
over(Which, A, Obj, Len, Cell, {_, Closure} = Fn, _)
  when Which =:= array_prototype_sort; Which =:= array_prototype_to_sorted ->
    case Len > ?LONG_SORT andalso long_numbers(A, Closure, Cell) of
        false -> sorted(Which, A, Obj, Len, Cell, Fn);
        InOrder -> arc_rt_array_order_ffi:with_items(Which, A, Obj, Cell, InOrder)
    end.

long_numbers(A, Closure, {?SARRAY_TAG, Items, _}) ->
    arc_interp_sort_ffi:numbers_by(A, Closure, Items);
long_numbers(_, _, _) -> false.

sorted(Which, A, Obj, Len, Cell, {_, Closure} = Fn) ->
    case arc_rt_array_order_ffi:sortable(Cell) of
        false -> miss;
        [_, _ | _] = Values ->
            {Sorted, A1} = case arc_interp_sort_ffi:by(A, Closure, Values) of
                {?SOME, InOrder} -> {InOrder, A};
                ?NONE -> compared(A, Values, Len, Fn)
            end,
            arc_rt_array_order_ffi:arranged(Which, A1, Obj, Len, Cell, Sorted);
        Values -> arc_rt_array_order_ffi:arranged(Which, A, Obj, Len, Cell, Values)
    end.

this([V | _]) -> V;
this([]) -> undefined.

arrays_proto(#agent{realm = Realm}) -> ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, Realm).

prepared(A, {Fn, _}, This) ->
    arc_interp_thread_calls_ffi:prepare_call(A, Fn, arena_get(Fn, ?CELLS(A)), This).

reduce(From, Len, Init, A, Obj, Cell, Fn) ->
    case each(reduce, From, Len, Init, A, Obj, Cell, Fn, undefined) of
        {Len, Made, A1} -> {Made, A1};
        {Idx, Made, A1} ->
            Call = prepared(A1, Fn, undefined),
            ?ARRAY:reduce_directed_loop(A1, Obj, Idx, Len, Call, Made, 1, ?MOST_ROUNDS)
    end.

found(Wanted, A, Obj, Len, Cell, Fn, More, Holes) ->
    This = this(More),
    How = case Holes of
        visit_holes -> find;
        skip_holes -> until
    end,
    case each(How, 0, Len, Wanted, A, Obj, Cell, Fn, This) of
        {Len, _, A1} -> {not_found, A1};
        {Idx, _, A1} ->
            Call = prepared(A1, Fn, This),
            ?ARRAY:iterate_array_loop(A1, Obj, Idx, Len, 1, ?MOST_ROUNDS, Call, Holes, Wanted);
        {found, V, Idx, A1} -> {{found, V, Idx}, A1}
    end.

%% of a list that was made from the end, or of leaves
array_of(A, Made, Proto) ->
    Items = case Made of
        {_, _, _} -> arc_tree_array_ffi:whole(Made);
        _ -> arc_tree_array_ffi:from_list(lists:reverse(Made))
    end,
    arc_rt_store_ffi:cell_new(A, {?SARRAY_TAG, Items, Proto}).

from_the_end({Rest, _, Leaves}) ->
    lists:reverse(Rest, lists:append([lists:reverse(tuple_to_list(Leaf)) || Leaf <- Leaves]));
from_the_end(Made) -> Made.

%% calls Fn on each element from Idx on, and answers with how far it got, what was made
%% of the results and the agent. What the calls make is How, and for until and find, Acc
%% is the truth of a result that ends it. Only find calls Fn for a hole too. For a typed
%% array there are numbers and numbers_like, which convert each result, and chosen, a filter
%% whose elements are never objects
each(_, End, End, Acc, A, _, _, _, _) -> {End, Acc, A};
each(How, Idx, End, Acc, A, Obj, Cell, Fn, This) ->
    case calls(A, Obj, Fn, This) of
        #calls{code = C} = Calls when element(?TABLE_DRAFT, C), End - Idx > ?DRAFT_CALLS ->
            Stop = Idx + ?DRAFT_CALLS,
            case runs(How, Idx, Stop, Acc, A, Calls, ?CELLS(A), Cell) of
                {Stop, Acc1, A1} -> each(How, Stop, End, Acc1, A1, looked_up(A1, Calls));
                Stopped -> Stopped
            end;
        #calls{} = Calls when End - Idx =< ?STRETCH ->
            runs(How, Idx, End, Acc, A, Calls, ?CELLS(A), Cell);
        #calls{} = Calls -> each(How, Idx, End, Acc, A, Calls);
        not_yet -> first(How, Idx, End, Acc, A, Obj, Fn, This);
        miss -> {Idx, Acc, A}
    end.

each(How, Idx, End, Acc, A, Calls) when End - Idx =< ?STRETCH ->
    runs(How, Idx, End, Acc, A, Calls);
each(How, Idx, End, Acc, A, Calls) when ?MAKES_A_LIST(How) ->
    Made = arc_tree_array_ffi:with_more(lists:reverse(Acc), arc_tree_array_ffi:nothing_yet()),
    stretched(How, Idx, End, Made, A, Calls, element(2, Made) div 16, 'arc@rt@gc':watch(A));
each(How, Idx, End, Acc, A, Calls) ->
    stretches(How, Idx, End, Acc, A, Calls, 0, 'arc@rt@gc':watch(A)).

%% a function gets its code to run when it is called for the first time, and only keeps it
%% if there is going to be another
first(How, Idx, End, Acc, A, Obj, {H, _} = Fn, This) ->
    Call = prepared(A, Fn, This),
    Next = Idx + 1,
    case first_call(How, A, Obj, Idx, Next, Call, Acc) of
        {Next, Acc1, A1} when Next < End ->
            {Fn1, A2} = settled(A1, H),
            case calls(A2, Obj, Fn1, This) of
                #calls{} ->
                    each(How, Next, End, Acc1, A2, Obj, arena_get(Obj, ?CELLS(A2)), Fn1, This);
                _ -> {Next, Acc1, A2}
            end;
        Stopped -> Stopped
    end.

first_call(map, A, Obj, Idx, Next, Call, Acc) -> ?ELEMENTS:map(A, Obj, Idx, Next, Call, Acc);
first_call(numbers, A, Obj, Idx, Next, Call, Acc) ->
    ?ELEMENTS:map_to(A, Obj, Idx, Next, ?ANY_NUMBERS, Call, Acc);
first_call(How, A, Obj, Idx, Next, Call, Acc) when How =:= filter; How =:= chosen ->
    ?ELEMENTS:filter(A, Obj, Idx, Next, Call, Acc);
first_call(flat, A, Obj, Idx, Next, Call, Acc) ->
    case ?ELEMENTS:flat_map(A, Obj, Idx, Next, Call, 0, Acc) of
        {flat_mapped, Idx1, ?NONE, _, Acc1, A1} -> {Idx1, Acc1, A1};
        {flat_mapped, Idx, {?SOME, V}, _, Acc1, A1} ->
            {Acc2, A2} = spread_out(A1, V, Acc1),
            {Next, Acc2, A2}
    end;
first_call(like, A, Obj, Idx, Next, Call, Acc) ->
    ?ELEMENTS:from_like(A, Obj, Idx, Next, Call, Acc);
first_call(numbers_like, A, Obj, Idx, Next, Call, Acc) ->
    Converting = arc_rt_typed_elements_ffi:converting(Call, ?ANY_NUMBERS),
    ?ELEMENTS:from_like(A, Obj, Idx, Next, Converting, Acc);
first_call(from, A, Obj, Idx, Next, Call, Acc) ->
    try ?ELEMENTS:from_like(A, Obj, Idx, Next, Call, Acc)
    catch error:?JS_THROW(A1, Thrown) -> stopped(A1, Thrown, Obj, Idx)
    end;
first_call(reduce, A, Obj, Idx, Next, Call, Acc) ->
    ?ELEMENTS:reduce(A, Obj, Idx, Next, 1, Call, Acc);
first_call(each, A, Obj, Idx, Next, Call, Acc) ->
    {Idx1, A1} = ?ELEMENTS:each(A, Obj, Idx, Next, Call),
    {Idx1, Acc, A1};
first_call(until, A, Obj, Idx, Next, Call, Wanted) ->
    case ?ELEMENTS:until(A, Obj, Idx, Next, 1, Call, Wanted) of
        {_, {found, V, At}, A1} -> {found, V, At, A1};
        {Idx1, not_found, A1} -> {Idx1, Wanted, A1}
    end;
first_call(find, A, Obj, Idx, Next, Call, true) ->
    case ?ELEMENTS:find(A, Obj, Idx, Next, 1, Call, true) of
        {_, {found, V, At}, A1} -> {found, V, At, A1};
        {Idx1, not_found, A1} -> {Idx1, true, A1}
    end.

settled(A, H) ->
    case arc_interp_thread_calls_ffi:closure_in(arena_get(H, ?CELLS(A))) of
        #s_closure{template = #func_template{code = {}} = Template} = Closure
          when Template#func_template.bytecode =/= compile_self ->
            {Template1, A1} = 'arc@interp@thread':settle(A, H, Template),
            {{H, Closure#s_closure{template = Template1}}, A1};
        Closure -> {{H, Closure}, A}
    end.

%% a draft's calls end with better code in its place
looked_up(A, #calls{obj = Obj, fn = H, this = This, code = C} = Calls)
  when element(?TABLE_DRAFT, C) ->
    Closure = arc_interp_thread_calls_ffi:closure_in(arena_get(H, ?CELLS(A))),
    case calls(A, Obj, {H, Closure}, This) of
        #calls{} = Calls1 -> Calls1;
        _ -> Calls
    end;
looked_up(_, Calls) -> Calls.

calls(#agent{realm = Running, call_depth = Depth, frames = Frames, gc_at = Due} = A, Obj,
      {Fn, #s_closure{template = Template, env = Env, home_object = Home,
                      unit = #unit{realm = Realm} = Unit}},
      This) ->
    case Template#func_template.code of
        ?CODE(Takes, Entry, Start, Table)
          when element(?REALM_ID, Running) =:= Realm, is_function(Entry, 14),
               Template#func_template.bytecode =/= compile_self,
               is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
            case ?BOUND_THIS(Takes, This) of
                miss -> miss;
                This1 ->
                    Began = -1,
                    #calls{obj = Obj, fn = Fn, this = This1, env = Env, home = Home,
                           entry = Entry, start = Start, code = Table,
                           frame = ?CALLEE_FRAME(direct, Depth + 1), depth = Depth,
                           frames = Frames, due = Due}
            end;
        ?CODE(_, _, _, _) -> miss;
        _ -> not_yet
    end.

%% for a long array that they make, so that there is never a list of it all
stretched(How, Idx, End, Made, A, Calls, Count, Watch) ->
    Stop = min(End, Idx + ?STRETCH),
    {Idx1, More, A1} = runs(How, Idx, Stop, [], A, Calls),
    {Rest, Size, Leaves} = Made1 = arc_tree_array_ffi:with_more(lists:reverse(More), Made),
    if
        Idx1 =:= Stop, Stop < End ->
            %% Rest is held again each time
            Count1 = Count + 1 + (Size - element(2, Made)) div 16,
            {Watch1, A2} = arc_rt_gc_ffi:between_calls(A1, Watch, [Rest | Leaves], Count1),
            stretched(How, Stop, End, Made1, A2, Calls, Count1, Watch1);
        true -> {Idx1, Made1, A1}
    end.

stretches(How, Idx, End, Acc, A, Calls, _, _) when End - Idx =< ?STRETCH ->
    runs(How, Idx, End, Acc, A, Calls);
stretches(How, Idx, End, Acc, A, Calls, Made, Watch) ->
    Stop = Idx + ?STRETCH,
    case runs(How, Idx, Stop, Acc, A, Calls) of
        {Stop, Acc1, A1} ->
            Held = case How of
                reduce -> [Acc1];
                _ -> []
            end,
            Made1 = Made + ?STRETCH,
            {Watch1, A2} = arc_rt_gc_ffi:between_calls(A1, Watch, Held, Made1),
            stretches(How, Stop, End, Acc1, A2, Calls, Made1, Watch1);
        Stopped -> Stopped
    end.

runs(How, Idx, End, Acc, A, #calls{obj = Obj} = Calls) ->
    Cells = ?CELLS(A),
    runs(How, Idx, End, Acc, A, Calls, Cells, arena_get(Obj, Cells)).

runs(How, Idx, End, Acc, A, #calls{obj = Obj, frame = F} = Calls, Cells, Cell)
  when How =:= like; How =:= numbers_like ->
    case arc_rt_array_ffi:chain_index_range_plain(A, {?SOME, Obj}, Idx, End - Idx) of
        true ->
            {?SOME, Above} = ?SHAPED_PROTO(Cell),
            Run = #run{cells = Cells, cell = [Cell, Above | arena_get(Above, Cells)]},
            went(How, like(How, End, Idx, Run, F, Acc, A, Calls), Idx, End, Calls);
        false -> {Idx, Acc, A}
    end;
runs(How, Idx, End, Acc, A, Calls, _, {?STYPEDARRAY_TAG, _, _, _, _, _}) ->
    in_view(How, Idx, End, Acc, A, Calls);
runs(How, Idx, End, Acc, A, #calls{frame = F} = Calls, Cells, Cell) ->
    Found = case Cell of
        {?SARRAY_TAG, Items, _} -> arc_tree_array_ffi:run_at(Idx, Items);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, Els, _} when ?IS_DENSE(Els) ->
            ?ELEMENTS:run_at(Idx, Els);
        _ -> none
    end,
    case Found of
        {Base, Slots} ->
            Vs = side_by_side(Slots, Idx - Base, End - Base),
            Run = #run{cells = Cells, cell = Cell},
            went(How, through(How, Vs, Idx, Run, F, Acc, A, Calls), Idx, End, Calls);
        _ -> {Idx, Acc, A}
    end.

%% The same for a typed array, of which it reads a few numbers ahead. A call that writes to
%% its buffer is likely to do so each time, so it then takes the rest one by one
in_view(How, Idx, End, Acc, A, #calls{obj = Obj, frame = F} = Calls) ->
    Cells = ?CELLS(A),
    View = arena_get(Obj, Cells),
    case arc_rt_buffer_ffi:numbers_from(Cells, View, Idx, min(End, Idx + ?NUMBERS_AHEAD)) of
        miss -> {Idx, Acc, A};
        Vs ->
            Buffer = arena_get(element(?VIEW_BUFFER, View), Cells),
            Run = #run{cells = Cells, cell = [View | Buffer]},
            case through(How, Vs, Idx, Run, F, Acc, A, Calls) of
                {End, _, _} = Went -> Went;
                {Idx1, Acc1, A1} when Idx1 - Idx =:= ?NUMBERS_AHEAD ->
                    in_view(How, Idx1, End, Acc1, A1, Calls);
                {Idx1, Acc1, A1} ->
                    one_by_one(How, Idx1, #run{cells = any, cell = End}, F, Acc1, A1, Calls);
                Found -> Found
            end
    end.

one_by_one(_, Idx, #run{cell = Idx}, _, Acc, A, _) -> {Idx, Acc, A};
one_by_one(How, Idx, Run, F, Acc, A, #calls{obj = Obj} = Calls) ->
    Cells = ?CELLS(A),
    case arc_rt_buffer_ffi:number_at(Cells, arena_get(Obj, Cells), Idx) of
        miss -> {Idx, Acc, A};
        V -> through(How, [V | one_by_one], Idx, Run, F, Acc, A, Calls)
    end.

through(How, Vs, Idx, Run, F, Acc, A, Calls) ->
    case How of
        each -> each(Vs, Idx, Run, F, Acc, A, Calls);
        map -> map(Vs, Idx, Run, F, Acc, A, Calls);
        _ when How =:= filter; How =:= chosen -> filter(Vs, Idx, Run, F, Acc, A, Calls);
        reduce -> reduced(Vs, Idx, Run, F, Acc, A, Calls);
        numbers -> numbers(Vs, Idx, Run, F, Acc, A, Calls);
        flat -> flat(Vs, Idx, Run, F, Acc, A, Calls);
        from -> from(Vs, Idx, Run, F, Acc, A, Calls);
        _ when How =:= until; How =:= find -> until(Vs, Idx, Run, F, Acc, A, Calls)
    end.

went(How, {Idx1, Acc, A}, Idx, End, Calls) when Idx1 =/= End, Idx1 =/= Idx ->
    runs(How, Idx1, End, Acc, A, Calls);
went(_, Went, _, _, _) -> Went.

side_by_side(Slots, 0, Size) when tuple_size(Slots) =< Size -> tuple_to_list(Slots);
side_by_side(Slots, From, To) ->
    lists:sublist(tuple_to_list(Slots), From + 1, min(To, tuple_size(Slots)) - From).

%% these end early at a hole, and where the array isn't what it was
-define(HERE(V), [V | Vs], Idx, Run, F, Acc, A, Calls).
-define(R_OF(Args),
        #calls{obj = Obj, fn = Fn, this = This, env = Env, home = Home, entry = Entry,
               start = Start, code = C} = Calls,
        F1 = framed(F, A),
        [R | A1] = back(Entry(This, Args, F1, Env, A, ?FAR, C, Fn, Home, undefined, Start), A,
                        Calls)).
-define(ON(Name, Acc1),
        case still(A1, Run, Obj) of
            changed -> {Idx + 1, Acc1, A1};
            Run1 -> Name(Vs, Idx + 1, Run1, F1, Acc1, A1, Calls)
        end).
-define(TRUTH(R), (if is_boolean(R) -> R; true -> arc_rt_val_ffi:to_boolean(R) end)).

each(?HERE(V)) when V =/= ?ELEMS_HOLE ->
    ?R_OF([V, Idx, Obj]),
    _ = R,
    ?ON(each, Acc);
each(one_by_one, Idx, Run, F, Acc, A, Calls) ->
    one_by_one(each, Idx, Run, F, Acc, A, Calls);
each(_, Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

map(?HERE(V)) when V =/= ?ELEMS_HOLE ->
    ?R_OF([V, Idx, Obj]),
    ?ON(map, [R | Acc]);
map(_, Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

numbers(?HERE(V)) ->
    ?R_OF([V, Idx, Obj]),
    if
        ?IS_NUM(R) -> ?ON(numbers, [R | Acc]);
        true ->
            {N, A2} = ?CONVERTED(A1, R),
            case still(A2, Run, Obj) of
                changed -> {Idx + 1, [N | Acc], A2};
                Run1 -> numbers(Vs, Idx + 1, Run1, F1, [N | Acc], A2, Calls)
            end
    end;
numbers(one_by_one, Idx, Run, F, Acc, A, Calls) ->
    one_by_one(numbers, Idx, Run, F, Acc, A, Calls);
numbers([], Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

reduced(?HERE(V)) when V =/= ?ELEMS_HOLE ->
    ?R_OF([Acc, V, Idx, Obj]),
    ?ON(reduced, R);
reduced(one_by_one, Idx, Run, F, Acc, A, Calls) ->
    one_by_one(reduce, Idx, Run, F, Acc, A, Calls);
reduced(_, Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

filter(?HERE(V)) when V =/= ?ELEMS_HOLE ->
    ?R_OF([V, Idx, Obj]),
    Kept = case ?TRUTH(R) of
        true -> [V | Acc];
        false -> Acc
    end,
    ?ON(filter, Kept);
filter(one_by_one, Idx, Run, F, Acc, A, Calls) ->
    one_by_one(filter, Idx, Run, F, Acc, A, Calls);
filter(_, Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

flat(?HERE(V)) when V =/= ?ELEMS_HOLE ->
    ?R_OF([V, Idx, Obj]),
    if
        ?IS_HANDLE(R) ->
            {Acc1, A2} = spread_out(A1, R, Acc),
            case still(A2, Run, Obj) of
                changed -> {Idx + 1, Acc1, A2};
                Run1 -> flat(Vs, Idx + 1, Run1, F1, Acc1, A2, Calls)
            end;
        true -> ?ON(flat, [R | Acc])
    end;
flat(_, Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

%% Acc with V, or with all that V holds when that is an array
spread_out(A, V, Acc) ->
    case ?ELEMENTS:flattened(A, V, [0 | Acc]) of
        miss ->
            {Acc1, _, A1} = ?ARRAY:flat_map_value(A, V, Acc, 0),
            {Acc1, A1};
        [_ | Acc1] -> {Acc1, A}
    end.

%% a throw stops the iterator, for which there is a method to call once somebody adds one
from(?HERE(V)) when V =/= ?ELEMS_HOLE ->
    #calls{obj = Obj, fn = Fn, this = This, env = Env, home = Home, entry = Entry,
           start = Start, code = C} = Calls,
    F1 = framed(F, A),
    try back(Entry(This, [V, Idx], F1, Env, A, ?FAR, C, Fn, Home, undefined, Start), A, Calls) of
        [R | A1] -> ?ON(from, [R | Acc])
    catch
        error:?JS_THROW(A1, Thrown) -> stopped(A1, Thrown, Obj, Idx)
    end;
from(one_by_one, Idx, Run, F, Acc, A, Calls) ->
    one_by_one(from, Idx, Run, F, Acc, A, Calls);
from(_, Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

stopped(A, Thrown, Obj, Idx) ->
    Walk = {?ARC_ITER, Obj, Idx + 1, none, ?VIEW_VALUES},
    erlang:error(?JS_THROW('arc@rt@lang':iter_close(A, Walk, true), Thrown)).

%% for an object that has no elements, as long as neither it nor what it inherits from
%% changes
like(_, End, End, _, _, Acc, A, _) -> {End, Acc, A};
like(How, End, Idx, Run, F, Acc, A, Calls) ->
    ?R_OF([undefined, Idx]),
    {V, A2} = if
        How =:= numbers_like, not ?IS_NUM(R) -> ?CONVERTED(A1, R);
        true -> {R, A1}
    end,
    case A2 of
        #agent{cells = Cells} when Cells =:= Run#run.cells ->
            like(How, End, Idx + 1, Run, F1, [V | Acc], A2, Calls);
        #agent{cells = Cells} ->
            #run{cell = [Cell, Above | AboveCell]} = Run,
            case arena_get(Obj, Cells) =:= Cell andalso arena_get(Above, Cells) =:= AboveCell of
                true -> like(How, End, Idx + 1, Run, F1, [V | Acc], A2, Calls);
                false -> {Idx + 1, [V | Acc], A2}
            end
    end.

until(?HERE(V)) when V =/= ?ELEMS_HOLE ->
    ?R_OF([V, Idx, Obj]),
    case ?TRUTH(R) of
        Acc -> {found, V, Idx, A1};
        _ -> ?ON(until, Acc)
    end;
until(one_by_one, Idx, Run, F, Acc, A, Calls) ->
    one_by_one(until, Idx, Run, F, Acc, A, Calls);
until(_, Idx, _, _, Acc, A, _) -> {Idx, Acc, A}.

%% What Fn makes of each value of a list, as the bytes of a typed array of Kind. For a single
%% one it isn't worth getting the function ready, and that is a miss as well
listed([_, _ | _] = Values, A, Kind, {H, _}, This) ->
    {Fn, A1} = settled(A, H),
    case calls(A1, undefined, Fn, This) of
        #calls{frame = F} = Calls ->
            Watch = 'arc@rt@gc':watch(A1),
            listed(Values, 0, ?STRETCH, F, [], <<>>, A1, Calls, Kind, Watch);
        _ -> {miss, A1}
    end;
listed(_, A, _, _, _) -> {miss, A}.

listed([V | Vs], Idx, Stop, F, Acc, Bytes, A, Calls, Kind, Watch) when Idx < Stop ->
    ?R_OF([V, Idx]),
    {N, A2} = if
        ?IS_NUM(R) -> {R, A1};
        true -> ?CONVERTED(A1, R)
    end,
    listed(Vs, Idx + 1, Stop, F1, [N | Acc], Bytes, A2, Calls, Kind, Watch);
listed(Vs, Idx, _, _, Acc, Bytes, A, Calls, Kind, Watch) ->
    Bytes1 = arc_rt_typed_elements_ffi:append_all(Kind, Bytes, lists:reverse(Acc)),
    case Vs of
        [] -> {Bytes1, A};
        _ ->
            {Watch1, A1} = arc_rt_gc_ffi:between_calls(A, Watch, [], 0),
            #calls{frame = F} = Calls1 = looked_up(A1, Calls),
            listed(Vs, Idx, Idx + ?STRETCH, F, [], Bytes1, A1, Calls1, Kind, Watch1)
    end.

%% Sorts by what Fn says of each two. Merging turns the order around, so both halves come
%% the other way around
compared(A, Values, Len, {H, _}) ->
    {Fn, A1} = settled(A, H),
    case calls(A1, undefined, Fn, undefined) of
        #calls{} = Calls ->
            {Sorted, [], _, A2} = halves(Values, Len, true, A1, Calls, 'arc@rt@gc':watch(A1)),
            {Sorted, A2};
        _ -> 'arc@rt@builtins@sorting':by_calls(A1, Values, H)
    end.

%% the first Len values in order, and those after them
halves([V | Rest], 1, _, A, _, Watch) -> {[V], Rest, Watch, A};
halves(Values, Len, Up, A, Calls, Watch) ->
    Half = Len div 2,
    {Left, Rest, Watch1, A1} = halves(Values, Half, not Up, A, Calls, Watch),
    Calls1 = looked_up(A1, Calls),
    {Right, Rest1, Watch2, A2} = halves(Rest, Len - Half, not Up, A1, Calls1, Watch1),
    Calls2 = looked_up(A2, Calls1),
    {Merged, Watch3, A3} =
        merged(Left, Right, Calls2#calls.frame, not Up, [], A2, Calls2, Watch2, ?STRETCH),
    {Watch4, A4} = arc_rt_gc_ffi:between_calls(A3, Watch3, [], 0),
    {Merged, Rest1, Watch4, A4}.

%% the later value goes first, as in other engines. A function that never gives 0, such as
%% (a, b) => a < b ? -1 : 1, then keeps equal values in order. Rounds are left until it
%% is time to collect again, for which nothing is held: all that is being sorted was there
%% before the watch began
merged([L | Ls] = Left, [V | Vs] = Right, F, Up, Acc, A, Calls, Watch, Rounds) when Rounds > 0 ->
    ?R_OF([V, L]),
    {InOrder, A2} = if
        ?IS_NUM(R) -> {R >= 0, A1};
        is_boolean(R) -> {true, A1};
        true -> 'arc@rt@builtins@sorting':is_in_order(A1, R)
    end,
    case InOrder of
        Up -> merged(Ls, Right, F1, Up, [L | Acc], A2, Calls, Watch, Rounds - 1);
        _ -> merged(Left, Vs, F1, Up, [V | Acc], A2, Calls, Watch, Rounds - 1)
    end;
merged([], Right, _, _, Acc, A, _, Watch, _) -> {lists:reverse(Right, Acc), Watch, A};
merged(Left, [], _, _, Acc, A, _, Watch, _) -> {lists:reverse(Left, Acc), Watch, A};
merged(Left, Right, _, Up, Acc, A, Calls, Watch, 0) ->
    {Watch1, A1} = arc_rt_gc_ffi:between_calls(A, Watch, [], 0),
    Calls1 = looked_up(A1, Calls),
    merged(Left, Right, Calls1#calls.frame, Up, Acc, A1, Calls1, Watch1, ?STRETCH).

%% forEach of a map and a set. What is added on the way gets its turn
entries(A, Token, Obj, [Fn | More] = Args) when ?IS_HANDLE(Fn) ->
    This = this(More),
    case arc_interp_thread_calls_ffi:closure_in(arena_get(Fn, ?CELLS(A))) of
        #s_closure{} = Closure ->
            case calls(A, Obj, {Fn, Closure}, This) of
                #calls{} = Calls -> tables(0, A, Calls, first);
                not_yet -> first_entry(A, Obj, Fn, This);
                miss -> generally(A, Token, Obj, Args)
            end;
        _ -> generally(A, Token, Obj, Args)
    end;
entries(A, Token, Obj, Args) -> generally(A, Token, Obj, Args).

first_entry(A, Obj, Fn, This) ->
    Call = prepared(A, {Fn, undefined}, This),
    {_, {Tag, Table}, _, _, _, _} = arena_get(Obj, ?CELLS(A)),
    case arc_ordered_entries_ffi:next_from(Table, 0) of
        ?NONE -> {undefined, A};
        {?SOME, {Cursor, K, V}} ->
            Key = case Tag of
                ?MAPOBJ_TAG -> arc_rt_val_ffi:map_key_value(K);
                ?SETOBJ_TAG -> V
            end,
            {_, A1} = Call(A, [V, Key, Obj]),
            {Fn1, A2} = settled(A1, Fn),
            case calls(A2, Obj, Fn1, This) of
                #calls{} = Calls -> tables(Cursor, A2, Calls, none);
                _ ->
                    Watch = 'arc@rt@gc':watch(A2),
                    {undefined, arc_rt_collections_ffi:each(A2, Obj, Cursor, Call, Obj, Watch)}
            end
    end.

tables(Cursor, A, #calls{obj = Obj, frame = F} = Calls, Watch) ->
    Cells = ?CELLS(A),
    {_, {_, Table} = Kind, _, _, _, _} = Cell = arena_get(Obj, Cells),
    Run = #run{cells = Cells, cell = Cell},
    case ?IS_FEW(Table) orelse arc_ordered_entries_ffi:keys_from(Table, Cursor) of
        none -> {undefined, A};
        true when Cursor >= ?FEW_BASE(Table) + ?FEW_SLOT_COUNT(Table) -> {undefined, A};
        Keys ->
            {Seq1, A1} = case Keys of
                {Seq, Ks} -> keyed(Ks, Seq, Run, F, Kind, A, Calls);
                true -> few(max(0, Cursor - ?FEW_BASE(Table)), Run, F, Kind, A, Calls)
            end,
            {Watch1, A2} = case Watch of
                first -> {none, A1};
                none -> {'arc@rt@gc':watch(A1), A1};
                _ -> arc_rt_gc_ffi:between_calls(A1, Watch, [], 0)
            end,
            tables(Seq1, A2, looked_up(A2, Calls), Watch1)
    end.

keyed([?ELEMS_HOLE | Ks], Seq, Run, F, Kind, A, Calls) ->
    keyed(Ks, Seq + 1, Run, F, Kind, A, Calls);
keyed([K | Ks], Seq, Run, F, {Tag, Table} = Kind, A, Calls) ->
    V = case Table of
        {?APPENDED_TAG, #{K := X}, _, _, _, _} -> X;
        {?ORDERED_TAG, #{K := {_, X}}, _, _, _, _} -> X
    end,
    Key = case Tag of
        ?MAPOBJ_TAG -> arc_rt_val_ffi:map_key_value(K);
        ?SETOBJ_TAG -> V
    end,
    ?R_OF([V, Key, Obj]),
    _ = R,
    case still(A1, Run, Obj) of
        changed -> {Seq + 1, A1};
        Run1 -> keyed(Ks, Seq + 1, Run1, F1, Kind, A1, Calls)
    end;
keyed([], Seq, _, _, _, A, _) -> {Seq, A}.

few(Slot, _, _, {_, Few}, A, _) when Slot >= ?FEW_SLOT_COUNT(Few) -> {?FEW_BASE(Few) + Slot, A};
few(Slot, Run, F, {_, Few} = Kind, A, Calls) when ?FEW_KEY(Slot, Few) =:= ?ELEMS_HOLE ->
    few(Slot + 1, Run, F, Kind, A, Calls);
few(Slot, Run, F, {Tag, Few} = Kind, A, Calls) ->
    V = ?FEW_VALUE(Slot, Few),
    Key = case Tag of
        ?MAPOBJ_TAG -> arc_rt_val_ffi:map_key_value(?FEW_KEY(Slot, Few));
        ?SETOBJ_TAG -> V
    end,
    ?R_OF([V, Key, Obj]),
    _ = R,
    case still(A1, Run, Obj) of
        changed -> {?FEW_BASE(Few) + Slot + 1, A1};
        Run1 -> few(Slot + 1, Run1, F1, Kind, A1, Calls)
    end.

%% one frame does for all the calls between which nothing was made
framed(#frame{began = Id} = F, #agent{next_id = Id}) -> F;
framed(F, #agent{next_id = Id}) -> F#frame{began = Id}.

back([_ | #agent{call_depth = Depth, frames = Frames}] = Came, _,
     #calls{depth = Depth, frames = Frames}) -> Came;
back(Came, A, Calls) -> put_back(Came, A, Calls).

%% one that collected has synced too
put_back([V | A], _, #calls{depth = Depth, frames = Frames, due = Due}) ->
    [V | A#agent{call_depth = Depth, frames = Frames, gc_at = ?DUE_AFTER(Due, A)}];
put_back(Outcome, A0, #calls{depth = Depth, frames = Frames}) ->
    {{error, Thrown}, A} = 'arc@interp@resume':call_result(A0, Outcome),
    erlang:error(?JS_THROW(A#agent{call_depth = Depth, frames = Frames}, Thrown)).

still(#agent{cells = Cells}, #run{cells = Cells} = Run, _) -> Run;
still(_, #run{cells = any} = Run, _) -> Run;
still(A, #run{cell = [View | Buffer]} = Run, Obj) ->
    case arena_get(Obj, ?CELLS(A)) =:= View
         andalso arena_get(element(?VIEW_BUFFER, View), ?CELLS(A)) =:= Buffer of
        true -> Run#run{cells = none};
        false -> changed
    end;
still(A, #run{cell = Cell} = Run, Obj) ->
    case arena_get(Obj, ?CELLS(A)) of
        Cell when Run#run.cells =:= none -> Run;
        Cell -> Run#run{cells = none};
        _ -> changed
    end.
