%% What the methods of an array give for a plain one, worked out on its items, while
%% none of the program's code could run on the way and nothing could be thrown
-module(arc_rt_plain_array_ffi).
-export([call/4, species/2]).

-include("../arc_rt_layout.hrl").
-compile({inline, [at/5, joined/2, values/3, knowing/2, moves_as_it_is/4,
                   moves_freely/5]}).

-define(TREE, arc_tree_array_ffi).
%% more than this many are shared or added to, where fewer are copied
-define(MANY_ITEMS, 256).
%% the method itself joins a longer array piece by piece
-define(JOIN_AT_ONCE, 1024).
-define(FEW_NAMES, 8).
%% of the arrays that the running realm makes
-define(OWN_PROTO(St), ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St))).

%% {done, value, agent}, or miss, which leaves the call to the method itself
call(array_is_array, St, _, [V | _]) -> is_array(St, V);
call(array_from, St, Class, [V | More]) when More =:= []; hd(More) =:= undefined ->
    case element(?REALM_ARRAY, element(?AGENT_REALM, St)) of
        {?BUILTINPAIR_TAG, _, Class, _} -> copied(St, arc_rt_iteration_ffi:spread(St, V));
        _ -> miss
    end;
%% called or constructed, where its third argument is the function itself
call(array_constructor, St, Class, Args) ->
    case element(?REALM_ARRAY, element(?AGENT_REALM, St)) of
        {?BUILTINPAIR_TAG, _, Class, _} -> constructed(St, Args);
        _ -> miss
    end;
call(Which, St, This, Args) when ?IS_HANDLE(This) ->
    case arc_rt_arena_ffi:get(This, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, Proto} -> method(Which, St, This, Items, Proto, Args);
        %% §23.1.3.28 makes an ordinary array of what is not one
        {?SARGUMENTS_TAG, Items, _, _} when Which =:= array_prototype_slice ->
            Proto = ?OWN_PROTO(St),
            Len = ?ITEM_COUNT(Items),
            case between(Args, Len) of
                {From, To} -> made(St, few(Items, Len, From, To), Proto);
                miss -> miss
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Els, true} when Props =:= #{} ->
            loosely(Which, St, This, Len, Els, Proto, Args);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, Items}, true} ->
            case ?ITEM_COUNT(Items) =:= Len andalso only_names(Props) of
                true -> with_names(Props, This, method(Which, St, This, Items, Proto, Args));
                false -> miss
            end;
        %% one that nothing can be added to is as good to read
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, Items}, _}
          when Which =:= array_prototype_slice; Which =:= array_prototype_concat;
               Which =:= array_prototype_at; Which =:= array_prototype_flat ->
            case ?ITEM_COUNT(Items) =:= Len
                 andalso only_names(maps:remove(?KEY_ID(?LENGTH_KEY), Props)) of
                true -> method(Which, St, This, Items, Proto, Args);
                false -> miss
            end;
        _ -> miss
    end;
call(_, _, _, _) -> miss.

%% a new array with what iterating something gives
copied(St, {spread, Items}) -> made(St, Items, ?OWN_PROTO(St));
copied(_, {changed, Values, St}) -> copied(St, Values);
copied(_, observable) -> miss;
copied(St, Values) -> made(St, ?TREE:from_list(Values), ?OWN_PROTO(St)).

%% §23.1.1.1 but for what throws
constructed(St, [Len]) when ?IS_INT(Len), Len > 0, Len =< ?MAX_ARRAY_INDEX + 1 ->
    Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, ?OWN_PROTO(St), #{}, ?ELEMS_NONE, true},
    {Array, St1} = arc_rt_store_ffi:cell_new(St, Cell),
    {done, Array, St1};
constructed(St, [0]) -> made(St, {}, ?OWN_PROTO(St));
constructed(_, [V]) when ?IS_JS_NUMBER(V) -> miss;
constructed(St, Values) -> made(St, ?TREE:from_list(Values), ?OWN_PROTO(St)).

%% whether an array with Props, like what a regex matched, is a plain one but for some
%% names that no method asks for
only_names(Props) ->
    map_size(Props) =< ?FEW_NAMES andalso not is_map_key(?KEY_ID(?CONSTRUCTOR_KEY), Props)
        andalso not is_map_key(?KEY_ID(?LENGTH_KEY), Props) andalso all_named(maps:keys(Props)).

all_named([Slot | Slots]) when Slot >= 0 -> all_named(Slots);
all_named(Left) -> Left =:= [].

%% a method that wrote to the array left it a plain one
with_names(_, _, miss) -> miss;
with_names(Props, Id, {done, Made, St}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, Proto} ->
            Kind = {?ARRAYOBJ_TAG, ?ITEM_COUNT(Items)},
            {done, Made,
             with(St, Id, {?SOBJECT_TAG, Kind, Proto, Props, {?ELEMS_DENSE, Items}, true})};
        {?SOBJECT_TAG, _, _, Props, _, _} -> {done, Made, St};
        {?SOBJECT_TAG, Kind, Proto, _, Els, _} ->
            {done, Made, with(St, Id, {?SOBJECT_TAG, Kind, Proto, Props, Els, true})}
    end.

is_array(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, _, _} -> {done, true, St};
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} -> {done, true, St};
        {?SOBJECT_TAG, Kind, _, _, _, _} when element(1, Kind) =:= ?PROXYOBJ_TAG -> miss;
        _ -> {done, false, St}
    end;
is_array(St, _) -> {done, false, St}.

method(array_prototype_slice, St, _, Items, Proto, Args) ->
    Len = ?ITEM_COUNT(Items),
    case between(Args, Len) of
        {From, To} ->
            case species(St, Proto) of
                no -> miss;
                St1 ->
                    case part(St1, Proto, Items, Len, From, To) of
                        Part when is_tuple(Part) -> made(St1, Part, Proto);
                        _ -> miss
                    end
            end;
        miss -> miss
    end;
method(array_prototype_concat, St, _, Items, Proto, Args) ->
    case species(St, Proto) of
        no -> miss;
        St1 ->
            Cells = element(?AGENT_CELLS, St1),
            case not_spread(Cells, Proto) andalso joins(Items, Args, Proto, Cells) of
                {one, Same} -> made(St1, Same, Proto);
                More when is_list(More) ->
                    Len = ?ITEM_COUNT(Items),
                    Count = length(More),
                    Joined = with_after(Items, Len, More, Count),
                    case is_tuple(Joined)
                         andalso moves_as_it_is(St1, Proto, Joined, Len + Count) of
                        true -> made(St1, Joined, Proto);
                        false -> miss
                    end;
                _ -> miss
            end
    end;
method(array_prototype_flat, St, This, Items, Proto, Args) ->
    Depth = case Args of
        [D | _] when ?IS_INT(D) -> max(D, 0);
        [D | _] when D =/= undefined -> miss;
        _ -> 1
    end,
    case Depth =/= miss andalso species(St, Proto) of
        St1 when is_tuple(St1) ->
            case arc_rt_elements_ffi:flat(St1, This, ?ITEM_COUNT(Items), Depth) of
                {?SOME, Values} -> made(St1, ?TREE:from_list(lists:reverse(Values)), Proto);
                ?NONE -> miss
            end;
        _ -> miss
    end;
method(array_prototype_reverse, St, This, Items, Proto, _) ->
    case values(St, Proto, Items) of
        miss -> miss;
        Values -> {done, This, kept(St, This, ?TREE:from_list(lists:reverse(Values)), Proto)}
    end;
method(array_prototype_join, St, _, Items, Proto, Args) ->
    Separator = case Args of
        [S | _] when S =/= undefined -> S;
        _ -> <<",">>
    end,
    case ?ITEM_COUNT(Items) =< ?JOIN_AT_ONCE andalso ?IS_STR(Separator)
         andalso values(St, Proto, Items) of
        Values when is_list(Values) ->
            case joined(Values, Separator) of
                {joined, Joined} ->
                    {_, St1} = arc_rt_string_ffi:made({Joined, St}, array_prototype_join),
                    {done, Joined, St1};
                _ -> miss
            end;
        _ -> miss
    end;
method(array_prototype_at, St, _, Items, _, Args) -> at(St, ?ITEM_COUNT(Items), 0, Items, Args);
method(array_prototype_fill, St, This, Items, Proto, Args) ->
    Len = ?ITEM_COUNT(Items),
    fill(St, This, Len, Len, {?ELEMS_DENSE, Items}, Proto, Args);
method(array_prototype_shift, St, _, {}, _, _) -> {done, undefined, St};
method(array_prototype_shift, St, This, Items, Proto, _) ->
    shift(St, This, ?ITEM_COUNT(Items), 0, Items, Proto);
method(array_prototype_unshift, St, This, Items, Proto, [_ | _] = Args) ->
    unshift(St, This, ?ITEM_COUNT(Items), 0, Items, Proto, Args);
method(array_prototype_splice, St, This, Items, Proto, [_ | _] = Args) ->
    splice(St, This, ?ITEM_COUNT(Items), 0, Items, Proto, Args);
method(_, _, _, _, _, _) -> miss.

splice(St, This, Len, Off, Slots, Proto, Args) ->
    {At, Count, New} = case Args of
        [A] -> {place(A, Len, 0), Len, []};
        [A, C | More] -> {place(A, Len, 0), C, More}
    end,
    case ?IS_INT(At) andalso ?IS_INT(Count) andalso moves_freely(St, Len, Off, Slots, Proto) of
        false -> miss;
        St1 ->
            case species(St1, Proto) of
                no -> miss;
                St2 ->
                    splice(St2, This, Len, Off, Slots, Proto, At, max(0, min(Count, Len - At)), New)
            end
    end.

splice(St, This, Len, Off, Slots, Proto, At, Count, New) ->
    Len1 = Len + length(New) - Count,
    Free = Len1 =< Len
        orelse Len1 < ?MAX_DENSE_INDEX
            andalso arc_rt_array_ffi:chain_free(St, element(?AGENT_CELLS, St), Proto, Len,
                                                Len1 - Len),
    case Free =/= false andalso spliced(Off, Slots, At, Count, New) of
        {Off1, Slots1, Gone} ->
            St1 = arc_rt_obj_ffi:remembering(Free, St),
            made(with(St1, This, cell_at(Off1, Slots1, Len1, Proto)), Gone, Proto);
        _ -> miss
    end.

joined(Values, Separator) ->
    case arc_rt_array_ffi:join(Values, Separator, ?MAX_STRING_BYTES) of
        join_miss ->
            case arc_rt_elements_ffi:read_out(Values) of
                Values -> miss;
                Read -> arc_rt_array_ffi:join(Read, Separator, ?MAX_STRING_BYTES)
            end;
        Joined -> Joined
    end.

%% of an array that has more length than items, or begins after some empty slots
loosely(array_prototype_fill, St, This, Len, ?ELEMS_NONE, Proto, Args) ->
    fill(St, This, Len, 0, ?ELEMS_NONE, Proto, Args);
loosely(Which, St, This, Len, {?ELEMS_SHIFTED, Off, Slots} = Els, Proto, Args) ->
    case Which of
        array_prototype_shift -> shift(St, This, Len, Off, Slots, Proto);
        array_prototype_unshift when Args =/= [] ->
            unshift(St, This, Len, Off, Slots, Proto, Args);
        array_prototype_splice when Args =/= [] ->
            splice(St, This, Len, Off, Slots, Proto, Args);
        array_prototype_at -> at(St, Len, Off, Slots, Args);
        array_prototype_fill -> fill(St, This, Len, Len, Els, Proto, Args);
        array_prototype_slice ->
            case between(Args, Len) of
                {From, To} when To - From < Len -> few_of(St, Off + From, Off + To, Slots, Proto);
                {_, _} -> from_first(Which, St, This, Args);
                miss -> miss
            end;
        _ when Which =:= array_prototype_reverse; Which =:= array_prototype_concat;
               Which =:= array_prototype_flat ->
            from_first(Which, St, This, Args);
        _ -> miss
    end;
loosely(_, _, _, _, _, _, _) -> miss.

%% for a method that goes through the whole of an array
from_first(Which, St, This, Args) ->
    Cell = {?SOBJECT_TAG, _, Proto, _, _, _} = arc_rt_arena_ffi:get(This, element(?AGENT_CELLS, St)),
    case arc_rt_elements_ffi:settled(St, This, Cell) of
        {Items, St1} -> method(Which, St1, This, Items, Proto, Args);
        none -> miss
    end.

few_of(St, From, To, Slots, Proto) ->
    case species(St, Proto) of
        no -> miss;
        St1 ->
            case ?TREE:range_list(Slots, From, max(0, To - From)) of
                {?SOME, Values} -> made(St1, ?TREE:from_list(Values), Proto);
                ?NONE -> miss
            end
    end.

at(St, Len, Off, Slots, [I | _]) when ?IS_INT(I), I < Len, I >= -Len ->
    case ?TREE:get_or_hole(Off + if I < 0 -> Len + I; true -> I end, Slots) of
        ?ELEMS_HOLE -> miss;
        V -> {done, V, St}
    end;
at(St, _, _, _, [I | _]) when ?IS_INT(I) -> {done, undefined, St};
at(_, _, _, _, _) -> miss.

%% the whole of it, or any part of one with few items
fill(St, This, Len, Was, Els, Proto, Args) ->
    {V, Ends} = case Args of
        [First | Rest] -> {First, Rest};
        [] -> {undefined, []}
    end,
    case Len =< ?MAX_DENSE_INDEX andalso between(Ends, Len) of
        {0, Len} -> filled(St, This, Len, Was, Proto, fun() -> ?TREE:filled(Len, V) end);
        {From, To} when element(1, element(2, Els)) =/= ?VEC_TAG ->
            filled(St, This, Len, Was, Proto, fun() -> fill_part(element(2, Els), From, To, V) end);
        _ -> miss
    end.

filled(St, This, Len, Was, Proto, Fill) ->
    case arc_rt_array_ffi:chain_free(St, element(?AGENT_CELLS, St), Proto, 0, Len) of
        false -> miss;
        Free ->
            St1 = kept(arc_rt_obj_ffi:remembering(Free, St), This, Fill(), Proto),
            {done, This, ?GROWN(St1, Was, Len)}
    end.

fill_part(Items, I, To, _) when I >= To -> Items;
fill_part(Items, I, To, V) -> fill_part(setelement(I + 1, Items, V), I + 1, To, V).

%% both move every item, and a hole would move what the prototypes have there
shift(St, Id, Len, Off, Slots, Proto) when ?IS_HANDLE(Id) ->
    case ?TREE:get_or_hole(Off, Slots) of
        ?ELEMS_HOLE -> miss;
        First ->
            case moves_freely(St, Len, Off, Slots, Proto) of
                false -> miss;
                St1 ->
                    {Off1, Slots1} = ?TREE:drop_first(Off, Slots, 1),
                    {done, First, with(St1, Id, cell_at(Off1, Slots1, Len - 1, Proto))}
            end
    end.

unshift(St, Id, Len, Off, Slots, Proto, Args) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    Len1 = Len + length(Args),
    case Len1 < ?MAX_DENSE_INDEX andalso moves_freely(St, Len, Off, Slots, Proto) =/= false
         andalso arc_rt_array_ffi:chain_free(St, Cells, Proto, 0, Len1) of
        false -> miss;
        Free ->
            {Off1, Slots1} = ?TREE:prepend(Off, Slots, Args),
            St1 = with(arc_rt_obj_ffi:remembering(Free, St), Id, cell_at(Off1, Slots1, Len1, Proto)),
            {done, Len1, ?GROWN(St1, Len, Len1)}
    end.

%% false, or the agent with what it took to know
moves_freely(St, Len, 0, Slots, _) when tuple_size(Slots) =:= Len, element(1, Slots) =/= ?VEC_TAG ->
    ?TREE:is_whole(Slots) andalso St;
moves_freely(St, Len, Off, Slots, Proto) ->
    St1 = knowing(St, Proto),
    ?TREE:size(Slots) =:= Off + Len andalso no_index_above(St1, Proto, Len) andalso St1.

%% the agent with what there is to know about the indices of Proto
knowing(St, {?SOME, P})
  when ?IN_MAP(P, element(?STOREMETA_PLAIN_INDEX_PROTOS, ?STORED(?STORE_META, St))) -> St;
knowing(St, Proto) ->
    case arc_rt_obj_ffi:index_chain_plain(St, element(?AGENT_CELLS, St), Proto) of
        {true, Knowing} -> Knowing;
        _ -> St
    end.

cell_at(0, Items, _, Proto) -> {?SARRAY_TAG, Items, Proto};
cell_at(Off, Slots, Len, Proto) ->
    {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, #{}, {?ELEMS_SHIFTED, Off, Slots}, true}.

%% where a start and an end say, when neither takes running code to tell
between([], Len) -> {0, Len};
between([Start], Len) ->
    case place(Start, Len, 0) of
        miss -> miss;
        From -> {From, Len}
    end;
between([Start, End | _], Len) ->
    case {place(Start, Len, 0), place(End, Len, Len)} of
        {From, To} when From =:= miss; To =:= miss -> miss;
        Both -> Both
    end.

place(undefined, _, Default) -> Default;
place(I, Len, _) when ?IS_INT(I), I < 0 -> max(Len + I, 0);
place(I, Len, _) when ?IS_INT(I) -> min(I, Len);
place(_, _, _) -> miss.

part(_, _, _, _, From, To) when From >= To -> {};
part(St, Proto, {?VEC_TAG, _, _, _, _, _} = Items, Len, 0, To) when To > ?MANY_ITEMS ->
    no_index_above(St, Proto, Len) andalso ?TREE:resize(Items, To);
part(St, Proto, Items, Len, 0, Len) -> moves_as_it_is(St, Proto, Items, Len) andalso Items;
part(St, Proto, Items, Len, From, To)
  when To - From =:= Len - 1, element(1, Items) =/= ?VEC_TAG ->
    moves_as_it_is(St, Proto, Items, Len)
        andalso erlang:delete_element(case From of 0 -> Len; 1 -> 1 end, Items);
part(St, Proto, Items, Len, From, To) ->
    case ?TREE:range_list(Items, From, To - From) of
        {?SOME, Values} -> ?TREE:from_list(Values);
        ?NONE ->
            no_index_above(St, Proto, Len)
                andalso ?TREE:from_list(?TREE:between(Items, From, To - 1))
    end.

%% whether there are no holes, or nothing further up would be seen through one. What is
%% asked first is what takes less
moves_as_it_is(St, Proto, Items, Len) when Len > ?MANY_ITEMS ->
    no_index_above(St, Proto, Len) orelse ?TREE:is_whole(Items);
moves_as_it_is(St, Proto, Items, Len) ->
    ?TREE:is_whole(Items) orelse no_index_above(St, Proto, Len).

%% with New in place of the Count items from At on, and those, or miss where one is a hole
spliced(Off, Items, At, Count, New) when Off > 0; element(1, Items) =:= ?VEC_TAG ->
    case ?TREE:range_list(Items, Off + At, Count) of
        {?SOME, Gone} ->
            {Off1, Slots} = case New of
                [] when At =:= 0 -> ?TREE:drop_first(Off, Items, Count);
                _ when At =:= 0, Count =:= 0 -> ?TREE:prepend(Off, Items, New);
                _ when length(New) =:= Count -> {Off, put_from(New, Off + At, Items)};
                _ -> ?TREE:splice(Off, Items, At, Count, New)
            end,
            {Off1, Slots, ?TREE:from_list(Gone)};
        ?NONE -> miss
    end;
spliced(_, Items, At, 1, []) ->
    {0, erlang:delete_element(At + 1, Items), {element(At + 1, Items)}};
spliced(_, Items, At, 1, [V]) ->
    {0, setelement(At + 1, Items, V), {element(At + 1, Items)}};
spliced(_, Items, At, 0, [V]) -> {0, ?TREE:inserted(At, V, Items), {}};
spliced(_, Items, At, Count, New) ->
    {Before, Rest} = lists:split(At, tuple_to_list(Items)),
    {Gone, After} = lists:split(Count, Rest),
    {0, ?TREE:from_list(Before ++ New ++ After), list_to_tuple(Gone)}.

put_from([V | Vs], I, Items) -> put_from(Vs, I + 1, ?TREE:set(I, V, Items));
put_from([], _, Items) -> Items.

%% of items that have no holes
few(_, _, From, To) when From >= To -> {};
few(Items, Len, 0, Len) -> Items;
few(Items, Len, 1, Len) when element(1, Items) =/= ?VEC_TAG -> erlang:delete_element(1, Items);
few(Items, _, From, To) ->
    {?SOME, Values} = ?TREE:range_list(Items, From, To - From),
    ?TREE:from_list(Values).

with_after({?VEC_TAG, _, _, _, _, _} = Items, Len, More, Count)
  when Len > ?MANY_ITEMS, Count * 8 < Len, Len + Count =< ?MAX_DENSE_INDEX ->
    ?TREE:append_list(Items, More);
with_after(Items, Len, More, Count) when Len + Count =< ?MAX_DENSE_INDEX ->
    ?TREE:joined(Items, More);
with_after(_, _, _, _) -> miss.

%% {one, items} where the result has those of one array alone
joins({}, [V], Proto, Cells) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, Cells) of
        {?SARRAY_TAG, Items, Proto} ->
            case ?TREE:is_whole(Items) of
                true -> {one, Items};
                false -> ?TREE:to_list(Items)
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, Items}, _}
          when not is_map_key(?KEY_ID(?SYMBOL_IS_CONCAT_SPREADABLE), Props) ->
            case ?ITEM_COUNT(Items) =:= Len andalso ?TREE:is_whole(Items) of
                true -> {one, Items};
                false -> given([V], Proto, Cells)
            end;
        _ -> given([V], Proto, Cells)
    end;
joins(_, Args, Proto, Cells) -> given(Args, Proto, Cells).

%% every value that concat's arguments stand for, and the holes among them
given([V | Args], Proto, Cells) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, Cells) of
        {?SARRAY_TAG, Items, Proto} -> and_given(?TREE:to_list(Items), Args, Proto, Cells);
        {?SARRAY_TAG, _, _} -> miss;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, Items}, _}
          when not is_map_key(?KEY_ID(?SYMBOL_IS_CONCAT_SPREADABLE), Props) ->
            case ?ITEM_COUNT(Items) =:= Len
                 andalso (all_named(maps:keys(Props)) orelse ?TREE:is_whole(Items)) of
                true -> and_given(?TREE:to_list(Items), Args, Proto, Cells);
                false -> miss
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} -> miss;
        Cell ->
            case not_spread(Cells, Cell) of
                true -> and_given([V], Args, Proto, Cells);
                false -> miss
            end
    end;
given([V | Args], Proto, Cells) -> and_given([V], Args, Proto, Cells);
given([], _, _) -> [].

and_given(Values, Args, Proto, Cells) ->
    case given(Args, Proto, Cells) of
        miss -> miss;
        [] -> Values;
        More -> Values ++ More
    end.

%% no object on the way up says how concat is to treat it
not_spread(Cells, Cell) -> arc_rt_obj_ffi:lacks(Cells, Cell, ?SYMBOL_IS_CONCAT_SPREADABLE).

%% then a hole is as good as undefined to read, and stays one when it is moved
no_index_above(St, Proto, Len) ->
    arc_rt_array_ffi:chain_index_range_plain(St, Proto, 0, Len).

%% §10.4.2.2 the agent if what a method makes from an array with that prototype is another
%% plain one, and no if it may not be. What was proved of the running realm's class is kept
species(St, {?SOME, Proto}) when tuple_size(St) =:= ?AGENT_SIZE ->
    {?BUILTINPAIR_TAG, Own, Class, _} = Pair = element(?REALM_ARRAY, element(?AGENT_REALM, St)),
    Callees = ?STORED(?STORE_CALLEES, St),
    if
        Proto =/= Own -> no;
        element(?CALLEES_SPECIES, Callees) =:= Proto -> St;
        true ->
            case arc_rt_species_ffi:species_intact(St, Pair) of
                true ->
                    ?SET_STORED(?STORE_CALLEES, St,
                               arc_rt_callees_ffi:makes_arrays(Proto, Class, Callees));
                false -> no
            end
    end;
species(_, _) -> no.

%% all of Items, and holes only where nothing would be seen through one
values(St, Proto, Items) ->
    Values = ?TREE:to_list(Items),
    case lists:member(?ELEMS_HOLE, Values)
         andalso not no_index_above(St, Proto, ?ITEM_COUNT(Items)) of
        true -> miss;
        false -> Values
    end.

made(St, Items, Proto) ->
    {Array, St1} = arc_rt_store_ffi:cell_new(St, {?SARRAY_TAG, Items, Proto}),
    {done, Array, St1}.

kept(St, Id, Items, Proto) when ?IS_HANDLE(Id) -> with(St, Id, {?SARRAY_TAG, Items, Proto}).

with(St, Id, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).
