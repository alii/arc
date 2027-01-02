%% a deep copy of plain data that keeps what its objects share and their circles, as
%% structuredClone makes it. What holds no object is in the copy as it is, since
%% values never change in place
-module(arc_rt_cloning_ffi).
-export([clone/3, weight/1]).

-include("arc_rt_layout.hrl").

-define(IS_SYMBOL(V), (element(1, V) =:= ?KEY_SYMBOL)).

%% the copy of object Id, or not_plain when something in it is no object, array, map,
%% set, date, buffer or typed array of plain data. Apart holds the ids of those that
%% the embedder clones in its own way
clone(St, Id, Apart) when ?IS_HANDLE(Id) ->
    First = element(?AGENT_NEXT_ID, St),
    try copies([Id], {#{Id => First}, First + 1, []}, [], #{}, Apart, St) of
        {Cells, Weight, St1} ->
            {cloned, First,
             arc_rt_store_ffi:weighed(arc_rt_store_ffi:cells_new(St1, Cells), Weight)}
    catch
        throw:not_plain -> not_plain
    end;
clone(_, _, _) -> not_plain.

%% copies get their ids in the order that their originals are found in, which is also
%% the order that they are made in. Found has the id of each object's copy, the next id
%% and the objects that are still to copy, the last one first
copies([Id | Ids], Found, Made, Shapes, Apart, St) when not is_map_key(Id, Apart) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            case copied_shapes(St, ?SHAPE_ID(Cell), Shapes) of
                #{?SHAPE_ID(Cell) := true} = Shapes1 ->
                    {Cell1, Found1} = shaped(Cell, object_proto(St), Found),
                    copies(Ids, Found1, [Cell1 | Made], Shapes1, Apart, St);
                Shapes1 ->
                    {Cell1, Found1, St1} = by_name(Cell, none, Found, St),
                    copies(Ids, Found1, [Cell1 | Made], Shapes1, Apart, St1)
            end;
        {?SARRAY_TAG, Items, _} ->
            {Items1, Found1} = items(Items, Found),
            copies(Ids, Found1, [{?SARRAY_TAG, Items1, array_proto(St)} | Made], Shapes, Apart, St);
        Cell ->
            {Cell1, Found1, St1} = other(Cell, Found, St),
            copies(Ids, Found1, [Cell1 | Made], Shapes, Apart, St1)
    end;
copies([], {_, _, []}, Made, _, _, St) -> {lists:reverse(Made), weight(Made), St};
copies([], {Seen, Next, Later}, Made, Shapes, Apart, St) ->
    copies(lists:reverse(Later), {Seen, Next, []}, Made, Shapes, Apart, St);
copies(_, _, _, _, _, _) -> throw(not_plain).

%% whether a clone keeps every property, for each shape that was looked at
copied_shapes(_, Sid, Shapes) when is_map_key(Sid, Shapes) -> Shapes;
copied_shapes(_, ?OPAQUE_SHAPE, _) -> throw(not_plain);
copied_shapes(St, Sid, Shapes) ->
    Shape = map_get(Sid, ?STORED(?STORE_SHAPES, St)),
    Keys = element(?SHAPE_KEYS, Shape),
    lists:any(fun is_private/1, Keys) andalso throw(not_plain),
    Shapes#{Sid => element(?SHAPE_COPIES, Shape) andalso not lists:any(fun is_symbol/1, Keys)}.

%% only what a class made has private names, and the embedder may know that class
is_private(K) -> element(1, K) =:= ?KEY_PRIVATE orelse element(1, K) =:= ?KEY_PRIVATE_METHOD.

is_symbol(K) -> element(1, K) =:= ?KEY_SYMBOL.

shaped(Cell, Proto, Found) when ?CAN_GROW(Cell) ->
    case values(?SLOT_VALUES(Cell), Found) of
        {unchanged, _} when ?SHAPED_PROTO(Cell) =:= Proto -> {Cell, Found};
        {unchanged, _} -> {setelement(2, Cell, Proto), Found};
        {Values, Found1} -> {list_to_tuple([?HELD_SHAPE(Cell), Proto | Values]), Found1}
    end;
shaped(Locked, Proto, Found) ->
    shaped(setelement(1, Locked, element(4, ?HELD_SHAPE(Locked))), Proto, Found).

other({?SOBJECT_TAG, Kind, _, Props, Elems, _} = Cell, Found, St) when ?IS_PLAIN_KIND(Kind) ->
    lists:any(fun(Slot) -> ?IS_PRIVATE_SLOT(Slot) end, maps:keys(Props)) andalso throw(not_plain),
    case Elems =/= ?ELEMS_NONE orelse map_size(Props) > ?MAX_SHAPE_SLOTS of
        true -> dictionary(Cell, {?ORDINARY, object_proto(St)}, Found, St);
        false -> by_name(Cell, none, Found, St)
    end;
other({?SOBJECT_TAG, {?ARRAYOBJ_TAG, _} = Kind, _, _, _, _} = Cell, Found, St) ->
    {Cell1, Found1, St1} = dictionary(Cell, {Kind, array_proto(St)}, Found, St),
    {arc_rt_store_ffi:compact_array(Cell1), Found1, St1};
other({?SOBJECT_TAG, {?MAPOBJ_TAG, Table}, _, _, _, _}, Found, St) ->
    {Table1, Found1} = table(Table, Found),
    {bare({?MAPOBJ_TAG, Table1}, ?REALM_SHARES(?REALMSHARED_MAP_PROTO, realm(St))), Found1, St};
other({?SOBJECT_TAG, {?SETOBJ_TAG, Table}, _, _, _, _}, Found, St) ->
    {Table1, Found1} = table(Table, Found),
    {bare({?SETOBJ_TAG, Table1}, ?REALM_SHARES(?REALMSHARED_SET_PROTO, realm(St))), Found1, St};
other({?SOBJECT_TAG, {?DATEOBJ_TAG, _} = Kind, _, _, _, _}, Found, St) ->
    {bare(Kind, element(?BUILTINPAIR_AS_PROTO, element(?REALM_DATE, realm(St)))), Found, St};
other({?SBUFFER_TAG, Bytes, _}, Found, St) ->
    Pair = element(?REALM_ARRAY_BUFFER, realm(St)),
    {{?SBUFFER_TAG, Bytes, element(?BUILTINPAIR_PROTOTYPE, Pair)}, Found, St};
other({?STYPEDARRAY_TAG, Buffer, Kind, Offset, Len, _}, Found, St) ->
    %% a buffer of this form can't have got shorter than its views
    case arc_rt_arena_ffi:get(Buffer, element(?AGENT_CELLS, St)) of
        {?SBUFFER_TAG, _, _} ->
            {_, #{Kind := Pair}} = element(?REALM_TYPED_ARRAYS, realm(St)),
            {Buffer1, Found1} = copy_of(Buffer, Found),
            {{?STYPEDARRAY_TAG, Buffer1, Kind, Offset, Len, element(?BUILTINPAIR_PROTOTYPE, Pair)},
             Found1, St};
        _ -> throw(not_plain)
    end;
other(_, _, _) -> throw(not_plain).

bare(Kind, Proto) -> {?SOBJECT_TAG, Kind, Proto, #{}, ?ELEMS_NONE, true}.

%% an object or array whose properties are in a map
dictionary({_, _, _, Props, Elems, _} = Cell, {Kind, Proto} = As, Found, St) ->
    HasSymbol = lists:any(fun(Slot) -> ?IS_SYMBOL_SLOT(Slot) end, maps:keys(Props)),
    case HasSymbol orelse arc_rt_copying_ffi:as_assigned(Props) of
        NotAsItIs when NotAsItIs =:= true; NotAsItIs =:= miss -> by_name(Cell, As, Found, St);
        Props1 ->
            {Props2, Found1} = entries(maps:next(maps:iterator(Props1)), [], Props1, Found),
            {Elems1, Found2} = elements(Elems, Found1),
            {{?SOBJECT_TAG, Kind, Proto, Props2, Elems1, true}, Found2, St}
    end.

entries({Slot, [V | Meta], Rest}, Changed, Props, Found) when ?IS_HANDLE(V) ->
    {V1, Found1} = copy_of(V, Found),
    entries(maps:next(Rest), [{Slot, [V1 | Meta]} | Changed], Props, Found1);
entries({Slot, {Text, V, Meta}, Rest}, Changed, Props, Found) when ?IS_HANDLE(V) ->
    {V1, Found1} = copy_of(V, Found),
    entries(maps:next(Rest), [{Slot, {Text, V1, Meta}} | Changed], Props, Found1);
entries({_, [V | _], _}, _, _, _) when ?IS_SYMBOL(V) -> throw(not_plain);
entries({_, {_, V, _}, _}, _, _, _) when ?IS_SYMBOL(V) -> throw(not_plain);
entries({_, _, Rest}, Changed, Props, Found) -> entries(maps:next(Rest), Changed, Props, Found);
entries(none, [], Props, Found) -> {Props, Found};
entries(none, Changed, Props, Found) -> {maps:merge(Props, maps:from_list(Changed)), Found}.

elements(?ELEMS_NONE, Found) -> {?ELEMS_NONE, Found};
elements({?ELEMS_DENSE, Items}, Found) ->
    {Items1, Found1} = items(Items, Found),
    {{?ELEMS_DENSE, Items1}, Found1};
elements({?ELEMS_SHIFTED, Offset, Items}, Found) ->
    {Items1, Found1} = items(Items, Found),
    {{?ELEMS_SHIFTED, Offset, Items1}, Found1};
elements({?ELEMS_SPARSE, Items} = Elems, Found) ->
    {Places, Vs} = lists:unzip(maps:to_list(Items)),
    case values(Vs, Found) of
        {unchanged, _} -> {Elems, Found};
        {Vs1, Found1} -> {{?ELEMS_SPARSE, maps:from_list(lists:zip(Places, Vs1))}, Found1}
    end.

%% any other object, by the names that Object.keys lists. As is what an array gets
%% for its kind and prototype
by_name(Cell, As, Found, St) ->
    case arc_rt_copying_ffi:all_pairs(St, Cell) of
        miss -> throw(not_plain);
        Pairs ->
            {Keys, Vs} = lists:unzip([Pair || {K, _} = Pair <- Pairs, not is_symbol(K)]),
            {Pairs1, Found1} = case values(Vs, Found) of
                {unchanged, _} -> {lists:zip(Keys, Vs), Found};
                {Vs1, After} -> {lists:zip(Keys, Vs1), After}
            end,
            Made = case As of
                {{?ARRAYOBJ_TAG, _} = Kind, Proto} ->
                    arc_rt_copying_ffi:filled_from(St, bare(Kind, Proto), Pairs1);
                _ -> arc_rt_copying_ffi:object_of(St, Pairs1)
            end,
            case Made of
                {Cell1, St1} -> {Cell1, Found1, St1};
                not_plain -> throw(not_plain)
            end
    end.

table(Table, Found) ->
    {Keys, Vs} = lists:unzip(arc_ordered_entries_ffi:to_list(Table, 0)),
    case values(Keys ++ Vs, Found) of
        {unchanged, _} -> {Table, Found};
        {Both, Found1} ->
            {Keys1, Vs1} = lists:split(length(Keys), Both),
            {arc_ordered_entries_ffi:from_list(lists:zip(Keys1, Vs1)), Found1}
    end.

items(Items, Found) -> arc_tree_array_ffi:map_leaves(fun leaf/2, Found, Items).

leaf(Leaf, Found) ->
    case values(tuple_to_list(Leaf), Found) of
        {unchanged, _} = Same -> Same;
        {Values, Found1} -> {list_to_tuple(Values), Found1}
    end.

%% these values with the copy of each object in its place, or unchanged without any
values(Values, Found) ->
    case holds_object(Values) of
        false -> {unchanged, Found};
        true -> lists:mapfoldl(fun value/2, Found, Values)
    end.

holds_object([V | _]) when ?IS_HANDLE(V) -> true;
holds_object([V | _]) when ?IS_SYMBOL(V) -> throw(not_plain);
holds_object([_ | Values]) -> holds_object(Values);
holds_object([]) -> false.

value(V, Found) when ?IS_HANDLE(V) -> copy_of(V, Found);
value(V, _) when ?IS_SYMBOL(V) -> throw(not_plain);
value(V, Found) -> {V, Found}.

copy_of(Id, {Seen, Next, Later} = Found) ->
    case Seen of
        #{Id := Copy} -> {Copy, Found};
        _ -> {Next, {Seen#{Id => Next}, Next + 1, [Id | Later]}}
    end.

%% what the collector hears of large ones
weight(Cells) -> weight(Cells, 0).

weight([{?SARRAY_TAG, {?VEC_TAG, Len, _, _, _, _}, _} | Cells], Sum) -> weight(Cells, Sum + Len);
weight([{?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, {_, {?VEC_TAG, Len, _, _, _, _}}, _} | Cells], Sum) ->
    weight(Cells, Sum + Len);
weight([{?SOBJECT_TAG, {Tag, Table}, _, _, _, _} | Cells], Sum)
  when (Tag =:= ?MAPOBJ_TAG orelse Tag =:= ?SETOBJ_TAG), not ?IS_FEW(Table) ->
    weight(Cells, Sum + element(?ORDERED_NEXT_SEQ, Table) bsl 2);
weight([_ | Cells], Sum) -> weight(Cells, Sum);
weight([], Sum) -> Sum.

realm(St) -> element(?AGENT_REALM, St).
object_proto(St) -> ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, realm(St)).
array_proto(St) -> ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, realm(St)).
