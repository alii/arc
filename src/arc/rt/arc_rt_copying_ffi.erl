%% copies and lists of an object's properties when those are plain data, in which
%% case nothing a program wrote can run along the way. The exports say copy_miss or
%% not_plain for what the general path in obj.gleam has to do
-module(arc_rt_copying_ffi).
-export([copy/3, assign/3, rest/3, keys/2, values/2, entries/2, rows/2, array_of_rows/2, from_entries/2, for_in/2,
         listed/3, next_listed/2]).

-include("arc_rt_layout.hrl").

-compile({inline, [with_cells/2, shape_of/2]}).

%% object spread onto a fresh literal
copy(St, TId, SId) when ?IS_HANDLE(SId), ?IS_HANDLE(TId) ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(TId, Cells),
    Source = arc_rt_arena_ffi:get(SId, Cells),
    case same_but_proto(St, bare_proto(Target), Source) of
        miss -> copy_each(St, Cells, TId, Target, all_pairs(St, Source));
        NewCell -> {copied, with_cells(St, arc_rt_arena_ffi:set(TId, NewCell, Cells))}
    end;
copy(_, _, _) -> copy_miss.

%% the prototype of a plain object with nothing in it yet
bare_proto({{_, _}, Proto}) -> Proto;
bare_proto({?SOBJECT_TAG, ?ORDINARY, Proto, Props, ?ELEMS_NONE, true}) when Props =:= #{} -> Proto;
bare_proto(_) -> miss.

%% a copy that is all there is to its object is its source but for the prototype,
%% when that has a shape, or more properties than a shape holds
same_but_proto(_, miss, _) -> miss;
same_but_proto(St, Proto, Source) when ?IS_SHAPED(Source) ->
    case element(?SHAPE_COPIES, shape_of(St, Source)) of
        true when not (?CAN_GROW(Source)) ->
            setelement(1, setelement(2, Source, Proto), element(4, ?HELD_SHAPE(Source)));
        true when ?SHAPED_PROTO(Source) =:= Proto -> Source;
        true -> setelement(2, Source, Proto);
        false -> miss
    end;
same_but_proto(_, Proto, {?SOBJECT_TAG, ?ORDINARY, _, Props, Elems, _})
  when map_size(Props) > ?MAX_SHAPE_SLOTS; Elems =/= ?ELEMS_NONE ->
    case all_as_assigned(maps:next(maps:iterator(Props)), true) of
        true -> {?SOBJECT_TAG, ?ORDINARY, Proto, Props, Elems, true};
        locked -> {?SOBJECT_TAG, ?ORDINARY, Proto, unlocked(Props), Elems, true};
        false -> miss
    end;
same_but_proto(_, _, _) -> miss.

%% whether every entry is a property as an assignment makes them, or locked when some
%% are that but for what may be done to them
all_as_assigned({_, [_ | Meta], Rest}, So) when ?IS_PLAIN_META(Meta) ->
    all_as_assigned(maps:next(Rest), So);
all_as_assigned({_, [_ | Meta], Rest}, _) when ?IS_ENUMERABLE(Meta) ->
    all_as_assigned(maps:next(Rest), locked);
all_as_assigned({Slot, {_, _, Meta}, Rest}, So)
  when ?IS_PLAIN_META(Meta), not ?IS_PRIVATE_SLOT(Slot) ->
    all_as_assigned(maps:next(Rest), So);
all_as_assigned({Slot, {_, _, Meta}, Rest}, _)
  when ?IS_ENUMERABLE(Meta), not ?IS_PRIVATE_SLOT(Slot) ->
    all_as_assigned(maps:next(Rest), locked);
all_as_assigned(none, So) -> So;
all_as_assigned(_, _) -> false.

unlocked(Props) ->
    maps:map(fun(_, [V | Meta]) -> [V | Meta bor ?PLAIN_FLAGS];
                (_, {Text, V, Meta}) -> {Text, V, Meta bor ?PLAIN_FLAGS}
             end, Props).

copy_each(_, _, _, _, miss) -> copy_miss;
copy_each(St, Cells, Id, Target, [{{?KEY_INDEX, _}, _} | _] = Pairs) ->
    case 'arc@rt@obj':as_sobject(arc_rt_store_ffi:opened(Target)) of
        {?SOBJECT_TAG, ?ORDINARY, _, Props, Elems, true} = Dictionary ->
            case merge_numbers(Pairs, Props, Elems) of
                miss -> copy_miss;
                {Named, Elems1} ->
                    copy_each(St, Cells, Id, setelement(?SOBJECT_ELEMENTS, Dictionary, Elems1),
                              Named)
            end;
        _ -> copy_miss
    end;
copy_each(St, Cells, Id, {?SOBJECT_TAG, ?ORDINARY, _, Props, _, true} = Target, Pairs) ->
    case merge_pairs(Pairs, Props, element(?AGENT_PROP_SEQ, St)) of
        miss -> copy_miss;
        {Props1, Seq} ->
            NewCell = setelement(?SOBJECT_PROPS, Target, Props1),
            {copied, setelement(?AGENT_PROP_SEQ,
                                with_cells(St, arc_rt_arena_ffi:set(Id, NewCell, Cells)), Seq)}
    end;
copy_each(St, Cells, Id, Target, Pairs) when ?IS_SHAPED(Target) ->
    case shaped_merge(Pairs, ?STORED(?STORE_SHAPES, St), Target) of
        miss -> copy_miss;
        NewCell -> {copied, with_cells(St, arc_rt_arena_ffi:set(Id, NewCell, Cells))}
    end;
copy_each(_, _, _, _, _) -> copy_miss.

merge_numbers([{{?KEY_INDEX, I}, _} | _], Props, _) when is_map_key(?INDEX_SLOT(I), Props) -> miss;
merge_numbers([{{?KEY_INDEX, I}, V} | Pairs], Props, Elems) ->
    merge_numbers(Pairs, Props, arc_rt_elements_ffi:set_numbered(Elems, I, V));
merge_numbers(Named, _, Elems) -> {Named, Elems}.

merge_pairs([], Props, Seq) -> {Props, Seq};
merge_pairs([{K, V} | Rest], Props, Seq) ->
    case Props of
        #{?KEY_ID(K) := [_ | Meta]} ->
            merge_pairs(Rest, Props#{?KEY_ID(K) := [V | Meta bor ?PLAIN_FLAGS]}, Seq);
        #{?KEY_ID(K) := {T, _, Meta}} when ?IS_TEXT_OF(T, K) ->
            merge_pairs(Rest, Props#{?KEY_ID(K) := {T, V, Meta bor ?PLAIN_FLAGS}}, Seq);
        #{?KEY_ID(K) := _} -> miss;
        _ ->
            merge_pairs(Rest, Props#{?KEY_ID(K) => ?NAMED_ENTRY(K, V, Seq)}, Seq + 1)
    end.

%% follows shape transitions that exist already; the long way makes new ones
shaped_merge([], _, Cell) -> Cell;
shaped_merge([{K, V} | Pairs], Shapes, Cell) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
            shaped_merge(Pairs, Shapes, ?SLOT_SET(Cell, Off, V));
        {Sid, _} ->
            case arc_rt_obj_ffi:shaped_next(Shapes, Sid, K) of
                miss -> miss;
                To -> shaped_merge(Pairs, Shapes, ?SLOT_ADDED(Cell, To, V))
            end;
        _ -> miss
    end.

%% what of an object a copy gets, in the order it was added, unless there are
%% getters to run or indices, which come first
source_pairs(_, {?SOBJECT_TAG, Kind, _, Props, ?ELEMS_NONE, _}) when ?IS_PLAIN_KIND(Kind) ->
    case plain_entries(maps:to_list(Props), []) of
        miss -> miss;
        Pairs -> [{K, V} || {_, K, V} <- lists:keysort(1, Pairs)]
    end;
source_pairs(St, Cell) when ?IS_SHAPED(Cell) ->
    with_slots(element(?SHAPE_KEYS, shape_of(St, Cell)), tuple_size(Cell), Cell, []);
source_pairs(_, _) -> miss.

%% and with those that have a number for a name, which come first
all_pairs(St, {?SOBJECT_TAG, Kind, _, _, Elems, _} = Cell)
  when Elems =/= ?ELEMS_NONE, ?IS_PLAIN_KIND(Kind) ->
    case source_pairs(St, setelement(?SOBJECT_ELEMENTS, Cell, ?ELEMS_NONE)) of
        miss -> miss;
        Pairs -> [{{?KEY_INDEX, I}, V} || {I, V} <- arc_rt_elements_ffi:numbered(Elems)] ++ Pairs
    end;
all_pairs(St, Cell) -> source_pairs(St, Cell).

%% the last key added comes first, and has the last value
with_slots([K | Keys], N, Cell, Pairs)
  when element(1, K) =:= ?KEY_NAMED; element(1, K) =:= ?KEY_SYMBOL ->
    with_slots(Keys, N - 1, Cell, [{K, element(N, Cell)} | Pairs]);
with_slots([_ | Keys], N, Cell, Pairs) -> with_slots(Keys, N - 1, Cell, Pairs);
with_slots([], _, _, Pairs) -> Pairs.

shape_of(St, Cell) -> map_get(?SHAPE_ID(Cell), ?STORED(?STORE_SHAPES, St)).

%% a key in its own slot has the slot as its id
plain_entries([{Slot, [V | Meta]} | Rest], Acc) ->
    case ?IS_ENUMERABLE(Meta) of
        true ->
            K = {?KEY_NAMED, Slot, arc_bytecode_key_ffi:spelled(Slot)},
            plain_entries(Rest, [{?META_SEQ(Meta), K, V} | Acc]);
        false -> plain_entries(Rest, Acc)
    end;
plain_entries([{Slot, {Text, V, Meta}} | Rest], Acc)
  when ?IS_NAMED_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) ->
    case ?IS_ENUMERABLE(Meta) of
        true ->
            Tag = if Slot < 0 -> ?KEY_SYMBOL; true -> ?KEY_NAMED end,
            plain_entries(Rest, [{?META_SEQ(Meta), {Tag, Slot, Text}, V} | Acc]);
        false -> plain_entries(Rest, Acc)
    end;
plain_entries([{Slot, _} | Rest], Acc) when ?IS_PRIVATE_SLOT(Slot) -> plain_entries(Rest, Acc);
plain_entries([], Acc) -> Acc;
plain_entries(_, _) -> miss.

%% Object.assign of plain data onto an object that takes it without running any
%% code. Nothing tells how much of it was there already, so the general path can
%% start over after a miss
assign(St, To, SId) when ?IS_HANDLE(SId), ?IS_HANDLE(To) ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(To, Cells),
    Source = arc_rt_arena_ffi:get(SId, Cells),
    case same_but_proto(St, bare_proto(Target), Source) of
        miss -> assign_each(St, Cells, To, Target, all_pairs(St, Source));
        NewCell ->
            case not has_proto_key(NewCell) andalso takes_any_name(St, ?PROTO_OF(NewCell)) of
                true -> {copied, with_cells(St, arc_rt_arena_ffi:set(To, NewCell, Cells))};
                false -> assign_each(St, Cells, To, Target, all_pairs(St, Source))
            end
    end;
assign(_, _, _) -> copy_miss.

%% writing this key sets the prototype of an object instead
has_proto_key(Cell) when ?IS_SHAPED(Cell) -> is_map_key(?KEY_ID(?PROTO_KEY), ?OFFSETS(Cell));
has_proto_key(Cell) -> is_map_key(?KEY_ID(?PROTO_KEY), element(?SOBJECT_PROPS, Cell)).

%% whether a chain is known to leave every write alone but one to __proto__
takes_any_name(_, ?NONE) -> true;
takes_any_name(St, {?SOME, Id}) ->
    case ?STORED(?STORE_PLAIN_WRITE_PROTOS, St) of
        #{Id := nil} -> true;
        _ -> false
    end.

assign_each(_, _, _, _, miss) -> copy_miss;
assign_each(St, _, To, _, [{{?KEY_INDEX, _}, _} | _] = Pairs) -> assign_kept(Pairs, St, To);
assign_each(St, Cells, Id, Target, Pairs) when ?IS_SHAPED(Target) ->
    case assign_shaped(Pairs, St, Cells, Target) of
        miss -> copy_miss;
        {St1, NewCell} -> {copied, with_cells(St1, arc_rt_arena_ffi:set(Id, NewCell, Cells))}
    end;
assign_each(St, _, To, _, Pairs) -> assign_kept(Pairs, St, To).

assign_shaped([], St, _, Cell) -> {St, Cell};
assign_shaped([{K, V} | Pairs], St, Cells, Cell) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
            assign_shaped(Pairs, St, Cells, ?SLOT_SET(Cell, Off, V));
        {Sid, _} ->
            case arc_rt_obj_ffi:shaped_next(?STORED(?STORE_SHAPES, St), Sid, K) of
                miss -> miss;
                To ->
                    case arc_rt_obj_ffi:chain_takes_named_write(St, Cells, ?SHAPED_PROTO(Cell),
                                                                K) of
                        false -> miss;
                        Free ->
                            assign_shaped(Pairs, arc_rt_obj_ffi:remembering(Free, St), Cells,
                                          ?SLOT_ADDED(Cell, To, V))
                    end
            end;
        {_, #{?KEY_ID(K) := {SK, Off}}, Integrity, _}
          when Integrity =/= ?FROZEN, ?SAME_TEXT(SK, K) ->
            assign_shaped(Pairs, St, Cells, ?SLOT_SET(Cell, Off, V));
        _ -> miss
    end.

assign_kept([], St, _) -> {copied, St};
assign_kept([{K, V} | Pairs], St, To) ->
    Kept = case K of
        {?KEY_INDEX, I} -> arc_rt_obj_ffi:set_elem(St, To, I, V);
        _ -> arc_rt_obj_ffi:set_prop_own_data(St, To, K, V)
    end,
    case Kept of
        miss -> copy_miss;
        St1 -> assign_kept(Pairs, St1, To)
    end.

%% the object a rest pattern makes of plain data without the keys that are Bound
rest(St, Id, Bound) when ?IS_HANDLE(Id) ->
    case source_pairs(St, arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St))) of
        miss -> not_plain;
        Pairs ->
            Left = [Pair || {K, _} = Pair <- Pairs, not lists:member(K, Bound)],
            case shape_through(Left, ?STORED(?STORE_SHAPES, St), ?PLAIN_EMPTY_HELD) of
                miss ->
                    case 'arc@rt@obj':shape_through(St, [K || {K, _} <- Left]) of
                        {?SOME, {Shape, St1}} -> new_rest(St1, Shape, Left);
                        ?NONE -> not_plain
                    end;
                Shape -> new_rest(St, Shape, Left)
            end
    end;
rest(_, _, _) -> not_plain.

new_rest(St, Shape, Pairs) ->
    Proto = ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)),
    made(St, list_to_tuple([Shape, Proto | [V || {_, V} <- Pairs]])).

%% follows shape transitions that exist already, for keys that are all new
shape_through([], _, Shape) -> Shape;
shape_through([{K, _} | Rest], Shapes, {Sid, _}) ->
    case arc_rt_obj_ffi:shaped_next(Shapes, Sid, K) of
        miss -> miss;
        To -> shape_through(Rest, Shapes, To)
    end.

%% Object.keys as a new array. That of an object with a shape is the same tuple
%% as last time
keys(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            {Names, St1} = names(St, Cell),
            array_of(St1, Names);
        {?SARRAY_TAG, Items, _} -> indices(St, arc_tree_array_ffi:to_list(Items));
        {?SARGUMENTS_TAG, Items, _, _} -> indices(St, arc_tree_array_ffi:to_list(Items));
        Cell ->
            case all_pairs(St, Cell) of
                miss -> not_plain;
                Pairs -> array_of(St, arc_tree_array_ffi:from_list(named(Pairs, fun(K, _) -> K end)))
            end
    end;
keys(_, _) -> not_plain.

indices(St, Items) -> array_of(St, arc_tree_array_ffi:from_list(indices(Items, 0, []))).

indices([?ELEMS_HOLE | Items], I, Acc) -> indices(Items, I + 1, Acc);
indices([_ | Items], I, Acc) -> indices(Items, I + 1, [integer_to_binary(I) | Acc]);
indices([], _, Acc) -> lists:reverse(Acc).

%% and Object.values, which needs no more than the slots when all have a name
values(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            {Names, St1} = names(St, Cell),
            case tuple_size(Names) =:= ?SLOT_COUNT(Cell) of
                true -> array_of(St1, list_to_tuple(?SLOT_VALUES(Cell)));
                false -> values_of(St1, Cell)
            end;
        {?SARRAY_TAG, Items, _} ->
            Values = arc_tree_array_ffi:to_list(Items),
            case lists:member(?ELEMS_HOLE, Values) of
                true ->
                    array_of(St, arc_tree_array_ffi:from_list([V || V <- Values, V =/= ?ELEMS_HOLE]));
                false -> array_of(St, Items)
            end;
        {?SARGUMENTS_TAG, Items, _, _} -> array_of(St, Items);
        Cell -> values_of(St, Cell)
    end;
values(_, _) -> not_plain.

values_of(St, Cell) ->
    case all_pairs(St, Cell) of
        miss -> not_plain;
        Pairs -> array_of(St, arc_tree_array_ffi:from_list(named(Pairs, fun(_, V) -> V end)))
    end.

entries(St, Id) ->
    case rows(St, Id) of
        miss -> not_plain;
        Rows -> array_of_rows(St, Rows)
    end.

%% {key, value} of each, or miss
rows(St, Id) when ?IS_HANDLE(Id) ->
    case all_pairs(St, arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St))) of
        miss -> miss;
        Pairs -> named(Pairs, fun(K, V) -> {K, V} end)
    end;
rows(_, _) -> miss.

array_of_rows(St, Pairs) ->
    {Rows, Cells, Next} = add_rows(Pairs, array_proto(St), element(?AGENT_CELLS, St),
                                   element(?AGENT_NEXT_ID, St), []),
    array_of(setelement(?AGENT_NEXT_ID, with_cells(St, Cells), Next),
             arc_tree_array_ffi:from_list(Rows)).

%% the object that Object.fromEntries makes of V
from_entries(St, V) ->
    case arc_rt_iteration_ffi:entries(St, V) of
        {plain, Entries, St1} ->
            case keyed(Entries) of
                miss -> not_plain;
                Pairs -> of_pairs(St1, Pairs)
            end;
        observable -> not_plain
    end.

%% a key that is an index, a symbol or still to be made a string is left alone
keyed([{K, V} | Entries]) when ?IS_STR(K) ->
    case arc_rt_val_ffi:property_key_of(K) of
        {?KEY_NAMED, _, _} = Key ->
            case keyed(Entries) of
                miss -> miss;
                Pairs -> [{Key, V} | Pairs]
            end;
        _ -> miss
    end;
keyed([]) -> [];
keyed(_) -> miss.

of_pairs(St, Pairs) ->
    Empty = {?PLAIN_EMPTY_HELD, ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St))},
    case length(Pairs) =< ?MAX_SHAPE_SLOTS
         andalso shaped_merge(Pairs, ?STORED(?STORE_SHAPES, St), Empty) of
        miss ->
            case 'arc@rt@obj':shape_through(St, keys_of(Pairs, #{})) of
                {?SOME, {_, St1}} ->
                    made(St1, shaped_merge(Pairs, ?STORED(?STORE_SHAPES, St1), Empty));
                ?NONE -> dictionary_of(St, Pairs, element(2, Empty))
            end;
        false -> dictionary_of(St, Pairs, element(2, Empty));
        Cell -> made(St, Cell)
    end.

%% each once
keys_of([{K, _} | Pairs], Seen) when is_map_key(K, Seen) -> keys_of(Pairs, Seen);
keys_of([{K, _} | Pairs], Seen) -> [K | keys_of(Pairs, Seen#{K => true})];
keys_of([], _) -> [].

dictionary_of(St, Pairs, Proto) ->
    case merge_pairs(Pairs, #{}, element(?AGENT_PROP_SEQ, St)) of
        miss -> not_plain;
        {Props, Seq} ->
            made(setelement(?AGENT_PROP_SEQ, St, Seq),
                 {?SOBJECT_TAG, ?ORDINARY, Proto, Props, ?ELEMS_NONE, true})
    end.

add_rows([KV | Left], Proto, Cells, Id, Rows) ->
    Cells1 = arc_rt_arena_ffi:set(Id, {?SARRAY_TAG, KV, Proto}, Cells),
    add_rows(Left, Proto, Cells1, Id + 1, [Id | Rows]);
add_rows([], _, Cells, Id, Rows) -> {lists:reverse(Rows), Cells, Id}.

%% Of(Name, Value) for what has a name and not a symbol
named([{{?KEY_NAMED, _, Text}, V} | Pairs], Of) ->
    [Of(arc_rt_js_string_ffi:from_text(Text), V) | named(Pairs, Of)];
named([{{?KEY_INDEX, I}, V} | Pairs], Of) -> [Of(integer_to_binary(I), V) | named(Pairs, Of)];
named([_ | Pairs], Of) -> named(Pairs, Of);
named([], _) -> [].

array_of(St, Items) -> made(St, {?SARRAY_TAG, Items, array_proto(St)}).

array_proto(St) -> ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)).

made(St, Cell) ->
    {Handle, St1} = arc_rt_store_ffi:cell_new(St, Cell),
    {made, Handle, St1}.

%% the names a shape lists, as js strings. Its first listing leaves them there
names(St, Cell) ->
    Shape = shape_of(St, Cell),
    case element(?SHAPE_NAMES, Shape) of
        {?SOME, Names} -> {Names, St};
        ?NONE ->
            Names = list_to_tuple(lists:foldl(fun named_first/2, [], element(?SHAPE_KEYS, Shape))),
            Shapes = ?STORED(?STORE_SHAPES, St),
            Shape1 = setelement(?SHAPE_NAMES, Shape, {?SOME, Names}),
            {Names, ?SET_STORED(?STORE_SHAPES, St, Shapes#{?SHAPE_ID(Cell) := Shape1})}
    end.

named_first({?KEY_NAMED, _, Text}, Names) -> [arc_rt_js_string_ffi:from_text(Text) | Names];
named_first(_, Names) -> Names.

%% §14.7.5.9 key list when the whole chain is plain named data
for_in(St, Obj) when ?IS_HANDLE(Obj) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case lists_nothing(Cells, ?SHAPED_PROTO(Cell), ?MAX_PROTO_HOPS) of
                true ->
                    {Names, St1} = names(St, Cell),
                    {plain_keys, tuple_to_list(Names), St1};
                false -> for_in_whole(St, Cells, Obj)
            end;
        _ -> for_in_whole(St, Cells, Obj)
    end;
for_in(St, Nothing) when ?IS_NULLISH(Nothing) -> {plain_keys, [], St};
for_in(_, _) -> miss.

%% the keys that a loop over Obj has yet to go to. An object that still has the shape
%% it had at the start has them all
listed(St, Obj, Keys) ->
    Shape = case ?IS_HANDLE(Obj)
                 andalso arc_rt_arena_ffi:get(Obj, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> ?SHAPE_ID(Cell);
        _ -> none
    end,
    {for_in, Keys, Obj, Shape}.

%% the next of them, without those whose property is gone
next_listed(St, {for_in, [Key | Keys], Obj, Shape}) when ?IS_HANDLE(Obj) ->
    Cells = element(?AGENT_CELLS, St),
    Left = {for_in, Keys, Obj, Shape},
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?SHAPE_ID(Cell) =:= Shape -> {Key, Left};
        _ ->
            case may_have(Cells, {?SOME, Obj}, arc_rt_val_ffi:property_key_of(Key),
                          ?MAX_PROTO_HOPS) of
                true -> {Key, Left};
                false -> next_listed(St, Left)
            end
    end;
next_listed(_, {for_in, [Key | Keys], Obj, Shape}) -> {Key, {for_in, Keys, Obj, Shape}};
next_listed(_, _) -> done.

%% false only when nothing on the chain has K, and no code of the program could tell
may_have(_, ?NONE, _, _) -> false;
may_have(_, _, _, 0) -> true;
may_have(Cells, {?SOME, Id}, K, Fuel) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            has_slot(Cell, K) orelse may_have(Cells, ?SHAPED_PROTO(Cell), K, Fuel - 1);
        {?SARRAY_TAG, Items, Proto} ->
            has_element({?ELEMS_DENSE, Items}, K) orelse may_have(Cells, Proto, K, Fuel - 1);
        {?SOBJECT_TAG, Kind, Proto, Props, Els, _} ->
            arc_rt_prop_map_ffi:has_key(Props, K) orelse has_element(Els, K)
                orelse not arc_rt_obj_ffi:index_writes_pass(Kind)
                orelse may_have(Cells, Proto, K, Fuel - 1);
        _ -> true
    end.

has_slot(_, {?KEY_INDEX, _}) -> false;
has_slot(Cell, K) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, _}} -> ?SAME_TEXT(SK, K);
        _ -> false
    end.

has_element(Els, {?KEY_INDEX, I}) -> ?ELEM_AT(Els, I) =/= ?ELEMS_HOLE;
has_element(_, _) -> false.

%% whether a chain has no property that a loop could come by, which is most often so
lists_nothing(_, ?NONE, _) -> true;
lists_nothing(Cells, {?SOME, Id}, Fuel) when Fuel > 0 ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {Held, Proto} when is_tuple(Held) -> lists_nothing(Cells, Proto, Fuel - 1);
        {?SOBJECT_TAG, Kind, Proto, Props, ?ELEMS_NONE, _} when ?IS_PLAIN_KIND(Kind) ->
            all_hidden(maps:values(Props)) andalso lists_nothing(Cells, Proto, Fuel - 1);
        _ -> false
    end;
lists_nothing(_, _, _) -> false.

all_hidden([[_ | Meta] | Entries]) when not ?IS_ENUMERABLE(Meta) -> all_hidden(Entries);
all_hidden([{_, _, Meta} | Entries]) when not ?IS_ENUMERABLE(Meta) -> all_hidden(Entries);
all_hidden([{_, Accessor} | Entries])
  when not element(?ACCESSORPROPERTY_ENUMERABLE, Accessor) ->
    all_hidden(Entries);
all_hidden(Left) -> Left =:= [].

for_in_whole(St, Cells, Obj) ->
    case for_in_chain(St, Cells, {?SOME, Obj}, [], [], ?MAX_PROTO_HOPS) of
        miss -> miss;
        Keys -> {plain_keys, [arc_rt_js_string_ffi:from_text(K) || K <- Keys], St}
    end.

%% Keys is what was found further down, where all the names in Below were. They
%% hide the same names up here
for_in_chain(_, _, ?NONE, Keys, _, _) -> Keys;
for_in_chain(_, _, _, _, _, 0) -> miss;
for_in_chain(St, Cells, {?SOME, Id}, Keys, Below, Fuel) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            Keys0 = element(?SHAPE_KEYS, shape_of(St, Cell)),
            Own = lists:reverse([Text || {?KEY_NAMED, _, Text} <- Keys0]),
            for_in_next(St, Cells, ?SHAPED_PROTO(Cell), Own, [], Keys, Below, Fuel);
        {?SOBJECT_TAG, Kind, Proto, Props, Elems, _}
          when ?IS_PLAIN_KIND(Kind); Kind =:= ?GLOBALOBJ ->
            case for_in_named(maps:to_list(Props), [], []) of
                miss -> miss;
                {Named, Hidden} ->
                    Own = [integer_to_binary(I) || {I, _} <- arc_rt_elements_ffi:numbered(Elems)]
                        ++ Named,
                    for_in_next(St, Cells, Proto, Own, Hidden, Keys, Below, Fuel)
            end;
        _ -> miss
    end.

%% most often only the object itself has any
for_in_next(St, Cells, Proto, [], Hidden, Keys, Below, Fuel) ->
    for_in_chain(St, Cells, Proto, Keys, [Hidden | Below], Fuel - 1);
for_in_next(St, Cells, Proto, Own, Hidden, Keys, Below, Fuel) ->
    Keys1 = case Below of
        [] -> Own;
        _ ->
            Seen = #{K => [] || Names <- Below, K <- Names},
            Keys ++ [K || K <- Own, not is_map_key(K, Seen)]
    end,
    for_in_chain(St, Cells, Proto, Keys1, [Own, Hidden | Below], Fuel - 1).

%% enumerable named keys by seq plus hidden
for_in_named([], Enum, Hidden) ->
    {[K || {_, K} <- lists:keysort(1, Enum)], Hidden};
for_in_named([{Slot, [_ | Meta]} | Rest], Enum, Hidden) ->
    for_in_named(arc_bytecode_key_ffi:spelled(Slot), Meta, Rest, Enum, Hidden);
for_in_named([{Slot, {K, _, Meta}} | Rest], Enum, Hidden) when ?IS_NAMED_SLOT(Slot) ->
    for_in_named(K, Meta, Rest, Enum, Hidden);
for_in_named([{Slot, {K, Accessor}} | Rest], Enum, Hidden) when ?IS_NAMED_SLOT(Slot) ->
    case element(?ACCESSORPROPERTY_ENUMERABLE, Accessor) of
        true ->
            for_in_named(Rest, [{element(?ACCESSORPROPERTY_SEQ, Accessor), K} | Enum], Hidden);
        false -> for_in_named(Rest, Enum, [K | Hidden])
    end;
for_in_named([{Slot, _} | Rest], Enum, Hidden) when not ?IS_INDEX_SLOT(Slot), not ?IS_NAMED_SLOT(Slot) ->
    for_in_named(Rest, Enum, Hidden);
for_in_named(_, _, _) -> miss.

for_in_named(K, Meta, Rest, Enum, Hidden) when ?IS_ENUMERABLE(Meta) ->
    for_in_named(Rest, [{?META_SEQ(Meta), K} | Enum], Hidden);
for_in_named(K, _, Rest, Enum, Hidden) -> for_in_named(Rest, Enum, [K | Hidden]).

with_cells(St, Cells) when tuple_size(St) =:= ?AGENT_SIZE -> setelement(?AGENT_CELLS, St, Cells).
