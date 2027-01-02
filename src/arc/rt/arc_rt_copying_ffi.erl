%% copies and lists of an object's properties when those are plain data, in which
%% case nothing a program wrote can run along the way. The exports say copy_miss or
%% not_plain for what the general path in obj.gleam has to do
-module(arc_rt_copying_ffi).
-export([copy/3, add/3, lists_nothing_else/1, assign/3, rest/3, keys/2, values/2, entries/2,
         rows/2, array_of_rows/2,
         from_entries/2, for_in/2, loop/2, loop_start/2, loop_next/2, listed/3, next_listed/2, items/2, names/2,
         array_of/2, in_order/2, same_but_proto/3, all_pairs/2, of_pairs/2, of_names/2,
         shape_of/2, as_assigned/1, object_of/2, filled_from/3]).

-include("arc_rt_layout.hrl").

-compile({inline, [with_cells/2, shape_of/2, item/3, plain_entry/4, with_cells_copied/4,
                   takes_write/5, as_items/3]}).

%% up to this many next to an array's elements are looked at first
-define(FEW_NAMES, 9).
%% an object of these has no properties of its own but hidden ones
-define(HAS_NO_PROPERTIES(Cell),
        (element(1, Cell) =:= ?SCLOSURE_TAG orelse element(1, Cell) =:= ?SPROMISE_TAG
         orelse element(1, Cell) =:= ?SGENERATOR_TAG orelse element(1, Cell) =:= ?SBUFFER_TAG)).

%% object spread onto a fresh literal
copy(St, TId, SId) when ?IS_HANDLE(SId), ?IS_HANDLE(TId) ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(TId, Cells),
    Source = as_items(St, SId, arc_rt_arena_ffi:get(SId, Cells)),
    case same_but_proto(St, bare_proto(Target), Source) of
        miss ->
            case numbers_onto(Target, Source) of
                miss -> copy_miss;
                Target1 ->
                    Names = all_pairs(St, without_numbers(Source)),
                    copy_each(St, Cells, TId, Target1, Source, Names)
            end;
        NewCell -> whole_copied(St, Cells, TId, NewCell)
    end;
copy(_, _, _) -> copy_miss.

%% Pairs onto an object literal that no code of the program can have seen yet
add(St, Id, Pairs) ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(Id, Cells),
    case object_proto(St) =:= bare_proto(Target) andalso object_of(St, Pairs) of
        {Cell, St1} when ?IS_SHAPED(Cell) -> with_cells_copied(St1, Cells, Id, Cell);
        {Cell, St1} -> with_cells_copied(with_entries(St1, Pairs), Cells, Id, Cell);
        _ -> add_each(any_index(Pairs), St, Cells, Id, Target, Pairs)
    end.

%% the long way makes the shapes that are missing
add_each(false, St, Cells, Id, Target, Pairs) when ?IS_SHAPED(Target), ?CAN_GROW(Target) ->
    case shaped_merge(Pairs, ?STORED(?STORE_SHAPES, St), Target) of
        miss -> copy_miss;
        Cell -> with_cells_copied(St, Cells, Id, Cell)
    end;
add_each(false, St, Cells, Id, Target, Pairs) ->
    copy_each(St, Cells, Id, Target, Target, Pairs);
add_each(true, _, _, _, _, _) -> copy_miss.

%% the prototype of a plain object with nothing in it yet
bare_proto({{_, _}, Proto}) -> Proto;
bare_proto({?SOBJECT_TAG, ?ORDINARY, Proto, Props, ?ELEMS_NONE, true}) when Props =:= #{} -> Proto;
bare_proto(_) -> miss.

%% a copy that is all there is to its object is its source but for the prototype,
%% when that has a shape, or elements, or more properties than a shape holds
same_but_proto(_, miss, _) -> miss;
same_but_proto(St, Proto, Source) when ?IS_SHAPED(Source) ->
    case element(?SHAPE_COPIES, shape_of(St, Source)) of
        true when not (?CAN_GROW(Source)) ->
            setelement(1, setelement(2, Source, Proto), element(4, ?HELD_SHAPE(Source)));
        true when ?SHAPED_PROTO(Source) =:= Proto -> Source;
        true -> setelement(2, Source, Proto);
        false -> miss
    end;
same_but_proto(_, Proto, {?SARRAY_TAG, Items, _}) when Items =/= {} ->
    {?SOBJECT_TAG, ?ORDINARY, Proto, #{}, {?ELEMS_DENSE, Items}, true};
same_but_proto(_, Proto, {?SOBJECT_TAG, Kind, _, Props, Elems, _})
  when Kind =:= ?ORDINARY, map_size(Props) > ?MAX_SHAPE_SLOTS;
       Kind =:= ?ORDINARY, Elems =/= ?ELEMS_NONE;
       element(1, Kind) =:= ?ARRAYOBJ_TAG, element(1, Elems) =:= ?ELEMS_DENSE;
       element(1, Kind) =:= ?ARRAYOBJ_TAG, element(1, Elems) =:= ?ELEMS_SPARSE ->
    case as_assigned(Props) of
        miss -> miss;
        Props1 -> {?SOBJECT_TAG, ?ORDINARY, Proto, Props1, Elems, true}
    end;
same_but_proto(_, _, _) -> miss.

%% the properties of a dictionary as assignments would have made them, or miss when some
%% are of a kind that they don't make
as_assigned(Props) ->
    case all_as_assigned(maps:next(maps:iterator(Props)), true) of
        true -> Props;
        locked -> unlocked(Props);
        false -> miss
    end.

%% whether every entry is a property as an assignment makes them, or locked when some
%% are that but for what may be done to them
all_as_assigned({_, [_ | Meta], Rest}, So) when ?IS_PLAIN_META(Meta) ->
    all_as_assigned(?NEXT_ENTRY(Rest), So);
all_as_assigned({_, [_ | Meta], Rest}, _) when ?IS_ENUMERABLE(Meta) ->
    all_as_assigned(?NEXT_ENTRY(Rest), locked);
all_as_assigned({Slot, {_, _, Meta}, Rest}, So)
  when ?IS_PLAIN_META(Meta), not ?IS_PRIVATE_SLOT(Slot) ->
    all_as_assigned(?NEXT_ENTRY(Rest), So);
all_as_assigned({Slot, {_, _, Meta}, Rest}, _)
  when ?IS_ENUMERABLE(Meta), not ?IS_PRIVATE_SLOT(Slot) ->
    all_as_assigned(?NEXT_ENTRY(Rest), locked);
all_as_assigned(none, So) -> So;
all_as_assigned(_, _) -> false.

unlocked(Props) ->
    maps:map(fun(_, [V | Meta]) -> [V | Meta bor ?PLAIN_FLAGS];
                (_, {Text, V, Meta}) -> {Text, V, Meta bor ?PLAIN_FLAGS}
             end, Props).

whole_copied(St, Cells, Id, Cell) when ?IS_SHAPED(Cell) -> with_cells_copied(St, Cells, Id, Cell);
whole_copied(St, Cells, Id, Cell) ->
    with_cells_copied(arc_rt_store_ffi:with_shared(St, Cell), Cells, Id, Cell).

%% the agent once an object got these properties, each in an entry of its own
with_entries(St, [_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _ | _] = Pairs) ->
    arc_rt_store_ffi:weighed(St, length(Pairs) bsl 2);
with_entries(St, _) -> St.

%% names that no shape comes after this one with get one the long way when they had
%% one in the source, or are all there is. A dictionary's make this one a dictionary
copy_each(_, _, _, _, _, miss) -> copy_miss;
copy_each(_, _, _, _, _, [{{?KEY_INDEX, _}, _} | _]) -> copy_miss;
copy_each(St, Cells, Id, {?SOBJECT_TAG, ?ORDINARY, _, Props, _, true} = Target, _, Pairs) ->
    case merge_pairs(Pairs, Props, element(?AGENT_PROP_SEQ, St)) of
        miss -> copy_miss;
        {Props1, Seq} ->
            NewCell = setelement(?SOBJECT_PROPS, Target, Props1),
            with_cells_copied(with_entries(?SET_AGENT(?AGENT_PROP_SEQ, St, Seq), Pairs), Cells,
                              Id, NewCell)
    end;
copy_each(St, Cells, Id, Target, Source, Pairs)
  when ?IS_SHAPED(Target), ?CAN_GROW(Target) ->
    Shapes = ?STORED(?STORE_SHAPES, St),
    case shaped_merge(Pairs, Shapes, Target) of
        miss when ?IS_SHAPED(Source); ?SHAPE_ID(Target) =:= ?PLAIN_EMPTY_SHAPE -> copy_miss;
        miss -> copy_each(St, Cells, Id, devolved(Target), Source, Pairs);
        NewCell -> {copied, with_cells(St, arc_rt_arena_ffi:set(Id, NewCell, Cells))}
    end;
copy_each(_, _, _, _, _, _) -> copy_miss.

devolved(Cell) ->
    {?SOBJECT_TAG, ?ORDINARY, ?SHAPED_PROTO(Cell),
     arc_rt_obj_ffi:shaped_props(?HELD_SHAPE(Cell), Cell), ?ELEMS_NONE, true}.

%% a plain target with the numbers that the source has among its elements, or miss when
%% the target has its own way with one of them
numbers_onto(Target, Source) ->
    case elements_of(Source) of
        ?ELEMS_NONE -> Target;
        Added ->
            case as_dictionary(Target) of
                {?SOBJECT_TAG, _, _, Props, Elems, _} = Dictionary ->
                    case has_slot_of(Props, Added) of
                        true -> miss;
                        false ->
                            setelement(?SOBJECT_ELEMENTS, Dictionary,
                                       merged_numbers(Elems, Added))
                    end;
                miss -> miss
            end
    end.

as_dictionary({?SOBJECT_TAG, ?ORDINARY, _, _, _, true} = Cell) -> Cell;
as_dictionary(Cell) when ?IS_SHAPED(Cell), ?CAN_GROW(Cell) -> devolved(Cell);
as_dictionary(_) -> miss.

elements_of({?SARRAY_TAG, {}, _}) -> ?ELEMS_NONE;
elements_of({?SARRAY_TAG, Items, _}) -> {?ELEMS_DENSE, Items};
elements_of({?SOBJECT_TAG, _, _, _, Elems, _}) -> Elems;
elements_of(_) -> ?ELEMS_NONE.

without_numbers({?SARRAY_TAG, _, Proto}) -> {?SARRAY_TAG, {}, Proto};
without_numbers({?SOBJECT_TAG, _, _, _, _, _} = Cell) ->
    setelement(?SOBJECT_ELEMENTS, Cell, ?ELEMS_NONE);
without_numbers(Cell) -> Cell.

%% whether one of the numbers in Added is kept with the names, as an element that is
%% not plain is
has_slot_of(Props, _) when map_size(Props) =:= 0 -> false;
has_slot_of(Props, {?ELEMS_SPARSE, M}) when map_size(M) < map_size(Props) ->
    lists:any(fun(I) -> is_map_key(?INDEX_SLOT(I), Props) end, maps:keys(M));
has_slot_of(Props, _) -> lists:any(fun(Slot) -> ?IS_INDEX_SLOT(Slot) end, maps:keys(Props)).

merged_numbers(?ELEMS_NONE, {Form, _} = Added)
  when Form =:= ?ELEMS_DENSE; Form =:= ?ELEMS_SPARSE ->
    Added;
merged_numbers({?ELEMS_SPARSE, M}, {?ELEMS_SPARSE, Added}) ->
    {?ELEMS_SPARSE, maps:merge(M, Added)};
merged_numbers(Elems, Added) -> with_numbers(arc_rt_elements_ffi:numbered(Added), Elems).

with_numbers([{I, V} | Numbers], Elems) ->
    with_numbers(Numbers, arc_rt_elements_ffi:set_numbered(Elems, I, V));
with_numbers([], Elems) -> Elems.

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

%% what of an object a copy gets, the indices first and the rest in the order it was added,
%% unless there are getters to run
all_pairs(St, Cell) when ?IS_SHAPED(Cell) ->
    with_slots(element(?SHAPE_KEYS, shape_of(St, Cell)), tuple_size(Cell), Cell, []);
all_pairs(_, {?SARRAY_TAG, Items, _}) -> numbers(arc_rt_elements_ffi:numbered({?ELEMS_DENSE, Items}));
all_pairs(_, {?SOBJECT_TAG, Kind, _, Props, Elems, _})
  when ?IS_PLAIN_KIND(Kind); element(1, Kind) =:= ?ARRAYOBJ_TAG ->
    Numbers = arc_rt_elements_ffi:numbered(Elems),
    case map_size(Props) of
        0 -> numbers(Numbers);
        Size when Size >= ?LARGE_DICTIONARY ->
            case in_turn(Props, fun pair/4) of
                miss -> sorted_pairs(Props, Numbers);
                Pairs -> numbers(Numbers) ++ Pairs
            end;
        _ -> sorted_pairs(Props, Numbers)
    end;
all_pairs(St, {?SOBJECT_TAG, Kind, Proto, Props, Elems, _}) ->
    case lists_nothing_else(Kind) of
        true -> all_pairs(St, {?SOBJECT_TAG, ?ORDINARY, Proto, Props, Elems, true});
        false -> miss
    end;
all_pairs(_, Cell) when ?HAS_NO_PROPERTIES(Cell) -> [];
all_pairs(_, _) -> miss.

%% whether all that an object of a kind lists is among its props and elements
lists_nothing_else({?ARGUMENTSOBJ_TAG, _, _}) -> false;
lists_nothing_else(Kind) -> arc_rt_elements_ffi:index_kind_is_plain(Kind).

numbers(Numbers) -> [{{?KEY_INDEX, I}, V} || {I, V} <- Numbers].

sorted_pairs(Props, Numbers) ->
    Found = [{?BEFORE_NAMES(I), {{?KEY_INDEX, I}, V}} || {I, V} <- Numbers],
    case plain_entries(maps:to_list(Props), Found) of
        miss -> miss;
        Pairs -> in_order(Pairs, map_size(Props) + length(Found))
    end.

%% what Add makes of each property of a large dictionary in the order they were added,
%% or miss where one has a number for a name or a getter
in_turn(Props, Add) ->
    arc_rt_in_order_ffi:foldr(fun(Slot, Entry, Acc) -> plain_entry(Slot, Entry, Add, Acc) end,
                              [], Props).

plain_entry(_, _, _, miss) -> miss;
plain_entry(Slot, [V | Meta], Add, Acc) ->
    case ?IS_ENUMERABLE(Meta) of
        true -> Add(Slot, arc_bytecode_key_ffi:spelled(Slot), V, Acc);
        false -> Acc
    end;
plain_entry(Slot, {Text, V, Meta}, Add, Acc) when ?IS_NAMED_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) ->
    case ?IS_ENUMERABLE(Meta) of
        true -> Add(Slot, Text, V, Acc);
        false -> Acc
    end;
plain_entry(Slot, _, _, Acc) when ?IS_PRIVATE_SLOT(Slot) -> Acc;
plain_entry(_, {_, Accessor}, _, Acc)
  when element(?ACCESSORPROPERTY_ENUMERABLE, Accessor) =:= false -> Acc;
plain_entry(_, _, _, _) -> miss.

%% a key in its own slot has the slot as its id
pair(Slot, Text, V, Acc) ->
    Tag = if Slot < 0 -> ?KEY_SYMBOL; true -> ?KEY_NAMED end,
    [{{Tag, Slot, Text}, V} | Acc].

%% the last key added comes first, and has the last value
with_slots([K | Keys], N, Cell, Pairs)
  when element(1, K) =:= ?KEY_NAMED; element(1, K) =:= ?KEY_SYMBOL ->
    with_slots(Keys, N - 1, Cell, [{K, element(N, Cell)} | Pairs]);
with_slots([_ | Keys], N, Cell, Pairs) -> with_slots(Keys, N - 1, Cell, Pairs);
with_slots([], _, _, Pairs) -> Pairs.

shape_of(St, Cell) -> map_get(?SHAPE_ID(Cell), ?STORED(?STORE_SHAPES, St)).

plain_entries([{Slot, [V | Meta]} | Rest], Acc) ->
    case ?IS_ENUMERABLE(Meta) of
        true ->
            K = {?KEY_NAMED, Slot, arc_bytecode_key_ffi:spelled(Slot)},
            plain_entries(Rest, [{?META_SEQ(Meta), {K, V}} | Acc]);
        false -> plain_entries(Rest, Acc)
    end;
plain_entries([{Slot, {Text, V, Meta}} | Rest], Acc)
  when ?IS_NAMED_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) ->
    case ?IS_ENUMERABLE(Meta) of
        true when Slot < 0 ->
            Turn = ?AFTER_NAMES(?META_SEQ(Meta)),
            plain_entries(Rest, [{Turn, {{?KEY_SYMBOL, Slot, Text}, V}} | Acc]);
        true ->
            plain_entries(Rest, [{?META_SEQ(Meta), {{?KEY_NAMED, Slot, Text}, V}} | Acc]);
        false -> plain_entries(Rest, Acc)
    end;
plain_entries([{Slot, {_, V, Meta}} | Rest], Acc) when ?IS_INDEX_SLOT(Slot) ->
    case ?IS_ENUMERABLE(Meta) of
        true ->
            Idx = ?INDEX_SLOT(Slot),
            plain_entries(Rest, [{?BEFORE_NAMES(Idx), {{?KEY_INDEX, Idx}, V}} | Acc]);
        false -> plain_entries(Rest, Acc)
    end;
plain_entries([{Slot, _} | Rest], Acc) when ?IS_PRIVATE_SLOT(Slot) -> plain_entries(Rest, Acc);
plain_entries([{_, {_, Accessor}} | Rest], Acc)
  when element(?ACCESSORPROPERTY_ENUMERABLE, Accessor) =:= false -> plain_entries(Rest, Acc);
plain_entries([], Acc) -> Acc;
plain_entries(_, _) -> miss.

%% what stands behind the first elements of Pairs, sorted by those, which are integers.
%% There are no more than Most. The vm keeps a small map sorted
in_order(Pairs, Most) when Most =< 32 -> maps:values(maps:from_list(Pairs));
in_order(Pairs, _) -> [X || {_, X} <- lists:keysort(1, Pairs)].

%% Object.assign of plain data onto an object that takes it without running any
%% code. Nothing tells how much of it was there already, so the general path can
%% start over after a miss
assign(St, To, SId) when ?IS_HANDLE(SId), ?IS_HANDLE(To) ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(To, Cells),
    Source = as_items(St, SId, arc_rt_arena_ffi:get(SId, Cells)),
    Whole = case {Target, Source} of
        %% with a gap at its end the source is longer than what it makes of an empty array
        {{?SARRAY_TAG, {}, Proto}, {?SARRAY_TAG, Items, _}} ->
            case Items =/= {} andalso arc_tree_array_ffi:is_whole(Items) of
                true -> {?SARRAY_TAG, Items, Proto};
                false -> miss
            end;
        _ -> same_but_proto(St, bare_proto(Target), Source)
    end,
    case Whole of
        miss -> assign_each(St, Cells, To, Target, Source);
        NewCell ->
            case takes_all(St, Cells, ?PROTO_OF(NewCell), NewCell) of
                false -> assign_each(St, Cells, To, Target, Source);
                Free -> whole_copied(arc_rt_obj_ffi:remembering(Free, St), Cells, To, NewCell)
            end
    end;
assign(_, _, _) -> copy_miss.

with_cells_copied(St, Cells, Id, Cell) ->
    {copied, with_cells(St, arc_rt_arena_ffi:set(Id, Cell, Cells))}.

%% true | false | {true, St1}: whether a chain leaves alone each write that makes Cell
takes_all(St, Cells, Proto, {?SARRAY_TAG, _, _}) ->
    arc_rt_obj_ffi:index_chain_plain(St, Cells, Proto);
takes_all(St, Cells, Proto, {?SOBJECT_TAG, _, _, Props, _, _}) ->
    case takes_names(St, Cells, Proto, Props) of
        false -> false;
        {true, St1} = Free ->
            case arc_rt_obj_ffi:index_chain_plain(St1, Cells, Proto) of
                true -> Free;
                Other -> Other
            end
    end;
takes_all(St, Cells, Proto, Cell) -> takes_names(St, Cells, Proto, ?OFFSETS(Cell)).

takes_names(St, Cells, Proto, Names) ->
    case arc_rt_obj_ffi:write_memo(St, Cells, Proto) of
        none -> false;
        {nil, St1} -> not is_map_key(?KEY_ID(?PROTO_KEY), Names) andalso {true, St1};
        {Memo, St1} ->
            not lists:any(fun(Id) -> is_map_key(Id, Names) end, maps:keys(Memo))
                andalso {true, St1}
    end.

assign_each(St, Cells, Id, Target, Source) when ?IS_SHAPED(Source) ->
    assign_names(all_pairs(St, Source), St, Cells, Id, Target);
assign_each(St, Cells, Id, Target, Source) ->
    Names = all_pairs(St, without_numbers(Source)),
    case takes_numbers(St, Cells, Target, Source, Names) of
        {St1, Target1} -> assign_names(Names, St1, Cells, Id, Target1);
        one_by_one -> assign_kept(all_pairs(St, Source), St, Id)
    end.

%% a number that isn't plain in the source is among its names
takes_numbers(_, _, _, _, [{{?KEY_INDEX, _}, _} | _]) -> one_by_one;
takes_numbers(St, Cells, Target, Source, _) ->
    case elements_of(Source) of
        ?ELEMS_NONE -> {St, Target};
        _ ->
            case numbers_onto(Target, Source) of
                miss -> one_by_one;
                Target1 ->
                    case arc_rt_obj_ffi:index_chain_plain(St, Cells, ?PROTO_OF(Target)) of
                        false -> one_by_one;
                        Free -> {arc_rt_obj_ffi:remembering(Free, St), Target1}
                    end
            end
    end.

assign_names(miss, _, _, _, _) -> copy_miss;
assign_names(Names, St, Cells, Id, Cell) when ?IS_SHAPED(Cell) ->
    assign_shaped(Names, St, Cells, Id, Cell);
assign_names(Names, St, Cells, Id, {?SOBJECT_TAG, ?ORDINARY, Proto, Props, _, true} = Cell) ->
    Seq = element(?AGENT_PROP_SEQ, St),
    case arc_rt_obj_ffi:write_memo(St, Cells, Proto) of
        none ->
            assign_entries(Names, Props, Seq, none, with_entries(St, Names), Cells, Id, Cell);
        {Memo, St1} ->
            assign_entries(Names, Props, Seq, Memo, with_entries(St1, Names), Cells, Id, Cell)
    end;
assign_names(Names, St, _, Id, _) -> assign_kept(Names, St, Id).

takes_write(Memo, _, _, _, K) when ?LETS_WRITE(Memo, ?KEY_ID(K)) -> true;
takes_write(_, St, Cells, Cell, K) ->
    arc_rt_obj_ffi:chain_takes_named_write(St, Cells, element(?SOBJECT_PROTO, Cell), K) =/= false.

assign_entries([], Props, Seq, _, St, Cells, Id, Cell) ->
    with_cells_copied(?SET_AGENT(?AGENT_PROP_SEQ, St, Seq), Cells, Id,
                      setelement(?SOBJECT_PROPS, Cell, Props));
assign_entries([{K, V} | Names], Props, Seq, Memo, St, Cells, Id, Cell) ->
    case Props of
        #{?KEY_ID(K) := [_ | Meta]} when ?IS_WRITABLE(Meta) ->
            Props1 = Props#{?KEY_ID(K) := [V | Meta]},
            assign_entries(Names, Props1, Seq, Memo, St, Cells, Id, Cell);
        #{?KEY_ID(K) := {T, _, Meta}} when ?IS_TEXT_OF(T, K), ?IS_WRITABLE(Meta) ->
            Props1 = Props#{?KEY_ID(K) := {T, V, Meta}},
            assign_entries(Names, Props1, Seq, Memo, St, Cells, Id, Cell);
        #{?KEY_ID(K) := _} -> copy_miss;
        _ ->
            case takes_write(Memo, St, Cells, Cell, K) of
                true ->
                    Props1 = Props#{?KEY_ID(K) => ?NAMED_ENTRY(K, V, Seq)},
                    assign_entries(Names, Props1, Seq + 1, Memo, St, Cells, Id, Cell);
                false -> copy_miss
            end
    end.

assign_shaped([], St, Cells, Id, Cell) -> with_cells_copied(St, Cells, Id, Cell);
assign_shaped([{K, V} | Names], St, Cells, Id, Cell) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
            assign_shaped(Names, St, Cells, Id, ?SLOT_SET(Cell, Off, V));
        {Sid, _} ->
            case arc_rt_obj_ffi:chain_takes_named_write(St, Cells, ?SHAPED_PROTO(Cell), K) of
                false -> copy_miss;
                Free ->
                    St1 = arc_rt_obj_ffi:remembering(Free, St),
                    case arc_rt_obj_ffi:shaped_next(?STORED(?STORE_SHAPES, St1), Sid, K) of
                        miss -> assign_first(K, V, Names, St1, Cells, Id, Cell);
                        To -> assign_shaped(Names, St1, Cells, Id, ?SLOT_ADDED(Cell, To, V))
                    end
            end;
        {_, #{?KEY_ID(K) := {SK, Off}}, Integrity, _}
          when Integrity =/= ?FROZEN, ?SAME_TEXT(SK, K) ->
            assign_shaped(Names, St, Cells, Id, ?SLOT_SET(Cell, Off, V));
        _ -> copy_miss
    end.

%% no shape comes after this one with K yet. The write makes one, or a dictionary of
%% the object, and runs nothing as the chain takes it
assign_first(K, V, Names, St, Cells, Id, Cell) ->
    St1 = with_cells(St, arc_rt_arena_ffi:set(Id, Cell, Cells)),
    {true, St2} = 'arc@rt@obj':set_prop(St1, Id, K, V),
    Cells2 = element(?AGENT_CELLS, St2),
    assign_names(Names, St2, Cells2, Id, arc_rt_arena_ffi:get(Id, Cells2)).

assign_kept(miss, _, _) -> copy_miss;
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
    Cell = arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)),
    case same_but_proto(St, {?SOME, Id}, Cell) of
        {?SOBJECT_TAG, _, _, Props, Elems, _} ->
            {Props1, Elems1} = lists:foldl(fun without/2, {Props, Elems}, Bound),
            made(St, {?SOBJECT_TAG, ?ORDINARY, object_proto(St), Props1, Elems1, true});
        _ -> rest_of(St, all_pairs(St, Cell), Bound)
    end;
rest(_, _, _) -> not_plain.

without({?KEY_INDEX, Idx}, {Props, Elems}) ->
    {maps:remove(?INDEX_SLOT(Idx), Props), arc_rt_elements_ffi:delete_numbered(Elems, Idx)};
without(K, {Props, Elems} = All) ->
    case Props of
        #{?KEY_ID(K) := [_ | _]} -> {maps:remove(?KEY_ID(K), Props), Elems};
        #{?KEY_ID(K) := {T, _, _}} when ?IS_TEXT_OF(T, K) ->
            {maps:remove(?KEY_ID(K), Props), Elems};
        _ -> All
    end.

rest_of(_, miss, _) -> not_plain;
rest_of(St, Pairs, Bound) ->
    Left = [Pair || {K, _} = Pair <- Pairs, not lists:member(K, Bound)],
    case shape_through(Left, ?STORED(?STORE_SHAPES, St), ?PLAIN_EMPTY_HELD) of
        miss ->
            case 'arc@rt@obj':shape_through(St, [K || {K, _} <- Left]) of
                {?SOME, {Shape, St1}} -> new_rest(St1, Shape, Left);
                ?NONE -> made(dictionary_of(St, Left))
            end;
        none -> made(dictionary_of(St, Left));
        Shape -> new_rest(St, Shape, Left)
    end.

object_proto(St) -> ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)).

new_rest(St, Shape, Pairs) ->
    made(St, list_to_tuple([Shape, object_proto(St) | [V || {_, V} <- Pairs]])).

%% follows shape transitions that exist already, for keys that are all new. None holds
%% an index
shape_through([], _, Shape) -> Shape;
shape_through([{{?KEY_INDEX, _}, _} | _], _, _) -> none;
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
        Cell -> array_from(St, items(keys, as_items(St, Id, Cell)))
    end;
keys(_, _) -> not_plain.

%% and Object.values, which needs no more than the slots when all have a name
values(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            {Names, St1} = names(St, Cell),
            case tuple_size(Names) =:= ?SLOT_COUNT(Cell) of
                true -> array_of(St1, list_to_tuple(?SLOT_VALUES(Cell)));
                false ->
                    Pairs = all_pairs(St1, Cell),
                    array_from(St1, [V || {{?KEY_NAMED, _, _}, V} <- Pairs])
            end;
        {?SARRAY_TAG, Items, _} = Cell ->
            case arc_tree_array_ffi:is_whole(Items) of
                true -> array_of(St, Items);
                false -> array_from(St, items(values, Cell))
            end;
        Cell -> array_from(St, items(values, as_items(St, Id, Cell)))
    end;
values(_, _) -> not_plain.

entries(St, Id) ->
    case rows(St, Id) of
        miss -> not_plain;
        Rows -> array_of_rows(St, Rows)
    end.

array_from(_, miss) -> not_plain;
array_from(St, List) -> array_of(St, arc_tree_array_ffi:from_list(List)).

%% {key, value} of each, or miss
rows(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            [{arc_rt_js_string_ffi:from_text(Text), V}
             || {{?KEY_NAMED, _, Text}, V} <- all_pairs(St, Cell)];
        Cell -> items(entries, as_items(St, Id, Cell))
    end;
rows(_, _) -> miss.

array_of_rows(St, Pairs) ->
    {Rows, Cells, Next} = add_rows(Pairs, array_proto(St), element(?AGENT_CELLS, St),
                                   element(?AGENT_NEXT_ID, St), []),
    array_of(setelement(?AGENT_NEXT_ID, with_cells(St, Cells), Next),
             arc_tree_array_ffi:from_list(Rows)).

%% what there is to go through, which for a typed array is made here
as_items(St, Id, Cell) when ?IS_TYPED_ARRAY(Cell) ->
    arc_rt_typed_elements_ffi:as_items(St, Id, Cell);
as_items(_, _, Cell) -> Cell.

%% the keys, values or both of what Object.keys lists, where no getter has to run
items(What, {?SARRAY_TAG, Items, _}) -> in_slots(arc_tree_array_ffi:to_list(Items), 0, What);
items(What, {?SARGUMENTS_TAG, Items, _, _}) ->
    in_slots(arc_tree_array_ffi:to_list(Items), 0, What);
items(What, {?SOBJECT_TAG, Kind, _, Props, Elems, _}) ->
    case is_atom(Kind) orelse arc_rt_elements_ffi:index_kind_is_plain(Kind) of
        true when Props =:= #{} ->
            case Elems of
                {?ELEMS_DENSE, Items} -> in_slots(arc_tree_array_ffi:to_list(Items), 0, What);
                {?ELEMS_SHIFTED, Off, Items} ->
                    in_slots(arc_tree_array_ffi:list_from(Off, Items), 0, What);
                _ -> [item(What, I, V) || {I, V} <- arc_rt_elements_ffi:numbered(Elems)]
            end;
        true when map_size(Props) >= ?LARGE_DICTIONARY ->
            case in_turn(Props, adder(What)) of
                miss -> sorted_items(What, Props, Elems);
                Named -> [item(What, I, V) || {I, V} <- arc_rt_elements_ffi:numbered(Elems)] ++ Named
            end;
        true -> sorted_items(What, Props, Elems);
        false -> miss
    end;
items(_, Cell) when ?HAS_NO_PROPERTIES(Cell) -> [];
items(_, _) -> miss.

%% the numbers come first, and those among the elements are in order already
sorted_items(What, Props, Elems) when ?IS_DENSE(Elems), map_size(Props) < ?FEW_NAMES ->
    Slots = maps:to_list(Props),
    case lists:any(fun({Slot, _}) -> ?IS_INDEX_SLOT(Slot) end, Slots)
         orelse in_entries(Slots, What, map_size(Props), []) of
        true -> all_sorted(What, Props, Elems);
        miss -> miss;
        Named -> items(What, {?SOBJECT_TAG, ?ORDINARY, ?NONE, #{}, Elems, true}) ++ Named
    end;
sorted_items(What, Props, Elems) -> all_sorted(What, Props, Elems).

all_sorted(What, Props, Elems) ->
    Found = [{?BEFORE_NAMES(I), item(What, I, V)} || {I, V} <- arc_rt_elements_ffi:numbered(Elems)],
    in_entries(maps:to_list(Props), What, map_size(Props) + length(Found), Found).

adder(keys) -> fun(Slot, Text, V, Acc) -> add_item(keys, Slot, Text, V, Acc) end;
adder(values) -> fun(Slot, Text, V, Acc) -> add_item(values, Slot, Text, V, Acc) end;
adder(entries) -> fun(Slot, Text, V, Acc) -> add_item(entries, Slot, Text, V, Acc) end.

%% without symbols
add_item(_, Slot, _, _, Acc) when Slot < 0 -> Acc;
add_item(What, _, Text, V, Acc) -> [item(What, {Text}, V) | Acc].

in_slots([?ELEMS_HOLE | Items], I, What) -> in_slots(Items, I + 1, What);
in_slots([V | Items], I, What) -> [item(What, I, V) | in_slots(Items, I + 1, What)];
in_slots([], _, _) -> [].

in_entries([{Slot, [V | Meta]} | Rest], What, Most, Found) ->
    Found1 = case ?IS_ENUMERABLE(Meta) of
        true -> [{?META_SEQ(Meta), item(What, {arc_bytecode_key_ffi:spelled(Slot)}, V)} | Found];
        false -> Found
    end,
    in_entries(Rest, What, Most, Found1);
in_entries([{Slot, {Text, V, Meta}} | Rest], What, Most, Found) when ?IS_NAMED_SLOT(Slot) ->
    Found1 = case ?IS_ENUMERABLE(Meta) of
        true -> [{?META_SEQ(Meta), item(What, {Text}, V)} | Found];
        false -> Found
    end,
    in_entries(Rest, What, Most, Found1);
in_entries([{Slot, {_, V, Meta}} | Rest], What, Most, Found) when ?IS_INDEX_SLOT(Slot) ->
    Idx = ?INDEX_SLOT(Slot),
    Found1 = case ?IS_ENUMERABLE(Meta) of
        true -> [{?BEFORE_NAMES(Idx), item(What, Idx, V)} | Found];
        false -> Found
    end,
    in_entries(Rest, What, Most, Found1);
in_entries([{Slot, {Text, Accessor}} | Rest], What, Most, Found)
  when ?IS_NAMED_SLOT(Slot); ?IS_INDEX_SLOT(Slot) ->
    case element(?ACCESSORPROPERTY_ENUMERABLE, Accessor) of
        false -> in_entries(Rest, What, Most, Found);
        true when What =/= keys -> miss;
        true when Slot < 0 ->
            Idx = ?INDEX_SLOT(Slot),
            Item = {?BEFORE_NAMES(Idx), integer_to_binary(Idx)},
            in_entries(Rest, What, Most, [Item | Found]);
        true ->
            Item = {element(?ACCESSORPROPERTY_SEQ, Accessor), arc_rt_js_string_ffi:from_text(Text)},
            in_entries(Rest, What, Most, [Item | Found])
    end;
in_entries([{Slot, _} | Rest], What, Most, Found)
  when ?IS_PRIVATE_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) ->
    in_entries(Rest, What, Most, Found);
in_entries([], _, Most, Found) -> in_order(Found, Most);
in_entries(_, _, _, _) -> miss.

%% a name comes as {Text}
item(values, _, V) -> V;
item(keys, {Text}, _) -> arc_rt_js_string_ffi:from_text(Text);
item(keys, Idx, _) -> integer_to_binary(Idx);
item(entries, {Text}, V) -> {arc_rt_js_string_ffi:from_text(Text), V};
item(entries, Idx, V) -> {integer_to_binary(Idx), V}.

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

%% a key that is a symbol or still to be made a string is left alone
keyed([{K, V} | Entries]) when ?IS_STR(K); ?IS_NUM(K) ->
    case keyed(Entries) of
        miss -> miss;
        Pairs -> [{arc_rt_val_ffi:property_key_of(K), V} | Pairs]
    end;
keyed([]) -> [];
keyed(_) -> miss.

any_index([{{?KEY_INDEX, _}, _} | _]) -> true;
any_index([_ | Pairs]) -> any_index(Pairs);
any_index([]) -> false.

%% a new plain object with these properties, of which the last with a key counts
of_pairs(St, Pairs) -> made(object_of(St, Pairs)).

%% its cell
object_of(St, Pairs) ->
    case length(Pairs) =< ?MAX_SHAPE_SLOTS andalso not any_index(Pairs)
         andalso shaped_merge(Pairs, ?STORED(?STORE_SHAPES, St), new_object(St)) of
        miss ->
            case 'arc@rt@obj':shape_through(St, keys_of(Pairs, #{})) of
                {?SOME, {_, St1}} ->
                    {shaped_merge(Pairs, ?STORED(?STORE_SHAPES, St1), new_object(St)), St1};
                ?NONE -> dictionary_of(St, Pairs)
            end;
        false -> dictionary_of(St, Pairs);
        Cell -> {Cell, St}
    end.

%% the same of names as text. Most often an object with these names was made before
of_names(St, Named) ->
    case named_cell(Named, ?STORED(?STORE_SHAPES, St), ?PLAIN_EMPTY_HELD, []) of
        miss -> of_named_pairs(St, [{arc_bytecode_key_ffi:of_text(Name), V} || {Name, V} <- Named]);
        {Held, Values} -> arc_rt_store_ffi:cell_new(St, list_to_tuple([Held, object_proto(St) | Values]))
    end.

named_cell([{Name, V} | Named], Shapes, {Sid, Places}, Values) ->
    case arc_bytecode_key_ffi:of_text(Name) of
        {?KEY_NAMED, Id, _} = K when not is_map_key(Id, Places) ->
            case arc_rt_obj_ffi:shaped_next(Shapes, Sid, K) of
                miss -> miss;
                To -> named_cell(Named, Shapes, To, [V | Values])
            end;
        _ -> miss
    end;
named_cell([], _, Held, Values) -> {Held, lists:reverse(Values)}.

of_named_pairs(St, Pairs) ->
    case of_pairs(St, Pairs) of
        {made, Handle, St1} -> {Handle, St1};
        %% two of the names share a number
        not_plain ->
            {made, Handle, St1} = made(St, new_object(St)),
            {Handle, lists:foldl(fun({K, V}, St2) ->
                {true, St3} = 'arc@rt@obj':define_own_data(St2, Handle, K, V, true, true, true),
                St3
            end, St1, Pairs)}
    end.

new_object(St) -> {?PLAIN_EMPTY_HELD, object_proto(St)}.

%% each once
keys_of([{K, _} | Pairs], Seen) when is_map_key(K, Seen) -> keys_of(Pairs, Seen);
keys_of([{K, _} | Pairs], Seen) -> [K | keys_of(Pairs, Seen#{K => true})];
keys_of([], _) -> [].

dictionary_of(St, Pairs) ->
    filled_from(St, {?SOBJECT_TAG, ?ORDINARY, object_proto(St), #{}, ?ELEMS_NONE, true}, Pairs).

%% an SObject with nothing in it once it has these
filled_from(St, Empty, Pairs) ->
    {Numbers, Names} = lists:partition(fun({K, _}) -> element(1, K) =:= ?KEY_INDEX end, Pairs),
    Elems = with_numbers([{I, V} || {{?KEY_INDEX, I}, V} <- Numbers], ?ELEMS_NONE),
    case merge_pairs(Names, #{}, element(?AGENT_PROP_SEQ, St)) of
        miss -> not_plain;
        {Props, Seq} ->
            {setelement(?SOBJECT_PROPS, setelement(?SOBJECT_ELEMENTS, Empty, Elems), Props),
             ?SET_AGENT(?AGENT_PROP_SEQ, St, Seq)}
    end.

add_rows([KV | Left], Proto, Cells, Id, Rows) ->
    Cells1 = arc_rt_arena_ffi:set(Id, {?SARRAY_TAG, KV, Proto}, Cells),
    add_rows(Left, Proto, Cells1, Id + 1, [Id | Rows]);
add_rows([], _, Cells, Id, Rows) -> {lists:reverse(Rows), Cells, Id}.

array_of(St, Items) -> made(St, {?SARRAY_TAG, Items, array_proto(St)}).

array_proto(St) -> ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)).

made({Cell, St}) -> made(St, Cell);
made(not_plain) -> not_plain.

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
for_in(St0, Obj) when ?IS_HANDLE(Obj) ->
    St = knowing_unlisted(St0),
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case lists_nothing(St, Cells, ?SHAPED_PROTO(Cell)) of
                true ->
                    {Names, St1} = names(St, Cell),
                    {plain_keys, tuple_to_list(Names), St1};
                false -> for_in_whole(St, Cells, Obj)
            end;
        _ -> for_in_whole(St, Cells, Obj)
    end;
for_in(St, Nothing) when ?IS_NULLISH(Nothing) -> {plain_keys, [], St};
for_in(_, _) -> miss.

%% what a loop over Obj has yet to go to, with Obj and what tells that it still has all of
%% it: [Who | Keys], or [Who | I] when the rest is the elements from I on, whose keys
%% are made on the way. So are the keys that stand in Keys as an integer, a PLACE
loop(St0, Obj) ->
    St = knowing_unlisted(St0),
    Cells = element(?AGENT_CELLS, St),
    case ?IS_HANDLE(Obj) andalso arc_rt_arena_ffi:get(Obj, Cells) of
        {?SARRAY_TAG, Items, Proto} ->
            case lists_nothing(St, Cells, Proto)
                 andalso arc_tree_array_ffi:is_whole(Items) of
                true -> {[{for_in, Obj, ?ITEM_COUNT(Items)} | 0], St};
                false -> loop_over(Obj, for_in(St, Obj))
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Els, _} when ?IS_DENSE(Els) ->
            case all_hidden(maps:values(Props)) andalso lists_nothing(St, Cells, Proto)
                 andalso are_set(Els, Len) of
                true -> {[{for_in, Obj, Len} | 0], St};
                false -> loop_over(Obj, for_in(St, Obj))
            end;
        {?STYPEDARRAY_TAG, _, _, _, Len, Proto} = View ->
            case lists_nothing(St, Cells, {?SOME, Proto})
                 andalso arc_rt_buffer_ffi:has_index(Cells, View, 0) of
                true -> {[{for_in, Obj, Len} | 0], St};
                false -> loop_over(Obj, for_in(St, Obj))
            end;
        {?SOBJECT_TAG, Kind, Proto, Props, Elems, _} when ?IS_PLAIN_KIND(Kind) ->
            case places(Props, Elems) of
                false -> loop_over(Obj, for_in(St, Obj));
                Places ->
                    case listed_above(St, Cells, Proto, Props, Elems) of
                        miss -> loop_over(Obj, for_in(St, Obj));
                        [] -> {[{for_in, Obj, none} | Places], St};
                        Above -> {[{for_in, Obj, none} | Places ++ Above], St}
                    end
            end;
        _ -> loop_over(Obj, for_in(St, Obj))
    end.

%% the same for any value, and its next key with the rest or []
loop_start(St, Obj) ->
    case loop(St, Obj) of
        miss ->
            {Keys, St1} = 'arc@rt@obj':for_in_keys(St, Obj),
            {listed(St1, Obj, Keys), St1};
        Found -> Found
    end.

loop_next(St, Loop) ->
    case next_listed(element(?AGENT_CELLS, St), Loop) of
        done -> [];
        Next -> Next
    end.

%% a short name's slot says what the name is, and an index has its own. A slot can be as
%% large as an object's reference, which the collector would follow
-define(NAME_PLACE(Slot), ((Slot) bsr 2)).
-define(PLACE_SLOT(Place), (((Place) bsl 2) bor 2)).

places(Props, Elems) ->
    Numbers = arc_rt_elements_ffi:numbered(Elems),
    case Props =:= #{} orelse places(maps:to_list(Props), map_size(Props), []) of
        true -> [?INDEX_SLOT(I) || {I, _} <- Numbers];
        false -> false;
        %% elements that are kept with the names
        [Place | _] = Named when is_integer(Place), Place < 0 ->
            {Kept, Names} = lists:splitwith(fun(P) -> is_integer(P) andalso P < 0 end, Named),
            lists:reverse(lists:sort(Kept ++ [?INDEX_SLOT(I) || {I, _} <- Numbers])) ++ Names;
        Names -> [?INDEX_SLOT(I) || {I, _} <- Numbers] ++ Names
    end.

places([{Slot, [_ | Meta]} | Rest], Most, Found) when ?IS_ENUMERABLE(Meta) ->
    places(Rest, Most, [{?META_SEQ(Meta), ?NAME_PLACE(Slot)} | Found]);
places([{Slot, {Text, _, Meta}} | Rest], Most, Found)
  when ?IS_ENUMERABLE(Meta), ?IS_NAMED_SLOT(Slot) ->
    places(Rest, Most, [{?META_SEQ(Meta), arc_rt_js_string_ffi:from_text(Text)} | Found]);
places([{Slot, {_, _, Meta}} | Rest], Most, Found)
  when ?IS_ENUMERABLE(Meta), ?IS_INDEX_SLOT(Slot) ->
    places(Rest, Most, [{?BEFORE_NAMES(?INDEX_SLOT(Slot)), Slot} | Found]);
places([{Slot, {Text, Accessor}} | Rest], Most, Found)
  when element(?ACCESSORPROPERTY_ENUMERABLE, Accessor), ?IS_NAMED_SLOT(Slot) ->
    Seq = element(?ACCESSORPROPERTY_SEQ, Accessor),
    places(Rest, Most, [{Seq, arc_rt_js_string_ffi:from_text(Text)} | Found]);
places([{Slot, {_, Accessor}} | Rest], Most, Found)
  when element(?ACCESSORPROPERTY_ENUMERABLE, Accessor), ?IS_INDEX_SLOT(Slot) ->
    places(Rest, Most, [{?BEFORE_NAMES(?INDEX_SLOT(Slot)), Slot} | Found]);
places([{_, {?MOVED, _, _, _}} | _], _, _) -> false;
places([_ | Rest], Most, Found) -> places(Rest, Most, Found);
places([], Most, Found) -> in_order(Found, Most).

%% whether all of the first Len indices have an element
are_set({?ELEMS_DENSE, Items}, Len) ->
    ?ITEM_COUNT(Items) =:= Len andalso arc_tree_array_ffi:is_whole(Items);
are_set({?ELEMS_SHIFTED, Off, Items}, Len) ->
    arc_tree_array_ffi:range_list(Items, Off, Len) =/= ?NONE.

loop_over(Obj, {plain_keys, Keys, St}) -> {listed(St, Obj, Keys), St};
loop_over(_, miss) -> miss.

%% an object that still has the shape it had at the start has all the keys, when none of
%% them is a prototype's
listed(St, Obj, Keys) ->
    Cells = element(?AGENT_CELLS, St),
    Shape = case ?IS_HANDLE(Obj) andalso arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case lists_nothing(St, Cells, ?SHAPED_PROTO(Cell)) of
                true -> ?SHAPE_ID(Cell);
                false -> none
            end;
        _ -> none
    end,
    [{for_in, Obj, Shape} | Keys].

%% the next key and the rest of the loop, without the keys whose property is gone
next_listed(Cells, [{_, Obj, _} = Who | [Place | Keys]]) when is_integer(Place), Place > 0 ->
    Slot = ?PLACE_SLOT(Place),
    Cell = arc_rt_arena_ffi:get(Obj, Cells),
    case Cell of
        {?SOBJECT_TAG, _, _, #{Slot := _}, _, _} ->
            [arc_rt_js_string_ffi:from_text(arc_bytecode_key_ffi:spelled(Slot)), Who | Keys];
        _ ->
            Text = arc_bytecode_key_ffi:spelled(Slot),
            case may_have(Cells, Cell, {?KEY_NAMED, Slot, Text}, ?MAX_PROTO_HOPS) of
                true -> [arc_rt_js_string_ffi:from_text(Text), Who | Keys];
                false -> next_listed(Cells, [Who | Keys])
            end
    end;
next_listed(Cells, [{_, Obj, _} = Who | [Place | Keys]]) when is_integer(Place) ->
    Idx = ?INDEX_SLOT(Place),
    case may_have(Cells, arc_rt_arena_ffi:get(Obj, Cells), {?KEY_INDEX, Idx}, ?MAX_PROTO_HOPS) of
        true -> [integer_to_binary(Idx), Who | Keys];
        false -> next_listed(Cells, [Who | Keys])
    end;
next_listed(Cells, [{_, Obj, Shape} = Who | [Key | Keys]]) when ?IS_HANDLE(Obj) ->
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?IS_SHAPED(Cell), ?SHAPE_ID(Cell) =:= Shape -> [Key, Who | Keys];
        Cell ->
            case may_have(Cells, Cell, arc_rt_val_ffi:property_key_of(Key), ?MAX_PROTO_HOPS) of
                true -> [Key, Who | Keys];
                false -> next_listed(Cells, [Who | Keys])
            end
    end;
next_listed(Cells, [{_, Obj, Size} = Who | I]) when is_integer(I), I < Size ->
    Cell = arc_rt_arena_ffi:get(Obj, Cells),
    Has = case Cell of
        {?SARRAY_TAG, Items, _} -> arc_tree_array_ffi:get_or_hole(I, Items) =/= ?ELEMS_HOLE;
        {?SOBJECT_TAG, _, _, _, Els, _} -> ?ELEM_AT(Els, I) =/= ?ELEMS_HOLE;
        _ -> false
    end orelse may_have(Cells, Cell, {?KEY_INDEX, I}, ?MAX_PROTO_HOPS),
    case Has of
        true -> [integer_to_binary(I), Who | I + 1];
        false -> next_listed(Cells, [Who | I + 1])
    end;
next_listed(_, [Who | [Key | Keys]]) -> [Key, Who | Keys];
next_listed(_, _) -> done.

%% false only when nothing on the chain has K, and no code of the program could tell
may_have(_, _, _, 0) -> true;
may_have(Cells, Cell, K, Fuel) ->
    case Cell of
        _ when ?IS_SHAPED(Cell) ->
            has_slot(Cell, K) orelse may_inherit(Cells, ?SHAPED_PROTO(Cell), K, Fuel - 1);
        {?SARRAY_TAG, Items, Proto} ->
            has_element({?ELEMS_DENSE, Items}, K) orelse may_inherit(Cells, Proto, K, Fuel - 1);
        {?SOBJECT_TAG, Kind, _, _, _, _}
          when element(1, Kind) =:= ?TYPEDARRAYOBJ_TAG, element(1, K) =:= ?KEY_INDEX ->
            arc_rt_buffer_ffi:has_index(Cells, Kind, element(2, K));
        {?SOBJECT_TAG, Kind, Proto, Props, Els, _} ->
            arc_rt_prop_map_ffi:has_key(Props, K) orelse has_element(Els, K)
                orelse (is_tuple(Kind) andalso may_hold_more(Kind, K))
                orelse may_inherit(Cells, Proto, K, Fuel - 1);
        {?STYPEDARRAY_TAG, _, _, _, _, _} when element(1, K) =:= ?KEY_INDEX ->
            arc_rt_buffer_ffi:has_index(Cells, Cell, element(2, K));
        {?STYPEDARRAY_TAG, _, _, _, _, Proto} -> may_inherit(Cells, {?SOME, Proto}, K, Fuel - 1);
        _ -> true
    end.

%% whether an object of a kind can have K where neither its props nor its elements tell
may_hold_more({?ARGUMENTSOBJ_TAG, _, _}, _) -> false;
may_hold_more({?STRINGOBJ_TAG, Text}, {?KEY_INDEX, I}) -> I < arc_rt_js_string_ffi:length(Text);
may_hold_more(Kind, {?KEY_INDEX, _}) -> not arc_rt_obj_ffi:index_writes_pass(Kind);
may_hold_more(Kind, _) ->
    element(1, Kind) =:= ?PROXYOBJ_TAG orelse element(1, Kind) =:= ?MODULENS_TAG.

may_inherit(_, ?NONE, _, _) -> false;
may_inherit(Cells, {?SOME, Id}, K, Fuel) ->
    may_have(Cells, arc_rt_arena_ffi:get(Id, Cells), K, Fuel).

has_slot(_, {?KEY_INDEX, _}) -> false;
has_slot(Cell, K) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, _}} -> ?SAME_TEXT(SK, K);
        _ -> false
    end.

has_element(Els, {?KEY_INDEX, I}) -> ?ELEM_AT(Els, I) =/= ?ELEMS_HOLE;
has_element(_, _) -> false.

%% the names that a loop over an object comes by on its prototypes, without its own
listed_above(St, Cells, Proto, Props, Elems) ->
    case lists_nothing(St, Cells, Proto) of
        true -> [];
        false ->
            case for_in_chain(St, Cells, Proto, [], [], ?MAX_PROTO_HOPS - 1) of
                miss -> miss;
                Names ->
                    [Name || Text <- Names, Name <- [arc_rt_js_string_ffi:from_text(Text)],
                             K <- [arc_rt_val_ffi:property_key_of(Name)],
                             not arc_rt_prop_map_ffi:has_key(Props, K),
                             not has_element(Elems, K)]
            end
    end.

%% whether a chain has no property that a loop could come by, which is most often so
lists_nothing(St, Cells, Chain) ->
    lists_nothing(Cells, Chain, element(?CALLEES_UNLISTED, ?STORED(?STORE_CALLEES, St)),
                  ?MAX_PROTO_HOPS).

lists_nothing(_, ?NONE, _, _) -> true;
lists_nothing(_, {?SOME, Object}, {_, Object}, _) -> true;
lists_nothing(Cells, {?SOME, Array}, {Array, _}, _) ->
    element(?SOBJECT_ELEMENTS, arc_rt_arena_ffi:get(Array, Cells)) =:= ?ELEMS_NONE;
lists_nothing(Cells, {?SOME, Id}, Unlisted, Fuel) when Fuel > 0 ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {Held, Proto} when is_tuple(Held) -> lists_nothing(Cells, Proto, Unlisted, Fuel - 1);
        {?SOBJECT_TAG, Kind, Proto, Props, ?ELEMS_NONE, _}
          when ?IS_PLAIN_KIND(Kind); element(1, Kind) =:= ?ARRAYOBJ_TAG ->
            all_hidden(maps:values(Props)) andalso lists_nothing(Cells, Proto, Unlisted, Fuel - 1);
        _ -> false
    end;
lists_nothing(_, _, _, _) -> false.

%% Every loop comes by the prototypes that arrays and objects have from the start, so the
%% agent keeps whether these two hide all they have
knowing_unlisted(St) ->
    case element(?CALLEES_UNLISTED, ?STORED(?STORE_CALLEES, St)) of
        none -> learn_unlisted(St, builtin_proto(St, ?REALM_ARRAY), builtin_proto(St, ?REALM_OBJECT));
        _ -> St
    end.

builtin_proto(St, Which) ->
    element(?BUILTINPAIR_PROTOTYPE, element(Which, element(?AGENT_REALM, St))).

learn_unlisted(St, Array, Object) ->
    Cells = element(?AGENT_CELLS, St),
    What = case {arc_rt_arena_ffi:get(Array, Cells), arc_rt_arena_ffi:get(Object, Cells)} of
        {{?SOBJECT_TAG, _, {?SOME, Object}, _, _, _}, {?SOBJECT_TAG, _, ?NONE, _, _, _}} ->
            case lists_nothing(Cells, {?SOME, Array}, none, ?MAX_PROTO_HOPS) of
                true -> {Array, Object};
                false -> unknown
            end;
        _ -> unknown
    end,
    St1 = arc_rt_store_ffi:watched(Object, arc_rt_store_ffi:watched(Array, St)),
    ?SET_STORED(?STORE_CALLEES, St1,
                arc_rt_callees_ffi:hiding(What, Array, Object, ?STORED(?STORE_CALLEES, St1))).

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
          when ?IS_PLAIN_KIND(Kind); Kind =:= ?GLOBALOBJ; element(1, Kind) =:= ?ARRAYOBJ_TAG ->
            Numbers = [{?BEFORE_NAMES(I), integer_to_binary(I)}
                       || {I, _} <- arc_rt_elements_ffi:numbered(Elems)],
            Hidden0 = case Kind of
                {?ARRAYOBJ_TAG, _} -> [?KEY_TEXT(?LENGTH_KEY)];
                _ -> []
            end,
            case for_in_own(Props, Numbers, Hidden0) of
                miss -> miss;
                {Own, Hidden} -> for_in_next(St, Cells, Proto, Own, Hidden, Keys, Below, Fuel)
            end;
        {?SARRAY_TAG, _, Proto} = Cell ->
            for_in_next(St, Cells, Proto, items(keys, Cell), [?KEY_TEXT(?LENGTH_KEY)], Keys,
                        Below, Fuel);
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
    case lists_nothing(St, Cells, Proto) of
        true -> Keys1;
        false -> for_in_chain(St, Cells, Proto, Keys1, [Own, Hidden | Below], Fuel - 1)
    end.

for_in_own(Props, Numbers, Hidden) when map_size(Props) >= ?LARGE_DICTIONARY ->
    case arc_rt_in_order_ffi:foldr(fun for_in_named/3, [[] | Hidden], Props) of
        miss -> for_in_sorted(Props, Numbers, Hidden);
        [Named | Hidden1] -> {[K || {_, K} <- Numbers] ++ Named, Hidden1}
    end;
for_in_own(Props, Numbers, Hidden) -> for_in_sorted(Props, Numbers, Hidden).

for_in_sorted(Props, Numbers, Hidden) ->
    for_in_named(maps:to_list(Props), map_size(Props) + length(Numbers), Numbers, Hidden).

for_in_named(_, _, miss) -> miss;
for_in_named(Slot, _, _) when ?IS_INDEX_SLOT(Slot) -> miss;
for_in_named(Slot, _, Found) when not ?IS_NAMED_SLOT(Slot) -> Found;
for_in_named(Slot, [_ | Meta], Found) ->
    for_in_name(arc_bytecode_key_ffi:spelled(Slot), ?IS_ENUMERABLE(Meta), Found);
for_in_named(_, {K, _, Meta}, Found) -> for_in_name(K, ?IS_ENUMERABLE(Meta), Found);
for_in_named(_, {K, Accessor}, Found) ->
    for_in_name(K, element(?ACCESSORPROPERTY_ENUMERABLE, Accessor), Found);
for_in_named(_, _, _) -> miss.

for_in_name(K, true, [Named | Hidden]) -> [[K | Named] | Hidden];
for_in_name(K, false, [Named | Hidden]) -> [Named, K | Hidden].

%% enumerable keys in order plus hidden names
for_in_named([], Most, Enum, Hidden) -> {in_order(Enum, Most), Hidden};
for_in_named([{Slot, [_ | Meta]} | Rest], Most, Enum, Hidden) ->
    for_in_named(arc_bytecode_key_ffi:spelled(Slot), Meta, Rest, Most, Enum, Hidden);
for_in_named([{Slot, {K, _, Meta}} | Rest], Most, Enum, Hidden) when ?IS_NAMED_SLOT(Slot) ->
    for_in_named(K, Meta, Rest, Most, Enum, Hidden);
for_in_named([{Slot, {K, Accessor}} | Rest], Most, Enum, Hidden) when ?IS_NAMED_SLOT(Slot) ->
    case element(?ACCESSORPROPERTY_ENUMERABLE, Accessor) of
        true ->
            for_in_named(Rest, Most, [{element(?ACCESSORPROPERTY_SEQ, Accessor), K} | Enum],
                         Hidden);
        false -> for_in_named(Rest, Most, Enum, [K | Hidden])
    end;
for_in_named([{Slot, {_, _, Meta}} | Rest], Most, Enum, Hidden) when ?IS_INDEX_SLOT(Slot) ->
    Idx = ?INDEX_SLOT(Slot),
    K = integer_to_binary(Idx),
    case ?IS_ENUMERABLE(Meta) of
        true -> for_in_named(Rest, Most, [{?BEFORE_NAMES(Idx), K} | Enum], Hidden);
        false -> for_in_named(Rest, Most, Enum, [K | Hidden])
    end;
for_in_named([{Slot, _} | Rest], Most, Enum, Hidden)
  when ?IS_PRIVATE_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) ->
    for_in_named(Rest, Most, Enum, Hidden);
for_in_named(_, _, _, _) -> miss.

for_in_named(K, Meta, Rest, Most, Enum, Hidden) when ?IS_ENUMERABLE(Meta) ->
    for_in_named(Rest, Most, [{?META_SEQ(Meta), K} | Enum], Hidden);
for_in_named(K, _, Rest, Most, Enum, Hidden) -> for_in_named(Rest, Most, Enum, [K | Hidden]).

with_cells(St, Cells) when tuple_size(St) =:= ?AGENT_SIZE -> ?SET_AGENT(?AGENT_CELLS, St, Cells).
