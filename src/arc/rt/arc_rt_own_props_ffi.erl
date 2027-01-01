%% the own properties of a plain object or an array all at once: their names, their
%% values, and copies of them onto another object. Nothing here runs user code, so
%% what might is answered with a miss
-module(arc_rt_own_props_ffi).
-export([for_in_keys/2, keys/2, in_order/1, pairs/2, fields/3, spread/4, assign/3,
         nothing_is_fixed/2, is_not_fixed/3, are_distinct/1, describe/2]).

-include("arc_rt_layout.hrl").

%% indices come before names. A name goes by its seq, and an index by what it is
%% short of this
-define(INDICES, 16#200000000).
-define(IS_NAME(Slot), (Slot >= 0 andalso Slot band 1 =:= 0)).

%% §14.7.5.9 enumerateobjectproperties
for_in_keys(St, {?HANDLE_TAG, Id}) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    case names(Cell) of
        miss -> miss;
        {Enum, Hidden} ->
            Proto = element(?CELL_PROTO, Cell),
            case chain_is_hidden(Cells, Proto, ?MAX_PROTO_HOPS) of
                true -> plain_keys(Enum);
                false -> for_in_chain(Cells, Proto, Enum, Hidden, #{}, [], ?MAX_PROTO_HOPS)
            end
    end.

%% whether no prototype has an enumerable name to add, as is usual
chain_is_hidden(_, _, 0) -> false;
chain_is_hidden(_, ?NONE, _) -> true;
chain_is_hidden(Cells, {?SOME, {?HANDLE_TAG, P}}, Fuel) ->
    case arc_rt_arena_ffi:get(P, Cells) of
        {?SSHAPEDOBJECT_TAG, _, Proto, _, Offs} when Offs =:= #{} ->
            chain_is_hidden(Cells, Proto, Fuel - 1);
        {?SOBJECT_TAG, Kind, Proto, Props, _, ?ELEMS_NONE, _}
          when ?IS_PLAIN_KIND(Kind); Kind =:= ?GLOBALOBJ; Kind =:= {?ARRAYOBJ_TAG, 0} ->
            all_hidden(maps:values(Props)) andalso chain_is_hidden(Cells, Proto, Fuel - 1);
        _ -> false
    end.

%% both kinds of property have this in the same place
all_hidden([Entry | Rest]) ->
    not element(?DATAPROPERTY_ENUMERABLE, element(2, Entry)) andalso all_hidden(Rest);
all_hidden([]) -> true.

%% an own name hides the same one further up, enumerable or not
for_in_chain(_, _, _, _, _, _, 0) -> miss;
for_in_chain(Cells, Proto, Enum, Hidden, Seen, Acc, Fuel) ->
    Acc1 = lists:foldl(fun(K, A) ->
               case is_map_key(K, Seen) of true -> A; false -> [K | A] end
           end, Acc, Enum),
    case Proto of
        ?NONE -> plain_keys(lists:reverse(Acc1));
        {?SOME, {?HANDLE_TAG, P}} ->
            Cell = arc_rt_arena_ffi:get(P, Cells),
            case names(Cell) of
                miss -> miss;
                {Enum1, Hidden1} ->
                    Seen1 = lists:foldl(fun(K, S) -> S#{K => []} end, Seen, Enum ++ Hidden),
                    for_in_chain(Cells, element(?CELL_PROTO, Cell), Enum1, Hidden1, Seen1,
                                 Acc1, Fuel - 1)
            end
    end.

%% §20.1.2.18 object.keys
keys(St, {?HANDLE_TAG, Id}) ->
    case names(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St))) of
        miss -> miss;
        {Enum, _} -> plain_keys(Enum)
    end.

%% the indices among an object's own properties in order, and its public names as they came
in_order(Props) when Props =:= #{} -> {[], []};
in_order(Props) -> in_order(maps:to_list(Props), [], []).

in_order([], Indices, Names) ->
    {lists:sort(Indices), [K || {_, K} <- lists:keysort(1, Names)]};
in_order([{Slot, _} | Rest], Indices, Names) when Slot < 0 ->
    in_order(Rest, [-1 - Slot | Indices], Names);
in_order([{Slot, Entry} | Rest], Indices, Names) when ?IS_NAME(Slot) ->
    Name = {element(?DATAPROPERTY_SEQ, element(2, Entry)), arc_rt_prop_map_ffi:key_at(Slot, Entry)},
    in_order(Rest, Indices, [Name | Names]);
in_order([_Private | Rest], Indices, Names) -> in_order(Rest, Indices, Names).

plain_keys(Texts) -> {plain_keys, [arc_rt_js_string_ffi:from_text(T) || T <- Texts]}.

%% the texts of its enumerable names in order, and of the others
names({?SSHAPEDOBJECT_TAG, _, _, _, Offs}) ->
    {[?KEY_TEXT(K) || {K, _} <- lists:keysort(2, maps:values(Offs))], []};
names({?SOBJECT_TAG, Kind, _, Props, _, ?ELEMS_NONE, _})
  when ?IS_PLAIN_KIND(Kind); Kind =:= ?GLOBALOBJ ->
    names(maps:to_list(Props), [], []);
names({?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _}) ->
    Indices = [I || I <- 'arc@rt@elements':indices(Els), I < Len],
    Length = ?KEY_TEXT(?LENGTH_KEY),
    case Props =:= #{} of
        true -> {[integer_to_binary(I) || I <- Indices], [Length]};
        false ->
            names(maps:to_list(Props), [{I - ?INDICES, integer_to_binary(I)} || I <- Indices],
                  [Length])
    end;
names(_) -> miss.

names([], Enum, Hidden) -> {[T || {_, T} <- lists:keysort(1, Enum)], Hidden};
names([{Slot, Entry} | Rest], Enum, Hidden) when ?IS_NAME(Slot) ->
    P = element(2, Entry),
    case element(?DATAPROPERTY_ENUMERABLE, P) of
        true -> names(Rest, [{element(?DATAPROPERTY_SEQ, P), element(1, Entry)} | Enum], Hidden);
        false -> names(Rest, Enum, [element(1, Entry) | Hidden])
    end;
names([{Slot, {_, P}} | Rest], Enum, Hidden) when Slot < 0 ->
    Text = integer_to_binary(-1 - Slot),
    case element(?DATAPROPERTY_ENUMERABLE, P) of
        true -> names(Rest, [{-1 - Slot - ?INDICES, Text} | Enum], Hidden);
        false -> names(Rest, Enum, [Text | Hidden])
    end;
names([_Private | Rest], Enum, Hidden) -> names(Rest, Enum, Hidden).

%% §7.3.23 enumerableownproperties, each as {text, value}
pairs(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SSHAPEDOBJECT_TAG, _, _, Slots, Offs} ->
            {plain_pairs, [{?KEY_TEXT(K), ?SLOT_AT(Slots, Off)}
                           || {K, Off} <- lists:keysort(2, maps:values(Offs))]};
        Cell ->
            case data(Cell, text) of
                miss -> miss;
                Data -> {plain_pairs, Data}
            end
    end.

data(Cell) -> data(Cell, key).

%% its enumerable properties in order as {key, value}, or with the key's text for the
%% key, when none has a getter
data({?SSHAPEDOBJECT_TAG, _, _, Slots, Offs}, key) ->
    [{K, ?SLOT_AT(Slots, Off)} || {K, Off} <- lists:keysort(2, maps:values(Offs))];
data({?SOBJECT_TAG, Kind, _, Props, _, ?ELEMS_NONE, _}, As) when ?IS_PLAIN_KIND(Kind) ->
    data(maps:to_list(Props), As, []);
data({?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _}, As) ->
    Values = [{I, V} || {I, V} <- values(Els), I < Len],
    case Props =:= #{} of
        true -> [{index(I, As), V} || {I, V} <- Values];
        false -> data(maps:to_list(Props), As, [{I - ?INDICES, index(I, As), V} || {I, V} <- Values])
    end;
data(_, _) -> miss.

index(I, key) -> {?KEY_INDEX, I};
index(I, text) -> integer_to_binary(I).

data([], _, Acc) -> [{K, V} || {_, K, V} <- lists:keysort(1, Acc)];
data([{Slot, Entry} | Rest], As, Acc) ->
    case element(2, Entry) of
        _ when Slot >= 0, Slot band 1 =:= 1 -> data(Rest, As, Acc);
        P when element(?DATAPROPERTY_ENUMERABLE, P) =:= false -> data(Rest, As, Acc);
        {?DATAPROPERTY_TAG, V, _, _, _, _} when Slot < 0 ->
            data(Rest, As, [{-1 - Slot - ?INDICES, index(-1 - Slot, As), V} | Acc]);
        {?DATAPROPERTY_TAG, V, _, _, _, Seq} ->
            data(Rest, As, [{Seq, name(Slot, Entry, As), V} | Acc]);
        _ -> miss
    end.

name(Slot, Entry, key) -> arc_rt_prop_map_ffi:key_at(Slot, Entry);
name(_, Entry, text) -> element(1, Entry).

values(?ELEMS_NONE) -> [];
values({?ELEMS_DENSE, Els}) -> values(Els, 0);
values({?ELEMS_SHIFTED, Off, Els}) -> values(Els, Off);
values({?ELEMS_SPARSE, Els}) -> lists:sort(maps:to_list(Els)).

values(Els, Off) ->
    lists:reverse(arc_tree_array_ffi:sparse_fold(fun(I, V, Acc) -> [{I - Off, V} | Acc] end,
                                                 [], Els)).

%% what reading each of Keys gives, as an option, when that runs no getter
fields(St, {?HANDLE_TAG, Id}, Keys) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    case own_fields(Keys, Cell) of
        miss -> fields_miss;
        Values ->
            Absent = absent(Keys, Values),
            case chain_lacks(Cells, element(?CELL_PROTO, Cell), Absent, ?MAX_PROTO_HOPS) of
                true -> {fields, Values};
                false -> fields_miss
            end
    end.

%% §6.2.6.4 of a whole property
describe(St, Prop) ->
    Own = case Prop of
        {?DATAPROPERTY_TAG, V, W, E, C, _} ->
            #{?KEY_ID(?VALUE_KEY) => ?NAMED_ENTRY(?VALUE_KEY, ?PLAIN_PROPERTY(V, 0)),
              ?KEY_ID(?WRITABLE_KEY) => ?NAMED_ENTRY(?WRITABLE_KEY, ?PLAIN_PROPERTY(W, 1)),
              ?KEY_ID(?ENUMERABLE_KEY) => ?NAMED_ENTRY(?ENUMERABLE_KEY, ?PLAIN_PROPERTY(E, 2)),
              ?KEY_ID(?CONFIGURABLE_KEY) => ?NAMED_ENTRY(?CONFIGURABLE_KEY, ?PLAIN_PROPERTY(C, 3))};
        {?ACCESSORPROPERTY_TAG, Get, Set, E, C, _} ->
            #{?KEY_ID(?GET_KEY) => ?NAMED_ENTRY(?GET_KEY, ?PLAIN_PROPERTY(or_undefined(Get), 0)),
              ?KEY_ID(?SET_KEY) => ?NAMED_ENTRY(?SET_KEY, ?PLAIN_PROPERTY(or_undefined(Set), 1)),
              ?KEY_ID(?ENUMERABLE_KEY) => ?NAMED_ENTRY(?ENUMERABLE_KEY, ?PLAIN_PROPERTY(E, 2)),
              ?KEY_ID(?CONFIGURABLE_KEY) => ?NAMED_ENTRY(?CONFIGURABLE_KEY, ?PLAIN_PROPERTY(C, 3))}
    end,
    Proto = ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)),
    arc_rt_store_ffi:cell_new(St, {?SOBJECT_TAG, ?ORDINARY, Proto, Own, [], ?ELEMS_NONE, true}).

or_undefined({?SOME, V}) -> V;
or_undefined(?NONE) -> undefined.

own_fields(Keys, {?SSHAPEDOBJECT_TAG, _, _, Slots, Offs}) ->
    [case Offs of
         #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> {?SOME, ?SLOT_AT(Slots, Off)};
         _ -> ?NONE
     end || K <- Keys];
own_fields(Keys, {?SOBJECT_TAG, Kind, _, Props, _, _, _}) when ?IS_PLAIN_KIND(Kind) ->
    plain_fields(Keys, Props, []);
own_fields(_, _) -> miss.

plain_fields([], _, Acc) -> lists:reverse(Acc);
plain_fields([K | Keys], Props, Acc) ->
    case arc_rt_prop_map_ffi:get(Props, K) of
        {ok, {?DATAPROPERTY_TAG, V, _, _, _, _}} -> plain_fields(Keys, Props, [{?SOME, V} | Acc]);
        {ok, _Accessor} -> miss;
        {error, nil} -> plain_fields(Keys, Props, [?NONE | Acc])
    end.

absent([K | Keys], [?NONE | Values]) -> [K | absent(Keys, Values)];
absent([_ | Keys], [_ | Values]) -> absent(Keys, Values);
absent([], []) -> [].

chain_lacks(_, ?NONE, _, _) -> true;
chain_lacks(_, _, _, 0) -> false;
chain_lacks(Cells, {?SOME, {?HANDLE_TAG, P}}, Keys, Fuel) ->
    case arc_rt_arena_ffi:get(P, Cells) of
        {?SSHAPEDOBJECT_TAG, _, Proto, _, Offs} ->
            lacks(Offs, Keys) andalso chain_lacks(Cells, Proto, Keys, Fuel - 1);
        {?SOBJECT_TAG, Kind, Proto, Props, _, _, _} when ?IS_PLAIN_KIND(Kind) ->
            lacks(Props, Keys) andalso chain_lacks(Cells, Proto, Keys, Fuel - 1);
        _ -> false
    end.

%% both maps file a name under its id first
lacks(Map, [K | Keys]) -> not is_map_key(?KEY_ID(K), Map) andalso lacks(Map, Keys);
lacks(_, []) -> true.

%% §7.3.25 copydataproperties onto a fresh object, without the keys in Excluded
spread(St, {?HANDLE_TAG, TId}, {?HANDLE_TAG, SId}, Excluded) ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(TId, Cells),
    Source = arc_rt_arena_ffi:get(SId, Cells),
    case Excluded =:= [] andalso whole_copy(Target, Source) of
        NewCell when is_tuple(NewCell) -> written(St, TId, NewCell);
        _ ->
            case has_symbols(Source) orelse data(Source) of
                Data when is_list(Data) ->
                    Wanted = case Excluded of
                        [] -> Data;
                        _ -> [D || {K, _} = D <- Data,
                                   not lists:member({?STRINGKEY_TAG, K}, Excluded)]
                    end,
                    put_all(St, TId, Target, Wanted);
                _ -> copy_miss
            end
    end;
spread(_, _, _, _) -> copy_miss.

%% §20.1.2.1 object.assign from one source
assign(St, {?HANDLE_TAG, TId}, {?HANDLE_TAG, SId}) ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(TId, Cells),
    Source = arc_rt_arena_ffi:get(SId, Cells),
    case has_symbols(Source) orelse data(Source) of
        Data when is_list(Data) ->
            case lets_write(St, Cells, element(?CELL_PROTO, Target), Data) of
                false -> copy_miss;
                St1 ->
                    case whole_copy(Target, Source) of
                        miss -> put_all(St1, TId, Target, Data);
                        NewCell -> written(St1, TId, NewCell)
                    end
            end;
        _ -> copy_miss
    end;
assign(_, _, _) -> copy_miss.

has_symbols({?SOBJECT_TAG, _, _, _, Symbols, _, _}) -> Symbols =/= [];
has_symbols(_) -> false.

%% no prototype has a setter or something read-only under any of the keys
lets_write(St, _, _, []) -> St;
lets_write(St, Cells, Proto, [{{?KEY_INDEX, I}, _} | Rest]) ->
    lets_write(arc_rt_obj_ffi:chain_takes_index_write(St, Cells, Proto, I), St, Cells, Proto,
               Rest);
lets_write(St, Cells, Proto, [{K, _} | Rest]) ->
    lets_write(arc_rt_obj_ffi:chain_takes_named_write(St, Cells, Proto, K), St, Cells, Proto,
               Rest).

lets_write(true, St, Cells, Proto, Rest) -> lets_write(St, Cells, Proto, Rest);
lets_write({true, St}, _, Cells, Proto, Rest) -> lets_write(St, Cells, Proto, Rest);
lets_write(false, _, _, _, _) -> false.

%% a copy that is all there is to its object can have the same map, when that has
%% more properties than a shape holds
whole_copy(Target, {?SOBJECT_TAG, Kind, _, Props, [], ?ELEMS_NONE, _})
  when ?IS_PLAIN_KIND(Kind), map_size(Props) > ?MAX_SHAPE_SLOTS ->
    Proto = case Target of
        {?SSHAPEDOBJECT_TAG, _, P, _, Offs} when Offs =:= #{} -> P;
        {?SOBJECT_TAG, ?ORDINARY, P, TProps, [], ?ELEMS_NONE, true} when TProps =:= #{} -> P;
        _ -> miss
    end,
    case Proto =/= miss andalso as_assigned(maps:next(maps:iterator(Props)), true) of
        true -> {?SOBJECT_TAG, ?ORDINARY, Proto, Props, [], ?ELEMS_NONE, true};
        locked -> {?SOBJECT_TAG, ?ORDINARY, Proto, unlocked(Props), [], ?ELEMS_NONE, true};
        false -> miss
    end;
whole_copy(_, _) -> miss.

%% whether every entry is a string-keyed property as an assignment makes them, or
%% locked when that is but for what may be done to it
as_assigned(none, Answer) -> Answer;
as_assigned({Slot, Entry, Rest}, Answer) when Slot < 0; Slot band 1 =:= 0 ->
    case element(2, Entry) of
        ?PLAIN_PROPERTY(_, _) -> as_assigned(maps:next(Rest), Answer);
        {?DATAPROPERTY_TAG, _, _, true, _, _} -> as_assigned(maps:next(Rest), locked);
        _ -> false
    end;
as_assigned(_, _) -> false.

unlocked(Props) ->
    maps:map(fun(_, Entry) ->
                 {_, V, _, _, _, Seq} = element(2, Entry),
                 setelement(2, Entry, ?PLAIN_PROPERTY(V, Seq))
             end, Props).

put_all(St, TId, {?SSHAPEDOBJECT_TAG, Sid, Proto, Slots, Offs} = Target, Data) ->
    Fits = tuple_size(Slots) + length(Data) =< ?MAX_SHAPE_SLOTS
        andalso not has_index(Data),
    case Fits andalso put_shaped(Data, ?STORED(?STORE_SHAPES, St), Sid, Offs, Slots) of
        false -> put_all(St, TId, 'arc@rt@obj':as_sobject(Target), Data);
        miss -> copy_miss;
        {Sid1, Offs1, Slots1} ->
            written(St, TId, {?SSHAPEDOBJECT_TAG, Sid1, Proto, Slots1, Offs1})
    end;
put_all(St, TId, {?SOBJECT_TAG, ?ORDINARY, Proto, Props, Symbols, ?ELEMS_NONE, true}, Data) ->
    case put_props(Data, Props, element(?AGENT_PROP_SEQ, St)) of
        miss -> copy_miss;
        {Props1, Seq} ->
            written(setelement(?AGENT_PROP_SEQ, St, Seq), TId,
                    {?SOBJECT_TAG, ?ORDINARY, Proto, Props1, Symbols, ?ELEMS_NONE, true})
    end;
put_all(_, _, _, _) -> copy_miss.

%% they come first
has_index([{{?KEY_INDEX, _}, _} | _]) -> true;
has_index(_) -> false.

written(St, Id, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    {copied, setelement(?AGENT_CELLS, St,
                        arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St)))}.

%% follows shape transitions that exist already; the long way makes new ones
put_shaped([], _, Sid, Offs, Slots) -> {Sid, Offs, Slots};
put_shaped([{?PROTO_KEY, _} | _], _, _, _, _) -> miss;
put_shaped([{K, V} | Rest], Shapes, Sid, Offs, Slots) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) ->
            put_shaped(Rest, Shapes, Sid, Offs, ?SLOT_SET(Slots, Off, V));
        _ ->
            Step = ?SHAPE_STEP(K),
            case ?SHAPED_NEXT(Shapes, Sid, Step) of
                miss -> miss;
                {To, ToOffs} ->
                    put_shaped(Rest, Shapes, To, ToOffs, erlang:append_element(Slots, V))
            end
    end.

put_props([], Props, Seq) -> {Props, Seq};
put_props([{K, V} | Rest], Props, Seq) ->
    case arc_rt_prop_map_ffi:get(Props, K) of
        {error, nil} ->
            put_props(Rest, arc_rt_prop_map_ffi:insert(Props, K, ?PLAIN_PROPERTY(V, Seq)),
                      Seq + 1);
        {ok, {?DATAPROPERTY_TAG, _, true, Enumerable, Configurable, Was}} ->
            P = {?DATAPROPERTY_TAG, V, true, Enumerable, Configurable, Was},
            put_props(Rest, arc_rt_prop_map_ffi:insert(Props, K, P), Seq);
        _ -> miss
    end.

nothing_is_fixed(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SSHAPEDOBJECT_TAG, _, _, _, _} -> true;
        {?SOBJECT_TAG, Kind, _, Props, Symbols, ?ELEMS_NONE, true} when ?IS_PLAIN_KIND(Kind) ->
            lists:all(fun(Entry) -> is_configurable(Entry) end, maps:values(Props))
                andalso lists:all(fun(Entry) -> is_configurable(Entry) end, Symbols);
        _ -> false
    end.

is_not_fixed(St, {?HANDLE_TAG, Id}, Key) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SSHAPEDOBJECT_TAG, _, _, _, _} -> true;
        {?SOBJECT_TAG, Kind, _, Props, _, ?ELEMS_NONE, _} when ?IS_PLAIN_KIND(Kind) ->
            case Key of
                {?STRINGKEY_TAG, {?KEY_NAMED, _, _} = K} ->
                    case Props of
                        #{?KEY_ID(K) := {T, _} = Entry} when ?IS_TEXT_OF(T, K) ->
                            is_configurable(Entry);
                        _ -> not is_map_key(?KEY_ID(K), Props)
                    end;
                _ -> false
            end;
        _ -> false
    end.

%% {Name, Property} or {Name, Property, Id}
is_configurable(Entry) -> element(?DATAPROPERTY_CONFIGURABLE, element(2, Entry)).

are_distinct(Keys) -> map_size(maps:from_list([{K, []} || K <- Keys])) =:= length(Keys).
