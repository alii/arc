%% goes through all enumerable properties of an object where some have a getter, as
%% {...o}, Object.assign and Object.values do. A property is read when its turn comes, and
%% once a getter has changed the object each of the others is looked up again
-module(arc_rt_getters_ffi).
-export([pairs/4, assign/3]).

-include("arc_rt_layout.hrl").

-define(CELL(St, Id), arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St))).
-define(OBJ, 'arc@rt@obj').

%% {[{Key, Value}], Agent} in the order of the properties, or none for an object that has
%% its own way of listing them. Symbols says whether those that symbols name are wanted,
%% and the keys Without aren't
pairs(St, Id, Symbols, Without) ->
    Cell = ?CELL(St, Id),
    case listed(Cell) of
        miss -> ?NONE;
        Listed ->
            Wanted = case Symbols andalso Without =:= [] of
                true -> Listed;
                false -> [Entry || {K, _} = Entry <- Listed, is_wanted(K, Symbols, Without)]
            end,
            {?SOME, read(Wanted, St, Id, Cell, [])}
    end.

is_wanted({?KEY_SYMBOL, _, _}, false, _) -> false;
is_wanted(K, _, Without) -> not lists:member(K, Without).

read([{K, {is, V}} | Rest], St, Id, Cell, Found) -> read(Rest, St, Id, Cell, [{K, V} | Found]);
read([{_, hidden} | Rest], St, Id, Cell, Found) -> read(Rest, St, Id, Cell, Found);
read([{K, {got_by, Getter}} | Rest], St, Id, Cell, Found) ->
    {V, St1} = got(St, Getter, Id),
    case ?CELL(St1, Id) of
        Cell -> read(Rest, St1, Id, Cell, [{K, V} | Found]);
        _ -> ?OBJ:pairs_from(St1, Id, keys(Rest), [{K, V} | Found])
    end;
read([], St, _, _, Found) -> {lists:reverse(Found), St}.

got(St, ?NONE, _) -> {undefined, St};
got(St, {?SOME, Getter}, Id) -> arc_rt_call_ic_ffi:getter(St, Getter, Id).

keys(Listed) -> [K || {K, _} <- Listed].

%% writes them all to To. What is still to be done by the keys comes back with the agent
assign(St, To, Id) ->
    Cell = ?CELL(St, Id),
    case listed(Cell) of
        miss -> ?OBJ:own_keys(St, Id);
        Listed -> written(Listed, St, To, Id, Cell)
    end.

written([{_, hidden} | Rest], St, To, Id, Cell) -> written(Rest, St, To, Id, Cell);
written([{K, {is, V}} | Rest], St, To, Id, Cell) ->
    go_on(Rest, write(St, To, K, V), To, Id, Cell);
written([{K, {got_by, Getter}} | Rest], St, To, Id, Cell) ->
    {V, St1} = got(St, Getter, Id),
    go_on(Rest, write(St1, To, K, V), To, Id, Cell);
written([], St, _, _, _) -> {[], St}.

go_on(Rest, St, To, Id, Cell) ->
    case ?CELL(St, Id) of
        Cell -> written(Rest, St, To, Id, Cell);
        _ -> {keys(Rest), St}
    end.

write(St, To, K, V) ->
    Written = case K of
        {?KEY_INDEX, I} -> arc_rt_obj_ffi:set_elem(St, To, I, V);
        _ -> arc_rt_obj_ffi:set_prop_own_data(St, To, K, V)
    end,
    case Written of
        miss -> ?OBJ:assign_prop(St, To, K, V);
        St1 -> St1
    end.

%% every property but the private ones as {Key, {is, Value} | {got_by, Getter} | hidden}.
%% A function may have some that were not made yet
listed({?SOBJECT_TAG, Kind, _, _, _, _}) when ?IS_FUNCTION_KIND(Kind) -> miss;
listed({?SOBJECT_TAG, Kind, _, Props, Elems, _}) ->
    case arc_rt_copying_ffi:lists_nothing_else(Kind) of
        true ->
            Numbers = [{?BEFORE_NAMES(I), {{?KEY_INDEX, I}, {is, V}}}
                       || {I, V} <- arc_rt_elements_ffi:numbered(Elems)],
            case entries(maps:to_list(Props), Numbers) of
                miss -> miss;
                Entries ->
                    arc_rt_copying_ffi:in_order(Entries, map_size(Props) + length(Numbers))
            end;
        false -> miss
    end;
listed(_) -> miss.

entries([{Slot, [V | Meta]} | Rest], Found) ->
    Key = {?KEY_NAMED, Slot, arc_bytecode_key_ffi:spelled(Slot)},
    entries(Rest, [{?META_SEQ(Meta), {Key, held(V, Meta)}} | Found]);
entries([{Slot, _} | Rest], Found) when ?IS_PRIVATE_SLOT(Slot) -> entries(Rest, Found);
entries([{Slot, {Text, V, Meta}} | Rest], Found) ->
    entries(Rest, [{turn(Slot, ?META_SEQ(Meta)), {key(Slot, Text), held(V, Meta)}} | Found]);
entries([{Slot, {Text, Accessor}} | Rest], Found) ->
    How = case element(?ACCESSORPROPERTY_ENUMERABLE, Accessor) of
        true -> {got_by, element(?ACCESSORPROPERTY_GET, Accessor)};
        false -> hidden
    end,
    Turn = turn(Slot, element(?ACCESSORPROPERTY_SEQ, Accessor)),
    entries(Rest, [{Turn, {key(Slot, Text), How}} | Found]);
entries([], Found) -> Found;
entries(_, _) -> miss.

held(V, Meta) when ?IS_ENUMERABLE(Meta) -> {is, V};
held(_, _) -> hidden.

key(Slot, _) when ?IS_INDEX_SLOT(Slot) -> {?KEY_INDEX, ?INDEX_SLOT(Slot)};
key(Slot, Text) when ?IS_SYMBOL_SLOT(Slot) -> {?KEY_SYMBOL, Slot, Text};
key(Slot, Text) -> {?KEY_NAMED, Slot, Text}.

turn(Slot, _) when ?IS_INDEX_SLOT(Slot) -> ?BEFORE_NAMES(?INDEX_SLOT(Slot));
turn(Slot, Seq) when ?IS_SYMBOL_SLOT(Slot) -> ?AFTER_NAMES(Seq);
turn(_, Seq) -> Seq.
