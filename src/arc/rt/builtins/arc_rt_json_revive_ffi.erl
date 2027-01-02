%% What JSON.parse's reviver makes of the members of an object, when it can't see what they
%% were parsed from. Anything but a plain object or array goes to json_revive.gleam
-module(arc_rt_json_revive_ffi).
-export([members/4]).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_arena.hrl").
-compile({inline, [cell/2, settled/6]}).

-define(GENERAL, 'arc@rt@builtins@json_revive').
-define(HAS_SHAPE(Cell, ShapeId), ?IS_SHAPED(Cell), ?SHAPE_ID(Cell) =:= ShapeId).

members(St, Reviver, Id, Depth) -> element(2, members(St, Reviver, Id, Depth, #{})).

%% Shapes has the slots of each shape met so far, in the order of their names
members(St, {_, On, _} = Reviver, Id, Depth, Shapes) when Depth =< ?MAX_CALL_DEPTH ->
    case cell(St, Id) of
        Cell when ?IS_SHAPED(Cell) ->
            ShapeId = ?SHAPE_ID(Cell),
            Watch = 'arc@rt@gc':watch(St),
            case Shapes of
                #{ShapeId := Slots} ->
                    slots(Slots, St, Reviver, On(St, Id), Id, ShapeId, Depth, Shapes, Watch);
                _ ->
                    Slots = named_slots(?OFFSETS(Cell)),
                    Shapes1 = Shapes#{ShapeId => Slots},
                    slots(Slots, St, Reviver, On(St, Id), Id, ShapeId, Depth, Shapes1, Watch)
            end;
        {?SARRAY_TAG, Items, _} ->
            items(0, ?ITEM_COUNT(Items), St, Reviver, On(St, Id), Id, Depth, Shapes,
                  'arc@rt@gc':watch(St));
        _ -> {Shapes, ?GENERAL:revive_generally(St, Reviver, Id, ?NONE, Depth)}
    end;
members(St, Reviver, Id, Depth, Shapes) ->
    {Shapes, ?GENERAL:revive_generally(St, Reviver, Id, ?NONE, Depth)}.

named_slots(Offs) ->
    [{K, 'arc@rt@types':mk_key(K), Off}
     || {{?KEY_NAMED, _, _} = K, Off} <- lists:keysort(2, maps:values(Offs))].

slots([{K, Name, Off} | Slots], St, Reviver, Call, Id, ShapeId, Depth, Shapes, Watch) ->
    {V, St1} = case cell(St, Id) of
        Cell when ?HAS_SHAPE(Cell, ShapeId) -> {?SLOT_AT(Cell, Off), St};
        _ -> 'arc@rt@builtins@json_keys':get(St, Id, K)
    end,
    {Shapes1, St2} = if
        ?IS_HANDLE(V) -> members(St1, Reviver, V, Depth + 1, Shapes);
        true -> {Shapes, St1}
    end,
    {New, St3} = Call(St2, [Name, V]),
    Now = case cell(St3, Id) of
        Cell1 when ?HAS_SHAPE(Cell1, ShapeId) -> ?SLOT_AT(Cell1, Off);
        _ -> ?ELEMS_HOLE
    end,
    {Watch1, St4} = settled(St3, Id, K, New, Now, Watch),
    slots(Slots, St4, Reviver, Call, Id, ShapeId, Depth, Shapes1, Watch1);
slots([], St, _, _, _, _, _, Shapes, _) -> {Shapes, St}.

items(I, Len, St, Reviver, Call, Id, Depth, Shapes, Watch) when I < Len ->
    {V, St1} = case item(St, Id, I) of
        ?ELEMS_HOLE -> 'arc@rt@builtins@json_keys':get(St, Id, {?KEY_INDEX, I});
        Item -> {Item, St}
    end,
    {Shapes1, St2} = if
        ?IS_HANDLE(V) -> members(St1, Reviver, V, Depth + 1, Shapes);
        true -> {Shapes, St1}
    end,
    {New, St3} = Call(St2, [integer_to_binary(I), V]),
    {Watch1, St4} = settled(St3, Id, {?KEY_INDEX, I}, New, item(St3, Id, I), Watch),
    items(I + 1, Len, St4, Reviver, Call, Id, Depth, Shapes1, Watch1);
items(_, _, St, _, _, _, _, Shapes, _) -> {Shapes, St}.

%% New in the place of what is there Now, and then a look at whether there's much garbage.
%% Undefined takes the property away
settled(St, _, _, New, New, Watch) when New =/= undefined ->
    arc_rt_gc_ffi:between_calls(St, Watch, [], 0);
settled(St, Id, K, New, _, Watch) ->
    arc_rt_gc_ffi:between_calls(?GENERAL:put(St, Id, K, New), Watch, [], 0).

item(St, Id, I) ->
    case cell(St, Id) of
        {?SARRAY_TAG, Items, _} -> arc_tree_array_ffi:get_or_hole(I, Items);
        _ -> ?ELEMS_HOLE
    end.

cell(St, Id) -> arena_get(Id, element(?AGENT_CELLS, St)).
