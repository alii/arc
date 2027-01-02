%% site ic kernels called only by aot emitted code; exports may answer miss
-module(arc_rt_obj_ic_ffi).
-export([set_named_init_ic/6, new_object_props/3, new_object_shaped/4,
         set_named_ic/6, get_named_ic/4, get_named_ic_shaped/4,
         global_get_ic/3, global_get_ic_fill/3]).

-include("arc_rt_layout.hrl").

-compile({inline, [writable_slot/2]}).

-define(IC_GLOBAL_REFILLS, 16).

%% global data property cache, valid while the epoch holds, keyed by site and name
global_get_ic(St, K, Site) ->
    case ?STORED(?STORE_ICS, St) of
        #{Site := {?IC_GLOBAL, K, Epoch, V, _}}
          when Epoch =:= ?STORED(?STORE_GLOBAL_EPOCH, St) ->
            V;
        #{Site := ?IC_OFF} -> arc_rt_obj_ffi:global_peek(St, K);
        _ -> miss
    end.

global_get_ic_fill(St, K, Site) ->
    {V, St1} = arc_rt_obj_ffi:global_get(St, K),
    Ics = ?STORED(?STORE_ICS, St1),
    N = case Ics of
        #{Site := {?IC_GLOBAL, K, _, _, N0}} -> N0 + 1;
        #{Site := _} -> ?IC_GLOBAL_REFILLS + 1;
        _ -> 0
    end,
    GId = element(?REALM_GLOBAL_OBJECT, element(?AGENT_REALM, St1)),
    Cell = arc_rt_arena_ffi:get(GId, element(?AGENT_CELLS, St1)),
    Entry = case N < ?IC_GLOBAL_REFILLS andalso global_plain(Cell, K, V) of
        true -> {?IC_GLOBAL, K, ?STORED(?STORE_GLOBAL_EPOCH, St1), V, N};
        false -> ?IC_OFF
    end,
    case N > ?IC_GLOBAL_REFILLS of
        true -> {V, St1};
        false -> {V, ?SET_STORED(?STORE_ICS, St1, Ics#{Site => Entry})}
    end.

global_plain(Cell, K, V)
  when tuple_size(Cell) =:= ?SOBJECT_SIZE, element(1, Cell) =:= ?SOBJECT_TAG ->
    case element(?SOBJECT_PROPS, Cell) of
        #{?KEY_ID(K) := [Held | _]} -> Held =:= V;
        #{?KEY_ID(K) := {T, Held, _}} when ?IS_TEXT_OF(T, K) -> Held =:= V;
        _ -> false
    end;
global_plain(_, _, _) -> false.

%% V, unless an object of this kind has K in another way
unless_virtual(Cell, K, V) ->
    Kind = element(?SOBJECT_KIND, Cell),
    case is_atom(Kind) orelse arc_rt_obj_ffi:named_plain(Kind, K) of
        true -> V;
        false -> miss
    end.

%% shaped receivers only, this reads
get_named_ic_shaped(St, Id, K, Site) when ?IS_HANDLE(Id) ->
    case ?STORED(?STORE_ICS, St) of
        #{Site := {?IC_READ, K, Offs}} ->
            case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
                Cell when ?IS_SHAPED(Cell) ->
                    case Offs of
                        #{?SHAPE_ID(Cell) := Off} -> ?SLOT_AT(Cell, Off);
                        _ -> miss
                    end;
                _ -> miss
            end;
        _ -> miss
    end;
get_named_ic_shaped(_, _, _, _) -> miss.

%% bare value or miss; on miss arc_rt_obj_ffi:get_named fills the ic
get_named_ic(St, Id, K, Site) when ?IS_HANDLE(Id) ->
    Cell = arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)),
    case element(1, Cell) of
        {Sid, _} ->
            case ?STORED(?STORE_ICS, St) of
                #{Site := {?IC_READ, K, Offs}} ->
                    case Offs of
                        #{Sid := Off} -> ?SLOT_AT(Cell, Off);
                        _ -> miss
                    end;
                _ -> miss
            end;
        ?SOBJECT_TAG ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := [V | _]} -> unless_virtual(Cell, K, V);
                #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> unless_virtual(Cell, K, V);
                _ ->
                    case element(?SOBJECT_KIND, Cell) of
                        {?ARRAYOBJ_TAG, Len} when ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) -> Len;
                        _ -> miss
                    end
            end;
        ?SARRAY_TAG when ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) ->
            ?ITEM_COUNT(element(?SARRAY_ITEMS, Cell));
        _ -> miss
    end;
get_named_ic(_, S, ?LENGTH_KEY_BY_ID, _) when ?IS_STR(S) ->
    arc_rt_js_string_ffi:length(S);
get_named_ic(_, _, _, _) -> miss.

%% own overwrite only, size guards keep setelement inline
set_named(St, Obj, K, V, Strict)
  when ?IS_HANDLE(Obj), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case writable_slot(Cell, K) of
                Off when is_integer(Off) ->
                    setelement(?AGENT_CELLS, St,
                               arc_rt_arena_ffi:set(Obj, ?SLOT_SET(Cell, Off, V), Cells));
                _ -> arc_rt_obj_ffi:set_named(St, Obj, K, V, Strict)
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG,
                  tuple_size(Cell) =:= ?SOBJECT_SIZE,
                  element(?SOBJECT_KIND, Cell) =:= ?ORDINARY ->
            Props = element(?SOBJECT_PROPS, Cell),
            case Props of
                #{?KEY_ID(K) := [_ | Meta]} when ?IS_WRITABLE(Meta) ->
                    NewCell = setelement(?SOBJECT_PROPS, Cell, Props#{?KEY_ID(K) := [V | Meta]}),
                    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Obj, NewCell, Cells));
                #{?KEY_ID(K) := {T, _, Meta}} when ?IS_TEXT_OF(T, K), ?IS_WRITABLE(Meta) ->
                    NewCell = setelement(?SOBJECT_PROPS, Cell,
                                         Props#{?KEY_ID(K) := {T, V, Meta}}),
                    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Obj, NewCell, Cells));
                _ ->
                    arc_rt_obj_ffi:set_named(St, Obj, K, V,
                                                    Strict)
            end;
        _ -> arc_rt_obj_ffi:set_named(St, Obj, K, V, Strict)
    end;
set_named(St, Obj, K, V, Strict) ->
    arc_rt_obj_ffi:set_named(St, Obj, K, V, Strict).

%% own overwrite first, then the site's cached transition for a new key
set_named_ic(St, Obj, K, V, Strict, Site)
  when ?IS_HANDLE(Obj), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case writable_slot(Cell, K) of
                new ->
                    shaped_init(St, Cells, Obj, Cell, Obj,
                                [K], [V], Strict, Site);
                miss -> arc_rt_obj_ffi:set_named(St, Obj, K, V, Strict);
                Off ->
                    setelement(?AGENT_CELLS, St,
                               arc_rt_arena_ffi:set(Obj, ?SLOT_SET(Cell, Off, V), Cells))
            end;
        _ -> set_named(St, Obj, K, V, Strict)
    end;
set_named_ic(St, Obj, K, V, Strict, _) ->
    arc_rt_obj_ffi:set_named(St, Obj, K, V, Strict).

%% new for a key that the object may get
writable_slot(Cell, K) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) -> Off;
        {_, _} -> new;
        {_, #{?KEY_ID(K) := {SK, Off}}, Integrity, _}
          when Integrity =/= ?FROZEN, ?SAME_TEXT(SK, K) ->
            Off;
        _ -> miss
    end.

-define(IC_INIT_HOPS, 8).

%% caches a pure append run from one shape, proto chain checked by identity
set_named_init_ic(St, Obj, Keys, Vals, Strict, Site)
  when ?IS_HANDLE(Obj), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?CAN_GROW(Cell) ->
            shaped_init(St, Cells, Obj, Cell, Obj, Keys, Vals,
                        Strict, Site);
        _ -> set_named_many(St, Obj, Keys, Vals, Strict)
    end;
set_named_init_ic(St, Obj, Keys, Vals, Strict, _) ->
    set_named_many(St, Obj, Keys, Vals, Strict).

shaped_init(St, Cells, Id, Cell, Obj, Keys, Vals, Strict, Site)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Sid = ?SHAPE_ID(Cell),
    Proto = ?SHAPED_PROTO(Cell),
    case ?STORED(?STORE_ICS, St) of
        #{Site := {?IC_INIT, Sid, _, Blank, Chain}}
          when ?SHAPED_PROTO(Blank) =:= Proto ->
            case chain_same(Cells, Proto, Chain) of
                true ->
                    NewCell = with_slots(Blank, Cell, Vals),
                    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, NewCell, Cells));
                false ->
                    init_fill(set_named_many(St, Obj, Keys, Vals, Strict),
                              Id, Sid, Proto, Keys, Site)
            end;
        #{Site := _} -> set_named_many(St, Obj, Keys, Vals, Strict);
        _ ->
            init_fill(set_named_many(St, Obj, Keys, Vals, Strict), Id, Sid,
                      Proto, Keys, Site)
    end.

with_slots({Shape, Proto}, {_, _}, Vals) -> list_to_tuple([Shape, Proto | Vals]);
with_slots({Shape, _}, Cell, Vals) ->
    [_ | Kept] = tuple_to_list(Cell),
    list_to_tuple([Shape | Kept ++ Vals]).

chain_same(_, ?NONE, []) -> true;
chain_same(Cells, {?SOME, PId}, [{PId, PCell} | Rest]) ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        PCell -> chain_same(Cells, ?PROTO_OF(PCell), Rest);
        _ -> false
    end;
chain_same(_, _, _) -> false.

%% fill only when the run appended every key in order onto sid
init_fill(St, Id, Sid, Proto, Keys, Site)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    Shapes = ?STORED(?STORE_SHAPES, St),
    Ics = ?STORED(?STORE_ICS, St),
    Entry = case ?IS_SHAPED(Cell)
                 andalso ?SHAPED_PROTO(Cell) =:= Proto
                 andalso appended(Shapes, Sid, Keys) of
        To when is_integer(To), To =:= ?SHAPE_ID(Cell) ->
            case chain_of(Cells, Proto, ?IC_INIT_HOPS, []) of
                none -> ?IC_OFF;
                Chain -> {?IC_INIT, Sid, To, {?HELD_SHAPE(Cell), Proto}, Chain}
            end;
        _ -> ?IC_OFF
    end,
    ?SET_STORED(?STORE_ICS, St, Ics#{Site => Entry}).

appended(_, Sid, []) -> Sid;
appended(Shapes, Sid, [K | Ks]) ->
    case Shapes of
        #{Sid := Desc} ->
            SlotCount = element(?SHAPE_SLOT_COUNT, Desc),
            Step = ?SHAPE_STEP(K),
            case element(?SHAPE_TRANSITIONS, Desc) of
                #{Step := {To, _}} ->
                    case Shapes of
                        #{To := ToDesc}
                          when element(?SHAPE_SLOT_COUNT, ToDesc) =:= SlotCount + 1 ->
                            appended(Shapes, To, Ks);
                        _ -> false
                    end;
                _ -> false
            end;
        _ -> false
    end.

chain_of(_, ?NONE, _, Acc) -> lists:reverse(Acc);
chain_of(_, _, 0, _) -> none;
chain_of(Cells, {?SOME, PId}, Fuel, Acc) ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        PCell when element(1, PCell) =:= ?SOBJECT_TAG;
                   ?IS_SHAPED(PCell);
                   element(1, PCell) =:= ?SARRAY_TAG;
                   element(1, PCell) =:= ?SPROMISE_TAG;
                   element(1, PCell) =:= ?SBUFFER_TAG ->
            chain_of(Cells, ?PROTO_OF(PCell), Fuel - 1,
                     [{PId, PCell} | Acc]);
        _ -> none
    end;
chain_of(_, _, _, _) -> none.

set_named_many(St, Obj, Keys, Vals, Strict) when ?IS_HANDLE(Obj) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Obj, Cells) of
        Cell when ?CAN_GROW(Cell) ->
            shaped_run(St, Cells, Obj, Obj, Cell, Keys, Vals, Strict,
                       ?STORED(?STORE_SHAPES, St), false);
        _ -> each_named(St, Obj, Keys, Vals, Strict)
    end;
set_named_many(St, Obj, Keys, Vals, Strict) ->
    each_named(St, Obj, Keys, Vals, Strict).

shaped_run(St, Cells, Id, Obj, Cell, [K | Ks], [V | Vs], Strict, Shapes, Dirty) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
            shaped_run(St, Cells, Id, Obj, ?SLOT_SET(Cell, Off, V), Ks, Vs, Strict, Shapes, true);
        {Sid, _} ->
            To = arc_rt_obj_ffi:shaped_next(Shapes, Sid, K),
            case To =/= miss
                 andalso arc_rt_obj_ffi:named_write_walk(Cells, Shapes, ?SHAPED_PROTO(Cell), K,
                                                         ?MAX_PROTO_HOPS) of
                true ->
                    shaped_run(St, Cells, Id, Obj, ?SLOT_ADDED(Cell, To, V), Ks, Vs, Strict,
                               Shapes, true);
                false ->
                    each_named(commit(St, Cells, Id, Cell, Dirty), Obj, [K | Ks], [V | Vs],
                               Strict)
            end
    end;
shaped_run(St, Cells, Id, _, Cell, _, _, _, _, Dirty) -> commit(St, Cells, Id, Cell, Dirty).

commit(St, _, _, _, false) -> St;
commit(St, Cells, Id, Cell, true) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells)).

each_named(St, Obj, [K | Ks], [V | Vs], Strict) ->
    each_named(arc_rt_obj_ffi:set_named(St, Obj, K, V, Strict), Obj,
               Ks, Vs, Strict);
each_named(St, _, _, _, _) -> St.

%% builds a literal of distinct plain named keys as one shaped cell, caching its shape by site
new_object_shaped(St, Keys, Vals, Site) when tuple_size(St) =:= ?AGENT_SIZE ->
    Proto = ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)),
    case ?STORED(?STORE_ICS, St) of
        #{Site := {?IC_LITERAL, Blank}}
          when ?SHAPED_PROTO(Blank) =:= Proto ->
            alloc_shaped(St, Blank, Vals);
        _ ->
            {Shape, St1} = 'arc@rt@obj':literal_shape(St, Keys),
            Blank = {Shape, Proto},
            Ics = ?STORED(?STORE_ICS, St1),
            alloc_shaped(?SET_STORED(?STORE_ICS, St1, Ics#{Site => {?IC_LITERAL, Blank}}),
                         Blank, Vals)
    end.

alloc_shaped(St, {Shape, Proto}, Vals) when tuple_size(St) =:= ?AGENT_SIZE ->
    Id = element(?AGENT_NEXT_ID, St),
    Cell = list_to_tuple([Shape, Proto | Vals]),
    {Id,
     ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, Cell)}.

new_object_props(St, Keys, Vals) ->
    alloc_object_props(St, Keys, Vals).

alloc_object_props(St, Keys, Vals)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Seq = element(?AGENT_PROP_SEQ, St),
    {Props, Seq1} = props_of(Keys, Vals, Seq, []),
    Proto = ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)),
    Cell = {?SOBJECT_TAG, ?ORDINARY, Proto, Props, ?ELEMS_NONE, true},
    Id = element(?AGENT_NEXT_ID, St),
    St1 = ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, Cell),
    St2 = setelement(?AGENT_PROP_SEQ, St1, Seq1),
    {Id, St2}.

props_of([K | Ks], [V | Vs], Seq, Acc) ->
    props_of(Ks, Vs, Seq + 1, [{?KEY_ID(K), ?NAMED_ENTRY(K, V, Seq)} | Acc]);
props_of([], [], Seq, Acc) -> {maps:from_list(Acc), Seq}.
