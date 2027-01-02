%% private names of compiled code, where the object has them plainly. No other key has the
%% id of one
-module(arc_rt_private_ffi).
-export([get/3, set/4, add/4]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-define(CLASS, 'arc@rt@class').

%% §7.3.30
get(St, Obj, {?KEY_PRIVATE, Id, _} = K) when ?IS_HANDLE(Obj) ->
    case arena_get(Obj, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{Id := {_, Off}} -> {?SLOT_AT(Cell, Off), St};
                _ -> ?CLASS:private_get(St, Obj, K)
            end;
        {?SOBJECT_TAG, _, _, #{Id := {_, {?ACCESSORPROPERTY_TAG, {?SOME, Getter}, _, _, _, _}}},
         _, _} ->
            arc_rt_call_ic_ffi:call_by_kind0(St, Getter, Obj);
        {?SOBJECT_TAG, _, _, #{Id := {_, V, _}}, _, _} -> {V, St};
        _ -> ?CLASS:private_get(St, Obj, K)
    end;
get(St, Obj, K) -> ?CLASS:private_get(St, Obj, K).

%% §7.3.31. A method is there as another kind of key
set(St, Obj, {?KEY_PRIVATE, Id, _} = K, V)
  when ?IS_HANDLE(Obj), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Obj, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{Id := {{?KEY_PRIVATE, _, _}, Off}} ->
                    Cells1 = arc_rt_arena_ffi:set(Obj, ?SLOT_SET(Cell, Off, V), Cells),
                    {V, setelement(?AGENT_CELLS, St, Cells1)};
                _ -> ?CLASS:private_set(St, Obj, K, V)
            end;
        {?SOBJECT_TAG, _, _,
         #{Id := {_, {?ACCESSORPROPERTY_TAG, _, {?SOME, Setter}, _, _, _}}}, _, _} ->
            {_, St1} = arc_rt_call_ic_ffi:call_by_kind1(St, Setter, Obj, V),
            {V, St1};
        _ -> ?CLASS:private_set(St, Obj, K, V)
    end;
set(St, Obj, K, V) -> ?CLASS:private_set(St, Obj, K, V).

%% §7.3.28
add(St, Obj, {?KEY_PRIVATE, Id, _} = K, V)
  when ?IS_HANDLE(Obj), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arena_get(Obj, Cells),
    To = ?IS_SHAPED(Cell) andalso ?CAN_GROW(Cell) andalso not is_map_key(Id, ?OFFSETS(Cell))
        andalso ?SHAPED_NEXT(?STORED(?STORE_SHAPES, St), ?SHAPE_ID(Cell), Id),
    case To of
        _ when is_atom(To) -> ?CLASS:private_field_add(St, Obj, K, V);
        _ ->
            Cells1 = arc_rt_arena_ffi:set(Obj, ?SLOT_ADDED(Cell, To, V), Cells),
            setelement(?AGENT_CELLS, St, Cells1)
    end;
add(St, Obj, K, V) -> ?CLASS:private_field_add(St, Obj, K, V).
