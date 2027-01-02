%% object model kernels; exports may answer miss for the general path
-module(arc_rt_obj_ffi).
-export([set_prop_own_data/4, set_named/5,
         plain_copy_data_props/3, plain_for_in_keys/2, plain_own_enum_pairs/2,
         create_data_prop/4,
         get_named/4,
         get_named_site/4,
         instanceof_i32/3, instanceof_i32_general/3,
         get_elem/3, set_elem/4, get_elem_general/3, set_elem_general/4,
         set_elem_general_strict/4,
         array_lit/2,
         array_lit_packed/2, pair_arrays/3,
         global_peek/2, global_get/2,
         named_write_walk/5, chain_takes_named_write/4, named_plain/2,
         chain_takes_index_write/4, index_chain_plain/3, remembering/2,
         shape_slots_new/0, shape_slots_get/2, shape_slots_set/3,
         shape_slots_append/2, shape_step/1, shaped_own_keys/1, get_symbol_data/3,
         get_named_data/3]).

-include("arc_rt_layout.hrl").

-compile({inline, [peek_named/3, live_cell/2, general_get/3,
                   named_plain/2, birth_plain/2, store_put_seq/3, index_read/2,
                   index_write/4, elem_write/3, named_write_walk_next/5,
                   set_prop_new/6, chain_takes_named_write/4,
                   with_cells/2, with_props/2, with_value/2,
                   noticed/3]}).

-define(IC_READ_WAYS, 8).

%% nested constant array literals arrive as {js_alit, Elems}
array_lit(St, Elems) ->
    {Vs, St1} = array_lit_elems(Elems, St, []),
    'arc@rt@obj':new_array(St1, Vs).

array_lit_elems([{js_alit, Sub} | T], St, Acc) ->
    {V, St1} = array_lit(St, Sub),
    array_lit_elems(T, St1, [V | Acc]);
array_lit_elems([V | T], St, Acc) -> array_lit_elems(T, St, [V | Acc]);
array_lit_elems([], St, Acc) -> {lists:reverse(Acc), St}.

array_lit_packed(St, Bin) -> array_lit(St, binary_to_term(Bin)).

%% an array [Of(K), V] for each {K, V}
pair_arrays(St, Pairs, Of) ->
    Proto = ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)),
    %% so few items sit in a bare tuple
    Cells = [{?SOBJECT_TAG, {?ARRAYOBJ_TAG, 2}, Proto, #{}, [], {?ELEMS_DENSE, {Of(K), V}}, true}
             || {K, V} <- Pairs],
    {handles(element(?AGENT_NEXT_ID, St), Cells), arc_rt_store_ffi:cells_new(St, Cells)}.

handles(Id, [_ | More]) -> [{?HANDLE_TAG, Id} | handles(Id + 1, More)];
handles(_, []) -> [].

get_named(St, Recv = {?HANDLE_TAG, Id}, K, Site) ->
    Cells = element(?AGENT_CELLS, St),
    read_named(St, Cells, Recv, arc_rt_arena_ffi:get(Id, Cells), K, Site);
get_named(St, Recv, K, _) -> read_prim(St, Recv, K).

get_named_site(St, Recv = {?HANDLE_TAG, Id}, K, Site) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    case Cell of
        {?SSHAPEDOBJECT_TAG, Sid, _, Slots, _} ->
            case ?STORED(?STORE_ICS, St) of
                #{Site := {?IC_READ, K, #{Sid := Off}}} ->
                    {?SLOT_AT(Slots, Off), St};
                _ -> read_named(St, Cells, Recv, Cell, K, Site)
            end;
        {?SOBJECT_TAG, Kind, _, #{?KEY_ID(K) := {T, Prop}}, _, _, _}
          when ?IS_PLAIN_KIND(Kind), ?IS_TEXT_OF(T, K), element(1, Prop) =:= ?DATAPROPERTY_TAG ->
            {element(?DATAPROPERTY_VALUE, Prop), St};
        _ -> read_named(St, Cells, Recv, Cell, K, Site)
    end;
get_named_site(St, Recv, K, _) -> read_prim(St, Recv, K).

read_named(St, Cells, Recv, {?SSHAPEDOBJECT_TAG, Sid, Proto, Slots, Offs},
           K, Site) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) ->
            {?SLOT_AT(Slots, Off), ic_fill(St, Site, Sid, Off, K)};
        _ ->
            read_proto(St, Cells, ?STORED(?STORE_SHAPES, St), Proto, Recv,
                       K)
    end;
read_named(St, Cells, Recv, Cell, K, _)
  when element(1, Cell) =:= ?SOBJECT_TAG ->
    Kind = element(?SOBJECT_KIND, Cell),
    case named_plain(Kind, K) of
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := {T, Prop}}
                  when ?IS_TEXT_OF(T, K), element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                    {element(?DATAPROPERTY_VALUE, Prop), St};
                #{?KEY_ID(K) := _} -> general_get(St, Recv, K);
                _ ->
                    read_proto(St, Cells, ?STORED(?STORE_SHAPES, St),
                               element(?SOBJECT_PROTO, Cell), Recv, K)
            end;
        false when element(1, Kind) =:= ?ARRAYOBJ_TAG ->
            {element(?ARRAYOBJ_LENGTH, Kind), St};
        false -> general_get(St, Recv, K)
    end;
read_named(St, _, Recv, _, K, _) -> general_get(St, Recv, K).

read_proto(St, Cells, Shapes, Proto, Recv, K) ->
    case proto_read(Cells, Shapes, Proto, K, ?MAX_PROTO_HOPS) of
        miss -> general_get(St, Recv, K);
        V -> {V, St}
    end.

read_prim(St, S, ?LENGTH_KEY_BY_ID) when ?IS_STR(S) ->
    {arc_rt_js_string_ffi:length(S), St};
read_prim(St, S, K) when ?IS_STR(S) ->
    read_wrapper(St, ?REALM_STRING, S, K);
read_prim(St, N, K) when is_number(N) ->
    read_wrapper(St, ?REALM_NUMBER, N, K);
read_prim(St, Recv, K) -> general_get(St, Recv, K).

read_wrapper(St, Which, Recv, K) ->
    Pair = element(Which, element(?AGENT_REALM, St)),
    read_proto(St, element(?AGENT_CELLS, St), ?STORED(?STORE_SHAPES, St),
               {?SOME, element(?BUILTINPAIR_PROTOTYPE, Pair)}, Recv, K).

general_get(St, Recv, K) ->
    'arc@rt@obj':get_prop_untyped_key(St, Recv, {?STRINGKEY_TAG, K}).

%% a property that is plain data wherever it is found, or miss
get_named_data(St, {?HANDLE_TAG, _} = Recv, K) ->
    proto_read(element(?AGENT_CELLS, St), ?STORED(?STORE_SHAPES, St), {?SOME, Recv}, K,
               ?MAX_PROTO_HOPS).

%% §10.1.8.1 ordinary get while every hop is plain data
proto_read(_, _, ?NONE, _, _) -> undefined;
proto_read(_, _, _, _, 0) -> miss;
proto_read(Cells, Shapes, {?SOME, {?HANDLE_TAG, Id}}, K, Fuel) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SSHAPEDOBJECT_TAG, _, Proto, Slots, Offs} ->
            case Offs of
                #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Slots, Off);
                _ -> proto_read(Cells, Shapes, Proto, K, Fuel - 1)
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), K) of
                false -> miss;
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?KEY_ID(K) := {T, Prop}}
                          when ?IS_TEXT_OF(T, K),
                               element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                            element(?DATAPROPERTY_VALUE, Prop);
                        #{?KEY_ID(K) := _} -> miss;
                        _ ->
                            proto_read(Cells, Shapes,
                                       element(?SOBJECT_PROTO, Cell), K,
                                       Fuel - 1)
                    end
            end;
        _ -> miss
    end;
proto_read(_, _, _, _, _) -> miss.

named_plain(Kind, K) -> ?NAMED_KEY_IS_PLAIN(Kind, K).

birth_plain(Birth, K) ->
    ?LAZY_KEY_IS_PLAIN(Birth, K).

ic_fill(St, none, _, _, _) -> St;
ic_fill(St, Site, Sid, Off, K) ->
    Ics = ?STORED(?STORE_ICS, St),
    case Ics of
        #{Site := {?IC_READ, K, Offs}}
          when map_size(Offs) < ?IC_READ_WAYS ->
            ?SET_STORED(?STORE_ICS, St,
                                  Ics#{Site := {?IC_READ, K,
                                                Offs#{Sid => Off}}});
        #{Site := _} -> St;
        _ ->
            ?SET_STORED(?STORE_ICS, St,
                                  Ics#{Site => {?IC_READ, K,
                                                #{Sid => Off}}})
    end.

global_peek(St, K) ->
    {?HANDLE_TAG, GId} = element(?REALM_GLOBAL_OBJECT, element(?AGENT_REALM, St)),
    peek_named(St, arc_rt_arena_ffi:get(GId, element(?AGENT_CELLS, St)), K).

global_get(St, K) ->
    case global_peek(St, K) of
        miss -> 'arc@rt@lang':global_get(St, ?KEY_TEXT(K));
        V -> {V, St}
    end.

peek_named(_, {?SSHAPEDOBJECT_TAG, _, _, Slots, Offs}, K) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Slots, Off);
        _ -> miss
    end;
peek_named(_, Cell, K) when element(1, Cell) =:= ?SOBJECT_TAG ->
    case named_plain(element(?SOBJECT_KIND, Cell), K) of
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := {T, Prop}}
                  when ?IS_TEXT_OF(T, K), element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                    element(?DATAPROPERTY_VALUE, Prop);
                _ -> miss
            end;
        false -> miss
    end;
peek_named(_, _, _) -> miss.

%% §10.1.9.1 ordinary set when it lands as plain data
set_prop_own_data(St, {?HANDLE_TAG, Id}, K, V) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SSHAPEDOBJECT_TAG, _, _, _, _} = Shaped ->
            Shapes = ?STORED(?STORE_SHAPES, St),
            case shaped_write(Cells, Shapes, Shaped, K, V) of
                miss -> miss;
                NewCell ->
                    with_cells(St,
                                  arc_rt_arena_ffi:set(Id, NewCell, Cells))
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), K) of
                false -> miss;
                true ->
                    Props = element(?SOBJECT_PROPS, Cell),
                    case Props of
                        #{?KEY_ID(K) := {T, Prop}}
                          when ?IS_TEXT_OF(T, K),
                               element(1, Prop) =:= ?DATAPROPERTY_TAG,
                               element(?DATAPROPERTY_WRITABLE, Prop) =:= true ->
                            NewProp = with_value(Prop, V),
                            NewCell = with_props(Cell, Props#{?KEY_ID(K) := {T, NewProp}}),
                            St1 = with_cells(St,
                                               arc_rt_arena_ffi:set(Id, NewCell, Cells)),
                            noticed(St1, Id, Cell);
                        #{?KEY_ID(K) := _} -> miss;
                        _ when element(?SOBJECT_EXTENSIBLE, Cell) =:= true ->
                            case chain_takes_named_write(
                                   St, Cells, element(?SOBJECT_PROTO, Cell), K) of
                                false -> miss;
                                true -> set_prop_new(St, Cells, Id, Cell, K, V);
                                {true, St1} ->
                                    set_prop_new(St1, Cells, Id, Cell, K, V)
                            end;
                        _ -> miss
                    end
            end;
        _ -> miss
    end;
set_prop_own_data(_, _, _, _) -> miss.

set_prop_new(St, Cells, Id, Cell, K, V)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Seq = element(?AGENT_PROP_SEQ, St),
    Props = element(?SOBJECT_PROPS, Cell),
    NewCell = with_props(Cell, Props#{?KEY_ID(K) =>
                                          ?NAMED_ENTRY(K, ?PLAIN_PROPERTY(V, Seq))}),
    St1 = store_put_seq(St, arc_rt_arena_ffi:set(Id, NewCell, Cells), Seq + 1),
    noticed(?DICTIONARY_GROWN(St1, map_size(Props)), Id, Cell).

%% true when no proto can intercept a plain write at k, memo in plain_write_protos
chain_takes_named_write(_, _, ?NONE, _) -> true;
chain_takes_named_write(St, Cells, {?SOME, {?HANDLE_TAG, PId}} = Proto, K) ->
    case ?STORED(?STORE_PLAIN_WRITE_PROTOS, St) of
        #{PId := Memo} when ?LETS_WRITE(Memo, ?KEY_ID(K)) -> true;
        #{PId := _} ->
            named_write_walk(Cells, ?STORED(?STORE_SHAPES, St), Proto, K, ?MAX_PROTO_HOPS);
        _ -> remember_plain_chain(St, Cells, Proto, K)
    end.

%% true | false | {true, St1}, as chain_takes_named_write but for an index
chain_takes_index_write(St, Cells, Proto, Idx) ->
    case index_chain_plain(St, Cells, Proto) of
        false -> index_write_walk(Cells, Proto, Idx, ?MAX_PROTO_HOPS);
        Plain -> Plain
    end.

%% true | false | {true, St1}: no proto can intercept a plain write at any
%% index, memo in plain_index_protos; writable data on a proto intercepts nothing
index_chain_plain(_, _, ?NONE) -> true;
index_chain_plain(St, Cells, {?SOME, {?HANDLE_TAG, PId}} = Proto) ->
    Meta = ?STORED(?STORE_META, St),
    Memo = element(?STOREMETA_PLAIN_INDEX_PROTOS, Meta),
    case is_map_key(PId, Memo) of
        true -> true;
        false ->
            case index_chain_ids(Cells, Proto, ?MAX_PROTO_HOPS, []) of
                false -> false;
                Ids ->
                    Memo1 = lists:foldl(fun(Id, M) -> M#{Id => nil} end, Memo, Ids),
                    {true,
                     ?SET_STORED(?STORE_META, St,
                                setelement(?STOREMETA_PLAIN_INDEX_PROTOS, Meta,
                                           Memo1))}
            end
    end.

index_chain_ids(_, ?NONE, _, Ids) -> Ids;
index_chain_ids(Cells, {?SOME, {?HANDLE_TAG, PId}}, Fuel, Ids) when Fuel > 0 ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        {?SSHAPEDOBJECT_TAG, _, P2, _, _} ->
            index_chain_ids(Cells, P2, Fuel - 1, [PId | Ids]);
        {?SOBJECT_TAG, _, _, _, _, Els, ?FROZEN} when Els =/= ?ELEMS_NONE -> false;
        {?SOBJECT_TAG, Kind, P2, Props, _, _, _} ->
            index_writes_pass(Kind)
                andalso index_props_writable(maps:next(maps:iterator(Props)))
                andalso index_chain_ids(Cells, P2, Fuel - 1, [PId | Ids]);
        _ -> false
    end;
index_chain_ids(_, _, _, _) -> false.

index_props_writable(none) -> true;
index_props_writable({Slot, {_, Prop}, I}) when Slot < 0 ->
    case Prop of
        {?DATAPROPERTY_TAG, _, true, _, _, _} ->
            index_props_writable(maps:next(I));
        _ -> false
    end;
index_props_writable({_, _, I}) -> index_props_writable(maps:next(I)).

%% the store a true | {true, St1} answer leaves
store_put_seq(St, Cells, Seq) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_PROP_SEQ, setelement(?AGENT_CELLS, St, Cells), Seq).

%% size guards make these record updates instead of bif calls
with_cells(St, Cells) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St, Cells).

%% after a write to the object Id, for those who read past it
noticed(St, Id, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    case element(?SOBJECT_KIND, Cell) of
        ?GLOBALOBJ -> ?GLOBAL_WRITTEN(St);
        ?WATCHEDOBJ -> ?WATCHED_WRITTEN(St, Id);
        _ -> St
    end.

with_props(Cell, Props) when tuple_size(Cell) =:= ?SOBJECT_SIZE ->
    setelement(?SOBJECT_PROPS, Cell, Props).

with_value(Prop, V) when tuple_size(Prop) =:= ?DATAPROPERTY_SIZE ->
    setelement(?DATAPROPERTY_VALUE, Prop, V).

set_named(St, Obj, K, V, Strict) ->
    case set_prop_own_data(St, Obj, K, V) of
        miss ->
            {_, St1} = case Strict of
                true -> 'arc@rt@obj':set_prop_strict_untyped_key(St, Obj, K, V);
                false -> 'arc@rt@obj':set_prop_untyped_key(St, Obj, K, V)
            end,
            St1;
        St1 -> St1
    end.

%% §7.3.5 create data property, new plain key only
create_data_prop(St, Recv = {?HANDLE_TAG, Id}, Key, V) ->
    PK = case Key of
        {?STRINGKEY_TAG, K} -> K;
        K -> K
    end,
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    R = case PK of
        {?KEY_NAMED, _, _} when element(1, Cell) =:= ?SSHAPEDOBJECT_TAG ->
            shaped_define(?STORED(?STORE_SHAPES, St), Cell, PK, V);
        {?KEY_NAMED, _, _} when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), PK) of
                true -> plain_define(Cell, ?KEY_ID(PK), ?KEY_TEXT(PK), V, St);
                false -> miss
            end;
        {?KEY_INDEX, Idx} when element(1, Cell) =:= ?SOBJECT_TAG ->
            case index_keys_in_props(element(?SOBJECT_KIND, Cell)) of
                true -> plain_define(Cell, ?INDEX_SLOT(Idx), <<>>, V, St);
                false -> miss
            end;
        _ -> miss
    end,
    case R of
        miss -> 'arc@rt@obj':create_data_prop_general(St, Recv, Key, V);
        {seq, NewCell, Seq} ->
            St1 = store_put_seq(St, arc_rt_arena_ffi:set(Id, NewCell, Cells), Seq),
            Size = map_size(element(?SOBJECT_PROPS, NewCell)) - 1,
            {true, noticed(?DICTIONARY_GROWN(St1, Size), Id, NewCell)};
        NewCell ->
            St1 = with_cells(St, arc_rt_arena_ffi:set(Id, NewCell, Cells)),
            {true, noticed(St1, Id, NewCell)}
    end;
create_data_prop(St, Recv, Key, V) ->
    'arc@rt@obj':create_data_prop_general(St, Recv, Key, V).

plain_define(Cell, Slot, Text, V, St) ->
    Seq = element(?AGENT_PROP_SEQ, St),
    Props = element(?SOBJECT_PROPS, Cell),
    case is_map_key(Slot, Props) orelse
         element(?SOBJECT_EXTENSIBLE, Cell) =/= true of
        true -> miss;
        false ->
            {seq, with_props(Cell,
                             Props#{Slot => {Text, ?PLAIN_PROPERTY(V, Seq)}}),
             Seq + 1}
    end.

shaped_define(Shapes, {?SSHAPEDOBJECT_TAG, Sid, P, Slots, Offs} = Shaped, K, V) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) ->
            setelement(?SSHAPEDOBJECT_SLOTS, Shaped, ?SLOT_SET(Slots, Off, V));
        _ ->
            case shaped_next(Shapes, Sid, K) of
                miss -> miss;
                {To, ToOffs} ->
                    {?SSHAPEDOBJECT_TAG, To, P, erlang:append_element(Slots, V), ToOffs}
            end
    end.

%% in the order they were added
shaped_own_keys(Offs) ->
    [{?STRINGKEY_TAG, K} || {K, _} <- lists:keysort(2, maps:values(Offs))].

shaped_next(Shapes, Sid, K) ->
    Step = ?SHAPE_STEP(K),
    ?SHAPED_NEXT(Shapes, Sid, Step).

shape_step(K) -> ?SHAPE_STEP(K).

%% §7.3.22 ordinary has instance
instanceof_i32(St, V, {?HANDLE_TAG, CId}) ->
    case live_cell(St, CId) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG,
                  element(?SOBJECT_SYMBOL_PROPS, Cell) =:= [] ->
            case element(?SOBJECT_KIND, Cell) of
                Kind when element(1, Kind) =:= ?COMPILEDFN_TAG ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?KEY_ID(?PROTOTYPE_KEY) := {_, Prop}}
                          when element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                            case element(?DATAPROPERTY_VALUE, Prop) of
                                {?HANDLE_TAG, PId} -> proto_has(St, V, PId, ?MAX_PROTO_HOPS);
                                _ -> miss
                            end;
                        _ -> miss
                    end;
                _ -> miss
            end;
        _ -> miss
    end;
instanceof_i32(_, _, _) -> miss.

instanceof_i32_general(St, V, Ctor) ->
    case 'arc@rt@ops':instance_of(St, V, Ctor) of
        {true, St1} -> {1, St1};
        {false, St1} -> {0, St1}
    end.

%% 1 | 0 | miss
proto_has(St, {?HANDLE_TAG, VId}, PId, Fuel) when Fuel > 0 ->
    case live_cell(St, VId) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG,
                  element(1, element(?SOBJECT_KIND, Cell)) =:= ?PROXYOBJ_TAG ->
            miss;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG;
                  element(1, Cell) =:= ?SSHAPEDOBJECT_TAG ->
            case element(?CELL_PROTO, Cell) of
                ?NONE -> 0;
                {?SOME, {?HANDLE_TAG, PId}} -> 1;
                {?SOME, {?HANDLE_TAG, Next}} ->
                    proto_has(St, {?HANDLE_TAG, Next}, PId, Fuel - 1);
                _ -> miss
            end;
        _ -> miss
    end;
proto_has(_, {?HANDLE_TAG, _}, _, _) -> miss;
proto_has(_, _, _, _) -> 0.

get_elem(St, {?HANDLE_TAG, Id}, Idx)
  when is_integer(Idx), Idx >= 0, Idx =< ?MAX_ARRAY_INDEX ->
    index_read(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)), Idx);
get_elem(St, Recv, Idx)
  when is_float(Idx), Idx >= 0.0, Idx == trunc(Idx) ->
    get_elem(St, Recv, trunc(Idx));
get_elem(St, {?HANDLE_TAG, Id}, Key) when ?IS_STR(Key) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {?STRINGKEY_TAG, {?KEY_NAMED, _, _} = K} ->
            Cells = element(?AGENT_CELLS, St),
            case named_read(Cells, ?STORED(?STORE_SHAPES, St),
                            arc_rt_arena_ffi:get(Id, Cells), K) of
                undefined -> miss;
                V -> V
            end;
        {?STRINGKEY_TAG, {?KEY_INDEX, Idx}} ->
            index_read(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)), Idx);
        _ -> miss
    end;
get_elem(_, _, _) -> miss.

%% the general half of obj[idx], called when get_elem answers miss: key
%% coercion (toobject(obj) first, then topropertykey(idx)) and a full get.
%% the key step is written out in each of these, not shared, to keep the
%% general path at one extra call over the inline code it replaces
get_elem_general(St, Obj, Idx) ->
    case arc_rt_val_ffi:property_key_of(Idx) of
        Miss when is_atom(Miss) ->
            {Key, St1} = 'arc@rt@val':to_property_key_of(St, Obj, Idx),
            'arc@rt@obj':get_prop_untyped_key(St1, Obj, Key);
        Key ->
            'arc@rt@obj':get_prop_untyped_key(St, Obj, Key)
    end.

%% the general half of obj[idx] = v, called when set_elem answers miss
set_elem_general(St, Obj, Idx, V) ->
    case arc_rt_val_ffi:property_key_of(Idx) of
        Miss when is_atom(Miss) ->
            {Key, St1} = 'arc@rt@val':to_property_key_of(St, Obj, Idx),
            'arc@rt@obj':set_prop_untyped_key(St1, Obj, Key, V);
        Key ->
            'arc@rt@obj':set_prop_untyped_key(St, Obj, Key, V)
    end.

%% the same in strict code, where a failed set throws
set_elem_general_strict(St, Obj, Idx, V) ->
    case arc_rt_val_ffi:property_key_of(Idx) of
        Miss when is_atom(Miss) ->
            {Key, St1} = 'arc@rt@val':to_property_key_of(St, Obj, Idx),
            'arc@rt@obj':set_prop_strict_untyped_key(St1, Obj, Key, V);
        Key ->
            'arc@rt@obj':set_prop_strict_untyped_key(St, Obj, Key, V)
    end.

index_read(Cell, Idx) when element(1, Cell) =:= ?SOBJECT_TAG ->
    case element(?SOBJECT_KIND, Cell) of
        {?ARRAYOBJ_TAG, Length} when Idx < Length ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?INDEX_SLOT(Idx) := _} -> miss;
                _ ->
                    case element(?SOBJECT_ELEMENTS, Cell) of
                        {?ELEMS_DENSE, A} ->
                            case arc_tree_array_ffi:get_or_hole(Idx, A) of
                                ?ELEMS_HOLE -> miss;
                                V -> V
                            end;
                        {?ELEMS_SPARSE, #{Idx := V}} -> V;
                        {?ELEMS_SHIFTED, Off, A} ->
                            case arc_tree_array_ffi:get_or_hole(Off + Idx, A) of
                                ?ELEMS_HOLE -> miss;
                                V -> V
                            end;
                        _ -> miss
                    end
            end;
        Kind ->
            case index_keys_in_props(Kind) of
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?INDEX_SLOT(Idx) := {_, Prop}}
                          when element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                            element(?DATAPROPERTY_VALUE, Prop);
                        _ -> miss
                    end;
                false -> miss
            end
    end;
index_read(_, _) -> miss.

named_read(Cells, Shapes, {?SSHAPEDOBJECT_TAG, _, Proto, Slots, Offs}, K) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Slots, Off);
        _ -> proto_read(Cells, Shapes, Proto, K, ?MAX_PROTO_HOPS)
    end;
named_read(Cells, Shapes, Cell, K) when element(1, Cell) =:= ?SOBJECT_TAG ->
    Kind = element(?SOBJECT_KIND, Cell),
    case named_plain(Kind, K) of
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := {T, Prop}}
                  when ?IS_TEXT_OF(T, K), element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                    element(?DATAPROPERTY_VALUE, Prop);
                #{?KEY_ID(K) := _} -> miss;
                _ ->
                    proto_read(Cells, Shapes, element(?SOBJECT_PROTO, Cell),
                               K, ?MAX_PROTO_HOPS)
            end;
        false when element(1, Kind) =:= ?ARRAYOBJ_TAG ->
            element(?ARRAYOBJ_LENGTH, Kind);
        false -> miss
    end;
named_read(_, _, _, _) -> miss.

index_keys_in_props(Kind) when is_atom(Kind) -> true;
index_keys_in_props(Kind) ->
    case element(1, Kind) of
        ?ARRAYOBJ_TAG -> false;
        ?ARGUMENTSOBJ_TAG -> false;
        ?STRINGOBJ_TAG -> false;
        ?TYPEDARRAYOBJ_TAG -> false;
        ?PROXYOBJ_TAG -> false;
        ?MODULENS_TAG -> false;
        _ -> true
    end.

set_elem(St, {?HANDLE_TAG, Id}, Idx, V)
  when is_integer(Idx), Idx >= 0, Idx =< ?MAX_ARRAY_INDEX ->
    index_write(St, Id, Idx, V);
set_elem(St, Recv, Idx, V)
  when is_float(Idx), Idx >= 0.0, Idx == trunc(Idx) ->
    set_elem(St, Recv, trunc(Idx), V);
set_elem(St, Recv = {?HANDLE_TAG, Id}, Key, V) when ?IS_STR(Key) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {?STRINGKEY_TAG, {?KEY_NAMED, _, _} = K} ->
            set_prop_own_data(St, Recv, K, V);
        {?STRINGKEY_TAG, {?KEY_INDEX, Idx}} -> index_write(St, Id, Idx, V);
        _ -> miss
    end;
set_elem(_, _, _, _) -> miss.

index_write(St, Id, Idx, V) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        Cell when tuple_size(Cell) =:= ?SOBJECT_SIZE,
                  element(1, Cell) =:= ?SOBJECT_TAG,
                  element(?SOBJECT_EXTENSIBLE, Cell) =:= true ->
            case element(?SOBJECT_KIND, Cell) of
                {?ARRAYOBJ_TAG, Length} when Idx < Length ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?INDEX_SLOT(Idx) := _} -> miss;
                        _ ->
                            case elem_write(element(?SOBJECT_ELEMENTS, Cell), Idx, V) of
                                miss -> miss;
                                NewE ->
                                    NewCell = setelement(?SOBJECT_ELEMENTS, Cell, NewE),
                                    with_cells(St,
                                            arc_rt_arena_ffi:set(Id, NewCell, Cells))
                            end
                    end;
                {?ARRAYOBJ_TAG, Length} when Idx =:= Length ->
                    Props = element(?SOBJECT_PROPS, Cell),
                    Free = (Props =:= #{} orelse may_append(Props, Idx))
                        andalso chain_takes_index_write(
                                  St, Cells, element(?SOBJECT_PROTO, Cell), Idx),
                    case Free of
                        false -> miss;
                        _ ->
                            case elem_append(element(?SOBJECT_ELEMENTS, Cell), Idx, V) of
                                miss -> miss;
                                NewE ->
                                    NewCell = setelement(?SOBJECT_ELEMENTS,
                                        setelement(?SOBJECT_KIND, Cell,
                                            {?ARRAYOBJ_TAG, Length + 1}),
                                        NewE),
                                    St1 = with_cells(remembering(Free, St),
                                                     arc_rt_arena_ffi:set(Id, NewCell, Cells)),
                                    ?GROWN(St1, Length, Length + 1)
                            end
                    end;
                Kind ->
                    case index_keys_in_props(Kind) of
                        true ->
                            index_prop_write(St, Cells, Id, Cell, Idx, V);
                        false -> miss
                    end
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case index_keys_in_props(element(?SOBJECT_KIND, Cell)) of
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?INDEX_SLOT(Idx) := _} ->
                            index_prop_write(St, Cells, Id, Cell, Idx, V);
                        _ -> miss
                    end;
                false -> miss
            end;
        _ -> miss
    end.

%% true when no own property is in the way and length may grow
may_append(Props, Idx) ->
    (not is_map_key(?INDEX_SLOT(Idx), Props))
        andalso case Props of
            #{?KEY_ID(?LENGTH_KEY) := {_, Prop}} ->
                element(1, Prop) =:= ?DATAPROPERTY_TAG andalso
                    element(?DATAPROPERTY_WRITABLE, Prop) =:= true;
            %% some other name is where length would be
            #{?KEY_ID(?LENGTH_KEY) := _} -> false;
            _ -> true
        end.

index_prop_write(St, Cells, Id, Cell, Idx, V) ->
    Props = element(?SOBJECT_PROPS, Cell),
    Slot = ?INDEX_SLOT(Idx),
    case Props of
        #{Slot := {_, Prop}}
          when element(1, Prop) =:= ?DATAPROPERTY_TAG,
               element(?DATAPROPERTY_WRITABLE, Prop) =:= true ->
            NewProp = with_value(Prop, V),
            NewCell = with_props(Cell, Props#{Slot := ?INDEX_ENTRY(NewProp)}),
            St1 = with_cells(St, arc_rt_arena_ffi:set(Id, NewCell, Cells)),
            noticed(St1, Id, Cell);
        #{Slot := _} -> miss;
        _ when element(?SOBJECT_EXTENSIBLE, Cell) =:= true ->
            case chain_takes_index_write(St, Cells,
                                         element(?SOBJECT_PROTO, Cell), Idx) of
                false -> miss;
                Free ->
                    Seq = element(?AGENT_PROP_SEQ, St),
                    Prop = ?PLAIN_PROPERTY(V, Seq),
                    NewCell = with_props(Cell, Props#{Slot => ?INDEX_ENTRY(Prop)}),
                    St1 = store_put_seq(remembering(Free, St),
                                           arc_rt_arena_ffi:set(Id, NewCell, Cells),
                                           Seq + 1),
                    noticed(?DICTIONARY_GROWN(St1, map_size(Props)), Id, Cell)
            end;
        _ -> miss
    end.

%% uncached walk behind chain_takes_index_write
index_write_walk(_, ?NONE, _, _) -> true;
index_write_walk(_, _, _, 0) -> false;
index_write_walk(Cells, {?SOME, {?HANDLE_TAG, PId}}, Idx, Fuel) ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        {?SSHAPEDOBJECT_TAG, _, P2, _, _} ->
            index_write_walk(Cells, P2, Idx, Fuel - 1);
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case index_writes_pass(element(?SOBJECT_KIND, Cell)) of
                false -> false;
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?INDEX_SLOT(Idx) := {_, Prop}} ->
                            element(1, Prop) =:= ?DATAPROPERTY_TAG andalso
                                element(?DATAPROPERTY_WRITABLE, Prop) =:= true;
                        _ when element(?SOBJECT_EXTENSIBLE, Cell) =:= ?FROZEN,
                               element(?SOBJECT_ELEMENTS, Cell) =/= ?ELEMS_NONE ->
                            false;
                        _ ->
                            index_write_walk(Cells, element(?SOBJECT_PROTO, Cell),
                                             Idx, Fuel - 1)
                    end
            end;
        _ -> false
    end;
index_write_walk(_, _, _, _) -> false.

%% kinds whose index keys are all in props or plain elements
index_writes_pass(Kind) ->
    index_keys_in_props(Kind) orelse element(1, Kind) =:= ?ARRAYOBJ_TAG
        orelse (element(1, Kind) =:= ?ARGUMENTSOBJ_TAG
                andalso element(?ARGUMENTSOBJ_MAPPED, Kind) =:= ?NONE).

%% filling a hole creates a property, which is the general path's to decide
elem_write({?ELEMS_DENSE, A}, Idx, V) ->
    case arc_tree_array_ffi:overwrite(Idx, V, A) of
        hole -> miss;
        A1 -> {?ELEMS_DENSE, A1}
    end;
elem_write({?ELEMS_SPARSE, M}, Idx, V) ->
    case M of
        #{Idx := _} -> {?ELEMS_SPARSE, M#{Idx := V}};
        _ -> miss
    end;
elem_write({?ELEMS_SHIFTED, Off, A}, Idx, V) ->
    case arc_tree_array_ffi:overwrite(Off + Idx, V, A) of
        hole -> miss;
        A1 -> {?ELEMS_SHIFTED, Off, A1}
    end;
elem_write(_, _, _) -> miss.

remembering(true, St) -> St;
remembering({true, St}, _) -> St.

elem_append({?ELEMS_DENSE, A}, Idx, V) ->
    {?ELEMS_DENSE, arc_tree_array_ffi:set(Idx, V, A)};
elem_append({?ELEMS_SPARSE, _} = Els, Idx, V) -> arc_rt_elements_ffi:set(Els, Idx, V);
elem_append({?ELEMS_SHIFTED, Off, A}, Idx, V) ->
    {?ELEMS_SHIFTED, Off, arc_tree_array_ffi:set(Off + Idx, V, A)};
elem_append(_, _, _) -> miss.

shape_slots_get(Slots, Off) -> ?SLOT_AT(Slots, Off).

shape_slots_new() -> {}.

shape_slots_set(Slots, Off, V) -> ?SLOT_SET(Slots, Off, V).

shape_slots_append(Slots, V) -> erlang:append_element(Slots, V).

shaped_write(Cells, Shapes, {?SSHAPEDOBJECT_TAG, Sid, P, Slots, Offs} = Shaped, K,
             V) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) ->
            setelement(?SSHAPEDOBJECT_SLOTS, Shaped, ?SLOT_SET(Slots, Off, V));
        _ ->
            case shaped_next(Shapes, Sid, K) of
                miss -> miss;
                {To, ToOffs} ->
                    case named_write_walk(Cells, Shapes, P, K,
                                          ?MAX_PROTO_HOPS) of
                        true ->
                            {?SSHAPEDOBJECT_TAG, To, P, erlang:append_element(Slots, V),
                             ToOffs};
                        false -> miss
                    end
            end
    end.

%% true | false | {true, St1} once a chain is remembered
remember_plain_chain(St, Cells, {?SOME, {?HANDLE_TAG, PId}} = Proto, K) ->
    case chain_memos(Cells, Proto, ?MAX_PROTO_HOPS, ?STORED(?STORE_PLAIN_WRITE_PROTOS, St)) of
        #{PId := Memo} = Memos when ?LETS_WRITE(Memo, ?KEY_ID(K)) ->
            {true, ?SET_STORED(?STORE_PLAIN_WRITE_PROTOS, St, Memos)};
        _ -> named_write_walk(Cells, ?STORED(?STORE_SHAPES, St), Proto, K, ?MAX_PROTO_HOPS)
    end.

%% Memos with every hop's added, or false if a hop is neither ordinary nor
%% shaped. a memo is the ids from that hop up that are not writable data, or
%% nil when __proto__ is the only one
chain_memos(_, ?NONE, _, Memos) -> Memos;
chain_memos(Cells, {?SOME, {?HANDLE_TAG, PId}}, Fuel, Memos) when Fuel > 0 ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        {?SSHAPEDOBJECT_TAG, _, Above, _, _} -> with_memo(Cells, PId, Above, [], Fuel, Memos);
        {?SOBJECT_TAG, Kind, Above, Props, _, _, _} when ?IS_PLAIN_KIND(Kind) ->
            with_memo(Cells, PId, Above, intercepting(maps:to_list(Props)), Fuel, Memos);
        _ -> false
    end;
chain_memos(_, _, _, _) -> false.

with_memo(Cells, PId, Above, Ids, Fuel, Memos) ->
    case chain_memos(Cells, Above, Fuel - 1, Memos) of
        false -> false;
        Memos1 ->
            Inherited = case Above of
                ?NONE -> nil;
                {?SOME, {?HANDLE_TAG, AboveId}} -> map_get(AboveId, Memos1)
            end,
            Memos1#{PId => with_ids(Ids, Inherited)}
    end.

with_ids([], Memo) -> Memo;
with_ids(Ids, nil) -> with_ids(Ids, #{?KEY_ID(?PROTO_KEY) => nil});
with_ids([Id | Ids], Memo) -> with_ids(Ids, Memo#{Id => nil}).

intercepting([{Slot, Entry} | Rest]) when Slot >= 0, Slot band 1 =:= 0 ->
    case Entry of
        {_, {?DATAPROPERTY_TAG, _, true, _, _, _}} -> intercepting(Rest);
        _ when Slot =:= ?KEY_ID(?PROTO_KEY) -> intercepting(Rest);
        %% moved off an id another name had first
        {_, _, Id} -> [Id | intercepting(Rest)];
        _ -> [Slot | intercepting(Rest)]
    end;
intercepting([_ | Rest]) -> intercepting(Rest);
intercepting([]) -> [].

%% uncached walk behind chain_takes_named_write
named_write_walk(_, _, ?NONE, _, _) -> true;
named_write_walk(_, _, _, _, 0) -> false;
named_write_walk(Cells, Shapes, {?SOME, {?HANDLE_TAG, PId}}, K, Fuel) ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        {?SSHAPEDOBJECT_TAG, _, P2, _, Offs} ->
            case Offs of
                #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) -> true;
                _ -> named_write_walk_next(Cells, Shapes, P2, K, Fuel)
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), K) of
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?KEY_ID(K) := {T, Prop}} when ?IS_TEXT_OF(T, K) ->
                            element(1, Prop) =:= ?DATAPROPERTY_TAG andalso
                                element(?DATAPROPERTY_WRITABLE, Prop) =:= true;
                        #{?KEY_ID(K) := _} -> false;
                        _ ->
                            named_write_walk_next(Cells, Shapes,
                                                  element(?SOBJECT_PROTO, Cell), K,
                                                  Fuel)
                    end;
                false -> false
            end;
        _ -> false
    end;
named_write_walk(_, _, _, _, _) -> false.

named_write_walk_next(_, _, ?NONE, _, _) -> true;
named_write_walk_next(Cells, Shapes, P, K, Fuel) ->
    named_write_walk(Cells, Shapes, P, K, Fuel - 1).

live_cell(St, Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        ?STORE_FREE_CELL -> miss;
        Cell -> Cell
    end.

%% object spread onto a fresh literal when the source holds only plain data
plain_copy_data_props(St, {?HANDLE_TAG, TId}, {?HANDLE_TAG, SId})
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    Target = arc_rt_arena_ffi:get(TId, Cells),
    Source = arc_rt_arena_ffi:get(SId, Cells),
    case shared_copy(Target, Source) of
        miss -> copy_each(St, Cells, TId, Target, Source);
        NewCell ->
            %% it takes little until one of the two is written to
            Much = map_size(element(?SOBJECT_PROPS, NewCell)) bsr 2,
            St1 = with_cells(St, arc_rt_arena_ffi:set(TId, NewCell, Cells)),
            {copied, arc_rt_store_ffi:weighed(St1, Much)}
    end;
plain_copy_data_props(_, _, _) -> copy_miss.

%% a copy that is all there is to its object can have the same map, when that has
%% more properties than a shape holds
shared_copy(Target, {?SOBJECT_TAG, ?ORDINARY, _, Props, [], ?ELEMS_NONE, _})
  when map_size(Props) > ?MAX_SHAPE_SLOTS ->
    Proto = case Target of
        {?SSHAPEDOBJECT_TAG, _, P, _, Offs} when Offs =:= #{} -> P;
        {?SOBJECT_TAG, ?ORDINARY, P, TProps, [], ?ELEMS_NONE, true} when TProps =:= #{} -> P;
        _ -> miss
    end,
    case Proto =/= miss andalso all_as_assigned(maps:next(maps:iterator(Props))) of
        true -> {?SOBJECT_TAG, ?ORDINARY, Proto, Props, [], ?ELEMS_NONE, true};
        false -> miss
    end;
shared_copy(_, _) -> miss.

%% every entry is a string-keyed property as an assignment makes them
all_as_assigned({Slot, {_, ?PLAIN_PROPERTY(_, _)}, Rest}) when Slot < 0; Slot band 1 =:= 0 ->
    all_as_assigned(?NEXT_ENTRY(Rest));
all_as_assigned(End) -> End =:= none.

copy_each(St, Cells, TId, Target, Source) ->
    case Target of
        {?SOBJECT_TAG, ?ORDINARY, _, TProps, _, _, true} = TCell ->
            case source_pairs(Source) of
                miss -> copy_miss;
                Pairs ->
                    case merge_pairs(Pairs, TProps, element(?AGENT_PROP_SEQ, St)) of
                        miss -> copy_miss;
                        {TProps2, Seq} ->
                            NewCell = setelement(?SOBJECT_PROPS, TCell, TProps2),
                            St1 = store_put_seq(St, arc_rt_arena_ffi:set(TId, NewCell, Cells), Seq),
                            {copied, arc_rt_store_ffi:weighed(St1, length(Pairs) bsl 2)}
                    end
            end;
        {?SSHAPEDOBJECT_TAG, TSid, TProto, TSlots, TOffs} ->
            case source_pairs(Source) of
                miss -> copy_miss;
                Pairs ->
                    case shaped_merge(Pairs, ?STORED(?STORE_SHAPES, St), TSid,
                                      TOffs, TSlots) of
                        miss -> copy_miss;
                        {Sid, Offs, Slots} ->
                            NewCell = {?SSHAPEDOBJECT_TAG, Sid, TProto, Slots, Offs},
                            {copied, with_cells(St,
                                arc_rt_arena_ffi:set(TId, NewCell, Cells))}
                    end
            end;
        _ -> copy_miss
    end.

%% follows shape transitions that exist already; the long way makes new ones
shaped_merge([], _, Sid, Offs, Slots) -> {Sid, Offs, Slots};
shaped_merge([{?PROTO_KEY, _} | _], _, _, _, _) -> miss;
shaped_merge([{K, V} | Rest], Shapes, Sid, Offs, Slots) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) ->
            shaped_merge(Rest, Shapes, Sid, Offs, ?SLOT_SET(Slots, Off, V));
        _ ->
            case shaped_next(Shapes, Sid, K) of
                miss -> miss;
                {To, ToOffs} ->
                    shaped_merge(Rest, Shapes, To, ToOffs,
                                 erlang:append_element(Slots, V))
            end
    end.

source_pairs({?SOBJECT_TAG, Kind, _, Props, [], ?ELEMS_NONE, _}) when ?IS_PLAIN_KIND(Kind) ->
    L = maps:to_list(Props),
    case lists:all(fun plain_named/1, L) of
        false -> miss;
        true ->
            Pairs = [{element(?DATAPROPERTY_SEQ, P), {?KEY_NAMED, Slot, Text},
                      element(?DATAPROPERTY_VALUE, P)}
                     || {Slot, {Text, P}} <- L, element(?DATAPROPERTY_ENUMERABLE, P) =:= true],
            [{K, V} || {_, K, V} <- lists:keysort(1, Pairs)]
    end;
source_pairs({?SSHAPEDOBJECT_TAG, _, _, Slots, Offs}) ->
    [{K, ?SLOT_AT(Slots, Off)} || {K, Off} <- lists:keysort(2, maps:values(Offs))];
source_pairs(_) -> miss.

%% a name in its own slot, so the slot is its id
plain_named({Slot, {_, P}}) when Slot >= 0, Slot band 1 =:= 0 ->
    element(1, P) =:= ?DATAPROPERTY_TAG;
plain_named(_) -> false.

merge_pairs([], Props, Seq) -> {Props, Seq};
merge_pairs([{K, V} | Rest], Props, Seq) ->
    case Props of
        #{?KEY_ID(K) := {T, Old}}
          when ?IS_TEXT_OF(T, K), element(1, Old) =:= ?DATAPROPERTY_TAG ->
            merge_pairs(Rest,
                        Props#{?KEY_ID(K) :=
                                   {T, ?PLAIN_PROPERTY(V, element(?DATAPROPERTY_SEQ, Old))}},
                        Seq);
        #{?KEY_ID(K) := _} -> miss;
        _ ->
            merge_pairs(Rest,
                        Props#{?KEY_ID(K) => ?NAMED_ENTRY(K, ?PLAIN_PROPERTY(V, Seq))},
                        Seq + 1)
    end.

%% §14.7.5.9 key list when the whole chain is plain named data
plain_for_in_keys(St, {?HANDLE_TAG, Id}) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    for_in_chain(Cells, arc_rt_arena_ffi:get(Id, Cells), #{}, [], ?MAX_PROTO_HOPS);
plain_for_in_keys(_, _) -> miss.

for_in_chain(_, _, _, _, 0) -> miss;
for_in_chain(Cells, {?SSHAPEDOBJECT_TAG, _, Proto, _, Offs}, Seen, Acc, Fuel) ->
    Keys = [?KEY_TEXT(K) || {K, _} <- lists:keysort(2, maps:values(Offs))],
    for_in_add(Cells, Proto, Keys, [], Seen, Acc, Fuel);
for_in_chain(Cells, {?SOBJECT_TAG, Kind, Proto, Props, _, ?ELEMS_NONE, _},
             Seen, Acc, Fuel) when ?IS_PLAIN_KIND(Kind); Kind =:= ?GLOBALOBJ ->
    case for_in_named(maps:to_list(Props), [], []) of
        miss -> miss;
        {Enum, Hidden} -> for_in_add(Cells, Proto, Enum, Hidden, Seen, Acc, Fuel)
    end;
for_in_chain(_, _, _, _, _) -> miss.

for_in_add(Cells, Proto, Enum, Hidden, Seen, Acc, Fuel) ->
    Acc1 = lists:foldl(fun(K, A) ->
               case is_map_key(K, Seen) of true -> A; false -> [K | A] end
           end, Acc, Enum),
    case Proto of
        ?NONE -> {plain_keys, [arc_rt_js_string_ffi:from_text(K) || K <- lists:reverse(Acc1)]};
        {?SOME, {?HANDLE_TAG, P}} ->
            Seen1 = lists:foldl(fun(K, S) -> S#{K => []} end, Seen, Enum ++ Hidden),
            for_in_chain(Cells, arc_rt_arena_ffi:get(P, Cells), Seen1, Acc1, Fuel - 1)
    end.

%% enumerable named keys by seq plus hidden; both records share those positions
for_in_named([], Enum, Hidden) ->
    {[K || {_, K} <- lists:keysort(1, Enum)], Hidden};
for_in_named([{Slot, {K, P}} | Rest], Enum, Hidden) when Slot >= 0, Slot band 1 =:= 0 ->
    case element(?DATAPROPERTY_ENUMERABLE, P) of
        true ->
            for_in_named(Rest, [{element(?DATAPROPERTY_SEQ, P), K} | Enum], Hidden);
        false -> for_in_named(Rest, Enum, [K | Hidden])
    end;
for_in_named(_, _, _) -> miss.

%% §7.3.24 own enumerable named data pairs in order
plain_own_enum_pairs(St, {?HANDLE_TAG, Id}) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SSHAPEDOBJECT_TAG, _, _, Slots, Offs} ->
            {plain_pairs, [{?KEY_TEXT(K), ?SLOT_AT(Slots, Off)}
                           || {K, Off} <- lists:keysort(2, maps:values(Offs))]};
        {?SOBJECT_TAG, Kind, _, Props, _, ?ELEMS_NONE, _} when ?IS_PLAIN_KIND(Kind) ->
            case enumerable_named(maps:to_list(Props), []) of
                miss -> miss;
                L -> {plain_pairs, [{KB, V} || {_, KB, V} <- lists:keysort(1, L)]}
            end;
        _ -> miss
    end;
plain_own_enum_pairs(_, _) -> miss.

%% {seq, name, value} for each, when all are named data properties
enumerable_named([{_, {Name, P}} = Entry | Entries], Acc) ->
    case plain_named(Entry) of
        true when element(?DATAPROPERTY_ENUMERABLE, P) ->
            Named = {element(?DATAPROPERTY_SEQ, P), Name, element(?DATAPROPERTY_VALUE, P)},
            enumerable_named(Entries, [Named | Acc]);
        true -> enumerable_named(Entries, Acc);
        false -> miss
    end;
enumerable_named([], Acc) -> Acc;
enumerable_named(_, _) -> miss.

%% §10.1.8.1 over data props; a getter that returns this is the receiver
get_symbol_data(St, {?HANDLE_TAG, Id} = Recv, Sym) ->
    Cells = element(?AGENT_CELLS, St),
    symbol_walk(Cells, Id, Sym, Recv, ?MAX_PROTO_HOPS);
get_symbol_data(_, _, _) -> miss.

symbol_walk(_, _, _, _, 0) -> miss;
symbol_walk(Cells, Id, Sym, Recv, Fuel) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SSHAPEDOBJECT_TAG, _, Proto, _, _} -> symbol_next(Cells, Proto, Sym, Recv, Fuel);
        {?SOBJECT_TAG, Kind, Proto, _, SymProps, _, _} ->
            case is_tuple(Kind) andalso element(1, Kind) =:= ?PROXYOBJ_TAG of
                true -> miss;
                false ->
                    case lists:keyfind(Sym, 1, SymProps) of
                        {_, Prop} when element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                            element(?DATAPROPERTY_VALUE, Prop);
                        {_, {?ACCESSORPROPERTY_TAG, {?SOME, Getter}, _, _, _, _}} ->
                            getter_returns_this(Cells, Getter, Recv);
                        {_, _} -> miss;
                        false -> symbol_next(Cells, Proto, Sym, Recv, Fuel)
                    end
            end;
        _ -> miss
    end.

symbol_next(_, ?NONE, _, _, _) -> undefined;
symbol_next(Cells, {?SOME, {?HANDLE_TAG, Id}}, Sym, Recv, Fuel) ->
    symbol_walk(Cells, Id, Sym, Recv, Fuel - 1).

getter_returns_this(Cells, {?HANDLE_TAG, G}, Recv) ->
    case arc_rt_arena_ffi:get(G, Cells) of
        {?SOBJECT_TAG, {?NATIVEFN_TAG, ?TOKEN_RETURN_THIS, _, _, _}, _, _, _, _, _} -> Recv;
        _ -> miss
    end;
getter_returns_this(_, _, _) -> miss.
