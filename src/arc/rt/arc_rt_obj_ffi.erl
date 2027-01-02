%% object model kernels; exports may answer miss for the general path
-module(arc_rt_obj_ffi).
-export([index_writes_pass/1, as_dictionary/1, as_dictionary/3, set_prop_own_data/4, set_named/5,
         create_data_prop/4,
         get_named/4,
         get_named_site/4,
         instanceof_i32/3, instanceof_i32_general/3,
         get_elem/3, set_elem/4, get_elem_general/3, set_elem_general/4,
         set_elem_general_strict/4,
         array_lit/2,
         array_lit_packed/2, pair_arrays/3,
         global_peek/2, global_get/2,
         named_write_walk/5, chain_takes_named_write/4, named_plain/2, lacks/3,
         chain_takes_index_write/4, with_free_index/4, write_memo/3, index_chain_plain/3,
         known_without_index/3, remembering/2,
         shape_slots_new/0, shape_slots_from/1, shape_slots_get/2, shape_slots_set/3,
         shape_slots_append/2, held_shape/2, receiver_shape/0, locked_shape/3, unlocked_shape/1,
         shape_integrity/1, shape_step/1, without_step/1, slot_dropped/3, delete_named/3,
         shaped_own_keys/1, shaped_next/3, same_key/2, get_symbol_data/3, get_named_data/3,
         get_named/3, met_before/3, shaped_props/2, has_named/3]).

-include("arc_rt_layout.hrl").

-compile({inline, [peek_named/3, live_cell/2, general_get/3,
                   named_plain/2, birth_plain/2, store_put_seq/3, index_read/2,
                   index_write/4, elem_write/3, named_write_walk_next/5,
                   set_prop_new/6, chain_takes_named_write/4,
                   with_cells/2, with_props/2, noticed/3]}).

-define(IC_READ_WAYS, 8).

%% nested constant array literals arrive as {js_alit, Elems}
array_lit(St, Elems) ->
    {Vs, St1} = array_lit_elems(Elems, St, []),
    arc_rt_store_ffi:new_array(St1, Vs).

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
    Cells = [{?SARRAY_TAG, {Of(K), V}, Proto} || {K, V} <- Pairs],
    {handles(element(?AGENT_NEXT_ID, St), Cells), arc_rt_store_ffi:cells_new(St, Cells)}.

handles(Id, [_ | More]) -> [Id | handles(Id + 1, More)];
handles(_, []) -> [].

get_named(St, Recv, K, Site) when ?IS_HANDLE(Recv) ->
    Cells = element(?AGENT_CELLS, St),
    read_named(St, Cells, Recv, arc_rt_arena_ffi:get(Recv, Cells), K, Site);
get_named(St, Recv, K, _) -> read_prim(St, Recv, K).

get_named_site(St, Recv, K, Site) when ?IS_HANDLE(Recv) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Recv, Cells),
    case Cell of
        _ when ?IS_SHAPED(Cell) ->
            case ?STORED(?STORE_ICS, St) of
                #{Site := {?IC_READ, K, #{?SHAPE_ID(Cell) := Off}}} ->
                    {?SLOT_AT(Cell, Off), St};
                _ -> read_named(St, Cells, Recv, Cell, K, Site)
            end;
        {?SOBJECT_TAG, Kind, _, #{?KEY_ID(K) := [V | _]}, _, _} when ?IS_PLAIN_KIND(Kind) ->
            {V, St};
        {?SOBJECT_TAG, Kind, _, #{?KEY_ID(K) := {T, V, _}}, _, _}
          when ?IS_PLAIN_KIND(Kind), ?IS_TEXT_OF(T, K) ->
            {V, St};
        _ -> read_named(St, Cells, Recv, Cell, K, Site)
    end;
get_named_site(St, Recv, K, _) -> read_prim(St, Recv, K).

read_named(St, Cells, Recv, Cell, K, Site) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) ->
            {?SLOT_AT(Cell, Off), ic_fill(St, Site, ?SHAPE_ID(Cell), Off, K)};
        _ ->
            read_proto(St, Cells, ?STORED(?STORE_SHAPES, St), ?SHAPED_PROTO(Cell), Recv,
                       K)
    end;
read_named(St, Cells, Recv, Cell, K, _)
  when element(1, Cell) =:= ?SOBJECT_TAG ->
    Kind = element(?SOBJECT_KIND, Cell),
    case named_plain(Kind, K) of
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := [V | _]} -> {V, St};
                #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> {V, St};
                #{?KEY_ID(K) := _} -> get_computed(St, Recv, K);
                _ ->
                    read_proto(St, Cells, ?STORED(?STORE_SHAPES, St),
                               element(?SOBJECT_PROTO, Cell), Recv, K)
            end;
        false when element(1, Kind) =:= ?ARRAYOBJ_TAG ->
            {element(?ARRAYOBJ_LENGTH, Kind), St};
        false -> get_computed(St, Recv, K)
    end;
read_named(St, _, _, {?SARRAY_TAG, Items, _}, ?LENGTH_KEY_BY_ID, _) -> {?ITEM_COUNT(Items), St};
read_named(St, _, _, {?SARGUMENTS_TAG, Items, _, _}, ?LENGTH_KEY_BY_ID, _) ->
    {?ITEM_COUNT(Items), St};
read_named(St, Cells, Recv, {?SARRAY_TAG, _, Proto}, K, _) ->
    read_proto(St, Cells, ?STORED(?STORE_SHAPES, St), Proto, Recv, K);
read_named(St, Cells, Recv, {?SGENERATOR_TAG, Proto, _}, K, _) ->
    read_proto(St, Cells, ?STORED(?STORE_SHAPES, St), {?SOME, Proto}, Recv, K);
read_named(St, Cells, Recv, {?SPROMISE_TAG, _, Proto, _}, K, _) ->
    read_proto(St, Cells, ?STORED(?STORE_SHAPES, St), Proto, Recv, K);
read_named(St, Cells, Recv, {?STYPEDARRAY_TAG, _, _, _, _, Proto}, K, _) ->
    case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
        true -> read_proto(St, Cells, ?STORED(?STORE_SHAPES, St), {?SOME, Proto}, Recv, K);
        false -> general_get(St, Recv, K)
    end;
read_named(St, Cells, Recv, {?SBUFFER_TAG, _, Proto}, K, _) ->
    read_proto(St, Cells, ?STORED(?STORE_SHAPES, St), {?SOME, Proto}, Recv, K);
read_named(St, _, Recv, _, K, _) -> get_computed(St, Recv, K).

read_proto(St, Cells, Shapes, Proto, Recv, K) ->
    case proto_read(Cells, Shapes, Proto, K, ?MAX_PROTO_HOPS) of
        miss -> get_computed(St, Recv, K);
        V -> {V, St}
    end.

read_prim(St, S, ?LENGTH_KEY_BY_ID) when ?IS_STR(S) ->
    {arc_rt_js_string_ffi:length(S), St};
read_prim(St, S, K) when ?IS_STR(S) ->
    read_wrapper(St, ?REALM_STRING, S, K);
read_prim(St, N, K) when ?IS_NUM(N) ->
    read_wrapper(St, ?REALM_NUMBER, N, K);
read_prim(St, Recv, K) -> general_get(St, Recv, K).

read_wrapper(St, Which, Recv, K) ->
    Pair = element(Which, element(?AGENT_REALM, St)),
    read_proto(St, element(?AGENT_CELLS, St), ?STORED(?STORE_SHAPES, St),
               element(?BUILTINPAIR_AS_PROTO, Pair), Recv, K).

%% of an object that has no such value
get_computed(St, Recv, K) ->
    case arc_rt_accessors_ffi:find(St, Recv, K) of
        {accessor, {?SOME, Getter}, _} -> arc_rt_call_ic_ffi:getter(St, Getter, Recv);
        {accessor, ?NONE, _} -> {undefined, St};
        no_accessor -> general_get(St, Recv, K)
    end.

general_get(St, Recv, K) ->
    'arc@rt@obj':get_prop(St, Recv, K).

%% a property that is plain data wherever it is found, or miss
get_named_data(St, Recv, K) when ?IS_HANDLE(Recv) ->
    proto_read(element(?AGENT_CELLS, St), ?STORED(?STORE_SHAPES, St), {?SOME, Recv}, K,
               ?MAX_PROTO_HOPS).

%% §10.1.8.1 ordinary get while every hop is plain data
proto_read(_, _, ?NONE, _, _) -> undefined;
proto_read(_, _, _, _, 0) -> miss;
proto_read(Cells, Shapes, {?SOME, Id}, K, Fuel) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Cell, Off);
                _ -> proto_read(Cells, Shapes, ?SHAPED_PROTO(Cell), K, Fuel - 1)
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), K) of
                false -> miss;
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?KEY_ID(K) := [V | _]} -> V;
                        #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> V;
                        #{?KEY_ID(K) := _} -> miss;
                        _ ->
                            proto_read(Cells, Shapes,
                                       element(?SOBJECT_PROTO, Cell), K,
                                       Fuel - 1)
                    end
            end;
        {?SARRAY_TAG, _, Proto} when ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
            proto_read(Cells, Shapes, Proto, K, Fuel - 1);
        _ -> miss
    end;
proto_read(_, _, _, _, _) -> miss.

named_plain(Kind, K) -> ?NAMED_KEY_IS_PLAIN(Kind, K).

%% whether a cell, or what a prototype names, is known to have no K, its own or from
%% further up. None of the program's code runs for that
lacks(Cells, Of, K) -> lacks(Cells, Of, K, ?MAX_PROTO_HOPS).

lacks(_, ?NONE, _, _) -> true;
lacks(Cells, {?SOME, Id}, K, Fuel) when Fuel > 0 ->
    lacks(Cells, arc_rt_arena_ffi:get(Id, Cells), K, Fuel - 1);
lacks(Cells, Cell, K, Fuel) when ?IS_SHAPED(Cell) ->
    (not is_map_key(?KEY_ID(K), ?OFFSETS(Cell)))
        andalso lacks(Cells, ?SHAPED_PROTO(Cell), K, Fuel);
lacks(Cells, {?SOBJECT_TAG, Kind, Proto, Props, _, _}, K, Fuel) ->
    (not is_map_key(?KEY_ID(K), Props)) andalso named_plain(Kind, K)
        andalso lacks(Cells, Proto, K, Fuel);
lacks(Cells, {?SARRAY_TAG, _, Proto}, K, Fuel) -> lacks(Cells, Proto, K, Fuel);
lacks(_, _, _, _) -> false.
%% a name or a symbol of Id, as plain data or the length of an array, or miss
get_named(St, Id, K) ->
    Cells = element(?AGENT_CELLS, St),
    named_read(Cells, ?STORED(?STORE_SHAPES, St), arc_rt_arena_ffi:get(Id, Cells), K).

%% §7.3.11 over a plain chain, miss when anything exotic is on it
has_named(St, Id, K) ->
    Cells = element(?AGENT_CELLS, St),
    has_walk(Cells, arc_rt_arena_ffi:get(Id, Cells), K, ?MAX_PROTO_HOPS).

has_walk(_, _, _, 0) -> miss;
has_walk(Cells, Cell, K, Fuel) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) -> true;
        _ -> has_next(Cells, ?SHAPED_PROTO(Cell), K, Fuel)
    end;
has_walk(_, {?SARRAY_TAG, _, _}, ?LENGTH_KEY_BY_ID, _) -> true;
has_walk(Cells, {?SARRAY_TAG, _, Proto}, K, Fuel) -> has_next(Cells, Proto, K, Fuel);
has_walk(Cells, {?SPROMISE_TAG, _, Proto, _}, K, Fuel) -> has_next(Cells, Proto, K, Fuel);
has_walk(Cells, {?SBUFFER_TAG, _, Proto}, K, Fuel) ->
    has_next(Cells, {?SOME, Proto}, K, Fuel);
has_walk(Cells, {?STYPEDARRAY_TAG, _, _, _, _, Proto}, K, Fuel) ->
    case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
        true -> has_next(Cells, {?SOME, Proto}, K, Fuel);
        false -> miss
    end;
has_walk(Cells, Cell, K, Fuel) when element(1, Cell) =:= ?SOBJECT_TAG ->
    case named_plain(element(?SOBJECT_KIND, Cell), K) of
        false -> miss;
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := [_ | _]} -> true;
                #{?KEY_ID(K) := E} when ?IS_TEXT_OF(element(1, E), K) -> true;
                #{?KEY_ID(K) := _} -> miss;
                _ -> has_next(Cells, element(?SOBJECT_PROTO, Cell), K, Fuel)
            end
    end;
has_walk(_, _, _, _) -> miss.

has_next(_, ?NONE, _, _) -> false;
has_next(Cells, {?SOME, P}, K, Fuel) ->
    has_walk(Cells, arc_rt_arena_ffi:get(P, Cells), K, Fuel - 1).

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
    GId = element(?REALM_GLOBAL_OBJECT, element(?AGENT_REALM, St)),
    peek_named(St, arc_rt_arena_ffi:get(GId, element(?AGENT_CELLS, St)), K).

global_get(St, K) ->
    case global_peek(St, K) of
        miss -> 'arc@rt@lang':global_get(St, ?KEY_TEXT(K));
        V -> {V, St}
    end.

peek_named(_, Cell, K) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Cell, Off);
        _ -> miss
    end;
peek_named(_, Cell, K) when element(1, Cell) =:= ?SOBJECT_TAG ->
    case named_plain(element(?SOBJECT_KIND, Cell), K) of
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := [V | _]} -> V;
                #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> V;
                _ -> miss
            end;
        false -> miss
    end;
peek_named(_, _, _) -> miss.

%% §10.1.9.1 ordinary set when it lands as plain data
set_prop_own_data(St, Id, K, V) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        Shaped when ?IS_SHAPED(Shaped) ->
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
                        #{?KEY_ID(K) := [_ | Meta]} when ?IS_WRITABLE(Meta) ->
                            put_entry(St, Cells, Id, Cell, Props, K, [V | Meta]);
                        #{?KEY_ID(K) := {T, _, Meta}}
                          when ?IS_TEXT_OF(T, K), ?IS_WRITABLE(Meta) ->
                            put_entry(St, Cells, Id, Cell, Props, K, {T, V, Meta});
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

put_entry(St, Cells, Id, Cell, Props, K, Entry) ->
    NewCell = with_props(Cell, Props#{?KEY_ID(K) := Entry}),
    noticed(with_cells(St, arc_rt_arena_ffi:set(Id, NewCell, Cells)), Id, Cell).

set_prop_new(St, Cells, Id, Cell, K, V)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Seq = element(?AGENT_PROP_SEQ, St),
    Props = element(?SOBJECT_PROPS, Cell),
    NewCell = with_props(Cell, Props#{?KEY_ID(K) => ?NAMED_ENTRY(K, V, Seq)}),
    St1 = store_put_seq(St, arc_rt_arena_ffi:set(Id, NewCell, Cells), Seq + 1),
    noticed(?DICTIONARY_GROWN(St1, map_size(Props)), Id, Cell).

%% true when no proto can intercept a plain write at k, memo in plain_write_protos
chain_takes_named_write(_, _, ?NONE, _) -> true;
chain_takes_named_write(St, Cells, {?SOME, PId} = Proto, K) ->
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
%% index, memo in plain_index_protos; writable data on a proto intercepts nothing.
%% The memo has the properties of those that have none with an index
index_chain_plain(_, _, ?NONE) -> true;
index_chain_plain(St, Cells, {?SOME, PId} = Proto) ->
    Meta = ?STORED(?STORE_META, St),
    Memo = element(?STOREMETA_PLAIN_INDEX_PROTOS, Meta),
    case is_map_key(PId, Memo) of
        true -> true;
        false ->
            case index_chain_ids(Cells, Proto, ?MAX_PROTO_HOPS, []) of
                false -> false;
                Ids ->
                    Memo1 = maps:merge(Memo, maps:from_list(Ids)),
                    {true,
                     ?SET_STORED(?STORE_META, St,
                                setelement(?STOREMETA_PLAIN_INDEX_PROTOS, Meta,
                                           Memo1))}
            end
    end.

known_without_index(Memo, Id, Props) ->
    case Memo of
        #{Id := Props} -> true;
        _ -> false
    end.

index_chain_ids(_, ?NONE, _, Ids) -> Ids;
index_chain_ids(Cells, {?SOME, PId}, Fuel, Ids) when Fuel > 0 ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            index_chain_ids(Cells, ?SHAPED_PROTO(Cell), Fuel - 1, [{PId, nil} | Ids]);
        {?SARRAY_TAG, _, P2} -> index_chain_ids(Cells, P2, Fuel - 1, [{PId, nil} | Ids]);
        {?SPROMISE_TAG, _, P2, _} ->
            index_chain_ids(Cells, P2, Fuel - 1, [{PId, nil} | Ids]);
        {?SOBJECT_TAG, _, _, _, Els, ?FROZEN} when Els =/= ?ELEMS_NONE -> false;
        {?SOBJECT_TAG, Kind, P2, Props, Els, _} ->
            case index_writes_pass(Kind)
                 andalso index_props(maps:next(maps:iterator(Props)), none) of
                false -> false;
                none when Els =:= ?ELEMS_NONE ->
                    index_chain_ids(Cells, P2, Fuel - 1, [{PId, Props} | Ids]);
                _ -> index_chain_ids(Cells, P2, Fuel - 1, [{PId, nil} | Ids])
            end;
        _ -> false
    end;
index_chain_ids(_, _, _, _) -> false.

index_props(none, Found) -> Found;
index_props({Slot, Entry, I}, _) when ?IS_INDEX_SLOT(Slot) ->
    case Entry of
        {_, _, Meta} when ?IS_WRITABLE(Meta) -> index_props(?NEXT_ENTRY(I), writable);
        _ -> false
    end;
index_props({_, _, I}, Found) -> index_props(?NEXT_ENTRY(I), Found).

%% the store a true | {true, St1} answer leaves
store_put_seq(St, Cells, Seq) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_PROP_SEQ, ?SET_AGENT(?AGENT_CELLS, St, Cells), Seq).

%% size guards make these record updates instead of bif calls
with_cells(St, Cells) when tuple_size(St) =:= ?AGENT_SIZE ->
    ?SET_AGENT(?AGENT_CELLS, St, Cells).

%% after a write to the object Id, for those who read past it
noticed(St, Id, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    case element(?SOBJECT_KIND, Cell) of
        ?GLOBALOBJ -> ?GLOBAL_WRITTEN(St);
        ?WATCHEDOBJ -> ?WATCHED_WRITTEN(St, Id);
        Kind when ?IS_LISTED_KIND(Kind) -> ?LISTED_WRITTEN(St, Id);
        _ -> St
    end.

with_props(Cell, Props) when tuple_size(Cell) =:= ?SOBJECT_SIZE ->
    setelement(?SOBJECT_PROPS, Cell, Props).

set_named(St, Obj, K, V, Strict) ->
    case set_prop_own_data(St, Obj, K, V) of
        miss ->
            {_, St1} = case arc_rt_accessors_ffi:find(St, Obj, K) of
                {accessor, _, {?SOME, Setter}} ->
                    arc_rt_call_ic_ffi:setter(St, Setter, Obj, V);
                _ when Strict -> 'arc@rt@obj':set_prop_strict(St, Obj, K, V);
                _ -> 'arc@rt@obj':set_prop(St, Obj, K, V)
            end,
            St1;
        St1 -> St1
    end.

%% §7.3.5 create data property, new plain key only
create_data_prop(St, Recv, K, V) when ?IS_HANDLE(Recv) ->
    Cells = element(?AGENT_CELLS, St),
    Cell = arc_rt_arena_ffi:get(Recv, Cells),
    R = case K of
        {_, _, _} when ?IS_SHAPED(Cell) ->
            shaped_define(?STORED(?STORE_SHAPES, St), Cell, K, V);
        {_, _, _} when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), K) of
                true -> plain_define(Cell, ?KEY_ID(K), ?KEY_TEXT(K), V, St);
                false -> miss
            end;
        {?KEY_INDEX, Idx} when element(1, Cell) =:= ?SOBJECT_TAG ->
            case index_keys(element(?SOBJECT_KIND, Cell)) of
                in_elements -> element_define(Cell, Idx, V);
                in_props -> plain_define(Cell, ?INDEX_SLOT(Idx), <<>>, V, St);
                elsewhere -> miss
            end;
        _ -> miss
    end,
    case R of
        miss -> 'arc@rt@obj':create_data_prop_general(St, Recv, K, V);
        {seq, NewCell, Seq} ->
            St1 = store_put_seq(St, arc_rt_arena_ffi:set(Recv, NewCell, Cells), Seq),
            Size = map_size(element(?SOBJECT_PROPS, NewCell)) - 1,
            {true, noticed(?DICTIONARY_GROWN(St1, Size), Recv, NewCell)};
        NewCell ->
            St1 = with_cells(St, arc_rt_arena_ffi:set(Recv, NewCell, Cells)),
            {true, noticed(St1, Recv, NewCell)}
    end;
create_data_prop(St, Recv, K, V) ->
    'arc@rt@obj':create_data_prop_general(St, Recv, K, V).

plain_define(Cell, Slot, Text, V, St) ->
    Seq = element(?AGENT_PROP_SEQ, St),
    Props = element(?SOBJECT_PROPS, Cell),
    case is_map_key(Slot, Props) orelse
         element(?SOBJECT_EXTENSIBLE, Cell) =/= true of
        true -> miss;
        false ->
            {seq, with_props(Cell, Props#{Slot => ?PLAIN_ENTRY(Slot, Text, V, Seq)}), Seq + 1}
    end.

element_define(Cell, Idx, V)
  when tuple_size(Cell) =:= ?SOBJECT_SIZE, element(?SOBJECT_EXTENSIBLE, Cell) =:= true,
       not is_map_key(?INDEX_SLOT(Idx), element(?SOBJECT_PROPS, Cell)) ->
    setelement(?SOBJECT_ELEMENTS, Cell,
               arc_rt_elements_ffi:set_numbered(element(?SOBJECT_ELEMENTS, Cell), Idx, V));
element_define(_, _, _) -> miss.

shaped_define(Shapes, Cell, K, V) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) -> ?SLOT_SET(Cell, Off, V);
        {Sid, _} ->
            case shaped_next(Shapes, Sid, K) of
                miss -> miss;
                To -> ?SLOT_ADDED(Cell, To, V)
            end;
        _ -> miss
    end.

%% a shaped object that leaves its shape
as_dictionary(Cell) -> as_dictionary(?HELD_SHAPE(Cell), ?SHAPED_PROTO(Cell), Cell).

as_dictionary(Shape, Proto, Cell) ->
    Props = maps:map(fun(Slot, {K, Off}) -> held_entry(K, Slot, ?SLOT_AT(Cell, Off), Off) end,
                     element(2, Shape)),
    {?SOBJECT_TAG, ?ORDINARY, Proto, Props, ?ELEMS_NONE, true}.

held_entry({?KEY_INDEX, _}, Slot, V, Seq) -> ?PLAIN_ENTRY(Slot, <<>>, V, Seq);
held_entry({?KEY_PRIVATE, _, Text}, _, V, Seq) ->
    {Text, V, ?META(Seq, ?WRITABLE bor ?CONFIGURABLE)};
held_entry({?KEY_PRIVATE_METHOD, _, Text}, _, V, Seq) -> {Text, V, ?META(Seq, ?CONFIGURABLE)};
held_entry({_, _, Text}, Slot, V, Seq) -> ?PLAIN_ENTRY(Slot, Text, V, Seq).

%% in the order they were added, symbols last
shaped_own_keys(Offs) ->
    Keys = [K || {K, _} <- lists:keysort(2, maps:values(Offs)),
                 element(1, K) =/= ?KEY_PRIVATE, element(1, K) =/= ?KEY_PRIVATE_METHOD],
    case [K || {?KEY_SYMBOL, _, _} = K <- Keys] of
        [] -> Keys;
        Symbols -> [K || K <- Keys, element(1, K) =/= ?KEY_SYMBOL] ++ Symbols
    end.

shaped_next(Shapes, Sid, K) ->
    Step = ?SHAPE_STEP(K),
    ?SHAPED_NEXT(Shapes, Sid, Step).

shape_step(K) -> ?SHAPE_STEP(K).

met_before(St, Sid, K) ->
    Store = element(?AGENT_STORE, St),
    Step = ?SHAPE_STEP(K),
    #{Sid := Shape} = element(?STORE_SHAPES, Store),
    case element(?SHAPE_TRANSITIONS, Shape) of
        #{Step := _} -> {true, St};
        Transitions ->
            Meta = element(?STORE_META, Store),
            Met = element(?STOREMETA_NAMES_MET, Meta),
            Name = {Sid, Step},
            if
                is_map_key(Name, Met) ->
                    {element(?STORE_NEXT_SHAPE, Store) < ?SHAPES_TO_SPARE
                     andalso map_size(Transitions) < ?MAX_NAMES_MET, St};
                map_size(Met) >= ?MAX_NAMES_MET -> {false, St};
                true ->
                    Own = {Sid, shape_step(arc_bytecode_key_ffi:detached(K))},
                    Meta1 = setelement(?STOREMETA_NAMES_MET, Meta, Met#{Own => nil}),
                    {false, ?SET_STORED(?STORE_META, St, Meta1)}
            end
    end.

%% a shape has no two names with one id, so each has its first place
shaped_props(Shape, Slots) ->
    Plain = case shape_integrity(Shape) of
        ?FROZEN -> ?ENUMERABLE;
        ?SEALED -> ?ENUMERABLE bor ?WRITABLE;
        _ -> ?PLAIN_FLAGS
    end,
    maps:map(
        fun(Id, {K, Off}) ->
            ?DATA_ENTRY(Id, ?KEY_TEXT(K), ?SLOT_AT(Slots, Off), ?META(Off, held_flags(K, Plain)))
        end, element(2, Shape)).

held_flags(K, _) when element(1, K) =:= ?KEY_PRIVATE -> ?WRITABLE bor ?CONFIGURABLE;
held_flags(K, _) when element(1, K) =:= ?KEY_PRIVATE_METHOD -> ?CONFIGURABLE;
held_flags(_, Plain) -> Plain.

%% what a shape files the one without K under. A shape has one key with an id, so
%% that will do, turned into a number that is no key's own step
without_step(K) -> ?WITHOUT_STEP(K).

%% delete of a name
delete_named(St, V, K) when not ?IS_HANDLE(V) ->
    {Id, St1} = 'arc@rt@val':to_object(St, V),
    'arc@rt@obj':delete_prop(St1, Id, K);
delete_named(St, Id, K) when element(1, K) =/= ?KEY_INDEX ->
    case live_cell(St, Id) of
        Cell when ?IS_SHAPED(Cell), ?CAN_GROW(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) ->
                    case slot_dropped(St, Id, K) of
                        ?NONE -> 'arc@rt@obj':delete_prop(St, Id, K);
                        {?SOME, St1} -> {true, St1}
                    end;
                _ -> {true, St}
            end;
        _ -> 'arc@rt@obj':delete_prop(St, Id, K)
    end;
delete_named(St, Id, K) -> 'arc@rt@obj':delete_prop(St, Id, K).

slot_dropped(St, Id, K) ->
    Cell = live_cell(St, Id),
    {Sid, #{?KEY_ID(K) := {_, Off}}} = ?HELD_SHAPE(Cell),
    Step = ?WITHOUT_STEP(K),
    case ?SHAPED_NEXT(?STORED(?STORE_SHAPES, St), Sid, Step) of
        miss -> ?NONE;
        To -> {?SOME, arc_rt_store_ffi:kept_set(St, Id, ?SLOT_DROPPED(Cell, To, Off))}
    end.

%% for two keys with the same id
same_key(A, B) -> ?SAME_TEXT(A, B).

%% §7.3.22 ordinary has instance
instanceof_i32(St, V, CId) when ?IS_HANDLE(CId) ->
    case live_cell(St, CId) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG,
                  not is_map_key(?KEY_ID(?SYMBOL_HAS_INSTANCE), element(?SOBJECT_PROPS, Cell)) ->
            case element(?SOBJECT_KIND, Cell) of
                Kind when element(1, Kind) =:= ?COMPILEDFN_TAG ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?KEY_ID(?PROTOTYPE_KEY) := [PId | _]} when ?IS_HANDLE(PId) ->
                            proto_has(St, V, PId, ?MAX_PROTO_HOPS);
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
proto_has(St, VId, PId, Fuel) when ?IS_HANDLE(VId), Fuel > 0 ->
    case live_cell(St, VId) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG,
                  element(1, element(?SOBJECT_KIND, Cell)) =:= ?PROXYOBJ_TAG ->
            miss;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG;
                  ?IS_SHAPED(Cell);
                  element(1, Cell) =:= ?SARRAY_TAG;
                  element(1, Cell) =:= ?SCLOSURE_TAG;
                  element(1, Cell) =:= ?SARGUMENTS_TAG;
                  element(1, Cell) =:= ?SGENERATOR_TAG;
                  element(1, Cell) =:= ?SPROMISE_TAG;
                  element(1, Cell) =:= ?STYPEDARRAY_TAG;
                  element(1, Cell) =:= ?SBUFFER_TAG ->
            case ?PROTO_OF(Cell) of
                ?NONE -> 0;
                {?SOME, PId} -> 1;
                {?SOME, Next} ->
                    proto_has(St, Next, PId, Fuel - 1);
                _ -> miss
            end;
        _ -> miss
    end;
proto_has(_, Obj, _, _) when ?IS_HANDLE(Obj) -> miss;
proto_has(_, _, _, _) -> 0.

get_elem(St, Id, Idx)
  when ?IS_HANDLE(Id), is_integer(Idx), Idx >= 0, Idx =< ?MAX_ARRAY_INDEX ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?STYPEDARRAY_TAG, _, _, _, _, _} = Array ->
            arc_rt_buffer_ffi:number_at(Cells, Array, Idx);
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, _, _, _} = Array, _, _, _, _} ->
            arc_rt_buffer_ffi:number_at(Cells, Array, Idx);
        Cell -> index_read(Cell, Idx)
    end;
get_elem(_, S, Idx) when is_binary(S), is_integer(Idx), Idx >= 0, Idx < byte_size(S) ->
    <<_:Idx/binary, Code, _/binary>> = S,
    <<Code>>;
get_elem(_, S, Idx) when ?IS_INT(Idx), Idx >= 0, ?IS_STR(S) ->
    case arc_rt_js_string_ffi:char_at(S, Idx) of
        {?SOME, Ch} -> Ch;
        ?NONE -> miss
    end;
get_elem(St, Recv, Idx)
  when is_float(Idx), Idx >= 0.0, Idx == trunc(Idx) ->
    get_elem(St, Recv, trunc(Idx));
get_elem(St, Id, Key) when ?IS_HANDLE(Id) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {_, _, _} = K ->
            Cells = element(?AGENT_CELLS, St),
            case named_read(Cells, ?STORED(?STORE_SHAPES, St),
                            arc_rt_arena_ffi:get(Id, Cells), K) of
                undefined -> miss;
                V -> V
            end;
        {?KEY_INDEX, Idx} ->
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
            'arc@rt@obj':get_prop(St1, Obj, Key);
        Key ->
            'arc@rt@obj':get_prop(St, Obj, Key)
    end.

%% the general half of obj[idx] = v, called when set_elem answers miss
set_elem_general(St, Obj, Idx, V) ->
    case put_index(St, Obj, Idx, V) of
        miss -> set_any(St, Obj, Idx, V);
        St1 -> {true, St1}
    end.

set_any(St, Obj, Idx, V) ->
    case arc_rt_val_ffi:property_key_of(Idx) of
        Miss when is_atom(Miss) ->
            {Key, St1} = 'arc@rt@val':to_property_key_of(St, Obj, Idx),
            'arc@rt@obj':set_prop(St1, Obj, Key, V);
        Key ->
            'arc@rt@obj':set_prop(St, Obj, Key, V)
    end.

%% the same in strict code, where a failed set throws
set_elem_general_strict(St, Obj, Idx, V) ->
    case put_index(St, Obj, Idx, V) of
        miss -> set_any_strict(St, Obj, Idx, V);
        St1 -> {true, St1}
    end.

%% as the interpreter does, which fills holes too
put_index(St, Obj, Idx, V) when ?IS_HANDLE(Obj), ?IS_INT(Idx), Idx >= 0 ->
    arc_interp_prop_ffi:put_elem(St, Obj, Idx, V);
put_index(_, _, _, _) -> miss.

set_any_strict(St, Obj, Idx, V) ->
    case arc_rt_val_ffi:property_key_of(Idx) of
        Miss when is_atom(Miss) ->
            {Key, St1} = 'arc@rt@val':to_property_key_of(St, Obj, Idx),
            'arc@rt@obj':set_prop_strict(St1, Obj, Key, V);
        Key ->
            'arc@rt@obj':set_prop_strict(St, Obj, Key, V)
    end.

index_read({?SARRAY_TAG, Items, _}, Idx) ->
    case arc_tree_array_ffi:get_or_hole(Idx, Items) of
        ?ELEMS_HOLE -> miss;
        V -> V
    end;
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
            Where = index_keys(Kind),
            case element(?SOBJECT_PROPS, Cell) of
                _ when Where =:= elsewhere -> miss;
                #{?INDEX_SLOT(Idx) := {_, V, _}} -> V;
                #{?INDEX_SLOT(Idx) := _} -> miss;
                _ when Where =:= in_props -> miss;
                _ ->
                    case ?ELEM_AT(element(?SOBJECT_ELEMENTS, Cell), Idx) of
                        ?ELEMS_HOLE -> miss;
                        V -> V
                    end
            end
    end;
index_read(_, _) -> miss.

named_read(Cells, Shapes, Cell, K) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Cell, Off);
        _ -> proto_read(Cells, Shapes, ?SHAPED_PROTO(Cell), K, ?MAX_PROTO_HOPS)
    end;
named_read(Cells, Shapes, Cell, K) when element(1, Cell) =:= ?SOBJECT_TAG ->
    Kind = element(?SOBJECT_KIND, Cell),
    case named_plain(Kind, K) of
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := [V | _]} -> V;
                #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> V;
                #{?KEY_ID(K) := _} -> miss;
                _ ->
                    proto_read(Cells, Shapes, element(?SOBJECT_PROTO, Cell),
                               K, ?MAX_PROTO_HOPS)
            end;
        false when element(1, Kind) =:= ?ARRAYOBJ_TAG ->
            element(?ARRAYOBJ_LENGTH, Kind);
        false -> miss
    end;
named_read(_, _, {?SARRAY_TAG, Items, _}, ?LENGTH_KEY_BY_ID) -> ?ITEM_COUNT(Items);
named_read(_, _, {?SARGUMENTS_TAG, Items, _, _}, ?LENGTH_KEY_BY_ID) -> ?ITEM_COUNT(Items);
named_read(Cells, Shapes, {?SARRAY_TAG, _, Proto}, K) ->
    proto_read(Cells, Shapes, Proto, K, ?MAX_PROTO_HOPS);
named_read(Cells, Shapes, {?SGENERATOR_TAG, Proto, _}, K) ->
    proto_read(Cells, Shapes, {?SOME, Proto}, K, ?MAX_PROTO_HOPS);
named_read(Cells, Shapes, {?SPROMISE_TAG, _, Proto, _}, K) ->
    proto_read(Cells, Shapes, Proto, K, ?MAX_PROTO_HOPS);
named_read(Cells, Shapes, {?STYPEDARRAY_TAG, _, _, _, _, Proto}, K) ->
    case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
        true -> proto_read(Cells, Shapes, {?SOME, Proto}, K, ?MAX_PROTO_HOPS);
        false -> miss
    end;
named_read(Cells, Shapes, {?SBUFFER_TAG, _, Proto}, K) ->
    proto_read(Cells, Shapes, {?SOME, Proto}, K, ?MAX_PROTO_HOPS);
named_read(_, _, _, _) -> miss.

%% where a kind has its properties with a number for a name. Those of a plain object are
%% in its elements while they are as an assignment makes them
index_keys(Kind) when ?IS_PLAIN_KIND(Kind) -> in_elements;
index_keys(Kind) when is_atom(Kind) -> in_props;
index_keys(Kind) ->
    case element(1, Kind) of
        ?ARRAYOBJ_TAG -> elsewhere;
        ?ARGUMENTSOBJ_TAG -> elsewhere;
        ?STRINGOBJ_TAG -> elsewhere;
        ?TYPEDARRAYOBJ_TAG -> elsewhere;
        ?PROXYOBJ_TAG -> elsewhere;
        ?MODULENS_TAG -> elsewhere;
        _ -> in_props
    end.

set_elem(St, Id, Idx, V)
  when ?IS_HANDLE(Id), is_integer(Idx), Idx >= 0, Idx =< ?MAX_ARRAY_INDEX ->
    index_write(St, Id, Idx, V);
set_elem(St, Recv, Idx, V)
  when is_float(Idx), Idx >= 0.0, Idx == trunc(Idx) ->
    set_elem(St, Recv, trunc(Idx), V);
set_elem(St, Recv, Key, V) when ?IS_HANDLE(Recv) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {_, _, _} = K ->
            set_prop_own_data(St, Recv, K, V);
        {?KEY_INDEX, Idx} -> index_write(St, Recv, Idx, V);
        _ -> miss
    end;
set_elem(_, _, _, _) -> miss.

index_write(St, Id, Idx, V) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SARRAY_TAG, Items, Proto} ->
            case ?ITEM_COUNT(Items) of
                Length when Idx < Length ->
                    case arc_tree_array_ffi:overwrite(Idx, V, Items) of
                        hole -> miss;
                        Items1 ->
                            with_cells(St, arc_rt_arena_ffi:set(
                                             Id, {?SARRAY_TAG, Items1, Proto}, Cells))
                    end;
                Idx -> item_append(St, Cells, Id, Items, Proto, Idx, V);
                _ -> miss
            end;
        {?STYPEDARRAY_TAG, Buf, Kind, Offset, Length, _} ->
            typed_write(St, Cells, Buf, Kind, Offset, Length, Idx, V);
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Length}}, _, _, _, _} ->
            typed_write(St, Cells, Buf, Kind, Offset, Length, Idx, V);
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
                    case index_keys(Kind) of
                        in_elements -> index_element_write(St, Cells, Id, Cell, Idx, V);
                        in_props -> index_prop_write(St, Cells, Id, Cell, Idx, V);
                        elsewhere -> miss
                    end
            end;
        %% a shape has no place for an index
        Cell when ?IS_SHAPED(Cell) ->
            case 'arc@rt@obj':as_sobject(arc_rt_store_ffi:opened(Cell)) of
                Opened when element(?SOBJECT_EXTENSIBLE, Opened) =:= true ->
                    index_element_write(St, Cells, Id, Opened, Idx, V);
                _ -> miss
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?INDEX_SLOT(Idx) := _} ->
                    case index_keys(element(?SOBJECT_KIND, Cell)) of
                        elsewhere -> miss;
                        _ -> index_prop_write(St, Cells, Id, Cell, Idx, V)
                    end;
                _ -> miss
            end;
        _ -> miss
    end.

%% §10.4.2.1 for the index that is the length of a plain array
item_append(St, Cells, Id, Items, Proto, Idx, V) when Idx =< ?MAX_DENSE_INDEX ->
    case ?WITH_FREE_INDEX(St, Cells, Proto, Idx) of
        miss -> miss;
        St1 ->
            Cell = {?SARRAY_TAG, arc_tree_array_ffi:set(Idx, V, Items), Proto},
            ?GROWN(with_cells(St1, arc_rt_arena_ffi:set(Id, Cell, Cells)), Idx, Idx + 1)
    end;
item_append(_, _, _, _, _, _, _) -> miss.

%% true when no own property is in the way and length may grow
may_append(Props, Idx) ->
    (not is_map_key(?INDEX_SLOT(Idx), Props))
        andalso length_writable(Props).

length_writable(#{?KEY_ID(?LENGTH_KEY) := [_ | Meta]}) -> ?IS_WRITABLE(Meta);
length_writable(_) -> true.

typed_write(St, Cells, Buf, Kind, Offset, Length, Idx, V) ->
    Held = arc_rt_arena_ffi:get(Buf, Cells),
    case arc_rt_buffer_ffi:with_element(?STORAGE_IN(Held), Kind, Offset, Length, Idx, V) of
        miss -> miss;
        Bytes when is_binary(Bytes) ->
            {?SBUFFER_TAG, _, Proto} = Held,
            with_cells(St, arc_rt_arena_ffi:set(Buf, {?SBUFFER_TAG, Bytes, Proto}, Cells));
        Storage ->
            Kept = setelement(?SOBJECT_KIND, Held, {?ARRAYBUFFEROBJ_TAG, Storage}),
            with_cells(St, arc_rt_arena_ffi:set(Buf, Kept, Cells))
    end.

%% the object is extensible
index_element_write(St, Cells, Id, Cell, Idx, V) ->
    Elems = element(?SOBJECT_ELEMENTS, Cell),
    case element(?SOBJECT_PROPS, Cell) of
        #{?INDEX_SLOT(Idx) := _} -> index_prop_write(St, Cells, Id, Cell, Idx, V);
        _ ->
            Writing = case ?ELEM_AT(Elems, Idx) of
                ?ELEMS_HOLE -> ?WITH_FREE_INDEX(St, Cells, element(?SOBJECT_PROTO, Cell), Idx);
                _ -> St
            end,
            case Writing of
                miss -> miss;
                _ ->
                    Elems1 = arc_rt_elements_ffi:set_numbered(Elems, Idx, V),
                    NewCell = setelement(?SOBJECT_ELEMENTS, Cell, Elems1),
                    St1 = with_cells(Writing, arc_rt_arena_ffi:set(Id, NewCell, Cells)),
                    noticed(?NUMBERS_GROWN(St1, Elems, Elems1), Id, Cell)
            end
    end.

index_prop_write(St, Cells, Id, Cell, Idx, V) ->
    Props = element(?SOBJECT_PROPS, Cell),
    Slot = ?INDEX_SLOT(Idx),
    case Props of
        #{Slot := {Text, _, Meta}} when ?IS_WRITABLE(Meta) ->
            NewCell = with_props(Cell, Props#{Slot := {Text, V, Meta}}),
            St1 = with_cells(St, arc_rt_arena_ffi:set(Id, NewCell, Cells)),
            noticed(St1, Id, Cell);
        #{Slot := _} -> miss;
        _ when element(?SOBJECT_EXTENSIBLE, Cell) =:= true ->
            case chain_takes_index_write(St, Cells,
                                         element(?SOBJECT_PROTO, Cell), Idx) of
                false -> miss;
                Free ->
                    Seq = element(?AGENT_PROP_SEQ, St),
                    NewCell = with_props(Cell, Props#{Slot => ?PLAIN_ENTRY(Slot, <<>>, V, Seq)}),
                    St1 = store_put_seq(remembering(Free, St),
                                           arc_rt_arena_ffi:set(Id, NewCell, Cells),
                                           Seq + 1),
                    noticed(St1, Id, Cell)
            end;
        _ -> miss
    end.

%% uncached walk behind chain_takes_index_write
index_write_walk(_, ?NONE, _, _) -> true;
index_write_walk(_, _, _, 0) -> false;
index_write_walk(Cells, {?SOME, PId}, Idx, Fuel) ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            index_write_walk(Cells, ?SHAPED_PROTO(Cell), Idx, Fuel - 1);
        {?SARRAY_TAG, _, P2} -> index_write_walk(Cells, P2, Idx, Fuel - 1);
        {?SPROMISE_TAG, _, P2, _} -> index_write_walk(Cells, P2, Idx, Fuel - 1);
        {?SBUFFER_TAG, _, P2} -> index_write_walk(Cells, {?SOME, P2}, Idx, Fuel - 1);
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case index_writes_pass(element(?SOBJECT_KIND, Cell)) of
                false -> false;
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?INDEX_SLOT(Idx) := {_, _, Meta}} -> ?IS_WRITABLE(Meta);
                        #{?INDEX_SLOT(Idx) := _} -> false;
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
    index_keys(Kind) =/= elsewhere orelse element(1, Kind) =:= ?ARRAYOBJ_TAG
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

with_free_index(St, Cells, Proto, Idx) ->
    case chain_takes_index_write(St, Cells, Proto, Idx) of
        false -> miss;
        Free -> remembering(Free, St)
    end.

elem_append({?ELEMS_DENSE, A}, Idx, V) ->
    {?ELEMS_DENSE, arc_tree_array_ffi:set(Idx, V, A)};
elem_append({?ELEMS_SPARSE, _} = Els, Idx, V) -> arc_rt_elements_ffi:set(Els, Idx, V);
elem_append({?ELEMS_SHIFTED, Off, A}, Idx, V) ->
    {?ELEMS_SHIFTED, Off, arc_tree_array_ffi:set(Off + Idx, V, A)};
elem_append(_, _, _) -> miss.

shape_slots_get(Slots, Off) -> ?SLOT_AT(Slots, Off).

%% the heap gives it the shape and the prototype that it gets
shape_slots_new() -> {{}, {}}.

shape_slots_from(Values) -> list_to_tuple([{}, {} | Values]).

shape_slots_set(Slots, Off, V) -> ?SLOT_SET(Slots, Off, V).

shape_slots_append(Slots, V) -> erlang:append_element(Slots, V).

held_shape(Id, Offsets) -> {Id, Offsets}.

receiver_shape() -> ?RECEIVER_HELD.

locked_shape(Id, {_, Offsets} = Before, Integrity) -> {Id, Offsets, Integrity, Before}.

unlocked_shape({_, _, _, Before}) -> Before;
unlocked_shape(Shape) -> Shape.

shape_integrity({_, _, Integrity, _}) -> Integrity;
shape_integrity(_) -> true.

shaped_write(Cells, Shapes, Cell, K, V) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) -> ?SLOT_SET(Cell, Off, V);
        {Sid, _} ->
            case shaped_next(Shapes, Sid, K) of
                miss -> miss;
                To ->
                    case named_write_walk(Cells, Shapes, ?SHAPED_PROTO(Cell), K,
                                          ?MAX_PROTO_HOPS) of
                        true -> ?SLOT_ADDED(Cell, To, V);
                        false -> miss
                    end
            end;
        {_, #{?KEY_ID(K) := {SK, Off}}, Integrity, _}
          when Integrity =/= ?FROZEN, ?SAME_TEXT(SK, K) ->
            ?SLOT_SET(Cell, Off, V);
        _ -> miss
    end.

%% true | false | {true, St1} once a chain is remembered
remember_plain_chain(St, Cells, Proto, K) ->
    case write_memo(St, Cells, Proto) of
        {Memo, St1} when ?LETS_WRITE(Memo, ?KEY_ID(K)) -> {true, St1};
        _ -> named_write_walk(Cells, ?STORED(?STORE_SHAPES, St), Proto, K, ?MAX_PROTO_HOPS)
    end.

%% {what LETS_WRITE goes by for a chain, the agent that remembers it}, or none
write_memo(St, _, ?NONE) -> {#{}, St};
write_memo(St, Cells, {?SOME, PId} = Proto) ->
    Known = ?STORED(?STORE_PLAIN_WRITE_PROTOS, St),
    case Known of
        #{PId := Memo} -> {Memo, St};
        _ ->
            case chain_memos(Cells, Proto, ?MAX_PROTO_HOPS, Known) of
                #{PId := Memo} = Memos ->
                    {Memo, ?SET_STORED(?STORE_PLAIN_WRITE_PROTOS, St, Memos)};
                false -> none
            end
    end.

%% Memos with every hop's added, or false if a hop has more to say about a write
%% than its properties do. A memo is the ids from that hop up that are not
%% writable data, or nil when __proto__ is the only one
chain_memos(_, ?NONE, _, Memos) -> Memos;
chain_memos(_, {?SOME, PId}, _, Memos) when is_map_key(PId, Memos) -> Memos;
chain_memos(Cells, {?SOME, PId}, Fuel, Memos) when Fuel > 0 ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            with_memo(Cells, PId, ?SHAPED_PROTO(Cell), Cell, Fuel, Memos);
        {?SOBJECT_TAG, Kind, Above, _, _, _} = Cell when ?IS_PLAIN_KIND(Kind) ->
            with_memo(Cells, PId, Above, Cell, Fuel, Memos);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, Above, _, _, _} = Cell ->
            with_memo(Cells, PId, Above, Cell, Fuel, Memos);
        {?SARRAY_TAG, _, Above} = Cell -> with_memo(Cells, PId, Above, Cell, Fuel, Memos);
        _ -> false
    end;
chain_memos(_, _, _, _) -> false.

%% what is further up comes first: a chain that can't be remembered is to cost no
%% look at all the properties of the prototypes below
with_memo(Cells, PId, Above, Cell, Fuel, Memos) ->
    case chain_memos(Cells, Above, Fuel - 1, Memos) of
        false -> false;
        Memos1 ->
            Inherited = case Above of
                ?NONE -> nil;
                {?SOME, AboveId} -> map_get(AboveId, Memos1)
            end,
            Memos1#{PId => with_ids(intercepting(Cell), Inherited)}
    end.

with_ids([], Memo) -> Memo;
with_ids(Ids, nil) -> with_ids(Ids, #{?KEY_ID(?PROTO_KEY) => nil});
with_ids([Id | Ids], Memo) -> with_ids(Ids, Memo#{Id => nil}).

intercepting(Cell) when ?IS_FROZEN(Cell) ->
    maps:keys(maps:remove(?KEY_ID(?PROTO_KEY), ?OFFSETS(Cell)));
intercepting(Cell) when ?IS_SHAPED(Cell); element(1, Cell) =:= ?SARRAY_TAG -> [];
intercepting({?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, _, ?FROZEN}) ->
    [?KEY_ID(?LENGTH_KEY) | intercepting_of(maps:to_list(Props))];
intercepting({?SOBJECT_TAG, _, _, Props, _, _}) -> intercepting_of(maps:to_list(Props)).

intercepting_of([{Slot, Entry} | Rest]) when ?IS_NAMED_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) ->
    case Entry of
        [_ | Meta] when ?IS_WRITABLE(Meta) -> intercepting_of(Rest);
        {_, _, Meta} when ?IS_WRITABLE(Meta) -> intercepting_of(Rest);
        _ when Slot =:= ?KEY_ID(?PROTO_KEY) -> intercepting_of(Rest);
        %% moved off an id another name had first
        {?MOVED, Id, _, _} -> [Id | intercepting_of(Rest)];
        _ -> [Slot | intercepting_of(Rest)]
    end;
intercepting_of([_ | Rest]) -> intercepting_of(Rest);
intercepting_of([]) -> [].

%% uncached walk behind chain_takes_named_write
named_write_walk(_, _, ?NONE, _, _) -> true;
named_write_walk(_, _, _, _, 0) -> false;
named_write_walk(Cells, Shapes, {?SOME, PId}, K, Fuel) ->
    case arc_rt_arena_ffi:get(PId, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K), ?IS_FROZEN(Cell) -> false;
                #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) -> true;
                _ -> named_write_walk_next(Cells, Shapes, ?SHAPED_PROTO(Cell), K, Fuel)
            end;
        {?SARRAY_TAG, _, Above} ->
            ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY)
                orelse named_write_walk_next(Cells, Shapes, Above, K, Fuel);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, _, Integrity}
          when ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) ->
            Integrity =/= ?FROZEN andalso length_writable(Props);
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), K) of
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?KEY_ID(K) := [_ | Meta]} -> ?IS_WRITABLE(Meta);
                        #{?KEY_ID(K) := {T, _, Meta}} when ?IS_TEXT_OF(T, K) ->
                            ?IS_WRITABLE(Meta);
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

%% §10.1.8.1 over data props; a getter that returns this is the receiver
get_symbol_data(St, Recv, K) when ?IS_HANDLE(Recv) ->
    Cells = element(?AGENT_CELLS, St),
    symbol_walk(Cells, Recv, K, Recv, ?MAX_PROTO_HOPS);
get_symbol_data(_, _, _) -> miss.

symbol_walk(_, _, _, _, 0) -> miss;
symbol_walk(Cells, Id, K, Recv, Fuel) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Cell, Off);
                _ -> symbol_next(Cells, ?SHAPED_PROTO(Cell), K, Recv, Fuel)
            end;
        {?SARRAY_TAG, _, Proto} -> symbol_next(Cells, Proto, K, Recv, Fuel);
        {?SPROMISE_TAG, _, Proto, _} -> symbol_next(Cells, Proto, K, Recv, Fuel);
        {?STYPEDARRAY_TAG, _, _, _, _, Proto} ->
            symbol_next(Cells, {?SOME, Proto}, K, Recv, Fuel);
        {?SBUFFER_TAG, _, Proto} -> symbol_next(Cells, {?SOME, Proto}, K, Recv, Fuel);
        {?SOBJECT_TAG, Kind, Proto, Props, _, _} ->
            case named_plain(Kind, K) andalso Props of
                false -> miss;
                #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> V;
                #{?KEY_ID(K) := {T, {?ACCESSORPROPERTY_TAG, {?SOME, Getter}, _, _, _, _}}}
                  when ?IS_TEXT_OF(T, K) ->
                    getter_returns_this(Cells, Getter, Recv);
                #{?KEY_ID(K) := _} -> miss;
                _ -> symbol_next(Cells, Proto, K, Recv, Fuel)
            end;
        _ -> miss
    end.

symbol_next(_, ?NONE, _, _, _) -> undefined;
symbol_next(Cells, {?SOME, Id}, K, Recv, Fuel) ->
    symbol_walk(Cells, Id, K, Recv, Fuel - 1).

getter_returns_this(Cells, G, Recv) when ?IS_HANDLE(G) ->
    case arc_rt_arena_ffi:get(G, Cells) of
        {?SOBJECT_TAG, {?NATIVEFN_TAG, ?TOKEN_RETURN_THIS, _, _, _, _}, _, _, _, _} -> Recv;
        _ -> miss
    end;
getter_returns_this(_, _, _) -> miss.
