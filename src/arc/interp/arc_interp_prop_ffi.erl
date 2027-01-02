%% property kernels for the interpreter; exports may answer miss, never raise
-module(arc_interp_prop_ffi).
-export([has_property/3, has_own/3, private_define/4, trap/3, get_key/3, may_hold_fixed/2]).
-export([get_field/3, find_accessor/3, get_elem/3, put_field/5, put_elem/4, define_field/4,
         new_object/4, get_global/3, put_global/6]).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").

%% §10.1.8.1 ordinary get, miss when anything observable
get_field(St, Id, K) when ?IS_HANDLE(Id) ->
    object_get(St, Id, K, undefined);
get_field(_, Bin, ?LENGTH_KEY_BY_ID) when is_binary(Bin) ->
    byte_size(Bin);
get_field(_, {?STR_TAG, _, Len, _}, ?LENGTH_KEY_BY_ID) ->
    Len;
get_field(St, S, K) when ?IS_STR(S) ->
    proto_field(St, ?REALM_STRING, K);
get_field(St, N, K) when ?IS_NUM(N) ->
    proto_field(St, ?REALM_NUMBER, K);
get_field(St, B, K) when is_boolean(B) ->
    proto_field(St, ?REALM_BOOLEAN, K);
get_field(St, {?KEY_SYMBOL, _, _}, K) ->
    proto_field(St, ?REALM_SYMBOL, K);
get_field(_, _, _) -> miss.

%% the same for any key
get_key(St, Id, {?KEY_INDEX, Idx}) -> get_elem(St, Id, Idx);
get_key(St, Id, K) -> get_field(St, Id, K).

%% what a proxy's handler has under Name: {Trap, Target, Handler}, or {none, Target}
%% for nothing. miss for what isn't a proxy, and when there is something to throw or
%% the handler would notice
trap(St, Id, Name) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?PROXYOBJ_TAG, Target, Handler, false}, _, _, _, _} ->
            case get_field(St, Handler, Name) of
                miss -> miss;
                Nothing when Nothing =:= undefined; Nothing =:= null -> {none, Target};
                Trap ->
                    case arc_interp_ffi:type_of(St, Trap) of
                        <<"function">> -> {Trap, Target, Handler};
                        _ -> miss
                    end
            end;
        _ -> miss
    end;
trap(_, _, _) -> miss.

%% whether the object Id could have a property that can't change, which a proxy has to
%% tell the truth about
may_hold_fixed(St, Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> not (?CAN_GROW(Cell));
        {?SARRAY_TAG, _, _} -> false;
        {?SOBJECT_TAG, Kind, _, Props, _, true}
          when ?IS_PLAIN_KIND(Kind); element(1, Kind) =:= ?ARRAYOBJ_TAG ->
            Props =/= #{};
        _ -> true
    end.

%% §13.10.1 `in` over a plain chain, miss when anything exotic is on it
has_property(St, Key, Id) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_val_ffi:property_key_of(Key) of
        {_, _, _} = K ->
            has_walk(Cells, arc_rt_arena_ffi:get(Id, Cells), K, ?MAX_PROTO_HOPS);
        {?KEY_INDEX, Idx} ->
            Cell = arc_rt_arena_ffi:get(Id, Cells),
            case owns_index(Cell, Idx) of
                false ->
                    case chain_lacks_index(Cells, ?PROTO_OF(Cell), Idx, ?MAX_PROTO_HOPS) of
                        true -> false;
                        false -> miss
                    end;
                Known -> Known
            end;
        _ -> miss
    end;
has_property(_, _, _) -> miss.

%% true, false or miss
owns_index(Cell, _) when ?IS_SHAPED(Cell) -> false;
owns_index({?SARRAY_TAG, Items, _}, Idx) ->
    arc_tree_array_ffi:get_or_hole(Idx, Items) =/= ?ELEMS_HOLE;
owns_index({?SOBJECT_TAG, Kind, _, Props, Elems, _}, Idx)
  when ?IS_PLAIN_KIND(Kind); element(1, Kind) =:= ?ARRAYOBJ_TAG ->
    (Props =/= #{} andalso is_map_key(?INDEX_SLOT(Idx), Props)) orelse elem_has(Elems, Idx);
owns_index(_, _) -> miss.

%% §7.3.12 hasownproperty of a name on an object that keeps it plainly
has_own(St, Id, Key) when ?IS_HANDLE(Id) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {_, _, _} = K ->
            case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
                Cell when ?IS_SHAPED(Cell) ->
                    case ?OFFSETS(Cell) of
                        #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) -> true;
                        #{?KEY_ID(K) := _} -> miss;
                        _ -> false
                    end;
                {?SARRAY_TAG, _, _} -> ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY);
                {?SPROMISE_TAG, _, _, _} -> false;
                {?SOBJECT_TAG, Kind, _, Props, _, _} ->
                    case named_plain(Kind, K) andalso Props of
                        false -> miss;
                        #{?KEY_ID(K) := E} when ?IS_TEXT_OF(element(1, E), K) -> true;
                        #{?KEY_ID(K) := _} -> miss;
                        _ -> false
                    end;
                _ -> miss
            end;
        {?KEY_INDEX, Idx} ->
            owns_index(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)), Idx);
        _ -> miss
    end;
has_own(_, _, _) -> miss.

has_walk(_, _, _, 0) -> miss;
has_walk(Cells, Cell, K, Fuel) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) -> true;
        _ -> has_next(Cells, ?SHAPED_PROTO(Cell), K, Fuel)
    end;
has_walk(_, {?SARRAY_TAG, _, _}, ?LENGTH_KEY_BY_ID, _) -> true;
has_walk(Cells, {?SARRAY_TAG, _, Proto}, K, Fuel) -> has_next(Cells, Proto, K, Fuel);
has_walk(Cells, {?SPROMISE_TAG, _, Proto, _}, K, Fuel) -> has_next(Cells, Proto, K, Fuel);
has_walk(Cells, Cell, K, Fuel) when element(1, Cell) =:= ?SOBJECT_TAG ->
    case named_plain(element(?SOBJECT_KIND, Cell), K) of
        false -> miss;
        true ->
            case element(?SOBJECT_PROPS, Cell) of
                #{?KEY_ID(K) := E} when ?IS_TEXT_OF(element(1, E), K) -> true;
                #{?KEY_ID(K) := _} -> miss;
                _ -> has_next(Cells, element(?SOBJECT_PROTO, Cell), K, Fuel)
            end
    end;
has_walk(_, _, _, _) -> miss.

has_next(_, ?NONE, _, _) -> false;
has_next(Cells, {?SOME, P}, K, Fuel) ->
    has_walk(Cells, arc_rt_arena_ffi:get(P, Cells), K, Fuel - 1).

%% §7.3.28 privatefieldadd to an extensible dictionary that lacks the name
private_define(St, Id, K, V) when ?IS_HANDLE(Id), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, Elems, true}
          when not is_map_key(?KEY_ID(K), Props) ->
            Seq = element(?AGENT_PROP_SEQ, St),
            Cell = {?SOBJECT_TAG, Kind, Proto, Props#{?KEY_ID(K) => ?HIDDEN_ENTRY(K, V, Seq)},
                    Elems, true},
            setelement(?AGENT_PROP_SEQ, set_plain(St, Id, Cell, Cells, Kind), Seq + 1);
        _ -> miss
    end.

%% accessor a plain chain lookup of K finds, else no_accessor
find_accessor(St, Id, K) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    accessor_walk(Cells, arc_rt_arena_ffi:get(Id, Cells), K, ?MAX_PROTO_HOPS);
find_accessor(_, _, _) -> no_accessor.

accessor_walk(_, _, _, 0) -> no_accessor;
accessor_walk(Cells, {?SOBJECT_TAG, Kind, Proto, Props, _, _}, K, Fuel) ->
    case named_plain(Kind, K) of
        false -> no_accessor;
        true ->
            case Props of
                #{?KEY_ID(K) := {T, {?ACCESSORPROPERTY_TAG, Get, Set, _, _, _}}}
                  when ?IS_TEXT_OF(T, K) ->
                    {accessor, Get, Set};
                #{?KEY_ID(K) := _} -> no_accessor;
                _ -> accessor_next(Cells, Proto, K, Fuel)
            end
    end;
accessor_walk(Cells, Cell, K, Fuel) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) -> no_accessor;
        _ -> accessor_next(Cells, ?SHAPED_PROTO(Cell), K, Fuel)
    end;
accessor_walk(Cells, {?SARRAY_TAG, _, Proto}, K, Fuel)
  when ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
    accessor_next(Cells, Proto, K, Fuel);
accessor_walk(Cells, {?SPROMISE_TAG, _, Proto, _}, K, Fuel) ->
    accessor_next(Cells, Proto, K, Fuel);
accessor_walk(_, _, _, _) -> no_accessor.

accessor_next(Cells, {?SOME, P}, K, Fuel) ->
    accessor_walk(Cells, arc_rt_arena_ffi:get(P, Cells), K, Fuel - 1);
accessor_next(_, _, _, _) -> no_accessor.

%% §9.1.1.4.6 global getbindingvalue, plain case
get_global(St, Lex, K) ->
    case Lex of
        #{?KEY_ID(K) := {T, Binding}} when ?IS_TEXT_OF(T, K) ->
            case element(?LEXICAL_GLOBAL_VALUE, Binding) of
                js_tdz -> miss;
                V -> V
            end;
        #{?KEY_ID(K) := _} -> miss;
        _ ->
            G = element(?REALM_GLOBAL_OBJECT, element(?AGENT_REALM, St)),
            object_get(St, G, K, miss)
    end.

%% §9.1.1.4.5 setmutablebinding on the global object
put_global(St, Lex, Global, K, V, Strict) ->
    case is_map_key(?KEY_ID(K), Lex) of
        true -> miss;
        false -> put_field(St, Global, K, V, not Strict)
    end.

%% getters miss so the general path passes the primitive as this
proto_field(St, Which, K) ->
    Pair = element(Which, element(?AGENT_REALM, St)),
    Id = element(?BUILTINPAIR_PROTOTYPE, Pair),
    object_get(St, Id, K, undefined).

object_get(St, Id, K, Absent) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Cell, Off);
                _ -> proto_get(Cells, ?SHAPED_PROTO(Cell), K, ?MAX_PROTO_HOPS, Absent)
            end;
        {?SOBJECT_TAG, Kind, Proto, Props, _, _} when ?IS_PLAIN_KIND(Kind) ->
            case Props of
                #{?KEY_ID(K) := [V | _]} -> V;
                #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> V;
                #{?KEY_ID(K) := _} -> miss;
                _ -> proto_get(Cells, Proto, K, ?MAX_PROTO_HOPS, Absent)
            end;
        Cell -> chain_get(Cells, Cell, K, ?MAX_PROTO_HOPS, Absent)
    end.

chain_get(Cells, Cell, K, Fuel, Absent) ->
    case Cell of
        _ when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Cell, Off);
                _ -> proto_get(Cells, ?SHAPED_PROTO(Cell), K, Fuel, Absent)
            end;
        {?SARRAY_TAG, Items, _} when ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) -> ?ITEM_COUNT(Items);
        {?SARRAY_TAG, _, Proto} -> proto_get(Cells, Proto, K, Fuel, Absent);
        {?SARGUMENTS_TAG, Items, _, _} when ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) ->
            ?ITEM_COUNT(Items);
        {?SARGUMENTS_TAG, _, _, _} when ?ARGUMENTS_KEY_IS_PLAIN(K) ->
            proto_get(Cells, ?PROTO_OF(Cell), K, Fuel, Absent);
        {?SGENERATOR_TAG, Proto, _} -> proto_get(Cells, {?SOME, Proto}, K, Fuel, Absent);
        {?SPROMISE_TAG, _, Proto, _} -> proto_get(Cells, Proto, K, Fuel, Absent);
        _ when element(1, Cell) =:= ?SOBJECT_TAG ->
            Kind = element(?SOBJECT_KIND, Cell),
            case named_plain(Kind, K) of
                false -> named_virtual(Kind, K);
                true ->
                    case element(?SOBJECT_PROPS, Cell) of
                        #{?KEY_ID(K) := [V | _]} -> V;
                        #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> V;
                        #{?KEY_ID(K) := _} -> miss;
                        _ ->
                            proto_get(Cells, element(?SOBJECT_PROTO, Cell), K,
                                       Fuel, Absent)
                    end
            end;
        {?SCLOSURE_TAG, Template, _, _, _} when ?CLOSURE_KEY_IS_PLAIN(Template, K) ->
            proto_get(Cells, ?PROTO_OF(Cell), K, Fuel, Absent);
        _ -> miss
    end.

proto_get(_, ?NONE, _, _, Absent) -> Absent;
proto_get(Cells, {?SOME, P}, K, Fuel, Absent) when Fuel > 1 ->
    chain_get(Cells, arena_get(P, Cells), K, Fuel - 1, Absent);
proto_get(_, _, _, _, _) -> miss.

named_virtual({?ARRAYOBJ_TAG, Length}, ?LENGTH_KEY_BY_ID) -> Length;
named_virtual(_, _) -> miss.

-compile({inline, [named_plain/2, named_virtual/2, birth_plain/2, object_get/4,
                   chain_get/5, proto_field/3, put_prop/9, put_new/7, set_plain/5,
                   shaped_grow/6, shaped_next/3, chain_takes_write/4,
                   literal_props/3]}).
named_plain(Kind, K) -> ?NAMED_KEY_IS_PLAIN(Kind, K).

birth_plain(Birth, K) ->
    ?LAZY_KEY_IS_PLAIN(Birth, K).

%% what property_key_of may have to make text of, besides a negative integer
-define(IS_OTHER_KEY(K), (?IS_STR(K) orelse is_float(K) orelse is_atom(K))).
-define(NEGATIVE_KEY(N), (arc_bytecode_key_ffi:named(integer_to_binary(N)))).

%% much code reads on until an element is undefined, so what isn't there is looked for
%% on the proto chain here too
get_elem(St, Id, Idx) when ?IS_HANDLE(Id), ?IS_INT(Idx), Idx >= 0 ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        {?SARRAY_TAG, Items, Proto} ->
            case arc_tree_array_ffi:get_or_hole(Idx, Items) of
                ?ELEMS_HOLE -> elem_lacking(Cells, Proto, Idx);
                V -> V
            end;
        {?SARGUMENTS_TAG, Items, _, _} = Cell ->
            case arc_tree_array_ffi:get_or_hole(Idx, Items) of
                ?ELEMS_HOLE -> elem_lacking(Cells, ?PROTO_OF(Cell), Idx);
                V -> V
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, Proto, _, _, _} when Idx >= Length ->
            elem_lacking(Cells, Proto, Idx);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, Proto, Props, Elems, _} ->
            own_elem(Cells, Proto, Props, Elems, Idx);
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, _}, Proto, Props, Elems, _} ->
            own_elem(Cells, Proto, Props, Elems, Idx);
        %% §10.4.5.4 an index out of the view reads undefined, no proto walk
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, Buf, ElemKind, Offset, Len},
         _, _, _, _} when ?IS_HANDLE(Buf), Idx =< ?MAX_ARRAY_INDEX ->
            case arena_get(Buf, Cells) of
                {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, Storage}, _, _, _, _} ->
                    case 'arc@rt@buffer':element_of_storage(Storage, ElemKind, Offset,
                                                            Len, Idx) of
                        {?SOME, V} -> V;
                        ?NONE -> undefined
                    end;
                _ -> miss
            end;
        {?SOBJECT_TAG, Kind, Proto, Props, Elems, _} when ?IS_PLAIN_KIND(Kind) ->
            own_elem(Cells, Proto, Props, Elems, Idx);
        {?SOBJECT_TAG, Kind, Proto, Props, _, _} when Idx =< ?MAX_ARRAY_INDEX ->
            case index_kind_is_plain(Kind) of
                false -> miss;
                true ->
                    case Props of
                        #{?INDEX_SLOT(Idx) := {_, V, _}} -> V;
                        #{?INDEX_SLOT(Idx) := _} -> miss;
                        _ ->
                            case chain_lacks_index(Cells, Proto, Idx,
                                                   ?MAX_PROTO_HOPS) of
                                true -> undefined;
                                false -> miss
                            end
                    end
            end;
        _ -> miss
    end;
get_elem(St, S, Idx) when ?IS_INT(Idx), Idx >= 0, ?IS_STR(S) ->
    case arc_rt_js_string_ffi:char_at(S, Idx) of
        {?SOME, Ch} -> Ch;
        ?NONE -> elem_lacking(element(?AGENT_CELLS, St), {?SOME, string_proto(St)}, Idx)
    end;
get_elem(St, Obj, Key) when ?IS_HANDLE(Obj), ?IS_OTHER_KEY(Key) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {?KEY_NAMED, _, _} = K ->
            object_get(St, Obj, K, undefined);
        {?KEY_INDEX, Idx} -> get_elem(St, Obj, Idx);
        _ -> miss
    end;
get_elem(St, Id, {?KEY_SYMBOL, _, _} = K) when ?IS_HANDLE(Id) ->
    object_get(St, Id, K, undefined);
%% a negative number is a name like any other
get_elem(St, Id, Idx) when ?IS_HANDLE(Id), ?IS_INT(Idx) ->
    object_get(St, Id, ?NEGATIVE_KEY(Idx), undefined);
get_elem(St, S, Idx) when ?IS_STR(S), ?IS_INT(Idx) ->
    object_get(St, string_proto(St), ?NEGATIVE_KEY(Idx), undefined);
%% of any other primitive
get_elem(St, V, Key) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {_, _, _} = K -> get_field(St, V, K);
        {?KEY_INDEX, Idx} when ?IS_STR(V) -> get_elem(St, V, Idx);
        {?KEY_INDEX, Idx} when ?IS_NUM(V) -> elem_of_proto(St, ?REALM_NUMBER, Idx);
        {?KEY_INDEX, Idx} when is_boolean(V) -> elem_of_proto(St, ?REALM_BOOLEAN, Idx);
        _ -> miss
    end.

elem_of_proto(St, Which, Idx) ->
    elem_lacking(element(?AGENT_CELLS, St), {?SOME, builtin_proto(St, Which)}, Idx).

string_proto(St) -> builtin_proto(St, ?REALM_STRING).

builtin_proto(St, Which) ->
    element(?BUILTINPAIR_PROTOTYPE, element(Which, element(?AGENT_REALM, St))).

own_elem(Cells, Proto, Props, Elems, Idx) ->
    case Props of
        #{?INDEX_SLOT(Idx) := {_, V, _}} -> V;
        #{?INDEX_SLOT(Idx) := _} -> miss;
        _ ->
            case elem_read(Elems, Idx) of
                miss -> elem_lacking(Cells, Proto, Idx);
                V -> V
            end
    end.

elem_lacking(Cells, Proto, Idx) when Idx =< ?MAX_ARRAY_INDEX ->
    case chain_lacks_index(Cells, Proto, Idx, ?MAX_PROTO_HOPS) of
        true -> undefined;
        false -> miss
    end;
elem_lacking(_, _, _) -> miss.

-compile({inline, [elem_read/2, elem_overwrite/3, string_proto/1, builtin_proto/2]}).
elem_read({?ELEMS_DENSE, {?VEC_TAG, _, _, _, _, _} = A}, Idx) ->
    case arc_tree_array_ffi:get_or_hole(Idx, A) of
        ?ELEMS_HOLE -> miss;
        V -> V
    end;
elem_read({?ELEMS_DENSE, T}, Idx) when Idx < tuple_size(T) ->
    case element(Idx + 1, T) of
        ?ELEMS_HOLE -> miss;
        V -> V
    end;
elem_read({?ELEMS_SPARSE, M}, Idx) ->
    case M of
        #{Idx := V} -> V;
        _ -> miss
    end;
elem_read({?ELEMS_SHIFTED, Off, A}, Idx) ->
    case arc_tree_array_ffi:get_or_hole(Off + Idx, A) of
        ?ELEMS_HOLE -> miss;
        V -> V
    end;
elem_read(_, _) -> miss.

%% §10.1.9.2 ordinary set, plain writable data only
put_field(St, Id, K, V, Create)
  when ?IS_HANDLE(Id), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?HELD_SHAPE(Cell) of
                {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
                    setelement(?AGENT_CELLS, St,
                               arc_rt_arena_ffi:set(Id, ?SLOT_SET(Cell, Off, V), Cells));
                {Sid, _} when Create ->
                    case shaped_next(St, Sid, K) of
                        miss -> miss;
                        Next ->
                            case chain_takes_write(St, Cells, ?SHAPED_PROTO(Cell), K) of
                                false -> miss;
                                true -> shaped_grow(St, Cells, Id, Cell, Next, V);
                                {true, St1} -> shaped_grow(St1, Cells, Id, Cell, Next, V)
                            end
                    end;
                {_, #{?KEY_ID(K) := {SK, Off}}, Integrity, _}
                  when Integrity =/= ?FROZEN, ?SAME_TEXT(SK, K) ->
                    setelement(?AGENT_CELLS, St,
                               arc_rt_arena_ffi:set(Id, ?SLOT_SET(Cell, Off, V), Cells));
                _ -> miss
            end;
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case named_plain(element(?SOBJECT_KIND, Cell), K) of
                false -> miss;
                true ->
                    put_prop(St, Cells, Id, Cell, K, ?KEY_ID(K), ?KEY_TEXT(K), V, Create)
            end;
        {?SCLOSURE_TAG, Template, _, _, _} = Cell when ?CLOSURE_KEY_IS_PLAIN(Template, K) ->
            put_prop(St, Cells, Id, arc_rt_store_ffi:opened(Cell), K, ?KEY_ID(K), ?KEY_TEXT(K), V,
                     Create);
        {?SARRAY_TAG, Items, Proto}
          when is_integer(V), V >= 0, ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) ->
            case ?ITEM_COUNT(Items) of
                V -> St;
                Length when V < Length ->
                    Cell = {?SARRAY_TAG, arc_tree_array_ffi:resize(Items, V), Proto},
                    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells));
                _ -> miss
            end;
        {?SARRAY_TAG, _, _} = Cell when ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
            put_prop(St, Cells, Id, arc_rt_store_ffi:opened(Cell), K, ?KEY_ID(K), ?KEY_TEXT(K), V,
                     Create);
        _ -> miss
    end;
put_field(_, _, _, _, _) -> miss.

%% Slot and Text come from K, passed apart because an index key holds neither
put_prop(St, Cells, Id, Cell, K, Slot, Text, V, Create) ->
    {_, Kind, Proto, Props, Elems, Ext} = Cell,
    case Props of
        #{Slot := [_ | Meta]} when ?IS_WRITABLE(Meta) ->
            NewCell = {?SOBJECT_TAG, Kind, Proto, Props#{Slot := [V | Meta]}, Elems, Ext},
            set_plain(St, Id, NewCell, Cells, Kind);
        #{Slot := {T, _, Meta}}
          when ?IS_WRITABLE(Meta), (?ID_IS_EXACT(Slot) orelse T =:= Text) ->
            NewCell = {?SOBJECT_TAG, Kind, Proto, Props#{Slot := {Text, V, Meta}}, Elems, Ext},
            set_plain(St, Id, NewCell, Cells, Kind);
        #{Slot := _} -> miss;
        _ when Create, Ext =:= true ->
            case chain_takes_write(St, Cells, Proto, K) of
                false -> miss;
                true -> put_new(St, Cells, Id, Cell, Slot, Text, V);
                {true, St1} -> put_new(St1, Cells, Id, Cell, Slot, Text, V)
            end;
        _ -> miss
    end.

shaped_next(St, Sid, K) ->
    Step = ?SHAPE_STEP(K),
    ?SHAPED_NEXT(?STORED(?STORE_SHAPES, St), Sid, Step).

shaped_grow(St, Cells, Id, Cell, Next, V) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St,
               arc_rt_arena_ffi:set(Id, ?SLOT_ADDED(Cell, Next, V), Cells)).

put_new(St, Cells, Id, Cell, Slot, Text, V) when tuple_size(St) =:= ?AGENT_SIZE ->
    {_, Kind, Proto, Props, Elems, Ext} = Cell,
    Seq = element(?AGENT_PROP_SEQ, St),
    NewCell = {?SOBJECT_TAG, Kind, Proto,
               Props#{Slot => ?PLAIN_ENTRY(Slot, Text, V, Seq)}, Elems, Ext},
    setelement(?AGENT_PROP_SEQ, set_plain(St, Id, NewCell, Cells, Kind), Seq + 1).

%% some objects are read past, which a write puts an end to
set_plain(St, Id, Cell, Cells, ?GLOBALOBJ) when tuple_size(St) =:= ?AGENT_SIZE ->
    ?GLOBAL_WRITTEN(setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells)));
set_plain(St, Id, Cell, Cells, ?WATCHEDOBJ) when tuple_size(St) =:= ?AGENT_SIZE ->
    ?WATCHED_WRITTEN(setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells)), Id);
set_plain(St, Id, Cell, Cells, Kind)
  when ?IS_LISTED_KIND(Kind), tuple_size(St) =:= ?AGENT_SIZE ->
    ?LISTED_WRITTEN(setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells)), Id);
set_plain(St, Id, Cell, Cells, _) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells)).

%% §7.3.5 createdataproperty on ordinary extensible object
define_field(St, Id, K, V)
  when ?IS_HANDLE(Id), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        Cell when ?IS_SHAPED(Cell), element(1, K) =/= ?KEY_INDEX ->
            case ?HELD_SHAPE(Cell) of
                {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
                    setelement(?AGENT_CELLS, St,
                               arc_rt_arena_ffi:set(Id, ?SLOT_SET(Cell, Off, V), Cells));
                {Sid, _} ->
                    case shaped_next(St, Sid, K) of
                        miss -> miss;
                        Next -> shaped_grow(St, Cells, Id, Cell, Next, V)
                    end;
                _ -> miss
            end;
        Cell when element(1, K) =:= ?KEY_INDEX ->
            define_numbered(St, Cells, Id, Cell, element(2, K), V);
        {?SOBJECT_TAG, ?ORDINARY, Proto, Props, Elems, true} ->
            case Props of
                #{?KEY_ID(K) := [_ | Meta]} when ?IS_CONFIGURABLE(Meta) ->
                    NewCell = {?SOBJECT_TAG, ?ORDINARY, Proto,
                               Props#{?KEY_ID(K) := [V | Meta bor ?PLAIN_FLAGS]}, Elems, true},
                    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, NewCell, Cells));
                #{?KEY_ID(K) := {T, _, Meta}} when ?IS_TEXT_OF(T, K), ?IS_CONFIGURABLE(Meta) ->
                    NewCell = {?SOBJECT_TAG, ?ORDINARY, Proto,
                               Props#{?KEY_ID(K) := {T, V, Meta bor ?PLAIN_FLAGS}}, Elems, true},
                    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, NewCell, Cells));
                #{?KEY_ID(K) := _} -> miss;
                _ ->
                    Seq = element(?AGENT_PROP_SEQ, St),
                    NewCell = {?SOBJECT_TAG, ?ORDINARY, Proto,
                               Props#{?KEY_ID(K) => ?NAMED_ENTRY(K, V, Seq)}, Elems, true},
                    setelement(?AGENT_PROP_SEQ,
                               setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, NewCell, Cells)),
                               Seq + 1)
            end;
        _ -> miss
    end;
define_field(_, _, _, _) -> miss.

define_numbered(St, Cells, Id, Cell, Idx, V) when ?IS_SHAPED(Cell) ->
    define_numbered(St, Cells, Id, 'arc@rt@obj':as_sobject(arc_rt_store_ffi:opened(Cell)), Idx, V);
define_numbered(St, Cells, Id, {?SOBJECT_TAG, ?ORDINARY, _, Props, Elems, true} = Cell, Idx, V)
  when not is_map_key(?INDEX_SLOT(Idx), Props), tuple_size(St) =:= ?AGENT_SIZE ->
    NewCell = setelement(?SOBJECT_ELEMENTS, Cell,
                         arc_rt_elements_ffi:set_numbered(Elems, Idx, V)),
    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, NewCell, Cells));
define_numbered(_, _, _, _, _, _) -> miss.

%% keys given last first, values on top of stack
new_object(St, Keys, N, Stack) when tuple_size(St) =:= ?AGENT_SIZE ->
    Seq = element(?AGENT_PROP_SEQ, St),
    {Props, Stack2} = literal_props(Keys, Stack, Seq),
    Proto = ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)),
    Cell = {?SOBJECT_TAG, ?ORDINARY, Proto, Props, ?ELEMS_NONE, true},
    Id = element(?AGENT_NEXT_ID, St),
    St2 = ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, Cell),
    {Id, Stack2, setelement(?AGENT_PROP_SEQ, St2, Seq + N)}.

%% the compiler only groups names whose ids differ
literal_props([K1], [V1 | Stack], Seq) ->
    {#{?KEY_ID(K1) => ?NAMED_ENTRY(K1, V1, Seq)}, Stack};
literal_props([K2, K1], [V2, V1 | Stack], Seq) ->
    {#{?KEY_ID(K1) => ?NAMED_ENTRY(K1, V1, Seq), ?KEY_ID(K2) => ?NAMED_ENTRY(K2, V2, Seq + 1)},
     Stack};
literal_props(Keys, Stack, Seq) ->
    {Pairs, Stack2} = literal_pairs(Keys, Stack, Seq + length(Keys) - 1, []),
    {maps:from_list(Pairs), Stack2}.

literal_pairs([K | Keys], [V | Stack], Seq, Acc) ->
    literal_pairs(Keys, Stack, Seq - 1,
                  [{?KEY_ID(K), ?NAMED_ENTRY(K, V, Seq)} | Acc]);
literal_pairs([], Stack, _, Acc) -> {Acc, Stack}.

chain_takes_write(St, Cells, Proto, {?KEY_INDEX, Idx}) ->
    arc_rt_obj_ffi:chain_takes_index_write(St, Cells, Proto, Idx);
chain_takes_write(St, Cells, Proto, K) ->
    arc_rt_obj_ffi:chain_takes_named_write(St, Cells, Proto, K).

%% creating an element needs a free proto chain and a writable length
put_elem(St, Id, Idx, V)
  when ?IS_HANDLE(Id), ?IS_INT(Idx), Idx >= 0, tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        {?SARRAY_TAG, Items, Proto} -> put_item(St, Cells, Id, Items, Proto, Idx, V);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length} = Kind, Proto, Props, Elems, true} = Cell
          when Props =:= #{}; not is_map_key(?INDEX_SLOT(Idx), Props) ->
            if
                Idx < Length ->
                    case elem_overwrite(Elems, Idx, V) of
                        hole ->
                            fill_hole(St, Cells, Id, Cell, Proto, Elems, Idx, V);
                        NewE ->
                            NewCell = {?SOBJECT_TAG, Kind, Proto, Props, NewE, true},
                            setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, NewCell, Cells))
                    end;
                Idx =:= Length, Idx =< ?MAX_ARRAY_INDEX ->
                    case length_writable(Props)
                         andalso arc_rt_obj_ffi:chain_takes_index_write(
                                   St, Cells, Proto, Idx) of
                        false -> miss;
                        Free ->
                            NewCell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Idx + 1}, Proto, Props,
                                       elem_write_grow(Elems, Idx, V), true},
                            St1 = setelement(?AGENT_CELLS,
                                             arc_rt_obj_ffi:remembering(Free, St),
                                             arc_rt_arena_ffi:set(Id, NewCell, Cells)),
                            ?GROWN(St1, Idx, Idx + 1)
                    end;
                true -> miss
            end;
        {?SOBJECT_TAG, Kind, _, _, _, true} = Cell
          when ?IS_PLAIN_KIND(Kind), Idx =< ?MAX_ARRAY_INDEX ->
            put_numbered(St, Cells, Id, Cell, Idx, V);
        {?SOBJECT_TAG, Kind, _, _, _, true} = Cell
          when is_atom(Kind), Idx =< ?MAX_ARRAY_INDEX ->
            put_prop(St, Cells, Id, Cell, {?KEY_INDEX, Idx}, ?INDEX_SLOT(Idx), <<>>, V,
                     true);
        %% a shape has no place for an index
        Cell when ?IS_SHAPED(Cell), Idx =< ?MAX_ARRAY_INDEX ->
            put_numbered(St, Cells, Id, 'arc@rt@obj':as_sobject(arc_rt_store_ffi:opened(Cell)),
                         Idx, V);
        _ -> miss
    end;
put_elem(St, Obj, Key, V) when ?IS_HANDLE(Obj), ?IS_OTHER_KEY(Key) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {?KEY_NAMED, _, _} = K ->
            case put_field(St, Obj, K, V, true) of
                miss -> put_dictionary(St, Obj, K, V);
                St1 -> St1
            end;
        {?KEY_INDEX, Idx} -> put_elem(St, Obj, Idx, V);
        miss -> miss
    end;
put_elem(St, Obj, {?KEY_SYMBOL, _, _} = K, V) when ?IS_HANDLE(Obj) ->
    put_field(St, Obj, K, V, true);
put_elem(St, Obj, Idx, V) when ?IS_HANDLE(Obj), ?IS_INT(Idx) ->
    put_field(St, Obj, ?NEGATIVE_KEY(Idx), V, true);
put_elem(_, _, _, _) -> miss.

%% to a plain object
put_numbered(St, Cells, Id, {_, Kind, Proto, Props, Elems, true} = Cell, Idx, V) ->
    case is_map_key(?INDEX_SLOT(Idx), Props) of
        true ->
            put_prop(St, Cells, Id, Cell, {?KEY_INDEX, Idx}, ?INDEX_SLOT(Idx), <<>>, V, true);
        false ->
            case elem_has(Elems, Idx)
                 orelse arc_rt_obj_ffi:chain_takes_index_write(St, Cells, Proto, Idx) of
                false -> miss;
                Free ->
                    NewCell = setelement(?SOBJECT_ELEMENTS, Cell,
                                         arc_rt_elements_ffi:set_numbered(Elems, Idx, V)),
                    set_plain(arc_rt_obj_ffi:remembering(Free, St), Id, NewCell, Cells, Kind)
            end
    end;
put_numbered(_, _, _, _, _, _) -> miss.

put_item(St, Cells, Id, Items, Proto, Idx, V) ->
    Length = ?ITEM_COUNT(Items),
    case Idx < Length andalso arc_tree_array_ffi:overwrite(Idx, V, Items) of
        Hole when Hole =:= hole; Idx =:= Length, Idx =< ?MAX_DENSE_INDEX ->
            case arc_rt_obj_ffi:chain_takes_index_write(St, Cells, Proto, Idx) of
                false -> miss;
                Free ->
                    Cell = {?SARRAY_TAG, arc_tree_array_ffi:set(Idx, V, Items), Proto},
                    St1 = setelement(?AGENT_CELLS, arc_rt_obj_ffi:remembering(Free, St),
                                     arc_rt_arena_ffi:set(Id, Cell, Cells)),
                    ?GROWN(St1, Length, max(Length, Idx + 1))
            end;
        false -> put_item_past(St, Cells, Id, Items, Proto, Idx, V);
        Items1 ->
            setelement(?AGENT_CELLS, St,
                       arc_rt_arena_ffi:set(Id, {?SARRAY_TAG, Items1, Proto}, Cells))
    end.

%% leaves a gap
put_item_past(St, Cells, Id, Items, Proto, Idx, V) when Idx =< ?MAX_DENSE_INDEX ->
    case arc_rt_obj_ffi:chain_takes_index_write(St, Cells, Proto, Idx) of
        false -> miss;
        Free ->
            Length = ?ITEM_COUNT(Items),
            case arc_rt_elements_ffi:set({?ELEMS_DENSE, Items}, Idx, V) of
                {?ELEMS_DENSE, Items1} ->
                    St1 = setelement(?AGENT_CELLS, arc_rt_obj_ffi:remembering(Free, St),
                                     arc_rt_arena_ffi:set(Id, {?SARRAY_TAG, Items1, Proto}, Cells)),
                    ?GROWN(St1, Length, Idx + 1);
                _ -> miss
            end
    end;
put_item_past(_, _, _, _, _, _, _) -> miss.

%% see rt/obj.devolve_dictionary
put_dictionary(St, Id, K, V) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {{?PLAIN_EMPTY_SHAPE, _}, Proto} ->
            case chain_takes_write(St, Cells, Proto, K) of
                false -> miss;
                true -> put_first_prop(St, Cells, Id, Proto, K, V);
                {true, St1} -> put_first_prop(St1, Cells, Id, Proto, K, V)
            end;
        Cell when ?IS_SHAPED(Cell) ->
            case ?SHAPED_PROTO(Cell) =:= ?NONE
                 orelse ?SHAPED_PROTO(Cell) =:= {?SOME, builtin_proto(St, ?REALM_OBJECT)} of
                true ->
                    Names = 'arc@rt@obj':as_sobject(arc_rt_store_ffi:opened(Cell)),
                    put_prop(St, Cells, Id, Names, K, ?KEY_ID(K), ?KEY_TEXT(K), V, true);
                false -> miss
            end;
        _ -> miss
    end.

put_first_prop(St, Cells, Id, Proto, K, V) when tuple_size(St) =:= ?AGENT_SIZE ->
    Seq = element(?AGENT_PROP_SEQ, St),
    Cell = {?SOBJECT_TAG, ?ORDINARY, Proto,
            #{?KEY_ID(K) => ?NAMED_ENTRY(K, V, Seq)}, ?ELEMS_NONE, true},
    setelement(?AGENT_PROP_SEQ,
               setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells)),
               Seq + 1).

%% a hole is a missing property, so the protos get a say
fill_hole(St, Cells, Id, Cell, Proto, Elems, Idx, V) ->
    case arc_rt_obj_ffi:chain_takes_index_write(St, Cells, Proto, Idx) of
        false -> miss;
        Free ->
            NewCell = setelement(?SOBJECT_ELEMENTS, Cell, elem_write_grow(Elems, Idx, V)),
            setelement(?AGENT_CELLS, arc_rt_obj_ffi:remembering(Free, St),
                       arc_rt_arena_ffi:set(Id, NewCell, Cells))
    end.

length_writable(#{?KEY_ID(?LENGTH_KEY) := [_ | Meta]}) -> ?IS_WRITABLE(Meta);
length_writable(_) -> true.

chain_lacks_index(_, ?NONE, _, _) -> true;
chain_lacks_index(_, _, _, 0) -> false;
chain_lacks_index(Cells, {?SOME, P}, Idx, Fuel) ->
    case arc_rt_arena_ffi:get(P, Cells) of
        %% a shape holds names only, and no name spells an index
        Cell when ?IS_SHAPED(Cell) ->
            chain_lacks_index(Cells, ?SHAPED_PROTO(Cell), Idx, Fuel - 1);
        {?SARRAY_TAG, Items, Proto} ->
            arc_tree_array_ffi:get_or_hole(Idx, Items) =:= ?ELEMS_HOLE
                andalso chain_lacks_index(Cells, Proto, Idx, Fuel - 1);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, Proto, _, _, _}
          when Idx >= Length ->
            chain_lacks_index(Cells, Proto, Idx, Fuel - 1);
        {?SOBJECT_TAG, {?STRINGOBJ_TAG, <<>>}, Proto, Props, ?ELEMS_NONE, _}
          when not is_map_key(?INDEX_SLOT(Idx), Props) ->
            chain_lacks_index(Cells, Proto, Idx, Fuel - 1);
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            index_kind_is_plain(element(?SOBJECT_KIND, Cell))
                andalso (not is_map_key(?INDEX_SLOT(Idx),
                                        element(?SOBJECT_PROPS, Cell)))
                andalso (not elem_has(element(?SOBJECT_ELEMENTS, Cell), Idx))
                andalso chain_lacks_index(Cells, element(?SOBJECT_PROTO, Cell),
                                          Idx, Fuel - 1);
        _ -> false
    end;
chain_lacks_index(_, _, _, _) -> false.

index_kind_is_plain(Kind) when is_atom(Kind) -> true;
index_kind_is_plain(Kind) ->
    case element(1, Kind) of
        ?PROXYOBJ_TAG -> false;
        ?MODULENS_TAG -> false;
        ?TYPEDARRAYOBJ_TAG -> false;
        ?STRINGOBJ_TAG -> false;
        _ -> true
    end.

elem_has({?ELEMS_DENSE, A}, Idx) -> arc_tree_array_ffi:get_or_hole(Idx, A) =/= ?ELEMS_HOLE;
elem_has({?ELEMS_SPARSE, M}, Idx) -> is_map_key(Idx, M);
elem_has({?ELEMS_SHIFTED, Off, A}, Idx) ->
    arc_tree_array_ffi:get_or_hole(Off + Idx, A) =/= ?ELEMS_HOLE;
elem_has(_, _) -> false.

elem_overwrite({?ELEMS_DENSE, A}, Idx, V) ->
    case arc_tree_array_ffi:overwrite(Idx, V, A) of
        hole -> hole;
        A1 -> {?ELEMS_DENSE, A1}
    end;
elem_overwrite({?ELEMS_SPARSE, M}, Idx, V) ->
    case M of
        #{Idx := _} -> {?ELEMS_SPARSE, M#{Idx := V}};
        _ -> hole
    end;
elem_overwrite({?ELEMS_SHIFTED, Off, A}, Idx, V) ->
    case arc_tree_array_ffi:overwrite(Off + Idx, V, A) of
        hole -> hole;
        A1 -> {?ELEMS_SHIFTED, Off, A1}
    end;
elem_overwrite(_, _, _) -> hole.

elem_write_grow(Els, Idx, V) -> ?ELEM_WRITE_GROW(Els, Idx, V).
