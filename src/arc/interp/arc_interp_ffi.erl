%% interpreter kernels; exports may answer miss when anything observable is needed
-module(arc_interp_ffi).
-export([type_of/2, type_name/1,
         box_get/2, cell_of/2, opened_cell_of/2, list_from_array_like/2, instance_of/3]).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").

%% §13.5.3 primitives only, objects miss
type_of(undefined) -> <<"undefined">>;
type_of(null) -> <<"object">>;
type_of(B) when is_boolean(B) -> <<"boolean">>;
type_of(N) when ?IS_NUM(N) -> <<"number">>;
type_of(A) when A =:= js_nan; ?IS_INF(A) -> <<"number">>;
type_of(B) when is_binary(B) -> <<"string">>;
type_of({?STR_TAG, _, _, _}) -> <<"string">>;
type_of({js_bigint, _}) -> <<"bigint">>;
type_of({?KEY_SYMBOL, _, _}) -> <<"symbol">>;
type_of(js_tdz) -> <<"undefined">>;
type_of(_) -> miss.

%% this module's own copy of a string typeof can give, or the string as it came
type_name(<<"undefined">>) -> <<"undefined">>;
type_name(<<"object">>) -> <<"object">>;
type_name(<<"boolean">>) -> <<"boolean">>;
type_name(<<"number">>) -> <<"number">>;
type_name(<<"string">>) -> <<"string">>;
type_name(<<"bigint">>) -> <<"bigint">>;
type_name(<<"symbol">>) -> <<"symbol">>;
type_name(<<"function">>) -> <<"function">>;
type_name(Other) -> Other.

%% §13.5.3
type_of(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case kind_tag(element(?SOBJECT_KIND, Cell)) of
                ?COMPILEDFN_TAG -> <<"function">>;
                ?BYTECODEFN_TAG -> <<"function">>;
                ?NATIVEFN_TAG -> <<"function">>;
                ?BOUNDFN_TAG -> <<"function">>;
                ?PROXYOBJ_TAG ->
                    case type_of(St, element(2, element(?SOBJECT_KIND, Cell))) of
                        <<"function">> -> <<"function">>;
                        _ -> <<"object">>
                    end;
                _ -> <<"object">>
            end;
        {?SCLOSURE_TAG, _, _, _, _} -> <<"function">>;
        {?SARRAY_TAG, _, _} -> <<"object">>;
        {?SARGUMENTS_TAG, _, _, _} -> <<"object">>;
        {?SGENERATOR_TAG, _, _} -> <<"object">>;
        {?SPROMISE_TAG, _, _, _} -> <<"object">>;
        {?STYPEDARRAY_TAG, _, _, _, _, _} -> <<"object">>;
        {?SBUFFER_TAG, _, _} -> <<"object">>;
        Cell when ?IS_SHAPED(Cell) -> <<"object">>;
        _ -> miss
    end;
type_of(_St, V) -> type_of(V).

kind_tag(Kind) when is_atom(Kind) -> Kind;
kind_tag(Kind) -> element(1, Kind).

cell_of(St, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        ?STORE_FREE_CELL -> miss;
        Cell -> Cell
    end;
cell_of(_, _) -> miss.

opened_cell_of(St, V) ->
    case cell_of(St, V) of
        miss -> miss;
        Cell -> arc_rt_store_ffi:opened(Cell)
    end.

%% §7.3.20 for plain arrays and unmapped arguments, holes miss
list_from_array_like(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, _} -> hole_free(arc_tree_array_ffi:to_list(Items));
        {?SARGUMENTS_TAG, Items, _, _} -> arc_tree_array_ffi:to_list(Items);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, {?ELEMS_DENSE, A}, _} -> dense_list(A, Len);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, 0}, _, _, _, _} -> [];
        _ -> miss
    end;
list_from_array_like(_, _) -> miss.

dense_list(A, Len) ->
    case arc_tree_array_ffi:size(A) of
        Len -> hole_free(arc_tree_array_ffi:to_list(A));
        Size when Size > Len, Len >= 0 ->
            hole_free(lists:sublist(arc_tree_array_ffi:to_list(A), Len));
        _ -> miss
    end.

hole_free(L) ->
    case lists:member(?ELEMS_HOLE, L) of
        true -> miss;
        false -> L
    end.

%% tdz box misses
box_get(St, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SBOX_TAG, js_tdz} -> miss;
        {?SBOX_TAG, V} -> V;
        _ -> miss
    end;
box_get(_, _) -> miss.

%% §13.10.2 + §7.3.22 when @@hasInstance is provably the intrinsic; proxies miss
instance_of(_, js_tdz, _) -> miss;
instance_of(St, V, CId) when ?IS_HANDLE(CId) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(CId, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, _, _}
          when element(1, Kind) =:= ?BYTECODEFN_TAG; element(1, Kind) =:= ?COMPILEDFN_TAG;
               element(1, Kind) =:= ?NATIVEFN_TAG ->
            FP = element(?BUILTINPAIR_PROTOTYPE,
                         element(?REALM_FUNCTION, element(?AGENT_REALM, St))),
            case ordinary_has_instance(Cells, Proto, Props, FP, ?MAX_PROTO_HOPS) of
                true when ?IS_HANDLE(V) ->
                    case Props of
                        #{?KEY_ID(?PROTOTYPE_KEY) := [PId | _]} when ?IS_HANDLE(PId) ->
                            chain_reaches(Cells, V, PId, ?MAX_PROTO_HOPS);
                        _ -> miss
                    end;
                true -> false;
                false -> miss
            end;
        _ -> miss
    end;
instance_of(_, _, _) -> miss.

%% whether what has Proto and Keys gets @@hasInstance from Function.prototype, FP
ordinary_has_instance(_, _, _, _, 0) -> false;
ordinary_has_instance(_, _, Keys, _, _) when is_map_key(?KEY_ID(?SYMBOL_HAS_INSTANCE), Keys) ->
    false;
ordinary_has_instance(_, ?NONE, _, _, _) -> true;
ordinary_has_instance(_, {?SOME, FP}, _, FP, _) -> true;
ordinary_has_instance(Cells, {?SOME, P}, _, FP, Fuel) ->
    case arena_get(P, Cells) of
        {?SOBJECT_TAG, Kind, _, _, _, _} when element(1, Kind) =:= ?PROXYOBJ_TAG -> false;
        {?SOBJECT_TAG, _, Proto, Props, _, _} ->
            ordinary_has_instance(Cells, Proto, Props, FP, Fuel - 1);
        Cell when ?IS_SHAPED(Cell) ->
            ordinary_has_instance(Cells, ?SHAPED_PROTO(Cell), ?OFFSETS(Cell), FP, Fuel - 1);
        Cell -> ordinary_has_instance(Cells, ?PROTO_OF(Cell), #{}, FP, Fuel - 1)
    end.

-compile({inline, [above_reaches/4]}).
%% §7.3.22 step 7
chain_reaches(_, _, _, 0) -> miss;
chain_reaches(Cells, VId, PId, Fuel) ->
    case arena_get(VId, Cells) of
        Cell when ?IS_SHAPED(Cell) -> above_reaches(Cells, ?SHAPED_PROTO(Cell), PId, Fuel);
        {?SOBJECT_TAG, Kind, _, _, _, _} when element(1, Kind) =:= ?PROXYOBJ_TAG -> miss;
        {?SOBJECT_TAG, _, Proto, _, _, _} -> above_reaches(Cells, Proto, PId, Fuel);
        Cell when element(1, Cell) =:= ?SARRAY_TAG;
                  element(1, Cell) =:= ?SCLOSURE_TAG;
                  element(1, Cell) =:= ?SARGUMENTS_TAG;
                  element(1, Cell) =:= ?SGENERATOR_TAG;
                  element(1, Cell) =:= ?SPROMISE_TAG;
                  element(1, Cell) =:= ?STYPEDARRAY_TAG;
                  element(1, Cell) =:= ?SBUFFER_TAG ->
            above_reaches(Cells, ?PROTO_OF(Cell), PId, Fuel);
        _ -> miss
    end.

above_reaches(_, ?NONE, _, _) -> false;
above_reaches(_, {?SOME, PId}, PId, _) -> true;
above_reaches(Cells, {?SOME, Next}, PId, Fuel) -> chain_reaches(Cells, Next, PId, Fuel - 1);
above_reaches(_, _, _, _) -> miss.
