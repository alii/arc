%% interpreter kernels; exports may answer miss when anything observable is needed
-module(arc_interp_ffi).
-export([for_in_list/1,
         type_of/2, type_name/1,
         box_get/2, cell_of/2, opened_cell_of/2, list_from_array_like/2, instance_of/3]).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").

%% §13.5.3 primitives only, objects miss
type_of(undefined) -> <<"undefined">>;
type_of(null) -> <<"object">>;
type_of(B) when is_boolean(B) -> <<"boolean">>;
type_of(N) when is_number(N) -> <<"number">>;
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

%% proxy misses, §10.5.14
type_of(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case kind_tag(element(?SOBJECT_KIND, Cell)) of
                ?COMPILEDFN_TAG -> <<"function">>;
                ?BYTECODEFN_TAG -> <<"function">>;
                ?NATIVEFN_TAG -> <<"function">>;
                ?BOUNDFN_TAG -> <<"function">>;
                ?PROXYOBJ_TAG -> miss;
                _ -> <<"object">>
            end;
        {?SARRAY_TAG, _, _} -> <<"object">>;
        {?SPROMISE_TAG, _, _, _} -> <<"object">>;
        Cell when ?IS_SHAPED(Cell) -> <<"object">>;
        _ -> miss
    end;
type_of(_St, V) -> type_of(V).

kind_tag(Kind) when is_atom(Kind) -> Kind;
kind_tag(Kind) -> element(1, Kind).

cell_of(St, {?HANDLE_TAG, Id}) ->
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
list_from_array_like(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, _} -> hole_free(arc_tree_array_ffi:to_list(Items));
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, {?ELEMS_DENSE, A}, _}
          when map_size(Props) =:= 0 ->
            dense_list(A, Len);
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, Mapped}, _, Props,
         {?ELEMS_DENSE, A}, _}
          when map_size(Props) =:= 2, (Mapped =:= ?NONE orelse Mapped =:= {?SOME, []}) ->
            case Props of
                #{?KEY_ID(?LENGTH_KEY) := {_, Prop}}
                  when element(1, Prop) =:= ?DATAPROPERTY_TAG,
                       is_integer(element(?DATAPROPERTY_VALUE, Prop)),
                       is_map_key(?KEY_ID(?CALLEE_KEY), Props) ->
                    dense_list(A, element(?DATAPROPERTY_VALUE, Prop));
                _ -> miss
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, 0}, _, Props, _, _}
          when map_size(Props) =:= 0 ->
            [];
        _ -> miss
    end;
list_from_array_like(_, _) -> miss.

dense_list(A, Len) ->
    case arc_tree_array_ffi:size(A) of
        Len -> hole_free(arc_tree_array_ffi:to_list(A));
        Size when Size > Len ->
            hole_free(lists:sublist(arc_tree_array_ffi:to_list(A), Len));
        _ -> miss
    end.

hole_free(L) ->
    case lists:member(?ELEMS_HOLE, L) of
        true -> miss;
        false -> L
    end.

%% tdz box misses
box_get(St, {?HANDLE_TAG, Id}) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SBOX_TAG, js_tdz} -> miss;
        {?SBOX_TAG, V} -> V;
        _ -> miss
    end;
box_get(_, _) -> miss.

%% §13.10.2 + §7.3.22 when @@hasInstance is provably the intrinsic; proxies miss
instance_of(_, js_tdz, _) -> miss;
instance_of(St, V, {?HANDLE_TAG, CId}) ->
    Cells = element(?AGENT_CELLS, St),
    {?HANDLE_TAG, FP} =
        element(?BUILTINPAIR_PROTOTYPE,
                element(?REALM_FUNCTION, element(?AGENT_REALM, St))),
    case arc_rt_arena_ffi:get(CId, Cells) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            Kind = kind_tag(element(?SOBJECT_KIND, Cell)),
            case
                (Kind =:= ?BYTECODEFN_TAG orelse Kind =:= ?COMPILEDFN_TAG
                 orelse Kind =:= ?NATIVEFN_TAG)
                andalso ordinary_has_instance(Cells, Cell, FP, ?MAX_PROTO_HOPS)
            of
                false -> miss;
                true ->
                    case V of
                        {?HANDLE_TAG, VId} ->
                            case element(?SOBJECT_PROPS, Cell) of
                                #{?KEY_ID(?PROTOTYPE_KEY) := {_, Prop}}
                                  when element(1, Prop) =:= ?DATAPROPERTY_TAG ->
                                    case element(?DATAPROPERTY_VALUE, Prop) of
                                        {?HANDLE_TAG, PId} ->
                                            chain_reaches(Cells, VId, PId,
                                                          ?MAX_PROTO_HOPS);
                                        _ -> miss
                                    end;
                                _ -> miss
                            end;
                        _ -> false
                    end
            end;
        _ -> miss
    end;
instance_of(_, _, _) -> miss.

ordinary_has_instance(_, _, _, 0) -> false;
ordinary_has_instance(Cells, Cell, FP, Fuel) ->
    Keys = case element(1, Cell) of
        ?SOBJECT_TAG -> element(?SOBJECT_PROPS, Cell);
        {_, Offs} -> Offs;
        ?SARRAY_TAG -> #{};
        ?SPROMISE_TAG -> #{}
    end,
    (not is_map_key(?KEY_ID(?SYMBOL_HAS_INSTANCE), Keys))
        andalso case ?PROTO_OF(Cell) of
                    ?NONE -> true;
                    {?SOME, {?HANDLE_TAG, FP}} -> true;
                    {?SOME, {?HANDLE_TAG, P}} -> plain_above(Cells, P, FP, Fuel - 1);
                    _ -> false
                end.

plain_above(Cells, P, FP, Fuel) ->
    Cell = arc_rt_arena_ffi:get(P, Cells),
    (element(1, Cell) =/= ?SOBJECT_TAG
     orelse kind_tag(element(?SOBJECT_KIND, Cell)) =/= ?PROXYOBJ_TAG)
        andalso ordinary_has_instance(Cells, Cell, FP, Fuel).

%% §7.3.22 step 7
chain_reaches(_, _, _, 0) -> miss;
chain_reaches(Cells, VId, PId, Fuel) ->
    case arc_rt_arena_ffi:get(VId, Cells) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG;
                  ?IS_SHAPED(Cell);
                  element(1, Cell) =:= ?SARRAY_TAG;
                  element(1, Cell) =:= ?SPROMISE_TAG ->
            case element(1, Cell) =:= ?SOBJECT_TAG
                 andalso kind_tag(element(?SOBJECT_KIND, Cell)) =:= ?PROXYOBJ_TAG of
                true -> miss;
                false ->
                    case ?PROTO_OF(Cell) of
                        ?NONE -> false;
                        {?SOME, {?HANDLE_TAG, PId}} -> true;
                        {?SOME, {?HANDLE_TAG, Next}} ->
                            chain_reaches(Cells, Next, PId, Fuel - 1);
                        _ -> miss
                    end
            end;
        _ -> miss
    end.

for_in_list(Keys) -> {for_in, Keys}.
