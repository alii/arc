%% whether an object has a property, or miss where asking could run code
-module(arc_rt_has_ffi).
-export([in/3, has_property/3, has_own/3]).

-include("arc_rt_layout.hrl").

-compile({inline, [birth_plain/2]}).

in(St, Key, Obj) ->
    case has_property(St, Key, Obj) of
        miss -> 'arc@rt@ops':in(St, Key, Obj);
        Has -> {Has, St}
    end.

%% §13.10.1 `in` over a plain chain, miss when anything exotic is on it
has_property(St, Key, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {_, _, _} = K ->
            case arc_rt_obj_ffi:has_named(St, Id, K) of
                miss -> target_has(St, Key, arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)));
                Has -> Has
            end;
        {?KEY_INDEX, Idx} ->
            Cells = element(?AGENT_CELLS, St),
            Cell = arc_rt_arena_ffi:get(Id, Cells),
            case owns_index(Cell, Idx) of
                false ->
                    case arc_rt_elements_ffi:chain_lacks_index(Cells, ?PROTO_OF(Cell), Idx,
                                                               ?MAX_PROTO_HOPS) of
                        true -> false;
                        false -> miss
                    end;
                miss -> target_has(St, Key, Cell);
                true -> true
            end;
        _ -> miss
    end;
has_property(_, _, _) -> miss.

%% §10.5.7 of a proxy whose handler leaves the question to the target
target_has(St, Key, {?SOBJECT_TAG, {?PROXYOBJ_TAG, Target, Handler, false}, _, _, _, _}) ->
    case arc_rt_proxy_ffi:trap(St, Handler, ?HAS_KEY) of
        none -> has_property(St, Key, Target);
        _ -> miss
    end;
target_has(_, _, _) -> miss.

%% true, false or miss
owns_index(Cell, _) when ?IS_SHAPED(Cell) -> false;
owns_index({?SARRAY_TAG, Items, _}, Idx) ->
    arc_tree_array_ffi:get_or_hole(Idx, Items) =/= ?ELEMS_HOLE;
owns_index({?SOBJECT_TAG, Kind, _, Props, Elems, _}, Idx)
  when ?IS_PLAIN_KIND(Kind); element(1, Kind) =:= ?ARRAYOBJ_TAG ->
    (Props =/= #{} andalso is_map_key(?INDEX_SLOT(Idx), Props))
        orelse arc_rt_elements_ffi:elem_has(Elems, Idx);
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
                {?SBUFFER_TAG, _, _} -> false;
                {?STYPEDARRAY_TAG, _, _, _, _, _} ->
                    case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
                        true -> false;
                        false -> miss
                    end;
                {?SOBJECT_TAG, Kind, _, Props, _, _} ->
                    case ?NAMED_KEY_IS_PLAIN(Kind, K) andalso Props of
                        false -> miss;
                        #{?KEY_ID(K) := [_ | _]} -> true;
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

birth_plain(Birth, K) ->
    ?LAZY_KEY_IS_PLAIN(Birth, K).
