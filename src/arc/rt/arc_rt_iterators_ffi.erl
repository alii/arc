%% the iterators of arrays, maps, sets and strings, for programs that make them and call
%% their next. Each answers {done, value, agent}, or miss when it can run code or throw
-module(arc_rt_iterators_ffi).
-export([made/3, next/3]).

-include("arc_rt_layout.hrl").

%% §23.1.5.1, §24.1.5.1, §24.2.5.1 and §22.1.3.36 what the method Which gives
made(St, Which, This) when ?IS_HANDLE(This) ->
    case Which of
        array_prototype_values -> of_array(St, This, ?ARRAYITER_VALUES);
        array_prototype_keys -> of_array(St, This, ?ARRAYITER_KEYS);
        array_prototype_entries -> of_array(St, This, ?ARRAYITER_ENTRIES);
        map_entries -> of_table(St, This, ?MAPOBJ_TAG, ?MAPITER_ENTRIES);
        map_keys -> of_table(St, This, ?MAPOBJ_TAG, ?MAPITER_KEYS);
        map_values -> of_table(St, This, ?MAPOBJ_TAG, ?MAPITER_VALUES);
        set_values -> of_table(St, This, ?SETOBJ_TAG, ?SETITER_VALUES);
        set_entries -> of_table(St, This, ?SETOBJ_TAG, ?SETITER_ENTRIES);
        _ -> miss
    end;
made(St, string_prototype_symbol_iterator, This) when ?IS_STR(This) ->
    Text = arc_rt_js_string_ffi:text(This),
    iterator(St, ?REALM_STRING_ITER_PROTO, {?STRINGITERATOR_TAG, Text, 0});
made(_, _, _) -> miss.

of_array(St, This, Kind) ->
    iterator(St, ?REALM_ARRAY_ITER_PROTO, {?ARRAYITERATOR_TAG, This, 0, Kind}).

of_table(St, This, Tag, Kind) ->
    case arc_rt_arena_ffi:get(This, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?MAPOBJ_TAG, _}, _, _, _, _} when Tag =:= ?MAPOBJ_TAG ->
            iterator(St, ?REALM_MAP_ITER_PROTO, {?MAPITERATOR_TAG, This, 0, Kind});
        {?SOBJECT_TAG, {?SETOBJ_TAG, _}, _, _, _, _} when Tag =:= ?SETOBJ_TAG ->
            iterator(St, ?REALM_SET_ITER_PROTO, {?SETITERATOR_TAG, This, 0, Kind});
        _ -> miss
    end.

iterator(St, ProtoAt, Kind) ->
    Proto = {?SOME, element(ProtoAt, element(?AGENT_REALM, St))},
    done(arc_rt_store_ffi:cell_new(
           St, {?SOBJECT_TAG, Kind, Proto, #{}, ?ELEMS_NONE, true})).

%% §23.1.5.2.1, §24.1.5.2.1, §24.2.5.2.1 and §22.1.5.1.1 what the next that Token names gives
next(St, This, Token) when ?IS_HANDLE(This) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(This, Cells) of
        {?SOBJECT_TAG, Kind, _, _, _, _} = Cell ->
            case arc_rt_lang_ffi:iter_step_with(Token, Kind, St, Cells, This, Cell) of
                {advanced, Done, V, St1} -> result(St1, V, Done);
                {pair_advanced, K, V, St1} ->
                    {Pair, St2} = arc_rt_store_ffi:new_array(St1, [K, V]),
                    result(St2, Pair, false);
                _ -> miss
            end;
        _ -> miss
    end;
next(_, _, _) -> miss.

result(St, V, Done) -> done(arc_rt_store_ffi:new_iter_result(St, V, Done)).

done({V, St}) -> {done, V, St}.
