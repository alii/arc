%% A new Map or Set of the running realm's own class, where making it runs none of the
%% program's code
-module(arc_rt_new_table_ffi).
-export([new/3]).

-include("../arc_rt_layout.hrl").

-define(EMPTY, {?APPENDED_TAG, #{}, #{}, 0, 0, 0}).

%% {id, agent}, or miss
new(map_constructor, St, Args) ->
    Proto = ?REALM_SHARES(?REALMSHARED_MAP_PROTO, element(?AGENT_REALM, St)),
    case Args of
        [From | _] when From =/= undefined, From =/= null ->
            case as_made(St, Proto, ?SET_KEY, {map_n, map_set})
                 andalso arc_rt_iteration_ffi:entries(St, From) of
                {plain, Entries, St1} ->
                    table(St1, ?MAPOBJ_TAG, [{arc_rt_val_ffi:map_key(K), V} || {K, V} <- Entries],
                          Proto);
                _ -> miss
            end;
        _ -> arc_rt_store_ffi:cell_new(St, cell({?MAPOBJ_TAG, ?EMPTY}, Proto))
    end;
new(set_constructor, St, Args) ->
    Proto = ?REALM_SHARES(?REALMSHARED_SET_PROTO, element(?AGENT_REALM, St)),
    case Args of
        [From | _] when From =/= undefined, From =/= null ->
            case as_made(St, Proto, ?ADD_KEY, {set_n, set_add})
                 andalso arc_rt_iteration_ffi:values(St, From) of
                {plain, Values, St1} ->
                    table(St1, ?SETOBJ_TAG, [member(V) || V <- Values], Proto);
                _ -> miss
            end;
        _ -> arc_rt_store_ffi:cell_new(St, cell({?SETOBJ_TAG, ?EMPTY}, Proto))
    end.

%% §24.2.4.1 -0 goes in as 0
member(V) when is_float(V) -> {arc_rt_val_ffi:map_key(V), V + 0.0};
member(V) -> {arc_rt_val_ffi:map_key(V), V}.

as_made(St, {?SOME, Proto}, Key, Token) ->
    arc_rt_iteration_ffi:engine_method(St, Proto, Key, Token) =/= ?NONE.

table(St, Tag, Entries, Proto) ->
    arc_rt_store_ffi:cell_new(St, cell({Tag, arc_ordered_entries_ffi:from_list(Entries)}, Proto)).

cell(Kind, Proto) -> {?SOBJECT_TAG, Kind, Proto, #{}, ?ELEMS_NONE, true}.
