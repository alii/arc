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
            table(?MAPOBJ_TAG, Proto, as_made(St, Proto, ?SET_KEY, {map_n, map_set})
                                      andalso arc_rt_collections_ffi:of_entries(St, From));
        _ -> arc_rt_store_ffi:cell_new(St, cell({?MAPOBJ_TAG, ?EMPTY}, Proto))
    end;
new(set_constructor, St, Args) ->
    Proto = ?REALM_SHARES(?REALMSHARED_SET_PROTO, element(?AGENT_REALM, St)),
    case Args of
        [From | _] when From =/= undefined, From =/= null ->
            table(?SETOBJ_TAG, Proto, as_made(St, Proto, ?ADD_KEY, {set_n, set_add})
                                      andalso arc_rt_collections_ffi:of_values(St, From));
        _ -> arc_rt_store_ffi:cell_new(St, cell({?SETOBJ_TAG, ?EMPTY}, Proto))
    end.

as_made(St, {?SOME, Proto}, Key, Token) ->
    arc_rt_iteration_ffi:engine_method(St, Proto, Key, Token) =/= ?NONE.

table(Tag, Proto, {?SOME, {Table, St}}) -> arc_rt_store_ffi:cell_new(St, cell({Tag, Table}, Proto));
table(_, _, _) -> miss.

cell(Kind, Proto) -> {?SOBJECT_TAG, Kind, Proto, #{}, ?ELEMS_NONE, true}.
