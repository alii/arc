-module(arc_rt_arguments_ffi).
-export([new/4]).

-include("arc_rt_layout.hrl").

%% §10.4.4.6 and §10.4.4.7. Mapped is a list of the parameters' boxes, or anything
%% else for an object that doesn't follow its parameters
new(St, Args, Mapped, Callee) ->
    Realm = element(?AGENT_REALM, St),
    Cells = element(?AGENT_CELLS, St),
    Id = element(?AGENT_NEXT_ID, St),
    Length = length(Args),
    {Kind, CalleeProp} = case is_list(Mapped) of
        true ->
            {{?ARGUMENTSOBJ_TAG, Length, {?SOME, Mapped}},
             {?DATAPROPERTY_TAG, Callee, true, false, true, 1}};
        false ->
            Thrower = {?SOME, element(?REALM_THROW_TYPE_ERROR, Realm)},
            {{?ARGUMENTSOBJ_TAG, Length, ?NONE},
             {?ACCESSORPROPERTY_TAG, Thrower, Thrower, false, false, 1}}
    end,
    Props = #{?KEY_ID(?LENGTH_KEY) =>
                  {?KEY_TEXT(?LENGTH_KEY), {?DATAPROPERTY_TAG, Length, true, false, true, 0}},
              ?KEY_ID(?CALLEE_KEY) => {?KEY_TEXT(?CALLEE_KEY), CalleeProp}},
    Cell = {?SOBJECT_TAG, Kind, ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, Realm), Props,
            iterator(Cells, element(?REALM_ARRAY, Realm)),
            {?ELEMS_DENSE, arc_tree_array_ffi:from_list(Args)}, true},
    {{?HANDLE_TAG, Id}, ?ALLOC_CELL(St, Cells, Id, Cell)}.

%% an array's, as it is now
iterator(Cells, {?BUILTINPAIR_TAG, {?HANDLE_TAG, ArrayProto}, _}) ->
    Symbols = element(?SOBJECT_SYMBOL_PROPS, arc_rt_arena_ffi:get(ArrayProto, Cells)),
    case lists:keyfind(?SYMBOL_ITERATOR, 1, Symbols) of
        false -> [];
        Entry -> [Entry]
    end.
