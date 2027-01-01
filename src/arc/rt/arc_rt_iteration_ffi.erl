%% whether iterating a plain array, map, set or string can be observed. Nobody can
%% tell while its iterator method, the iterator's next and the lack of a return
%% method are all as the realm made them, which takes ten lookups to prove. So what
%% was proved is kept in the agent's callees, until a write to one of the prototypes
%% that the iterator has
%%
%% ?CALLEES_ITERATION is how many times that has happened, or
%%   {that number, the realm's id, what is known of each way to iterate}
%% where each is none or {prototype of what is iterated, what it had there, next}
-module(arc_rt_iteration_ffi).
-export([start/2, start_view/3, of_array/2, learn/2]).

-include("arc_rt_layout.hrl").

%% the ways to iterate, by their places in that tuple
-define(ARRAY, 3).
-define(MAP, 4).
-define(SET, 5).
-define(STRING, 6).
-define(ARRAY_KEYS, 7).
-define(ARRAY_VALUES, 8).
-define(ARRAY_ENTRIES, 9).
-define(MAP_KEYS, 10).
-define(MAP_VALUES, 11).
-define(MAP_ENTRIES, 12).
-define(SET_VALUES, 13).
-define(SET_ENTRIES, 14).
-define(SET_KEYS, 15).
-define(NOTHING_KNOWN(Times, RealmId),
        {Times, RealmId, none, none, none, none, none, none, none, none, none, none, none, none, none}).
%% a program that keeps writing there is better off proving it each time
-define(MAX_TIMES, 20).

%% the record that for-of over V goes by, or miss. {learned, record, lesson} when
%% it took proving, which learn/2 saves the next time
start(St, {?HANDLE_TAG, Id} = V) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {Tag, _}, Proto, _, [], _, _} ->
            case Tag of
                ?ARRAYOBJ_TAG -> record(by_itself(St, ?ARRAY, Proto), V, ?VIEW_VALUES);
                ?MAPOBJ_TAG -> record(by_itself(St, ?MAP, Proto), V, ?VIEW_ENTRIES);
                ?SETOBJ_TAG -> record(by_itself(St, ?SET, Proto), V, ?VIEW_VALUES);
                _ -> miss
            end;
        _ -> miss
    end;
start(St, S) when ?IS_STR(S) ->
    Pair = element(?REALM_STRING, element(?AGENT_REALM, St)),
    Proto = {?SOME, element(?BUILTINPAIR_PROTOTYPE, Pair)},
    record(by_itself(St, ?STRING, Proto), S, ?VIEW_VALUES);
start(_, _) -> miss.

%% the same for V.keys(), V.values() or V.entries(), when neither the call nor
%% GetIterator on its result can be observed
start_view(St, {?HANDLE_TAG, Id} = V, View) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {Tag, _}, Proto, Props, _, _, _} ->
            case view_way(Tag, View) of
                miss -> miss;
                Way ->
                    Key = ?KEY_ID(method(Way)),
                    case Props of
                        #{Key := _} -> miss;
                        _ when Way =:= ?SET_KEYS ->
                            record(by_itself(St, Way, Proto), V, ?VIEW_VALUES);
                        _ -> record(by_itself(St, Way, Proto), V, View)
                    end
            end;
        _ -> miss
    end;
start_view(_, _, _) -> miss.

%% true when neither iterating an array with this prototype nor stopping early can
%% be observed, or a lesson when it took proving
of_array(St, {?SOME, {?HANDLE_TAG, P}} = Proto) ->
    Known = element(?CALLEES_ITERATION, element(?AGENT_CALLEES, St)),
    if
        is_tuple(Known),
        element(2, Known) =:= element(?REALM_ID, element(?AGENT_REALM, St)) ->
            case element(?ARRAY, Known) of
                {P, Syms, _} ->
                    case arc_rt_arena_ffi:get(P, element(?AGENT_CELLS, St)) of
                        {?SOBJECT_TAG, _, _, _, Syms, _, _} -> true;
                        _ -> prove_of_array(St, Proto)
                    end;
                _ -> prove_of_array(St, Proto)
            end;
        true -> prove_of_array(St, Proto)
    end;
of_array(_, ?NONE) -> false.

prove_of_array(St, Proto) ->
    case by_itself(St, ?ARRAY, Proto) of
        {?HANDLE_TAG, _} -> true;
        {lesson, _, _} = Lesson -> Lesson;
        _ -> false
    end.

record({?HANDLE_TAG, _} = Next, V, View) -> {?ARC_ITER, V, 0, Next, View};
record({lesson, _, {_, _, Next}} = Lesson, V, View) ->
    {learned, {?ARC_ITER, V, 0, Next, View}, Lesson};
record({has_return, Next}, V, View) -> {?ARC_ITER, V, 0, Next, View};
record(miss, _, _) -> miss.

view_way(?ARRAYOBJ_TAG, ?VIEW_KEYS) -> ?ARRAY_KEYS;
view_way(?ARRAYOBJ_TAG, ?VIEW_VALUES) -> ?ARRAY_VALUES;
view_way(?ARRAYOBJ_TAG, ?VIEW_ENTRIES) -> ?ARRAY_ENTRIES;
view_way(?MAPOBJ_TAG, ?VIEW_KEYS) -> ?MAP_KEYS;
view_way(?MAPOBJ_TAG, ?VIEW_VALUES) -> ?MAP_VALUES;
view_way(?MAPOBJ_TAG, ?VIEW_ENTRIES) -> ?MAP_ENTRIES;
view_way(?SETOBJ_TAG, ?VIEW_KEYS) -> ?SET_KEYS;
view_way(?SETOBJ_TAG, ?VIEW_VALUES) -> ?SET_VALUES;
view_way(?SETOBJ_TAG, ?VIEW_ENTRIES) -> ?SET_ENTRIES;
view_way(_, _) -> miss.

%% next, with nothing to observe; or {lesson, way, what to keep} when that took
%% proving, {has_return, next} when only stopping early can be observed, or miss
by_itself(St, Way, {?SOME, {?HANDLE_TAG, P}}) ->
    Cells = element(?AGENT_CELLS, St),
    Realm = element(?AGENT_REALM, St),
    Known = element(?CALLEES_ITERATION, element(?AGENT_CALLEES, St)),
    if
        is_tuple(Known), element(2, Known) =:= element(?REALM_ID, Realm) ->
            case element(Way, Known) of
                {P, There, Next} ->
                    case there(Way, arc_rt_arena_ffi:get(P, Cells)) of
                        There -> Next;
                        _ -> prove(Cells, Realm, Way, P)
                    end;
                _ -> prove(Cells, Realm, Way, P)
            end;
        true -> prove(Cells, Realm, Way, P)
    end;
by_itself(_, _, ?NONE) -> miss.

%% what its iterator method is found in, or for a view the method
there(Way, {?SOBJECT_TAG, _, _, _, Syms, _, _}) when Way =< ?STRING -> Syms;
there(Way, {?SOBJECT_TAG, _, _, Props, _, _, _}) ->
    Key = ?KEY_ID(method(Way)),
    case Props of
        #{Key := {_, Prop}} -> value(Prop);
        _ -> none
    end;
there(_, _) -> [].

value(Prop) when element(1, Prop) =:= ?DATAPROPERTY_TAG -> element(?DATAPROPERTY_VALUE, Prop);
value(_) -> none.

symbol_iterator(Syms) ->
    case lists:keyfind(?SYMBOL_ITERATOR, 1, Syms) of
        {_, Prop} -> value(Prop);
        false -> none
    end.

prove(Cells, Realm, Way, P) ->
    {Class, IterProto, MethodToken, NextToken} = made_as(Way),
    case element(?BUILTINPAIR_PROTOTYPE, element(Class, Realm)) of
        {?HANDLE_TAG, P} ->
            {?HANDLE_TAG, I} = Iter = element(IterProto, Realm),
            There = there(Way, arc_rt_arena_ffi:get(P, Cells)),
            Method = if Way =< ?STRING -> symbol_iterator(There); true -> There end,
            case arc_rt_arena_ffi:get(I, Cells) of
                {?SOBJECT_TAG, _, Above, #{?KEY_ID(?NEXT_KEY) := {_, Prop}}, Syms, _, _} ->
                    Next = value(Prop),
                    case token_of(Cells, Method) =:= MethodToken
                         andalso token_of(Cells, Next) =:= NextToken
                         andalso (Way =< ?STRING
                                  orelse iterates_itself(Cells, Realm, Above, Syms))
                         andalso lacks_return(Cells, {?SOME, Iter}) of
                        false -> miss;
                        true -> {lesson, Way, {P, There, Next}};
                        returns -> {has_return, Next}
                    end;
                _ -> miss
            end;
        _ -> miss
    end.

%% a view is an iterator, whose own @@iterator for-of calls
iterates_itself(Cells, Realm, Above, Syms) ->
    {?HANDLE_TAG, Base} = element(?REALM_ITERATOR_PROTO, Realm),
    Above =:= {?SOME, {?HANDLE_TAG, Base}}
        andalso not lists:keymember(?SYMBOL_ITERATOR, 1, Syms)
        andalso begin
            {?SOBJECT_TAG, _, _, _, BaseSyms, _, _} = arc_rt_arena_ffi:get(Base, Cells),
            token_of(Cells, symbol_iterator(BaseSyms)) =:= ?TOKEN_RETURN_THIS
        end.

token_of(Cells, {?HANDLE_TAG, Id}) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    ?NATIVE_TOKEN(Cell);
token_of(_, _) -> none.

%% §7.4.11 has no return method to call
lacks_return(_, ?NONE) -> true;
lacks_return(Cells, {?SOME, {?HANDLE_TAG, Id}}) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, _, _, _}
          when ?IS_PLAIN_KIND(Kind), not is_map_key(?KEY_ID(?RETURN_KEY), Props) ->
            lacks_return(Cells, Proto);
        _ -> returns
    end.

method(Way) when Way =:= ?ARRAY_KEYS; Way =:= ?MAP_KEYS; Way =:= ?SET_KEYS -> ?KEYS_KEY;
method(Way) when Way =:= ?ARRAY_VALUES; Way =:= ?MAP_VALUES; Way =:= ?SET_VALUES -> ?VALUES_KEY;
method(_) -> ?ENTRIES_KEY.

%% {class, iterator prototype, the method, next}
made_as(?ARRAY) -> of_arrays(?TOKEN_ARRAY_VALUES);
made_as(?ARRAY_KEYS) -> of_arrays(?TOKEN_ARRAY_KEYS);
made_as(?ARRAY_VALUES) -> of_arrays(?TOKEN_ARRAY_VALUES);
made_as(?ARRAY_ENTRIES) -> of_arrays(?TOKEN_ARRAY_ENTRIES);
made_as(?MAP) -> of_maps(?TOKEN_MAP_ENTRIES);
made_as(?MAP_KEYS) -> of_maps(?TOKEN_MAP_KEYS);
made_as(?MAP_VALUES) -> of_maps(?TOKEN_MAP_VALUES);
made_as(?MAP_ENTRIES) -> of_maps(?TOKEN_MAP_ENTRIES);
made_as(?SET) -> of_sets(?TOKEN_SET_VALUES);
made_as(?SET_VALUES) -> of_sets(?TOKEN_SET_VALUES);
%% Set.prototype.keys is the values function
made_as(?SET_KEYS) -> of_sets(?TOKEN_SET_VALUES);
made_as(?SET_ENTRIES) -> of_sets(?TOKEN_SET_ENTRIES);
made_as(?STRING) ->
    {?REALM_STRING, ?REALM_STRING_ITER_PROTO, ?TOKEN_STRING_ITER, ?TOKEN_STRING_ITER_NEXT}.

of_arrays(Method) ->
    {?REALM_ARRAY, ?REALM_ARRAY_ITER_PROTO, Method, ?TOKEN_ARRAY_ITER_NEXT}.
of_maps(Method) -> {?REALM_MAP, ?REALM_MAP_ITER_PROTO, Method, ?TOKEN_MAP_ITER_NEXT}.
of_sets(Method) -> {?REALM_SET, ?REALM_SET_ITER_PROTO, Method, ?TOKEN_SET_ITER_NEXT}.

%% the agent with the lesson kept. Another realm's stay, and take proving here
learn(St, {lesson, Way, Entry}) ->
    Realm = element(?AGENT_REALM, St),
    RealmId = element(?REALM_ID, Realm),
    Known = case element(?CALLEES_ITERATION, element(?AGENT_CALLEES, St)) of
        Times when is_integer(Times), Times < ?MAX_TIMES -> ?NOTHING_KNOWN(Times, RealmId);
        K when is_tuple(K), element(2, K) =:= RealmId -> K;
        _ -> full
    end,
    case Known of
        full -> St;
        _ ->
            {_, IterProto, _, _} = made_as(Way),
            Protos = chain(element(?AGENT_CELLS, St), {?SOME, element(IterProto, Realm)}),
            St1 = lists:foldl(fun arc_rt_store_ffi:watched/2, St, Protos),
            Callees = setelement(?CALLEES_ITERATION, element(?AGENT_CALLEES, St1),
                                 setelement(Way, Known, Entry)),
            setelement(?AGENT_CALLEES, St1, arc_rt_callees_ffi:iterating(Protos, Callees))
    end.

chain(_, ?NONE) -> [];
chain(Cells, {?SOME, {?HANDLE_TAG, Id}}) ->
    [Id | chain(Cells, element(?SOBJECT_PROTO, arc_rt_arena_ffi:get(Id, Cells)))].
