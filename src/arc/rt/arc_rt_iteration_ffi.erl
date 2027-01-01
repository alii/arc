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
-export([start/2, returns_as_made/2, start_view/3, of_array/2, learn/2, spread/2, values/2,
         entries/2, engine_method/4]).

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
-define(GENERATOR, 16).
-define(TYPED_ARRAY, 17).
-define(NOTHING_KNOWN(Times, RealmId),
        {Times, RealmId, none, none, none, none, none, none, none, none, none, none, none, none, none,
         none, none}).
-define(BY_SYMBOL(Way), (Way =< ?STRING orelse Way =:= ?TYPED_ARRAY)).
%% a program that keeps writing there is better off proving it each time
-define(MAX_TIMES, 20).
%% an array with no more than this may be all holes
-define(MANY_SLOTS, 100000).

%% the record that for-of over V goes by, or miss. {learned, record, lesson} when
%% it took proving, which learn/2 saves the next time
start(St, {?HANDLE_TAG, Id} = V) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {Tag, _}, Proto, Props, [], _, _} ->
            case Tag of
                ?ARRAYOBJ_TAG -> record(by_itself(St, ?ARRAY, Proto), V, ?VIEW_VALUES);
                ?MAPOBJ_TAG -> record(by_itself(St, ?MAP, Proto), V, ?VIEW_ENTRIES);
                ?SETOBJ_TAG -> record(by_itself(St, ?SET, Proto), V, ?VIEW_VALUES);
                ?GENERATOROBJ_TAG -> start_generator(St, V, Proto, Props);
                _ -> miss
            end;
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, _, _, _} = Array, Proto, _, [], _, _} ->
            record(typed(St, Array, Proto), V, ?VIEW_VALUES);
        _ -> miss
    end;
start(St, S) when ?IS_STR(S) ->
    Pair = element(?REALM_STRING, element(?AGENT_REALM, St)),
    Proto = {?SOME, element(?BUILTINPAIR_PROTOTYPE, Pair)},
    record(by_itself(St, ?STRING, Proto), S, ?VIEW_VALUES);
%% from start_view
start(_, {?ARC_ITER, _, _, _, _} = Record) -> Record;
start(_, _) -> miss.

%% a generator is its own iterator, and stopping early calls its return method
start_generator(St, V, {?SOME, {?HANDLE_TAG, P}}, Props)
  when not is_map_key(?KEY_ID(?NEXT_KEY), Props) ->
    case arc_rt_arena_ffi:get(P, element(?AGENT_CELLS, St)) of
        {?SSHAPEDOBJECT_TAG, _, Above, _, Offs} when not is_map_key(?KEY_ID(?NEXT_KEY), Offs) ->
            case by_itself(St, ?GENERATOR, Above) of
                miss -> miss;
                {lesson, _, {_, _, Next}} = Lesson ->
                    {learned, {?ITERATORRECORD_TAG, V, Next}, Lesson};
                Next -> {?ITERATORRECORD_TAG, V, Next}
            end;
        _ -> miss
    end;
start_generator(_, _, _, _) -> miss.

%% by_itself/3 for a typed array, whose iterator method is two prototypes up
typed(St, Array, {?SOME, {?HANDLE_TAG, P}}) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_buffer_ffi:is_in_bounds(Cells, Array) andalso arc_rt_arena_ffi:get(P, Cells) of
        {?SOBJECT_TAG, _, Above, _, [], _, _} -> by_itself(St, ?TYPED_ARRAY, Above);
        _ -> miss
    end;
typed(_, _, ?NONE) -> miss.

%% whether what stops a generator with the prototype Proto early is the return method
%% that they all have
returns_as_made(Cells, {?HANDLE_TAG, Proto}) ->
    case arc_rt_arena_ffi:get(Proto, Cells) of
        {?SSHAPEDOBJECT_TAG, _, {?SOME, {?HANDLE_TAG, P}}, _, Offs}
          when not is_map_key(?KEY_ID(?RETURN_KEY), Offs) ->
            case arc_rt_arena_ffi:get(P, Cells) of
                {?SOBJECT_TAG, _, _, #{?KEY_ID(?RETURN_KEY) := {_, Return}}, _, _, _} ->
                    token_of(Cells, value(Return)) =:= ?TOKEN_GENERATOR_RETURN;
                _ -> false
            end;
        _ -> false
    end.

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

%% all that ...V gives, or what the iterator V, which a loop has gone part of the way with,
%% has yet to give: {spread, items of an array without holes} for whoever can share them,
%% or else a list. {changed, that, agent} when it isn't the same agent any more.
%% observable when it takes calling next to know
spread(St, {?HANDLE_TAG, Id} = V) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, [], Els, _} when Props =:= #{} ->
            shared(St, Els, Len, Proto, by_itself(St, ?ARRAY, Proto));
        _ -> changed(values(St, V))
    end;
spread(St, {?ARC_ITER, {?HANDLE_TAG, Id}, From, _, View}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _, _} when View =:= ?VIEW_KEYS ->
            if From < Len -> lists:seq(From, Len - 1); true -> [] end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, _, Els, _}
          when Props =:= #{}, View =:= ?VIEW_VALUES, From =:= 0 ->
            shared(St, Els, Len, Proto, known);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, _, Els, _} when Props =:= #{} ->
            case slots(St, Els, Len, Proto) of
                miss -> observable;
                All ->
                    Left = lists:nthtail(min(From, Len), All),
                    case View of
                        ?VIEW_VALUES -> Left;
                        ?VIEW_ENTRIES ->
                            Keys = lists:seq(From, From + length(Left) - 1),
                            changed(pairs(lists:zip(Keys, Left), St))
                    end
            end;
        {?SOBJECT_TAG, {Tag, Table}, _, _, _, _, _} when Tag =:= ?MAPOBJ_TAG; Tag =:= ?SETOBJ_TAG ->
            Entries = live(Table, From),
            case View of
                ?VIEW_VALUES -> [X || {_, X} <- Entries];
                ?VIEW_KEYS -> [arc_rt_val_ffi:map_key_value(K) || {K, _} <- Entries];
                ?VIEW_ENTRIES when Tag =:= ?SETOBJ_TAG ->
                    changed(pairs([{X, X} || {_, X} <- Entries], St));
                ?VIEW_ENTRIES -> changed(pairs(Entries, St))
            end;
        _ -> observable
    end;
spread(St, V) -> changed(values(St, V)).

changed({plain, Values, St}) -> {changed, Values, St};
changed(observable) -> observable.

shared(_, _, _, _, miss) -> observable;
shared(St, Els, Len, Proto, Lesson) ->
    Values = case Els of
        {?ELEMS_DENSE, Items} ->
            case arc_tree_array_ffi:size(Items) =:= Len andalso arc_tree_array_ffi:is_whole(Items) of
                true -> {spread, Items};
                false -> slots(St, Els, Len, Proto)
            end;
        _ -> slots(St, Els, Len, Proto)
    end,
    case Lesson of
        _ when Values =:= miss -> observable;
        {lesson, _, _} -> {changed, Values, learn(St, Lesson)};
        _ -> Values
    end.

%% {plain, every value that iterating V gives, agent}, or observable
values(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, Kind, Proto, Props, [], Els, _} = Cell ->
            case Kind of
                {?ARRAYOBJ_TAG, Len} when Props =:= #{} ->
                    case known(St, ?ARRAY, Proto) of
                        miss -> observable;
                        St1 -> plain(slots(St1, Els, Len, Proto), St1)
                    end;
                {?SETOBJ_TAG, Table} ->
                    case known(St, ?SET, Proto) of
                        miss -> observable;
                        St1 -> {plain, [V || {_, V} <- live(Table, 0)], St1}
                    end;
                {?MAPOBJ_TAG, Table} ->
                    case known(St, ?MAP, Proto) of
                        miss -> observable;
                        St1 -> pairs(live(Table, 0), St1)
                    end;
                {Tag, _, _, _} when Props =:= #{}, Tag =:= ?MAPITERATOR_TAG;
                                    Props =:= #{}, Tag =:= ?SETITERATOR_TAG ->
                    rest(St, Id, Cell);
                {?TYPEDARRAYOBJ_TAG, _, _, _, _} ->
                    case typed(St, Kind, Proto) of
                        miss -> observable;
                        Lesson ->
                            Cells = element(?AGENT_CELLS, St),
                            plain(arc_rt_buffer_ffi:elements_from(Cells, Kind, 0),
                                  learnt(St, Lesson))
                    end;
                _ -> observable
            end;
        %% it has an iterator method, a length and a callee of its own
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, Mapped}, Proto,
         #{?KEY_ID(?LENGTH_KEY) := {_, LengthProp}, ?KEY_ID(?CALLEE_KEY) := _} = Props,
         [{?SYMBOL_ITERATOR, Prop}], Els, _}
          when map_size(Props) =:= 2, (Mapped =:= ?NONE orelse Mapped =:= {?SOME, []}) ->
            Arrays = ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)),
            {?SOME, {?HANDLE_TAG, P}} = Arrays,
            OfArrays = arc_rt_arena_ffi:get(P, element(?AGENT_CELLS, St)),
            case value(Prop) =:= symbol_iterator(there(?ARRAY, OfArrays))
                 andalso known(St, ?ARRAY, Arrays) of
                St1 when is_tuple(St1) ->
                    case value(LengthProp) of
                        Len when is_integer(Len), Len >= 0 -> plain(slots(St1, Els, Len, Proto), St1);
                        _ -> observable
                    end;
                _ -> observable
            end;
        _ -> observable
    end;
values(St, S) when ?IS_STR(S) ->
    Pair = element(?REALM_STRING, element(?AGENT_REALM, St)),
    case known(St, ?STRING, {?SOME, element(?BUILTINPAIR_PROTOTYPE, Pair)}) of
        miss -> observable;
        St1 -> {plain, arc_rt_js_string_ffi:chars(S), St1}
    end;
values(_, _) -> observable.

%% the same when every value is an array that starts with a key and a value
entries(St, V) ->
    case values_or_table(St, V) of
        {table, Table, St1} ->
            {plain, [{arc_rt_val_ffi:map_key_value(K), X} || {K, X} <- live(Table, 0)], St1};
        {plain, Arrays, St1} -> plain(firsts(Arrays, element(?AGENT_CELLS, St1)), St1);
        observable -> observable
    end.

values_or_table(St, {?HANDLE_TAG, Id} = V) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?MAPOBJ_TAG, Table}, Proto, _, [], _, _} ->
            case known(St, ?MAP, Proto) of
                miss -> observable;
                St1 -> {table, Table, St1}
            end;
        _ -> values(St, V)
    end;
values_or_table(_, _) -> observable.

firsts([{?HANDLE_TAG, Id} | Arrays], Cells) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _} when Len >= 2, Props =:= #{} ->
            case {?ELEM_AT(Els, 0), ?ELEM_AT(Els, 1)} of
                {K, V} when K =:= ?ELEMS_HOLE; V =:= ?ELEMS_HOLE -> miss;
                Entry ->
                    case firsts(Arrays, Cells) of
                        miss -> miss;
                        Entries -> [Entry | Entries]
                    end
            end;
        _ -> miss
    end;
firsts([], _) -> [];
firsts(_, _) -> miss.

%% what an iterator of a map or a set has yet to give, which leaves it done
rest(St, Id, {?SOBJECT_TAG, {Tag, {?HANDLE_TAG, Of}, From, Kind}, Proto, _, _, _, _} = Cell) ->
    {Way, Class, IterProto} = case Tag of
        ?MAPITERATOR_TAG -> {?MAP_ENTRIES, ?REALM_MAP, ?REALM_MAP_ITER_PROTO};
        ?SETITERATOR_TAG -> {?SET_ENTRIES, ?REALM_SET, ?REALM_SET_ITER_PROTO}
    end,
    Realm = element(?AGENT_REALM, St),
    case Proto =:= {?SOME, element(IterProto, Realm)}
         andalso known(St, Way, {?SOME, element(?BUILTINPAIR_PROTOTYPE, element(Class, Realm))}) of
        St1 when is_tuple(St1) ->
            Entries = case arc_rt_arena_ffi:get(Of, element(?AGENT_CELLS, St)) of
                {?SOBJECT_TAG, {_, Table}, _, _, _, _, _} when From >= 0 -> live(Table, From);
                _ -> []
            end,
            St2 = arc_rt_store_ffi:cell_set(
                St1, {?HANDLE_TAG, Id},
                setelement(?SOBJECT_KIND, Cell, {Tag, {?HANDLE_TAG, Of}, -1, Kind})),
            case Kind of
                ?MAPITER_KEYS ->
                    {plain, [arc_rt_val_ffi:map_key_value(K) || {K, _} <- Entries], St2};
                _ when Kind =:= ?MAPITER_VALUES; Kind =:= ?SETITER_VALUES ->
                    {plain, [V || {_, V} <- Entries], St2};
                _ when Tag =:= ?SETITERATOR_TAG -> pairs([{V, V} || {_, V} <- Entries], St2);
                _ -> pairs(Entries, St2)
            end;
        _ -> observable
    end.

pairs(Entries, St) ->
    {Arrays, St1} = lists:mapfoldl(
        fun({K, V}, S) -> 'arc@rt@obj':new_array(S, [arc_rt_val_ffi:map_key_value(K), V]) end,
        St, Entries),
    {plain, Arrays, St1}.

live(Table, From) -> arc_ordered_entries_ffi:to_list(Table, From).

plain(miss, _) -> observable;
plain(Values, St) -> {plain, Values, St}.

%% when going through all of it can't be observed, the agent, which knows that now
known(St, Way, Proto) ->
    case by_itself(St, Way, Proto) of
        miss -> miss;
        Lesson -> learnt(St, Lesson)
    end.

learnt(St, {lesson, _, _} = Lesson) -> learn(St, Lesson);
learnt(St, _) -> St.

%% the values of an array, where a hole is as good as undefined unless something it
%% inherits from has an index, or miss
slots(St, Els, Len, Proto) ->
    case dense_list(Els, Len) of
        miss when Len =< ?MANY_SLOTS ->
            filled(St, [?ELEM_AT(Els, I) || I <- lists:seq(0, Len - 1)], Len, Proto);
        L -> L
    end.

filled(St, L, Len, Proto) ->
    case arc_rt_array_ffi:index_range_plain(St, #{}, Proto, 0, Len) of
        true -> [if V =:= ?ELEMS_HOLE -> undefined; true -> V end || V <- L];
        false -> miss
    end.

dense_list(_, 0) -> [];
dense_list({?ELEMS_DENSE, A}, Len) ->
    case arc_tree_array_ffi:size(A) of
        Len ->
            L = arc_tree_array_ffi:to_list(A),
            case lists:member(?ELEMS_HOLE, L) of
                true -> miss;
                false -> L
            end;
        _ -> miss
    end;
dense_list({?ELEMS_SHIFTED, Off, A}, Len) ->
    case arc_tree_array_ffi:range_list(A, Off, Len) of
        {?SOME, L} -> L;
        ?NONE -> miss
    end;
dense_list(_, _) -> miss.

%% the object's own Key, if that is still the function that the engine made for Token
engine_method(St, {?HANDLE_TAG, Id}, Key, Token) ->
    Cells = element(?AGENT_CELLS, St),
    Slot = ?KEY_ID(Key),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, _, _, #{Slot := {_, Prop}}, _, _, _} ->
            Fn = value(Prop),
            case token_of(Cells, Fn) of
                Token -> {?SOME, Fn};
                _ -> ?NONE
            end;
        _ -> ?NONE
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
there(Way, {?SOBJECT_TAG, _, _, _, Syms, _, _}) when ?BY_SYMBOL(Way) -> Syms;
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

prove(Cells, Realm, ?GENERATOR, P) ->
    case element(?BUILTINPAIR_PROTOTYPE, element(?REALM_GENERATOR, Realm)) of
        {?HANDLE_TAG, P} ->
            {?SOBJECT_TAG, _, Above, _, Syms, _, _} = Cell = arc_rt_arena_ffi:get(P, Cells),
            Next = there(?GENERATOR, Cell),
            case token_of(Cells, Next) =:= ?TOKEN_GENERATOR_NEXT
                 andalso iterates_itself(Cells, Realm, Above, Syms) of
                true -> {lesson, ?GENERATOR, {P, Next, Next}};
                false -> miss
            end;
        _ -> miss
    end;
prove(Cells, Realm, Way, P) ->
    {_, IterProto, MethodToken, NextToken} = made_as(Way),
    case class_proto(Way, Cells, Realm) of
        {?HANDLE_TAG, P} ->
            {?HANDLE_TAG, I} = Iter = element(IterProto, Realm),
            There = there(Way, arc_rt_arena_ffi:get(P, Cells)),
            Method = if ?BY_SYMBOL(Way) -> symbol_iterator(There); true -> There end,
            case arc_rt_arena_ffi:get(I, Cells) of
                {?SOBJECT_TAG, _, Above, #{?KEY_ID(?NEXT_KEY) := {_, Prop}}, Syms, _, _} ->
                    Next = value(Prop),
                    case token_of(Cells, Method) =:= MethodToken
                         andalso token_of(Cells, Next) =:= NextToken
                         andalso (?BY_SYMBOL(Way)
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

class_proto(?TYPED_ARRAY, Cells, Realm) ->
    {_, ByKind} = element(?REALM_TYPED_ARRAYS, Realm),
    {?HANDLE_TAG, Of} = element(?BUILTINPAIR_PROTOTYPE, map_get({num_kind, uint8_kind}, ByKind)),
    case element(?SOBJECT_PROTO, arc_rt_arena_ffi:get(Of, Cells)) of
        {?SOME, P} -> P;
        ?NONE -> none
    end;
class_proto(Way, _, Realm) -> element(?BUILTINPAIR_PROTOTYPE, element(element(1, made_as(Way)), Realm)).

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
%% a generator's iterator is found with the base of all of them
method(?GENERATOR) -> ?NEXT_KEY;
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
made_as(?TYPED_ARRAY) ->
    {?REALM_TYPED_ARRAYS, ?REALM_ARRAY_ITER_PROTO, ?TOKEN_TYPED_ARRAY_VALUES, ?TOKEN_ARRAY_ITER_NEXT};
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
            Protos = chain(element(?AGENT_CELLS, St), {?SOME, iterator_proto(Way, Realm)}),
            St1 = lists:foldl(fun arc_rt_store_ffi:watched/2, St, Protos),
            Callees = setelement(?CALLEES_ITERATION, element(?AGENT_CALLEES, St1),
                                 setelement(Way, Known, Entry)),
            setelement(?AGENT_CALLEES, St1, arc_rt_callees_ffi:iterating(Protos, Callees))
    end.

iterator_proto(?GENERATOR, Realm) ->
    element(?BUILTINPAIR_PROTOTYPE, element(?REALM_GENERATOR, Realm));
iterator_proto(Way, Realm) ->
    {_, IterProto, _, _} = made_as(Way),
    element(IterProto, Realm).

chain(_, ?NONE) -> [];
chain(Cells, {?SOME, {?HANDLE_TAG, Id}}) ->
    [Id | chain(Cells, element(?SOBJECT_PROTO, arc_rt_arena_ffi:get(Id, Cells)))].
