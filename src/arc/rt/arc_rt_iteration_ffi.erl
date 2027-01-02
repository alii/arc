%% whether iterating a plain array, map, set or string can be observed. Nobody can
%% tell while its iterator method, the iterator's next and the lack of a return
%% method are all as the realm made them, which takes ten lookups to prove. So what
%% was proved is kept in the store's callees, until a write to one of the prototypes
%% that the iterator has
%%
%% ?CALLEES_ITERATION is how many times that has happened, or
%%   {that number, the realm's id, what is known of each way to iterate}
%% where each is none or {prototype of what is iterated, what it had there, next}
-module(arc_rt_iteration_ffi).
-export([start/2, start_rows/2, over_array/2, returns_as_made/2, start_view/3, of_array/2,
         learn/2, spread/2, values/2, held/2, entries/2, entries_or_table/2, values_or_table/3,
         set_record/2, engine_method/4, known_from_the_start/1]).

-include("arc_rt_layout.hrl").

-compile({inline, [key/1, there/2, method/1]}).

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
%% what matchAll gives
-define(MATCHES, 18).
-define(NOTHING_KNOWN(Times, RealmId),
        {Times, RealmId, none, none, none, none, none, none, none, none, none, none, none, none, none,
         none, none, none}).
%% a program that keeps writing there is better off proving it each time
-define(MAX_TIMES, 20).
%% an array with no more than this may be all holes
-define(MANY_SLOTS, 100000).

%% an object with these properties has no iterator method of its own
-define(ITERATES_AS_CLASS(Props), (not is_map_key(?KEY_ID(?SYMBOL_ITERATOR), Props))).

%% the record that for-of over V goes by, or miss. {learned, record, lesson} when
%% it took proving, which learn/2 saves the next time
start(St, V) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, _, Proto} -> record(by_itself(St, ?ARRAY, Proto), V, ?VIEW_VALUES);
        %% its iterator is the one an array has, until somebody changes the array's
        {?SARGUMENTS_TAG, _, _, Shared} ->
            Proto = element(?REALMSHARED_ARRAY_PROTO, Shared),
            record(by_itself(St, ?ARRAY, Proto), V, ?VIEW_VALUES);
        {?SOBJECT_TAG, {Tag, _}, Proto, Props, _, _} when ?ITERATES_AS_CLASS(Props) ->
            case Tag of
                ?ARRAYOBJ_TAG -> record(by_itself(St, ?ARRAY, Proto), V, ?VIEW_VALUES);
                ?MAPOBJ_TAG -> record(by_itself(St, ?MAP, Proto), V, ?VIEW_ENTRIES);
                ?SETOBJ_TAG -> record(by_itself(St, ?SET, Proto), V, ?VIEW_VALUES);
                ?GENERATOROBJ_TAG when not is_map_key(?KEY_ID(?NEXT_KEY), Props) ->
                    start_generator(St, V, Proto);
                _ -> miss
            end;
        {?SOBJECT_TAG, {?REGEXPSTRINGITERATOR_TAG, _, _}, Proto, Props, _, _}
          when Props =:= #{} ->
            case of_matches(St, Proto) of
                {lesson, _, {_, _, Next}} = Lesson ->
                    {learned, {?ITERATORRECORD_TAG, V, Next}, Lesson};
                Next when ?IS_HANDLE(Next) -> {?ITERATORRECORD_TAG, V, Next};
                _ -> miss
            end;
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, _, _, _} = Array, Proto, Props, _, _}
          when ?ITERATES_AS_CLASS(Props) ->
            record(typed(St, Array, Proto), V, ?VIEW_VALUES);
        {?STYPEDARRAY_TAG, _, _, _, _, Proto} = Array ->
            record(typed(St, Array, {?SOME, Proto}), V, ?VIEW_VALUES);
        {?SGENERATOR_TAG, Proto, _} -> start_generator(St, V, {?SOME, Proto});
        _ -> miss
    end;
start(St, S) when ?IS_STR(S) ->
    Pair = element(?REALM_STRING, element(?AGENT_REALM, St)),
    Proto = element(?BUILTINPAIR_AS_PROTO, Pair),
    record(by_itself(St, ?STRING, Proto), S, ?VIEW_VALUES);
%% from start_view
start(_, {?ARC_ITER, _, _, _, _} = Record) -> Record;
start(_, _) -> miss.

%% a generator is its own iterator, and stopping early calls its return method
start_generator(St, V, {?SOME, P}) ->
    case arc_rt_arena_ffi:get(P, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell), ?ITERATES_AS_CLASS(?OFFSETS(Cell)),
                  not is_map_key(?KEY_ID(?NEXT_KEY), ?OFFSETS(Cell)) ->
            case by_itself(St, ?GENERATOR, ?SHAPED_PROTO(Cell)) of
                miss -> miss;
                {lesson, _, {_, _, Next}} = Lesson ->
                    {learned, {?ITERATORRECORD_TAG, V, Next}, Lesson};
                Next -> {?ITERATORRECORD_TAG, V, Next}
            end;
        _ -> miss
    end;
start_generator(_, _, _) -> miss.

%% by_itself/3 for a typed array, whose iterator method is two prototypes up
typed(St, Array, {?SOME, P}) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_buffer_ffi:is_in_bounds(Cells, Array) andalso arc_rt_arena_ffi:get(P, Cells) of
        {?SOBJECT_TAG, _, Above, Props, _, _} when ?ITERATES_AS_CLASS(Props) ->
            by_itself(St, ?TYPED_ARRAY, Above);
        _ -> miss
    end;
typed(_, _, ?NONE) -> miss.

%% whether what stops a generator with the prototype Proto early is the return method
%% that they all have
returns_as_made(Cells, Proto) ->
    case arc_rt_arena_ffi:get(Proto, Cells) of
        Cell when ?IS_SHAPED(Cell), not is_map_key(?KEY_ID(?RETURN_KEY), ?OFFSETS(Cell)) ->
            case ?SHAPED_PROTO(Cell) of
                {?SOME, P} ->
                    case arc_rt_arena_ffi:get(P, Cells) of
                        {?SOBJECT_TAG, _, _, #{?KEY_ID(?RETURN_KEY) := [Return | _]}, _, _} ->
                            token_of(Cells, Return) =:= ?TOKEN_GENERATOR_RETURN;
                        _ -> false
                    end;
                ?NONE -> false
            end;
        _ -> false
    end.

%% the same for V.keys(), V.values() or V.entries(), when neither the call nor
%% GetIterator on its result can be observed
start_view(St, V, View) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, _, Proto} ->
            record(by_itself(St, view_way(?ARRAYOBJ_TAG, View), Proto), V, View);
        {?SOBJECT_TAG, {Tag, _}, Proto, Props, _, _} ->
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

%% the same for Object.entries(V), whose array nobody gets to see. In its place the
%% record has the list of {key, value} that are left
start_rows(St, V) ->
    case arc_rt_copying_ffi:rows(St, V) of
        miss -> miss;
        Rows ->
            Pair = element(?REALM_ARRAY, element(?AGENT_REALM, St)),
            Proto = element(?BUILTINPAIR_AS_PROTO, Pair),
            record(by_itself(St, ?ARRAY, Proto), Rows, ?VIEW_ENTRIES)
    end.

%% the record with such a list as it is with an array, for when somebody does get to see it
over_array(St, {?ARC_ITER, Rows, _, Next, _}) when is_list(Rows) ->
    {made, Array, St1} = arc_rt_copying_ffi:array_of_rows(St, Rows),
    {{?ARC_ITER, Array, 0, Next, ?VIEW_VALUES}, St1};
over_array(St, Record) -> {Record, St}.

%% true when neither iterating an array with this prototype nor stopping early can
%% be observed, or a lesson when it took proving
of_array(St, {?SOME, P} = Proto) ->
    Known = element(?CALLEES_ITERATION, ?STORED(?STORE_CALLEES, St)),
    if
        is_tuple(Known),
        element(2, Known) =:= element(?REALM_ID, element(?AGENT_REALM, St)) ->
            case element(?ARRAY, Known) of
                {P, There, _} ->
                    case there(?ARRAY, arc_rt_arena_ffi:get(P, element(?AGENT_CELLS, St))) of
                        There -> true;
                        _ -> prove_of_array(St, Proto)
                    end;
                _ -> prove_of_array(St, Proto)
            end;
        true -> prove_of_array(St, Proto)
    end;
of_array(_, ?NONE) -> false.

prove_of_array(St, Proto) ->
    case by_itself(St, ?ARRAY, Proto) of
        Obj when ?IS_HANDLE(Obj) -> true;
        {lesson, _, _} = Lesson -> Lesson;
        _ -> false
    end.

%% all that ...V gives, or what the iterator V, which a loop has gone part of the way with,
%% has yet to give: {spread, items of an array without holes} for whoever can share them,
%% or else a list. {changed, that, agent} when it isn't the same agent any more.
%% observable when it takes calling next to know
spread(St, V) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, Proto} -> shared(St, Items, Proto, by_itself(St, ?ARRAY, Proto));
        {?SARGUMENTS_TAG, Items, _, Shared} ->
            Proto = element(?REALMSHARED_ARRAY_PROTO, Shared),
            shared(St, Items, Proto, by_itself(St, ?ARRAY, Proto));
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, Items}, _}
          when ?ITERATES_AS_CLASS(Props) ->
            case ?ITEM_COUNT(Items) =:= Len andalso arc_tree_array_ffi:is_whole(Items) of
                true -> shared(St, Items, Proto, by_itself(St, ?ARRAY, Proto));
                false -> changed(values(St, V))
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, Proto, Props, {?ELEMS_SHIFTED, _, _}, true} = Cell
          when Props =:= #{} ->
            case known(St, ?ARRAY, Proto) of
                miss -> observable;
                St1 ->
                    case arc_rt_elements_ffi:settled(St1, V, Cell) of
                        {Items, St2} -> {changed, {spread, Items}, St2};
                        none -> changed(values(St1, V))
                    end
            end;
        _ -> changed(values(St, V))
    end;
spread(St, {?ARC_ITER, V, From, _, View}) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, _} when View =:= ?VIEW_KEYS ->
            Len = ?ITEM_COUNT(Items),
            if From < Len -> lists:seq(From, Len - 1); true -> [] end;
        {?SARRAY_TAG, Items, Proto} when View =:= ?VIEW_VALUES, From =:= 0 ->
            shared(St, Items, Proto, known);
        {?SARRAY_TAG, Items, Proto} ->
            case all(St, Items, Proto) of
                miss -> observable;
                All ->
                    Left = lists:nthtail(min(From, length(All)), All),
                    case View of
                        ?VIEW_VALUES -> Left;
                        ?VIEW_ENTRIES ->
                            Keys = lists:seq(From, From + length(Left) - 1),
                            changed(pairs(lists:zip(Keys, Left), St))
                    end
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, Els, _} when View =:= ?VIEW_VALUES ->
            case dense_list(Els, Len) of
                miss -> observable;
                All -> lists:nthtail(min(From, Len), All)
            end;
        {?SOBJECT_TAG, {Tag, Table}, _, _, _, _} when Tag =:= ?MAPOBJ_TAG; Tag =:= ?SETOBJ_TAG ->
            case View of
                ?VIEW_VALUES -> arc_ordered_entries_ffi:values(Table, From);
                ?VIEW_KEYS -> keys(Table, From);
                ?VIEW_ENTRIES when Tag =:= ?SETOBJ_TAG -> changed(twice(Table, From, St));
                ?VIEW_ENTRIES -> changed(pairs(live(Table, From), St))
            end;
        _ -> observable
    end;
spread(_, {?ARC_ITER, S, From, _, _}) when ?IS_STR(S) ->
    <<_:From/binary, Left/binary>> = arc_rt_js_string_ffi:wtf8(S),
    arc_rt_js_string_ffi:chars(Left);
spread(St, {?ARC_ITER, Rows, _, _, _}) when is_list(Rows) -> changed(pairs(Rows, St));
spread(_, {?ARC_ITER, _, _, _, _}) -> observable;
%% so that a long text's characters are never all in a list
spread(St, S) when ?IS_STR(S) ->
    case string_known(St) of
        miss -> observable;
        St1 -> {changed, {spread, arc_rt_js_string_ffi:char_array(S)}, St1}
    end;
spread(St, V) -> changed(values(St, V)).

changed({plain, Values, St}) -> {changed, Values, St};
changed(observable) -> observable.

listed({spread, Items}) -> arc_tree_array_ffi:to_list(Items);
listed(Values) -> Values.

shared(_, _, _, miss) -> observable;
shared(St, Items, Proto, Lesson) ->
    Values = case arc_tree_array_ffi:is_whole(Items) of
        true -> {spread, Items};
        false -> all(St, Items, Proto)
    end,
    case Lesson of
        _ when Values =:= miss -> observable;
        {lesson, _, _} -> {changed, Values, learn(St, Lesson)};
        _ -> Values
    end.

%% {plain, every value that iterating V gives, agent}, or observable
values(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, Proto} ->
            case known(St, ?ARRAY, Proto) of
                miss -> observable;
                St1 -> plain(all(St1, Items, Proto), St1)
            end;
        {?SARGUMENTS_TAG, Items, _, Shared} ->
            case known(St, ?ARRAY, element(?REALMSHARED_ARRAY_PROTO, Shared)) of
                miss -> observable;
                St1 -> {plain, arc_tree_array_ffi:to_list(Items), St1}
            end;
        {?STYPEDARRAY_TAG, _, ElemKind, _, _, Proto} ->
            typed_values(St, Id, ElemKind, {?SOME, Proto});
        {?SOBJECT_TAG, Kind, Proto, Props, Els, _} = Cell ->
            case Kind of
                {?ARRAYOBJ_TAG, Len} when Props =:= #{} ->
                    case known(St, ?ARRAY, Proto) of
                        miss -> observable;
                        St1 -> plain(slots(St1, Els, Len, Proto), St1)
                    end;
                %% where it has no element it may still have one that isn't plain data
                {?ARRAYOBJ_TAG, Len} when ?ITERATES_AS_CLASS(Props) ->
                    case known(St, ?ARRAY, Proto) of
                        miss -> observable;
                        St1 -> plain(dense_list(Els, Len), St1)
                    end;
                {?SETOBJ_TAG, Table} when ?ITERATES_AS_CLASS(Props) ->
                    case known(St, ?SET, Proto) of
                        miss -> observable;
                        St1 -> {plain, arc_ordered_entries_ffi:values(Table, 0), St1}
                    end;
                {?MAPOBJ_TAG, Table} when ?ITERATES_AS_CLASS(Props) ->
                    case known(St, ?MAP, Proto) of
                        miss -> observable;
                        St1 -> pairs(live(Table, 0), St1)
                    end;
                {Tag, _, _, _} when Props =:= #{}, Tag =:= ?MAPITERATOR_TAG;
                                    Props =:= #{}, Tag =:= ?SETITERATOR_TAG ->
                    rest(St, Id, Cell);
                {?ARRAYITERATOR_TAG, _, _, _} when Props =:= #{} -> rest_of_array(St, Id, Cell);
                {?TYPEDARRAYOBJ_TAG, _, ElemKind, _, _} when ?ITERATES_AS_CLASS(Props) ->
                    typed_values(St, Id, ElemKind, Proto);
                {?REGEXPSTRINGITERATOR_TAG, _, _} when Props =:= #{} ->
                    case of_matches(St, Proto) of
                        Next when ?IS_HANDLE(Next) -> matches(St, Id, Cell);
                        {lesson, _, _} = Lesson -> matches(learn(St, Lesson), Id, Cell);
                        _ -> observable
                    end;
                %% it has an iterator method, a length and a callee of its own
                {?ARGUMENTSOBJ_TAG, _, Mapped}
                  when map_size(Props) =:= 3, (Mapped =:= ?NONE orelse Mapped =:= {?SOME, []}) ->
                    arguments_values(St, Props, Els, Proto);
                _ -> observable
            end;
        _ -> observable
    end;
values(St, {?ARC_ITER, _, _, _, _} = Record) ->
    case spread(St, Record) of
        observable -> observable;
        {changed, Values, St1} -> {plain, listed(Values), St1};
        Values -> {plain, listed(Values), St}
    end;
values(St, S) when ?IS_STR(S) ->
    case string_known(St) of
        miss -> observable;
        St1 -> {plain, arc_rt_js_string_ffi:chars(S), St1}
    end;
values(_, _) -> observable.

string_known(St) ->
    Pair = element(?REALM_STRING, element(?AGENT_REALM, St)),
    known(St, ?STRING, element(?BUILTINPAIR_AS_PROTO, Pair)).

arguments_values(St, #{?KEY_ID(?LENGTH_KEY) := [Len | _], ?KEY_ID(?CALLEE_KEY) := _,
                       ?KEY_ID(?SYMBOL_ITERATOR) := {_, Method, _}}, Els, Proto)
  when ?IS_INT(Len), Len >= 0 ->
    Arrays = ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)),
    {?SOME, P} = Arrays,
    OfArrays = arc_rt_arena_ffi:get(P, element(?AGENT_CELLS, St)),
    case Method =:= there(?ARRAY, OfArrays) andalso known(St, ?ARRAY, Arrays) of
        St1 when is_tuple(St1) -> plain(slots(St1, Els, Len, Proto), St1);
        _ -> observable
    end;
arguments_values(_, _, _, _) -> observable.

typed_values(St, Id, ElemKind, Proto) ->
    case typed_array_bytes(St, Id, ElemKind, Proto) of
        {?SOME, {_, Bytes}} -> {plain, arc_rt_typed_elements_ffi:values(ElemKind, Bytes), St};
        ?NONE -> observable
    end.

%% {some, {what holds every value that iterating V gives, agent}} for an array, which
%% may still have holes in it, and a typed array, else none
held(St, Id) when ?IS_HANDLE(Id) ->
    case arc_rt_store_ffi:opened(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St))) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Els, _} when Props =:= #{} ->
            case known(St, ?ARRAY, Proto) of
                miss -> ?NONE;
                St1 -> {?SOME, {{held_elements, Els, Len}, St1}}
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, A} = Els, _}
          when ?ITERATES_AS_CLASS(Props) ->
            case ?ITEM_COUNT(A) =:= Len andalso arc_tree_array_ffi:is_whole(A)
                 andalso known(St, ?ARRAY, Proto) of
                No when No =:= false; No =:= miss -> ?NONE;
                St1 -> {?SOME, {{held_elements, Els, Len}, St1}}
            end;
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, Kind, _, _}, Proto, Props, _, _}
          when ?ITERATES_AS_CLASS(Props) ->
            case typed_array_bytes(St, Id, Kind, Proto) of
                {?SOME, {_, Bytes}} -> {?SOME, {{held_bytes, Kind, Bytes}, St}};
                ?NONE -> ?NONE
            end;
        _ -> ?NONE
    end;
held(_, _) -> ?NONE.

%% those that iterating a typed array goes through, none when that can be observed
%% or throws
typed_array_bytes(St, Id, Kind, Proto) ->
    Cells = element(?AGENT_CELLS, St),
    Realm = element(?AGENT_REALM, St),
    {_, #{Kind := Pair}} = element(?REALM_TYPED_ARRAYS, Realm),
    P = element(?BUILTINPAIR_PROTOTYPE, Pair),
    I = element(?REALM_ARRAY_ITER_PROTO, Realm),
    %% the iterator method is one prototype further up
    case {Proto, arc_rt_arena_ffi:get(P, Cells),
          arc_rt_arena_ffi:get(I, Cells)} of
        {{?SOME, P}, {?SOBJECT_TAG, _, {?SOME, Up}, Own, _, _},
         {?SOBJECT_TAG, _, _, #{?KEY_ID(?NEXT_KEY) := [Next | _]}, _, _}}
          when ?ITERATES_AS_CLASS(Own) ->
            case arc_rt_arena_ffi:get(Up, Cells) of
                {?SOBJECT_TAG, _, _, #{?KEY_ID(?SYMBOL_ITERATOR) := {_, Method, _}}, _, _} ->
                    case token_of(Cells, Method) =:= ?TOKEN_TYPED_ARRAY_VALUES
                         andalso token_of(Cells, Next) =:= ?TOKEN_ARRAY_ITER_NEXT of
                        true -> 'arc@rt@buffer':view_bytes(St, Id);
                        false -> ?NONE
                    end;
                _ -> ?NONE
            end;
        _ -> ?NONE
    end.

%% what the set V holds, when asking it for its size, has and keys() can't be observed
set_record(St, V) when ?IS_HANDLE(V) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(V, Cells) of
        {?SOBJECT_TAG, {?SETOBJ_TAG, Table}, {?SOME, P} = Proto, Props, _, _} when Props =:= #{} ->
            case arc_rt_arena_ffi:get(P, Cells) of
                {?SOBJECT_TAG, _, _,
                 #{?KEY_ID(?SIZE_KEY) := {_, {?ACCESSORPROPERTY_TAG, {?SOME, Size}, _, _, _, _}},
                   ?KEY_ID(?HAS_KEY) := [Has | _]}, _, _} ->
                    case token_of(Cells, Size) =:= ?TOKEN_SET_SIZE
                         andalso token_of(Cells, Has) =:= ?TOKEN_SET_HAS
                         andalso known(St, ?SET_KEYS, Proto) of
                        St1 when is_tuple(St1) -> {?SOME, {Table, St1}};
                        _ -> ?NONE
                    end;
                _ -> ?NONE
            end;
        _ -> ?NONE
    end;
set_record(_, _) -> ?NONE.

%% the same when every value is an array that starts with a key and a value
entries(St, V) ->
    case entries_or_table(St, V) of
        {table, Table, St1} ->
            {plain, [{arc_rt_val_ffi:map_key_value(K), X} || {K, X} <- live(Table, 0)], St1};
        Entries -> Entries
    end.

%% or {table, what it holds, agent} for a map
entries_or_table(St, V) ->
    case values_or_table(St, V, ?MAPOBJ_TAG) of
        {plain, Arrays, St1} -> plain(firsts(Arrays, element(?AGENT_CELLS, St1)), St1);
        Other -> Other
    end.

%% values/2, or {table, what it holds, agent} for a map or a set, whichever Kind is
values_or_table(St, V, Kind) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {Kind, Table}, Proto, Props, _, _} when ?ITERATES_AS_CLASS(Props) ->
            Way = case Kind of
                ?MAPOBJ_TAG -> ?MAP;
                ?SETOBJ_TAG -> ?SET
            end,
            case known(St, Way, Proto) of
                miss -> observable;
                St1 -> {table, Table, St1}
            end;
        _ -> values(St, V)
    end;
values_or_table(St, V, _) -> values(St, V).

firsts([Id | Arrays], Cells) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SARRAY_TAG, {K, V} = Entry, _} when K =/= ?ELEMS_HOLE, V =/= ?ELEMS_HOLE ->
            entry_and(Entry, Arrays, Cells);
        {?SARRAY_TAG, Items, _} -> first_two({?ELEMS_DENSE, Items}, Arrays, Cells);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, Els, _} when Len >= 2 ->
            first_two(Els, Arrays, Cells);
        _ -> miss
    end;
firsts([], _) -> [];
firsts(_, _) -> miss.

first_two(Els, Arrays, Cells) ->
    case {?ELEM_AT(Els, 0), ?ELEM_AT(Els, 1)} of
        {K, V} when K =:= ?ELEMS_HOLE; V =:= ?ELEMS_HOLE -> miss;
        Entry -> entry_and(Entry, Arrays, Cells)
    end.

entry_and(Entry, Arrays, Cells) ->
    case firsts(Arrays, Cells) of
        miss -> miss;
        Entries -> [Entry | Entries]
    end.

%% what an iterator of a map or a set has yet to give, which leaves it done
rest(St, Id, {?SOBJECT_TAG, {Tag, Of, From, Kind}, Proto, _, _, _} = Cell) when ?IS_HANDLE(Of) ->
    {Way, Class, IterProto} = case Tag of
        ?MAPITERATOR_TAG -> {?MAP_ENTRIES, ?REALM_MAP, ?REALM_MAP_ITER_PROTO};
        ?SETITERATOR_TAG -> {?SET_ENTRIES, ?REALM_SET, ?REALM_SET_ITER_PROTO}
    end,
    Realm = element(?AGENT_REALM, St),
    case Proto =:= {?SOME, element(IterProto, Realm)}
         andalso known(St, Way, element(?BUILTINPAIR_AS_PROTO, element(Class, Realm))) of
        St1 when is_tuple(St1) ->
            {Table, Cursor} = case arc_rt_arena_ffi:get(Of, element(?AGENT_CELLS, St)) of
                {?SOBJECT_TAG, {_, T}, _, _, _, _} when From >= 0 -> {T, From};
                _ -> {arc_ordered_entries_ffi:new(), 0}
            end,
            St2 = arc_rt_store_ffi:cell_set(
                St1, Id,
                setelement(?SOBJECT_KIND, Cell, {Tag, Of, -1, Kind})),
            case Kind of
                ?MAPITER_KEYS -> {plain, keys(Table, Cursor), St2};
                _ when Kind =:= ?MAPITER_VALUES; Kind =:= ?SETITER_VALUES ->
                    {plain, arc_ordered_entries_ffi:values(Table, Cursor), St2};
                _ when Tag =:= ?SETITERATOR_TAG -> twice(Table, Cursor, St2);
                _ -> pairs(live(Table, Cursor), St2)
            end;
        _ -> observable
    end.

%% by_itself, for what matchAll gives
of_matches(St, Proto) ->
    Realm = element(?AGENT_REALM, St),
    case Proto =:= {?SOME, element(?REALM_MATCHES_PROTO, Realm)} of
        true ->
            Regexp = element(?REALM_REGEXP, Realm),
            by_itself(St, ?MATCHES, {?SOME, element(?BUILTINPAIR_PROTOTYPE, Regexp)});
        false -> miss
    end.

matches(St, Id, Cell) ->
    case arc_rt_regexp_ffi:all_matches(St, Id, Cell) of
        {matches, Arrays, St1} -> {plain, Arrays, St1};
        iter_miss -> observable
    end.

%% the same for an iterator of an array
rest_of_array(St, Id, {?SOBJECT_TAG, {Tag, Of, From, Kind}, Proto, _, _, _} = Cell) ->
    Realm = element(?AGENT_REALM, St),
    Arrays = element(?BUILTINPAIR_AS_PROTO, element(?REALM_ARRAY, Realm)),
    Way = ?ARRAY_ENTRIES,
    case Proto =:= {?SOME, element(?REALM_ARRAY_ITER_PROTO, Realm)} andalso known(St, Way, Arrays) of
        St1 when is_tuple(St1), From < 0 -> {plain, [], St1};
        St1 when is_tuple(St1) ->
            View = case Kind of
                ?ARRAYITER_KEYS -> ?VIEW_KEYS;
                ?ARRAYITER_VALUES -> ?VIEW_VALUES;
                _ -> ?VIEW_ENTRIES
            end,
            case values(St1, {?ARC_ITER, Of, From, none, View}) of
                {plain, Values, St2} ->
                    Done = setelement(?SOBJECT_KIND, Cell, {Tag, Of, -1, Kind}),
                    {plain, Values, arc_rt_store_ffi:cell_set(St2, Id, Done)};
                observable -> observable
            end;
        _ -> observable
    end.

keys(Table, From) -> [key(K) || K <- arc_ordered_entries_ffi:keys(Table, From)].

key(K) when is_integer(K), K >= 0 -> K;
key(K) -> arc_rt_val_ffi:map_key_value(K).

twice(Table, From, St) ->
    pairs([{V, V} || V <- arc_ordered_entries_ffi:values(Table, From)], St).

pairs(Entries, St) ->
    {Arrays, St1} =
        arc_rt_obj_ffi:pair_arrays(St, Entries, fun arc_rt_val_ffi:map_key_value/1),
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
all(St, Items, Proto) ->
    L = arc_tree_array_ffi:to_list(Items),
    case lists:member(?ELEMS_HOLE, L) of
        true -> filled(St, L, ?ITEM_COUNT(Items), Proto);
        false -> L
    end.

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

without_holes(Items) ->
    L = arc_tree_array_ffi:to_list(Items),
    case lists:member(?ELEMS_HOLE, L) of
        true -> miss;
        false -> L
    end.

dense_list(_, 0) -> [];
dense_list({?ELEMS_DENSE, A}, Len) ->
    case arc_tree_array_ffi:size(A) of
        Len -> without_holes(A);
        _ -> miss
    end;
dense_list({?ELEMS_SHIFTED, Off, A}, Len) ->
    case arc_tree_array_ffi:range_list(A, Off, Len) of
        {?SOME, L} -> L;
        ?NONE -> miss
    end;
dense_list(_, _) -> miss.

made_for(Cells, Token, Fn) ->
    case token_of(Cells, Fn) of
        Token -> {?SOME, Fn};
        _ -> ?NONE
    end.

%% what the object has or inherits as Key, if that is still the function that the engine
%% made for Token and finding it runs no code
engine_method(St, Id, Key, Token) when ?IS_HANDLE(Id) ->
    engine_method_in(element(?AGENT_CELLS, St), {?SOME, Id}, ?KEY_ID(Key), Token).

engine_method_in(_, ?NONE, _, _) -> ?NONE;
engine_method_in(Cells, {?SOME, Id}, Slot, Token) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, _, _, #{Slot := {_, Fn, _}}, _, _} -> made_for(Cells, Token, Fn);
        {?SOBJECT_TAG, _, _, #{Slot := [Fn | _]}, _, _} -> made_for(Cells, Token, Fn);
        {?SOBJECT_TAG, Kind, Above, Props, _, _}
          when ?IS_PLAIN_KIND(Kind), not is_map_key(Slot, Props) ->
            engine_method_in(Cells, Above, Slot, Token);
        Cell when ?IS_SHAPED(Cell), not is_map_key(Slot, ?OFFSETS(Cell)) ->
            engine_method_in(Cells, ?SHAPED_PROTO(Cell), Slot, Token);
        _ -> ?NONE
    end.

record(Next, V, View) when ?IS_HANDLE(Next) -> {?ARC_ITER, V, 0, Next, View};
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
by_itself(St, Way, {?SOME, P}) ->
    Cells = element(?AGENT_CELLS, St),
    Realm = element(?AGENT_REALM, St),
    Known = element(?CALLEES_ITERATION, ?STORED(?STORE_CALLEES, St)),
    if
        is_tuple(Known), element(2, Known) =:= element(?REALM_ID, Realm) ->
            case element(Way, Known) of
                {P, There, Next} ->
                    case there(Way, arc_rt_arena_ffi:get(P, Cells)) of
                        There -> Next;
                        _ -> by_class(St, Cells, Realm, Way, P)
                    end;
                _ -> by_class(St, Cells, Realm, Way, P)
            end;
        true -> by_class(St, Cells, Realm, Way, P)
    end;
by_itself(_, _, ?NONE) -> miss.

by_class(St, Cells, Realm, Way, P) ->
    case prove(Cells, Realm, Way, P) of
        miss when Way =/= ?GENERATOR -> by_subclass(St, Cells, Way, P);
        Proved -> Proved
    end.

%% a class that extends the one of Way, without a method of its own for that
by_subclass(St, Cells, Way, P) ->
    Key = ?KEY_ID(method(Way)),
    case arc_rt_arena_ffi:get(P, Cells) of
        Cell when ?IS_SHAPED(Cell), not is_map_key(Key, ?OFFSETS(Cell)) ->
            by_itself(St, Way, ?SHAPED_PROTO(Cell));
        {?SOBJECT_TAG, Kind, Above, Props, _, _}
          when ?IS_PLAIN_KIND(Kind), not is_map_key(Key, Props) ->
            by_itself(St, Way, Above);
        _ -> miss
    end.

%% the method that is called to get the iterator
there(?MATCHES, _) -> none;
there(Way, {?SOBJECT_TAG, _, _, Props, _, _}) ->
    Key = ?KEY_ID(method(Way)),
    case Props of
        #{Key := {_, V, _}} -> V;
        #{Key := [V | _]} -> V;
        _ -> none
    end;
there(_, _) -> none.

prove(Cells, Realm, ?GENERATOR, P) ->
    case element(?BUILTINPAIR_PROTOTYPE, element(?REALM_GENERATOR, Realm)) of
        P ->
            {?SOBJECT_TAG, _, Above, Props, _, _} = Cell = arc_rt_arena_ffi:get(P, Cells),
            Next = there(?GENERATOR, Cell),
            case token_of(Cells, Next) =:= ?TOKEN_GENERATOR_NEXT
                 andalso iterates_itself(Cells, Realm, Above, Props) of
                true -> {lesson, ?GENERATOR, {P, Next, Next}};
                false -> miss
            end;
        _ -> miss
    end;
prove(Cells, Realm, Way, P) ->
    {_, IterProto, MethodToken, NextToken} = made_as(Way),
    case class_proto(Way, Cells, Realm) of
        P when ?IS_HANDLE(P) ->
            Iter = element(IterProto, Realm),
            Method = there(Way, arc_rt_arena_ffi:get(P, Cells)),
            case arc_rt_arena_ffi:get(Iter, Cells) of
                {?SOBJECT_TAG, _, Above, #{?KEY_ID(?NEXT_KEY) := [Next | _]} = Props, _, _} ->
                    case token_of(Cells, Method) =:= MethodToken
                         andalso token_of(Cells, Next) =:= NextToken
                         andalso (Way =< ?STRING orelse Way =:= ?TYPED_ARRAY
                                  orelse iterates_itself(Cells, Realm, Above, Props))
                         andalso lacks_return(Cells, {?SOME, Iter}) of
                        false -> miss;
                        true -> {lesson, Way, {P, Method, Next}};
                        returns -> {has_return, Next}
                    end;
                _ -> miss
            end;
        _ -> miss
    end.

class_proto(?TYPED_ARRAY, Cells, Realm) ->
    {_, ByKind} = element(?REALM_TYPED_ARRAYS, Realm),
    Of = element(?BUILTINPAIR_PROTOTYPE, map_get({num_kind, uint8_kind}, ByKind)),
    case element(?SOBJECT_PROTO, arc_rt_arena_ffi:get(Of, Cells)) of
        {?SOME, P} -> P;
        ?NONE -> none
    end;
class_proto(?GENERATOR, _, Realm) -> iterator_proto(?GENERATOR, Realm);
class_proto(Way, _, Realm) ->
    element(?BUILTINPAIR_PROTOTYPE, element(element(1, made_as(Way)), Realm)).

%% a view is an iterator, whose own @@iterator for-of calls
iterates_itself(Cells, Realm, Above, Props) ->
    Base = element(?REALM_ITERATOR_PROTO, Realm),
    Above =:= {?SOME, Base}
        andalso ?ITERATES_AS_CLASS(Props)
        andalso token_of(Cells, there(?ARRAY, arc_rt_arena_ffi:get(Base, Cells)))
                =:= ?TOKEN_RETURN_THIS.

token_of(Cells, Id) when ?IS_HANDLE(Id) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    ?NATIVE_TOKEN(Cell);
token_of(_, _) -> none.

%% §7.4.11 has no return method to call
lacks_return(_, ?NONE) -> true;
lacks_return(Cells, {?SOME, Id}) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, _, _}
          when ?IS_PLAIN_KIND(Kind), not is_map_key(?KEY_ID(?RETURN_KEY), Props) ->
            lacks_return(Cells, Proto);
        _ -> returns
    end.

method(Way) when Way =:= ?ARRAY_KEYS; Way =:= ?MAP_KEYS; Way =:= ?SET_KEYS -> ?KEYS_KEY;
method(Way) when Way =:= ?ARRAY_VALUES; Way =:= ?MAP_VALUES; Way =:= ?SET_VALUES -> ?VALUES_KEY;
method(Way) when Way =< ?STRING; Way =:= ?TYPED_ARRAY -> ?SYMBOL_ITERATOR;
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
%% not by way of a method
made_as(?MATCHES) -> {?REALM_REGEXP, ?REALM_MATCHES_PROTO, none, ?TOKEN_MATCHES_NEXT};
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
    Known = case element(?CALLEES_ITERATION, ?STORED(?STORE_CALLEES, St)) of
        Times when is_integer(Times), Times < ?MAX_TIMES -> ?NOTHING_KNOWN(Times, RealmId);
        K when is_tuple(K), element(2, K) =:= RealmId -> K;
        %% another realm's, for a program that runs in this one now
        K when is_tuple(K), element(1, K) < ?MAX_TIMES ->
            ?NOTHING_KNOWN(element(1, K) + 1, RealmId);
        _ -> full
    end,
    case Known of
        full -> St;
        _ ->
            Protos = chain(element(?AGENT_CELLS, St), {?SOME, iterator_proto(Way, Realm)}),
            St1 = lists:foldl(fun arc_rt_store_ffi:watched/2, St, Protos),
            Callees = setelement(?CALLEES_ITERATION, ?STORED(?STORE_CALLEES, St1),
                                 setelement(Way, Known, Entry)),
            ?SET_STORED(?STORE_CALLEES, St1, arc_rt_callees_ffi:iterating(Protos, Callees))
    end.

%% the agent of a realm just made, where all of it holds
known_from_the_start(St) ->
    Cells = element(?AGENT_CELLS, St),
    Realm = element(?AGENT_REALM, St),
    lists:foldl(
        fun(Way, St1) ->
            {lesson, _, _} = Lesson = prove(Cells, Realm, Way, class_proto(Way, Cells, Realm)),
            learn(St1, Lesson)
        end, St, lists:seq(?ARRAY, ?MATCHES)).

iterator_proto(?GENERATOR, Realm) ->
    element(?BUILTINPAIR_PROTOTYPE, element(?REALM_GENERATOR, Realm));
iterator_proto(Way, Realm) ->
    {_, IterProto, _, _} = made_as(Way),
    element(IterProto, Realm).

chain(_, ?NONE) -> [];
chain(Cells, {?SOME, Id}) ->
    [Id | chain(Cells, element(?SOBJECT_PROTO, arc_rt_arena_ffi:get(Id, Cells)))].
