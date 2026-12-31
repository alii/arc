%% iterator kernels for aot and the interpreter; exports may answer miss
-module(arc_rt_lang_ffi).
-export([plain_iter_record/2, array_iter_start/2, array_iter_next/2, is_array_iter/1,
         array_iter_parts/1, array_iter_record/4, array_iter_proto/2,
         view_iter_start/3,
         stack_record/1, array_spread/2, iter_step/2, for_of_next/2, unpack_array/3,
         unpack_array/4]).


-include("arc_rt_layout.hrl").


plain_iter_record(St, {?ITERATORRECORD_TAG, Iter, Next} = R) ->
    {plain_record, false, R,
     native(element(?AGENT_CELLS, St), Iter, Next)};
plain_iter_record(St, {?HANDLE_TAG, Id}) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, ?ORDINARY, _,
         #{?KEY_ID(?DONE_KEY) := {_, DoneP}, ?KEY_ID(?ITERATOR_KEY) := {_, IterP}, ?KEY_ID(?NEXT_KEY) := {_, NextP}},
         _, _, _}
          when element(1, DoneP) =:= ?DATAPROPERTY_TAG,
               element(1, IterP) =:= ?DATAPROPERTY_TAG,
               element(1, NextP) =:= ?DATAPROPERTY_TAG ->
            Iter = element(?DATAPROPERTY_VALUE, IterP),
            Next = element(?DATAPROPERTY_VALUE, NextP),
            Done = arc_rt_val_ffi:to_boolean(element(?DATAPROPERTY_VALUE, DoneP)),
            {plain_record, Done, {?ITERATORRECORD_TAG, Iter, Next},
             native(Cells, Iter, Next)};
        _ -> record_miss
    end;
plain_iter_record(_, _) -> record_miss.

native(Cells, {?HANDLE_TAG, IId} = IterH, {?HANDLE_TAG, NId}) ->
    case arc_rt_arena_ffi:probe(NId, Cells) of
        NCell when element(1, NCell) =:= ?SOBJECT_TAG ->
            case element(?SOBJECT_KIND, NCell) of
                {?NATIVEFN_TAG, {?ITERATORN_TAG, Which}, _, _, _} ->
                    {native_next, Which, IterH};
                {?NATIVEFN_TAG, ?TOKEN_GENERATOR_NEXT, _, _, _} ->
                    case arc_rt_arena_ffi:probe(IId, Cells) of
                        ICell when element(1, ICell) =:= ?SOBJECT_TAG,
                                   element(1, element(?SOBJECT_KIND, ICell))
                                       =:= ?GENERATOROBJ_TAG ->
                            {native_generator,
                             element(?GENERATOROBJ_DATA,
                                     element(?SOBJECT_KIND, ICell))};
                        _ -> native_miss
                    end;
                _ -> native_miss
            end;
        _ -> native_miss
    end;
native(_, _, _) -> native_miss.

%% the store with the iterator in scope moved to Index
-define(AT_INDEX(Index),
        setelement(?AGENT_CELLS, St,
                   arc_rt_arena_ffi:set(
                     IterId,
                     setelement(?SOBJECT_KIND, IterCell, {Tag, Target, Index, Kind}),
                     Cells))).
-define(ADVANCE(Index, Done, V), {advanced, Done, V, ?AT_INDEX(Index)}).
-define(ADVANCE_PAIR(Index, K, V), {pair_advanced, K, V, ?AT_INDEX(Index)}).

%% steps a native iterator object in place when that observes nothing; -1 is done
iter_step(St, {?ITERATORRECORD_TAG, {?HANDLE_TAG, IterId}, {?HANDLE_TAG, NextId}}) ->
    iter_step_ids(St, element(?AGENT_CELLS, St), IterId, NextId);
iter_step(St, {?HANDLE_TAG, RecId}) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(RecId, Cells) of
        {?SOBJECT_TAG, ?ORDINARY, _,
         #{?KEY_ID(?ITERATOR_KEY) := {_, IP}, ?KEY_ID(?NEXT_KEY) := {_, NP}}, _, _, _}
          when element(1, IP) =:= ?DATAPROPERTY_TAG,
               element(1, NP) =:= ?DATAPROPERTY_TAG ->
            case {element(?DATAPROPERTY_VALUE, NP), element(?DATAPROPERTY_VALUE, IP)} of
                {{?HANDLE_TAG, NextId}, {?HANDLE_TAG, IterId}} ->
                    iter_step_ids(St, Cells, IterId, NextId);
                _ -> iter_miss
            end;
        _ -> iter_miss
    end;
iter_step(_, _) -> iter_miss.

iter_step_ids(St, Cells, IterId, NextId) ->
    case arc_rt_arena_ffi:get(IterId, Cells) of
        IterCell when element(1, IterCell) =:= ?SOBJECT_TAG ->
            iter_step_with(native_token(arc_rt_arena_ffi:get(NextId, Cells)),
                           element(?SOBJECT_KIND, IterCell),
                           St, Cells, IterId, IterCell);
        _ -> iter_miss
    end.

iter_step_with(?TOKEN_GENERATOR_NEXT, {?GENERATOROBJ_TAG, DataH}, _, _, _, _) ->
    {resume_generator, DataH};
iter_step_with(?TOKEN_ARRAY_ITER_NEXT, {?ARRAYITERATOR_TAG, _, Index, _}, St, _, _, _)
  when Index < 0 ->
    {advanced, true, undefined, St};
iter_step_with(?TOKEN_MAP_ITER_NEXT, {?MAPITERATOR_TAG, _, Index, _}, St, _, _, _)
  when Index < 0 ->
    {advanced, true, undefined, St};
iter_step_with(?TOKEN_SET_ITER_NEXT, {?SETITERATOR_TAG, _, Index, _}, St, _, _, _)
  when Index < 0 ->
    {advanced, true, undefined, St};
iter_step_with(?TOKEN_ARRAY_ITER_NEXT,
               {?ARRAYITERATOR_TAG = Tag, {?HANDLE_TAG, T} = Target, Index, Kind},
               St, Cells, IterId, IterCell) ->
    case arc_rt_arena_ffi:get(T, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _, _} when Index >= Len ->
            ?ADVANCE(-1, true, undefined);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _, _} when Kind =:= ?ARRAYITER_KEYS ->
            ?ADVANCE(Index + 1, false, Index);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, _, Els, _} ->
            case map_size(Props) =/= 0
                 andalso is_map_key(?INDEX_SLOT(Index), Props) of
                true -> iter_miss;
                false ->
                    case elem_at(Els, Index) of
                        ?ELEMS_HOLE -> iter_miss;
                        V when Kind =:= ?ARRAYITER_VALUES -> ?ADVANCE(Index + 1, false, V);
                        V -> ?ADVANCE_PAIR(Index + 1, Index, V)
                    end
            end;
        %% its length is a property like any other, and mapped ones read elsewhere
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, Mapped}, _,
         #{?KEY_ID(?LENGTH_KEY) := {_, {?DATAPROPERTY_TAG, Len, _, _, _, _}}} = Props,
         _, Els, _}
          when is_integer(Len), Kind =:= ?ARRAYITER_VALUES,
               (Mapped =:= ?NONE orelse Mapped =:= {?SOME, []}) ->
            if
                Index >= Len -> ?ADVANCE(-1, true, undefined);
                is_map_key(?INDEX_SLOT(Index), Props) -> iter_miss;
                true ->
                    case elem_at(Els, Index) of
                        ?ELEMS_HOLE -> iter_miss;
                        V -> ?ADVANCE(Index + 1, false, V)
                    end
            end;
        _ -> iter_miss
    end;
iter_step_with(?TOKEN_MAP_ITER_NEXT,
               {?MAPITERATOR_TAG = Tag, {?HANDLE_TAG, T} = Target, Index, Kind},
               St, Cells, IterId, IterCell) ->
    case arc_rt_arena_ffi:get(T, Cells) of
        {?SOBJECT_TAG, {?MAPOBJ_TAG, Entries}, _, _, _, _, _} ->
            case arc_ordered_entries_ffi:next_from(Entries, Index) of
                ?NONE -> ?ADVANCE(-1, true, undefined);
                {?SOME, {Next, _, V}} when Kind =:= ?MAPITER_VALUES ->
                    ?ADVANCE(Next, false, V);
                {?SOME, {Next, MK, _}} when Kind =:= ?MAPITER_KEYS ->
                    ?ADVANCE(Next, false, arc_rt_val_ffi:map_key_value(MK));
                {?SOME, {Next, MK, V}} ->
                    ?ADVANCE_PAIR(Next, arc_rt_val_ffi:map_key_value(MK), V)
            end;
        _ -> iter_miss
    end;
iter_step_with(?TOKEN_SET_ITER_NEXT,
               {?SETITERATOR_TAG = Tag, {?HANDLE_TAG, T} = Target, Index, Kind},
               St, Cells, IterId, IterCell) ->
    case arc_rt_arena_ffi:get(T, Cells) of
        {?SOBJECT_TAG, {?SETOBJ_TAG, Entries}, _, _, _, _, _} ->
            case arc_ordered_entries_ffi:next_from(Entries, Index) of
                ?NONE -> ?ADVANCE(-1, true, undefined);
                {?SOME, {Next, _, V}} when Kind =:= ?SETITER_VALUES ->
                    ?ADVANCE(Next, false, V);
                {?SOME, {Next, _, V}} -> ?ADVANCE_PAIR(Next, V, V)
            end;
        _ -> iter_miss
    end;
iter_step_with(_, _, _, _, _, _) -> iter_miss.

%% unobserved for-of state {arc_iter, Target, Index, NextFn, View}; strings index by byte
array_iter_start(St, {?HANDLE_TAG, Id} = V) ->
    Realm = element(?AGENT_REALM, St),
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, Proto, _, [], _, _} ->
            pristine(Realm, Cells, V, Proto, ?REALM_ARRAY, ?REALM_ARRAY_ITER_PROTO,
                     ?TOKEN_ARRAY_VALUES, ?TOKEN_ARRAY_ITER_NEXT, ?VIEW_VALUES);
        {?SOBJECT_TAG, {?MAPOBJ_TAG, _}, Proto, _, [], _, _} ->
            pristine(Realm, Cells, V, Proto, ?REALM_MAP, ?REALM_MAP_ITER_PROTO,
                     ?TOKEN_MAP_ENTRIES, ?TOKEN_MAP_ITER_NEXT, ?VIEW_ENTRIES);
        {?SOBJECT_TAG, {?SETOBJ_TAG, _}, Proto, _, [], _, _} ->
            pristine(Realm, Cells, V, Proto, ?REALM_SET, ?REALM_SET_ITER_PROTO,
                     ?TOKEN_SET_VALUES, ?TOKEN_SET_ITER_NEXT, ?VIEW_VALUES);
        _ -> miss
    end;
array_iter_start(St, S) when ?IS_STR(S) ->
    Realm = element(?AGENT_REALM, St),
    Cells = element(?AGENT_CELLS, St),
    Proto = {?SOME, element(?BUILTINPAIR_PROTOTYPE, element(?REALM_STRING, Realm))},
    pristine(Realm, Cells, S, Proto, ?REALM_STRING, ?REALM_STRING_ITER_PROTO,
             ?TOKEN_STRING_ITER, ?TOKEN_STRING_ITER_NEXT, ?VIEW_VALUES);
array_iter_start(_, _) -> miss.

%% V's @@iterator and the iterator prototype's next are still the intrinsics
pristine(Realm, Cells, V, Proto, Class, IterProto, IterTok, NextTok, View) ->
    {?HANDLE_TAG, CP} = element(?BUILTINPAIR_PROTOTYPE, element(Class, Realm)),
    {?HANDLE_TAG, IP} = element(IterProto, Realm),
    case Proto =:= {?SOME, {?HANDLE_TAG, CP}} of
        false -> miss;
        true ->
            case {arc_rt_arena_ffi:get(CP, Cells), arc_rt_arena_ffi:get(IP, Cells)} of
                {{?SOBJECT_TAG, _, _, _, Syms, _, _},
                 {?SOBJECT_TAG, _, _, #{?KEY_ID(?NEXT_KEY) := {_, NP}}, _, _, _}}
                  when element(1, NP) =:= ?DATAPROPERTY_TAG ->
                    N = element(?DATAPROPERTY_VALUE, NP),
                    case lists:keyfind(?SYMBOL_ITERATOR, 1, Syms) of
                        {_, VP} when element(1, VP) =:= ?DATAPROPERTY_TAG ->
                            case token_of(Cells, element(?DATAPROPERTY_VALUE, VP)) =:= IterTok
                                 andalso token_of(Cells, N) =:= NextTok of
                                true -> {?ARC_ITER, V, 0, N, View};
                                false -> miss
                            end;
                        _ -> miss
                    end;
                _ -> miss
            end
    end.

%% the record for V.keys(), V.values() or V.entries(), when the call and
%% GetIterator on its result observe nothing
view_iter_start(St, {?HANDLE_TAG, Id} = V, View) ->
    Cells = element(?AGENT_CELLS, St),
    Key = view_key(View),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {Tag, _}, Proto, Props, _, _, _} when not is_map_key(?KEY_ID(Key), Props) ->
            case view_class(Tag, View) of
                {Class, IterProto, ViewTok, NextTok, As} ->
                    view_pristine(element(?AGENT_REALM, St), Cells, V, Proto, Class,
                                  IterProto, Key, ViewTok, NextTok, As);
                miss -> miss
            end;
        _ -> miss
    end;
view_iter_start(_, _, _) -> miss.

view_key(?VIEW_KEYS) -> ?KEYS_KEY;
view_key(?VIEW_VALUES) -> ?VALUES_KEY;
view_key(?VIEW_ENTRIES) -> ?ENTRIES_KEY.

%% Set.prototype.keys is the values function
view_class(?ARRAYOBJ_TAG, View) ->
    {?REALM_ARRAY, ?REALM_ARRAY_ITER_PROTO,
     case View of
         ?VIEW_KEYS -> ?TOKEN_ARRAY_KEYS;
         ?VIEW_VALUES -> ?TOKEN_ARRAY_VALUES;
         ?VIEW_ENTRIES -> ?TOKEN_ARRAY_ENTRIES
     end,
     ?TOKEN_ARRAY_ITER_NEXT, View};
view_class(?MAPOBJ_TAG, View) ->
    {?REALM_MAP, ?REALM_MAP_ITER_PROTO,
     case View of
         ?VIEW_KEYS -> ?TOKEN_MAP_KEYS;
         ?VIEW_VALUES -> ?TOKEN_MAP_VALUES;
         ?VIEW_ENTRIES -> ?TOKEN_MAP_ENTRIES
     end,
     ?TOKEN_MAP_ITER_NEXT, View};
view_class(?SETOBJ_TAG, ?VIEW_ENTRIES) ->
    {?REALM_SET, ?REALM_SET_ITER_PROTO, ?TOKEN_SET_ENTRIES, ?TOKEN_SET_ITER_NEXT,
     ?VIEW_ENTRIES};
view_class(?SETOBJ_TAG, _) ->
    {?REALM_SET, ?REALM_SET_ITER_PROTO, ?TOKEN_SET_VALUES, ?TOKEN_SET_ITER_NEXT,
     ?VIEW_VALUES};
view_class(_, _) -> miss.

%% the view method, the iterator's inherited @@iterator and its next are the intrinsics
view_pristine(Realm, Cells, V, Proto, Class, IterProto, Key, ViewTok, NextTok, View) ->
    {?HANDLE_TAG, CP} = element(?BUILTINPAIR_PROTOTYPE, element(Class, Realm)),
    {?HANDLE_TAG, IP} = element(IterProto, Realm),
    {?HANDLE_TAG, Base} = BaseH = element(?REALM_ITERATOR_PROTO, Realm),
    case Proto =:= {?SOME, {?HANDLE_TAG, CP}} of
        false -> miss;
        true ->
            case {arc_rt_arena_ffi:get(CP, Cells), arc_rt_arena_ffi:get(IP, Cells),
                  arc_rt_arena_ffi:get(Base, Cells)} of
                {{?SOBJECT_TAG, _, _, #{Key := MP}, _, _, _},
                 {?SOBJECT_TAG, _, {?SOME, BaseH}, #{?KEY_ID(?NEXT_KEY) := {_, NP}}, IterSyms, _, _},
                 {?SOBJECT_TAG, _, _, _, BaseSyms, _, _}}
                  when element(1, MP) =:= ?DATAPROPERTY_TAG,
                       element(1, NP) =:= ?DATAPROPERTY_TAG ->
                    N = element(?DATAPROPERTY_VALUE, NP),
                    case lists:keyfind(?SYMBOL_ITERATOR, 1, BaseSyms) of
                        {_, SP} when element(1, SP) =:= ?DATAPROPERTY_TAG ->
                            case (not lists:keymember(?SYMBOL_ITERATOR, 1, IterSyms))
                                 andalso token_of(Cells, element(?DATAPROPERTY_VALUE, SP))
                                         =:= ?TOKEN_RETURN_THIS
                                 andalso token_of(Cells, element(?DATAPROPERTY_VALUE, MP))
                                         =:= ViewTok
                                 andalso token_of(Cells, N) =:= NextTok of
                                true -> {?ARC_ITER, V, 0, N, View};
                                false -> miss
                            end;
                        _ -> miss
                    end;
                _ -> miss
            end
    end.

token_of(Cells, {?HANDLE_TAG, Id}) -> native_token(arc_rt_arena_ffi:get(Id, Cells));
token_of(_, _) -> none.

native_token(Cell) -> ?NATIVE_TOKEN(Cell).

elem_at(Els, Idx) -> ?ELEM_AT(Els, Idx).

stack_record({?ITERATORRECORD_TAG, _, _} = R) -> {?SOME, R};
stack_record(_) -> ?NONE.

is_array_iter({?ARC_ITER, _, _, _, _}) -> true;
is_array_iter(_) -> false.

%% holes and index props go the long way
array_iter_next(St, {?ARC_ITER, {?HANDLE_TAG, T}, I, _, View} = R) ->
    case arc_rt_arena_ffi:get(T, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _, _} when I >= Len ->
            {iter_step, true, undefined, undefined};
        {?SOBJECT_TAG, {Tag, Entries}, _, _, _, _, _}
          when Tag =:= ?MAPOBJ_TAG; Tag =:= ?SETOBJ_TAG ->
            case arc_ordered_entries_ffi:next_from(Entries, I) of
                ?NONE -> {iter_step, true, undefined, undefined};
                {?SOME, {Next, _, V}} when View =:= ?VIEW_VALUES ->
                    {iter_step, false, V, setelement(3, R, Next)};
                {?SOME, {Next, _, V}} when Tag =:= ?SETOBJ_TAG ->
                    {iter_pair, V, V, setelement(3, R, Next)};
                {?SOME, {Next, MK, _}} when View =:= ?VIEW_KEYS ->
                    {iter_step, false, arc_rt_val_ffi:map_key_value(MK),
                     setelement(3, R, Next)};
                {?SOME, {Next, MK, V}} ->
                    {iter_pair, arc_rt_val_ffi:map_key_value(MK), V,
                     setelement(3, R, Next)}
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _, _} when View =:= ?VIEW_KEYS ->
            {iter_step, false, I, setelement(3, R, I + 1)};
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, _, Els, _} ->
            case map_size(Props) =/= 0
                 andalso is_map_key(?INDEX_SLOT(I), Props) of
                true -> iter_miss;
                false ->
                    case elem_at(Els, I) of
                        ?ELEMS_HOLE -> iter_miss;
                        V when View =:= ?VIEW_VALUES ->
                            {iter_step, false, V, setelement(3, R, I + 1)};
                        V -> {iter_pair, I, V, setelement(3, R, I + 1)}
                    end
            end;
        _ -> iter_miss
    end;
array_iter_next(_, {?ARC_ITER, S, Off, _, _} = R) when ?IS_STR(S) ->
    case arc_rt_js_string_ffi:text(S) of
        <<_:Off/binary, C, _/binary>> when C < 16#80 ->
            {iter_step, false, ?ASCII_CHAR(C), setelement(3, R, Off + 1)};
        <<_:Off/binary, C/utf8, _/binary>> ->
            Ch = <<C/utf8>>,
            {iter_step, false, arc_rt_js_string_ffi:from_text(Ch),
             setelement(3, R, Off + byte_size(Ch))};
        _ -> {iter_step, true, undefined, undefined}
    end;
array_iter_next(_, _) -> iter_miss.

for_of_next(St, {?ARC_ITER, _, _, _, _} = R) ->
    case array_iter_next(St, R) of
        {iter_step, Done, V, R2} -> {{Done, V, R2}, St};
        {iter_pair, K, V, R2} ->
            {Pair, St2} = 'arc@rt@obj':new_array(St, [K, V]),
            {{false, Pair, R2}, St2};
        iter_miss -> 'arc@rt@lang':array_iter_next_general(St, R)
    end;
for_of_next(St, undefined) -> {{true, undefined, undefined}, St};
for_of_next(St, R) ->
    case iter_step(St, R) of
        {advanced, false, V, St1} -> {{false, V, R}, St1};
        {advanced, true, V, St1} -> {{true, V, undefined}, St1};
        {pair_advanced, K, V, St1} ->
            {Pair, St2} = 'arc@rt@obj':new_array(St1, [K, V]),
            {{false, Pair, R}, St2};
        {resume_generator, DataH} ->
            case 'arc@rt@lang':generator_step(St, R, DataH) of
                {{?SOME, V}, St2} -> {{false, V, R}, St2};
                {?NONE, St2} -> {{true, undefined, undefined}, St2}
            end;
        iter_miss ->
            case 'arc@rt@lang':iter_next(St, R) of
                {{true, V}, St2} -> {{true, V, undefined}, St2};
                {{false, V}, St2} -> {{false, V, R}, St2}
            end
    end.

%% the intrinsic prototype a materialised iterator for this record would get
array_iter_proto(St, R) ->
    element(iter_proto_ix(St, R), element(?AGENT_REALM, St)).

iter_proto_ix(_, {?ARC_ITER, S, _, _, _}) when ?IS_STR(S) -> ?REALM_STRING_ITER_PROTO;
iter_proto_ix(St, {?ARC_ITER, {?HANDLE_TAG, T}, _, _, _}) ->
    Cells = element(?AGENT_CELLS, St),
    case element(?SOBJECT_KIND, arc_rt_arena_ffi:get(T, Cells)) of
        {?MAPOBJ_TAG, _} -> ?REALM_MAP_ITER_PROTO;
        {?SETOBJ_TAG, _} -> ?REALM_SET_ITER_PROTO;
        _ -> ?REALM_ARRAY_ITER_PROTO
    end.


array_iter_parts({?ARC_ITER, T, I, N, View}) -> {T, I, N, View}.

array_iter_record(T, I, N, View) -> {?ARC_ITER, T, I, N, View}.

unpack_array(St, V, N) ->
    case unpack_array(St, V, N, []) of
        miss -> miss;
        L -> list_to_tuple(L)
    end.

%% the first N elements pushed onto Tail, when destructuring observes nothing
unpack_array(St, {?HANDLE_TAG, Id} = V, N, Tail) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _}
          when map_size(Props) =:= 0 ->
            case array_iter_start(St, V) =/= miss
                 andalso lacks_return(
                           Cells,
                           {?SOME, element(?REALM_ARRAY_ITER_PROTO,
                                           element(?AGENT_REALM, St))}) of
                true -> unpack(Els, Len, N - 1, Tail);
                false -> miss
            end;
        _ -> miss
    end;
unpack_array(_, _, _, _) -> miss.

unpack(_, _, I, Acc) when I < 0 -> Acc;
unpack(Els, Len, I, Acc) when I >= Len -> unpack(Els, Len, I - 1, [undefined | Acc]);
unpack(Els, Len, I, Acc) ->
    case elem_at(Els, I) of
        ?ELEMS_HOLE -> miss;
        V -> unpack(Els, Len, I - 1, [V | Acc])
    end.

%% §7.4.11 has no return method to call
lacks_return(_, ?NONE) -> true;
lacks_return(Cells, {?SOME, {?HANDLE_TAG, Id}}) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, _, _, _}
          when ?IS_PLAIN_KIND(Kind), not is_map_key(?KEY_ID(?RETURN_KEY), Props) ->
            lacks_return(Cells, Proto);
        _ -> false
    end.

%% every element of a plain hole-free array or character of a string, when
%% iterating it observes nothing
array_spread(St, V) ->
    case array_iter_start(St, V) of
        {?ARC_ITER, S, _, _, _} when ?IS_STR(S) -> {spread, arc_rt_js_string_ffi:chars(S)};
        {?ARC_ITER, {?HANDLE_TAG, T}, _, _, _} ->
            Cells = element(?AGENT_CELLS, St),
            case arc_rt_arena_ffi:get(T, Cells) of
                {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _}
                  when map_size(Props) =:= 0 ->
                    dense_list(Els, Len);
                _ -> spread_miss
            end;
        _ -> spread_miss
    end.

dense_list(_, 0) -> {spread, []};
dense_list({?ELEMS_DENSE, A}, Len) ->
    case arc_tree_array_ffi:size(A) of
        Len ->
            L = arc_tree_array_ffi:to_list(A),
            case lists:member(?ELEMS_HOLE, L) of
                true -> spread_miss;
                false -> {spread, L}
            end;
        _ -> spread_miss
    end;
dense_list({?ELEMS_SHIFTED, Off, A}, Len) ->
    case arc_tree_array_ffi:range_list(A, Off, Len) of
        {?SOME, L} -> {spread, L};
        ?NONE -> spread_miss
    end;
dense_list(_, _) -> spread_miss.
