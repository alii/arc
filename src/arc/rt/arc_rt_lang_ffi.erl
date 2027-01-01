%% iterator kernels for aot and the interpreter; exports may answer miss
-module(arc_rt_lang_ffi).
-export([plain_iter_record/2, array_iter_start/2, array_iter_next/2, is_array_iter/1,
         array_iter_parts/1, array_iter_record/4, array_iter_proto/2,
         view_iter_start/3,
         stack_record/1, iter_step/2, next_result/3, drained/3, for_of_next/2, plain_iter_result/2, elements_left/2, unpack_array/3,
         unpack_array/4, unpack_pair/5]).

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

%% what the next method Which of an array, a map or a set returns, as an option
next_result(St, {?HANDLE_TAG, IterId}, Which) ->
    Cells = element(?AGENT_CELLS, St),
    Step = case arc_rt_arena_ffi:get(IterId, Cells) of
        IterCell when element(1, IterCell) =:= ?SOBJECT_TAG ->
            iter_step_with({?ITERATORN_TAG, Which}, element(?SOBJECT_KIND, IterCell),
                           St, Cells, IterId, IterCell);
        _ -> iter_miss
    end,
    case Step of
        {advanced, Done, V, St1} -> {?SOME, arc_rt_store_ffi:new_iter_result(St1, V, Done)};
        {pair_advanced, K, V, St1} ->
            {Pair, St2} = 'arc@rt@obj':new_array(St1, [K, V]),
            {?SOME, arc_rt_store_ffi:new_iter_result(St2, Pair, false)};
        _ -> ?NONE
    end;
next_result(_, _, _) -> ?NONE.

%% all that an iterator of a built-in kind has yet to give, or as much of it, last
%% first, as comes without asking its next method
drained(St, Record, Before) ->
    case iter_step(St, Record) of
        {advanced, false, V, St1} -> drained(St1, Record, [V | Before]);
        {advanced, true, _, St1} -> {whole, lists:reverse(Before), St1};
        {pair_advanced, K, V, St1} ->
            {Pair, St2} = 'arc@rt@obj':new_array(St1, [K, V]),
            drained(St2, Record, [Pair | Before]);
        _ -> {partly, Before, St}
    end.

%% unobserved for-of state {arc_iter, Target, Index, NextFn, View}; strings index by
%% byte. {record or miss, agent}
array_iter_start(St, V) -> started(St, arc_rt_iteration_ffi:start(St, V)).

%% the record for V.keys(), V.values() or V.entries(), when the call and
%% GetIterator on its result observe nothing
view_iter_start(St, V, View) ->
    case arc_rt_iteration_ffi:start_view(St, V, View) of
        {learned, Record, _} -> Record;
        Started -> Started
    end.

started(St, {learned, Record, Lesson}) -> {Record, arc_rt_iteration_ffi:learn(St, Lesson)};
started(St, Started) -> {Started, St}.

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
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, {?HANDLE_TAG, Buf}, Kind, Offset, Length},
         _, _, _, _, _} ->
            {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, Storage}, _, _, _, _, _} =
                arc_rt_arena_ffi:get(Buf, element(?AGENT_CELLS, St)),
            case arc_rt_buffer_ffi:element_at(Storage, Kind, Offset, Length, I) of
                miss -> iter_miss;
                V -> {iter_step, false, V, setelement(3, R, I + 1)}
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

%% the values that an iteration of an array has yet to give
elements_left(St, {?ARC_ITER, {?HANDLE_TAG, T}, I, _, ?VIEW_VALUES}) ->
    case arc_rt_arena_ffi:get(T, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _}
          when I < Len, Props =:= #{} -> arc_rt_array_ffi:range(Els, I, Len);
        _ -> ?NONE
    end;
elements_left(_, _) -> ?NONE.

%% what next returned, as an option, when reading done and value runs no getter
plain_iter_result(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SSHAPEDOBJECT_TAG, _, _, Slots, #{?KEY_ID(?DONE_KEY) := {K, DoneAt}} = Offs}
          when ?SAME_TEXT(K, ?DONE_KEY) ->
            case {arc_rt_val_ffi:to_boolean(?SLOT_AT(Slots, DoneAt)), Offs} of
                {true, _} -> {plain_result, ?NONE};
                {false, #{?KEY_ID(?VALUE_KEY) := {VK, At}}} when ?SAME_TEXT(VK, ?VALUE_KEY) ->
                    {plain_result, {?SOME, ?SLOT_AT(Slots, At)}};
                {false, _} -> result_miss
            end;
        _ -> result_miss
    end;
plain_iter_result(_, _) -> result_miss.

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
        {L, _} -> list_to_tuple(L)
    end.

%% the first N elements pushed onto Tail, when destructuring observes nothing, and
%% a lesson when it took proving that
unpack_array(St, {?HANDLE_TAG, Id}, N, Tail) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, [], Els, _} when Props =:= #{} ->
            case arc_rt_iteration_ffi:of_array(St, Proto) of
                false -> miss;
                Lesson ->
                    case unpack(Els, Len, N - 1, Tail) of
                        miss -> miss;
                        L -> {L, Lesson}
                    end
            end;
        _ -> miss
    end;
unpack_array(_, _, _, _) -> miss.

%% the same of the array [Key, V], which then needs no making
unpack_pair(St, Key, V, N, Tail) ->
    Array = element(?REALM_ARRAY, element(?AGENT_REALM, St)),
    case arc_rt_iteration_ffi:of_array(St, {?SOME, element(?BUILTINPAIR_PROTOTYPE, Array)}) of
        false -> miss;
        Lesson ->
            {case N of
                 2 -> [Key, V | Tail];
                 1 -> [Key | Tail];
                 0 -> Tail;
                 _ -> [Key, V | lists:duplicate(N - 2, undefined) ++ Tail]
             end, Lesson}
    end.

unpack(_, _, I, Acc) when I < 0 -> Acc;
unpack({?ELEMS_DENSE, A} = Els, Len, I, Acc)
  when I < Len, I < tuple_size(A), element(1, A) =/= ?VEC_TAG ->
    case element(I + 1, A) of
        ?ELEMS_HOLE -> miss;
        V -> unpack(Els, Len, I - 1, [V | Acc])
    end;
unpack(Els, Len, I, Acc) when I >= Len -> unpack(Els, Len, I - 1, [undefined | Acc]);
unpack(Els, Len, I, Acc) ->
    case elem_at(Els, I) of
        ?ELEMS_HOLE -> miss;
        V -> unpack(Els, Len, I - 1, [V | Acc])
    end.
