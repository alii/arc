%% iterator kernels for aot and the interpreter; exports may answer miss
-module(arc_rt_lang_ffi).
-export([plain_iter_record/2, array_iter_start/2, is_started/1, array_iter_next/2,
         is_array_iter/1, array_iter_parts/1, array_iter_record/4, array_iter_proto/2,
         view_iter_start/3,
         stack_record/1, iter_step/2, iter_step_with/6, plain_result/2, for_of_next/2, unpack_array/3,
         unpack_array/4, unpack_pair/5]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").


plain_iter_record(St, {?ITERATORRECORD_TAG, Iter, Next} = R) ->
    {plain_record, false, R,
     native(element(?AGENT_CELLS, St), Iter, Next)};
plain_iter_record(St, Id) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, ?ORDINARY, _,
         #{?KEY_ID(?DONE_KEY) := [Done | _], ?KEY_ID(?ITERATOR_KEY) := [Iter | _],
           ?KEY_ID(?NEXT_KEY) := [Next | _]}, _, _} ->
            {plain_record, arc_rt_val_ffi:to_boolean(Done), {?ITERATORRECORD_TAG, Iter, Next},
             native(Cells, Iter, Next)};
        _ -> record_miss
    end;
plain_iter_record(_, _) -> record_miss.

native(Cells, IterH, NId) when ?IS_HANDLE(NId), ?IS_HANDLE(IterH) ->
    case arc_rt_arena_ffi:probe(NId, Cells) of
        NCell when element(1, NCell) =:= ?SOBJECT_TAG ->
            case element(?SOBJECT_KIND, NCell) of
                {?NATIVEFN_TAG, {?ITERATORN_TAG, Which}, _, _, _, _} ->
                    {native_next, Which, IterH};
                {?NATIVEFN_TAG, ?TOKEN_GENERATOR_NEXT, _, _, _, _} ->
                    case arc_rt_arena_ffi:probe(IterH, Cells) of
                        {?SGENERATOR_TAG, _, _} -> {native_generator, IterH};
                        {?SOBJECT_TAG, {?GENERATOROBJ_TAG, _}, _, _, _, _} ->
                            {native_generator, IterH};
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
-define(ADVANCE_TYPED(Array),
        case arc_rt_buffer_ffi:next_element(Cells, Array, Index) of
            {ok, _} when Kind =:= ?ARRAYITER_KEYS -> ?ADVANCE(Index + 1, false, Index);
            {ok, V} when Kind =:= ?ARRAYITER_VALUES -> ?ADVANCE(Index + 1, false, V);
            {ok, V} -> ?ADVANCE_PAIR(Index + 1, Index, V);
            done -> ?ADVANCE(-1, true, undefined);
            miss -> iter_miss
        end).

%% steps a native iterator object in place when that observes nothing; -1 is done
iter_step(St, {?ITERATORRECORD_TAG, IterId, NextId}) when ?IS_HANDLE(NextId), ?IS_HANDLE(IterId) ->
    iter_step_ids(St, element(?AGENT_CELLS, St), IterId, NextId);
iter_step(St, RecId) when ?IS_HANDLE(RecId) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(RecId, Cells) of
        {?SOBJECT_TAG, ?ORDINARY, _,
         #{?KEY_ID(?ITERATOR_KEY) := [IterId | _],
           ?KEY_ID(?NEXT_KEY) := [NextId | _]}, _, _} when ?IS_HANDLE(NextId), ?IS_HANDLE(IterId) ->
            iter_step_ids(St, Cells, IterId, NextId);
        _ -> iter_miss
    end;
iter_step(_, _) -> iter_miss.

iter_step_ids(St, Cells, IterId, NextId) ->
    case arc_rt_arena_ffi:get(IterId, Cells) of
        IterCell when element(1, IterCell) =:= ?SOBJECT_TAG ->
            iter_step_with(native_token(arc_rt_arena_ffi:get(NextId, Cells)),
                           element(?SOBJECT_KIND, IterCell),
                           St, Cells, IterId, IterCell);
        {?SGENERATOR_TAG, _, _} ->
            case native_token(arc_rt_arena_ffi:get(NextId, Cells)) of
                ?TOKEN_GENERATOR_NEXT -> {resume_generator, IterId};
                _ -> iter_miss
            end;
        _ -> iter_miss
    end.

%% the same for the iterator IterId, whose cell is IterCell and next the builtin Token
iter_step_with(?TOKEN_GENERATOR_NEXT, {?GENERATOROBJ_TAG, _}, _, _, IterId, _) ->
    {resume_generator, IterId};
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
               {?ARRAYITERATOR_TAG = Tag, Target, Index, Kind},
               St, Cells, IterId, IterCell) when ?IS_HANDLE(Target) ->
    case arc_rt_arena_ffi:get(Target, Cells) of
        {?SARGUMENTS_TAG, Items, _, _} when Kind =:= ?ARRAYITER_VALUES ->
            case Index < ?ITEM_COUNT(Items) of
                true -> ?ADVANCE(Index + 1, false, arc_tree_array_ffi:get_or_hole(Index, Items));
                false -> ?ADVANCE(-1, true, undefined)
            end;
        {?SARRAY_TAG, Items, _} ->
            case arc_tree_array_ffi:get_or_hole(Index, Items) of
                ?ELEMS_HOLE ->
                    case Index >= ?ITEM_COUNT(Items) of
                        true -> ?ADVANCE(-1, true, undefined);
                        false when Kind =:= ?ARRAYITER_KEYS -> ?ADVANCE(Index + 1, false, Index);
                        false -> iter_miss
                    end;
                _ when Kind =:= ?ARRAYITER_KEYS -> ?ADVANCE(Index + 1, false, Index);
                V when Kind =:= ?ARRAYITER_VALUES -> ?ADVANCE(Index + 1, false, V);
                V -> ?ADVANCE_PAIR(Index + 1, Index, V)
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _} when Index >= Len ->
            ?ADVANCE(-1, true, undefined);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} when Kind =:= ?ARRAYITER_KEYS ->
            ?ADVANCE(Index + 1, false, Index);
        {?STYPEDARRAY_TAG, _, _, _, _, _} = Array -> ?ADVANCE_TYPED(Array);
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, _, _, _} = Array, _, _, _, _} ->
            ?ADVANCE_TYPED(Array);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, Els, _} ->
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
         #{?KEY_ID(?LENGTH_KEY) := [Len | _]} = Props, Els, _}
          when ?IS_INT(Len), Kind =:= ?ARRAYITER_VALUES,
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
               {?MAPITERATOR_TAG = Tag, Target, Index, Kind},
               St, Cells, IterId, IterCell) when ?IS_HANDLE(Target) ->
    case arc_rt_arena_ffi:get(Target, Cells) of
        {?SOBJECT_TAG, {?MAPOBJ_TAG, Entries}, _, _, _, _} ->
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
               {?SETITERATOR_TAG = Tag, Target, Index, Kind},
               St, Cells, IterId, IterCell) when ?IS_HANDLE(Target) ->
    case arc_rt_arena_ffi:get(Target, Cells) of
        {?SOBJECT_TAG, {?SETOBJ_TAG, Entries}, _, _, _, _} ->
            case arc_ordered_entries_ffi:next_from(Entries, Index) of
                ?NONE -> ?ADVANCE(-1, true, undefined);
                {?SOME, {Next, _, V}} when Kind =:= ?SETITER_VALUES ->
                    ?ADVANCE(Next, false, V);
                {?SOME, {Next, _, V}} -> ?ADVANCE_PAIR(Next, V, V)
            end;
        _ -> iter_miss
    end;
iter_step_with(?TOKEN_MATCHES_NEXT, {?REGEXPSTRINGITERATOR_TAG, _, _}, St, _, IterId, IterCell) ->
    arc_rt_regexp_ffi:next_match(St, IterId, IterCell);
iter_step_with(?TOKEN_STRING_ITER_NEXT, {?STRINGITERATOR_TAG, _, Offset}, St, _, _, _)
  when Offset < 0 ->
    {advanced, true, undefined, St};
iter_step_with(?TOKEN_STRING_ITER_NEXT, {?STRINGITERATOR_TAG, Text, Offset},
               St, Cells, IterId, IterCell) ->
    {Done, V, Next} = case arc_rt_utf8_ffi:char_at_offset(Text, Offset) of
        {?SOME, {Char, After}} -> {false, arc_rt_js_string_ffi:from_text(Char), After};
        ?NONE -> {true, undefined, -1}
    end,
    Moved = setelement(?SOBJECT_KIND, IterCell, {?STRINGITERATOR_TAG, Text, Next}),
    {advanced, Done, V,
     setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(IterId, Moved, Cells))};
iter_step_with({?ITERATORN_TAG, iterator_helper_next}, {?ITERATORHELPEROBJ_TAG, _, _},
               _, _, IterId, _) ->
    {step_helper, IterId};
iter_step_with(_, _, _, _, _, _) -> iter_miss.

plain_result(St, Result) when ?IS_HANDLE(Result) ->
    case arc_rt_arena_ffi:get(Result, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(?DONE_KEY) := {D, DoneAt}, ?KEY_ID(?VALUE_KEY) := {V, ValueAt}}
                  when ?SAME_TEXT(D, ?DONE_KEY), ?SAME_TEXT(V, ?VALUE_KEY) ->
                    case ?SLOT_AT(Cell, DoneAt) of
                        false -> {plain_value, ?SLOT_AT(Cell, ValueAt)};
                        true -> plain_done;
                        _ -> result_miss
                    end;
                _ -> result_miss
            end;
        _ -> result_miss
    end;
plain_result(_, _) -> result_miss.

%% unobserved for-of state {arc_iter, Target, Index, NextFn, View}, where strings index
%% by byte, or a generator's record. {record or miss, agent}
array_iter_start(St, V) -> started(St, arc_rt_iteration_ffi:start(St, V)).

is_started(Record) -> Record =/= miss.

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
array_iter_next(St, {?ARC_ITER, T, I, _, View} = R) when ?IS_HANDLE(T) ->
    case arena_get(T, element(?AGENT_CELLS, St)) of
        {?SARGUMENTS_TAG, Items, _, _} when View =:= ?VIEW_VALUES ->
            case I < ?ITEM_COUNT(Items) of
                true ->
                    V = arc_tree_array_ffi:get_or_hole(I, Items),
                    {iter_step, false, V, setelement(3, R, I + 1)};
                false -> {iter_step, true, undefined, undefined}
            end;
        {?SARRAY_TAG, Items, _} ->
            case arc_tree_array_ffi:get_or_hole(I, Items) of
                ?ELEMS_HOLE ->
                    case I >= ?ITEM_COUNT(Items) of
                        true -> {iter_step, true, undefined, undefined};
                        false when View =:= ?VIEW_KEYS ->
                            {iter_step, false, I, setelement(3, R, I + 1)};
                        false -> iter_miss
                    end;
                _ when View =:= ?VIEW_KEYS -> {iter_step, false, I, setelement(3, R, I + 1)};
                V when View =:= ?VIEW_VALUES -> {iter_step, false, V, setelement(3, R, I + 1)};
                V -> {iter_pair, I, V, setelement(3, R, I + 1)}
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _} when I >= Len ->
            {iter_step, true, undefined, undefined};
        {?SOBJECT_TAG, {Tag, Entries}, _, _, _, _}
          when Tag =:= ?MAPOBJ_TAG; Tag =:= ?SETOBJ_TAG ->
            case arc_ordered_entries_ffi:next_key(Entries, I) of
                none -> {iter_step, true, undefined, undefined};
                {Next, K} when View =:= ?VIEW_KEYS ->
                    {iter_step, false, arc_rt_val_ffi:map_key_value(K), setelement(3, R, Next)};
                {Next, K} ->
                    V = arc_ordered_entries_ffi:value(K, Entries),
                    case View of
                        ?VIEW_VALUES -> {iter_step, false, V, setelement(3, R, Next)};
                        _ when Tag =:= ?SETOBJ_TAG -> {iter_pair, V, V, setelement(3, R, Next)};
                        _ ->
                            {iter_pair, arc_rt_val_ffi:map_key_value(K), V,
                             setelement(3, R, Next)}
                    end
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} when View =:= ?VIEW_KEYS ->
            {iter_step, false, I, setelement(3, R, I + 1)};
        {?STYPEDARRAY_TAG, _, _, _, _, _} = Array when View =:= ?VIEW_VALUES ->
            typed_step(St, Array, R, I);
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, _, _, _, _} = Array, _, _, _, _}
          when View =:= ?VIEW_VALUES ->
            typed_step(St, Array, R, I);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, Els, _} ->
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
array_iter_next(_, {?ARC_ITER, [{K, V} | Rows], _, _, _} = R) ->
    {iter_pair, K, V, setelement(2, R, Rows)};
array_iter_next(_, {?ARC_ITER, [], _, _, _}) -> {iter_step, true, undefined, undefined};
array_iter_next(_, _) -> iter_miss.

typed_step(St, Array, R, I) ->
    case arc_rt_buffer_ffi:next_element(element(?AGENT_CELLS, St), Array, I) of
        {ok, V} -> {iter_step, false, V, setelement(3, R, I + 1)};
        done -> {iter_step, true, undefined, undefined};
        miss -> iter_miss
    end.

for_of_next(St, {?ARC_ITER, T, I, _, ?VIEW_VALUES} = R) when ?IS_HANDLE(T) ->
    case arena_get(T, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, _} ->
            case arc_tree_array_ffi:get_or_hole(I, Items) of
                ?ELEMS_HOLE -> for_of_further(St, R);
                V -> {{false, V, setelement(3, R, I + 1)}, St}
            end;
        _ -> for_of_further(St, R)
    end;
for_of_next(St, {?ARC_ITER, _, _, _, _} = R) -> for_of_further(St, R);
for_of_next(St, undefined) -> {{true, undefined, undefined}, St};
for_of_next(St, R) ->
    case iter_step(St, R) of
        {advanced, false, V, St1} -> {{false, V, R}, St1};
        {advanced, true, V, St1} -> {{true, V, undefined}, St1};
        {pair_advanced, K, V, St1} ->
            {Pair, St2} = arc_rt_store_ffi:new_array(St1, [K, V]),
            {{false, Pair, R}, St2};
        %% nothing else has such a record, so a throw has nobody to tell
        {resume_generator, Generator} when element(1, R) =:= ?ITERATORRECORD_TAG ->
            case arc_rt_generators_ffi:step(St, Generator, undefined) of
                {{yields, V}, St2} -> {{false, V, R}, St2};
                {{ends, _}, St2} -> {{true, undefined, undefined}, St2};
                {{hands_on, Result}, St2} ->
                    case 'arc@rt@builtins@iter_protocol':value_in(St2, Result) of
                        {{?SOME, V}, St3} -> {{false, V, R}, St3};
                        {?NONE, St3} -> {{true, undefined, undefined}, St3}
                    end
            end;
        {resume_generator, Generator} ->
            case 'arc@rt@lang':generator_step(St, R, Generator) of
                {{?SOME, V}, St2} -> {{false, V, R}, St2};
                {?NONE, St2} -> {{true, undefined, undefined}, St2}
            end;
        {step_helper, Helper} ->
            case arc_rt_helper_steps_ffi:step(St, Helper) of
                {{?SOME, V}, St2} -> {{false, V, R}, St2};
                {?NONE, St2} -> {{true, undefined, undefined}, St2}
            end;
        iter_miss ->
            case compiled_step(St, R) of
                {{?SOME, V}, St2} -> {{false, V, R}, St2};
                {?NONE, St2} -> {{true, undefined, undefined}, St2};
                miss ->
                    case 'arc@rt@lang':iter_next(St, R) of
                        {{true, V}, St2} -> {{true, V, undefined}, St2};
                        {{false, V}, St2} -> {{false, V, R}, St2}
                    end
            end
    end.

%% of an iterator whose next was compiled ahead of time
compiled_step(St, {?ITERATORRECORD_TAG, Iter, Next}) when ?IS_HANDLE(Next) ->
    case arena_get(Next, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, Kind, _, _, _, _} when element(1, Kind) =:= ?COMPILEDFN_TAG ->
            {Result, St1} = arc_rt_call_ic_ffi:getter(St, Next, Iter),
            case plain_result(St1, Result) of
                {plain_value, V} -> {{?SOME, V}, St1};
                plain_done -> {?NONE, St1};
                result_miss -> 'arc@rt@builtins@iter_protocol':value_in(St1, Result)
            end;
        _ -> miss
    end;
compiled_step(_, _) -> miss.

for_of_further(St, R) ->
    case array_iter_next(St, R) of
        {iter_step, Done, V, R2} -> {{Done, V, R2}, St};
        {iter_pair, K, V, R2} ->
            {Pair, St2} = arc_rt_store_ffi:new_array(St, [K, V]),
            {{false, Pair, R2}, St2};
        iter_miss -> 'arc@rt@lang':array_iter_next_general(St, R)
    end.

%% the intrinsic prototype a materialised iterator for this record would get
array_iter_proto(St, R) ->
    element(iter_proto_ix(St, R), element(?AGENT_REALM, St)).

iter_proto_ix(_, {?ARC_ITER, S, _, _, _}) when ?IS_STR(S) -> ?REALM_STRING_ITER_PROTO;
iter_proto_ix(_, {?ARC_ITER, Rows, _, _, _}) when is_list(Rows) -> ?REALM_ARRAY_ITER_PROTO;
iter_proto_ix(St, {?ARC_ITER, T, _, _, _}) when ?IS_HANDLE(T) ->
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
unpack_array(St, Id, N, Tail) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, {A, B}, Proto} when N =:= 2, A =/= ?ELEMS_HOLE, B =/= ?ELEMS_HOLE ->
            unpacked([A, B | Tail], St, Proto);
        {?SARRAY_TAG, Items, Proto} ->
            unpacked(unpack({?ELEMS_DENSE, Items}, ?ITEM_COUNT(Items), N - 1, Tail), St, Proto);
        {?SARGUMENTS_TAG, Items, _, Shared} ->
            unpacked(unpack({?ELEMS_DENSE, Items}, ?ITEM_COUNT(Items), N - 1, Tail), St,
                     element(?REALMSHARED_ARRAY_PROTO, Shared));
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Els, _}
          when not is_map_key(?KEY_ID(?SYMBOL_ITERATOR), Props) ->
            unpacked(unpack(Els, Len, N - 1, Tail), St, Proto);
        _ -> miss
    end;
unpack_array(_, _, _, _) -> miss.

unpacked(miss, _, _) -> miss;
unpacked(Values, St, Proto) ->
    case arc_rt_iteration_ffi:of_array(St, Proto) of
        false -> miss;
        Lesson -> {Values, Lesson}
    end.

%% the same of the array [Key, V], which then needs no making
unpack_pair(St, Key, V, N, Tail) ->
    Array = element(?REALM_ARRAY, element(?AGENT_REALM, St)),
    case arc_rt_iteration_ffi:of_array(St, element(?BUILTINPAIR_AS_PROTO, Array)) of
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
