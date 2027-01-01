%% element kernels; exports may answer miss
-module(arc_rt_elements_ffi).
-export([own_element/3, each/5, map/6, filter/6, reduce/7, until/7, arg_list/2]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").
-compile({inline, [own_read/2, elem_at/2, walked/12]}).

-define(HIT(Expr),
        case Expr of
            ?ELEMS_HOLE -> miss;
            V -> {hit, V}
        end).

own_element(St, {?HANDLE_TAG, Id}, Idx)
  when is_integer(Idx), Idx >= 0, Idx =< ?MAX_ARRAY_INDEX, tuple_size(St) =:= ?AGENT_SIZE ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, _,
         {?ELEMS_DENSE, {?VEC_TAG, Size, Shift, Root, HotIx, _}} = Els, _}
          when Props =:= #{}, Idx < Size, Idx bsr 4 =/= HotIx ->
            case Shift of
                4 -> ?HIT(?IN_NODE(Idx, 0, ?IN_NODE(Idx, 4, Root)));
                8 -> ?HIT(?IN_NODE(Idx, 0, ?IN_NODE(Idx, 4, ?IN_NODE(Idx, 8, Root))));
                12 ->
                    ?HIT(?IN_NODE(Idx, 0, ?IN_NODE(Idx, 4, ?IN_NODE(Idx, 8,
                                                                    ?IN_NODE(Idx, 12, Root)))));
                _ -> own_read(Els, Idx)
            end;
        {?SOBJECT_TAG, Kind, _, Props, _, Els, _}
          when element(1, Kind) =:= ?ARRAYOBJ_TAG;
               element(1, Kind) =:= ?ARGUMENTSOBJ_TAG ->
            if
                Props =:= #{} -> own_read(Els, Idx);
                is_map_key(?INDEX_SLOT(Idx), Props) -> miss;
                true -> own_read(Els, Idx)
            end;
        _ -> miss
    end;
own_element(_, _, _) -> miss.

own_read({?ELEMS_DENSE, T}, Idx)
  when element(1, T) =/= ?VEC_TAG, Idx < tuple_size(T) ->
    case element(Idx + 1, T) of
        ?ELEMS_HOLE -> miss;
        V -> {hit, V}
    end;
own_read(Els, Idx) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> miss;
        V -> {hit, V}
    end.

elem_at(Els, Idx) -> ?ELEM_AT(Els, Idx).

%% Call on each element from Idx on, for as long as they are there to be read without
%% the caller's help. Answers with where it got to: End, or an element left to the caller
each(St, Obj, Idx, End, Call) ->
    {Idx1, _, St1} = stretches(St, Obj, Idx, End, 1, each, Call, undefined),
    {Idx1, St1}.
map(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, map, Call, Acc).
filter(St, Obj, Idx, End, Call, Acc) -> stretches(St, Obj, Idx, End, 1, filter, Call, Acc).
reduce(St, Obj, Idx, End, Step, Call, Acc) ->
    stretches(St, Obj, Idx, End, Step, reduce, Call, Acc).
%% ends at the first element for which the truth of what Call answers is Wanted
until(St, Obj, Idx, End, Step, Call, Wanted) ->
    stretches(St, Obj, Idx, End, Step, Wanted, Call, not_found).

%% between two stretches of a long walk it may collect what the callbacks left behind
-define(STRETCH, 256).

stretches(St, Obj, Idx, End, Step, How, Call, Acc) when (End - Idx) * Step =< ?STRETCH ->
    walk(St, Obj, Idx, End, Step, How, Call, Acc);
stretches(St, Obj, Idx, End, Step, How, Call, Acc) ->
    stretches(St, Obj, Idx, End, Step, How, Call, Acc, Idx, 'arc@rt@gc':watch(St)).

stretches(St, Obj, Idx, End, Step, How, Call, Acc, _, _) when (End - Idx) * Step =< ?STRETCH ->
    walk(St, Obj, Idx, End, Step, How, Call, Acc);
stretches(St, Obj, Idx, End, Step, How, Call, Acc, Seen, Watch) ->
    Stop = Idx + Step * ?STRETCH,
    case walk(St, Obj, Idx, Stop, Step, How, Call, Acc) of
        {Stop, Acc1, St1} ->
            case 'arc@rt@gc':is_watch_due(St1, Watch) of
                true ->
                    Held = case How of
                        reduce -> [Acc1];
                        _ when is_list(Acc1) -> Acc1;
                        _ -> []
                    end,
                    {Watch1, St2} =
                        'arc@rt@gc':collect_watched(St1, Watch, Held, abs(Stop - Seen)),
                    stretches(St2, Obj, Stop, End, Step, How, Call, Acc1, Stop, Watch1);
                false -> stretches(St1, Obj, Stop, End, Step, How, Call, Acc1, Seen, Watch)
            end;
        Stopped -> Stopped
    end.

walk(St, {?HANDLE_TAG, Id} = Obj, Idx, End, Step, How, Call, Acc)
  when Idx =/= End, tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, _, Els, _} = Cell when Props =:= #{} ->
            case run_at(Idx, Els) of
                {Base, Run} ->
                    walk(St, Obj, Idx, End, Step, How, Call, Acc, Idx - Base + 1, Run, Cells, Cell);
                none -> {Idx, Acc, St}
            end;
        Cell ->
            case own_element(St, Obj, Idx) of
                {hit, V} -> walk(St, Obj, Idx, End, Step, How, Call, Acc, 1, {V}, Cells, Cell);
                miss -> {Idx, Acc, St}
            end
    end;
walk(St, _, Idx, _, _, _, _, Acc) -> {Idx, Acc, St}.

%% Run is the part of the array that holds element Idx, in slot K, when the heap is Cells
%% and the array is Cell. A heap is a new tuple after any write
walk(St, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell)
  when Idx =/= End, is_integer(K), 1 =< K, K =< tuple_size(Run) ->
    case element(K, Run) of
        ?ELEMS_HOLE -> {Idx, Acc, St};
        V ->
            {R, St1} = Call(St, case How of
                                    reduce -> [Acc, V, Idx, Obj];
                                    _ -> [V, Idx, Obj]
                                end),
            case How of
                map -> walked(St1, Obj, Idx, End, Step, How, Call, [R | Acc], K, Run, Cells, Cell);
                reduce -> walked(St1, Obj, Idx, End, Step, How, Call, R, K, Run, Cells, Cell);
                each -> walked(St1, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell);
                _ ->
                    case arc_rt_val_ffi:to_boolean(R) of
                        true when How =:= filter ->
                            walked(St1, Obj, Idx, End, Step, How, Call, [V | Acc], K, Run, Cells,
                                   Cell);
                        How -> {Idx, {found, V, Idx}, St1};
                        _ ->
                            walked(St1, Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell)
                    end
            end
    end;
walk(St, Obj, Idx, End, Step, How, Call, Acc, _, _, _, _) ->
    walk(St, Obj, Idx, End, Step, How, Call, Acc).

walked(St, {_, Id} = Obj, Idx, End, Step, How, Call, Acc, K, Run, Cells, Cell) ->
    case element(?AGENT_CELLS, St) of
        Cells ->
            walk(St, Obj, Idx + Step, End, Step, How, Call, Acc, K + Step, Run, Cells, Cell);
        Now ->
            case arena_get(Id, Now) of
                Cell ->
                    walk(St, Obj, Idx + Step, End, Step, How, Call, Acc, K + Step, Run, Now, Cell);
                _ -> walk(St, Obj, Idx + Step, End, Step, How, Call, Acc)
            end
    end.

run_at(Idx, {?ELEMS_DENSE, Slots}) -> arc_tree_array_ffi:run_at(Idx, Slots);
run_at(Idx, {?ELEMS_SHIFTED, Offset, Slots}) when is_integer(Offset) ->
    case arc_tree_array_ffi:run_at(Idx + Offset, Slots) of
        {Base, Run} -> {Base - Offset, Run};
        none -> none
    end;
run_at(_, _) -> none.


%% §7.3.19 createlistfromarraylike for plain arrays and arguments, else miss
arg_list(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _}
          when map_size(Props) =:= 0 ->
            dense_prefix(Els, Len);
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, _}, _,
         #{?KEY_ID(?LENGTH_KEY) := {_, LenProp}, ?KEY_ID(?CALLEE_KEY) := {_, _}} = Props, _, Els, _}
          when map_size(Props) =:= 2,
               element(1, LenProp) =:= ?DATAPROPERTY_TAG,
               is_integer(element(?DATAPROPERTY_VALUE, LenProp)) ->
            dense_prefix(Els, element(?DATAPROPERTY_VALUE, LenProp));
        _ -> miss
    end;
arg_list(_, _) -> miss.

dense_prefix(_, 0) -> {dense_args, []};
dense_prefix({?ELEMS_DENSE, A}, Len) when Len > 0 ->
    case arc_tree_array_ffi:size(A) of
        Len -> hole_free(arc_tree_array_ffi:to_list(A));
        Size when Size > Len ->
            hole_free(lists:sublist(arc_tree_array_ffi:to_list(A), Len));
        _ -> miss
    end;
dense_prefix(_, _) -> miss.

hole_free(L) ->
    case lists:member(?ELEMS_HOLE, L) of
        true -> miss;
        false -> {dense_args, L}
    end.
