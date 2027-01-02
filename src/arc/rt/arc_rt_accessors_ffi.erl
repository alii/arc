%% names that are read or written by a function
-module(arc_rt_accessors_ffi).
-export([find/3]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

%% accessor a plain chain lookup of K finds, else no_accessor
find(St, Id, K) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    walk(Cells, arena_get(Id, Cells), K, ?MAX_PROTO_HOPS);
find(_, _, _) -> no_accessor.

walk(_, _, _, 0) -> no_accessor;
walk(Cells, {?SOBJECT_TAG, Kind, Proto, Props, _, _}, K, Fuel) ->
    case arc_rt_obj_ffi:named_plain(Kind, K) of
        false -> no_accessor;
        true ->
            case Props of
                #{?KEY_ID(K) := {T, {?ACCESSORPROPERTY_TAG, Get, Set, _, _, _}}}
                  when ?IS_TEXT_OF(T, K) ->
                    {accessor, Get, Set};
                #{?KEY_ID(K) := _} -> no_accessor;
                _ -> next(Cells, Proto, K, Fuel)
            end
    end;
walk(Cells, Cell, K, Fuel) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, _}} when ?SAME_TEXT(SK, K) -> no_accessor;
        _ -> next(Cells, ?SHAPED_PROTO(Cell), K, Fuel)
    end;
walk(Cells, {?SARRAY_TAG, _, Proto}, K, Fuel)
  when ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
    next(Cells, Proto, K, Fuel);
walk(Cells, {?SPROMISE_TAG, _, Proto, _}, K, Fuel) ->
    next(Cells, Proto, K, Fuel);
walk(Cells, {?SBUFFER_TAG, _, Proto}, K, Fuel) ->
    next(Cells, {?SOME, Proto}, K, Fuel);
walk(Cells, {?STYPEDARRAY_TAG, _, _, _, _, Proto}, K, Fuel) ->
    case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
        true -> next(Cells, {?SOME, Proto}, K, Fuel);
        false -> no_accessor
    end;
walk(_, _, _, _) -> no_accessor.

next(Cells, {?SOME, P}, K, Fuel) ->
    walk(Cells, arena_get(P, Cells), K, Fuel - 1);
next(_, _, _, _) -> no_accessor.
