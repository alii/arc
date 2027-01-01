%% {ordered_entries, Entries, Order, NextSeq, First, Base}: Entries has each key's
%% {Seq, Value}. Order has the key at each seq, in an arc_tree_array whose slot 0
%% is for Base, or in a map when there is none or most would be holes. No live entry is
%% before First, so a table emptied from the front, as a queue or a cache is,
%% needn't be searched for its first entry
-module(arc_ordered_entries_ffi).
-export([insert/3, delete/2, clear/1, next_from/2, from_list/1, to_list/2]).

-include("../rt/arc_rt_layout.hrl").

%% fewer slots than this are not worth moving
-define(FEW, 64).

%% a cursor from before goes on with what is added next
clear({ordered_entries, _, _, Seq, _, _}) -> {ordered_entries, #{}, #{}, Seq, Seq, Seq}.

from_list(KVs) ->
    {Seqd, N} = lists:mapfoldl(fun({K, V}, Seq) -> {{K, {Seq, V}}, Seq + 1} end, 0, KVs),
    case maps:from_list(Seqd) of
        Entries when map_size(Entries) =:= N, N > 0 ->
            Order = arc_tree_array_ffi:trie_from_list([K || {K, _} <- KVs]),
            {ordered_entries, Entries, Order, N, 0, 0};
        _ ->
            lists:foldl(fun({K, V}, Table) -> insert(Table, K, V) end,
                        {ordered_entries, #{}, #{}, 0, 0, 0}, KVs)
    end.

%% the live entries at or after Cursor, in order
to_list({ordered_entries, Entries, Order, _, First, Base}, Cursor)
  when Cursor =< First, First =:= Base, not is_map(Order) ->
    [{K, element(2, map_get(K, Entries))}
     || K <- arc_tree_array_ffi:to_list(Order), K =/= ?ELEMS_HOLE];
to_list(Table, Cursor) ->
    case next_from(Table, Cursor) of
        ?NONE -> [];
        {?SOME, {Cursor1, K, V}} -> [{K, V} | to_list(Table, Cursor1)]
    end.

insert({ordered_entries, Entries, Order, NextSeq, First, Base}, K, V) ->
    case Entries of
        #{K := {Seq, _}} ->
            {ordered_entries, Entries#{K := {Seq, V}}, Order, NextSeq, First, Base};
        _ when Order =:= #{} ->
            {ordered_entries, Entries#{K => {NextSeq, V}}, {K}, NextSeq + 1, NextSeq, NextSeq};
        _ ->
            I = NextSeq - Base,
            Order1 = case Order of
                {?VEC_TAG, I, S, N, HotIx, Hot} when I bsr 4 =:= HotIx ->
                    {?VEC_TAG, I + 1, S, N, HotIx, setelement((I band 15) + 1, Hot, K)};
                #{} -> Order#{NextSeq => K};
                _ -> arc_tree_array_ffi:set(I, K, Order)
            end,
            {ordered_entries, Entries#{K => {NextSeq, V}}, Order1, NextSeq + 1, First, Base}
    end.

delete({ordered_entries, Entries, Order, NextSeq, First, Base} = Table, K) ->
    case Entries of
        #{K := {Seq, _}} ->
            Entries1 = maps:remove(K, Entries),
            Order1 = case is_map(Order) of
                false -> arc_tree_array_ffi:reset(Seq - Base, Order);
                true -> maps:remove(Seq, Order)
            end,
            First1 = case Seq of
                First -> first_live(Order1, Seq + 1, NextSeq, Base);
                _ -> First
            end,
            {true, fitted(Entries1, Order1, NextSeq, First1, Base)};
        _ -> {false, Table}
    end.

first_live(Order, Seq, NextSeq, Base) when Seq < NextSeq ->
    case key_at(Order, Seq, Base) of
        ?ELEMS_HOLE -> first_live(Order, Seq + 1, NextSeq, Base);
        _ -> Seq
    end;
first_live(_, Seq, _, _) -> Seq.

key_at(Order, Seq, Base) when not is_map(Order) ->
    arc_tree_array_ffi:get_or_hole(Seq - Base, Order);
key_at(Order, Seq, _) ->
    case Order of
        #{Seq := K} -> K;
        _ -> ?ELEMS_HOLE
    end.

%% drops the slots before First when they are as many as the rest
fitted(Entries, Order, NextSeq, First, Base)
  when First - Base >= ?FEW, First - Base >= NextSeq - First, not is_map(Order) ->
    {0, Order1} = arc_tree_array_ffi:moved(First - Base, Order),
    {ordered_entries, Entries, Order1, NextSeq, First, First};
fitted(Entries, Order, NextSeq, First, Base)
  when NextSeq - Base >= ?FEW, map_size(Entries) * 8 < NextSeq - Base, not is_map(Order) ->
    Seqs = #{Seq => K || K := {Seq, _} <- Entries},
    {ordered_entries, Entries, Seqs, NextSeq, First, Base};
fitted(Entries, Order, NextSeq, First, Base) ->
    {ordered_entries, Entries, Order, NextSeq, First, Base}.

%% the first live entry at or after Cursor, with the cursor past it
next_from({ordered_entries, Entries, Order, NextSeq, First, Base}, Cursor) ->
    case first_live(Order, max(Cursor, First), NextSeq, Base) of
        NextSeq -> none;
        Seq when Seq > NextSeq -> none;
        Seq ->
            K = key_at(Order, Seq, Base),
            #{K := {_, V}} = Entries,
            {some, {Seq + 1, K, V}}
    end.
