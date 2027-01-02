%% What a Map or a Set holds, in one of three forms.
%%
%% {few_entries, Base bsl 3 bor Holes, K1, V1, K2, V2, ...} has up to ?MOST_OF_FEW entries
%% side by side, the first one added as number Base and each further one with the next
%% number, its seq. One deleted behind the first leaves a hole.
%%
%% {Form, Entries, Order, NextSeq, First, Base}: Order has the key at each seq, in
%% an arc_tree_array whose slot 0 is for Base, or in a map when there is none or
%% most would be holes. No live entry is before First, so a table emptied from the
%% front, as a queue or a cache is, needn't be searched for its first entry.
%%
%% Entries has each key's value in the form `appended_entries`, and a key's seq has
%% to be looked for. When that has happened a few times a big table goes over to the
%% form `ordered_entries`, where Entries has each key's {Seq, Value}, and stays in it
%% until it is empty
-module(arc_ordered_entries_ffi).
-export([new/0, get/2, has/2, size/1, next_seq/1, insert/3, delete/2, clear/1, next_from/2,
         next_key/2, keys_from/2, value/2, from_list/1, from_items/2, to_list/2, keys/2, values/2,
         fold/3]).

-include("../rt/arc_rt_layout.hrl").

-compile({inline, [ordered/4, delete_at/7, pair/1, held/1]}).

-define(MOST_OF_FEW, 8).
-define(ROOM_IN_FEW(Table), tuple_size(Table) < 2 * ?MOST_OF_FEW + 2).
%% fewer slots than this are not worth moving
-define(FEW_SLOTS, 64).
%% how many seqs to look for in more slots than that before writing them all down
-define(SEARCHES, 4).
%% the most entries that go into a table in one step
-define(AT_ONCE, 16384).

new() -> empty(0).

%% a cursor from before goes on with what is added next
clear(Table) -> empty(next_seq(Table)).

empty(Seq) -> {?FEW_TAG, Seq bsl 3}.

next_seq(Table) when ?IS_FEW(Table) -> ?FEW_BASE(Table) + ?FEW_SLOT_COUNT(Table);
next_seq(Table) -> element(?ORDERED_NEXT_SEQ, Table).

size(Table) -> ?TABLE_SIZE(Table).

has(K, Table) -> ?TABLE_HAS(K, Table).

get(Table, K) ->
    case value(K, Table) of
        ?ELEMS_HOLE -> ?NONE;
        V -> {?SOME, V}
    end.

%% or a hole
value(K, Table) when ?IS_FEW(Table) ->
    case ?PLACE_IN_FEW(K, Table) of
        0 -> ?ELEMS_HOLE;
        At -> element(At + 1, Table)
    end;
value(K, {?APPENDED_TAG, Entries, _, _, _, _}) ->
    case Entries of
        #{K := V} -> V;
        _ -> ?ELEMS_HOLE
    end;
value(K, {?ORDERED_TAG, Entries, _, _, _, _}) ->
    case Entries of
        #{K := {_, V}} -> V;
        _ -> ?ELEMS_HOLE
    end.

%% a key that comes again keeps its place and gets the later value
from_list(KVs) ->
    N = length(KVs),
    Entries = maps:from_list(KVs),
    if
        map_size(Entries) =/= N, N =< ?MOST_OF_FEW ->
            lists:foldl(fun({K, V}, Table) -> insert(Table, K, V) end, new(), KVs);
        map_size(Entries) =/= N -> in_order(first_keys(KVs, #{}, #{}), Entries);
        N =< ?MOST_OF_FEW -> list_to_tuple([?FEW_TAG, 0 | side_by_side(KVs)]);
        true ->
            Order = arc_tree_array_ffi:trie_from_list([K || {K, _} <- KVs]),
            {?APPENDED_TAG, Entries, Order, N, 0, 0}
    end.

%% a map of JavaScript's pairs of a key and a value, or a set of its values. Many are taken
%% in parts, since the lists on the way to a table hold several times what it does
from_items(Of, Items) ->
    case length(Items) of
        N when N =< ?AT_ONCE -> from_list(entries(Of, Items));
        N -> in_parts(Of, Items, N, #{}, arc_tree_array_ffi:nothing_yet())
    end.

entries(map, Items) -> [pair(Item) || Item <- Items];
entries(set, Items) -> [held(Item) || Item <- Items].

pair({K, _} = Entry) when is_integer(K) -> Entry;
pair({K, V}) -> {arc_rt_val_ffi:map_key(K), V}.

held(V) when is_integer(V) -> {V, V};
%% -0 goes in as 0
held(V) when V == 0 -> {0, 0};
held(V) -> {arc_rt_val_ffi:map_key(V), V}.

in_parts(Of, Items, N, Before, Order) when N > ?AT_ONCE ->
    {Part, Rest} = lists:split(?AT_ONCE, Items),
    {Entries, Order1} = with_part(entries(Of, Part), Before, Order),
    in_parts(Of, Rest, N - ?AT_ONCE, Entries, Order1);
in_parts(Of, Items, _, Before, Order) ->
    {Entries, Order1} = with_part(entries(Of, Items), Before, Order),
    case map_size(Entries) of
        Size when Size =< ?FEW_SLOTS ->
            in_order(arc_tree_array_ffi:to_list(arc_tree_array_ffi:whole(Order1)), Entries);
        Size -> {?APPENDED_TAG, Entries, arc_tree_array_ffi:whole(Order1), Size, 0, 0}
    end.

with_part(KVs, Before, Order) ->
    Entries = maps:merge(Before, maps:from_list(KVs)),
    Keys = case map_size(Entries) - map_size(Before) of
        0 -> [];
        N when N =:= length(KVs) -> [K || {K, _} <- KVs];
        _ -> first_keys(KVs, Before, #{})
    end,
    {Entries, arc_tree_array_ffi:with_more(Keys, Order)}.

%% those that aren't in Before, each where it comes first
first_keys([{K, _} | KVs], Before, Seen) when is_map_key(K, Seen); is_map_key(K, Before) ->
    first_keys(KVs, Before, Seen);
first_keys([{K, _} | KVs], Before, Seen) -> [K | first_keys(KVs, Before, Seen#{K => K})];
first_keys([], _, _) -> [].

in_order(Keys, Entries) when map_size(Entries) =< ?MOST_OF_FEW ->
    list_to_tuple([?FEW_TAG, 0 | side_by_side([{K, map_get(K, Entries)} || K <- Keys])]);
in_order(Keys, Entries) ->
    {?APPENDED_TAG, Entries, arc_tree_array_ffi:trie_from_list(Keys), map_size(Entries), 0, 0}.

side_by_side([{K, V} | KVs]) -> [K, V | side_by_side(KVs)];
side_by_side([]) -> [].

%% the live entries of a table of few from a slot on
pairs(Few, Slot) when Slot >= ?FEW_SLOT_COUNT(Few) -> [];
pairs(Few, Slot) ->
    case ?FEW_KEY(Slot, Few) of
        ?ELEMS_HOLE -> pairs(Few, Slot + 1);
        K -> [{K, ?FEW_VALUE(Slot, Few)} | pairs(Few, Slot + 1)]
    end.

%% the live entries at or after Cursor, in order
to_list(Few, Cursor) when ?IS_FEW(Few) -> pairs(Few, max(0, Cursor - ?FEW_BASE(Few)));
to_list({?APPENDED_TAG, Entries, Order, _, First, _}, Cursor)
  when Cursor =< First, not is_map(Order) ->
    [{K, map_get(K, Entries)} || K <- arc_tree_array_ffi:to_list(Order), K =/= ?ELEMS_HOLE];
to_list({?ORDERED_TAG, Entries, Order, _, First, _}, Cursor)
  when Cursor =< First, not is_map(Order) ->
    [{K, element(2, map_get(K, Entries))}
     || K <- arc_tree_array_ffi:to_list(Order), K =/= ?ELEMS_HOLE];
to_list(Table, Cursor) ->
    case next_from(Table, Cursor) of
        ?NONE -> [];
        {?SOME, {Cursor1, K, V}} -> [{K, V} | to_list(Table, Cursor1)]
    end.

%% only their keys
keys({?FEW_TAG, _, _, _, _, _} = Few, Cursor) -> [K || {K, _} <- to_list(Few, Cursor)];
keys({_, _, Order, _, First, _}, Cursor) when Cursor =< First, not is_map(Order) ->
    [K || K <- arc_tree_array_ffi:to_list(Order), K =/= ?ELEMS_HOLE];
keys(Table, Cursor) -> [K || {K, _} <- to_list(Table, Cursor)].

%% and only their values
values(Few, Cursor) when ?IS_FEW(Few) -> few_values(Few, max(0, Cursor - ?FEW_BASE(Few)));
values({?APPENDED_TAG, Entries, Order, _, First, _}, Cursor)
  when Cursor =< First, not is_map(Order) ->
    [map_get(K, Entries) || K <- arc_tree_array_ffi:to_list(Order), K =/= ?ELEMS_HOLE];
values(Table, Cursor) -> [V || {_, V} <- to_list(Table, Cursor)].

few_values(Few, Slot) when Slot >= ?FEW_SLOT_COUNT(Few) -> [];
few_values(Few, Slot) when ?FEW_KEY(Slot, Few) =:= ?ELEMS_HOLE -> few_values(Few, Slot + 1);
few_values(Few, Slot) -> [?FEW_VALUE(Slot, Few) | few_values(Few, Slot + 1)].

%% in no order
fold(Few, Acc, F) when ?IS_FEW(Few) ->
    lists:foldl(fun({K, V}, A) -> F(A, K, V) end, Acc, pairs(Few, 0));
fold({?APPENDED_TAG, Entries, _, _, _, _}, Acc, F) ->
    maps:fold(fun(K, V, A) -> F(A, K, V) end, Acc, Entries);
fold({?ORDERED_TAG, Entries, _, _, _, _}, Acc, F) ->
    maps:fold(fun(K, {_, V}, A) -> F(A, K, V) end, Acc, Entries).

insert(Few, K, V) when ?IS_FEW(Few) ->
    case ?PLACE_IN_FEW(K, Few) of
        0 when ?ROOM_IN_FEW(Few) -> with_last(Few, K, V);
        0 -> many(Few, K, V);
        At -> setelement(At + 1, Few, V)
    end;
insert({?APPENDED_TAG, Entries, Order, NextSeq, First, Base}, K, V) ->
    case Entries of
        #{K := _} -> {?APPENDED_TAG, Entries#{K := V}, Order, NextSeq, First, Base};
        _ ->
            {?APPENDED_TAG, Entries#{K => V}, ordered(K, Order, NextSeq, Base),
             NextSeq + 1, First, Base}
    end;
insert({?ORDERED_TAG, Entries, Order, NextSeq, First, Base}, K, V) ->
    case Entries of
        #{K := {Seq, _}} ->
            {?ORDERED_TAG, Entries#{K := {Seq, V}}, Order, NextSeq, First, Base};
        _ ->
            {?ORDERED_TAG, Entries#{K => {NextSeq, V}}, ordered(K, Order, NextSeq, Base),
             NextSeq + 1, First, Base}
    end.

with_last({T, B}, K, V) -> {T, B, K, V};
with_last({T, B, K1, V1}, K, V) -> {T, B, K1, V1, K, V};
with_last({T, B, K1, V1, K2, V2}, K, V) -> {T, B, K1, V1, K2, V2, K, V};
with_last({T, B, K1, V1, K2, V2, K3, V3}, K, V) -> {T, B, K1, V1, K2, V2, K3, V3, K, V};
with_last({T, B, K1, V1, K2, V2, K3, V3, K4, V4}, K, V) ->
    {T, B, K1, V1, K2, V2, K3, V3, K4, V4, K, V};
with_last({T, B, K1, V1, K2, V2, K3, V3, K4, V4, K5, V5}, K, V) ->
    {T, B, K1, V1, K2, V2, K3, V3, K4, V4, K5, V5, K, V};
with_last({T, B, K1, V1, K2, V2, K3, V3, K4, V4, K5, V5, K6, V6}, K, V) ->
    {T, B, K1, V1, K2, V2, K3, V3, K4, V4, K5, V5, K6, V6, K, V};
with_last({T, B, K1, V1, K2, V2, K3, V3, K4, V4, K5, V5, K6, V6, K7, V7}, K, V) ->
    {T, B, K1, V1, K2, V2, K3, V3, K4, V4, K5, V5, K6, V6, K7, V7, K, V}.

%% a table of few with one more than that
many(Few, K, V) ->
    [_, _ | Flat] = tuple_to_list(Few),
    Base = ?FEW_BASE(Few),
    {Keys, KVs} = apart(Flat),
    {?APPENDED_TAG, maps:from_list([{K, V} | KVs]), list_to_tuple(Keys ++ [K]),
     Base + ?MOST_OF_FEW + 1, Base, Base}.

%% {the keys with the holes among them, the live entries}
apart([K, V | Flat]) ->
    {Keys, KVs} = apart(Flat),
    case K of
        ?ELEMS_HOLE -> {[K | Keys], KVs};
        _ -> {[K | Keys], [{K, V} | KVs]}
    end;
apart([]) -> {[], []}.

ordered(K, Order, NextSeq, Base) ->
    I = NextSeq - Base,
    case Order of
        {?VEC_TAG, I, S, N, HotIx, Hot} when I bsr 4 =:= HotIx ->
            {?VEC_TAG, I + 1, S, N, HotIx, setelement((I band 15) + 1, Hot, K)};
        #{} -> Order#{NextSeq => K};
        _ -> arc_tree_array_ffi:set(I, K, Order)
    end.

delete(Few, K) when ?IS_FEW(Few) ->
    case ?PLACE_IN_FEW(K, Few) of
        0 -> {false, Few};
        3 -> {true, without_first(Few, 1)};
        At ->
            Few1 = setelement(At + 1, setelement(At, Few, ?ELEMS_HOLE), undefined),
            {true, setelement(2, Few1, element(2, Few) + 1)}
    end;
delete(Table, K) when not is_map_key(K, element(?ORDERED_ENTRIES, Table)) -> {false, Table};
delete(Table, _) when map_size(element(?ORDERED_ENTRIES, Table)) =:= 1 -> {true, clear(Table)};
%% each seq that was looked for has left a hole after First
delete({?APPENDED_TAG, Entries, Order, NextSeq, First, Base}, K)
  when NextSeq - First - map_size(Entries) < ?SEARCHES; NextSeq - Base =< ?FEW_SLOTS ->
    Seq = case key_at(Order, First, Base) of
        K -> First;
        _ -> Base + slot_of(K, First - Base, Order)
    end,
    delete_at(Seq, ?APPENDED_TAG, maps:remove(K, Entries), Order, NextSeq, First, Base);
delete({?APPENDED_TAG, _, _, _, _, _} = Table, K) -> delete(numbered(Table), K);
delete({?ORDERED_TAG, Entries, Order, NextSeq, First, Base}, K) ->
    #{K := {Seq, _}} = Entries,
    delete_at(Seq, ?ORDERED_TAG, maps:remove(K, Entries), Order, NextSeq, First, Base).

%% and without the holes behind it
without_first(Few, Slot) when Slot >= ?FEW_SLOT_COUNT(Few) -> empty(next_seq(Few));
without_first(Few, Slot) ->
    case ?FEW_KEY(Slot, Few) of
        ?ELEMS_HOLE -> without_first(Few, Slot + 1);
        _ ->
            Left = lists:nthtail(2 + 2 * Slot, tuple_to_list(Few)),
            %% one more for Base and one less to skip
            list_to_tuple([?FEW_TAG, element(2, Few) + 8 * Slot - (Slot - 1) | Left])
    end.

delete_at(Seq, Form, Entries, Order, NextSeq, First, Base) ->
    Order1 = case is_map(Order) of
        false -> arc_tree_array_ffi:reset(Seq - Base, Order);
        true -> maps:remove(Seq, Order)
    end,
    First1 = case Seq of
        First -> first_live(Order1, Seq + 1, NextSeq, Base);
        _ -> First
    end,
    {true, fitted(Form, Entries, Order1, NextSeq, First1, Base)}.

%% the first slot from I on that has K, and one does
slot_of(K, I, Order) ->
    {Start, Run} = arc_tree_array_ffi:run_at(I, Order),
    case place_in(K, Run) of
        0 -> slot_of(K, Start + tuple_size(Run), Order);
        Place -> Start + Place - 1
    end.

place_in(K, {K, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}) -> 1;
place_in(K, {_, K, _, _, _, _, _, _, _, _, _, _, _, _, _, _}) -> 2;
place_in(K, {_, _, K, _, _, _, _, _, _, _, _, _, _, _, _, _}) -> 3;
place_in(K, {_, _, _, K, _, _, _, _, _, _, _, _, _, _, _, _}) -> 4;
place_in(K, {_, _, _, _, K, _, _, _, _, _, _, _, _, _, _, _}) -> 5;
place_in(K, {_, _, _, _, _, K, _, _, _, _, _, _, _, _, _, _}) -> 6;
place_in(K, {_, _, _, _, _, _, K, _, _, _, _, _, _, _, _, _}) -> 7;
place_in(K, {_, _, _, _, _, _, _, K, _, _, _, _, _, _, _, _}) -> 8;
place_in(K, {_, _, _, _, _, _, _, _, K, _, _, _, _, _, _, _}) -> 9;
place_in(K, {_, _, _, _, _, _, _, _, _, K, _, _, _, _, _, _}) -> 10;
place_in(K, {_, _, _, _, _, _, _, _, _, _, K, _, _, _, _, _}) -> 11;
place_in(K, {_, _, _, _, _, _, _, _, _, _, _, K, _, _, _, _}) -> 12;
place_in(K, {_, _, _, _, _, _, _, _, _, _, _, _, K, _, _, _}) -> 13;
place_in(K, {_, _, _, _, _, _, _, _, _, _, _, _, _, K, _, _}) -> 14;
place_in(K, {_, _, _, _, _, _, _, _, _, _, _, _, _, _, K, _}) -> 15;
place_in(K, {_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, K}) -> 16;
place_in(_, Run) when tuple_size(Run) =:= 16 -> 0;
place_in(K, Run) -> place_in(K, Run, 1).

place_in(_, Run, I) when I > tuple_size(Run) -> 0;
place_in(K, Run, I) when element(I, Run) =:= K -> I;
place_in(K, Run, I) when element(I + 1, Run) =:= K -> I + 1;
place_in(K, Run, I) when element(I + 2, Run) =:= K -> I + 2;
place_in(K, Run, I) when element(I + 3, Run) =:= K -> I + 3;
place_in(K, Run, I) -> place_in(K, Run, I + 4).

numbered({?APPENDED_TAG, Entries, Order, NextSeq, First, Base}) ->
    Numbered = maps:from_list(number(arc_tree_array_ffi:to_list(Order), Base, Entries)),
    {?ORDERED_TAG, Numbered, Order, NextSeq, First, Base}.

number([?ELEMS_HOLE | Keys], Seq, Entries) -> number(Keys, Seq + 1, Entries);
number([K | Keys], Seq, Entries) ->
    [{K, {Seq, map_get(K, Entries)}} | number(Keys, Seq + 1, Entries)];
number([], _, _) -> [].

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
fitted(Form, Entries, Order, NextSeq, First, Base)
  when First - Base >= ?FEW_SLOTS, First - Base >= NextSeq - First, not is_map(Order) ->
    {0, Order1} = arc_tree_array_ffi:moved(First - Base, Order),
    {Form, Entries, Order1, NextSeq, First, First};
fitted(?ORDERED_TAG, Entries, Order, NextSeq, First, Base)
  when NextSeq - Base >= ?FEW_SLOTS, map_size(Entries) * 8 < NextSeq - Base, not is_map(Order) ->
    %% the playground's vm has no comprehensions over maps
    Seqs = maps:from_list([{Seq, K} || {K, {Seq, _}} <- maps:to_list(Entries)]),
    {?ORDERED_TAG, Entries, Seqs, NextSeq, First, Base};
fitted(Form, Entries, Order, NextSeq, First, Base) ->
    {Form, Entries, Order, NextSeq, First, Base}.

%% of a table of more than a few, {seq, keys} that sit side by side from there on, holes among them, and none of those
%% that are left out between Cursor and seq is live
keys_from({_, _, Order, _, _, _} = Table, Cursor) when is_map(Order) ->
    case next_from(Table, Cursor) of
        {?SOME, {Next, K, _}} -> {Next - 1, [K]};
        ?NONE -> none
    end;
keys_from({_, _, Order, _, First, Base}, Cursor) ->
    Seq = max(Cursor, First),
    Slot = Seq - Base,
    case arc_tree_array_ffi:run_at(Slot, Order) of
        {Slot, Keys} -> {Seq, tuple_to_list(Keys)};
        {From, Keys} -> {Seq, lists:nthtail(Slot - From, tuple_to_list(Keys))};
        none -> none
    end.

%% the first live entry at or after Cursor, with the cursor past it
next_from(Table, Cursor) ->
    case next_key(Table, Cursor) of
        none -> ?NONE;
        {Next, K} -> {?SOME, {Next, K, value(K, Table)}}
    end.

%% {the cursor past it, its key}, or none
next_key(Few, Cursor) when ?IS_FEW(Few) ->
    Base = ?FEW_BASE(Few),
    key_from(Few, Base, max(0, Cursor - Base));
next_key({_, _, Order, NextSeq, First, Base}, Cursor) ->
    Seq = max(Cursor, First),
    case not is_map(Order) andalso arc_tree_array_ffi:get_or_hole(Seq - Base, Order) of
        K when K =/= false, K =/= ?ELEMS_HOLE -> {Seq + 1, K};
        _ ->
            case first_live(Order, Seq, NextSeq, Base) of
                Live when Live < NextSeq -> {Live + 1, key_at(Order, Live, Base)};
                _ -> none
            end
    end.

key_from(Few, _, Slot) when Slot >= ?FEW_SLOT_COUNT(Few) -> none;
key_from(Few, Base, Slot) ->
    case ?FEW_KEY(Slot, Few) of
        ?ELEMS_HOLE -> key_from(Few, Base, Slot + 1);
        K -> {Base + Slot + 1, K}
    end.
