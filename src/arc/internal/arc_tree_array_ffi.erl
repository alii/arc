%% a dense js element store where unset slots hold js_hole. It is a bare tuple
%% up to ?FLAT_MAX slots, and a 16-way trie with a hot leaf beyond that
%% trie invariant: every leaf below size except the hot one is in the trie
-module(arc_tree_array_ffi).
-compile({no_auto_import, [size/1]}).
-compile({inline, [in_map/2]}).
-export([new/0, from_list/1, from_map/2, from_lists/2, trie_from_list/1, repeated/2, get_or_hole/2, get/2, run_at/2, set/3, overwrite/3, size/1, resize/2,
         reset/2, holds/2, sparse_fold/3, to_list/1, dense_list/2, append_list/2,
         range_list/3, drop_first/3, moved/2, prepend/3, splice/5]).

%% how many empty slots to leave in front of N values, for the next to go in
-define(ROOM_BEFORE(N), (((N) bsr 7) + 1) bsl ?LEVEL_BITS).

-include("../rt/arc_rt_layout.hrl").

-define(HOLE, ?ELEMS_HOLE).
%% more than so many values are not moved one place at a time
-define(FEW_MOVES, 4).
-define(FLAT_MAX, 64).
-define(LEVEL_BITS, 4).
-define(FANOUT, 16).
-define(MASK, 15).
-define(EMPTY,
        {?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE,
         ?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE, ?HOLE}).

new() -> {}.

from_list(L) ->
    case length(L) of
        N when N =< ?FLAT_MAX -> list_to_tuple(L);
        N -> build(L, N)
    end.

%% for a map of indices with Size - 1 as the highest
from_map(M, Size) when Size =< ?FLAT_MAX ->
    list_to_tuple([in_map(I, M) || I <- lists:seq(0, Size - 1)]);
from_map(M, Size) -> build_leaves(leaves_from_map(0, Size, M), Size).

leaves_from_map(I, Size, M) when I < Size ->
    Leaf = {in_map(I, M), in_map(I + 1, M), in_map(I + 2, M), in_map(I + 3, M),
            in_map(I + 4, M), in_map(I + 5, M), in_map(I + 6, M), in_map(I + 7, M),
            in_map(I + 8, M), in_map(I + 9, M), in_map(I + 10, M), in_map(I + 11, M),
            in_map(I + 12, M), in_map(I + 13, M), in_map(I + 14, M), in_map(I + 15, M)},
    Shared = case Leaf of ?EMPTY -> ?EMPTY; _ -> Leaf end,
    [Shared | leaves_from_map(I + ?FANOUT, Size, M)];
leaves_from_map(_, _, _) -> [].

in_map(I, M) ->
    case M of
        #{I := V} -> V;
        _ -> ?HOLE
    end.

%% with the values of both. A long list isn't copied for a few more to follow it
from_lists(L, []) -> from_list(L);
from_lists(L, More) ->
    case length(L) of
        N when N > ?FLAT_MAX, length(More) =< ?FANOUT -> append_list(build(L, N), More);
        _ -> from_list(L ++ More)
    end.

%% for a list whose slots are written far more often than it is read whole
trie_from_list(L) ->
    case length(L) of
        N when N =< ?FANOUT -> list_to_tuple(L);
        N -> build(L, N)
    end.

%% N times X, for more than one leaf, in the memory of a leaf a level. X is past
%% the end too, so this must not grow
repeated(N, X) ->
    Leaf = erlang:make_tuple(?FANOUT, X),
    {S, Root} = repeated(N - 1, Leaf, 0),
    {?VEC_TAG, N, S, Root, (N - 1) bsr ?LEVEL_BITS, Leaf}.

repeated(Last, Node, S) when Last bsr S < ?FANOUT -> {S, Node};
repeated(Last, Node, S) ->
    repeated(Last, erlang:make_tuple(?FANOUT, Node), S + ?LEVEL_BITS).

size({?VEC_TAG, Size, _, _, _, _}) -> Size;
size(T) -> tuple_size(T).

get_or_hole(I, {?VEC_TAG, _, _, _, HotIx, Hot}) when I bsr ?LEVEL_BITS =:= HotIx ->
    element((I band ?MASK) + 1, Hot);
get_or_hole(I, {?VEC_TAG, Size, 4, N, _, _}) when I < Size, I >= 0 ->
    element((I band ?MASK) + 1, element((I bsr 4) + 1, N));
get_or_hole(I, {?VEC_TAG, Size, 8, N, _, _}) when I < Size, I >= 0 ->
    element((I band ?MASK) + 1,
    element(((I bsr 4) band ?MASK) + 1,
    element((I bsr 8) + 1, N)));
get_or_hole(I, {?VEC_TAG, Size, S, N, _, _}) when I < Size, I >= 0 -> vget(I, S, N);
get_or_hole(_, {?VEC_TAG, _, _, _, _, _}) -> ?HOLE;
get_or_hole(I, T) when I < tuple_size(T), I >= 0 -> element(I + 1, T);
get_or_hole(_, _) -> ?HOLE.

get(I, V) ->
    case get_or_hole(I, V) of
        ?HOLE -> ?NONE;
        X -> {?SOME, X}
    end.

%% the tuple that holds slot I, and the slot that it starts with
run_at(I, {?VEC_TAG, _, _, _, HotIx, Hot}) when I bsr ?LEVEL_BITS =:= HotIx ->
    {HotIx bsl ?LEVEL_BITS, Hot};
run_at(I, {?VEC_TAG, Size, S, N, _, _}) when I < Size, I >= 0 ->
    {I band bnot ?MASK, leaf(I, S, N)};
run_at(I, T) when element(1, T) =/= ?VEC_TAG, I < tuple_size(T), I >= 0 -> {0, T};
run_at(_, _) -> none.

vget(I, 0, N) -> element((I band ?MASK) + 1, N);
vget(I, 4, N) ->
    element((I band ?MASK) + 1, element(((I bsr 4) band ?MASK) + 1, N));
vget(I, 8, N) ->
    element((I band ?MASK) + 1,
    element(((I bsr 4) band ?MASK) + 1,
    element(((I bsr 8) band ?MASK) + 1, N)));
vget(I, 12, N) ->
    element((I band ?MASK) + 1,
    element(((I bsr 4) band ?MASK) + 1,
    element(((I bsr 8) band ?MASK) + 1,
    element(((I bsr 12) band ?MASK) + 1, N))));
vget(I, S, N) ->
    vget(I, S - ?LEVEL_BITS, element(((I bsr S) band ?MASK) + 1, N)).

set(I, V, {?VEC_TAG, Size, S, N, HotIx, Hot}) when I bsr ?LEVEL_BITS =:= HotIx ->
    Size1 = if I < Size -> Size; true -> I + 1 end,
    {?VEC_TAG, Size1, S, N, HotIx, setelement((I band ?MASK) + 1, Hot, V)};
set(I, V, {?VEC_TAG, Size, S, N, HotIx, Hot}) when I < Size, I >= 0 ->
    {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
    {?VEC_TAG, Size, S1, N1, I bsr ?LEVEL_BITS,
     setelement((I band ?MASK) + 1, leaf(I, S1, N1), V)};
%% the first slot of a new last leaf
set(Size, V, {?VEC_TAG, Size, S, N, HotIx, Hot}) when Size band ?MASK =:= 0 ->
    {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
    {?VEC_TAG, Size + 1, S1, N1, Size bsr ?LEVEL_BITS, setelement(1, ?EMPTY, V)};
set(I, V, {?VEC_TAG, Size, S, N, HotIx, Hot}) when I >= Size ->
    {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
    {S2, N2} = fill(((Size - 1) bsr ?LEVEL_BITS) + 1, I bsr ?LEVEL_BITS, S1, N1),
    {?VEC_TAG, I + 1, S2, N2, I bsr ?LEVEL_BITS,
     setelement((I band ?MASK) + 1, leaf(I, S2, N2), V)};
set(I, V, T) when I < tuple_size(T), I >= 0 -> setelement(I + 1, T, V);
set(I, V, T) when I =:= tuple_size(T), I < ?FLAT_MAX ->
    erlang:append_element(T, V);
set(I, V, T) when I < ?FLAT_MAX ->
    erlang:make_tuple(I + 1, ?HOLE, [{I + 1, V} | indexed(tuple_to_list(T), 1)]);
set(I, V, T) when I >= 0 ->
    set(I, V, promote(T)).

%% sets I only where a value already sits, and returns hole otherwise
overwrite(I, V, {?VEC_TAG, Size, S, N, HotIx, Hot}) when I bsr ?LEVEL_BITS =:= HotIx ->
    case element((I band ?MASK) + 1, Hot) of
        ?HOLE -> hole;
        _ -> {?VEC_TAG, Size, S, N, HotIx, setelement((I band ?MASK) + 1, Hot, V)}
    end;
overwrite(I, V, {?VEC_TAG, _, _, _, _, _} = A) ->
    case get_or_hole(I, A) of
        ?HOLE -> hole;
        _ -> set(I, V, A)
    end;
overwrite(I, V, T) when I < tuple_size(T), I >= 0 ->
    case element(I + 1, T) of
        ?HOLE -> hole;
        _ -> setelement(I + 1, T, V)
    end;
overwrite(_, _, _) -> hole.

indexed([X | Xs], K) -> [{K, X} | indexed(Xs, K + 1)];
indexed([], _) -> [].

promote(T) -> build(tuple_to_list(T), tuple_size(T)).

%% adds the missing leaves between the old size and the new hot one. They are all the
%% same tuple, and so are the nodes with nothing below them
fill(L, To, S, N) when L < To ->
    {Bits, Empty} = empty_subtree(L, To - L, 0, ?EMPTY),
    {S1, N1} = put_subtree(L bsl ?LEVEL_BITS, Empty, Bits, S, N),
    fill(L + (1 bsl Bits), To, S1, N1);
fill(_, _, S, N) -> {S, N}.

%% the largest that can begin at leaf L and has no more than Left leaves
empty_subtree(L, Left, Bits, Empty) ->
    Leaves = 1 bsl (Bits + ?LEVEL_BITS),
    case L band (Leaves - 1) of
        0 when Left >= Leaves ->
            empty_subtree(L, Left, Bits + ?LEVEL_BITS, erlang:make_tuple(?FANOUT, Empty));
        _ -> {Bits, Empty}
    end.

%% one whose own slots take Bits bits more than a leaf's, in place of what is there
put_subtree(I, T, Bits, S, N) when S > Bits, I bsr S < ?FANOUT ->
    {S, put_subtree_walk(I, T, Bits, S, N)};
put_subtree(I, T, Bits, S, N) ->
    put_subtree(I, T, Bits, S + ?LEVEL_BITS, setelement(1, ?EMPTY, N)).

put_subtree_walk(_, T, S, S, _) -> T;
put_subtree_walk(I, T, Bits, S, N) ->
    Ix = ((I bsr S) band ?MASK) + 1,
    Node = if is_tuple(N) -> N; true -> ?EMPTY end,
    setelement(Ix, Node, put_subtree_walk(I, T, Bits, S - ?LEVEL_BITS, element(Ix, Node))).

put_leaf(I, L, 0, _) when I < ?FANOUT -> {0, L};
put_leaf(I, L, 4, N) when I bsr 4 < ?FANOUT ->
    {4, setelement((I bsr 4) + 1, N, L)};
put_leaf(I, L, 8, N) when I bsr 8 < ?FANOUT ->
    I2 = (I bsr 8) + 1,
    case element(I2, N) of
        N1 when is_tuple(N1) ->
            {8, setelement(I2, N, setelement(((I bsr 4) band ?MASK) + 1, N1, L))};
        _ -> {8, put_leaf_walk(I, L, 8, N)}
    end;
put_leaf(I, L, S, N) when I bsr S < ?FANOUT -> {S, put_leaf_walk(I, L, S, N)};
put_leaf(I, L, S, N) ->
    put_leaf(I, L, S + ?LEVEL_BITS, setelement(1, ?EMPTY, N)).

put_leaf_walk(_, L, 0, _) -> L;
put_leaf_walk(I, L, S, N) when is_tuple(N) ->
    Ix = ((I bsr S) band ?MASK) + 1,
    setelement(Ix, N, put_leaf_walk(I, L, S - ?LEVEL_BITS, element(Ix, N)));
put_leaf_walk(I, L, S, _) ->
    setelement(((I bsr S) band ?MASK) + 1, ?EMPTY,
               put_leaf_walk(I, L, S - ?LEVEL_BITS, ?HOLE)).

leaf(I, S, N) when I bsr S < ?FANOUT -> leaf_walk(I, S, N);
leaf(_, _, _) -> ?EMPTY.

leaf_walk(_, 0, N) when is_tuple(N) -> N;
leaf_walk(I, S, N) when is_tuple(N) ->
    leaf_walk(I, S - ?LEVEL_BITS, element(((I bsr S) band ?MASK) + 1, N));
leaf_walk(_, _, _) -> ?EMPTY.

reset(I, V) ->
    case I < size(V) of
        true -> set(I, ?HOLE, V);
        false -> V
    end.

resize({?VEC_TAG, Size, _, _, _, _} = V, NewSize) when NewSize >= Size -> V;
resize({?VEC_TAG, _, _, _, _, _}, 0) -> {};
resize({?VEC_TAG, Size, S, N, HotIx, Hot}, NewSize) when NewSize > 0 ->
    Last = NewSize - 1,
    Ix = Last bsr ?LEVEL_BITS,
    case (Size - 1) bsr ?LEVEL_BITS of
        Ix when Ix =:= HotIx ->
            {?VEC_TAG, NewSize, S, N, HotIx, clear_from(Hot, (Last band ?MASK) + 1)};
        OldHi ->
            {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
            N2 = case OldHi of
                Ix -> N1;
                _ -> prune(Last, S1, N1)
            end,
            {?VEC_TAG, NewSize, S1, N2, Ix,
             clear_from(leaf(Last, S1, N2), (Last band ?MASK) + 1)}
    end;
resize(T, NewSize) when NewSize >= tuple_size(T) -> T;
resize(T, NewSize) when NewSize >= 0 ->
    list_to_tuple(lists:sublist(tuple_to_list(T), NewSize)).

%% fills every slot from K + 1 on with holes
clear_from(T, K) when K >= ?FANOUT -> T;
clear_from(T, K) -> clear_from(setelement(K + 1, T, ?HOLE), K + 1).

%% drop every subtree right of the path to I
prune(_, 0, N) -> N;
prune(I, S, N) ->
    Ix = ((I bsr S) band ?MASK) + 1,
    clear_from(setelement(Ix, N, prune(I, S - ?LEVEL_BITS, element(Ix, N))), Ix).

settle({?VEC_TAG, Size, S, N, HotIx, Hot}) ->
    {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
    {?VEC_TAG, Size, S1, N1, HotIx, Hot}.

%% whether at least Least slots hold a value
holds({?VEC_TAG, _, _, _, _, _} = A, Least) ->
    {?VEC_TAG, _, S, N, _, _} = settle(A),
    lacking(N, S, Least) =< 0;
holds(A, Least) -> lacking(A, 0, Least) =< 0.

lacking(_, _, Least) when Least =< 0 -> Least;
lacking(N, _, Least) when not is_tuple(N); N =:= ?EMPTY -> Least;
lacking(N, S, Least) -> lacking(N, S, Least, tuple_size(N)).

lacking(_, _, Least, Ix) when Ix =:= 0; Least =< 0 -> Least;
lacking(N, 0, Least, Ix) ->
    case element(Ix, N) of
        ?HOLE -> lacking(N, 0, Least, Ix - 1);
        _ -> lacking(N, 0, Least - 1, Ix - 1)
    end;
lacking(N, S, Least, Ix) ->
    lacking(N, S, lacking(element(Ix, N), S - ?LEVEL_BITS, Least), Ix - 1).

sparse_fold(F, Acc, {?VEC_TAG, _, _, _, _, _} = V) ->
    {?VEC_TAG, Size, S, N, _, _} = settle(V),
    fold_subtree(F, Acc, N, S, 0, Size);
sparse_fold(F, Acc, T) -> fold_flat(F, Acc, T, 1, tuple_size(T)).

fold_flat(F, Acc, T, I, N) when I =< N ->
    case element(I, T) of
        ?HOLE -> fold_flat(F, Acc, T, I + 1, N);
        V -> fold_flat(F, F(I - 1, V, Acc), T, I + 1, N)
    end;
fold_flat(_, Acc, _, _, _) -> Acc.

fold_subtree(_, Acc, _, _, Base, Size) when Base >= Size -> Acc;
fold_subtree(_, Acc, N, _, _, _) when not is_tuple(N) -> Acc;
fold_subtree(F, Acc, N, 0, Base, _) -> fold_leaf(F, Acc, N, Base, 1);
fold_subtree(F, Acc, N, S, Base, Size) -> fold_node(F, Acc, N, S, Base, 1, Size).

fold_leaf(F, Acc, N, Base, Ix) when Ix =< ?FANOUT ->
    case element(Ix, N) of
        ?HOLE -> fold_leaf(F, Acc, N, Base, Ix + 1);
        V -> fold_leaf(F, F(Base + Ix - 1, V, Acc), N, Base, Ix + 1)
    end;
fold_leaf(_, Acc, _, _, _) -> Acc.

fold_node(F, Acc, N, S, Base, Ix, Size) when Ix =< ?FANOUT ->
    Acc1 = fold_subtree(F, Acc, element(Ix, N), S - ?LEVEL_BITS,
                  Base + ((Ix - 1) bsl S), Size),
    fold_node(F, Acc1, N, S, Base, Ix + 1, Size);
fold_node(_, Acc, _, _, _, _, _) -> Acc.

%% the first Len values when all are set, else none
dense_list(A, Len) ->
    case size(A) of
        Len ->
            L = to_list(A),
            case lists:member(?HOLE, L) of
                true -> ?NONE;
                false -> {?SOME, L}
            end;
        _ when Len =:= 0 -> {?SOME, []};
        _ -> ?NONE
    end.

%% Count values from index From when all are set, else none
range_list(_, _, 0) -> {?SOME, []};
range_list(A, From, Count) when From >= 0 ->
    case From + Count =< size(A) of
        false -> ?NONE;
        true ->
            L = between(A, From, From + Count - 1),
            case lists:member(?HOLE, L) of
                true -> ?NONE;
                false -> {?SOME, L}
            end
    end;
range_list(_, _, _) -> ?NONE.

% every slot from Lo to Hi, which are both within the size
between({?VEC_TAG, _, _, _, HotIx, Hot}, Lo, Hi)
  when Lo bsr ?LEVEL_BITS =:= HotIx, Hi bsr ?LEVEL_BITS =:= HotIx ->
    slots(Hot, Lo band ?MASK, Hi band ?MASK, []);
between({?VEC_TAG, _, _, _, _, _} = V, Lo, Hi) ->
    {?VEC_TAG, _, S, N, _, _} = settle(V),
    between(N, S, Lo, Hi, []);
between(T, Lo, Hi) when Lo =:= 0, Hi + 1 =:= tuple_size(T) -> tuple_to_list(T);
between(T, Lo, Hi) -> slots(T, Lo, Hi, []).

% Lo and Hi count from the subtree's first slot
between({V1, V2, V3, V4, V5, V6, V7, V8,
         V9, V10, V11, V12, V13, V14, V15, V16}, 0, 0, ?MASK, Acc) ->
    [V1, V2, V3, V4, V5, V6, V7, V8,
     V9, V10, V11, V12, V13, V14, V15, V16 | Acc];
between(N, 0, Lo, Hi, Acc) -> slots(N, Lo, Hi, Acc);
between(N, S, Lo, Hi, Acc) -> between(N, S, Lo, Hi, Hi bsr S, Acc).

between(_, S, Lo, _, Ix, Acc) when Ix < Lo bsr S -> Acc;
between(N, S, Lo, Hi, Ix, Acc) ->
    Base = Ix bsl S,
    Acc1 = between(element(Ix + 1, N), S - ?LEVEL_BITS, max(Lo - Base, 0),
                   min(Hi - Base, (1 bsl S) - 1), Acc),
    between(N, S, Lo, Hi, Ix - 1, Acc1).

slots(_, Lo, I, Acc) when I < Lo -> Acc;
slots(T, Lo, I, Acc) -> slots(T, Lo, I - 1, [element(I + 1, T) | Acc]).

%% values written at size, size + 1, ..
append_list({?VEC_TAG, Size, _, _, _, _} = V, L) ->
    {V1, _} = lists:foldl(fun(X, {A, I}) -> {set(I, X, A), I + 1} end,
                          {V, Size}, L),
    V1;
append_list(T, L) ->
    from_list(tuple_to_list(T) ++ L).

%% the rest is for values that begin at slot Off, with only holes before it, and
%% gives {Off, A} again

%% without the first Count. They are only let go of, until there are as many
%% empty slots as values; so each value is moved about once at most
drop_first(Off, {?VEC_TAG, Size, _, _, _, _} = A, Count)
  when Size - Off - Count > ?FLAT_MAX, Off + Count =< Size - Off - Count ->
    {Off + Count, clear(Off, Off + Count, A)};
drop_first(Off, {?VEC_TAG, _, _, _, _, _} = A, Count) -> moved(Off + Count, A);
drop_first(0, T, 1) when tuple_size(T) > 0 -> {0, erlang:delete_element(1, T)};
drop_first(Off, T, Count) -> {0, list_to_tuple(drop(Off + Count, tuple_to_list(T)))}.

%% to begin at slot 0
moved(Off, A) ->
    case size(A) of
        Size when Off >= Size -> {0, {}};
        Size -> {0, from_list(between(A, Off, Size - 1))}
    end.

clear(I, End, A) when I < End -> clear(I + 1, End, set(I, ?HOLE, A));
clear(_, _, A) -> A.

drop(_, []) -> [];
drop(0, L) -> L;
drop(N, [_ | L]) -> drop(N - 1, L).

%% with the values of L before the first
prepend(Off, A, L) ->
    case Off - length(L) of
        Off1 when Off1 >= 0 -> {Off1, set_all(L, Off1, A)};
        _ ->
            Values = L ++ drop(Off, to_list(A)),
            case length(Values) of
                N when N =< ?FLAT_MAX -> {0, list_to_tuple(Values)};
                N ->
                    Room = ?ROOM_BEFORE(N),
                    Empty = lists:duplicate(Room bsr ?LEVEL_BITS, ?EMPTY),
                    {Room, build_leaves(Empty ++ chunks(Values, []), Room + N)}
            end
    end.

set_all([V | Vs], I, A) -> set_all(Vs, I + 1, set(I, V, A));
set_all([], _, A) -> A.

%% with Items in place of the Count values from Start on. A long array keeps all the
%% nodes that are wholly before Start. Where about as many come as go, the values after
%% them move a leaf at a time
splice(Off, {?VEC_TAG, Size, _, _, _, _} = A, Start, Count, Items)
  when Off + Start + Count < Size, Count =< ?FEW_MOVES, length(Items) =< ?FEW_MOVES,
       Size - Count > ?FLAT_MAX ->
    {Off, in_place(A, Off + Start, Count, Items)};
splice(Off, {?VEC_TAG, Size, _, _, _, _} = A, Start, Count, Items)
  when Size - Off - Count > ?FLAT_MAX, Off =< Size - Off - Count, Off + Start + Count =< Size ->
    {?VEC_TAG, _, S, N, _, _} = settle(A),
    At = Off + Start,
    After = between(N, S, At + Count, Size - 1, []),
    {Off, trie(rebuilt(Items ++ After, At, 0, S, N), Size - Count + length(Items))};
splice(Off, A, Start, Count, Items) ->
    {Before, Rest} = split(Start, drop(Off, to_list(A)), []),
    {0, from_list(Before ++ Items ++ drop(Count, Rest))}.

in_place(A, _, 0, []) -> A;
in_place(A, At, 0, [V | Items]) -> in_place(one_more(A, At, V), At + 1, 0, Items);
in_place(A, At, Count, []) -> in_place(one_less(A, At), At, Count - 1, []);
in_place(A, At, Count, [V | Items]) -> in_place(set(At, V, A), At + 1, Count - 1, Items).

one_more({?VEC_TAG, Size, _, _, _, _} = A, At, V) ->
    {?VEC_TAG, _, S, N, _, _} = settle(A),
    case later(N, S, At, V) of
        {N1, Last} when Size =:= ?FANOUT bsl S ->
            trie(put_leaf(Size, setelement(1, ?EMPTY, Last), S, N1), Size + 1);
        {N1, _} -> trie({S, N1}, Size + 1)
    end.

one_less({?VEC_TAG, Size, _, _, _, _} = A, At) ->
    {?VEC_TAG, _, S, N, _, _} = settle(A),
    {N1, _} = earlier(N, S, At, ?HOLE),
    resize(trie({S, N1}, Size), Size - 1).

%% a node with V in its slot From, and what was there and after it one slot later. And
%% what was in its last slot
later(N, _, _, ?HOLE) when not is_tuple(N) -> {N, ?HOLE};
later(N, S, From, V) when not is_tuple(N) -> later(?EMPTY, S, From, V);
later(N, 0, From, V) ->
    More = erlang:insert_element(From + 1, N, V),
    {erlang:delete_element(?FANOUT + 1, More), element(?FANOUT + 1, More)};
later(N, S, 0, V) -> all_later(tuple_to_list(N), S, V, []);
later(N, S, From, V) ->
    {Before, [Node | After]} = passed(From bsr S, tuple_to_list(N), []),
    {Node1, V1} = later(Node, S - ?LEVEL_BITS, From band ((1 bsl S) - 1), V),
    all_later(After, S, V1, [Node1 | Before]).

all_later([{V1, V2, V3, V4, V5, V6, V7, V8,
            V9, V10, V11, V12, V13, V14, V15, V16} | Leaves], ?LEVEL_BITS = S, V, Acc) ->
    all_later(Leaves, S, V16, [{V, V1, V2, V3, V4, V5, V6, V7,
                                V8, V9, V10, V11, V12, V13, V14, V15} | Acc]);
all_later([Node | Nodes], S, V, Acc) ->
    {Node1, V1} = later(Node, S - ?LEVEL_BITS, 0, V),
    all_later(Nodes, S, V1, [Node1 | Acc]);
all_later([], _, V, Acc) -> {list_to_tuple(lists:reverse(Acc)), V}.

%% a node without its slot From, what was after that one slot earlier and V in the last.
%% And what was in slot From
earlier(N, _, _, ?HOLE) when not is_tuple(N) -> {N, ?HOLE};
earlier(N, S, From, V) when not is_tuple(N) -> earlier(?EMPTY, S, From, V);
earlier(N, 0, From, V) ->
    {erlang:append_element(erlang:delete_element(From + 1, N), V), element(From + 1, N)};
earlier(N, S, 0, V) ->
    {Nodes, V1} = all_earlier(lists:reverse(tuple_to_list(N)), S, V, []),
    {list_to_tuple(Nodes), V1};
earlier(N, S, From, V) ->
    {Before, [Node | After]} = passed(From bsr S, tuple_to_list(N), []),
    {After1, V1} = all_earlier(lists:reverse(After), S, V, []),
    {Node1, V2} = earlier(Node, S - ?LEVEL_BITS, From band ((1 bsl S) - 1), V1),
    {list_to_tuple(lists:reverse(Before, [Node1 | After1])), V2}.

%% the last node comes first
all_earlier([{V1, V2, V3, V4, V5, V6, V7, V8,
              V9, V10, V11, V12, V13, V14, V15, V16} | Leaves], ?LEVEL_BITS = S, V, Acc) ->
    all_earlier(Leaves, S, V1, [{V2, V3, V4, V5, V6, V7, V8, V9,
                                 V10, V11, V12, V13, V14, V15, V16, V} | Acc]);
all_earlier([Node | Nodes], S, V, Acc) ->
    {Node1, V1} = earlier(Node, S - ?LEVEL_BITS, 0, V),
    all_earlier(Nodes, S, V1, [Node1 | Acc]);
all_earlier([], _, V, Acc) -> {Acc, V}.

passed(0, Nodes, Acc) -> {Acc, Nodes};
passed(K, [N | Nodes], Acc) -> passed(K - 1, Nodes, [N | Acc]).

%% the trie N with Nodes in place of all nodes from place At on, at the level whose
%% nodes hold 1 bsl Level slots each
rebuilt(Nodes, At, Level, S, N) when Level =< S ->
    Parents = chunks(between(N, S - Level, At band bnot ?MASK, At - 1, Nodes), []),
    rebuilt(Parents, At bsr ?LEVEL_BITS, Level + ?LEVEL_BITS, S, N);
rebuilt(Nodes, 0, _, S, _) -> levels(Nodes, S);
rebuilt(Nodes, 1, _, S, N) -> levels([N | Nodes], S).

%% a list that ends early is filled up with holes
split(0, L, Acc) -> {lists:reverse(Acc), L};
split(N, [V | L], Acc) -> split(N - 1, L, [V | Acc]);
split(N, [], Acc) -> split(N - 1, [], [?HOLE | Acc]).

to_list({?VEC_TAG, 0, _, _, _, _}) -> [];
to_list({?VEC_TAG, Size, _, _, _, _} = V) -> between(V, 0, Size - 1);
to_list(T) -> tuple_to_list(T).

%% builds a settled trie from a list longer than ?FLAT_MAX
build([], _) -> {?VEC_TAG, 0, 0, ?EMPTY, 0, ?EMPTY};
build(L, N) -> build_leaves(chunks(L, []), N).

build_leaves(Leaves, N) -> trie(levels(Leaves, 0), N).

trie({S, Root}, N) ->
    Last = N - 1,
    {?VEC_TAG, N, S, Root, Last bsr ?LEVEL_BITS, leaf(Last, S, Root)}.

chunks([], Acc) -> lists:reverse(Acc);
chunks([V1, V2, V3, V4, V5, V6, V7, V8,
        V9, V10, V11, V12, V13, V14, V15, V16 | Rest], Acc) ->
    chunks(Rest, [{V1, V2, V3, V4, V5, V6, V7, V8,
                    V9, V10, V11, V12, V13, V14, V15, V16} | Acc]);
chunks(L, Acc) ->
    {Chunk, Rest} = take(L, ?FANOUT, []),
    chunks(Rest, [Chunk | Acc]).

%% the last few items, padded with holes
take(Rest, 0, Acc) -> {list_to_tuple(lists:reverse(Acc)), Rest};
take([], K, Acc) -> take([], K - 1, [?HOLE | Acc]);
take([X | Rest], K, Acc) -> take(Rest, K - 1, [X | Acc]).

levels([Root], S) -> {S, Root};
levels(Nodes, S) -> levels(chunks(Nodes, []), S + ?LEVEL_BITS).
