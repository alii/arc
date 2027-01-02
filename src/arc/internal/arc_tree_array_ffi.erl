%% a dense js element store where unset slots hold js_hole. It is a bare tuple
%% up to ?FLAT_MAX slots, and a 16-way trie with a hot leaf beyond that
%% trie invariant: every leaf below size except the hot one is in the trie
-module(arc_tree_array_ffi).
-compile({no_auto_import, [size/1]}).
-compile({inline, [in_map/2, in_node/2]}).
-export([new/0, from_list/1, from_parts/2, nothing_yet/0, with_more/2, whole/1, from_map/2, trie_from_list/1, filled/2, filled_in_parts/2, get_or_hole/2, get/2, run_at/2, set/3, overwrite/3, set_list/3, size/1, resize/2,
         reset/2, holds/2, sparse_fold/3, to_list/1, settled/1, is_whole/1, dense_list/2, append_list/2, joined/2,
         range_list/3, list_from/2, between/3, map_leaves/3, drop_first/3, moved/2,
         inserted/3, prepend/3, splice/5]).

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

%% from values that come a few at a time, so that they are never all in a list.
%% Next gives {Values, State1} for a state, until it gives done
from_parts(Next, State) -> from_parts(Next(State), Next, nothing_yet()).

from_parts({Values, State}, Next, Begun) -> from_parts(Next(State), Next, with_more(Values, Begun));
from_parts(done, _, Begun) -> whole(Begun).

%% an array that is being made, as {its last values that don't fill a leaf yet, how many
%% are in leaves, those leaves with the last one first}
nothing_yet() -> {[], 0, []}.

with_more(Values, {Rest, N, Leaves}) -> full_leaves(Rest ++ Values, N, Leaves).

whole({Rest, N, Leaves}) when N + length(Rest) =< ?FLAT_MAX ->
    list_to_tuple(lists:append([tuple_to_list(Leaf) || Leaf <- lists:reverse(Leaves)]) ++ Rest);
whole({Rest, N, Leaves}) -> build_leaves(chunks(Rest, Leaves), N + length(Rest)).

full_leaves([V1, V2, V3, V4, V5, V6, V7, V8,
             V9, V10, V11, V12, V13, V14, V15, V16 | Rest], N, Leaves) ->
    full_leaves(Rest, N + ?FANOUT, [{V1, V2, V3, V4, V5, V6, V7, V8,
                                     V9, V10, V11, V12, V13, V14, V15, V16} | Leaves]);
full_leaves(Rest, N, Leaves) -> {Rest, N, Leaves}.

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

%% for a list whose slots are written far more often than it is read whole
trie_from_list(L) ->
    case length(L) of
        N when N =< ?FANOUT -> list_to_tuple(L);
        N -> build(L, N)
    end.

%% Size times V, sharing all nodes that are alike
filled(Size, V) when Size =< ?FLAT_MAX -> erlang:make_tuple(Size, V);
filled(Size, V) -> filled_in_parts(Size, V).

%% the same with no tuple longer than ?FANOUT, for slots that are all written to often
filled_in_parts(Size, V) when Size =< ?FANOUT -> erlang:make_tuple(Size, V);
filled_in_parts(Size, V) ->
    Full = erlang:make_tuple(?FANOUT, V),
    Last = Size - 1,
    {S, Root} = filled_root(Size, 0, Full, V),
    {?VEC_TAG, Size, S, Root, Last bsr ?LEVEL_BITS, leaf(Last, S, Root)}.

filled_root(Size, S, Full, V) when Size > 1 bsl (S + ?LEVEL_BITS) ->
    filled_root(Size, S + ?LEVEL_BITS, erlang:make_tuple(?FANOUT, Full), V);
filled_root(Size, S, Full, V) -> {S, filled_node(Size, S, Full, V)}.

%% the first Size slots under a node of which Full is a full one
filled_node(Size, S, Full, _) when Size =:= 1 bsl (S + ?LEVEL_BITS) -> Full;
filled_node(Size, 0, _, V) ->
    erlang:make_tuple(?FANOUT, ?HOLE, [{I, V} || I <- lists:seq(1, Size)]);
filled_node(Size, S, Full, V) ->
    Child = element(1, Full),
    Whole = [{I, Child} || I <- lists:seq(1, Size bsr S)],
    case Size band ((1 bsl S) - 1) of
        0 -> erlang:make_tuple(?FANOUT, ?HOLE, Whole);
        Rest ->
            Part = filled_node(Rest, S - ?LEVEL_BITS, Child, V),
            erlang:make_tuple(?FANOUT, ?HOLE, [{(Size bsr S) + 1, Part} | Whole])
    end.

size({?VEC_TAG, Size, _, _, _, _}) -> Size;
size(T) when is_tuple(T) -> tuple_size(T).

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
get_or_hole(I, T) when is_tuple(T), I < tuple_size(T), I >= 0 -> element(I + 1, T);
get_or_hole(_, _) -> ?HOLE.

get(I, V) ->
    case get_or_hole(I, V) of
        ?HOLE -> ?NONE;
        X -> {?SOME, X}
    end.

%% the tuple that holds slot I, and the slot that it starts with
run_at(I, {?VEC_TAG, _, _, _, HotIx, Hot}) when I bsr ?LEVEL_BITS =:= HotIx ->
    {HotIx bsl ?LEVEL_BITS, Hot};
run_at(I, {?VEC_TAG, Size, 8, N, _, _}) when I < Size, I >= 0 ->
    {I band bnot ?MASK, in_node((I bsr 4) band ?MASK, in_node(I bsr 8, N))};
run_at(I, {?VEC_TAG, Size, S, N, _, _}) when I < Size, I >= 0 ->
    {I band bnot ?MASK, leaf(I, S, N)};
run_at(I, T) when is_tuple(T), element(1, T) =/= ?VEC_TAG, I < tuple_size(T), I >= 0 -> {0, T};
run_at(_, _) -> none.

%% nodes with nothing in them may be a hole
in_node(Ix, N) when is_tuple(N) ->
    case element(Ix + 1, N) of
        ?HOLE -> ?EMPTY;
        Below -> Below
    end.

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
set(I, V, T) when is_tuple(T), I < tuple_size(T), I >= 0 -> setelement(I + 1, T, V);
set(I, V, T) when is_tuple(T), I =:= tuple_size(T), I < ?FLAT_MAX ->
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
overwrite(I, V, T) when is_tuple(T), I < tuple_size(T), I >= 0 ->
    case element(I + 1, T) of
        ?HOLE -> hole;
        _ -> setelement(I + 1, T, V)
    end;
overwrite(_, _, _) -> hole.

%% with Values from slot I on, which has to have all of these slots already
set_list(_, [], A) -> A;
set_list(I, [V], A) -> set(I, V, A);
set_list(I, Values, {?VEC_TAG, Size, S, N, HotIx, Hot}) ->
    {S, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
    N2 = set_leaves(I, Values, S, N1),
    {?VEC_TAG, Size, S, N2, HotIx, leaf(HotIx bsl ?LEVEL_BITS, S, N2)};
set_list(I, Values, T) when is_tuple(T) ->
    {Before, After} = lists:split(I, tuple_to_list(T)),
    list_to_tuple(Before ++ Values ++ lists:nthtail(length(Values), After)).

set_leaves(_, [], _, N) -> N;
set_leaves(I, Values, S, N) ->
    {Leaf, Rest} = set_in_leaf((I band ?MASK) + 1, Values, leaf(I, S, N)),
    {S, N1} = put_leaf(I band bnot ?MASK, Leaf, S, N),
    set_leaves((I bor ?MASK) + 1, Rest, S, N1).

set_in_leaf(1, [V1, V2, V3, V4, V5, V6, V7, V8,
                V9, V10, V11, V12, V13, V14, V15, V16 | Rest], _) ->
    {{V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16}, Rest};
set_in_leaf(K, [V | Values], Leaf) when K =< ?FANOUT ->
    set_in_leaf(K + 1, Values, setelement(K, Leaf, V));
set_in_leaf(_, Rest, Leaf) -> {Leaf, Rest}.

indexed([X | Xs], K) -> [{K, X} | indexed(Xs, K + 1)];
indexed([], _) -> [].

promote(T) when is_tuple(T) -> build(tuple_to_list(T), tuple_size(T)).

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
            {?VEC_TAG, NewSize, S, N, HotIx,
             clear_between(Hot, (Last band ?MASK) + 2, ((Size - 1) band ?MASK) + 1)};
        OldHi ->
            {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
            N2 = case OldHi of
                Ix -> N1;
                _ -> prune(Last, S1, N1)
            end,
            {?VEC_TAG, NewSize, S1, N2, Ix,
             clear_from(leaf(Last, S1, N2), (Last band ?MASK) + 1)}
    end;
resize(T, NewSize) when is_tuple(T), NewSize >= tuple_size(T) -> T;
resize(T, NewSize) when is_tuple(T), NewSize >= 0, NewSize =:= tuple_size(T) - 1 ->
    erlang:delete_element(NewSize + 1, T);
resize(T, NewSize) when NewSize >= 0 ->
    list_to_tuple(lists:sublist(tuple_to_list(T), NewSize)).

clear_between(T, Ix, To) when Ix > To -> T;
clear_between(T, Ix, To) -> clear_between(setelement(Ix, T, ?HOLE), Ix + 1, To).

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

%% the same array with what F makes of each leaf, a tuple of values and holes. F takes
%% and gives an accumulator as well, and gives unchanged for a leaf that stays
map_leaves(F, Acc, {?VEC_TAG, _, _, _, _, _} = V) ->
    {?VEC_TAG, Size, S, N, _, _} = settle(V),
    case map_subtree(F, Acc, N, S, 0, Size) of
        {unchanged, Acc1} -> {V, Acc1};
        {N1, Acc1} -> {trie({S, N1}, Size), Acc1}
    end;
map_leaves(F, Acc, T) ->
    case F(T, Acc) of
        {unchanged, Acc1} -> {T, Acc1};
        Changed -> Changed
    end.

map_subtree(_, Acc, N, _, Base, Size) when Base >= Size; not is_tuple(N) -> {unchanged, Acc};
map_subtree(F, Acc, N, 0, _, _) -> F(N, Acc);
map_subtree(F, Acc, N, S, Base, Size) ->
    Each = fun(Child, {At, Changed, Acc1}) ->
        case map_subtree(F, Acc1, Child, S - ?LEVEL_BITS, At, Size) of
            {unchanged, Acc2} -> {Child, {At + (1 bsl S), Changed, Acc2}};
            {Child1, Acc2} -> {Child1, {At + (1 bsl S), true, Acc2}}
        end
    end,
    case lists:mapfoldl(Each, {Base, false, Acc}, tuple_to_list(N)) of
        {_, {_, false, Last}} -> {unchanged, Last};
        {Children, {_, true, Last}} -> {list_to_tuple(Children), Last}
    end.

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

%% what every slot from From on holds
list_from(From, A) ->
    case size(A) of
        Size when From < Size -> between(A, From, Size - 1);
        _ -> []
    end.

% every slot from Lo to Hi, which are both within the size
between({?VEC_TAG, _, _, _, HotIx, Hot}, Lo, Hi)
  when Lo bsr ?LEVEL_BITS =:= HotIx, Hi bsr ?LEVEL_BITS =:= HotIx ->
    slots(Hot, Lo band ?MASK, Hi band ?MASK, []);
between({?VEC_TAG, _, _, _, _, _} = V, Lo, Hi) when Hi - Lo < ?FLAT_MAX ->
    leaf_by_leaf(V, Lo, Hi, []);
between({?VEC_TAG, _, _, _, _, _} = V, Lo, Hi) ->
    {?VEC_TAG, _, S, N, _, _} = settle(V),
    between(N, S, Lo, Hi, []);
between(T, Lo, Hi) when is_tuple(T), Lo =:= 0, Hi + 1 =:= tuple_size(T) -> tuple_to_list(T);
between(T, Lo, Hi) -> slots(T, Lo, Hi, []).

leaf_by_leaf(V, Lo, Hi, Acc) when Lo =< Hi ->
    {Start, Leaf} = run_at(Hi, V),
    Acc1 = slots(Leaf, max(Lo - Start, 0), Hi - Start, Acc),
    leaf_by_leaf(V, Lo, Start - 1, Acc1);
leaf_by_leaf(_, _, _, Acc) -> Acc.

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

slots(T, Lo, I, Acc) when I - Lo >= 7 ->
    slots(T, Lo, I - 8,
          [element(I - 6, T), element(I - 5, T), element(I - 4, T), element(I - 3, T),
           element(I - 2, T), element(I - 1, T), element(I, T), element(I + 1, T) | Acc]);
slots(_, Lo, I, Acc) when I < Lo -> Acc;
slots(T, Lo, I, Acc) -> slots(T, Lo, I - 1, [element(I + 1, T) | Acc]).

%% values written at size, size + 1, ..
append_list({?VEC_TAG, Size, _, _, _, _} = V, L) -> written(V, Size, L, length(L));
append_list(T, L) -> from_list(tuple_to_list(T) ++ L).

%% the N values of L from slot At on, where the array then ends. Where they are many, the
%% nodes that are wholly before them are kept and the others made again
written(V, At, L, N) when At + N =< ?FLAT_MAX -> list_to_tuple(between(V, 0, At - 1) ++ L);
written(V, At, L, N) when N > ?FANOUT ->
    {S, Root} = settled(V),
    trie(rebuilt(L, At, 0, S, Root), At + N);
written(V, At, L, _) -> append_few(resize(V, At), L).

append_few({?VEC_TAG, Size, _, _, _, _} = V, [X | L]) when Size band ?MASK =/= 0 ->
    append_few(set(Size, X, V), L);
append_few(V, L) -> append_leaves(V, L).

append_leaves(V, []) -> V;
append_leaves({?VEC_TAG, Size, S, N, HotIx, Hot}, L) ->
    {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
    Ix = Size bsr ?LEVEL_BITS,
    case L of
        [V1, V2, V3, V4, V5, V6, V7, V8,
         V9, V10, V11, V12, V13, V14, V15, V16 | Rest] ->
            Leaf = {V1, V2, V3, V4, V5, V6, V7, V8,
                    V9, V10, V11, V12, V13, V14, V15, V16},
            append_leaves({?VEC_TAG, Size + ?FANOUT, S1, N1, Ix, Leaf}, Rest);
        _ ->
            {Leaf, []} = take(L, ?FANOUT, []),
            {?VEC_TAG, Size + length(L), S1, N1, Ix, Leaf}
    end.

%% A with the values of L after its own
joined(A, []) -> A;
joined({?VEC_TAG, _, _, _, _, _} = A, L) -> append_list(A, L);
joined(T, [V]) when is_tuple(T), tuple_size(T) < ?FLAT_MAX -> erlang:append_element(T, V);
joined(A, L) -> from_list(tuple_to_list(A) ++ L).

%% whether no slot is a hole
is_whole({?VEC_TAG, Size, S, N, HotIx, Hot}) ->
    {S1, N1} = put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N),
    is_whole(N1, S1, Size);
is_whole(T) when is_tuple(T) -> is_set(T, tuple_size(T)).

%% the first Size slots under a node
is_whole(_, _, Size) when Size =< 0 -> true;
is_whole(N, _, _) when not is_tuple(N) -> false;
is_whole(N, ?LEVEL_BITS, Size) -> are_set(tuple_to_list(N), Size);
is_whole(N, 0, Size) -> is_set(N, min(Size, ?FANOUT));
is_whole(N, S, Size) ->
    is_whole(element(1, N), S - ?LEVEL_BITS, min(Size, 1 bsl S))
        andalso are_whole(N, 2, S, Size - (1 bsl S)).

are_whole(N, Ix, S, Size) when Ix =< ?FANOUT, Size > 0 ->
    is_whole(element(Ix, N), S - ?LEVEL_BITS, min(Size, 1 bsl S))
        andalso are_whole(N, Ix + 1, S, Size - (1 bsl S));
are_whole(_, _, _, _) -> true.

%% the first Size slots of leaves side by side
are_set([{V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16} | Leaves], Size)
  when Size >= ?FANOUT,
       V1 =/= ?HOLE, V2 =/= ?HOLE, V3 =/= ?HOLE, V4 =/= ?HOLE,
       V5 =/= ?HOLE, V6 =/= ?HOLE, V7 =/= ?HOLE, V8 =/= ?HOLE,
       V9 =/= ?HOLE, V10 =/= ?HOLE, V11 =/= ?HOLE, V12 =/= ?HOLE,
       V13 =/= ?HOLE, V14 =/= ?HOLE, V15 =/= ?HOLE, V16 =/= ?HOLE ->
    are_set(Leaves, Size - ?FANOUT);
are_set([Leaf | _], Size) when Size > 0, Size < ?FANOUT, is_tuple(Leaf) -> is_set(Leaf, Size);
are_set(_, Size) -> Size =< 0.

is_set(T, I)
  when I >= 8,
       element(I, T) =/= ?HOLE, element(I - 1, T) =/= ?HOLE,
       element(I - 2, T) =/= ?HOLE, element(I - 3, T) =/= ?HOLE,
       element(I - 4, T) =/= ?HOLE, element(I - 5, T) =/= ?HOLE,
       element(I - 6, T) =/= ?HOLE, element(I - 7, T) =/= ?HOLE ->
    is_set(T, I - 8);
is_set(_, 0) -> true;
is_set(T, I) -> element(I, T) =/= ?HOLE andalso is_set(T, I - 1).

%% whether no slot from From on is a hole. A hole before From may give false too, but
%% where most slots come before it they aren't looked at
%% the rest is for values that begin at slot Off, with only holes before it, and
%% gives {Off, A} again

%% without the first Count. They are only let go of, until there are as many
%% empty slots as values; so each value is moved about once at most
drop_first(Off, {?VEC_TAG, Size, _, _, _, _} = A, Count)
  when Size - Off - Count > ?FLAT_MAX, Off + Count =< Size - Off - Count ->
    {Off + Count, clear(Off, Off + Count, A)};
drop_first(Off, {?VEC_TAG, _, _, _, _, _} = A, Count) -> moved(Off + Count, A);
drop_first(0, T, 1) when is_tuple(T), tuple_size(T) > 0 -> {0, erlang:delete_element(1, T)};
drop_first(Off, T, Count) -> {0, list_to_tuple(drop(Off + Count, tuple_to_list(T)))}.

%% to begin at slot 0
moved(Off, A) ->
    case size(A) of
        Size when Off >= Size -> {0, {}};
        Size -> {0, from_list(between(A, Off, Size - 1))}
    end.

%% the hot leaf comes along with the first slot of one only, as the next value of a queue
%% goes in where it is now
clear(I, End, {?VEC_TAG, Size, S, N, HotIx, Hot})
  when I < End, I bsr ?LEVEL_BITS =/= HotIx, I band ?MASK =/= 0 ->
    clear(I + 1, End, {?VEC_TAG, Size, S, clear_walk(I, S, N), HotIx, Hot});
clear(I, End, A) when I < End -> clear(I + 1, End, set(I, ?HOLE, A));
clear(_, _, A) -> A.

%% a leaf whose last slot goes has nothing left
clear_walk(I, 0, _) when I band ?MASK =:= ?MASK -> ?EMPTY;
clear_walk(I, 0, Leaf) when is_tuple(Leaf) -> setelement((I band ?MASK) + 1, Leaf, ?HOLE);
clear_walk(I, S, N) when is_tuple(N) ->
    Ix = ((I bsr S) band ?MASK) + 1,
    setelement(Ix, N, clear_walk(I, S - ?LEVEL_BITS, element(Ix, N)));
clear_walk(_, _, N) -> N.

drop(_, []) -> [];
drop(0, L) -> L;
drop(N, [_ | L]) -> drop(N - 1, L).

%% a bare tuple with V before the slot I
inserted(I, V, T) when is_tuple(T), tuple_size(T) < ?FLAT_MAX -> erlang:insert_element(I + 1, T, V);
inserted(I, V, T) ->
    {_, A} = splice(0, T, I, 0, [V]),
    A.

%% with the values of L before the first
prepend(0, T, [V]) when element(1, T) =/= ?VEC_TAG -> {0, inserted(0, V, T)};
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

%% with Items in place of the Count values from Start on. What comes before them stays
%% where it is, unless that is so little that it moves instead of what comes after them.
%% Where about as many come as go, the ones after them move a leaf at a time
splice(Off, {?VEC_TAG, Size, _, _, _, _} = A, Start, Count, Items)
  when Size - Off - Start - Count > ?FLAT_MAX,
       (Start + Count + length(Items)) bsl 5 < Size - Off ->
    Before = between(A, Off, Off + Start - 1),
    {Off1, After} = drop_first(Off, A, Start + Count),
    prepend(Off1, After, Before ++ Items);
splice(Off, {?VEC_TAG, Size, _, _, _, _} = A, Start, Count, Items)
  when Off + Start + Count < Size, Count =< ?FEW_MOVES, length(Items) =< ?FEW_MOVES,
       Size - Count > ?FLAT_MAX ->
    {Off, in_place(A, Off + Start, Count, Items)};
splice(Off, {?VEC_TAG, Size, _, _, _, _} = A, Start, Count, Items) when Off + Start =< Size ->
    From = Off + Start + Count,
    Written = length(Items) + max(Size - From, 0),
    {Off, written(A, Off + Start, Items ++ list_from(From, A), Written)};
splice(Off, A, Start, Count, Items) ->
    {Before, Rest} = split(Start, drop(Off, to_list(A)), []),
    {0, from_list(Before ++ Items ++ drop(Count, Rest))}.

in_place(A, _, 0, []) -> A;
in_place(A, At, 0, [V | Items]) -> in_place(one_more(A, At, V), At + 1, 0, Items);
in_place(A, At, Count, []) -> in_place(one_less(A, At), At, Count - 1, []);
in_place(A, At, Count, [V | Items]) -> in_place(set(At, V, A), At + 1, Count - 1, Items).

one_more({?VEC_TAG, Size, _, _, _, _} = A, At, V) ->
    {S, N} = settled(A),
    case later(N, S, At, V) of
        {N1, Last} when Size =:= ?FANOUT bsl S ->
            trie(put_leaf(Size, setelement(1, ?EMPTY, Last), S, N1), Size + 1);
        {N1, _} -> trie({S, N1}, Size + 1)
    end.

one_less({?VEC_TAG, Size, _, _, _, _} = A, At) ->
    {S, N} = settled(A),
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

%% how far to shift an index for the root of a trie with every leaf in it, and that
settled({?VEC_TAG, _, S, N, HotIx, Hot}) -> put_leaf(HotIx bsl ?LEVEL_BITS, Hot, S, N).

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
