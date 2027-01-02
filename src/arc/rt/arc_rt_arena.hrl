%% the arena's layout and its read, for kernels hot enough to want it inlined.
%% arc_rt_arena_ffi describes the layout and owns the writes, but for the two
%% that arc_interp_thread_props_ffi makes into the hot leaf

-ifndef(ARC_RT_ARENA_HRL).
-define(ARC_RT_ARENA_HRL, true).

-define(ARENA(LastId, Last, HotIx, Hot, WarmIx, Warm, Low, Shift, Root),
        {LastId, Last, HotIx, Hot, WarmIx, Warm, Low, Shift, Root}).
%% how many leaves low holds
-define(LOW_LEAVES, 128).
-define(LEAF_BITS, 4).
-define(LEAF_MASK, 15).
-define(NODE_BITS, 5).
-define(NODE_MASK, 31).
%% the collector's marks come a word to two leaves
-define(MARK_BITS, 5).
-define(MARK_MASK, 31).
-ifdef(ATOMVM).
%% an id is boxed there, its leaf should not be, and a bound would only cost. every
%% use of a constant past 28 bits makes a box too, so ?FIRST_ID is masked off and not
%% taken off
-define(IS_CELL_ID(I), is_integer(I)).
-define(SMALL_MASK, 16#7FFFFFF).
-define(LEAF_NO(I), (((I) bsr ?LEAF_BITS) band ?SMALL_MASK)).
-define(MARK_NO(I), (((I) bsr ?MARK_BITS) band ?SMALL_MASK)).
-define(MARKS_FROM(Ix), (((Ix) bsl ?MARK_BITS) + ?FIRST_ID)).
-define(FIRST_LEAF, 0).
-else.
%% the bound tells the compiler an id is never a bignum
-define(IS_CELL_ID(I), is_integer(I), ?FIRST_ID =< I, I =< ?LAST_ID).
-define(LEAF_NO(I), ((I) bsr ?LEAF_BITS)).
-define(MARK_NO(I), ((I) bsr ?MARK_BITS)).
-define(MARKS_FROM(Ix), ((Ix) bsl ?MARK_BITS)).
-define(FIRST_LEAF, (?FIRST_ID bsr ?LEAF_BITS)).
-endif.
-define(IS_LOW_LEAF(Ix), ((Ix) < ?FIRST_LEAF + ?LOW_LEAVES)).
-define(LOW_LEAF(Ix, Low), element((Ix) - (?FIRST_LEAF - 1), Low)).
-define(IN_FIRST_NODE(Ix), ((Ix) < ?FIRST_LEAF + 16#400)).
-define(KID(I, Shift, Node), element((((I) bsr (Shift)) band ?NODE_MASK) + 1, Node)).
-define(IN_LEAF(I, Leaf), element(((I) band ?LEAF_MASK) + 1, Leaf)).

-compile({inline, [arena_get/2]}).
-compile({nowarn_unused_function, [arena_get/2]}).
%% early cells sit down the left edge however deep the trie has grown, so
%% those skip the indexed steps
arena_get(I, ?ARENA(LastId, Last, HotIx, Hot, WarmIx, Warm, Low, Shift, Root))
  when ?IS_CELL_ID(I) ->
    case ?LEAF_NO(I) of
        HotIx when I =:= LastId -> Last;
        HotIx -> ?IN_LEAF(I, Hot);
        WarmIx -> ?IN_LEAF(I, Warm);
        Ix when ?IS_LOW_LEAF(Ix) -> ?IN_LEAF(I, ?LOW_LEAF(Ix, Low));
        Ix ->
            Node9 = case Shift of
                9 -> Root;
                14 when ?IN_FIRST_NODE(Ix) -> element(1, Root);
                14 -> ?KID(I, 14, Root);
                19 when ?IN_FIRST_NODE(Ix) -> element(1, element(1, Root));
                19 -> ?KID(I, 14, ?KID(I, 19, Root));
                24 when ?IN_FIRST_NODE(Ix) -> element(1, element(1, element(1, Root)));
                %% past 2^29 cells. All heights together, since this is inlined hundreds of times
                _ when is_integer(Shift) ->
                    Node34 = if Shift >= 39 -> ?KID(I, 39, Root); true -> Root end,
                    Node29 = if Shift >= 34 -> ?KID(I, 34, Node34); true -> Node34 end,
                    Node24 = if Shift >= 29 -> ?KID(I, 29, Node29); true -> Node29 end,
                    ?KID(I, 14, ?KID(I, 19, ?KID(I, 24, Node24)))
            end,
            ?IN_LEAF(I, ?KID(I, 4, ?KID(I, 9, Node9)))
    end.

-endif.
