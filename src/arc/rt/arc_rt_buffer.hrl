%% how an ArrayBuffer keeps its bytes when they aren't one binary, and the reads and writes
%% of an element that are hot enough to be inlined. arc_rt_buffer_ffi describes the layout
%% and has the rest

-ifndef(ARC_RT_BUFFER_HRL).
-define(ARC_RT_BUFFER_HRL, true).

-define(BLOCK_BITS, 10).
-define(IN_BLOCK(Off), ((Off) band 1023)).
-define(PIECE_BITS, 6).
-define(IN_PIECE(Off), ((Off) band 63)).
-define(PIECE_NO(Off), ((Off) bsr ?PIECE_BITS)).
-define(SLOT_NO(PieceNo), (((PieceNo) band 15) + 1)).

%% Chunked in types.gleam. Last is piece number At, and the tree has an older one.
%% A negative At is ?IN_TREE of the last piece written, which is there like the others
-define(CHUNKED(Tree, Total, Max, Written, At, Last), {chunked, Tree, Total, Max, Written, At, Last}).
-define(IN_TREE(PieceNo), (-1 - (PieceNo))).

%% no buffer is longer, and knowing so saves the sums below the checks for bignums
-define(IS_SIZE(N), is_integer(N), 0 =< N, N < 1 bsl 53).
%% the size of an element is 1 bsl this
-define(SIZE_BITS(Kind),
        (case Kind of
             uint8_kind -> 0;
             uint16_kind -> 1;
             int32_kind -> 2;
             float64_kind -> 3;
             uint32_kind -> 2;
             int8_kind -> 0;
             uint8_clamped_kind -> 0;
             int16_kind -> 1;
             float32_kind -> 2;
             float16_kind -> 1
         end)).

%% Last is 16 little-endian words once whole numbers are written to it. No element is
%% in more than one of them but for a float64
-define(WORD_NO(Off), ((((Off) bsr 2) band 15) + 1)).
-define(IN_WORD(Off), (((Off) band 3) bsl 3)).
-define(WORD(Words, Off), element(?WORD_NO(Off), Words)).
-define(LOW(Mask, Words, Off), ((?WORD(Words, Off) bsr ?IN_WORD(Off)) band (Mask))).
-define(SIGNED_IN(Sign, N), (((N) bxor (Sign)) - (Sign))).
%% the element at Off of it, or miss for a float
-define(IN_WORDS(Kind, Words, Off),
        (case Kind of
             uint8_kind -> ?LOW(16#FF, Words, Off);
             uint16_kind -> ?LOW(16#FFFF, Words, Off);
             int32_kind -> ?SIGNED_IN(16#80000000, ?WORD(Words, Off));
             uint32_kind -> ?WORD(Words, Off);
             int8_kind -> ?SIGNED_IN(16#80, ?LOW(16#FF, Words, Off));
             uint8_clamped_kind -> ?LOW(16#FF, Words, Off);
             int16_kind -> ?SIGNED_IN(16#8000, ?LOW(16#FFFF, Words, Off));
             _ -> miss
         end)).
%% with the bits of Mask, which is as wide as an element, from the whole number I at Off
-define(WITH_LOW(Words, Off, Mask, I),
        begin
            Kept = bnot ((Mask) bsl ?IN_WORD(Off)),
            Put = ((I) band (Mask)) bsl ?IN_WORD(Off),
            case ?WORD_NO(Off) of
                1 -> ?WORD_WITH(1, Words);
                2 -> ?WORD_WITH(2, Words);
                3 -> ?WORD_WITH(3, Words);
                4 -> ?WORD_WITH(4, Words);
                5 -> ?WORD_WITH(5, Words);
                6 -> ?WORD_WITH(6, Words);
                7 -> ?WORD_WITH(7, Words);
                8 -> ?WORD_WITH(8, Words);
                9 -> ?WORD_WITH(9, Words);
                10 -> ?WORD_WITH(10, Words);
                11 -> ?WORD_WITH(11, Words);
                12 -> ?WORD_WITH(12, Words);
                13 -> ?WORD_WITH(13, Words);
                14 -> ?WORD_WITH(14, Words);
                15 -> ?WORD_WITH(15, Words);
                16 -> ?WORD_WITH(16, Words)
            end
        end).
-define(WORD_WITH(N, Words), setelement(N, Words, (element(N, Words) band Kept) bor Put)).
-define(MASK(Kind),
        (case Kind of
             uint8_kind -> 16#FF;
             uint16_kind -> 16#FFFF;
             int32_kind -> 16#FFFFFFFF;
             uint32_kind -> 16#FFFFFFFF;
             int8_kind -> 16#FF;
             uint8_clamped_kind -> 16#FF;
             int16_kind -> 16#FFFF;
             _ -> 0
         end)).

%% and 8 numbers, or what stands for nan and the infinities, once a float64 is
-define(FLOAT_NO(Off), ((((Off) bsr 3) band 7) + 1)).
-define(WITH_FLOAT(Floats, Off, V), (case ?FLOAT_NO(Off) of ?AT8(Floats, V) end)).
%% whether V can be there, and a word can be made of it
-define(IS_EXACT(V), is_integer(V), -(1 bsl 53) < V, V < 1 bsl 53).

-endif.
