%% text is utf-8 but for half a surrogate pair by itself, which is the 3 bytes that
%% utf-8 would have for it. That is called wtf-8

%% what text is read by: 7 bytes, as many as a small integer takes
-define(ASCII_HI_MASK, 16#80808080808080).

%% the two halves of a codepoint past U+FFFF, and the codepoint that two halves make
-define(HIGH_HALF(C), (16#D7C0 + ((C) bsr 10))).
-define(LOW_HALF(C), (16#DC00 + ((C) band 16#3FF))).
-define(WHOLE(High, Low), (((High) bsl 10) + (Low) - 16#35FDC00)).
-define(IS_HIGH_HALF(U), ((U) band 16#FC00 =:= 16#D800)).
-define(IS_LOW_HALF(U), ((U) band 16#FC00 =:= 16#DC00)).
-define(IS_HALF(C), ((C) >= 16#D800 andalso (C) =< 16#DFFF)).

%% half U as the segments of a binary. In a pattern its bits come in two parts, the
%% first of which is from 32 up, as less than that is some other character
-define(HALF(U), 16#ED, 2:2, ((U) bsr 6):6, 2:2, (U):6).
-define(HALF(Hi, Lo), 16#ED, 2:2, Hi:6, 2:2, Lo:6).
-define(HALF_OF(Hi, Lo), (16#D000 bor ((Hi) bsl 6) bor (Lo))).

%% the codepoint that stands for a half where halves can't be, as in what pcre reads.
%% These are private use codepoints at the end of the last plane, which have no use
-define(STAND_IN(U), (16#100000 + (U))).

%% a bit at the top of every byte of a word that is 16#ED or more. Only those begin a
%% codepoint past U+FFFF or a half
-define(FROM_ED(W),
        ((((W) band 16#7F7F7F7F7F7F7F) + 16#13131313131313) band (W) band ?ASCII_HI_MASK)).
%% of every byte that begins a codepoint past U+FFFF
-define(FOURS(W),
        ((((W) band 16#70707070707070) + 16#10101010101010) band (W) band ?ASCII_HI_MASK)).
-define(ENDS_IN_ED(W), ((W) band 16#FF =:= 16#ED)).
-define(STARTS_FROM_A0(W), ((W) >= 16#A0000000000000)).
%% not 0 if a half begins in a word, unless only its first byte is in there
-define(HALVES(W),
        ((((?FROM_ED(W) bsr 6) band (bnot (W)) band 16#02020202020202) bsr 4) band (W))).
%% whether no half begins in a word, and whether no codepoint past U+FFFF does either
-define(HAS_NO_HALF(W),
        (?FROM_ED(W) =:= 0 orelse (?HALVES(W) =:= 0 andalso not ?ENDS_IN_ED(W)))).
-define(IS_NARROW(W),
        (?FROM_ED(W) =:= 0
         orelse (?FOURS(W) bor ?HALVES(W) =:= 0 andalso not ?ENDS_IN_ED(W)))).
-define(IS_NARROW(W1, W2, W3, W4),
        (?FROM_ED(W1) bor ?FROM_ED(W2) bor ?FROM_ED(W3) bor ?FROM_ED(W4) =:= 0
         orelse (?FOURS(W1) bor ?FOURS(W2) bor ?FOURS(W3) bor ?FOURS(W4)
                 bor ?HALVES(W1) bor ?HALVES(W2) bor ?HALVES(W3) bor ?HALVES(W4) =:= 0
                 andalso not (?ENDS_IN_ED(W1) andalso ?STARTS_FROM_A0(W2))
                 andalso not (?ENDS_IN_ED(W2) andalso ?STARTS_FROM_A0(W3))
                 andalso not (?ENDS_IN_ED(W3) andalso ?STARTS_FROM_A0(W4))
                 andalso not ?ENDS_IN_ED(W4)))).
