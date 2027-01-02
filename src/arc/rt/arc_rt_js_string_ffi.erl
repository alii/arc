%% ascii strings are bare binaries, others are {js_str, Text, Length, Index}. lengths and
%% indexes count utf-16 code units, so a codepoint past U+FFFF is two. text is utf-8,
%% where half a surrogate pair by itself is what arc_rt_wtf8.hrl says. an index tells
%% where a unit is without walking the text up to it. it is one of
%%   Ascii                        how many units at the start are ascii, with at most a
%%                                stride after them
%%   {Ascii, First, Base, Marks}  with unit First + K * stride at byte Base + the Kth of
%%                                Marks, for each one up to Length
%%   Marks                        for {0, 0, 0, Marks}
%% where First is at most a stride from Ascii. joining and slicing move an index along
%% with its text, so the index depends on how a text was made, see IS_ONE_TERM.
%% text that may have a codepoint past U+FFFF or a half has {astral, Index}, and if it
%% may have a half {half, Index}. a long one can have lost them to slicing since. the
%% second unit of a codepoint is 2 bytes into it
-module(arc_rt_js_string_ffi).
-export([from_text/1, from_text_of/3, text/1, distinct_text/1, wtf8/1, length/1, wtf8_size/1, is_str/1,
         codepoint_at/2, codepoint_at/3, unit_at/2, unit_at/3, char_at/2, char_at/3,
         substring/3, concat/2, concat_loose/2, is_less/2, order/2,
         index_of/3, last_index_of/3, includes/3, starts_with/3, ends_with/3, can_split/2,
         matches/3, split/3, byte_offset/2, index_at/2, byte_slice/3,
         char/1, chars/1, char_array/1, char_at_offset/2, units/1, from_codepoints/1,
         from_char_codes/1, normalize/2, compare/2,
         is_well_formed/1, trim/1, trim_start/1, trim_end/1]).
-compile({no_auto_import, [length/1]}).

-include("arc_rt_layout.hrl").
-include("arc_rt_wtf8.hrl").

-compile({inline, [place/2, mark/2, whole/1, indexed/4, next_mark/1, is_halfway/2,
                   index_at/3, find/3, find_last/3]}).

-define(STRIDE, ?UNINDEXED_LEN).
-define(STRIDE_BITS, 5).
-define(MARK_BYTES, 4).
%% bytes of ascii at the start that are worth a wider index
-define(LONG_ASCII, 64).
%% the most bytes that are split with a list of all the pieces
-define(AT_ONCE, 65536).
-define(FEW_PIECES, 16).
%% a slice up to this long gets an index of its own, a longer one shares
-define(OWN_INDEX, 256).

from_text(Bin) when is_binary(Bin) ->
    case ascii(Bin, 0) of
        Ascii when Ascii =:= byte_size(Bin) -> Bin;
        Ascii -> tag(Bin, Ascii)
    end.

%% every character of Bin is one of A's or of B's
from_text_of(Bin, A, B) when is_binary(A), is_binary(B) -> Bin;
from_text_of(Bin, Bin, _) -> Bin;
from_text_of(Bin, {?STR_TAG, Bin, _, _} = A, _) -> A;
from_text_of(Bin, _, _) -> from_text(Bin).

%% text that isn't all ascii, where the first Ascii bytes are
tag(Bin, _) when is_binary(Bin), byte_size(Bin) =< ?STRIDE ->
    case narrow_length(Bin, 0) of
        wide -> wide_tag(Bin, count(Bin, byte_size(Bin), 0), 0, []);
        Len -> {?STR_TAG, Bin, Len, 0}
    end;
tag(Bin, Ascii) when Ascii < ?LONG_ASCII -> tag(Bin, 0, marks(Bin, 0, 0, []));
tag(Bin, Ascii) ->
    <<_:Ascii/binary, Rest/binary>> = Bin,
    tag(Bin, Ascii, marks(Rest, 0, Ascii, [])).

tag(Bin, Ascii, {Width, Left, Marks}) ->
    Len = Ascii + erlang:length(Marks) * ?STRIDE - Left,
    case Width of
        narrow -> {?STR_TAG, Bin, Len, index(Len, Ascii, Marks)};
        wide -> wide_tag(Bin, Len, Ascii, Marks)
    end.

index(Len, Ascii, _) when Len - Ascii =< ?STRIDE -> Ascii;
index(_, 0, Marks) -> pack(Marks);
index(_, Ascii, Marks) -> {Ascii, Ascii, 0, pack(Marks)}.

%% the same for text with a codepoint past U+FFFF or a half
wide_tag(Bin, Len, Ascii, Marks) ->
    case arc_rt_wtf8_ffi:half_at(Bin, 0) of
        none -> {?STR_TAG, Bin, Len, wide_index(astral, Len, Ascii, Marks)};
        _ ->
            case arc_rt_wtf8_ffi:paired(Bin) of
                Bin -> {?STR_TAG, Bin, Len, wide_index(half, Len, Ascii, Marks)};
                Paired -> from_text(Paired)
            end
    end.

wide_index(Kind, Len, _, _) when Len =< ?STRIDE -> short_index(Kind);
wide_index(Kind, Len, Ascii, Marks) -> {Kind, index(Len, Ascii, Marks)}.

%% these two are made once, and not again for every string
short_index(astral) -> {astral, 0};
short_index(half) -> {half, 0}.

%% how many bytes at the start are ascii, give or take a few when not all are
ascii(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N)
    when (W1 bor W2 bor W3 bor W4) band ?ASCII_HI_MASK =:= 0 ->
    ascii(R, N + 28);
ascii(<<W:56, R/binary>>, N) when W band ?ASCII_HI_MASK =:= 0 -> ascii(R, N + 7);
ascii(<<W:24, R/binary>>, N) when W band 16#808080 =:= 0 -> ascii(R, N + 3);
ascii(<<C, R/binary>>, N) when C < 16#80 -> ascii(R, N + 1);
ascii(_, N) -> N.

%% a bit at the top of each byte of a word that begins a codepoint, as every byte but
%% 2#10xxxxxx does
-define(STARTS(W), (((bnot (W)) bor ((W) bsl 1)) band ?ASCII_HI_MASK)).
%% the remainder by 255 of words with a bit in some bytes is how many bits they have
-define(BITS(Sum), (((Sum) bsr 7) rem 255)).
%% how many codepoints begin in a word or four, which are as many units if it is narrow
-define(CODEPOINTS(W), ?BITS(?STARTS(W))).
-define(CODEPOINTS(W1, W2, W3, W4),
        ?BITS(?STARTS(W1) + ?STARTS(W2) + ?STARTS(W3) + ?STARTS(W4))).
%% how many units those have
-define(UNITS(W), ?BITS(?STARTS(W) + ?FOURS(W))).
-define(UNITS(W1, W2, W3, W4),
        ?BITS(?STARTS(W1) + ?FOURS(W1) + ?STARTS(W2) + ?FOURS(W2)
              + ?STARTS(W3) + ?FOURS(W3) + ?STARTS(W4) + ?FOURS(W4))).

%% how many units, or wide if there is a codepoint past U+FFFF or a half
narrow_length(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N)
    when ?IS_NARROW(W1, W2, W3, W4) ->
    narrow_length(R, N + ?CODEPOINTS(W1, W2, W3, W4));
narrow_length(<<W:56, R/binary>>, N) when ?IS_NARROW(W) ->
    narrow_length(R, N + ?CODEPOINTS(W));
%% where the 7th byte begins what may be a half. the top byte of W counts as a codepoint
narrow_length(<<W:48, R/binary>>, N) when ?IS_NARROW(W) ->
    narrow_length(R, N - 1 + ?CODEPOINTS(W));
narrow_length(<<C, R/binary>>, N) when C band 16#C0 =:= 16#80 -> narrow_length(R, N);
narrow_length(<<C, _/binary>>, _) when C >= 16#F0 -> wide;
narrow_length(<<16#ED, C, _/binary>>, _) when C >= 16#A0 -> wide;
narrow_length(<<_, R/binary>>, N) -> narrow_length(R, N + 1);
narrow_length(<<>>, N) -> N.

%% {narrow or wide, how many units were left to the next one, the offsets of the unit
%% after N others and of every stride from there, last first}. Off is where the text begins
marks(<<W1:56, W2:56, W3:56, W4:56, W5:32, R/binary>>, 0, Off, Acc)
    when (W1 bor W2 bor W3 bor W4 bor W5) band ?ASCII_HI_MASK =:= 0 ->
    marks(R, 0, Off + ?STRIDE, [Off | Acc]);
marks(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N, Off, Acc)
    when N >= 28, ?IS_NARROW(W1, W2, W3, W4) ->
    marks(R, N - ?CODEPOINTS(W1, W2, W3, W4), Off + 28, Acc);
marks(<<W:56, R/binary>>, N, Off, Acc) when N >= 7, ?IS_NARROW(W) ->
    marks(R, N - ?CODEPOINTS(W), Off + 7, Acc);
marks(<<W:48, R/binary>>, N, Off, Acc) when N >= 6, ?IS_NARROW(W) ->
    marks(R, N + 1 - ?CODEPOINTS(W), Off + 6, Acc);
marks(<<C, R/binary>>, N, Off, Acc) when C band 16#C0 =:= 16#80 ->
    marks(R, N, Off + 1, Acc);
marks(<<C, _/binary>> = Bin, N, Off, Acc) when C >= 16#F0 -> wide_marks(Bin, N, Off, Acc);
marks(<<16#ED, C, _/binary>> = Bin, N, Off, Acc) when C >= 16#A0 ->
    wide_marks(Bin, N, Off, Acc);
marks(<<_, R/binary>>, 0, Off, Acc) -> marks(R, ?STRIDE - 1, Off + 1, [Off | Acc]);
marks(<<_, R/binary>>, N, Off, Acc) -> marks(R, N - 1, Off + 1, Acc);
marks(<<>>, 0, Off, Acc) -> {narrow, ?STRIDE, [Off | Acc]};
marks(<<>>, N, _, Acc) -> {narrow, N, Acc}.

%% the same without looking for what makes text wide. a word can have one unit more
%% than it has bytes, when a codepoint of two begins at its last
wide_marks(<<W1:56, W2:56, W3:56, W4:56, W5:32, R/binary>>, 0, Off, Acc)
    when (W1 bor W2 bor W3 bor W4 bor W5) band ?ASCII_HI_MASK =:= 0 ->
    wide_marks(R, 0, Off + ?STRIDE, [Off | Acc]);
wide_marks(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N, Off, Acc) when N > 28 ->
    wide_marks(R, N - ?UNITS(W1, W2, W3, W4), Off + 28, Acc);
wide_marks(<<W:56, R/binary>>, N, Off, Acc) when N > 7 ->
    wide_marks(R, N - ?UNITS(W), Off + 7, Acc);
wide_marks(<<C, R/binary>>, N, Off, Acc) when C band 16#C0 =:= 16#80 ->
    wide_marks(R, N, Off + 1, Acc);
wide_marks(<<C, R/binary>>, 0, Off, Acc) when C >= 16#F0 ->
    wide_marks(R, ?STRIDE - 2, Off + 1, [Off | Acc]);
wide_marks(<<C, R/binary>>, 1, Off, Acc) when C >= 16#F0 ->
    wide_marks(R, ?STRIDE - 1, Off + 1, [Off + 2 | Acc]);
wide_marks(<<C, R/binary>>, N, Off, Acc) when C >= 16#F0 ->
    wide_marks(R, N - 2, Off + 1, Acc);
wide_marks(<<_, R/binary>>, 0, Off, Acc) ->
    wide_marks(R, ?STRIDE - 1, Off + 1, [Off | Acc]);
wide_marks(<<_, R/binary>>, N, Off, Acc) -> wide_marks(R, N - 1, Off + 1, Acc);
wide_marks(<<>>, 0, Off, Acc) -> {wide, ?STRIDE, [Off | Acc]};
wide_marks(<<>>, N, _, Acc) -> {wide, N, Acc}.

%% offsets given last first as the marks of an index
pack([]) -> <<>>;
pack([A]) -> <<A:32>>;
pack([B, A]) -> <<A:32, B:32>>;
pack([C, B, A]) -> <<A:32, B:32, C:32>>;
pack([D, C, B, A]) -> <<A:32, B:32, C:32, D:32>>;
pack([H, G, F, E, D, C, B, A | More]) ->
    Before = pack(More),
    Last = <<A:32, B:32, C:32, D:32, E:32, F:32, G:32, H:32>>,
    ?JOINED(Before, Last);
pack([D, C, B, A | More]) ->
    Before = pack(More),
    Last = <<A:32, B:32, C:32, D:32>>,
    ?JOINED(Before, Last).

%% the text, with U+FFFD for half a surrogate pair by itself. so it is valid utf-8, and
%% anything can take it
text({?STR_TAG, B, _, {half, _}}) -> arc_rt_wtf8_ffi:valid(B);
text({?STR_TAG, B, _, _}) when is_binary(B) -> B;
text(B) when is_binary(B) -> B.

%% the same with a codepoint of its own for each half, for who tells texts apart
distinct_text({?STR_TAG, B, _, {half, _}}) -> element(1, arc_rt_wtf8_ffi:stand_ins(B, halves));
distinct_text(S) -> text(S).

%% the text with its halves, for who knows of them
wtf8({?STR_TAG, B, _, _}) when is_binary(B) -> B;
wtf8(B) when is_binary(B) -> B.

is_well_formed({?STR_TAG, B, _, {half, _}}) -> arc_rt_wtf8_ffi:half_at(B, 0) =:= none;
is_well_formed(_) -> true.

length(B) when is_binary(B) -> byte_size(B);
length({?STR_TAG, _, L, _}) -> L.

wtf8_size(S) -> byte_size(wtf8(S)).

is_str(B) when is_binary(B) -> true;
is_str({?STR_TAG, _, _, _}) -> true;
is_str(_) -> false.

%% a unit N after the one at byte Base, in one integer
-define(PLACE(Base, N), ((Base) bsl 8 bor (N))).
-define(PLACE_BASE(Place), ((Place) bsr 8)).
-define(PLACE_AFTER(Place), ((Place) band 16#FF)).

place(Marks, I) when is_binary(Marks) ->
    ?PLACE(mark(Marks, I bsr ?STRIDE_BITS), I band (?STRIDE - 1));
place(Ascii, I) when is_integer(Ascii) ->
    case I =< Ascii of
        true -> ?PLACE(I, 0);
        false -> ?PLACE(Ascii, I - Ascii)
    end;
place({Ascii, _, _, _}, I) when I =< Ascii -> ?PLACE(I, 0);
place({Ascii, First, _, _}, I) when I < First -> ?PLACE(Ascii, I - Ascii);
place({_, First, Base, Marks}, I) ->
    Past = I - First,
    ?PLACE(Base + mark(Marks, Past bsr ?STRIDE_BITS), Past band (?STRIDE - 1)).

mark(Marks, K) ->
    Skip = K * ?MARK_BYTES,
    <<_:Skip/binary, Off:32/signed, _/binary>> = Marks,
    Off.

%% whether a byte offset is 2 bytes into a codepoint, where its second unit is
is_halfway(B, Off) ->
    case B of
        <<_:Off/binary, 2:2, _:6, _/binary>> -> true;
        _ -> false
    end.

%% byte offset of unit I, 0 =< I =< len
byte_offset(B, I) when is_binary(B) -> I;
byte_offset({?STR_TAG, B, I, _}, I) when is_binary(B) -> byte_size(B);
byte_offset({?STR_TAG, B, _, {_, Index}}, I) ->
    Place = place(Index, I),
    Base = ?PLACE_BASE(Place),
    <<_:Base/binary, R/binary>> = B,
    case {is_halfway(B, Base), ?PLACE_AFTER(Place)} of
        {false, After} -> skip(R, After, Base);
        {true, 0} -> Base;
        {true, After} -> skip(R, After - 1, Base)
    end;
byte_offset({?STR_TAG, B, _, Index}, I) ->
    Place = place(Index, I),
    Base = ?PLACE_BASE(Place),
    <<_:Base/binary, R/binary>> = B,
    skip(R, ?PLACE_AFTER(Place), Base).

%% the offset after N units, Off being where the text begins
skip(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N, Off) when N > 28 ->
    skip(R, N - ?UNITS(W1, W2, W3, W4), Off + 28);
skip(<<W:56, R/binary>>, N, Off) when N > 7; N =:= 7, ?FOURS(W) =:= 0 ->
    skip(R, N - ?UNITS(W), Off + 7);
skip(<<W:56, _/binary>>, N, Off) when W band ?ASCII_HI_MASK =:= 0 -> Off + N;
skip(<<C, R/binary>>, N, Off) when C band 16#C0 =:= 16#80 -> skip(R, N, Off + 1);
skip(_, 0, Off) -> Off;
skip(<<C, _/binary>>, 1, Off) when C >= 16#F0 -> Off + 2;
skip(<<C, R/binary>>, N, Off) when C >= 16#F0 -> skip(R, N - 2, Off + 1);
skip(<<_, R/binary>>, N, Off) -> skip(R, N - 1, Off + 1).

%% the text from a byte offset, both ends where a unit begins
byte_slice(B, Off, Size) when is_binary(B) -> ?PIECE(B, Off, Size);
byte_slice({?STR_TAG, B, _, _} = S, 0, Size) when is_binary(B), Size =:= byte_size(B) -> S;
byte_slice({?STR_TAG, B, _, {_, _}}, Off, Size) when Size =< ?OWN_INDEX ->
    from_text(arc_rt_wtf8_ffi:part(B, Off, Off + Size));
byte_slice({?STR_TAG, B, _, _}, Off, Size) when Size =< ?OWN_INDEX ->
    from_text(?PIECE(B, Off, Size));
byte_slice({?STR_TAG, _, _, {_, _}} = S, Off, Size) ->
    Start = index_at(S, Off),
    substring(S, Start, index_at(S, Off + Size) - Start);
byte_slice({?STR_TAG, B, _, Index} = S, Off, Size) ->
    Part = ?PIECE(B, Off, Size),
    Start = index_at(S, Off),
    case index_at(S, Off + Size) - Start of
        Size -> Part;
        N -> {?STR_TAG, Part, N, sliced(Index, Start, Off, N)}
    end.

trim(B) when is_binary(B) -> arc_rt_utf8_ffi:trim_js_ws(B);
trim({?STR_TAG, B, _, _} = S) when is_binary(B) ->
    From = arc_rt_utf8_ffi:trim_leading_js_ws(B),
    Kept = arc_rt_utf8_ffi:trim_trailing_js_ws(From),
    byte_slice(S, byte_size(B) - byte_size(From), byte_size(Kept)).

trim_start(B) when is_binary(B) -> arc_rt_utf8_ffi:trim_leading_js_ws(B);
trim_start({?STR_TAG, B, _, _} = S) ->
    Size = byte_size(arc_rt_utf8_ffi:trim_leading_js_ws(B)),
    byte_slice(S, byte_size(B) - Size, Size).

trim_end(B) when is_binary(B) -> arc_rt_utf8_ffi:trim_trailing_js_ws(B);
trim_end({?STR_TAG, B, _, _} = S) ->
    byte_slice(S, 0, byte_size(arc_rt_utf8_ffi:trim_trailing_js_ws(B))).

%% the index of the unit at a byte offset
index_at(B, Off) when is_binary(B) -> Off;
index_at({?STR_TAG, B, L, _}, Off) when is_binary(B), Off =:= byte_size(B) -> L;
index_at({?STR_TAG, B, _, {_, Index}}, Off) -> index_at(Index, B, Off);
index_at({?STR_TAG, B, _, Index}, Off) -> index_at(Index, B, Off).

index_at(Marks, B, Off) when is_binary(Marks), is_binary(B) ->
    seek(Marks, Off, 0, 0, byte_size(Marks) div ?MARK_BYTES, byte_size(B), 4, B, 0, 0);
index_at(Ascii, B, Off) when is_integer(Ascii) -> index_after(B, Off, Ascii, Ascii);
index_at({Ascii, _, _, _}, _, Off) when Off =< Ascii -> Off;
index_at({Ascii, First, Base, Marks}, B, Off) when is_binary(Marks), is_binary(B) ->
    case mark(Marks, 0) of
        Start when Off < Base + Start -> index_after(B, Off, Ascii, Ascii);
        Start ->
            seek(Marks, Off - Base, 0, Start, byte_size(Marks) div ?MARK_BYTES,
                 byte_size(B) - Base, 4, B, First, Base)
    end.

%% looks for the last mark at or before Off, which is from the one at Lo and before that
%% at Hi. guesses by how far between them Off is, and halves if that doesn't get there
seek(_, Off, Lo, LoOff, Hi, _, _, B, First, Base) when Hi - Lo =:= 1; Off - LoOff < ?STRIDE ->
    index_after(B, Base + Off, First + Lo * ?STRIDE, Base + LoOff);
seek(Marks, Off, Lo, LoOff, Hi, HiOff, Guesses, B, First, Base) ->
    Mid = case Guesses of
        0 -> (Lo + Hi) div 2;
        _ -> min(Hi - 1, max(Lo + 1, Lo + (Off - LoOff) * (Hi - Lo) div (HiOff - LoOff)))
    end,
    Left = max(Guesses - 1, 0),
    case mark(Marks, Mid) of
        MidOff when MidOff =< Off ->
            seek(Marks, Off, Mid, MidOff, Hi, HiOff, Left, B, First, Base);
        MidOff -> seek(Marks, Off, Lo, LoOff, Mid, MidOff, Left, B, First, Base)
    end.

%% the index of byte Off, where unit I is at byte From before it
index_after(_, Off, I, From) when Off =< From -> I - From + Off;
index_after(B, Off, I, From) ->
    <<_:From/binary, R/binary>> = B,
    case R of
        <<2:2, _:6, _/binary>> -> count(R, Off - From, I + 1);
        _ -> count(R, Off - From, I)
    end.

%% N and how many units are in the next Size bytes, which can end halfway a codepoint
count(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, Size, N) when Size >= 28 ->
    count(R, Size - 28, N + ?UNITS(W1, W2, W3, W4));
count(<<W:56, R/binary>>, Size, N) when Size >= 7 -> count(R, Size - 7, N + ?UNITS(W));
count(<<W:56, _/binary>>, Size, N) when W band ?ASCII_HI_MASK =:= 0 -> N + Size;
count(<<2:2, _:6, _/binary>>, 0, N) -> N - 1;
count(_, 0, N) -> N;
count(<<C, R/binary>>, Size, N) when C band 16#C0 =:= 16#80 -> count(R, Size - 1, N);
count(<<C, R/binary>>, Size, N) when C >= 16#F0 -> count(R, Size - 1, N + 2);
count(<<_, R/binary>>, Size, N) -> count(R, Size - 1, N + 1).

%% the codepoint that begins at an index. that is a half where one is by itself, or is
%% the second of a codepoint
codepoint_at(S, I) ->
    case codepoint_at(S, I, ?NONE) of
        ?NONE -> ?NONE;
        C -> {?SOME, C}
    end.

%% Otherwise is for an index past either end
codepoint_at(B, I, Otherwise) when is_binary(B) ->
    case B of
        <<_:I/binary, C, _/binary>> -> C;
        _ -> Otherwise
    end;
codepoint_at({?STR_TAG, B, Len, {_, _}} = S, I, _) when I >= 0, I < Len ->
    Off = byte_offset(S, I),
    case B of
        <<_:Off/binary, C/utf8, _/binary>> -> C;
        <<_:Off/binary, ?HALF(Hi, Lo), _/binary>> -> ?HALF_OF(Hi, Lo);
        _ ->
            First = Off - 2,
            <<_:First/binary, C/utf8, _/binary>> = B,
            ?LOW_HALF(C)
    end;
codepoint_at({?STR_TAG, B, Len, Index}, I, _) when I >= 0, I < Len ->
    Place = place(Index, I),
    Base = ?PLACE_BASE(Place),
    <<_:Base/binary, R/binary>> = B,
    codepoint_after(R, ?PLACE_AFTER(Place));
codepoint_at(_, _, Otherwise) -> Otherwise.

%% of text that isn't wide
codepoint_after(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N) when N >= 28 ->
    codepoint_after(R, N - ?CODEPOINTS(W1, W2, W3, W4));
codepoint_after(<<W:56, R/binary>>, N) when N >= 7 ->
    codepoint_after(R, N - ?CODEPOINTS(W));
codepoint_after(<<W:56, _/binary>>, N) when W band ?ASCII_HI_MASK =:= 0 ->
    (W bsr (8 * (6 - N))) band 16#7F;
codepoint_after(<<C, R/binary>>, N) when C band 16#C0 =:= 16#80 -> codepoint_after(R, N);
codepoint_after(<<C/utf8, _/binary>>, 0) -> C;
codepoint_after(<<_, R/binary>>, N) -> codepoint_after(R, N - 1).

%% the code unit at an index
unit_at(S, I) ->
    case unit_at(S, I, ?NONE) of
        ?NONE -> ?NONE;
        U -> {?SOME, U}
    end.

unit_at({?STR_TAG, _, _, {_, _}} = S, I, Otherwise) ->
    case codepoint_at(S, I, Otherwise) of
        C when is_integer(C), C >= 16#10000 -> ?HIGH_HALF(C);
        C -> C
    end;
%% as in codepoint_at/3, and not by it since this is what loops over a text call
unit_at({?STR_TAG, B, Len, Index}, I, _) when I >= 0, I < Len ->
    Place = place(Index, I),
    Base = ?PLACE_BASE(Place),
    <<_:Base/binary, R/binary>> = B,
    codepoint_after(R, ?PLACE_AFTER(Place));
unit_at(S, I, Otherwise) -> codepoint_at(S, I, Otherwise).

char_at(S, I) ->
    case char_at(S, I, ?NONE) of
        ?NONE -> ?NONE;
        Char -> {?SOME, Char}
    end.

char_at({?STR_TAG, _, _, {_, _}} = S, I, Otherwise) ->
    case codepoint_at(S, I, -1) of
        -1 -> Otherwise;
        C when C >= 16#10000 -> char(?HIGH_HALF(C));
        C -> char(C)
    end;
char_at(S, I, Otherwise) ->
    case unit_at(S, I, -1) of
        -1 -> Otherwise;
        C -> char(C)
    end.

%% the string of a codepoint
char(C) when C < 16#80 -> ?ASCII_CHAR(C);
char(C) when C >= 16#10000 -> {?STR_TAG, <<C/utf8>>, 2, {astral, 0}};
char(C) when ?IS_HALF(C) -> {?STR_TAG, <<?HALF(C)>>, 1, {half, 0}};
char(C) -> {?STR_TAG, <<C/utf8>>, 1, 0}.

%% every codepoint as a string of its own
chars({?STR_TAG, B, _, _}) -> chars(B);
chars(<<A, B, C, D, R/binary>>) when (A bor B bor C bor D) < 16#80 ->
    [?ASCII_CHAR(A), ?ASCII_CHAR(B), ?ASCII_CHAR(C), ?ASCII_CHAR(D) | chars(R)];
chars(<<C/utf8, R/binary>>) -> [char(C) | chars(R)];
chars(<<?HALF(Hi, Lo), R/binary>>) -> [char(?HALF_OF(Hi, Lo)) | chars(R)];
chars(<<>>) -> [].

%% {some, {the codepoint at a byte offset of wtf-8 text as a string, the offset after it}}
%% or none at its end or outside it
char_at_offset(B, Off) when is_binary(B), Off >= 0, Off < byte_size(B) ->
    Char = case B of
        <<_:Off/binary, C/utf8, _/binary>> -> char(C);
        <<_:Off/binary, ?HALF(Hi, Lo), _/binary>> -> char(?HALF_OF(Hi, Lo))
    end,
    {?SOME, {Char, Off + wtf8_size(Char)}};
char_at_offset(_, _) -> ?NONE.

%% every unit as a string of its own
units({?STR_TAG, B, _, {_, _}}) -> wide_units(B);
units(S) -> chars(S).

wide_units(<<A, B, C, D, R/binary>>) when (A bor B bor C bor D) < 16#80 ->
    [?ASCII_CHAR(A), ?ASCII_CHAR(B), ?ASCII_CHAR(C), ?ASCII_CHAR(D) | wide_units(R)];
wide_units(<<C/utf8, R/binary>>) when C >= 16#10000 ->
    [char(?HIGH_HALF(C)), char(?LOW_HALF(C)) | wide_units(R)];
wide_units(<<C/utf8, R/binary>>) -> [char(C) | wide_units(R)];
wide_units(<<?HALF(Hi, Lo), R/binary>>) -> [char(?HALF_OF(Hi, Lo)) | wide_units(R)];
wide_units(<<>>) -> [].

from_codepoints(Codepoints) -> from_text(?SETTLED(arc_rt_wtf8_ffi:from_units(Codepoints))).

%% §22.1.2.1 the string of some utf-16 code units, or miss if they aren't all integers
from_char_codes(Codes) ->
    case all_ascii(Codes) of
        true -> list_to_binary(Codes);
        false -> from_codes(Codes, [])
    end.

all_ascii([C | Codes]) when ?IS_INT(C), C >= 0, C < 16#80 -> all_ascii(Codes);
all_ascii(Codes) -> Codes =:= [].

from_codes([C | Codes], Units) when ?IS_INT(C) -> from_codes(Codes, [C band 16#FFFF | Units]);
from_codes([], [U]) -> char(U);
from_codes([], Units) ->
    Text = arc_rt_wtf8_ffi:from_units(lists:reverse(Units)),
    from_text(?SETTLED(Text));
from_codes(_, _) -> miss.

%% the first Lim pieces between occurrences of the text Sep, as a tree array
split(S, <<>>, Lim) ->
    Some = case length(S) > Lim of
        true -> substring(S, 0, Lim);
        false -> S
    end,
    Units = case Some of
        {?STR_TAG, _, _, {_, _}} -> fun wide_units/1;
        _ -> fun chars/1
    end,
    array_of(Units, wtf8(Some));
split(S, Sep, Lim) when is_binary(S), (byte_size(S) =< ?AT_ONCE orelse Lim =< ?FEW_PIECES) ->
    arc_tree_array_ffi:from_list(arc_rt_utf8_ffi:split(S, Sep, Lim));
split(S, Sep, Lim) when is_binary(S) -> split_long(S, fun(Parts) -> Parts end, Sep, Lim);
split({?STR_TAG, B, _, _} = S, Sep, Lim) ->
    Strings = fun([Whole]) when Whole =:= B -> [S];
                 (Parts) -> [from_text(Part) || Part <- Parts]
              end,
    case can_split(S, Sep) of
        true ->
            Pieces = case matches(S, Sep, true) of
                [] -> [S];
                Spans -> between(B, 0, Spans)
            end,
            arc_tree_array_ffi:from_list(lists:sublist(Pieces, Lim));
        false when is_binary(B), byte_size(B) =< ?AT_ONCE; Lim =< ?FEW_PIECES ->
            arc_tree_array_ffi:from_list(Strings(arc_rt_utf8_ffi:split(B, Sep, Lim)));
        false -> split_long(B, Strings, Sep, Lim)
    end.

between(B, From, [{At, Size} | Spans]) ->
    [from_text(arc_rt_wtf8_ffi:part(B, From, At)) | between(B, At + Size, Spans)];
between(B, From, []) -> [from_text(arc_rt_wtf8_ffi:part(B, From, byte_size(B)))].

%% never has all the pieces in a list, which takes about as much memory as they do
split_long(B, Strings, Sep, Lim) ->
    case erlang:system_info(machine) of
        "BEAM" ->
            Pieces = arc_tree_array_ffi:from_parts(
                       fun(done) -> done;
                          (State) ->
                              {Parts, State1} = arc_rt_utf8_ffi:next_parts(State),
                              {Strings(Parts), State1}
                       end, {B, Sep, 0, 0, Lim}),
            case arc_tree_array_ffi:size(Pieces) of
                1 -> arc_tree_array_ffi:from_list(Strings([B]));
                %% so that they don't keep the whole text
                Few when Few =< ?FEW_PIECES ->
                    Own = [own(Piece) || Piece <- arc_tree_array_ffi:to_list(Pieces)],
                    arc_tree_array_ffi:from_list(Own);
                _ -> Pieces
            end;
        %% atomvm has no binary:matches
        _ -> arc_tree_array_ffi:from_list(Strings(arc_rt_utf8_ffi:split(B, Sep, Lim)))
    end.

own(S) when is_binary(S) -> arc_bytes_ffi:own(S);
own({?STR_TAG, B, Len, Index}) -> {?STR_TAG, arc_bytes_ffi:own(B), Len, Index}.

%% the codepoints as a TreeArray
char_array(S) -> array_of(fun chars/1, wtf8(S)).

array_of(Units, B) when byte_size(B) > ?AT_ONCE ->
    arc_tree_array_ffi:from_parts(fun(Rest) -> some_units(Units, Rest) end, B);
array_of(Units, B) -> arc_tree_array_ffi:from_list(Units(B)).

some_units(_, <<>>) -> done;
some_units(Units, B) when byte_size(B) =< ?AT_ONCE -> {Units(B), <<>>};
some_units(Units, B) ->
    At = char_start(B, ?AT_ONCE),
    <<Some:At/binary, Rest/binary>> = B,
    {Units(Some), Rest}.

%% the last place up to At where a character begins
char_start(B, At) ->
    case B of
        <<_:At/binary, C, _/binary>> when C band 16#C0 =:= 16#80 -> char_start(B, At - 1);
        _ -> At
    end.

%% no form changes ascii
normalize(S, _) when is_binary(S) -> S;
normalize({?STR_TAG, B, _, _} = S, Form) ->
    case Form =:= <<"NFC">> andalso is_composed(B) of
        true -> S;
        false -> from_text(arc_rt_wtf8_ffi:around_halves(B, normalizer(Form)))
    end.

normalizer(<<"NFC">>) -> fun unicode:characters_to_nfc_binary/1;
normalizer(<<"NFD">>) -> fun unicode:characters_to_nfd_binary/1;
normalizer(<<"NFKC">>) -> fun unicode:characters_to_nfkc_binary/1;
normalizer(<<"NFKD">>) -> fun unicode:characters_to_nfkd_binary/1.

%% the first character that nfc can change, move or join to the one before is
%% U+0300, whose lead byte is 16#CC
-define(MAY_BE_PAST_CB(W),
        (((W) bsr 5) band ((W) bsr 4)
         band (((W) bsr 3) bor ((W) bsr 2) bor (((W) bsr 1) band (W)))
         band 16#04040404040404)).

%% whether text is its own nfc for sure. Past that come the greek, cyrillic, kana,
%% han and hangul it leaves alone, some punctuation and the emoji
is_composed(<<W1:56, W2:56, R/binary>>)
    when ?MAY_BE_PAST_CB(W1) =:= 0, ?MAY_BE_PAST_CB(W2) =:= 0 ->
    is_composed(R);
is_composed(<<C, R/binary>>) when C < 16#CC -> is_composed(R);
is_composed(<<C1, C2, R/binary>>)
    when C1 >= 16#CF, C1 =< 16#D1; C1 =:= 16#CE, C2 =/= 16#87 ->
    is_composed(R);
is_composed(<<C1, C2, C3, R/binary>>)
    when C1 >= 16#E4, C1 =< 16#E9; C1 =:= 16#EB; C1 =:= 16#EC;
         C1 =:= 16#EA, C2 >= 16#B0; C1 =:= 16#ED, C2 < 16#9E;
         C1 =:= 16#E3, C2 =:= 16#80, C3 < 16#AA; C1 =:= 16#E3, C2 =:= 16#82, C3 < 16#99;
         C1 =:= 16#E3, C2 =/= 16#80, C2 =/= 16#82;
         C1 =:= 16#E2, C2 =:= 16#80, C3 >= 16#82; C1 =:= 16#E2, C2 =:= 16#82;
         C1 =:= 16#E2, C2 >= 16#94, C2 =< 16#9F;
         C1 =:= 16#EF, C2 >= 16#BC; C1 =:= 16#EF, C2 =:= 16#B8, C3 =:= 16#8F ->
    is_composed(R);
is_composed(<<16#F0, 16#9F, _:16, R/binary>>) -> is_composed(R);
is_composed(<<>>) -> true;
is_composed(_) -> false.

%% the order of two strings with canonically equal ones the same, as -1, 0 or 1
compare(S, S) -> 0;
compare(A, B) when is_binary(A), is_binary(B) -> order(A, B);
compare(A, B) ->
    case {text(normalize(A, <<"NFC">>)), text(normalize(B, <<"NFC">>))} of
        {Same, Same} -> 0;
        {TA, TB} when TA < TB -> -1;
        _ -> 1
    end.

%% the order of two strings, as -1, 0 or 1
order(S, S) -> 0;
order(A, B) ->
    case is_less(A, B) of
        true -> -1;
        false -> case wtf8(A) =:= wtf8(B) of true -> 0; false -> 1 end
    end.

is_less(A, B) when is_binary(A), is_binary(B) -> A < B;
is_less({?STR_TAG, A, _, {_, _}}, B) -> arc_rt_wtf8_ffi:order(A, wtf8(B)) < 0;
is_less(A, {?STR_TAG, B, _, {_, _}}) -> arc_rt_wtf8_ffi:order(wtf8(A), B) < 0;
is_less({?STR_TAG, A, _, _}, {?STR_TAG, B, _, _}) -> A < B;
is_less({?STR_TAG, A, _, _}, B) -> A < B;
is_less(A, {?STR_TAG, B, _, _}) -> A < B.

%% caller clamps: 0 =< Start, 0 =< N, Start + N =< len
substring(_, _, N) when N =< 0 -> <<>>;
substring(B, Start, N) when is_binary(B) -> ?PIECE(B, Start, N);
substring({?STR_TAG, _, N, _} = S, 0, N) -> S;
substring({?STR_TAG, B, _, {_, _}} = S, Start, N) when N =< ?STRIDE ->
    From = byte_offset(S, Start),
    <<_:From/binary, R/binary>> = B,
    Size = case R of
        <<2:2, _:6, _/binary>> -> halfway;
        _ -> skip(R, N, 0)
    end,
    case R of
        _ when Size =:= N -> ?PIECE(B, From, N);
        _ when Size =:= halfway -> from_text(arc_rt_wtf8_ffi:part(B, From, byte_offset(S, Start + N)));
        <<_:Size/binary, 2:2, _:6, _/binary>> ->
            from_text(arc_rt_wtf8_ffi:part(B, From, From + Size));
        _ -> short_piece(?PIECE(B, From, Size), N)
    end;
substring({?STR_TAG, B, _, {Kind, Index}} = S, Start, N) ->
    From = byte_offset(S, Start),
    To = byte_offset(S, Start + N),
    if
        N =< ?OWN_INDEX -> from_text(arc_rt_wtf8_ffi:part(B, From, To));
        To - From =:= N -> ?PIECE(B, From, N);
        true ->
            case {is_halfway(B, From), is_halfway(B, To)} of
                {false, false} ->
                    {?STR_TAG, ?PIECE(B, From, (To - From)), N,
                     {Kind, sliced(Index, Start, From, N)}};
                {true, _} ->
                    concat(char(codepoint_at(S, Start, none)), substring(S, Start + 1, N - 1));
                _ -> concat(substring(S, Start, N - 1), char(unit_at(S, Start + N - 1, none)))
            end
    end;
substring({?STR_TAG, B, _, _} = S, Start, N) when N =< ?STRIDE ->
    From = byte_offset(S, Start),
    <<_:From/binary, R/binary>> = B,
    case skip(R, N, 0) of
        N -> ?PIECE(B, From, N);
        Size -> {?STR_TAG, ?PIECE(B, From, Size), N, 0}
    end;
substring({?STR_TAG, B, _, Index} = S, Start, N) ->
    From = byte_offset(S, Start),
    Size = byte_offset(S, Start + N) - From,
    Part = ?PIECE(B, From, Size),
    if
        Size =:= N -> Part;
        N =< ?OWN_INDEX -> tag(Part, 0);
        true -> {?STR_TAG, Part, N, sliced(Index, Start, From, N)}
    end.

%% the N units of a text that isn't all ascii, at most a stride, out of wide text
short_piece(Text, N) ->
    Index = case narrow_length(Text, 0) of
        wide ->
            short_index(case arc_rt_wtf8_ffi:half_at(Text, 0) of
                none -> astral;
                _ -> half
            end);
        _ -> 0
    end,
    {?STR_TAG, Text, N, Index}.

%% the index of the N units from Start, which is at byte From
sliced(Ascii, Start, _, _) when is_integer(Ascii) -> Ascii - Start;
sliced(Index, Start, From, N) ->
    {Ascii, First, Base, Marks} = whole(Index),
    Ascii1 = max(0, Ascii - Start),
    Before = max(0, (Ascii1 - First + Start + ?STRIDE - 1) bsr ?STRIDE_BITS),
    First1 = First - Start + Before * ?STRIDE,
    Count = (N - First1) bsr ?STRIDE_BITS + 1,
    {Ascii1, First1, Base - From,
     ?PIECE(Marks, (Before * ?MARK_BYTES), (Count * ?MARK_BYTES))}.

whole(Marks) when is_binary(Marks) -> {0, 0, 0, Marks};
whole(Ascii) when is_integer(Ascii) -> {Ascii, Ascii, 0, <<Ascii:32>>};
whole(Index) -> Index.

concat(A, B) when is_binary(A), is_binary(B) -> ?JOINED(A, B);
concat(<<>>, B) -> B;
concat(A, <<>>) -> A;
%% no half can meet another one in ascii
concat({?STR_TAG, TA, LA, {Kind, Index} = Wide}, B) when is_binary(TA), is_binary(B) ->
    Len = LA + byte_size(B),
    {?STR_TAG, ?JOINED(TA, B), Len, case next_mark(Index) of
        Next when Len =< ?STRIDE; Next > Len -> Wide;
        Next -> {Kind, extended(Index, TA, LA, B, Next)}
    end};
concat(A, {?STR_TAG, TB, LB, {Kind, Index} = Wide}) when is_binary(A), is_binary(TB) ->
    LA = byte_size(A),
    {?STR_TAG, ?JOINED(A, TB), LA + LB, case LA + LB =< ?STRIDE of
        true -> Wide;
        false -> {Kind, after_ascii(LA, Index)}
    end};
concat({?STR_TAG, _, _, {_, _}} = A, B) -> wide_concat(A, B);
concat(A, {?STR_TAG, _, _, {_, _}} = B) -> wide_concat(A, B);
concat(A, {?STR_TAG, TB, LB, Index}) when is_binary(A), is_binary(TB) ->
    LA = byte_size(A),
    {?STR_TAG, ?JOINED(A, TB), LA + LB, case LA + LB =< ?STRIDE of
        true -> 0;
        false -> after_ascii(LA, Index)
    end};
concat({?STR_TAG, TA, LA, Index}, B) when is_binary(B) ->
    added(TA, LA, Index, B, byte_size(B));
concat({?STR_TAG, TA, LA, Index}, {?STR_TAG, TB, LB, IndexB})
  when is_binary(TA), is_binary(TB), LA < LB, LA + LB > ?STRIDE, not is_integer(IndexB) ->
    Text = ?JOINED(TA, TB),
    {?STR_TAG, Text, LA + LB, before(Index, TA, LA, IndexB, Text)};
concat({?STR_TAG, TA, LA, Index}, {?STR_TAG, TB, LB, _}) -> added(TA, LA, Index, TB, LB).

%% the same when either is wide
wide_concat(A, B) ->
    case arc_rt_wtf8_ffi:meeting(wtf8(A), wtf8(B)) of
        none ->
            {?STR_TAG, Text, Len, Index} = concat(narrowed(A), narrowed(B)),
            Kind = case has_half(A) orelse has_half(B) of
                true -> half;
                false -> astral
            end,
            {?STR_TAG, Text, Len, case Len =< ?STRIDE of
                true -> short_index(Kind);
                false -> {Kind, Index}
            end};
        C ->
            Before = substring(A, 0, length(A) - 1),
            After = substring(B, 1, length(B) - 1),
            concat(concat(Before, char(C)), After)
    end.

%% with the index that is in a wide one's
narrowed({?STR_TAG, B, Len, {_, Index}}) -> {?STR_TAG, B, Len, Index};
narrowed(S) -> S.

has_half({?STR_TAG, _, _, {half, _}}) -> true;
has_half(_) -> false.

added(TA, LA, Index, TB, LB) when is_binary(TA), is_binary(TB) ->
    Text = ?JOINED(TA, TB),
    Len = LA + LB,
    {?STR_TAG, Text, Len, case next_mark(Index) of
        _ when Len =< ?STRIDE -> 0;
        Next when Next > Len -> Index;
        Next -> extended(Index, TA, LA, TB, Next)
    end}.

after_ascii(N, Ascii) when is_integer(Ascii) -> N + Ascii;
after_ascii(N, Index) ->
    {Ascii, First, Base, Marks} = whole(Index),
    {N + Ascii, N + First, N + Base, Marks}.

%% A's index with marks for B added, the first of which is for unit Next
extended(Index, TA, LA, TB, Next) ->
    {Ascii, First, Base, Marks} = whole(Index),
    {_, _, More} = marks(TB, Next - LA, byte_size(TA) - Base, []),
    Packed = pack(More),
    indexed(Ascii, First, Base, ?JOINED(Marks, Packed)).

%% the first unit that has no mark yet
next_mark(Ascii) when is_integer(Ascii) -> Ascii + ?STRIDE;
next_mark(Marks) when is_binary(Marks) -> byte_size(Marks) div ?MARK_BYTES * ?STRIDE;
next_mark({_, First, _, Marks}) when is_binary(Marks) ->
    First + byte_size(Marks) div ?MARK_BYTES * ?STRIDE.

indexed(0, 0, 0, Marks) -> Marks;
indexed(Ascii, First, Base, Marks) -> {Ascii, First, Base, Marks}.

%% B's index with marks for A put in front, for a B that is the longer
before(IndexA, TA, LA, IndexB, Text) ->
    Ascii = case IndexA of
        {AsciiA, _, _, _} -> AsciiA;
        _ when is_integer(IndexA) -> IndexA;
        _ -> 0
    end,
    {_, FirstB, BaseB, Marks} = whole(IndexB),
    Base = byte_size(TA) + BaseB,
    case (LA + FirstB - Ascii) bsr ?STRIDE_BITS of
        0 -> {Ascii, LA + FirstB, Base, Marks};
        More ->
            First = LA + FirstB - More * ?STRIDE,
            Between = binary:part(Text, Ascii, Base + mark(Marks, 0) - Ascii),
            %% ends at B's first mark, which is there already
            {_, _, [_ | Front]} = marks(Between, First - Ascii, Ascii - Base, []),
            Packed = pack(Front),
            {Ascii, First, Base, ?JOINED(Packed, Marks)}
    end.

%% the index of the text Needle at or after index From, or -1. Needle can have halves,
%% here and below
index_of(_, <<>>, From) -> From;
index_of(Hay, Needle, From) ->
    case find(Hay, Needle, byte_offset(Hay, From)) of
        nomatch -> -1;
        At -> index_at(Hay, At)
    end.

%% the same for the last one at index From or before
last_index_of(_, <<>>, From) -> From;
last_index_of(Hay, Needle, From) ->
    case find_last(Hay, Needle, byte_offset(Hay, From)) of
        nomatch -> -1;
        At -> index_at(Hay, At)
    end.

%% whether Needle begins at index From or after
includes(_, <<>>, _) -> true;
includes(Hay, Needle, From) -> find(Hay, Needle, byte_offset(Hay, From)) =/= nomatch.

%% whether Needle is at index At
starts_with(Hay, Needle, At) ->
    case can_split(Hay, Needle) of
        true -> is_from(Hay, Needle, At, At + length(from_text(Needle)));
        false -> arc_rt_utf8_ffi:is_at(wtf8(Hay), Needle, byte_offset(Hay, At))
    end.

%% whether Needle ends at index End
ends_with(Hay, Needle, End) ->
    case can_split(Hay, Needle) of
        true -> is_from(Hay, Needle, End - length(from_text(Needle)), End);
        false ->
            arc_rt_utf8_ffi:is_at(wtf8(Hay), Needle, byte_offset(Hay, End) - byte_size(Needle))
    end.

is_from(Hay, Needle, Start, End) ->
    Start >= 0 andalso End =< length(Hay)
        andalso wtf8(substring(Hay, Start, End - Start)) =:= Needle.

%% whether one end of Needle can be halfway a codepoint of Hay. A search by byte would
%% miss that one, so it is for both with a codepoint for each unit
can_split({?STR_TAG, _, _, {_, _}}, Needle) -> arc_rt_wtf8_ffi:can_split(Needle);
can_split(_, _) -> false.

%% these two are about byte offsets
find({?STR_TAG, _, _, {_, _}} = Hay, Needle, From) ->
    wide_find(Hay, Needle, From, fun arc_rt_utf8_ffi:find/3);
find(Hay, Needle, From) -> arc_rt_utf8_ffi:find(wtf8(Hay), Needle, From).

find_last({?STR_TAG, _, _, {_, _}} = Hay, Needle, From) ->
    wide_find(Hay, Needle, From, fun arc_rt_utf8_ffi:find_last/3);
find_last(Hay, Needle, From) -> arc_rt_utf8_ffi:find_last(wtf8(Hay), Needle, From).

wide_find({?STR_TAG, B, _, _}, Needle, From, Find) ->
    case arc_rt_wtf8_ffi:can_split(Needle) of
        true ->
            {Units, Map} = arc_rt_wtf8_ffi:stand_ins(B, units),
            {NeedleUnits, _} = arc_rt_wtf8_ffi:stand_ins(Needle, units),
            case Find(Units, NeedleUnits, arc_rt_wtf8_ffi:there(Map, From)) of
                nomatch -> nomatch;
                At -> arc_rt_wtf8_ffi:back(Map, At)
            end;
        false -> Find(B, Needle, From)
    end.

%% the byte offset and size of every occurrence of Needle, or of the first alone. The
%% empty text is before every unit and at the end
matches({?STR_TAG, B, _, {_, _}}, Needle, All) ->
    case Needle =:= <<>> orelse arc_rt_wtf8_ffi:can_split(Needle) of
        true ->
            {Units, Map} = arc_rt_wtf8_ffi:stand_ins(B, units),
            {NeedleUnits, _} = arc_rt_wtf8_ffi:stand_ins(Needle, units),
            Size = byte_size(NeedleUnits),
            [begin
                 From = arc_rt_wtf8_ffi:back(Map, At),
                 {From, arc_rt_wtf8_ffi:back(Map, At + Size) - From}
             end || At <- arc_rt_utf8_ffi:matches(Units, NeedleUnits, All)];
        false -> sized(arc_rt_utf8_ffi:matches(B, Needle, All), Needle)
    end;
matches(Hay, Needle, All) -> sized(arc_rt_utf8_ffi:matches(wtf8(Hay), Needle, All), Needle).

sized(Offs, Needle) when is_binary(Needle) ->
    Size = byte_size(Needle),
    [{Off, Size} || Off <- Offs].

%% either side may be a plain utf8 binary that was never checked
concat_loose(A, B) -> concat(loose(A), loose(B)).

loose(B) when is_binary(B) -> from_text(B);
loose(S) -> S.
