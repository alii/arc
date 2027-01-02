%% ascii strings are bare binaries, others are {js_str, Utf8, CpLen, Index}. an index
%% tells where a codepoint is without walking the text up to it. it is one of
%%   Ascii                        how many codepoints at the start are ascii, with at
%%                                most a stride after them
%%   {Ascii, First, Base, Marks}  with codepoint First + K * stride at byte Base + the
%%                                Kth of Marks, for each one up to CpLen
%%   Marks                        for {0, 0, 0, Marks}
%% where First is at most a stride from Ascii. joining and slicing move an index along
%% with its text, so the index depends on how a text was made, see IS_ONE_TERM
%% TODO(Deviation): indexes by codepoint, js wants utf-16 code units
-module(arc_rt_js_string_ffi).
-export([from_text/1, from_text_of/3, text/1, length/1, is_str/1,
         codepoint_at/2, codepoint_at/3, char_at/2, char_at/3, substring/3,
         concat/2, concat_loose/2,
         index_of/3, last_index_of/3, byte_offset/2, index_at/2, byte_slice/3,
         char/1, chars/1, char_array/1, from_char_codes/1, split/3, normalize/2, compare/2,
         trim/1, trim_start/1, trim_end/1]).
-compile({no_auto_import, [length/1]}).

-include("arc_rt_layout.hrl").

-compile({inline, [place/2, mark/2, whole/1, indexed/4, next_mark/1]}).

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
-define(ASCII_HI_MASK, 16#80808080808080).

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
tag(Bin, _) when byte_size(Bin) =< ?STRIDE -> {?STR_TAG, Bin, count(Bin, byte_size(Bin), 0), 0};
tag(Bin, Ascii) when Ascii < ?LONG_ASCII ->
    {Left, Marks} = marks(Bin, 0, 0, []),
    tagged(Bin, erlang:length(Marks) * ?STRIDE - Left, 0, Marks);
tag(Bin, Ascii) ->
    <<_:Ascii/binary, Rest/binary>> = Bin,
    {Left, Marks} = marks(Rest, 0, Ascii, []),
    tagged(Bin, Ascii + erlang:length(Marks) * ?STRIDE - Left, Ascii, Marks).

tagged(Bin, Len, Ascii, _) when Len - Ascii =< ?STRIDE -> {?STR_TAG, Bin, Len, Ascii};
tagged(Bin, Len, 0, Marks) -> {?STR_TAG, Bin, Len, pack(Marks)};
tagged(Bin, Len, Ascii, Marks) -> {?STR_TAG, Bin, Len, {Ascii, Ascii, 0, pack(Marks)}}.

%% how many bytes at the start are ascii, give or take a few when not all are
ascii(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N)
    when (W1 bor W2 bor W3 bor W4) band ?ASCII_HI_MASK =:= 0 ->
    ascii(R, N + 28);
ascii(<<W:56, R/binary>>, N) when W band ?ASCII_HI_MASK =:= 0 -> ascii(R, N + 7);
ascii(<<W:24, R/binary>>, N) when W band 16#808080 =:= 0 -> ascii(R, N + 3);
ascii(<<C, R/binary>>, N) when C < 16#80 -> ascii(R, N + 1);
ascii(_, N) -> N.

%% a bit for each byte of a word that begins a codepoint, as every byte but
%% 2#10xxxxxx does. The remainder by 255 of such words is how many bits they have
-define(STARTS(W), (((bnot (W)) bor ((W) bsl 1)) band ?ASCII_HI_MASK) bsr 7).
-define(STARTS(W1, W2, W3, W4),
        (((?STARTS(W1)) + (?STARTS(W2)) + (?STARTS(W3)) + (?STARTS(W4))) rem 255)).

%% the offsets of the codepoint after N others and of every stride from there, last
%% first, with how many codepoints were left to the next. Off is where the text begins
marks(<<W1:56, W2:56, W3:56, W4:56, W5:32, R/binary>>, 0, Off, Acc)
    when (W1 bor W2 bor W3 bor W4 bor W5) band ?ASCII_HI_MASK =:= 0 ->
    marks(R, 0, Off + ?STRIDE, [Off | Acc]);
marks(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N, Off, Acc) when N >= 28 ->
    marks(R, N - ?STARTS(W1, W2, W3, W4), Off + 28, Acc);
marks(<<W:56, R/binary>>, N, Off, Acc) when N >= 7 ->
    marks(R, N - (?STARTS(W)) rem 255, Off + 7, Acc);
marks(<<C, R/binary>>, N, Off, Acc) when C band 16#C0 =:= 16#80 ->
    marks(R, N, Off + 1, Acc);
marks(<<_, R/binary>>, 0, Off, Acc) -> marks(R, ?STRIDE - 1, Off + 1, [Off | Acc]);
marks(<<_, R/binary>>, N, Off, Acc) -> marks(R, N - 1, Off + 1, Acc);
marks(<<>>, 0, Off, Acc) -> {?STRIDE, [Off | Acc]};
marks(<<>>, N, _, Acc) -> {N, Acc}.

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

text(B) when is_binary(B) -> B;
text({?STR_TAG, B, _, _}) -> B.

length(B) when is_binary(B) -> byte_size(B);
length({?STR_TAG, _, L, _}) -> L.

is_str(B) when is_binary(B) -> true;
is_str({?STR_TAG, _, _, _}) -> true;
is_str(_) -> false.

%% a codepoint N after the one at byte Base, in one integer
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

%% byte offset of codepoint I, 0 =< I =< len
byte_offset(B, I) when is_binary(B) -> I;
byte_offset({?STR_TAG, B, I, _}, I) -> byte_size(B);
byte_offset({?STR_TAG, B, _, Index}, I) ->
    Place = place(Index, I),
    Base = ?PLACE_BASE(Place),
    <<_:Base/binary, R/binary>> = B,
    skip(R, ?PLACE_AFTER(Place), Base).

%% the offset after N codepoints, Off being where the text begins
skip(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N, Off) when N >= 28 ->
    skip(R, N - ?STARTS(W1, W2, W3, W4), Off + 28);
skip(<<W:56, R/binary>>, N, Off) when N >= 7 -> skip(R, N - (?STARTS(W)) rem 255, Off + 7);
skip(<<W:56, _/binary>>, N, Off) when W band ?ASCII_HI_MASK =:= 0 -> Off + N;
skip(<<C, R/binary>>, N, Off) when C band 16#C0 =:= 16#80 -> skip(R, N, Off + 1);
skip(_, 0, Off) -> Off;
skip(<<_, R/binary>>, N, Off) -> skip(R, N - 1, Off + 1).

%% the text from a byte offset, both ends on a boundary
byte_slice(B, Off, Size) when is_binary(B) -> ?PIECE(B, Off, Size);
byte_slice({?STR_TAG, B, _, _} = S, 0, Size) when Size =:= byte_size(B) -> S;
byte_slice({?STR_TAG, B, _, _}, Off, Size) when Size =< ?OWN_INDEX ->
    from_text(?PIECE(B, Off, Size));
byte_slice({?STR_TAG, B, _, Index} = S, Off, Size) ->
    Part = ?PIECE(B, Off, Size),
    Start = index_at(S, Off),
    case index_at(S, Off + Size) - Start of
        Size -> Part;
        N -> {?STR_TAG, Part, N, sliced(Index, Start, Off, N)}
    end.

trim(B) when is_binary(B) -> arc_rt_utf8_ffi:trim_js_ws(B);
trim({?STR_TAG, B, _, _} = S) ->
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

%% codepoint index of byte offset Off, Off on a boundary
index_at(B, Off) when is_binary(B) -> Off;
index_at({?STR_TAG, B, L, _}, Off) when Off =:= byte_size(B) -> L;
index_at({?STR_TAG, B, _, Index}, Off) ->
    case Index of
        Marks when is_binary(Marks) ->
            seek(Marks, Off, 0, 0, byte_size(Marks) div ?MARK_BYTES, byte_size(B), 4, B, 0, 0);
        Ascii when is_integer(Ascii) -> index_after(B, Off, Ascii, Ascii);
        {Ascii, _, _, _} when Off =< Ascii -> Off;
        {Ascii, First, Base, Marks} ->
            case mark(Marks, 0) of
                Start when Off < Base + Start -> index_after(B, Off, Ascii, Ascii);
                Start ->
                    seek(Marks, Off - Base, 0, Start, byte_size(Marks) div ?MARK_BYTES,
                         byte_size(B) - Base, 4, B, First, Base)
            end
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

%% the index of byte Off, where codepoint I is at byte From before it
index_after(_, Off, I, From) when Off =< From -> I - From + Off;
index_after(B, Off, I, From) ->
    <<_:From/binary, R/binary>> = B,
    count(R, Off - From, I).

%% N and how many codepoints begin in the next Size bytes
count(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, Size, N) when Size >= 28 ->
    count(R, Size - 28, N + ?STARTS(W1, W2, W3, W4));
count(<<W:56, R/binary>>, Size, N) when Size >= 7 ->
    count(R, Size - 7, N + (?STARTS(W)) rem 255);
count(<<W:56, _/binary>>, Size, N) when W band ?ASCII_HI_MASK =:= 0 -> N + Size;
count(_, 0, N) -> N;
count(<<C, R/binary>>, Size, N) when C band 16#C0 =:= 16#80 -> count(R, Size - 1, N);
count(<<_, R/binary>>, Size, N) -> count(R, Size - 1, N + 1).

codepoint_at(S, I) ->
    case codepoint_at(S, I, ?NONE) of
        ?NONE -> ?NONE;
        C -> {?SOME, C}
    end.

%% Otherwise is for an index past either end. That isn't left to a match, as the
%% playground's VM can't make one with a huge I
codepoint_at(B, I, _) when is_binary(B), I >= 0, I < byte_size(B) ->
    <<_:I/binary, C, _/binary>> = B,
    C;
codepoint_at({?STR_TAG, B, Len, Index}, I, _) when I >= 0, I < Len ->
    Place = place(Index, I),
    Base = ?PLACE_BASE(Place),
    <<_:Base/binary, R/binary>> = B,
    codepoint_after(R, ?PLACE_AFTER(Place));
codepoint_at(_, _, Otherwise) -> Otherwise.

codepoint_after(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N) when N >= 28 ->
    codepoint_after(R, N - ?STARTS(W1, W2, W3, W4));
codepoint_after(<<W:56, R/binary>>, N) when N >= 7 ->
    codepoint_after(R, N - (?STARTS(W)) rem 255);
codepoint_after(<<W:56, _/binary>>, N) when W band ?ASCII_HI_MASK =:= 0 ->
    (W bsr (8 * (6 - N))) band 16#7F;
codepoint_after(<<C, R/binary>>, N) when C band 16#C0 =:= 16#80 -> codepoint_after(R, N);
codepoint_after(<<C/utf8, _/binary>>, 0) -> C;
codepoint_after(<<_, R/binary>>, N) -> codepoint_after(R, N - 1).

char_at(S, I) ->
    case char_at(S, I, ?NONE) of
        ?NONE -> ?NONE;
        Char -> {?SOME, Char}
    end.

char_at(S, I, Otherwise) ->
    case codepoint_at(S, I, -1) of
        -1 -> Otherwise;
        C -> char(C)
    end.

char(C) when C < 16#80 -> ?ASCII_CHAR(C);
char(C) -> {?STR_TAG, <<C/utf8>>, 1, 0}.

%% every character as a string of its own
chars({?STR_TAG, B, _, _}) -> chars(B);
chars(<<A, B, C, D, R/binary>>) when (A bor B bor C bor D) < 16#80 ->
    [?ASCII_CHAR(A), ?ASCII_CHAR(B), ?ASCII_CHAR(C), ?ASCII_CHAR(D) | chars(R)];
chars(<<C/utf8, R/binary>>) -> [char(C) | chars(R)];
chars(<<>>) -> [].

%% §22.1.2.1 the string of some utf-16 code units, or miss if they aren't all
%% integers. Half a surrogate pair becomes U+FFFD
from_char_codes(Codes) ->
    case all_ascii(Codes) of
        true -> list_to_binary(Codes);
        false -> from_units(Codes, <<>>)
    end.

all_ascii([C | Codes]) when ?IS_INT(C), C >= 0, C < 16#80 -> all_ascii(Codes);
all_ascii(Codes) -> Codes =:= [].

from_units([C | Codes], Acc) when ?IS_INT(C) ->
    case C band 16#FFFF of
        High when High >= 16#D800, High < 16#DC00 -> pair(High, Codes, Acc);
        Low when Low >= 16#DC00, Low < 16#E000 -> from_units(Codes, <<Acc/binary, 16#FFFD/utf8>>);
        Unit -> from_units(Codes, <<Acc/binary, Unit/utf8>>)
    end;
from_units([], Acc) -> from_text(?SETTLED(Acc));
from_units(_, _) -> miss.

pair(High, [C | Codes], Acc) when ?IS_INT(C), (C band 16#FC00) =:= 16#DC00 ->
    Low = C band 16#3FF,
    from_units(Codes, <<Acc/binary, (16#10000 + ((High band 16#3FF) bsl 10) + Low)/utf8>>);
pair(_, Codes, Acc) -> from_units(Codes, <<Acc/binary, 16#FFFD/utf8>>).

%% the first Lim pieces between occurrences of the text Sep, as a tree array
split(S, <<>>, Lim) ->
    B = text(S),
    Chars = case byte_size(B) > Lim of
        true -> arc_rt_utf8_ffi:slice(B, 0, Lim);
        false -> B
    end,
    char_array(Chars);
split(S, Sep, Lim) when is_binary(S), (byte_size(S) =< ?AT_ONCE orelse Lim =< ?FEW_PIECES) ->
    arc_tree_array_ffi:from_list(arc_rt_utf8_ffi:split(S, Sep, Lim));
split(S, Sep, Lim) when is_binary(S) -> split_long(S, fun(Parts) -> Parts end, Sep, Lim);
split({?STR_TAG, B, _, _} = S, Sep, Lim) ->
    Strings = fun([Whole]) when Whole =:= B -> [S];
                 (Parts) -> [from_text(Part) || Part <- Parts]
              end,
    case byte_size(B) =< ?AT_ONCE orelse Lim =< ?FEW_PIECES of
        true -> arc_tree_array_ffi:from_list(Strings(arc_rt_utf8_ffi:split(B, Sep, Lim)));
        false -> split_long(B, Strings, Sep, Lim)
    end.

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

%% the characters as a TreeArray
char_array({?STR_TAG, B, _, _}) -> char_array(B);
char_array(B) when byte_size(B) > ?AT_ONCE ->
    arc_tree_array_ffi:from_parts(fun some_chars/1, B);
char_array(B) -> arc_tree_array_ffi:from_list(chars(B)).

some_chars(<<>>) -> done;
some_chars(B) when byte_size(B) =< ?AT_ONCE -> {chars(B), <<>>};
some_chars(B) ->
    At = char_start(B, ?AT_ONCE),
    <<Some:At/binary, Rest/binary>> = B,
    {chars(Some), Rest}.

%% the last place up to At where a character begins
char_start(B, At) ->
    case B of
        <<_:At/binary, C, _/binary>> when C band 16#C0 =:= 16#80 -> char_start(B, At - 1);
        _ -> At
    end.

%% no form changes ascii
normalize(S, _) when is_binary(S) -> S;
normalize({?STR_TAG, B, _, _} = S, <<"NFC">>) ->
    case is_composed(B) of
        true -> S;
        false -> from_text(unicode:characters_to_nfc_binary(B))
    end;
normalize({?STR_TAG, B, _, _}, <<"NFD">>) -> from_text(unicode:characters_to_nfd_binary(B));
normalize({?STR_TAG, B, _, _}, <<"NFKC">>) -> from_text(unicode:characters_to_nfkc_binary(B));
normalize({?STR_TAG, B, _, _}, <<"NFKD">>) -> from_text(unicode:characters_to_nfkd_binary(B)).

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
compare(A, B) -> order(text(normalize(A, <<"NFC">>)), text(normalize(B, <<"NFC">>))).

order(A, B) when A < B -> -1;
order(A, B) when A > B -> 1;
order(_, _) -> 0.

%% caller clamps: 0 =< Start, 0 =< N, Start + N =< len
substring(_, _, N) when N =< 0 -> <<>>;
substring(B, Start, N) when is_binary(B) -> ?PIECE(B, Start, N);
substring({?STR_TAG, _, N, _} = S, 0, N) -> S;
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

%% the index of the N codepoints from Start, which is at byte From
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
concat(A, {?STR_TAG, TB, LB, Index}) when is_binary(A) ->
    LA = byte_size(A),
    {?STR_TAG, ?JOINED(A, TB), LA + LB, case LA + LB =< ?STRIDE of
        true -> 0;
        false -> after_ascii(LA, Index)
    end};
concat({?STR_TAG, TA, LA, Index}, B) when is_binary(B) ->
    added(TA, LA, Index, B, byte_size(B));
concat({?STR_TAG, TA, LA, Index}, {?STR_TAG, TB, LB, IndexB})
  when LA < LB, LA + LB > ?STRIDE, not is_integer(IndexB) ->
    Text = ?JOINED(TA, TB),
    {?STR_TAG, Text, LA + LB, before(Index, TA, LA, IndexB, Text)};
concat({?STR_TAG, TA, LA, Index}, {?STR_TAG, TB, LB, _}) -> added(TA, LA, Index, TB, LB).

added(TA, LA, Index, TB, LB) ->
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

%% A's index with marks for B added, the first of which is for codepoint Next
extended(Index, TA, LA, TB, Next) ->
    {Ascii, First, Base, Marks} = whole(Index),
    {_, More} = marks(TB, Next - LA, byte_size(TA) - Base, []),
    Packed = pack(More),
    indexed(Ascii, First, Base, ?JOINED(Marks, Packed)).

%% the first codepoint that has no mark yet
next_mark(Ascii) when is_integer(Ascii) -> Ascii + ?STRIDE;
next_mark(Marks) when is_binary(Marks) -> byte_size(Marks) div ?MARK_BYTES * ?STRIDE;
next_mark({_, First, _, Marks}) -> First + byte_size(Marks) div ?MARK_BYTES * ?STRIDE.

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
            {_, [_ | Front]} = marks(Between, First - Ascii, Ascii - Base, []),
            Packed = pack(Front),
            {Ascii, First, Base, ?JOINED(Packed, Marks)}
    end.

%% codepoint index of the text Needle at or after cp From, or -1
index_of(_, <<>>, From) -> From;
index_of(Hay, Needle, From) ->
    case arc_rt_utf8_ffi:find(text(Hay), Needle, byte_offset(Hay, From)) of
        nomatch -> -1;
        At -> index_at(Hay, At)
    end.

%% the same for the last one at cp From or before
last_index_of(_, <<>>, From) -> From;
last_index_of(Hay, Needle, From) ->
    case arc_rt_utf8_ffi:find_last(text(Hay), Needle, byte_offset(Hay, From)) of
        nomatch -> -1;
        At -> index_at(Hay, At)
    end.

%% either side may be a plain utf8 binary that was never checked
concat_loose(A, B) -> concat(loose(A), loose(B)).

loose(B) when is_binary(B) -> from_text(B);
loose(S) -> S.
