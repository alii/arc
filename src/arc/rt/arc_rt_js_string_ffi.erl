%% ascii strings are bare binaries, others are {js_str, Utf8, CpLen, Crumbs}
%% crumbs are the byte offsets of codepoints 0, stride, 2 stride .., or none for long strings
%% TODO(Deviation): indexes by codepoint, js wants utf-16 code units
-module(arc_rt_js_string_ffi).
-export([from_text/1, from_text_of/3, text/1, length/1, is_str/1,
         codepoint_at/2, char_at/2, substring/3, concat/2, concat_loose/2,
         index_of/3, byte_offset/2, index_at/2, byte_slice/3,
         chars/1, from_ascii_codes/1, split/3, normalize/2, compare/2]).
-compile({no_auto_import, [length/1]}).

-include("arc_rt_layout.hrl").

-define(CRUMB_STRIDE, 32).
-define(ASCII_HI_MASK, 16#80808080808080).

from_text(Bin) when is_binary(Bin) ->
    case ascii(Bin) of
        true -> Bin;
        false -> tag(Bin)
    end.

%% every character of Bin is one of A's or of B's
from_text_of(Bin, A, B) when is_binary(A), is_binary(B) -> Bin;
from_text_of(Bin, _, _) -> from_text(Bin).

tag(Bin) ->
    {Len, Crumbs} = build_crumbs(Bin, 0, 0, []),
    {?STR_TAG, Bin, Len, Crumbs}.

ascii(<<W1:56, W2:56, W3:56, W4:56, R/binary>>)
    when (W1 bor W2 bor W3 bor W4) band ?ASCII_HI_MASK =:= 0 ->
    ascii(R);
ascii(<<W:56, R/binary>>) when W band ?ASCII_HI_MASK =:= 0 -> ascii(R);
ascii(<<W:24, R/binary>>) when W band 16#808080 =:= 0 -> ascii(R);
ascii(<<C, R/binary>>) when C < 16#80 -> ascii(R);
ascii(<<>>) -> true;
ascii(_) -> false.

%% records a crumb every stride codepoints, j * stride =< len
build_crumbs(<<W1:56, W2:56, W3:56, W4:56, W5:32, Rest/binary>>, Off, N, Acc)
    when (W1 bor W2 bor W3 bor W4 bor W5) band ?ASCII_HI_MASK =:= 0 ->
    build_crumbs(Rest, Off + ?CRUMB_STRIDE, N + ?CRUMB_STRIDE, [Off | Acc]);
build_crumbs(Bin, Off, N, Acc) ->
    Acc1 = [Off | Acc],
    case advance(Bin, ?CRUMB_STRIDE, Off) of
        {?CRUMB_STRIDE, Off1, Rest} ->
            build_crumbs(Rest, Off1, N + ?CRUMB_STRIDE, Acc1);
        {Got, _, _} when N =:= 0 -> {Got, {0}};
        {Got, _, _} -> {N + Got, list_to_tuple(lists:reverse(Acc1))}
    end.

%% a bit for each byte of a word that begins a codepoint, as every byte but
%% 2#10xxxxxx does. The remainder by 255 of such words is how many bits they have
-define(STARTS(W), (((bnot (W)) bor ((W) bsl 1)) band ?ASCII_HI_MASK) bsr 7).

%% consumes up to N codepoints, giving {consumed, byte offset after, rest}
advance(Bin, N, Off) -> advance(Bin, N, Off, 0).
advance(<<W1:56, W2:56, W3:56, W4:56, R/binary>>, N, Off, Got) when N - Got >= 28 ->
    Starts = (?STARTS(W1)) + (?STARTS(W2)) + (?STARTS(W3)) + (?STARTS(W4)),
    advance(R, N, Off + 28, Got + Starts rem 255);
advance(<<W:56, R/binary>>, N, Off, Got) when N - Got >= 7 ->
    advance(R, N, Off + 7, Got + (?STARTS(W)) rem 255);
advance(<<C, R/binary>>, N, Off, Got) when C band 16#C0 =:= 16#80 ->
    advance(R, N, Off + 1, Got);
advance(Bin, N, Off, N) -> {N, Off, Bin};
advance(<<C, R/binary>>, N, Off, Got) when C < 16#80 ->
    advance(R, N, Off + 1, Got + 1);
advance(<<C, _, R/binary>>, N, Off, Got) when C < 16#E0 ->
    advance(R, N, Off + 2, Got + 1);
advance(<<C, _, _, R/binary>>, N, Off, Got) when C < 16#F0 ->
    advance(R, N, Off + 3, Got + 1);
advance(<<_, _, _, _, R/binary>>, N, Off, Got) ->
    advance(R, N, Off + 4, Got + 1);
advance(<<>>, _, Off, Got) -> {Got, Off, <<>>}.

text(B) when is_binary(B) -> B;
text({?STR_TAG, B, _, _}) -> B.

length(B) when is_binary(B) -> byte_size(B);
length({?STR_TAG, _, L, _}) -> L.

is_str(B) when is_binary(B) -> true;
is_str({?STR_TAG, _, _, _}) -> true;
is_str(_) -> false.

%% byte offset of codepoint I, 0 =< I =< len
byte_offset(B, I) when is_binary(B) -> I;
byte_offset({?STR_TAG, B, _, none}, I) ->
    {_, Off, _} = advance(B, I, 0),
    Off;
byte_offset({?STR_TAG, B, _, Cr}, I) ->
    J = I div ?CRUMB_STRIDE,
    Base = element(J + 1, Cr),
    <<_:Base/binary, Rest/binary>> = B,
    {_, Off, _} = advance(Rest, I - J * ?CRUMB_STRIDE, Base),
    Off.

%% the text from a byte offset, both ends on a boundary
byte_slice(B, Off, Size) when is_binary(B) -> binary:part(B, Off, Size);
byte_slice({?STR_TAG, B, _, _}, Off, Size) -> from_text(binary:part(B, Off, Size)).

%% codepoint index of byte offset Off, Off on a boundary
index_at(B, Off) when is_binary(B) -> Off;
index_at({?STR_TAG, B, L, none}, Off) ->
    L - count(binary:part(B, Off, byte_size(B) - Off));
index_at({?STR_TAG, B, _, Cr}, Off) ->
    J = seek(Cr, Off, 1, tuple_size(Cr)),
    Base = element(J, Cr),
    (J - 1) * ?CRUMB_STRIDE + count(binary:part(B, Base, Off - Base)).

%% last crumb at or before Off
seek(_, _, Lo, Hi) when Lo >= Hi -> Lo;
seek(Cr, Off, Lo, Hi) ->
    Mid = (Lo + Hi + 1) div 2,
    case element(Mid, Cr) =< Off of
        true -> seek(Cr, Off, Mid, Hi);
        false -> seek(Cr, Off, Lo, Mid - 1)
    end.

count(Bin) ->
    {N, _, _} = advance(Bin, byte_size(Bin), 0),
    N.

codepoint_at(S, I) when I >= 0 ->
    case I < length(S) of
        true ->
            Off = byte_offset(S, I),
            <<_:Off/binary, C/utf8, _/binary>> = text(S),
            {?SOME, C};
        false -> ?NONE
    end;
codepoint_at(_, _) -> ?NONE.

char_at(S, I) ->
    case codepoint_at(S, I) of
        {?SOME, C} -> {?SOME, char(C)};
        ?NONE -> ?NONE
    end.

char(C) when C < 16#80 -> ?ASCII_CHAR(C);
char(C) -> {?STR_TAG, <<C/utf8>>, 1, {0}}.

%% every character as a string of its own
chars({?STR_TAG, B, _, _}) -> chars(B);
chars(<<A, B, C, D, R/binary>>) when (A bor B bor C bor D) < 16#80 ->
    [?ASCII_CHAR(A), ?ASCII_CHAR(B), ?ASCII_CHAR(C), ?ASCII_CHAR(D) | chars(R)];
chars(<<C/utf8, R/binary>>) -> [char(C) | chars(R)];
chars(<<>>) -> [].

from_ascii_codes([C]) when is_integer(C), C >= 0, C < 16#80 -> {?SOME, ?ASCII_CHAR(C)};
from_ascii_codes(Codes) ->
    case lists:all(fun(C) -> is_integer(C) andalso C >= 0 andalso C < 16#80 end, Codes) of
        true -> {?SOME, list_to_binary(Codes)};
        false -> ?NONE
    end.

%% the first Lim pieces between occurrences of the text Sep
split(S, <<>>, Lim) ->
    B = text(S),
    chars(case byte_size(B) > Lim of
        true -> arc_rt_utf8_ffi:slice(B, 0, Lim);
        false -> B
    end);
split(S, Sep, Lim) when is_binary(S) -> arc_rt_utf8_ffi:split(S, Sep, Lim);
split({?STR_TAG, B, _, _}, Sep, Lim) ->
    [from_text(Part) || Part <- arc_rt_utf8_ffi:split(B, Sep, Lim)].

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

%% the first character that nfc can move or join to another is U+0300, whose
%% lead byte is 0xCC
is_composed(<<C, R/binary>>) when C < 16#CC -> is_composed(R);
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
substring(B, Start, N) when is_binary(B) -> binary:part(B, Start, N);
substring(S, Start, N) ->
    B = text(S),
    O1 = byte_offset(S, Start),
    O2 = byte_offset(S, Start + N),
    Part = binary:part(B, O1, O2 - O1),
    case O2 - O1 =:= N of
        true -> Part;
        false -> tag(Part)
    end.

concat(A, B) when is_binary(A), is_binary(B) -> ?JOINED(A, B);
concat(A, B) ->
    BA = text(A),
    LA = length(A),
    Len = LA + length(B),
    BB = text(B),
    New = ?JOINED(BA, BB),
    Crumbs = case Len > ?MAX_CRUMBED_LEN of
        true -> none;
        false -> extend(A, LA, New)
    end,
    {?STR_TAG, New, Len, Crumbs}.

%% keep A's crumbs, rescan from its last one through the appended tail
extend(A, LA, New) ->
    J = LA div ?CRUMB_STRIDE,
    {Kept, Base} = case A of
        _ when is_binary(A) ->
            {[I * ?CRUMB_STRIDE || I <- lists:seq(0, J - 1)], J * ?CRUMB_STRIDE};
        {?STR_TAG, _, _, Cr} ->
            {lists:sublist(tuple_to_list(Cr), J), element(J + 1, Cr)}
    end,
    <<_:Base/binary, Rest/binary>> = New,
    {_, More} = build_crumbs(Rest, Base, J * ?CRUMB_STRIDE, []),
    list_to_tuple(Kept ++ tuple_to_list(More)).

%% codepoint index of Needle at or after cp From, both js strings
index_of(Hay, Needle, From) ->
    HB = text(Hay),
    NB = text(Needle),
    Start = byte_offset(Hay, From),
    case NB of
        <<>> -> {?SOME, From};
        _ ->
            case arc_rt_utf8_ffi:find(HB, NB, Start) of
                nomatch -> ?NONE;
                Pos -> {?SOME, index_at(Hay, Pos)}
            end
    end.

%% either side may be a plain utf8 binary that was never checked
concat_loose(A, B) -> concat(loose(A), loose(B)).

loose(B) when is_binary(B) -> from_text(B);
loose(S) -> S.
