%% §19.2.6 encodeURI, decodeURI and their component forms, and §B.2.1 escape
%% and unescape
-module(arc_rt_uri_ffi).
-export([encode/2, decode/2, escape/1, unescape/1]).

%% uriReserved and #
-define(IS_RESERVED(C),
        (C =:= $; orelse C =:= $/ orelse C =:= $? orelse C =:= $: orelse C =:= $@ orelse
         C =:= $& orelse C =:= $= orelse C =:= $+ orelse C =:= $$ orelse C =:= $, orelse
         C =:= $#)).
-define(IS_UNESCAPED(C),
        (C >= $a andalso C =< $z orelse C >= $A andalso C =< $Z orelse
         C >= $0 andalso C =< $9 orelse C =:= $- orelse C =:= $_ orelse C =:= $. orelse
         C =:= $! orelse C =:= $~ orelse C =:= $* orelse C =:= $' orelse C =:= $( orelse
         C =:= $))).
%% what escape leaves alone
-define(IS_KEPT(C),
        (C >= $a andalso C =< $z orelse C >= $A andalso C =< $Z orelse
         C >= $0 andalso C =< $9 orelse C =:= $@ orelse C =:= $* orelse C =:= $_ orelse
         C =:= $+ orelse C =:= $- orelse C =:= $. orelse C =:= $/)).
-define(IS_HEX(C),
        (C >= $0 andalso C =< $9 orelse C >= $a andalso C =< $f orelse
         C >= $A andalso C =< $F)).
%% past as many plain bytes it is faster to look for the next % with a search
-define(LONG_RUN, 8).
%% Acc with the N bytes of Text from P on and then Last
-define(WITH_RUN(Acc, Text, P, N, Last),
        case N of
            0 -> <<Acc/binary, Last>>;
            _ -> <<Acc/binary, (binary:part(Text, P, N))/binary, Last>>
        end).

%% Whole leaves what separates the parts of a uri alone. The answer is ascii
encode(Text, Whole) ->
    case plain(Text, Whole, 0) of
        N when N =:= byte_size(Text) -> Text;
        N -> encode(Text, Whole, N, <<>>)
    end.

%% each of these goes on from the N bytes at the start of Text that stay as they are
encode(Text, Whole, N, Acc) ->
    case Text of
        <<Plain:N/binary, Hi:4, Lo:4, Rest/binary>> ->
            encode(Rest, Whole, plain(Rest, Whole, 0),
                   <<Acc/binary, Plain/binary, $%, (hex(Hi)), (hex(Lo))>>);
        _ -> whole(<<Acc/binary, Text/binary>>)
    end.

plain(<<C, Rest/binary>>, Whole, N) when ?IS_UNESCAPED(C); Whole, ?IS_RESERVED(C) ->
    plain(Rest, Whole, N + 1);
plain(_, _, N) -> N.

hex(D) when D < 10 -> $0 + D;
hex(D) -> $A + D - 10.

%% {ok, Text} or {error, nil}. Whole leaves an escaped separator escaped
decode(Text, Whole) ->
    try {ok, decode(Text, Whole, Text, 0, 0, <<>>)}
    catch throw:malformed -> {error, nil}
    end.

%% Acc has what came before P, and the N bytes from there on stay as they are
decode(<<$%, H, L, Rest/binary>>, Whole, Text, P, N, Acc) ->
    case byte(H, L) of
        B when B < 16#80, Whole, ?IS_RESERVED(B) -> decode(Rest, Whole, Text, P, N + 3, Acc);
        B when B < 16#80 ->
            decode(Rest, Whole, Text, P + N + 3, 0, ?WITH_RUN(Acc, Text, P, N, B));
        B when B >= 16#C0, B < 16#E0 ->
            character(Rest, 1, B band 16#1F, 16#80, Whole, Text, P, N, Acc, 6);
        B when B >= 16#E0, B < 16#F0 ->
            character(Rest, 2, B band 16#0F, 16#800, Whole, Text, P, N, Acc, 9);
        B when B >= 16#F0, B < 16#F8 ->
            character(Rest, 3, B band 16#07, 16#10000, Whole, Text, P, N, Acc, 12);
        _ -> throw(malformed)
    end;
decode(<<$%, _/binary>>, _, _, _, _, _) -> throw(malformed);
decode(<<_, Rest/binary>>, Whole, Text, P, N, Acc) when N < ?LONG_RUN ->
    decode(Rest, Whole, Text, P, N + 1, Acc);
decode(Rest, Whole, Text, P, N, Acc) ->
    case to_percent(Rest, Text, P + N) of
        none -> with_rest(Text, P, Acc);
        At -> decode(binary:part(Text, At, byte_size(Text) - At), Whole, Text, P, At - P, Acc)
    end.

%% the bytes of one character are all escaped, with nothing in between. Least is the
%% first that takes as many, and Size what it all takes in Text
character(<<Rest/binary>>, 0, C, Least, Whole, Text, P, N, Acc, Size)
  when C >= Least, C < 16#D800; C >= Least, C >= 16#E000, C =< 16#10FFFF ->
    decode(Rest, Whole, Text, P + N + Size, 0, ?WITH_RUN(Acc, Text, P, N, C/utf8));
character(<<$%, H, L, Rest/binary>>, K, C, Least, Whole, Text, P, N, Acc, Size) when K > 0 ->
    case byte(H, L) of
        B when B band 16#C0 =:= 16#80 ->
            character(Rest, K - 1, C bsl 6 bor (B band 16#3F), Least, Whole, Text, P, N, Acc,
                      Size);
        _ -> throw(malformed)
    end;
character(_, _, _, _, _, _, _, _, _, _) -> throw(malformed).

%% where the next % is, as the run from byte From on goes on for long
to_percent(<<>>, _, _) -> none;
to_percent(_, Text, From) ->
    case binary:match(Text, <<"%">>, [{scope, {From, byte_size(Text) - From}}]) of
        {At, 1} -> At;
        nomatch -> none
    end.

with_rest(Text, 0, _) -> Text;
with_rest(Text, P, Acc) ->
    whole(<<Acc/binary, (binary:part(Text, P, byte_size(Text) - P))/binary>>).

%% a binary that was added to has room for more, as much as it holds at the most.
%% Atomvm leaves none and can't tell
whole(Bin) ->
    case erlang:system_info(machine) =:= "BEAM"
         andalso binary:referenced_byte_size(Bin) > byte_size(Bin) + byte_size(Bin) bsr 2 of
        true -> binary:copy(Bin);
        false -> Bin
    end.

byte(H, L) -> digit(H) * 16 + digit(L).

digit(C) when C >= $0, C =< $9 -> C - $0;
digit(C) when C >= $a, C =< $f -> C - $a + 10;
digit(C) when C >= $A, C =< $F -> C - $A + 10;
digit(_) -> throw(malformed).

escape(Text) ->
    case kept(Text, 0) of
        N when N =:= byte_size(Text) -> Text;
        N -> escape(Text, N, <<>>)
    end.

escape(Text, N, Acc) ->
    case Text of
        <<Kept:N/binary, C/utf8, Rest/binary>> ->
            escape(Rest, kept(Rest, 0), escaped(C, <<Acc/binary, Kept/binary>>));
        _ -> whole(<<Acc/binary, Text/binary>>)
    end.

kept(<<C, Rest/binary>>, N) when ?IS_KEPT(C) -> kept(Rest, N + 1);
kept(_, N) -> N.

escaped(C, Acc) when C < 16#100 -> <<Acc/binary, $%, (hex(C bsr 4)), (hex(C band 15))>>;
escaped(C, Acc) when C < 16#10000 ->
    <<Acc/binary, $%, $u, (hex(C bsr 12)), (hex((C bsr 8) band 15)),
      (hex((C bsr 4) band 15)), (hex(C band 15))>>;
escaped(C, Acc) ->
    U = C - 16#10000,
    escaped(16#DC00 + (U band 16#3FF), escaped(16#D800 + (U bsr 10), Acc)).

%% what isn't an escape stays as it is. Half a surrogate pair becomes U+FFFD
unescape(Text) -> unescape(Text, Text, 0, 0, <<>>).

unescape(<<"%u", A, B, C, D, Rest/binary>>, Text, P, N, Acc)
  when ?IS_HEX(A), ?IS_HEX(B), ?IS_HEX(C), ?IS_HEX(D) ->
    case byte(A, B) * 256 + byte(C, D) of
        High when High >= 16#D800, High < 16#DC00 -> pair(Rest, High, Text, P, N, Acc);
        Low when Low >= 16#DC00, Low < 16#E000 ->
            unescape(Rest, Text, P + N + 6, 0, ?WITH_RUN(Acc, Text, P, N, 16#FFFD/utf8));
        Unit -> unescape(Rest, Text, P + N + 6, 0, ?WITH_RUN(Acc, Text, P, N, Unit/utf8))
    end;
unescape(<<$%, A, B, Rest/binary>>, Text, P, N, Acc) when ?IS_HEX(A), ?IS_HEX(B) ->
    unescape(Rest, Text, P + N + 3, 0, ?WITH_RUN(Acc, Text, P, N, (byte(A, B))/utf8));
unescape(<<_, Rest/binary>>, Text, P, N, Acc) when N < ?LONG_RUN ->
    unescape(Rest, Text, P, N + 1, Acc);
unescape(<<$%, Rest/binary>>, Text, P, N, Acc) -> unescape(Rest, Text, P, N + 1, Acc);
unescape(Rest, Text, P, N, Acc) ->
    case to_percent(Rest, Text, P + N) of
        none -> with_rest(Text, P, Acc);
        At -> unescape(binary:part(Text, At, byte_size(Text) - At), Text, P, At - P, Acc)
    end.

pair(<<"%u", A, B, C, D, Rest/binary>>, High, Text, P, N, Acc)
  when A =:= $d orelse A =:= $D, B >= $c andalso B =< $f orelse B >= $C andalso B =< $F,
       ?IS_HEX(C), ?IS_HEX(D) ->
    Low = byte(A, B) * 256 + byte(C, D),
    Char = 16#10000 + (High - 16#D800) * 16#400 + Low - 16#DC00,
    unescape(Rest, Text, P + N + 12, 0, ?WITH_RUN(Acc, Text, P, N, Char/utf8));
pair(Rest, _, Text, P, N, Acc) ->
    unescape(Rest, Text, P + N + 6, 0, ?WITH_RUN(Acc, Text, P, N, 16#FFFD/utf8)).
