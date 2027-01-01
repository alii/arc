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

%% Whole leaves what separates the parts of a uri alone. The answer is ascii
encode(Text, Whole) ->
    case plain(Text, Whole, 0) of
        N when N =:= byte_size(Text) -> Text;
        N -> iolist_to_binary(encode(Text, Whole, N))
    end.

encode(Text, Whole, N) ->
    case Text of
        <<Plain:N/binary, Hi:4, Lo:4, Rest/binary>> ->
            [Plain, $%, hex(Hi), hex(Lo) | encode(Rest, Whole, plain(Rest, Whole, 0))];
        _ -> [Text]
    end.

plain(<<C, Rest/binary>>, Whole, N) when ?IS_UNESCAPED(C); Whole, ?IS_RESERVED(C) ->
    plain(Rest, Whole, N + 1);
plain(_, _, N) -> N.

hex(D) when D < 10 -> $0 + D;
hex(D) -> $A + D - 10.

%% {ok, Text} or {error, nil}. Whole leaves an escaped separator escaped
decode(Text, Whole) ->
    case binary:split(Text, <<"%">>, [global]) of
        [_] -> {ok, Text};
        [Before | Escapes] ->
            try {ok, iolist_to_binary([Before | unescaped(Escapes, Whole)])}
            catch throw:malformed -> {error, nil}
            end
    end.

%% each of these follows a %
unescaped([<<H, L, Rest/binary>> | More], Whole) ->
    case byte(H, L) of
        B when B < 16#80, Whole, ?IS_RESERVED(B) ->
            [<<$%, H, L>>, Rest | unescaped(More, Whole)];
        B when B < 16#80 -> [B, Rest | unescaped(More, Whole)];
        B when B >= 16#F0 -> character(3, <<B>>, Rest, More, Whole);
        B when B >= 16#E0 -> character(2, <<B>>, Rest, More, Whole);
        B -> character(1, <<B>>, Rest, More, Whole)
    end;
unescaped([], _) -> [];
unescaped(_, _) -> throw(malformed).

%% the bytes of one character are all escaped, with nothing in between
character(0, Bytes, Rest, More, Whole) ->
    case Bytes of
        <<_/utf8>> -> [Bytes, Rest | unescaped(More, Whole)];
        _ -> throw(malformed)
    end;
character(N, Bytes, <<>>, [<<H, L, Rest/binary>> | More], Whole) ->
    character(N - 1, <<Bytes/binary, (byte(H, L))>>, Rest, More, Whole);
character(_, _, _, _, _) -> throw(malformed).

byte(H, L) -> digit(H) * 16 + digit(L).

digit(C) when C >= $0, C =< $9 -> C - $0;
digit(C) when C >= $a, C =< $f -> C - $a + 10;
digit(C) when C >= $A, C =< $F -> C - $A + 10;
digit(_) -> throw(malformed).

escape(Text) ->
    case kept(Text, 0) of
        N when N =:= byte_size(Text) -> Text;
        N -> iolist_to_binary(escape(Text, N))
    end.

escape(Text, N) ->
    case Text of
        <<Kept:N/binary, C/utf8, Rest/binary>> ->
            [Kept, escaped(C) | escape(Rest, kept(Rest, 0))];
        _ -> [Text]
    end.

kept(<<C, Rest/binary>>, N) when ?IS_KEPT(C) -> kept(Rest, N + 1);
kept(_, N) -> N.

escaped(C) when C < 16#100 -> [$%, hex(C bsr 4), hex(C band 15)];
escaped(C) when C < 16#10000 ->
    [$%, $u, hex(C bsr 12), hex((C bsr 8) band 15), hex((C bsr 4) band 15), hex(C band 15)];
escaped(C) ->
    U = C - 16#10000,
    [escaped(16#D800 + (U bsr 10)) | escaped(16#DC00 + (U band 16#3FF))].

%% what isn't an escape stays as it is. Half a surrogate pair becomes U+FFFD
unescape(Text) ->
    case binary:split(Text, <<"%">>, [global]) of
        [_] -> Text;
        [Before | Escapes] -> iolist_to_binary([Before | loosely(Escapes)])
    end.

%% each of these follows a %
loosely([<<$u, A, B, C, D, Rest/binary>> | More])
    when ?IS_HEX(A), ?IS_HEX(B), ?IS_HEX(C), ?IS_HEX(D) ->
    case byte(A, B) * 256 + byte(C, D) of
        High when High >= 16#D800, High < 16#DC00 -> pair(High, Rest, More);
        Low when Low >= 16#DC00, Low < 16#E000 -> [<<16#FFFD/utf8>>, Rest | loosely(More)];
        Unit -> [<<Unit/utf8>>, Rest | loosely(More)]
    end;
loosely([<<A, B, Rest/binary>> | More]) when ?IS_HEX(A), ?IS_HEX(B) ->
    [<<(byte(A, B))/utf8>>, Rest | loosely(More)];
loosely([Rest | More]) -> [$%, Rest | loosely(More)];
loosely([]) -> [].

pair(High, <<>>, [<<$u, A, B, C, D, Rest/binary>> | More])
    when A =:= $d orelse A =:= $D, B >= $c andalso B =< $f orelse B >= $C andalso B =< $F,
         ?IS_HEX(C), ?IS_HEX(D) ->
    Low = byte(A, B) * 256 + byte(C, D),
    [<<(16#10000 + (High - 16#D800) * 16#400 + Low - 16#DC00)/utf8>>, Rest | loosely(More)];
pair(_, Rest, More) -> [<<16#FFFD/utf8>>, Rest | loosely(More)].
