%% the digits of hex and base64 text, several at a time and into one binary
-module(arc_rt_codec_ffi).
-export([hex/2, base64/4]).
-compile({inline, [hex_value/1, base64_value/2]}).

%% the bytes that Text starts with, up to its first bad pair of digits and at most Max
hex(Text, Max) -> hex(Text, Max, <<>>).

hex(<<A, B, C, D, E, F, G, H, Rest/binary>> = Text, Left, Acc) when Left >= 4 ->
    case {hex_value(A), hex_value(B), hex_value(C), hex_value(D),
          hex_value(E), hex_value(F), hex_value(G), hex_value(H)} of
        {A1, B1, C1, D1, E1, F1, G1, H1}
          when A1 bor B1 bor C1 bor D1 bor E1 bor F1 bor G1 bor H1 < 16 ->
            hex(Rest, Left - 4,
                <<Acc/binary, (A1 * 16 + B1), (C1 * 16 + D1), (E1 * 16 + F1), (G1 * 16 + H1)>>);
        _ -> pairs(Text, Left, Acc)
    end;
hex(Text, Left, Acc) -> pairs(Text, Left, Acc).

pairs(<<A, B, Rest/binary>>, Left, Acc) when Left > 0 ->
    case {hex_value(A), hex_value(B)} of
        {High, Low} when High bor Low < 16 ->
            pairs(Rest, Left - 1, <<Acc/binary, (High * 16 + Low)>>);
        _ -> Acc
    end;
pairs(_, _, Acc) -> Acc.

hex_value(C) when $0 =< C, C =< $9 -> C - $0;
hex_value(C) when $a =< C, C =< $f -> C - $a + 10;
hex_value(C) when $A =< C, C =< $F -> C - $A + 10;
hex_value(_) -> 16.

%% {the text after the whole groups of four digits that Text starts with, Acc with at
%% most Left more bytes, which are what those groups stand for}
base64(<<A, B, C, D, Rest/binary>> = Text, Url, Left, Acc) when Left >= 3 ->
    case {base64_value(A, Url), base64_value(B, Url),
          base64_value(C, Url), base64_value(D, Url)} of
        {A1, B1, C1, D1} when A1 bor B1 bor C1 bor D1 < 64 ->
            N = ((A1 * 64 + B1) * 64 + C1) * 64 + D1,
            base64(Rest, Url, Left - 3, <<Acc/binary, N:24>>);
        _ -> {Text, Acc}
    end;
base64(Text, _, _, Acc) -> {Text, Acc}.

base64_value(C, _) when $a =< C, C =< $z -> C - $a + 26;
base64_value(C, _) when $A =< C, C =< $Z -> C - $A;
base64_value(C, _) when $0 =< C, C =< $9 -> C - $0 + 52;
base64_value($+, false) -> 62;
base64_value($/, false) -> 63;
base64_value($-, true) -> 62;
base64_value($_, true) -> 63;
base64_value(_, _) -> 64.
