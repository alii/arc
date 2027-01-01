%% numbers out of text, each in one pass and as the js value
-module(arc_rt_number_text_ffi).
-export([number/1, leading_float/1, leading_int/2]).

-include("arc_rt_layout.hrl").

-compile({inline, [digit/1]}).

-define(DIGIT(C), (C >= $0 andalso C =< $9)).
%% bor 32 makes a letter small
-define(DIGIT_IN(C, Radix),
        ((C >= $0 andalso C =< $9 andalso C - $0 < Radix)
         orelse (C bor 32 >= $a andalso C bor 32 < $a - 10 + Radix))).
-define(EXPONENT(C), (C =:= $e orelse C =:= $E)).
-define(HEX(C), (C =:= $x orelse C =:= $X)).
-define(SPACE(C), (C =:= $\s orelse (C >= $\t andalso C =< $\r))).
-define(IS_TEN(Radix), (Radix =:= 0 orelse Radix =:= 10)).
%% below this, one more digit still makes a small integer
-define(ROOM, 10000000000000000).
%% up to here doubles hold every integer
-define(EXACT, 9007199254740992).
-define(MOST, 1.7976931348623157e308).
%% the powers of ten that are exact
-define(MOST_TENS, 22).
-define(TENS(N),
        element(N, {1.0e1, 1.0e2, 1.0e3, 1.0e4, 1.0e5, 1.0e6, 1.0e7, 1.0e8, 1.0e9, 1.0e10,
                    1.0e11, 1.0e12, 1.0e13, 1.0e14, 1.0e15, 1.0e16, 1.0e17, 1.0e18, 1.0e19,
                    1.0e20, 1.0e21, 1.0e22})).
%% an exponent needn't grow past this, as no string has so many digits
-define(MOST_EXPONENT, 1000000000).
%% a number with more digits than this is infinity, as the radix is 3 at least
-define(MOST_DIGITS, 1024).

%% As is what the text is read as: whole is a number and nothing else, float is the
%% number that it starts with, and a radix is the integer that it starts with. Radix
%% 0 is 16 after 0x and otherwise 10

%% §7.1.4.1.1 stringtonumber
number(S) -> signed(S, whole).

%% §19.2.4 parsefloat of a string
leading_float(S) -> signed(S, float).

%% §19.2.5 parseint of a string and what toint32 makes of its radix
leading_int(S, Radix) when Radix =:= 0; Radix >= 2, Radix =< 36 -> signed(S, Radix);
leading_int(_, _) -> js_nan.

%% the usual first characters first
signed(<<C, R/binary>>, As) when C >= $1, C =< $9, (is_atom(As) orelse ?IS_TEN(As)) ->
    digits(R, C - $0, As);
signed(<<$-, R/binary>>, As) -> minus(unsigned(R, As));
signed(<<$+, R/binary>>, As) -> unsigned(R, As);
signed(<<C, R/binary>>, As) when ?SPACE(C) -> signed(R, As);
signed(<<>>, whole) -> 0;
signed(<<$0, X, R/binary>>, whole) when ?HEX(X) -> in_radix(R, 16, whole);
signed(<<$0, O, R/binary>>, whole) when O =:= $o; O =:= $O -> in_radix(R, 8, whole);
signed(<<$0, B, R/binary>>, whole) when B =:= $b; B =:= $B -> in_radix(R, 2, whole);
signed(<<C/utf8, R/binary>>, As) when C >= 16#80 ->
    case arc_rt_utf8_ffi:trim_leading_js_ws(<<C/utf8>>) of
        <<>> -> signed(R, As);
        _ -> js_nan
    end;
signed(R, As) -> unsigned(R, As).

unsigned(<<$0, X, R/binary>>, As) when ?HEX(X), (As =:= 0 orelse As =:= 16) ->
    in_radix(R, 16, As);
unsigned(R, As) when is_integer(As), not ?IS_TEN(As) -> in_radix(R, As, As);
unsigned(<<C, R/binary>>, As) when ?DIGIT(C) -> digits(R, C - $0, As);
unsigned(_, As) when is_integer(As) -> js_nan;
unsigned(<<$., C, R/binary>>, As) when ?DIGIT(C) -> fraction(R, C - $0, 1, As);
unsigned(<<"Infinity", R/binary>>, As) -> ended(R, js_inf, As);
unsigned(_, _) -> js_nan.

minus(N) when is_integer(N), N =/= 0 -> -N;
minus(F) when is_float(F) -> -F;
minus(0) -> -0.0;
minus(js_inf) -> js_neg_inf;
minus(js_nan) -> js_nan.

%% N is the digits so far. Past what a small integer holds they are text, as all of
%% them have a say in how the number rounds
digits(<<C, R/binary>>, N, As) when ?DIGIT(C), is_integer(N), N < ?ROOM ->
    digits(R, N * 10 + (C - $0), As);
digits(<<C, _/binary>> = S, N, As) when ?DIGIT(C) ->
    Count = digit_count(S, 10, 0),
    <<More:Count/binary, R/binary>> = S,
    digits(R, joined(N, More), As);
digits(_, N, As) when is_integer(As) -> times_ten_to(N, 0);
digits(<<$., R/binary>>, N, As) -> fraction(R, N, 0, As);
digits(R, N, As) -> exponent(R, N, 0, As).

%% the same with Places of the digits after the point
fraction(<<C, R/binary>>, N, Places, As) when ?DIGIT(C), is_integer(N), N < ?ROOM ->
    fraction(R, N * 10 + (C - $0), Places + 1, As);
fraction(<<C, _/binary>> = S, N, Places, As) when ?DIGIT(C) ->
    Count = digit_count(S, 10, 0),
    <<More:Count/binary, R/binary>> = S,
    exponent(R, joined(N, More), Places + Count, As);
fraction(R, N, Places, As) -> exponent(R, N, Places, As).

joined(N, More) when is_integer(N) -> <<(integer_to_binary(N))/binary, More/binary>>;
joined(Digits, More) -> <<Digits/binary, More/binary>>.

digit_count(<<C, R/binary>>, Radix, N) when ?DIGIT_IN(C, Radix) -> digit_count(R, Radix, N + 1);
digit_count(_, _, N) -> N.

%% an e with no digits after it isn't part of the number
exponent(<<E, C, R/binary>>, N, Places, As) when ?EXPONENT(E), ?DIGIT(C) ->
    exponent(R, C - $0, 1, N, Places, As);
exponent(<<E, $-, C, R/binary>>, N, Places, As) when ?EXPONENT(E), ?DIGIT(C) ->
    exponent(R, C - $0, -1, N, Places, As);
exponent(<<E, $+, C, R/binary>>, N, Places, As) when ?EXPONENT(E), ?DIGIT(C) ->
    exponent(R, C - $0, 1, N, Places, As);
exponent(R, N, Places, As) -> ended(R, times_ten_to(N, -Places), As).

exponent(<<C, R/binary>>, E, Sign, N, Places, As) when ?DIGIT(C) ->
    if E < ?MOST_EXPONENT -> exponent(R, E * 10 + (C - $0), Sign, N, Places, As);
       true -> exponent(R, E, Sign, N, Places, As)
    end;
exponent(R, E, Sign, N, Places, As) -> ended(R, times_ten_to(N, Sign * E - Places), As).

ended(<<>>, V, _) -> V;
ended(R, V, whole) ->
    case arc_rt_utf8_ffi:trim_leading_js_ws(R) of
        <<>> -> V;
        _ -> js_nan
    end;
ended(_, V, _) -> V.

%% one operation on two exact doubles gives the nearest double there is
times_ten_to(N, 0) when is_integer(N), N < ?EXACT -> N;
times_ten_to(N, 0) when is_integer(N) -> float(N);
times_ten_to(0, _) -> 0;
times_ten_to(N, E) when is_integer(N), N =< ?EXACT, E < 0, E >= -?MOST_TENS -> N / ?TENS(-E);
times_ten_to(N, E) when is_integer(N), N =< ?EXACT, E > 0, E =< ?MOST_TENS -> N * ?TENS(E);
times_ten_to(N, E) when is_integer(N) -> times_ten_to(integer_to_binary(N), E);
%% the browser playground's vm gives an infinite float where this raises badarg, and
%% raises it for text of over 62 characters
times_ten_to(Digits, E) ->
    try binary_to_float(<<Digits/binary, ".0e", (integer_to_binary(E))/binary>>) of
        F when F > ?MOST -> js_inf;
        F -> F
    catch
        error:badarg when byte_size(Digits) + E > 308 -> js_inf;
        error:badarg ->
            <<Most:40/binary, Rest/binary>> = Digits,
            times_ten_to(Most, E + byte_size(Rest))
    end.

in_radix(<<C, R/binary>>, Radix, As) when ?DIGIT_IN(C, Radix) -> in_radix(R, Radix, digit(C), As);
in_radix(_, _, _) -> js_nan.

in_radix(<<C, R/binary>>, Radix, N, As) when ?DIGIT_IN(C, Radix), N < 2 * ?EXACT ->
    in_radix(R, Radix, N * Radix + digit(C), As);
in_radix(<<C, _/binary>> = S, Radix, N, As) when ?DIGIT_IN(C, Radix) ->
    case Radix band (Radix - 1) of
        0 -> past_double(S, Radix, N, 0, As);
        _ ->
            Count = digit_count(S, Radix, 0),
            <<More:Count/binary, R/binary>> = S,
            ended(R, long_integer(N, More, Radix), As)
    end;
in_radix(R, _, N, As) -> ended(R, times_ten_to(N, 0), As).

%% N has two bits more than a double, and the radix is a power of two. the digits
%% after it only matter for how many they are and for whether any isn't 0
past_double(<<$0, R/binary>>, Radix, N, Count, As) -> past_double(R, Radix, N, Count + 1, As);
past_double(<<C, R/binary>>, Radix, N, Count, As) when ?DIGIT_IN(C, Radix) ->
    past_double(R, Radix, N bor 1, Count + 1, As);
past_double(R, Radix, N, Count, As) ->
    V = try N * math:pow(Radix, Count)
        catch error:badarith -> js_inf
        end,
    ended(R, V, As).

long_integer(_, More, _) when byte_size(More) > ?MOST_DIGITS -> js_inf;
long_integer(N, More, Radix) ->
    Digits = <<(integer_to_binary(N, Radix))/binary, More/binary>>,
    arc_rt_val_ffi:mk_int(binary_to_integer(Digits, Radix)).

digit(C) when C =< $9 -> C - $0;
digit(C) -> (C bor 32) - $a + 10.
