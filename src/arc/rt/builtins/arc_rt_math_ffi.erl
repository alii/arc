%% What Math's functions give for numbers, or miss where an argument isn't one
-module(arc_rt_math_ffi).
-export([math_kernel/2, math_sqrt/1, math_floor/1, math_abs/1, math_pow/2, math_min/2,
         math_max/2]).

-include("../arc_rt_layout.hrl").
-compile({inline, [whole/2, imul/2]}).

-define(PI, 3.141592653589793).
%% every larger float is whole, and no longer an integer here
-define(MAY_BE_ROUNDED(X), is_float(X), X =< 9007199254740991.0, X >= -9007199254740991.0).

math_kernel(math_floor, [X | _]) -> math_floor(X);
math_kernel(math_abs, [X | _]) -> math_abs(X);
math_kernel(math_sqrt, [X | _]) -> math_sqrt(X);
math_kernel(math_pow, [B, E | _]) -> math_pow(B, E);
math_kernel(math_max, [A, B]) -> math_max(A, B);
math_kernel(math_min, [A, B]) -> math_min(A, B);
math_kernel(math_max, [A | Rest]) -> largest(Rest, num_or_miss(A));
math_kernel(math_min, [A | Rest]) -> smallest(Rest, num_or_miss(A));
math_kernel(math_max, []) -> js_neg_inf;
math_kernel(math_min, []) -> js_inf;
math_kernel(math_ceil, [X | _]) when ?IS_INT(X) -> X;
math_kernel(math_round, [X | _]) when ?IS_INT(X) -> X;
math_kernel(math_trunc, [X | _]) when ?IS_INT(X) -> X;
math_kernel(math_ceil, [X | _]) when ?MAY_BE_ROUNDED(X) -> whole(ceil(X), X);
math_kernel(math_trunc, [X | _]) when ?MAY_BE_ROUNDED(X) -> whole(trunc(X), X);
math_kernel(math_round, [X | _]) when ?MAY_BE_ROUNDED(X) ->
    Below = floor(X),
    if X - Below >= 0.5 -> whole(Below + 1, X);
       true -> whole(Below, X)
    end;
math_kernel(math_sign, [X | _]) when ?IS_NUM(X) ->
    if X > 0 -> 1; X < 0 -> -1; true -> X end;
math_kernel(math_sin, [X | _]) when ?IS_NUM(X) -> math:sin(X);
math_kernel(math_cos, [X | _]) when ?IS_NUM(X) -> math:cos(X);
math_kernel(math_tan, [X | _]) when ?IS_NUM(X) -> math:tan(X);
math_kernel(math_asin, [X | _]) when ?IS_NUM(X), X >= -1, X =< 1 -> math:asin(X);
math_kernel(math_acos, [X | _]) when ?IS_NUM(X), X >= -1, X =< 1 -> math:acos(X);
math_kernel(math_atan, [X | _]) when ?IS_NUM(X) -> math:atan(X);
math_kernel(math_atan2, [Y, X | _]) when ?IS_NUM(Y), ?IS_NUM(X) -> math:atan2(Y, X);
math_kernel(math_log, [X | _]) when ?IS_NUM(X), X > 0 -> math:log(X);
math_kernel(math_log2, [X | _]) when ?IS_NUM(X), X > 0 -> math:log2(X);
math_kernel(math_log10, [X | _]) when ?IS_NUM(X), X > 0 -> math:log10(X);
math_kernel(math_log1p, [X | _]) when ?IS_NUM(X), X > -1 -> log1p(X);
math_kernel(math_exp, [X | _]) when ?IS_NUM(X) -> exp(X);
math_kernel(math_expm1, [X | _]) when ?IS_NUM(X) -> expm1(X);
math_kernel(math_sinh, [X | _]) when ?IS_NUM(X) -> sinh(X);
math_kernel(math_cosh, [X | _]) when ?IS_NUM(X) -> cosh(X);
math_kernel(math_tanh, [X | _]) when ?IS_NUM(X) -> math:tanh(X);
math_kernel(math_asinh, [X | _]) when ?IS_NUM(X) -> math:asinh(X);
math_kernel(math_acosh, [X | _]) when ?IS_NUM(X), X >= 1 -> math:acosh(X);
math_kernel(math_atanh, [X | _]) when ?IS_NUM(X), X > -1, X < 1 -> math:atanh(X);
math_kernel(math_cbrt, [X | _]) when ?IS_NUM(X) -> cbrt(X);
math_kernel(math_hypot, Args) -> hypot(Args);
math_kernel(math_fround, [X | _]) when ?IS_NUM(X) -> fround(X);
math_kernel(math_imul, [A, B | _]) when ?IS_INT(A), ?IS_INT(B) -> imul(A, B);
math_kernel(math_clz32, [X | _]) when ?IS_INT(X) -> clz32(X band 16#FFFFFFFF);
%% the rest is for the numbers left out above, and for what a number has been made of
math_kernel(math_atan2, [Y, X | _]) when ?IS_JS_NUMBER(Y), ?IS_JS_NUMBER(X) ->
    if Y =:= js_nan; X =:= js_nan -> js_nan;
       true -> math:atan2(direction(Y), direction(X))
    end;
math_kernel(math_imul, [A, B | _]) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) ->
    imul(as_int(A), as_int(B));
math_kernel(math_clz32, [X | _]) when ?IS_JS_NUMBER(X) -> clz32(as_int(X) band 16#FFFFFFFF);
math_kernel(Which, _) when Which =:= math_pow; Which =:= math_atan2; Which =:= math_imul ->
    miss;
math_kernel(Which, [X | _]) when ?IS_NUM(X) -> outside(Which, X);
math_kernel(Which, [X | _]) when ?IS_JS_NUMBER(X) -> not_finite(Which, X);
math_kernel(_, _) -> miss.

outside(math_ceil, X) -> X;
outside(math_trunc, X) -> X;
outside(math_round, X) -> X;
outside(math_log, X) when X == 0 -> js_neg_inf;
outside(math_log2, X) when X == 0 -> js_neg_inf;
outside(math_log10, X) when X == 0 -> js_neg_inf;
outside(math_log1p, X) when X == -1 -> js_neg_inf;
outside(math_atanh, X) when X == -1 -> js_neg_inf;
outside(math_atanh, X) when X == 1 -> js_inf;
outside(math_asin, _) -> js_nan;
outside(math_acos, _) -> js_nan;
outside(math_log, _) -> js_nan;
outside(math_log2, _) -> js_nan;
outside(math_log10, _) -> js_nan;
outside(math_log1p, _) -> js_nan;
outside(math_acosh, _) -> js_nan;
outside(math_atanh, _) -> js_nan;
outside(_, _) -> miss.

not_finite(math_random, _) -> miss;
not_finite(math_f16round, _) -> miss;
not_finite(math_sum_precise, _) -> miss;
not_finite(_, js_nan) -> js_nan;
not_finite(math_sign, X) -> case X of js_inf -> 1; _ -> -1 end;
not_finite(math_atan, X) -> case X of js_inf -> ?PI / 2; _ -> -?PI / 2 end;
not_finite(math_tanh, X) -> case X of js_inf -> 1; _ -> -1 end;
not_finite(math_cosh, _) -> js_inf;
not_finite(math_exp, js_neg_inf) -> 0;
not_finite(math_expm1, js_neg_inf) -> -1;
not_finite(Which, js_neg_inf)
  when Which =:= math_log; Which =:= math_log2; Which =:= math_log10; Which =:= math_log1p;
       Which =:= math_acosh ->
    js_nan;
not_finite(Which, _)
  when Which =:= math_sin; Which =:= math_cos; Which =:= math_tan; Which =:= math_asin;
       Which =:= math_acos; Which =:= math_atanh ->
    js_nan;
not_finite(_, X) -> X.

%% what X was rounded to, as the sign of zero is that of X
whole(0, X) when X > 0 -> 0;
whole(0, X) -> case neg_sign(X) of true -> -0.0; false -> 0 end;
whole(N, _) -> N.

%% math:* raises badarith where the answer is too large
exp(X) ->
    try math:exp(X)
    catch error:badarith -> js_inf
    end.

cosh(X) ->
    try math:cosh(X)
    catch error:badarith -> js_inf
    end.

sinh(X) ->
    try math:sinh(X)
    catch error:badarith -> if X > 0 -> js_inf; true -> js_neg_inf end
    end.

%% Kahan's ways to keep the digits of a small X
expm1(X) ->
    case exp(X) of
        js_inf -> js_inf;
        E when E == 1 -> X;
        E when E - 1 == -1 -> -1;
        %% the division first, as the product can be too large
        E -> (E - 1) * (X / math:log(E))
    end.

log1p(X) ->
    case 1 + X of
        Y when Y == 1 -> X;
        Y -> math:log(Y) * (X / (Y - 1))
    end.

%% As in FreeBSD's s_cbrt.c, which is also V8's: a third of the exponent, a polynomial that
%% makes 23 bits of it, rounded so that its square is exact, and one step of Newton's
cbrt(X) when X == 0 -> X;
cbrt(X) ->
    <<Sign:1, High:31, _:32>> = <<X:64/float>>,
    First = case High < 16#00100000 of
        false -> High div 3 + 715094163;
        true ->
            <<_:1, High1:31, _:32>> = <<(X * 18014398509481984.0):64/float>>,
            High1 div 3 + 696219795
    end,
    <<T:64/float>> = <<Sign:1, First:31, 0:32>>,
    R = (T * T) * (T / X),
    T1 = T * ((1.87595182427177009643 + R * (-1.88497979543377169875 + R * 1.621429720105354466140))
              + ((R * R) * R) * (-0.758397934778766047437 + R * 0.145996192886612446982)),
    <<Bits:64>> = <<T1:64/float>>,
    <<T2:64/float>> = <<((Bits + 16#80000000) band 16#FFFFFFFFC0000000):64>>,
    R1 = X / (T2 * T2),
    T2 + T2 * ((R1 - T2) / (T2 + T2 + R1)).

hypot(Args) ->
    case widest(Args, 0) of
        Max when is_atom(Max) -> Max;
        Max when Max == 0 -> 0;
        %% scaled by the largest one, so that no square is too large
        Max -> hypot(Args, Max, 0.0, 0.0)
    end.

%% Kahan's sum, where Lost is what the last step rounded off
hypot([X | Rest], Max, Sum, Lost) ->
    N = X / Max,
    Term = N * N - Lost,
    Sum1 = Sum + Term,
    hypot(Rest, Max, Sum1, (Sum1 - Sum) - Term);
hypot([], Max, Sum, _) ->
    try math:sqrt(Sum) * Max
    catch error:badarith -> js_inf
    end.

%% an infinity counts more than NaN, and both more than numbers
widest([X | Rest], Max) when ?IS_NUM(X), is_atom(Max) -> widest(Rest, Max);
widest([X | Rest], Max) when ?IS_NUM(X) -> widest(Rest, max(abs(X), Max));
widest([js_nan | Rest], Max) -> widest(Rest, case Max of js_inf -> js_inf; _ -> js_nan end);
widest([X | Rest], _) when ?IS_INF(X) -> widest(Rest, js_inf);
widest([], Max) -> Max;
widest(_, _) -> miss.

fround(X) when ?IS_INT(X), X =< 16#1000000, X >= -16#1000000 -> X;
fround(X) ->
    %% matching an infinity as a float would fail
    case <<X:32/float>> of
        <<0:1, 255:8, _:23>> -> js_inf;
        <<1:1, 255:8, _:23>> -> js_neg_inf;
        <<F:32/float>> -> F
    end.

imul(A, B) ->
    %% in halves, so as not to make a bignum
    Low = (A band 16#FFFF) * (B band 16#FFFFFFFF),
    High = (((A bsr 16) band 16#FFFF) * (B band 16#FFFF)) band 16#FFFF,
    ((Low + (High bsl 16) + 16#80000000) band 16#FFFFFFFF) - 16#80000000.

clz32(0) -> 32;
%% exact, as the logarithm of 2^N - 1 is well under N for the N up to 32
clz32(N) -> 31 - trunc(math:log2(N)).

%% for its low 32 bits, which are 0 in floats from 2^84 on. The playground has no integers
%% for the largest ones
as_int(X) when ?IS_INT(X) -> X;
as_int(X) when is_float(X), X < 1.9342813113834067e25, X > -1.9342813113834067e25 -> trunc(X);
as_int(_) -> 0.

%% a point in the same direction as one that is infinitely far off
direction(js_inf) -> 1.0;
direction(js_neg_inf) -> -1.0;
direction(X) when X > 0 -> 0.0;
direction(X) when X < 0 -> -0.0;
direction(X) -> X.

pow_total(Base, Exp) ->
    try math:pow(Base, Exp)
    catch error:badarith -> pow_non_finite(Base, Exp)
    end.

pow_non_finite(Base, Exp) ->
    case neg_sign(Base) of
        false -> js_inf;
        true ->
            case parity(Exp) of
                odd -> js_neg_inf;
                fraction when Base /= 0 -> js_nan;
                _ -> js_inf
            end
    end.

%% every float from 2^53 on is even
parity(X) when X < 9007199254740992.0, X > -9007199254740992.0 ->
    case trunc(X) of
        N when N /= X -> fraction;
        N when N band 1 =:= 1 -> odd;
        _ -> even
    end;
parity(_) -> even.

%% sign bit, because -0.0 < 0 is false
neg_sign(X) ->
    <<Sign:1, _:63>> = <<X:64/float>>,
    Sign =:= 1.

%% never wildcard-match a non-number arg because the spec throws there
math_sqrt(X) when ?IS_NUM(X), X >= 0 -> math:sqrt(X);
math_sqrt(X) when ?IS_NUM(X) -> js_nan;
math_sqrt(js_nan) -> js_nan;
math_sqrt(js_inf) -> js_inf;
math_sqrt(js_neg_inf) -> js_nan;
math_sqrt(_) -> miss.

math_floor(X) when ?IS_INT(X) -> X;
math_floor(X) when ?MAY_BE_ROUNDED(X) -> whole(floor(X), X);
math_floor(X) when ?IS_JS_NUMBER(X) -> X;
math_floor(_) -> miss.

math_abs(X) when ?IS_INT(X) -> abs(X);
math_abs(X) when is_float(X) -> abs(X);
math_abs(js_nan) -> js_nan;
math_abs(js_inf) -> js_inf;
math_abs(js_neg_inf) -> js_inf;
math_abs(_) -> miss.

math_pow(B, E) when ?IS_NUM(B), ?IS_NUM(E) ->
    pow_total(as_float(B), as_float(E));
math_pow(B, E) when E == 0, ?IS_JS_NUMBER(B) -> 1;
math_pow(js_nan, E) when ?IS_JS_NUMBER(E) -> js_nan;
math_pow(B, js_nan) when ?IS_JS_NUMBER(B) -> js_nan;
math_pow(js_inf, E) when ?IS_NUM(E) ->
    if E > 0 -> js_inf; E < 0 -> 0; true -> 1 end;
math_pow(js_neg_inf, E) when ?IS_NUM(E) ->
    Odd = parity(E) =:= odd,
    if E > 0, Odd -> js_neg_inf; E > 0 -> js_inf;
       E < 0, Odd -> -0.0; E < 0 -> 0; true -> 1 end;
math_pow(B, js_inf) when ?IS_NUM(B) ->
    A = abs(as_float(B)),
    if A > 1.0 -> js_inf; A < 1.0 -> 0; true -> js_nan end;
math_pow(B, js_neg_inf) when ?IS_NUM(B) ->
    A = abs(as_float(B)),
    if A > 1.0 -> 0; A < 1.0 -> js_inf; true -> js_nan end;
math_pow(js_inf, js_inf) -> js_inf;
math_pow(js_inf, js_neg_inf) -> 0;
math_pow(js_neg_inf, js_inf) -> js_inf;
math_pow(js_neg_inf, js_neg_inf) -> 0;
math_pow(_, _) -> miss.

math_min(js_nan, B) when ?IS_JS_NUMBER(B) -> js_nan;
math_min(A, js_nan) when ?IS_JS_NUMBER(A) -> js_nan;
math_min(js_neg_inf, B) when ?IS_JS_NUMBER(B) -> js_neg_inf;
math_min(A, js_neg_inf) when ?IS_JS_NUMBER(A) -> js_neg_inf;
math_min(js_inf, B) -> num_or_miss(B);
math_min(A, js_inf) -> num_or_miss(A);
math_min(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    if A < B -> A; A > B -> B;
       true -> case is_neg_zero(A) of true -> A; false -> B end
    end;
math_min(_, _) -> miss.

largest(_, miss) -> miss;
largest([B, C, D, E | Rest], A)
  when ?IS_INT(A), ?IS_INT(B), ?IS_INT(C), ?IS_INT(D), ?IS_INT(E),
       A >= B, A >= C, A >= D, A >= E ->
    largest(Rest, A);
largest([B | Rest], A) when ?IS_NUM(A), ?IS_NUM(B), A =/= B ->
    if A > B -> largest(Rest, A); A < B -> largest(Rest, B);
       true -> largest(Rest, math_max(A, B))
    end;
largest([B | Rest], A) -> largest(Rest, math_max(A, B));
largest([], A) -> A.

smallest(_, miss) -> miss;
smallest([B, C, D, E | Rest], A)
  when ?IS_INT(A), ?IS_INT(B), ?IS_INT(C), ?IS_INT(D), ?IS_INT(E),
       A =< B, A =< C, A =< D, A =< E ->
    smallest(Rest, A);
smallest([B | Rest], A) when ?IS_NUM(A), ?IS_NUM(B), A =/= B ->
    if A < B -> smallest(Rest, A); A > B -> smallest(Rest, B);
       true -> smallest(Rest, math_min(A, B))
    end;
smallest([B | Rest], A) -> smallest(Rest, math_min(A, B));
smallest([], A) -> A.

math_max(js_nan, B) when ?IS_JS_NUMBER(B) -> js_nan;
math_max(A, js_nan) when ?IS_JS_NUMBER(A) -> js_nan;
math_max(js_inf, B) when ?IS_JS_NUMBER(B) -> js_inf;
math_max(A, js_inf) when ?IS_JS_NUMBER(A) -> js_inf;
math_max(js_neg_inf, B) -> num_or_miss(B);
math_max(A, js_neg_inf) -> num_or_miss(A);
math_max(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    if A > B -> A; A < B -> B;
       true -> case is_neg_zero(A) of true -> B; false -> A end
    end;
math_max(_, _) -> miss.

as_float(X) when is_float(X) -> X;
as_float(X) when ?IS_INT(X) -> float(X).

num_or_miss(X) when ?IS_NUM(X) -> X;
num_or_miss(js_nan) -> js_nan;
num_or_miss(js_inf) -> js_inf;
num_or_miss(js_neg_inf) -> js_neg_inf;
num_or_miss(_) -> miss.

is_neg_zero(X) when is_float(X) -> X == 0.0 andalso neg_sign(X);
is_neg_zero(_) -> false.
