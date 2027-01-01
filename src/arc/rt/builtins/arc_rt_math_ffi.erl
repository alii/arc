%% math:* raises badarith on overflow, so these return jsnum shapes. math_kernel may return miss
-module(arc_rt_math_ffi).
-export([exp_total/1, pow_total/2, cosh_total/1, sinh_total/1, hypot_total/1, to_float32/1,
         math_sqrt/1, math_floor/1, math_abs/1,
         math_pow/2, math_min/2, math_max/2, math_kernel/2]).

-include("../arc_rt_layout.hrl").


%% sends plain number args straight to the kernels, otherwise returns miss
math_kernel(math_floor, [X | _]) -> math_floor(X);
math_kernel(math_abs, [X | _]) -> math_abs(X);
math_kernel(math_sqrt, [X | _]) -> math_sqrt(X);
math_kernel(math_pow, [B, E | _]) -> math_pow(B, E);
math_kernel(math_max, [A, B]) -> math_max(A, B);
math_kernel(math_min, [A, B]) -> math_min(A, B);
math_kernel(math_max, [A | Rest]) -> largest(Rest, num_or_miss(A));
math_kernel(math_min, [A | Rest]) -> smallest(Rest, num_or_miss(A));
math_kernel(math_ceil, [X | _]) when ?IS_INT(X) -> X;
math_kernel(math_round, [X | _]) when ?IS_INT(X) -> X;
math_kernel(math_trunc, [X | _]) when ?IS_INT(X) -> X;
%% away from zero, where the answer could be -0, and from where floats are whole
math_kernel(math_ceil, [X | _]) when ?ROUNDS(X) -> ceil(X);
math_kernel(math_trunc, [X | _]) when ?ROUNDS(X) -> trunc(X);
math_kernel(math_round, [X | _]) when ?ROUNDS(X) ->
    Below = floor(X),
    if X - Below >= 0.5 -> Below + 1;
       true -> Below
    end;
math_kernel(math_sin, [X | _]) when ?IS_NUM(X) -> math:sin(X);
math_kernel(math_cos, [X | _]) when ?IS_NUM(X) -> math:cos(X);
math_kernel(math_log, [X | _]) when ?IS_NUM(X), X > 0 -> math:log(X);
math_kernel(math_imul, [A, B | _]) when ?IS_INT(A), ?IS_INT(B) ->
    %% in halves, so as not to make a bignum
    Low = (A band 16#FFFF) * (B band 16#FFFFFFFF),
    High = (((A bsr 16) band 16#FFFF) * (B band 16#FFFF)) band 16#FFFF,
    ((Low + (High bsl 16) + 16#80000000) band 16#FFFFFFFF) - 16#80000000;
math_kernel(_, _) -> miss.

exp_total(X) ->
    try {j_float, math:exp(X)}
    catch error:badarith -> j_pos_inf
    end.

cosh_total(X) ->
    try {j_float, math:cosh(X)}
    catch error:badarith -> j_pos_inf
    end.

sinh_total(X) ->
    try {j_float, math:sinh(X)}
    catch error:badarith -> signed_infinity(X)
    end.

pow_total(Base, Exp) ->
    try {j_float, math:pow(Base, Exp)}
    catch error:badarith -> pow_non_finite(Base, Exp)
    end.

pow_non_finite(Base, Exp) when Base == 0.0 ->
    T = trunc(Exp),
    case neg_sign(Base) andalso T == Exp andalso T rem 2 =/= 0 of
        true -> j_neg_inf;
        false -> j_pos_inf
    end;
pow_non_finite(Base, Exp) ->
    case neg_sign(Base) of
        true ->
            T = trunc(Exp),
            if
                T /= Exp -> j_nan;
                T rem 2 =:= 0 -> j_pos_inf;
                true -> j_neg_inf
            end;
        false ->
            j_pos_inf
    end.

%% scale by max so the squares cannot overflow
hypot_total(Values) ->
    Max = lists:foldl(fun(V, Acc) -> max(abs(V), Acc) end, 0.0, Values),
    case Max == 0.0 of
        true ->
            {j_float, 0.0};
        false ->
            SumSq = lists:foldl(
                fun(V, Acc) -> R = V / Max, Acc + R * R end,
                0.0,
                Values
            ),
            try {j_float, Max * math:sqrt(SumSq)}
            catch error:badarith -> j_pos_inf
            end
    end.

%% decoding inf bits as :32/float would badmatch
to_float32(X) when is_float(X) ->
    case <<X:32/float>> of
        <<0:1, 255:8, 0:23>> -> j_pos_inf;
        <<1:1, 255:8, 0:23>> -> j_neg_inf;
        <<F32:32/float>> -> {j_float, F32};
        _ -> j_nan
    end;
to_float32(X) when ?IS_INT(X) ->
    to_float32(float(X)).

%% sign bit, because -0.0 < 0 is false
neg_sign(X) when is_float(X) ->
    <<Sign:1, _:63>> = <<X:64/float>>,
    Sign =:= 1.

signed_infinity(X) ->
    case neg_sign(X) of
        true -> j_neg_inf;
        false -> j_pos_inf
    end.

%% never wildcard-match a non-number arg because the spec throws there
math_sqrt(X) when ?IS_NUM(X), X >= 0 -> math:sqrt(X);
math_sqrt(X) when ?IS_NUM(X) -> js_nan;
math_sqrt(js_nan) -> js_nan;
math_sqrt(js_inf) -> js_inf;
math_sqrt(js_neg_inf) -> js_nan;
math_sqrt(_) -> miss.

math_floor(X) when ?IS_INT(X) -> X;
math_floor(X) when is_float(X), X =< ?MAX_SAFE_INT, X >= -?MAX_SAFE_INT ->
    case floor(X) of
        0 -> case neg_sign(X) of true -> X; false -> 0 end;
        R -> R
    end;
math_floor(X) when is_float(X) -> X;
math_floor(js_nan) -> js_nan;
math_floor(js_inf) -> js_inf;
math_floor(js_neg_inf) -> js_neg_inf;
math_floor(_) -> miss.

math_abs(X) when ?IS_INT(X) -> abs(X);
math_abs(X) when is_float(X) -> abs(X);
math_abs(js_nan) -> js_nan;
math_abs(js_inf) -> js_inf;
math_abs(js_neg_inf) -> js_inf;
math_abs(_) -> miss.

math_pow(B, E) when ?IS_NUM(B), ?IS_NUM(E) ->
    Bf = as_float(B), Ef = as_float(E),
    case pow_total(Bf, Ef) of
        {j_float, F} -> F;
        j_pos_inf -> js_inf;
        j_neg_inf -> js_neg_inf;
        j_nan -> js_nan
    end;
math_pow(B, E) when E == 0, ?IS_JS_NUMBER(B) -> 1;
math_pow(js_nan, E) when ?IS_JS_NUMBER(E) -> js_nan;
math_pow(B, js_nan) when ?IS_JS_NUMBER(B) -> js_nan;
math_pow(js_inf, E) when ?IS_NUM(E) ->
    if E > 0 -> js_inf; E < 0 -> 0; true -> 1 end;
math_pow(js_neg_inf, E) when ?IS_NUM(E) ->
    T = trunc(as_float(E)),
    Odd = T == E andalso T rem 2 =/= 0,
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
