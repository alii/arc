%% kernels answer miss when the general path is needed
%% float ops raise badarith past 1.8e308, which we catch and turn into infinity
-module(arc_rt_ops_ffi).
-export([add/2, sub/2, mul/2, 'div'/2, mod/2, neg/1, plus/1, numeric/1, step/2,
         lt/2, eq/2, neq/2, binop/3, str_of/1,
         lt_i32/3, le_i32/3, gt_i32/3, ge_i32/3,
         add_general/3, sub_general/3, mul_general/3, div_general/3,
         mod_general/3, neg_general/2,
         pow_total/2, fmod_total/2, fadd/2, fsub/2, fmul/2, fdiv/2,
         eq_i32/2, strict_eq/2, strict_neq/2, strict_eq_i32/2,
         bitand/2, bitor/2, bitxor/2,
         shl/2, shr/2, ushr/2, bitnot/1]).

-include("arc_rt_layout.hrl").

-compile({inline, [rank/1, norm/1, inf_jsval/1, add/2, sub/2, mul/2,
                   'div'/2, mod/2, lt/2, le/2, gt/2, ge/2,
                   eq/2, neq/2, strict_eq/2, strict_neq/2,
                   bitand/2, bitor/2, bitxor/2,
                   shl/2, shr/2, ushr/2]}).
norm(R) when R > ?MAX_SAFE_INT; R < -?MAX_SAFE_INT -> arc_rt_val_ffi:mk_int(R);
norm(R) -> R.

%% safe integers are exact as floats, so the float op rounds as it should
-define(OR_FLOAT(Exact, Rounded),
        (case Exact of
             Safe when Safe =< ?MAX_SAFE_INT, Safe >= -?MAX_SAFE_INT -> Safe;
             _ -> Rounded
         end)).

%% a bigint, or miss if the machine can't hold it
-define(BIG(E), try {js_bigint, E} catch error:_ -> miss end).
%% Op on the numbers that two primitives turn into, which runs no code
-define(COERCED(Op, A, B),
        if ?IS_COERCIBLE(A), ?IS_COERCIBLE(B) -> coerced(Op, A, B);
           true -> miss
        end).

inf_jsval(false) -> js_inf;
inf_jsval(true) -> js_neg_inf.

add(A, B) when ?IS_INT(A), ?IS_INT(B) -> ?OR_FLOAT(A + B, float(A) + float(B));
add(A, B) when is_float(A), is_float(B) ->
    try A + B
    catch error:badarith -> inf_jsval(A < 0)
    end;
add(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    try A + B
    catch error:badarith -> inf_jsval(A < 0)
    end;
add(A, B) when is_binary(A), is_binary(B) -> ?JOINED(A, B);
add(A, B) when is_binary(A), ?IS_INT(B) ->
    Digits = integer_to_binary(B),
    ?JOINED(A, Digits);
add(A, B) when ?IS_STR(A) ->
    case str_of(B) of
        miss -> miss;
        S -> arc_rt_js_string_ffi:concat(A, S)
    end;
add(A, B) when ?IS_STR(B) ->
    case str_of(A) of
        miss -> miss;
        S -> arc_rt_js_string_ffi:concat(S, B)
    end;
add({js_bigint, A}, {js_bigint, B}) -> ?BIG(A + B);
add(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> nonfinite_add(A, B);
add(A, B) -> ?COERCED(add, A, B).

%% no op comes back here with two numbers
coerced(Op, A, B) ->
    case {plus(A), plus(B)} of
        {miss, _} -> miss;
        {_, miss} -> miss;
        {X, Y} -> binop(Op, X, Y)
    end.

nonfinite_add(js_nan, _) -> js_nan;
nonfinite_add(_, js_nan) -> js_nan;
nonfinite_add(js_inf, js_neg_inf) -> js_nan;
nonfinite_add(js_neg_inf, js_inf) -> js_nan;
nonfinite_add(A, _) when ?IS_INF(A) -> A;
nonfinite_add(_, B) -> B.

str_of(S) when ?IS_STR(S) -> S;
str_of(N) when ?IS_INT(N) -> integer_to_binary(N);
str_of(F) when is_float(F) -> arc_rt_val_ffi:js_format_float(F);
str_of(undefined) -> <<"undefined">>;
str_of(null) -> <<"null">>;
str_of(true) -> <<"true">>;
str_of(false) -> <<"false">>;
str_of(js_nan) -> <<"NaN">>;
str_of(js_inf) -> <<"Infinity">>;
str_of(js_neg_inf) -> <<"-Infinity">>;
str_of({js_bigint, N}) -> integer_to_binary(N);
str_of(_) -> miss.

sub(A, B) when ?IS_INT(A), ?IS_INT(B) -> ?OR_FLOAT(A - B, float(A) - float(B));
sub(A, B) when is_float(A), is_float(B) ->
    try A - B
    catch error:badarith -> inf_jsval(A < 0)
    end;
sub(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    try A - B
    catch error:badarith -> inf_jsval(A < 0)
    end;
sub({js_bigint, A}, {js_bigint, B}) -> ?BIG(A - B);
sub(A, js_inf) when ?IS_JS_NUMBER(A) -> nonfinite_add(A, js_neg_inf);
sub(A, js_neg_inf) when ?IS_JS_NUMBER(A) -> nonfinite_add(A, js_inf);
sub(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> nonfinite_add(A, B);
sub(A, B) -> ?COERCED(sub, A, B).

mul(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    case A * B of
        0 when A < 0; B < 0 -> -0.0;
        R -> ?OR_FLOAT(R, float(A) * float(B))
    end;
mul(A, B) when is_float(A), is_float(B) ->
    try A * B
    catch error:badarith -> inf_jsval((A < 0) =/= (B < 0))
    end;
mul(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    try A * B
    catch error:badarith -> inf_jsval((A < 0) =/= (B < 0))
    end;
mul({js_bigint, A}, {js_bigint, B}) -> ?BIG(A * B);
mul(js_nan, B) when ?IS_JS_NUMBER(B) -> js_nan;
mul(A, js_nan) when ?IS_JS_NUMBER(A) -> js_nan;
mul(A, B) when ?IS_INF(A) -> inf_times(A, B);
mul(A, B) when ?IS_INF(B) -> inf_times(B, A);
mul(A, B) -> ?COERCED(mul, A, B).

power(A, B) when ?IS_INT(A), ?IS_INT(B), B > 0, B < 54, A < 1 bsl 18, A > -1 bsl 18 ->
    ?OR_FLOAT(whole_power(A, B, 1), 'arc@rt@ops':power(A, B));
power(A, B) -> 'arc@rt@ops':power(A, B).

whole_power(A, 1, Times) -> A * Times;
whole_power(A, N, Times) when N band 1 =:= 1 -> whole_power(A * A, N bsr 1, A * Times);
whole_power(A, N, Times) -> whole_power(A * A, N bsr 1, Times).

inf_times(Inf, B) when ?IS_NUM(B) ->
    case B == 0 of
        true -> js_nan;
        false -> inf_jsval((Inf =:= js_neg_inf) =/= num_is_negative(B))
    end;
inf_times(Inf, Inf) -> js_inf;
inf_times(_, B) when ?IS_INF(B) -> js_neg_inf;
inf_times(Inf, B) -> ?COERCED(mul, Inf, B).

num_is_negative(F) when is_float(F) ->
    F < 0.0 orelse arc_rt_val_ffi:is_neg_zero(F);
num_is_negative(N) -> N < 0.

'div'(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    if
        B =:= 0 -> zero_divisor(A, false);
        A =:= 0 -> case B < 0 of true -> -0.0; false -> 0 end;
        A rem B =:= 0 -> A div B;
        true -> A / B
    end;
'div'(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    case B == 0 of
        true -> zero_divisor(A, num_is_negative(B));
        false ->
            try A / B
            catch error:badarith ->
                inf_jsval(num_is_negative(A) =/= num_is_negative(B))
            end
    end;
'div'(A, B) -> nonfinite_div(A, B).

zero_divisor(A, DivisorNeg) ->
    case A == 0 of
        true -> js_nan;
        false -> inf_jsval(num_is_negative(A) =/= DivisorNeg)
    end.

nonfinite_div(js_nan, B) when ?IS_JS_NUMBER(B) -> js_nan;
nonfinite_div(A, js_nan) when ?IS_JS_NUMBER(A) -> js_nan;
nonfinite_div(A, B) when ?IS_INF(A), ?IS_INF(B) -> js_nan;
nonfinite_div(A, B) when ?IS_INF(A), ?IS_NUM(B) ->
    inf_jsval((A =:= js_neg_inf) =/= num_is_negative(B));
nonfinite_div(A, B) when ?IS_NUM(A), ?IS_INF(B) ->
    case (B =:= js_neg_inf) =/= num_is_negative(A) of
        true -> -0.0;
        false -> 0.0
    end;
nonfinite_div(A, B) -> ?COERCED('div', A, B).

mod(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    case B of
        0 -> js_nan;
        _ ->
            case A rem B of
                0 when A < 0 -> -0.0;
                R -> R
            end
    end;
mod(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    case B == 0 of
        true -> js_nan;
        false ->
            try math:fmod(float(A), float(B))
            catch error:badarith -> js_nan
            end
    end;
mod(A, B) when ?IS_NUM(A), ?IS_INF(B) -> A;
mod(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> js_nan;
mod(A, B) -> ?COERCED(mod, A, B).

neg(0) -> -0.0;
neg(N) when ?IS_INT(N) -> -N;
neg(F) when is_float(F) ->
    case F == 0.0 andalso arc_rt_val_ffi:is_neg_zero(F) of
        true -> 0;
        false -> -F
    end;
neg(js_nan) -> js_nan;
neg(js_inf) -> js_neg_inf;
neg(js_neg_inf) -> js_inf;
neg({js_bigint, N}) -> {js_bigint, -N};
neg(A) when ?IS_COERCIBLE(A) ->
    case plus(A) of
        miss -> miss;
        N -> neg(N)
    end;
neg(_) -> miss.

%% §7.1.4 tonumber of a primitive
plus(N) when ?IS_NUM(N) -> N;
plus(S) when is_binary(S) -> arc_rt_number_text_ffi:number(S);
plus(A) when A =:= js_nan; ?IS_INF(A) -> A;
plus({?STR_TAG, S, _, _}) -> arc_rt_number_text_ffi:number(S);
plus(undefined) -> js_nan;
plus(null) -> 0;
plus(false) -> 0;
plus(true) -> 1;
plus(_) -> miss.

%% §7.1.3 tonumeric
numeric({js_bigint, _} = A) -> A;
numeric(A) -> plus(A).

step(A, D) when ?IS_INT(A) -> norm(A + D);
step(A, D) when is_float(A) -> A + D;
step(A, _) when A =:= js_nan; ?IS_INF(A) -> A;
step({js_bigint, A}, D) -> ?BIG(A + D);
step(A, D) when ?IS_COERCIBLE(A) ->
    case plus(A) of
        miss -> miss;
        N -> step(N, D)
    end;
step(_, _) -> miss.

lt(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A < B;
lt(A, B) when is_binary(A), is_binary(B) -> A < B;
lt(A, B) when ?IS_STR(A), ?IS_STR(B) -> arc_rt_js_string_ffi:text(A) < arc_rt_js_string_ffi:text(B);
lt({js_bigint, A}, {js_bigint, B}) -> A < B;
lt(A, B) -> compared(less, A, B).

le(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A =< B;
le(A, B) when is_binary(A), is_binary(B) -> A =< B;
le(A, B) when ?IS_STR(A), ?IS_STR(B) -> arc_rt_js_string_ffi:text(A) =< arc_rt_js_string_ffi:text(B);
le({js_bigint, A}, {js_bigint, B}) -> A =< B;
le(A, B) -> compared(less_eq, A, B).

gt(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A > B;
gt(A, B) when is_binary(A), is_binary(B) -> A > B;
gt(A, B) when ?IS_STR(A), ?IS_STR(B) -> arc_rt_js_string_ffi:text(A) > arc_rt_js_string_ffi:text(B);
gt({js_bigint, A}, {js_bigint, B}) -> A > B;
gt(A, B) -> compared(greater, A, B).

ge(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A >= B;
ge(A, B) when is_binary(A), is_binary(B) -> A >= B;
ge(A, B) when ?IS_STR(A), ?IS_STR(B) -> arc_rt_js_string_ffi:text(A) >= arc_rt_js_string_ffi:text(B);
ge({js_bigint, A}, {js_bigint, B}) -> A >= B;
ge(A, B) -> compared(greater_eq, A, B).

%% the same of any two values, as 1 or 0
lt_i32(St, A, B) -> decided(St, lt(A, B), less, A, B).

le_i32(St, A, B) -> decided(St, le(A, B), less_eq, A, B).

gt_i32(St, A, B) -> decided(St, gt(A, B), greater, A, B).

ge_i32(St, A, B) -> decided(St, ge(A, B), greater_eq, A, B).

decided(St, true, _, _, _) -> {1, St};
decided(St, false, _, _, _) -> {0, St};
decided(St, miss, Op, A, B) ->
    case arc_rt_to_primitive_ffi:on_dates(St, Op, A, B) of
        true -> {1, St};
        false -> {0, St};
        miss when Op =:= less -> 'arc@rt@ops':lt_i32(St, A, B);
        miss when Op =:= less_eq -> 'arc@rt@ops':le_i32(St, A, B);
        miss when Op =:= greater -> 'arc@rt@ops':gt_i32(St, A, B);
        miss -> 'arc@rt@ops':ge_i32(St, A, B)
    end.

compared(_, A, B) when A =:= js_nan, ?IS_JS_NUMBER(B); B =:= js_nan, ?IS_JS_NUMBER(A) -> false;
compared(Op, A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> binop(Op, rank(A), rank(B));
compared(Op, A, B) -> ?COERCED(Op, A, B).

%% in order, as one of the two is an infinity
rank(js_neg_inf) -> -1;
rank(js_inf) -> 1;
rank(_) -> 0.

strict_eq(js_tdz, _) -> miss;
strict_eq(_, js_tdz) -> miss;
strict_eq(js_nan, _) -> false;
strict_eq(_, js_nan) -> false;
strict_eq(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A == B;
strict_eq({?STR_TAG, A, _, _}, {?STR_TAG, B, _, _}) -> A =:= B;
strict_eq(A, B) -> A =:= B.

strict_neq(js_tdz, _) -> miss;
strict_neq(_, js_tdz) -> miss;
strict_neq(js_nan, _) -> true;
strict_neq(_, js_nan) -> true;
strict_neq(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A /= B;
strict_neq({?STR_TAG, A, _, _}, {?STR_TAG, B, _, _}) -> A =/= B;
strict_neq(A, B) -> A =/= B.

eq(js_tdz, _) -> miss;
eq(_, js_tdz) -> miss;
eq(undefined, B) -> ?IS_NULLISH(B);
eq(null, B) -> ?IS_NULLISH(B);
eq(A, undefined) -> ?IS_NULLISH(A);
eq(A, null) -> ?IS_NULLISH(A);
eq(A, B) when ?IS_HANDLE(B), ?IS_HANDLE(A) -> A =:= B;
eq(Obj, _) when ?IS_HANDLE(Obj) -> miss;
eq(_, Obj) when ?IS_HANDLE(Obj) -> miss;
eq(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A == B;
eq(A, B) when is_binary(A), is_binary(B) -> A =:= B;
eq(A, B) when ?IS_STR(A), ?IS_STR(B) -> strict_eq(A, B);
eq(A, B) when is_boolean(A), is_boolean(B) -> A =:= B;
eq({js_bigint, A}, {js_bigint, B}) -> A =:= B;
eq({?KEY_SYMBOL, A, S}, {?KEY_SYMBOL, B, T}) -> A =:= B andalso S =:= T;
eq(js_nan, _) -> false;
eq(_, js_nan) -> false;
eq(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> A =:= B;
eq(A, B) -> ?COERCED(loose_eq, A, B).

neq(A, B) ->
    case eq(A, B) of
        miss -> miss;
        R -> not R
    end.

binop(Op, A, B) ->
    case Op of
        add -> add(A, B);
        sub -> sub(A, B);
        mul -> mul(A, B);
        'div' -> 'div'(A, B);
        mod -> mod(A, B);
        exp when ?IS_NUM(A), B =:= 2 -> mul(A, A);
        exp when ?IS_NUM(A), ?IS_NUM(B) -> power(A, B);
        bit_and -> bitand(A, B);
        bit_or -> bitor(A, B);
        bit_xor -> bitxor(A, B);
        shift_left -> shl(A, B);
        shift_right -> shr(A, B);
        shift_right_unsigned -> ushr(A, B);
        less -> lt(A, B);
        less_eq -> le(A, B);
        greater -> gt(A, B);
        greater_eq -> ge(A, B);
        strict_eq -> strict_eq(A, B);
        strict_not_eq -> strict_neq(A, B);
        loose_eq -> eq(A, B);
        loose_not_eq -> neq(A, B);
        _ -> miss
    end.

add_general(St, A, B) when ?IS_NUM(A), ?IS_NUM(B) -> {add(A, B), St};
add_general(St, A, B) -> 'arc@rt@ops':add(St, A, B).

sub_general(St, A, B) ->
    case sub(A, B) of
        miss -> 'arc@rt@ops':sub(St, A, B);
        V -> {V, St}
    end.

mul_general(St, A, B) ->
    case mul(A, B) of
        miss -> 'arc@rt@ops':mul(St, A, B);
        V -> {V, St}
    end.

div_general(St, A, B) ->
    case 'div'(A, B) of
        miss -> 'arc@rt@ops':'div'(St, A, B);
        V -> {V, St}
    end.

mod_general(St, A, B) ->
    case mod(A, B) of
        miss -> 'arc@rt@ops':mod(St, A, B);
        V -> {V, St}
    end.

neg_general(St, A) ->
    case neg(A) of
        miss -> 'arc@rt@ops':neg(St, A);
        V -> {V, St}
    end.

%% a float sum only overflows when both terms share the sign of x
fadd(X, Y) ->
    try {j_float, X + Y}
    catch error:badarith -> inf_jsnum(is_negative(X))
    end.

fsub(X, Y) ->
    try {j_float, X - Y}
    catch error:badarith -> inf_jsnum(is_negative(X))
    end.

fmul(X, Y) ->
    try {j_float, X * Y}
    catch error:badarith -> inf_jsnum(is_negative(X) =/= is_negative(Y))
    end.

fdiv(X, Y) ->
    try {j_float, X / Y}
    catch error:badarith -> inf_jsnum(is_negative(X) =/= is_negative(Y))
    end.

is_negative(X) -> X < 0.

inf_jsnum(false) -> j_pos_inf;
inf_jsnum(true) -> j_neg_inf.

pow_total(Base, Exp) ->
    try {j_float, math:pow(Base, Exp)}
    catch error:badarith ->
        case Base < 0.0 of
            false -> j_pos_inf;
            true ->
                T = trunc(Exp),
                if
                    T /= Exp -> j_nan;
                    T rem 2 =:= 0 -> j_pos_inf;
                    true -> j_neg_inf
                end
        end
    end.

fmod_total(A, B) ->
    try {j_float, math:fmod(A, B)}
    catch error:badarith -> j_nan
    end.

eq_i32(undefined, B) -> is_nullish_i32(B);
eq_i32(null, B) -> is_nullish_i32(B);
eq_i32(A, undefined) -> is_nullish_i32(A);
eq_i32(A, null) -> is_nullish_i32(A);
eq_i32(A, B) when ?IS_NUM(A), ?IS_NUM(B) ->
    case A == B of true -> 1; false -> 0 end;
eq_i32(A, B) when ?IS_STR(A), ?IS_STR(B) -> strict_eq_i32(A, B);
eq_i32(A, B) when ?IS_HANDLE(B), ?IS_HANDLE(A) ->
    case A =:= B of true -> 1; false -> 0 end;
eq_i32(A, B) when is_boolean(A), is_boolean(B) ->
    case A =:= B of true -> 1; false -> 0 end;
eq_i32(_, _) -> miss.

is_nullish_i32(V) ->
    case ?IS_NULLISH(V) of true -> 1; false -> 0 end.

strict_eq_i32(A, B) ->
    case arc_rt_val_ffi:strict_eq(A, B) of true -> 1; false -> 0 end.

-compile({inline, [w32/1]}).
w32(I) ->
    case I band 16#FFFFFFFF of
        U when U > 16#7FFFFFFF -> U - 16#100000000;
        U -> U
    end.

int_of(I) when ?IS_INT(I) -> I;
int_of(F) when is_float(F), F < 1.0e15, F > -1.0e15 -> trunc(F);
int_of(F) when is_float(F) -> arc_rt_bigint_ffi:whole(F);
int_of(_) -> 0.
i32(X) -> w32(int_of(X)).
u32(X) -> int_of(X) band 16#FFFFFFFF.

bitand(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    w32(A) band w32(B);
bitand(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> i32(A) band i32(B);
bitand({js_bigint, A}, {js_bigint, B}) -> {js_bigint, A band B};
bitand(A, B) -> ?COERCED(bit_and, A, B).
bitor(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    w32(A) bor w32(B);
bitor(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> i32(A) bor i32(B);
bitor({js_bigint, A}, {js_bigint, B}) -> {js_bigint, A bor B};
bitor(A, B) -> ?COERCED(bit_or, A, B).
bitxor(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    w32(A) bxor w32(B);
bitxor(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> i32(A) bxor i32(B);
bitxor({js_bigint, A}, {js_bigint, B}) -> {js_bigint, A bxor B};
bitxor(A, B) -> ?COERCED(bit_xor, A, B).
shr(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    w32(A) bsr (B band 31);
shr(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> i32(A) bsr (u32(B) band 31);
shr({js_bigint, A}, {js_bigint, B}) -> ?BIG(A bsr B);
shr(A, B) -> ?COERCED(shift_right, A, B).
shl(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    w32(w32(A) bsl (B band 31));
shl(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) ->
    w32(i32(A) bsl (u32(B) band 31));
shl({js_bigint, A}, {js_bigint, B}) -> ?BIG(A bsl B);
shl(A, B) -> ?COERCED(shift_left, A, B).
ushr(A, B) when ?IS_INT(A), ?IS_INT(B) ->
    (A band 16#FFFFFFFF) bsr (B band 31);
ushr(A, B) when ?IS_JS_NUMBER(A), ?IS_JS_NUMBER(B) -> u32(A) bsr (u32(B) band 31);
ushr(A, B) -> ?COERCED(shift_right_unsigned, A, B).
bitnot(A) when ?IS_INT(A) -> bnot w32(A);
bitnot(A) when ?IS_JS_NUMBER(A) -> bnot i32(A);
bitnot({js_bigint, A}) -> {js_bigint, bnot A};
bitnot(A) when ?IS_COERCIBLE(A) ->
    case plus(A) of
        miss -> miss;
        N -> bitnot(N)
    end;
bitnot(_) -> miss.
