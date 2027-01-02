%% WebAssembly's numbers and what it does to them.
%%
%% An i32 is an integer without a sign, and an i64 one with a sign, as most of them
%% are near 0 and then Erlang needs no memory for them. Floats are Erlang's, and what
%% those can't be is an atom: inf, neg_inf or nan. A nan with other bits than the
%% usual ones is {nan, Bits}, with the 32 or 64 of its type
-module(spark_wasm_numbers_ffi).
-export([integer/1, null/0, wrapped_64/1, from_js_number/1, to_js_number/1, f32_from_bits/1, f64_from_bits/1, f32_bits/1, f64_bits/1,
         unary/2, binary/3, compare/3, round_f32/1]).

-include("spark_wasm.hrl").

integer(Value) -> Value.

null() -> ?NULL.

wrapped_64(Value) -> ?SIGNED64(Value band ?MASK64).

from_js_number({j_float, Value}) -> Value;
from_js_number({j_int, Value}) -> float(Value);
from_js_number(j_nan) -> nan;
from_js_number(j_pos_inf) -> inf;
from_js_number(j_neg_inf) -> neg_inf.

to_js_number(Value) when is_float(Value) -> {j_float, Value};
to_js_number(inf) -> j_pos_inf;
to_js_number(neg_inf) -> j_neg_inf;
to_js_number(nan) -> j_nan;
to_js_number({nan, _}) -> j_nan.

f32_from_bits(Bits) ->
    case <<Bits:32>> of
        <<Value:32/float>> -> Value;
        _ -> special(Bits, 16#7F800000, 16#FF800000, 16#7FC00000)
    end.

f64_from_bits(Bits) ->
    case <<Bits:64>> of
        <<Value/float>> -> Value;
        _ -> special(Bits band ?MASK64, 16#7FF0000000000000, 16#FFF0000000000000,
                     16#7FF8000000000000)
    end.

special(Inf, Inf, _, _) -> inf;
special(NegInf, _, NegInf, _) -> neg_inf;
special(Nan, _, _, Nan) -> nan;
special(Bits, _, _, _) -> {nan, Bits}.

f32_bits(Value) when is_float(Value) -> <<Bits:32>> = <<Value:32/float>>, Bits;
f32_bits(inf) -> 16#7F800000;
f32_bits(neg_inf) -> 16#FF800000;
f32_bits(nan) -> 16#7FC00000;
f32_bits({nan, Bits}) -> Bits.

f64_bits(Value) when is_float(Value) -> <<Bits:64>> = <<Value/float>>, Bits;
f64_bits(inf) -> 16#7FF0000000000000;
f64_bits(neg_inf) -> 16#FFF0000000000000;
f64_bits(nan) -> 16#7FF8000000000000;
f64_bits({nan, Bits}) -> Bits.

%% the nearest f32
round_f32(Value) when is_float(Value), abs(Value) < 3.4028235677973366e38 ->
    <<Rounded:32/float>> = <<Value:32/float>>,
    Rounded;
round_f32(Value) when is_float(Value) ->
    case Value > 0.0 of true -> inf; false -> neg_inf end;
round_f32({nan, _}) -> nan;
round_f32(Value) -> Value.

%% --- instructions with one operand

unary(i32_eqz, A) -> ?BOOL(A =:= 0);
unary(i64_eqz, A) -> ?BOOL(A =:= 0);
unary(i32_clz, A) -> leading(A, 32);
unary(i64_clz, A) -> leading(A band ?MASK64, 64);
unary(i32_ctz, 0) -> 32;
unary(i32_ctz, A) -> trailing(A, 0);
unary(i64_ctz, 0) -> 64;
unary(i64_ctz, A) -> trailing(A band ?MASK64, 0);
unary(i32_popcnt, A) -> ones(A);
unary(i64_popcnt, A) -> ones(A band ?MASK32) + ones((A bsr 32) band ?MASK32);
unary(i32_wrap_i64, A) -> A band ?MASK32;
unary(i64_extend_i32_s, A) -> ?SIGNED32(A);
unary(i64_extend_i32_u, A) -> A;
unary(i32_extend8_s, A) -> ?SIGNED8(A band 16#FF) band ?MASK32;
unary(i32_extend16_s, A) -> ?SIGNED16(A band 16#FFFF) band ?MASK32;
unary(i64_extend8_s, A) -> ?SIGNED8(A band 16#FF);
unary(i64_extend16_s, A) -> ?SIGNED16(A band 16#FFFF);
unary(i64_extend32_s, A) -> ?SIGNED32(A band ?MASK32);
unary(address64, A) -> A band ?MASK64;
unary(ref_is_null, A) -> ?BOOL(A =:= ?NULL);

unary(f32_abs, A) -> positive(A, 16#7FFFFFFF);
unary(f64_abs, A) -> positive(A, 16#7FFFFFFFFFFFFFFF);
unary(f32_neg, A) -> negated(A, 16#7FC00000, 16#80000000);
unary(f64_neg, A) -> negated(A, 16#7FF8000000000000, 16#8000000000000000);
unary(f_ceil, A) -> whole(A, fun math:ceil/1);
unary(f_floor, A) -> whole(A, fun math:floor/1);
unary(f_trunc, A) -> whole(A, fun truncated/1);
unary(f_nearest, A) -> whole(A, fun nearest/1);
unary(f32_sqrt, A) -> round_f32(root(A));
unary(f64_sqrt, A) -> root(A);

unary(f32_convert_i32_s, A) -> round_f32(float(?SIGNED32(A)));
unary(f32_convert_i32_u, A) -> round_f32(float(A));
unary(f32_convert_i64_s, A) -> integer_to_f32(A);
unary(f32_convert_i64_u, A) -> integer_to_f32(A band ?MASK64);
unary(f64_convert_i32_s, A) -> float(?SIGNED32(A));
unary(f64_convert_i32_u, A) -> float(A);
unary(f64_convert_i64_s, A) -> integer_to_f64(A);
unary(f64_convert_i64_u, A) -> integer_to_f64(A band ?MASK64);
unary(f32_demote_f64, A) -> round_f32(A);
unary(f64_promote_f32, {nan, _}) -> nan;
unary(f64_promote_f32, A) -> A;
unary(i32_reinterpret_f32, A) -> f32_bits(A);
unary(i64_reinterpret_f64, A) -> ?SIGNED64(f64_bits(A));
unary(f32_reinterpret_i32, A) -> f32_from_bits(A);
unary(f64_reinterpret_i64, A) -> f64_from_bits(A band ?MASK64);

unary(i32_trunc_s, A) -> cut(A, -16#80000000, 16#7FFFFFFF) band ?MASK32;
unary(i32_trunc_u, A) -> cut(A, 0, ?MASK32);
unary(i64_trunc_s, A) -> cut(A, -16#8000000000000000, 16#7FFFFFFFFFFFFFFF);
unary(i64_trunc_u, A) -> ?SIGNED64(cut(A, 0, ?MASK64));
unary(i32_trunc_sat_s, A) -> clamped(A, -16#80000000, 16#7FFFFFFF) band ?MASK32;
unary(i32_trunc_sat_u, A) -> clamped(A, 0, ?MASK32);
unary(i64_trunc_sat_s, A) -> clamped(A, -16#8000000000000000, 16#7FFFFFFFFFFFFFFF);
unary(i64_trunc_sat_u, A) -> ?SIGNED64(clamped(A, 0, ?MASK64));
unary(ref_as_non_null, ?NULL) -> throw({trap, null_reference});
unary(ref_as_non_null, A) -> A;
unary(ref_i31, A) -> ((A band 16#7FFFFFFF) bxor 16#40000000) - 16#40000000;
unary(i31_get_s, ?NULL) -> throw({trap, null_reference});
unary(i31_get_s, A) -> A band ?MASK32;
unary(i31_get_u, ?NULL) -> throw({trap, null_reference});
unary(i31_get_u, A) -> A band 16#7FFFFFFF;
unary(any_convert_extern, A) -> spark_wasm_objects_ffi:of_any(A).

leading(0, Bits) -> Bits;
leading(A, Bits) -> leading_from(A, Bits, 32).

leading_from(1, Left, 0) -> Left - 1;
leading_from(A, Left, 0) -> leading_from(A bsr 1, Left - 1, 0);
leading_from(A, Left, By) when A >= (1 bsl By) -> leading_from(A bsr By, Left - By, By);
leading_from(A, Left, By) -> leading_from(A, Left, By bsr 1).

trailing(A, N) when A band 16#FFFF =:= 0 -> trailing(A bsr 16, N + 16);
trailing(A, N) when A band 16#FF =:= 0 -> trailing(A bsr 8, N + 8);
trailing(A, N) when A band 1 =:= 0 -> trailing(A bsr 1, N + 1);
trailing(_, N) -> N.

ones(A) ->
    B = A - ((A bsr 1) band 16#55555555),
    C = (B band 16#33333333) + ((B bsr 2) band 16#33333333),
    (((C + (C bsr 4)) band 16#0F0F0F0F) * 16#01010101 band ?MASK32) bsr 24.

positive(A, _) when is_float(A) -> abs(A);
positive(neg_inf, _) -> inf;
positive({nan, Bits}, Mask) -> usual_nan(Bits band Mask, Mask);
positive(A, _) -> A.

usual_nan(16#7FC00000, 16#7FFFFFFF) -> nan;
usual_nan(16#7FF8000000000000, 16#7FFFFFFFFFFFFFFF) -> nan;
usual_nan(Bits, _) -> {nan, Bits}.

negated(A, _, _) when is_float(A) -> -A;
negated(inf, _, _) -> neg_inf;
negated(neg_inf, _, _) -> inf;
negated(nan, Nan, Sign) -> {nan, Nan bor Sign};
negated({nan, Bits}, Nan, Sign) ->
    case Bits bxor Sign of
        Nan -> nan;
        Other -> {nan, Other}
    end.

whole(A, Round) when is_float(A) -> Round(A);
whole({nan, _}, _) -> nan;
whole(A, _) -> A.

truncated(A) when A < 0.0 -> math:ceil(A);
truncated(A) -> math:floor(A).

%% halves go to the even one
nearest(A) ->
    Low = math:floor(A),
    Rounded = case A - Low of
        Part when Part < 0.5 -> Low;
        Part when Part > 0.5 -> Low + 1.0;
        _ ->
            case math:fmod(Low, 2.0) == 0.0 of
                true -> Low;
                false -> Low + 1.0
            end
    end,
    %% -0.5 gives -0.0
    case Rounded == 0.0 andalso is_negative(A) of
        true -> -0.0;
        false -> Rounded
    end.

is_negative(A) -> <<Sign:1, _:63>> = <<A/float>>, Sign =:= 1.

root(A) when is_float(A), A >= 0.0 -> math:sqrt(A);
root(inf) -> inf;
root(_) -> nan.

%% erlang's own rounds a big integer toward 0
integer_to_f64(A) when abs(A) < 16#20000000000000 -> float(A);
integer_to_f64(A) when A < 0 -> -scaled(-A, 53);
integer_to_f64(A) -> scaled(A, 53).

integer_to_f32(A) when abs(A) < 16#20000000000000 -> round_f32(float(A));
integer_to_f32(A) when A < 0 -> -scaled(-A, 24);
integer_to_f32(A) -> scaled(A, 24).

%% to so many bits, with halves going to the even one
scaled(A, Bits) ->
    Shift = 64 - leading(A, 64) - Bits,
    Kept = A bsr Shift,
    Left = A band ((1 bsl Shift) - 1),
    Half = 1 bsl (Shift - 1),
    Up = Left > Half orelse (Left =:= Half andalso Kept band 1 =:= 1),
    float((Kept + ?BOOL(Up)) bsl Shift).

cut(A, Low, High) when is_float(A) ->
    case trunc(A) of
        Whole when Whole >= Low, Whole =< High -> Whole;
        _ -> throw({trap, float_unrepresentable})
    end;
cut(_, _, _) -> throw({trap, float_unrepresentable}).

clamped(A, Low, High) when is_float(A) -> min(High, max(Low, trunc(A)));
clamped(inf, _, High) -> High;
clamped(neg_inf, Low, _) -> Low;
clamped(_, _, _) -> 0.

%% --- instructions with two

binary(i32_add, A, B) -> (A + B) band ?MASK32;
binary(i32_sub, A, B) -> (A - B) band ?MASK32;
binary(i32_mul, A, B) -> (A * B) band ?MASK32;
binary(i32_and, A, B) -> A band B;
binary(i32_or, A, B) -> A bor B;
binary(i32_xor, A, B) -> A bxor B;
binary(i32_shl, A, B) -> (A bsl (B band 31)) band ?MASK32;
binary(i32_shr_u, A, B) -> A bsr (B band 31);
binary(i32_shr_s, A, B) -> (?SIGNED32(A) bsr (B band 31)) band ?MASK32;
binary(i32_rotl, A, B) ->
    N = B band 31,
    ((A bsl N) bor (A bsr (32 - N))) band ?MASK32;
binary(i32_rotr, A, B) ->
    N = B band 31,
    ((A bsr N) bor (A bsl (32 - N))) band ?MASK32;
binary(i32_div_s, _, 0) -> throw({trap, divide_by_zero});
binary(i32_div_s, 16#80000000, ?MASK32) -> throw({trap, divide_unrepresentable});
binary(i32_div_s, A, B) -> (?SIGNED32(A) div ?SIGNED32(B)) band ?MASK32;
binary(i32_div_u, _, 0) -> throw({trap, divide_by_zero});
binary(i32_div_u, A, B) -> A div B;
binary(i32_rem_s, _, 0) -> throw({trap, remainder_by_zero});
binary(i32_rem_s, A, B) -> (?SIGNED32(A) rem ?SIGNED32(B)) band ?MASK32;
binary(i32_rem_u, _, 0) -> throw({trap, remainder_by_zero});
binary(i32_rem_u, A, B) -> A rem B;

binary(i64_add, A, B) -> wrapped(A + B);
binary(i64_sub, A, B) -> wrapped(A - B);
binary(i64_mul, A, B) -> wrapped(A * B);
binary(i64_and, A, B) -> A band B;
binary(i64_or, A, B) -> A bor B;
binary(i64_xor, A, B) -> A bxor B;
binary(i64_shl, A, B) -> wrapped(A bsl (B band 63));
binary(i64_shr_s, A, B) -> A bsr (B band 63);
binary(i64_shr_u, A, B) when A >= 0 -> A bsr (B band 63);
binary(i64_shr_u, A, B) -> wrapped((A band ?MASK64) bsr (B band 63));
binary(i64_rotl, A, B) -> rotated(A band ?MASK64, B band 63);
binary(i64_rotr, A, B) -> rotated(A band ?MASK64, (64 - (B band 63)) band 63);
binary(i64_div_s, _, 0) -> throw({trap, divide_by_zero});
binary(i64_div_s, -16#8000000000000000, -1) -> throw({trap, divide_unrepresentable});
binary(i64_div_s, A, B) -> A div B;
binary(i64_div_u, _, 0) -> throw({trap, divide_by_zero});
binary(i64_div_u, A, B) -> wrapped((A band ?MASK64) div (B band ?MASK64));
binary(i64_rem_s, _, 0) -> throw({trap, remainder_by_zero});
binary(i64_rem_s, A, B) -> A rem B;
binary(i64_rem_u, _, 0) -> throw({trap, remainder_by_zero});
binary(i64_rem_u, A, B) -> wrapped((A band ?MASK64) rem (B band ?MASK64));

binary(f64_add, A, B) -> added(A, B);
binary(f64_sub, A, B) -> subtracted(A, B);
binary(f64_mul, A, B) -> multiplied(A, B);
binary(f64_div, A, B) -> divided(A, B);
binary(f32_add, A, B) -> round_f32(added(A, B));
binary(f32_sub, A, B) -> round_f32(subtracted(A, B));
binary(f32_mul, A, B) -> round_f32(multiplied(A, B));
binary(f32_div, A, B) -> round_f32(divided(A, B));
binary(f_min, A, B) -> least(A, B);
binary(f_max, A, B) -> most(A, B);
binary(f32_copysign, A, B) ->
    f32_from_bits((f32_bits(A) band 16#7FFFFFFF) bor (f32_bits(B) band 16#80000000));
binary(f64_copysign, A, B) ->
    f64_from_bits((f64_bits(A) band 16#7FFFFFFFFFFFFFFF)
                  bor (f64_bits(B) band 16#8000000000000000));
binary(Op, A, B) -> ?BOOL(compare(Op, A, B)).

wrapped(A) -> ?SIGNED64(A band ?MASK64).

rotated(A, 0) -> ?SIGNED64(A);
rotated(A, N) -> wrapped((A bsl N) bor (A bsr (64 - N))).

%% erlang raises an error where the answer is too big
-define(SAFELY(Value, Otherwise), try Value catch error:badarith -> Otherwise end).

added(A, B) when is_float(A), is_float(B) -> ?SAFELY(A + B, infinite(A));
added(A, B) when is_float(B) -> plain(A);
added(A, B) when is_float(A) -> plain(B);
added(A, A) when A =:= inf; A =:= neg_inf -> A;
added(_, _) -> nan.

subtracted(A, B) when is_float(A), is_float(B) -> ?SAFELY(A - B, infinite(A));
subtracted(A, B) -> added(A, opposite(B)).

multiplied(A, B) when is_float(A), is_float(B) ->
    ?SAFELY(A * B, signed_inf(A, B));
multiplied(A, B) ->
    case is_nan(A) orelse is_nan(B) orelse is_zero(A) orelse is_zero(B) of
        true -> nan;
        false -> signed_inf(A, B)
    end.

divided(A, B) when is_float(A), is_float(B), B /= 0.0 -> ?SAFELY(A / B, signed_inf(A, B));
divided(A, B) when is_float(A), is_float(B) ->
    case A == 0.0 of true -> nan; false -> signed_inf(A, B) end;
divided(A, B) when is_float(B) ->
    case is_nan(A) of true -> nan; false -> signed_inf(A, B) end;
divided(A, B) when is_float(A) ->
    case is_nan(B) of
        true -> nan;
        false -> case has_sign(A) =:= has_sign(B) of true -> 0.0; false -> -0.0 end
    end;
divided(_, _) -> nan.

plain({nan, _}) -> nan;
plain(A) -> A.

opposite(A) when is_float(A) -> -A;
opposite(inf) -> neg_inf;
opposite(neg_inf) -> inf;
opposite(_) -> nan.

infinite(A) -> case A > 0.0 of true -> inf; false -> neg_inf end.

signed_inf(A, B) ->
    case has_sign(A) =:= has_sign(B) of true -> inf; false -> neg_inf end.

has_sign(A) when is_float(A) -> is_negative(A);
has_sign(A) -> A =:= neg_inf.

is_nan(nan) -> true;
is_nan({nan, _}) -> true;
is_nan(_) -> false.

is_zero(A) -> is_float(A) andalso A == 0.0.

least(A, B) when is_float(A), is_float(B) ->
    if
        A < B -> A;
        B < A -> B;
        true -> case is_negative(A) of true -> A; false -> B end
    end;
least(A, B) ->
    case is_nan(A) orelse is_nan(B) of
        true -> nan;
        false when A =:= inf -> B;
        false when B =:= inf -> A;
        false -> neg_inf
    end.

most(A, B) -> opposite(least(opposite(A), opposite(B))).

%% --- comparisons, which an if wants as a boolean

compare(i32_eq, A, B) -> A =:= B;
compare(i32_ne, A, B) -> A =/= B;
compare(i32_lt_u, A, B) -> A < B;
compare(i32_gt_u, A, B) -> A > B;
compare(i32_le_u, A, B) -> A =< B;
compare(i32_ge_u, A, B) -> A >= B;
compare(i32_lt_s, A, B) -> ?FLIPPED32(A) < ?FLIPPED32(B);
compare(i32_gt_s, A, B) -> ?FLIPPED32(A) > ?FLIPPED32(B);
compare(i32_le_s, A, B) -> ?FLIPPED32(A) =< ?FLIPPED32(B);
compare(i32_ge_s, A, B) -> ?FLIPPED32(A) >= ?FLIPPED32(B);
compare(i64_eq, A, B) -> A =:= B;
compare(i64_ne, A, B) -> A =/= B;
compare(i64_lt_s, A, B) -> A < B;
compare(i64_gt_s, A, B) -> A > B;
compare(i64_le_s, A, B) -> A =< B;
compare(i64_ge_s, A, B) -> A >= B;
compare(i64_lt_u, A, B) -> A band ?MASK64 < B band ?MASK64;
compare(i64_gt_u, A, B) -> A band ?MASK64 > B band ?MASK64;
compare(i64_le_u, A, B) -> A band ?MASK64 =< B band ?MASK64;
compare(i64_ge_u, A, B) -> A band ?MASK64 >= B band ?MASK64;
compare(Op, A, B) when is_float(A), is_float(B) ->
    case Op of
        f_eq -> A == B;
        f_ne -> A /= B;
        f_lt -> A < B;
        f_gt -> A > B;
        f_le -> A =< B;
        f_ge -> A >= B
    end;
compare(Op, A, B) ->
    case is_nan(A) orelse is_nan(B) of
        true -> Op =:= f_ne;
        false -> compare(Op, finite(A), finite(B))
    end.

%% near enough to compare with anything but one that is that big itself
finite(inf) -> 1.0;
finite(neg_inf) -> -1.0;
finite(A) when is_float(A) -> 0.0.
