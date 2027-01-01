-module(arc_rt_number_ffi).
-export([
    kernel/3,
    bigint_kernel/3,
    format_to_fixed/2,
    format_to_exponential/2,
    format_to_exponential_auto/1,
    format_to_precision/2,
    format_float_radix/2,
    format_int_radix/2
]).

-include("../arc_rt_layout.hrl").

%% what functions of numbers answer where that runs no code and can't throw, or miss
kernel(global_parse_int, _, [V]) -> parse_int(V, 0);
kernel(global_parse_int, _, [V, undefined | _]) -> parse_int(V, 0);
kernel(global_parse_int, _, [V, Radix | _]) when ?IS_INT(Radix), Radix >= 0, Radix =< 36 ->
    parse_int(V, Radix);
kernel(global_parse_float, _, [V | _]) -> parse_float(V);
kernel(global_is_na_n, _, [V | _]) ->
    case arc_rt_ops_ffi:plus(V) of
        miss -> miss;
        N -> N =:= js_nan
    end;
kernel(global_is_finite, _, [V | _]) ->
    case arc_rt_ops_ffi:plus(V) of
        miss -> miss;
        N -> ?IS_NUM(N)
    end;
kernel(number_is_na_n, _, [V | _]) -> V =:= js_nan;
kernel(number_is_finite, _, [V | _]) -> ?IS_NUM(V);
kernel(number_is_integer, _, [V | _]) -> is_whole(V);
kernel(number_is_safe_integer, _, [V | _]) ->
    is_whole(V) andalso V >= -?MAX_SAFE_INT andalso V =< ?MAX_SAFE_INT;
kernel(number_prototype_to_string, N, [Radix])
  when ?IS_INT(N), ?IS_INT(Radix), Radix >= 2, Radix =< 36 ->
    format_int_radix(N, Radix);
kernel(number_prototype_to_fixed, N, [Digits])
  when ?IS_NUM(N), N > -1.0e21, N < 1.0e21,
       ?IS_INT(Digits), Digits >= 0, Digits =< 100 ->
    format_to_fixed(float(N), Digits);
kernel(number_prototype_to_precision, N, [Digits])
  when ?IS_NUM(N), ?IS_INT(Digits), Digits >= 1, Digits =< 100 ->
    format_to_precision(float(N), Digits);
kernel(number_prototype_to_exponential, N, [Digits])
  when ?IS_NUM(N), ?IS_INT(Digits), Digits >= 0, Digits =< 100 ->
    format_to_exponential(float(N), Digits);
kernel(_, _, _) -> miss.

%% the same for functions of bigints
-define(FEW_BITS(Bits), (?IS_INT(Bits) andalso Bits > 0 andalso Bits =< 128)).
bigint_kernel(big_int_as_uint_n, _, [Bits, {js_bigint, N} | _]) when ?FEW_BITS(Bits) ->
    {js_bigint, N band ((1 bsl Bits) - 1)};
bigint_kernel(big_int_as_int_n, _, [Bits, {js_bigint, N} | _]) when ?FEW_BITS(Bits) ->
    case N band ((1 bsl Bits) - 1) of
        Low when Low bsr (Bits - 1) =:= 1 -> {js_bigint, Low - (1 bsl Bits)};
        Low -> {js_bigint, Low}
    end;
bigint_kernel(big_int_global, _, [V | _]) when ?IS_INT(V) -> {js_bigint, V};
bigint_kernel(big_int_global, _, [{js_bigint, _} = V | _]) -> V;
bigint_kernel(big_int_prototype_to_string, {js_bigint, N}, []) -> integer_to_binary(N);
bigint_kernel(_, _, _) -> miss.

is_whole(V) when ?IS_INT(V) -> true;
is_whole(V) when is_float(V) -> V > ?MAX_SAFE_INT orelse V < -?MAX_SAFE_INT orelse trunc(V) == V;
is_whole(_) -> false.

parse_int(V, Radix) when is_binary(V) -> arc_rt_number_text_ffi:leading_int(V, Radix);
parse_int({?STR_TAG, S, _, _}, Radix) -> arc_rt_number_text_ffi:leading_int(S, Radix);
parse_int(V, Radix) when ?IS_INT(V), (Radix =:= 0 orelse Radix =:= 10) -> V;
%% where the text has no exponent and the answer isn't -0
parse_int(V, Radix)
  when is_float(V), V > -1.0e15, V < 1.0e15, (V >= 1.0e-6 orelse V =< -1.0),
       (Radix =:= 0 orelse Radix =:= 10) ->
    trunc(V);
parse_int(_, _) -> miss.

parse_float(V) when is_binary(V) -> arc_rt_number_text_ffi:leading_float(V);
parse_float({?STR_TAG, S, _, _}) -> arc_rt_number_text_ffi:leading_float(S);
parse_float(V) when ?IS_NUM(V), V /= 0 -> V;
parse_float(V) when ?IS_NUM(V) -> 0;
parse_float(_) -> miss.

format_int_radix(I, Base) ->
    list_to_binary(lower(integer_to_list(I, Base))).

lower(S) -> [case C >= $A andalso C =< $Z of true -> C + 32; false -> C end || C <- S].

%% §21.1.3.3, caller ensures |x| < 1e21 and 0..100 digits
format_to_fixed(X, Digits) ->
    with_abs(X, fun(A) -> list_to_binary(decimals_exact(A, Digits)) end).

format_to_exponential(X, FractionDigits) ->
    with_abs(X, fun(A) -> exponential_pos(A, FractionDigits) end).

format_to_exponential_auto(X) ->
    with_abs(X, fun exponential_auto_pos/1).

format_to_precision(X, Precision) ->
    with_abs(X, fun(A) -> precision_pos(A, Precision) end).

%% -0 formats unsigned; fmt always sees positive or +0.0
with_abs(X, Fmt) ->
    case X < 0.0 of
        true -> <<"-", (Fmt(-X))/binary>>;
        false when X == 0.0 -> Fmt(0.0);
        false -> Fmt(X)
    end.

exponential_pos(X, F) when X == 0.0 ->
    format_exponential(lists:duplicate(F + 1, $0), 0);
exponential_pos(X, F) ->
    {Digits, E} = significant_exact(X, F + 1),
    format_exponential(Digits, E).

exponential_auto_pos(X) when X == 0.0 ->
    <<"0e+0">>;
exponential_auto_pos(X) ->
    {Digits, E} = arc_rt_float_ffi:shortest_digits(X),
    format_exponential(Digits, E).

precision_pos(X, P) when X == 0.0 ->
    format_precision(lists:duplicate(P, $0), 0, P);
precision_pos(X, P) ->
    {Digits, E} = significant_exact(X, P),
    format_precision(Digits, E, P).

%% §21.1.3.5 steps 10-12, e is of the rounded digits
format_precision(Digits, E, P) when E < -6; E >= P ->
    format_exponential(Digits, E);
format_precision(Digits, E, P) when E =:= P - 1 ->
    list_to_binary(Digits);
format_precision(Digits, E, _P) when E >= 0 ->
    {I, F} = lists:split(E + 1, Digits),
    list_to_binary(I ++ "." ++ F);
format_precision(Digits, E, _P) ->
    list_to_binary("0." ++ lists:duplicate(-(E + 1), $0) ++ Digits).

format_exponential([D | Rest], E) ->
    Frac = case Rest of
        [] -> "";
        _ -> [$. | Rest]
    end,
    Sign = case E < 0 of
        true -> $-;
        false -> $+
    end,
    list_to_binary([D, Frac, $e, Sign, integer_to_list(abs(E))]).

%% first p significant digits, rounded once half away from zero
significant_exact(X, P) ->
    Sci = arc_rt_float_ffi:scientific(X, min(249, P + 30)),
    {Mantissa, E0} = arc_rt_float_ffi:split_exponent(Sci),
    {IntPart, FracPart} = arc_rt_float_ffi:split_dot(Mantissa),
    {Keep, Rest} = lists:split(P, IntPart ++ FracPart),
    RoundUp = case Rest of [C | _] when C >= $5 -> true; _ -> false end,
    Rounded = case RoundUp of
        true -> integer_to_list(list_to_integer(Keep) + 1);
        false -> Keep
    end,
    case length(Rounded) > P of
        true -> {lists:sublist(Rounded, P), E0 + 1};
        false -> {Rounded, E0}
    end.

%% exact: n = round-half-up(m * 2^e * 10^d) in integers
decimals_exact(X, D) ->
    <<_:1, BE:11, F:52>> = <<X/float>>,
    {M, E} = case BE of
        0 -> {F, -1074};
        _ -> {F + (1 bsl 52), BE - 1075}
    end,
    P = pow10(D, 1),
    N = if E >= 0 -> (M bsl E) * P;
           %% under a quarter of the last digit. the shift would be past what the
           %% playground's vm holds
           E < -54 - 4 * D -> 0;
           true -> (M * P + (1 bsl (-E - 1))) bsr -E
    end,
    S = integer_to_list(N),
    case D of
        0 -> S;
        _ ->
            Padded = lists:duplicate(max(0, D + 1 - length(S)), $0) ++ S,
            {I2, F2} = lists:split(length(Padded) - D, Padded),
            I2 ++ "." ++ F2
    end.

pow10(0, Acc) -> Acc;
pow10(D, Acc) -> pow10(D - 1, Acc * 10).

format_float_radix(F, Base) ->
    with_abs(F, fun(A) -> radix_pos(A, Base) end).

radix_pos(A, Base) ->
    try trunc(A) of
        Int -> radix_pos(A, Int, Base)
    catch
        %% too large for atomvm. Zeros for the digits beyond what a float holds, like V8
        error:overflow -> list_to_binary(radix_huge(A, Base, []))
    end.

radix_pos(A, Int, Base) ->
    Frac = A - float(Int),
    {FracDigits, Carry} =
        case Frac > 0.0 of
            false -> {[], false};
            true ->
                %% half a ulp: past this digits stop distinguishing a
                Delta = max(0.5 * (next_double(A) - A), next_double(0.0)),
                case Frac >= Delta of
                    false -> {[], false};
                    true -> radix_fraction_digits(Frac, Delta, Base, [])
                end
        end,
    IntPart = case Carry of true -> Int + 1; false -> Int end,
    IntStr = lower(integer_to_list(IntPart, Base)),
    FracStr = case FracDigits of
        [] -> "";
        Ds -> [$. | [radix_digit(D) || D <- Ds]]
    end,
    list_to_binary(IntStr ++ FracStr).

radix_huge(A, Base, Zeros) when A > ?MAX_SAFE_INT -> radix_huge(A / Base, Base, [$0 | Zeros]);
radix_huge(A, Base, Zeros) -> lower(integer_to_list(trunc(A), Base)) ++ Zeros.

radix_fraction_digits(Frac, Delta, Base, Acc) ->
    BaseF = float(Base),
    Scaled = Frac * BaseF,
    Delta1 = Delta * BaseF,
    D = trunc(Scaled),
    Frac1 = Scaled - float(D),
    Acc1 = [D | Acc],
    RoundUp = (Frac1 > 0.5) orelse (Frac1 == 0.5 andalso (D band 1) =:= 1),
    case RoundUp andalso Frac1 + Delta1 > 1.0 of
        true -> propagate_carry(Acc1, Base);
        false ->
            case Frac1 >= Delta1 of
                true -> radix_fraction_digits(Frac1, Delta1, Base, Acc1);
                false -> {lists:reverse(Acc1), false}
            end
    end.

propagate_carry([], _Base) -> {[], true};
propagate_carry([D | Rest], Base) when D + 1 =:= Base ->
    propagate_carry(Rest, Base);
propagate_carry([D | Rest], _Base) ->
    {lists:reverse([D + 1 | Rest]), false}.

next_double(X) ->
    <<Bits:64>> = <<X/float>>,
    <<Y/float>> = <<(Bits + 1):64>>,
    Y.

radix_digit(D) when D < 10 -> $0 + D;
radix_digit(D) -> $a + D - 10.
