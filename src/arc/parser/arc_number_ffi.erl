-module(arc_number_ffi).
-export([parse_float/1, short_decimal/1]).

-define(MOST, 1.7976931348623157e308).

%% What most literals are: digits, perhaps with a point among them, and so few that they
%% and the power of ten below them are both exact as floats. Then one division rounds
%% right. Anything else is none, also a number that starts with a 0
short_decimal(<<"0">>) -> {some, 0.0};
short_decimal(<<"0.", Fraction/binary>>) -> short_fraction(Fraction, 0, 0);
short_decimal(<<".", D, _/binary>> = S) when D >= $0, D =< $9 ->
    <<_, Fraction/binary>> = S,
    short_fraction(Fraction, 0, 0);
short_decimal(<<D, Rest/binary>>) when D >= $1, D =< $9 -> short_digits(Rest, D - $0);
short_decimal(_) -> none.

%% the next digit keeps it below 2^53
-define(IS_SHORT(N), N < 900719925474099).

short_digits(<<D, Rest/binary>>, N) when D >= $0, D =< $9, ?IS_SHORT(N) ->
    short_digits(Rest, N * 10 + D - $0);
short_digits(<<".", Fraction/binary>>, N) -> short_fraction(Fraction, N, 0);
short_digits(<<>>, N) -> {some, float(N)};
short_digits(_, _) -> none.

short_fraction(<<D, Rest/binary>>, N, Places) when D >= $0, D =< $9, ?IS_SHORT(N), Places < 22 ->
    short_fraction(Rest, N * 10 + D - $0, Places + 1);
short_fraction(<<>>, N, Places) -> {some, N / power_of_ten(Places)};
short_fraction(_, _, _) -> none.

power_of_ten(Places) ->
    element(Places + 1, {1.0, 1.0e1, 1.0e2, 1.0e3, 1.0e4, 1.0e5, 1.0e6, 1.0e7, 1.0e8, 1.0e9,
                         1.0e10, 1.0e11, 1.0e12, 1.0e13, 1.0e14, 1.0e15, 1.0e16, 1.0e17,
                         1.0e18, 1.0e19, 1.0e20, 1.0e21, 1.0e22}).

parse_float(S) ->
    Norm = normalize(S),
    case try_binary_to_float(Norm) of
        {ok, F} -> {ok, F};
        %% badarg on valid float syntax can only be overflow
        error ->
            case is_float_syntax(Norm) of
                true -> {error, out_of_range};
                false -> {error, invalid}
            end
    end.

try_binary_to_float(S) ->
    try erlang:binary_to_float(S) of
        %% an infinite one, which the browser playground's vm gives in place of badarg
        F when F > ?MOST; F < -?MOST -> error;
        F -> {ok, F}
    catch
        error:badarg -> error
    end.

%% pad ".5" "1." "1e10" into the shape binary_to_float accepts
normalize(S) ->
    {Mantissa, Exponent} = split_exponent(S),
    {Sign, Digits} = take_sign(Mantissa),
    <<Sign/binary, (pad_mantissa(Digits))/binary, Exponent/binary>>.

split_exponent(S) ->
    case exponent_at(S, 0) of
        none -> {S, <<>>};
        Pos ->
            <<Mantissa:Pos/binary, Exponent/binary>> = S,
            {Mantissa, Exponent}
    end.

exponent_at(<<E, _/binary>>, Pos) when E =:= $e; E =:= $E -> Pos;
exponent_at(<<_, Rest/binary>>, Pos) -> exponent_at(Rest, Pos + 1);
exponent_at(<<>>, _) -> none.

take_sign(<<C, Rest/binary>>) when C =:= $+; C =:= $- -> {<<C>>, Rest};
take_sign(S) -> {<<>>, S}.

pad_mantissa(<<>>) ->
    <<>>;
pad_mantissa(<<".", _/binary>> = M) ->
    pad_mantissa(<<"0", M/binary>>);
pad_mantissa(M) ->
    case has_point(M) of
        false -> <<M/binary, ".0">>;
        true ->
            case binary:last(M) of
                $. -> <<M/binary, "0">>;
                _ -> M
            end
    end.

has_point(<<".", _/binary>>) -> true;
has_point(<<_, Rest/binary>>) -> has_point(Rest);
has_point(<<>>) -> false.

is_float_syntax(S0) ->
    S1 = skip_sign(S0),
    case take_digits(S1) of
        {true, <<".", S2/binary>>} ->
            case take_digits(S2) of
                {true, <<>>} -> true;
                {true, <<E, S3/binary>>} when E =:= $e; E =:= $E ->
                    case take_digits(skip_sign(S3)) of
                        {true, <<>>} -> true;
                        _ -> false
                    end;
                _ -> false
            end;
        _ -> false
    end.

skip_sign(<<C, Rest/binary>>) when C =:= $+; C =:= $- -> Rest;
skip_sign(S) -> S.

take_digits(S) -> take_digits(S, false).
take_digits(<<D, Rest/binary>>, _) when D >= $0, D =< $9 ->
    take_digits(Rest, true);
take_digits(S, Seen) ->
    {Seen, S}.
