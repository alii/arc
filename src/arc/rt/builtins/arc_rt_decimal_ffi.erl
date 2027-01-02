%% a number as its decimal digits, with no zero at either end, and the place of
%% the point among them: intl_format's Decimal
-module(arc_rt_decimal_ffi).
-export([parse/1, trim/2]).

%% Text is digits with at most a point and an exponent
parse(Text) -> parse(Text, Text, 0, none).

parse(<<$., Rest/binary>>, Text, I, none) -> parse(Rest, Text, I + 1, I);
parse(<<C, Rest/binary>>, Text, I, Point) when C =:= $e; C =:= $E ->
    decimal(Text, I, Point, exponent(Rest));
parse(<<_, Rest/binary>>, Text, I, Point) -> parse(Rest, Text, I + 1, Point);
parse(<<>>, Text, I, Point) -> decimal(Text, I, Point, 0).

decimal(Text, End, none, E) -> trim(binary:part(Text, 0, End), End + E);
decimal(Text, End, Point, E) ->
    Fraction = End - Point - 1,
    <<Int:Point/binary, _, Frac:Fraction/binary, _/binary>> = Text,
    trim(<<Int/binary, Frac/binary>>, Point + E).

exponent(Text) ->
    try binary_to_integer(Text) catch error:badarg -> 0 end.

trim(<<$0, Rest/binary>>, Exponent) -> trim(Rest, Exponent - 1);
trim(<<>>, _) -> {decimal, <<>>, 0};
trim(Digits, Exponent) -> {decimal, trim_end(Digits), Exponent}.

trim_end(Digits) ->
    case binary:last(Digits) of
        $0 -> trim_end(binary:part(Digits, 0, byte_size(Digits) - 1));
        _ -> Digits
    end.
