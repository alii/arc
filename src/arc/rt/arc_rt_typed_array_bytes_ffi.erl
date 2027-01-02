-module(arc_rt_typed_array_bytes_ffi).
-export([zeroed/1, get_int/3, set_int/4, get_float/3,
         set_double/4, clamp_uint8/1, splice/3,
         f16_bits_of_double/1, f32_bits_of_double/1, f64_bits_of_double/1,
         decode_f16_bits/1, decode_f32_bits/1, decode_f64_bits/1]).
-export([half/1, half_bits/1]).

zeroed(N) when N =< 0 -> <<>>;
zeroed(N) -> <<0:N/unit:8>>.

%% caller guarantees off + size(region) =< size(bin)
splice(Bin, Off, Region) ->
    Len = byte_size(Region),
    <<_:Off/binary, _:Len/binary, After/bits>> = Bin,
    <<Bin:Off/binary, Region/binary, After/bits>>.

get_int(Bin, Off, i8)  -> get_int_bits(Bin, Off, 8, signed);
get_int(Bin, Off, u8)  -> get_int_bits(Bin, Off, 8, unsigned);
get_int(Bin, Off, i16) -> get_int_bits(Bin, Off, 16, signed);
get_int(Bin, Off, u16) -> get_int_bits(Bin, Off, 16, unsigned);
get_int(Bin, Off, i32) -> get_int_bits(Bin, Off, 32, signed);
get_int(Bin, Off, u32) -> get_int_bits(Bin, Off, 32, unsigned);
get_int(Bin, Off, i64) -> get_int_bits(Bin, Off, 64, signed);
get_int(Bin, Off, u64) -> get_int_bits(Bin, Off, 64, unsigned).

get_int_bits(Bin, Off, SizeBits, signed) ->
    <<_:Off/binary, V:SizeBits/little-signed, _/bits>> = Bin,
    V;
get_int_bits(Bin, Off, SizeBits, unsigned) ->
    <<_:Off/binary, V:SizeBits/little-unsigned, _/bits>> = Bin,
    V.

%% encoding truncates mod 2^bits, matching toint wrap
set_int(Bin, Off, i8, V)  -> set_int_bits(Bin, Off, 8, V);
set_int(Bin, Off, u8, V)  -> set_int_bits(Bin, Off, 8, V);
set_int(Bin, Off, i16, V) -> set_int_bits(Bin, Off, 16, V);
set_int(Bin, Off, u16, V) -> set_int_bits(Bin, Off, 16, V);
set_int(Bin, Off, i32, V) -> set_int_bits(Bin, Off, 32, V);
set_int(Bin, Off, u32, V) -> set_int_bits(Bin, Off, 32, V);
set_int(Bin, Off, i64, V) -> set_int_bits(Bin, Off, 64, arc_rt_bigint_ffi:low_64(V));
set_int(Bin, Off, u64, V) -> set_int_bits(Bin, Off, 64, arc_rt_bigint_ffi:low_64(V)).

set_int_bits(Bin, Off, SizeBits, V) ->
    SizeBytes = SizeBits div 8,
    <<_:Off/binary, _:SizeBytes/binary, After/bits>> = Bin,
    <<Bin:Off/binary, V:SizeBits/little, After/bits>>.

get_float(Bin, Off, f16) ->
    <<_:Off/binary, B:16/little, _/bits>> = Bin,
    decode_f16_bits(B);
get_float(Bin, Off, f32) ->
    <<_:Off/binary, B:32/little, _/bits>> = Bin,
    decode_f32_bits(B);
get_float(Bin, Off, f64) ->
    <<_:Off/binary, B:64/little, _/bits>> = Bin,
    decode_f64_bits(B).

%% the js value that 16 bits stand for: a sign, 5 of exponent and 10 of fraction.
%% The fraction counts in 2^-24 when the exponent is 0
half(Bits) ->
    case <<Bits:16>> of
        <<S:1, E:5, M:10>> when E > 0, E < 31 ->
            <<V:32/float>> = <<S:1, (E + 112):8, M:10, 0:13>>,
            V;
        <<0:1, 0:5, M:10>> -> M * 5.9604644775390625e-8;
        <<1:1, 0:5, M:10>> -> -(M * 5.9604644775390625e-8);
        <<0:1, 31:5, 0:10>> -> js_inf;
        <<1:1, 31:5, 0:10>> -> js_neg_inf;
        _ -> js_nan
    end.

%% and back, to the nearest, or the even one of two. The vm's own 16/float goes
%% by way of 32 bits, which rounds twice
half_bits(V) when is_integer(V) -> half_bits(float(V));
half_bits(V) when is_float(V) ->
    <<S:1, E:11, M:52>> = <<V/float>>,
    %% 1009 is the exponent of 2^-14, the least that doesn't count in 2^-24
    {Above, Drop} = if
        E >= 1009 -> {(E - 1009) bsl 10, 42};
        true -> {0, min(42 + 1009 - E, 54)}
    end,
    Full = 1 bsl 52 bor M,
    Kept = Full bsr Drop,
    Half = 1 bsl (Drop - 1),
    Left = Full band (1 bsl Drop - 1),
    Rounded = if
        Left > Half; Left =:= Half, Kept band 1 =:= 1 -> Kept + 1;
        true -> Kept
    end,
    S bsl 15 bor min(Above + Rounded, 16#7C00);
half_bits(js_inf) -> 16#7C00;
half_bits(js_neg_inf) -> 16#FC00;
half_bits(js_nan) -> 16#7E00.

decode_f16_bits(B) ->
    case half(B) of
        js_inf -> j_pos_inf;
        js_neg_inf -> j_neg_inf;
        js_nan -> j_nan;
        V -> {j_float, V}
    end.

f16_bits_of_double(j_nan) -> half_bits(js_nan);
f16_bits_of_double(j_pos_inf) -> half_bits(js_inf);
f16_bits_of_double(j_neg_inf) -> half_bits(js_neg_inf);
f16_bits_of_double({j_float, V}) -> half_bits(V).

%% nan/inf bits cannot decode as an erlang float, match them first
decode_f32_bits(B) ->
    case <<B:32>> of
        <<0:1, 16#FF:8, 0:23>> -> j_pos_inf;
        <<1:1, 16#FF:8, 0:23>> -> j_neg_inf;
        <<_:1, 16#FF:8, _:23>> -> j_nan;
        <<F:32/float>> -> {j_float, F}
    end.

decode_f64_bits(B) ->
    case <<B:64>> of
        <<0:1, 16#7FF:11, 0:52>> -> j_pos_inf;
        <<1:1, 16#7FF:11, 0:52>> -> j_neg_inf;
        <<_:1, 16#7FF:11, _:52>> -> j_nan;
        <<F:64/float>> -> {j_float, F}
    end.

set_double(Bin, Off, f16, N) ->
    set_int_bits(Bin, Off, 16, f16_bits_of_double(N));
set_double(Bin, Off, f32, N) ->
    set_int_bits(Bin, Off, 32, f32_bits_of_double(N));
set_double(Bin, Off, f64, N) ->
    set_int_bits(Bin, Off, 64, f64_bits_of_double(N)).

%% gleam callers convert j_int first
f32_bits_of_double(j_nan) -> 16#7FC00000;
f32_bits_of_double(j_pos_inf) -> 16#7F800000;
f32_bits_of_double(j_neg_inf) -> 16#FF800000;
f32_bits_of_double({j_float, V}) -> <<B:32>> = <<V:32/float>>, B.

f64_bits_of_double(j_nan) -> 16#7FF8000000000000;
f64_bits_of_double(j_pos_inf) -> 16#7FF0000000000000;
f64_bits_of_double(j_neg_inf) -> 16#FFF0000000000000;
f64_bits_of_double({j_float, V}) -> <<B:64>> = <<V:64/float>>, B.

%% §7.1.12 touint8clamp, round half to even
clamp_uint8(j_nan) -> 0;
clamp_uint8(j_pos_inf) -> 255;
clamp_uint8(j_neg_inf) -> 0;
clamp_uint8({j_int, I}) when I =< 0 -> 0;
clamp_uint8({j_int, I}) when I >= 255 -> 255;
clamp_uint8({j_int, I}) -> I;
clamp_uint8({j_float, V}) when V =< 0.0 -> 0;
clamp_uint8({j_float, V}) when V >= 255.0 -> 255;
clamp_uint8({j_float, V}) ->
    F = trunc(V),
    Frac = V - F,
    if
        Frac < 0.5 -> F;
        Frac > 0.5 -> F + 1;
        true ->
            case F rem 2 of
                0 -> F;
                _ -> F + 1
            end
    end.
