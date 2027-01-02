%% Where the elements of a typed array hold a value. The value is turned into the
%% bytes it is stored as, and those are looked for
-module(arc_rt_typed_search_ffi).
-export([find/7, find_last/5]).

-include("arc_rt_layout.hrl").

-define(BLOCK, 1024).
%% the bytes that hold the sign of a float come last
-define(NO_SIGN, 16#7FFFFFFF).
-define(INF32, 16#7F800000).
-define(INF64_HIGH, 16#7FF00000).

%% the index of the first of the elements from From up to Len that is V, or -1.
%% Offset is where the elements start in Storage, and nan is found if NanToo
find(Kind, Storage, Offset, From, Len, V, NanToo) when From < Len ->
    case target(Kind, V, NanToo) of
        nowhere -> -1;
        Target ->
            Size = arc_rt_typed_elements_ffi:size_of(Kind),
            forward(Storage, Size, Offset + From * Size, Offset + Len * Size, Target, From)
    end;
find(_, _, _, _, _, _, _) -> -1.

forward({bytes, Bin, _}, Size, At, End, Target, Idx) ->
    found(scan(Target, Size, binary:part(Bin, At, End - At), Idx));
forward(Storage, Size, At, End, Target, Idx) when element(1, Storage) =:= chunked ->
    in_blocks(element(2, Storage), Size, At, End, Target, Idx);
forward(Storage, Size, At, End, Target, Idx) ->
    found(scan(Target, Size, region(Storage, At, End), Idx)).

found(none) -> -1;
found(Idx) -> Idx.

region(Storage, At, End) ->
    {?SOME, Bin} = 'arc@rt@buffer':storage_read_region(Storage, At, End - At),
    Bin.

%% a block at a time, so that no more is put together than is looked at
in_blocks(_, _, End, End, _, _) -> -1;
in_blocks(Tree, Size, At, End, Target, Idx) ->
    Len = min(End - At, ?BLOCK - (At band (?BLOCK - 1))),
    {Bin, Start} = arc_rt_buffer_ffi:locate(Tree, At, Len),
    case scan(Target, Size, binary:part(Bin, Start, Len), Idx) of
        none -> in_blocks(Tree, Size, At + Len, End, Target, Idx + Len div Size);
        Found -> Found
    end.

%% the index of the last of the first Len elements that is V, or -1
find_last(Kind, Storage, Offset, Len, V) ->
    case target(Kind, V, false) of
        nowhere -> -1;
        Target ->
            backward(Storage, arc_rt_typed_elements_ffi:size_of(Kind), Offset, Len, Target, 16)
    end.

%% a few elements at the end first, and then ever more
backward(_, _, _, 0, _, _) -> -1;
backward(Storage, Size, Offset, Len, Target, Count) ->
    From = max(Len - Count, 0),
    Bin = region(Storage, Offset + From * Size, Offset + Len * Size),
    case last_in(Target, Size, Bin, From, none) of
        none -> backward(Storage, Size, Offset, From, Target, min(Count * 4, ?BLOCK));
        Found -> Found
    end.

last_in(Target, Size, Bin, Idx, Last) ->
    case scan(Target, Size, Bin, Idx) of
        none -> Last;
        Found ->
            Past = (Found + 1 - Idx) * Size,
            <<_:Past/binary, Rest/binary>> = Bin,
            last_in(Target, Size, Rest, Found + 1, Found)
    end.

%% what to look for: an unsigned integer of the size of an element, a zero of either
%% sign, a nan of any kind, or nowhere if no element can be V
target({num_kind, float16_kind} = Kind, V, NanToo) ->
    if
        V == 0 -> zero;
        V =:= js_nan, NanToo -> nan;
        is_number(V); V =:= js_inf; V =:= js_neg_inf ->
            {?SOME, Bytes} = arc_rt_typed_elements_ffi:encode(Kind, [V]),
            case arc_rt_typed_elements_ffi:values(Kind, Bytes) of
                [Same] when Same == V ->
                    <<Bits:16/little>> = Bytes,
                    Bits;
                _ -> nowhere
            end;
        true -> nowhere
    end;
target({num_kind, Kind}, V, NanToo) when is_number(V) ->
    case Kind of
        float64_kind when V == 0 -> zero;
        float64_kind ->
            <<Bits:64>> = <<V:64/float>>,
            Bits;
        float32_kind when V == 0 -> zero;
        float32_kind when abs(V) =< 3.4028234663852886e38 ->
            case <<V:32/float>> of
                <<Same:32/float>> = Bytes when Same == V ->
                    <<Bits:32>> = Bytes,
                    Bits;
                _ -> nowhere
            end;
        float32_kind -> nowhere;
        _ when is_float(V), abs(V) < 4294967296.0, trunc(V) == V ->
            target({num_kind, Kind}, trunc(V), NanToo);
        _ when is_float(V) -> nowhere;
        int8_kind -> signed(V, 8);
        int16_kind -> signed(V, 16);
        int32_kind -> signed(V, 32);
        uint16_kind -> unsigned(V, 16);
        uint32_kind -> unsigned(V, 32);
        _ -> unsigned(V, 8)
    end;
target({num_kind, Kind}, V, NanToo) when Kind =:= float64_kind; Kind =:= float32_kind ->
    Negative = V =:= js_neg_inf,
    if
        V =:= js_nan, NanToo -> nan;
        V =/= js_inf, not Negative -> nowhere;
        Kind =:= float32_kind, Negative -> ?INF32 bor (1 bsl 31);
        Kind =:= float32_kind -> ?INF32;
        Negative -> (?INF64_HIGH bor (1 bsl 31)) bsl 32;
        true -> ?INF64_HIGH bsl 32
    end;
target({big_kind, big_int64_kind}, {js_bigint, N}, _) -> signed(N, 64);
target({big_kind, _}, {js_bigint, N}, _) -> unsigned(N, 64);
target(_, _, _) -> nowhere.

signed(N, Bits) when N >= -(1 bsl (Bits - 1)), N < 1 bsl (Bits - 1) ->
    N band ((1 bsl Bits) - 1);
signed(_, _) -> nowhere.

unsigned(N, Bits) when N >= 0, N < 1 bsl Bits -> N;
unsigned(_, _) -> nowhere.

%% the index of the first match, where the first element of Bin is at Idx, or none
scan(Target, 1, Bin, Idx) ->
    case binary:match(Bin, <<Target>>) of
        nomatch -> none;
        {At, _} -> Idx + At
    end;
scan(zero, 2, Bin, Idx) -> zero_16(Bin, Idx);
scan(nan, 2, Bin, Idx) -> nan_16(Bin, Idx);
scan(Target, 2, Bin, Idx) -> scan_16(Bin, Target, Idx);
scan(zero, 4, Bin, Idx) -> zero_32(Bin, Idx);
scan(nan, 4, Bin, Idx) -> nan_32(Bin, Idx);
scan(Target, 4, Bin, Idx) -> scan_32(Bin, Target, Idx);
scan(zero, 8, Bin, Idx) -> zero_64(Bin, Idx);
scan(nan, 8, Bin, Idx) -> nan_64(Bin, Idx);
scan(Target, 8, Bin, Idx) ->
    scan_64(Bin, Target band 16#FFFFFFFF, Target bsr 32, Idx).

scan_16(<<A:16/little, B:16/little, C:16/little, D:16/little, R/binary>>, T, Idx)
  when A =/= T, B =/= T, C =/= T, D =/= T ->
    scan_16(R, T, Idx + 4);
scan_16(<<T:16/little, _/binary>>, T, Idx) -> Idx;
scan_16(<<_:16, R/binary>>, T, Idx) -> scan_16(R, T, Idx + 1);
scan_16(<<>>, _, _) -> none.

scan_32(<<A:32/little, B:32/little, C:32/little, D:32/little, R/binary>>, T, Idx)
  when A =/= T, B =/= T, C =/= T, D =/= T ->
    scan_32(R, T, Idx + 4);
scan_32(<<T:32/little, _/binary>>, T, Idx) -> Idx;
scan_32(<<_:32, R/binary>>, T, Idx) -> scan_32(R, T, Idx + 1);
scan_32(<<>>, _, _) -> none.

%% in halves, as 64 bits take memory to read
scan_64(<<Low:32/little, High:32/little, _/binary>>, Low, High, Idx) -> Idx;
scan_64(<<_:64, R/binary>>, Low, High, Idx) -> scan_64(R, Low, High, Idx + 1);
scan_64(<<>>, _, _, _) -> none.

zero_16(<<X:16/little, _/binary>>, Idx) when X band 16#7FFF =:= 0 -> Idx;
zero_16(<<_:16, R/binary>>, Idx) -> zero_16(R, Idx + 1);
zero_16(<<>>, _) -> none.

nan_16(<<X:16/little, _/binary>>, Idx) when X band 16#7FFF > 16#7C00 -> Idx;
nan_16(<<_:16, R/binary>>, Idx) -> nan_16(R, Idx + 1);
nan_16(<<>>, _) -> none.

zero_32(<<X:32/little, _/binary>>, Idx) when X band ?NO_SIGN =:= 0 -> Idx;
zero_32(<<_:32, R/binary>>, Idx) -> zero_32(R, Idx + 1);
zero_32(<<>>, _) -> none.

zero_64(<<0:32, High:32/little, _/binary>>, Idx) when High band ?NO_SIGN =:= 0 -> Idx;
zero_64(<<_:64, R/binary>>, Idx) -> zero_64(R, Idx + 1);
zero_64(<<>>, _) -> none.

nan_32(<<X:32/little, _/binary>>, Idx) when X band ?NO_SIGN > ?INF32 -> Idx;
nan_32(<<_:32, R/binary>>, Idx) -> nan_32(R, Idx + 1);
nan_32(<<>>, _) -> none.

nan_64(<<Low:32/little, High:32/little, _/binary>>, Idx)
  when High band ?NO_SIGN > ?INF64_HIGH; High band ?NO_SIGN =:= ?INF64_HIGH, Low > 0 -> Idx;
nan_64(<<_:64, R/binary>>, Idx) -> nan_64(R, Idx + 1);
nan_64(<<>>, _) -> none.
