%% the elements of a typed array all at once, between their bytes and js values.
%% Long ones go by in chunks, as a list of all the elements takes up several
%% times what their bytes do
-module(arc_rt_typed_elements_ffi).
-export([values/2, encode/2, append/3, encode_elements/3, converted/3, reversed/2, join/5,
         decode/3, encode_numbers/3, size_of/1, append_all/3, all/3, as_items/3,
         converting/2]).

-include("arc_rt_layout.hrl").

%% how many go by at a time
-define(CHUNK, 512).
-define(NAN64, 16#7FF8000000000000).
-define(INF64, 16#7FF0000000000000).
-define(NEG_INF64, 16#FFF0000000000000).
-define(NAN32, 16#7FC00000).
-define(INF32, 16#7F800000).
-define(NEG_INF32, 16#FF800000).

size_of({num_kind, Kind}) ->
    case Kind of
        float64_kind -> 8;
        float32_kind -> 4;
        int32_kind -> 4;
        uint32_kind -> 4;
        int16_kind -> 2;
        uint16_kind -> 2;
        float16_kind -> 2;
        _ -> 1
    end;
size_of({big_kind, _}) -> 8.

%% every element of the typed array V when it has Len, or none
all(St, V, Len) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, element(?AGENT_CELLS, St)) of
        Cell when ?IS_TYPED_ARRAY(Cell) ->
            case 'arc@rt@buffer':view_bytes(St, V) of
                {?SOME, {Kind, Bytes}} ->
                    case byte_size(Bytes) =:= Len * size_of(Kind) of
                        true -> {?SOME, values(Kind, Bytes)};
                        false -> ?NONE
                    end;
                ?NONE -> ?NONE
            end;
        _ -> ?NONE
    end;
all(_, _, _) -> ?NONE.

%% a typed array as an ordinary object with the same properties, for who goes through them.
%% Any other object is given back as it is, and so is a typed array without its buffer
as_items(St, Id, Cell) when ?IS_TYPED_ARRAY(Cell) ->
    case 'arc@rt@buffer':view_bytes(St, Id) of
        {?SOME, {Kind, Bytes}} ->
            {?SOBJECT_TAG, _, Proto, Props, _, _} = arc_rt_store_ffi:opened(Cell),
            Items = arc_tree_array_ffi:from_list(values(Kind, Bytes)),
            {?SOBJECT_TAG, ?ORDINARY, Proto, Props, {?ELEMS_DENSE, Items}, true};
        ?NONE -> Cell
    end;
as_items(_, _, Cell) -> Cell.

%% every element, in order
values(Kind, Bin) -> values(Kind, Bin, byte_size(Bin), ?CHUNK * size_of(Kind), []).

%% from the end, so that the list needs no turning around
values(Kind, Bin, End, Bytes, Acc) when End =< Bytes ->
    js_values(Kind, binary:part(Bin, 0, End), Acc);
values(Kind, Bin, End, Bytes, Acc) ->
    From = End - Bytes,
    values(Kind, Bin, From, Bytes, js_values(Kind, binary:part(Bin, From, Bytes), Acc)).

js_values({big_kind, _} = Kind, Bin, Tail) ->
    [{js_bigint, N} || N <- decode(Kind, Bin, [])] ++ Tail;
js_values(Kind, Bin, Tail) -> decode(Kind, Bin, Tail).

%% in front of Tail, with a bigint as a bare integer
decode({_, Kind}, Bin, Tail) ->
    case Kind of
        float64_kind -> float64(Bin, Tail);
        uint8_kind -> uint8(Bin, Tail);
        int32_kind -> int32(Bin, Tail);
        uint8_clamped_kind -> uint8(Bin, Tail);
        uint16_kind -> uint16(Bin, Tail);
        uint32_kind -> uint32(Bin, Tail);
        float32_kind -> float32(Bin, Tail);
        int8_kind -> int8(Bin, Tail);
        int16_kind -> int16(Bin, Tail);
        float16_kind -> float16(Bin, Tail);
        big_int64_kind -> int64(Bin, Tail);
        big_uint64_kind -> uint64(Bin, Tail)
    end.

uint8(<<V, R/binary>>, T) -> [V | uint8(R, T)];
uint8(<<>>, T) -> T.
int8(<<V/signed, R/binary>>, T) -> [V | int8(R, T)];
int8(<<>>, T) -> T.
uint16(<<V:16/little, R/binary>>, T) -> [V | uint16(R, T)];
uint16(<<>>, T) -> T.
int16(<<V:16/little-signed, R/binary>>, T) -> [V | int16(R, T)];
int16(<<>>, T) -> T.
uint32(<<V:32/little, R/binary>>, T) -> [V | uint32(R, T)];
uint32(<<>>, T) -> T.
int32(<<V:32/little-signed, R/binary>>, T) -> [V | int32(R, T)];
int32(<<>>, T) -> T.
uint64(<<V:64/little, R/binary>>, T) -> [V | uint64(R, T)];
uint64(<<>>, T) -> T.
int64(<<V:64/little-signed, R/binary>>, T) -> [V | int64(R, T)];
int64(<<>>, T) -> T.
%% nan and the infinities do not match as floats
float64(<<V:64/little-float, R/binary>>, T) -> [V | float64(R, T)];
float64(<<?INF64:64/little, R/binary>>, T) -> [js_inf | float64(R, T)];
float64(<<?NEG_INF64:64/little, R/binary>>, T) -> [js_neg_inf | float64(R, T)];
float64(<<_:64, R/binary>>, T) -> [js_nan | float64(R, T)];
float64(<<>>, T) -> T.
float32(<<V:32/little-float, R/binary>>, T) -> [V | float32(R, T)];
float32(<<?INF32:32/little, R/binary>>, T) -> [js_inf | float32(R, T)];
float32(<<?NEG_INF32:32/little, R/binary>>, T) -> [js_neg_inf | float32(R, T)];
float32(<<_:32, R/binary>>, T) -> [js_nan | float32(R, T)];
float32(<<>>, T) -> T.
float16(<<V:16/little, R/binary>>, T) ->
    [arc_rt_typed_array_bytes_ffi:half(V) | float16(R, T)];
float16(<<>>, T) -> T.

%% the bytes of Values, none when converting one of them could run code or throw
encode(Kind, Values) -> found(encode(Kind, Values, <<>>)).

found(miss) -> ?NONE;
found(Bin) -> {?SOME, arc_bytes_ffi:kept(Bin)}.

%% one more after what is there
append(Kind, Bin, V) -> encode(Kind, [V], Bin).

append_all(Kind, Bin, Values) -> encode(Kind, Values, Bin).

%% Call, and the conversion of what it gives
converting(Call, Kind) ->
    fun(St, Args) ->
        case Call(St, Args) of
            {V, _} = Given when ?IS_NUM(V), element(1, Kind) =:= num_kind -> Given;
            {V, St1} -> 'arc@rt@builtins@typed_array':converted_value(St1, Kind, V)
        end
    end.

%% likewise for the first Len elements of an array, none if one is missing too
encode_elements(Kind, Els, Len) -> encode_runs(Kind, Els, 0, Len, <<>>).

encode_runs(_, _, Len, Len, Acc) -> found(Acc);
encode_runs(Kind, Els, Idx, Len, Acc) ->
    case arc_rt_elements_ffi:run(Els, Idx, Len) of
        none -> ?NONE;
        {Run, Next} ->
            case encode(Kind, Run, Acc) of
                miss -> ?NONE;
                Acc1 -> encode_runs(Kind, Els, Next, Len, Acc1)
            end
    end.

%% after Acc, or miss
encode({_, Kind}, Values, Acc) when is_binary(Acc) ->
    case Kind of
        float64_kind -> to_float64(Values, Acc);
        uint8_kind -> to_8(Values, Acc);
        int32_kind -> to_32(Values, Acc);
        uint8_clamped_kind -> to_clamped(Values, Acc);
        uint16_kind -> to_16(Values, Acc);
        uint32_kind -> to_32(Values, Acc);
        float32_kind -> to_float32(Values, Acc);
        int8_kind -> to_8(Values, Acc);
        int16_kind -> to_16(Values, Acc);
        float16_kind -> to_float16(Values, Acc);
        _ -> to_big64(Values, Acc)
    end.

%% of numbers, and for bigints of bare integers
encode_numbers({big_kind, _}, Ns, Acc) -> to_64(Ns, Acc);
encode_numbers(Kind, Ns, Acc) -> encode(Kind, Ns, Acc).

to_64([N | Ns], Acc) -> to_64(Ns, <<Acc/binary, (arc_rt_bigint_ffi:low_64(N)):64/little>>);
to_64([], Acc) -> Acc.

%% four at a time where it can be, since each time takes a new reference to Acc.
%% The segment keeps the low bits, as the conversions wrap
-define(OF_INTS(Name, Segment, Bytes),
        ?ENCODER(Name, (?IS_INT(A) andalso ?IS_INT(B) andalso ?IS_INT(C) andalso ?IS_INT(D)),
                 ?IS_INT(V), Segment, Bytes)).
-define(OF_NUMBERS(Name, Segment, Bytes),
        ?ENCODER(Name, (?IS_NUM(A) andalso ?IS_NUM(B) andalso ?IS_NUM(C) andalso ?IS_NUM(D)),
                 ?IS_NUM(V), Segment, Bytes)).
-define(ENCODER(Name, FourFit, Fits, Segment, Bytes),
        Name([A, B, C, D | Vs], Acc) when FourFit ->
            Name(Vs, <<Acc/binary, A:Segment, B:Segment, C:Segment, D:Segment>>);
        Name([V | Vs], Acc) when Fits -> Name(Vs, <<Acc/binary, V:Segment>>);
        Name([V | Vs], Acc) ->
            case Bytes(number(V)) of
                miss -> miss;
                N -> Name(Vs, <<Acc/binary, N/binary>>)
            end;
        Name([], Acc) -> Acc).

?OF_INTS(to_8, 8, bytes_8).
?OF_INTS(to_16, 16/little, bytes_16).
?OF_INTS(to_32, 32/little, bytes_32).
?OF_NUMBERS(to_float64, 64/little-float, bytes_float64).
?OF_NUMBERS(to_float32, 32/little-float, bytes_float32).

to_clamped([V | Vs], Acc) when is_integer(V), 0 =< V, V =< 255 ->
    to_clamped(Vs, <<Acc/binary, V>>);
to_clamped([V | Vs], Acc) ->
    case number(V) of
        miss -> miss;
        N -> to_clamped(Vs, <<Acc/binary, (clamped(N))>>)
    end;
to_clamped([], Acc) -> Acc.

to_float16([V | Vs], Acc) ->
    case number(V) of
        miss -> miss;
        N ->
            Bits = arc_rt_typed_array_bytes_ffi:half_bits(N),
            to_float16(Vs, <<Acc/binary, Bits:16/little>>)
    end;
to_float16([], Acc) -> Acc.

to_big64([{js_bigint, N} | Vs], Acc) ->
    to_big64(Vs, <<Acc/binary, (arc_rt_bigint_ffi:low_64(N)):64/little>>);
to_big64([_ | _], _) -> miss;
to_big64([], Acc) -> Acc.

bytes_8(miss) -> miss;
bytes_8(N) -> <<(whole(N)):8>>.
bytes_16(miss) -> miss;
bytes_16(N) -> <<(whole(N)):16/little>>.
bytes_32(miss) -> miss;
bytes_32(N) -> <<(whole(N)):32/little>>.
bytes_float64(js_nan) -> <<?NAN64:64/little>>;
bytes_float64(js_inf) -> <<?INF64:64/little>>;
bytes_float64(js_neg_inf) -> <<?NEG_INF64:64/little>>;
bytes_float64(miss) -> miss;
bytes_float64(N) -> <<N:64/little-float>>.
bytes_float32(js_nan) -> <<?NAN32:32/little>>;
bytes_float32(js_inf) -> <<?INF32:32/little>>;
bytes_float32(js_neg_inf) -> <<?NEG_INF32:32/little>>;
bytes_float32(miss) -> miss;
bytes_float32(N) -> <<N:32/little-float>>.

whole(N) when is_integer(N) -> N;
whole(N) when is_float(N), N < 1.0e15, N > -1.0e15 -> trunc(N);
whole(N) when is_float(N) -> arc_rt_bigint_ffi:low_bits(N);
whole(_) -> 0.

clamped(js_nan) -> 0;
clamped(js_inf) -> 255;
clamped(js_neg_inf) -> 0;
clamped(N) when is_integer(N) -> arc_rt_typed_array_bytes_ffi:clamp_uint8({j_int, N});
clamped(N) -> arc_rt_typed_array_bytes_ffi:clamp_uint8({j_float, N}).

%% tonumber of what needs no code for it, else miss
number(V) when ?IS_NUM(V); V =:= js_nan; ?IS_INF(V) -> V;
number(?ELEMS_HOLE) -> miss;
number(V) ->
    case 'arc@rt@val':prim_to_number(V) of
        {ok, {_, N}} -> N;
        {ok, j_nan} -> js_nan;
        {ok, j_pos_inf} -> js_inf;
        {ok, j_neg_inf} -> js_neg_inf;
        {error, _} -> miss
    end.

%% the bytes of From's elements, as To's
converted(Kind, Kind, Bin) -> Bin;
converted(From, To, Bin) ->
    arc_bytes_ffi:kept(converted(From, To, Bin, ?CHUNK * size_of(From), <<>>)).

converted(From, To, Bin, Bytes, Acc) ->
    case Bin of
        <<Chunk:Bytes/binary, Rest/binary>> ->
            converted(From, To, Rest, Bytes, encode(To, js_values(From, Chunk, []), Acc));
        _ -> encode(To, js_values(From, Bin, []), Acc)
    end.

%% the same elements of Size bytes the other way around
reversed(Size, Bin) -> iolist_to_binary(reversed(Size, Bin, ?CHUNK * Size, [])).

reversed(Size, Bin, Bytes, Acc) ->
    case Bin of
        <<Chunk:Bytes/binary, Rest/binary>> ->
            reversed(Size, Rest, Bytes, [backwards(Size, Chunk) | Acc]);
        _ -> [backwards(Size, Bin) | Acc]
    end.

backwards(1, Bin) -> list_to_binary(lists:reverse(binary_to_list(Bin)));
backwards(2, Bin) -> list_to_binary(backwards_2(Bin, []));
backwards(4, Bin) -> list_to_binary(backwards_4(Bin, []));
backwards(8, Bin) -> list_to_binary(backwards_8(Bin, [])).

%% several at a time, in numbers that fit in a word
backwards_2(<<A:16, B:16, C:16, D:16, R/binary>>, Acc) ->
    backwards_2(R, [<<D:16, C:16, B:16, A:16>> | Acc]);
backwards_2(<<A:16, R/binary>>, Acc) -> backwards_2(R, [<<A:16>> | Acc]);
backwards_2(<<>>, Acc) -> Acc.
backwards_4(<<A:32, B:32, C:32, D:32, R/binary>>, Acc) ->
    backwards_4(R, [<<D:32, C:32, B:32, A:32>> | Acc]);
backwards_4(<<A:32, R/binary>>, Acc) -> backwards_4(R, [<<A:32>> | Acc]);
backwards_4(<<>>, Acc) -> Acc.
backwards_8(<<A:32, B:32, C:32, D:32, E:32, F:32, G:32, H:32, R/binary>>, Acc) ->
    backwards_8(R, [<<G:32, H:32, E:32, F:32, C:32, D:32, A:32, B:32>> | Acc]);
backwards_8(<<A:32, B:32, R/binary>>, Acc) -> backwards_8(R, [<<A:32, B:32>> | Acc]);
backwards_8(<<>>, Acc) -> Acc.

%% their text between Sep, and then as many empty ones as Missing. An answer of
%% the kind that arc_rt_array_ffi:join/3 gives
join(Kind, Bin, Missing, Sep, MaxBytes) ->
    Size = size_of(Kind),
    Count = byte_size(Bin) div Size,
    SepText = arc_rt_js_string_ffi:text(Sep),
    Seps = max(Count + Missing - 1, 0),
    case Seps * byte_size(SepText) > MaxBytes of
        true -> too_long;
        false ->
            Joined = case Count of
                0 -> binary:copy(SepText, Seps);
                _ ->
                    <<First:Size/binary, Rest/binary>> = Bin,
                    [V] = decode(Kind, First, []),
                    All = join(Kind, Rest, ?CHUNK * Size, SepText, MaxBytes, text(V)),
                    case Missing of
                        0 -> All;
                        _ when is_binary(All) -> <<All/binary, (binary:copy(SepText, Missing))/binary>>;
                        _ -> All
                    end
            end,
            case Joined of
                too_long -> too_long;
                _ when byte_size(Joined) > MaxBytes -> too_long;
                _ -> {joined, arc_rt_js_string_ffi:from_text_of(?SETTLED(Joined), <<>>, Sep)}
            end
    end.

join(_, _, _, _, MaxBytes, Acc) when byte_size(Acc) > MaxBytes -> too_long;
join(Kind, Bin, Bytes, Sep, MaxBytes, Acc) ->
    case Bin of
        <<Chunk:Bytes/binary, Rest/binary>> ->
            join(Kind, Rest, Bytes, Sep, MaxBytes, texts(decode(Kind, Chunk, []), Sep, Acc));
        _ -> texts(decode(Kind, Bin, []), Sep, Acc)
    end.

texts([V | Vs], Sep, Acc) when is_integer(V), is_binary(Acc) ->
    texts(Vs, Sep, <<Acc/binary, Sep/binary, (integer_to_binary(V))/binary>>);
texts([V | Vs], Sep, Acc) -> texts(Vs, Sep, <<Acc/binary, Sep/binary, (text(V))/binary>>);
texts([], _, Acc) -> Acc.

text(V) when is_integer(V) -> integer_to_binary(V);
text(V) when is_float(V) -> arc_rt_val_ffi:js_format_float(V);
text(js_nan) -> <<"NaN">>;
text(js_inf) -> <<"Infinity">>;
text(js_neg_inf) -> <<"-Infinity">>.
