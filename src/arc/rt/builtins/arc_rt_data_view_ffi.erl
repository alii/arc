%% the elements of a DataView, for an Element as in ViewElementType
-module(arc_rt_data_view_ffi).
-export([get/5, set/6, size_of/1, decode/4, encode/3]).

-include("../arc_rt_layout.hrl").

-define(AT(Segment), begin <<_:Off/binary, Segment, _/binary>> = Bin, V end).
%% nan and the infinities do not match as floats
-define(FLOAT_AT(Size, Endian, Decode),
        case Bin of
            <<_:Off/binary, V:Size/Endian-float, _/binary>> -> V;
            <<_:Off/binary, Bits:Size/Endian, _/binary>> ->
                arc_rt_val_ffi:mk_number(arc_rt_typed_array_bytes_ffi:Decode(Bits))
        end).

-define(IS_IN(Idx, Size, Offset, Len, Total),
        (is_integer(Idx) andalso 0 =< Idx andalso Idx + Size =< Len andalso Offset + Len =< Total)).

%% §25.3.1.1 for a view of fixed length on what Buffer holds, the element at Idx, else miss.
%% More is the arguments that are left
get(Buffer, {_, _, Offset, {?SOME, Len}}, Element, Idx, More) ->
    Size = size_of(Element),
    case is_little(More) of
        miss -> miss;
        Little ->
            case ?STORAGE_IN(Buffer) of
                Bin when is_binary(Bin), ?IS_IN(Idx, Size, Offset, Len, byte_size(Bin)) ->
                    decode(Element, Little, Bin, Offset + Idx);
                {bytes, Bin, _}
                  when is_binary(Bin), ?IS_IN(Idx, Size, Offset, Len, byte_size(Bin)) ->
                    decode(Element, Little, Bin, Offset + Idx);
                {chunked, _, Total, _, _, _, _} = Storage
                  when ?IS_IN(Idx, Size, Offset, Len, Total) ->
                    {Bin, At} = arc_rt_buffer_ffi:locate(Storage, Offset + Idx, Size),
                    decode(Element, Little, Bin, At);
                _ -> miss
            end
    end;
get(_, _, _, _, _) -> miss.

%% §25.3.1.2 likewise, when it takes no code to convert Value; the buffer after
set(Buffer, {_, _, Offset, {?SOME, Len}}, {Type, _} = Element, Idx, Value, More)
  when Type =:= view_num, ?IS_JS_NUMBER(Value);
       Type =:= view_big, element(1, Value) =:= js_bigint ->
    Size = size_of(Element),
    case is_little(More) of
        miss -> miss;
        Little ->
            case ?STORAGE_IN(Buffer) of
                {chunked, _, Total, _, _, _, _} = Storage
                  when ?IS_IN(Idx, Size, Offset, Len, Total) ->
                    Region = encode(Element, Little, Value),
                    Storage1 = arc_rt_buffer_ffi:write_region(Storage, Offset + Idx, Region),
                    setelement(?SOBJECT_KIND, Buffer, {?ARRAYBUFFEROBJ_TAG, Storage1});
                Bin
                  when is_binary(Bin), byte_size(Bin) =< 64,
                       ?IS_IN(Idx, Size, Offset, Len, byte_size(Bin)) ->
                    Region = encode(Element, Little, Value),
                    {_, _, Proto} = Buffer,
                    {?SBUFFER_TAG,
                     arc_rt_typed_array_bytes_ffi:splice(Bin, Offset + Idx, Region), Proto};
                {bytes, Bin, Max}
                  when is_binary(Bin), byte_size(Bin) =< 64,
                       ?IS_IN(Idx, Size, Offset, Len, byte_size(Bin)) ->
                    Region = encode(Element, Little, Value),
                    Bin1 = arc_rt_typed_array_bytes_ffi:splice(Bin, Offset + Idx, Region),
                    setelement(?SOBJECT_KIND, Buffer, {?ARRAYBUFFEROBJ_TAG, {bytes, Bin1, Max}});
                _ -> miss
            end
    end;
set(_, _, _, _, _, _) -> miss.

is_little([]) -> false;
is_little([Little | _]) when is_boolean(Little) -> Little;
is_little([undefined | _]) -> false;
is_little(_) -> miss.

size_of({view_num, Element}) ->
    case Element of
        view_int8 -> 1;
        view_uint8 -> 1;
        view_int16 -> 2;
        view_uint16 -> 2;
        view_float16 -> 2;
        view_float64 -> 8;
        _ -> 4
    end;
size_of({view_big, _}) -> 8.

decode({view_num, Element}, Little, Bin, Off) ->
    case Element of
        view_uint8 -> ?AT(V:8);
        view_int8 -> ?AT(V:8/signed);
        view_uint16 when Little -> ?AT(V:16/little);
        view_uint16 -> ?AT(V:16);
        view_int16 when Little -> ?AT(V:16/little-signed);
        view_int16 -> ?AT(V:16/signed);
        view_uint32 when Little -> ?AT(V:32/little);
        view_uint32 -> ?AT(V:32);
        view_int32 when Little -> ?AT(V:32/little-signed);
        view_int32 -> ?AT(V:32/signed);
        view_float32 when Little -> ?FLOAT_AT(32, little, decode_f32_bits);
        view_float32 -> ?FLOAT_AT(32, big, decode_f32_bits);
        view_float64 when Little -> ?FLOAT_AT(64, little, decode_f64_bits);
        view_float64 -> ?FLOAT_AT(64, big, decode_f64_bits);
        view_float16 ->
            Bits = decode({view_num, view_uint16}, Little, Bin, Off),
            arc_rt_val_ffi:mk_number('arc@rt@typed_array_bytes':decode_f16_bits(Bits))
    end;
decode({view_big, Element}, Little, Bin, Off) ->
    N = case Element of
        view_big_int64 when Little -> ?AT(V:64/little-signed);
        view_big_int64 -> ?AT(V:64/signed);
        view_big_uint64 when Little -> ?AT(V:64/little);
        view_big_uint64 -> ?AT(V:64)
    end,
    {js_bigint, N}.

%% the bytes of a js number, or of a bigint for an element that is one
encode({view_num, Element} = Type, Little, V) ->
    case Element of
        view_float64 when ?IS_NUM(V), Little -> <<V:64/little-float>>;
        view_float64 when ?IS_NUM(V) -> <<V:64/float>>;
        view_float64 ->
            of_int(64, Little, arc_rt_typed_array_bytes_ffi:f64_bits_of_double(double(V)));
        view_float32 ->
            of_int(32, Little, arc_rt_typed_array_bytes_ffi:f32_bits_of_double(double(V)));
        view_float16 -> of_int(16, Little, 'arc@rt@typed_array_bytes':f16_bits(double(V)));
        _ -> of_int(8 * size_of(Type), Little, whole(V))
    end;
encode({view_big, _}, Little, {js_bigint, N}) ->
    of_int(64, Little, arc_rt_bigint_ffi:low_64(N)).

%% which keeps the low bits, as the conversions wrap
of_int(Bits, true, N) -> <<N:Bits/little>>;
of_int(Bits, false, N) -> <<N:Bits>>.

whole(V) when is_integer(V) -> V;
whole(V) when is_float(V), V < 1.0e15, V > -1.0e15 -> trunc(V);
whole(V) when is_float(V) -> arc_rt_bigint_ffi:low_bits(V);
whole(_) -> 0.

%% a JsNum
double(js_nan) -> j_nan;
double(js_inf) -> j_pos_inf;
double(js_neg_inf) -> j_neg_inf;
double(V) -> {j_float, float(V)}.
