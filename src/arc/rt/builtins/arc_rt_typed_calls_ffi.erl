%% Methods of typed arrays, ArrayBuffer and DataView, for arguments that need no
%% conversion and buffers that nobody else writes to. Each gives {value, agent}, or
%% not_plain where the general method has to run
-module(arc_rt_typed_calls_ffi).
-export([method/4]).

-include("../arc_rt_layout.hrl").

-compile({inline, [kind/2, total/1]}).

-define(BUFFER, 'arc@rt@buffer').
-define(ELEMENTS, arc_rt_typed_elements_ffi).
-define(SEARCH, arc_rt_typed_search_ffi).
%% the playground's vm has no integers for much bigger numbers
-define(MOST_WRAPPED, 9007199254740992).
%% a typed array whose length is right, and the storage of its buffer
-record(view, {id, buffer, storage, kind, size, offset, len, tracks}).

method(St, {data_view_n, {data_view_get, Element}}, Id, [At | More])
  when ?IS_HANDLE(Id), ?IS_INT(At), At >= 0 ->
    Little = flag(More),
    Size = element_size(Element),
    case place(St, Id, At, Size) of
        {_, Storage, Pos} -> value(Element, Little, read(Storage, Pos, Size), St);
        _ -> not_plain
    end;
method(St, {data_view_n, {data_view_set, Element}}, Id, [At, V | More])
  when ?IS_HANDLE(Id), ?IS_INT(At), At >= 0 ->
    Little = flag(More),
    case chunk(Element, V) of
        miss -> not_plain;
        Chunk ->
            case place(St, Id, At, byte_size(Chunk)) of
                {Buffer, Storage, Pos} ->
                    Ordered = case Little of true -> Chunk; false -> turned(Chunk) end,
                    {undefined, written(St, Buffer, Storage, Pos, Ordered)};
                _ -> not_plain
            end
    end;
method(St, {typed_array_n, Which}, Id = This, Args)
  when ?IS_HANDLE(Id),
       (Which =:= typed_array_prototype_set orelse
        Which =:= typed_array_prototype_subarray orelse
        Which =:= typed_array_prototype_slice orelse
        Which =:= typed_array_prototype_fill orelse
        Which =:= typed_array_prototype_index_of orelse
        Which =:= typed_array_prototype_includes orelse
        Which =:= typed_array_prototype_last_index_of orelse
        Which =:= typed_array_prototype_at orelse
        Which =:= typed_array_prototype_join orelse
        Which =:= typed_array_prototype_copy_within orelse
        Which =:= typed_array_prototype_reverse) ->
    case view(St, Id) of
        #view{} = View -> typed(Which, St, View, This, Args);
        _ -> not_plain
    end;
method(St, {array_buffer_n, array_buffer_slice}, Id, Args) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    Pair = element(?REALM_ARRAY_BUFFER, element(?AGENT_REALM, St)),
    case kind(Cells, Id) of
        {?ARRAYBUFFEROBJ_TAG, Storage} ->
            case total(Storage) of
                miss -> not_plain;
                Len ->
                    case range(Args, Len) of
                        {From, Count} ->
                            case arc_rt_species_ffi:own_class(Cells, Id, Pair)
                                andalso arc_rt_species_ffi:species_intact(St, Pair) of
                                true -> new_buffer(St, Pair, read(Storage, From, Count));
                                false -> not_plain
                            end;
                        _ -> not_plain
                    end
            end;
        _ -> not_plain
    end;
method(_, _, _, _) -> not_plain.

flag([]) -> false;
flag([V | _]) -> arc_rt_val_ffi:to_boolean(V).

%% the views

kind(Cells, Id) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    case element(1, Cell) of
        ?SOBJECT_TAG -> element(?SOBJECT_KIND, Cell);
        _ -> none
    end.

%% the bytes of a buffer, or miss where it is shared, immutable or detached
total({bytes, Bin, _}) -> byte_size(Bin);
total(Storage) when element(1, Storage) =:= chunked -> element(3, Storage);
total(_) -> miss.

view(St, Id) ->
    Cells = element(?AGENT_CELLS, St),
    case kind(Cells, Id) of
        {?TYPEDARRAYOBJ_TAG, Buffer, Kind, Offset, Declared} ->
            {_, Storage} = kind(Cells, Buffer),
            Size = ?ELEMENTS:size_of(Kind),
            case {total(Storage), Declared} of
                {Total, {?SOME, Len}} when is_integer(Total), Offset + Len * Size =< Total ->
                    #view{id = Id, buffer = Buffer, storage = Storage, kind = Kind, size = Size,
                          offset = Offset, len = Len, tracks = false};
                {Total, ?NONE} when is_integer(Total), Offset =< Total ->
                    #view{id = Id, buffer = Buffer, storage = Storage, kind = Kind, size = Size,
                          offset = Offset, len = (Total - Offset) div Size, tracks = true};
                _ -> not_plain
            end;
        _ -> not_plain
    end.

%% where a DataView's element is
place(St, Id, At, Size) ->
    Cells = element(?AGENT_CELLS, St),
    case kind(Cells, Id) of
        {?DATAVIEWOBJ_TAG, Buffer, Offset, Declared} ->
            {_, Storage} = kind(Cells, Buffer),
            case {total(Storage), Declared} of
                {Total, {?SOME, Len}}
                  when is_integer(Total), Offset + Len =< Total, At + Size =< Len ->
                    {Buffer, Storage, Offset + At};
                {Total, ?NONE} when is_integer(Total), Offset + At + Size =< Total ->
                    {Buffer, Storage, Offset + At};
                _ -> not_plain
            end;
        _ -> not_plain
    end.

read(_, _, 0) -> <<>>;
read({bytes, Bin, _}, From, Count) -> binary:part(Bin, From, Count);
read(Storage, From, Count) ->
    {Bin, At} = arc_rt_buffer_ffi:locate(element(2, Storage), From, Count),
    binary:part(Bin, At, Count).

written(St, _, _, _, <<>>) -> St;
written(St, Buffer, Storage, At, Bytes) ->
    {?SOME, Storage1} = ?BUFFER:region_written(Storage, At, Bytes),
    Cell = arc_rt_arena_ffi:get(Buffer, element(?AGENT_CELLS, St)),
    Cell1 = setelement(?SOBJECT_KIND, Cell, {?ARRAYBUFFEROBJ_TAG, Storage1}),
    arc_rt_store_ffi:cell_set(St, Buffer, Cell1).

new_object(St, Kind, Pair) ->
    'arc@rt@builtins@realm_ops':alloc_object(St, Kind, element(?BUILTINPAIR_PROTOTYPE, Pair)).

new_buffer(St, Pair, Bytes) ->
    Storage = {bytes, ?BUFFER:kept(Bytes), ?NONE},
    new_object(St, {?ARRAYBUFFEROBJ_TAG, Storage}, Pair).

%% the arguments

%% {start, count} of what a start and an end of Len take
range([], Len) -> {0, Len};
range([From], Len) -> range([From, undefined], Len);
range([From, To | _], Len) ->
    case {relative(From, 0, Len), relative(To, Len, Len)} of
        {S, E} when is_integer(S), is_integer(E) -> {S, max(E - S, 0)};
        _ -> miss
    end.

relative(undefined, Default, _) -> Default;
relative(I, _, Len) when ?IS_INT(I), I >= 0 -> min(I, Len);
relative(I, _, Len) when ?IS_INT(I) -> max(I + Len, 0);
relative(_, _, _) -> miss.

ends_with_the_array([_, To | _]) -> To =:= undefined;
ends_with_the_array(_) -> true.

%% the methods of typed arrays

typed(typed_array_prototype_set, St, View, _, [Id | More]) when ?IS_HANDLE(Id) ->
    Start = case More of [] -> 0; [undefined | _] -> 0; [I | _] -> I end,
    #view{buffer = Buffer, storage = Storage, kind = Kind, size = Size, offset = Offset,
          len = Len} = View,
    case ?IS_INT(Start) andalso Start >= 0 andalso source(St, Id, Kind) of
        {?SOME, Bytes} when Start * Size + byte_size(Bytes) =< Len * Size ->
            {undefined, written(St, Buffer, Storage, Offset + Start * Size, Bytes)};
        _ -> not_plain
    end;
typed(typed_array_prototype_subarray, St, View, _, Args) ->
    #view{buffer = Buffer, kind = Kind, size = Size, offset = Offset, len = Len,
          tracks = Tracks} = View,
    case range(Args, Len) of
        {From, Count} ->
            case usual_class(St, View) of
                none -> not_plain;
                Pair ->
                    Length = case Tracks andalso ends_with_the_array(Args) of
                        true -> ?NONE;
                        false -> {?SOME, Count}
                    end,
                    new_object(St, {?TYPEDARRAYOBJ_TAG, Buffer, Kind,
                                    Offset + From * Size, Length}, Pair)
            end;
        _ -> not_plain
    end;
typed(typed_array_prototype_slice, St, View, _, Args) ->
    #view{storage = Storage, kind = Kind, size = Size, offset = Offset, len = Len} = View,
    case range(Args, Len) of
        {From, Count} ->
            case usual_class(St, View) of
                none -> not_plain;
                Pair ->
                    Bytes = read(Storage, Offset + From * Size, Count * Size),
                    Buffers = element(?REALM_ARRAY_BUFFER, element(?AGENT_REALM, St)),
                    {Buffer, St1} = new_buffer(St, Buffers, Bytes),
                    new_object(St1, {?TYPEDARRAYOBJ_TAG, Buffer, Kind, 0, {?SOME, Count}}, Pair)
            end;
        _ -> not_plain
    end;
typed(typed_array_prototype_fill, St, View, This, [V | Args]) ->
    #view{buffer = Buffer, storage = Storage, kind = Kind, size = Size, offset = Offset,
          len = Len} = View,
    case range(Args, Len) of
        {From, Count} ->
            case ?ELEMENTS:encode(Kind, [V]) of
                {?SOME, Bytes} ->
                    Filled = binary:copy(Bytes, Count),
                    {This, written(St, Buffer, Storage, Offset + From * Size, Filled)};
                ?NONE -> not_plain
            end;
        _ -> not_plain
    end;
typed(typed_array_prototype_index_of, St, View, _, [V | More]) ->
    case first(View, V, More, false) of
        miss -> not_plain;
        Idx -> {Idx, St}
    end;
typed(typed_array_prototype_includes, St, View, _, [V | More]) ->
    case first(View, V, More, true) of
        miss -> not_plain;
        Idx -> {Idx >= 0, St}
    end;
typed(typed_array_prototype_last_index_of, St, View, _, [V]) ->
    #view{storage = Storage, kind = Kind, offset = Offset, len = Len} = View,
    {?SEARCH:find_last(Kind, Storage, Offset, Len, V), St};
typed(typed_array_prototype_at, St, View, _, [I | _]) when ?IS_INT(I) ->
    #view{storage = Storage, kind = Kind, size = Size, offset = Offset, len = Len} = View,
    case if I < 0 -> Len + I; true -> I end of
        Idx when Idx >= 0, Idx < Len ->
            [V] = ?ELEMENTS:values(Kind, read(Storage, Offset + Idx * Size, Size)),
            {V, St};
        _ -> {undefined, St}
    end;
typed(typed_array_prototype_join, St, View, _, Args) ->
    Separator = case Args of [] -> <<",">>; [undefined | _] -> <<",">>; [S | _] -> S end,
    #view{storage = Storage, kind = Kind, size = Size, offset = Offset, len = Len} = View,
    case ?IS_STR(Separator)
        andalso ?ELEMENTS:join(Kind, read(Storage, Offset, Len * Size), 0, Separator,
                                ?MAX_STRING_BYTES) of
        {joined, Text} -> {Text, St};
        _ -> not_plain
    end;
typed(typed_array_prototype_copy_within, St, View, This, [To | Args]) ->
    #view{buffer = Buffer, storage = Storage, size = Size, offset = Offset, len = Len} = View,
    case {relative(To, miss, Len), range(Args, Len)} of
        {At, {From, Count}} when is_integer(At) ->
            Bytes = read(Storage, Offset + From * Size, min(Count, Len - At) * Size),
            {This, written(St, Buffer, Storage, Offset + At * Size, Bytes)};
        _ -> not_plain
    end;
typed(typed_array_prototype_reverse, St, View, This, _) ->
    #view{buffer = Buffer, storage = Storage, size = Size, offset = Offset, len = Len} = View,
    Bytes = ?ELEMENTS:reversed(Size, read(Storage, Offset, Len * Size)),
    {This, written(St, Buffer, Storage, Offset, Bytes)};
typed(_, _, _, _, _) -> not_plain.

first(#view{storage = Storage, kind = Kind, offset = Offset, len = Len}, V, More, NanToo) ->
    case relative(case More of [] -> 0; [I | _] -> I end, 0, Len) of
        miss -> miss;
        From -> ?SEARCH:find(Kind, Storage, Offset, From, Len, V, NanToo)
    end.

%% what an object holds as elements of Kind, where reading it runs no code
source(St, Id, Kind) ->
    case view(St, Id) of
        #view{kind = Own, storage = Storage, size = Size, offset = Offset, len = Len}
          when element(1, Own) =:= element(1, Kind) ->
            {?SOME, ?ELEMENTS:converted(Own, Kind, read(Storage, Offset, Len * Size))};
        #view{} -> ?NONE;
        not_plain -> plain_array(element(?AGENT_CELLS, St), Id, Kind)
    end.

plain_array(Cells, Id, Kind) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SARRAY_TAG, Items, _} ->
            ?ELEMENTS:encode_elements(Kind, {?ELEMS_DENSE, Items}, ?ITEM_COUNT(Items));
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, Els, _} when map_size(Props) =:= 0 ->
            ?ELEMENTS:encode_elements(Kind, Els, Len);
        _ -> ?NONE
    end.

%% the builtin that slice and subarray make another of, or none if the program's code
%% has a say in that
usual_class(St, #view{id = Id, kind = Kind}) ->
    {_, ByKind} = element(?REALM_TYPED_ARRAYS, element(?AGENT_REALM, St)),
    Pair = map_get(Kind, ByKind),
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_species_ffi:own_class(Cells, Id, Pair)
        andalso arc_rt_species_ffi:species_inherited(St, Pair) of
        true -> Pair;
        false -> none
    end.

%% the elements of a DataView

element_size({view_num, Element}) ->
    case Element of
        view_float64 -> 8;
        view_int32 -> 4;
        view_uint32 -> 4;
        view_float32 -> 4;
        view_int8 -> 1;
        view_uint8 -> 1;
        _ -> 2
    end;
element_size({view_big, _}) -> 8.

-define(READ(Segment, LittleSegment),
        case Little of
            true -> <<V:LittleSegment>> = Bytes, {V, St};
            false -> <<V:Segment>> = Bytes, {V, St}
        end).

value({view_num, Element}, Little, Bytes, St) ->
    case Element of
        view_uint8 -> ?READ(8, 8);
        view_int8 -> ?READ(8/signed, 8/signed);
        view_uint16 -> ?READ(16, 16/little);
        view_int16 -> ?READ(16/signed, 16/little-signed);
        view_uint32 -> ?READ(32, 32/little);
        view_int32 -> ?READ(32/signed, 32/little-signed);
        view_float64 -> float_value(ordered(Bytes, Little), St);
        view_float32 -> float_value(ordered(Bytes, Little), St);
        view_float16 -> not_plain
    end;
value({view_big, view_big_int64}, Little, Bytes, St) ->
    <<V:64/signed>> = ordered(Bytes, Little),
    {{js_bigint, V}, St};
value(_, Little, Bytes, St) ->
    <<V:64>> = ordered(Bytes, Little),
    {{js_bigint, V}, St}.

%% nan and the infinities are no floats to erlang
float_value(<<V:64/float>>, St) -> {V, St};
float_value(<<V:32/float>>, St) -> {V, St};
float_value(_, _) -> not_plain.

ordered(Bytes, false) -> Bytes;
ordered(Bytes, true) -> turned(Bytes).

turned(<<V:64>>) -> <<V:64/little>>;
turned(<<V:32>>) -> <<V:32/little>>;
turned(<<V:16>>) -> <<V:16/little>>;
turned(Byte) -> Byte.

%% V as little-endian bytes, or miss. A segment keeps the low bits, as the
%% conversions wrap
chunk({view_num, Element}, V) when ?IS_NUM(V) ->
    case Element of
        view_float64 -> <<V:64/little-float>>;
        view_float32 when abs(V) < 3.0e38 -> <<V:32/little-float>>;
        view_float32 -> miss;
        view_float16 -> miss;
        _ when abs(V) < ?MOST_WRAPPED -> integer_chunk(element_size({view_num, Element}), trunc(V));
        _ -> miss
    end;
chunk({view_big, _}, {js_bigint, N}) -> <<N:64/little>>;
chunk(_, _) -> miss.

integer_chunk(1, V) -> <<V:8>>;
integer_chunk(2, V) -> <<V:16/little>>;
integer_chunk(4, V) -> <<V:32/little>>.
