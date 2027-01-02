%% Methods of typed arrays and ArrayBuffer, for arguments that need no
%% conversion and buffers that nobody else writes to. Each gives {value, agent}, or
%% not_plain where the general method has to run
-module(arc_rt_typed_calls_ffi).
-export([method/4, new/4, made/3, is_usual/3]).

-include("../arc_rt_layout.hrl").

-compile({inline, [kind/2, total/1]}).

-define(BUFFER, 'arc@rt@buffer').
-define(ELEMENTS, arc_rt_typed_elements_ffi).
-define(SEARCH, arc_rt_typed_search_ffi).
-define(SORT, arc_rt_number_sort_ffi).
%% the most that a new array copies here
-define(QUICK_BYTES, 65536).
-define(QUICK_ZEROS, 128).
%% a typed array whose length is right, and the storage of its buffer
-record(view, {id, buffer, storage, kind, size, offset, len, tracks}).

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
        Which =:= typed_array_prototype_sort orelse
        Which =:= typed_array_prototype_to_sorted orelse
        Which =:= typed_array_prototype_to_reversed orelse
        Which =:= typed_array_prototype_with orelse
        Which =:= typed_array_prototype_reverse) ->
    case view(St, Id) of
        #view{} = View -> typed(Which, St, View, This, Args);
        _ -> not_plain
    end;
method(St, {typed_array_n, Which}, Id, _)
  when ?IS_HANDLE(Id),
       (Which =:= typed_array_get_buffer orelse
        Which =:= typed_array_get_byte_length orelse
        Which =:= typed_array_get_byte_offset) ->
    case view(St, Id) of
        #view{buffer = Buffer} when Which =:= typed_array_get_buffer -> {Buffer, St};
        #view{offset = Offset} when Which =:= typed_array_get_byte_offset -> {Offset, St};
        #view{len = Len, size = Size} -> {Len * Size, St};
        not_plain -> not_plain
    end;
method(St, {array_buffer_n, array_buffer_get_byte_length}, Id, _) when ?IS_HANDLE(Id) ->
    case kind(element(?AGENT_CELLS, St), Id) of
        {?ARRAYBUFFEROBJ_TAG, Storage} when element(1, Storage) =/= shared ->
            case total(Storage) of
                miss -> not_plain;
                Len -> {Len, St}
            end;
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

%% §23.2.5.1 for the constructor Fn of Kind by itself: with a few zeros, over a
%% buffer, or with the elements of another typed array
new(St, Kind, Fn, [Of | More]) when Of =< ?QUICK_ZEROS, ?IS_INT(Of), Of >= 0; ?IS_HANDLE(Of) ->
    Realm = element(?AGENT_REALM, St),
    {_, ByKind} = element(?REALM_TYPED_ARRAYS, Realm),
    case ByKind of
        #{Kind := {?BUILTINPAIR_TAG, _, Fn} = Pair} when ?IS_HANDLE(Of) ->
            case kind(element(?AGENT_CELLS, St), Of) of
                {?ARRAYBUFFEROBJ_TAG, Storage} -> over(St, Kind, Pair, Of, Storage, More);
                {?TYPEDARRAYOBJ_TAG, _, _, _, _} ->
                    case source(St, Of, Kind) of
                        {?SOME, Bytes} when is_binary(Bytes), byte_size(Bytes) =< ?QUICK_BYTES ->
                            holding(St, Realm, Kind, Pair, Bytes);
                        _ -> not_plain
                    end;
                _ -> not_plain
            end;
        #{Kind := {?BUILTINPAIR_TAG, _, Fn} = Pair} ->
            holding(St, Realm, Kind, Pair, <<0:(Of * ?ELEMENTS:size_of(Kind))/unit:8>>);
        _ -> not_plain
    end;
new(_, _, _, _) -> not_plain.

%% a new array of Kind with the elements in Bytes, no more than another one has
made(St, Kind, Bytes) ->
    Realm = element(?AGENT_REALM, St),
    {_, ByKind} = element(?REALM_TYPED_ARRAYS, Realm),
    holding(St, Realm, Kind, map_get(Kind, ByKind), Bytes).

holding(St, Realm, Kind, Pair, Bytes) ->
    {Buffer, St1} = new_buffer(St, element(?REALM_ARRAY_BUFFER, Realm), Bytes),
    Count = byte_size(Bytes) div ?ELEMENTS:size_of(Kind),
    new_object(St1, {?TYPEDARRAYOBJ_TAG, Buffer, Kind, 0, {?SOME, Count}}, Pair).

over(St, Kind, Pair, Buffer, Storage, More) ->
    {From, Count} = case More of
        [] -> {0, undefined};
        [undefined] -> {0, undefined};
        [At] -> {At, undefined};
        [undefined, N | _] -> {0, N};
        [At, N | _] -> {At, N}
    end,
    Size = ?ELEMENTS:size_of(Kind),
    case not resizable(Storage) andalso total(Storage) of
        Total when is_integer(Total), ?IS_INT(From), From >= 0, From rem Size =:= 0 ->
            Len = case Count of
                undefined when Total rem Size =:= 0 -> (Total - From) div Size;
                _ when ?IS_INT(Count) -> Count;
                _ -> -1
            end,
            case Len >= 0 andalso From + Len * Size =< Total of
                true ->
                    new_object(St, {?TYPEDARRAYOBJ_TAG, Buffer, Kind, From, {?SOME, Len}}, Pair);
                false -> not_plain
            end;
        _ -> not_plain
    end.

resizable({bytes, _, Max}) -> Max =/= ?NONE;
resizable(Storage) when element(1, Storage) =:= chunked -> element(4, Storage) =/= ?NONE;
resizable(_) -> true.

%% the views

kind(Cells, Id) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?STYPEDARRAY_TAG, Buffer, Kind, Offset, Len, _} ->
            {?TYPEDARRAYOBJ_TAG, Buffer, Kind, Offset, {?SOME, Len}};
        {?SBUFFER_TAG, Bytes, _} -> {?ARRAYBUFFEROBJ_TAG, {bytes, Bytes, ?NONE}};
        {?SOBJECT_TAG, Kind, _, _, _, _} -> Kind;
        _ -> none
    end.

%% the bytes of a buffer, or miss where it is shared, immutable or detached
total({bytes, Bin, _}) when is_binary(Bin) -> byte_size(Bin);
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

read(_, _, 0) -> <<>>;
read({bytes, Bin, _}, From, Count) -> binary:part(Bin, From, Count);
read(Storage, From, Count) ->
    {Bin, At} = arc_rt_buffer_ffi:locate(Storage, From, Count),
    binary:part(Bin, At, Count).

written(St, _, _, _, <<>>) -> St;
written(St, Buffer, Storage, At, Bytes) ->
    {?SOME, Storage1} = ?BUFFER:region_written(Storage, At, Bytes),
    arc_rt_buffer_ffi:stored(St, Buffer, Storage1).

new_object(St, Kind, Pair) ->
    'arc@rt@builtins@realm_ops':alloc_object(St, Kind, element(?BUILTINPAIR_PROTOTYPE, Pair)).

new_buffer(St, Pair, Bytes) ->
    Storage = {bytes, arc_bytes_ffi:kept(Bytes), ?NONE},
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
        {?SOME, Bytes} when is_binary(Bytes), Start * Size + byte_size(Bytes) =< Len * Size ->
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
                    Filled = arc_rt_utf8_ffi:repeat(Bytes, Count),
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
typed(Which, St, View, This, Args)
  when Args =:= [], Which =:= typed_array_prototype_sort;
       hd(Args) =:= undefined, Which =:= typed_array_prototype_sort ->
    #view{buffer = Buffer, storage = Storage, kind = Kind, size = Size, offset = Offset,
          len = Len} = View,
    Bytes = ?SORT:sort(Kind, read(Storage, Offset, Len * Size)),
    {This, written(St, Buffer, Storage, Offset, Bytes)};
typed(Which, St, View, _, Args)
  when Args =:= [], Which =:= typed_array_prototype_to_sorted;
       hd(Args) =:= undefined, Which =:= typed_array_prototype_to_sorted ->
    #view{storage = Storage, kind = Kind, size = Size, offset = Offset, len = Len} = View,
    made(St, Kind, ?SORT:sort(Kind, read(Storage, Offset, Len * Size)));
typed(typed_array_prototype_to_reversed, St, View, _, _) ->
    #view{storage = Storage, kind = Kind, size = Size, offset = Offset, len = Len} = View,
    made(St, Kind, ?ELEMENTS:reversed(Size, read(Storage, Offset, Len * Size)));
typed(typed_array_prototype_with, St, View, _, [I, V | _]) when ?IS_INT(I) ->
    #view{storage = Storage, kind = Kind, size = Size, offset = Offset, len = Len} = View,
    At = if I < 0 -> Len + I; true -> I end,
    case At >= 0 andalso At < Len andalso ?ELEMENTS:encode(Kind, [V]) of
        {?SOME, Bytes} ->
            Before = read(Storage, Offset, At * Size),
            After = read(Storage, Offset + (At + 1) * Size, (Len - At - 1) * Size),
            made(St, Kind, <<Before/binary, Bytes/binary, After/binary>>);
        _ -> not_plain
    end;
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

%% whether that is so for the typed array Id
is_usual(St, Id, Kind) -> usual_class(St, #view{id = Id, kind = Kind}) =/= none.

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
