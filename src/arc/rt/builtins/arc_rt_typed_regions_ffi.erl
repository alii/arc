%% What typed arrays do with a run of their elements when nobody can tell how: they hold
%% numbers, have a fixed length that their buffer has room for, and the arguments are
%% plain. Everything else gets none, and goes the general way
-module(arc_rt_typed_regions_ffi).
-export([slice/3, subarray/3, set/3, fill/3, copy_within/3, slice_buffer/4]).

-include("../arc_rt_layout.hrl").

-define(VIEW(Buf, Kind, Offset, Len),
        {?TYPEDARRAYOBJ_TAG, Buf, {num_kind, _} = Kind, Offset, {?SOME, Len}}).

%% §23.2.3.27, {some, {Kind, {some, Prototype}, Bytes}} of the array to make
slice(St, This, Args) ->
    case copyable(St, This) of
        {?VIEW(Buf, Kind, Offset, Len), Class} ->
            case range(Args, Len) of
                none -> ?NONE;
                {From, Count} ->
                    Size = width(Kind),
                    Bytes = read(St, Buf, Offset + From * Size, Count * Size),
                    {?SOME, {Kind, element(?BUILTINPAIR_AS_PROTO, Class), Bytes}}
            end;
        none -> ?NONE
    end.

%% §23.2.3.30, {some, {View, {some, Prototype}}} of the array to make
subarray(St, This, Args) ->
    case copyable(St, This) of
        {?VIEW(Buf, Kind, Offset, Len), Class} ->
            case range(Args, Len) of
                none -> ?NONE;
                {From, Count} ->
                    {?SOME, {?VIEW(Buf, Kind, Offset + From * width(Kind), Count),
                             element(?BUILTINPAIR_AS_PROTO, Class)}}
            end;
        none -> ?NONE
    end.

%% §23.2.3.26 from another typed array or from a plain array, {some, Agent}
set(St, This, [Source | More]) when ?IS_HANDLE(Source) ->
    Cells = element(?AGENT_CELLS, St),
    case {view(Cells, This), arc_rt_arena_ffi:get(Source, Cells), More} of
        {none, _, _} -> ?NONE;
        {View, From, []} -> set_at(St, Cells, View, From, 0);
        {View, From, [undefined | _]} -> set_at(St, Cells, View, From, 0);
        {View, From, [At | _]} when ?IS_INT(At), At >= 0 ->
            set_at(St, Cells, View, From, At);
        _ -> ?NONE
    end;
set(_, _, _) -> ?NONE.

set_at(St, _, ?VIEW(_, Kind, _, _) = View, {?SARRAY_TAG, Items, _}, At) ->
    Count = ?ITEM_COUNT(Items),
    case arc_rt_typed_elements_ffi:encode_elements(Kind, {?ELEMS_DENSE, Items}, Count) of
        {?SOME, Bytes} -> put(St, View, At, Count, Bytes);
        ?NONE -> ?NONE
    end;
set_at(St, Cells, ?VIEW(_, Kind, _, _) = View,
       {?SOBJECT_TAG, ?VIEW(Buf, Kind1, Offset, Len) = Source, _, _, _, _}, At) ->
    case arc_rt_buffer_ffi:is_in_bounds(Cells, Source) of
        true ->
            Bytes = read(St, Buf, Offset, Len * width(Kind1)),
            put(St, View, At, Len, arc_rt_typed_elements_ffi:converted(Kind1, Kind, Bytes));
        false -> ?NONE
    end;
set_at(St, Cells, View, {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, Proto}, At) ->
    set_at(St, Cells, View,
           {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, {?SOME, Proto},
            #{}, ?ELEMS_NONE, true}, At);
set_at(_, _, _, _, _) -> ?NONE.

%% §23.2.3.9, {some, Agent}
fill(St, This, [Value | More]) when ?IS_NUM(Value) ->
    case view(element(?AGENT_CELLS, St), This) of
        none -> ?NONE;
        ?VIEW(_, Kind, _, Len) = View ->
            case range(More, Len) of
                none -> ?NONE;
                {From, Count} ->
                    One = arc_rt_typed_elements_ffi:append(Kind, <<>>, Value),
                    put(St, View, From, Count, arc_rt_utf8_ffi:repeat(One, Count))
            end
    end;
fill(_, _, _) -> ?NONE.

%% §23.2.3.6, {some, Agent}
copy_within(St, This, [To | More]) ->
    case view(element(?AGENT_CELLS, St), This) of
        none -> ?NONE;
        ?VIEW(Buf, Kind, Offset, Len) = View ->
            case {from(To, 0, Len), range(More, Len)} of
                {At, {From, Count}} when is_integer(At) ->
                    Fits = min(Count, Len - At),
                    Width = width(Kind),
                    Bytes = read(St, Buf, Offset + From * Width, Fits * Width),
                    put(St, View, At, Fits, Bytes);
                _ -> ?NONE
            end
    end;
copy_within(_, _, _) -> ?NONE.

%% §25.1.6.7 for a buffer that isn't shared, {some, Bytes} of the one to make
slice_buffer(St, {?BUILTINPAIR_TAG, Proto, _, _} = Class, This, Args) when ?IS_HANDLE(This) ->
    case arc_rt_arena_ffi:get(This, element(?AGENT_CELLS, St)) of
        {?SBUFFER_TAG, Bytes, Proto} -> part(St, Class, Args, Bytes);
        {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, {bytes, Bytes, _}}, {?SOME, Proto}, Props, _, _}
          when map_size(Props) =:= 0 -> part(St, Class, Args, Bytes);
        _ -> ?NONE
    end;
slice_buffer(_, _, _, _) -> ?NONE.

part(St, Class, Args, Bytes) ->
    case arc_rt_species_ffi:species_intact(St, Class) andalso range(Args, byte_size(Bytes)) of
        {From, Count} -> {?SOME, binary_part(Bytes, From, Count)};
        _ -> ?NONE
    end.

put(St, ?VIEW(_, _, _, Len), At, 0, _) when At =< Len -> {?SOME, St};
put(St, ?VIEW(Buf, Kind, Offset, Len), At, Count, Bytes) when At + Count =< Len ->
    {?SOME, 'arc@rt@buffer':write_region(St, Buf, Offset + At * width(Kind), Bytes)};
put(_, _, _, _, _) -> ?NONE.

%% §7.1.5 for where a run starts and ends, as {Start, Count}
range(_, none) -> none;
range([], Len) -> {0, Len};
range([From], Len) -> range(from(From, 0, Len), Len, Len);
range([From, To | _], Len) -> range(from(From, 0, Len), from(To, Len, Len), Len).

range(From, To, _) when is_integer(From), is_integer(To) -> {From, max(To - From, 0)};
range(_, _, _) -> none.

from(undefined, Default, _) -> Default;
from(At, _, Len) when ?IS_INT(At), At < 0 -> max(Len + At, 0);
from(At, _, Len) when ?IS_INT(At) -> min(At, Len);
from(_, _, _) -> none.

view(Cells, This) when ?IS_HANDLE(This) ->
    case arc_rt_arena_ffi:get(This, Cells) of
        {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, _} ->
            in_bounds(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}});
        {?SOBJECT_TAG, ?VIEW(_, _, _, _) = View, _, _, _, _} -> in_bounds(Cells, View);
        _ -> none
    end;
view(_, _) -> none.

in_bounds(Cells, View) ->
    case arc_rt_buffer_ffi:is_in_bounds(Cells, View) of
        true -> View;
        false -> none
    end.

%% {one whose species is the engine's own class for its kind, that class}
copyable(St, This) when ?IS_HANDLE(This) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(This, Cells) of
        {?STYPEDARRAY_TAG, Buf, {num_kind, _} = Kind, Offset, Len, Proto} ->
            View = ?VIEW(Buf, Kind, Offset, Len),
            {_, #{?KIND_NAME(Kind) := Class}} = element(?REALM_TYPED_ARRAYS, element(?AGENT_REALM, St)),
            case element(?BUILTINPAIR_PROTOTYPE, Class) =:= Proto
                     andalso arc_rt_species_ffi:species_inherited(St, Class)
                     andalso in_bounds(Cells, View) of
                ?VIEW(_, _, _, _) -> {View, Class};
                _ -> none
            end;
        _ -> none
    end;
copyable(_, _) -> none.

read(St, Buf, Offset, Count) ->
    case ?STORAGE_IN(arc_rt_arena_ffi:get(Buf, element(?AGENT_CELLS, St))) of
        Bin when is_binary(Bin) -> binary_part(Bin, Offset, Count);
        {bytes, Bin, _} -> binary_part(Bin, Offset, Count);
        Storage -> arc_rt_buffer_ffi:read_region(Storage, Offset, Count)
    end.

width({num_kind, Kind}) -> arc_rt_buffer_ffi:size_of(Kind).
