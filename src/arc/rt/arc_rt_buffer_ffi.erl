%% a buffer written a little at a time is a tree of fixed-size blocks, so a
%% write copies only one. A block is its bytes or, once written, a tuple of
%% pieces of them. A piece that is written twice in a row is then kept beside
%% the tree until another one is written
-module(arc_rt_buffer_ffi).
-export([chunked/2, zeros/1, kept/1, join/1, locate/3, read_region/3, write_region/3, update/4,
         storage/2, stored/3, element_at/5, next_element/3, number_at/3, elements_from/3,
         is_in_bounds/2, size_of/1, with_element/6]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-compile({inline, [uint8/2, size_bits/1, in_bounds/4, pieces/1, piece/2, settled/5, made_whole/2]}).

-define(BLOCK_BITS, 10).
-define(IN_BLOCK(Off), ((Off) band 1023)).
%% a piece of 64 bytes lives on the process heap, so replacing it is cheap. past
%% some size the collector is better off not copying the bytes around, and only
%% the block that is being written is in pieces
-define(PIECE_BITS, 6).
-define(IN_PIECE(Off), ((Off) band 63)).
-define(PIECE_NO(Off), ((Off) bsr ?PIECE_BITS)).
-define(IN_ONE_PIECE(Off, Len), (?IN_PIECE(Off) + Len =< 1 bsl ?PIECE_BITS)).
-define(SLOT(PieceNo), (((PieceNo) band 15) + 1)).
-define(TAKES_PIECES(Total), ((Total) =< 262144)).
%% {Tree, Written} after a write at Off. New says what becomes of the block or piece
%% Old, where it is at From
-define(WRITE_IN_TREE(Tree, Total, Written, Off, New),
        begin
            Ix = (Off) bsr ?BLOCK_BITS,
            case arc_tree_array_ffi:get_or_hole(Ix, Tree) of
                %% the next write can be anywhere, so this block stays whole for now
                Old when is_binary(Old), Ix =/= Written, not ?TAKES_PIECES(Total) ->
                    From = ?IN_BLOCK(Off),
                    {arc_tree_array_ffi:set(Ix, New, made_whole(Written, Tree)), Ix};
                Held ->
                    Pieces = pieces(Held),
                    Slot = ?SLOT(?PIECE_NO(Off)),
                    Old = element(Slot, Pieces),
                    From = ?IN_PIECE(Off),
                    {arc_tree_array_ffi:set(Ix, setelement(Slot, Pieces, New), Tree), -Ix - 1}
            end
        end).
-define(BLOCK(Off, Tree), arc_tree_array_ffi:get_or_hole((Off) bsr ?BLOCK_BITS, Tree)).

%% Chunked in types.gleam. Last is piece number At, and the tree has an older one.
%% A negative At is ?IN_TREE of the last piece written, which is there like the others
-define(CHUNKED(Tree, Total, Max, Written, At, Last), {chunked, Tree, Total, Max, Written, At, Last}).
-define(IN_TREE(PieceNo), (-1 - (PieceNo))).

chunked(Bin, Max) ->
    Tree = arc_tree_array_ffi:trie_from_list(cut(Bin, 1 bsl ?BLOCK_BITS)),
    ?CHUNKED(Tree, byte_size(Bin), Max, 0, ?IN_TREE(0), <<>>).

-define(STORAGE_AT(Cells, Buf), ?STORAGE_IN(arena_get(Buf, Cells))).

%% the last part may be short, and an empty buffer is one empty part
cut(Bin, Size) ->
    case Bin of
        <<Part:Size/binary, Rest/binary>> when Rest =/= <<>> -> [Part | cut(Rest, Size)];
        _ -> [Bin]
    end.

zeros(Size) ->
    Blocks = ((Size - 1) bsr ?BLOCK_BITS) + 1,
    Block = <<0:(8 bsl ?BLOCK_BITS)>>,
    Tree = arc_tree_array_ffi:filled_in_parts(Blocks, Block),
    case ?IN_BLOCK(Size) of
        0 -> Tree;
        Last -> arc_tree_array_ffi:set(Blocks - 1, binary:part(Block, 0, Last), Tree)
    end.

kept(Bin) ->
    case shares_little(Bin) of
        true -> Bin;
        false -> binary:copy(Bin)
    end.

shares_little(Bin) ->
    %% atomvm can't tell
    erlang:system_info(machine) =:= "BEAM"
        andalso binary:referenced_byte_size(Bin) =< 2 * byte_size(Bin).

pieces(Block) when is_binary(Block) -> list_to_tuple(cut(Block, 1 bsl ?PIECE_BITS));
pieces(Block) -> Block.

bytes(Block) when is_binary(Block) -> Block;
bytes(Block) -> iolist_to_binary(tuple_to_list(Block)).

piece(Block, Off) when is_binary(Block) ->
    From = ?IN_BLOCK(Off) - ?IN_PIECE(Off),
    binary_part(Block, From, min(1 bsl ?PIECE_BITS, byte_size(Block) - From));
piece(Block, Off) -> element(?SLOT(?PIECE_NO(Off)), Block).

%% {Tree, Written} with the last piece in the tree too
settled(Tree, _, Written, At, _) when At < 0 -> {Tree, Written};
settled(Tree, Total, Written, At, Last) ->
    ?WRITE_IN_TREE(Tree, Total, Written, At bsl ?PIECE_BITS,
                   with_piece(Old, From, Last)).

with_piece(Bin, 0, Piece) when byte_size(Piece) =:= byte_size(Bin) -> Piece;
with_piece(Bin, At, Piece) -> spliced(Bin, At, Piece).

made_whole(Written, Tree) when Written >= 0 -> Tree;
made_whole(Written, Tree) ->
    Ix = -Written - 1,
    arc_tree_array_ffi:set(Ix, bytes(arc_tree_array_ffi:get_or_hole(Ix, Tree)), Tree).

%% a binary of its own, that doesn't keep all that Part is from
spliced(Bin, At, Part) ->
    After = At + byte_size(Part),
    Rest = binary_part(Bin, After, byte_size(Bin) - After),
    <<Bin:At/binary, Part/binary, Rest/binary>>.

join(?CHUNKED(Tree, Total, _, Written, At, Last)) ->
    {Tree1, _} = settled(Tree, Total, Written, At, Last),
    iolist_to_binary(iodata(arc_tree_array_ffi:to_list(Tree1))).

iodata([Block | Blocks]) when is_binary(Block) -> [Block | iodata(Blocks)];
iodata([Block | Blocks]) -> [tuple_to_list(Block) | iodata(Blocks)];
iodata([]) -> [].

%% returns the bytes at [Off, Off+Len) as {Binary, OffsetInBinary}. A range
%% inside one piece or whole block returns that, so nothing is copied
locate(?CHUNKED(Tree, Total, _, Written, At, Last), Off, Len) ->
    From = ?PIECE_NO(Off),
    if
        At < From; Off + Len =< At bsl ?PIECE_BITS -> locate_in(Tree, Off, Len);
        At =:= From, ?IN_ONE_PIECE(Off, Len) -> {Last, ?IN_PIECE(Off)};
        true -> locate_in(element(1, settled(Tree, Total, Written, At, Last)), Off, Len)
    end.

locate_in(Tree, Off, Len) when ?IN_BLOCK(Off) + Len =< 1 bsl ?BLOCK_BITS ->
    case ?BLOCK(Off, Tree) of
        Block when is_binary(Block) -> {Block, ?IN_BLOCK(Off)};
        Block when ?IN_ONE_PIECE(Off, Len) -> {piece(Block, Off), ?IN_PIECE(Off)};
        Block -> {bytes(Block), ?IN_BLOCK(Off)}
    end;
locate_in(Tree, Off, Len) -> {iolist_to_binary(parts(Tree, Off, Off + Len)), 0}.

read_region(_, _, 0) -> <<>>;
read_region(Chunked, Off, Len) ->
    {Bin, At} = locate(Chunked, Off, Len),
    binary:part(Bin, At, Len).

parts(_, End, End) -> [];
parts(Tree, Off, End) ->
    Len = min(End - Off, (1 bsl ?BLOCK_BITS) - ?IN_BLOCK(Off)),
    {Bin, At} = locate_in(Tree, Off, Len),
    [binary:part(Bin, At, Len) | parts(Tree, Off + Len, End)].

write_region(Chunked, _, <<>>) -> Chunked;
write_region(Chunked, Off, Bin) when ?IN_ONE_PIECE(Off, byte_size(Bin)) ->
    update(Chunked, Off, byte_size(Bin), fun(Old, At) -> spliced(Old, At, Bin) end);
write_region(?CHUNKED(Tree, Total, Max, Written, At, Last), Off, Bin) ->
    {Tree1, Written1} = settled(Tree, Total, Written, At, Last),
    %% whole blocks of it go in as they are
    Bin1 = if
        byte_size(Bin) >= 1 bsl ?BLOCK_BITS -> kept(Bin);
        true -> Bin
    end,
    ?CHUNKED(write_blocks(Tree1, Total, Off, Bin1), Total, Max, Written1,
             ?IN_TREE(?PIECE_NO(Off)), <<>>).

write_blocks(Tree, _, _, <<>>) -> Tree;
write_blocks(Tree, Total, Off, Bin) ->
    Len = min(byte_size(Bin), (1 bsl ?BLOCK_BITS) - ?IN_BLOCK(Off)),
    <<Part:Len/binary, Rest/binary>> = Bin,
    Block = case Len of
        1 bsl ?BLOCK_BITS -> Part;
        _ ->
            case ?BLOCK(Off, Tree) of
                Pieces when ?TAKES_PIECES(Total), ?IN_ONE_PIECE(Off, Len) ->
                    Slot = ?SLOT(?PIECE_NO(Off)),
                    Tuple = pieces(Pieces),
                    setelement(Slot, Tuple, spliced(element(Slot, Tuple), ?IN_PIECE(Off), Part));
                Whole -> spliced(bytes(Whole), ?IN_BLOCK(Off), Part)
            end
    end,
    write_blocks(arc_tree_array_ffi:set(Off bsr ?BLOCK_BITS, Block, Tree), Total, Off + Len, Rest).

%% Write(Binary, OffsetInBinary) returns the whole binary with the Len bytes at Off set
update(?CHUNKED(Tree, Total, Max, Written, At, Last), Off, Len, Write)
  when ?IN_ONE_PIECE(Off, Len) ->
    case ?PIECE_NO(Off) of
        At -> ?CHUNKED(Tree, Total, Max, Written, At, Write(Last, ?IN_PIECE(Off)));
        Again when At =:= ?IN_TREE(Again) ->
            Piece = Write(piece(?BLOCK(Off, Tree), Off), ?IN_PIECE(Off)),
            ?CHUNKED(Tree, Total, Max, Written, Again, Piece);
        Other ->
            {Tree1, Written1} = settled(Tree, Total, Written, At, Last),
            {Tree2, Written2} = ?WRITE_IN_TREE(Tree1, Total, Written1, Off,
                                               Write(Old, From)),
            ?CHUNKED(Tree2, Total, Max, Written2, ?IN_TREE(Other), <<>>)
    end;
update(Chunked, Off, Len, Write) ->
    write_region(Chunked, Off, Write(read_region(Chunked, Off, Len), 0)).

%% {some, what the ArrayBuffer Buf has its bytes in}, or none
storage(St, Buf) when ?IS_HANDLE(Buf) ->
    case ?STORAGE_AT(element(?AGENT_CELLS, St), Buf) of
        none -> ?NONE;
        Bin when is_binary(Bin) -> {?SOME, {bytes, Bin, ?NONE}};
        Storage -> {?SOME, Storage}
    end.

%% the agent after that was replaced
stored(St, Buf, Storage) when ?IS_HANDLE(Buf) ->
    Cell = case arena_get(Buf, element(?AGENT_CELLS, St)) of
        {?SBUFFER_TAG, _, Proto} ->
            case Storage of
                {bytes, Bin, ?NONE} -> {?SBUFFER_TAG, Bin, Proto};
                _ ->
                    {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, Storage}, {?SOME, Proto}, #{},
                     ?ELEMS_NONE, true}
            end;
        {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, _}, _, _, _, _} = Was ->
            setelement(?SOBJECT_KIND, Was, {?ARRAYBUFFEROBJ_TAG, Storage})
    end,
    arc_rt_store_ffi:cell_set(St, Buf, Cell).

size_bits(int8_kind) -> 0;
size_bits(uint8_kind) -> 0;
size_bits(uint8_clamped_kind) -> 0;
size_bits(int16_kind) -> 1;
size_bits(uint16_kind) -> 1;
size_bits(float16_kind) -> 1;
size_bits(int32_kind) -> 2;
size_bits(uint32_kind) -> 2;
size_bits(float32_kind) -> 2;
size_bits(float64_kind) -> 3.

size_of(Kind) -> 1 bsl size_bits(Kind).

%% no buffer is longer, and knowing so saves the sums below the checks for bignums
-define(IS_SIZE(N), is_integer(N), 0 =< N, N < 1 bsl 53).
%% the element at Idx, whose size is 1 bsl Size, as At(Binary, OffsetInBinary) reads it
-define(READ(Size, At),
        begin
            End = Offset + Len * (1 bsl Size),
            Off = Offset + Idx * (1 bsl Size),
            case Storage of
                ?CHUNKED(Tree, Total, _, _, LastNo, Last) when End =< Total ->
                    case ?PIECE_NO(Off) of
                        LastNo -> At(Last, ?IN_PIECE(Off));
                        PieceNo ->
                            case ?BLOCK(Off, Tree) of
                                Block when is_tuple(Block) ->
                                    At(element(?SLOT(PieceNo), Block), ?IN_PIECE(Off));
                                Block -> At(Block, ?IN_BLOCK(Off))
                            end
                    end;
                _ when is_binary(Storage), End =< byte_size(Storage) -> At(Storage, Off);
                {bytes, Bytes, _} when End =< byte_size(Bytes) -> At(Bytes, Off);
                _ -> miss
            end
        end).

%% §10.4.5.17 for a number element inside a view of Len elements, else miss. a
%% view's offset is a multiple of its element size, so no element spans pieces.
%% Storage is as ?STORAGE_IN gives it
element_at(Storage, {num_kind, Kind}, Offset, Len, Idx)
  when ?IS_SIZE(Offset), ?IS_SIZE(Len), is_integer(Idx), 0 =< Idx, Idx < Len ->
    case Kind of
        uint8_kind -> ?READ(0, uint8);
        uint8_clamped_kind -> ?READ(0, uint8);
        int32_kind -> ?READ(2, int32);
        uint16_kind -> ?READ(1, uint16);
        float64_kind -> ?READ(3, float64);
        float32_kind -> ?READ(2, float32);
        float16_kind -> ?READ(1, float16);
        uint32_kind -> ?READ(2, uint32);
        int16_kind -> ?READ(1, int16);
        int8_kind -> ?READ(0, int8);
        _ -> miss
    end;
element_at(_, _, _, _, _) -> miss.

%% for a typed array of this kind, {ok, its element at Idx}, done when it has fewer,
%% or miss
next_element(Cells, {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, _}, Idx) ->
    Storage = ?STORAGE_AT(Cells, Buf),
    case element_at(Storage, Kind, Offset, Len, Idx) of
        miss when Idx >= Len ->
            case in_bounds(Storage, Kind, Offset, Len) of
                true -> done;
                false -> miss
            end;
        miss -> miss;
        V -> {ok, V}
    end;
next_element(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, Idx) ->
    next_element(Cells, ?WITHOUT_PROPERTIES(Buf, Kind, Offset, Len), Idx);
next_element(_, _, _) -> miss.

%% its element at Idx when it has that one and holds numbers, else miss
number_at(Cells, {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, _}, Idx) ->
    element_at(?STORAGE_AT(Cells, Buf), Kind, Offset, Len, Idx);
number_at(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, Idx) ->
    element_at(?STORAGE_AT(Cells, Buf), Kind, Offset, Len, Idx);
number_at(_, _, _) -> miss.

%% all its elements from Idx on, or miss
elements_from(Cells, {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, _}, Idx) ->
    Storage = ?STORAGE_AT(Cells, Buf),
    case in_bounds(Storage, Kind, Offset, Len) of
        false -> miss;
        true when is_binary(Storage), Kind =:= {num_kind, uint8_kind}, Idx =< Len ->
            binary_to_list(binary:part(Storage, Offset + Idx, Len - Idx));
        true -> elements(Storage, Kind, Offset, Len, Idx, Len - 1, [])
    end;
elements_from(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, Idx) ->
    elements_from(Cells, ?WITHOUT_PROPERTIES(Buf, Kind, Offset, Len), Idx);
elements_from(_, _, _) -> miss.

elements(_, _, _, _, From, Idx, Acc) when Idx < From -> Acc;
elements(Storage, Kind, Offset, Len, From, Idx, Acc) ->
    case element_at(Storage, Kind, Offset, Len, Idx) of
        miss -> miss;
        V -> elements(Storage, Kind, Offset, Len, From, Idx - 1, [V | Acc])
    end.

%% whether it has a fixed length, all of it within its buffer, and numbers in it
is_in_bounds(Cells, {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, _}) ->
    in_bounds(?STORAGE_AT(Cells, Buf), Kind, Offset, Len);
is_in_bounds(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}) ->
    in_bounds(?STORAGE_AT(Cells, Buf), Kind, Offset, Len);
is_in_bounds(_, _) -> false.

in_bounds(Storage, {num_kind, Kind}, Offset, Len) ->
    End = Offset + (Len bsl size_bits(Kind)),
    case Storage of
        _ when is_binary(Storage) -> End =< byte_size(Storage);
        {bytes, Bin, _} -> End =< byte_size(Bin);
        ?CHUNKED(_, Total, _, _, _, _) -> End =< Total;
        _ -> false
    end;
in_bounds(_, _, _, _) -> false.

%% which takes no memory, unlike matching. Atomvm gives the upper half as negative
-define(BYTE_AT(Bin, Off), (binary:at(Bin, Off) band 16#FF)).
-define(AT(Segment), begin <<_:Off/binary, Segment, _/binary>> = Bin, V end).
uint8(Bin, Off) -> ?BYTE_AT(Bin, Off).
int32(Bin, Off) -> ?AT(V:32/little-signed).
uint32(Bin, Off) -> ?AT(V:32/little).
uint16(Bin, Off) -> ?AT(V:16/little).
int16(Bin, Off) -> ?AT(V:16/little-signed).
int8(Bin, Off) -> ?AT(V:8/signed).
%% nan and the infinities do not match as floats
float64(Bin, Off) ->
    case Bin of
        <<_:Off/binary, V:64/float-little, _/binary>> -> V;
        <<_:Off/binary, 0:48, 16#F0, 16#7F, _/binary>> -> js_inf;
        <<_:Off/binary, 0:48, 16#F0, 16#FF, _/binary>> -> js_neg_inf;
        _ -> js_nan
    end.
float32(Bin, Off) ->
    case Bin of
        <<_:Off/binary, V:32/float-little, _/binary>> -> V;
        <<_:Off/binary, 0:16, 16#80, 16#7F, _/binary>> -> js_inf;
        <<_:Off/binary, 0:16, 16#80, 16#FF, _/binary>> -> js_neg_inf;
        _ -> js_nan
    end.
float16(Bin, Off) ->
    <<_:Off/binary, Bits:16/little, _/binary>> = Bin,
    arc_rt_typed_array_bytes_ffi:half(Bits).

%% §10.4.5.18 likewise, for a finite number; the storage after, else miss
with_element(Storage, {num_kind, Kind}, Offset, Len, Idx, V)
  when ?IS_SIZE(Offset), ?IS_SIZE(Len), is_integer(Idx), 0 =< Idx, Idx < Len,
       ?IS_NUM(V) ->
    Size = size_bits(Kind),
    Off = Offset + (Idx bsl Size),
    case Storage of
        ?CHUNKED(Tree, Total, Max, Written, At, Last) when Offset + (Len bsl Size) =< Total ->
            case ?PIECE_NO(Off) of
                At ->
                    Piece = encode(Kind, Last, ?IN_PIECE(Off), 1 bsl Size, V),
                    ?CHUNKED(Tree, Total, Max, Written, At, Piece);
                Again when At =:= ?IN_TREE(Again) ->
                    Before = piece(?BLOCK(Off, Tree), Off),
                    Piece = encode(Kind, Before, ?IN_PIECE(Off), 1 bsl Size, V),
                    ?CHUNKED(Tree, Total, Max, Written, Again, Piece);
                Other ->
                    {Tree1, Written1} = settled(Tree, Total, Written, At, Last),
                    {Tree2, Written2} = ?WRITE_IN_TREE(
                        Tree1, Total, Written1, Off,
                        encode(Kind, Old, From, 1 bsl Size, V)),
                    ?CHUNKED(Tree2, Total, Max, Written2, ?IN_TREE(Other), <<>>)
            end;
        _ when is_binary(Storage), byte_size(Storage) =< 64,
               Offset + (Len bsl Size) =< byte_size(Storage) ->
            encode(Kind, Storage, Off, 1 bsl Size, V);
        {bytes, Bin, Max} when byte_size(Bin) =< 64, Offset + (Len bsl Size) =< byte_size(Bin) ->
            {bytes, encode(Kind, Bin, Off, 1 bsl Size, V), Max};
        _ -> miss
    end;
with_element(_, _, _, _, _, _) -> miss.

%% sizing the first segment keeps this from being an append, which would
%% allocate room to grow
encode(Kind, Bin, Off, Size, V) ->
    After = Off + Size,
    Rest = binary_part(Bin, After, byte_size(Bin) - After),
    case Kind of
        float64_kind -> <<Bin:Off/binary, V:64/float-little, Rest/binary>>;
        float32_kind -> <<Bin:Off/binary, (float(V)):32/float-little, Rest/binary>>;
        float16_kind ->
            <<Bin:Off/binary, (arc_rt_typed_array_bytes_ffi:half_bits(V)):16/little, Rest/binary>>;
        uint8_clamped_kind ->
            Num = if is_integer(V) -> {j_int, V}; true -> {j_float, V} end,
            <<Bin:Off/binary, (arc_rt_typed_array_bytes_ffi:clamp_uint8(Num)), Rest/binary>>;
        _ ->
            %% the segment keeps the low bits, as the conversions wrap
            I = if
                is_integer(V) -> V;
                V < 1.0e15, V > -1.0e15 -> trunc(V);
                true -> arc_rt_bigint_ffi:low_bits(V)
            end,
            case Size of
                1 -> <<Bin:Off/binary, I:8, Rest/binary>>;
                2 -> <<Bin:Off/binary, I:16/little, Rest/binary>>;
                4 -> <<Bin:Off/binary, I:32/little, Rest/binary>>
            end
    end.
