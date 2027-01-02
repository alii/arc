%% a buffer written a little at a time is a tree of fixed-size blocks, so a
%% write copies only one. A block is its bytes or, once written, a tuple of
%% pieces of them. A piece that is written twice in a row is then kept beside
%% the tree until another one is written. It is its bytes, a tuple of words when
%% whole numbers are written there or one of floats, which take less work to copy
-module(arc_rt_buffer_ffi).
-export([chunked/2, zeros/2, blocks/1, of_blocks/3, zero_blocks/1, join/1, locate/3, read_region/3, write_region/3, update/4,
         storage/2, stored/3, element_at/5, next_element/3, number_at/3, numbers_at/3,
         numbers_from/4,
         elements_from/3, is_in_bounds/2, has_index/3, size_of/1, with_element/6, with_number/5]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").
-include("arc_rt_buffer.hrl").

-compile({inline, [uint8/2, in_bounds/4, pieces/1, piece/2, settled/5, made_whole/2, whole/2]}).

%% a piece of 64 bytes lives on the process heap, so replacing it is cheap. past
%% some size the collector is better off not copying the bytes around, and only
%% the block that is being written is in pieces
-define(IN_ONE_PIECE(Off, Len), (?IN_PIECE(Off) + Len =< 1 bsl ?PIECE_BITS)).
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
                    Slot = ?SLOT_NO(?PIECE_NO(Off)),
                    Old = element(Slot, Pieces),
                    From = ?IN_PIECE(Off),
                    {arc_tree_array_ffi:set(Ix, setelement(Slot, Pieces, New), Tree), -Ix - 1}
            end
        end).
-define(BLOCK(Off, Tree), arc_tree_array_ffi:get_or_hole((Off) bsr ?BLOCK_BITS, Tree)).

chunked(Bin, Max) ->
    of_blocks(arc_tree_array_ffi:trie_from_list(cut(Bin, 1 bsl ?BLOCK_BITS)), byte_size(Bin), Max).

-define(STORAGE_AT(Cells, Buf), ?STORAGE_IN(arena_get(Buf, Cells))).

%% the last part may be short, and an empty buffer is one empty part
cut(Bin, Size) ->
    case Bin of
        <<Part:Size/binary, Rest/binary>> when Rest =/= <<>> -> [Part | cut(Rest, Size)];
        _ -> [Bin]
    end.

zeros(Size, Max) -> of_blocks(zero_blocks(Size), Size, Max).

%% the tree with every piece in it, and a buffer of such a tree. What the blocks are
%% then is all that another language's memory has to know
blocks(?CHUNKED(Tree, Total, _, Written, At, Last)) ->
    {Tree1, _} = settled(Tree, Total, Written, At, Last),
    Tree1.

of_blocks(Tree, Size, Max) -> ?CHUNKED(Tree, Size, Max, 0, ?IN_TREE(0), <<>>).

zero_blocks(Size) ->
    Blocks = ((Size - 1) bsr ?BLOCK_BITS) + 1,
    Block = <<0:(8 bsl ?BLOCK_BITS)>>,
    Whole = arc_tree_array_ffi:filled_in_parts(Blocks, Block),
    case ?IN_BLOCK(Size) of
        0 -> Whole;
        Rest -> arc_tree_array_ffi:set(Blocks - 1, binary:part(Block, 0, Rest), Whole)
    end.

pieces(Block) when is_binary(Block) -> list_to_tuple(cut(Block, 1 bsl ?PIECE_BITS));
pieces(Block) -> Block.

bytes(Block) when is_binary(Block) -> Block;
bytes(Block) -> iolist_to_binary(tuple_to_list(Block)).

%% the piece beside the tree
piece_bytes(Piece) when is_binary(Piece) -> Piece;
piece_bytes({W1, W2, W3, W4, W5, W6, W7, W8, W9, W10, W11, W12, W13, W14, W15, W16}) ->
    <<W1:32/little, W2:32/little, W3:32/little, W4:32/little,
      W5:32/little, W6:32/little, W7:32/little, W8:32/little,
      W9:32/little, W10:32/little, W11:32/little, W12:32/little,
      W13:32/little, W14:32/little, W15:32/little, W16:32/little>>;
piece_bytes({V1, V2, V3, V4, V5, V6, V7, V8})
  when is_number(V1), is_number(V2), is_number(V3), is_number(V4),
       is_number(V5), is_number(V6), is_number(V7), is_number(V8) ->
    <<V1:64/float-little, V2:64/float-little, V3:64/float-little, V4:64/float-little,
      V5:64/float-little, V6:64/float-little, V7:64/float-little, V8:64/float-little>>;
piece_bytes(Floats) -> <<<<(float_bytes(V))/binary>> || V <- tuple_to_list(Floats)>>.

-define(NAN, <<0:48, 16#F8, 16#7F>>).
float_bytes(js_nan) -> ?NAN;
float_bytes(js_inf) -> <<0:48, 16#F0, 16#7F>>;
float_bytes(js_neg_inf) -> <<0:48, 16#F0, 16#FF>>;
float_bytes(V) -> <<V:64/float-little>>.

%% and for whole numbers, but the last one of a buffer may be too short
piece_words(<<W1:32/little, W2:32/little, W3:32/little, W4:32/little,
              W5:32/little, W6:32/little, W7:32/little, W8:32/little,
              W9:32/little, W10:32/little, W11:32/little, W12:32/little,
              W13:32/little, W14:32/little, W15:32/little, W16:32/little>>) ->
    {W1, W2, W3, W4, W5, W6, W7, W8, W9, W10, W11, W12, W13, W14, W15, W16};
piece_words(Piece) when is_binary(Piece) -> Piece;
piece_words(Words) when tuple_size(Words) =:= 16 -> Words;
piece_words(Floats) -> piece_words(piece_bytes(Floats)).

%% and for floats. A nan that isn't like ours has to stay as it is
piece_floats(<<V1:64/float-little, V2:64/float-little, V3:64/float-little, V4:64/float-little,
               V5:64/float-little, V6:64/float-little, V7:64/float-little, V8:64/float-little>>) ->
    {V1, V2, V3, V4, V5, V6, V7, V8};
piece_floats(Piece) when is_binary(Piece), byte_size(Piece) =:= 1 bsl ?PIECE_BITS ->
    Floats = [float_in(Part) || <<Part:8/binary>> <= Piece],
    case lists:member(other, Floats) of
        true -> Piece;
        false -> list_to_tuple(Floats)
    end;
piece_floats(Piece) when is_binary(Piece) -> Piece;
piece_floats(Floats) when tuple_size(Floats) =:= 8 -> Floats;
piece_floats(Words) -> piece_floats(piece_bytes(Words)).

float_in(?NAN) -> js_nan;
float_in(Part) ->
    case float64(Part, 0) of
        js_nan -> other;
        V -> V
    end.

piece(Block, Off) when is_binary(Block) ->
    From = ?IN_BLOCK(Off) - ?IN_PIECE(Off),
    binary_part(Block, From, min(1 bsl ?PIECE_BITS, byte_size(Block) - From));
piece(Block, Off) -> element(?SLOT_NO(?PIECE_NO(Off)), Block).

%% {Tree, Written} with the last piece in the tree too
settled(Tree, _, Written, At, _) when At < 0 -> {Tree, Written};
settled(Tree, Total, Written, At, Last) ->
    ?WRITE_IN_TREE(Tree, Total, Written, At bsl ?PIECE_BITS,
                   with_piece(Old, From, piece_bytes(Last))).

with_piece(Bin, 0, Piece) when byte_size(Piece) =:= byte_size(Bin) -> Piece;
with_piece(Bin, At, Piece) -> spliced(Bin, At, Piece).

made_whole(Written, Tree) when Written >= 0 -> Tree;
made_whole(Written, Tree) ->
    Ix = -Written - 1,
    arc_tree_array_ffi:set(Ix, bytes(arc_tree_array_ffi:get_or_hole(Ix, Tree)), Tree).

%% a binary of its own, that doesn't keep all that Part is from
spliced(Bin, At, Part) when is_binary(Bin), is_binary(Part) ->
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
        At =:= From, ?IN_ONE_PIECE(Off, Len) -> {piece_bytes(Last), ?IN_PIECE(Off)};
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
write_region(Chunked, Off, Bin) when is_binary(Bin), ?IN_ONE_PIECE(Off, byte_size(Bin)) ->
    update(Chunked, Off, byte_size(Bin), fun(Old, At) -> spliced(Old, At, Bin) end);
write_region(?CHUNKED(Tree, Total, Max, Written, At, Last), Off, Bin) ->
    {Tree1, Written1} = settled(Tree, Total, Written, At, Last),
    %% whole blocks of it go in as they are
    Bin1 = if
        byte_size(Bin) >= 1 bsl ?BLOCK_BITS -> arc_bytes_ffi:kept(Bin);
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
                    Slot = ?SLOT_NO(?PIECE_NO(Off)),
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
        At -> ?CHUNKED(Tree, Total, Max, Written, At, Write(piece_bytes(Last), ?IN_PIECE(Off)));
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

size_of(Kind) -> 1 bsl ?SIZE_BITS(Kind).

%% the element at Idx, whose size is 1 bsl Size, as At(Binary, OffsetInBinary) reads it
-define(READ(Size, At),
        begin
            End = Offset + Len * (1 bsl Size),
            Off = Offset + Idx * (1 bsl Size),
            case Storage of
                ?CHUNKED(Tree, Total, _, _, LastNo, Last) when End =< Total ->
                    case ?PIECE_NO(Off) of
                        LastNo when is_binary(Last) -> At(Last, ?IN_PIECE(Off));
                        LastNo -> beside(Kind, Last, ?IN_PIECE(Off));
                        PieceNo ->
                            case ?BLOCK(Off, Tree) of
                                Block when is_tuple(Block) ->
                                    At(element(?SLOT_NO(PieceNo), Block), ?IN_PIECE(Off));
                                Block -> At(Block, ?IN_BLOCK(Off))
                            end
                    end;
                _ when is_binary(Storage), End =< byte_size(Storage) -> At(Storage, Off);
                {bytes, Bytes, _} when is_binary(Bytes), End =< byte_size(Bytes) -> At(Bytes, Off);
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

%% in the piece beside the tree, when it is a tuple
beside(float64_kind, {?OF8} = Floats, Off) -> element(?FLOAT_NO(Off), Floats);
beside(Kind, {?OF16} = Words, Off)
  when Kind =/= float64_kind, Kind =/= float32_kind, Kind =/= float16_kind ->
    ?IN_WORDS(Kind, Words, Off);
beside(Kind, Piece, Off) -> element_at(piece_bytes(Piece), {num_kind, Kind}, Off, 1, 0).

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

-define(IN_A_RUN, 16).

%% {From, some of its elements side by side from there on, Idx's among them}, or miss
numbers_at(Cells, {?STYPEDARRAY_TAG, Buf, {num_kind, Kind} = NumKind, Offset, Len, _}, Idx)
  when 0 =< Idx, Idx < Len ->
    Storage = ?STORAGE_AT(Cells, Buf),
    case in_bounds(Storage, NumKind, Offset, Len) of
        true ->
            From = Idx band bnot (?IN_A_RUN - 1),
            Count = min(?IN_A_RUN, Len - From),
            Size = ?SIZE_BITS(Kind),
            Off = Offset + (From bsl Size),
            Numbers = case numbers_of(Kind, bytes_at(Storage, Off, Count bsl Size)) of
                All when length(All) =:= Count -> All;
                _ -> elements(Storage, NumKind, Offset, Len, From, From + Count - 1, [])
            end,
            case Numbers of
                miss -> miss;
                _ -> {From, list_to_tuple(Numbers)}
            end;
        false -> miss
    end;
numbers_at(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, Idx) ->
    numbers_at(Cells, ?WITHOUT_PROPERTIES(Buf, Kind, Offset, Len), Idx);
numbers_at(_, _, _) -> miss.

%% its elements from Idx on up to End, or miss
numbers_from(Cells, {?STYPEDARRAY_TAG, Buf, {num_kind, Kind} = NumKind, Offset, Len, _}, Idx, End)
  when 0 =< Idx, Idx < Len ->
    Storage = ?STORAGE_AT(Cells, Buf),
    case in_bounds(Storage, NumKind, Offset, Len) of
        true ->
            Count = min(End, Len) - Idx,
            Size = ?SIZE_BITS(Kind),
            Off = Offset + (Idx bsl Size),
            case numbers_of(Kind, bytes_at(Storage, Off, Count bsl Size)) of
                All when length(All) =:= Count -> All;
                _ -> elements(Storage, NumKind, Offset, Len, Idx, Idx + Count - 1, [])
            end;
        false -> miss
    end;
numbers_from(_, _, _, _) -> miss.

bytes_at({bytes, Bin, _}, Off, Count) -> binary:part(Bin, Off, Count);
bytes_at(Storage, Off, Count) when is_binary(Storage) -> binary:part(Storage, Off, Count);
bytes_at(Storage, Off, Count) -> read_region(Storage, Off, Count).

%% without those that are no numbers for bit syntax
numbers_of(Kind, Bytes) ->
    case Kind of
        uint8_kind -> binary_to_list(Bytes);
        uint8_clamped_kind -> binary_to_list(Bytes);
        int8_kind -> [V || <<V:8/signed>> <= Bytes];
        int16_kind -> [V || <<V:16/little-signed>> <= Bytes];
        uint16_kind -> [V || <<V:16/little>> <= Bytes];
        int32_kind -> [V || <<V:32/little-signed>> <= Bytes];
        uint32_kind -> [V || <<V:32/little>> <= Bytes];
        float32_kind -> [V || <<V:32/float-little>> <= Bytes];
        float64_kind -> [V || <<V:64/float-little>> <= Bytes];
        _ -> []
    end.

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

%% whether a typed array has an element there now, be it a number or a bigint
has_index(Cells, {?STYPEDARRAY_TAG, Buf, Kind, Offset, Len, _}, Idx) ->
    Idx < Len andalso reaches(?STORAGE_AT(Cells, Buf), Kind, Offset, Len);
has_index(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, Idx) ->
    Idx < Len andalso reaches(?STORAGE_AT(Cells, Buf), Kind, Offset, Len);
has_index(Cells, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, ?NONE}, Idx) ->
    reaches(?STORAGE_AT(Cells, Buf), Kind, Offset, Idx + 1).

reaches(Storage, Kind, Offset, Len) ->
    Size = case is_binary(Storage) of
        true -> byte_size(Storage);
        false -> 'arc@rt@buffer':storage_byte_size(Storage)
    end,
    Offset + Len * arc_rt_typed_elements_ffi:size_of(Kind) =< Size.

in_bounds(Storage, {num_kind, Kind}, Offset, Len) ->
    End = Offset + (Len bsl ?SIZE_BITS(Kind)),
    case Storage of
        _ when is_binary(Storage) -> End =< byte_size(Storage);
        {bytes, Bin, _} when is_binary(Bin) -> End =< byte_size(Bin);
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
  when ?IS_SIZE(Offset), ?IS_SIZE(Len), is_integer(Idx), 0 =< Idx, Idx < Len ->
    Size = ?SIZE_BITS(Kind),
    with_number(Storage, Kind, Offset + (Idx bsl Size), Offset + (Len bsl Size), V);
with_element(_, _, _, _, _, _) -> miss.

%% for the element at byte Off of an array that ends at byte End
with_number(Storage, Kind, Off, End, V) when ?IS_SIZE(Off), ?IS_NUM(V) ->
    case Storage of
        ?CHUNKED(Tree, Total, Max, Written, At, Last) when End =< Total ->
            case ?PIECE_NO(Off) of
                At ->
                    ?CHUNKED(Tree, Total, Max, Written, At, in_piece(Kind, Last, ?IN_PIECE(Off), V));
                Again when At =:= ?IN_TREE(Again) ->
                    Before = piece(?BLOCK(Off, Tree), Off),
                    Piece = encode(Kind, Before, ?IN_PIECE(Off), V),
                    ?CHUNKED(Tree, Total, Max, Written, Again, Piece);
                Other ->
                    {Tree1, Written1} = settled(Tree, Total, Written, At, Last),
                    {Tree2, Written2} =
                        ?WRITE_IN_TREE(Tree1, Total, Written1, Off, encode(Kind, Old, From, V)),
                    ?CHUNKED(Tree2, Total, Max, Written2, ?IN_TREE(Other), <<>>)
            end;
        _ when is_binary(Storage), byte_size(Storage) =< 64, End =< byte_size(Storage) ->
            encode(Kind, Storage, Off, V);
        {bytes, Bin, Max} when is_binary(Bin), byte_size(Bin) =< 64, End =< byte_size(Bin) ->
            {bytes, encode(Kind, Bin, Off, V), Max};
        _ -> miss
    end;
with_number(_, _, _, _, _) -> miss.

%% in the piece that is beside the tree
in_piece(float64_kind, Piece, Off, V) ->
    case piece_floats(Piece) of
        {?OF8} = Floats when ?IS_EXACT(V) -> ?WITH_FLOAT(Floats, Off, V);
        {?OF8} = Floats -> ?WITH_FLOAT(Floats, Off, float(V));
        Bin -> encode(float64_kind, Bin, Off, V)
    end;
in_piece(Kind, Piece, Off, V) when Kind =:= float32_kind; Kind =:= float16_kind ->
    encode(Kind, piece_bytes(Piece), Off, V);
in_piece(Kind, Piece, Off, V) ->
    case piece_words(Piece) of
        {?OF16} = Words -> ?WITH_LOW(Words, Off, ?MASK(Kind), whole(Kind, V));
        Bin -> encode(Kind, Bin, Off, V)
    end.

%% a whole number that gives the same element, and is small
whole(uint8_clamped_kind, V) ->
    arc_rt_typed_array_bytes_ffi:clamp_uint8(if is_integer(V) -> {j_int, V}; true -> {j_float, V} end);
whole(_, V) when is_integer(V) -> V band 16#FFFFFFFF;
whole(_, V) when V < 1.0e15, V > -1.0e15 -> trunc(V) band 16#FFFFFFFF;
whole(_, V) -> arc_rt_bigint_ffi:low_bits(V) band 16#FFFFFFFF.

%% sizing the first segment keeps this from being an append, which would
%% allocate room to grow
encode(Kind, Bin, Off, V) when is_binary(Bin) ->
    After = Off + (1 bsl ?SIZE_BITS(Kind)),
    Rest = binary_part(Bin, After, byte_size(Bin) - After),
    %% the segment keeps the low bits, as the conversions wrap
    case Kind of
        float64_kind -> <<Bin:Off/binary, V:64/float-little, Rest/binary>>;
        float32_kind -> <<Bin:Off/binary, (float(V)):32/float-little, Rest/binary>>;
        float16_kind ->
            <<Bin:Off/binary, (arc_rt_typed_array_bytes_ffi:half_bits(V)):16/little, Rest/binary>>;
        _ ->
            I = whole(Kind, V),
            case ?MASK(Kind) of
                16#FF -> <<Bin:Off/binary, I:8, Rest/binary>>;
                16#FFFF -> <<Bin:Off/binary, I:16/little, Rest/binary>>;
                _ -> <<Bin:Off/binary, I:32/little, Rest/binary>>
            end
    end.
