%% a buffer written a little at a time is {At, Piece, Tree}: a tree of fixed-size
%% blocks, so a write copies only one, and the piece of 64 bytes written last, as
%% the next write is most often to it too. Tree's copy of that piece, number At, is
%% stale. Where Tree has everything At is -1 - N, N being the piece written last. A
%% block is its bytes or, once written, a tuple of its pieces
-module(arc_rt_buffer_ffi).
-export([split/1, zeros/1, kept/1, join/1, locate/3, read_region/3, write_region/4, update/5,
         element_at/5, with_element/6, numbers/2]).

-include("arc_rt_layout.hrl").

-define(BLOCK_BITS, 10).
-define(IN_BLOCK(Off), ((Off) band 1023)).
%% a piece this small lives on the process heap, so replacing it is cheap. past
%% some size the collector is better off not copying all of them around
-define(PIECE_BITS, 6).
-define(IN_PIECE(Off), ((Off) band 63)).
-define(PIECE(Off), ((?IN_BLOCK(Off) bsr ?PIECE_BITS) + 1)).
-define(PIECE_SIZE, (1 bsl ?PIECE_BITS)).
-define(TAKES_PIECES(Total), ((Total) =< 262144)).
-define(ALL_IN(Tree), ?ALL_IN(Tree, 0)).
-define(ALL_IN(Tree, Off), {-1 - ((Off) bsr ?PIECE_BITS), <<>>, Tree}).
-define(BLOCK(Off, Tree), arc_tree_array_ffi:get_or_hole((Off) bsr ?BLOCK_BITS, Tree)).
-define(WITH_BLOCK(Off, Block, Tree), arc_tree_array_ffi:set((Off) bsr ?BLOCK_BITS, Block, Tree)).

split(Bin) -> ?ALL_IN(arc_tree_array_ffi:trie_from_list(cut(Bin, 1 bsl ?BLOCK_BITS))).

%% the last part may be short, and an empty buffer is one empty part
cut(Bin, Size) ->
    case Bin of
        <<Part:Size/binary, Rest/binary>> when Rest =/= <<>> -> [Part | cut(Rest, Size)];
        _ -> [Bin]
    end.

zeros(Size) ->
    Blocks = ((Size - 1) bsr ?BLOCK_BITS) + 1,
    Block = <<0:(8 bsl ?BLOCK_BITS)>>,
    Tree = arc_tree_array_ffi:repeated(Blocks, Block),
    ?ALL_IN(case ?IN_BLOCK(Size) of
                   0 -> Tree;
                   Last -> ?WITH_BLOCK(Size - 1, binary:part(Block, 0, Last), Tree)
               end).

kept(Bin) ->
    case shares_little(Bin) of
        true -> Bin;
        false -> binary:copy(Bin)
    end.

shares_little(Bin) ->
    %% atomvm can't tell
    erlang:system_info(machine) =:= "BEAM"
        andalso binary:referenced_byte_size(Bin) =< 2 * byte_size(Bin).

pieces(Block) when is_binary(Block) -> list_to_tuple(cut(Block, ?PIECE_SIZE));
pieces(Block) -> Block.

bytes(Block) when is_binary(Block) -> Block;
bytes(Block) -> iolist_to_binary(tuple_to_list(Block)).

%% the tree with the last piece in it
settled({At, _, Tree}, _) when At < 0 -> Tree;
settled({At, Piece, Tree}, Total) ->
    Off = At bsl ?PIECE_BITS,
    Block = case ?BLOCK(Off, Tree) of
        Whole when is_binary(Whole), not ?TAKES_PIECES(Total) ->
            spliced(Whole, ?IN_BLOCK(Off), Piece);
        Held -> setelement(?PIECE(Off), pieces(Held), Piece)
    end,
    ?WITH_BLOCK(Off, Block, Tree).

join(Pieces) -> iolist_to_binary(iodata(arc_tree_array_ffi:to_list(settled(Pieces, 0)))).

iodata([Block | Blocks]) when is_binary(Block) -> [Block | iodata(Blocks)];
iodata([Block | Blocks]) -> [tuple_to_list(Block) | iodata(Blocks)];
iodata([]) -> [].

%% returns the bytes at [Off, Off+Len) as {Binary, OffsetInBinary}. A range
%% inside one piece or whole block returns that, so nothing is copied
locate({At, Piece, _}, Off, Len)
  when Off bsr ?PIECE_BITS =:= At, ?IN_PIECE(Off) + Len =< ?PIECE_SIZE ->
    {Piece, ?IN_PIECE(Off)};
locate({At, _, Tree}, Off, Len)
  when ?IN_BLOCK(Off) + Len =< 1 bsl ?BLOCK_BITS,
       (Off + Len =< At bsl ?PIECE_BITS orelse (At + 1) bsl ?PIECE_BITS =< Off) ->
    case ?BLOCK(Off, Tree) of
        Block when is_binary(Block) -> {Block, ?IN_BLOCK(Off)};
        Block when ?IN_PIECE(Off) + Len =< ?PIECE_SIZE ->
            {element(?PIECE(Off), Block), ?IN_PIECE(Off)};
        Block -> {bytes(Block), ?IN_BLOCK(Off)}
    end;
locate(Pieces, Off, Len) -> {iolist_to_binary(parts(Pieces, Off, Off + Len)), 0}.

read_region({At, Piece, _}, Off, Len)
  when Off bsr ?PIECE_BITS =:= At, ?IN_PIECE(Off) + Len =< ?PIECE_SIZE ->
    binary_part(Piece, ?IN_PIECE(Off), Len);
read_region(Pieces, Off, Len) -> iolist_to_binary(parts(Pieces, Off, Off + Len)).

%% the last piece and each block are parts of their own
parts(_, End, End) -> [];
parts({At, _, _} = Pieces, Off, End) ->
    Start = At bsl ?PIECE_BITS,
    Stop = case Start + ?PIECE_SIZE of
        _ when Off < Start -> min(Start, End);
        After when Off < After -> min(After, End);
        _ -> End
    end,
    Len = min(Stop - Off, (1 bsl ?BLOCK_BITS) - ?IN_BLOCK(Off)),
    {Bin, From} = locate(Pieces, Off, Len),
    [binary:part(Bin, From, Len) | parts(Pieces, Off + Len, End)].

write_region(Pieces, Total, Off, Bin) when ?IN_PIECE(Off) + byte_size(Bin) =< ?PIECE_SIZE ->
    update(Pieces, Total, Off, byte_size(Bin), fun(Old, At) -> spliced(Old, At, Bin) end);
%% a few bytes across two pieces leave the block in pieces
write_region(Pieces, Total, Off, Bin) when byte_size(Bin) =< ?PIECE_SIZE, ?TAKES_PIECES(Total) ->
    Len = ?PIECE_SIZE - ?IN_PIECE(Off),
    <<Part:Len/binary, Rest/binary>> = Bin,
    write_region(write_region(Pieces, Total, Off, Part), Total, Off + Len, Rest);
%% whole blocks of Bin go in as they are
write_region(Pieces, Total, Off, Bin) when byte_size(Bin) >= 1 bsl ?BLOCK_BITS ->
    ?ALL_IN(write_blocks(settled(Pieces, Total), Total, Off, kept(Bin)));
write_region(Pieces, Total, Off, Bin) ->
    ?ALL_IN(write_blocks(settled(Pieces, Total), Total, Off, Bin)).

write_blocks(Tree, _, _, <<>>) -> Tree;
write_blocks(Tree, Total, Off, Bin) ->
    Len = min(byte_size(Bin), (1 bsl ?BLOCK_BITS) - ?IN_BLOCK(Off)),
    <<Part:Len/binary, Rest/binary>> = Bin,
    Block = case Len of
        1 bsl ?BLOCK_BITS -> Part;
        _ -> spliced(bytes(?BLOCK(Off, Tree)), ?IN_BLOCK(Off), Part)
    end,
    write_blocks(?WITH_BLOCK(Off, Block, Tree), Total, Off + Len, Rest).

spliced(Bin, At, Part) ->
    <<Bin:At/binary, Part/binary, (after_part(Bin, At + byte_size(Part)))/binary>>.

-compile({inline, [after_part/2]}).
after_part(Bin, After) -> binary_part(Bin, After, byte_size(Bin) - After).

%% Write(Binary, OffsetInBinary) returns the whole binary with the element set
update(Pieces, Total, Off, Len, Write) when ?IN_PIECE(Off) + Len =< ?PIECE_SIZE ->
    {At, Piece, Tree} = turned_to(Off, Pieces, Total),
    {At, Write(Piece, ?IN_PIECE(Off)), Tree};
update(Pieces, Total, Off, Len, Write) ->
    write_region(Pieces, Total, Off, Write(read_region(Pieces, Off, Len), 0)).

%% with the piece that Off is in as the last
turned_to(Off, {At, _, _} = Pieces, _) when Off bsr ?PIECE_BITS =:= At -> Pieces;
turned_to(Off, Pieces, Total) ->
    Tree = settled(Pieces, Total),
    {Off bsr ?PIECE_BITS, piece(Off, Tree), Tree}.

piece(Off, Tree) ->
    case ?BLOCK(Off, Tree) of
        Block when is_binary(Block) ->
            Start = ?IN_BLOCK(Off) band bnot (?PIECE_SIZE - 1),
            binary_part(Block, Start, min(?PIECE_SIZE, byte_size(Block) - Start));
        Block -> element(?PIECE(Off), Block)
    end.

-compile({inline, [size_bits/1]}).
size_bits(int8_kind) -> 0;
size_bits(uint8_kind) -> 0;
size_bits(uint8_clamped_kind) -> 0;
size_bits(int16_kind) -> 1;
size_bits(uint16_kind) -> 1;
size_bits(int32_kind) -> 2;
size_bits(uint32_kind) -> 2;
size_bits(float32_kind) -> 2;
size_bits(float64_kind) -> 3.

%% §10.4.5.17 for a number element inside a view of fixed length, else miss. a
%% view's offset is a multiple of its element size, so no element spans pieces
element_at(Storage, {num_kind, Kind}, Offset, {?SOME, Len}, Idx)
  when is_integer(Offset), is_integer(Len), is_integer(Idx), 0 =< Idx, Idx < Len ->
    Size = size_bits(Kind),
    Off = Offset + (Idx bsl Size),
    case Storage of
        {bytes, Bin, _} when Offset + (Len bsl Size) =< byte_size(Bin) -> decode(Kind, Bin, Off);
        {chunked, {At, Piece, _}, Total, _}
          when Off bsr ?PIECE_BITS =:= At, Offset + (Len bsl Size) =< Total ->
            decode(Kind, Piece, ?IN_PIECE(Off));
        {chunked, {_, _, Tree}, Total, _} when Offset + (Len bsl Size) =< Total ->
            case ?BLOCK(Off, Tree) of
                Block when is_binary(Block) -> decode(Kind, Block, ?IN_BLOCK(Off));
                Block -> decode(Kind, element(?PIECE(Off), Block), ?IN_PIECE(Off))
            end;
        _ -> miss
    end;
element_at(_, _, _, _, _) -> miss.

-define(AT(Segment), begin <<_:Off/binary, Segment, _/binary>> = Bin, V end).
decode(uint8_kind, Bin, Off) -> ?AT(V:8);
decode(int32_kind, Bin, Off) -> ?AT(V:32/little-signed);
decode(uint32_kind, Bin, Off) -> ?AT(V:32/little);
decode(uint16_kind, Bin, Off) -> ?AT(V:16/little);
decode(int16_kind, Bin, Off) -> ?AT(V:16/little-signed);
decode(int8_kind, Bin, Off) -> ?AT(V:8/signed);
decode(uint8_clamped_kind, Bin, Off) -> ?AT(V:8);
%% nan and the infinities do not match as floats
decode(float64_kind, Bin, Off) ->
    case Bin of
        <<_:Off/binary, V:64/float-little, _/binary>> -> V;
        _ -> miss
    end;
decode(float32_kind, Bin, Off) ->
    case Bin of
        <<_:Off/binary, V:32/float-little, _/binary>> -> V;
        _ -> miss
    end.

%% every element of a region that is all of a view, else miss
numbers({num_kind, Kind}, Bin) ->
    case Kind of
        uint8_kind -> binary_to_list(Bin);
        uint8_clamped_kind -> binary_to_list(Bin);
        int8_kind -> [V || <<V:8/signed>> <= Bin];
        uint16_kind -> [V || <<V:16/little>> <= Bin];
        int16_kind -> [V || <<V:16/little-signed>> <= Bin];
        uint32_kind -> [V || <<V:32/little>> <= Bin];
        int32_kind -> [V || <<V:32/little-signed>> <= Bin];
        float32_kind -> finite([V || <<V:32/float-little>> <= Bin], byte_size(Bin) bsr 2);
        float64_kind -> finite([V || <<V:64/float-little>> <= Bin], byte_size(Bin) bsr 3)
    end;
numbers(_, _) -> miss.

%% nan and the infinities do not match, so some are missing where there are any
finite(Vs, Len) when length(Vs) =:= Len -> Vs;
finite(_, _) -> miss.

%% §10.4.5.18 likewise, for a finite number; the storage after, else miss
with_element(Storage, {num_kind, Kind}, Offset, {?SOME, Len}, Idx, V)
  when is_integer(Offset), is_integer(Len), is_integer(Idx), 0 =< Idx, Idx < Len,
       is_number(V) ->
    Size = size_bits(Kind),
    Off = Offset + (Idx bsl Size),
    case Storage of
        {chunked, {At, Piece, Tree}, Total, Max}
          when Off bsr ?PIECE_BITS =:= At, Offset + (Len bsl Size) =< Total ->
            Piece1 = encode(Kind, Piece, ?IN_PIECE(Off), 1 bsl Size, V),
            {chunked, {At, Piece1, Tree}, Total, Max};
        {chunked, {At, _, Tree}, Total, Max}
          when Off bsr ?PIECE_BITS =:= -1 - At, Offset + (Len bsl Size) =< Total ->
            Piece = encode(Kind, piece(Off, Tree), ?IN_PIECE(Off), 1 bsl Size, V),
            {chunked, {-1 - At, Piece, Tree}, Total, Max};
        {chunked, Pieces, Total, Max} when Offset + (Len bsl Size) =< Total ->
            Tree = settled(Pieces, Total),
            Block = case ?BLOCK(Off, Tree) of
                Whole when is_binary(Whole), not ?TAKES_PIECES(Total) ->
                    encode(Kind, Whole, ?IN_BLOCK(Off), 1 bsl Size, V);
                Held ->
                    Parts = pieces(Held),
                    N = ?PIECE(Off),
                    setelement(N, Parts,
                               encode(Kind, element(N, Parts), ?IN_PIECE(Off), 1 bsl Size, V))
            end,
            {chunked, ?ALL_IN(?WITH_BLOCK(Off, Block, Tree), Off), Total, Max};
        {bytes, Bin, Max} when byte_size(Bin) =< 64, Offset + (Len bsl Size) =< byte_size(Bin) ->
            {bytes, encode(Kind, Bin, Off, 1 bsl Size, V), Max};
        _ -> miss
    end;
with_element(_, _, _, _, _, _) -> miss.

%% sizing the first segment keeps this from being an append, which would
%% allocate room to grow
encode(Kind, Bin, Off, Size, V) ->
    Rest = after_part(Bin, Off + Size),
    case Kind of
        float64_kind -> <<Bin:Off/binary, V:64/float-little, Rest/binary>>;
        float32_kind -> <<Bin:Off/binary, (float(V)):32/float-little, Rest/binary>>;
        uint8_clamped_kind ->
            Num = if is_integer(V) -> {j_int, V}; true -> {j_float, V} end,
            <<Bin:Off/binary, (arc_rt_typed_array_bytes_ffi:clamp_uint8(Num)), Rest/binary>>;
        _ ->
            %% the segment keeps the low bits, as the conversions wrap
            I = if is_integer(V) -> V; true -> trunc(V) end,
            case Size of
                1 -> <<Bin:Off/binary, I:8, Rest/binary>>;
                2 -> <<Bin:Off/binary, I:16/little, Rest/binary>>;
                4 -> <<Bin:Off/binary, I:32/little, Rest/binary>>
            end
    end.
