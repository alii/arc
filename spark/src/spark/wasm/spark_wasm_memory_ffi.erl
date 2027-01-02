%% The memory of a WebAssembly instance while its code runs. It is the tree of blocks
%% of 1 KB that arc's array buffers have, where a block that the code wrote to is a
%% tuple of 16 pieces, and a piece that it wrote to is a tuple of 16 words. So a store
%% copies two small tuples, and only the last block that was written is outside of the
%% tree. Afterwards all of them are bytes again
%%
%% A word is an integer of 32 bits without a sign. An f64 whose address is a multiple
%% of 8 stays as it is in the first of its words, and the second says f64
-module(spark_wasm_memory_ffi).
-export([load/3, store/4, load32/2, load8_u/2, load64/2, load_f64/2, store32/3, store8/3,
         store64/3, store_f64/3, read/3, write/3, fill/4, copy/4, settled/1, with_zeros/2,
         trap/2]).

-include("spark_wasm.hrl").

-define(BLOCK(A), ((A) bsr 10)).
-define(IN_BLOCK(A), ((A) band 1023)).
%% the first place in the tuple is for the tag, which tells our blocks from arc's own
-define(PIECE(A), ((((A) bsr 6) band 15) + 2)).
-define(WORD(A), ((((A) bsr 2) band 15) + 1)).
-define(IS_OURS(Block), (element(1, Block) =:= words)).

trap(What, State) -> throw({trap, What, State}).

-compile({inline, [block/2]}).
block(Number, #state{at = Number, block = Block}) -> Block;
block(Number, #state{blocks = Blocks}) -> ?TREE:get_or_hole(Number, Blocks).

load32(A, #state{size = Size} = S) when A + 4 =< Size ->
    case block(?BLOCK(A), S) of
        Block when is_tuple(Block), ?IS_OURS(Block), A band 3 =:= 0 ->
            case element(?PIECE(A), Block) of
                Piece when is_tuple(Piece) ->
                    case element(?WORD(A), Piece) of
                        Word when is_integer(Word) -> Word;
                        _ -> element(?WORD(A), plain(Piece))
                    end;
                Piece ->
                    Off = A band 63,
                    <<_:Off/binary, Word:32/little, _/binary>> = Piece,
                    Word
            end;
        Block when is_binary(Block), ?IN_BLOCK(A) =< 1020 ->
            Off = ?IN_BLOCK(A),
            <<_:Off/binary, Word:32/little, _/binary>> = Block,
            Word;
        _ ->
            <<Word:32/little>> = bytes(A, 4, S),
            Word
    end;
load32(_, S) -> trap(memory_out_of_bounds, S).

load8_u(A, #state{size = Size} = S) when A < Size ->
    case block(?BLOCK(A), S) of
        Block when is_tuple(Block), ?IS_OURS(Block) ->
            case element(?PIECE(A), Block) of
                Piece when is_tuple(Piece) ->
                    case element(?WORD(A), Piece) of
                        Word when is_integer(Word) ->
                            (Word bsr ((A band 3) bsl 3)) band 255;
                        _ ->
                            (element(?WORD(A), plain(Piece)) bsr ((A band 3) bsl 3)) band 255
                    end;
                Piece -> binary:at(Piece, A band 63)
            end;
        Block when is_binary(Block) -> binary:at(Block, ?IN_BLOCK(A));
        _ ->
            <<Byte>> = bytes(A, 1, S),
            Byte
    end;
load8_u(_, S) -> trap(memory_out_of_bounds, S).

load64(A, #state{size = Size} = S) when A + 8 =< Size ->
    case block(?BLOCK(A), S) of
        Block when is_binary(Block), ?IN_BLOCK(A) =< 1016 ->
            Off = ?IN_BLOCK(A),
            <<_:Off/binary, Value:64/little-signed, _/binary>> = Block,
            Value;
        Block when is_tuple(Block), ?IS_OURS(Block), A band 7 =:= 0 ->
            case element(?PIECE(A), Block) of
                Piece when is_tuple(Piece) ->
                    Low = element(?WORD(A), Piece),
                    High = element(?WORD(A) + 1, Piece),
                    if
                        is_integer(Low), is_integer(High), High < 16#4000000 ->
                            (High bsl 32) bor Low;
                        is_integer(Low), is_integer(High) ->
                            (?SIGNED32(High) bsl 32) bor Low;
                        true ->
                            <<Value:64/little-signed>> = bytes(A, 8, S),
                            Value
                    end;
                Piece ->
                    Off = A band 63,
                    <<_:Off/binary, Value:64/little-signed, _/binary>> = Piece,
                    Value
            end;
        _ ->
            <<Value:64/little-signed>> = bytes(A, 8, S),
            Value
    end;
load64(_, S) -> trap(memory_out_of_bounds, S).

load_f64(A, #state{size = Size} = S) when A + 8 =< Size ->
    case block(?BLOCK(A), S) of
        Block when is_tuple(Block), ?IS_OURS(Block), A band 7 =:= 0 ->
            case element(?PIECE(A), Block) of
                Piece when is_tuple(Piece) ->
                    case element(?WORD(A), Piece) of
                        Value when is_float(Value) -> Value;
                        _ -> f64(bytes(A, 8, S))
                    end;
                Piece -> f64(binary:part(Piece, A band 63, 8))
            end;
        Block when is_binary(Block), ?IN_BLOCK(A) =< 1016 ->
            Off = ?IN_BLOCK(A),
            case Block of
                <<_:Off/binary, Value/little-float, _/binary>> -> Value;
                <<_:Off/binary, Bytes:8/binary, _/binary>> -> f64(Bytes)
            end;
        _ -> f64(bytes(A, 8, S))
    end;
load_f64(_, S) -> trap(memory_out_of_bounds, S).

f64(<<Value/little-float>>) -> Value;
f64(<<Bits:64/little>>) -> spark_wasm_numbers_ffi:f64_from_bits(Bits).

load(load32, A, S) -> load32(A, S);
load(load64, A, S) -> load64(A, S);
load(load8_u, A, S) -> load8_u(A, S);
load(load_f64, A, S) -> load_f64(A, S);
load(load8_s, A, S) -> ?SIGNED8(load8_u(A, S));
load(load16_u, A, S) -> load16(A, S);
load(load16_s, A, S) -> ?SIGNED16(load16(A, S));
load(load32_s, A, S) -> ?SIGNED32(load32(A, S));
load(load_f32, A, S) -> spark_wasm_numbers_ffi:f32_from_bits(load32(A, S)).

load16(A, #state{size = Size} = S) when A + 2 =< Size ->
    case A band 3 of
        3 -> load8_u(A, S) bor (load8_u(A + 1, S) bsl 8);
        At -> (word(A - At, S) bsr (At bsl 3)) band 16#FFFF
    end;
load16(_, S) -> trap(memory_out_of_bounds, S).

%% the memory is a multiple of 4 bytes, so if a part of a word is inside then all is
word(A, S) -> load32(A, S).

%% --- stores

-define(STORED(A, S, Word, New),
    case ?BLOCK(A) of
        Number when Number =:= S#state.at ->
            S#state{block = with_word(S#state.block, A, fun(Word) -> New end)};
        Number ->
            S1 = moved(Number, S),
            S1#state{block = with_word(S1#state.block, A, fun(Word) -> New end)}
    end).

-compile({inline, [with_word/3]}).
with_word(Block, A, Change) ->
    P = ?PIECE(A),
    case element(P, Block) of
        Piece when is_tuple(Piece) ->
            case element(?WORD(A), Piece) of
                Word when is_integer(Word) ->
                    setelement(P, Block, setelement(?WORD(A), Piece, Change(Word)));
                _ ->
                    Plain = plain(Piece),
                    Word = element(?WORD(A), Plain),
                    setelement(P, Block, setelement(?WORD(A), Plain, Change(Word)))
            end;
        Piece ->
            Words = words(Piece),
            Word = element(?WORD(A), Words),
            setelement(P, Block, setelement(?WORD(A), Words, Change(Word)))
    end.

store32(A, Value, #state{size = Size} = S) when A + 4 =< Size, A band 3 =:= 0 ->
    ?STORED(A, S, _, Value);
store32(A, Value, #state{size = Size} = S) when A + 4 =< Size ->
    write(A, <<Value:32/little>>, S);
store32(_, _, S) -> trap(memory_out_of_bounds, S).

store8(A, Value, #state{size = Size} = S) when A < Size ->
    Shift = (A band 3) bsl 3,
    Byte = Value band 255,
    ?STORED(A, S, Word, (Word band (bnot (255 bsl Shift))) bor (Byte bsl Shift));
store8(_, _, S) -> trap(memory_out_of_bounds, S).

store16(A, Value, #state{size = Size} = S) when A + 2 =< Size, A band 3 =/= 3 ->
    Shift = (A band 3) bsl 3,
    Half = Value band 16#FFFF,
    ?STORED(A, S, Word, (Word band (bnot (16#FFFF bsl Shift))) bor (Half bsl Shift));
store16(A, Value, #state{size = Size} = S) when A + 2 =< Size ->
    store8(A + 1, Value bsr 8, store8(A, Value, S));
store16(_, _, S) -> trap(memory_out_of_bounds, S).

store64(A, Value, #state{size = Size} = S) when A + 8 =< Size, A band 7 =:= 0 ->
    two_words(A, Value band ?MASK32, (Value bsr 32) band ?MASK32, S);
store64(A, Value, #state{size = Size} = S) when A + 8 =< Size ->
    write(A, <<Value:64/little>>, S);
store64(_, _, S) -> trap(memory_out_of_bounds, S).

store_f64(A, Value, S) when is_float(Value), A + 8 =< S#state.size, A band 7 =:= 0 ->
    two_words(A, Value, f64, S);
store_f64(A, Value, S) ->
    store64(A, spark_wasm_numbers_ffi:f64_bits(Value), S).

two_words(A, First, Second, S0) ->
    S = case ?BLOCK(A) of
        Number when Number =:= S0#state.at -> S0;
        Number -> moved(Number, S0)
    end,
    Block = S#state.block,
    P = ?PIECE(A),
    Words = case element(P, Block) of
        Piece when is_tuple(Piece) -> Piece;
        Piece -> words(Piece)
    end,
    W = ?WORD(A),
    New = setelement(W + 1, setelement(W, Words, First), Second),
    S#state{block = setelement(P, Block, New)}.

store(store32, A, Value, S) -> store32(A, Value band ?MASK32, S);
store(store8, A, Value, S) -> store8(A, Value, S);
store(store16, A, Value, S) -> store16(A, Value, S);
store(store64, A, Value, S) -> store64(A, Value, S);
store(store_f64, A, Value, S) -> store_f64(A, Value, S);
store(store_f32, A, Value, S) -> store32(A, spark_wasm_numbers_ffi:f32_bits(Value), S).

%% takes another block out of the tree to write to
moved(Number, #state{at = At, block = Old, blocks = Blocks, touched = Touched} = S) ->
    Blocks1 = case At of
        -1 -> Blocks;
        _ -> ?TREE:set(At, Old, Blocks)
    end,
    case ?TREE:get_or_hole(Number, Blocks1) of
        Block when is_tuple(Block), ?IS_OURS(Block) ->
            S#state{at = Number, block = Block, blocks = Blocks1};
        Block ->
            S#state{at = Number, block = ours(Block), blocks = Blocks1,
                    touched = [Number | Touched]}
    end.

ours(Block) when is_binary(Block) ->
    list_to_tuple([words | [Piece || <<Piece:64/binary>> <= Block]]);
ours(Pieces) -> list_to_tuple([words | tuple_to_list(Pieces)]).

words(Piece) -> list_to_tuple([Word || <<Word:32/little>> <= Piece]).

%% with all of its words as integers
plain(Piece) -> words(packed(Piece)).

packed(Piece) when is_binary(Piece) -> Piece;
packed(Piece) -> iolist_to_binary(packed_words(tuple_to_list(Piece))).

packed_words([Word, f64 | Rest]) when is_float(Word) ->
    [<<Word/little-float>> | packed_words(Rest)];
packed_words([Word | Rest]) when is_integer(Word) ->
    [<<Word:32/little>> | packed_words(Rest)];
packed_words([]) -> [].

block_bytes(Block) when is_binary(Block) -> Block;
block_bytes(Block) when ?IS_OURS(Block) ->
    [words | Pieces] = tuple_to_list(Block),
    iolist_to_binary([packed(Piece) || Piece <- Pieces]);
block_bytes(Block) -> iolist_to_binary(tuple_to_list(Block)).

%% the blocks as arc has them
settled(#state{touched = []} = S) -> S;
settled(#state{at = At, block = Block, blocks = Blocks, touched = Touched} = S) ->
    Written = ?TREE:set(At, Block, Blocks),
    Settled = lists:foldl(fun(Number, Tree) ->
        ?TREE:set(Number, block_bytes(?TREE:get_or_hole(Number, Tree)), Tree)
    end, Written, Touched),
    S#state{at = -1, block = none, blocks = Settled, touched = []}.

%% --- ranges. These check nothing but the callers' own ends

bytes(A, Size, S) -> iolist_to_binary(parts(A, Size, S)).

parts(_, 0, _) -> [];
parts(A, Size, S) ->
    Here = min(Size, 1024 - ?IN_BLOCK(A)),
    Part = case block(?BLOCK(A), S) of
        Block when is_binary(Block) -> binary:part(Block, ?IN_BLOCK(A), Here);
        Block when Here =< 64 - (A band 63), ?IS_OURS(Block) ->
            binary:part(packed(element(?PIECE(A), Block)), A band 63, Here);
        Block -> binary:part(block_bytes(Block), ?IN_BLOCK(A), Here)
    end,
    [Part | parts(A + Here, Size - Here, S)].

read(A, Size, #state{size = Most} = S) when A + Size =< Most -> bytes(A, Size, S);
read(_, _, S) -> trap(memory_out_of_bounds, S).

write(A, Bytes, #state{size = Most} = S) when A + byte_size(Bytes) =< Most ->
    written(A, Bytes, S);
write(_, _, S) -> trap(memory_out_of_bounds, S).

written(_, <<>>, S) -> S;
%% whole blocks go in as they are
written(A, Bytes, S) when ?IN_BLOCK(A) =:= 0, byte_size(Bytes) >= 1024 ->
    <<Block:1024/binary, Rest/binary>> = Bytes,
    written(A + 1024, Rest, with_block(?BLOCK(A), Block, S));
written(A, Bytes, S0) ->
    Here = min(byte_size(Bytes), 64 - (A band 63)),
    <<Part:Here/binary, Rest/binary>> = Bytes,
    S = case ?BLOCK(A) of
        Number when Number =:= S0#state.at -> S0;
        Number -> moved(Number, S0)
    end,
    P = ?PIECE(A),
    New = case Part of
        <<_:64/binary>> -> Part;
        _ ->
            Off = A band 63,
            After = Off + Here,
            <<Before:Off/binary, _:Here/binary, End/binary>> =
                packed(element(P, S#state.block)),
            true = After =< 64,
            words(<<Before/binary, Part/binary, End/binary>>)
    end,
    written(A + Here, Rest, S#state{block = setelement(P, S#state.block, New)}).

with_block(Number, Block, #state{at = Number} = S) ->
    %% it's one of those touched, and this way it stays ours
    S#state{block = ours(Block)};
with_block(Number, Block, #state{blocks = Blocks} = S) ->
    S#state{blocks = ?TREE:set(Number, Block, Blocks)}.

fill(A, Byte, Size, #state{size = Most} = S) when A + Size =< Most ->
    filled(A, Byte band 255, Size, S);
fill(_, _, _, S) -> trap(memory_out_of_bounds, S).

filled(_, _, 0, S) -> S;
filled(A, Byte, Size, S) when ?IN_BLOCK(A) =:= 0, Size >= 1024 ->
    Block = binary:copy(<<Byte>>, 1024),
    Count = Size bsr 10,
    First = ?BLOCK(A),
    S1 = lists:foldl(fun(Number, State) -> with_block(Number, Block, State) end,
                     S, lists:seq(First, First + Count - 1)),
    filled(A + (Count bsl 10), Byte, Size band 1023, S1);
filled(A, Byte, Size, S) ->
    Here = min(Size, 1024 - ?IN_BLOCK(A)),
    filled(A + Here, Byte, Size - Here, written(A, binary:copy(<<Byte>>, Here), S)).

copy(To, From, Size, #state{size = Most} = S) when To + Size =< Most, From + Size =< Most ->
    written(To, bytes(From, Size, S), S);
copy(_, _, _, S) -> trap(memory_out_of_bounds, S).

%% that many more bytes at the end, for a whole number of blocks
with_zeros(Blocks, 0) -> Blocks;
with_zeros({}, Size) -> arc_rt_buffer_ffi:zero_blocks(Size);
with_zeros(Blocks, Size) ->
    ?TREE:append_list(Blocks, lists:duplicate(Size bsr 10, <<0:8192>>)).
