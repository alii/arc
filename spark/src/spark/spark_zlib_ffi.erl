-module(spark_zlib_ffi).
-export([zstd_compress/3, zstd_decompress/4, crc32/2]).

%% Params are {Number, Value}, by node's numbers for them
zstd_compress(Data, Dictionary, Params) ->
    try
        {ok, iolist_to_binary(zstd:compress(Data, options(Dictionary, Params)))}
    catch
        error:{zstd_error, Message} -> {error, Message};
        error:_ -> {error, <<"Error (generic)">>}
    end.

options(Dictionary, Params) ->
    Options = #{Key => Value || {Number, Given} <- Params,
                                {Key, Value} <- option(Number, Given)},
    case Dictionary of
        <<>> -> Options;
        _ -> Options#{dictionary => Dictionary}
    end.

option(100, Value) -> [{compressionLevel, Value}];
option(101, Value) -> [{windowLog, Value}];
option(102, Value) -> [{hashLog, Value}];
option(103, Value) -> [{chainLog, Value}];
option(104, Value) -> [{searchLog, Value}];
option(105, Value) -> [{minMatch, Value}];
option(106, Value) -> [{targetLength, Value}];
option(107, Value) ->
    Names = {default, fast, dfast, greedy, lazy, lazy2, btlazy2, btopt, btultra, btultra2},
    [{strategy, element(Value + 1, Names)}];
option(160, Value) -> [{enableLongDistanceMatching, Value =:= 1}];
option(161, Value) -> [{ldmHashLog, Value}];
option(162, Value) -> [{ldmMinMatch, Value}];
option(163, Value) -> [{ldmBucketSizeLog, Value}];
option(164, Value) -> [{ldmHashRateLog, Value}];
option(200, Value) -> [{contentSizeFlag, Value =/= 0}];
option(201, Value) -> [{checksumFlag, Value =/= 0}];
option(202, Value) -> [{dictIDFlag, Value =/= 0}];
%% how many threads to use, which changes nothing in what it makes
option(_, _) -> [].

%% reads the whole frames that Data starts with. The answer is their output, how
%% many bytes are left, and whether those can't be the start of another frame.
%% HasRead says whether there was a frame before this
zstd_decompress(Data, HasRead, Dictionary, Params) ->
    Options0 = case Dictionary of
        <<>> -> #{};
        _ -> #{dictionary => Dictionary}
    end,
    Options = case Params of
        [{_, Most} | _] when Most > 0 -> Options0#{windowLogMax => Most};
        _ -> Options0
    end,
    try
        {ok, frames(Data, [], HasRead, Options)}
    catch
        error:{zstd_error, Message} -> {error, Message};
        error:_ -> {error, <<"Error (generic)">>}
    end.

frames(Data, Made, HasRead, Options) ->
    case kind(Data) of
        skippable ->
            case Data of
                <<_:4/binary, Size:32/little, _:Size/binary, Rest/binary>> ->
                    frames(Rest, Made, true, Options);
                _ -> made(Made, Data, false)
            end;
        frame ->
            case frame_length(Data) of
                {ok, Length} ->
                    <<Frame:Length/binary, Rest/binary>> = Data,
                    frames(Rest, [zstd:decompress(Frame, Options) | Made], true, Options);
                short -> made(Made, Data, false)
            end;
        start -> made(Made, Data, false);
        other when HasRead -> made(Made, Data, true);
        other ->
            %% zstd names what's wrong with it
            _ = zstd:decompress(Data),
            made(Made, Data, false)
    end.

made(Made, Left, IsJunk) ->
    {iolist_to_binary(lists:reverse(Made)), byte_size(Left), IsJunk}.

kind(<<16#FD2FB528:32/little, _/binary>>) -> frame;
kind(<<Magic:32/little, _/binary>>) when Magic band 16#FFFFFFF0 =:= 16#184D2A50 -> skippable;
kind(<<_:32, _/binary>>) -> other;
kind(Short) ->
    Size = byte_size(Short),
    case binary:part(<<16#FD2FB528:32/little>>, 0, Size) of
        Short -> start;
        _ ->
            case {Short, binary:part(<<16#184D2A50:32/little>>, 0, Size)} of
                {<<First, Same/binary>>, <<_, Same/binary>>} when First band 16#F0 =:= 16#50 -> start;
                _ -> other
            end
    end.

%% how many bytes one frame takes: its header, each block (three bytes that
%% give the block's kind and size, then its data), and a checksum if it has one
frame_length(Data) ->
    case zstd:get_frame_header(Data) of
        {ok, #{headerSize := Header} = Info} when byte_size(Data) >= Header ->
            Checksum = case maps:get(checksumFlag, Info, false) of
                true -> 4;
                false -> 0
            end,
            blocks(Data, Header, Checksum);
        _ ->
            short
    end.

blocks(Data, At, Checksum) ->
    case Data of
        <<_:At/binary, Head:24/little, _/binary>> ->
            Size = case (Head bsr 1) band 3 of
                1 -> 1;
                _ -> Head bsr 3
            end,
            Next = At + 3 + Size,
            case Head band 1 of
                1 when byte_size(Data) >= Next + Checksum -> {ok, Next + Checksum};
                1 -> short;
                0 -> blocks(Data, Next, Checksum)
            end;
        _ ->
            short
    end.

crc32(Data, Initial) ->
    erlang:crc32(Initial, Data).
