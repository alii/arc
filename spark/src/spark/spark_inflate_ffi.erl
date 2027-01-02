-module(spark_inflate_ffi).
-export([read/7, open/1, feed/3, close/1]).

%% how much output an embedder's stream gives at once
-define(PIECE, 262144).
%% to read something and keep none of what comes out
-define(ALL, (1 bsl 60)).

%% Reads deflate, on its own or inside zlib's or gzip's wrapping, with the zlib of
%% the vm. That tells neither where a stream ended nor what came out before an
%% error, so after either we look for the byte where it happened

%% Chunks is all the stream was given so far. The answer is the output after the
%% first Skip bytes, and how many bytes came after the end or -1 if it isn't there
%% yet. Or {failed, Output, Message, Code}. Gzip can have more of it after its end,
%% unless IsSingle. If that output is more than Most bytes then there's none of it,
%% and -2. Most is 0 for any length
read(Format0, Bits, Dictionary, IsSingle0, Skip, Most, Chunks) ->
    Data = iolist_to_binary(Chunks),
    Format = case {Format0, Data} of
        {either, <<16#1F, 16#8B, _/binary>>} -> gzip;
        {either, <<_:16, _/binary>>} -> deflate;
        _ -> Format0
    end,
    How = {Format, Bits, Dictionary},
    IsSingle = IsSingle0 orelse Format =:= deflate orelse Format =:= raw,
    AtEnd = case IsSingle of
        true -> error;
        false -> reset
    end,
    Room = case Most of
        0 -> infinity;
        _ -> Most
    end,
    case inflated(Data, How, AtEnd, Skip, Room) of
        {error, enough} -> {read, <<>>, -2};
        %% the vm only says so once there's something after this
        {ok, <<>>, false, _} when Format =:= deflate, byte_size(Data) =:= 6 ->
            <<_:10, Needs:1, _:5, Id:32>> = Data,
            case erlang:adler32(Dictionary) of
                _ when Needs =:= 0 -> {read, <<>>, -1};
                Id -> {read, <<>>, -1};
                _ when Dictionary =:= <<>> -> dictionary_error(missing_dictionary);
                _ -> dictionary_error(bad_dictionary)
            end;
        {ok, Out, true, _} -> {read, Out, 0};
        {ok, Out, false, _} ->
            %% a single zero after gzip is padding, but could be the start of more to the vm
            case not IsSingle andalso ends_before_zero(Data, How) of
                true -> {read, Out, 1};
                false -> {read, Out, -1}
            end;
        {error, _} -> members(Data, How, IsSingle, Skip, [])
    end.

ends_before_zero(Data, How) ->
    Size = byte_size(Data) - 1,
    Size > 0 andalso binary:last(Data) =:= 0 andalso
        element(3, inflated(binary:part(Data, 0, Size), How, reset, ?ALL)).

dictionary_error(Reason) ->
    {Message, Code} = why(Reason, none, <<>>, <<>>),
    {failed, <<>>, Message, Code}.

members(Data, How, IsSingle, Skip, Before) ->
    case inflated(Data, How, cut, Skip) of
        {ok, Out, false, _} -> {read, iolist_to_binary([Before, Out]), -1};
        {ok, Out, true, StillSkip} ->
            End = first(0, byte_size(Data), fun(N) ->
                element(3, inflated(binary:part(Data, 0, N), How, cut, ?ALL))
            end),
            case Data of
                %% zeros after gzip are padding
                <<_:End/binary, Next, _/binary>> when not IsSingle, Next =/= 0 ->
                    <<_:End/binary, Rest/binary>> = Data,
                    members(Rest, How, IsSingle, StillSkip, [Before, Out]);
                _ -> {read, iolist_to_binary([Before, Out]), byte_size(Data) - End}
            end;
        {error, _} ->
            Bad = first(0, byte_size(Data), fun(N) ->
                element(1, inflated(binary:part(Data, 0, N), How, cut, ?ALL)) =:= error
            end),
            Good = binary:part(Data, 0, Bad - 1),
            {ok, Out, _, _} = inflated(Good, How, cut, Skip),
            {error, Reason} = inflated(binary:part(Data, 0, Bad), How, cut, ?ALL),
            {Message, Code} = why(Reason, How, Good, Data),
            {failed, iolist_to_binary([Before, Out]), Message, Code}
    end.

%% the smallest number over Low for which Test holds, when it holds for High
first(Low, High, _) when High - Low =:= 1 -> High;
first(Low, High, Test) ->
    Middle = (Low + High) div 2,
    case Test(Middle) of
        true -> first(Low, Middle, Test);
        false -> first(Middle, High, Test)
    end.

%% what zlib says is wrong with the byte after Good
why(missing_dictionary, _, _, _) -> {<<"Missing dictionary">>, <<"Z_NEED_DICT">>};
why(bad_dictionary, _, _, _) -> {<<"Bad dictionary">>, <<"Z_NEED_DICT">>};
why(buf_error, _, _, _) -> {<<"unexpected end of file">>, <<"Z_BUF_ERROR">>};
why(_, {Format, _, Dictionary}, Good, Data) ->
    Message = case header(Format, Data) of
        Size when is_integer(Size), byte_size(Good) >= Size ->
            <<_:Size/binary, Body/binary>> = Good,
            case inflated(Body, {raw, 15, Dictionary}, cut, ?ALL) of
                {ok, _, true, _} -> in_trailer(Body, {raw, 15, Dictionary});
                _ -> in_block((binary:at(Data, Size) bsr 1) band 3)
            end;
        Size when is_integer(Size) -> <<"header crc mismatch">>;
        What -> What
    end,
    {Message, <<"Z_DATA_ERROR">>}.

%% gzip has the length after the checksum
in_trailer(Body, How) ->
    End = first(0, byte_size(Body), fun(N) ->
        element(3, inflated(binary:part(Body, 0, N), How, cut, ?ALL))
    end),
    case byte_size(Body) - End of
        Read when Read < 4 -> <<"incorrect data check">>;
        _ -> <<"incorrect length check">>
    end.

%% how long the wrapping before the first block is, or what's wrong with it
header(raw, _) -> 0;
header(gzip, <<16#1F, 16#8B, 8, Flags, _:6/binary, Rest/binary>>) when Flags < 32 ->
    Extra = case Rest of
        <<Size:16/little, _/binary>> when Flags band 4 =/= 0 -> Size + 2;
        _ -> 0
    end,
    Name = text(Flags band 8, 10 + Extra, Rest, Extra),
    Comment = text(Flags band 16, Name, Rest, Name - 10),
    Comment + (Flags band 2);
header(gzip, <<16#1F, 16#8B, 8, _/binary>>) -> <<"unknown header flags set">>;
header(gzip, <<16#1F, 16#8B, _/binary>>) -> <<"unknown compression method">>;
header(deflate, <<Head:16, _/binary>>) when Head rem 31 =:= 0 ->
    case Head bsr 8 of
        Method when Method band 15 =/= 8 -> <<"unknown compression method">>;
        Method when Method bsr 4 > 7 -> <<"invalid window size">>;
        _ when Head band 32 =/= 0 -> 6;
        _ -> 2
    end;
header(_, _) -> <<"incorrect header check">>.

%% where the text that ends in a zero and starts at From in Rest is over
text(0, At, _, _) -> At;
text(_, At, Rest, From) ->
    case Rest of
        <<_:From/binary, Text/binary>> ->
            [Before | _] = binary:split(Text, <<0>>),
            At + byte_size(Before) + 1;
        _ -> At
    end.

%% the most likely by what kind the first block says it is
in_block(0) -> <<"invalid stored block lengths">>;
in_block(1) -> <<"invalid distance too far back">>;
in_block(2) -> <<"invalid code lengths set">>;
in_block(3) -> <<"invalid block type">>.

%% {ok, Output, HasEnded, StillSkip} or {error, Reason}
inflated(Data, How, AtEnd, Skip) -> inflated(Data, How, AtEnd, Skip, infinity).

inflated(Data, {Format, Bits, Dictionary}, AtEnd, Skip, Room) ->
    Z = zlib:open(),
    try
        ok = zlib:inflateInit(Z, bits(Format, Bits), AtEnd),
        Format =:= raw andalso Dictionary =/= <<>> andalso
            zlib:inflateSetDictionary(Z, Dictionary),
        {StillSkip, _, Out} = inflating(Z, Data, Dictionary, {Skip, Room, []}),
        {ok, iolist_to_binary(lists:reverse(Out)), has_ended(Z), StillSkip}
    catch
        error:Reason -> {error, reason(Reason)};
        throw:Reason -> {error, Reason}
    after
        zlib:close(Z)
    end.

reason({need_dictionary, _}) -> missing_dictionary;
reason(Reason) -> Reason.

%% ending a stream that has not reached its end is an error, which is the only
%% way to ask whether it has
has_ended(Z) ->
    try zlib:inflateEnd(Z) of
        ok -> true
    catch
        error:data_error -> false
    end.

%% `finished` here means the input given is used up, not that the stream ended
inflating(Z, Data, Dictionary, Kept) ->
    case unpacked(Z, Data, Dictionary) of
        {finished, Out} -> keep(Out, Kept);
        {continue, Out} ->
            inflating(Z, [], Dictionary, keep(Out, Kept))
    end.

unpacked(Z, Data, Dictionary) ->
    case zlib:safeInflate(Z, Data) of
        {need_dictionary, _, _} when Dictionary =:= <<>> ->
            throw(missing_dictionary);
        {need_dictionary, _, Out} ->
            try zlib:inflateSetDictionary(Z, Dictionary)
            catch error:_ -> throw(bad_dictionary)
            end,
            {continue, Out};
        Unpacked -> Unpacked
    end.

%% adds output to what is kept, without the bytes still to skip
keep(Out, {Skip, Room, Kept}) ->
    case iolist_size(Out) of
        Size when Size =< Skip -> {Skip - Size, Room, Kept};
        Size when Size - Skip > Room -> throw(enough);
        Size when Skip =:= 0 -> {0, less(Room, Size), [Out | Kept]};
        Size ->
            <<_:Skip/binary, Rest/binary>> = iolist_to_binary(Out),
            {0, less(Room, Size - Skip), [Rest | Kept]}
    end.

less(infinity, _) -> infinity;
less(Room, Size) -> Room - Size.

bits(Format, 0) -> bits(Format, 15);
bits(gzip, Bits) -> Bits + 16;
bits(either, Bits) -> Bits + 32;
bits(raw, Bits) -> -Bits;
bits(deflate, Bits) -> Bits.

%% A stream for an embedder to keep, as one of spark/io's ZlibStream. It belongs to
%% the process that opens it.
%%
%% The vm doesn't tell where in its input a stream ended, only that it's wrong to go
%% on. For gzip we find that place ourselves, by the checksum and length that it ends
%% with, as more of it can come there
-record(stream, {
    z,
    format,
    dictionary,
    is_single,
    %% of the output of this member
    crc = 0,
    size = 0,
    %% the input it is at, and the last bytes before that. Until there's output,
    %% that's all of the member
    data = <<>>,
    before = <<>>,
    is_first = true,
    %% how many bytes came after the end, once one that can't be gzip did
    left = none,
    %% what's wrong after the last output
    failure = none
}).

open({unpack, Format, Bits, Dictionary, IsSingle}) ->
    Z = zlib:open(),
    AtEnd = case IsSingle orelse Format =:= gzip of
        true -> error;
        false -> cut
    end,
    ok = zlib:inflateInit(Z, bits(Format, Bits), AtEnd),
    Format =:= raw andalso Dictionary =/= <<>> andalso
        zlib:inflateSetDictionary(Z, Dictionary),
    #stream{z = Z, format = Format, dictionary = Dictionary, is_single = IsSingle}.

%% {Answer, Stream}. The answer to more input is {ok, Output}, and as that is no more
%% than a piece, the rest of it comes for no input, until there's none. The answer to
%% IsLast is {ok, Left} with how many bytes came after the end. Both can be {error,
%% Code}, which is what zlib calls what's wrong
feed(#stream{z = Z, left = Left} = S, _, true) ->
    Answer = case Left =/= none orelse has_ended(Z) of
        true when Left =:= none -> {ok, 0};
        true -> {ok, Left};
        false -> {error, <<"Z_BUF_ERROR">>}
    end,
    {Answer, S};
feed(#stream{left = Left} = S, Data, _) when Left =/= none ->
    {{ok, <<>>}, S#stream{left = Left + byte_size(Data)}};
feed(#stream{failure = none} = S, <<>>, _) -> piece(S, [], [], 0);
feed(#stream{failure = none} = S, Data, _) -> piece(given(S, Data), Data, [], 0);
feed(#stream{failure = Code} = S, _, _) -> {{error, Code}, S}.

given(#stream{format = gzip, size = 0, data = Was} = S, Data) ->
    S#stream{data = <<Was/binary, Data/binary>>};
given(#stream{format = gzip, data = Was, before = Before} = S, Data) ->
    Last = case byte_size(Was) of
        Size when Size >= 8 -> binary:copy(binary:part(Was, Size, -8));
        _ -> <<Before/binary, Was/binary>>
    end,
    S#stream{data = Data, before = Last};
given(S, _) -> S.

piece(#stream{z = Z, dictionary = Dictionary} = S, Data, Before, Size) ->
    try unpacked(Z, Data, Dictionary) of
        {What, More} ->
            Out = [Before | More],
            case Size + iolist_size(More) of
                Now when What =:= continue, Now < ?PIECE -> piece(counted(S, More), [], Out, Now);
                _ -> {{ok, iolist_to_binary(Out)}, counted(S, More)}
            end
    catch
        error:data_error when S#stream.format =:= gzip ->
            case after_member(S) of
                none -> failed(S, Before, Size, data_error);
                _ when S#stream.is_single -> failed(S, Before, Size, trailing);
                <<0, _/binary>> = Padding ->
                    {{ok, iolist_to_binary(Before)}, S#stream{left = byte_size(Padding)}};
                Rest ->
                    ok = zlib:inflateReset(Z),
                    Next = S#stream{crc = 0, size = 0, data = Rest, before = <<>>,
                                    is_first = false},
                    piece(Next, Rest, Before, Size)
            end;
        _:Reason -> failed(S, Before, Size, Reason)
    end.

%% what came out before is still good
failed(S, Before, Size, Reason) ->
    Code = case Reason of
        missing_dictionary -> <<"Z_NEED_DICT">>;
        buf_error -> <<"Z_BUF_ERROR">>;
        trailing -> <<"trailing">>;
        _ when not S#stream.is_first, S#stream.size =:= 0 -> <<"trailing">>;
        _ -> <<"Z_DATA_ERROR">>
    end,
    Failed = S#stream{failure = Code},
    case Size of
        0 -> {{error, Code}, Failed};
        _ -> {{ok, iolist_to_binary(Before)}, Failed}
    end.

counted(#stream{format = gzip, crc = Crc, size = Size} = S, Out) ->
    S#stream{crc = erlang:crc32(Crc, Out), size = Size + iolist_size(Out)};
counted(S, _) -> S.

%% the input after the end of this member, or none if that isn't there. One without
%% any output has nothing that its end can be told by, but it's short, so we read it
%% again byte by byte
after_member(#stream{size = 0, data = Data}) ->
    Z = zlib:open(),
    ok = zlib:inflateInit(Z, bits(gzip, 0), error),
    At = without_output(Z, Data, 0),
    zlib:close(Z),
    case inflated(binary:part(Data, 0, At), {gzip, 0, <<>>}, cut, 0) of
        {ok, _, true, _} -> from(At, Data);
        _ -> none
    end;
after_member(#stream{crc = Crc, size = Size, data = Data, before = Before}) ->
    Trailer = <<Crc:32/little, Size:32/little>>,
    Head = binary:part(Data, 0, min(8, byte_size(Data))),
    case binary:match(<<Before/binary, Head/binary>>, Trailer) of
        {At, _} -> from(At + 8 - byte_size(Before), Data);
        nomatch ->
            case binary:match(Data, Trailer) of
                {At, _} -> from(At + 8, Data);
                nomatch -> none
            end
    end.

without_output(Z, Data, At) when At < byte_size(Data) ->
    try zlib:safeInflate(Z, binary:part(Data, At, 1)) of
        {_, []} -> without_output(Z, Data, At + 1);
        _ -> At
    catch
        error:_ -> At
    end;
without_output(_, _, At) -> At.

from(At, Data) ->
    <<_:At/binary, Rest/binary>> = Data,
    Rest.

close(#stream{z = Z}) -> zlib:close(Z).
