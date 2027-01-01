-module(spark_inflate_ffi).
-export([read/6, open/1, feed/3, close/1]).

%% Reads deflate, on its own or inside zlib's or gzip's wrapping, with the zlib of
%% the vm. That tells neither where a stream ended nor what came out before an
%% error, so after either we look for the byte where it happened

%% Chunks is all the stream was given so far. The answer is the output after the
%% first Skip bytes, and how many bytes came after the end or -1 if it isn't there
%% yet. Or {failed, Output, Message, Code}. Gzip can have more of it after its end,
%% unless IsSingle
read(Format0, Bits, Dictionary, IsSingle0, Skip, Chunks) ->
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
    case inflated(Data, How, AtEnd, Skip) of
        %% the vm only says so once there's something after this
        {ok, <<>>, false} when Format =:= deflate, byte_size(Data) =:= 6 ->
            <<_:10, Needs:1, _:5, Id:32>> = Data,
            case erlang:adler32(Dictionary) of
                _ when Needs =:= 0 -> {read, <<>>, -1};
                Id -> {read, <<>>, -1};
                _ when Dictionary =:= <<>> -> dictionary_error(missing_dictionary);
                _ -> dictionary_error(bad_dictionary)
            end;
        {ok, Out, true} -> {read, Out, 0};
        {ok, Out, false} -> {read, Out, -1};
        {error, _} -> members(Data, How, IsSingle, Skip, [])
    end.

dictionary_error(Reason) ->
    {Message, Code} = why(Reason, none, <<>>, <<>>),
    {failed, <<>>, Message, Code}.

members(Data, How, IsSingle, Skip, Before) ->
    case inflated(Data, How, cut, 0) of
        {ok, Out, false} -> {read, after_skip([Before, Out], Skip), -1};
        {ok, Out, true} ->
            End = first(0, byte_size(Data), fun(N) ->
                element(3, inflated(binary:part(Data, 0, N), How, cut, 0))
            end),
            case Data of
                %% zeros after gzip are padding
                <<_:End/binary, Next, _/binary>> when not IsSingle, Next =/= 0 ->
                    <<_:End/binary, Rest/binary>> = Data,
                    members(Rest, How, IsSingle, Skip, [Before, Out]);
                _ -> {read, after_skip([Before, Out], Skip), byte_size(Data) - End}
            end;
        {error, _} ->
            Bad = first(0, byte_size(Data), fun(N) ->
                element(1, inflated(binary:part(Data, 0, N), How, cut, 0)) =:= error
            end),
            Good = binary:part(Data, 0, Bad - 1),
            {ok, Out, _} = inflated(Good, How, cut, 0),
            {error, Reason} = inflated(binary:part(Data, 0, Bad), How, cut, 0),
            {Message, Code} = why(Reason, How, Good, Data),
            {failed, after_skip([Before, Out], Skip), Message, Code}
    end.

after_skip(Out, Skip) ->
    case iolist_to_binary(Out) of
        <<_:Skip/binary, Rest/binary>> -> Rest;
        _ -> <<>>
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
            case inflated(Body, {raw, 15, Dictionary}, cut, 0) of
                {ok, _, true} -> in_trailer(Body, {raw, 15, Dictionary});
                _ -> in_block((binary:at(Data, Size) bsr 1) band 3)
            end;
        Size when is_integer(Size) -> <<"header crc mismatch">>;
        What -> What
    end,
    {Message, <<"Z_DATA_ERROR">>}.

%% gzip has the length after the checksum
in_trailer(Body, How) ->
    End = first(0, byte_size(Body), fun(N) ->
        element(3, inflated(binary:part(Body, 0, N), How, cut, 0))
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

%% {ok, Output, HasEnded} or {error, Reason}
inflated(Data, {Format, Bits, Dictionary}, AtEnd, Skip) ->
    Z = zlib:open(),
    try
        ok = zlib:inflateInit(Z, bits(Format, Bits), AtEnd),
        Format =:= raw andalso Dictionary =/= <<>> andalso
            zlib:inflateSetDictionary(Z, Dictionary),
        Out = inflating(Z, Data, Dictionary, {Skip, []}),
        {ok, Out, has_ended(Z)}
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
    case zlib:safeInflate(Z, Data) of
        {finished, Out} ->
            {_, All} = keep(Out, Kept),
            iolist_to_binary(lists:reverse(All));
        {continue, Out} ->
            inflating(Z, [], Dictionary, keep(Out, Kept));
        {need_dictionary, _, _} when Dictionary =:= <<>> ->
            throw(missing_dictionary);
        {need_dictionary, _, Out} ->
            try zlib:inflateSetDictionary(Z, Dictionary)
            catch error:_ -> throw(bad_dictionary)
            end,
            inflating(Z, [], Dictionary, keep(Out, Kept))
    end.

%% adds output to what is kept, without the bytes still to skip
keep(Out, {0, Kept}) -> {0, [Out | Kept]};
keep(Out, {Skip, Kept}) ->
    case iolist_size(Out) of
        Size when Size =< Skip -> {Skip - Size, Kept};
        _ ->
            <<_:Skip/binary, Rest/binary>> = iolist_to_binary(Out),
            {0, [Rest | Kept]}
    end.

bits(Format, 0) -> bits(Format, 15);
bits(gzip, Bits) -> Bits + 16;
bits(either, Bits) -> Bits + 32;
bits(raw, Bits) -> -Bits;
bits(deflate, Bits) -> Bits.

%% a stream for an embedder to keep, as one of spark/io's ZlibStream. It belongs
%% to the process that opens it
open({unpack, Format, Bits, Dictionary}) ->
    case Format of
        _ when Format =:= gzip; Format =:= either ->
            {opened(Format, Bits, reset), opened(Format, Bits, cut), Dictionary};
        raw when Dictionary =/= <<>> ->
            Z = opened(raw, Bits, cut),
            ok = zlib:inflateSetDictionary(Z, Dictionary),
            {Z, none, Dictionary};
        _ -> {opened(Format, Bits, cut), none, Dictionary}
    end.

opened(Format, Bits, AtEnd) ->
    Z = zlib:open(),
    ok = zlib:inflateInit(Z, bits(Format, Bits), AtEnd),
    Z.

%% the output of more input, or what zlib calls what's wrong with it. First reads
%% no further than the first member, so if only Z fails then it's not gzip that
%% comes after that
feed({Z, First, Dictionary}, Data, IsLast) ->
    Out = fed(Z, Data, Dictionary, 0),
    Followed = First =/= none andalso fed(First, Data, Dictionary, 1 bsl 60),
    case {Out, Followed} of
        {{error, <<"Z_DATA_ERROR">>}, {ok, _}} ->
            case has_ended(First) of
                true -> {error, <<"trailing">>};
                false -> Out
            end;
        {{ok, _}, _} when IsLast ->
            case has_ended(Z) of
                true -> Out;
                false -> {error, <<"Z_BUF_ERROR">>}
            end;
        _ -> Out
    end.

fed(Z, Data, Dictionary, Skip) ->
    try
        {ok, inflating(Z, Data, Dictionary, {Skip, []})}
    catch
        error:buf_error -> {error, <<"Z_BUF_ERROR">>};
        throw:missing_dictionary -> {error, <<"Z_NEED_DICT">>};
        _:_ -> {error, <<"Z_DATA_ERROR">>}
    end.

close({Z, none, _}) -> zlib:close(Z);
close({Z, First, _}) -> zlib:close(Z), zlib:close(First).
