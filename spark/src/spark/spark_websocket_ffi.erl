-module(spark_websocket_ffi).
-export([accept/1, frame/3, frames/1, inflate/3]).

%% the frames and messages of rfc 6455, and of rfc 7692 for packed ones

-define(WINDOW, 32768).

%% what a server has to answer a client's key with
accept(Key) ->
    Id = <<"258EAFA5-E914-47DA-95CA-C5AB0DC85B11">>,
    base64:encode(crypto:hash(sha, <<Key/binary, Id/binary>>)).

%% a whole message in one frame, under the mask that a client has to use
frame(Opcode, Mask, Data) ->
    Size = byte_size(Data),
    Length = if
        Size < 126 -> <<Size:7>>;
        Size < 65536 -> <<126:7, Size:16>>;
        true -> <<127:7, Size:64>>
    end,
    Masks = binary:part(binary:copy(Mask, Size div 4 + 1), 0, Size),
    Masked = crypto:exor(Data, Masks),
    <<1:1, 0:3, Opcode:4, 1:1, Length/bitstring, Mask/binary, Masked/binary>>.

%% takes the whole frames off the front of what a server sent, each as its first
%% two bytes and the bytes it carries. Then comes what is left: the start of
%% another frame, how long that has to get before this can go on, and its first
%% two bytes and the length it gives, or -1 and 0 if those aren't there yet
frames(Data) -> frames(Data, []).

frames(<<Head:16, Rest/binary>> = Data, Frames) ->
    case sized(Head band 127, Rest) of
        {Length, Body} ->
            case Body of
                <<Bytes:Length/binary, More/binary>> ->
                    frames(More, [{Head, arc_rt_buffer_ffi:kept(Bytes)} | Frames]);
                _ ->
                    Needed = byte_size(Data) - byte_size(Body) + Length,
                    unfinished(Frames, Data, Needed, Head, Length)
            end;
        Needed ->
            unfinished(Frames, Data, Needed, -1, 0)
    end;
frames(Data, Frames) ->
    unfinished(Frames, Data, 2, -1, 0).

sized(126, <<Length:16, Body/binary>>) -> {Length, Body};
sized(126, _) -> 4;
sized(127, <<Length:64, Body/binary>>) -> {Length, Body};
sized(127, _) -> 10;
sized(Length, Body) -> {Length, Body}.

unfinished(Frames, Data, Needed, Head, Length) ->
    Rest = arc_rt_buffer_ffi:kept(Data),
    {unframed, lists:reverse(Frames), Rest, Needed, Head, Length}.

%% unpacks a message that can point back into the ones before it, the end of which
%% is Window. Gives it along with the Window for the next one, or the code to close
%% the connection with
inflate(Data, Window, Limit) ->
    Z = zlib:open(),
    try
        ok = zlib:inflateInit(Z, -15),
        ok = zlib:inflateSetDictionary(Z, Window),
        %% the sender leaves these four bytes out
        Out = inflating(Z, [Data, <<0, 0, 255, 255>>], Limit, []),
        {ok, {Out, window(Window, Out)}}
    catch
        error:too_long -> {error, 1009};
        error:_ -> {error, 1007}
    after
        zlib:close(Z)
    end.

inflating(Z, Data, Limit, Out) ->
    {State, Piece} = zlib:safeInflate(Z, Data),
    case Limit - iolist_size(Piece) of
        Left when Left < 0 -> erlang:error(too_long);
        Left when State =:= continue -> inflating(Z, [], Left, [Out, Piece]);
        _ -> iolist_to_binary([Out, Piece])
    end.

window(Before, Out) ->
    All = if
        byte_size(Out) < ?WINDOW -> <<Before/binary, Out/binary>>;
        true -> Out
    end,
    Size = min(byte_size(All), ?WINDOW),
    arc_rt_buffer_ffi:kept(binary:part(All, byte_size(All), -Size)).
