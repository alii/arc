-module(spark_deflate_ffi).
-export([new/4, write/5]).

%% Writes deflate, on its own or inside zlib's or gzip's wrapping, with the zlib of
%% the vm. What's written so far is a value: each flush ends at a whole byte, so a
%% new stream that knows the window before it makes what comes next. Nothing
%% outlives a call, so nothing here ties the engine to one process

%% `held` is the input since the last flush, newest first
-record(state, {format, bits, memory, dictionary, window, check, size = 0, held = [],
                held_size = 0, is_started = false, last = no_flush}).

-define(WINDOW, 32768).
%% how much input waits for a flush at most
-define(MOST_HELD, 1048576).

new(Format, Bits, Memory, Dictionary) ->
    %% zlib can't make the smallest window either, and makes the next one
    #state{format = Format, bits = max(Bits, 9), memory = Memory, dictionary = Dictionary,
           window = window(Dictionary), check = check(Format, <<>>)}.

%% the output that this input gives, and the stream after it. Level and Strategy can
%% change after a flush. After finish there's nothing more
write(#state{last = finish} = State, _, _, _, _) -> {<<>>, State};
write(State0, Input, Flush, Level, Strategy) ->
    #state{held = Held, held_size = HeldSize, is_started = IsStarted} = State0,
    {Header, State1} = case IsStarted of
        true -> {<<>>, State0};
        false -> {header(State0, Level, Strategy), State0#state{is_started = true}}
    end,
    State = State1#state{held = [Input | Held], held_size = HeldSize + byte_size(Input)},
    case State#state.held_size of
        0 when Flush =:= State0#state.last -> {Header, State};
        Size when Flush =:= no_flush, Level =:= 0, Size >= ?WINDOW ->
            piece(Header, State, no_flush, Level, Strategy);
        Size when Flush =:= no_flush, Size < ?MOST_HELD -> {Header, State#state{last = Flush}};
        _ when Flush =:= no_flush -> piece(Header, State, sync, Level, Strategy);
        _ -> piece(Header, State, Flush, Level, Strategy)
    end.

piece(Header, State, Flush, Level, Strategy) ->
    #state{format = Format, bits = Bits, memory = Memory, window = Window, check = Check,
           size = Size, held = Held, held_size = HeldSize} = State,
    Input = iolist_to_binary(lists:reverse(Held)),
    Made = case Level of
        0 -> stored(Input, Flush);
        _ -> deflated(Input, Window, Flush, Level, -Bits, Memory, Strategy)
    end,
    New = State#state{held = [], held_size = 0, last = Flush, size = Size + HeldSize,
                      check = check(Format, Check, Input),
                      window = case Flush of
                          full -> <<>>;
                          _ when HeldSize >= ?WINDOW -> window(Input);
                          _ -> window(<<Window/binary, Input/binary>>)
                      end},
    Trailer = case Flush of
        finish -> trailer(New);
        _ -> <<>>
    end,
    {iolist_to_binary([Header, Made, Trailer]), New}.

deflated(Input, Window, Flush, Level, Bits, Memory, Strategy) ->
    Z = zlib:open(),
    try
        ok = zlib:deflateInit(Z, level(Level), deflated, Bits, Memory, strategy(Strategy)),
        Window =:= <<>> orelse zlib:deflateSetDictionary(Z, Window),
        zlib:deflate(Z, Input, Flush)
    after
        zlib:close(Z)
    end.

%% level 0 leaves the input as it is, in blocks as large as zlib's own
stored(<<Input:65531/binary, Rest/binary>>, Flush) when Rest =/= <<>> ->
    [stored_block(0, Input) | stored(Rest, Flush)];
stored(Input, finish) -> stored_block(1, Input);
stored(Input, no_flush) -> stored_block(0, Input);
stored(<<>>, _) -> stored_block(0, <<>>);
stored(Input, _) -> [stored_block(0, Input), stored_block(0, <<>>)].

stored_block(IsLast, Input) ->
    Size = byte_size(Input),
    [<<IsLast, Size:16/little, (bnot Size):16/little>>, Input].

window(Bytes) when byte_size(Bytes) =< ?WINDOW -> binary:copy(Bytes);
window(Bytes) -> binary:copy(binary:part(Bytes, byte_size(Bytes), -?WINDOW)).

check(deflate, Bytes) -> erlang:adler32(Bytes);
check(_, Bytes) -> erlang:crc32(Bytes).

check(deflate, Before, Bytes) -> erlang:adler32(Before, Bytes);
check(_, Before, Bytes) -> erlang:crc32(Before, Bytes).

header(#state{format = raw}, _, _) -> <<>>;
header(#state{format = gzip}, Level, Strategy) ->
    Extra = if Level =:= 9 -> 2;
               Strategy >= 2 orelse Level =:= 0 orelse Level =:= 1 -> 4;
               true -> 0
            end,
    <<16#1F, 16#8B, 8, 0, 0:32, Extra, 3>>;
header(#state{format = deflate, bits = Bits, dictionary = Dictionary}, Level, Strategy) ->
    Speed = if Strategy >= 2 orelse Level =:= 0 orelse Level =:= 1 -> 0;
               Level =:= -1 orelse Level =:= 6 -> 2;
               Level < 6 -> 1;
               true -> 3
            end,
    HasDictionary = case Dictionary of <<>> -> 0; _ -> 1 end,
    Head = (((Bits - 8) bsl 4 + 8) bsl 8) + (Speed bsl 6) + (HasDictionary bsl 5),
    Id = case HasDictionary of
        0 -> <<>>;
        1 -> <<(erlang:adler32(Dictionary)):32>>
    end,
    <<(Head + 31 - Head rem 31):16, Id/binary>>.

trailer(#state{format = raw}) -> <<>>;
trailer(#state{format = deflate, check = Check}) -> <<Check:32>>;
trailer(#state{format = gzip, check = Check, size = Size}) -> <<Check:32/little, Size:32/little>>.

level(-1) -> default;
level(Level) -> Level.

strategy(1) -> filtered;
strategy(2) -> huffman_only;
strategy(3) -> rle;
strategy(_) -> default.
