-module(spark_brotli_decode_ffi).
-export([new/2, step/3, table/1]).

%% Reads brotli, rfc 7932. What's read so far is a value, so a stream can stop
%% at any byte of input or output and go on later, and nothing outlives it

%% `acc` holds the next `cnt` bits, lowest first, and `rest` the bytes after them.
%% `out` is the window with what hasn't been given out yet at its end: it starts
%% `base` bytes into the output, and all but the first `sent` of it is new
-record(state, {acc = 0, cnt = 0, rest = <<>>, out = <<>>, sent = 0, base = 0,
                window = 0, dictionary, next}).

%% one meta-block. Each kind of block has its types as {current, one before, code
%% for the next type, code for the next length}, and the codes its types use
-record(block, {is_last, literal_types, command_types, distance_types,
                literal_codes, modes, command_codes, distance_codes,
                postfix, direct,
                %% picked by the current types
                literals, commands, distances}).

%% what the loops need to know but don't change. They pause once `out` is `stop`
%% bytes long
-record(limits, {window, base, dictionary, stop}).

-define(MAX_DISTANCE, 16#7FFFFFFC).

%% a stream over nothing yet. A raw dictionary comes before the output, and
%% windows over 16 MB only count when asked for
new(Dictionary, IsLarge) ->
    #state{dictionary = Dictionary,
           next = fun(Acc, Cnt, Rest, Out, S) ->
                      window(Acc, Cnt, Rest, Out, IsLarge, S)
                  end}.

%% gives the stream more input and takes at most Room bytes of output. The answer
%% is {ok, {Output, What, State}}, where What is how many bytes of the input came
%% after the stream's end, -1 if it needs more input or -2 if it has more output
step(#state{acc = Acc, cnt = Cnt, rest = Rest0, out = Out0, sent = Sent, base = Base,
            window = Window, dictionary = Dictionary, next = Next}, Input, Room) ->
    Limits = #limits{window = Window, base = Base, dictionary = Dictionary,
                     stop = Sent + Room},
    Rest = case Rest0 of
        <<>> -> Input;
        _ -> <<Rest0/binary, Input/binary>>
    end,
    try Next(Acc, Cnt, Rest, Out0, Limits) of
        {input, Acc1, Cnt1, Rest1, Out, Next1, Limits1} ->
            {ok, pause(Acc1, Cnt1, Rest1, Out, Sent, Next1, Limits1, -1)};
        {room, Acc1, Cnt1, Rest1, Out, Next1, Limits1} ->
            {ok, pause(Acc1, Cnt1, Rest1, Out, Sent, Next1, Limits1, -2)};
        {done, Cnt1, Rest1, Out, Limits1} ->
            Left = byte_size(Rest1) + Cnt1 div 8,
            Ended = fun(_, _, Rest2, Out2, S) -> {done, 0, Rest2, Out2, S} end,
            {ok, pause(0, 0, <<>>, Out, Sent, Ended, Limits1, Left)}
    catch
        throw:{bad, Name, Number} -> {error, {Name, Number}}
    end.

pause(Acc, Cnt, Rest, Out, Sent, Next, Limits, What) ->
    #limits{window = Window, base = Base, dictionary = Dictionary} = Limits,
    Size = byte_size(Out),
    New = binary:copy(binary:part(Out, Sent, Size - Sent)),
    %% only the window can be copied from later
    {Kept, Dropped} = case Size > Window + max(Window bsr 1, 65536) of
        true -> {binary:copy(binary:part(Out, Size - Window, Window)), Size - Window};
        false -> {Out, 0}
    end,
    {New, What, #state{acc = Acc, cnt = Cnt, rest = Rest, out = Kept,
                       sent = Size - Dropped, base = Base + Dropped, window = Window,
                       dictionary = Dictionary, next = Next}}.

%% ---- the parts that come once: they start over if the input stops midway

window(Acc, Cnt, Rest, Out, IsLarge, S) ->
    try window_bits({Acc, Cnt, Rest}, IsLarge) of
        {Bits, MayBeLarge, {Acc1, Cnt1, Rest1}} ->
            header(Acc1, Cnt1, Rest1, Out, {4, 11, 15, 16}, MayBeLarge,
                   S#limits{window = (1 bsl Bits) - 16})
    catch
        throw:starved ->
            {input, Acc, Cnt, Rest, Out,
             fun(Acc1, Cnt1, Rest1, Out1, S1) ->
                 window(Acc1, Cnt1, Rest1, Out1, IsLarge, S1)
             end, S}
    end.

window_bits(R0, IsLarge) ->
    case bits(1, R0) of
        {0, R1} -> {16, false, R1};
        {1, R1} ->
            case bits(3, R1) of
                {0, R2} ->
                    case bits(3, R2) of
                        {0, R3} -> {17, false, R3};
                        {1, R3} when IsLarge ->
                            {0, R4} = zero(bits(1, R3), window_bits),
                            {Bits, R5} = bits(6, R4),
                            (Bits < 10 orelse Bits > 30) andalso bad(window_bits),
                            {Bits, true, R5};
                        {1, _} -> bad(window_bits);
                        {N, R3} -> {8 + N, false, R3}
                    end;
                {N, R2} -> {17 + N, false, R2}
            end
    end.

header(Acc, Cnt, Rest, Out, Ring, IsLarge, S) ->
    try meta_block({Acc, Cnt, Rest}, IsLarge) of
        {ended, {Acc1, Cnt1, Rest1}} ->
            Acc1 band ((1 bsl (Cnt1 band 7)) - 1) =:= 0 orelse bad(padding_2),
            {done, Cnt1, Rest1, Out, S};
        {skip, Length, IsLast, R} ->
            skip(Length, IsLast, bytes_left(R), Out, Ring, IsLarge, S);
        {plain, Length, R} ->
            plain(Length, bytes_left(R), Out, Ring, IsLarge, S);
        {Length, Block, {NL, NC, ND}, {Acc1, Cnt1, Rest1}} ->
            command(Length, Acc1, Cnt1, Rest1, Out, NL, NC, ND, Ring, {Block, IsLarge}, S)
    catch
        throw:starved ->
            {input, Acc, Cnt, Rest, Out,
             fun(Acc1, Cnt1, Rest1, Out1, S1) ->
                 header(Acc1, Cnt1, Rest1, Out1, Ring, IsLarge, S1)
             end, S}
    end.

%% bytes that mean nothing to the output
skip(Length, IsLast, Rest, Out, Ring, IsLarge, S) ->
    case Rest of
        <<_:Length/binary, Rest1/binary>> when IsLast -> {done, 0, Rest1, Out, S};
        <<_:Length/binary, Rest1/binary>> -> header(0, 0, Rest1, Out, Ring, IsLarge, S);
        _ ->
            Left = Length - byte_size(Rest),
            {input, 0, 0, <<>>, Out,
             fun(_, _, Rest1, Out1, S1) ->
                 skip(Left, IsLast, Rest1, Out1, Ring, IsLarge, S1)
             end, S}
    end.

%% bytes that are the output as they are
plain(Length, Rest, Out, Ring, IsLarge, #limits{stop = Stop} = S) ->
    Count = min(Length, min(byte_size(Rest), Stop - byte_size(Out))),
    <<Piece:Count/binary, Rest1/binary>> = Rest,
    Out1 = <<Out/binary, Piece/binary>>,
    Next = fun(_, _, Rest2, Out2, S1) ->
        plain(Length - Count, Rest2, Out2, Ring, IsLarge, S1)
    end,
    if Count =:= Length -> header(0, 0, Rest1, Out1, Ring, IsLarge, S);
       byte_size(Out1) >= Stop -> {room, 0, 0, Rest1, Out1, Next, S};
       true -> {input, 0, 0, Rest1, Out1, Next, S}
    end.

meta_block(R0, IsLarge) ->
    {IsLast, R1} = bits(1, R0),
    {IsEmpty, R2} = case IsLast of
        1 -> bits(1, R1);
        0 -> {0, R1}
    end,
    case IsEmpty of
        1 -> {ended, R2};
        0 ->
            case bits(2, R2) of
                {3, R3} ->
                    {_, R4} = zero(bits(1, R3), reserved),
                    {Bytes, R5} = bits(2, R4),
                    {Length, R6} = little(Bytes, 8, exuberant_meta_nibble, R5),
                    {skip, case Bytes of 0 -> 0; _ -> Length + 1 end, IsLast =:= 1, padding(R6)};
                {N, R3} ->
                    {Length, R4} = little(N + 4, 4, exuberant_nibble, R3),
                    {IsPlain, R5} = case IsLast of
                        0 -> bits(1, R4);
                        1 -> {0, R4}
                    end,
                    case IsPlain of
                        1 -> {plain, Length + 1, padding(R5)};
                        0 -> codes(Length + 1, IsLast =:= 1, IsLarge, R5)
                    end
            end
    end.

%% a number in Count digits of Size bits each. Its last digit can't be a needless 0
little(Count, Size, Name, R) -> little(Count, Size, Name, R, 0, 0).

little(0, _, _, R, _, N) -> {N, R};
little(Left, Size, Name, R0, At, N) ->
    {Digit, R} = bits(Size, R0),
    Least = case Size of 4 -> 4; 8 -> 1 end,
    Left =:= 1 andalso Digit =:= 0 andalso At >= Least andalso bad(Name),
    little(Left - 1, Size, Name, R, At + 1, N bor (Digit bsl (At * Size))).

padding({Acc, Cnt, Rest}) ->
    Extra = Cnt band 7,
    Acc band ((1 bsl Extra) - 1) =:= 0 orelse bad(padding_1),
    {Acc bsr Extra, Cnt - Extra, Rest}.

%% whole bytes already taken into the accumulator go back in front of the rest
bytes_left({Acc, Cnt, Rest}) -> <<Acc:Cnt/little, Rest/binary>>.

codes(Length, IsLast, IsLarge, R0) ->
    {LiteralTypes, NL, R1} = block_types(R0),
    {CommandTypes, NC, R2} = block_types(R1),
    {DistanceTypes, ND, R3} = block_types(R2),
    {Postfix, R4} = bits(2, R3),
    {Direct0, R5} = bits(4, R4),
    Direct = Direct0 bsl Postfix,
    {Modes, R6} = times(count(LiteralTypes), R5, fun(R) -> bits(2, R) end),
    {LiteralTrees, LiteralMap, R7} = context_map(64 * count(LiteralTypes), R6),
    {DistanceTrees, DistanceMap, R8} = context_map(4 * count(DistanceTypes), R7),
    MostBits = case IsLarge of true -> 62; false -> 24 end,
    {LiteralCodes, R9} = times(LiteralTrees, R8, fun(R) -> code(256, R) end),
    {CommandCodes, R10} = times(count(CommandTypes), R9, fun(R) -> code(704, R) end),
    DistanceSize = 16 + Direct + (MostBits bsl (Postfix + 1)),
    {DistanceCodes, R11} = times(DistanceTrees, R10, fun(R) -> code(DistanceSize, R) end),
    Block = #block{is_last = IsLast, literal_types = LiteralTypes,
                   command_types = CommandTypes, distance_types = DistanceTypes,
                   literal_codes = by_context(64, LiteralMap, list_to_tuple(LiteralCodes)),
                   modes = list_to_tuple(Modes), command_codes = list_to_tuple(CommandCodes),
                   distance_codes = by_context(4, DistanceMap, list_to_tuple(DistanceCodes)),
                   postfix = Postfix, direct = Direct},
    {Length, pick_literals(pick_commands(pick_distances(Block))), {NL, NC, ND}, R11}.

count({_, _, _, _, Count}) -> Count.

pick_literals(#block{literal_types = Types, literal_codes = Codes, modes = Modes} = B) ->
    At = element(1, Types) + 1,
    %% no need to look around when every context has the same code
    Picked = case element(At, Codes) of
        {same, Code} -> Code;
        ByContext -> {element(At, Modes), ByContext}
    end,
    B#block{literals = Picked}.

pick_commands(#block{command_types = Types, command_codes = Codes} = B) ->
    B#block{commands = element(element(1, Types) + 1, Codes)}.

pick_distances(#block{distance_types = Types, distance_codes = Codes} = B) ->
    B#block{distances = case element(element(1, Types) + 1, Codes) of
        {same, Code} -> {Code, Code, Code, Code};
        ByContext -> ByContext
    end}.

%% the codes of each type of block, by context
by_context(Size, Map, Codes) ->
    list_to_tuple(by_context_each(Size, Map, Codes)).

by_context_each(_, [], _) -> [];
by_context_each(Size, Map, Codes) ->
    {[First | _] = Trees, Rest} = lists:split(Size, Map),
    Here = case lists:all(fun(Tree) -> Tree =:= First end, Trees) of
        true -> {same, element(First + 1, Codes)};
        false -> list_to_tuple([element(Tree + 1, Codes) || Tree <- Trees])
    end,
    [Here | by_context_each(Size, Rest, Codes)].

times(0, R, _) -> {[], R};
times(N, R0, Read) ->
    {First, R1} = Read(R0),
    {Others, R2} = times(N - 1, R1, Read),
    {[First | Others], R2}.

%% how many types of block there are, and how long the first block is
block_types(R0) ->
    case small_count(R0) of
        {1, R1} -> {{0, 1, none, none, 1}, 1 bsl 24, R1};
        {Count, R1} ->
            {TypeCode, R2} = code(Count + 2, R1),
            {LengthCode, R3} = code(26, R2),
            {Length, R4} = block_length(LengthCode, R3),
            {{0, 1, TypeCode, LengthCode, Count}, Length, R4}
    end.

%% 1 to 256
small_count(R0) ->
    case bits(1, R0) of
        {0, R1} -> {1, R1};
        {1, R1} ->
            {N, R2} = bits(3, R1),
            {Extra, R3} = bits(N, R2),
            {(1 bsl N) + 1 + Extra, R3}
    end.

block_length(Code, R0) ->
    {Symbol, R1} = symbol(Code, R0),
    Bits = element(Symbol + 1, {2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 6, 6, 7, 8, 9,
                                10, 11, 12, 13, 24}),
    Least = element(Symbol + 1, {1, 5, 9, 13, 17, 25, 33, 41, 49, 65, 81, 97, 113, 145, 177,
                                 209, 241, 305, 369, 497, 753, 1265, 2289, 4337, 8433, 16625}),
    {Extra, R2} = bits(Bits, R1),
    {Least + Extra, R2}.

%% the next block of a kind: its length, and the kind's types after it
next_block({Current, Before, TypeCode, LengthCode, Count}, R0) ->
    {Symbol, R1} = symbol(TypeCode, R0),
    Type = case Symbol of
        0 -> Before;
        1 when Current + 1 =:= Count -> 0;
        1 -> Current + 1;
        _ -> Symbol - 2
    end,
    {Length, R2} = block_length(LengthCode, R1),
    {{Type, Current, TypeCode, LengthCode, Count}, Length, R2}.

%% which code each context uses
context_map(Size, R0) ->
    case small_count(R0) of
        {1, R1} -> {1, lists:duplicate(Size, 0), R1};
        {Trees, R1} ->
            {MostRun, R2} = case bits(1, R1) of
                {0, R11} -> {0, R11};
                {1, R11} ->
                    {N, R12} = bits(4, R11),
                    {N + 1, R12}
            end,
            {Code, R3} = code(Trees + MostRun, R2),
            {Map, R4} = map_entries(Size, Code, MostRun, R3, []),
            case bits(1, R4) of
                {0, R5} -> {Trees, Map, R5};
                {1, R5} -> {Trees, to_front(Map, lists:seq(0, 255)), R5}
            end
    end.

map_entries(0, _, _, R, Acc) -> {lists:reverse(Acc), R};
map_entries(Left, Code, MostRun, R0, Acc) ->
    case symbol(Code, R0) of
        {0, R1} -> map_entries(Left - 1, Code, MostRun, R1, [0 | Acc]);
        {Run, R1} when Run =< MostRun ->
            {Extra, R2} = bits(Run, R1),
            Count = (1 bsl Run) + Extra,
            Count > Left andalso bad(context_map_repeat),
            map_entries(Left - Count, Code, MostRun, R2, lists:duplicate(Count, 0) ++ Acc);
        {Symbol, R1} -> map_entries(Left - 1, Code, MostRun, R1, [Symbol - MostRun | Acc])
    end.

to_front([], _) -> [];
to_front([0 | Map], [First | _] = Order) -> [First | to_front(Map, Order)];
to_front([At | Map], Order) ->
    {Before, [Found | After]} = lists:split(At, Order),
    [Found | to_front(Map, [Found | Before ++ After])].

%% ---- prefix codes

%% reads the description of a code for symbols under Size. The code is a tuple
%% that the next 8 bits are an index of, with the symbol * 16 + its length, or for
%% longer ones the tuple for the bits after those
code(Size, R0) ->
    case bits(2, R0) of
        {1, R1} ->
            {N, R2} = bits(2, R1),
            Bits = bits_for(Size - 1),
            {Symbols, R3} = times(N + 1, R2, fun(R) -> bits(Bits, R) end),
            lists:all(fun(Symbol) -> Symbol < Size end, Symbols) orelse
                bad(simple_huffman_alphabet),
            length(lists:usort(Symbols)) =:= N + 1 orelse bad(simple_huffman_same),
            case {Symbols, N} of
                {[A], 0} -> {table([{0, A}]), R3};
                {[A, B], 1} -> {table([{1, A}, {1, B}]), R3};
                {[A, B, C], 2} -> {table([{1, A}, {2, B}, {2, C}]), R3};
                {[A, B, C, D], 3} ->
                    case bits(1, R3) of
                        {0, R4} -> {table([{2, A}, {2, B}, {2, C}, {2, D}]), R4};
                        {1, R4} -> {table([{1, A}, {2, B}, {3, C}, {3, D}]), R4}
                    end
            end;
        {Skip, R1} ->
            Order = lists:nthtail(Skip, [1, 2, 3, 4, 0, 5, 17, 6, 16, 7, 8, 9, 10, 11, 12, 13,
                                         14, 15]),
            {Lengths, R2} = length_lengths(Order, 32, R1, []),
            LengthCode = table(case Lengths of
                [{_, Only}] -> [{0, Only}];
                _ -> Lengths
            end),
            {Used, R3} = code_lengths(0, Size, 32768, LengthCode, 8, {0, 0}, R2, []),
            {table(Used), R3}
    end.

bits_for(0) -> 0;
bits_for(N) -> 1 + bits_for(N bsr 1).

length_lengths([Symbol | Order], Space, R0, Acc) when Space > 0 ->
    {Acc0, Cnt, _} = R1 = filled(R0),
    {Length, Took} = element((Acc0 band 15) + 1,
                             {{0, 2}, {4, 2}, {3, 2}, {2, 3}, {0, 2}, {4, 2}, {3, 2}, {1, 4},
                              {0, 2}, {4, 2}, {3, 2}, {2, 3}, {0, 2}, {4, 2}, {3, 2}, {5, 4}}),
    Took > Cnt andalso throw(starved),
    R2 = drop(Took, R1),
    case Length of
        0 -> length_lengths(Order, Space, R2, Acc);
        _ -> length_lengths(Order, Space - (32 bsr Length), R2, [{Length, Symbol} | Acc])
    end;
length_lengths(_, Space, R, Acc) ->
    Space =:= 0 orelse length(Acc) =:= 1 orelse bad(cl_space),
    {Acc, R}.

%% {Kind, Count} is the run that the last symbols made, which another symbol of
%% the same kind makes longer
code_lengths(At, Size, Space, Code, Last, {Kind, Count}, R0, Acc) when At < Size, Space > 0 ->
    case symbol(Code, R0) of
        {0, R1} -> code_lengths(At + 1, Size, Space, Code, Last, {0, 0}, R1, Acc);
        {Length, R1} when Length < 16 ->
            code_lengths(At + 1, Size, Space - (32768 bsr Length), Code, Length, {0, 0}, R1,
                         [{Length, At} | Acc]);
        {Repeat, R1} ->
            Bits = Repeat - 14,
            {Extra, R2} = bits(Bits, R1),
            Before = case Kind of Repeat -> Count; _ -> 0 end,
            Total = case Before of
                0 -> 3 + Extra;
                _ -> ((Before - 2) bsl Bits) + 3 + Extra
            end,
            New = Total - Before,
            At + New > Size andalso bad(huffman_space),
            case Repeat of
                16 ->
                    Acc1 = lists:foldl(fun(S, A) -> [{Last, S} | A] end, Acc,
                                       lists:seq(At, At + New - 1)),
                    code_lengths(At + New, Size, Space - (New bsl (15 - Last)), Code, Last,
                                 {16, Total}, R2, Acc1);
                17 -> code_lengths(At + New, Size, Space, Code, Last, {17, Total}, R2, Acc)
            end
    end;
code_lengths(_, _, Space, _, _, _, R, Acc) ->
    Space =:= 0 orelse bad(huffman_space),
    {Acc, R}.

%% the lookup for symbols with these lengths, each code following the one before
table(Lengths) ->
    {Entries, _} = lists:mapfoldl(fun({Length, Symbol}, Code) ->
        {{Length, Code bsr (15 - Length), Symbol}, Code + (1 bsl (15 - Length))}
    end, 0, lists:sort(Lengths)),
    {Short, Long} = lists:splitwith(fun({Length, _, _}) -> Length =< 8 end, Entries),
    Spread = lists:append([lists:duplicate(1 bsl (8 - Length), Symbol bsl 4 bor Length)
                           || {Length, _, Symbol} <- Short]),
    by_bits(8, list_to_tuple(Spread ++ longer(Long))).

%% one table for each first 8 bits that codes share
longer([]) -> [];
longer([{Length, Code, _} | _] = Entries) ->
    Prefix = Code bsr (Length - 8),
    {Here, Others} = lists:splitwith(fun({L, C, _}) -> C bsr (L - 8) =:= Prefix end, Entries),
    {Most, _, _} = lists:last(Here),
    Table = lists:append([lists:duplicate(1 bsl (Most - L), S bsl 4 bor L)
                          || {L, _, S} <- Here]),
    [{(1 bsl (Most - 8)) - 1, by_bits(Most - 8, list_to_tuple(Table))} | longer(Others)].

%% codes come highest bit first, and the index has the first bit lowest
by_bits(Bits, Table) ->
    list_to_tuple([element(reversed(Bits, I, 0) + 1, Table)
                   || I <- lists:seq(0, (1 bsl Bits) - 1)]).

reversed(0, _, Acc) -> Acc;
reversed(Bits, N, Acc) -> reversed(Bits - 1, N bsr 1, Acc bsl 1 bor (N band 1)).

%% ---- reading bits outside the loops. Starved when there aren't enough

filled({Acc, Cnt, Rest} = R) when Cnt < 24 ->
    case Rest of
        <<Word:32/little, Rest1/binary>> -> {Acc bor (Word bsl Cnt), Cnt + 32, Rest1};
        <<Byte, Rest1/binary>> -> filled({Acc bor (Byte bsl Cnt), Cnt + 8, Rest1});
        <<>> -> R
    end;
filled(R) -> R.

drop(Count, {Acc, Cnt, Rest}) -> {Acc bsr Count, Cnt - Count, Rest}.

bits(0, R) -> {0, R};
bits(Count, R0) ->
    case filled(R0) of
        {Acc, Cnt, Rest} when Count =< Cnt ->
            {Acc band ((1 bsl Count) - 1), {Acc bsr Count, Cnt - Count, Rest}};
        _ -> throw(starved)
    end.

symbol(Code, R0) ->
    {Acc, Cnt, Rest} = filled(R0),
    Entry = entry(Acc, Code),
    Length = Entry band 15,
    Length > Cnt andalso throw(starved),
    {Entry bsr 4, {Acc bsr Length, Cnt - Length, Rest}}.

entry(Acc, Code) ->
    case element((Acc band 255) + 1, Code) of
        {Mask, Table} -> element(((Acc bsr 8) band Mask) + 1, Table);
        Entry -> Entry
    end.

zero({0, _} = Read, _) -> Read;
zero(_, Name) -> bad(Name).

%% ---- the loops. Left is how much output the meta-block still has to make, and
%% NL, NC and ND how many literals, commands and distances the current blocks have

command(0, Acc, Cnt, Rest, Out, _, _, _, Ring, {#block{is_last = false}, IsLarge}, S) ->
    header(Acc, Cnt, Rest, Out, Ring, IsLarge, S);
command(0, Acc, Cnt, Rest, Out, _, _, _, _, _, S) ->
    Acc band ((1 bsl (Cnt band 7)) - 1) =:= 0 orelse bad(padding_2),
    {done, Cnt, Rest, Out, S};
command(Left, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, {B, IsLarge} = M, S) ->
    try command_lengths(NC, B, {Acc, Cnt, Rest}) of
        {Insert, Copy, IsSame, NC1, B1, {Acc1, Cnt1, Rest1}} ->
            Insert > Left andalso bad(block_length_1),
            literals(Insert, Left - Insert, Copy, IsSame, Acc1, Cnt1, Rest1, Out, NL, NC1, ND,
                     Ring, {B1, IsLarge}, S)
    catch
        throw:starved ->
            {input, Acc, Cnt, Rest, Out,
             fun(Acc1, Cnt1, Rest1, Out1, S1) ->
                 command(Left, Acc1, Cnt1, Rest1, Out1, NL, NC, ND, Ring, M, S1)
             end, S}
    end.

command_lengths(0, #block{command_types = Types} = B, R0) ->
    {Types1, Length, R1} = next_block(Types, R0),
    command_lengths(Length, pick_commands(B#block{command_types = Types1}), R1);
command_lengths(NC, #block{commands = Code} = B, R0) ->
    {Symbol, R1} = symbol(Code, R0),
    {InsertBase, CopyBase} = element((Symbol bsr 6) + 1,
                                     {{1, 1}, {1, 9}, {1, 1}, {1, 9}, {9, 1}, {9, 9}, {1, 17},
                                      {17, 1}, {9, 17}, {17, 9}, {17, 17}}),
    InsertCode = InsertBase + ((Symbol bsr 3) band 7),
    CopyCode = CopyBase + (Symbol band 7),
    {InsertExtra, R2} = bits(element(InsertCode, {0, 0, 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5,
                                                  5, 6, 7, 8, 9, 10, 12, 14, 24}), R1),
    {CopyExtra, R3} = bits(element(CopyCode, {0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5,
                                              5, 6, 7, 8, 9, 10, 24}), R2),
    Insert = InsertExtra + element(InsertCode, {0, 1, 2, 3, 4, 5, 6, 8, 10, 14, 18, 26, 34, 50,
                                                66, 98, 130, 194, 322, 578, 1090, 2114, 6210,
                                                22594}),
    Copy = CopyExtra + element(CopyCode, {2, 3, 4, 5, 6, 7, 8, 9, 10, 12, 14, 18, 22, 30, 38,
                                          54, 70, 102, 134, 198, 326, 582, 1094, 2118}),
    {Insert, Copy, Symbol < 128, NC - 1, B, R3}.

literals(0, 0, _, _, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, S) ->
    command(0, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, S);
literals(0, Left, Copy, IsSame, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, S) ->
    distance(Left, Copy, IsSame, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, S);
literals(Count, Left, Copy, IsSame, Acc, Cnt, Rest, Out, 0, NC, ND, Ring, {B, IsLarge} = M, S) ->
    try next_block(B#block.literal_types, {Acc, Cnt, Rest}) of
        {Types, NL, {Acc1, Cnt1, Rest1}} ->
            B1 = pick_literals(B#block{literal_types = Types}),
            literals(Count, Left, Copy, IsSame, Acc1, Cnt1, Rest1, Out, NL, NC, ND, Ring,
                     {B1, IsLarge}, S)
    catch
        throw:starved ->
            {input, Acc, Cnt, Rest, Out,
             fun(Acc1, Cnt1, Rest1, Out1, S1) ->
                 literals(Count, Left, Copy, IsSame, Acc1, Cnt1, Rest1, Out1, 0, NC, ND, Ring, M,
                          S1)
             end, S}
    end;
literals(Count, Left, Copy, IsSame, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, {B, _} = M,
         #limits{stop = Stop} = S) ->
    Size = byte_size(Out),
    Run = min(Count, min(NL, Stop - Size)),
    {Acc1, Cnt1, Rest1, Out1} = case B#block.literals of
        {Mode, Codes} when is_integer(Mode) ->
            {One, Two} = last_two(Size, Out),
            literal_run(Run, One, Two, Acc, Cnt, Rest, Out, Mode, Codes);
        Code -> literal_run(Run, Acc, Cnt, Rest, Out, Code)
    end,
    Made = byte_size(Out1) - Size,
    Next = fun(Acc2, Cnt2, Rest2, Out2, S1) ->
        literals(Count - Made, Left, Copy, IsSame, Acc2, Cnt2, Rest2, Out2, NL - Made, NC, ND,
                 Ring, M, S1)
    end,
    if Made < Run -> {input, Acc1, Cnt1, Rest1, Out1, Next, S};
       Made < Count, Size + Made >= Stop -> {room, Acc1, Cnt1, Rest1, Out1, Next, S};
       true ->
           literals(Count - Made, Left, Copy, IsSame, Acc1, Cnt1, Rest1, Out1, NL - Made, NC, ND,
                    Ring, M, S)
    end.

last_two(0, _) -> {0, 0};
last_two(1, Out) -> {binary:at(Out, 0), 0};
last_two(Size, Out) -> {binary:at(Out, Size - 1), binary:at(Out, Size - 2)}.

%% stops early if the input does
literal_run(0, Acc, Cnt, Rest, Out, _) -> {Acc, Cnt, Rest, Out};
literal_run(Run, Acc, Cnt, <<Word:32/little, Rest/binary>>, Out, Code) when Cnt < 15 ->
    literal_run(Run, Acc bor (Word bsl Cnt), Cnt + 32, Rest, Out, Code);
literal_run(Run, Acc, Cnt, <<Byte, Rest/binary>>, Out, Code) when Cnt < 15 ->
    literal_run(Run, Acc bor (Byte bsl Cnt), Cnt + 8, Rest, Out, Code);
literal_run(Run, Acc, Cnt, Rest, Out, Code) ->
    Entry = entry(Acc, Code),
    case Entry band 15 of
        Length when Length =< Cnt ->
            literal_run(Run - 1, Acc bsr Length, Cnt - Length, Rest,
                        <<Out/binary, (Entry bsr 4)>>, Code);
        _ -> {Acc, Cnt, Rest, Out}
    end.

literal_run(0, _, _, Acc, Cnt, Rest, Out, _, _) -> {Acc, Cnt, Rest, Out};
literal_run(Run, One, Two, Acc, Cnt, <<Word:32/little, Rest/binary>>, Out, Mode, Codes)
  when Cnt < 15 ->
    literal_run(Run, One, Two, Acc bor (Word bsl Cnt), Cnt + 32, Rest, Out, Mode, Codes);
literal_run(Run, One, Two, Acc, Cnt, <<Byte, Rest/binary>>, Out, Mode, Codes) when Cnt < 15 ->
    literal_run(Run, One, Two, Acc bor (Byte bsl Cnt), Cnt + 8, Rest, Out, Mode, Codes);
literal_run(Run, One, Two, Acc, Cnt, Rest, Out, Mode, Codes) ->
    Entry = entry(Acc, element(spark_brotli_words_ffi:context(Mode, One, Two) + 1, Codes)),
    case Entry band 15 of
        Length when Length =< Cnt ->
            Byte = Entry bsr 4,
            literal_run(Run - 1, Byte, One, Acc bsr Length, Cnt - Length, Rest,
                        <<Out/binary, Byte>>, Mode, Codes);
        _ -> {Acc, Cnt, Rest, Out}
    end.

distance(Left, Copy, true, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, S) ->
    copy(Left, Copy, element(1, Ring), true, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, S);
distance(Left, Copy, false, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, {B, IsLarge} = M, S) ->
    try read_distance(ND, Copy, Ring, B, {Acc, Cnt, Rest}) of
        {Distance, IsLast, ND1, B1, {Acc1, Cnt1, Rest1}} ->
            copy(Left, Copy, Distance, IsLast, Acc1, Cnt1, Rest1, Out, NL, NC, ND1, Ring,
                 {B1, IsLarge}, S)
    catch
        throw:starved ->
            {input, Acc, Cnt, Rest, Out,
             fun(Acc1, Cnt1, Rest1, Out1, S1) ->
                 distance(Left, Copy, false, Acc1, Cnt1, Rest1, Out1, NL, NC, ND, Ring, M, S1)
             end, S}
    end.

read_distance(0, Copy, Ring, #block{distance_types = Types} = B, R0) ->
    {Types1, Length, R1} = next_block(Types, R0),
    read_distance(Length, Copy, Ring, pick_distances(B#block{distance_types = Types1}), R1);
read_distance(ND, Copy, Ring, #block{distances = Codes, postfix = Postfix,
                                     direct = Direct} = B, R0) ->
    case symbol(element(min(Copy, 5) - 1, Codes), R0) of
        {0, R1} -> {element(1, Ring), true, ND - 1, B, R1};
        {Symbol, R1} when Symbol < 16 ->
            {At, Off} = element(Symbol, {{2, 0}, {3, 0}, {4, 0}, {1, -1}, {1, 1}, {1, -2}, {1, 2},
                                         {1, -3}, {1, 3}, {2, -1}, {2, 1}, {2, -2}, {2, 2},
                                         {2, -3}, {2, 3}}),
            Distance = element(At, Ring) + Off,
            Distance > 0 orelse bad(distance),
            {Distance, false, ND - 1, B, R1};
        {Symbol, R1} when Symbol < 16 + Direct -> {Symbol - 15, false, ND - 1, B, R1};
        {Symbol, R1} ->
            N = Symbol - Direct - 16,
            High = N bsr Postfix,
            Bits = 1 + (High bsr 1),
            {Extra, R2} = wide_bits(Bits, R1),
            Offset = ((2 + (High band 1)) bsl Bits) - 4,
            Distance = ((Offset + Extra) bsl Postfix) + (N band ((1 bsl Postfix) - 1)) +
                Direct + 1,
            {Distance, false, ND - 1, B, R2}
    end.

wide_bits(Bits, R0) when Bits =< 24 -> bits(Bits, R0);
wide_bits(Bits, R0) ->
    {Low, R1} = bits(24, R0),
    {High, R2} = wide_bits(Bits - 24, R1),
    {Low bor (High bsl 24), R2}.

copy(Left, Copy, Distance, IsLast, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M,
     #limits{window = Window, base = Base, dictionary = Dictionary} = S) ->
    Farthest = min(Window, Base + byte_size(Out)),
    Beyond = Distance - Farthest,
    Given = byte_size(Dictionary),
    if Beyond =< 0 ->
           Copy > Left andalso bad(block_length_2),
           copied(Copy, Left - Copy, Distance, Acc, Cnt, Rest, Out, NL, NC, ND,
                  pushed(IsLast, Distance, Ring), M, S);
       Distance > ?MAX_DISTANCE -> bad(distance);
       Beyond =< Given ->
           Copy > Beyond andalso bad(compound_dictionary),
           Copy > Left andalso bad(block_length_2),
           Word = binary:part(Dictionary, Given - Beyond, Copy),
           word(Word, Left - Copy, Acc, Cnt, Rest, Out, NL, NC, ND,
                pushed(IsLast, Distance, Ring), M, S);
       true ->
           Word = case spark_brotli_words_ffi:word(Copy, Beyond - Given - 1) of
               {ok, Found} -> Found;
               {error, Name} -> bad(Name)
           end,
           byte_size(Word) > Left andalso bad(block_length_2),
           word(Word, Left - byte_size(Word), Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, S)
    end.

pushed(true, _, Ring) -> Ring;
pushed(false, Distance, {One, Two, Three, _}) -> {Distance, One, Two, Three}.

%% a copy that reaches its own output repeats it
copied(Count, Left, Distance, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M,
       #limits{stop = Stop} = S) ->
    Size = byte_size(Out),
    case min(Count, Stop - Size) of
        Count when Distance >= Count ->
            Piece = binary:part(Out, Size - Distance, Count),
            command(Left, Acc, Cnt, Rest, <<Out/binary, Piece/binary>>, NL, NC, ND, Ring, M, S);
        Here ->
            Piece = binary:part(Out, Size - Distance, min(Distance, Here)),
            Times = (Here + Distance - 1) div Distance,
            <<Pieces:Here/binary, _/binary>> = binary:copy(Piece, max(1, Times)),
            Out1 = <<Out/binary, Pieces/binary>>,
            case Count - Here of
                0 -> command(Left, Acc, Cnt, Rest, Out1, NL, NC, ND, Ring, M, S);
                More ->
                    {room, Acc, Cnt, Rest, Out1,
                     fun(Acc2, Cnt2, Rest2, Out2, S1) ->
                         copied(More, Left, Distance, Acc2, Cnt2, Rest2, Out2, NL, NC, ND, Ring,
                                M, S1)
                     end, S}
            end
    end.

word(Word, Left, Acc, Cnt, Rest, Out, NL, NC, ND, Ring, M, #limits{stop = Stop} = S) ->
    case Stop - byte_size(Out) of
        Room when Room >= byte_size(Word) ->
            command(Left, Acc, Cnt, Rest, <<Out/binary, Word/binary>>, NL, NC, ND, Ring, M, S);
        Room ->
            <<Now:Room/binary, Later/binary>> = Word,
            {room, Acc, Cnt, Rest, <<Out/binary, Now/binary>>,
             fun(Acc2, Cnt2, Rest2, Out2, S1) ->
                 word(Later, Left, Acc2, Cnt2, Rest2, Out2, NL, NC, ND, Ring, M, S1)
             end, S}
    end.

%% ---- what can be wrong with the input, by brotli's own names and numbers

bad(Name) ->
    {Text, Number} = case Name of
        exuberant_nibble -> {<<"_ERROR_FORMAT_EXUBERANT_NIBBLE">>, -1};
        reserved -> {<<"_ERROR_FORMAT_RESERVED">>, -2};
        exuberant_meta_nibble -> {<<"_ERROR_FORMAT_EXUBERANT_META_NIBBLE">>, -3};
        simple_huffman_alphabet -> {<<"_ERROR_FORMAT_SIMPLE_HUFFMAN_ALPHABET">>, -4};
        simple_huffman_same -> {<<"_ERROR_FORMAT_SIMPLE_HUFFMAN_SAME">>, -5};
        cl_space -> {<<"_ERROR_FORMAT_CL_SPACE">>, -6};
        huffman_space -> {<<"_ERROR_FORMAT_HUFFMAN_SPACE">>, -7};
        context_map_repeat -> {<<"_ERROR_FORMAT_CONTEXT_MAP_REPEAT">>, -8};
        block_length_1 -> {<<"_ERROR_FORMAT_BLOCK_LENGTH_1">>, -9};
        block_length_2 -> {<<"_ERROR_FORMAT_BLOCK_LENGTH_2">>, -10};
        transform -> {<<"_ERROR_FORMAT_TRANSFORM">>, -11};
        dictionary -> {<<"_ERROR_FORMAT_DICTIONARY">>, -12};
        window_bits -> {<<"_ERROR_FORMAT_WINDOW_BITS">>, -13};
        padding_1 -> {<<"_ERROR_FORMAT_PADDING_1">>, -14};
        padding_2 -> {<<"_ERROR_FORMAT_PADDING_2">>, -15};
        distance -> {<<"_ERROR_FORMAT_DISTANCE">>, -16};
        compound_dictionary -> {<<"_ERROR_COMPOUND_DICTIONARY">>, -18}
    end,
    throw({bad, Text, Number}).
