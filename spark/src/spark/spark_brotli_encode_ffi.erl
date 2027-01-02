-module(spark_brotli_encode_ffi).
-export([new/4, write/3]).

%% Writes brotli, rfc 7932. Each piece of input becomes one meta-block with one
%% type of block of each kind. Unlike the reference encoder it never splits a
%% piece where its statistics change, and never points at the built-in words, so
%% short texts come out somewhat bigger

%% `data` is what matches can reach back to with the input not written yet after
%% it, and starts at position `base`. Positions count from the start of the given
%% dictionary. `acc` has the `cnt` bits that don't fill a byte yet
-record(state, {quality, window, is_large, data, base = 0, given, at, last = {4, 11, 15, 16},
                index = none, acc, cnt}).

%% a place to look for matches by four bytes: each of the 2^bits buckets has a
%% count and the last `ways` positions
-record(index, {ref, bits, ways}).

-define(PIECE, 262144).

%% the bits an encoder starts with say how far back it may point
new(Quality0, WindowBits0, IsLarge, Given) ->
    Quality = max(0, min(11, Quality0)),
    Most = case IsLarge of true -> 30; false -> 24 end,
    WindowBits = max(10, min(Most, WindowBits0)),
    {Acc, Cnt} = if
        IsLarge -> {(WindowBits bsl 8) bor 16#11, 14};
        WindowBits =:= 16 -> {0, 1};
        WindowBits =:= 17 -> {1, 7};
        WindowBits > 17 -> {((WindowBits - 17) bsl 1) bor 1, 4};
        true -> {((WindowBits - 8) bsl 4) bor 1, 7}
    end,
    #state{quality = Quality, window = (1 bsl WindowBits) - 16, is_large = IsLarge, data = Given,
           given = byte_size(Given), at = byte_size(Given), acc = Acc, cnt = Cnt}.

%% takes input and gives what can be written. Process may keep some for later,
%% flush makes all of it readable and finish ends the stream
write(S0, Input, metadata) ->
    {Out, S} = write(S0, <<>>, flush),
    Size = byte_size(Input),
    Bytes = case Size of
        0 -> 0;
        _ -> (bit_length(Size - 1) + 7) div 8
    end,
    Length = case Bytes of 0 -> 0; _ -> Size - 1 end,
    %% not last, no nibbles, a reserved 0 and then how many bytes the length has
    Head = {2#0110 bor (Bytes bsl 4) bor (Length bsl 6), 6 + 8 * Bytes},
    {Acc, Cnt, Bin} = aligned(emit(Head, {S#state.acc, S#state.cnt, Out})),
    {<<Bin/binary, Input/binary>>, S#state{acc = Acc, cnt = Cnt}};
write(#state{data = Data0} = S0, Input, Kind) ->
    Data = case Input of
        <<>> -> Data0;
        _ -> <<Data0/binary, Input/binary>>
    end,
    #state{acc = Acc, cnt = Cnt} = S1 = with_index(S0#state{data = Data}, Kind),
    pieces(S1, Kind, {Acc, Cnt, <<>>}).

pieces(#state{data = Data, base = Base, at = At} = S, Kind, W) ->
    case Base + byte_size(Data) - At of
        Left when Left >= ?PIECE, Left > 0 ->
            IsLast = Kind =:= finish andalso Left =:= ?PIECE,
            {S1, W1} = piece(S, ?PIECE, IsLast, W),
            case IsLast of
                true -> written(S1, aligned(W1));
                false -> pieces(S1, Kind, W1)
            end;
        _ when Kind =:= process -> written(S, W);
        0 when Kind =:= finish -> written(S, aligned(emit({3, 2}, W)));
        0 -> written(S, flushed(W));
        Left when Kind =:= finish ->
            {S1, W1} = piece(S, Left, true, W),
            written(S1, aligned(W1));
        Left ->
            {S1, W1} = piece(S, Left, false, W),
            written(S1, flushed(W1))
    end.

written(#state{data = Data, base = Base, at = At, window = Window} = S, {Acc, Cnt, Out}) ->
    Keep = At - Window,
    S1 = S#state{acc = Acc, cnt = Cnt},
    %% what no match can reach any more goes, once there's enough of it
    case Keep - Base of
        Extra when Extra > Window; Extra > 0, Extra > byte_size(Data) div 2 ->
            Kept = binary:copy(binary:part(Data, Extra, byte_size(Data) - Extra)),
            {Out, S1#state{data = Kept, base = Keep}};
        _ -> {Out, S1}
    end.

%% an empty block of metadata takes the output to a whole byte
flushed({_, 0, _} = W) -> W;
flushed(W) -> aligned(emit({2#000110, 6}, W)).

%% ---- writing bits, lowest first

emit({_, 0}, W) -> W;
emit({Value, Bits}, {Acc, Cnt, Out}) ->
    whole(Acc bor (Value bsl Cnt), Cnt + Bits, Out).

whole(Acc, Cnt, Out) when Cnt >= 8 ->
    Bytes = Cnt bsr 3,
    Bits = Bytes * 8,
    {Acc bsr Bits, Cnt - Bits, <<Out/binary, Acc:Bits/little>>};
whole(Acc, Cnt, Out) -> {Acc, Cnt, Out}.

emit_all(Parts, W) -> lists:foldl(fun emit/2, W, Parts).

aligned({_, 0, _} = W) -> W;
aligned({Acc, _, Out}) -> {0, 0, <<Out/binary, Acc>>}.

bit_length(0) -> 0;
bit_length(N) when N >= 65536 -> 16 + bit_length(N bsr 16);
bit_length(N) when N >= 256 -> 8 + bit_length(N bsr 8);
bit_length(N) when N >= 16 -> 4 + bit_length(N bsr 4);
bit_length(N) -> 1 + bit_length(N bsr 1).

%% ---- a meta-block

piece(#state{at = At, data = Data, base = Base, given = Given, last = Last} = S, Length, IsLast,
      W) ->
    Piece = binary:part(Data, At - Base, Length),
    {Commands, Last1} = commands(S, At + Length),
    S1 = S#state{at = At + Length, last = Last1},
    Start = bits_in(W),
    Head = head(Length, IsLast, false),
    DistanceSize = case S#state.is_large of true -> 140; false -> 64 end,
    W1 = coded(Data, Given - Base, At - Base, Commands, S#state.quality, DistanceSize,
               emit_all(Head, W)),
    %% bytes that don't compress go in as they are
    case bits_in(W1) - Start > (Length + 4) * 8 of
        false -> {S1, W1};
        true ->
            {_, _, Out} = aligned(emit_all(head(Length, false, true), W)),
            W2 = {0, 0, <<Out/binary, Piece/binary>>},
            {S1#state{last = Last}, case IsLast of
                true -> emit({3, 2}, W2);
                false -> W2
            end}
    end.

bits_in({_, Cnt, Out}) -> bit_size(Out) + Cnt.

head(Length, IsLast, IsPlain) ->
    Nibbles = max(4, (bit_length(Length - 1) + 3) div 4),
    [case IsLast of true -> {1, 2}; false -> {0, 1} end,
     {Nibbles - 4, 2}, {Length - 1, Nibbles * 4},
     case {IsLast, IsPlain} of
         {true, _} -> {0, 0};
         {false, true} -> {1, 1};
         {false, false} -> {0, 1}
     end].

%% a command is {how many literals, its symbol, the bits after that, the symbol for
%% its distance or none, the bits after that, how long its copy is}
%% The output starts at Zero in Data and this piece at Start
coded(Data, Zero, Start, Commands, Quality, DistanceSize, W0) ->
    Literals = literals(Commands, Data, Zero, Start),
    {Mode, Map, LiteralCodes, LiteralParts} = literal_codes(Literals, Quality),
    {CommandCode, CommandParts} = code(704, counted([C || {_, C, _, _, _, _} <- Commands])),
    {DistanceCode, DistanceParts} =
        code(DistanceSize, counted([D || {_, _, _, D, _, _} <- Commands, D =/= none])),
    %% one type of each block, and distances without postfix or direct codes
    W1 = emit_all([{0, 3}, {0, 6}, {Mode, 2}], W0),
    W2 = emit_all(context_map(Map), W1),
    W3 = emit_all(LiteralParts, emit_all([{0, 1}], W2)),
    W4 = emit_all(DistanceParts, emit_all(CommandParts, W3)),
    Lookup = case LiteralCodes of
        [One] -> One;
        _ -> {Mode, list_to_tuple([element(Tree + 1, list_to_tuple(LiteralCodes))
                                   || Tree <- Map])}
    end,
    body(Commands, Literals, Lookup, CommandCode, DistanceCode, W4).

counted(Symbols) ->
    lists:foldl(fun(Symbol, Counts) ->
        case Counts of
            #{Symbol := N} -> Counts#{Symbol := N + 1};
            _ -> Counts#{Symbol => 1}
        end
    end, #{}, Symbols).

body([], [], _, _, _, W) -> W;
body([{_, Symbol, Extra, Distance, DistanceExtra, _} | Commands],
     [{Insert, Bytes, {One, Two}} | Literals], Lookup, CommandCode, DistanceCode, W0) ->
    {Acc, Cnt, Out} = emit(Extra, emit(packed(Symbol, CommandCode), W0)),
    W1 = case Lookup of
        {Mode, Codes} when is_integer(Mode) ->
            put_literals(Insert, Bytes, One, Two, Acc, Cnt, Out, Mode, Codes);
        Code -> put_literals(Insert, Bytes, Acc, Cnt, Out, Code)
    end,
    W2 = case Distance of
        none -> W1;
        _ -> emit(DistanceExtra, emit(packed(Distance, DistanceCode), W1))
    end,
    body(Commands, Literals, Lookup, CommandCode, DistanceCode, W2).

packed(Symbol, Code) ->
    Entry = element(Symbol + 1, Code),
    {Entry bsr 4, Entry band 15}.

put_literals(Count, Bytes, Acc, Cnt, Out, Code) when Cnt >= 32 ->
    put_literals(Count, Bytes, Acc bsr 32, Cnt - 32, <<Out/binary, Acc:32/little>>, Code);
put_literals(0, _, Acc, Cnt, Out, _) -> whole(Acc, Cnt, Out);
put_literals(Count, <<Byte, Bytes/binary>>, Acc, Cnt, Out, Code) ->
    Entry = element(Byte + 1, Code),
    put_literals(Count - 1, Bytes, Acc bor ((Entry bsr 4) bsl Cnt), Cnt + (Entry band 15), Out,
                 Code).

put_literals(Count, Bytes, One, Two, Acc, Cnt, Out, Mode, Codes) when Cnt >= 32 ->
    put_literals(Count, Bytes, One, Two, Acc bsr 32, Cnt - 32, <<Out/binary, Acc:32/little>>,
                 Mode, Codes);
put_literals(0, _, _, _, Acc, Cnt, Out, _, _) -> whole(Acc, Cnt, Out);
put_literals(Count, <<Byte, Bytes/binary>>, One, Two, Acc, Cnt, Out, Mode, Codes) ->
    Code = element(spark_brotli_words_ffi:context(Mode, One, Two) + 1, Codes),
    Entry = element(Byte + 1, Code),
    put_literals(Count - 1, Bytes, Byte, One, Acc bor ((Entry bsr 4) bsl Cnt),
                 Cnt + (Entry band 15), Out, Mode, Codes).

%% ---- codes for literals

%% each command's literals, with how many there are and the two bytes before them
literals([], _, _, _) -> [];
literals([{Insert, _, _, _, _, Copy} | Commands], Data, Zero, At) ->
    [{Insert, binary:part(Data, At, Insert), two_before(At - Zero, At, Data)}
     | literals(Commands, Data, Zero, At + Insert + Copy)].

two_before(0, _, _) -> {0, 0};
two_before(1, At, Data) -> {binary:at(Data, At - 1), 0};
two_before(_, At, Data) -> {binary:at(Data, At - 1), binary:at(Data, At - 2)}.

literal_codes(Literals, Quality) ->
    Total = lists:sum([Count || {Count, _, _} <- Literals]),
    Alone = literal_counts(Literals),
    One = {0, lists:duplicate(64, 0), [Alone]},
    {Mode, Map, Groups} = case Quality >= 5 andalso Total >= 256 of
        false -> One;
        true ->
            Mode0 = case mostly_text(Alone) of true -> 2; false -> 3 end,
            {Map0, Groups0} = grouped(context_counts(Literals, Mode0)),
            Cost = lists:sum([cost(Group) || Group <- Groups0]) + 200,
            case length(Groups0) > 1 andalso Cost < cost(Alone) of
                true -> {Mode0, Map0, Groups0};
                false -> One
            end
    end,
    {Codes, Parts} = lists:unzip([code(256, Group) || Group <- Groups]),
    {Mode, Map, Codes, lists:append(Parts)}.

literal_counts(Literals) ->
    Counts = counters:new(256, []),
    [count_bytes(Bytes, Counts) || {_, Bytes, _} <- Literals],
    from_counters(Counts, 0).

count_bytes(<<Byte, Bytes/binary>>, Counts) ->
    counters:add(Counts, Byte + 1, 1),
    count_bytes(Bytes, Counts);
count_bytes(<<>>, _) -> ok.

context_counts(Literals, Mode) ->
    Counts = counters:new(64 * 256, []),
    [count_contexts(Bytes, One, Two, Mode, Counts) || {_, Bytes, {One, Two}} <- Literals],
    [from_counters(Counts, Context * 256) || Context <- lists:seq(0, 63)].

count_contexts(<<Byte, Bytes/binary>>, One, Two, Mode, Counts) ->
    Context = spark_brotli_words_ffi:context(Mode, One, Two),
    counters:add(Counts, Context * 256 + Byte + 1, 1),
    count_contexts(Bytes, Byte, One, Mode, Counts);
count_contexts(<<>>, _, _, _, _) -> ok.

from_counters(Counts, From) ->
    maps:from_list([{Byte, N} || Byte <- lists:seq(0, 255),
                                 N <- [counters:get(Counts, From + Byte + 1)], N > 0]).

mostly_text(Counts) ->
    {Text, All} = maps:fold(fun(Byte, N, {Text, All}) ->
        case Byte >= 32 andalso Byte < 127 orelse Byte =:= 10 orelse Byte >= 128 of
            true -> {Text + N, All + N};
            false -> {Text, All + N}
        end
    end, {0, 0}, Counts),
    Text * 10 > All * 9.

%% puts contexts together for as long as that takes fewer bits
grouped(Counts) ->
    Contexts = lists:enumerate(0, Counts),
    Full = [{[Context], Group, cost(Group)} || {Context, Group} <- Contexts,
                                               map_size(Group) > 0],
    Groups = joined(Full),
    Found = maps:from_list([{Context, At} || {At, {Members, _, _}} <- lists:enumerate(0, Groups),
                                             Context <- Members]),
    {[maps:get(Context, Found, 0) || Context <- lists:seq(0, 63)],
     [Group || {_, Group, _} <- Groups]}.

%% each group in turn joins the one before it that saves most, if any does
joined(Groups) ->
    Biggest = lists:sort(fun({_, _, A}, {_, _, B}) -> A >= B end, Groups),
    lists:foldl(fun join/2, [], Biggest).

join(Group, Groups) ->
    Options = [begin
                   Both = both(element(2, Group), element(2, Other)),
                   Cost = cost(Both),
                   {Cost - element(3, Group) - element(3, Other), Other,
                    {element(1, Group) ++ element(1, Other), Both, Cost}}
               end || Other <- Groups],
    case lists:sort(fun({A, _, _}, {B, _, _}) -> A =< B end, Options) of
        [{Change, Old, New} | _] when Change < 0 -> [New | lists:delete(Old, Groups)];
        _ -> Groups ++ [Group]
    end.

both(A, B) when map_size(A) < map_size(B) -> both(B, A);
both(A, B) -> maps:fold(fun(Byte, N, Sum) ->
    case Sum of
        #{Byte := M} -> Sum#{Byte := M + N};
        _ -> Sum#{Byte => N}
    end
end, A, B).

%% about how many bits a code and what it codes take
cost(Counts) when map_size(Counts) < 2 -> 12;
cost(Counts) ->
    {Total, Sum} = maps:fold(fun(_, N, {Total, Sum}) ->
        {Total + N, Sum + N * math:log2(N)}
    end, {0, 0.0}, Counts),
    Total * math:log2(Total) - Sum + 20 + 5 * map_size(Counts).

context_map(Map) ->
    case lists:max(Map) + 1 of
        1 -> [{0, 1}];
        Trees ->
            {Code, Parts} = code(Trees, counted(Map)),
            Bits = bit_length(Trees - 1) - 1,
            [{1, 1}, {Bits, 3}, {Trees - 1 - (1 bsl Bits), Bits}, {0, 1} | Parts] ++
                [packed(Tree, Code) || Tree <- Map] ++ [{0, 1}]
    end.

%% ---- prefix codes

%% the code for symbols under Size with these counts, as a tuple with each symbol's
%% bits * 16 + how many, and the parts that describe it
code(Size, Counts) ->
    Bits = bit_length(Size - 1),
    case lists:sort(maps:to_list(Counts)) of
        [] -> {erlang:make_tuple(Size, 0), [{1, 2}, {0, 2}, {0, Bits}]};
        [{Only, _}] -> {erlang:make_tuple(Size, 0), [{1, 2}, {0, 2}, {Only, Bits}]};
        Used ->
            Lengths = lengths(Used, 15),
            {entries(Size, Lengths), description(Size, Bits, Lengths)}
    end.

entries(Size, Lengths) ->
    {Entries, _} = lists:mapfoldl(fun({Length, Symbol}, Code) ->
        Mine = reversed(Length, Code bsr (15 - Length), 0) bsl 4 bor Length,
        {{Symbol + 1, Mine}, Code + (1 bsl (15 - Length))}
    end, 0, lists:sort([{Length, Symbol} || {Symbol, Length} <- Lengths])),
    erlang:make_tuple(Size, 0, Entries).

reversed(0, _, Acc) -> Acc;
reversed(Bits, N, Acc) -> reversed(Bits - 1, N bsr 1, Acc bsl 1 bor (N band 1)).

%% huffman's lengths. Too long ones get shorter by counting rare symbols as less
%% rare
lengths(Used, Most) -> lengths(Used, Most, 1).

lengths(Used, Most, Least) ->
    Leaves = lists:sort([{max(N, Least), Symbol} || {Symbol, N} <- Used]),
    Lengths = depths(tree(Leaves, queue:new()), 0, []),
    case lists:all(fun({_, Length}) -> Length =< Most end, Lengths) of
        true -> lists:sort(Lengths);
        false -> lengths(Used, Most, Least * 2)
    end.

tree(Leaves0, Nodes0) ->
    {{N1, A}, Leaves1, Nodes1} = smallest(Leaves0, Nodes0),
    case Leaves1 =:= [] andalso queue:is_empty(Nodes1) of
        true -> A;
        false ->
            {{N2, B}, Leaves2, Nodes2} = smallest(Leaves1, Nodes1),
            tree(Leaves2, queue:in({N1 + N2, {A, B}}, Nodes2))
    end.

smallest([], Nodes) ->
    {{value, Node}, Nodes1} = queue:out(Nodes),
    {Node, [], Nodes1};
smallest([{N, _} = Leaf | Leaves] = All, Nodes) ->
    case queue:peek(Nodes) of
        {value, {M, _} = Node} when M < N -> {Node, All, queue:drop(Nodes)};
        _ -> {Leaf, Leaves, Nodes}
    end.

depths({A, B}, Depth, Acc) -> depths(A, Depth + 1, depths(B, Depth + 1, Acc));
depths(Symbol, Depth, Acc) -> [{Symbol, Depth} | Acc].

%% up to four symbols are named, and more have their lengths written out
description(_, Bits, Lengths) when length(Lengths) =< 4 ->
    ByLength = lists:sort([{Length, Symbol} || {Symbol, Length} <- Lengths]),
    Count = length(ByLength),
    [{1, 2}, {Count - 1, 2} | [{Symbol, Bits} || {_, Symbol} <- ByLength]] ++
        case ByLength of
            [{1, _}, _, _, _] -> [{1, 1}];
            [_, _, _, _] -> [{0, 1}];
            _ -> []
        end;
description(_, _, Lengths) ->
    Tokens = runs(all_lengths(0, Lengths), 8),
    Used = lists:sort(maps:to_list(counted([Token || {Token, _} <- Tokens]))),
    Order = [1, 2, 3, 4, 0, 5, 17, 6, 16, 7, 8, 9, 10, 11, 12, 13, 14, 15],
    {TokenLengths, Code} = case Used of
        [{Only, _}] -> {#{Only => 1}, erlang:make_tuple(18, 0)};
        _ ->
            Found = lengths(Used, 5),
            {maps:from_list(Found), entries(18, Found)}
    end,
    InOrder = [maps:get(Token, TokenLengths, 0) || Token <- Order],
    Shown = case Used of
        [_] -> InOrder;
        _ -> lists:reverse(lists:dropwhile(fun(L) -> L =:= 0 end, lists:reverse(InOrder)))
    end,
    Skip = case Shown of
        [0, 0, 0 | _] -> 3;
        [0, 0 | _] -> 2;
        _ -> 0
    end,
    [{Skip, 2} |
     [element(Length + 1, {{0, 2}, {7, 4}, {3, 3}, {2, 2}, {1, 2}, {15, 4}})
      || Length <- lists:nthtail(Skip, Shown)]] ++
        lists:append([[packed(Token, Code), Extra] || {Token, Extra} <- Tokens]).

%% the length of every symbol up to the last used one
all_lengths(_, []) -> [];
all_lengths(At, [{At, Length} | Lengths]) -> [Length | all_lengths(At + 1, Lengths)];
all_lengths(At, Lengths) -> [0 | all_lengths(At + 1, Lengths)].

%% runs of a length as a token with digits for how long
runs([], _) -> [];
runs([Length | _] = Lengths, Last) ->
    {Same, Rest} = lists:splitwith(fun(Other) -> Other =:= Length end, Lengths),
    Count = length(Same),
    case Length of
        0 when Count < 3 -> [{0, {0, 0}} || _ <- Same] ++ runs(Rest, Last);
        0 -> digits(Count - 3, 17, 3, []) ++ runs(Rest, Last);
        Last when Count >= 3 -> digits(Count - 3, 16, 2, []) ++ runs(Rest, Length);
        _ when Count < 4 -> [{Length, {0, 0}} || _ <- Same] ++ runs(Rest, Length);
        _ -> [{Length, {0, 0}} | digits(Count - 4, 16, 2, [])] ++ runs(Rest, Length)
    end.

digits(N, Token, Bits, Acc0) ->
    Acc = [{Token, {N band ((1 bsl Bits) - 1), Bits}} | Acc0],
    case N bsr Bits of
        0 -> Acc;
        More -> digits(More - 1, Token, Bits, Acc)
    end.

%% ---- finding matches

%% how big a place to look in is depends on the first input
with_index(#state{index = none, data = Data, given = Given, quality = Quality} = S, Kind)
  when Kind =/= process; byte_size(Data) - Given >= ?PIECE ->
    Ways = if Quality < 4 -> 1; Quality < 6 -> 4; Quality < 9 -> 8; true -> 16 end,
    Bits = max(8, min(15, bit_length(byte_size(Data)) - 1)),
    Index = #index{ref = atomics:new((1 bsl Bits) * (Ways + 1), [{signed, false}]),
                   bits = Bits, ways = Ways},
    remember_all(0, Given - 4, Data, 0, Index),
    S#state{index = Index};
with_index(S, _) -> S.

hash(Word, Bits) -> ((Word * 123456791) band 16#FFFFFFFF) bsr (32 - Bits).

bucket(Word, #index{bits = Bits, ways = Ways}) -> hash(Word, Bits) * (Ways + 1) + 1.

remember(Bucket, At, #index{ref = Ref, ways = 1}) -> atomics:put(Ref, Bucket + 1, At + 1);
remember(Bucket, At, #index{ref = Ref, ways = Ways}) ->
    Count = atomics:get(Ref, Bucket),
    atomics:put(Ref, Bucket + 1 + (Count rem Ways), At + 1),
    atomics:put(Ref, Bucket, Count + 1).

remember_all(At, To, Data, Base, Index) when At =< To ->
    Offset = At - Base,
    <<_:Offset/binary, Word:32/little, _/binary>> = Data,
    remember(bucket(Word, Index), At, Index),
    remember_all(At + 1, To, Data, Base, Index);
remember_all(_, _, _, _, _) -> ok.

%% what the input from `at` up to End is made of. A match has to end before End,
%% and the last command only has literals
commands(#state{at = At, last = Last} = S, End) ->
    search(At, At, End, 0, Last, S, []).

search(At, From, End, Misses, Last, #state{data = Data, base = Base, index = Index,
                                           quality = Quality} = S, Acc) when At + 4 =< End ->
    Offset = At - Base,
    <<_:Offset/binary, Word:32/little, _/binary>> = Data,
    Bucket = bucket(Word, Index),
    case longest(At, End, Word, Bucket, Last, S) of
        none ->
            remember(Bucket, At, Index),
            %% where nothing matches, quick qualities look at fewer places
            Step = case Quality < 5 of
                true -> 1 + (Misses bsr 5);
                false -> 1 + (Misses bsr 9)
            end,
            search(At + Step, From, End, Misses + 1, Last, S, Acc);
        Found ->
            remember(Bucket, At, Index),
            {At1, {_, Length, Distance}} = case Quality >= 4 of
                true -> later(At, End, Found, Last, S, 4);
                false -> {At, Found}
            end,
            Next = At1 + Length,
            %% the end of a long match is enough to find it again
            From1 = case Quality >= 5 of
                true -> max(At1 + 1, Next - 1024);
                false -> Next - 2
            end,
            remember_all(From1, min(Next - 1, End - 4), Data, Base, Index),
            {Command, Last1} = command(At1 - From, Length, Distance, Last),
            search(Next, Next, End, 0, Last1, S, [Command | Acc])
    end;
search(_, From, From, _, Last, _, Acc) -> {lists:reverse(Acc), Last};
search(_, From, End, _, Last, _, Acc) ->
    Insert = End - From,
    {Code, Bits} = insert_code(Insert),
    Symbol = symbol(Code, 2, false),
    {lists:reverse(Acc, [{Insert, Symbol, Bits, none, none, 0}]), Last}.

%% a match right after this one may be better by more than the literal costs
later(At, _, Found, _, _, 0) -> {At, Found};
later(At, End, {Score, _, _} = Found, Last, #state{data = Data, base = Base,
                                                  index = Index} = S, Tries)
  when At + 5 =< End ->
    Offset = At + 1 - Base,
    <<_:Offset/binary, Word:32/little, _/binary>> = Data,
    Bucket = bucket(Word, Index),
    case longest(At + 1, End, Word, Bucket, Last, S) of
        {Better, _, _} = Next when Better >= Score + 175 ->
            remember(Bucket, At + 1, Index),
            later(At + 1, End, Next, Last, S, Tries - 1);
        _ -> {At, Found}
    end;
later(At, _, Found, _, _, _) -> {At, Found}.

%% the best match at a place as {Score, Length, Distance}. Farther ones cost more
%% bits, and one as far as the last costs least
longest(At, End, Word, Bucket, {One, Two, Three, Four}, #state{index = Index,
                                                              quality = Quality} = S) ->
    Same = near(At, End, Word, One, 15, S, none),
    Best = case Quality >= 5 of
        true ->
            near(At, End, Word, Four, -50, S,
                 near(At, End, Word, Three, -45, S, near(At, End, Word, Two, -40, S, Same)));
        false -> Same
    end,
    #index{ref = Ref, ways = Ways} = Index,
    case Ways of
        1 -> try_place(atomics:get(Ref, Bucket + 1) - 1, At, End, S, Best);
        _ ->
            Count = atomics:get(Ref, Bucket),
            try_places(min(Count, Ways), Count - 1, Ref, Bucket + 1, Ways, At, End, S, Best)
    end.

near(At, End, Word, Distance, Bonus, #state{data = Data, base = Base, window = Window,
                                            given = Given} = S, Best) ->
    Place = At - Distance,
    if Place < Base; Distance > Window; Place < Given -> Best;
       true ->
           Offset = Place - Base,
           case Data of
               <<_:Offset/binary, Other:32/little, _/binary>>
                 when Other band 16#FFFFFF =:= Word band 16#FFFFFF ->
                   Length = same(Place, At, End, S),
                   better({135 * Length + Bonus, Length, Distance}, Best);
               _ -> Best
           end
    end.

better(New, none) -> New;
better({A, _, _} = New, {B, _, _}) when A > B -> New;
better(_, Best) -> Best.

try_places(0, _, _, _, _, _, _, _, Best) -> Best;
try_places(Left, Newest, Ref, First, Ways, At, End, S, Best) ->
    Place = atomics:get(Ref, First + (Newest rem Ways)) - 1,
    try_places(Left - 1, Newest - 1, Ref, First, Ways, At, End, S,
               try_place(Place, At, End, S, Best)).

try_place(Place, At, End, #state{data = Data, base = Base, window = Window, given = Given} = S,
          Best) ->
    Distance = At - Place,
    Longest = case Best of none -> 3; {_, L, _} -> L end,
    %% the dictionary counts as what came before the output for as long as all of
    %% it is within reach
    if Place < Base; Distance =< 0; At + Longest >= End -> Best;
       Place >= Given, Distance > Window; Place < Given, At > Window -> Best;
       true ->
           case binary:at(Data, Place - Base + Longest) =:= binary:at(Data, At - Base + Longest) of
               false -> Best;
               true ->
                   case same(Place, At, End, S) of
                       Length when Length >= 4 ->
                           Score = 135 * Length - 30 * bit_length(Distance) - 30,
                           better({Score, Length, Distance}, Best);
                       _ -> Best
                   end
           end
    end.

%% how many bytes are the same at two places. A match can't go on from the
%% dictionary into the output
same(Place, At, End, #state{data = Data, base = Base, given = Given}) ->
    Most = case Place < Given of
        true -> min(End - At, Given - Place);
        false -> End - At
    end,
    same_bytes(Data, Place - Base, At - Base, Most, 0).

same_bytes(Data, A, B, Most, Count) when Count + 6 =< Most, Count < 24 ->
    case Data of
        <<_:A/binary, X:48, _/binary>> ->
            case Data of
                <<_:B/binary, X:48, _/binary>> -> same_bytes(Data, A + 6, B + 6, Most, Count + 6);
                _ -> same_one(Data, A, B, Most, Count)
            end
    end;
same_bytes(Data, A, B, Most, Count) when Count + 6 =< Most ->
    Count + binary:longest_common_prefix([binary:part(Data, A, Most - Count),
                                          binary:part(Data, B, Most - Count)]);
same_bytes(Data, A, B, Most, Count) -> same_one(Data, A, B, Most, Count).

same_one(_, _, _, Most, Most) -> Most;
same_one(Data, A, B, Most, Count) ->
    case binary:at(Data, A) =:= binary:at(Data, B) of
        true -> same_one(Data, A + 1, B + 1, Most, Count + 1);
        false -> Count
    end.

%% ---- commands

command(Insert, Copy, Distance, Last) ->
    {InsertCode, InsertBits} = insert_code(Insert),
    {CopyCode, CopyBits} = copy_code(Copy),
    {DistanceSymbol, DistanceBits} = distance_code(Distance, Last),
    IsSame = DistanceSymbol =:= 0 andalso InsertCode < 8 andalso CopyCode < 16,
    Last1 = case DistanceSymbol of
        0 -> Last;
        _ -> {Distance, element(1, Last), element(2, Last), element(3, Last)}
    end,
    {{Insert, symbol(InsertCode, CopyCode, IsSame), together(InsertBits, CopyBits),
      case IsSame of true -> none; false -> DistanceSymbol end, DistanceBits, Copy}, Last1}.

together({A, ABits}, {B, BBits}) -> {A bor (B bsl ABits), ABits + BBits}.

symbol(Insert, Copy, IsSame) ->
    Cell = case IsSame of
        true -> Copy bsr 3;
        false -> element((Insert bsr 3) * 3 + (Copy bsr 3) + 1, {2, 3, 6, 4, 5, 8, 7, 9, 10})
    end,
    Cell bsl 6 bor ((Insert band 7) bsl 3) bor (Copy band 7).

insert_code(N) when N < 6 -> {N, {0, 0}};
insert_code(N) when N < 130 ->
    Bits = bit_length(N - 2) - 2,
    High = (N - 2) bsr Bits,
    {(Bits bsl 1) + High + 2, {N - 2 - (High bsl Bits), Bits}};
insert_code(N) when N < 2114 ->
    Bits = bit_length(N - 66) - 1,
    {Bits + 10, {N - 66 - (1 bsl Bits), Bits}};
insert_code(N) when N < 6210 -> {21, {N - 2114, 12}};
insert_code(N) when N < 22594 -> {22, {N - 6210, 14}};
insert_code(N) -> {23, {N - 22594, 24}}.

copy_code(N) when N < 10 -> {N - 2, {0, 0}};
copy_code(N) when N < 134 ->
    Bits = bit_length(N - 6) - 2,
    High = (N - 6) bsr Bits,
    {(Bits bsl 1) + High + 4, {N - 6 - (High bsl Bits), Bits}};
copy_code(N) when N < 2118 ->
    Bits = bit_length(N - 70) - 1,
    {Bits + 12, {N - 70 - (1 bsl Bits), Bits}};
copy_code(N) -> {23, {N - 2118, 24}}.

distance_code(One, {One, _, _, _}) -> {0, {0, 0}};
distance_code(Two, {_, Two, _, _}) -> {1, {0, 0}};
distance_code(Three, {_, _, Three, _}) -> {2, {0, 0}};
distance_code(Four, {_, _, _, Four}) -> {3, {0, 0}};
distance_code(Distance, {One, _, _, _}) when abs(Distance - One) =< 3 ->
    {element(Distance - One + 4, {8, 6, 4, 0, 5, 7, 9}), {0, 0}};
distance_code(Distance, {_, Two, _, _}) when abs(Distance - Two) =< 3 ->
    {element(Distance - Two + 4, {14, 12, 10, 0, 11, 13, 15}), {0, 0}};
distance_code(Distance, _) ->
    Offset = Distance + 3,
    Bits = bit_length(Offset) - 2,
    High = (Offset bsr Bits) band 1,
    {14 + 2 * Bits + High, {Offset - ((2 + High) bsl Bits), Bits}}.
