%% BLAKE2 (RFC 7693) with every option it has, and argon2 (RFC 9106) on top

-module(spark_blake2_ffi).
-export([blake2b/5, blake2s/5, argon2/9]).
-compile({inline, [g/8, mixed/4]}).

%% a digest of so many bytes. The key, the salt and the person can be empty

blake2b(Size, Key, Salt, Person, Data) ->
    Head = <<Size, (byte_size(Key)), 1, 1, 0:32, 0:64, 0, 0, 0:112,
             (filled(Salt, 16))/binary, (filled(Person, 16))/binary>>,
    hash(64, Size, Key, Head, Data).

blake2s(Size, Key, Salt, Person, Data) ->
    Head = <<Size, (byte_size(Key)), 1, 1, 0:32, 0:32, 0:16, 0, 0,
             (filled(Salt, 8))/binary, (filled(Person, 8))/binary>>,
    hash(32, Size, Key, Head, Data).

filled(Bytes, Size) -> <<Bytes/binary, 0:(8 * (Size - byte_size(Bytes)))>>.

hash(Bits, Size, Key, Head, Data) ->
    Words = [Start bxor Given
             || {Start, <<Given:Bits/little>>} <- lists:zip(start(Bits), pieces(Head, Bits div 8))],
    All = case Key of
              <<>> -> Data;
              _ -> <<(filled(Key, 2 * Bits))/binary, Data/binary>>
          end,
    Made = blocks(Bits, Words, All, 0),
    binary:part(<< <<Word:Bits/little>> || Word <- Made >>, 0, Size).

blocks(Bits, Words, Data, Count) ->
    Size = 2 * Bits,
    case Data of
        <<Block:Size/binary, Rest/binary>> when Rest =/= <<>> ->
            blocks(Bits, compress(Bits, Words, Block, Count + Size, 0), Rest, Count + Size);
        _ ->
            Last = (1 bsl Bits) - 1,
            compress(Bits, Words, filled(Data, Size), Count + byte_size(Data), Last)
    end.

compress(Bits, Words, Block, Count, Last) ->
    Message = list_to_tuple([Word || <<Word:Bits/little>> <= Block]),
    [A, B, C, D, E, F, G, H] = start(Bits),
    Mask = (1 bsl Bits) - 1,
    State = Words ++ [A, B, C, D, E bxor (Count band Mask), F bxor (Count bsr Bits), G bxor Last, H],
    Order = case Bits of 64 -> order() ++ lists:sublist(order(), 2); 32 -> order() end,
    Turns = case Bits of 64 -> {32, 24, 16, 63}; 32 -> {16, 12, 8, 7} end,
    Mixed = lists:foldl(fun(Row, V) -> round(Bits, Turns, Row, Message, V) end, State, Order),
    {Low, High} = lists:split(8, Mixed),
    [W bxor X bxor Y || {W, X, Y} <- lists:zip3(Words, Low, High)].

round(Bits, Turns, Row, Message, [V0, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15]) ->
    [M0, M1, M2, M3, M4, M5, M6, M7, M8, M9, M10, M11, M12, M13, M14, M15] =
        [element(At + 1, Message) || At <- Row],
    Mix = fun(A, B, C, D, X, Y) -> quarter(Bits, Turns, A, B, C, D, X, Y) end,
    {A0, B0, C0, D0} = Mix(V0, V4, V8, V12, M0, M1),
    {A1, B1, C1, D1} = Mix(V1, V5, V9, V13, M2, M3),
    {A2, B2, C2, D2} = Mix(V2, V6, V10, V14, M4, M5),
    {A3, B3, C3, D3} = Mix(V3, V7, V11, V15, M6, M7),
    {E0, F1, G2, H3} = Mix(A0, B1, C2, D3, M8, M9),
    {E1, F2, G3, H0} = Mix(A1, B2, C3, D0, M10, M11),
    {E2, F3, G0, H1} = Mix(A2, B3, C0, D1, M12, M13),
    {E3, F0, G1, H2} = Mix(A3, B0, C1, D2, M14, M15),
    [E0, E1, E2, E3, F0, F1, F2, F3, G0, G1, G2, G3, H0, H1, H2, H3].

quarter(Bits, {R1, R2, R3, R4}, A, B, C, D, X, Y) ->
    Mask = (1 bsl Bits) - 1,
    A1 = (A + B + X) band Mask,
    D1 = right(Bits, Mask, D bxor A1, R1),
    C1 = (C + D1) band Mask,
    B1 = right(Bits, Mask, B bxor C1, R2),
    A2 = (A1 + B1 + Y) band Mask,
    D2 = right(Bits, Mask, D1 bxor A2, R3),
    C2 = (C1 + D2) band Mask,
    {A2, right(Bits, Mask, B1 bxor C2, R4), C2, D2}.

right(Bits, Mask, Word, N) -> (Word bsr N) bor ((Word bsl (Bits - N)) band Mask).

start(64) ->
    [16#6a09e667f3bcc908, 16#bb67ae8584caa73b, 16#3c6ef372fe94f82b, 16#a54ff53a5f1d36f1,
     16#510e527fade682d1, 16#9b05688c2b3e6c1f, 16#1f83d9abfb41bd6b, 16#5be0cd19137e2179];
start(32) ->
    [16#6a09e667, 16#bb67ae85, 16#3c6ef372, 16#a54ff53a,
     16#510e527f, 16#9b05688c, 16#1f83d9ab, 16#5be0cd19].

order() ->
    [[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15],
     [14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3],
     [11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4],
     [7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8],
     [9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13],
     [2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9],
     [12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11],
     [13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10],
     [6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5],
     [10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]].

%% ---- argon2 ----

%% Kind is 0 for argon2d, 1 for argon2i and 2 for argon2id. The memory is in
%% blocks of 1024 bytes, which are in a map by their number. The bytes of their
%% 32 bit halves are in reverse, because Erlang is much quicker to read those
argon2(Kind, Password, Salt, Secret, Extra, Lanes, Memory, Passes, Size) ->
    spark_derivation_ffi:with_room(fun() ->
        filled_memory(Kind, Password, Salt, Secret, Extra, Lanes, Memory, Passes, Size)
    end).

filled_memory(Kind, Password, Salt, Secret, Extra, Lanes, Memory, Passes, Size) ->
    Head = blake2b(64, <<>>, <<>>, <<>>,
                   <<Lanes:32/little, Size:32/little, Memory:32/little, Passes:32/little,
                     16#13:32/little, Kind:32/little,
                     (byte_size(Password)):32/little, Password/binary,
                     (byte_size(Salt)):32/little, Salt/binary,
                     (byte_size(Secret)):32/little, Secret/binary,
                     (byte_size(Extra)):32/little, Extra/binary>>),
    Segment = Memory div (4 * Lanes),
    Length = 4 * Segment,
    First = #{Lane * Length + At => turned_halves(long(1024, <<Head/binary, At:32/little, Lane:32/little>>))
              || Lane <- lists:seq(0, Lanes - 1), At <- [0, 1]},
    Shape = {Kind, Lanes, Segment, Length, Passes},
    Full = lists:foldl(
             fun({Pass, Slice, Lane}, Blocks) -> segment(Shape, Pass, Slice, Lane, Blocks) end,
             First,
             [{Pass, Slice, Lane} || Pass <- lists:seq(0, Passes - 1),
                                     Slice <- lists:seq(0, 3),
                                     Lane <- lists:seq(0, Lanes - 1)]),
    Ends = [maps:get(Lane * Length + Length - 1, Full) || Lane <- lists:seq(0, Lanes - 1)],
    long(Size, turned_halves(lists:foldl(fun crypto:exor/2, <<0:8192>>, Ends))).

turned_halves(Block) -> << <<Half:32>> || <<Half:32/little>> <= Block >>.

%% a digest of any size
long(Size, Data) when Size =< 64 ->
    blake2b(Size, <<>>, <<>>, <<>>, <<Size:32/little, Data/binary>>);
long(Size, Data) ->
    First = crypto:hash(blake2b, <<Size:32/little, Data/binary>>),
    longer(Size - 32, First, [binary:part(First, 0, 32)]).

longer(Left, Last, Seen) when Left > 64 ->
    Next = crypto:hash(blake2b, Last),
    longer(Left - 32, Next, [binary:part(Next, 0, 32) | Seen]);
longer(Left, Last, Seen) ->
    iolist_to_binary(lists:reverse(Seen, [blake2b(Left, <<>>, <<>>, <<>>, Last)])).

segment({Kind, Lanes, _, Length, Passes} = Shape, Pass, Slice, Lane, Blocks) ->
    Fixed = case Kind =:= 1 orelse (Kind =:= 2 andalso Pass =:= 0 andalso Slice < 2) of
                true ->
                    Input = [Pass, Lane, Slice, Lanes * Length, Passes, Kind],
                    << <<Word:32, 0:32>> || Word <- Input >>;
                false -> none
            end,
    From = case {Pass, Slice} of {0, 0} -> 2; _ -> 0 end,
    fill(From, Shape, Pass, Slice, Lane, Fixed, <<>>, Blocks).

fill(At, {_, _, Segment, _, _}, _, _, _, _, _, Blocks) when At =:= Segment -> Blocks;
fill(At, {_, Lanes, Segment, Length, _} = Shape, Pass, Slice, Lane, Fixed, Seen, Blocks) ->
    Place = Slice * Segment + At,
    Last = maps:get(Lane * Length + (Place + Length - 1) rem Length, Blocks),
    Addresses = case Fixed of
                    none -> Last;
                    _ when At rem 128 =:= 0; Seen =:= <<>> -> addresses(Fixed, At div 128 + 1);
                    _ -> Seen
                end,
    Skip = case Fixed of none -> 0; _ -> 8 * (At rem 128) end,
    <<_:Skip/binary, J1:32, J2:32, _/binary>> = Addresses,
    Other = case {Pass, Slice} of {0, 0} -> Lane; _ -> J2 rem Lanes end,
    Before = case Pass of 0 -> Slice * Segment; _ -> Length - Segment end,
    Room = if Other =:= Lane -> Before + At - 1;
              At =:= 0 -> Before - 1;
              true -> Before
           end,
    Back = (Room * ((J1 * J1) bsr 32)) bsr 32,
    Start = case Pass =:= 0 orelse Slice =:= 3 of true -> 0; false -> (Slice + 1) * Segment end,
    From = maps:get(Other * Length + (Start + Room - 1 - Back) rem Length, Blocks),
    Key = Lane * Length + Place,
    Made = case Pass of
               0 -> mix(Last, From);
               _ -> crypto:exor(mix(Last, From), maps:get(Key, Blocks))
           end,
    fill(At + 1, Shape, Pass, Slice, Lane, Fixed, Addresses, Blocks#{Key => Made}).

addresses(Fixed, Count) ->
    Zero = <<0:8192>>,
    mix(Zero, mix(Zero, filled(<<Fixed/binary, Count:32, 0:32>>, 1024))).

mix(One, Other) ->
    Both = crypto:exor(One, Other),
    Rows = across([row(Row) || <<Row:128/binary>> <= Both]),
    crypto:exor(Both, iolist_to_binary(across([row(Row) || Row <- Rows]))).

%% 8 rows of 8 pieces, the other way round
across(Rows) ->
    [<<A:16/binary, B:16/binary, C:16/binary, D:16/binary, E:16/binary, F:16/binary,
       G:16/binary, H:16/binary>>
     || {A, B, C, D, E, F, G, H} <- turned([list_to_tuple([P || <<P:16/binary>> <= Row]) || Row <- Rows])].

turned(Rows) -> [list_to_tuple([element(At, Row) || Row <- Rows]) || At <- lists:seq(1, 8)].

row(<<A0:32, A1:32, B0:32, B1:32, C0:32, C1:32,
      D0:32, D1:32, E0:32, E1:32, F0:32, F1:32,
      G0:32, G1:32, H0:32, H1:32, I0:32, I1:32,
      J0:32, J1:32, K0:32, K1:32, L0:32, L1:32,
      M0:32, M1:32, N0:32, N1:32, O0:32, O1:32,
      P0:32, P1:32>>) ->
    {A2, A3, E2, E3, I2, I3, M2, M3} = g(A0, A1, E0, E1, I0, I1, M0, M1),
    {B2, B3, F2, F3, J2, J3, N2, N3} = g(B0, B1, F0, F1, J0, J1, N0, N1),
    {C2, C3, G2, G3, K2, K3, O2, O3} = g(C0, C1, G0, G1, K0, K1, O0, O1),
    {D2, D3, H2, H3, L2, L3, P2, P3} = g(D0, D1, H0, H1, L0, L1, P0, P1),
    {A4, A5, F4, F5, K4, K5, P4, P5} = g(A2, A3, F2, F3, K2, K3, P2, P3),
    {B4, B5, G4, G5, L4, L5, M4, M5} = g(B2, B3, G2, G3, L2, L3, M2, M3),
    {C4, C5, H4, H5, I4, I5, N4, N5} = g(C2, C3, H2, H3, I2, I3, N2, N3),
    {D4, D5, E4, E5, J4, J5, O4, O5} = g(D2, D3, E2, E3, J2, J3, O2, O3),
    <<A4:32, A5:32, B4:32, B5:32, C4:32, C5:32,
      D4:32, D5:32, E4:32, E5:32, F4:32, F5:32,
      G4:32, G5:32, H4:32, H5:32, I4:32, I5:32,
      J4:32, J5:32, K4:32, K5:32, L4:32, L5:32,
      M4:32, M5:32, N4:32, N5:32, O4:32, O5:32,
      P4:32, P5:32>>.

%% the low and the high half of each word, since Erlang is only quick with
%% numbers of less than 60 bits
g(A0, A1, B0, B1, C0, C1, D0, D1) ->
    {A2, A3} = mixed(A0, A1, B0, B1),
    D2 = D1 bxor A3, D3 = D0 bxor A2,
    {C2, C3} = mixed(C0, C1, D2, D3),
    X0 = B0 bxor C2, X1 = B1 bxor C3,
    B2 = (X0 bsr 24) bor ((X1 bsl 8) band 16#ffffffff),
    B3 = (X1 bsr 24) bor ((X0 bsl 8) band 16#ffffffff),
    {A4, A5} = mixed(A2, A3, B2, B3),
    Y0 = D2 bxor A4, Y1 = D3 bxor A5,
    D4 = (Y0 bsr 16) bor ((Y1 bsl 16) band 16#ffffffff),
    D5 = (Y1 bsr 16) bor ((Y0 bsl 16) band 16#ffffffff),
    {C4, C5} = mixed(C2, C3, D4, D5),
    Z0 = B2 bxor C4, Z1 = B3 bxor C5,
    {A4, A5,
     ((Z0 bsl 1) band 16#ffffffff) bor (Z1 bsr 31),
     ((Z1 bsl 1) band 16#ffffffff) bor (Z0 bsr 31),
     C4, C5, D4, D5}.

%% the sum of both, and twice the product of their low halves
mixed(A0, A1, B0, B1) ->
    Low = A0 * (B0 band 16#ffff),
    High = A0 * (B0 bsr 16),
    Sum = A0 + B0 + 2 * Low + ((High band 16#7fff) bsl 17),
    {Sum band 16#ffffffff, (A1 + B1 + (Sum bsr 32) + (High bsr 15)) band 16#ffffffff}.

pieces(Bytes, Size) -> [Piece || <<Piece:Size/binary>> <= Bytes].
