%% Keccak with its 1600 bits, for what openssl does with it and Erlang's crypto
%% can't be asked for. Erlang is quick only with numbers of less than 60 bits, so
%% each of the 64 bit lanes is two halves

-module(spark_keccak_ffi).
-export([sponge/5]).

-define(LEFT(High, Low, N),
        (((High bsl N) band 16#ffffffff) bor (Low bsr (32 - N)))).

%% Suffix is the byte that follows the data, and says what it is for
sponge(Rounds, Rate, Suffix, Data, Size) ->
    Constants = lists:nthtail(24 - Rounds, constants()),
    squeeze(absorb(Data, Rate, Suffix, <<0:1600>>, Constants), Rate, Size, Constants, []).

absorb(Data, Rate, Suffix, State, Constants) ->
    case Data of
        <<Block:Rate/binary, Rest/binary>> ->
            absorb(Rest, Rate, Suffix, mixed(State, Block, Constants), Constants);
        _ ->
            Zeros = 8 * (Rate - 1 - byte_size(Data)),
            Padded = <<Data/binary, Suffix, 0:Zeros>>,
            Last = crypto:exor(binary:part(Padded, 0, Rate), <<0:(8 * Rate - 8), 16#80>>),
            mixed(State, Last, Constants)
    end.

mixed(State, Block, Constants) ->
    Rest = 1600 - bit_size(Block),
    permute(crypto:exor(State, <<Block/binary, 0:Rest>>), Constants).

squeeze(State, Rate, Size, _, Seen) when Size =< Rate ->
    iolist_to_binary(lists:reverse(Seen, [binary:part(State, 0, Size)]));
squeeze(State, Rate, Size, Constants, Seen) ->
    squeeze(permute(State, Constants), Rate, Size - Rate, Constants,
            [binary:part(State, 0, Rate) | Seen]).

constants() ->
    [{16#1, 16#0}, {16#8082, 16#0}, {16#808a, 16#80000000}, {16#80008000, 16#80000000},
     {16#808b, 16#0}, {16#80000001, 16#0}, {16#80008081, 16#80000000},
     {16#8009, 16#80000000}, {16#8a, 16#0}, {16#88, 16#0}, {16#80008009, 16#0},
     {16#8000000a, 16#0}, {16#8000808b, 16#0}, {16#8b, 16#80000000}, {16#8089, 16#80000000},
     {16#8003, 16#80000000}, {16#8002, 16#80000000}, {16#80, 16#80000000}, {16#800a, 16#0},
     {16#8000000a, 16#80000000}, {16#80008081, 16#80000000}, {16#8080, 16#80000000},
     {16#80000001, 16#0}, {16#80008008, 16#80000000}].

permute(<<A0l:32/little, A0h:32/little, A1l:32/little, A1h:32/little, A2l:32/little,
           A2h:32/little, A3l:32/little, A3h:32/little, A4l:32/little, A4h:32/little,
           A5l:32/little, A5h:32/little, A6l:32/little, A6h:32/little, A7l:32/little,
           A7h:32/little, A8l:32/little, A8h:32/little, A9l:32/little, A9h:32/little,
           A10l:32/little, A10h:32/little, A11l:32/little, A11h:32/little, A12l:32/little,
           A12h:32/little, A13l:32/little, A13h:32/little, A14l:32/little, A14h:32/little,
           A15l:32/little, A15h:32/little, A16l:32/little, A16h:32/little, A17l:32/little,
           A17h:32/little, A18l:32/little, A18h:32/little, A19l:32/little, A19h:32/little,
           A20l:32/little, A20h:32/little, A21l:32/little, A21h:32/little, A22l:32/little,
           A22h:32/little, A23l:32/little, A23h:32/little, A24l:32/little, A24h:32/little>>, Constants) ->
    rounds(Constants,
           A0l, A0h, A1l, A1h, A2l, A2h, A3l, A3h, A4l, A4h, A5l, A5h, A6l, A6h, A7l, A7h,
           A8l, A8h, A9l, A9h, A10l, A10h, A11l, A11h, A12l, A12h, A13l, A13h, A14l, A14h,
           A15l, A15h, A16l, A16h, A17l, A17h, A18l, A18h, A19l, A19h, A20l, A20h, A21l,
           A21h, A22l, A22h, A23l, A23h, A24l, A24h).

rounds([],
       A0l, A0h, A1l, A1h, A2l, A2h, A3l, A3h, A4l, A4h, A5l, A5h, A6l, A6h, A7l, A7h, A8l,
       A8h, A9l, A9h, A10l, A10h, A11l, A11h, A12l, A12h, A13l, A13h, A14l, A14h, A15l,
       A15h, A16l, A16h, A17l, A17h, A18l, A18h, A19l, A19h, A20l, A20h, A21l, A21h, A22l,
       A22h, A23l, A23h, A24l, A24h) ->
    <<A0l:32/little, A0h:32/little, A1l:32/little, A1h:32/little, A2l:32/little,
      A2h:32/little, A3l:32/little, A3h:32/little, A4l:32/little, A4h:32/little,
      A5l:32/little, A5h:32/little, A6l:32/little, A6h:32/little, A7l:32/little,
      A7h:32/little, A8l:32/little, A8h:32/little, A9l:32/little, A9h:32/little,
      A10l:32/little, A10h:32/little, A11l:32/little, A11h:32/little, A12l:32/little,
      A12h:32/little, A13l:32/little, A13h:32/little, A14l:32/little, A14h:32/little,
      A15l:32/little, A15h:32/little, A16l:32/little, A16h:32/little, A17l:32/little,
      A17h:32/little, A18l:32/little, A18h:32/little, A19l:32/little, A19h:32/little,
      A20l:32/little, A20h:32/little, A21l:32/little, A21h:32/little, A22l:32/little,
      A22h:32/little, A23l:32/little, A23h:32/little, A24l:32/little, A24h:32/little>>;
rounds([{Cl, Ch} | Constants],
       A0l, A0h, A1l, A1h, A2l, A2h, A3l, A3h, A4l, A4h, A5l, A5h, A6l, A6h, A7l, A7h, A8l,
       A8h, A9l, A9h, A10l, A10h, A11l, A11h, A12l, A12h, A13l, A13h, A14l, A14h, A15l,
       A15h, A16l, A16h, A17l, A17h, A18l, A18h, A19l, A19h, A20l, A20h, A21l, A21h, A22l,
       A22h, A23l, A23h, A24l, A24h) ->
    C0l = A0l bxor A5l bxor A10l bxor A15l bxor A20l,
    C0h = A0h bxor A5h bxor A10h bxor A15h bxor A20h,
    C1l = A1l bxor A6l bxor A11l bxor A16l bxor A21l,
    C1h = A1h bxor A6h bxor A11h bxor A16h bxor A21h,
    C2l = A2l bxor A7l bxor A12l bxor A17l bxor A22l,
    C2h = A2h bxor A7h bxor A12h bxor A17h bxor A22h,
    C3l = A3l bxor A8l bxor A13l bxor A18l bxor A23l,
    C3h = A3h bxor A8h bxor A13h bxor A18h bxor A23h,
    C4l = A4l bxor A9l bxor A14l bxor A19l bxor A24l,
    C4h = A4h bxor A9h bxor A14h bxor A19h bxor A24h,
    D0l = C4l bxor ?LEFT(C1l, C1h, 1),
    D0h = C4h bxor ?LEFT(C1h, C1l, 1),
    D1l = C0l bxor ?LEFT(C2l, C2h, 1),
    D1h = C0h bxor ?LEFT(C2h, C2l, 1),
    D2l = C1l bxor ?LEFT(C3l, C3h, 1),
    D2h = C1h bxor ?LEFT(C3h, C3l, 1),
    D3l = C2l bxor ?LEFT(C4l, C4h, 1),
    D3h = C2h bxor ?LEFT(C4h, C4l, 1),
    D4l = C3l bxor ?LEFT(C0l, C0h, 1),
    D4h = C3h bxor ?LEFT(C0h, C0l, 1),
    E0l = A0l bxor D0l, E0h = A0h bxor D0h,
    B0l = E0l, B0h = E0h,
    E5l = A5l bxor D0l, E5h = A5h bxor D0h,
    B16l = ?LEFT(E5h, E5l, 4), B16h = ?LEFT(E5l, E5h, 4),
    E10l = A10l bxor D0l, E10h = A10h bxor D0h,
    B7l = ?LEFT(E10l, E10h, 3), B7h = ?LEFT(E10h, E10l, 3),
    E15l = A15l bxor D0l, E15h = A15h bxor D0h,
    B23l = ?LEFT(E15h, E15l, 9), B23h = ?LEFT(E15l, E15h, 9),
    E20l = A20l bxor D0l, E20h = A20h bxor D0h,
    B14l = ?LEFT(E20l, E20h, 18), B14h = ?LEFT(E20h, E20l, 18),
    E1l = A1l bxor D1l, E1h = A1h bxor D1h,
    B10l = ?LEFT(E1l, E1h, 1), B10h = ?LEFT(E1h, E1l, 1),
    E6l = A6l bxor D1l, E6h = A6h bxor D1h,
    B1l = ?LEFT(E6h, E6l, 12), B1h = ?LEFT(E6l, E6h, 12),
    E11l = A11l bxor D1l, E11h = A11h bxor D1h,
    B17l = ?LEFT(E11l, E11h, 10), B17h = ?LEFT(E11h, E11l, 10),
    E16l = A16l bxor D1l, E16h = A16h bxor D1h,
    B8l = ?LEFT(E16h, E16l, 13), B8h = ?LEFT(E16l, E16h, 13),
    E21l = A21l bxor D1l, E21h = A21h bxor D1h,
    B24l = ?LEFT(E21l, E21h, 2), B24h = ?LEFT(E21h, E21l, 2),
    E2l = A2l bxor D2l, E2h = A2h bxor D2h,
    B20l = ?LEFT(E2h, E2l, 30), B20h = ?LEFT(E2l, E2h, 30),
    E7l = A7l bxor D2l, E7h = A7h bxor D2h,
    B11l = ?LEFT(E7l, E7h, 6), B11h = ?LEFT(E7h, E7l, 6),
    E12l = A12l bxor D2l, E12h = A12h bxor D2h,
    B2l = ?LEFT(E12h, E12l, 11), B2h = ?LEFT(E12l, E12h, 11),
    E17l = A17l bxor D2l, E17h = A17h bxor D2h,
    B18l = ?LEFT(E17l, E17h, 15), B18h = ?LEFT(E17h, E17l, 15),
    E22l = A22l bxor D2l, E22h = A22h bxor D2h,
    B9l = ?LEFT(E22h, E22l, 29), B9h = ?LEFT(E22l, E22h, 29),
    E3l = A3l bxor D3l, E3h = A3h bxor D3h,
    B5l = ?LEFT(E3l, E3h, 28), B5h = ?LEFT(E3h, E3l, 28),
    E8l = A8l bxor D3l, E8h = A8h bxor D3h,
    B21l = ?LEFT(E8h, E8l, 23), B21h = ?LEFT(E8l, E8h, 23),
    E13l = A13l bxor D3l, E13h = A13h bxor D3h,
    B12l = ?LEFT(E13l, E13h, 25), B12h = ?LEFT(E13h, E13l, 25),
    E18l = A18l bxor D3l, E18h = A18h bxor D3h,
    B3l = ?LEFT(E18l, E18h, 21), B3h = ?LEFT(E18h, E18l, 21),
    E23l = A23l bxor D3l, E23h = A23h bxor D3h,
    B19l = ?LEFT(E23h, E23l, 24), B19h = ?LEFT(E23l, E23h, 24),
    E4l = A4l bxor D4l, E4h = A4h bxor D4h,
    B15l = ?LEFT(E4l, E4h, 27), B15h = ?LEFT(E4h, E4l, 27),
    E9l = A9l bxor D4l, E9h = A9h bxor D4h,
    B6l = ?LEFT(E9l, E9h, 20), B6h = ?LEFT(E9h, E9l, 20),
    E14l = A14l bxor D4l, E14h = A14h bxor D4h,
    B22l = ?LEFT(E14h, E14l, 7), B22h = ?LEFT(E14l, E14h, 7),
    E19l = A19l bxor D4l, E19h = A19h bxor D4h,
    B13l = ?LEFT(E19l, E19h, 8), B13h = ?LEFT(E19h, E19l, 8),
    E24l = A24l bxor D4l, E24h = A24h bxor D4h,
    B4l = ?LEFT(E24l, E24h, 14), B4h = ?LEFT(E24h, E24l, 14),
    rounds(Constants,
           B0l bxor (B2l band bnot B1l) bxor Cl, B0h bxor (B2h band bnot B1h) bxor Ch,
           B1l bxor (B3l band bnot B2l), B1h bxor (B3h band bnot B2h),
           B2l bxor (B4l band bnot B3l), B2h bxor (B4h band bnot B3h),
           B3l bxor (B0l band bnot B4l), B3h bxor (B0h band bnot B4h),
           B4l bxor (B1l band bnot B0l), B4h bxor (B1h band bnot B0h),
           B5l bxor (B7l band bnot B6l), B5h bxor (B7h band bnot B6h),
           B6l bxor (B8l band bnot B7l), B6h bxor (B8h band bnot B7h),
           B7l bxor (B9l band bnot B8l), B7h bxor (B9h band bnot B8h),
           B8l bxor (B5l band bnot B9l), B8h bxor (B5h band bnot B9h),
           B9l bxor (B6l band bnot B5l), B9h bxor (B6h band bnot B5h),
           B10l bxor (B12l band bnot B11l), B10h bxor (B12h band bnot B11h),
           B11l bxor (B13l band bnot B12l), B11h bxor (B13h band bnot B12h),
           B12l bxor (B14l band bnot B13l), B12h bxor (B14h band bnot B13h),
           B13l bxor (B10l band bnot B14l), B13h bxor (B10h band bnot B14h),
           B14l bxor (B11l band bnot B10l), B14h bxor (B11h band bnot B10h),
           B15l bxor (B17l band bnot B16l), B15h bxor (B17h band bnot B16h),
           B16l bxor (B18l band bnot B17l), B16h bxor (B18h band bnot B17h),
           B17l bxor (B19l band bnot B18l), B17h bxor (B19h band bnot B18h),
           B18l bxor (B15l band bnot B19l), B18h bxor (B15h band bnot B19h),
           B19l bxor (B16l band bnot B15l), B19h bxor (B16h band bnot B15h),
           B20l bxor (B22l band bnot B21l), B20h bxor (B22h band bnot B21h),
           B21l bxor (B23l band bnot B22l), B21h bxor (B23h band bnot B22h),
           B22l bxor (B24l band bnot B23l), B22h bxor (B24h band bnot B23h),
           B23l bxor (B20l band bnot B24l), B23h bxor (B20h band bnot B24h),
           B24l bxor (B21l band bnot B20l), B24h bxor (B21h band bnot B20h)).
