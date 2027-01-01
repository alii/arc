%% making keys out of passwords

-module(spark_derivation_ffi).
-export([pbkdf2/5, scrypt/6, with_room/1]).

pbkdf2(_, _, _, _, 0) -> <<>>;
pbkdf2(Algorithm, Password, Salt, Iterations, Size)
  when Algorithm =:= sha; Algorithm =:= sha224; Algorithm =:= sha256;
       Algorithm =:= sha384; Algorithm =:= sha512 ->
    crypto:pbkdf2_hmac(Algorithm, Password, Salt, Iterations, Size);
%% RFC 8018, for the digests that Erlang doesn't do it with
pbkdf2(Algorithm, Password, Salt, Iterations, Size) ->
    Hmac = fun(Data) -> spark_crypto_ffi:hmac_with(Algorithm, Password, Data) end,
    Blocks = (Size - 1) div byte_size(Hmac(<<>>)) + 1,
    Key = << <<(repeat(Hmac, Hmac(<<Salt/binary, Block:32>>), Iterations))/binary>>
             || Block <- lists:seq(1, Blocks) >>,
    binary:part(Key, 0, Size).

repeat(Hmac, First, Iterations) -> repeat(Hmac, First, First, Iterations - 1).

repeat(_, _, Sum, 0) -> Sum;
repeat(Hmac, Last, Sum, Left) ->
    Next = Hmac(Last),
    repeat(Hmac, Next, crypto:exor(Sum, Next), Left - 1).

%% RFC 7914. N is the cost, R the block size and P how many go side by side
scrypt(_, _, _, _, _, 0) -> <<>>;
scrypt(Password, Salt, N, R, P, Size) ->
    with_room(fun() -> mixed(Password, Salt, N, R, P, Size) end).

%% filling a lot of memory is about twice as quick in a process with room for
%% it from the start, because the collector has less to do
with_room(Work) ->
    Options = [monitor, {min_heap_size, 1000000}, {min_bin_vheap_size, 4000000}],
    {Pid, Monitor} = spawn_opt(fun() -> exit({made, Work()}) end, Options),
    receive
        {'DOWN', Monitor, process, Pid, {made, Made}} -> Made;
        {'DOWN', Monitor, process, Pid, Reason} -> error(Reason)
    end.

mixed(Password, Salt, N, R, P, Size) ->
    Blocks = crypto:pbkdf2_hmac(sha256, Password, Salt, 1, P * 128 * R),
    Mixed = << <<(mix(Block, N, R))/binary>> || <<Block:(128 * R)/binary>> <= Blocks >>,
    crypto:pbkdf2_hmac(sha256, Password, Mixed, 1, Size).

mix(Block, N, R) ->
    {Last, Seen} = fill(N, Block, R, []),
    stir(N, Last, N - 1, R, list_to_tuple(lists:reverse(Seen))).

fill(0, Block, _, Seen) -> {Block, Seen};
fill(N, Block, R, Seen) -> fill(N - 1, mix_block(Block, R), R, [Block | Seen]).

stir(0, Block, _, _, _) -> Block;
stir(Left, Block, Mask, R, Seen) ->
    At = (2 * R - 1) * 64,
    <<_:At/binary, Number:32/little, _/binary>> = Block,
    Other = element((Number band Mask) + 1, Seen),
    stir(Left - 1, mix_block(crypto:exor(Block, Other), R), Mask, R, Seen).

%% the even blocks come first in the result, and then the odd ones
mix_block(Block, R) ->
    At = (2 * R - 1) * 64,
    <<_:At/binary, X0:32/little, X1:32/little, X2:32/little, X3:32/little,
      X4:32/little, X5:32/little, X6:32/little, X7:32/little, X8:32/little,
      X9:32/little, X10:32/little, X11:32/little, X12:32/little, X13:32/little,
      X14:32/little, X15:32/little>> = Block,
    mix_each(Block, [], [], X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15).

mix_each(<<A0:32/little, A1:32/little, A2:32/little, A3:32/little,
           A4:32/little, A5:32/little, A6:32/little, A7:32/little, A8:32/little,
           A9:32/little, A10:32/little, A11:32/little, A12:32/little, A13:32/little,
           A14:32/little, A15:32/little, Rest/binary>>, This, Other,
         B0, B1, B2, B3, B4, B5, B6, B7, B8, B9, B10, B11, B12, B13, B14, B15) ->
    Y0 = A0 bxor B0, Y1 = A1 bxor B1, Y2 = A2 bxor B2, Y3 = A3 bxor B3,
    Y4 = A4 bxor B4, Y5 = A5 bxor B5, Y6 = A6 bxor B6, Y7 = A7 bxor B7,
    Y8 = A8 bxor B8, Y9 = A9 bxor B9, Y10 = A10 bxor B10, Y11 = A11 bxor B11,
    Y12 = A12 bxor B12, Y13 = A13 bxor B13, Y14 = A14 bxor B14, Y15 = A15 bxor B15,
    {Z0, Z1, Z2, Z3, Z4, Z5, Z6, Z7, Z8, Z9, Z10, Z11, Z12, Z13, Z14, Z15} =
        salsa(4, Y0, Y1, Y2, Y3, Y4, Y5, Y6, Y7, Y8, Y9, Y10, Y11, Y12, Y13, Y14, Y15),
    C0 = (Y0 + Z0) band 16#ffffffff, C1 = (Y1 + Z1) band 16#ffffffff,
    C2 = (Y2 + Z2) band 16#ffffffff, C3 = (Y3 + Z3) band 16#ffffffff,
    C4 = (Y4 + Z4) band 16#ffffffff, C5 = (Y5 + Z5) band 16#ffffffff,
    C6 = (Y6 + Z6) band 16#ffffffff, C7 = (Y7 + Z7) band 16#ffffffff,
    C8 = (Y8 + Z8) band 16#ffffffff, C9 = (Y9 + Z9) band 16#ffffffff,
    C10 = (Y10 + Z10) band 16#ffffffff, C11 = (Y11 + Z11) band 16#ffffffff,
    C12 = (Y12 + Z12) band 16#ffffffff, C13 = (Y13 + Z13) band 16#ffffffff,
    C14 = (Y14 + Z14) band 16#ffffffff, C15 = (Y15 + Z15) band 16#ffffffff,
    Made = <<C0:32/little, C1:32/little, C2:32/little, C3:32/little,
             C4:32/little, C5:32/little, C6:32/little, C7:32/little,
             C8:32/little, C9:32/little, C10:32/little, C11:32/little,
             C12:32/little, C13:32/little, C14:32/little, C15:32/little>>,
    mix_each(Rest, Other, [Made | This],
             C0, C1, C2, C3, C4, C5, C6, C7, C8, C9, C10, C11, C12, C13, C14, C15);
mix_each(<<>>, Even, Odd, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) ->
    iolist_to_binary([lists:reverse(Even) | lists:reverse(Odd)]).

%% Salsa20/8, two rounds at a time
salsa(0, X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15) ->
    {X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15};
salsa(N, X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15)
  when X0 bor X1 bor X2 bor X3 bor X4 bor X5 bor X6 bor X7 bor X8 bor X9 bor X10
       bor X11 bor X12 bor X13 bor X14 bor X15 =< 16#ffffffff ->
    S0 = X0 + X12,
    X4a = X4 bxor (((S0 bsl 7) band 16#ffffffff) bor ((S0 band 16#ffffffff) bsr 25)),
    S1 = X4a + X0,
    X8a = X8 bxor (((S1 bsl 9) band 16#ffffffff) bor ((S1 band 16#ffffffff) bsr 23)),
    S2 = X8a + X4a,
    X12a = X12 bxor (((S2 bsl 13) band 16#ffffffff) bor ((S2 band 16#ffffffff) bsr 19)),
    S3 = X12a + X8a,
    X0a = X0 bxor (((S3 bsl 18) band 16#ffffffff) bor ((S3 band 16#ffffffff) bsr 14)),
    S4 = X5 + X1,
    X9a = X9 bxor (((S4 bsl 7) band 16#ffffffff) bor ((S4 band 16#ffffffff) bsr 25)),
    S5 = X9a + X5,
    X13a = X13 bxor (((S5 bsl 9) band 16#ffffffff) bor ((S5 band 16#ffffffff) bsr 23)),
    S6 = X13a + X9a,
    X1a = X1 bxor (((S6 bsl 13) band 16#ffffffff) bor ((S6 band 16#ffffffff) bsr 19)),
    S7 = X1a + X13a,
    X5a = X5 bxor (((S7 bsl 18) band 16#ffffffff) bor ((S7 band 16#ffffffff) bsr 14)),
    S8 = X10 + X6,
    X14a = X14 bxor (((S8 bsl 7) band 16#ffffffff) bor ((S8 band 16#ffffffff) bsr 25)),
    S9 = X14a + X10,
    X2a = X2 bxor (((S9 bsl 9) band 16#ffffffff) bor ((S9 band 16#ffffffff) bsr 23)),
    S10 = X2a + X14a,
    X6a = X6 bxor (((S10 bsl 13) band 16#ffffffff) bor ((S10 band 16#ffffffff) bsr 19)),
    S11 = X6a + X2a,
    X10a = X10 bxor (((S11 bsl 18) band 16#ffffffff) bor ((S11 band 16#ffffffff) bsr 14)),
    S12 = X15 + X11,
    X3a = X3 bxor (((S12 bsl 7) band 16#ffffffff) bor ((S12 band 16#ffffffff) bsr 25)),
    S13 = X3a + X15,
    X7a = X7 bxor (((S13 bsl 9) band 16#ffffffff) bor ((S13 band 16#ffffffff) bsr 23)),
    S14 = X7a + X3a,
    X11a = X11 bxor (((S14 bsl 13) band 16#ffffffff) bor ((S14 band 16#ffffffff) bsr 19)),
    S15 = X11a + X7a,
    X15a = X15 bxor (((S15 bsl 18) band 16#ffffffff) bor ((S15 band 16#ffffffff) bsr 14)),
    S16 = X0a + X3a,
    X1b = X1a bxor (((S16 bsl 7) band 16#ffffffff) bor ((S16 band 16#ffffffff) bsr 25)),
    S17 = X1b + X0a,
    X2b = X2a bxor (((S17 bsl 9) band 16#ffffffff) bor ((S17 band 16#ffffffff) bsr 23)),
    S18 = X2b + X1b,
    X3b = X3a bxor (((S18 bsl 13) band 16#ffffffff) bor ((S18 band 16#ffffffff) bsr 19)),
    S19 = X3b + X2b,
    X0b = X0a bxor (((S19 bsl 18) band 16#ffffffff) bor ((S19 band 16#ffffffff) bsr 14)),
    S20 = X5a + X4a,
    X6b = X6a bxor (((S20 bsl 7) band 16#ffffffff) bor ((S20 band 16#ffffffff) bsr 25)),
    S21 = X6b + X5a,
    X7b = X7a bxor (((S21 bsl 9) band 16#ffffffff) bor ((S21 band 16#ffffffff) bsr 23)),
    S22 = X7b + X6b,
    X4b = X4a bxor (((S22 bsl 13) band 16#ffffffff) bor ((S22 band 16#ffffffff) bsr 19)),
    S23 = X4b + X7b,
    X5b = X5a bxor (((S23 bsl 18) band 16#ffffffff) bor ((S23 band 16#ffffffff) bsr 14)),
    S24 = X10a + X9a,
    X11b = X11a bxor (((S24 bsl 7) band 16#ffffffff) bor ((S24 band 16#ffffffff) bsr 25)),
    S25 = X11b + X10a,
    X8b = X8a bxor (((S25 bsl 9) band 16#ffffffff) bor ((S25 band 16#ffffffff) bsr 23)),
    S26 = X8b + X11b,
    X9b = X9a bxor (((S26 bsl 13) band 16#ffffffff) bor ((S26 band 16#ffffffff) bsr 19)),
    S27 = X9b + X8b,
    X10b = X10a bxor (((S27 bsl 18) band 16#ffffffff) bor ((S27 band 16#ffffffff) bsr 14)),
    S28 = X15a + X14a,
    X12b = X12a bxor (((S28 bsl 7) band 16#ffffffff) bor ((S28 band 16#ffffffff) bsr 25)),
    S29 = X12b + X15a,
    X13b = X13a bxor (((S29 bsl 9) band 16#ffffffff) bor ((S29 band 16#ffffffff) bsr 23)),
    S30 = X13b + X12b,
    X14b = X14a bxor (((S30 bsl 13) band 16#ffffffff) bor ((S30 band 16#ffffffff) bsr 19)),
    S31 = X14b + X13b,
    X15b = X15a bxor (((S31 bsl 18) band 16#ffffffff) bor ((S31 band 16#ffffffff) bsr 14)),
    salsa(N - 1, X0b, X1b, X2b, X3b, X4b, X5b, X6b, X7b, X8b, X9b, X10b, X11b, X12b, X13b, X14b, X15b).
