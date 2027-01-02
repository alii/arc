%% works out the 58-bit number a property name is filed under from its bytes
-module(arc_bytecode_key_ffi).
-export([hash/1, exact/1, named/1, of_text/1, symbol/1, spelled/1, detached/1]).

%% builds the same key as key.named
named(Bin) -> {named, hash(Bin) * 2, Bin}.

-define(MAX_INDEX, 16#FFFFFFFE).
%% with a text of its own. One of more than 64 bytes that was cut from another keeps
%% that whole
detached({Tag, Id, Text}) when is_binary(Text), byte_size(Text) > 64 -> {Tag, Id, binary:copy(Text)};
detached(Key) -> Key.

-define(SHORT(Bits), (((1 bsl Bits) bor N) bsl 1) bor 1).
-define(SHORT_KEY(Bits),
        case N bsr (Bits - 8) of
            C when C >= $0, C =< $9 -> of_digits(Bin);
            _ -> {named, (?SHORT(Bits)) * 2, Bin}
        end).

%% the key that text from running code stands for: an index, if it is what a number
%% would be written as, which takes ten digits at most. A short one is read once for
%% both questions
of_text(Bin) when is_binary(Bin) ->
    case byte_size(Bin) of
        0 -> named(Bin);
        1 -> <<N:8>> = Bin, ?SHORT_KEY(8);
        2 -> <<N:16>> = Bin, ?SHORT_KEY(16);
        3 -> <<N:24>> = Bin, ?SHORT_KEY(24);
        4 -> <<N:32>> = Bin, ?SHORT_KEY(32);
        5 -> <<N:40>> = Bin, ?SHORT_KEY(40);
        6 -> <<N:48>> = Bin, ?SHORT_KEY(48);
        7 -> <<N:56>> = Bin, ?SHORT_KEY(56);
        Size when Size =< 10 ->
            case binary:at(Bin, 0) of
                C when C >= $0, C =< $9 -> of_digits(Bin);
                _ -> named(Bin)
            end;
        _ -> named(Bin)
    end.

%% without an exception for what isn't a number, as raising one takes long
of_digits(<<$0>>) -> {index, 0};
of_digits(<<$0, _/bits>> = Bin) -> named(Bin);
of_digits(Bin) ->
    case digits(Bin, 0) of
        N when N =< ?MAX_INDEX -> {index, N};
        _ -> named(Bin)
    end.

%% more than any index if there is anything but digits
digits(<<C, Rest/binary>>, N) when C >= $0, C =< $9 -> digits(Rest, N * 10 + C - $0);
digits(<<>>, N) -> N;
digits(_, _) -> none.

%% an index's slot is never below this
-define(SYMBOLS, -(1 bsl 33)).

%% only a registered symbol needs its text looked at, and its number is odd
symbol({user_symbol, Uid, _} = S) -> {symbol, ?SYMBOLS + 2 - 4 * (Uid + 16), S};
symbol({well_known_symbol, Which} = S) -> {symbol, ?SYMBOLS + 2 - 4 * place(Which), S};
symbol({registered_symbol, Text} = S) -> {symbol, ?SYMBOLS - 3 - 4 * (hash(Text) bsr 1), S}.

place(sym_to_string_tag) -> 1;
place(sym_iterator) -> 2;
place(sym_has_instance) -> 3;
place(sym_is_concat_spreadable) -> 4;
place(sym_to_primitive) -> 5;
place(sym_species) -> 6;
place(sym_async_iterator) -> 7;
place(sym_match) -> 8;
place(sym_match_all) -> 9;
place(sym_replace) -> 10;
place(sym_search) -> 11;
place(sym_split) -> 12;
place(sym_unscopables) -> 13;
place(sym_dispose) -> 14;
place(sym_async_dispose) -> 15.

-define(MASK, 16#1FFFFFFF).
%% four bytes from @ up, which takes in a-z, A-Z and _
-define(LETTERS(W), W band 16#C0C0C0C0 =:= 16#40404040).

%% up to seven bytes fit in the number whole, after a leading 1 that keeps their
%% count, so no two such texts share a number. So do eight or nine letters, at six
%% bits each, their leading 1 where no count of bytes puts it. The low bit says
%% which kind it is.
%% Longer texts run through two 29-bit lanes, three bytes a step. Each step
%% multiplies by an odd constant and folds the top bits back down, because a
%% multiply only carries upwards. Every product stays under 2^59, so nothing here
%% is ever a bignum
-define(WHOLE(Bin, Long),
        case byte_size(Bin) of
            0 -> 3;
            1 -> <<N:8>> = Bin, ?SHORT(8);
            2 -> <<N:16>> = Bin, ?SHORT(16);
            3 -> <<N:24>> = Bin, ?SHORT(24);
            4 -> <<N:32>> = Bin, ?SHORT(32);
            5 -> <<N:40>> = Bin, ?SHORT(40);
            6 -> <<N:48>> = Bin, ?SHORT(48);
            7 -> <<N:56>> = Bin, ?SHORT(56);
            Size when Size =< 9 ->
                case Bin of
                    <<A:32, B:32>> when ?LETTERS(A), ?LETTERS(B) ->
                        (((1 bsl 49) bor (packed(A) bsl 24) bor packed(B)) bsl 1) bor 1;
                    <<A:32, B:32, C>>
                      when ?LETTERS(A), ?LETTERS(B), C band 16#C0 =:= 16#40 ->
                        (((1 bsl 54) bor (packed(A) bsl 30) bor (packed(B) bsl 6)
                          bor (C band 16#3F)) bsl 1) bor 1;
                    _ -> Long
                end;
            _ -> Long
        end).

hash(Bin) when is_binary(Bin) -> ?WHOLE(Bin, hash_long(Bin)).

%% the same for a text whose number has it whole, and any other text as it is
exact(Bin) when is_binary(Bin) -> ?WHOLE(Bin, Bin).

hash_long(Bin) -> hash(Bin, 16#11C9DC5 + byte_size(Bin), 16#1747B28C).

hash(<<W:24, Rest/binary>>, A, B) -> hash(Rest, mix_a(A bxor W), mix_b(B bxor W));
hash(<<W:16>>, A, B) -> done(mix_a(A bxor W), mix_b(B bxor W));
hash(<<W:8>>, A, B) -> done(mix_a(A bxor W), mix_b(B bxor W));
hash(<<>>, A, B) -> done(A, B).

%% the text of a name whose number has it whole. Where the leading 1 is tells which of
%% the ways above it was made in
spelled(Id) ->
    case Id bsr 2 of
        1 -> <<>>;
        N when N < 1 bsl 9 -> <<N:8>>;
        N when N < 1 bsl 17 -> <<N:16>>;
        N when N < 1 bsl 25 -> <<N:24>>;
        N when N < 1 bsl 33 -> <<N:32>>;
        N when N < 1 bsl 41 -> <<N:40>>;
        N when N < 1 bsl 49 -> <<N:48>>;
        N when N < 1 bsl 50 -> <<(letters(N bsr 24)):32, (letters(N)):32>>;
        N when N < 1 bsl 55 ->
            <<(letters(N bsr 30)):32, (letters(N bsr 6)):32, 1:2, N:6>>;
        N -> <<N:56>>
    end.

-compile({inline, [packed/1, letters/1, mix_a/1, mix_b/1, done/2]}).
packed(W) ->
    Pairs = ((W band 16#3F003F00) bsr 2) bor (W band 16#003F003F),
    ((Pairs band 16#0FFF0000) bsr 4) bor (Pairs band 16#0FFF).

letters(P) ->
    Pairs = ((P band 16#FFF000) bsl 4) bor (P band 16#FFF),
    ((Pairs band 16#0FC00FC0) bsl 2) bor (Pairs band 16#003F003F) bor 16#40404040.

mix_a(X) ->
    H = (X * 16#1B873593) band ?MASK,
    H bxor (H bsr 15).

mix_b(X) ->
    H = (X * 16#0C2B2AE5) band ?MASK,
    H bxor (H bsr 13).

done(A, B) -> ((mix_a(A) bsl 29) bor mix_b(B)) band (bnot 1).
