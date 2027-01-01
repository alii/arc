-module(spark_cipher_ffi).
-export([ecb/4, cbc/5, ctr/4, chacha/3, cfb/5, cfb_small/6, xor_bytes/2, field_product/2,
         ghash/5, poly1305/3, cmac/2, sha1/1, tweaks/4, offsets/4, count/4]).

%% the vm has a name for each cipher, and for some of them one for each size of
%% key too. A des key is 24 bytes, also for the kind with two keys

%% each block by itself
ecb(aes, Key, Data, Encrypts) ->
    crypto:crypto_one_time(aes_ecb, Key, Data, Encrypts);
ecb(sm4, Key, Data, Encrypts) ->
    crypto:crypto_one_time(sm4_ecb, Key, Data, Encrypts);
ecb(des, Key, Data, Encrypts) ->
    << <<(crypto:crypto_one_time(des_ede3_cbc, Key, <<0:64>>, Block, Encrypts))/binary>>
       || <<Block:8/binary>> <= Data >>.

cbc(aes, Key, Iv, Data, Encrypts) ->
    crypto:crypto_one_time(aes_cbc, Key, Iv, Data, Encrypts);
cbc(sm4, Key, Iv, Data, Encrypts) ->
    crypto:crypto_one_time(sm4_cbc, Key, Iv, Data, Encrypts);
cbc(des, Key, Iv, Data, Encrypts) ->
    crypto:crypto_one_time(des_ede3_cbc, Key, Iv, Data, Encrypts).

ctr(aes, Key, Counter, Data) ->
    crypto:crypto_one_time(aes_ctr, Key, Counter, Data, true);
ctr(sm4, Key, Counter, Data) ->
    crypto:crypto_one_time(sm4_ctr, Key, Counter, Data, true).

chacha(Key, Counter, Data) ->
    crypto:crypto_one_time(chacha20, Key, Counter, Data, true).

cfb(aes, Key, Iv, Data, Encrypts) ->
    crypto:crypto_one_time(aes_cfb128, Key, Iv, Data, Encrypts);
cfb(sm4, Key, Iv, Data, Encrypts) ->
    crypto:crypto_one_time(sm4_cfb, Key, Iv, Data, Encrypts);
cfb(des, Key, Iv, Data, Encrypts) ->
    crypto:crypto_one_time(des_ede3_cfb, Key, Iv, Data, Encrypts).

%% cfb that moves on by 1 or 8 bits at a time. Gives the next iv too
cfb_small(Family, Key, Iv, Data, Encrypts, Bits) ->
    cfb_small(Family, Key, Iv, Data, Encrypts, Bits, []).

cfb_small(Family, Key, Iv, Data, Encrypts, Bits, Done) ->
    case Data of
        <<In:Bits, Rest/bitstring>> ->
            <<Mask:Bits, _/bitstring>> = ecb(Family, Key, Iv, true),
            Out = In bxor Mask,
            Coded = case Encrypts of true -> Out; false -> In end,
            <<_:Bits, Kept/bitstring>> = Iv,
            cfb_small(Family, Key, <<Kept/bitstring, Coded:Bits>>, Rest, Encrypts, Bits,
                      [<<Out:Bits>> | Done]);
        <<>> ->
            {<< <<Piece/bitstring>> || Piece <- lists:reverse(Done) >>, Iv}
    end.

xor_bytes(A, B) -> crypto:exor(A, B).

cmac(Key, Data) ->
    Cipher = case byte_size(Key) of
        16 -> aes_128_cbc;
        24 -> aes_192_cbc;
        32 -> aes_256_cbc
    end,
    crypto:mac(cmac, Cipher, Key, Data).

sha1(Data) -> crypto:hash(sha, Data).

%% ---- gcm ----

%% the product of two elements of gcm's field, whose first bit is the lowest
%% power
field_product(X, Y) -> field_product(X, Y, 1 bsl 127, 0).

field_product(_, _, 0, Sum) -> Sum;
field_product(X, Y, Bit, Sum) ->
    Next = case Y band 1 of
        0 -> Y bsr 1;
        1 -> (Y bsr 1) bxor (16#E1 bsl 120)
    end,
    Added = case X band Bit of
        0 -> Sum;
        _ -> Sum bxor Y
    end,
    field_product(X, Next, Bit bsr 1, Added).

%% takes whole blocks into a gcm checksum. The vm only has the checksum of a
%% whole message, so for long ones we ask for that of one that starts with our
%% blocks, and put right what it does for the last one and the length
ghash(aes, Key, H, Sum, <<First:128, Rest/binary>> = Blocks) when byte_size(Blocks) > 64 ->
    Size = byte_size(Rest) - 16,
    <<Middle:Size/binary, Last:128>> = Rest,
    Data = [<<(First bxor Sum):128>>, Middle],
    {_, <<Tag:128>>} =
        crypto:crypto_one_time_aead(aes_gcm, Key, <<0:96>>, <<>>, Data, 16, true),
    <<Mask:128>> = ecb(aes, Key, <<1:128>>, true),
    Length = ((Size + 16) * 8) bsl 64,
    Tag bxor Mask bxor field_product(Length bxor Last, H);
ghash(Family, Key, H, Sum, <<Block:128, Rest/binary>>) ->
    ghash(Family, Key, H, field_product(Sum bxor Block, H), Rest);
ghash(_, _, _, Sum, <<>>) ->
    Sum.

%% whole blocks into a poly1305 checksum
poly1305(Sum, R, <<Block:128/little, Rest/binary>>) ->
    poly1305((Sum + Block + (1 bsl 128)) * R rem ((1 bsl 130) - 5), R, Rest);
poly1305(Sum, _, <<>>) ->
    Sum.

%% ---- xts and ocb ----

%% the masks for this many blocks of xts, and the one after them. ieee's has
%% its lowest power in the first byte's low bit, and gb's in its high bit
tweaks(Gb, First, Count, Masks) when Count > 0 ->
    tweaks(Gb, next_tweak(Gb, First), Count - 1, [First | Masks]);
tweaks(_, Next, 0, Masks) ->
    {list_to_binary(lists:reverse(Masks)), Next}.

next_tweak(false, <<T:128/little>>) ->
    Doubled = (T bsl 1) band ((1 bsl 128) - 1),
    Reduced = case T bsr 127 of 0 -> Doubled; 1 -> Doubled bxor 16#87 end,
    <<Reduced:128/little>>;
next_tweak(true, <<T:128>>) ->
    Reduced = case T band 1 of
        0 -> T bsr 1;
        1 -> (T bsr 1) bxor (16#E1 bsl 120)
    end,
    <<Reduced:128>>.

%% the offsets of ocb's next blocks, from the one before them and its number.
%% L is ocb's L_0
offsets(Offset, Number, Count, L) -> offsets(Offset, Number, Count, L, []).

offsets(Offset, _, 0, _, Done) ->
    {list_to_binary(lists:reverse(Done)), Offset};
offsets(Offset, Number, Count, L, Done) ->
    Next = Offset bxor doubled(L, Number + 1),
    offsets(Next, Number + 1, Count - 1, L, [<<Next:128>> | Done]).

%% L_0 doubled as often as Number has zeros at its end
doubled(L, Number) when Number band 1 =:= 1 -> L;
doubled(L, Number) ->
    Shifted = (L bsl 1) band ((1 bsl 128) - 1),
    Next = case L bsr 127 of 0 -> Shifted; 1 -> Shifted bxor 16#87 end,
    doubled(Next, Number bsr 1).

%% ---- gcm-siv ----

%% the key stream for a counter whose first four bytes count up
count(Key, <<First:32/little, Rest:12/binary>>, Blocks, aes) ->
    Counters = << <<(First + N):32/little, Rest/binary>> || N <- lists:seq(0, Blocks - 1) >>,
    ecb(aes, Key, Counters, true).
