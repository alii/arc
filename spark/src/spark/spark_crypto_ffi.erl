-module(spark_crypto_ffi).
-export([hash/3, hash_with/2, hmac/3, hmac_with/3, digest_more/4, digest_end/3, names/0,
         algorithm/1, digest_size/1, is_shake/1, is_known/1, poly1305/2]).

%% a digest is erlang's name for it, or one of these:
%%   {cut, Algorithm, Size}   the start of another one
%%   {both, One, Other}       two, one after the other
%%   {keccak, Rate, Size}     what sha3 was before it was a standard
%%   {kmac, Rate, Size}       what kmac is made with. As long as it's asked for

%% Length is how many bytes a shake digest should have. Other digests have a
%% fixed length and ignore it
hash(Name, Data, Length) ->
    case algorithm(Name) of
        {ok, {kmac, Rate, Size}} ->
            {ok, spark_keccak_ffi:sponge(24, Rate, 16#04, Data, length_or(Length, Size))};
        {ok, shake128} ->
            {ok, crypto:hash_xof(shake128, Data, 8 * length_or(Length, 16))};
        {ok, shake256} ->
            {ok, crypto:hash_xof(shake256, Data, 8 * length_or(Length, 32))};
        {ok, Algorithm} ->
            {ok, hash_with(Algorithm, Data)};
        {error, nil} ->
            {error, nil}
    end.

length_or(none, Usual) -> Usual;
length_or({some, Length}, _) -> Length.

hash_with({cut, Algorithm, Size}, Data) -> binary:part(hash_with(Algorithm, Data), 0, Size);
hash_with({both, One, Other}, Data) -> <<(crypto:hash(One, Data))/binary, (crypto:hash(Other, Data))/binary>>;
hash_with({keccak, Rate, Size}, Data) -> spark_keccak_ffi:sponge(24, Rate, 16#01, Data, Size);
hash_with(Algorithm, Data) -> crypto:hash(Algorithm, Data).

hmac(Name, Key, Data) ->
    case algorithm(Name) of
        {ok, Algorithm} ->
            case is_shake(Algorithm) of
                true -> {error, nil};
                false -> {ok, hmac_with(Algorithm, Key, Data)}
            end;
        {error, nil} ->
            {error, nil}
    end.

%% a digest of more than is good to keep. Each state is a value of its own, which
%% taking in more bytes leaves as it was. Those that erlang doesn't have keep it all
digest_more(none, Data, Name, Key) ->
    {ok, Algorithm} = algorithm(Name),
    digest_more({some, digest_start(Algorithm, Key)}, Data, Name, Key);
digest_more({some, {Algorithm, {kept, Before}, Key}}, Data, _, _) ->
    {Algorithm, {kept, [Before, Data]}, Key};
digest_more({some, {Algorithm, State, Outer}}, Data, _, _) ->
    {Algorithm, crypto:hash_update(State, Data), Outer}.

digest_start(Algorithm, Key) when is_tuple(Algorithm) -> {Algorithm, {kept, []}, Key};
digest_start(Algorithm, none) -> {Algorithm, crypto:hash_init(Algorithm), none};
%% an hmac is a digest of a digest, each after the key in a mask of its own
digest_start(Algorithm, {some, Key}) ->
    {Inner, Outer} = masked(Algorithm, Key),
    {Algorithm, crypto:hash_update(crypto:hash_init(Algorithm), Inner), {some, Outer}}.

digest_end({Algorithm, {kept, Before}, Key}, Rest, Length) ->
    Data = iolist_to_binary([Before, Rest]),
    case {Key, Algorithm} of
        {{some, Given}, _} -> hmac_with(Algorithm, Given, Data);
        {none, {kmac, Rate, Size}} ->
            spark_keccak_ffi:sponge(24, Rate, 16#04, Data, length_or(Length, Size));
        {none, _} -> hash_with(Algorithm, Data)
    end;
digest_end({Algorithm, State, Outer}, Rest, Length) ->
    Last = crypto:hash_update(State, Rest),
    case {Outer, Algorithm} of
        {{some, Key}, _} -> crypto:hash(Algorithm, [Key, crypto:hash_final(Last)]);
        {none, shake128} -> crypto:hash_final_xof(Last, 8 * length_or(Length, 16));
        {none, shake256} -> crypto:hash_final_xof(Last, 8 * length_or(Length, 32));
        {none, _} -> crypto:hash_final(Last)
    end.

%% RFC 2104
hmac_with(Algorithm, Key, Data) when is_tuple(Algorithm) ->
    {Inner, Outer} = masked(Algorithm, Key),
    hash_with(Algorithm, <<Outer/binary, (hash_with(Algorithm, <<Inner/binary, Data/binary>>))/binary>>);
hmac_with(Algorithm, Key, Data) ->
    crypto:mac(hmac, Algorithm, Key, Data).

masked(Algorithm, Key) ->
    Block = block_size(Algorithm),
    Short = case byte_size(Key) > Block of
        true -> hash_with(Algorithm, Key);
        false -> Key
    end,
    Whole = <<Short/binary, 0:((Block - byte_size(Short)) * 8)>>,
    {crypto:exor(Whole, binary:copy(<<16#36>>, Block)),
     crypto:exor(Whole, binary:copy(<<16#5c>>, Block))}.

block_size({keccak, Rate, _}) -> Rate;
block_size({_, Algorithm, _}) -> block_size(Algorithm);
block_size(Algorithm) -> maps:get(block_size, crypto:hash_info(Algorithm)).

poly1305(Key, Data) -> crypto:mac(poly1305, Key, Data).

%% node's names for the digests, as openssl spells them
names() ->
    [Name || {Name, _} <- table()].

%% the common ones skip the table search
algorithm(<<"sha256">>) -> {ok, sha256};
algorithm(<<"sha1">>) -> {ok, sha};
algorithm(<<"md5">>) -> {ok, md5};
algorithm(<<"sha512">>) -> {ok, sha512};
algorithm(Name) -> algorithm(arc_rt_utf8_ffi:lowercase(c_text(Name)), table() ++ hidden()).

algorithm(_, []) -> {error, nil};
algorithm(Name, [{Known, Algorithm} | Rest]) ->
    case arc_rt_utf8_ffi:lowercase(Known) =:= Name of
        true -> {ok, Algorithm};
        false -> algorithm(Name, Rest)
    end.

%% openssl reads a name up to its first zero, and doesn't mind spaces after it
c_text(Name) ->
    [Text | _] = binary:split(Name, <<0>>),
    without_spaces(Text, byte_size(Text)).

without_spaces(Text, 0) -> binary:part(Text, 0, 0);
without_spaces(Text, Size) ->
    case binary:at(Text, Size - 1) of
        $\s -> without_spaces(Text, Size - 1);
        _ -> binary:part(Text, 0, Size)
    end.

digest_size({both, One, Other}) -> digest_size(One) + digest_size(Other);
digest_size({_, _, Size}) -> Size;
digest_size(Algorithm) -> maps:get(size, crypto:hash_info(Algorithm)).

%% whether a digest is as long as it's asked for
is_shake({Kind, _, _}) -> Kind =:= kmac;
is_shake(Algorithm) -> Algorithm =:= shake128 orelse Algorithm =:= shake256.

%% whether erlang has it
is_known(Algorithm) -> is_atom(Algorithm).

%% the names that node doesn't tell about
hidden() ->
    [{<<"dss1">>, sha},
     {<<"1.2.840.113549.2.5">>, md5},
     {<<"1.3.14.3.2.26">>, sha},
     {<<"1.3.36.3.2.1">>, ripemd160},
     {<<"1.2.156.10197.1.401">>, sm3},
     {<<"1.3.6.1.4.1.1722.12.2.1.16">>, blake2b},
     {<<"1.3.6.1.4.1.1722.12.2.2.8">>, blake2s},
     {<<"2.16.840.1.101.3.4.2.1">>, sha256},
     {<<"2.16.840.1.101.3.4.2.2">>, sha384},
     {<<"2.16.840.1.101.3.4.2.3">>, sha512},
     {<<"2.16.840.1.101.3.4.2.4">>, sha224},
     {<<"2.16.840.1.101.3.4.2.5">>, sha512_224},
     {<<"2.16.840.1.101.3.4.2.6">>, sha512_256},
     {<<"2.16.840.1.101.3.4.2.7">>, sha3_224},
     {<<"2.16.840.1.101.3.4.2.8">>, sha3_256},
     {<<"2.16.840.1.101.3.4.2.9">>, sha3_384},
     {<<"2.16.840.1.101.3.4.2.10">>, sha3_512},
     {<<"2.16.840.1.101.3.4.2.11">>, shake128},
     {<<"2.16.840.1.101.3.4.2.12">>, shake256}].

table() ->
    [{<<"RSA-MD5">>, md5},
     {<<"RSA-RIPEMD160">>, ripemd160},
     {<<"RSA-SHA1">>, sha},
     {<<"RSA-SHA1-2">>, sha},
     {<<"RSA-SHA224">>, sha224},
     {<<"RSA-SHA256">>, sha256},
     {<<"RSA-SHA3-224">>, sha3_224},
     {<<"RSA-SHA3-256">>, sha3_256},
     {<<"RSA-SHA3-384">>, sha3_384},
     {<<"RSA-SHA3-512">>, sha3_512},
     {<<"RSA-SHA384">>, sha384},
     {<<"RSA-SHA512">>, sha512},
     {<<"RSA-SHA512/224">>, sha512_224},
     {<<"RSA-SHA512/256">>, sha512_256},
     {<<"RSA-SM3">>, sm3},
     {<<"blake2b-512">>, blake2b},
     {<<"blake2b512">>, blake2b},
     {<<"blake2s-256">>, blake2s},
     {<<"blake2s256">>, blake2s},
     {<<"id-rsassa-pkcs1-v1_5-with-sha3-224">>, sha3_224},
     {<<"id-rsassa-pkcs1-v1_5-with-sha3-256">>, sha3_256},
     {<<"id-rsassa-pkcs1-v1_5-with-sha3-384">>, sha3_384},
     {<<"id-rsassa-pkcs1-v1_5-with-sha3-512">>, sha3_512},
     {<<"keccak-224">>, {keccak, 144, 28}},
     {<<"keccak-256">>, {keccak, 136, 32}},
     {<<"keccak-384">>, {keccak, 104, 48}},
     {<<"keccak-512">>, {keccak, 72, 64}},
     {<<"keccak-kmac-128">>, {kmac, 168, 32}},
     {<<"keccak-kmac-256">>, {kmac, 136, 64}},
     {<<"keccak-kmac128">>, {kmac, 168, 32}},
     {<<"keccak-kmac256">>, {kmac, 136, 64}},
     {<<"md5">>, md5},
     {<<"md5-sha1">>, {both, md5, sha}},
     {<<"md5WithRSAEncryption">>, md5},
     {<<"ripemd">>, ripemd160},
     {<<"ripemd-160">>, ripemd160},
     {<<"ripemd160">>, ripemd160},
     {<<"ripemd160WithRSA">>, ripemd160},
     {<<"rmd160">>, ripemd160},
     {<<"sha-1">>, sha},
     {<<"sha-224">>, sha224},
     {<<"sha-256">>, sha256},
     {<<"sha-256/192">>, {cut, sha256, 24}},
     {<<"sha-384">>, sha384},
     {<<"sha-512">>, sha512},
     {<<"sha-512/224">>, sha512_224},
     {<<"sha-512/256">>, sha512_256},
     {<<"sha1">>, sha},
     {<<"sha1WithRSAEncryption">>, sha},
     {<<"sha2-224">>, sha224},
     {<<"sha2-256">>, sha256},
     {<<"sha2-256/192">>, {cut, sha256, 24}},
     {<<"sha2-384">>, sha384},
     {<<"sha2-512">>, sha512},
     {<<"sha2-512/224">>, sha512_224},
     {<<"sha2-512/256">>, sha512_256},
     {<<"sha224">>, sha224},
     {<<"sha224WithRSAEncryption">>, sha224},
     {<<"sha256">>, sha256},
     {<<"sha256-192">>, {cut, sha256, 24}},
     {<<"sha256WithRSAEncryption">>, sha256},
     {<<"sha3-224">>, sha3_224},
     {<<"sha3-256">>, sha3_256},
     {<<"sha3-384">>, sha3_384},
     {<<"sha3-512">>, sha3_512},
     {<<"sha384">>, sha384},
     {<<"sha384WithRSAEncryption">>, sha384},
     {<<"sha512">>, sha512},
     {<<"sha512-224">>, sha512_224},
     {<<"sha512-224WithRSAEncryption">>, sha512_224},
     {<<"sha512-256">>, sha512_256},
     {<<"sha512-256WithRSAEncryption">>, sha512_256},
     {<<"sha512WithRSAEncryption">>, sha512},
     {<<"shake-128">>, shake128},
     {<<"shake-256">>, shake256},
     {<<"shake128">>, shake128},
     {<<"shake256">>, shake256},
     {<<"sm3">>, sm3},
     {<<"sm3WithRSAEncryption">>, sm3},
     {<<"ssl3-md5">>, md5},
     {<<"ssl3-sha1">>, sha}].
