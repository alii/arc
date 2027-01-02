%% what certificates and keys need from Erlang's public_key

-module(spark_tls_ffi).
-export([verify/5, private_key/2, public_key/2, plain_key/2, old_key/6]).

-include_lib("public_key/include/public_key.hrl").

%% whether the key made this signature. `Algorithm` is an object identifier and
%% `Params` what came with it, and `KeyInfo` is the key as a certificate has it
verify(Algorithm, Params, Signed, Signature, KeyInfo) ->
    try
        Oid = list_to_tuple([binary_to_integer(N) || N <- binary:split(Algorithm, <<".">>, [global])]),
        Key = key_of(KeyInfo),
        case Oid of
            ?'id-RSASSA-PSS' ->
                #'RSASSA-PSS-params'{hashAlgorithm = Hash, saltLength = Salt} =
                    public_key:der_decode('RSASSA-PSS-params', Params),
                Digest = public_key:pkix_hash_type(element(2, Hash)),
                public_key:verify(Signed, Digest, Signature, Key,
                                  [{rsa_padding, rsa_pkcs1_pss_padding}, {rsa_pss_saltlen, Salt},
                                   {rsa_mgf1_md, Digest}]);
            _ ->
                {Digest, _} = public_key:pkix_sign_types(Oid),
                public_key:verify(Signed, Digest, Signature, Key)
        end
    catch _:_ -> false end.

%% public_key wants a key and its parameters
key_of(KeyInfo) ->
    public_key:pem_entry_decode({'SubjectPublicKeyInfo', KeyInfo, not_encrypted}).

%% a key out of a block of PEM, as the kind and DER that ssl takes. An encrypted
%% one needs its password
private_key(Text, Password) ->
    try
        %% the parameters of a curve can come before the key
        [{Kind, Der, Cipher} = Entry | _] =
            [E || {K, _, _} = E <- public_key:pem_decode(Text), lists:member(K, kinds())],
        case Cipher of
            not_encrypted ->
                _ = public_key:pem_entry_decode(Entry),
                {ok, {atom_to_binary(Kind), Der}};
            _ ->
                case Password of
                    none -> {error, needs_password};
                    {some, Given} ->
                        try public_key:pem_entry_decode(Entry, binary_to_list(Given)) of
                            Key -> {ok, encoded(Key)}
                        catch _:_ -> {error, wrong_password} end
                end
        end
    catch _:_ -> {error, not_a_key} end.

%% the same for a key that is DER already
plain_key(Kind, Der) ->
    try
        _ = public_key:pem_entry_decode({kind(Kind), Der, not_encrypted}),
        {ok, {Kind, Der}}
    catch _:_ -> {error, not_a_key} end.

kinds() -> ['PrivateKeyInfo', 'RSAPrivateKey', 'ECPrivateKey', 'DSAPrivateKey'].

kind(Name) -> hd([Kind || Kind <- kinds(), atom_to_binary(Kind) =:= Name]).

encoded(Key) ->
    {Kind, Der, not_encrypted} = public_key:pem_entry_encode(element(1, Key), Key),
    {atom_to_binary(Kind), Der}.

%% the public half of a private key, the way a certificate has it
public_key(Kind, Der) ->
    try
        Key = public_key:pem_entry_decode({kind(Kind), Der, not_encrypted}),
        {ok, point(Key)}
    catch _:_ -> {error, nil} end.

%% with what to call it, as tls_wrap.gleam does for a certificate's
point(#'RSAPrivateKey'{modulus = N, publicExponent = E}) ->
    {<<"rsa">>, <<(binary:encode_unsigned(N))/binary, (binary:encode_unsigned(E))/binary>>};
point({#'RSAPrivateKey'{} = Key, _}) -> point(Key);
point(#'ECPrivateKey'{parameters = {namedCurve, ?'id-Ed25519'}, privateKey = Private}) ->
    {<<"1.3.101.112">>, element(1, crypto:generate_key(eddsa, ed25519, Private))};
point(#'ECPrivateKey'{parameters = {namedCurve, ?'id-Ed448'}, privateKey = Private}) ->
    {<<"1.3.101.113">>, element(1, crypto:generate_key(eddsa, ed448, Private))};
point(#'ECPrivateKey'{publicKey = Point}) when is_binary(Point) -> {<<"ec">>, Point};
point(#'ECPrivateKey'{privateKey = Private, parameters = {namedCurve, Oid}}) ->
    Curve = pubkey_cert_records:namedCurves(Oid),
    {<<"ec">>, element(1, crypto:generate_key(ecdh, Curve, Private))};
point(#'DSAPrivateKey'{y = Y}) -> {<<"1.2.840.10040.4.1">>, binary:encode_unsigned(Y)}.

%% PKCS #12's own way to make a key from a password, in RFC 7292's appendix B
old_key(Digest, Password, Salt, Rounds, Purpose, Size) ->
    Block = case Digest of sha -> 64; sha256 -> 64; _ -> 128 end,
    Wide = <<(unicode:characters_to_binary(Password, utf8, {utf16, big}))/binary, 0, 0>>,
    Input = <<(filled(Salt, Block))/binary, (filled(Wide, Block))/binary>>,
    old_key(Digest, binary:copy(<<Purpose>>, Block), Input, Rounds, Block, Size, <<>>).

old_key(_, _, _, _, _, Size, Done) when byte_size(Done) >= Size -> binary:part(Done, 0, Size);
old_key(Digest, Start, Input, Rounds, Block, Size, Done) ->
    Hash = lists:foldl(fun(_, Acc) -> crypto:hash(Digest, Acc) end,
                       crypto:hash(Digest, [Start, Input]), lists:seq(2, Rounds)),
    Add = binary:decode_unsigned(filled(Hash, Block)) + 1,
    Bits = Block * 8,
    Next = << <<(Part + Add):Bits>> || <<Part:Bits>> <= Input >>,
    old_key(Digest, Start, Next, Rounds, Block, Size, <<Done/binary, Hash/binary>>).

%% said over and over until it fills whole blocks
filled(<<>>, _) -> <<>>;
filled(Bytes, Block) ->
    Size = (byte_size(Bytes) + Block - 1) div Block * Block,
    binary:part(binary:copy(Bytes, Size div byte_size(Bytes) + 1), 0, Size).
