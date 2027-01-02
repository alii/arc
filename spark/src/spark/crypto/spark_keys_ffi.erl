%% what keys need from Erlang's crypto

-module(spark_keys_ffi).
-export([curve/1, public_point/2, shared_secret/3, edwards_public/2, edwards_secret/3]).
-export([sign/3, verify/4, rsa/3, make_rsa/2]).

%% a curve as curve.gleam has it. The name is one of those there
curve(<<"SM2">>) ->
    {ok, {curve, <<"SM2">>,
          {prime, 16#fffffffeffffffffffffffffffffffffffffffff00000000ffffffffffffffff},
          <<16#fffffffeffffffffffffffffffffffffffffffff00000000fffffffffffffffc:256>>,
          <<16#28e9fa9e9d9f5e344d5a9e4bcf6509a7f39789f515ab8f92ddbcbd414d940e93:256>>,
          <<>>,
          <<4,
            16#32c4ae2c1f1981195f9904466a39c9948fe30bbff2660be1715a4589334c74c7:256,
            16#bc3736a2f4f6779c59bdcee36b692153d0a9877cc62a474002df32e52139f0a0:256>>,
          16#fffffffeffffffffffffffffffffffff7203df6b21c6052b53bbf40939d54123,
          1}};
curve(Name) ->
    %% which has all the names in it, as atoms
    _ = crypto_ec_curves:curves(),
    try crypto_ec_curves:curve(erlang_name(Name)) of
        {Field, {A, B, Seed}, Base, Order, Cofactor} ->
            {ok, {curve, Name, field(Field), A, B,
                  case Seed of none -> <<>>; _ -> Seed end,
                  Base, number(Order), number(Cofactor)}}
    catch _:_ -> {error, nil} end.

field({prime_field, P}) -> {prime, number(P)};
field({characteristic_two_field, M, {tpbasis, K}}) -> {binary, M, [K]};
field({characteristic_two_field, M, {ppbasis, K1, K2, K3}}) -> {binary, M, [K1, K2, K3]}.

number(Bytes) -> binary:decode_unsigned(Bytes).

erlang_name(<<"wap-wsg-idm-ecid-wtls", N/binary>>) -> binary_to_existing_atom(<<"wtls", N/binary>>);
erlang_name(<<"Oakley-EC2N-", N/binary>>) -> binary_to_existing_atom(<<"ipsec", N/binary>>);
erlang_name(Name) -> binary_to_existing_atom(Name).

%% openssl is quicker with a name
for_crypto({curve, Name, Field, A, B, Seed, Base, Order, Cofactor})
  when Name =:= <<>>; Name =:= <<"SM2">> ->
    {case Field of
         {prime, P} -> {prime_field, bytes(P)};
         {binary, M, [K]} -> {characteristic_two_field, M, {tpbasis, K}};
         {binary, M, [K1, K2, K3]} -> {characteristic_two_field, M, {ppbasis, K1, K2, K3}}
     end,
     {A, B, case Seed of <<>> -> none; _ -> Seed end},
     Base, bytes(Order), bytes(Cofactor)};
for_crypto({curve, Name, _, _, _, _, _, _, _}) -> erlang_name(Name).

bytes(Number) -> binary:encode_unsigned(Number).

public_point(Curve, Private) ->
    try crypto:generate_key(ecdh, for_crypto(Curve), Private) of
        {Public, _} -> {ok, Public}
    catch _:_ -> {error, nil} end.

shared_secret(Curve, Public, Private) ->
    try {ok, crypto:compute_key(ecdh, Public, Private, for_crypto(Curve))}
    catch _:_ -> {error, nil} end.

edwards_public(Kind, Private) ->
    Type = case Kind of
               ed25519 -> eddsa;
               ed448 -> eddsa;
               _ -> eddh
           end,
    try crypto:generate_key(Type, Kind, Private) of
        {Public, _} -> {ok, Public}
    catch _:_ -> {error, nil} end.

edwards_secret(Kind, Public, Private) ->
    try {ok, crypto:compute_key(eddh, Public, Private, Kind)}
    catch _:_ -> {error, nil} end.

%% one block as long as the modulus, to the power of one of the exponents
rsa(Key, Private, Block) ->
    Options = [{rsa_padding, rsa_no_padding}],
    try
        {ok, case Private of
                 true ->
                     {rsa, Parts} = private_parts(Key),
                     crypto:private_decrypt(rsa, Block, Parts, Options);
                 false ->
                     {rsa, Parts} = public_parts(Key),
                     crypto:public_encrypt(rsa, Block, Parts, Options)
             end}
    catch _:_ -> {error, nil} end.

make_rsa(Bits, Exponent) ->
    try crypto:generate_key(rsa, {Bits, Exponent}) of
        {[E, N], [E, N, D, P, Q, Dp, Dq, Qi]} ->
            {ok, [number(Part) || Part <- [N, E, D, P, Q, Dp, Dq, Qi]]}
    catch _:_ -> {error, nil} end.

%% `How` and the key are as signing.gleam and key.gleam have them
sign(Key, How, Data) ->
    {Type, Parts} = private_parts(Key),
    try
        {ok, case How of
                 plain -> crypto:sign(Type, none, Data, Parts);
                 {digested, Digest} -> crypto:sign(Type, Digest, {digest, Data}, Parts);
                 {pss, Digest, Mask, Salt} ->
                     crypto:sign(Type, Digest, {digest, Data}, Parts, pss(Mask, Salt))
             end}
    catch _:_ -> {error, nil} end.

verify(Key, How, Data, Signature) ->
    {Type, Parts} = public_parts(Key),
    try
        case How of
            plain -> crypto:verify(Type, none, Data, Signature, Parts);
            {digested, Digest} -> crypto:verify(Type, Digest, {digest, Data}, Signature, Parts);
            {pss, Digest, Mask, Salt} ->
                crypto:verify(Type, Digest, {digest, Data}, Signature, Parts, pss(Mask, Salt))
        end
    catch _:_ -> false end.

pss(Mask, Salt) ->
    [{rsa_padding, rsa_pkcs1_pss_padding}, {rsa_pss_saltlen, Salt}, {rsa_mgf1_md, Mask}].

%% a key as crypto takes it
private_parts({rsa, N, E, {some, {rsa_private, D, P, Q, Dp, Dq, Qi, <<>>}}, _}) ->
    {rsa, [E, N, D, P, Q, Dp, Dq, Qi]};
private_parts({rsa, N, E, {some, Private}, _}) -> {rsa, [E, N, element(2, Private)]};
private_parts({dsa, P, Q, G, _, {some, X}}) -> {dss, [P, Q, G, X]};
private_parts({ec, Curve, _, _, {some, Private}}) -> {ecdsa, [Private, for_crypto(Curve)]};
private_parts({edwards, Kind, _, {some, Private}}) -> {eddsa, [Private, Kind]}.

public_parts({rsa, N, E, _, _}) -> {rsa, [E, N]};
public_parts({dsa, P, Q, G, Y, _}) -> {dss, [P, Q, G, Y]};
public_parts({ec, Curve, _, Point, _}) -> {ecdsa, [Point, for_crypto(Curve)]};
public_parts({edwards, Kind, Public, _}) -> {eddsa, [Public, Kind]}.
