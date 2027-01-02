-module(arc_rt_bytecode_ffi).
-export([shared/1, shared_alone/1]).

-include("arc_rt_layout.hrl").

%% these are not on the heap
-define(IS_LONG(Text), is_binary(Text) andalso byte_size(Text) > 64).

%% the template with each key and string that is in it more than once made
%% the one term. The compiler makes them apart, and a copy between processes
%% would set them apart again
shared(Template) ->
    case erlang:system_info(machine) of
        "BEAM" -> element(1, template(Template, #{}));
        %% atomvm looks through a map key by key, which costs more than it saves
        _ -> Template
    end.

%% The same for a function that is compiled by itself. The compiler has each of its
%% literals once already, so without functions inside there are only long texts to see to
shared_alone(T) ->
    case {element(?FUNCTEMPLATE_BYTECODE, T), element(?FUNCTEMPLATE_NAME, T)} of
        {_, {some, Name}} when ?IS_LONG(Name) -> shared(T);
        {[_ | Literals], _} when element(?FUNCTEMPLATE_FUNCTIONS, T) =:= {} ->
            case has_long(tuple_size(Literals), Literals) of
                true -> shared(T);
                false -> T
            end;
        _ -> shared(T)
    end.

template(T, Seen) when tuple_size(T) =:= ?FUNCTEMPLATE_SIZE ->
    {Ops, Seen1} = ops(element(?FUNCTEMPLATE_BYTECODE, T), Seen),
    {Children, Seen2} = lists:mapfoldl(fun template/2, Seen1,
                                       tuple_to_list(element(?FUNCTEMPLATE_FUNCTIONS, T))),
    {Name, Seen3} = term(element(?FUNCTEMPLATE_NAME, T), Seen2),
    {Lexical, Seen4} = term(element(?FUNCTEMPLATE_LEXICAL, T), Seen3),
    T1 = setelement(?FUNCTEMPLATE_BYTECODE, T, Ops),
    T2 = setelement(?FUNCTEMPLATE_FUNCTIONS, T1, list_to_tuple(Children)),
    T3 = setelement(?FUNCTEMPLATE_NAME, T2, Name),
    {setelement(?FUNCTEMPLATE_LEXICAL, T3, Lexical), Seen4}.

ops([Bytes | Literals], Seen) ->
    {Literals1, Seen1} = lists:mapfoldl(fun literal/2, Seen, tuple_to_list(Literals)),
    {[Bytes | list_to_tuple(Literals1)], Seen1};
ops(compile_self, Seen) -> {compile_self, Seen}.

literal({keep_syntax, _} = Op, Seen) -> {Op, Seen};
literal(X, Seen) -> term(X, Seen).

terms([X | Xs], Seen) ->
    {X1, Seen1} = term(X, Seen),
    {Xs1, Seen2} = terms(Xs, Seen1),
    {[X1 | Xs1], Seen2};
terms([], Seen) -> {[], Seen}.

%% a name or a string is found by the number that a name has. Two long ones may have the
%% same, and the second then stays as it is
term({?KEY_NAMED, Id, _} = K, Seen) ->
    case Seen of
        #{Id := Known} when ?ID_IS_EXACT(Id); Known =:= K -> {Known, Seen};
        #{Id := _} -> {arc_bytecode_key_ffi:detached(K), Seen};
        _ ->
            K1 = arc_bytecode_key_ffi:detached(K),
            {K1, Seen#{Id => K1}}
    end;
term({Tag, N} = X, Seen) when is_atom(Tag), is_integer(N) ->
    case Seen of
        #{X := Known} -> {Known, Seen};
        _ -> {X, Seen#{X => X}}
    end;
term(X, Seen) when is_tuple(X) ->
    case Seen of
        #{X := Known} -> {Known, Seen};
        _ ->
            {Parts, Seen1} = terms(tuple_to_list(X), Seen),
            X1 = list_to_tuple(Parts),
            {X1, Seen1#{X1 => X1}}
    end;
term(X, Seen) when ?IS_LONG(X) -> {arc_bytes_ffi:kept(X), Seen};
term(X, Seen) when is_binary(X) ->
    Id = arc_bytecode_key_ffi:hash(X) * 2 + 1,
    case Seen of
        #{Id := Known} when Known =:= X -> {Known, Seen};
        #{Id := _} -> {X, Seen};
        _ -> {X, Seen#{Id => X}}
    end;
term(X, Seen) when is_list(X) -> terms(X, Seen);
term(X, Seen) -> {X, Seen}.

has_long(0, _) -> false;
has_long(Place, Literals) ->
    case element(Place, Literals) of
        {?KEY_NAMED, _, Text} when is_binary(Text), byte_size(Text) =< 64 -> has_long(Place - 1, Literals);
        Text when is_binary(Text), byte_size(Text) =< 64 -> has_long(Place - 1, Literals);
        Text when is_binary(Text) -> true;
        X when is_tuple(X) -> true;
        _ -> has_long(Place - 1, Literals)
    end.
