-module(arc_rt_bytecode_ffi).
-export([shared/1]).

-include("arc_rt_layout.hrl").

%% these are not on the heap
-define(IS_LONG(Text), byte_size(Text) > 64).

%% nearly half of all ops are one of a few with a small number. Those are literals, which
%% all programs of a node share and no collection looks at
-define(OPS8(Tag, N), {Tag, (N)}, {Tag, (N) + 1}, {Tag, (N) + 2}, {Tag, (N) + 3},
        {Tag, (N) + 4}, {Tag, (N) + 5}, {Tag, (N) + 6}, {Tag, (N) + 7}).
-define(OPS32(Tag, N), ?OPS8(Tag, N), ?OPS8(Tag, (N) + 8), ?OPS8(Tag, (N) + 16),
        ?OPS8(Tag, (N) + 24)).
-define(OPS64(Tag, N), ?OPS32(Tag, N), ?OPS32(Tag, (N) + 32)).

%% the template with each op, key and string that is in it more than once made
%% the one term. The compiler makes them apart, and a copy between processes
%% would set them apart again
shared(Template) ->
    case erlang:system_info(machine) of
        "BEAM" -> element(1, template(Template, #{}));
        %% atomvm looks through a map key by key, which costs more than it saves
        _ -> Template
    end.

template(T, Seen) when tuple_size(T) =:= ?FUNCTEMPLATE_SIZE ->
    {Ops, Seen1} = ops(tuple_to_list(element(?FUNCTEMPLATE_BYTECODE, T)), Seen),
    {Children, Seen2} = lists:mapfoldl(fun template/2, Seen1,
                                       tuple_to_list(element(?FUNCTEMPLATE_FUNCTIONS, T))),
    {Name, Seen3} = term(element(?FUNCTEMPLATE_NAME, T), Seen2),
    {Lexical, Seen4} = term(element(?FUNCTEMPLATE_LEXICAL, T), Seen3),
    T1 = setelement(?FUNCTEMPLATE_BYTECODE, T, list_to_tuple(Ops)),
    T2 = setelement(?FUNCTEMPLATE_FUNCTIONS, T1, list_to_tuple(Children)),
    T3 = setelement(?FUNCTEMPLATE_NAME, T2, Name),
    {setelement(?FUNCTEMPLATE_LEXICAL, T3, Lexical), Seen4}.

ops([Op | Ops], Seen) ->
    {Op1, Seen1} = op(Op, Seen),
    {Ops1, Seen2} = ops(Ops, Seen1),
    {[Op1 | Ops1], Seen2};
ops([], Seen) -> {[], Seen}.

%% a name whose id tells it apart is quicker to find by that than by its text
op({Tag, {?KEY_NAMED, Id, _} = K}, Seen) when ?ID_IS_EXACT(Id) ->
    As = [Tag | Id],
    case Seen of
        #{As := Known} -> {Known, Seen};
        _ ->
            {K1, Seen1} = term(K, Seen),
            Op = {Tag, K1},
            {Op, Seen1#{As => Op}}
    end;
op({Tag, N} = Op, Seen) when is_integer(N), 0 =< N, N < 128 ->
    case common(Tag, N) of
        none -> term(Op, Seen);
        Known -> {Known, Seen}
    end;
op({push_const, undefined}, Seen) -> {{push_const, undefined}, Seen};
op({push_const, true}, Seen) -> {{push_const, true}, Seen};
op({push_const, false}, Seen) -> {{push_const, false}, Seen};
op({Tag, Text}, Seen) when ?IS_LONG(Text) -> {{Tag, detached(Text)}, Seen};
op({keep_unit_text, _, _} = Op, Seen) -> {Op, Seen};
%% not every vm tells 0.0 from -0.0 as a key, so an op with a float stays as it is
op(Op, Seen) ->
    try term(Op, Seen)
    catch throw:float -> {Op, Seen}
    end.

common(Tag, N) ->
    case Tag of
        get_local when N < 32 -> element(N + 1, {?OPS32(get_local, 0)});
        put_local when N < 32 -> element(N + 1, {?OPS32(put_local, 0)});
        push_const when N < 32 -> element(N + 1, {?OPS32(push_const, 0)});
        box_local when N < 32 -> element(N + 1, {?OPS32(box_local, 0)});
        put_boxed when N < 32 -> element(N + 1, {?OPS32(put_boxed, 0)});
        get_env_boxed when N < 32 -> element(N + 1, {?OPS32(get_env_boxed, 0)});
        get_boxed when N < 8 -> element(N + 1, {?OPS8(get_boxed, 0)});
        get_env when N < 8 -> element(N + 1, {?OPS8(get_env, 0)});
        call when N < 8 -> element(N + 1, {?OPS8(call, 0)});
        call_method when N < 8 -> element(N + 1, {?OPS8(call_method, 0)});
        call_new when N < 8 -> element(N + 1, {?OPS8(call_new, 0)});
        array_from when N < 8 -> element(N + 1, {?OPS8(array_from, 0)});
        make_closure when N < 8 -> element(N + 1, {?OPS8(make_closure, 0)});
        jump when N < 128 -> element(N + 1, {?OPS64(jump, 0), ?OPS64(jump, 64)});
        jump_if_false when N < 128 -> element(N + 1, {?OPS64(jump_if_false, 0), ?OPS64(jump_if_false, 64)});
        jump_if_true when N < 64 -> element(N + 1, {?OPS64(jump_if_true, 0)});
        jump_if_false_or_pop when N < 64 -> element(N + 1, {?OPS64(jump_if_false_or_pop, 0)});
        jump_if_true_or_pop when N < 64 -> element(N + 1, {?OPS64(jump_if_true_or_pop, 0)});
        _ -> none
    end.

terms([X | Xs], Seen) ->
    {X1, Seen1} = term(X, Seen),
    {Xs1, Seen2} = terms(Xs, Seen1),
    {[X1 | Xs1], Seen2};
terms([], Seen) -> {[], Seen}.

term({?KEY_NAMED, Id, _} = K, Seen) when ?ID_IS_EXACT(Id) ->
    case Seen of
        #{Id := Known} -> {Known, Seen};
        _ -> {K, Seen#{Id => K}}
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
term(X, Seen) when ?IS_LONG(X) -> {detached(X), Seen};
term(X, Seen) when is_binary(X) ->
    case Seen of
        #{X := Known} -> {Known, Seen};
        _ -> {X, Seen#{X => X}}
    end;
term(X, Seen) when is_list(X) -> terms(X, Seen);
term(X, _) when is_float(X) -> throw(float);
term(X, Seen) -> {X, Seen}.

%% a piece of the source keeps all of it, and the vm takes each such piece for
%% one more source to free: with a few of a big one it goes through the whole
%% heap in every collection
detached(Text) ->
    case binary:referenced_byte_size(Text) > 2 * byte_size(Text) of
        true -> binary:copy(Text);
        false -> Text
    end.
