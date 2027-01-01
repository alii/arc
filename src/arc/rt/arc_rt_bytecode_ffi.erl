-module(arc_rt_bytecode_ffi).
-export([shared/1]).

-include("arc_rt_layout.hrl").

%% these are not on the heap
-define(IS_LONG(Text), (byte_size(Text) > 64)).
-define(IS_PLAIN(X), (is_integer(X) orelse is_atom(X))).

%% the template with each op, key and string that is in it more than once made
%% the one term. The compiler makes them apart, and a copy between processes
%% would set them apart again
shared(Template) ->
    case erlang:system_info(machine) of
        "BEAM" -> element(1, template(Template, #{}));
        %% atomvm looks through a map key by key, which costs more than it saves
        _ -> Template
    end.

%% Seen has each key under its id, each string under itself, as the op that pushes
%% it if there is one, and each op under a list of its parts that has a key's id
%% for the key
template(T, Seen) when tuple_size(T) =:= ?FUNCTEMPLATE_SIZE ->
    {Ops, Seen1} = ops(tuple_to_list(element(?FUNCTEMPLATE_BYTECODE, T)), Seen, []),
    {Children, Seen2} = lists:mapfoldl(fun template/2, Seen1,
                                       tuple_to_list(element(?FUNCTEMPLATE_FUNCTIONS, T))),
    {Name, Seen3} = name(element(?FUNCTEMPLATE_NAME, T), Seen2),
    {Lexical, Seen4} = alike(element(?FUNCTEMPLATE_LEXICAL, T), Seen3),
    Code = list_to_tuple(Ops),
    Functions = list_to_tuple(Children),
    %% one after the other with nothing between, the vm copies the tuple once
    T1 = setelement(?FUNCTEMPLATE_BYTECODE, T, Code),
    T2 = setelement(?FUNCTEMPLATE_FUNCTIONS, T1, Functions),
    T3 = setelement(?FUNCTEMPLATE_NAME, T2, Name),
    {setelement(?FUNCTEMPLATE_LEXICAL, T3, Lexical), Seen4}.

name({some, Text}, Seen) when ?IS_LONG(Text) -> {{some, detached(Text)}, Seen};
name(Name, Seen) -> alike(Name, Seen).

ops([Op | Ops], Seen, Done) when is_atom(Op) -> ops(Ops, Seen, [Op | Done]);
ops([{Tag, X} = Op | Ops], Seen, Done) when ?IS_PLAIN(X) ->
    case constant(Tag, X) of
        none ->
            {Op1, Seen1} = alike(Op, Seen),
            ops(Ops, Seen1, [Op1 | Done]);
        Constant -> ops(Ops, Seen, [Constant | Done])
    end;
ops([{Tag, {?KEY_NAMED, Id, _} = K} = Op | Ops], Seen, Done) ->
    {Op1, Seen1} = with_key([Tag | Id], Op, 2, K, Seen),
    ops(Ops, Seen1, [Op1 | Done]);
ops([{push_const, Text} = Op | Ops], Seen, Done) when is_binary(Text), not ?IS_LONG(Text) ->
    case Seen of
        #{Text := {push_const, _} = Known} -> ops(Ops, Seen, [Known | Done]);
        #{Text := Known} ->
            Op1 = {push_const, Known},
            ops(Ops, Seen#{Text := Op1}, [Op1 | Done]);
        _ -> ops(Ops, Seen#{Text => Op}, [Op | Done])
    end;
ops([{Tag, A, {?KEY_NAMED, Id, _} = K} = Op | Ops], Seen, Done) ->
    {Op1, Seen1} = with_key([Tag, A | Id], Op, 3, K, Seen),
    ops(Ops, Seen1, [Op1 | Done]);
ops([{Tag, {?KEY_NAMED, Id, _} = K, A} = Op | Ops], Seen, Done) ->
    {Op1, Seen1} = with_key([Tag, A | Id], Op, 2, K, Seen),
    ops(Ops, Seen1, [Op1 | Done]);
ops([{Tag, A, B, {?KEY_NAMED, Id, _} = K} = Op | Ops], Seen, Done) when ?IS_PLAIN(A), ?IS_PLAIN(B) ->
    {Op1, Seen1} = with_key([Tag, A, B | Id], Op, 4, K, Seen),
    ops(Ops, Seen1, [Op1 | Done]);
ops([{_, A, B} = Op | Ops], Seen, Done) when ?IS_PLAIN(A), ?IS_PLAIN(B) ->
    {Op1, Seen1} = alike(Op, Seen),
    ops(Ops, Seen1, [Op1 | Done]);
ops([{new_object_shaped = Tag, Ks, N} = Op | Ops], Seen, Done) ->
    As = [Tag | [?KEY_ID(K) || K <- Ks]],
    case Seen of
        #{As := Op} -> ops(Ops, Seen, [maps:get(As, Seen) | Done]);
        _ ->
            {Ks1, Seen1} = lists:mapfoldl(fun key/2, Seen, Ks),
            Op1 = {Tag, Ks1, N},
            ops(Ops, Seen1#{As => Op1}, [Op1 | Done])
    end;
ops([{keep_syntax, _} = Op | Ops], Seen, Done) -> ops(Ops, Seen, [Op | Done]);
%% most of these groups are empty
ops([{group_locals, From, Groups} | Ops], Seen, Done) ->
    {Groups1, Seen1} = lists:mapfoldl(fun alike/2, Seen, Groups),
    ops(Ops, Seen1, [{group_locals, From, Groups1} | Done]);
%% each is its function's own
ops([{make_lazy_closure, _, _} = Op | Ops], Seen, Done) -> ops(Ops, Seen, [Op | Done]);
ops([Op | Ops], Seen, Done) ->
    {Op1, Seen1} = parts(2, Op, Seen),
    ops(Ops, Seen1, [Op1 | Done]);
ops([], Seen, Done) -> {lists:reverse(Done), Seen}.

with_key(As, Op, At, {_, Id, _} = K, Seen) ->
    case Seen of
        #{As := Known} when element(At, Known) =:= K -> {Known, Seen};
        #{Id := Known} ->
            %% two long names can have the one id
            Op1 = case Known of K -> setelement(At, Op, Known); _ -> Op end,
            {Op1, Seen#{As => Op1}};
        _ -> {Op, Seen#{Id => K, As => Op}}
    end.

key({?KEY_NAMED, Id, _} = K, Seen) ->
    case Seen of
        #{Id := Known} when Known =:= K -> {Known, Seen};
        #{Id := _} -> {K, Seen};
        _ -> {K, Seen#{Id => K}}
    end;
key(K, Seen) -> {K, Seen}.

%% for what has no floats in it, as not every vm tells 0.0 from -0.0 as a key
alike(X, Seen) when is_atom(X) -> {X, Seen};
alike(X, Seen) ->
    case Seen of
        #{X := Known} -> {Known, Seen};
        _ -> {X, Seen#{X => X}}
    end.

%% ops of these kinds mostly differ from all others, but their parts do not
parts(At, Op, Seen) when At =< tuple_size(Op) ->
    case element(At, Op) of
        Text when is_binary(Text), ?IS_LONG(Text) ->
            parts(At + 1, setelement(At, Op, detached(Text)), Seen);
        Text when is_binary(Text) ->
            case Seen of
                #{Text := {push_const, Known}} -> parts(At + 1, setelement(At, Op, Known), Seen);
                #{Text := Known} -> parts(At + 1, setelement(At, Op, Known), Seen);
                _ -> parts(At + 1, Op, Seen#{Text => Text})
            end;
        {?KEY_NAMED, _, _} = K ->
            {K1, Seen1} = key(K, Seen),
            parts(At + 1, setelement(At, Op, K1), Seen1);
        _ -> parts(At + 1, Op, Seen)
    end;
parts(_, Op, Seen) -> {Op, Seen}.

%% most ops with one small part are constants of this module, which are in
%% memory once however many processes and templates have them
-define(ROW(Tag),
        {{Tag, 0}, {Tag, 1}, {Tag, 2}, {Tag, 3}, {Tag, 4}, {Tag, 5}, {Tag, 6}, {Tag, 7},
         {Tag, 8}, {Tag, 9}, {Tag, 10}, {Tag, 11}, {Tag, 12}, {Tag, 13}, {Tag, 14}, {Tag, 15},
         {Tag, 16}, {Tag, 17}, {Tag, 18}, {Tag, 19}, {Tag, 20}, {Tag, 21}, {Tag, 22}, {Tag, 23},
         {Tag, 24}, {Tag, 25}, {Tag, 26}, {Tag, 27}, {Tag, 28}, {Tag, 29}, {Tag, 30}, {Tag, 31}}).

constant(Tag, N) when is_integer(N), N >= 0, N < 32 ->
    case Tag of
        get_local -> element(N + 1, ?ROW(get_local));
        put_local -> element(N + 1, ?ROW(put_local));
        box_local -> element(N + 1, ?ROW(box_local));
        get_boxed -> element(N + 1, ?ROW(get_boxed));
        put_boxed -> element(N + 1, ?ROW(put_boxed));
        get_env -> element(N + 1, ?ROW(get_env));
        get_env_boxed -> element(N + 1, ?ROW(get_env_boxed));
        put_env_boxed -> element(N + 1, ?ROW(put_env_boxed));
        push_const -> element(N + 1, ?ROW(push_const));
        array_from -> element(N + 1, ?ROW(array_from));
        make_closure -> element(N + 1, ?ROW(make_closure));
        call -> element(N + 1, ?ROW(call));
        call_method -> element(N + 1, ?ROW(call_method));
        call_new -> element(N + 1, ?ROW(call_new));
        jump -> element(N + 1, ?ROW(jump));
        jump_if_false -> element(N + 1, ?ROW(jump_if_false));
        jump_if_true -> element(N + 1, ?ROW(jump_if_true));
        _ -> none
    end;
constant(push_const, undefined) -> {push_const, undefined};
constant(push_const, null) -> {push_const, null};
constant(push_const, true) -> {push_const, true};
constant(push_const, false) -> {push_const, false};
constant(push_const, js_tdz) -> {push_const, js_tdz};
constant(bin_op, add) -> {bin_op, add};
constant(bin_op, strict_eq) -> {bin_op, strict_eq};
constant(bin_op, strict_not_eq) -> {bin_op, strict_not_eq};
constant(_, _) -> none.

%% a piece of the source keeps all of it, and the vm takes each such piece for
%% one more source to free: with a few of a big one it goes through the whole
%% heap in every collection
detached(Text) ->
    case binary:referenced_byte_size(Text) > 2 * byte_size(Text) of
        true -> binary:copy(Text);
        false -> Text
    end.
