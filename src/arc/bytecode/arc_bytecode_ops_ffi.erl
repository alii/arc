%% a function's ops in a fifth of the memory: [Bytes | Literals], or compile_self for a
%% function that compiles on its first call. Bytes starts with how many ops there are and
%% where every sixteenth of them is, as hardly any is looked up on its own. An op is a byte
%% for its name and then its operands, where one that isn't a small number is a place in
%% Literals, which has each only once
-module(arc_bytecode_ops_ffi).
-export([pack/1, to_list/1, to_tuple/1, at/2, count/1, compiles_itself/1]).

-include("../rt/arc_rt_layout.hrl").

%% the names that have a number, by how many operands they take. number/1 has the same the
%% other way round. Any other op is a literal
-define(OPS_0,
        return, pop, dup, get_elem, pop_try, put_elem_pop, iterator_next, get_iterator,
        new_object, safepoint, iterator_close, require_object_coercible, throw,
        iterator_close_throw, type_of, make_method, new_reg_exp, to_string_val, swap,
        spread_start, spread_push, spread_end, object_spread, get_private_field_dyn,
        get_prototype_of, put_elem, define_private_field, spread_arguments, await, delete_elem,
        for_in_start, for_in_next, put_private_field_dyn, get_elem_keep,
        get_private_field_dyn_keep, ret, define_private_method, get_super_value, yield,
        setup_derived_class, define_field_computed, initial_yield, set_proto).
-define(OPS_1,
        get_local, push_const, put_local, get_env_boxed, call, jump, get_field, call_method,
        jump_if_false, get_env, get_field_keep, put_field_pop, jump_if_true, get_boxed,
        array_from, jump_if_false_or_pop, get_global, jump_if_true_or_pop, bin_op, unary_op,
        call_new, put_boxed, box_local, make_closure, define_field, jump_undefined_if_nullish,
        get_field_call, inc_local, put_env_boxed, put_field, jump_if_nullish,
        jump_if_not_nullish_or_pop, jump_if_not_nullish, array_from_items, define_method,
        create_rest_array, post_inc_local, typeof_global, put_local_check_init,
        call_method_spread, delete_field, gosub, post_dec_local, call_spread,
        call_constructor_spread, dec_local, create_arguments, call_constructor, object_rest_copy,
        put_boxed_check_init, get_env_boxed_once, get_boxed_once, array_of_constants).
-define(OPS_2,
        get_local_field, get_local_field_keep, bin_op_const, get_field_call1,
        get_local_field_call, make_lazy_closure, new_object_shaped, bin_op_local,
        get_elem_locals, push_try, bin_op_put, spread, unpack_array, get_elem_post_inc,
        apply_arguments, iterate_view, new_object_with, inc_local_jump, get_grouped, put_grouped,
        box_grouped, get_grouped_boxed, put_grouped_boxed, switch_on).
-define(OPS_MORE,
        {cmp_const_jump, 4}, {jump_if_local, 3}, {cmp_local_const_jump, 5},
        {bin_op_local_const, 3}, {bin_op_local_field, 3}, {cmp_jump, 3},
        {put_local_const_field, 3}, {put_local_local_field, 3}, {cmp_local_local_jump, 5},
        {bin_op_const_put, 3}, {bin_op_local_local, 3}, {bin_op_local_put, 3},
        {inc_local_cmp_local_jump, 6}, {inc_local_cmp_const_jump, 6},
        {bin_op_local_local_put, 4}, {define_accessor, 3}, {define_local_const_field, 3}).
-define(NO_OPERAND, 0).
-define(ONE_OPERAND, 64).
-define(TWO_OPERANDS, 128).
-define(MORE_OPERANDS, 192).
-define(ANY_OP, 255).

-define(HEADER, 4).
-define(STRIDE, 16).
-define(PLACES(Count), ((Count - 1) div ?STRIDE)).

-define(FIRST_LITERAL, 192).
-define(SHORT_LITERALS, 56).
-define(NUMBER, 248).
-define(LITERAL, 249).
-define(FAR_LITERAL, 250).

pack([compile_self, return]) -> compile_self;
pack(Ops) -> codes(Ops, 0, 0, [], [], {#{}, 0, []}).

%% Bytes, Places and the literals have the last one first
codes([Op | Ops], I, Size, Bytes, Places, Literals) ->
    Places1 = case I rem ?STRIDE of
        0 -> [Size | Places];
        _ -> Places
    end,
    case Op of
        _ when is_atom(Op) ->
            case number(Op) of
                Number when Number < ?ONE_OPERAND ->
                    codes(Ops, I + 1, Size + 1, [Number | Bytes], Places1, Literals);
                _ -> whole(Op, Ops, I, Size, Bytes, Places1, Literals)
            end;
        _ ->
            Number = number(element(1, Op)),
            case takes(Number) =:= tuple_size(Op) - 1 of
                true -> operands(1, Op, Ops, I, Size + 1, [Number | Bytes], Places1, Literals);
                false -> whole(Op, Ops, I, Size, Bytes, Places1, Literals)
            end
    end;
codes([], Count, Size, Bytes, Places, {_, _, Literals}) ->
    Wide = if Size < 65536 -> 2; true -> 4 end,
    Later = [<<Place:Wide/unit:8>> || Place <- lists:reverse(Places), Place > 0],
    [list_to_binary([<<Wide, Count:24>>, Later | lists:reverse(Bytes)])
     | list_to_tuple(lists:reverse(Literals))].

%% an op that is a literal
whole(Op, Ops, I, Size, Bytes, Places, Literals) ->
    {Place, Literals1} = added(Op, Literals),
    literal(Place, 1, {}, Ops, I, Size + 1, [?ANY_OP | Bytes], Places, Literals1).

takes(Number) when Number < ?ONE_OPERAND -> 0;
takes(Number) when Number < ?TWO_OPERANDS -> 1;
takes(Number) when Number < ?MORE_OPERANDS -> 2;
takes(?ANY_OP) -> none;
takes(Number) -> element(2, element(Number - ?MORE_OPERANDS + 1, {?OPS_MORE})).

%% the place of each name in the tuples above
number(return) -> 0; number(pop) -> 1; number(dup) -> 2; number(get_elem) -> 3;
number(pop_try) -> 4; number(put_elem_pop) -> 5; number(iterator_next) -> 6;
number(get_iterator) -> 7; number(new_object) -> 8; number(safepoint) -> 9;
number(iterator_close) -> 10; number(require_object_coercible) -> 11; number(throw) -> 12;
number(iterator_close_throw) -> 13; number(type_of) -> 14; number(make_method) -> 15;
number(new_reg_exp) -> 16; number(to_string_val) -> 17; number(swap) -> 18;
number(spread_start) -> 19; number(spread_push) -> 20; number(spread_end) -> 21;
number(object_spread) -> 22; number(get_private_field_dyn) -> 23; number(get_prototype_of) -> 24;
number(put_elem) -> 25; number(define_private_field) -> 26; number(spread_arguments) -> 27;
number(await) -> 28; number(delete_elem) -> 29; number(for_in_start) -> 30;
number(for_in_next) -> 31; number(put_private_field_dyn) -> 32; number(get_elem_keep) -> 33;
number(get_private_field_dyn_keep) -> 34; number(ret) -> 35; number(define_private_method) -> 36;
number(get_super_value) -> 37; number(yield) -> 38; number(setup_derived_class) -> 39;
number(define_field_computed) -> 40; number(initial_yield) -> 41; number(set_proto) -> 42;
number(get_local) -> 64; number(push_const) -> 65; number(put_local) -> 66;
number(get_env_boxed) -> 67; number(call) -> 68; number(jump) -> 69; number(get_field) -> 70;
number(call_method) -> 71; number(jump_if_false) -> 72; number(get_env) -> 73;
number(get_field_keep) -> 74; number(put_field_pop) -> 75; number(jump_if_true) -> 76;
number(get_boxed) -> 77; number(array_from) -> 78; number(jump_if_false_or_pop) -> 79;
number(get_global) -> 80; number(jump_if_true_or_pop) -> 81; number(bin_op) -> 82;
number(unary_op) -> 83; number(call_new) -> 84; number(put_boxed) -> 85; number(box_local) -> 86;
number(make_closure) -> 87; number(define_field) -> 88; number(jump_undefined_if_nullish) -> 89;
number(get_field_call) -> 90; number(inc_local) -> 91; number(put_env_boxed) -> 92;
number(put_field) -> 93; number(jump_if_nullish) -> 94; number(jump_if_not_nullish_or_pop) -> 95;
number(jump_if_not_nullish) -> 96; number(array_from_items) -> 97; number(define_method) -> 98;
number(create_rest_array) -> 99; number(post_inc_local) -> 100; number(typeof_global) -> 101;
number(put_local_check_init) -> 102; number(call_method_spread) -> 103;
number(delete_field) -> 104; number(gosub) -> 105; number(post_dec_local) -> 106;
number(call_spread) -> 107; number(call_constructor_spread) -> 108; number(dec_local) -> 109;
number(create_arguments) -> 110; number(call_constructor) -> 111; number(object_rest_copy) -> 112;
number(put_boxed_check_init) -> 113; number(get_env_boxed_once) -> 114;
number(get_boxed_once) -> 115; number(array_of_constants) -> 116; number(get_local_field) -> 128;
number(get_local_field_keep) -> 129; number(bin_op_const) -> 130; number(get_field_call1) -> 131;
number(get_local_field_call) -> 132; number(make_lazy_closure) -> 133;
number(new_object_shaped) -> 134; number(bin_op_local) -> 135; number(get_elem_locals) -> 136;
number(push_try) -> 137; number(bin_op_put) -> 138; number(spread) -> 139;
number(unpack_array) -> 140; number(get_elem_post_inc) -> 141; number(apply_arguments) -> 142;
number(iterate_view) -> 143; number(new_object_with) -> 144; number(inc_local_jump) -> 145;
number(get_grouped) -> 146; number(put_grouped) -> 147; number(box_grouped) -> 148;
number(get_grouped_boxed) -> 149; number(put_grouped_boxed) -> 150; number(switch_on) -> 151;
number(cmp_const_jump) -> 192; number(jump_if_local) -> 193; number(cmp_local_const_jump) -> 194;
number(bin_op_local_const) -> 195; number(bin_op_local_field) -> 196; number(cmp_jump) -> 197;
number(put_local_const_field) -> 198; number(put_local_local_field) -> 199;
number(cmp_local_local_jump) -> 200; number(bin_op_const_put) -> 201;
number(bin_op_local_local) -> 202; number(bin_op_local_put) -> 203;
number(inc_local_cmp_local_jump) -> 204; number(inc_local_cmp_const_jump) -> 205;
number(bin_op_local_local_put) -> 206; number(define_accessor) -> 207;
number(define_local_const_field) -> 208;
number(_) -> ?ANY_OP.

%% those of Op that come after the Kth element
operands(K, Op, Ops, I, Size, Bytes, Places, Literals) when K < tuple_size(Op) ->
    case element(K + 1, Op) of
        N when is_integer(N), N >= 0, N < ?FIRST_LITERAL ->
            operands(K + 1, Op, Ops, I, Size + 1, [N | Bytes], Places, Literals);
        N when is_integer(N), N >= 0, N < 65536 ->
            Bytes1 = [N band 255, N bsr 8, ?NUMBER | Bytes],
            operands(K + 1, Op, Ops, I, Size + 3, Bytes1, Places, Literals);
        X ->
            {Place, Literals1} =
                case is_binary(X) andalso element(1, Op) =:= make_lazy_closure of
                    %% no two functions have the same record
                    true -> added(X, Literals);
                    false -> known(X, Literals)
                end,
            literal(Place, K + 1, Op, Ops, I, Size, Bytes, Places, Literals1)
    end;
operands(_, _, Ops, I, Size, Bytes, Places, Literals) ->
    codes(Ops, I + 1, Size, Bytes, Places, Literals).

literal(Place, K, Op, Ops, I, Size, Bytes, Places, Literals) ->
    if
        Place < ?SHORT_LITERALS ->
            operands(K, Op, Ops, I, Size + 1, [?FIRST_LITERAL + Place | Bytes], Places, Literals);
        Place < 65536 ->
            Bytes1 = [Place band 255, Place bsr 8, ?LITERAL | Bytes],
            operands(K, Op, Ops, I, Size + 3, Bytes1, Places, Literals);
        true ->
            Bytes1 = [Place band 255, (Place bsr 8) band 255, Place bsr 16, ?FAR_LITERAL | Bytes],
            operands(K, Op, Ops, I, Size + 4, Bytes1, Places, Literals)
    end.

%% not every vm tells 0.0 from -0.0 as a key
known(X, Literals) when is_float(X) -> added(X, Literals);
%% a name or a string is quicker to find by the number that a name has than by its text
known({?KEY_NAMED, Id, _} = K, Literals) -> numbered(Id, K, Literals);
known(X, Literals) when is_binary(X), byte_size(X) =< 64 ->
    numbered(arc_bytecode_key_ffi:hash(X) * 2 + 1, X, Literals);
known(N, Literals) when is_integer(N) -> known([N], N, Literals);
known(X, Literals) when is_atom(X) -> known(common(X), X, Literals);
known(X, Literals) -> known(X, X, Literals).

%% a number for the atoms that come up most, since a map whose keys are all numbers is
%% also the quickest to add to. The others stand for themselves
common(undefined) -> -1;
common(true) -> -2;
common(false) -> -3;
common(null) -> -4;
common(js_tdz) -> -5;
common(strict_eq) -> -6;
common(strict_not_eq) -> -7;
common(loose_eq) -> -8;
common(loose_not_eq) -> -9;
common(less) -> -10;
common(greater) -> -11;
common(add) -> -12;
common(sub) -> -13;
common(mul) -> -14;
common(bit_and) -> -15;
common(bit_or) -> -16;
common(logical_not) -> -17;
common(Atom) -> Atom.

numbered(Id, X, Literals) when ?ID_IS_EXACT(Id) -> known(Id, X, Literals);
%% others may have the same number
numbered(Id, X, {Places, Count, Xs} = Literals) ->
    case Places of
        #{Id := {Place, X}} -> {Place, Literals};
        #{Id := _} -> added(X, Literals);
        _ -> {Count, {Places#{Id => {Count, X}}, Count + 1, [X | Xs]}}
    end.

known(Key, X, {Places, Count, Xs} = Literals) ->
    case Places of
        #{Key := Place} -> {Place, Literals};
        _ -> {Count, {Places#{Key => Count}, Count + 1, [X | Xs]}}
    end.

added(X, {Places, Count, Xs}) -> {Count, {Places, Count + 1, [X | Xs]}}.

compiles_itself(Ops) -> Ops =:= compile_self.

count(compile_self) -> 2;
count([<<_, Count:24, _/binary>> | _]) -> Count.

to_list(compile_self) -> [compile_self, return];
to_list([<<Wide, Count:24, _/binary>> = Bytes | Literals]) ->
    Start = ?HEADER + ?PLACES(Count) * Wide,
    <<_:Start/binary, Codes/binary>> = Bytes,
    lists:reverse(ops(Codes, Literals, Count, [])).

to_tuple(Ops) -> list_to_tuple(to_list(Ops)).

%% the op at Pc, counted from 1. While a function's code is built they are in a tuple
at(Pc, Ops) when is_tuple(Ops) -> element(Pc, Ops);
at(1, compile_self) -> compile_self;
at(2, compile_self) -> return;
at(Pc, [<<Wide, Count:24, _/binary>> = Bytes | Literals]) when Pc > 0, Pc =< Count ->
    Near = case (Pc - 1) div ?STRIDE of
        0 -> 0;
        I ->
            Skipped = ?HEADER + (I - 1) * Wide,
            <<_:Skipped/binary, Place:Wide/unit:8, _/binary>> = Bytes,
            Place
    end,
    Start = ?HEADER + ?PLACES(Count) * Wide + Near,
    <<_:Start/binary, Codes/binary>> = Bytes,
    hd(ops(Codes, Literals, (Pc - 1) rem ?STRIDE + 1, [])).

-define(SHORT(X), (if X < ?FIRST_LITERAL -> X; true -> element(X - ?FIRST_LITERAL + 1, Literals) end)).
-define(IS_SHORT(X), X < ?NUMBER).

%% the next Count ops, last first
ops(<<I, Rest/binary>>, Literals, Count, Ops) when Count > 0, I < ?ONE_OPERAND ->
    ops(Rest, Literals, Count - 1, [element(I + 1, {?OPS_0}) | Ops]);
ops(<<I, X, Rest/binary>>, Literals, Count, Ops)
  when Count > 0, I < ?TWO_OPERANDS, ?IS_SHORT(X) ->
    Op = {element(I - ?ONE_OPERAND + 1, {?OPS_1}), ?SHORT(X)},
    ops(Rest, Literals, Count - 1, [Op | Ops]);
ops(<<I, X, Y, Rest/binary>>, Literals, Count, Ops)
  when Count > 0, I >= ?TWO_OPERANDS, I < ?MORE_OPERANDS, ?IS_SHORT(X), ?IS_SHORT(Y) ->
    Op = {element(I - ?TWO_OPERANDS + 1, {?OPS_2}), ?SHORT(X), ?SHORT(Y)},
    ops(Rest, Literals, Count - 1, [Op | Ops]);
ops(<<I, Rest/binary>>, Literals, Count, Ops) when Count > 0 ->
    if
        I < ?TWO_OPERANDS ->
            operands(Rest, Literals, Count, Ops, 1, [element(I - ?ONE_OPERAND + 1, {?OPS_1})]);
        I < ?MORE_OPERANDS ->
            operands(Rest, Literals, Count, Ops, 2, [element(I - ?TWO_OPERANDS + 1, {?OPS_2})]);
        I =:= ?ANY_OP -> operands(Rest, Literals, Count, Ops, 1, []);
        true ->
            {Name, Arity} = element(I - ?MORE_OPERANDS + 1, {?OPS_MORE}),
            operands(Rest, Literals, Count, Ops, Arity, [Name])
    end;
ops(_, _, 0, Ops) -> Ops.

%% Left more, and then the op that Parts has the last one of first
operands(<<X, Rest/binary>>, Literals, Count, Ops, Left, Parts) when Left > 0, ?IS_SHORT(X) ->
    operands(Rest, Literals, Count, Ops, Left - 1, [?SHORT(X) | Parts]);
operands(<<?NUMBER, N:16, Rest/binary>>, Literals, Count, Ops, Left, Parts) when Left > 0 ->
    operands(Rest, Literals, Count, Ops, Left - 1, [N | Parts]);
operands(<<?LITERAL, I:16, Rest/binary>>, Literals, Count, Ops, Left, Parts) when Left > 0 ->
    operands(Rest, Literals, Count, Ops, Left - 1, [element(I + 1, Literals) | Parts]);
operands(<<?FAR_LITERAL, I:24, Rest/binary>>, Literals, Count, Ops, Left, Parts) when Left > 0 ->
    operands(Rest, Literals, Count, Ops, Left - 1, [element(I + 1, Literals) | Parts]);
operands(<<Rest/binary>>, Literals, Count, Ops, 0, Parts) ->
    Op = case Parts of
        [Whole] -> Whole;
        [X, Name] -> {Name, X};
        [Y, X, Name] -> {Name, X, Y};
        [Z, Y, X, Name] -> {Name, X, Y, Z};
        _ -> list_to_tuple(lists:reverse(Parts))
    end,
    ops(Rest, Literals, Count - 1, [Op | Ops]).
