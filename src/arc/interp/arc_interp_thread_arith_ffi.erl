%% threaded code for arithmetic, comparisons and the branches on them
-module(arc_interp_thread_arith_ffi).
-export([binop/6, fuses_put/1, binop_put/6, append/5, compare/7, step/6, step_compare/8,
         of_type/4, branch/2, branch_local/4, switch_on/2, unary/3]).

-include("arc_interp_thread.hrl").

-compile({inline, [calculated/4]}).

%% an integer in these bounds is a small, so arithmetic on it needs no more tests
-define(WITHIN(N, Bits),
        (is_integer(N) andalso (N) >= -(1 bsl (Bits)) andalso (N) < 1 bsl (Bits))).
%% what the quick paths take, and the rest is left to the general ones. Two of
%% these add up to a safe integer, or on atomvm to one that needs no box
-ifdef(ATOMVM).
-define(USUAL_BITS, 26).
-define(INT32_BITS, 26).
-else.
-define(USUAL_BITS, 52).
-define(INT32_BITS, 31).
-endif.
-define(USUAL(N), ?WITHIN(N, ?USUAL_BITS)).
-define(USUAL_NUMBER(N), (?USUAL(N) orelse is_float(N))).
-define(INTS, (is_integer(X) andalso X > -(1 bsl ?USUAL_BITS) andalso X < 1 bsl ?USUAL_BITS
               andalso ?USUAL(Y))).
-define(INT32S, (?WITHIN(X, ?INT32_BITS) andalso ?WITHIN(Y, ?INT32_BITS))).
%% for the general paths, which take every one there is
-define(HALVES, (?WITHIN(X, 52) andalso ?WITHIN(Y, 52))).
%% integers or objects, which are === when they are one term
-define(ONE_TERM_EACH, (is_integer(X) andalso is_integer(Y))).
%% a zero product may be -0
-define(FACTORS, (?WITHIN(X, 26) andalso ?WITHIN(Y, 26) andalso X * Y =/= 0)).
%% §7.1.6 toint32 of an integer
-define(INT32(N), ((((N) + 16#80000000) band 16#FFFFFFFF) - 16#80000000)).

%% X op Y onto the stack. The operands are the top two of the stack, or the top
%% and a constant or local, or a local and a constant or local
-define(BINOP(Op, Guard, Expr, General), ?BINOP(Op, Guard, Expr, General, ?RD(I), ?RD(J))).
-define(BINOP(Op, Guard, Expr, General, LocalI, LocalJ),
binop(Op, stack, _, _, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        [X | St1] = St,
        Y = T,
        if Guard -> ?GO(N, Expr, St1);
           true -> General(X, St1, ?ENV, N, Pc, Y, Op)
        end
    end;
binop(Op, const, Y, _, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        X = T,
        if Guard -> ?GO(N, Expr, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end;
binop(Op, local, J, _, N, Pc) when ?IS_OP(N), ?IS_PLACE(J) ->
    ?FN ->
        X = T,
        Y = LocalJ,
        if Guard -> ?GO(N, Expr, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end;
binop(Op, local_local, {I, J}, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?PUSHING(S, begin
        X = LocalI,
        Y = LocalJ,
        if Guard -> ?GO(N, Expr, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end);
binop(Op, local_const, {I, Y}, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I) ->
    ?PUSHING(S, begin
        X = LocalI,
        if Guard -> ?GO(N, Expr, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end)).

%% a constant known to be a small integer
-define(BINOP_INT(Op, Known, Guard, Expr, General),
binop(Op, const, Y, _, N, Pc) when ?IS_OP(N), Known ->
    ?FN ->
        X = T,
        if Guard -> ?GO(N, Expr, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end;
binop(Op, local_const, {I, Y}, S, N, Pc) when ?IS_OP(N), Known, ?IS_PLACE(I) ->
    ?BY_REGISTER(I, Here, ?PUSHING(S, begin
        X = ?RD(Here),
        if Guard -> ?GO(N, Expr, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end))).

%% a constant that is the one ASCII character Code. A look at X's only byte costs less
%% than a comparison of two binaries
-define(BINOP_BYTE(Op, Expr, General),
binop(Op, const, <<Code>> = Y, _, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        case T of
            <<Byte>> -> ?GO(N, Expr, St);
            X -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end;
binop(Op, local_const, {I, <<Code>> = Y}, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I) ->
    ?PUSHING(S, begin
        case ?RD(I) of
            <<Byte>> -> ?GO(N, Expr, St);
            X -> General(X, St, ?ENV, N, Pc, Y, Op)
        end
    end)).

?BINOP_INT(add, ?WITHIN(Y, 31), ?USUAL(X), X + Y, add);
?BINOP_INT(sub, ?WITHIN(Y, 31), ?USUAL(X), X - Y, sub);
?BINOP_INT(mul, ?WITHIN(Y, 20) andalso Y > 0, ?WITHIN(X, ?INT32_BITS), X * Y, mul);
?BINOP_INT(mod, ?WITHIN(Y, 31) andalso Y > 0, ?USUAL(X) andalso X >= 0, X rem Y, general);
?BINOP_INT(bit_and, ?WITHIN(Y, 31) andalso Y >= 0, ?USUAL(X), X band Y, bits);
?BINOP_INT(shift_right, ?WITHIN(Y, 5) andalso Y >= 0, ?WITHIN(X, ?INT32_BITS), X bsr Y, bits);
?BINOP_INT(shift_left, ?WITHIN(Y, 4) andalso Y >= 0, ?WITHIN(X, ?INT32_BITS), ?INT32(X bsl Y),
           bits);
?BINOP_BYTE(less, Byte < Code, general);
?BINOP_BYTE(less_eq, Byte =< Code, general);
?BINOP_BYTE(greater, Byte > Code, general);
?BINOP_BYTE(greater_eq, Byte >= Code, general);
?BINOP_BYTE(strict_eq, Byte =:= Code, equal);
?BINOP_BYTE(strict_not_eq, Byte =/= Code, unequal);
?BINOP(add, ?INTS, X + Y, add, ?RD_AT_ONCE(I), ?RD_AT_ONCE(J));
?BINOP(sub, ?INTS, X - Y, sub, ?RD_AT_ONCE(I), ?RD_AT_ONCE(J));
?BINOP(mul, ?FACTORS, X * Y, mul, ?RD_AT_ONCE(I), ?RD_AT_ONCE(J));
?BINOP('div', ?INTS andalso X > 0 andalso Y > 0 andalso X rem Y =:= 0, X div Y, divide);
?BINOP(mod, ?INTS andalso X >= 0 andalso Y > 0, X rem Y, general);
?BINOP(bit_and, ?INT32S, X band Y, bits);
?BINOP(bit_or, ?INT32S, X bor Y, bits);
?BINOP(bit_xor, ?INT32S, X bxor Y, bits);
%% drops the bits that would leave, so this is never a bignum
?BINOP(shift_left, ?INTS,
       ?INT32((X band (16#FFFFFFFF bsr (Y band 31))) bsl (Y band 31)), bits);
?BINOP(shift_right, ?INT32S, X bsr (Y band 31), bits);
?BINOP(shift_right_unsigned, ?INTS, (X band 16#FFFFFFFF) bsr (Y band 31), bits);
?BINOP(less, (?USUAL_NUMBER(X) andalso ?USUAL_NUMBER(Y)), X < Y, general);
?BINOP(less_eq, (?USUAL_NUMBER(X) andalso ?USUAL_NUMBER(Y)), X =< Y, general);
?BINOP(greater, (?USUAL_NUMBER(X) andalso ?USUAL_NUMBER(Y)), X > Y, general);
?BINOP(greater_eq, (?USUAL_NUMBER(X) andalso ?USUAL_NUMBER(Y)), X >= Y, general);
?BINOP(strict_eq, ?ONE_TERM_EACH, X =:= Y, equal);
?BINOP(strict_not_eq, ?ONE_TERM_EACH, X =/= Y, unequal);
?BINOP(loose_eq, ?INTS, X =:= Y, equal);
?BINOP(loose_not_eq, ?INTS, X =/= Y, unequal);
binop(Op, stack, _, _, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        [X | St1] = St,
        general(X, St1, ?ENV, N, Pc, T, Op)
    end;
binop(Op, const, Y, _, N, Pc) when ?IS_OP(N) -> ?FN -> general(T, St, ?ENV, N, Pc, Y, Op) end;
binop(Op, local, J, _, N, Pc) when ?IS_OP(N) -> ?FN -> general(T, St, ?ENV, N, Pc, ?RD(J), Op) end;
binop(Op, local_local, {I, J}, S, N, Pc) when ?IS_OP(N) ->
    ?PUSHING(S, general(?RD(I), St, ?ENV, N, Pc, ?RD(J), Op));
binop(Op, local_const, {I, Y}, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I) ->
    ?PUSHING(S, general(?RD(I), St, ?ENV, N, Pc, Y, Op)).

%% float ops raise badarith past 1.8e308, which the general path turns into infinity
-define(FLOATS(Name, Expr),
Name(X, St, ?ENV, N, Pc, Y, Op) when is_float(X) ->
    if is_float(Y) ->
           try Expr of
               V -> ?GO(N, V, St)
           catch
               error:badarith -> general(X, St, ?ENV, N, Pc, Y, Op)
           end;
       ?IS_INT(Y) -> Name(X, St, ?ENV, N, Pc, float(Y), Op);
       true -> general(X, St, ?ENV, N, Pc, Y, Op)
    end;
Name(X, St, ?ENV, N, Pc, Y, Op) when ?IS_INT(X), is_float(Y) ->
    Name(float(X), St, ?ENV, N, Pc, Y, Op)).

%% goes on with V, which an op has made and which may be long. No cell changes
-define(JOINED_GO(N, V, St),
        N(V, St, F, L, arc_rt_store_ffi:with_joined(A, V), ?NEAR, C, ?RS)).

?FLOATS(add, X + Y);
add(X, St, ?ENV, N, _, Y, _) when is_binary(X), is_binary(Y) ->
    V = ?JOINED(X, Y),
    if byte_size(V) < ?LONG_TEXT; ?UNWEIGHED(A, V) -> ?GO(N, V, St);
        true -> weighing(V, St, ?ENV, N)
    end;
add(X, St, ?ENV, N, _, Y, _) when is_binary(X), ?IS_INT(Y) ->
    Digits = ?DIGITS(Y),
    V = ?JOINED(X, Digits),
    if byte_size(V) < ?LONG_TEXT; ?UNWEIGHED(A, V) -> ?GO(N, V, St);
        true -> weighing(V, St, ?ENV, N)
    end;
add(X, St, ?ENV, N, Pc, Y, Op) -> general(X, St, ?ENV, N, Pc, Y, Op).

%% one text in ?WEIGHED_ONE_IN, which stands for the others too
weighing(V, St, ?ENV, N) ->
    N(V, St, F, L, arc_rt_store_ffi:with_joined(A, V, ?WEIGHED_ONE_IN), ?NEAR, C, ?RS).
weighing_put(X, St, ?ENV, N, V, D) ->
    written(X, St, F, L, arc_rt_store_ffi:with_joined(A, V, ?WEIGHED_ONE_IN), ?NEAR, C, ?RS, N,
            V, D).

?FLOATS(sub, X - Y);
sub(X, St, ?ENV, N, Pc, Y, Op) -> general(X, St, ?ENV, N, Pc, Y, Op).

?FLOATS(mul, X * Y);
mul(X, St, ?ENV, N, Pc, Y, Op) -> general(X, St, ?ENV, N, Pc, Y, Op).

?FLOATS(divide, X / Y);
divide(X, St, ?ENV, N, Pc, Y, Op) -> general(X, St, ?ENV, N, Pc, Y, Op).

%% the pairs that == and === agree on
-define(ALIKE(Same, Different, Otherwise),
        case X of
            _ when ?IS_HANDLE(X) ->
                if X =:= Y -> Same;
                   ?IS_HANDLE(Y); ?IS_NULLISH(Y) -> Different;
                   true -> Otherwise
                end;
            _ when is_binary(X), is_binary(Y) ->
                if X =:= Y -> Same;
                   true -> Different
                end;
            _ when is_float(X), (is_float(Y) orelse ?IS_INT(Y)); ?IS_INT(X), is_float(Y) ->
                if X == Y -> Same;
                   true -> Different
                end;
            _ when ?IS_NULLISH(Y), (is_binary(X) orelse ?IS_NUM(X)) -> Different;
            _ -> Otherwise
        end).

equal(X, St, ?ENV, N, Pc, Y, Op) ->
    ?ALIKE(?GO(N, true, St), ?GO(N, false, St), general(X, St, ?ENV, N, Pc, Y, Op)).

unequal(X, St, ?ENV, N, Pc, Y, Op) ->
    ?ALIKE(?GO(N, false, St), ?GO(N, true, St), general(X, St, ?ENV, N, Pc, Y, Op)).

bits(X, St, ?ENV, N, _, Y, Op) when ?HALVES ->
    case Op of
        bit_and -> ?GO(N, ?INT32(X band Y), St);
        bit_or -> ?GO(N, ?INT32(X bor Y), St);
        bit_xor -> ?GO(N, ?INT32(X bxor Y), St);
        shift_left ->
            ?GO(N, ?INT32((X band (16#FFFFFFFF bsr (Y band 31))) bsl (Y band 31)), St);
        shift_right -> ?GO(N, ?INT32(X) bsr (Y band 31), St);
        shift_right_unsigned -> ?GO(N, (X band 16#FFFFFFFF) bsr (Y band 31), St)
    end;
%% a fraction has the bits of its whole part
bits(X, St, ?ENV, N, Pc, Y, Op) when is_float(X) ->
    case ?WHOLE_PART(X) of
        Whole when ?WITHIN(Whole, 52) -> bits(Whole, St, ?ENV, N, Pc, Y, Op);
        _ -> general(X, St, ?ENV, N, Pc, Y, Op)
    end;
bits(X, St, ?ENV, N, Pc, Y, Op) when is_float(Y) ->
    case ?WHOLE_PART(Y) of
        Whole when ?WITHIN(Whole, 52) -> bits(X, St, ?ENV, N, Pc, Whole, Op);
        _ -> general(X, St, ?ENV, N, Pc, Y, Op)
    end;
bits(X, St, ?ENV, N, Pc, Y, Op) -> general(X, St, ?ENV, N, Pc, Y, Op).

general(X, St, ?ENV, N, _, Y, mul)
  when ?IS_INT(X), ?IS_INT(Y), ?SAFE(X * Y), X * Y =/= 0 ->
    ?GO(N, X * Y, St);
general(X, St, ?ENV, N, Pc, Y, Op) ->
    V = case Op of
        instance_of ->
            arc_interp_ffi:instance_of(A, X, Y);
        in -> arc_rt_has_ffi:has_property(A, X, Y);
        _ -> calculated(A, Op, X, Y)
    end,
    case V of
        miss when X =:= js_tdz; Y =:= js_tdz -> ?CORE:tdz(X, St, ?ENV, Pc);
        miss -> ?CORE:via({bin_op, Op}, [Y, X | St], ?ENV, N, Pc, c);
        _ when ?IS_LONG_STR(V) ->
            ?JOINED_GO(N, V, St);
        _ -> ?GO(N, V, St)
    end.

%% what Op gives without running code, or miss
calculated(A, Op, X, Y) ->
    case arc_rt_ops_ffi:binop(Op, X, Y) of
        miss -> arc_rt_to_primitive_ffi:on_dates(A, Op, X, Y);
        V -> V
    end.

%% the ops worth a closure that also stores the result
fuses_put(Op) ->
    Op =:= add orelse Op =:= sub orelse Op =:= mul orelse Op =:= bit_and
        orelse Op =:= bit_or orelse Op =:= bit_xor.

%% X op Y into local D, leaving nothing in T
-define(BINOP_PUT(Op, Guard, Expr, General),
binop_put(Op, stack, _, D, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        [X | St1] = St,
        Y = T,
        if Guard -> V = Expr, ?WR(D, V, N, T, St1);
           true -> General(X, St1, ?ENV, N, Pc, Y, Op, D)
        end
    end;
binop_put(Op, const, Y, D, N, Pc) when ?IS_OP(N), ?IS_PLACE(D) ->
    ?FN ->
        X = T,
        if Guard -> V = Expr, ?WR(D, V, N, T, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op, D)
        end
    end;
binop_put(Op, local, J, D, N, Pc) when ?IS_OP(N), ?IS_PLACE(D), ?IS_PLACE(J) ->
    ?FN ->
        X = T,
        Y = ?RD(J),
        if Guard -> V = Expr, ?WR(D, V, N, T, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op, D)
        end
    end;
binop_put(Op, local_local, {I, J}, D, N, Pc) when ?IS_OP(N), ?IS_PLACE(D), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?FN ->
        X = ?RD(I),
        Y = ?RD(J),
        if Guard -> V = Expr, ?WR(D, V, N, T, St);
           true -> General(X, St, ?ENV, N, Pc, Y, Op, D)
        end
    end).

binop_put(add, stack, _, D, N, Pc) when ?IS_OP(N), D < 0 ->
    ?BY_REGISTER(D, Here, ?OP(begin
        [X | St1] = St,
        Y = T,
        if ?INTS -> V = X + Y, ?WR(Here, V, N, T, St1);
           true -> add_put(X, St1, ?ENV, N, Pc, Y, add, Here)
        end
    end));
?BINOP_PUT(add, ?INTS, X + Y, add_put);
?BINOP_PUT(sub, ?INTS, X - Y, sub_put);
?BINOP_PUT(mul, ?FACTORS, X * Y, mul_put);
?BINOP_PUT(bit_and, ?INT32S, X band Y, bits_put);
?BINOP_PUT(bit_or, ?INT32S, X bor Y, bits_put);
?BINOP_PUT(bit_xor, ?INT32S, X bxor Y, bits_put).

%% the local at I with the constant text Y after it into local D. Y is often a single
%% byte, which takes no call to write
-define(APPEND(I, Y, D, N, Pc, Joined),
        ?FN ->
            X = ?RD(I),
            if is_binary(X) ->
                   V = Joined,
                   if byte_size(V) < ?LONG_TEXT; ?UNWEIGHED(A, V) -> ?WR(D, V, N, T, St);
                       true -> weighing_put(T, St, ?ENV, N, V, D)
                   end;
               true -> add_put(X, St, ?ENV, N, Pc, Y, add, D)
            end
        end).
-define(WITH_BYTE(X, Byte),
        (case byte_size(X) of
             Size when Size < 64 -> <<X:Size/binary, Byte>>;
             _ -> <<X/binary, Byte>>
         end)).
append(D, <<Byte>> = Y, D, N, Pc) when ?IS_OP(N) ->
    ?BY_REGISTER(D, Here, ?APPEND(Here, Y, Here, N, Pc, ?WITH_BYTE(X, Byte)));
append(D, Y, D, N, Pc) when ?IS_OP(N), is_binary(Y) ->
    ?BY_REGISTER(D, Here, ?APPEND(Here, Y, Here, N, Pc, ?JOINED(X, Y)));
append(I, Y, D, N, Pc) when ?IS_OP(N), ?IS_PLACE(I), ?IS_PLACE(D), is_binary(Y) ->
    ?APPEND(I, Y, D, N, Pc, ?JOINED(X, Y)).

-define(FLOATS_PUT(Name, Expr),
Name(X, St, ?ENV, N, Pc, Y, Op, D) when is_float(X) ->
    if is_float(Y) ->
           try Expr of
               V -> ?WR(D, V, N, X, St)
           catch
               error:badarith -> general_put(X, St, ?ENV, N, Pc, Y, Op, D)
           end;
       ?IS_INT(Y) -> Name(X, St, ?ENV, N, Pc, float(Y), Op, D);
       true -> general_put(X, St, ?ENV, N, Pc, Y, Op, D)
    end;
Name(X, St, ?ENV, N, Pc, Y, Op, D) when ?IS_INT(X), is_float(Y) ->
    Name(float(X), St, ?ENV, N, Pc, Y, Op, D)).

?FLOATS_PUT(add_put, X + Y);
add_put(X, St, ?ENV, N, _, Y, _, D) when is_binary(X), is_binary(Y) ->
    V = ?JOINED(X, Y),
    if byte_size(V) < ?LONG_TEXT; ?UNWEIGHED(A, V) -> ?WR(D, V, N, X, St);
        true -> weighing_put(X, St, ?ENV, N, V, D)
    end;
add_put(X, St, ?ENV, N, Pc, Y, Op, D) -> general_put(X, St, ?ENV, N, Pc, Y, Op, D).

written(X, St, ?ENV, N, V, D) -> ?WR(D, V, N, X, St).

?FLOATS_PUT(sub_put, X - Y);
sub_put(X, St, ?ENV, N, Pc, Y, Op, D) -> general_put(X, St, ?ENV, N, Pc, Y, Op, D).

?FLOATS_PUT(mul_put, X * Y);
mul_put(X, St, ?ENV, N, Pc, Y, Op, D) -> general_put(X, St, ?ENV, N, Pc, Y, Op, D).

bits_put(X, St, ?ENV, N, _, Y, Op, D) when ?HALVES ->
    V = case Op of
        bit_and -> ?INT32(X band Y);
        bit_or -> ?INT32(X bor Y);
        bit_xor -> ?INT32(X bxor Y)
    end,
    ?WR(D, V, N, X, St);
bits_put(X, St, ?ENV, N, Pc, Y, Op, D) when is_float(X) ->
    case ?WHOLE_PART(X) of
        Whole when ?WITHIN(Whole, 52) -> bits_put(Whole, St, ?ENV, N, Pc, Y, Op, D);
        _ -> general_put(X, St, ?ENV, N, Pc, Y, Op, D)
    end;
bits_put(X, St, ?ENV, N, Pc, Y, Op, D) when is_float(Y) ->
    case ?WHOLE_PART(Y) of
        Whole when ?WITHIN(Whole, 52) -> bits_put(X, St, ?ENV, N, Pc, Whole, Op, D);
        _ -> general_put(X, St, ?ENV, N, Pc, Y, Op, D)
    end;
bits_put(X, St, ?ENV, N, Pc, Y, Op, D) -> general_put(X, St, ?ENV, N, Pc, Y, Op, D).

general_put(X, St, ?ENV, N, _, Y, mul, D) when ?IS_INT(X), ?IS_INT(Y), ?SAFE(X * Y), X * Y =/= 0 ->
    V = X * Y,
    ?WR(D, V, N, X, St);
general_put(X, St, ?ENV, N, Pc, Y, Op, D) ->
    case calculated(A, Op, X, Y) of
        miss when X =:= js_tdz; Y =:= js_tdz -> ?CORE:tdz(X, St, ?ENV, Pc);
        miss -> ?CORE:via({bin_op, Op}, [Y, X | St], ?ENV, ?CORE:store_top(D, N), Pc, c);
        V when ?IS_LONG_STR(V) ->
            written(X, St, F, L, arc_rt_store_ffi:with_joined(A, V), ?NEAR, C, ?RS, N, V, D);
        V -> ?WR(D, V, N, X, St)
    end.

%% goes to Yes when X op Y holds. The forms that read the stack leave nothing in
%% T, and the ones that only read locals leave T be
-define(COMPARE(Op, Test, ByteTest),
compare(Op, const, _, <<Code>> = Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN -> X = T, ?BYTE_ORDER(Op, ByteTest, St) end;
compare(Op, local_const, I, <<Code>> = Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_PLACE(I) ->
    ?FN -> X = ?RD(I), ?BYTE_ORDER(Op, ByteTest, St) end;
compare(Op, stack, _, _, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        [X | St1] = St,
        Y = T,
        ?DECIDE(Op, Test, St1)
    end;
compare(Op, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), ?WITHIN(Y, 52) ->
    ?FN ->
        X = T,
        ?DECIDE(Op, Test, St)
    end;
compare(Op, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        X = T,
        ?DECIDE(Op, Test, St)
    end;
compare(Op, local_local, I, J, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        X = ?RD(Here),
        Y = ?RD(J),
        ?DECIDE(Op, Test, St)
    end));
compare(Op, local_const, I, Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?WITHIN(Y, 52), ?IS_PLACE(I) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        X = ?RD(Here),
        ?DECIDE(Op, Test, St)
    end));
compare(Op, local_const, I, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), ?IS_PLACE(I) ->
    ?FN ->
        X = ?RD(I),
        ?DECIDE(Op, Test, St)
    end).

-define(DECIDE(Op, Test, Stack),
        if (?USUAL_NUMBER(X) andalso ?USUAL_NUMBER(Y)) ->
               if Test -> ?GO(Yes, T, Stack);
                  true -> ?GO(No, T, Stack)
               end;
           true -> compare_general(T, Stack, ?ENV, Yes, No, P, X, Y, Op)
        end).

%% Y is a constant that only equals itself
-define(IDENTICAL(Stack),
        if X =:= Y -> ?GO(Yes, T, Stack);
           X =:= js_tdz -> ?CORE:tdz(T, St, ?ENV, P);
           true -> ?GO(No, T, Stack)
        end).
-define(NULLISH(Stack),
        case X of
            undefined -> ?GO(Yes, T, Stack);
            null -> ?GO(Yes, T, Stack);
            js_tdz -> ?CORE:tdz(T, St, ?ENV, P);
            _ -> ?GO(No, T, Stack)
        end).
-define(SAME_INT(Op, Stack),
        if X =:= Y -> ?GO(Yes, T, Stack);
           ?USUAL(X) -> ?GO(No, T, Stack);
           true -> compare_general(T, Stack, ?ENV, Yes, No, P, X, Y, Op)
        end).
-define(SAME_TEXT_AS(Stack),
        if X =:= Y -> ?GO(Yes, T, Stack);
           is_binary(X) -> ?GO(No, T, Stack);
           true -> compare_general(T, Stack, ?ENV, Yes, No, P, X, Y, loose_eq)
        end).
-define(SAME(Op, Guard, Stack),
        if Guard ->
               if X =:= Y -> ?GO(Yes, T, Stack);
                  true -> ?GO(No, T, Stack)
               end;
           true -> compare_general(T, Stack, ?ENV, Yes, No, P, X, Y, Op)
        end).
%% Y is the one ASCII character Code
-define(SAME_BYTE(Stack, Otherwise),
        case X of
            <<Code>> -> ?GO(Yes, T, Stack);
            _ when is_binary(X) -> ?GO(No, T, Stack);
            js_tdz -> ?CORE:tdz(T, St, ?ENV, P);
            _ -> Otherwise
        end).
-define(BYTE_ORDER(Op, Test, Stack),
        case X of
            <<Byte>> when Test -> ?GO(Yes, T, Stack);
            <<_>> -> ?GO(No, T, Stack);
            _ -> compare_general(T, Stack, ?ENV, Yes, No, P, X, Y, Op)
        end).
%% those that are == only when they are one term
-define(ALIKE_TERMS, (?INTS orelse (?IS_HANDLE(X) andalso ?IS_HANDLE(Y)))).
-define(COMPARE_SAME(Op, Guard),
compare(Op, stack, _, _, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        [X | St1] = St,
        Y = T,
        ?SAME(Op, Guard, St1)
    end;
compare(Op, local_local, I, J, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?FN ->
        X = ?RD(I),
        Y = ?RD(J),
        ?SAME(Op, Guard, St)
    end).
-define(IS_WORD(Y), (?IS_NULLISH(Y) orelse is_boolean(Y))).

compare(strict_not_eq, Form, I, J, Yes, No, P) -> compare(strict_eq, Form, I, J, No, Yes, P);
compare(loose_not_eq, Form, I, J, Yes, No, P) -> compare(loose_eq, Form, I, J, No, Yes, P);
?COMPARE(less, X < Y, Byte < Code);
?COMPARE(less_eq, X =< Y, Byte =< Code);
?COMPARE(greater, X > Y, Byte > Code);
?COMPARE(greater_eq, X >= Y, Byte >= Code);
compare(strict_eq, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), ?IS_WORD(Y) ->
    ?FN -> X = T, ?IDENTICAL(St) end;
compare(strict_eq, local_const, I, Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_WORD(Y), ?IS_PLACE(I) ->
    ?BY_REGISTER(I, Here, ?OP(begin X = ?RD(Here), ?IDENTICAL(St) end));
compare(strict_eq, const, _, <<Code>>, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN -> X = T, ?SAME_BYTE(St, ?GO(No, T, St)) end;
compare(strict_eq, local_const, I, <<Code>>, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_PLACE(I) ->
    ?FN -> X = ?RD(I), ?SAME_BYTE(St, ?GO(No, T, St)) end;
compare(loose_eq, const, _, <<Code>> = Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        X = T,
        ?SAME_BYTE(St, compare_general(T, St, ?ENV, Yes, No, P, X, Y, loose_eq))
    end;
compare(loose_eq, local_const, I, <<Code>> = Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_PLACE(I) ->
    ?FN ->
        X = ?RD(I),
        ?SAME_BYTE(St, compare_general(T, St, ?ENV, Yes, No, P, X, Y, loose_eq))
    end;
compare(strict_eq, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), ?IS_STR(Y), ?IS_ONE_TERM(Y) ->
    ?FN -> X = T, ?IDENTICAL(St) end;
compare(strict_eq, local_const, I, Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_STR(Y), ?IS_ONE_TERM(Y), ?IS_PLACE(I) ->
    ?FN -> X = ?RD(I), ?IDENTICAL(St) end;
compare(loose_eq, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), is_binary(Y) ->
    ?FN -> X = T, ?SAME_TEXT_AS(St) end;
compare(loose_eq, local_const, I, Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), is_binary(Y), ?IS_PLACE(I) ->
    ?FN -> X = ?RD(I), ?SAME_TEXT_AS(St) end;
compare(loose_eq, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), ?IS_NULLISH(Y) ->
    ?FN -> X = T, ?NULLISH(St) end;
compare(loose_eq, local_const, I, Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?IS_NULLISH(Y), ?IS_PLACE(I) ->
    ?BY_REGISTER(I, Here, ?OP(begin X = ?RD(Here), ?NULLISH(St) end));
compare(Op, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), ?WITHIN(Y, 52) ->
    ?FN -> X = T, ?SAME_INT(Op, St) end;
compare(Op, local_const, I, Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?WITHIN(Y, 52), ?IS_PLACE(I) ->
    ?BY_REGISTER(I, Here, ?OP(begin X = ?RD(Here), ?SAME_INT(Op, St) end));
compare(Op, const, _, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN -> compare_general(T, St, ?ENV, Yes, No, P, T, Y, Op) end;
compare(Op, local_const, I, Y, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No), ?IS_PLACE(I) ->
    ?FN -> compare_general(T, St, ?ENV, Yes, No, P, ?RD(I), Y, Op) end;
?COMPARE_SAME(strict_eq, ?ONE_TERM_EACH);
?COMPARE_SAME(loose_eq, ?ALIKE_TERMS).

%% two words are === only when they are one, and so is a word and anything else
compare_general(T, St, ?ENV, Yes, No, _, X, Y, strict_eq)
  when X =/= js_tdz, Y =/= js_tdz, (?IS_WORD(X) orelse ?IS_WORD(Y)) ->
    if X =:= Y -> ?GO(Yes, T, St);
       true -> ?GO(No, T, St)
    end;
compare_general(T, St, ?ENV, Yes, No, _, X, Y, strict_eq)
  when is_binary(X), ?IS_NUM(Y); ?IS_NUM(X), is_binary(Y) ->
    ?GO(No, T, St);
compare_general(T, St, ?ENV, Yes, No, P, X, Y, Op) when Op =:= strict_eq; Op =:= loose_eq ->
    ?ALIKE(?GO(Yes, T, St), ?GO(No, T, St), decide(T, St, ?ENV, Yes, No, P, X, Y, Op));
compare_general(T, St, ?ENV, Yes, No, P, X, Y, Op) -> decide(T, St, ?ENV, Yes, No, P, X, Y, Op).

decide(T, St, ?ENV, Yes, No, P, X, Y, Op) ->
    case calculated(A, Op, X, Y) of
        true -> ?GO(Yes, T, St);
        false -> ?GO(No, T, St);
        miss when X =:= js_tdz; Y =:= js_tdz -> ?CORE:tdz(T, St, ?ENV, P);
        miss when P < 0 ->
            Decide = branch(?CORE:fill(Yes), ?CORE:fill(No)),
            ?CORE:via({bin_op, Op}, [Y, X, T | St], ?ENV, Decide, -P, c);
        miss -> ?CORE:via({bin_op, Op}, [Y, X | St], ?ENV, branch(Yes, No), P, c)
    end.

%% typeof T == Name, going to Yes or No with nothing in T. Pc is the typeof's
-define(OF_TYPE(Name, Test),
of_type(Name, Yes, No, _) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        if Test -> ?GO(Yes, T, St);
           true -> ?GO(No, T, St)
        end
    end).

?OF_TYPE(<<"string">>, ?IS_STR(T));
?OF_TYPE(<<"number">>, ?IS_JS_NUMBER(T));
?OF_TYPE(<<"undefined">>, T =:= undefined orelse T =:= js_tdz);
?OF_TYPE(<<"boolean">>, is_boolean(T));
?OF_TYPE(<<"symbol">>, element(1, T) =:= ?KEY_SYMBOL);
of_type(<<"function">> = Name, Yes, No, Pc) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        case T of
            H when ?IS_HANDLE(H) ->
                case arena_get(H, ?CELLS(A)) of
                    #s_closure{} -> ?GO(Yes, T, St);
                    {?SOBJECT_TAG, #bytecode_fn{}, _, _, _, _} -> ?GO(Yes, T, St);
                    Cell when ?IS_SHAPED(Cell) -> ?GO(No, T, St);
                    _ -> named_type(T, St, ?ENV, Yes, No, Pc, Name)
                end;
            _ -> ?GO(No, T, St)
        end
    end;
of_type(<<"object">> = Name, Yes, No, Pc) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        case T of
            H when ?IS_HANDLE(H) ->
                case arena_get(H, ?CELLS(A)) of
                    Cell when ?IS_SHAPED(Cell) -> ?GO(Yes, T, St);
                    {?SARRAY_TAG, _, _} -> ?GO(Yes, T, St);
                    {?SPROMISE_TAG, _, _, _} -> ?GO(Yes, T, St);
                    {?STYPEDARRAY_TAG, _, _, _, _, _} -> ?GO(Yes, T, St);
                    {?SBUFFER_TAG, _, _} -> ?GO(Yes, T, St);
                    _ -> named_type(T, St, ?ENV, Yes, No, Pc, Name)
                end;
            null -> ?GO(Yes, T, St);
            _ -> ?GO(No, T, St)
        end
    end;
of_type(Name, Yes, No, Pc) -> ?FN -> named_type(T, St, ?ENV, Yes, No, Pc, Name) end.

named_type(T, St, ?ENV, Yes, No, Pc, Name) ->
    case arc_interp_ffi:type_of(A, T) of
        Name -> ?GO(Yes, T, St);
        miss ->
            Compare = compare(strict_eq, const, none, Name, Yes, No, Pc + 1),
            ?CORE:via(type_of, [T | St], ?ENV, Compare, Pc, c);
        _ -> ?GO(No, T, St)
    end.

%% adds By to local I. post also pushes what it held
step(plain, I, By, _, N, P) when ?IS_OP(N), ?WITHIN(By, 1) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        X = ?RD(Here),
        if ?USUAL(X) -> V = X + By, ?WR(Here, V, N, T, St);
           true -> step_general(T, St, ?ENV, N, P, Here, By, X)
        end
    end));
step(post, I, By, S, N, Pc) when ?IS_OP(N), ?WITHIN(By, 1) ->
    ?BY_REGISTER(I, Here, ?PUSHING(S, begin
        X = ?RD(Here),
        if ?USUAL(X) -> V = X + By, ?WR(Here, V, N, X, St);
           true -> post_step_general(X, St, ?ENV, N, Pc, Here, By)
        end
    end)).

step_general(T, St, ?ENV, N, P, I, By, X) ->
    case arc_rt_ops_ffi:step(X, By) of
        miss ->
            Op = case By of 1 -> inc_local; -1 -> dec_local end,
            ?CORE:via_local(Op, I, T, St, ?ENV, N, P);
        V -> ?WR(I, V, N, T, St)
    end.

post_step_general(X, St, ?ENV, N, Pc, I, By) ->
    case arc_rt_ops_ffi:step(X, By) of
        miss -> ?CORE:via_flushed(undefined, St, ?ENV, N, Pc, c);
        V when is_float(X); element(1, X) =:= js_bigint -> ?WR(I, V, N, X, St);
        V -> Old = arc_rt_ops_ffi:numeric(X), ?WR(I, V, N, Old, St)
    end.

%% step then compare, the way a counting loop ends
-define(STEP_COMPARE(Op, Test),
step_compare(Op, const, I, By, Y, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?WITHIN(By, 1), ?WITHIN(Y, 52), ?IS_PLACE(I) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        Old = ?RD(Here),
        ?STEP_DECIDE(Op, const, Y, Test)
    end));
step_compare(Op, local, I, By, J, Yes, No, P)
  when ?IS_OP(Yes), ?IS_OP(No), ?WITHIN(By, 1), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        Old = ?RD(Here),
        Y = ?RD(J),
        ?STEP_DECIDE(Op, local, J, Test)
    end))).

-define(STEP_DECIDE(Op, Form, Right, Test),
        if ?USUAL(Old), ?USUAL(Y) ->
               X = Old + By,
               if Test -> ?WR(Here, X, Yes, T, St);
                  true -> ?WR(Here, X, No, T, St)
               end;
           true ->
               step_compare_general(T, St, ?ENV, Yes, No, P, Here, By, Old, Op, Form, Right)
        end).

?STEP_COMPARE(less, X < Y);
?STEP_COMPARE(less_eq, X =< Y);
?STEP_COMPARE(greater, X > Y);
?STEP_COMPARE(greater_eq, X >= Y);
step_compare(Op, const, I, By, Y, Yes, No, P) when ?IS_PLACE(I) ->
    step(plain, I, By, none, compare(Op, local_const, I, Y, Yes, No, P), P);
step_compare(Op, local, I, By, J, Yes, No, P) when ?IS_PLACE(I), ?IS_PLACE(J) ->
    step(plain, I, By, none, compare(Op, local_local, I, J, Yes, No, P), P).

step_compare_general(T, St, ?ENV, Yes, No, P, I, By, Old, Op, Form, Right) ->
    Compare = case Form of
        const -> compare(Op, local_const, I, Right, Yes, No, P);
        local -> compare(Op, local_local, I, Right, Yes, No, P)
    end,
    step_general(T, St, ?ENV, Compare, P, I, By, Old).

%% §7.1.2 toboolean, the usual values first
-define(TRUTHY(X, Other),
        case X of
            true -> ?GO(Yes, T, St);
            false -> ?GO(No, T, St);
            undefined -> ?GO(No, T, St);
            null -> ?GO(No, T, St);
            0 -> ?GO(No, T, St);
            _ when is_integer(X); is_float(X), X /= 0.0 -> ?GO(Yes, T, St);
            _ -> Other
        end).

%% T stays, for a target that wants it
branch(Yes, No) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN -> ?TRUTHY(T, branch_general(T, St, ?ENV, Yes, No, T)) end.

%% goes to the one of Targets that is for T. Texts are looked up by their size first, as
%% comparing two is the dear part
switch_on(Targets, No) ->
    {Texts, Others} = maps:fold(fun(Key, N, {Texts, Others}) ->
        case text(Key) of
            none -> {Texts, Others#{Key => N}};
            Text when is_binary(Text) ->
                Size = byte_size(Text),
                Alike = maps:get(Size, Texts, #{}),
                {Texts#{Size => Alike#{Text => N}}, Others}
        end
    end, {#{}, #{}}, Targets),
    switch_on(Texts, Others, No).

switch_on(Texts, Others, No) when ?IS_OP(No) ->
    fun(T, St, ?ENV) when is_binary(T) ->
           case Texts of
               #{byte_size(T) := #{T := N}} -> ?GO(N, T, St);
               _ -> ?GO(No, T, St)
           end;
       (T, St, ?ENV) ->
           case Others of
               #{T := N} -> ?GO(N, T, St);
               _ when is_float(T); is_tuple(T) -> switch_general(T, St, ?ENV, Texts, Others, No);
               _ -> ?GO(No, T, St)
           end
    end.

switch_general(T, St, ?ENV, Texts, Others, No) ->
    N = case text(T) of
        none when is_float(T), abs(T) =< ?MAX_SAFE_INT, trunc(T) == T ->
            maps:get(trunc(T), Others, No);
        none -> No;
        Text when is_binary(Text) ->
            case Texts of
                #{byte_size(Text) := #{Text := Target}} -> Target;
                _ -> No
            end
    end,
    ?GO(N, T, St).

text(V) when is_binary(V) -> V;
text({?STR_TAG, Text, _, _}) -> Text;
text(_) -> none.

branch_local(I, Yes, No, P) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        X = ?RD(Here),
        ?TRUTHY(X, case X of
                       js_tdz -> ?CORE:tdz(T, St, ?ENV, P);
                       _ -> branch_general(T, St, ?ENV, Yes, No, X)
                   end)
    end)).

branch_general(T, St, ?ENV, Yes, No, X) ->
    case arc_rt_val_ffi:to_boolean(X) of
        true -> ?GO(Yes, T, St);
        false -> ?GO(No, T, St)
    end.

unary(logical_not, N, _) when ?IS_OP(N) ->
    ?FN ->
        case T of
            true -> ?GO(N, false, St);
            false -> ?GO(N, true, St);
            _ -> ?GO(N, arc_rt_val_ffi:logical_not(T), St)
        end
    end;
unary(void, N, _) when ?IS_OP(N) -> ?FN -> ?GO(N, undefined, St) end;
unary(neg, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        if ?USUAL(T), T =/= 0; is_float(T), T /= 0.0 -> ?GO(N, -T, St);
           true -> unary_general(T, St, ?ENV, N, Pc, neg)
        end
    end;
unary(pos, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        if ?USUAL_NUMBER(T) -> ?GO(N, T, St);
           true -> unary_general(T, St, ?ENV, N, Pc, pos)
        end
    end;
unary(to_numeric, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        if ?USUAL_NUMBER(T) -> ?GO(N, T, St);
           true -> unary_general(T, St, ?ENV, N, Pc, to_numeric)
        end
    end;
unary(increment, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        if ?USUAL(T) -> ?GO(N, T + 1, St);
           true -> unary_general(T, St, ?ENV, N, Pc, increment)
        end
    end;
unary(decrement, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        if ?USUAL(T) -> ?GO(N, T - 1, St);
           true -> unary_general(T, St, ?ENV, N, Pc, decrement)
        end
    end;
unary(bit_not, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        if ?USUAL(T) -> ?GO(N, bnot ?INT32(T), St);
           is_float(T) -> bits(T, St, ?ENV, N, Pc, -1, bit_xor);
           true -> unary_general(T, St, ?ENV, N, Pc, bit_not)
        end
    end.

unary_general(T, St, ?ENV, N, Pc, Kind) ->
    V = case Kind of
        neg -> arc_rt_ops_ffi:neg(T);
        pos ->
            case arc_rt_ops_ffi:plus(T) of
                miss -> arc_rt_to_primitive_ffi:date_number(A, T);
                Number -> Number
            end;
        to_numeric -> arc_rt_ops_ffi:numeric(T);
        increment -> arc_rt_ops_ffi:step(T, 1);
        decrement -> arc_rt_ops_ffi:step(T, -1);
        bit_not -> arc_rt_ops_ffi:bitnot(T)
    end,
    case V of
        miss -> ?CORE:via({unary_op, Kind}, [T | St], ?ENV, N, Pc, c);
        _ -> ?GO(N, V, St)
    end.
