%% threaded code that meets a proxy. Its traps run as calls of the code that does, and
%% then what §10.5 has to check goes before N
-module(arc_interp_thread_proxy_ffi).
-export([behind/2, get/24, put/26, call/22]).

-include("arc_interp_thread.hrl").

-define(OBJ, 'arc@rt@obj').

%% the target and the handler of Id, or none if that isn't a proxy
behind(A, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, ?CELLS(A)) of
        {?SOBJECT_TAG, {?PROXYOBJ_TAG, Target, Handler, false}, _, _, _, _} ->
            {Target, Handler};
        _ -> none
    end;
behind(_, _) -> none.

%% §10.5.8. Op with Operands on the stack is the general way to do it
get(Recv, St, ?ENV, N, Pc, K, Op, Operands, {Target, Handler}) ->
    case arc_rt_proxy_ffi:trap(A, Handler, ?GET_KEY) of
        none ->
            case read(A, Target, K) of
                miss -> ask_target(Recv, St, ?ENV, N, Pc, K, Op, Operands, Target);
                V -> ?GO(N, V, St)
            end;
        miss -> ?CORE:via(Op, Operands, ?ENV, N, Pc, c);
        Trap ->
            ?CALLS:call_at(Trap, [Target | St], ?ENV, after_get(N, Pc, K), Pc,
                           [Target, ?OBJ:object_key_value(K), Recv], Handler)
    end.

read(A, Target, {?KEY_INDEX, I}) -> arc_interp_prop_ffi:get_elem(A, Target, I);
read(A, Target, K) -> arc_interp_prop_ffi:get_field(A, Target, K).

ask_target(Recv, St, ?ENV, N, Pc, K, Op, Operands, Target) ->
    case behind(A, Target) of
        none ->
            case element(1, K) =/= ?KEY_INDEX
                 andalso arc_interp_prop_ffi:find_accessor(A, Target, K) of
                {accessor, {?SOME, Getter}, _} ->
                    ?CALLS:call_at(Getter, St, ?ENV, N, Pc, [], Recv);
                _ -> ?CORE:via(Op, Operands, ?ENV, N, Pc, c)
            end;
        Inner -> get(Recv, St, ?ENV, N, Pc, K, Op, Operands, Inner)
    end.

%% the target waits on the stack, where a collection finds it
after_get(N, Pc, K) ->
    fun(V, [Target | St], ?ENV) ->
        case arc_rt_proxy_ffi:hold(A, Target, K) of
            unclear ->
                Check = fun(A1) -> ?OBJ:check_proxy_get(A1, Target, K, V) end,
                checked(Check, St, ?ENV, N, Pc, V);
            _ -> ?GO(N, V, St)
        end
    end.

%% §10.5.9 of a proxy that is written to itself
put(V, St, ?ENV, N, Pc, Out, K, Recv, Op, Operands, {Target, Handler}) ->
    case arc_rt_proxy_ffi:trap(A, Handler, ?SET_KEY) of
        none ->
            case arc_rt_proxy_ffi:write(A, Target, Handler, K, V) of
                miss -> ?CORE:via(Op, Operands, ?ENV, N, Pc, Out);
                A1 -> ?GO(N, V, St, A1)
            end;
        miss -> ?CORE:via(Op, Operands, ?ENV, N, Pc, Out);
        Trap ->
            ?CALLS:call_at(Trap, [Target, V | St], ?ENV, after_set(N, Pc, K), Pc,
                           [Target, ?OBJ:object_key_value(K), V, Recv], Handler)
    end.

after_set(N, Pc, K) ->
    fun(Took, [Target, V | St], ?ENV) ->
        case arc_rt_val_ffi:to_boolean(Took) of
            true ->
                case arc_rt_proxy_ffi:hold(A, Target, K) of
                    unclear ->
                        Check = fun(A1) -> ?OBJ:check_proxy_set(A1, Target, K, V) end,
                        checked(Check, St, ?ENV, N, Pc, V);
                    _ -> ?GO(N, V, St)
                end;
            false when (F#frame.func)#func_template.is_strict ->
                checked(fun(A1) -> ?OBJ:refused_write(A1, K) end, St, ?ENV, N, Pc, V);
            false -> ?GO(N, V, St)
        end
    end.

%% §10.5.12
call(Fn, St, ?ENV, Site, Args, This, {Target, Handler}) ->
    case 'arc@rt@val':is_callable(A, Target) andalso arc_rt_proxy_ffi:trap(A, Handler, ?APPLY_KEY) of
        none -> ?CALLS:call(Target, St, ?ENV, Site, Args, This);
        Trap when ?IS_HANDLE(Trap) ->
            Proto = ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, A#agent.realm),
            List = {?SARRAY_TAG, arc_tree_array_ffi:from_list(Args), Proto},
            {Id, A1} = arc_rt_store_ffi:cell_new(A, List),
            ?CALLS:call(Trap, St, F, L, A1, ?FAR, C, ?RS, Site, [Target, This, Id], Handler);
        _ -> ?CALLS:call_general(Fn, St, ?ENV, Site, Args, This)
    end.

%% N with V, once Check has let it pass
checked(Check, St, ?ENV, N, Pc, V) ->
    try Check('arc@interp@frames':sync(F, A, Pc)) of
        A1 -> ?GO(N, V, St, A1)
    catch
        error:?JS_THROW(A1, Thrown) -> ?CORE:threw(Thrown, St, F, L, A1, ?FAR, C, ?RS, Pc)
    end.
