%% threaded code for iterators whose methods are written in JavaScript. A method runs as
%% a frame on top of the one that iterates, and returns to an op built here, which makes
%% of the result what the op that called it is to leave
-module(arc_interp_thread_iter_ffi).
-export([takes_iterator/2, takes_step/3, takes_delegated/3, takes_closed/2]).
-export([start/20, step/20, delegate/20, close/20, bytecode_in/2]).

-include("arc_interp_thread.hrl").

-define(HERE(Stack),
        #state{agent = 'arc@interp@frames':sync(F, A, Pc), pc = Pc, stack = Stack, locals = L,
               frame = F}).
-define(RESULT, result(A, T, NearId, Near)).

-compile({inline, [result/4, ended/1]}).

%% §7.4.4 of the object T, which misses what is known to iterate like its class. N takes
%% the record
start(T, St, ?ENV, N, Site) ->
    Method = arc_interp_prop_ffi:get_elem(A, T, {js_sym, ?SYMBOL_ITERATOR}),
    case bytecode_in(A, Method) of
        none -> ?CORE:via(get_iterator, [T | St], ?ENV, N, ?PC1 - 1, c);
        Kind -> ?CALLS:call_bytecode(Method, St, ?ENV, Site, [], T, Kind)
    end.

takes_iterator(N, Pc) when ?IS_OP(N) ->
    ?FN ->
        case arc_interp_prop_ffi:get_field(A, T, ?NEXT_KEY) of
            Next when Next =/= miss, element(1, T) =:= ?HANDLE_TAG ->
                ?GO(N, {?ITERATORRECORD_TAG, T, Next}, St);
            _ ->
                case 'arc@interp@interpreter':iterator_general(?HERE(St), T) of
                    {ok, {Record, #state{agent = A1}}} -> ?GO(N, Record, St, A1);
                    Exit -> ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
                end
        end
    end.

%% §7.4.8. A handler of the loop or pattern cuts the stack back to where the record was,
%% and so finds undefined there when the step throws, which is to say there is nothing to
%% close
step({_, Iterator, Next} = Record, St, ?ENV, Site, Kind) ->
    ?CALLS:call_bytecode(Next, [Record, undefined | St], ?ENV, Site, [], Iterator, Kind).

takes_step(N, Done, Pc) when ?IS_OP(N), ?IS_OP(Done) ->
    fun(T, [Record, _ | St], ?ENV) ->
        case ?RESULT of
            {V, false} -> ?GO(N, V, [Record | St]);
            {_, true} -> ?GO(Done, undefined, [undefined | St]);
            miss ->
                Stack = [undefined | St],
                case 'arc@interp@interpreter':step_result_general(?HERE(Stack), T) of
                    {ok, {{false, V}, #state{agent = A1}}} -> ?GO(N, V, [Record | St], A1);
                    {ok, {{true, _}, #state{agent = A1}}} -> ?GO(Done, undefined, Stack, A1);
                    Exit -> ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
                end
        end
    end.

%% §14.4.14 step 7.a, with the record on top of St
delegate(Sent, [{_, Iterator, Next} | _] = St, ?ENV, Site, Kind) ->
    ?CALLS:call_bytecode(Next, St, ?ENV, Site, [Sent], Iterator, Kind).

takes_delegated(N, Done, Pc) when ?IS_OP(N), ?IS_OP(Done) ->
    ?FN ->
        case ?RESULT of
            {V, false} -> ?GO(N, V, St);
            {V, true} when V =/= miss -> ?GO(Done, V, St);
            _ ->
                case 'arc@interp@interpreter':delegate_result_general(?HERE(St), T) of
                    {ok, {{false, V}, #state{agent = A1}}} -> ?GO(N, V, St, A1);
                    {ok, {{true, V}, #state{agent = A1}}} -> ?GO(Done, V, St, A1);
                    Exit -> ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
                end
        end
    end.

%% §7.4.11 for a completion that isn't a throw
close({_, Iterator, _} = Record, St, ?ENV, N, Site) when ?IS_OP(N) ->
    case arc_interp_prop_ffi:get_field(A, Iterator, ?RETURN_KEY) of
        Nothing when ?IS_NULLISH(Nothing) -> ?GO(N, undefined, St);
        Method ->
            case bytecode_in(A, Method) of
                none -> ?CORE:via(iterator_close, [Record | St], ?ENV, N, ?PC1 - 1, e);
                Kind -> ?CALLS:call_bytecode(Method, St, ?ENV, Site, [], Iterator, Kind)
            end
    end.

takes_closed(N, Pc) when ?IS_OP(N) ->
    ?FN ->
        case T of
            {?HANDLE_TAG, _} -> ?GO(N, T, St);
            _ ->
               Message = <<"Iterator return result is not an object">>,
               Exit = 'arc@interp@state':throw_type_error(?HERE(St), Message),
               ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
        end
    end.

%% what a call needs of the function Method when it is written in JavaScript, or none
bytecode_in(A, {?HANDLE_TAG, Id}) ->
    case arena_get(Id, ?CELLS(A)) of
        {?SOBJECT_TAG, #bytecode_fn{} = Kind, _, _, _, _, _} -> Kind;
        _ -> none
    end;
bytecode_in(_, _) -> none.

%% {value, done} of what a next method returned, or miss when reading either could be
%% observed. value is miss when only that could, and done is true
result(A, {?HANDLE_TAG, Id} = V, NearId, Near) ->
    Cell = case Id of
        NearId -> Near;
        _ -> arena_get(Id, ?CELLS(A))
    end,
    case Cell of
        {?SSHAPEDOBJECT_TAG, _, _, Slots,
         #{?KEY_ID(?VALUE_KEY) := {_, I}, ?KEY_ID(?DONE_KEY) := {_, J}}} ->
            {?SLOT_AT(Slots, I), ended(?SLOT_AT(Slots, J))};
        _ ->
            case arc_interp_prop_ffi:get_field(A, V, ?DONE_KEY) of
                miss -> miss;
                Done ->
                    Value = arc_interp_prop_ffi:get_field(A, V, ?VALUE_KEY),
                    case ended(Done) of
                        false when Value =:= miss -> miss;
                        Ended -> {Value, Ended}
                    end
            end
    end;
result(_, _, _, _) -> miss.

ended(false) -> false;
ended(true) -> true;
ended(Done) -> arc_rt_val_ffi:to_boolean(Done).
