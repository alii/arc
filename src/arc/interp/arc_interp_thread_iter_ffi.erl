%% threaded code for iterators whose methods are written in JavaScript. A method runs as
%% a frame on top of the one that iterates, and returns to an op built here, which makes
%% of the result what the op that called it is to leave
-module(arc_interp_thread_iter_ffi).
-export([takes_iterator/2, takes_step/3, takes_delegated/3, takes_closed/2, takes_awaited/1]).
-export([start/20, step/20, delegate/20, close/20, closure_of/2, async_next/1, async_take/5]).

-include("arc_interp_thread.hrl").

-define(HERE(Stack),
        #state{agent = 'arc@interp@frames':sync(F, A, Pc), pc = Pc, stack = Stack, locals = L,
               frame = F}).
-define(RESULT, result(A, T, NearId, Near)).

-compile({inline, [result/4, ended/1]}).

%% §7.4.4 of the object T, which misses what is known to iterate like its class. N takes
%% the record
start(T, St, ?ENV, N, Site) ->
    Method = arc_interp_prop_ffi:get_field(A, T, ?SYMBOL_ITERATOR),
    case closure_of(A, Method) of
        none -> ?CORE:via(get_iterator, [T | St], ?ENV, N, ?PC1 - 1, c);
        Closure -> ?CALLS:call_bytecode(Method, St, ?ENV, Site, [], T, Closure)
    end.

takes_iterator(N, Pc) when ?IS_OP(N) ->
    ?FN ->
        case arc_interp_prop_ffi:get_field(A, T, ?NEXT_KEY) of
            Next when Next =/= miss, ?IS_HANDLE(T) ->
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
step({_, Iterator, Next} = Record, St, ?ENV, Site, Closure) ->
    ?CALLS:call_bytecode(Next, [Record, undefined | St], ?ENV, Site, [], Iterator, Closure).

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

%% §27.5.3.8 step 7.a, with the record on top of St
delegate(Sent, [{_, Iterator, Next} | _] = St, ?ENV, Site, Closure) ->
    ?CALLS:call_bytecode(Next, St, ?ENV, Site, [Sent], Iterator, Closure).

takes_delegated(N, Done, Pc) when ?IS_OP(N), ?IS_OP(Done) ->
    ?FN ->
        case ?RESULT of
            {_, false} -> ?GO(N, T, St);
            {V, true} when V =/= miss -> ?GO(Done, V, St);
            _ ->
                case 'arc@interp@interpreter':delegate_result_general(?HERE(St), T) of
                    {ok, {?NONE, #state{agent = A1}}} -> ?GO(N, T, St, A1);
                    {ok, {{?SOME, V}, #state{agent = A1}}} -> ?GO(Done, V, St, A1);
                    Exit -> ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
                end
        end
    end.

%% §7.4.11 for a completion that isn't a throw
close({_, Iterator, _} = Record, St, ?ENV, N, Site) when ?IS_OP(N) ->
    case arc_interp_prop_ffi:get_field(A, Iterator, ?RETURN_KEY) of
        Nothing when ?IS_NULLISH(Nothing) -> ?GO(N, undefined, St);
        Method ->
            case closure_of(A, Method) of
                none -> ?CORE:via(iterator_close, [Record | St], ?ENV, N, ?PC1 - 1, e);
                Closure -> ?CALLS:call_bytecode(Method, St, ?ENV, Site, [], Iterator, Closure)
            end
    end.

takes_closed(N, Pc) when ?IS_OP(N) ->
    ?FN ->
        if ?IS_HANDLE(T) -> ?GO(N, T, St);
           true ->
               Message = <<"Iterator return result is not an object">>,
               Exit = 'arc@interp@state':throw_type_error(?HERE(St), Message),
               ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
        end
    end.

%% §14.7.5.6 step 6.a for an iterator of async_loop's
async_next(Site) ->
    ?FN ->
        case T of
            {?OWNGENERATOR_TAG, _, Generator} ->
                waits({?LOOPASKS_TAG, Generator}, [T | St], ?ENV, Site);
            {?FROMSYNC_TAG, {?ARC_ITER, _, _, _, _} = Record} ->
                case arc_rt_lang_ffi:array_iter_next(A, Record) of
                    {iter_step, Done, V, Record1} ->
                        waits({?LOOPVALUE_TAG, Done, V, Record1}, [{?FROMSYNC_TAG, Record1} | St],
                              ?ENV, Site);
                    _ -> async_next_any(T, St, ?ENV, Site)
                end;
            {?ITERATOR_TAG, {?ITERATORRECORD_TAG, Iterator, Next}} ->
                case closure_of(A, Next) of
                    none -> async_next_any(T, St, ?ENV, Site);
                    Closure ->
                        ?CALLS:call_bytecode(Next, [T | St], ?ENV, Site, [], Iterator, Closure)
                end;
            _ -> async_next_any(T, St, ?ENV, Site)
        end
    end.

async_next_any(Iterator, St, ?ENV, Site) ->
    Pc = ?PC1 - 1,
    case 'arc@interp@interpreter':async_loop_next_general(?HERE([Iterator | St]), Iterator) of
        {ok, {{Wait, Iterator1}, #state{agent = A1}}} ->
            waits(Wait, [Iterator1 | St], F, L, A1, ?FAR, C, ?RS, Site);
        Exit -> ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
    end.

waits(Wait, St, ?ENV, Site) -> ?CORE:park([Wait | St], ?ENV, ?PC1 - 1, await).

%% the same for what the iterator's own next returned
takes_awaited(Pc) -> ?FN -> ?CORE:park([T | St], ?ENV, Pc, await) end.

%% steps 6.c to 6.e for what came of that. N takes the value, with a try around the
%% iterator under it, and Done takes the iterator
async_take(N, Done, Catch, Close, Pc) when ?IS_OP(N), ?IS_OP(Done) ->
    fun(T, [Iterator | Below] = St, ?ENV) ->
        case case T of
            {?LOOPSTEP_TAG, Ended, V} -> {V, Ended};
            _ -> ?RESULT
        end of
            {V1, false} ->
                F1 = in_loop(F, St, Catch, Close),
                N(V1, St, F1, L, A, ?NEAR, C, ?RS);
            {_, true} -> ?GO(Done, Iterator, Below);
            miss ->
                case 'arc@interp@interpreter':async_loop_take_general(?HERE(St), T) of
                    {ok, {{false, V2}, #state{agent = A1}}} ->
                        N(V2, St, in_loop(F, St, Catch, Close), L, A1, ?FAR, C, ?RS);
                    {ok, {{true, _}, #state{agent = A1}}} -> ?GO(Done, Iterator, Below, A1);
                    Exit -> ?CORE:stepped(Exit, ?KEPT, none, Pc, c)
                end
        end
    end.

in_loop(#frame{try_stack = Tries} = F, St, Catch, Close) ->
    F#frame{try_stack = [{try_frame, Catch, length(St), {finally, Close}} | Tries]}.

%% what a call needs of the function Method when it is written in JavaScript, or none
closure_of(A, Method) when ?IS_HANDLE(Method) ->
    ?CALLS:closure_in(arena_get(Method, ?CELLS(A)));
closure_of(_, _) -> none.

%% {value, done} of what a next method returned, or miss when reading either could be
%% observed. value is miss when only that could, and done is true
result(A, V, NearId, Near) when ?IS_HANDLE(V) ->
    Cell = case V of
        NearId -> Near;
        _ -> arena_get(V, ?CELLS(A))
    end,
    case ?IS_SHAPED(Cell) andalso ?OFFSETS(Cell) of
        #{?KEY_ID(?VALUE_KEY) := {_, I}, ?KEY_ID(?DONE_KEY) := {_, J}} ->
            {?SLOT_AT(Cell, I), ended(?SLOT_AT(Cell, J))};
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
