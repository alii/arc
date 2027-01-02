%% threaded code for calls and returns
-module(arc_interp_thread_calls_ffi).
-export([call/3, call_method/3, call_new/3, call_constructor/3, apply_arguments/2,
         call_spread/2, call_method_spread/2, call_constructor_spread/3,
         return/2, entry/3, draft_entry/3, laid_out/1]).
-export([end_step/9, returned/2, call/21, call_at/22, call_bytecode/5, call_bytecode/22, callee/1,
         prototype_from/2, constructs/1, leave/2, call_native/22, call_general/21, closure_in/1, prepare_call/4]).

-include("arc_interp_thread.hrl").

%% goes on after a key was deleted from a map or set, or wasn't there
-define(DELETED(This, Cell, Deleted),
        case Deleted of
            {true, Left} -> ?GO(?NEXT, true, St, with_table(A, This, Cell, Left));
            {false, _} -> ?GO(?NEXT, false, St)
        end).

%% goes on with V, which a builtin made in A1
-define(REALM_OPS, 'arc@rt@builtins@realm_ops').
-define(JSON_WRITE, 'arc@rt@builtins@json_write').
-define(MADE(V, A1),
        case A1 of
            #agent{next_id = Id, gc_at = Due} when ?DUE_IN_RUN(Id, Due, F#frame.began) ->
                ?GO(?NEXT, V, St, ?CORE:collected([V | St], F, L, A1, ?FAR, C, ?RS, ?PC1 - 1));
            _ -> ?GO(?NEXT, V, St, A1)
        end).
%% Call is a way to answer without preparing for code of the program's to run
-define(IF_DONE(Call),
        case Call of
            {done, V, A1} -> ?MADE(V, A1);
            miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
        end).
-define(UNLESS_MISS(Call),
        case Call of
            miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
            V -> ?GO(?NEXT, V, St)
        end).

%% Call runs a builtin on A1, which tells it what is running, and General is for
%% when the calls are nested too deep
-define(NATIVELY(A1, Call, General),
        case F#frame.depth of
            Depth when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
                #agent{call_depth = Synced, frames = Frames} = A,
                Line = ?AT_LINE,
                Frames1 = case Frames of
                    [#frame_info{line = Line} | _] when Synced =:= Depth -> Frames;
                    _ -> [{unlisted, F, ?PC1 - 1, Depth - Synced} | Frames]
                end,
                A1 = A#agent{call_depth = Depth + 1, frames = Frames1},
                try Call of
                    {V, #agent{next_id = Id, gc_at = Due} = A2}
                      when ?DUE_IN_RUN(Id, Due, F#frame.began) ->
                        A3 = A2#agent{call_depth = Synced, frames = Frames},
                        ?GO(?NEXT, V, St, ?CORE:collected([V | St], F, L, A3, ?FAR, C, ?RS,
                                                     ?PC1 - 1));
                    {V, #agent{} = A2} ->
                        ?GO(?NEXT, V, St, A2#agent{call_depth = Synced, frames = Frames})
                catch
                    error:?JS_THROW(A2, Thrown) ->
                        ?CORE:threw(Thrown, St, F, L,
                                    A2#agent{call_depth = Synced, frames = Frames}, ?FAR, C, ?RS,
                                    ?PC1 - 1)
                end;
            _ -> General
        end).

%% a call where the builtin that Token names was called before, and likely is again
-define(CALL_BUILTIN(Fn, St, Args, This),
        case element(Place, ?CALLEES(A)) of
            {Id, Fn, _, _} -> call_native(Fn, St, ?ENV, Site, Args, This, Token);
            _ -> call(Fn, St, ?ENV, Site, Args, This)
        end).
%% one that takes a number, with what it gives for a whole one and for ?ROUNDS
-define(MATH(OfInt, OfFloat),
        ?FN ->
            [Fn, This | St1] = St,
            case element(Place, ?CALLEES(A)) of
                {Id, Fn, _, _} when ?IS_INT(T) -> ?GO(?NEXT, OfInt, St1);
                {Id, Fn, _, _} when ?ROUNDS(T) -> ?GO(?NEXT, OfFloat, St1);
                _ -> ?CALL_MATH(Fn, St1, [T], This)
            end
        end).
%% one of two numbers, the first if First
-define(PICK(First),
        ?FN ->
            [X, Fn, This | St1] = St,
            case element(Place, ?CALLEES(A)) of
                {Id, Fn, _, _} when ?IS_INT(X), ?IS_INT(T) ->
                    if First -> ?GO(?NEXT, X, St1);
                       true -> ?GO(?NEXT, T, St1)
                    end;
                _ -> ?CALL_MATH(Fn, St1, [X, T], This)
            end
        end).
-define(CALL_MATH(Fn, St, Args, This),
        case element(Place, ?CALLEES(A)) of
            {Id, Fn, _, _} ->
                case arc_rt_math_ffi:math_kernel(Which, Args) of
                    miss -> call_native(Fn, St, ?ENV, Site, Args, This, Token);
                    V -> ?GO(?NEXT, V, St)
                end;
            _ -> call(Fn, St, ?ENV, Site, Args, This)
        end).

call(Arity, Site, {none, _}) when Arity =< 5 -> likely(Arity, Site);
call(Arity, Site, {known, Place, Id}) when Arity =< 5 -> known(Arity, Site, Place, Id);
call(0, Site, {builtin, Place, Id, Token}) ->
    ?FN -> ?CALL_BUILTIN(T, St, [], undefined) end;
call(1, Site, {builtin, Place, Id, Token}) ->
    ?FN ->
        [Fn | St1] = St,
        ?CALL_BUILTIN(Fn, St1, [T], undefined)
    end;
call(2, Site, {builtin, Place, Id, Token}) ->
    ?FN ->
        [X, Fn | St1] = St,
        ?CALL_BUILTIN(Fn, St1, [X, T], undefined)
    end;
call(Arity, Site, _) ->
    ?FN -> call_popping(T, St, ?ENV, Site, [T], Arity - 1) end.

call_popping(T, [Fn | St], ?ENV, Site, Args, 0) ->
    call(Fn, St, ?ENV, Site, Args, undefined);
call_popping(T, [X | St], ?ENV, Site, Args, Left) ->
    call_popping(T, St, ?ENV, Site, [X | Args], Left - 1).

call_method(Arity, Site, {none, _}) when Arity =< 5 -> likely_method(Arity, Site);
call_method(Arity, Site, {known, Place, Id}) when Arity =< 5 ->
    known_method(Arity, Site, Place, Id);
call_method(1, Site, {builtin, Place, Id, {math_n, math_floor = Which} = Token}) ->
    ?MATH(T, floor(T));
call_method(1, Site, {builtin, Place, Id, {math_n, math_ceil = Which} = Token}) ->
    ?MATH(T, ceil(T));
call_method(1, Site, {builtin, Place, Id, {math_n, math_trunc = Which} = Token}) ->
    ?MATH(T, trunc(T));
call_method(1, Site, {builtin, Place, Id, {math_n, math_abs = Which} = Token}) ->
    ?MATH(abs(T), abs(T));
call_method(1, Site, {builtin, Place, Id, {math_n, Which} = Token}) ->
    ?FN ->
        [Fn, This | St1] = St,
        ?CALL_MATH(Fn, St1, [T], This)
    end;
call_method(2, Site, {builtin, Place, Id, {math_n, math_max = Which} = Token}) ->
    ?PICK(X >= T);
call_method(2, Site, {builtin, Place, Id, {math_n, math_min = Which} = Token}) ->
    ?PICK(X =< T);
call_method(2, Site, {builtin, Place, Id, {math_n, Which} = Token}) ->
    ?FN ->
        [X, Fn, This | St1] = St,
        ?CALL_MATH(Fn, St1, [X, T], This)
    end;
call_method(0, Site, {builtin, Place, Id, Token}) ->
    ?FN ->
        [This | St1] = St,
        ?CALL_BUILTIN(T, St1, [], This)
    end;
call_method(1, Site, {builtin, Place, Id, Token}) ->
    ?FN ->
        [Fn, This | St1] = St,
        ?CALL_BUILTIN(Fn, St1, [T], This)
    end;
call_method(2, Site, {builtin, Place, Id, Token}) ->
    ?FN ->
        [X, Fn, This | St1] = St,
        ?CALL_BUILTIN(Fn, St1, [X, T], This)
    end;
call_method(3, Site, {builtin, Place, Id, Token}) ->
    ?FN ->
        [Y, X, Fn, This | St1] = St,
        ?CALL_BUILTIN(Fn, St1, [X, Y, T], This)
    end;
call_method(Arity, Site, _) ->
    ?FN -> method_popping(T, St, ?ENV, Site, [T], Arity - 1) end.

method_popping(T, [Fn, This | St], ?ENV, Site, Args, 0) ->
    call(Fn, St, ?ENV, Site, Args, This);
method_popping(T, [X | St], ?ENV, Site, Args, Left) ->
    method_popping(T, St, ?ENV, Site, [X | Args], Left - 1).

%% the same where an argument may be all that a spread gave
call_spread(1, Site) ->
    ?FN ->
        [Fn | St1] = St,
        call(Fn, St1, ?ENV, Site, arguments(T), undefined)
    end;
call_spread(Count, Site) ->
    ?FN ->
        {Args, [Fn | St1]} = ?CORE:values_of(Count - 1, St, arguments(T)),
        call(Fn, St1, ?ENV, Site, Args, undefined)
    end.

call_method_spread(1, Site) ->
    ?FN ->
        [Fn, This | St1] = St,
        call(Fn, St1, ?ENV, Site, arguments(T), This)
    end;
call_method_spread(Count, Site) ->
    ?FN ->
        {Args, [Fn, This | St1]} = ?CORE:values_of(Count - 1, St, arguments(T)),
        call(Fn, St1, ?ENV, Site, Args, This)
    end.

arguments(Values) when is_list(Values) -> Values;
arguments(T) -> [T].

%% f.apply(this, arguments) while nothing has needed the arguments object
apply_arguments(Slot, {N, Pc1, _, _} = Site) ->
    ?FN ->
        [Apply, Fn | St1] = St,
        case element(Slot, L) of
            Obj when ?IS_HANDLE(Obj) -> ?CORE:via_op(undefined, [T | St], ?ENV, N, Pc1 - 1, c);
            _ ->
                case arc_interp_ffi:cell_of(A, Apply) of
                    {?SOBJECT_TAG, {?NATIVEFN_TAG, {function_n, function_apply}, _, _, _, _},
                     _, _, _, _} ->
                        call(Fn, St1, ?ENV, Site, F#frame.call_args, T);
                    _ -> ?CORE:via_op(undefined, [T | St], ?ENV, N, Pc1 - 1, c)
                end
        end
    end.

%% a call some other op makes, such as to a getter
call_at(Fn, St, ?ENV, N, Pc, Args, This) ->
    #func_template{lines = Lines, regs = Regs} = F#frame.func,
    Mode = case Regs of
        no_regs -> ?KEEP_PLAIN;
        _ when ?FEW(Regs) -> ?KEEP_REGS;
        _ -> ?KEEP_ALL_REGS
    end,
    Site = {N, Pc + 1, Lines, Mode},
    case ?IS_HANDLE(Fn) andalso arena_get(Fn, ?CELLS(A)) of
        #s_closure{} = Closure -> call_bytecode(Fn, St, ?ENV, Site, Args, This, Closure);
        _ -> call(Fn, St, ?ENV, Site, Args, This)
    end.

%% ?SAVED where the parts of Site are at hand
-define(SAVED_BY(Mode, Expects),
        (case Mode band (?KEEP_NOTHING - 1) of
             ?KEEP_REGS -> ?SAVED_REGS(Expects, Next, Pc1);
             ?KEEP_PLAIN -> ?SAVED_PLAIN(Expects, Next, Pc1);
             _ -> ?SAVED_ALL_REGS(Expects, Next, Pc1)
         end)).

%% §10.2.1 call, in the caller's own run when the callee is bytecode of its realm.
%% Not inline, as it's what most ops for calls fall back on
call(Fn, St, ?ENV, {Next, Pc1, _, Mode} = Site, Args, This) ->
    case ?IS_HANDLE(Fn) andalso arena_get(Fn, ?CELLS(A)) of
        #s_closure{template = #func_template{code = ?CODE(Takes, Entry, Start, Table)} = Template,
                   env = Env, home_object = Home, unit = #unit{realm = Realm} = Unit}
          when Mode < ?KEEP_NOTHING andalso
               (Takes =:= as_given orelse
                Takes =:= coerced andalso (This =:= undefined orelse ?IS_HANDLE(This))) ->
            case F of
                #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}}
                  when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
                    Given = case This of
                        undefined when Takes =:= coerced ->
                            element(?REALM_GLOBAL_OBJECT, A#agent.realm);
                        _ -> This
                    end,
                    Entry(Given, Args, ?CALLEE_FRAME(?SAVED_BY(Mode, any_value), Depth + 1), Env, A, ?NEAR,
                          Table, Fn, Home, undefined, Start);
                _ -> call_general(Fn, St, ?ENV, Site, Args, This)
            end;
        {?SOBJECT_TAG, {?NATIVEFN_TAG, Token, _, _, _, _}, _, _, _, _} ->
            call_native(Fn, St, ?ENV, Site, Args, This, Token);
        Cell -> call_cell(Fn, St, ?ENV, Site, Args, This, Cell)
    end.

call_cell(Fn, St, ?ENV, Site, Args, This, Cell) ->
    case Cell of
        #s_closure{} = Closure -> call_bytecode(Fn, St, ?ENV, Site, Args, This, Closure);
        {?SOBJECT_TAG, #bytecode_fn{} = Kind, _, _, _, _} ->
            call_kind(Fn, St, ?ENV, Site, Args, This, Kind);
        {?SOBJECT_TAG, {?NATIVEFN_TAG, Token, _, _, _, _}, _, _, _, _} ->
            call_native(Fn, St, ?ENV, Site, Args, This, Token);
        {?SOBJECT_TAG, {?BOUNDFN_TAG, Target, BoundThis, BoundArgs, _, _, _}, _, _, _, _} ->
            call(Target, St, ?ENV, Site, BoundArgs ++ Args, BoundThis);
        {?SOBJECT_TAG, {?PROXYOBJ_TAG, Target, Handler, false}, _, _, _, _} ->
            ?PROXY:call(Fn, St, ?ENV, Site, Args, This, {Target, Handler});
        _ -> call_general(Fn, St, ?ENV, Site, Args, This)
    end.

call_kind(Fn, St, ?ENV, Site, Args, This, Kind) ->
    call_bytecode(Fn, St, ?ENV, Site, Args, This, ?CLOSURE_OF(Kind)).

-compile({inline, [call_bytecode/22]}).
call_bytecode(Fn, St, ?ENV, Site, Args, This,
              #s_closure{template = Template, env = Env, home_object = Home,
                         unit = #unit{realm = Realm} = Unit} = Closure) ->
    case F of
        #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}}
          when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
            case Template#func_template.code of
                ?CODE(Takes, Entry, Start, Table) ->
                    case ?BOUND_THIS(Takes, This) of
                        miss -> call_async(Fn, St, ?ENV, Site, Args, This, Closure);
                        This1 when ?MODE < ?KEEP_NOTHING ->
                            Entry(This1, Args, ?CALLEE_FRAME(?SAVED(any_value), Depth + 1), Env, A,
                                  ?NEAR, Table, Fn, Home, undefined, Start);
                        This1 ->
                            case F of
                                #frame{try_stack = [], return_to = Saved}
                                  when element(#saved_frame.expects, Saved) =:= any_value,
                                       element(1, Saved) =/= saved_cont ->
                                    Entry(This1, Args, ?CALLEE_FRAME(Saved, Depth), Env,
                                          leave(A, Depth), ?NEAR, Table, Fn, Home,
                                          undefined, Start);
                                _ ->
                                    Entry(This1, Args,
                                          ?CALLEE_FRAME(?SAVED(any_value), Depth + 1), Env, A,
                                          ?NEAR, Table, Fn, Home, undefined, Start)
                            end
                    end;
                {} ->
                    case ?CORE:ran(A, Template) of
                        true ->
                            call(Fn, St, F, L, settled(A, Fn, Closure), ?FAR, C, ?RS, Site, Args,
                                 This);
                        false -> call_general(Fn, St, ?ENV, Site, Args, This)
                    end
            end;
        _ -> call_general(Fn, St, ?ENV, Site, Args, This)
    end.

settled(A, Fn, #s_closure{template = Template} = Closure) ->
    {#func_template{code = ?CODE(_, _, _, Table)} = Threaded, A1} =
        'arc@interp@thread':settle(A, Fn, Template),
    case element(?TABLE_DRAFT, Table) of
        true -> A1;
        false -> ?CORE:completed(A1, Fn, Closure#s_closure{template = Threaded})
    end.

%% call/21 when it is likely the callee known as Id at Place. Saved is the frame to come
%% back to, Given the This of a function that takes it as it is, or when Takes is
%% coerced, and Else the way for any other callee
-define(CALL_KNOWN(Saved, Fn, St, Args, This, IsThis, Given, Else),
        case element(Place, ?CALLEES(A)) of
            {Id, Fn, Takes, Template, Env, Home, Realm, Unit, Entry, Start, Table} when IsThis ->
                case F of
                    #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}}
                      when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
                        Entry(Given, Args, ?CALLEE_FRAME(Saved, Depth + 1), Env, A, ?NEAR, Table,
                              Fn, Home, undefined, Start);
                    _ -> call(Fn, St, ?ENV, Site, Args, This)
                end;
            _ -> Else
        end).
%% call/21 without a This for what is likely a function that was made anew since the last
%% call here
-define(CALL_NEW_ONE(Saved, Fn, St, Args),
        case ?IS_HANDLE(Fn) andalso arena_get(Fn, ?CELLS(A)) of
            #s_closure{template = #func_template{code = ?CODE(Takes, Entry, Start, Table)}
                           = Template,
                       env = Env, home_object = Home, unit = #unit{realm = Realm} = Unit}
              when ?IS_CALLED(Takes) ->
                case F of
                    #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}}
                      when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
                        Entry(?NO_THIS(Takes), Args, ?CALLEE_FRAME(Saved, Depth + 1), Env, A,
                              ?NEAR, Table, Fn, Home, undefined, Start);
                    _ -> call(Fn, St, ?ENV, Site, Args, undefined)
                end;
            Cell -> call_cell(Fn, St, ?ENV, Site, Args, undefined, Cell)
        end).
%% the same as the last thing that a strict function does
-define(END_IN_KNOWN(Fn, St, Args, This, IsThis, Given),
        case element(Place, ?CALLEES(A)) of
            {Id, Fn, Takes, Template, Env, Home, Realm, Unit, Entry, Start, Table} when IsThis ->
                case F of
                    #frame{began = Began, depth = Depth, unit = #unit{realm = Realm},
                           try_stack = [], return_to = To} when ?ENDS_IN(To, Depth) ->
                        Entry(Given, Args, ?CALLEE_FRAME(To, Depth), Env, ?LEFT(A, Depth), ?NEAR,
                              Table, Fn, Home, undefined, Start);
                    _ -> call(Fn, St, ?ENV, Site, Args, This)
                end;
            _ -> call(Fn, St, ?ENV, Site, Args, This)
        end).
%% whether a function can be called without a This, and what it gets for that
-define(IS_CALLED(Takes), Takes =:= as_given orelse Takes =:= coerced).
-define(NO_THIS(Takes),
        (case Takes of
             as_given -> undefined;
             coerced -> element(?REALM_GLOBAL_OBJECT, A#agent.realm)
         end)).
%% whether a function gets This as it is
-define(GIVEN(Takes, This), Takes =:= as_given orelse Takes =:= coerced andalso ?IS_HANDLE(This)).
-define(PLAIN_KNOWN(Saved, Fn, St, Args),
        ?CALL_KNOWN(Saved, Fn, St, Args, undefined, ?IS_CALLED(Takes), ?NO_THIS(Takes),
                    call(Fn, St, ?ENV, Site, Args, undefined))).
-define(PLAIN_KNOWN_OR_NEW(Saved, Fn, St, Args),
        ?CALL_KNOWN(Saved, Fn, St, Args, undefined, ?IS_CALLED(Takes), ?NO_THIS(Takes),
                    ?CALL_NEW_ONE(Saved, Fn, St, Args))).
-define(END_IN_PLAIN(Fn, St, Args),
        ?END_IN_KNOWN(Fn, St, Args, undefined, ?IS_CALLED(Takes), ?NO_THIS(Takes))).
-define(METHOD_KNOWN(Saved, Fn, St, Args, This),
        ?CALL_KNOWN(Saved, Fn, St, Args, This, ?GIVEN(Takes, This), This,
                    call(Fn, St, ?ENV, Site, Args, This))).
-define(END_IN_METHOD(Fn, St, Args, This),
        ?END_IN_KNOWN(Fn, St, Args, This, ?GIVEN(Takes, This), This)).
%% each of these is code of some size for every Mode, so ?CALL_NEW_ONE is only in those that
%% are used most
-define(KNOWN_CALLS_WITH_FEW(Mode, Saved),
known(0, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, St, ?ENV) -> ?PLAIN_KNOWN_OR_NEW(Saved, T, St, []) end;
known(1, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [Fn | St], ?ENV) -> ?PLAIN_KNOWN_OR_NEW(Saved, Fn, St, [T]) end;
known(2, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [X, Fn | St], ?ENV) -> ?PLAIN_KNOWN_OR_NEW(Saved, Fn, St, [X, T]) end).
-define(LIKELY_CALLS_WITH_FEW(Mode, Saved),
likely(0, {Next, Pc1, _, Mode} = Site) ->
    fun(T, St, ?ENV) -> ?CALL_NEW_ONE(Saved, T, St, []) end;
likely(1, {Next, Pc1, _, Mode} = Site) ->
    fun(T, [Fn | St], ?ENV) -> ?CALL_NEW_ONE(Saved, Fn, St, [T]) end;
likely(2, {Next, Pc1, _, Mode} = Site) ->
    fun(T, [X, Fn | St], ?ENV) -> ?CALL_NEW_ONE(Saved, Fn, St, [X, T]) end).
-define(KNOWN_CALLS(Mode, Saved),
known(0, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, St, ?ENV) -> ?PLAIN_KNOWN(Saved, T, St, []) end;
known(1, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [Fn | St], ?ENV) -> ?PLAIN_KNOWN(Saved, Fn, St, [T]) end;
known(2, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [X, Fn | St], ?ENV) -> ?PLAIN_KNOWN(Saved, Fn, St, [X, T]) end;
?KNOWN_CALLS_WITH_MANY(Mode, Saved)).
-define(KNOWN_CALLS_WITH_MANY(Mode, Saved),
known(3, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [Y, X, Fn | St], ?ENV) -> ?PLAIN_KNOWN(Saved, Fn, St, [X, Y, T]) end;
known(4, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [Z, Y, X, Fn | St], ?ENV) -> ?PLAIN_KNOWN(Saved, Fn, St, [X, Y, Z, T]) end;
known(5, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [W, Z, Y, X, Fn | St], ?ENV) -> ?PLAIN_KNOWN(Saved, Fn, St, [X, Y, Z, W, T]) end).
-define(KNOWN_METHODS(Mode, Saved),
known_method(0, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [This | St], ?ENV) -> ?METHOD_KNOWN(Saved, T, St, [], This) end;
known_method(1, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [Fn, This | St], ?ENV) -> ?METHOD_KNOWN(Saved, Fn, St, [T], This) end;
known_method(2, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [X, Fn, This | St], ?ENV) -> ?METHOD_KNOWN(Saved, Fn, St, [X, T], This) end;
known_method(3, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [Y, X, Fn, This | St], ?ENV) -> ?METHOD_KNOWN(Saved, Fn, St, [X, Y, T], This) end;
known_method(4, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [Z, Y, X, Fn, This | St], ?ENV) -> ?METHOD_KNOWN(Saved, Fn, St, [X, Y, Z, T], This) end;
known_method(5, {Next, Pc1, _, Mode} = Site, Place, Id) ->
    fun(T, [W, Z, Y, X, Fn, This | St], ?ENV) -> ?METHOD_KNOWN(Saved, Fn, St, [X, Y, Z, W, T], This) end).

?LIKELY_CALLS_WITH_FEW(?KEEP_PLAIN, ?SAVED_PLAIN(any_value, Next, Pc1));
?LIKELY_CALLS_WITH_FEW(?KEEP_REGS, ?SAVED_REGS(any_value, Next, Pc1));
likely(0, Site) ->
    fun(T, St, ?ENV) -> call(T, St, ?ENV, Site, [], undefined) end;
likely(1, Site) ->
    fun(T, [Fn | St], ?ENV) -> call(Fn, St, ?ENV, Site, [T], undefined) end;
likely(2, Site) ->
    fun(T, [X, Fn | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, T], undefined) end;
likely(3, Site) ->
    fun(T, [Y, X, Fn | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, Y, T], undefined) end;
likely(4, Site) ->
    fun(T, [Z, Y, X, Fn | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, Y, Z, T], undefined) end;
likely(5, Site) ->
    fun(T, [W, Z, Y, X, Fn | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, Y, Z, W, T], undefined) end.

likely_method(0, Site) ->
    fun(T, [This | St], ?ENV) -> call(T, St, ?ENV, Site, [], This) end;
likely_method(1, Site) ->
    fun(T, [Fn, This | St], ?ENV) -> call(Fn, St, ?ENV, Site, [T], This) end;
likely_method(2, Site) ->
    fun(T, [X, Fn, This | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, T], This) end;
likely_method(3, Site) ->
    fun(T, [Y, X, Fn, This | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, Y, T], This) end;
likely_method(4, Site) ->
    fun(T, [Z, Y, X, Fn, This | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, Y, Z, T], This) end;
likely_method(5, Site) ->
    fun(T, [W, Z, Y, X, Fn, This | St], ?ENV) -> call(Fn, St, ?ENV, Site, [X, Y, Z, W, T], This) end.

?KNOWN_CALLS_WITH_FEW(?KEEP_PLAIN, ?SAVED_PLAIN(any_value, Next, Pc1));
?KNOWN_CALLS_WITH_MANY(?KEEP_PLAIN, ?SAVED_PLAIN(any_value, Next, Pc1));
?KNOWN_CALLS_WITH_FEW(?KEEP_REGS, ?SAVED_REGS(any_value, Next, Pc1));
?KNOWN_CALLS_WITH_MANY(?KEEP_REGS, ?SAVED_REGS(any_value, Next, Pc1));
?KNOWN_CALLS(?KEEP_ALL_REGS, ?SAVED_ALL_REGS(any_value, Next, Pc1));
known(0, Site, Place, Id) ->
    fun(T, St, ?ENV) -> ?END_IN_PLAIN(T, St, []) end;
known(1, Site, Place, Id) ->
    fun(T, [Fn | St], ?ENV) -> ?END_IN_PLAIN(Fn, St, [T]) end;
known(2, Site, Place, Id) ->
    fun(T, [X, Fn | St], ?ENV) -> ?END_IN_PLAIN(Fn, St, [X, T]) end;
known(3, Site, Place, Id) ->
    fun(T, [Y, X, Fn | St], ?ENV) -> ?END_IN_PLAIN(Fn, St, [X, Y, T]) end;
known(4, Site, Place, Id) ->
    fun(T, [Z, Y, X, Fn | St], ?ENV) -> ?END_IN_PLAIN(Fn, St, [X, Y, Z, T]) end;
known(5, Site, Place, Id) ->
    fun(T, [W, Z, Y, X, Fn | St], ?ENV) -> ?END_IN_PLAIN(Fn, St, [X, Y, Z, W, T]) end.

?KNOWN_METHODS(?KEEP_PLAIN, ?SAVED_PLAIN(any_value, Next, Pc1));
?KNOWN_METHODS(?KEEP_REGS, ?SAVED_REGS(any_value, Next, Pc1));
?KNOWN_METHODS(?KEEP_ALL_REGS, ?SAVED_ALL_REGS(any_value, Next, Pc1));
known_method(0, Site, Place, Id) ->
    fun(T, [This | St], ?ENV) -> ?END_IN_METHOD(T, St, [], This) end;
known_method(1, Site, Place, Id) ->
    fun(T, [Fn, This | St], ?ENV) -> ?END_IN_METHOD(Fn, St, [T], This) end;
known_method(2, Site, Place, Id) ->
    fun(T, [X, Fn, This | St], ?ENV) -> ?END_IN_METHOD(Fn, St, [X, T], This) end;
known_method(3, Site, Place, Id) ->
    fun(T, [Y, X, Fn, This | St], ?ENV) -> ?END_IN_METHOD(Fn, St, [X, Y, T], This) end;
known_method(4, Site, Place, Id) ->
    fun(T, [Z, Y, X, Fn, This | St], ?ENV) -> ?END_IN_METHOD(Fn, St, [X, Y, Z, T], This) end;
known_method(5, Site, Place, Id) ->
    fun(T, [W, Z, Y, X, Fn, This | St], ?ENV) -> ?END_IN_METHOD(Fn, St, [X, Y, Z, W, T], This) end.

%% what ?KNOWN_CALLEE needs of a function past its number, {} before its first call
%% has compiled it, or none when calls of it aren't plain
callee(#s_closure{template = #func_template{bytecode = compile_self}}) -> {};
callee(#s_closure{template = #func_template{code = ?CODE(Takes, Entry, Start, Table)} = Template,
                  env = Env, home_object = Home, unit = #unit{realm = Realm} = Unit})
  when is_atom(Takes), Takes =/= special ->
    {Takes, Template, Env, Home, Realm, Unit, Entry, Start, Table};
%% for `new` and super() alone. No frame has such a realm, so a call goes the long way
callee(#s_closure{template = #func_template{code = ?CODE(_, Entry, Start, Table),
                                            is_class_constructor = true} = Template,
                  env = Env, home_object = {?SOME, _} = Home, unit = #unit{realm = Realm} = Unit}) ->
    {constructor, Template, Env, Home, constructor, Unit, Entry, Start, Table};
callee(_) -> none.

%% the prototype that `new Fn` uses, as a home object, and the objects that can name
%% another later, when for now it is the one Fn has as its home, or none. A class always
%% keeps its own
prototype_from(Fn, {?SOBJECT_TAG, #bytecode_fn{template = Template, home_object = {?SOME, _} = Home},
                    _, Props, _, _})
  when Template#func_template.is_constructor ->
    case made_with(Props, Home) of
        Home when Template#func_template.is_class_constructor -> {Home, []};
        Home -> {Home, [Fn]};
        _ -> none
    end;
prototype_from(_, _) -> none.

%% how a function starts as a constructor, or none when it isn't one
constructs(#s_closure{template = #func_template{is_derived_constructor = true}}) -> derived;
constructs(#s_closure{template = #func_template{is_constructor = true}}) -> base;
constructs(_) -> none.

%% the function in a cell, or none
closure_in(#s_closure{} = Closure) -> Closure;
closure_in({?SOBJECT_TAG, #bytecode_fn{} = Kind, _, _, _, _}) -> ?CLOSURE_OF(Kind);
closure_in(_) -> none.

%% a call of the builtin that Token names. Those that are asked for most answer here,
%% the others where all of them are. Looking at the group first keeps the cost of a
%% call from growing with each one added
call_native(Fn, St, ?ENV, Site, Args, This, {Group, Which} = Token) ->
    case Group of
        string_n -> of_string(Fn, St, ?ENV, Site, Args, This, Token, Which);
        array_n -> of_array(Fn, St, ?ENV, Site, Args, This, Token, Which);
        reg_exp_n -> of_regexp(Fn, St, ?ENV, Site, Args, This, Token, Which);
        math_n ->
            case arc_rt_math_ffi:math_kernel(Which, Args) of
                miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
                V -> ?GO(?NEXT, V, St)
            end;
        map_n -> of_keyed(Fn, St, ?ENV, Site, Args, This, Token, Which);
        set_n -> of_keyed(Fn, St, ?ENV, Site, Args, This, Token, Which);
        weak_n -> of_weak(Fn, St, ?ENV, Site, Args, This, Token, Which);
        number_n -> of_number(Fn, St, ?ENV, Site, Args, This, Token, Which);
        big_int_n ->
            case arc_rt_number_ffi:bigint_kernel(Which, This, Args) of
                miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
                V -> ?GO(?NEXT, V, St)
            end;
        global_n
          when Which =:= global_parse_int; Which =:= global_parse_float;
               Which =:= global_is_na_n; Which =:= global_is_finite ->
            number_kernel(Fn, St, ?ENV, Site, Args, This, Token, Which);
        object_n -> of_object(Fn, St, ?ENV, Site, Args, This, Token, Which);
        function_n -> of_function(Fn, St, ?ENV, Site, Args, This, Token, Which);
        promise_n -> of_promise(Fn, St, ?ENV, Site, Args, This, Token);
        date_n -> of_date(Fn, St, ?ENV, Site, Args, This, Token);
        json_n -> of_json(Fn, St, ?ENV, Site, Args, This, Token, Which);
        error_n when Token =:= ?TOKEN_ERROR_TO_STRING ->
            to_primitive(Fn, St, ?ENV, Site, Args, This, Token);
        %% §27.5.1.2 generator.prototype.next
        generator_n when Token =:= ?TOKEN_GENERATOR_NEXT ->
            call_next(Fn, St, ?ENV, Site, Args, This, Token);
        typed_array_n
          when Which =:= typed_array_get_length; Which =:= typed_array_get_byte_length;
               Which =:= typed_array_get_byte_offset; Which =:= typed_array_get_buffer ->
            call_plain(Fn, St, ?ENV, Site, Args, This, Token);
        typed_array_n -> of_bytes(Fn, St, ?ENV, Site, Args, This, Token);
        array_buffer_n -> of_bytes(Fn, St, ?ENV, Site, Args, This, Token);
        intl_n when Which =:= {intl_host_override, string_locale_compare} ->
            locale_compare(Fn, St, ?ENV, Site, Args, This, Token);
        data_view_n when is_tuple(Which) ->
            of_data_view(Fn, St, ?ENV, Site, Args, This, Token, Which);
        reflect_n -> of_reflect(Fn, St, ?ENV, Site, Args, This, Token, Which);
        iterator_n -> ?IF_DONE(arc_rt_iterators_ffi:next(A, This, Token));
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end;
call_native(Fn, St, ?ENV, Site, Args, This, {?PROMISERESOLVEFN_TAG, Promise, 0} = Token) ->
    V = case Args of
        [] -> undefined;
        [V1 | _] -> V1
    end,
    case arc_rt_async_ffi:quick_resolve(A, Promise, V) of
        miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
        A1 -> ?GO(?NEXT, undefined, St, A1)
    end;
call_native(Fn, St, ?ENV, Site, Args, This, Token) ->
    dispatch(Fn, St, ?ENV, Site, Args, This, Token).

of_string(Fn, St, ?ENV, Site, Args, This, Token, Which) when ?IS_STR(This) ->
    case Which of
        string_prototype_char_code_at ->
            case Args of
                [I] when is_binary(This), is_integer(I), I >= 0, I < byte_size(This) ->
                    <<_:I/binary, Code, _/binary>> = This,
                    ?GO(?NEXT, Code, St);
                _ -> ?UNLESS_MISS(arc_rt_string_ffi:method(Which, This, Args))
            end;
        string_prototype_symbol_iterator ->
            ?IF_DONE(arc_rt_iterators_ffi:made(A, Which, This));
        string_prototype_split ->
            case arc_rt_string_ffi:split(This, Args) of
                miss -> of_regexp(Fn, St, ?ENV, Site, Args, This, Token, Which);
                Pieces ->
                    {Array, A1} = ?REALM_OPS:new_array_of(A, Pieces),
                    ?MADE(Array, A1)
            end;
        _ ->
            case arc_rt_string_ffi:method(Which, This, Args) of
                miss -> of_regexp(Fn, St, ?ENV, Site, Args, This, Token, Which);
                V when ?IS_LONG_STR(V) ->
                    {_, A1} = arc_rt_string_ffi:made({V, A}, Which),
                    ?MADE(V, A1);
                V -> ?GO(?NEXT, V, St)
            end
    end;
of_string(Fn, St, ?ENV, Site, Args, This, Token, Which)
  when Which =:= string_constructor; Which =:= string_from_char_code;
       Which =:= string_from_code_point ->
    case arc_rt_string_ffi:function(Which, Args) of
        miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
        V when ?IS_LONG_STR(V) ->
            {_, A1} = arc_rt_string_ffi:made({V, A}, Which),
            ?MADE(V, A1);
        V -> ?GO(?NEXT, V, St)
    end;
of_string(Fn, St, ?ENV, Site, Args, This, Token, string_prototype_symbol_iterator = Which) ->
    ?IF_DONE(arc_rt_iterators_ffi:made(A, Which, This));
of_string(Fn, St, ?ENV, Site, Args, This, Token, Which) ->
    of_regexp(Fn, St, ?ENV, Site, Args, This, Token, Which).

%% a call that gives {value, agent} without running code or throwing, or is not_plain
-define(PLAINLY(Call),
        case Call of
            {V, #agent{next_id = Id, gc_at = Due} = A1}
              when Id >= Due, Id - F#frame.began >= ?NESTED_ROOM ->
                ?GO(?NEXT, V, St,
                    ?CORE:collected([V | St], F, L, A1, ?FAR, C, ?RS, ?PC1 - 1));
            {V, A1} -> ?GO(?NEXT, V, St, A1);
            not_plain -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
        end).

of_regexp(Fn, St, ?ENV, Site, [S | _] = Args, This, Token, Which)
  when ?IS_HANDLE(This), ?IS_STR(S) ->
    case Which of
        reg_exp_prototype_test -> ?PLAINLY(arc_rt_regexp_ffi:test(A, This, S));
        reg_exp_prototype_exec -> ?PLAINLY(arc_rt_regexp_ffi:exec(A, This, S));
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end;
%% a method of a string that is given a regexp first
of_regexp(Fn, St, ?ENV, Site, [Regexp, With | _] = Args, This, Token, Which)
  when ?IS_HANDLE(With), ?IS_HANDLE(Regexp), ?IS_STR(This),
       Which =:= string_prototype_replace orelse Which =:= string_prototype_replace_all ->
    ?NATIVELY(A1,
              case arc_rt_regexp_ffi:replaced_by(Which, A1, This, Regexp, With) of
                  not_plain -> 'arc@rt@builtins':dispatch_native(A1, Token, This, Args);
                  Replaced -> Replaced
              end,
              call_general(Fn, St, ?ENV, Site, Args, This));
of_regexp(Fn, St, ?ENV, Site, [Regexp | More] = Args, This, Token, Which)
  when ?IS_HANDLE(Regexp), ?IS_STR(This),
       Which =:= string_prototype_match orelse Which =:= string_prototype_replace
         orelse Which =:= string_prototype_split orelse Which =:= string_prototype_match_all
         orelse Which =:= string_prototype_search orelse Which =:= string_prototype_replace_all ->
    ?PLAINLY(arc_rt_regexp_ffi:string_method(Which, A, This, Regexp, More));
of_regexp(Fn, St, ?ENV, Site, Args, This, Token, _) ->
    dispatch(Fn, St, ?ENV, Site, Args, This, Token).

of_array(Fn, St, ?ENV, Site, Args, This, Token, Which) ->
    case Which of
        array_prototype_push ->
            Pushed = case Args of
                [V] when ?IS_HANDLE(This) -> arc_rt_array_ffi:push_one(A, This, ?CELL_AT(This), V);
                _ -> arc_rt_array_ffi:push(A, This, Args)
            end,
            case Pushed of
                {pushed, Length, A1} -> ?GO(?NEXT, Length, St, A1);
                push_miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        array_prototype_pop ->
            case arc_rt_array_ffi:pop(A, This) of
                {popped, Popped, A1} -> ?GO(?NEXT, Popped, St, A1);
                pop_miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        _ when Which =:= array_is_array; Which =:= array_prototype_slice;
               Which =:= array_prototype_concat; Which =:= array_prototype_reverse;
               Which =:= array_prototype_join; Which =:= array_prototype_at;
               Which =:= array_prototype_fill; Which =:= array_prototype_shift;
               Which =:= array_prototype_unshift; Which =:= array_prototype_splice;
               Which =:= array_prototype_flat; Which =:= array_from, tl(Args) =:= [] ->
            case arc_rt_plain_array_ffi:call(Which, A, This, Args) of
                {done, Done, A1} -> ?MADE(Done, A1);
                miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        _ when Which =:= array_prototype_includes; Which =:= array_prototype_index_of ->
            call_plain(Fn, St, ?ENV, Site, Args, This, Token);
        _ when Which =:= array_prototype_map; Which =:= array_prototype_filter;
               Which =:= array_prototype_for_each; Which =:= array_prototype_reduce;
               Which =:= array_prototype_some; Which =:= array_prototype_every;
               Which =:= array_prototype_find; Which =:= array_prototype_find_index;
               Which =:= array_prototype_sort; Which =:= array_prototype_to_sorted;
               Which =:= array_prototype_flat_map; Which =:= array_from ->
            ?NATIVELY(A1, arc_interp_each_ffi:call(Which, A1, Token, This, Args),
                      call_general(Fn, St, ?ENV, Site, Args, This));
        _ when Which =:= array_prototype_values; Which =:= array_prototype_keys;
               Which =:= array_prototype_entries ->
            ?IF_DONE(arc_rt_iterators_ffi:made(A, Which, This));
        array_prototype_to_string when ?IS_HANDLE(This) ->
            ?IF_DONE(arc_rt_to_primitive_ffi:joined(A, This));
        array_constructor ->
            case arc_rt_plain_array_ffi:call(Which, A, Fn, Args) of
                {done, Made, A1} -> ?MADE(Made, A1);
                miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end.

of_keyed(Fn, St, ?ENV, Site, [Key | More] = Args, This, Token, Which) when ?IS_HANDLE(This) ->
    case ?CELL_AT(This) of
        {?SOBJECT_TAG, {Tag, _}, _, _, _, _}
          when Tag =:= ?MAPOBJ_TAG, Which =:= map_for_each;
               Tag =:= ?SETOBJ_TAG, Which =:= set_for_each ->
            ?NATIVELY(A1, arc_interp_each_ffi:entries(A1, Token, This, Args),
                      call_general(Fn, St, ?ENV, Site, Args, This));
        {?SOBJECT_TAG, {?MAPOBJ_TAG, Table}, _, _, _, _} = Cell ->
            K = arc_rt_val_ffi:map_key(Key),
            case Which of
                map_get ->
                    case Table of
                        {?APPENDED_TAG, #{K := V}, _, _, _, _} -> ?GO(?NEXT, V, St);
                        {?ORDERED_TAG, #{K := {_, V}}, _, _, _, _} -> ?GO(?NEXT, V, St);
                        _ when ?IS_FEW(Table) ->
                            case ?PLACE_IN_FEW(K, Table) of
                                0 -> ?GO(?NEXT, undefined, St);
                                At -> ?GO(?NEXT, element(At + 1, Table), St)
                            end;
                        _ -> ?GO(?NEXT, undefined, St)
                    end;
                map_has -> ?GO(?NEXT, ?TABLE_HAS(K, Table), St);
                map_set when More =/= [] ->
                    Table1 = arc_ordered_entries_ffi:insert(Table, K, hd(More)),
                    ?GO(?NEXT, This, St, with_table(A, This, Cell, Table1));
                map_delete -> ?DELETED(This, Cell, arc_ordered_entries_ffi:delete(Table, K));
                _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        {?SOBJECT_TAG, {?SETOBJ_TAG, Table}, _, _, _, _} = Cell ->
            K = arc_rt_val_ffi:map_key(Key),
            case Which of
                set_has -> ?GO(?NEXT, ?TABLE_HAS(K, Table), St);
                set_add when ?IN_MAP(K, element(?ORDERED_ENTRIES, Table)) ->
                    ?GO(?NEXT, This, St);
                set_add when not is_float(Key) ->
                    case ?IS_FEW(Table) andalso ?PLACE_IN_FEW(K, Table) > 0 of
                        true -> ?GO(?NEXT, This, St);
                        false ->
                            Table1 = arc_ordered_entries_ffi:insert(Table, K, Key),
                            ?GO(?NEXT, This, St, with_table(A, This, Cell, Table1))
                    end;
                set_delete -> ?DELETED(This, Cell, arc_ordered_entries_ffi:delete(Table, K));
                _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end;
of_keyed(Fn, St, ?ENV, Site, [] = Args, This, Token, Which)
  when Which =:= map_entries; Which =:= map_keys; Which =:= map_values;
       Which =:= set_values; Which =:= set_entries ->
    ?IF_DONE(arc_rt_iterators_ffi:made(A, Which, This));
of_keyed(Fn, St, ?ENV, Site, Args, This, Token, _) ->
    call_plain(Fn, St, ?ENV, Site, Args, This, Token).

of_weak(Fn, St, ?ENV, Site, [Key | More] = Args, This, Token, Which)
  when ?IS_HANDLE(This), ?IS_HANDLE(Key) ->
    case arena_get(This, ?CELLS(A)) of
        {?SOBJECT_TAG, {?WEAKMAPOBJ_TAG, Entries}, _, _, _, _} = Cell ->
            case Which of
                weak_map_get ->
                    case Entries of
                        #{Key := V} -> ?GO(?NEXT, V, St);
                        _ -> ?GO(?NEXT, undefined, St)
                    end;
                weak_map_has -> ?GO(?NEXT, ?IN_MAP(Key, Entries), St);
                weak_map_set when More =/= [] ->
                    Kind = {?WEAKMAPOBJ_TAG, Entries#{Key => hd(More)}},
                    ?GO(?NEXT, This, St, with_kind(A, This, Cell, Kind));
                weak_map_delete when ?IN_MAP(Key, Entries) ->
                    Kind = {?WEAKMAPOBJ_TAG, maps:remove(Key, Entries)},
                    ?GO(?NEXT, true, St, with_kind(A, This, Cell, Kind));
                weak_map_delete -> ?GO(?NEXT, false, St);
                _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        {?SOBJECT_TAG, {?WEAKSETOBJ_TAG, Entries}, _, _, _, _} = Cell ->
            case Which of
                weak_set_has -> ?GO(?NEXT, ?IN_MAP(Key, Entries), St);
                weak_set_add when ?IN_MAP(Key, Entries) -> ?GO(?NEXT, This, St);
                weak_set_add ->
                    Kind = {?WEAKSETOBJ_TAG, Entries#{Key => nil}},
                    ?GO(?NEXT, This, St, with_kind(A, This, Cell, Kind));
                weak_set_delete when ?IN_MAP(Key, Entries) ->
                    Kind = {?WEAKSETOBJ_TAG, maps:remove(Key, Entries)},
                    ?GO(?NEXT, true, St, with_kind(A, This, Cell, Kind));
                weak_set_delete -> ?GO(?NEXT, false, St);
                _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end;
of_weak(Fn, St, ?ENV, Site, Args, This, Token, _) ->
    call_plain(Fn, St, ?ENV, Site, Args, This, Token).

of_data_view(Fn, St, ?ENV, Site, [Idx | More] = Args, This, Token, Which) when ?IS_HANDLE(This) ->
    case arena_get(This, ?CELLS(A)) of
        {?SOBJECT_TAG, {?DATAVIEWOBJ_TAG, Buf, _, _} = View, _, _, _, _} ->
            Held = arena_get(Buf, ?CELLS(A)),
            case {Which, More} of
                {{data_view_get, Element}, _} ->
                    case arc_rt_data_view_ffi:get(Held, View, Element, Idx, More) of
                        miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
                        V -> ?GO(?NEXT, V, St)
                    end;
                {{data_view_set, Element}, [V | More1]} ->
                    case arc_rt_data_view_ffi:set(Held, View, Element, Idx, V, More1) of
                        miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
                        Held1 ->
                            Cells = arc_rt_arena_ffi:set(Buf, Held1, ?CELLS(A)),
                            ?GO(?NEXT, undefined, St, A#agent{cells = Cells})
                    end;
                _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end;
of_data_view(Fn, St, ?ENV, Site, Args, This, Token, _) ->
    dispatch(Fn, St, ?ENV, Site, Args, This, Token).

of_number(Fn, St, ?ENV, Site, Args, This, Token, Which) ->
    case Which of
        number_prototype_to_string when Args =:= [], ?IS_NUM(This) ->
            ?GO(?NEXT, arc_rt_ops_ffi:str_of(This), St);
        number_constructor ->
            case Args of
                [V | _] when ?IS_NUM(V) -> ?GO(?NEXT, V, St);
                [V | _] when ?IS_COERCIBLE(V) -> ?GO(?NEXT, arc_rt_ops_ffi:plus(V), St);
                _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        _ -> number_kernel(Fn, St, ?ENV, Site, Args, This, Token, Which)
    end.

number_kernel(Fn, St, ?ENV, Site, [_ | _] = Args, This, Token, Which) ->
    case arc_rt_number_ffi:kernel(Which, This, Args) of
        miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
        V -> ?GO(?NEXT, V, St)
    end;
number_kernel(Fn, St, ?ENV, Site, Args, This, Token, _) ->
    dispatch(Fn, St, ?ENV, Site, Args, This, Token).

of_object(Fn, St, ?ENV, Site, Args, This, Token, Which) ->
    case Args of
        [Key] when Which =:= object_prototype_has_own_property ->
            has_own(Fn, St, ?ENV, Site, Args, This, Token, This, Key);
        [Of, Key | _] when Which =:= object_has_own ->
            has_own(Fn, St, ?ENV, Site, Args, This, Token, Of, Key);
        [Object | _] when Which =:= object_constructor, ?IS_HANDLE(Object) ->
            ?GO(?NEXT, Object, St);
        [Object | _] when Which =:= object_entries, ?IS_LOOPED(Site) ->
            case arc_rt_iteration_ffi:start_rows(A, Object) of
                miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
                {learned, Record, Lesson} ->
                    ?GO(?NEXT, Record, St, arc_rt_iteration_ffi:learn(A, Lesson));
                Record -> ?GO(?NEXT, Record, St)
            end;
        _ when Which =:= object_prototype_to_string ->
            to_primitive(Fn, St, ?ENV, Site, Args, This, Token);
        _ when Which =:= object_prototype_is_prototype_of;
               Which =:= object_prototype_property_is_enumerable ->
            ?IF_DONE(arc_rt_object_calls_ffi:of_this(Which, A, This, Args));
        _ -> ?IF_DONE(arc_rt_object_calls_ffi:object(Which, A, Args))
    end.

of_reflect(Fn, St, ?ENV, Site, Args, This, Token, Which) ->
    case Args of
        [Of, Key | _] when Which =:= reflect_get, ?IS_HANDLE(Of) ->
            ?UNLESS_MISS(arc_interp_prop_ffi:get_elem(A, Of, Key));
        [Of, Key | _] when Which =:= reflect_has ->
            ?UNLESS_MISS(arc_rt_has_ffi:has_property(A, Key, Of));
        [Of, Key, V | On] when Which =:= reflect_set, On =:= [] orelse hd(On) =:= Of ->
            case arc_interp_prop_ffi:put_elem(A, Of, Key, V) of
                miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
                A1 -> ?GO(?NEXT, true, St, A1)
            end;
        [Target, This1, List | _] when Which =:= reflect_apply, ?IS_HANDLE(Target) ->
            case arc_interp_ffi:list_from_array_like(A, List) of
                miss -> call_general(Fn, St, ?ENV, Site, Args, This);
                Args1 -> call(Target, St, ?ENV, Site, Args1, This1)
            end;
        [Of, List | More] when Which =:= reflect_construct ->
            NewTarget = case More of
                [] -> Of;
                [Other | _] -> Other
            end,
            case constructs(A, Of) andalso constructs(A, NewTarget)
                 andalso arc_interp_ffi:list_from_array_like(A, List) of
                Args1 when is_list(Args1) -> construct(Of, St, ?ENV, Site, Args1, NewTarget);
                _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
            end;
        %% it finds what it calls before a frame for it is there
        _ when Which =:= reflect_apply -> call_general(Fn, St, ?ENV, Site, Args, This);
        _ -> ?IF_DONE(arc_rt_object_calls_ffi:reflect(Which, A, Args))
    end.

%% whether it is a function that can be called with new, as plain as they come
constructs(A, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, ?CELLS(A)) of
        {?SOBJECT_TAG, #bytecode_fn{template = #func_template{is_constructor = Is}}, _, _, _, _} ->
            Is;
        {?SOBJECT_TAG, {?NATIVEFN_TAG, _, _, _, Is, _}, _, _, _, _} -> Is;
        _ -> false
    end;
constructs(_, _) -> false.

has_own(Fn, St, ?ENV, Site, Args, This, Token, Of, Key) ->
    case arc_rt_has_ffi:has_own(A, Of, Key) of
        miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
        Has -> ?GO(?NEXT, Has, St)
    end.

of_function(Fn, St, ?ENV, Site, Args, This, Token, Which) ->
    case Which of
        %% §20.2.3.3 function.prototype.call
        function_call ->
            case Args of
                [This1 | Args1] -> call(This, St, ?ENV, Site, Args1, This1);
                [] -> call(This, St, ?ENV, Site, [], undefined)
            end;
        %% §20.2.3.1 function.prototype.apply
        function_apply ->
            case Args of
                [This1, List | _] ->
                    case arc_interp_ffi:list_from_array_like(A, List) of
                        miss -> call_general(Fn, St, ?ENV, Site, Args, This);
                        Args1 -> call(This, St, ?ENV, Site, Args1, This1)
                    end;
                _ -> call_general(Fn, St, ?ENV, Site, Args, This)
            end;
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end.

%% typed arrays and ArrayBuffer
of_bytes(Fn, St, ?ENV, Site, Args, This, {typed_array_n, Which} = Token)
  when Which =:= typed_array_prototype_map; Which =:= typed_array_prototype_filter;
       Which =:= typed_array_prototype_for_each; Which =:= typed_array_prototype_reduce;
       Which =:= typed_array_prototype_some; Which =:= typed_array_prototype_every;
       Which =:= typed_array_prototype_find; Which =:= typed_array_prototype_find_index;
       Which =:= typed_array_from, tl(Args) =/= [] ->
    ?NATIVELY(A1, arc_interp_typed_each_ffi:call(Which, A1, Token, This, Args),
              call_general(Fn, St, ?ENV, Site, Args, This));
of_bytes(Fn, St, ?ENV, Site, Args, This, Token) ->
    ?PLAINLY(arc_rt_typed_calls_ffi:method(A, Token, This, Args)).

of_promise(Fn, St, ?ENV, Site, Args, This, Token) ->
    Made = case Args of
        _ when Token =:= ?TOKEN_PROMISE_THEN -> arc_rt_async_ffi:quick_then(A, This, Args);
        [OnRejected | _] when Token =:= ?TOKEN_PROMISE_CATCH ->
            arc_rt_async_ffi:quick_catch(A, This, OnRejected);
        _ -> ?NONE
    end,
    case Made of
        {?SOME, {Child, A1}} -> ?MADE(Child, A1);
        ?NONE -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end.

locale_compare(_, St, ?ENV, Site, [That], This, _) when ?IS_STR(This), ?IS_STR(That) ->
    Order = 'arc@rt@builtins@intl_collate':default_compare(arc_rt_js_string_ffi:text(This),
                                                           arc_rt_js_string_ffi:text(That)),
    ?GO(?NEXT, Order, St);
locale_compare(Fn, St, ?ENV, Site, Args, This, Token) ->
    dispatch(Fn, St, ?ENV, Site, Args, This, Token).

call_next(Fn, St, ?ENV, Site, Args, This, Token) when ?IS_HANDLE(This) ->
    Cell = arena_get(This, ?CELLS(A)),
    case ?CORE:waiting(Cell, F) of
        #suspended_frame{} = Waits ->
            Sent = case Args of
                [First | _] -> First;
                [] -> undefined
            end,
            Saved = ?SAVED({step_of, This, iter_result_object, ?NEXT}),
            ?CORE:run_body(This, Cell, Waits, Sent, Saved, F#frame.began, F#frame.depth, A);
        _ -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end;
call_next(Fn, St, ?ENV, Site, Args, This, Token) ->
    dispatch(Fn, St, ?ENV, Site, Args, This, Token).

with_kind(#agent{cells = Cells} = A, H, {Tag, _, Proto, Props, Els, Extensible}, Kind) ->
    Cell = {Tag, Kind, Proto, Props, Els, Extensible},
    A#agent{cells = arc_rt_arena_ffi:set(H, Cell, Cells)}.

with_table(A, H, {_, {Tag, Was}, _, _, _, _} = Cell, Table) ->
    ?TABLE_GROWN(with_kind(A, H, Cell, {Tag, Table}), Was, Table).

call_plain(Fn, St, ?ENV, Site, Args, This, Token) ->
    case 'arc@rt@builtins':plain_answer(A, Token, This, Args) of
        {?SOME, V} -> ?GO(?NEXT, V, St);
        ?NONE -> dispatch(Fn, St, ?ENV, Site, Args, This, Token)
    end.

dispatch(Fn, St, ?ENV, Site, Args, This, Token) ->
    ?NATIVELY(A1, 'arc@rt@builtins':dispatch_native(A1, Token, This, Args),
              call_general(Fn, St, ?ENV, Site, Args, This)).

of_date(Fn, St, ?ENV, Site, Args, This, Token)
  when Token =:= ?TOKEN_DATE_VALUE_OF; Token =:= ?TOKEN_DATE_GET_TIME ->
    to_primitive(Fn, St, ?ENV, Site, Args, This, Token);
of_date(Fn, St, ?ENV, Site, [], This, {_, Which} = Token) when Which =/= date_now ->
    call_plain(Fn, St, ?ENV, Site, [], This, Token);
of_date(Fn, St, ?ENV, Site, Args, This, {_, Which} = Token) ->
    ?IF_DONE(arc_rt_date_set_ffi:set(A, Which, This, Args)).

%% a method that tells what an object is as a primitive
to_primitive(Fn, St, ?ENV, Site, Args, This, Token) ->
    case arc_rt_to_primitive_ffi:method(A, This, Token) of
        miss -> dispatch(Fn, St, ?ENV, Site, Args, This, Token);
        V -> ?GO(?NEXT, V, St)
    end.

of_json(Fn, St, ?ENV, Site, [S], This, _, {json_parse, Realm})
  when ?IS_STR(S), Realm =:= element(?REALM_ID, A#agent.realm) ->
    parse_json(Fn, St, ?ENV, Site, S, This);
of_json(Fn, St, ?ENV, Site, Args, This, _, {json_stringify, Realm} = Which)
  when Realm =:= element(?REALM_ID, A#agent.realm) ->
    ?NATIVELY(A1, arc_rt_string_ffi:made(stringified(A1, Args, Realm), Which),
              call_general(Fn, St, ?ENV, Site, Args, This));
of_json(Fn, St, ?ENV, Site, Args, This, Token, _) ->
    dispatch(Fn, St, ?ENV, Site, Args, This, Token).

stringified(A, [V], _) -> ?JSON_WRITE:stringify_alone(A, V);
stringified(A, Args, Realm) -> ?JSON_WRITE:stringify(A, Args, Realm).

%% §25.5.1 with no reviver. only text with an error in it needs the preparation
parse_json(Fn, St, ?ENV, Site, S, This) ->
    Text = arc_rt_js_string_ffi:text(S),
    case arc_rt_json_ffi:plain_parse(A, Text) of
        {parsed, V, A1} -> ?MADE(V, A1);
        parse_miss ->
            ?NATIVELY(A1, 'arc@rt@builtins@json':parse_unusual(A1, Text),
                      call_general(Fn, St, ?ENV, Site, [S], This))
    end.

%% a call that takes the general path unless it is of an async function
call_async(Fn, St, ?ENV, Site, Args, This,
           #s_closure{template = #func_template{code = ?CODE({async, Takes}, _, _, _)}} = Closure) ->
    case ?BOUND_THIS(Takes, This) of
        miss -> call_general(Fn, St, ?ENV, Site, Args, This);
        This1 ->
            ?NATIVELY(A1, started(Fn, Closure, This1, Args, A1),
                      call_general(Fn, St, ?ENV, Site, Args, This))
    end;
call_async(Fn, St, ?ENV, Site, Args, This, _) -> call_general(Fn, St, ?ENV, Site, Args, This).

%% §27.7.5.1 runs an async function until it first waits, a run of its own, and gives
%% its promise
started(Fn, #s_closure{template = Template, env = Env, home_object = Home, unit = Unit}, This, Args,
        #agent{next_id = Began, call_depth = Depth, frames = Frames, gc_at = Due} = A) ->
    ?CODE(_, Entry, Start, Table) = Template#func_template.code,
    {Step, A2} = try Entry(This, Args, ?CALLEE_FRAME(direct, Depth + 1), Env, A, ?FAR, Table, Fn,
                           Home, undefined, Start) of
        [V | A1] -> {{step_return, V}, A1};
        Outcome -> 'arc@interp@resume':step_ended(A, Outcome)
    catch
        error:?JS_THROW(A1, Thrown) -> {{step_throw, Thrown}, A1}
    end,
    'arc@rt@async':started(A2#agent{call_depth = Depth, frames = Frames,
                                     gc_at = ?DUE_AFTER(Due, A2)}, Step).

%% a loop that only calls has no safepoint, and neither has every callee
call_general(Fn, St, ?ENV, Site, Args, This)
  when ?MAY_COLLECT(A, F) ->
    A1 = ?CORE:collected([Fn, This | Args] ++ St, ?ENV, ?PC1 - 1),
    step_into(Fn, St, F, L, A1, ?FAR, C, ?RS, Site, Args, This);
call_general(Fn, St, ?ENV, Site, Args, This) ->
    step_into(Fn, St, ?ENV, Site, Args, This).

step_into(Fn, St, ?ENV, Site, Args, This) ->
    Pc = ?PC1 - 1,
    State = #state{agent = 'arc@interp@frames':sync(F, A, Pc), pc = Pc, stack = St,
                   locals = L, frame = F},
    Called = 'arc@interp@call':call_from(State, Fn, This, Args, St, ?MODE >= ?KEEP_NOTHING),
    ?CORE:stepped(Called, ?KEPT, ?NEXT, Pc, c).

%% Enter, which goes into Fn, left at Place as Id, to make an object for Target, when Is
%% is so
-define(CONSTRUCT_KNOWN(Is, Enter, Fn, Target, St, Args, Else),
        case element(Place, ?CALLEES(A)) of
            {Id, Fn, _, Template, Env, Home, _, Unit, Entry, Start, Table} when Is ->
                Realm = Unit#unit.realm,
                case F of
                    #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}}
                      when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH -> Enter;
                    _ -> construct(Fn, St, ?ENV, Site, Args, Target)
                end;
            _ -> Else
        end).
%% a base constructor is given the object, whose prototype Made has as a home object
-define(ENTER_BASE(Fn, Target, Made, St, Args),
        begin
            #agent{cells = Cells, next_id = This} = A,
            Cell = {?RECEIVER_HELD, Made},
            A1 = A#agent{cells = arc_rt_arena_ffi:set(This, Cell, Cells), next_id = This + 1},
            F1 = ?CALLEE_FRAME(?SAVED_BY(Mode, {instance, This}), Depth + 1),
            ?BRING(This, Cell),
            Entry(This, Args, F1, Env, A1, ?NEAR1, Table, Fn, Home, Target, Start)
        end).
-define(ENTER_DERIVED(Fn, Target, St, Args),
        begin
            F1 = ?CALLEE_FRAME(?SAVED_BY(Mode, any_value), Depth + 1),
            Entry(js_tdz, Args, F1, Env, A, ?NEAR, Table, Fn, Home, Target, Start)
        end).
%% `new` of what is likely a class or function that makes its own object and has been
%% through at_home/3
-define(NEW_LIKELY(Fn, St, Args),
        case ?IS_HANDLE(Fn) andalso arena_get(Fn, ?CELLS(A)) of
            {?SOBJECT_TAG,
             #bytecode_fn{template = #func_template{is_constructor = true,
                                                    is_derived_constructor = false,
                                                    code = ?CODE(_, Entry, Start, Table)} = Template,
                          env = Env, home_object = {?SOME, Proto} = Home,
                          unit = #unit{realm = Realm} = Unit},
             _, #{?KEY_ID(?PROTOTYPE_KEY) := [Proto | _]}, _, _} ->
                case F of
                    #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}}
                      when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
                        ?ENTER_BASE(Fn, Fn, Home, St, Args);
                    _ -> construct(Fn, St, ?ENV, Site, Args, Fn)
                end;
            _ -> construct(Fn, St, ?ENV, Site, Args, Fn)
        end).
-define(NEW_BASE(Fn, St, Args),
        ?CONSTRUCT_KNOWN(element(1, Home) =:= ?SOME, ?ENTER_BASE(Fn, Fn, Home, St, Args),
                         Fn, Fn, St, Args, ?NEW_LIKELY(Fn, St, Args))).
-define(NEW_DERIVED(Fn, St, Args),
        ?CONSTRUCT_KNOWN(true, ?ENTER_DERIVED(Fn, Fn, St, Args), Fn, Fn, St, Args,
                         construct(Fn, St, ?ENV, Site, Args, Fn))).
call_new(0, {Next, Pc1, _, Mode} = Site, {makes, base, Place, Id}) ->
    fun(T, St, ?ENV) -> ?NEW_BASE(T, St, []) end;
call_new(1, {Next, Pc1, _, Mode} = Site, {makes, base, Place, Id}) ->
    fun(T, [Fn | St], ?ENV) -> ?NEW_BASE(Fn, St, [T]) end;
call_new(2, {Next, Pc1, _, Mode} = Site, {makes, base, Place, Id}) ->
    fun(T, [X, Fn | St], ?ENV) -> ?NEW_BASE(Fn, St, [X, T]) end;
call_new(3, {Next, Pc1, _, Mode} = Site, {makes, base, Place, Id}) ->
    fun(T, [Y, X, Fn | St], ?ENV) -> ?NEW_BASE(Fn, St, [X, Y, T]) end;
call_new(4, {Next, Pc1, _, Mode} = Site, {makes, base, Place, Id}) ->
    fun(T, [Z, Y, X, Fn | St], ?ENV) -> ?NEW_BASE(Fn, St, [X, Y, Z, T]) end;
call_new(5, {Next, Pc1, _, Mode} = Site, {makes, base, Place, Id}) ->
    fun(T, [W, Z, Y, X, Fn | St], ?ENV) -> ?NEW_BASE(Fn, St, [X, Y, Z, W, T]) end;
call_new(0, {Next, Pc1, _, Mode} = Site, {makes, derived, Place, Id}) ->
    fun(T, St, ?ENV) -> ?NEW_DERIVED(T, St, []) end;
call_new(1, {Next, Pc1, _, Mode} = Site, {makes, derived, Place, Id}) ->
    fun(T, [Fn | St], ?ENV) -> ?NEW_DERIVED(Fn, St, [T]) end;
call_new(2, {Next, Pc1, _, Mode} = Site, {makes, derived, Place, Id}) ->
    fun(T, [X, Fn | St], ?ENV) -> ?NEW_DERIVED(Fn, St, [X, T]) end;
call_new(3, {Next, Pc1, _, Mode} = Site, {makes, derived, Place, Id}) ->
    fun(T, [Y, X, Fn | St], ?ENV) -> ?NEW_DERIVED(Fn, St, [X, Y, T]) end;
call_new(4, {Next, Pc1, _, Mode} = Site, {makes, derived, Place, Id}) ->
    fun(T, [Z, Y, X, Fn | St], ?ENV) -> ?NEW_DERIVED(Fn, St, [X, Y, Z, T]) end;
call_new(5, {Next, Pc1, _, Mode} = Site, {makes, derived, Place, Id}) ->
    fun(T, [W, Z, Y, X, Fn | St], ?ENV) -> ?NEW_DERIVED(Fn, St, [X, Y, Z, W, T]) end;
call_new(Arity, Site, _) -> call_new(Arity, Site).

call_new(0, {Next, Pc1, _, Mode} = Site) ->
    fun(T, St, ?ENV) -> ?NEW_LIKELY(T, St, []) end;
call_new(1, {Next, Pc1, _, Mode} = Site) ->
    fun(T, [Fn | St], ?ENV) -> ?NEW_LIKELY(Fn, St, [T]) end;
call_new(2, {Next, Pc1, _, Mode} = Site) ->
    fun(T, [X, Fn | St], ?ENV) -> ?NEW_LIKELY(Fn, St, [X, T]) end;
call_new(3, {Next, Pc1, _, Mode} = Site) ->
    fun(T, [Y, X, Fn | St], ?ENV) -> ?NEW_LIKELY(Fn, St, [X, Y, T]) end;
call_new(4, {Next, Pc1, _, Mode} = Site) ->
    fun(T, [Z, Y, X, Fn | St], ?ENV) -> ?NEW_LIKELY(Fn, St, [X, Y, Z, T]) end;
call_new(5, {Next, Pc1, _, Mode} = Site) ->
    fun(T, [W, Z, Y, X, Fn | St], ?ENV) -> ?NEW_LIKELY(Fn, St, [X, Y, Z, W, T]) end;
call_new(Arity, Site) ->
    ?FN -> new_popping(T, St, ?ENV, Site, [T], Arity - 1) end.

new_popping(_, [Fn | St], ?ENV, Site, Args, 0) ->
    construct(Fn, St, ?ENV, Site, Args, Fn);
new_popping(T, [X | St], ?ENV, Site, Args, Left) ->
    new_popping(T, St, ?ENV, Site, [X | Args], Left - 1).

%% super(): Target is the class that an object was last made for here
-define(SUPER_BASE(Fn, NewTarget, St, Args),
        ?CONSTRUCT_KNOWN(NewTarget =:= Target, ?ENTER_BASE(Fn, NewTarget, Made, St, Args),
                         Fn, NewTarget, St, Args,
                         construct(Fn, St, ?ENV, Site, Args, NewTarget))).
-define(SUPER_DERIVED(Fn, NewTarget, St, Args),
        ?CONSTRUCT_KNOWN(NewTarget =:= Target, ?ENTER_DERIVED(Fn, NewTarget, St, Args),
                         Fn, NewTarget, St, Args,
                         construct(Fn, St, ?ENV, Site, Args, NewTarget))).
call_constructor(0, {Next, Pc1, _, Mode} = Site, {supers, base, Place, Id, Target, Made}) ->
    fun(T, [Fn | St], ?ENV) -> ?SUPER_BASE(Fn, T, St, []) end;
call_constructor(1, {Next, Pc1, _, Mode} = Site, {supers, base, Place, Id, Target, Made}) ->
    fun(T, [To, Fn | St], ?ENV) -> ?SUPER_BASE(Fn, To, St, [T]) end;
call_constructor(2, {Next, Pc1, _, Mode} = Site, {supers, base, Place, Id, Target, Made}) ->
    fun(T, [X, To, Fn | St], ?ENV) -> ?SUPER_BASE(Fn, To, St, [X, T]) end;
call_constructor(3, {Next, Pc1, _, Mode} = Site, {supers, base, Place, Id, Target, Made}) ->
    fun(T, [Y, X, To, Fn | St], ?ENV) -> ?SUPER_BASE(Fn, To, St, [X, Y, T]) end;
call_constructor(0, {Next, Pc1, _, Mode} = Site, {supers, derived, Place, Id, Target, _}) ->
    fun(T, [Fn | St], ?ENV) -> ?SUPER_DERIVED(Fn, T, St, []) end;
call_constructor(1, {Next, Pc1, _, Mode} = Site, {supers, derived, Place, Id, Target, _}) ->
    fun(T, [To, Fn | St], ?ENV) -> ?SUPER_DERIVED(Fn, To, St, [T]) end;
call_constructor(2, {Next, Pc1, _, Mode} = Site, {supers, derived, Place, Id, Target, _}) ->
    fun(T, [X, To, Fn | St], ?ENV) -> ?SUPER_DERIVED(Fn, To, St, [X, T]) end;
call_constructor(3, {Next, Pc1, _, Mode} = Site, {supers, derived, Place, Id, Target, _}) ->
    fun(T, [Y, X, To, Fn | St], ?ENV) -> ?SUPER_DERIVED(Fn, To, St, [X, Y, T]) end;
call_constructor(Arity, Site, _) ->
    ?FN -> constructor_popping(T, [T | St], ?ENV, Site, [], Arity) end.

call_constructor_spread(1, {Next, Pc1, _, Mode} = Site, {supers, base, Place, Id, Target, Made}) ->
    fun(T, [To, Fn | St], ?ENV) when is_list(T) -> ?SUPER_BASE(Fn, To, St, T);
       (T, [To, Fn | St], ?ENV) -> construct(Fn, St, ?ENV, Site, [T], To)
    end;
call_constructor_spread(1, {Next, Pc1, _, Mode} = Site, {supers, derived, Place, Id, Target, _}) ->
    fun(T, [To, Fn | St], ?ENV) when is_list(T) -> ?SUPER_DERIVED(Fn, To, St, T);
       (T, [To, Fn | St], ?ENV) -> construct(Fn, St, ?ENV, Site, [T], To)
    end;
call_constructor_spread(1, Site, _) ->
    ?FN ->
        [NewTarget, Fn | St1] = St,
        construct(Fn, St1, ?ENV, Site, arguments(T), NewTarget)
    end;
call_constructor_spread(Count, Site, _) ->
    ?FN ->
        {Args, [NewTarget, Fn | St1]} = ?CORE:values_of(Count - 1, St, arguments(T)),
        construct(Fn, St1, ?ENV, Site, Args, NewTarget)
    end.

constructor_popping(_, [NewTarget, Fn | St], ?ENV, Site, Args, 0) ->
    construct(Fn, St, ?ENV, Site, Args, NewTarget);
constructor_popping(T, [X | St], ?ENV, Site, Args, Left) ->
    constructor_popping(T, St, ?ENV, Site, [X | Args], Left - 1).

%% §10.2.2 construct
construct(Fn, St, ?ENV, Site, Args, NewTarget) when ?IS_HANDLE(Fn) ->
    #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}} = F,
    #agent{cells = Cells, next_id = Id} = A,
    case arena_get(Fn, Cells) of
        {?SOBJECT_TAG,
         #bytecode_fn{template = #func_template{code = Code} = Template, env = Env,
                      home_object = Home, unit = #unit{realm = Realm} = Unit},
         _, Props, _, _}
          when Template#func_template.is_constructor, is_integer(Depth), 0 =< Depth,
               Depth < ?MAX_CALL_DEPTH ->
            case Code of
                ?CODE(_, Entry, Start, Table)
                  when Template#func_template.is_derived_constructor ->
                    F1 = ?CALLEE_FRAME(?SAVED(any_value), Depth + 1),
                    Entry(js_tdz, Args, F1, Env, A, ?NEAR, Table, Fn, Home, NewTarget,
                          Start);
                ?CODE(_, Entry, Start, Table) ->
                    Made = case NewTarget of
                        Fn -> made_with(Props, Home);
                        _ -> made_for(A, NewTarget)
                    end,
                    case Made of
                        %% §10.1.13
                        {?SOME, _} ->
                            Cell = {?RECEIVER_HELD, Made},
                            A1 = A#agent{cells = arc_rt_arena_ffi:set(Id, Cell, Cells),
                                         next_id = Id + 1},
                            F1 = ?CALLEE_FRAME(?SAVED({instance, Id}), Depth + 1),
                            ?BRING(Id, Cell),
                            Entry(Id, Args, F1, Env, A1, ?NEAR1, Table, Fn, Home, NewTarget,
                                  Start);
                        _ when ?IS_HANDLE(Made), not Template#func_template.is_class_constructor ->
                            construct(Fn, St, F, L, at_home(A, Fn, Made), ?FAR, C, ?RS, Site,
                                      Args, NewTarget);
                        _ -> construct_general(Fn, St, ?ENV, Site, Args, NewTarget)
                    end;
                {} ->
                    {_, A1} = 'arc@interp@thread':settle(A, Fn, Template),
                    construct(Fn, St, F, L, A1, ?FAR, C, ?RS, Site, Args, NewTarget)
            end;
        {?SOBJECT_TAG, {?NATIVEFN_TAG, Token, _, _, true, _}, _, _, _, _} ->
            construct_native(Fn, St, ?ENV, Site, Args, NewTarget, Token);
        _ -> construct_general(Fn, St, ?ENV, Site, Args, NewTarget)
    end;
construct(Fn, St, ?ENV, Site, Args, NewTarget) ->
    construct_general(Fn, St, ?ENV, Site, Args, NewTarget).

%% a class constructor's home object is its prototype, so what it makes can all
%% share the one term. any other constructor has no use for a home object, and
%% is given its prototype as one for the same end
-compile({inline, [made_with/2]}).
made_with(Props, Home) ->
    case Props of
        #{?KEY_ID(?PROTOTYPE_KEY) := [Proto | _]} when ?IS_HANDLE(Proto) ->
            case Home of
                {?SOME, Proto} -> Home;
                _ -> Proto
            end;
        _ -> miss
    end.

made_for(A, NewTarget) when ?IS_HANDLE(NewTarget) ->
    Made = case arc_rt_arena_ffi:get(NewTarget, ?CELLS(A)) of
        {?SOBJECT_TAG, #bytecode_fn{home_object = Home}, _, Props, _, _} ->
            made_with(Props, Home);
        _ -> miss
    end,
    case Made of
        {?SOME, _} -> Made;
        _ ->
            case arc_interp_prop_ffi:get_field(A, NewTarget, ?PROTOTYPE_KEY) of
                Proto when ?IS_HANDLE(Proto) -> {?SOME, Proto};
                _ -> miss
            end
    end.

at_home(#agent{cells = Cells} = A, H, Proto) ->
    Cell = arc_rt_arena_ffi:get(H, Cells),
    with_kind(A, H, Cell, (element(?SOBJECT_KIND, Cell))#bytecode_fn{home_object = {?SOME, Proto}}).

construct_native(Fn, St, ?ENV, Site, [Executor | _] = Args, Fn, ?TOKEN_PROMISE = Token)
  when ?IS_HANDLE(Executor) ->
    Cell = arena_get(Executor, ?CELLS(A)),
    case closure_in(Cell) =/= none andalso element(?REALM_PROMISE, A#agent.realm) of
        {?BUILTINPAIR_TAG, _, Fn, _} ->
            ?NATIVELY(A1, new_promise(A1, Executor, Cell),
                      construct_general(Fn, St, ?ENV, Site, Args, Fn));
        _ -> construct_any(Fn, St, ?ENV, Site, Args, Fn, Token)
    end;
construct_native(Fn, St, ?ENV, Site, Args, Fn, {Group, Which} = Token)
  when Group =:= map_n; Group =:= set_n ->
    Realm = A#agent.realm,
    Class = case Group of
        map_n -> element(?REALM_MAP, Realm);
        set_n -> element(?REALM_SET, Realm)
    end,
    case Class of
        {?BUILTINPAIR_TAG, _, Fn, _} ->
            case arc_rt_new_table_ffi:new(Which, A, Args) of
                {Made, A1} -> ?MADE(Made, A1);
                miss -> construct_any(Fn, St, ?ENV, Site, Args, Fn, Token)
            end;
        _ -> construct_any(Fn, St, ?ENV, Site, Args, Fn, Token)
    end;
construct_native(Fn, St, ?ENV, Site, Args, Fn,
                 {typed_array_n, {typed_array_constructor, Kind}} = Token) ->
    case arc_rt_typed_calls_ffi:new(A, Kind, Fn, Args) of
        {Made, A1} -> ?MADE(Made, A1);
        not_plain -> construct_any(Fn, St, ?ENV, Site, Args, Fn, Token)
    end;
construct_native(Fn, St, ?ENV, Site, Args, Fn, {array_n, array_constructor} = Token) ->
    case arc_rt_plain_array_ffi:call(array_constructor, A, Fn, Args) of
        {done, Made, A1} -> ?MADE(Made, A1);
        miss -> construct_any(Fn, St, ?ENV, Site, Args, Fn, Token)
    end;
construct_native(Fn, St, ?ENV, Site, Args, NewTarget, Token) ->
    construct_any(Fn, St, ?ENV, Site, Args, NewTarget, Token).

construct_any(Fn, St, ?ENV, Site, Args, NewTarget, Token) ->
    ?NATIVELY(A1, 'arc@rt@builtins':dispatch_native_construct(A1, Token, Args, NewTarget),
              construct_general(Fn, St, ?ENV, Site, Args, NewTarget)).

-define(WITH_RESOLVE(Id, FnProto, Cells),
        arc_rt_arena_ffi:set(Id + 1, settles({?PROMISERESOLVEFN_TAG, Id, 0}, FnProto), Cells)).

%% §27.2.3.1 promise. The functions that settle it come right after it, those that the
%% executor can get hold of
new_promise(#agent{cells = Cells, next_id = Id, realm = Realm} = A, Executor, Cell) ->
    FnProto = ?REALM_SHARES(?REALMSHARED_FUNCTION_PROTO, Realm),
    Promise = {?SPROMISE_TAG, ?STAGE_PENDING, ?REALM_SHARES(?REALMSHARED_PROMISE_PROTO, Realm), []},
    Cells1 = arc_rt_arena_ffi:set(Id, Promise, Cells),
    {Args, Next, Cells2} = case hears_of(Cell) of
        0 -> {[], Id + 1, Cells1};
        1 -> {[Id + 1], Id + 2, ?WITH_RESOLVE(Id, FnProto, Cells1)};
        _ ->
            Reject = settles({?PROMISEREJECTFN_TAG, Id, 0}, FnProto),
            {[Id + 1, Id + 2], Id + 3,
             arc_rt_arena_ffi:set(Id + 2, Reject, ?WITH_RESOLVE(Id, FnProto, Cells1))}
    end,
    try call_bytecode(A#agent{cells = Cells2, next_id = Next}, Executor, Cell, undefined, Args) of
        {_, A2} -> {Id, A2}
    catch
        error:?JS_THROW(A2, Thrown) ->
            {_, A3} = 'arc@rt@async':promise_reject_fn(A2, Id, 0, [Thrown]),
            {Id, A3}
    end.

%% how many of its arguments at most the function in Cell can tell were given
hears_of(Cell) ->
    case (closure_in(Cell))#s_closure.template of
        #func_template{arity = Arity, code = ?CODE(_, _, _, Table)}
          when not element(?TABLE_READS_ARGUMENTS, Table) -> Arity;
        _ -> many
    end.

%% as arc@rt@call:native_new makes it
-compile({inline, [settles/2]}).
settles(Token, Proto) ->
    {?SOBJECT_TAG, {?NATIVEFN_TAG, Token, <<>>, 1, false, {?BIRTHPENDING_TAG, ?NONE}}, Proto, #{},
     ?ELEMS_NONE, true}.

construct_general(Fn, St, ?ENV, Site, Args, NewTarget) ->
    Pc = ?PC1 - 1,
    State = #state{agent = 'arc@interp@frames':sync(F, A, Pc), pc = Pc, stack = St,
                   locals = L, frame = F},
    ?CORE:stepped('arc@interp@call':construct(State, Fn, Args, St, NewTarget), ?KEPT, ?NEXT, Pc, c).

%% §10.2.1 call from a builtin, a run of its own. Cell is Fn's
call_bytecode(#agent{call_depth = Depth, realm = Running} = A0, Fn, Cell, This, Args) ->
    #s_closure{template = Template0, env = Env, home_object = Home,
               unit = #unit{realm = Realm} = Unit} = Closure = closure_in(Cell),
    {Template, A} = case Template0#func_template.code of
        {} when element(?REALM_ID, Running) =:= Realm ->
            'arc@interp@thread':for_call(A0, Fn, Template0);
        _ -> {Template0, A0}
    end,
    case Template#func_template.code of
        ?CODE({async, Takes}, _, _, _) when element(?REALM_ID, Running) =:= Realm ->
            run_async(A, Fn, Closure#s_closure{template = Template}, Takes, This, Args);
        ?CODE(Takes, Entry, Start, Table)
          when element(?REALM_ID, Running) =:= Realm, is_integer(Depth), 0 =< Depth,
               Depth < ?MAX_CALL_DEPTH ->
            case ?BOUND_THIS(Takes, This) of
                miss -> 'arc@interp@entry':call_general(A, Fn, This, Args);
                This1 -> run(A, Fn, This1, Args, Template, Env, Home, Unit, Entry, Start, Table)
            end;
        _ -> 'arc@interp@entry':call_general(A, Fn, This, Args)
    end.

run_async(#agent{call_depth = Depth} = A, Fn, Closure, Takes, This, Args)
  when Depth < ?MAX_CALL_DEPTH ->
    case ?BOUND_THIS(Takes, This) of
        miss -> 'arc@interp@entry':call_general(A, Fn, This, Args);
        This1 -> started(Fn, Closure, This1, Args, A)
    end;
run_async(A, Fn, _, _, This, Args) -> 'arc@interp@entry':call_general(A, Fn, This, Args).

%% the same again and again, with all that doesn't change between calls looked up once
prepare_call(#agent{realm = Running}, Fn, Cell, This) ->
    #s_closure{template = Template, env = Env, home_object = Home,
               unit = #unit{realm = Realm} = Unit} = Closure = closure_in(Cell),
    case Template#func_template.code of
        ?CODE({async, Takes}, _, _, _)
          when element(?REALM_ID, Running) =:= Realm,
               Template#func_template.bytecode =/= compile_self ->
            fun(A, Args) -> run_async(A, Fn, Closure, Takes, This, Args) end;
        ?CODE(Takes, Entry, Start, Table)
          when element(?REALM_ID, Running) =:= Realm, is_function(Entry, 14),
               Template#func_template.bytecode =/= compile_self ->
            fun(#agent{call_depth = Depth} = A, Args)
                  when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
                    case ?BOUND_THIS(Takes, This) of
                        miss -> 'arc@interp@entry':call_general(A, Fn, This, Args);
                        This1 ->
                            run(A, Fn, This1, Args, Template, Env, Home, Unit, Entry, Start, Table)
                    end;
               (A, Args) -> 'arc@interp@entry':call_general(A, Fn, This, Args)
            end;
        %% its first call leaves the function with the code to run from then on
        _ -> fun(A, Args) -> call_bytecode(A, Fn, arena_get(Fn, ?CELLS(A)), This, Args) end
    end.

-compile({inline, [run/11]}).
run(#agent{call_depth = Depth, frames = Frames, gc_at = Due, next_id = Began} = A, Fn, This, Args,
    Template, Env, Home, Unit, Entry, Start, Table) ->
    try Entry(This, Args, ?CALLEE_FRAME(direct, Depth + 1), Env, A, ?FAR, Table, Fn, Home,
              undefined, Start) of
        %% one that collected has synced too
        [V | #agent{call_depth = Depth, frames = Frames} = A1] -> {V, A1};
        [V | A1] ->
            {V, A1#agent{call_depth = Depth, frames = Frames, gc_at = ?DUE_AFTER(Due, A1)}};
        Outcome ->
            {{error, Thrown}, A1} = 'arc@interp@resume':call_result(A, Outcome),
            erlang:error(?JS_THROW(A1#agent{call_depth = Depth, frames = Frames,
                                            gc_at = ?DUE_AFTER(Due, A1)},
                                   Thrown))
    catch
        error:?JS_THROW(A1, Thrown) ->
            erlang:error(?JS_THROW(A1#agent{call_depth = Depth, frames = Frames,
                                            gc_at = ?DUE_AFTER(Due, A1)},
                                   Thrown))
    end.

%% frames above agent.call_depth were never pushed
leave(#agent{call_depth = Depth, frames = Frames} = A, Depth) ->
    A#agent{call_depth = Depth - 1,
            frames = case Frames of
                         [_ | Rest] -> Rest;
                         [] -> []
                     end};
leave(A, _) -> A.

-define(RESULT(Expects),
        (if Expects =:= any_value -> V;
            ?IS_HANDLE(V) -> V;
            true -> element(2, Expects)
         end)).

-define(RETURN(Eventful),
        begin
            case F of
                #frame{return_to = direct} -> [T | A];
                #frame{return_to = Saved, began = Began, depth = Depth} ->
                    V = T,
                    #agent{call_depth = Synced, next_id = Id, gc_at = Due} = A,
                    case Saved of
                        _ when Eventful -> return(V, St, ?ENV, Pc);
                        #saved_thread{caller = F1, stack = St1, locals = L1,
                                      expects = Expects, code = C1, next = N} ->
                            N(?RESULT(Expects), St1, F1, L1, A, ?NEAR, C1, ?RS);
                        #saved_regs{caller = F1, stack = St1, locals = L1,
                                    expects = Expects, code = C1,
                                    r0 = Q0, r1 = Q1, r2 = Q2, r3 = Q3, next = N} ->
                            N(?RESULT(Expects), St1, F1, L1, A, ?NEAR, C1, Q0, Q1, Q2, Q3, R4, R5, R6, R7);
                        #saved_all_regs{caller = F1, stack = St1, locals = L1,
                                        expects = Expects, code = C1,
                                        r0 = Q0, r1 = Q1, r2 = Q2, r3 = Q3, r4 = Q4, r5 = Q5, r6 = Q6,
                                        r7 = Q7, next = N} ->
                            N(?RESULT(Expects), St1, F1, L1, A, ?NEAR, C1, Q0, Q1, Q2, Q3, Q4, Q5, Q6, Q7);
                        _ -> return(V, St, ?ENV, Pc)
                    end
            end
        end).

%% built with the value in T
return(plain, Pc) -> ?OP(?RETURN(Synced =:= Depth));
return(collecting, Pc) ->
    ?OP(?RETURN(Synced =:= Depth orelse ?DUE_IN_RUN(Id, Due, Began)));
return({derived, none}, Pc) -> ?FN -> return_derived(T, St, ?ENV, Pc) end;
%% Slot has this, in no box
return({derived, Slot}, Pc) ->
    ?FN ->
        V = case T of
            undefined -> element(Slot, L);
            _ -> T
        end,
        case F of
            #frame{return_to = Saved, began = Began, depth = Depth} when ?IS_HANDLE(V) ->
                #agent{call_depth = Synced, next_id = Id, gc_at = Due} = A,
                case Saved of
                    _ when Synced =:= Depth orelse ?DUE_IN_RUN(Id, Due, Began) ->
                        return_derived(T, St, ?ENV, Pc);
                    #saved_thread{caller = F1, stack = St1, locals = L1,
                                  expects = any_value, code = C1, next = N} ->
                        N(V, St1, F1, L1, A, ?NEAR, C1, ?RS);
                    #saved_regs{caller = F1, stack = St1, locals = L1,
                                expects = any_value, code = C1,
                                r0 = Q0, r1 = Q1, r2 = Q2, r3 = Q3, next = N} ->
                        N(V, St1, F1, L1, A, ?NEAR, C1, Q0, Q1, Q2, Q3, R4, R5, R6, R7);
                    #saved_all_regs{caller = F1, stack = St1, locals = L1,
                                    expects = any_value, code = C1,
                                    r0 = Q0, r1 = Q1, r2 = Q2, r3 = Q3, r4 = Q4, r5 = Q5, r6 = Q6,
                                    r7 = Q7, next = N} ->
                        N(V, St1, F1, L1, A, ?NEAR, C1, Q0, Q1, Q2, Q3, Q4, Q5, Q6, Q7);
                    _ -> return_derived(T, St, ?ENV, Pc)
                end;
            _ -> return_derived(T, St, ?ENV, Pc)
        end
    end;
return(generator, Pc) ->
    ?FN ->
        case F of
            #frame{return_to = outermost} -> return(T, St, ?ENV, Pc);
            _ -> end_step(T, return, ?BODYENDED, F, A, ?NEAR)
        end
    end.

return(V, St, ?ENV, Pc) ->
    case F of
        #frame{return_to = direct} -> [V | A];
        %% a finished frame's locals are never read, so no flush
        #frame{return_to = outermost} ->
            {ok, {{completed, {?COMPLETION_NORMAL, V}},
                  #state{agent = A, pc = Pc, stack = St, locals = L, frame = F}}};
        #frame{return_to = Saved, began = Began, depth = Depth} ->
            Expects = element(#saved_frame.expects, Saved),
            return_to(?RESULT(Expects), Saved, leave(A, Depth), Began)
    end.

%% the same when the general path ran the op
returned(#state{agent = A, frame = F} = State, V) ->
    case F of
        #frame{return_to = outermost} -> {ok, {{completed, {?COMPLETION_NORMAL, V}}, State}};
        _ -> end_step(V, return, ?BODYENDED, F, A, ?FAR)
    end.

%% a step of a generator came to V, and its body, which ran in this frame, is now Body.
%% The frame that took the step goes on
end_step(V, How, Body, #frame{return_to = Saved, began = Began, depth = Depth}, A, ?NEAR) ->
    {step_of, Generator, Wants, Site} = element(#saved_frame.expects, Saved),
    ?LOOK(Generator),
    Cell = ?WITH_BODY(Near1, Body),
    A1 = leave(A#agent{cells = arc_rt_arena_ffi:set(Generator, Cell, ?CELLS(A))}, Depth),
    case A1 of
        #agent{next_id = Id, gc_at = Due} when Id >= Due, Id - Began >= ?NESTED_ROOM ->
            stepped_to(V, How, Wants, Site, Saved, collected(V, Saved, A1), ?FAR);
        _ -> stepped_to(V, How, Wants, Site, Saved, A1, Generator, Cell, -1, undefined)
    end.

stepped_to(V, How, Wants, Site, Saved, A, ?NEAR) ->
    case Saved of
        #saved_thread{caller = F, stack = St, locals = L, code = C, next = N} ->
            step_made(V, St, F, L, A, ?NEAR, C, undefined, undefined, undefined, undefined,
                      undefined, undefined, undefined, undefined, N, How, Wants, Site);
        #saved_regs{caller = F, stack = St, locals = L, code = C, ?FEW_REGS, next = N} ->
            step_made(V, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, undefined, undefined, undefined,
                      undefined, N, How, Wants, Site);
        #saved_all_regs{caller = F, stack = St, locals = L, code = C, ?ALL_REGS, next = N} ->
            step_made(V, St, ?ENV, N, How, Wants, Site)
    end.

step_made(V, St, ?ENV, N, yield, iter_result_object, _) ->
    ?PROPS:new_cell(V, St, ?ENV, N, ?ITER_RESULT(A, V, false));
step_made(V, St, ?ENV, N, yield, _, _) -> ?GO(N, V, St);
%% nobody is given what a generator returns but yield* and whoever calls next
step_made(_, [_ | St], ?ENV, _, return, loop_value, Site) ->
    Done = element(6, Site),
    ?GO(Done, undefined, [undefined | St]);
step_made(V, St, ?ENV, _, return, bare_value, Site) ->
    Done = element(6, Site),
    ?GO(Done, V, St);
step_made(V, St, ?ENV, N, hand_on, iter_result_object, _) -> ?GO(N, V, St);
%% the result of an iterator that it yields from is read as if this frame had called next
step_made(V, [Record | St], ?ENV, _, hand_on, loop_value, Site) ->
    Takes = element(1, element(5, Site)),
    ?GO(Takes, V, [Record, undefined | St]);
step_made(V, St, ?ENV, _, hand_on, bare_value, Site) ->
    Takes = element(1, element(5, Site)),
    ?GO(Takes, V, St);
step_made(V, St, ?ENV, N, return, iter_result_object, _) ->
    ?PROPS:new_cell(V, St, ?ENV, N, ?ITER_RESULT(A, V, true)).

%% §10.2.2 steps 10-12
return_derived(V, St, ?ENV, Pc) ->
    case F of
        #frame{return_to = Saved, began = Began, depth = Depth}
          when element(#saved_frame.expects, Saved) =:= any_value,
               element(1, Saved) =/= saved_cont ->
            case derived(V, F, L, A) of
                miss ->
                    State = #state{agent = 'arc@interp@frames':sync(F, A, Pc), pc = Pc,
                                   stack = St, locals = L, frame = F},
                    case 'arc@interp@call':constructor_result(State, V, ?NONE) of
                        {ok, Result} ->
                            return_to(Result, Saved, leave(State#state.agent, Depth), Began);
                        {error, {Thrown, #state{agent = A1}}} ->
                            ?CORE:threw(Thrown, St, F, L, A1, ?FAR, C, ?RS, Pc)
                    end;
                Result -> return_to(Result, Saved, leave(A, Depth), Began)
            end;
        _ -> return(V, St, ?ENV, Pc)
    end.

derived(undefined, #frame{func = #func_template{lexical = {owned_lexical_slots, Base}}}, L, A) ->
    case element(Base + 1, L) of
        This when ?IS_HANDLE(This) ->
            case arena_get(This, ?CELLS(A)) of
                {?SBOX_TAG, _} -> miss;
                _ -> This
            end;
        _ -> miss
    end;
derived(_, _, _, _) -> miss.

%% cont finishes the op cut off midway. There's no safepoint because its
%% captures live only here
return_to(V, #saved_cont{caller = F, pc = Pc1, stack = St, locals = L, cont = Cont,
                         resume = Resume}, A, _) ->
    Pc = Pc1 - 1,
    State = #state{agent = 'arc@interp@frames':sync(F, A, Pc), pc = Pc, stack = St,
                   locals = L, frame = F},
    case Resume of
        {?SOME, #resumption{next = N, takes_top = TakesTop, ?ALL_REGS}} ->
            ?CODE(_, _, _, C) = (F#frame.func)#func_template.code,
            Out = case TakesTop of true -> c; false -> e end,
            ?CORE:stepped(Cont(V, State), ?KEPT, N, Pc, Out);
        ?NONE ->
            case Cont(V, State) of
                {ok, State1} -> ?CORE:enter(State1);
                {error, Exit} -> 'arc@interp@interpreter':after_exit(Exit)
            end
    end;
return_to(V, Saved, A, Began) ->
    A1 = case A of
        #agent{next_id = Id, gc_at = Due} when ?DUE_IN_RUN(Id, Due, Began) ->
            collected(V, Saved, A);
        _ -> A
    end,
    case Saved of
        #saved_thread{caller = F, stack = St, locals = L, code = C, next = N} ->
            N(V, St, F, L, A1, ?FAR, C, undefined, undefined, undefined, undefined, undefined,
              undefined, undefined, undefined);
        #saved_regs{caller = F, stack = St, locals = L, code = C,
                    ?FEW_REGS, next = N} ->
            N(V, St, F, L, A1, ?FAR, C, R0, R1, R2, R3, undefined, undefined, undefined, undefined);
        #saved_all_regs{caller = F, stack = St, locals = L, code = C,
                        ?ALL_REGS, next = N} ->
            N(V, St, F, L, A1, ?FAR, C, ?RS);
        #saved_frame{caller = F, pc = Pc, stack = St, locals = L} ->
            ?CORE:enter(#state{agent = A1, pc = Pc, stack = [V | St], locals = L, frame = F})
    end.

%% the agent after a collection as the frame that Saved keeps goes on with V
collected(V, Saved, A) ->
    #frame{began = Began} = Caller = element(#saved_frame.caller, Saved),
    case 'arc@rt@gc':put_off(A, Began) of
        {?SOME, A1} -> A1;
        ?NONE ->
            Synced = 'arc@interp@frames':sync(Caller, A, element(#saved_frame.pc, Saved)),
            {?SOME, State} = 'arc@interp@call':restore_frame(Synced, Saved, [V]),
            A1 = ('arc@interp@safepoint':maybe_collect_at_return(State))#state.agent,
            arc_rt_store_ffi:collected(),
            A1
    end.

%% a function still holding a draft that has been built again takes that
draft_entry(Draft, Reads, Moved) ->
    {Slot, Entry} = entry(Draft, Reads, Moved),
    {Slot, fun(This, Args, #frame{func = Held} = F, Env, A, ?NEAR, C, Fn, Home,
        NewTarget, Start) ->
        case ?CORE:redrafted(A, Held) of
            none -> Entry(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start);
            #func_template{code = ?CODE(_, Entry1, Start1, C1)} = Template ->
                Cell = arc_rt_arena_ffi:get(Fn, ?CELLS(A)),
                A1 = case closure_in(Cell) of
                    #s_closure{template = #func_template{code = ?CODE(_, _, _, Has)}} = Closure
                      when element(?TABLE_DRAFT, Has) ->
                        Closure1 = Closure#s_closure{template = Template},
                        Cell1 = case Cell of
                            #s_closure{} -> Closure1;
                            {_, Kind, Proto, Props, Els, Extensible} ->
                                {?SOBJECT_TAG, Kind#bytecode_fn{template = Template}, Proto, Props,
                                 Els, Extensible}
                        end,
                        Cells = arc_rt_arena_ffi:set(Fn, Cell1, ?CELLS(A)),
                        ?CORE:completed(A#agent{cells = Cells}, Fn, Closure1);
                    %% a builtin that prepared its call goes on coming in here
                    _ -> A
                end,
                Entry1(This, Args, F#frame{func = Template}, Env, A1, ?FAR, C1, Fn, Home,
                       NewTarget, Start1)
        end
    end}.

%% how a call comes into a function: lays out the locals, as
%% arc_interp_locals_ffi:frame_locals/9 would, and starts
-define(U, undefined).
-define(START(Locals), 
        Start(This, [], F, Locals, A, ?NEAR, C, ?U, ?U, ?U, ?U, ?U, ?U, ?U, ?U)).
-define(ENTRY(Arity, EnvPattern, ArgsPattern, Locals),
        fun Entry(This, ArgsPattern, F, EnvPattern, A, ?NEAR, C, Fn, Home, NewTarget, Start) ->
                ?START(Locals);
            Entry(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start) ->
                enter_fitting(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start, Entry,
                              Arity)
        end).
%% N captures and Arity parameters, laid out as First, then up to five more locals
-define(ENTRIES(Keeps, N, Arity, EnvPattern, ArgsPattern, First),
entry(Keeps, N, Arity, 0) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First});
entry(Keeps, N, Arity, 1) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U});
entry(Keeps, N, Arity, 2) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U, ?U});
entry(Keeps, N, Arity, 3) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U, ?U, ?U});
entry(Keeps, N, Arity, 4) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U, ?U, ?U, ?U});
entry(Keeps, N, Arity, 5) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U, ?U, ?U, ?U, ?U})).

%% the same with nothing to take from Env or Args
-define(ENTRY_OF_ANY(Locals),
        fun(This, _, F, _, A, ?NEAR, C, Fn, Home, NewTarget, Start) -> ?START(Locals) end).
-define(ENTRIES_OF_ANY(Keeps, N, Arity, First),
entry(Keeps, N, Arity, 0) -> ?ENTRY_OF_ANY({First});
entry(Keeps, N, Arity, 1) -> ?ENTRY_OF_ANY({First, ?U});
entry(Keeps, N, Arity, 2) -> ?ENTRY_OF_ANY({First, ?U, ?U});
entry(Keeps, N, Arity, 3) -> ?ENTRY_OF_ANY({First, ?U, ?U, ?U});
entry(Keeps, N, Arity, 4) -> ?ENTRY_OF_ANY({First, ?U, ?U, ?U, ?U});
entry(Keeps, N, Arity, 5) -> ?ENTRY_OF_ANY({First, ?U, ?U, ?U, ?U, ?U})).
-define(OWNED_ENTRIES_OF_ANY(N, Arity, First),
entry(owned, N, Arity, 0) -> ?ENTRY_OF_ANY({First});
entry(owned, N, Arity, 1) -> ?ENTRY_OF_ANY({First, ?U});
entry(owned, N, Arity, 2) -> ?ENTRY_OF_ANY({First, ?U, ?U});
entry(owned, N, Arity, 3) -> ?ENTRY_OF_ANY({First, ?U, ?U, ?U})).

-define(OWNED_ENTRIES(N, Arity, EnvPattern, ArgsPattern, First),
entry(owned, N, Arity, 0) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First});
entry(owned, N, Arity, 1) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U});
entry(owned, N, Arity, 2) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U, ?U});
entry(owned, N, Arity, 3) -> ?ENTRY(Arity, EnvPattern, ArgsPattern, {First, ?U, ?U, ?U})).

-define(E1, E1).
-define(E2, E1, E2).
-define(A1, X).
-define(A2, X, Y).
-define(A3, X, Y, Z).
-define(A4, X, Y, Z, W).
-define(A5, ?A4, P).
-define(A6, ?A5, Q).
-define(THIS_0_1, This, ?A1).
-define(THIS_0_2, This, ?A2).
-define(THIS_0_3, This, ?A3).
-define(THIS_0_4, This, ?A4).
-define(THIS_1_0, ?E1, This).
-define(THIS_1_1, ?E1, This, ?A1).
-define(THIS_1_2, ?E1, This, ?A2).
-define(THIS_1_3, ?E1, This, ?A3).
-define(THIS_1_4, ?E1, This, ?A4).
-define(THIS_0_5, This, ?A5).
-define(THIS_0_6, This, ?A6).
-define(THIS_1_5, ?E1, This, ?A5).
-define(THIS_1_6, ?E1, This, ?A6).
-define(THIS_2_0, ?E2, This).
-define(THIS_2_1, ?E2, This, ?A1).
-define(THIS_2_2, ?E2, This, ?A2).
-define(THIS_2_3, ?E2, This, ?A3).
-define(THIS_2_4, ?E2, This, ?A4).
-define(NOTHING_1_1, ?E1, ?A1).
-define(NOTHING_1_2, ?E1, ?A2).
-define(NOTHING_1_3, ?E1, ?A3).
-define(NOTHING_1_4, ?E1, ?A4).
-define(NOTHING_1_5, ?E1, ?A5).
-define(NOTHING_1_6, ?E1, ?A6).
-define(NOTHING_2_1, ?E2, ?A1).
-define(NOTHING_2_2, ?E2, ?A2).
-define(NOTHING_2_3, ?E2, ?A3).
-define(NOTHING_2_4, ?E2, ?A4).

-define(LEXICALS, This, Fn, home_object(Home), NewTarget).
-define(OWNED_0_0, ?LEXICALS).
-define(OWNED_0_1, ?LEXICALS, ?A1).
-define(OWNED_0_2, ?LEXICALS, ?A2).
-define(OWNED_0_3, ?LEXICALS, ?A3).
-define(OWNED_1_0, ?E1, ?LEXICALS).
-define(OWNED_1_1, ?E1, ?LEXICALS, ?A1).
-define(OWNED_1_2, ?E1, ?LEXICALS, ?A2).
-define(OWNED_1_3, ?E1, ?LEXICALS, ?A3).
-define(OWNED_2_0, ?E2, ?LEXICALS).
-define(OWNED_2_1, ?E2, ?LEXICALS, ?A1).
-define(OWNED_2_2, ?E2, ?LEXICALS, ?A2).
-define(OWNED_2_3, ?E2, ?LEXICALS, ?A3).

%% Entry, and the slot of the parameter that it hands to Start in T, out of those that
%% Moved lists, or 0 for none. Reads says whether the function's ops ask for the
%% arguments, which the frame keeps then
entry(Template, Reads, Moved) ->
    {Slot, Entry} = case Moved of
        [{J, Place}] ->
            case entry_handing(Template, J) of
                none -> {0, entry(Template)};
                Handing -> {Place, Handing}
            end;
        _ -> {0, entry(Template)}
    end,
    case Reads of
        false -> {Slot, Entry};
        true ->
            {Slot, fun(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start) ->
                       Entry(This, Args, F#frame{call_args = Args}, Env, A, ?NEAR, C, Fn, Home,
                             NewTarget, Start)
                   end}
    end.

%% a generator function starts with itself on the stack, for initial_yield
entry(#func_template{is_generator = true} = Template) ->
    Entry = entry(Template#func_template{is_generator = false}),
    fun(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start) ->
        Entry(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, holding(Fn, Start))
    end;
entry(#func_template{arity = Arity, local_count = Count} = Template) ->
    case laid_out(Template) of
        {owned, N} when Count - N - 4 - Arity =< 3 -> entry(owned, N, Arity, Count - N - 4 - Arity);
        {owned, _} -> fun entry_general/14;
        {this, N} -> entry(this, N, Arity, Count - N - 1 - Arity);
        {nothing, N} -> entry(nothing, N, Arity, Count - N - Arity)
    end.

%% what comes before the parameters: N captures, and after them nothing, this, or all
%% that lexical.gleam lists
laid_out(#func_template{lexical = {owned_lexical_slots, N}}) -> {owned, N};
laid_out(#func_template{lexical = {trimmed_lexical_slots, N, true}}) -> {this, N};
laid_out(#func_template{env_descriptors = Captures, nested_captures = 0}) ->
    {nothing, length(Captures)};
laid_out(#func_template{env_descriptors = Captures, nested_captures = Nested}) ->
    {nothing, length(Captures) - Nested + 1}.

holding(V, Start) -> ?FN -> ?GO(Start, T, [V | St]) end.

entry(nothing, 0, 0, Count) when Count < 8 ->
    Locals = erlang:make_tuple(Count, ?U),
    fun(This, _, F, _, A, ?NEAR, C, _, _, _, Start) -> ?START(Locals) end;
?ENTRIES_OF_ANY(this, 0, 0, This);
?ENTRIES(this, 0, 1, _, [?A1 | _], ?THIS_0_1);
?ENTRIES(this, 0, 2, _, [?A2 | _], ?THIS_0_2);
?ENTRIES(this, 0, 3, _, [?A3 | _], ?THIS_0_3);
?ENTRIES(this, 0, 4, _, [?A4 | _], ?THIS_0_4);
?ENTRIES(this, 1, 0, {?E1}, _, ?THIS_1_0);
?ENTRIES(this, 1, 1, {?E1}, [?A1 | _], ?THIS_1_1);
?ENTRIES(this, 1, 2, {?E1}, [?A2 | _], ?THIS_1_2);
?ENTRIES(this, 1, 3, {?E1}, [?A3 | _], ?THIS_1_3);
?ENTRIES(this, 1, 4, {?E1}, [?A4 | _], ?THIS_1_4);
?ENTRIES(this, 0, 5, _, [?A5 | _], ?THIS_0_5);
?ENTRIES(this, 0, 6, _, [?A6 | _], ?THIS_0_6);
?ENTRIES(this, 1, 5, {?E1}, [?A5 | _], ?THIS_1_5);
?ENTRIES(this, 1, 6, {?E1}, [?A6 | _], ?THIS_1_6);
?ENTRIES(this, 2, 0, {?E2}, _, ?THIS_2_0);
?ENTRIES(this, 2, 1, {?E2}, [?A1 | _], ?THIS_2_1);
?ENTRIES(this, 2, 2, {?E2}, [?A2 | _], ?THIS_2_2);
?ENTRIES(this, 2, 3, {?E2}, [?A3 | _], ?THIS_2_3);
?ENTRIES(this, 2, 4, {?E2}, [?A4 | _], ?THIS_2_4);
?ENTRIES(nothing, 0, 1, _, [?A1 | _], ?A1);
?ENTRIES(nothing, 0, 2, _, [?A2 | _], ?A2);
?ENTRIES(nothing, 0, 3, _, [?A3 | _], ?A3);
?ENTRIES(nothing, 0, 4, _, [?A4 | _], ?A4);
?ENTRIES(nothing, 0, 5, _, [?A5 | _], ?A5);
?ENTRIES(nothing, 0, 6, _, [?A6 | _], ?A6);
?ENTRIES(nothing, 1, 5, {?E1}, [?A5 | _], ?NOTHING_1_5);
?ENTRIES(nothing, 1, 6, {?E1}, [?A6 | _], ?NOTHING_1_6);
?ENTRIES(nothing, 1, 0, {?E1}, _, ?E1);
?ENTRIES(nothing, 1, 1, {?E1}, [?A1 | _], ?NOTHING_1_1);
?ENTRIES(nothing, 1, 2, {?E1}, [?A2 | _], ?NOTHING_1_2);
?ENTRIES(nothing, 1, 3, {?E1}, [?A3 | _], ?NOTHING_1_3);
?ENTRIES(nothing, 1, 4, {?E1}, [?A4 | _], ?NOTHING_1_4);
?ENTRIES(nothing, 2, 0, {?E2}, _, ?E2);
?ENTRIES(nothing, 2, 1, {?E2}, [?A1 | _], ?NOTHING_2_1);
?ENTRIES(nothing, 2, 2, {?E2}, [?A2 | _], ?NOTHING_2_2);
?ENTRIES(nothing, 2, 3, {?E2}, [?A3 | _], ?NOTHING_2_3);
?ENTRIES(nothing, 2, 4, {?E2}, [?A4 | _], ?NOTHING_2_4);
?OWNED_ENTRIES_OF_ANY(0, 0, ?OWNED_0_0);
?OWNED_ENTRIES(0, 1, _, [?A1 | _], ?OWNED_0_1);
?OWNED_ENTRIES(0, 2, _, [?A2 | _], ?OWNED_0_2);
?OWNED_ENTRIES(0, 3, _, [?A3 | _], ?OWNED_0_3);
?OWNED_ENTRIES(1, 0, {?E1}, _, ?OWNED_1_0);
?OWNED_ENTRIES(1, 1, {?E1}, [?A1 | _], ?OWNED_1_1);
?OWNED_ENTRIES(1, 2, {?E1}, [?A2 | _], ?OWNED_1_2);
?OWNED_ENTRIES(1, 3, {?E1}, [?A3 | _], ?OWNED_1_3);
?OWNED_ENTRIES(2, 0, {?E2}, _, ?OWNED_2_0);
?OWNED_ENTRIES(2, 1, {?E2}, [?A1 | _], ?OWNED_2_1);
?OWNED_ENTRIES(2, 2, {?E2}, [?A2 | _], ?OWNED_2_2);
?OWNED_ENTRIES(2, 3, {?E2}, [?A3 | _], ?OWNED_2_3);
%% any other number of them
entry(this, N, Arity, Extra) when Extra >= 0 ->
    Unset = lists:duplicate(Extra, ?U),
    fun(This, Args, F, Env, A, ?NEAR, C, _, _, _, Start) ->
        ?START(list_to_tuple(captured(Env, N, [This | given(Args, Arity, Unset)])))
    end;
entry(nothing, N, Arity, Extra) when Extra >= 0 ->
    Unset = lists:duplicate(Extra, ?U),
    fun(This, Args, F, Env, A, ?NEAR, C, _, _, _, Start) ->
        ?START(list_to_tuple(captured(Env, N, given(Args, Arity, Unset))))
    end;
entry(_, _, _, _) -> fun entry_general/14.

%% one for each of Arity parameters
given([V1, V2, V3, V4 | Args], Arity, Unset) when Arity >= 4 ->
    [V1, V2, V3, V4 | given(Args, Arity - 4, Unset)];
given(_, 0, Unset) -> Unset;
given([V | Args], Arity, Unset) -> [V | given(Args, Arity - 1, Unset)];
given([], Arity, Unset) -> [?U | given([], Arity - 1, Unset)].

captured(_, 0, Locals) -> Locals;
captured({?E1}, _, Locals) -> [?E1 | Locals];
captured({?E2}, _, Locals) -> [?E2 | Locals];
captured(Env, _, Locals) -> tuple_to_list(Env) ++ Locals.

entry_general(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start) ->
    #func_template{arity = Arity, local_count = Count, lexical = Lexical} = F#frame.func,
    ?START(arc_interp_locals_ffi:frame_locals(Env, Lexical, This, Fn, home_object(Home),
                                              NewTarget, Args, Arity, Count)).

-compile({inline, [home_object/1]}).
home_object({?SOME, Object}) -> Object;
home_object(?NONE) -> undefined.

%% Entry, which Args has too few for
enter_fitting(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start, Entry, Arity)
  when length(Args) < Arity ->
    Entry(This, padded(Args, Arity), F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start).

padded([], Arity) -> lists:duplicate(Arity, ?U);
padded([V], 2) -> [V, ?U];
padded([V | Args], Arity) -> [V | padded(Args, Arity - 1)].

%% an Entry like those, for a function that gives its parameter J a new value. That one
%% goes to Start in T, and its place in the locals starts out empty
-define(ENTRY_HANDING(Arity, J, EnvPattern, ArgsPattern, Locals),
        fun Entry(This, ArgsPattern, F, EnvPattern, A, ?NEAR, C, Fn, Home, NewTarget, Start) ->
                Start(V, [], F, Locals, A, ?NEAR, C, ?U, ?U, ?U, ?U, ?U, ?U, ?U, ?U);
            Entry(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start) ->
                enter_fitting(This, Args, F, Env, A, ?NEAR, C, Fn, Home, NewTarget, Start, Entry,
                              Arity)
        end).
-define(ENTRIES_HANDING(Keeps, N, Arity, J, EnvPattern, ArgsPattern, First),
entry_handing(Keeps, N, Arity, 0, J) ->
    ?ENTRY_HANDING(Arity, J, EnvPattern, ArgsPattern, {First});
entry_handing(Keeps, N, Arity, 1, J) ->
    ?ENTRY_HANDING(Arity, J, EnvPattern, ArgsPattern, {First, ?U});
entry_handing(Keeps, N, Arity, 2, J) ->
    ?ENTRY_HANDING(Arity, J, EnvPattern, ArgsPattern, {First, ?U, ?U});
entry_handing(Keeps, N, Arity, 3, J) ->
    ?ENTRY_HANDING(Arity, J, EnvPattern, ArgsPattern, {First, ?U, ?U, ?U});
entry_handing(Keeps, N, Arity, 4, J) ->
    ?ENTRY_HANDING(Arity, J, EnvPattern, ArgsPattern, {First, ?U, ?U, ?U, ?U});
entry_handing(Keeps, N, Arity, 5, J) ->
    ?ENTRY_HANDING(Arity, J, EnvPattern, ArgsPattern, {First, ?U, ?U, ?U, ?U, ?U})).

-define(M1_1, ?U).
-define(M2_1, ?U, Y).
-define(M2_2, X, ?U).
-define(M3_1, ?U, Y, Z).
-define(M3_2, X, ?U, Z).
-define(M3_3, X, Y, ?U).
-define(THIS_M1_1, This, ?M1_1).
-define(THIS_M2_1, This, ?M2_1).
-define(THIS_M2_2, This, ?M2_2).
-define(THIS_M3_1, This, ?M3_1).
-define(THIS_M3_2, This, ?M3_2).
-define(THIS_M3_3, This, ?M3_3).
-define(E1_M1_1, ?E1, ?M1_1).
-define(E1_M2_1, ?E1, ?M2_1).
-define(E1_M2_2, ?E1, ?M2_2).
-define(E1_M3_1, ?E1, ?M3_1).
-define(E1_M3_2, ?E1, ?M3_2).
-define(E1_M3_3, ?E1, ?M3_3).
-define(E1_THIS_M1_1, ?E1, ?THIS_M1_1).
-define(E1_THIS_M2_1, ?E1, ?THIS_M2_1).
-define(E1_THIS_M2_2, ?E1, ?THIS_M2_2).
-define(E1_THIS_M3_1, ?E1, ?THIS_M3_1).
-define(E1_THIS_M3_2, ?E1, ?THIS_M3_2).
-define(E1_THIS_M3_3, ?E1, ?THIS_M3_3).

entry_handing(#func_template{arity = Arity, local_count = Count} = Template, J) ->
    case laid_out(Template) of
        {owned, _} -> none;
        {this, N} -> entry_handing(this, N, Arity, Count - N - 1 - Arity, J);
        {nothing, N} -> entry_handing(nothing, N, Arity, Count - N - Arity, J)
    end.

?ENTRIES_HANDING(nothing, 0, 1, 1, _, [V | _], ?M1_1);
?ENTRIES_HANDING(nothing, 0, 2, 1, _, [V, Y | _], ?M2_1);
?ENTRIES_HANDING(nothing, 0, 2, 2, _, [X, V | _], ?M2_2);
?ENTRIES_HANDING(nothing, 0, 3, 1, _, [V, Y, Z | _], ?M3_1);
?ENTRIES_HANDING(nothing, 0, 3, 2, _, [X, V, Z | _], ?M3_2);
?ENTRIES_HANDING(nothing, 0, 3, 3, _, [X, Y, V | _], ?M3_3);
?ENTRIES_HANDING(nothing, 1, 1, 1, {?E1}, [V | _], ?E1_M1_1);
?ENTRIES_HANDING(nothing, 1, 2, 1, {?E1}, [V, Y | _], ?E1_M2_1);
?ENTRIES_HANDING(nothing, 1, 2, 2, {?E1}, [X, V | _], ?E1_M2_2);
?ENTRIES_HANDING(nothing, 1, 3, 1, {?E1}, [V, Y, Z | _], ?E1_M3_1);
?ENTRIES_HANDING(nothing, 1, 3, 2, {?E1}, [X, V, Z | _], ?E1_M3_2);
?ENTRIES_HANDING(nothing, 1, 3, 3, {?E1}, [X, Y, V | _], ?E1_M3_3);
?ENTRIES_HANDING(this, 0, 1, 1, _, [V | _], ?THIS_M1_1);
?ENTRIES_HANDING(this, 0, 2, 1, _, [V, Y | _], ?THIS_M2_1);
?ENTRIES_HANDING(this, 0, 2, 2, _, [X, V | _], ?THIS_M2_2);
?ENTRIES_HANDING(this, 0, 3, 1, _, [V, Y, Z | _], ?THIS_M3_1);
?ENTRIES_HANDING(this, 0, 3, 2, _, [X, V, Z | _], ?THIS_M3_2);
?ENTRIES_HANDING(this, 0, 3, 3, _, [X, Y, V | _], ?THIS_M3_3);
?ENTRIES_HANDING(this, 1, 1, 1, {?E1}, [V | _], ?E1_THIS_M1_1);
?ENTRIES_HANDING(this, 1, 2, 1, {?E1}, [V, Y | _], ?E1_THIS_M2_1);
?ENTRIES_HANDING(this, 1, 2, 2, {?E1}, [X, V | _], ?E1_THIS_M2_2);
?ENTRIES_HANDING(this, 1, 3, 1, {?E1}, [V, Y, Z | _], ?E1_THIS_M3_1);
?ENTRIES_HANDING(this, 1, 3, 2, {?E1}, [X, V, Z | _], ?E1_THIS_M3_2);
?ENTRIES_HANDING(this, 1, 3, 3, {?E1}, [X, Y, V | _], ?E1_THIS_M3_3);
entry_handing(_, _, _, _, _) -> none.
