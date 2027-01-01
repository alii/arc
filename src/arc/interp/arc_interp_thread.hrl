%% what every module of threaded code shares.
%%
%% An op is a closure over its operands and the closure that follows it. They
%% all take the same arguments, so one passes on for free whatever it leaves be:
%%   T   the top of the operand stack, when the op is built to find it there
%%   St  the rest of the operand stack
%%   F   the frame, L its locals, A the agent
%%   NearId, Near, PastId, Past  the two objects last touched, see ?NEAR
%%   C   the function's table of the closures that more than one place goes to
%%   R0..R7  the locals held in registers, which L has stale
%% Whether T holds the top (c) or nothing (e) is fixed for each closure when it
%% is built.

-ifndef(ARC_INTERP_THREAD_HRL).
-define(ARC_INTERP_THREAD_HRL, true).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").

-compile([nowarn_unused_vars, nowarn_unused_record]).

%% gleam records, checked by arc_rt_layout_test
-record(agent, {cells, next_id, gc_at, prop_seq, call_depth, frames, realm, store,
                regexp_statics, globals}).
-record(store, {callees, shapes, next_shape, ics, plain_write_protos, global_epoch, ops,
                microtasks, pinned_roots, meta}).
-record(store_meta, {gc_threshold, live_count, next_private_id, next_symbol_id, next_unit_id,
                     unhandled_rejections, old_gen, young_start,
                     major_live, minors_since_major, plain_index_protos,
                     async_context_mapping, lazy_code, threaded, threaded_before,
                     ran_once, ran_before, thread_keys, draft_runs, names_met, hooks,
                     next_template_id, unit_syntax, units_kept, unit_origins, kept,
                     template_objects, host_fns, realms, import_hook, waiters, tz_zones,
                     formatters, checked_subject, json_keys, run_major_live,
                     run_major_minors, run_major_began, times_put_off, boxes_known,
                     held_for_job, shapes_rested}).
-record(state, {agent, pc, stack, locals, frame}).
-record(frame, {func, unit, return_to, began, depth, try_stack, call_args}).
-record(unit, {id, realm, shared}).
%% what a frame that was called ends with goes to one of these. expects is any_value,
%% {instance, this} or {step_of, generator, wants, site}, see state.Expects
-record(saved_frame, {caller, pc, stack, locals, expects}).
%% a return binds these fields in order into the registers N is called with, so
%% they come in the order N takes them, with N last. Any other order has the
%% compiler swap them one by one, which costs more than the rest of the return
-record(saved_thread, {caller, pc, stack, locals, expects, code, next}).
-record(saved_regs, {caller, pc, stack, locals, expects, code,
                     r0, r1, r2, r3, next}).
-record(saved_all_regs, {caller, pc, stack, locals, expects, code,
                         r0, r1, r2, r3, r4, r5, r6, r7, next}).
-record(saved_cont, {caller, pc, stack, locals, expects, cont, resume}).
-record(resumption, {next, takes_top, r0, r1, r2, r3, r4, r5, r6, r7}).
-record(func_template, {name, arity, length, local_count, bytecode, lines, functions,
                        env_descriptors, is_strict, is_arrow, is_derived_constructor,
                        is_generator, is_async, is_constructor, is_class_constructor,
                        has_direct_eval, lexical, code_kind, regs, nested_captures, code,
                        id}).
-record(bytecode_fn, {template, env, home_object, fields_init, unit, birth}).
%% also what a call is given of any function of the interpreter's
-record(s_closure, {template, env, home_object, unit}).
-record(suspended_frame, {template, pc, locals, stack, try_stack, parked, call_args,
                          unit}).
-record(frame_info, {name, unit_id, line}).

-define(CLOSURE_OF(Kind),
        #s_closure{template = Kind#bytecode_fn.template, env = Kind#bytecode_fn.env,
                   home_object = Kind#bytecode_fn.home_object, unit = Kind#bytecode_fn.unit}).

%% a template's code once threaded. This says what a plain call does about
%% this: as_given, coerced, or special for a function no plain call just enters.
%% An async function has {async, one of those}.
%% Entry lays out a call's locals and goes to Start
-define(CODE(This, Entry, Start, Table), {This, Entry, Start, Table}).
%% the table starts with where each pc that can be resumed at is in it, negated
%% when that closure takes the top in T; then, when Start loads registers
%% first, the closure for pc 1; then whether this is a first draft, to be built
%% again once a run has shown what its code works on; then whether any op asks for
%% the call's arguments; then its moved parameters, see moved_parameters/1; then what
%% ?LOCALS:runs/1 found
-define(TABLE_PCS, 1).
-define(TABLE_FIRST, 2).
-define(TABLE_DRAFT, 3).
-define(TABLE_READS_ARGUMENTS, 4).
-define(TABLE_MOVED, 5).
-define(TABLE_RUNS, 6).

%% a call site's mode says what to keep of the caller: no registers, the first
%% four for a function that uses no more, or all of them
-define(KEEP_PLAIN, 0).
-define(KEEP_REGS, 1).
-define(KEEP_ALL_REGS, 2).
%% added to any of those in §15.10 tail position, where the frame may allow it
-define(KEEP_NOTHING, 4).

%% a call site is {N, Pc1, Line, Mode}: one argument to hand along in place of
%% four, when most ways a call can go look at no more than N
-define(NEXT, (element(1, Site))).
-define(PC1, (element(2, Site))).
%% a call that some other op makes has the function's table of lines there, and one whose
%% result a loop goes over has {looped, line}
-define(IS_LOOPED(Site), element(1, element(3, Site)) =:= looped).
-define(AT_LINE,
        (case element(3, Site) of
             AtLine when is_integer(AtLine) -> AtLine;
             {looped, AtLine} -> AtLine;
             AtLines -> arc_line_table_ffi:at(?PC1 - 1, AtLines)
         end)).
-define(MODE, (element(4, Site))).

-define(CORE, arc_interp_thread_ffi).
-define(ARITH, arc_interp_thread_arith_ffi).
-define(PROPS, arc_interp_thread_props_ffi).
-define(LOCALS, arc_interp_thread_locals_ffi).
-define(CALLS, arc_interp_thread_calls_ffi).
-define(ITER, arc_interp_thread_iter_ffi).
-define(PROXY, arc_interp_thread_proxy_ffi).

-define(RS, R0, R1, R2, R3, R4, R5, R6, R7).
%% Near is the cell of NearId, the object last looked at or written, and Past that
%% of the one before, so that another look at either needs no lookup. An op that
%% may have changed any other cell says ?FAR
-define(NEAR, NearId, Near, PastId, Past).
-define(FAR, -1, undefined, -1, undefined).
-define(ENV, F, L, A, ?NEAR, C, ?RS).
%% what stays through an op the general path runs, each in the place it has in a
%% closure's arguments, so that none has to move
-define(KEPT,
        undefined, F, undefined, undefined, undefined, undefined, undefined, undefined, C, ?RS).
%% what #saved_regs and #saved_all_regs keep
-define(FEW_REGS, r0 = R0, r1 = R1, r2 = R2, r3 = R3).
-define(ALL_REGS, ?FEW_REGS, r4 = R4, r5 = R5, r6 = R6, r7 = R7).
-define(FEW(Regs), element(6, Regs) =:= 0).
-define(FN, fun(T, St, ?ENV)).
%% ?FN can't be handed to another macro
-define(OP(Body), ?FN -> Body end).
-define(GO(N, Top, Stack), N(Top, Stack, ?ENV)).
-define(GO(N, Top, Stack, Agent), N(Top, Stack, F, L, Agent, ?FAR, C, ?RS)).
%% these go on with what an op has made of ?NEAR, by one of the macros below
-define(NEAR1, NearId1, Near1, PastId1, Past1).
-define(ENV1, F, L, A, ?NEAR1, C, ?RS).
-define(GO1(N, Top, Stack), N(Top, Stack, ?ENV1)).
-define(GO1(N, Top, Stack, Agent), N(Top, Stack, F, L, Agent, ?NEAR1, C, ?RS)).
%% no change
-define(STAY, NearId1 = NearId, Near1 = Near, PastId1 = PastId, Past1 = Past).
%% the cell at H, when nothing goes on with ?ENV1
-define(CELL_AT(H),
        (case H of
             NearId -> Near;
             PastId -> Past;
             _ -> arena_get(H, ?CELLS(A))
         end)).
%% Near1 is the cell at H
-define(LOOK(H),
        case H of
            NearId -> ?STAY;
            _ -> ?LOOK_PAST(H)
        end).
-define(LOOK_PAST(H),
        PastId1 = NearId,
        Past1 = Near,
        case H of
            PastId -> NearId1 = PastId, Near1 = Past;
            _ -> NearId1 = H, Near1 = arena_get(H, ?CELLS(A))
        end).
%% the cell of a generator with its body so
-define(WITH_BODY(Cell, Body),
        (case Cell of
             {?SGENERATOR_TAG, Proto, _} -> {?SGENERATOR_TAG, Proto, Body};
             {?SOBJECT_TAG, _, GenProto, GenProps, GenElems, GenExtensible} ->
                 {?SOBJECT_TAG, {?GENERATOROBJ_TAG, Body}, GenProto, GenProps,
                  GenElems, GenExtensible}
         end)).
%% ?LOOK with what follows it compiled twice, so that finding H near moves nothing
-define(LOOKING(H, Body),
        case H of
            NearId -> ?STAY, Body;
            _ -> ?LOOK_PAST(H), Body
        end).
%% Near1 is Cell, just written to H
-define(BRING(H, Cell),
        NearId1 = H,
        Near1 = Cell,
        case H of
            NearId -> PastId1 = PastId, Past1 = Past;
            _ -> PastId1 = NearId, Past1 = Near
        end).

%% an op that leaves a value in T, for either way of finding the stack
-define(PUSHING(S, Body),
        case S of
            e -> ?FN -> Body end;
            c -> fun(T, St0, ?ENV) -> St = [T | St0], Body end
        end).

%% an op that leaves T be carries its pc negated when T holds the top
-define(SIGNED(Pc, S), (case S of e -> Pc; c -> -(Pc) end)).

%% a local operand is a position in L, or one of these. R0 is the hottest, and a
%% match tries the first four, then L, then the rest
-define(IN_R0, -8).
-define(IN_R1, -7).
-define(IN_R2, -6).
-define(IN_R3, -5).
-define(IN_R4, -4).
-define(IN_R5, -3).
-define(IN_R6, -2).
-define(IN_R7, -1).
-define(RD(I), ?RD(I, element(I, L))).
%% finds one in L faster than ?RD, in more code
-define(RD_AT_ONCE(I),
        ?RD(I, case I of
                   1 -> element(1, L);
                   2 -> element(2, L);
                   3 -> element(3, L);
                   4 -> element(4, L);
                   5 -> element(5, L);
                   6 -> element(6, L);
                   7 -> element(7, L);
                   8 -> element(8, L);
                   9 -> element(9, L);
                   10 -> element(10, L);
                   11 -> element(11, L);
                   12 -> element(12, L);
                   _ -> element(I, L)
               end)).
-define(RD(I, InL),
        (case I of
             ?IN_R0 -> R0;
             ?IN_R1 -> R1;
             ?IN_R2 -> R2;
             ?IN_R3 -> R3;
             _ ->
                 case I > 0 of
                     true -> InL;
                     false ->
                         case I of
                             ?IN_R4 -> R4;
                             ?IN_R5 -> R5;
                             ?IN_R6 -> R6;
                             ?IN_R7 -> R7
                         end
                 end
         end)).
-define(WR(D, V, N, Top, Stack),
        case D of
            ?IN_R0 -> N(Top, Stack, F, L, A, ?NEAR, C, V, R1, R2, R3, R4, R5, R6, R7);
            ?IN_R1 -> N(Top, Stack, F, L, A, ?NEAR, C, R0, V, R2, R3, R4, R5, R6, R7);
            ?IN_R2 -> N(Top, Stack, F, L, A, ?NEAR, C, R0, R1, V, R3, R4, R5, R6, R7);
            ?IN_R3 -> N(Top, Stack, F, L, A, ?NEAR, C, R0, R1, R2, V, R4, R5, R6, R7);
            _ ->
                case D > 0 of
                    true -> ?CORE:put_local(Top, Stack, ?ENV, N, D, V);
                    false ->
                        case D of
                            ?IN_R4 ->
                                N(Top, Stack, F, L, A, ?NEAR, C, R0, R1, R2, R3, V, R5, R6, R7);
                            ?IN_R5 ->
                                N(Top, Stack, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, V, R6, R7);
                            ?IN_R6 ->
                                N(Top, Stack, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, R5, V, R7);
                            ?IN_R7 ->
                                N(Top, Stack, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, R5, R6, V)
                        end
                end
        end).

%% Closure once for each register local I can be in, with Here bound to it, so
%% that ?RD(Here) and ?WR(Here, ...) are settled when compiled
-define(BY_REGISTER(I, Here, Closure),
        case I of
            ?IN_R0 -> Here = ?IN_R0, Closure;
            ?IN_R1 -> Here = ?IN_R1, Closure;
            ?IN_R2 -> Here = ?IN_R2, Closure;
            ?IN_R3 -> Here = ?IN_R3, Closure;
            ?IN_R4 -> Here = ?IN_R4, Closure;
            ?IN_R5 -> Here = ?IN_R5, Closure;
            ?IN_R6 -> Here = ?IN_R6, Closure;
            ?IN_R7 -> Here = ?IN_R7, Closure;
            Here when ?IS_PLACE(Here) -> Closure
        end).

%% one closure for each place a local operand can be, found with no test
-define(PLACED(I, S, X, Body),
        case I of
            ?IN_R0 -> ?PUSHING(S, begin X = R0, Body end);
            ?IN_R1 -> ?PUSHING(S, begin X = R1, Body end);
            ?IN_R2 -> ?PUSHING(S, begin X = R2, Body end);
            ?IN_R3 -> ?PUSHING(S, begin X = R3, Body end);
            ?IN_R4 -> ?PUSHING(S, begin X = R4, Body end);
            ?IN_R5 -> ?PUSHING(S, begin X = R5, Body end);
            ?IN_R6 -> ?PUSHING(S, begin X = R6, Body end);
            ?IN_R7 -> ?PUSHING(S, begin X = R7, Body end);
            1 -> ?PUSHING(S, begin X = element(1, L), Body end);
            2 -> ?PUSHING(S, begin X = element(2, L), Body end);
            3 -> ?PUSHING(S, begin X = element(3, L), Body end);
            4 -> ?PUSHING(S, begin X = element(4, L), Body end);
            5 -> ?PUSHING(S, begin X = element(5, L), Body end);
            6 -> ?PUSHING(S, begin X = element(6, L), Body end);
            7 -> ?PUSHING(S, begin X = element(7, L), Body end);
            8 -> ?PUSHING(S, begin X = element(8, L), Body end);
            _ -> ?PUSHING(S, begin X = element(I, L), Body end)
        end).

%% the locals with V as the Ith of the group at G, see arc/compiler/grouped_locals
-define(WITH_GROUPED(G, I, V), setelement(G, L, setelement(I, element(G, L), V))).

%% what a builder checks of what it hands to its closures needs no check in them:
%% an N to call, a local operand, a call site
-define(IS_OP(N), is_function(N, 18)).
-define(IS_PLACE(I), is_integer(I), I >= ?IN_R0, I =< 16#FFFFFF).
-define(IS_SITE(Site),
        tuple_size(Site) =:= 4, is_integer(element(4, Site)), element(4, Site) >= 0,
        element(4, Site) =< ?KEEP_NOTHING + ?KEEP_ALL_REGS).

%% a literal position in a tuple of known size is a copy, not a bif call
-define(AT1(Tuple, V), 1 -> setelement(1, Tuple, V)).
-define(AT2(Tuple, V), ?AT1(Tuple, V); 2 -> setelement(2, Tuple, V)).
-define(AT3(Tuple, V), ?AT2(Tuple, V); 3 -> setelement(3, Tuple, V)).
-define(AT4(Tuple, V), ?AT3(Tuple, V); 4 -> setelement(4, Tuple, V)).
-define(AT5(Tuple, V), ?AT4(Tuple, V); 5 -> setelement(5, Tuple, V)).
-define(AT6(Tuple, V), ?AT5(Tuple, V); 6 -> setelement(6, Tuple, V)).
-define(AT7(Tuple, V), ?AT6(Tuple, V); 7 -> setelement(7, Tuple, V)).
-define(AT8(Tuple, V), ?AT7(Tuple, V); 8 -> setelement(8, Tuple, V)).
-define(AT9(Tuple, V), ?AT8(Tuple, V); 9 -> setelement(9, Tuple, V)).
-define(AT10(Tuple, V), ?AT9(Tuple, V); 10 -> setelement(10, Tuple, V)).
-define(AT11(Tuple, V), ?AT10(Tuple, V); 11 -> setelement(11, Tuple, V)).
-define(AT12(Tuple, V), ?AT11(Tuple, V); 12 -> setelement(12, Tuple, V)).
-define(AT13(Tuple, V), ?AT12(Tuple, V); 13 -> setelement(13, Tuple, V)).
-define(AT14(Tuple, V), ?AT13(Tuple, V); 14 -> setelement(14, Tuple, V)).
-define(AT15(Tuple, V), ?AT14(Tuple, V); 15 -> setelement(15, Tuple, V)).
-define(AT16(Tuple, V), ?AT15(Tuple, V); 16 -> setelement(16, Tuple, V)).
-define(OF1, _).
-define(OF2, ?OF1, _).
-define(OF3, ?OF2, _).
-define(OF4, ?OF3, _).
-define(OF5, ?OF4, _).
-define(OF6, ?OF5, _).
-define(OF7, ?OF6, _).
-define(OF8, ?OF7, _).
-define(OF9, ?OF8, _).
-define(OF10, ?OF9, _).
-define(OF11, ?OF10, _).
-define(OF12, ?OF11, _).
-define(OF13, ?OF12, _).
-define(OF14, ?OF13, _).
-define(OF15, ?OF14, _).
-define(OF16, ?OF15, _).

-define(META(A), ((A#agent.store)#store.meta)).
-define(CELLS(A), A#agent.cells).
-define(SAFE(N), ((N) =< ?MAX_SAFE_INT andalso (N) >= -?MAX_SAFE_INT)).

%% as arc@rt@gc:is_due_in_run has it
-define(DUE_IN_RUN(Id, Due, Began),
        (Id >= Due andalso (Id - (Began) >= ?NESTED_ROOM orelse (Began) - Due >= ?NESTED_ROOM))).
%% as arc@interp@frames:resettle has it
-define(DUE_AFTER(Due, A),
        (if A#agent.gc_at =:= Due -> Due;
            true -> min(A#agent.gc_at, max(Due, A#agent.next_id))
         end)).
-define(MAY_COLLECT(A, F),
        ?DUE_IN_RUN(A#agent.next_id, A#agent.gc_at, F#frame.began)).

%% §10.2.1.2 what the callee gets as this, or miss
-define(BOUND_THIS(Takes, This),
        (case Takes of
             as_given -> This;
             coerced ->
                 case This of
                     Obj when ?IS_HANDLE(Obj) -> This;
                     undefined -> element(?REALM_GLOBAL_OBJECT, A#agent.realm);
                     null -> element(?REALM_GLOBAL_OBJECT, A#agent.realm);
                     _ -> miss
                 end;
             _ -> miss
         end)).

%% the Entry of a function that reads its arguments puts them there
-define(CALLEE_FRAME(ReturnTo, Depth),
        #frame{func = Template, unit = Unit, return_to = ReturnTo, began = Began,
               depth = Depth, try_stack = [], call_args = []}).
-define(SAVED_PLAIN(Expects, Next, Pc1),
        #saved_thread{caller = F, pc = Pc1, stack = St, locals = L,
                      expects = Expects, next = Next, code = C}).
-define(SAVED_REGS(Expects, Next, Pc1),
        #saved_regs{caller = F, pc = Pc1, stack = St, locals = L,
                    expects = Expects, next = Next, code = C, ?FEW_REGS}).
-define(SAVED_ALL_REGS(Expects, Next, Pc1),
        #saved_all_regs{caller = F, pc = Pc1, stack = St, locals = L,
                        expects = Expects, next = Next, code = C, ?ALL_REGS}).
-define(SAVED(Expects),
        (case ?MODE band (?KEEP_NOTHING - 1) of
             ?KEEP_PLAIN -> ?SAVED_PLAIN(Expects, ?NEXT, ?PC1);
             ?KEEP_REGS -> ?SAVED_REGS(Expects, ?NEXT, ?PC1);
             _ -> ?SAVED_ALL_REGS(Expects, ?NEXT, ?PC1)
         end)).

-define(CALLEES(A), A#agent.store#store.callees).

%% whether what a call gives is all that the run with this frame would give, to To, so
%% that the callee can go back there itself
-define(ENDS_IN(To, Depth),
        is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH,
        element(#saved_frame.expects, To) =:= any_value, element(1, To) =/= saved_cont).
-define(LEFT(A, Depth),
        (case A of
             #agent{call_depth = Depth} -> ?CALLS:leave(A, Depth);
             _ -> A
         end)).

%% calls the method known as Id at Place from a site of Next, Pc1 and Mode: Slow when it
%% is no longer found there, and Fast when it is but takes more than entering it. Fn is
%% Method, or _ where nothing else can be there. Classes can't be called
-define(CALL_METHOD(Fn, IsAt, Place, Id, Fast, Slow),
        (case element(Place, ?CALLEES(A)) of
             {Id, Fn, _, Template, Env, Home, Realm, Unit, Entry, Start, Table} when IsAt ->
                 case F of
                     #frame{began = Began, depth = Depth, unit = #unit{realm = Realm}}
                       when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH,
                            Mode < ?KEEP_NOTHING ->
                         Saved = case Mode of
                             ?KEEP_REGS -> ?SAVED_REGS(any_value, Next, Pc1);
                             ?KEEP_PLAIN -> ?SAVED_PLAIN(any_value, Next, Pc1);
                             _ -> ?SAVED_ALL_REGS(any_value, Next, Pc1)
                         end,
                         Entry(Recv, Args, ?CALLEE_FRAME(Saved, Depth + 1), Env, A, ?NEAR1, Table,
                               Method, Home, undefined, Start);
                     #frame{began = Began, depth = Depth, unit = #unit{realm = Realm},
                            try_stack = [], return_to = To}
                       when Mode >= ?KEEP_NOTHING, ?ENDS_IN(To, Depth) ->
                         Entry(Recv, Args, ?CALLEE_FRAME(To, Depth), Env, ?LEFT(A, Depth), ?NEAR1,
                               Table, Method, Home, undefined, Start);
                     _ -> Fast
                 end;
             {Id, Fn} when IsAt -> Fast;
             {Id, Fn, builtin, Token} when IsAt ->
                 ?CALLS:call_native(Method, St, ?ENV1, Site, Args, Recv, Token);
             _ -> Slow
         end)).

-endif.
