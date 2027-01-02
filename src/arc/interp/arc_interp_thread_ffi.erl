%% builds a function's threaded code and runs it; see arc_interp_thread.hrl
-module(arc_interp_thread_ffi).
-export([enter/1, build/2, kept_arguments/2, reads_arguments/1]).
-export([put_local/21, store_top/2, fill/1, values_of/3, via/21, via_jumping/19,
         via_op/21, via_flushed/21,
         via_local/22, stepped/21, tdz/19, threw/19, iterator_next/20, next_pair/20,
         waiting/2, run_body/8, yielded/2, handed_on/2, resume_async/5,
         resume_asyncgen/4, take_from_generator/8, resume_turns/1,
         redrafted/2, ran/2, completed/3, collected/18, park/19, edges/2,
         moves/1, waiting_code/1]).

-include("arc_interp_thread.hrl").

-compile({inline, [reg/2, reg/3, made_room/18]}).

%% what building needs of the function. pcs is the table's
-record(cx, {ops, lines, pcs, regs, keys, template, returns, shapes, fields, draft, hints,
             here, runs}).

-define(OPCODE, 'arc@bytecode@opcode').
-define(OPS, arc_bytecode_ops_ffi).
-define(DRAFT_RUNS, 8).
%% and from which on it notes what its writes find
-define(NOTED_RUNS, 4).
-define(OPS_PER_CELL, 4).

%% what is kept of F while it waits
-define(WAITS(Parked, Pc, Locals, Stack),
        #suspended_frame{template = F#frame.func, pc = Pc, locals = Locals, stack = Stack,
                         try_stack = F#frame.try_stack,
                         parked = Parked, call_args = F#frame.call_args, unit = F#frame.unit}).

%% running

enter(#state{agent = A, pc = Pc, stack = St, locals = L, frame = F} = State) ->
    case F#frame.func of
        #func_template{code = ?CODE(_, _, _, C)} = Draft when element(?TABLE_DRAFT, C) ->
            case redrafted(A, Draft) of
                none -> enter(Pc, St, F, L, A);
                Template -> enter_redrafted(Pc, St, F, L, A, Template)
            end;
        #func_template{code = ?CODE(_, _, _, _)} -> enter(Pc, St, F, L, A);
        Template ->
            {Threaded, A1} = build(A, Template),
            F1 = F#frame{func = Threaded,
                         call_args = kept_arguments(Threaded, F#frame.call_args)},
            enter(State#state{agent = A1, frame = F1})
    end.

%% a draft writes each local at once, so St has nothing that waits to be written
enter_redrafted(Pc, St, F, L, A, #func_template{local_count = Count,
                                                code = ?CODE(_, _, _, C)} = Template) ->
    case ?LOCALS:is_in_run(Pc, element(?TABLE_RUNS, C)) of
        true -> enter(Pc, St, F, L, A);
        false -> enter(Pc, St, F#frame{func = Template}, ?LOCALS:sized(L, Count), A)
    end.

%% what a frame keeps of a call's arguments besides its parameters: nothing when
%% no op of the function asks for them
kept_arguments(#func_template{code = ?CODE(_, _, _, C)}, _)
  when not element(?TABLE_READS_ARGUMENTS, C) -> [];
kept_arguments(_, Args) -> Args.

reads_arguments(#func_template{code = ?CODE(_, _, _, C)}) -> element(?TABLE_READS_ARGUMENTS, C).

%% binds each register to what its slot has, with no tuple made to say it
-define(LOAD(Regs, L),
        {_, I0, I1, I2, I3, I4, I5, I6, I7} = case Regs of
            no_regs -> {regs, 0, 0, 0, 0, 0, 0, 0, 0};
            _ -> Regs
        end,
        R0 = reg(I0, L), R1 = reg(I1, L), R2 = reg(I2, L), R3 = reg(I3, L),
        R4 = reg(I4, L), R5 = reg(I5, L), R6 = reg(I6, L), R7 = reg(I7, L)).

enter(Pc, St, F, L, A) ->
    #func_template{code = ?CODE(_, _, Start, C), regs = Regs} = F#frame.func,
    ?LOAD(Regs, L),
    {?NEAR} = {?FAR},
    case Pc of
        1 when element(?TABLE_FIRST, C) =:= none -> ?GO(Start, undefined, St);
        1 ->
            N = element(?TABLE_FIRST, C),
            N(undefined, St, F, without_moved(element(?TABLE_MOVED, C), L), A, ?NEAR, C, ?RS);
        _ -> resume(Pc, St, ?ENV)
    end.

without_moved([{_, Slot} | Moved], L) -> without_moved(Moved, setelement(Slot, L, undefined));
without_moved([], L) -> L.

resume(Pc, St, ?ENV) ->
    case element(?TABLE_PCS, C) of
        #{Pc := Ix} when Ix > 0 -> (element(Ix, C))(undefined, St, ?ENV);
        #{Pc := Ix} ->
            [T | St1] = St,
            (element(-Ix, C))(T, St1, ?ENV);
        %% nothing is known to come back in here, so nothing was kept for it
        Pcs ->
            X = cx(A, opened(F#frame.func), Pcs, #{}),
            ?GO((from(Pc, e, X#cx{runs = element(?TABLE_RUNS, C)})), undefined, St)
    end.

reg(0, _) -> undefined;
reg(I, L) -> element(I, L).

flushed(F, L, ?RS) ->
    arc_interp_locals_ffi:flush_registers(L, (F#frame.func)#func_template.regs, ?RS).

state(Pc, St, F, L, A) ->
    #state{agent = 'arc@interp@frames':sync(F, A, Pc), pc = Pc, stack = St, locals = L,
           frame = F}.

%% has the general path run Op, which mustn't look at a local that may be in a
%% register, then goes on to N. Out says where N looks for the top
via(Op, St, ?ENV, N, Pc, Out) ->
    stepped('arc@interp@interpreter':step(state(Pc, St, F, L, A), Op), ?KEPT, N, Pc, Out).

via_op(_, St, ?ENV, N, Pc, Out) ->
    via(?OPS:at(Pc, (F#frame.func)#func_template.bytecode), St, ?ENV, N, Pc, Out).

%% the same for the op at Pc when it does look
via_flushed(_, St, ?ENV, N, Pc, Out) ->
    Op = ?OPS:at(Pc, (F#frame.func)#func_template.bytecode),
    flushing(Op, St, ?ENV, N, Pc, Out).

%% and for {Op, I} on a local, leaving T be
via_local(Op, I, T, St, ?ENV, N, P) ->
    Slot = case I < 0 of
        true -> element(I - ?IN_R0 + 2, (F#frame.func)#func_template.regs);
        false -> I
    end,
    case P < 0 of
        true -> flushing({Op, Slot}, [T | St], ?ENV, N, -P, c);
        false -> flushing({Op, Slot}, St, ?ENV, N, P, e)
    end.

flushing(Op, St, ?ENV, N, Pc, Out) ->
    State = state(Pc, St, F, flushed(F, L, ?RS), A),
    case 'arc@interp@interpreter':step(State, Op) of
        {ok, #state{locals = L1, frame = F1}} = Stepped ->
            Mine = case F1 of
                #frame{depth = Depth} when Depth =:= F#frame.depth -> L1;
                #frame{return_to = Saved} -> element(#saved_frame.locals, Saved)
            end,
            reloaded(Stepped, F, C, Mine, N, Pc, Out);
        {error, Exit} -> 'arc@interp@interpreter':after_exit(Exit)
    end.

reloaded(Stepped, F, C, L, N, Pc, Out) ->
    ?LOAD((F#frame.func)#func_template.regs, L),
    stepped(Stepped, ?KEPT, N, Pc, Out).

%% for an op that may go somewhere other than on
via_jumping(Op, St, ?ENV, Pc) ->
    case 'arc@interp@interpreter':step(state(Pc, St, F, flushed(F, L, ?RS), A), Op) of
        {ok, State} -> enter(State);
        {error, Exit} -> 'arc@interp@interpreter':after_exit(Exit)
    end.

%% goes on from what the general path made of the op at Pc of frame F. What it
%% keeps comes in the places N takes it, as ?KEPT
stepped({ok, #state{agent = A, pc = Pc1, stack = St, locals = L, frame = F1} = State}, _,
        F, _, _, _, _, _, _, C, ?RS, N, Pc, Out) ->
    Depth = F#frame.depth,
    case F1 of
        #frame{depth = Depth} when Pc1 =:= Pc + 1 ->
            A1 = made_room(St, F1, L, A, ?FAR, C, ?RS, Pc),
            case Out of
                e -> N(undefined, St, F1, L, A1, ?FAR, C, ?RS);
                c ->
                    [T | St1] = St,
                    N(T, St1, F1, L, A1, ?FAR, C, ?RS)
            end;
        #frame{depth = Inner, return_to = Saved} when Inner =:= Depth + 1 ->
            enter(State#state{frame = F1#frame{return_to = resumable(Saved, C, ?RS, N, Out)}});
        %% a tail call, or a stub that became the real function
        _ -> enter(State)
    end;
stepped({error, Exit}, _, F, _, _, _, _, _, _, _, ?RS, _, _, _) ->
    Flush = fun(#state{locals = L} = State) -> State#state{locals = flushed(F, L, ?RS)} end,
    'arc@interp@interpreter':after_exit('arc@interp@state':map_exit(Exit, Flush)).

resumable(#saved_frame{caller = F, pc = Pc, stack = St, locals = L,
                       expects = Expects}, C, ?RS, N, c) ->
    case (F#frame.func)#func_template.regs of
        Regs when ?FEW(Regs) ->
            #saved_regs{caller = F, pc = Pc, stack = St, locals = L, expects = Expects,
                        code = C, ?FEW_REGS, next = N};
        _ ->
            #saved_all_regs{caller = F, pc = Pc, stack = St, locals = L,
                            expects = Expects, code = C, ?ALL_REGS, next = N}
    end;
resumable(#saved_frame{} = Saved, C, ?RS, N, e) -> resumable(Saved, C, ?RS, spill(N), c);
resumable(#saved_cont{} = Saved, _, ?RS, N, Out) ->
    Resume = #resumption{next = N, takes_top = Out =:= c, ?ALL_REGS},
    Saved#saved_cont{resume = {?SOME, Resume}}.

tdz(T, St, ?ENV, P) when P < 0 -> tdz(T, [T | St], ?ENV, -P);
tdz(_, St, ?ENV, Pc) ->
    Op = {throw_reference_error, <<"Cannot access variable before initialization (TDZ)">>},
    via(Op, St, ?ENV, none, Pc, e).

%% the innermost try of the same call goes on right here
threw(Thrown, St, #frame{try_stack = [{try_frame, Catch, Depth, _} | Tries]} = F, L, A, ?NEAR, C,
      ?RS, _) when not element(?TABLE_DRAFT, C) ->
    resume(Catch, [Thrown | 'arc@interp@state':truncate_stack(St, Depth)],
           F#frame{try_stack = Tries}, L, A, ?FAR, C, ?RS);
threw(Thrown, St, ?ENV, Pc) ->
    State = #state{agent = A, pc = Pc, stack = St, locals = flushed(F, L, ?RS), frame = F},
    'arc@interp@interpreter':after_exit({threw, Thrown, State}).

-define(SIZED(Of, At), {Of} -> N(T, St, F, case D of At end, A, ?NEAR, C, ?RS)).

put_local(T, St, ?ENV, N, D, V) ->
    case L of
        ?SIZED(?OF1, ?AT1(L, V));
        ?SIZED(?OF2, ?AT2(L, V));
        ?SIZED(?OF3, ?AT3(L, V));
        ?SIZED(?OF4, ?AT4(L, V));
        ?SIZED(?OF5, ?AT5(L, V));
        ?SIZED(?OF6, ?AT6(L, V));
        ?SIZED(?OF7, ?AT7(L, V));
        ?SIZED(?OF8, ?AT8(L, V));
        ?SIZED(?OF9, ?AT9(L, V));
        ?SIZED(?OF10, ?AT10(L, V));
        ?SIZED(?OF11, ?AT11(L, V));
        ?SIZED(?OF12, ?AT12(L, V));
        ?SIZED(?OF13, ?AT13(L, V));
        ?SIZED(?OF14, ?AT14(L, V));
        ?SIZED(?OF15, ?AT15(L, V));
        ?SIZED(?OF16, ?AT16(L, V));
        _ -> N(T, St, F, setelement(D, L, V), A, ?NEAR, C, ?RS)
    end.

%% building

%% code that works on objects, calls functions or has many locals is built twice
build(A, #func_template{bytecode = ?PACKED_CODE(_, _)} = Template) ->
    build(A, arc_rt_packed_code_ffi:unpacked(Template));
build(A, #func_template{bytecode = Packed} = Template) ->
    #func_template{bytecode = Ops} = Opened = opened(Template),
    Draft = ?LOCALS:has_runs(Template#func_template.local_count)
        orelse lists:any(fun knows_more/1, tuple_to_list(Ops)),
    build(A, Opened, Packed, Draft, #{}).

%% with its ops in a tuple, for as long as it takes to build its code
opened(#func_template{bytecode = Packed} = Template) ->
    Template#func_template{bytecode = ?OPS:to_tuple(Packed)}.

build(#agent{store = #store{meta = Meta}} = A, Template0, Packed, Draft, Hints) ->
    Runs = case Draft of
        true -> none;
        false -> ?LOCALS:runs(Template0)
    end,
    #func_template{bytecode = Ops, functions = Functions} = Template = case Runs of
        none -> Template0;
        _ -> Template0#func_template{local_count = ?LOCALS:padded(Template0#func_template.local_count)}
    end,
    {Numbered, NextId} = number_children(Functions, Meta#store_meta.next_template_id),
    FirstFields = first_fields(Template),
    Joins = case FirstFields of
        {First, _, Fields} -> [First + length(Fields)];
        none -> []
    end,
    {Heads, Keys} = survey(Ops, 1, tuple_size(Ops), 1, #{}, Joins, Meta#store_meta.thread_keys),
    Pcs = maps:from_list(places(Heads, ?TABLE_RUNS + 1, Ops)),
    Template1 = Template#func_template{functions = Numbered},
    X0 = fields_shape(FirstFields, cx(A, Template1, Pcs, Keys)),
    X = case Draft of
        true -> X0#cx{draft = true};
        false -> X0#cx{hints = Hints, runs = Runs}
    end,
    Rest = [at(Pc, wants(element(Pc, Ops)), X) || Pc <- Heads],
    Moved = moved_parameters(Template),
    Reads = case Template0#func_template.code of
        ?CODE(_, _, _, Drafted) -> element(?TABLE_READS_ARGUMENTS, Drafted);
        _ -> lists:any(fun op_reads_arguments/1, tuple_to_list(Ops))
    end,
    {Handed, Entry} = case Draft of
        true -> ?CALLS:draft_entry(Template1, Reads, Moved);
        false -> ?CALLS:entry(Template, Reads, Moved)
    end,
    {Start, AtOne} = case loader(Template, Handed) of
        none -> {from(1, e, X), none};
        Loader -> {Loader, from(1, e, X)}
    end,
    Table = list_to_tuple([Pcs, AtOne, Draft, Reads, Moved, Runs | Rest]),
    Code = ?CODE(takes_this(Template), Entry, Start, Table),
    %% code takes room too, and it is a full gc that lets go of it
    Weight = (tuple_size(Ops) + 32) div ?OPS_PER_CELL,
    Meta1 = Meta#store_meta{next_template_id = NextId, thread_keys = Keys,
                            major_live = Meta#store_meta.major_live - Weight},
    {Template1#func_template{code = Code, bytecode = Packed},
     with_meta(A#agent{gc_at = A#agent.gc_at - Weight}, Meta1)}.

%% what to run in place of a draft, once that has been built
redrafted(A, #func_template{id = Id, name = Name}) ->
    Known = case ?META(A) of
        #store_meta{threaded = #{Id := Lately}} -> Lately;
        #store_meta{threaded_before = #{Id := Before}} -> Before;
        #store_meta{ran_once = #{Id := Once}} -> Once;
        _ -> none
    end,
    case Known of
        #func_template{code = ?CODE(_, _, _, C)} when element(?TABLE_DRAFT, C) -> none;
        #func_template{name = Name} -> Known;
        #func_template{} -> Known#func_template{name = Name};
        none -> none
    end.

%% whether a function's code has run before, or has no id to tell by
ran(_, #func_template{id = 0}) -> true;
ran(A, #func_template{id = Id}) ->
    case ?META(A) of
        #store_meta{threaded = #{Id := _}} -> true;
        #store_meta{ran_once = #{Id := _}} -> true;
        #store_meta{ran_before = #{Id := _}} -> true;
        #store_meta{threaded_before = #{Id := _}} -> true;
        _ -> false
    end.

%% counts a draft's way out or trip round a loop, and after a few of them builds
%% it again for what its locals then hold, which can write to any prototype's cell
draft_ran(#frame{func = #func_template{id = Id} = Draft} = F, L, A, ?RS) ->
    #store_meta{draft_runs = Runs} = Meta = ?META(A),
    case {redrafted(A, Draft), maps:get(Id, Runs, {1, #{}})} of
        {none, {Run, Notes}} when Run < ?DRAFT_RUNS ->
            {none, with_meta(A, Meta#store_meta{draft_runs = Runs#{Id => {Run + 1, Notes}}})};
        {none, {_, #{waiting := {Template, AtRest}} = Notes}} ->
            case lists:all(fun(P) -> arc_rt_store_ffi:is_watched(P, A) end, AtRest) of
                true ->
                    A1 = finished(Template, A),
                    {redrafted(A1, Draft), A1};
                false ->
                    Waited = (maps:remove(waiting, Notes))#{waited => true},
                    rebuilt(Draft, Waited, flushed(F, L, ?RS), A)
            end;
        {none, {_, Notes}} -> rebuilt(Draft, Notes, flushed(F, L, ?RS), A);
        {Template, _} -> {Template, A}
    end.

%% code that takes an object to keep what it has waits for a few runs more, to see
%% whether that gets written to
rebuilt(#func_template{id = Id} = Draft, Notes, L, A) ->
    Opened = opened(Draft),
    Hints = hints(A, Opened, Notes, L),
    {Placed, A1} = placed(Hints, A),
    {Template, A2} = build(A1, Opened, Draft#func_template.bytecode, false, Placed),
    case [P || {_, {at_rest, P, _}} <- Hints] of
        [] -> {Template, finished(Template, A2)};
        AtRest ->
            #store_meta{draft_runs = Runs} = Meta = ?META(A2),
            Runs1 = Runs#{Id => {?NOTED_RUNS, Notes#{waiting => {Template, lists:usort(AtRest)}}}},
            {none, with_meta(A2, Meta#store_meta{draft_runs = Runs1})}
    end.

%% what is built already of those that Runs has as drafts
waiting_code(Runs) ->
    maps:from_list([{Id, Template} || {Id, {_, #{waiting := {Template, _}}}} <- maps:to_list(Runs)]).

finished(#func_template{id = Id} = Template, A) ->
    #store_meta{draft_runs = Runs} = Meta = ?META(A),
    Meta1 = Meta#store_meta{draft_runs = maps:remove(Id, Runs)},
    with_meta(A, case Meta1 of
        _ when Id =:= 0 -> Meta1;
        #store_meta{ran_once = #{Id := _} = Once} ->
            Meta1#store_meta{ran_once = Once#{Id := Template}};
        #store_meta{threaded = Threaded} ->
            Meta1#store_meta{threaded = Threaded#{Id => Template}}
    end).

with_meta(#agent{store = Store} = A, Meta) -> A#agent{store = Store#store{meta = Meta}}.

with_callees(#agent{store = Store} = A, Callees) ->
    A#agent{store = Store#store{callees = Callees}}.

%% what a write at Pc finds, as {shape, slot}, or {adds, shape} where it makes the slot
noting(below, c, K, Pc, N) when ?IS_OP(N) ->
    fun(T, [Recv | _] = St, ?ENV) -> ?GO(N, T, St, noted(Recv, K, Pc, F, A)) end;
noting(below, e, K, Pc, N) when ?IS_OP(N) ->
    fun(T, [_, Recv | _] = St, ?ENV) -> ?GO(N, T, St, noted(Recv, K, Pc, F, A)) end;
noting(I, _, K, Pc, N) when ?IS_OP(N) ->
    ?FN -> ?GO(N, T, St, noted(?RD(I), K, Pc, F, A)) end.

noted(Recv, K, Pc, #frame{func = #func_template{id = Id}}, A) ->
    case ?META(A) of
        #store_meta{draft_runs = #{Id := {Run, Notes}} = Runs} = Meta when Run >= ?NOTED_RUNS ->
            Note = case arc_interp_ffi:cell_of(A, Recv) of
                Cell when ?IS_SHAPED(Cell) ->
                    case ?OFFSETS(Cell) of
                        #{?KEY_ID(K) := {_, At}} -> {?SHAPE_ID(Cell), At};
                        _ -> {adds, ?SHAPE_ID(Cell)}
                    end;
                _ -> none
            end,
            with_meta(A, Meta#store_meta{draft_runs = Runs#{Id := {Run, Notes#{Pc => Note}}}});
        _ -> A
    end.

%% Fn has its last code now, for the sites that knew it before
completed(A, Fn, Closure) ->
    case ?CALLS:callee(Closure) of
        none -> A;
        Facts -> with_callees(A, arc_rt_callees_ffi:fill(Fn, Facts, ?CALLEES(A)))
    end.

round_again(Pc, S) ->
    ?PUSHING(S,
             case draft_ran(F, L, A, ?RS) of
                 {none, A1} -> resume(Pc, St, F, L, A1, ?NEAR, C, ?RS);
                 {#func_template{code = ?CODE(_, _, _, C1), local_count = Count} = Template, A1} ->
                     resume(Pc, St, F#frame{func = Template}, ?LOCALS:sized(L, Count), A1, ?FAR,
                            C1, ?RS)
             end).

leaving(N) when ?IS_OP(N) ->
    ?FN ->
        case draft_ran(F, L, A, ?RS) of
            {none, A1} ->
                ?STAY,
                ?GO1(N, T, St, A1);
            {_, A1} -> ?GO(N, T, St, A1)
        end
    end.

op_reads_arguments(spread_arguments) -> true;
op_reads_arguments(compile_self) -> true;
op_reads_arguments(Op) when is_tuple(Op) ->
    case element(1, Op) of
        create_arguments -> true;
        apply_arguments -> true;
        create_rest_array -> true;
        _ -> false
    end;
op_reads_arguments(_) -> false.

%% whether an op is built better once its function has run
knows_more({new_object_shaped, _, _}) -> true;
knows_more({call, _}) -> true;
knows_more({call_new, _}) -> true;
knows_more({call_constructor, _}) -> true;
knows_more({call_constructor_spread, 1}) -> true;
knows_more(get_super_value) -> true;
knows_more({get_boxed_once, _}) -> true;
knows_more({get_env_boxed_once, _}) -> true;
knows_more(Op) -> field_use(Op) =/= none.

%% {where the object comes from, key} for an op on a named field
field_use(Op) ->
    case Op of
        {get_local_field, I, K} -> {I, K};
        {get_local_field_keep, I, K} -> {I, K};
        {get_local_field_call, I, K} -> {I, K};
        {bin_op_local_field, _, I, K} -> {I, K};
        {put_local_local_field, I, _, K} -> {I, K};
        {put_local_const_field, I, _, K} -> {I, K};
        {define_local_const_field, I, _, K} -> {I, K};
        {get_field, K} -> {top, K};
        {get_field_keep, K} -> {top, K};
        {get_field_call, K} -> {top, K};
        {get_field_call1, K, _} -> {top, K};
        {put_field, K} -> {below, K};
        {put_field_pop, K} -> {below, K};
        _ -> none
    end.

%% by pc, the shape each such op would have met, as far as L tells. One it does
%% not tell takes what another found for the same key
hints(A, #func_template{id = Id, bytecode = Ops} = Template, Notes, L) ->
    Learning = learning(tuple_to_list(Ops), 1),
    %% that many functions have the id 0
    CanWait = Id =/= 0 andalso not ?IN_MAP(waited, Notes),
    {_, Captured} = ?CALLS:laid_out(Template),
    Met = [begin
               Recv = receiver(From, Pc, Ops, A, L),
               Own = case Notes of
                   #{Pc := Note} when is_tuple(Note) -> Note;
                   _ ->
                       case known(A, Op, Recv, K, met(A, Recv, K)) of
                           none when element(1, Op) =:= get_field, Recv =/= miss;
                                     element(1, Op) =:= get_local_field;
                                     element(1, Op) =:= bin_op_local_field ->
                               case from_outside(From, Pc, Ops, Captured) of
                                   true -> at_rest(A, Recv, K, CanWait);
                                   false -> none
                               end;
                           Hint0 -> Hint0
                       end
               end,
               {Pc, Op, K, Own, Recv}
           end || {Pc, Op} <- Learning, {From, {?KEY_NAMED, _, _} = K} <- [field_use(Op)]],
    Written = [Recv || {_, Op, _, _, Recv} <- Met, writes_field(element(1, Op))],
    ByKey = maps:from_list([{K, Hint} || {_, _, K, {Seen, At} = Hint, _} <- Met, Seen =/= adds, At >= 0]),
    [{Pc, Hint} || {Pc, Op, K, Own, Recv} <- Met,
                   Hint <- [case Own of
                                none when Recv =:= miss, not ?IN_MAP(K, ByKey) -> guessed(A, Op, K);
                                none -> maps:get(K, ByKey, none);
                                {at_rest, P, _} ->
                                    case lists:member(P, Written) of
                                        true -> none;
                                        false -> Own
                                    end;
                                _ -> own_method(A, Op, Own, Recv)
                            end],
                   Hint =/= none]
        ++ [{Pc, Hint} || {Pc, Op} <- Learning, Hint <- [learnt(A, Op, Pc, Ops, L)], Hint =/= none].

%% for a call of a method that the receiver has itself, where to find what the call takes
own_method(A, Op, {Shape, At} = Own, Recv) when is_integer(Shape), is_integer(At), At >= 0 ->
    case calls_field(element(1, Op)) andalso arc_interp_ffi:cell_of(A, Recv) of
        Cell when ?IS_SHAPED(Cell), ?SHAPE_ID(Cell) =:= Shape ->
            Fn = ?SLOT_AT(Cell, At),
            case ?IS_HANDLE(Fn) andalso callee(A, Fn) of
                Facts when is_tuple(Facts) -> {own, Shape, At, Fn, Facts};
                _ -> Own
            end;
        _ -> Own
    end;
own_method(_, _, Own, _) -> Own.

learning([{call_method, _} = Op | Ops], Pc) -> [{Pc, Op} | learning(Ops, Pc + 1)];
learning([Op | Ops], Pc) ->
    case knows_more(Op) of
        true -> [{Pc, Op} | learning(Ops, Pc + 1)];
        false -> learning(Ops, Pc + 1)
    end;
learning([], _) -> [].

%% the hint for an op that isn't on a named field, or none
learnt(A, Op, Pc, Ops, L) ->
    case Op of
        {call, Arity} -> called(A, Pc, Arity, Ops, L);
        {call_method, Arity} -> called(A, Pc, Arity, Ops, L);
        {call_new, Arity} -> makes(A, Pc, Arity, Ops, L);
        {call_constructor, Arity} -> supers(A, Pc, Arity, Ops, L);
        {call_constructor_spread, 1} -> supers(A, Pc, 1, Ops, L);
        get_super_value -> above(A, Pc, Ops, L);
        {get_env_boxed_once, I} -> settled(A, element(I, element(1, L)));
        {get_boxed_once, I} -> settled(A, element(I, L));
        _ -> none
    end.

%% what a box holds that gets its value just once, if it has it by now. Long text stays
%% out, as the code can outlive the box
settled(A, Box) ->
    case arc_interp_ffi:box_get(A, Box) of
        undefined -> none;
        V when is_binary(V), byte_size(V) > 64 -> none;
        V when is_number(V), not is_integer(V) -> {settled, Box, V};
        V when is_integer(V), V < 1 bsl 59, V > -(1 bsl 59) -> {settled, Box, V};
        V when is_binary(V); is_boolean(V); V =:= null -> {settled, Box, V};
        _ -> none
    end.

%% the hints by pc, with {callee, Fn, Facts} now {known, Place, Id}, {makes, How, Fn, _, _}
%% now {makes, How, Place, Id}, {supers, How, Fn, _, Target, Made} now
%% {supers, How, Place, Id, Target, Made}, {own, Shape, At, Fn, _} now
%% {own, Shape, At, Place, Id}, and what is on
%% a prototype {the receiver's shape, its prototype, {the value, Place, Id}}
placed(Hints, A) ->
    {Placed, A1} = lists:mapfoldl(fun({Pc, Hint}, Acc) ->
                                      {Hint1, Acc1} = placed_one(Hint, Acc),
                                      {{Pc, Hint1}, Acc1}
                                  end, A, Hints),
    {maps:from_list(Placed), A1}.

placed_one({callee, Fn, Facts}, A) when ?IS_HANDLE(Fn) ->
    {Place, Id, A1} = remembered(A, Fn, [], Fn, Facts),
    case Facts of
        {builtin, Token} -> {{builtin, Place, Id, Token}, A1};
        _ -> {{known, Place, Id}, A1}
    end;
placed_one({at_rest, P, V}, A) -> placed_one({this, P, {own, V}}, A);
placed_one({this, P, {own, V}}, A) ->
    {Place, Id, A1} = remembered(arc_rt_store_ffi:watched(P, A), {P, own}, [P], none, {}),
    {{this, P, {V, Place, Id}}, A1};
placed_one({Seen, P, {found, K, V, Facts, Through}}, A) ->
    {Place, Id, A1} = remembered(lists:foldl(fun arc_rt_store_ffi:watched/2, A, Through), {P, K}, Through, V,
                                 Facts),
    {{Seen, P, {V, Place, Id}}, A1};
placed_one({makes, How, Fn, Through, Facts}, A) ->
    {Place, Id, A1} = remembered(lists:foldl(fun arc_rt_store_ffi:watched/2, A, Through), {Fn, new},
                                 Through, Fn, Facts),
    {{makes, How, Place, Id}, A1};
placed_one({own, Shape, At, Fn, Facts}, A) ->
    {Place, Id, A1} = remembered(A, Fn, [], Fn, Facts),
    {{own, Shape, At, Place, Id}, A1};
placed_one({supers, How, Fn, Facts, Target, Made}, A) ->
    {Place, Id, A1} = remembered(A, {Target, {super, Fn}}, [], Fn, Facts),
    {{supers, How, Place, Id, Target, Made}, A1};
placed_one({settled, Box, _} = Hint, A) ->
    Meta = #store_meta{boxes_known = Known} = ?META(A),
    {Hint, with_meta(A, Meta#store_meta{boxes_known = max(Known, Box + 1)})};
placed_one(Hint, A) -> {Hint, A}.

remembered(A, Sought, Through, Found, Facts) ->
    {Place, Id, Callees} = arc_rt_callees_ffi:add(Sought, Through, Found, Facts, ?CALLEES(A)),
    {Place, Id, with_callees(A, Callees)}.

%% what `new` at Pc would call now, and the objects it takes its prototype from that
%% can get another, or none
makes(A, Pc, Arity, Ops, L) ->
    case called(A, Pc, Arity, Ops, L) of
        {callee, Fn, Facts} when ?IS_HANDLE(Fn) ->
            Cell = arc_interp_ffi:cell_of(A, Fn),
            case ?CALLS:prototype_from(Fn, Cell) of
                none -> none;
                {_, Through} -> {makes, constructed(Cell), Fn, Through, Facts}
            end;
        _ -> none
    end.

%% the same for super() in a class, which makes an object for that class or one below it
supers(A, Pc, Arity, Ops, L) ->
    case {called(A, Pc, Arity + 1, Ops, L), maker(Pc - 1, Arity, Ops)} of
        {{callee, Fn, Facts}, From} when ?IS_HANDLE(Fn), From =/= none ->
            Target = pushed(From, Ops, A, L, 1),
            case ?CALLS:prototype_from(Target, arc_interp_ffi:cell_of(A, Target)) of
                {Made, []} ->
                    case constructed(arc_interp_ffi:cell_of(A, Fn)) of
                        none -> none;
                        How -> {supers, How, Fn, Facts, Target, Made}
                    end;
                _ -> none
            end;
        _ -> none
    end.

constructed(Cell) ->
    case ?CALLS:closure_in(Cell) of
        none -> none;
        Closure -> ?CALLS:constructs(Closure)
    end.

%% what super.name at Pc finds, and by way of which prototypes, or none
above(A, Pc, Ops, L) ->
    case Pc > 2 andalso element(Pc - 1, Ops) of
        {push_const, Name} when is_binary(Name) ->
            Base = pushed(Pc - 2, Ops, A, L, 2),
            case arc_rt_val_ffi:property_key_of(Name) of
                {?KEY_NAMED, _, _} = K when ?IS_HANDLE(Base) ->
                    case found(A, {?SOME, Base}, K, 3, []) of
                        none -> none;
                        Found -> {super, Base, Found}
                    end;
                _ -> none
            end;
        _ -> none
    end.

%% what a call at Pc would call now, or none
called(A, Pc, Arity, Ops, L) ->
    case maker(Pc - 1, Arity, Ops) of
        none -> none;
        From ->
            case pushed(From, Ops, A, L, 8) of
                miss -> none;
                Fn ->
                    case callee(A, Fn) of
                        none -> none;
                        Facts -> {callee, Fn, Facts}
                    end
            end
    end.

%% the op, at Pc or before, that pushed what lies under Depth others, or none
%% when an op on the way back isn't a plain one
maker(0, _, _) -> none;
maker(Pc, Depth, Ops) ->
    case moves(element(Pc, Ops)) of
        none -> none;
        {_, Leaves} when Depth =:= 0, Leaves > 0 -> Pc;
        {_, 2} when Depth =:= 1 -> none;
        {Takes, Leaves} -> maker(Pc - 1, Depth - Leaves + Takes, Ops)
    end.

%% how much an op takes off the stack and how much it leaves there
moves(Op) ->
    case Op of
        {push_const, _} -> {0, 1};
        {array_of_constants, _} -> {0, 1};
        {get_local, _} -> {0, 1};
        {get_env, _} -> {0, 1};
        {get_boxed, _} -> {0, 1};
        {get_boxed_once, _} -> {0, 1};
        {get_env_boxed, _} -> {0, 1};
        {get_env_boxed_once, _} -> {0, 1};
        {get_grouped, _, _} -> {0, 1};
        {get_grouped_boxed, _, _} -> {0, 1};
        {get_global, _} -> {0, 1};
        {get_local_field, _, _} -> {0, 1};
        {get_local_field_call, _, _} -> {0, 1};
        {bin_op_local_local, _, _, _} -> {0, 1};
        {bin_op_local_const, _, _, _} -> {0, 1};
        {post_inc_local, _} -> {0, 1};
        {post_dec_local, _} -> {0, 1};
        {get_elem_locals, _, _} -> {0, 1};
        {get_elem_post_inc, _, _} -> {0, 1};
        {make_closure, _} -> {0, 1};
        spread_arguments -> {0, 1};
        get_prototype_of -> {1, 1};
        get_super_value -> {3, 1};
        {get_local_field_keep, _, _} -> {0, 2};
        {inc_local, _} -> {0, 0};
        {dec_local, _} -> {0, 0};
        {get_field, _} -> {1, 1};
        {get_field_call, _} -> {1, 1};
        {get_field_call1, _, _} -> {1, 1};
        {bin_op_const, _, _} -> {1, 1};
        {bin_op_local, _, _} -> {1, 1};
        {bin_op_local_field, _, _, _} -> {1, 1};
        {unary_op, _} -> {1, 1};
        {get_field_keep, _} -> {1, 2};
        {put_local, _} -> {1, 0};
        {put_grouped, _, _} -> {1, 0};
        {bin_op, _} -> {2, 1};
        get_elem -> {2, 1};
        {array_from, Count} -> {Count, 1};
        {new_object_shaped, _, Count} -> {Count, 1};
        {call, Arity} -> {Arity + 1, 1};
        {call_new, Arity} -> {Arity + 1, 1};
        {call_method, Arity} -> {Arity + 2, 1};
        _ -> none
    end.

receiver(below, _, _, _, _) -> miss;
receiver(top, Pc, Ops, A, L) -> pushed(Pc - 1, Ops, A, L, 4);
receiver(I, _, _, _, L) -> element(I, L).

%% whether that is global, captured, or a property of something that is. What a function
%% gets or makes may be another object in each call. For a receiver that receiver/5 found,
%% which doesn't look far back
from_outside(top, 1, _, _) -> false;
from_outside(top, Pc, Ops, Captured) ->
    case element(Pc - 1, Ops) of
        {Get, _} when Get =:= get_field; Get =:= get_field_keep ->
            from_outside(top, Pc - 1, Ops, Captured);
        {Get, I, _} when Get =:= get_local_field; Get =:= get_local_field_keep -> I =< Captured;
        {Get, I} when Get =:= get_local; Get =:= get_boxed; Get =:= get_boxed_once ->
            I =< Captured;
        {Get, _} -> Get =:= get_global orelse Get =:= get_env orelse Get =:= get_env_boxed
                        orelse Get =:= get_env_boxed_once;
        _ -> false
    end;
from_outside(I, _, _, Captured) -> I =< Captured.

%% what the op at Pc would push now, or miss
pushed(Pc, _, _, _, Back) when Pc =:= 0; Back =:= 0 -> miss;
pushed(Pc, Ops, A, L, Back) ->
    case element(Pc, Ops) of
        {get_local, I} -> element(I, L);
        {get_local_field, I, K} -> arc_interp_prop_ffi:get_field(A, element(I, L), K);
        {get_local_field_keep, I, K} -> arc_interp_prop_ffi:get_field(A, element(I, L), K);
        {Get, K} when Get =:= get_field; Get =:= get_field_keep ->
            arc_interp_prop_ffi:get_field(A, pushed(Pc - 1, Ops, A, L, Back - 1), K);
        {get_elem_locals, I, J} -> arc_interp_prop_ffi:get_elem(A, element(I, L), element(J, L));
        {get_env, I} -> element(I, element(1, L));
        {get_boxed, I} -> arc_interp_ffi:box_get(A, element(I, L));
        {get_env_boxed, I} -> arc_interp_ffi:box_get(A, element(I, element(1, L)));
        {get_boxed_once, I} -> arc_interp_ffi:box_get(A, element(I, L));
        {get_env_boxed_once, I} -> arc_interp_ffi:box_get(A, element(I, element(1, L)));
        {get_grouped, G, I} -> element(I, element(G, L));
        {get_grouped_boxed, G, I} -> arc_interp_ffi:box_get(A, element(I, element(G, L)));
        {get_global, K} ->
            arc_interp_prop_ffi:get_global(A, element(?REALM_LEXICAL_GLOBALS, A#agent.realm), K);
        get_prototype_of -> prototype(arc_interp_ffi:cell_of(A, pushed(Pc - 1, Ops, A, L, Back - 1)));
        get_super_value ->
            case above(A, Pc, Ops, L) of
                {super, _, {found, _, V, _, _}} -> V;
                none -> miss
            end;
        _ -> miss
    end.

prototype(Cell) ->
    case Cell of
        {?SOBJECT_TAG, _, {?SOME, Proto}, _, _, _} -> Proto;
        #s_closure{} -> element(2, ?PROTO_OF(Cell));
        _ -> miss
    end.

met(A, V, K) ->
    case arc_interp_ffi:cell_of(A, V) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                #{?KEY_ID(K) := {SK, At}} when ?SAME_TEXT(SK, K) -> {?SHAPE_ID(Cell), At};
                #{?KEY_ID(K) := _} -> none;
                _ -> {?SHAPE_ID(Cell), -1}
            end;
        _ -> none
    end.

%% for a read or call that would find K on a prototype, {shape, the prototype, what
%% is there and by way of which prototypes}
known(A, Op, Recv, K, {Shape, -1} = Hint) ->
    case element(1, Op) of
        Name when Name =:= get_local_field_call; Name =:= get_field_call;
                  Name =:= get_field_call1; Name =:= get_local_field; Name =:= get_field;
                  Name =:= get_local_field_keep; Name =:= get_field_keep ->
            Above = ?SHAPED_PROTO(arc_interp_ffi:cell_of(A, Recv)),
            case found(A, Above, K, 3, []) of
                none -> Hint;
                Found ->
                    {?SOME, P} = Above,
                    {Shape, P, Found}
            end;
        _ -> Hint
    end;
%% for a call of a method that isn't one of an object with a shape, the same with what
%% the receiver is in place of its shape
known(A, Op, Recv, K, none) when ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
    case is_method_use(element(1, Op)) of
        true ->
            case unshaped(A, Recv, K) of
                {Is, {?SOME, P} = Above} ->
                    case found(A, Above, K, 3, []) of
                        none -> none;
                        Found -> {Is, P, Found}
                    end;
                own ->
                    case found(A, {?SOME, Recv}, K, 1, []) of
                        {found, _, V, _, _} = Found when ?IS_HANDLE(V) -> {this, Recv, Found};
                        _ -> none
                    end;
                _ -> none
            end;
        false -> none
    end;
known(_, _, _, _, Hint) -> Hint.

%% code can outlive what it was made from, so a long text stays out of it
-define(IS_SMALL(V), (is_number(V) orelse is_atom(V) orelse is_binary(V) andalso byte_size(V) =< 64)).

%% for a read from an object without a shape, such as an enum or a class with constants,
%% {this, the object, {own, what it has for K}} if nothing wrote to it since it's watched,
%% or {at_rest, the object, what it has} if it isn't watched and the code can wait
at_rest(A, Recv, K, CanWait) when ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
    case unshaped(A, Recv, K) =:= own andalso held(arc_interp_ffi:cell_of(A, Recv), K) of
        {found, V} when ?IS_SMALL(V) ->
            case arc_rt_store_ffi:is_watched(Recv, A) of
                true -> {this, Recv, {own, V}};
                false when CanWait -> {at_rest, Recv, V};
                false -> none
            end;
        _ -> none
    end;
at_rest(_, _, _, _) -> none.

%% the same for a receiver that nothing tells of yet, where only an array or only a
%% string has such a method
guessed(A, Op, K) ->
    Protos = [{?ARRAYOBJ_TAG, ?REALM_ARRAY}, {string, ?REALM_STRING}],
    case [Guess || {Is, At} <- Protos,
                   P <- [element(?BUILTINPAIR_PROTOTYPE, element(At, A#agent.realm))],
                   {found, _, _, _, _} = Found <- [found(A, {?SOME, P}, K, 1, [])],
                   Guess <- [{Is, P, Found}]] of
        [Guess] when is_tuple(Op) ->
            case is_method_use(element(1, Op)) of
                true -> Guess;
                false -> none
            end;
        _ -> none
    end.

is_method_use(Name) ->
    calls_field(Name) orelse Name =:= get_local_field_keep orelse Name =:= get_field_keep.

writes_field(Name) ->
    Name =:= put_field orelse Name =:= put_field_pop orelse Name =:= put_local_local_field
    orelse Name =:= put_local_const_field.

calls_field(Name) ->
    Name =:= get_local_field_call orelse Name =:= get_field_call orelse Name =:= get_field_call1.

%% {what V is, its prototype} when it has no K of its own, or own
unshaped(A, V, _) when ?IS_STR(V) ->
    {string, element(?BUILTINPAIR_AS_PROTO, element(?REALM_STRING, A#agent.realm))};
unshaped(A, V, K) ->
    case arc_interp_ffi:cell_of(A, V) of
        {?SARRAY_TAG, _, Proto} -> {?ARRAYOBJ_TAG, Proto};
        #s_closure{template = Template, unit = Unit} when ?CLOSURE_KEY_IS_PLAIN(Template, K) ->
            {closure, ?CLOSURE_PROTO(Template, Unit)};
        {?SPROMISE_TAG, _, Proto, _} -> {?PROMISEOBJ_TAG, Proto};
        {?STYPEDARRAY_TAG, _, _, _, _, Proto} ->
            case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
                true -> {?TYPEDARRAYOBJ_TAG, {?SOME, Proto}};
                false -> none
            end;
        {?SBUFFER_TAG, _, Proto} -> {?ARRAYBUFFEROBJ_TAG, {?SOME, Proto}};
        {?SOBJECT_TAG, Kind, _, #{?KEY_ID(K) := _}, _, _}
          when ?IS_PLAIN_KIND(Kind); ?IS_LISTED_KIND(Kind) -> own;
        {?SOBJECT_TAG, Kind, Proto, Props, _, _}
          when is_tuple(Kind), not ?IN_MAP(?KEY_ID(K), Props) ->
            case arc_rt_obj_ffi:named_plain(Kind, K) of
                true -> {element(1, Kind), Proto};
                false -> none
            end;
        _ -> none
    end.

found(A, {?SOME, Proto}, K, Left, Through) when ?IS_HANDLE(Proto), Left > 0 ->
    case held(arc_interp_ffi:cell_of(A, Proto), K) of
        {found, V} ->
            Facts = case callee(A, V) of
                none -> {};
                Known -> Known
            end,
            {found, K, V, Facts, [Proto | Through]};
        {above, Above} -> found(A, Above, K, Left - 1, [Proto | Through]);
        none -> none
    end;
found(_, _, _, _, _) -> none.

held({?SOBJECT_TAG, Kind, Above, Props, _, _}, K)
  when ?IS_PLAIN_KIND(Kind); ?IS_LISTED_KIND(Kind) ->
    case arc_rt_obj_ffi:named_plain(Kind, K) andalso Props of
        #{?KEY_ID(K) := [V | _]} -> {found, V};
        #{?KEY_ID(K) := {Text, V, _}} when Text =:= ?KEY_TEXT(K) -> {found, V};
        #{?KEY_ID(K) := _} -> none;
        false -> none;
        _ -> {above, Above}
    end;
held(Cell, K) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{?KEY_ID(K) := {SK, At}} when ?SAME_TEXT(SK, K) -> {found, ?SLOT_AT(Cell, At)};
        #{?KEY_ID(K) := _} -> none;
        _ -> {above, ?SHAPED_PROTO(Cell)}
    end;
held(_, _) -> none.

%% what arc_rt_callees_ffi keeps of a function, {} when it has yet to get its last
%% code, or none
callee(A, Fn) ->
    case ?CALLS:closure_in(arc_interp_ffi:cell_of(A, Fn)) of
        #s_closure{template = Template} = Closure ->
            case redrafted(A, Template) of
                none ->
                    case Template#func_template.code of
                        ?CODE(_, _, _, C) when not element(?TABLE_DRAFT, C) -> ?CALLS:callee(Closure);
                        _ -> {}
                    end;
                Final -> ?CALLS:callee(Closure#s_closure{template = Final})
            end;
        none ->
            case arc_interp_ffi:cell_of(A, Fn) of
                {?SOBJECT_TAG, {?NATIVEFN_TAG, Token, _, _, _, _}, _, _, _, _} -> {builtin, Token};
                _ -> none
            end
    end.

hint(Pc, #cx{hints = Hints}) -> maps:get(Pc, Hints, {none, 0}).

%% that may come from a read, and a frozen object is there to be read
put_hint(Pc, K, #cx{shapes = Shapes} = X) ->
    case hint(Pc, X) of
        {_, -1} -> {none, 0};
        {adds, Shape} ->
            Step = ?SHAPE_STEP(K),
            case arc_rt_shapes_ffi:next(Shapes, Shape, Step) of
                {_, _} = Next when ?KEY_ID(K) =/= ?KEY_ID(?PROTO_KEY) -> {adds, Shape, Next};
                _ -> {none, 0}
            end;
        {Shape, _} = Hint ->
            case Shapes of
                #{Shape := {?SHAPE_TAG, _, {_, _, ?FROZEN, _}, _, _, _, _}} -> {none, 0};
                _ -> Hint
            end
    end.

cx(A, #func_template{bytecode = Ops, lines = Lines, regs = Regs} = Template, Pcs, Keys) ->
    #cx{ops = Ops, lines = Lines, pcs = Pcs, regs = Regs, keys = Keys, template = Template,
        returns = returns(Template), shapes = (A#agent.store)#store.shapes, fields = none,
        draft = false, hints = #{}, here = 0, runs = none}.

%% the writes a constructor likely opens with, as {Pc, object's slot, [{Key,
%% slot or {constant}, whether by the setter's rules}]}
first_fields(#func_template{is_constructor = true, is_derived_constructor = false,
                            bytecode = Ops}) ->
    first_fields(Ops, 1);
first_fields(_) -> none.

first_fields(Ops, Pc) when Pc =< tuple_size(Ops) ->
    case element(Pc, Ops) of
        {Tag, I, _, _} when Tag =:= put_local_local_field; Tag =:= put_local_const_field;
                            Tag =:= define_local_const_field ->
            case fields(Ops, Pc, I, #{?KEY_ID(?PROTO_KEY) => nil}) of
                [_, _ | _] = Fields -> {Pc, I, Fields};
                _ -> none
            end;
        _ -> first_fields(Ops, Pc + 1)
    end;
first_fields(_, _) -> none.

fields(Ops, Pc, I, Seen) when map_size(Seen) =< 16 ->
    case element(Pc, Ops) of
        {put_local_local_field, I, J, {?KEY_NAMED, Id, _} = K} when not ?IN_MAP(Id, Seen) ->
            [{K, J, true} | fields(Ops, Pc + 1, I, Seen#{Id => nil})];
        {Tag, I, V, {?KEY_NAMED, Id, _} = K}
          when not ?IN_MAP(Id, Seen),
               (Tag =:= put_local_const_field orelse Tag =:= define_local_const_field) ->
            [{K, {V}, Tag =:= put_local_const_field} | fields(Ops, Pc + 1, I, Seen#{Id => nil})];
        _ -> []
    end;
fields(_, _, _, _) -> [].

%% the shape those writes have taken a new object to, unless a jump lands
%% among them
fields_shape({Pc, _, Fields} = Run, #cx{pcs = Pcs, shapes = Shapes} = X) ->
    Past = Pc + length(Fields),
    case ?IN_MAP(Past, Pcs)
         andalso not lists:any(fun(P) -> ?IN_MAP(P, Pcs) end, lists:seq(Pc + 1, Past - 1))
         andalso shape_after(Fields, Shapes, ?RECEIVER_HELD) of
        {_, _} = Shape -> X#cx{fields = {Run, Shape}};
        _ -> X
    end;
fields_shape(none, X) -> X.

shape_after([{K, _, _} | Fields], Shapes, {From, _}) ->
    Step = ?SHAPE_STEP(K),
    shape_after(Fields, Shapes, arc_rt_shapes_ffi:next(Shapes, From, Step));
shape_after(_, _, Reached) -> Reached.

%% a function that makes nothing itself leaves collecting to one that does
returns(#func_template{is_derived_constructor = true, bytecode = Ops}) ->
    case [I || {put_local_check_init, I} <- tuple_to_list(Ops)] of
        [Slot | _] -> {derived, Slot};
        [] -> {derived, none}
    end;
returns(#func_template{is_generator = true}) -> generator;
returns(#func_template{bytecode = Ops}) ->
    case lists:any(fun makes/1, tuple_to_list(Ops)) of
        true -> collecting;
        false -> plain
    end.

makes(Op) when is_atom(Op) ->
    case Op of
        return -> false;
        pop -> false;
        dup -> false;
        get_elem -> false;
        put_elem -> false;
        put_elem_pop -> false;
        type_of -> false;
        throw -> false;
        _ -> true
    end;
makes(Op) ->
    case element(1, Op) of
        call -> true;
        call_method -> true;
        call_new -> true;
        call_constructor -> true;
        call_eval -> true;
        get_field_call -> true;
        get_field_call1 -> true;
        get_local_field_call -> true;
        apply_arguments -> true;
        new_object_with -> true;
        new_object_shaped -> true;
        array_from -> true;
        array_of_constants -> true;
        array_from_with_holes -> true;
        array_from_items -> true;
        call_spread -> true;
        call_method_spread -> true;
        call_constructor_spread -> true;
        object_rest_copy -> true;
        make_closure -> true;
        make_lazy_closure -> true;
        box_local -> true;
        box_locals -> true;
        box_grouped -> true;
        create_arguments -> true;
        create_rest_array -> true;
        _ -> false
    end.

%% gives an id to each function inside one and inside those, unless they have
%% theirs. They keep it whether or not the code around them is built again
number_children(Functions, Next)
  when Functions =/= {}, (element(1, Functions))#func_template.id =:= 0 ->
    {Numbered, Next1} = lists:mapfoldl(fun number/2, Next, tuple_to_list(Functions)),
    {list_to_tuple(Numbered), Next1};
number_children(Functions, Next) -> {Functions, Next}.

number(#func_template{functions = Functions} = Template, Id) ->
    {Numbered, Next} = number_children(Functions, Id + 1),
    {Template#func_template{id = Id, functions = Numbered}, Next}.

%% a generator function just returns what it makes, so a call of one is like any other
takes_this(#func_template{is_generator = false, is_async = true} = Template) ->
    {async, takes_this(Template#func_template{is_async = false})};
takes_this(#func_template{is_class_constructor = true}) -> special;
takes_this(#func_template{is_arrow = true}) -> as_given;
takes_this(#func_template{is_strict = true}) -> as_given;
takes_this(#func_template{lexical = {trimmed_lexical_slots, _, false}}) -> as_given;
takes_this(_) -> coerced.

places([Pc | Heads], Ix, Ops) ->
    case wants(element(Pc, Ops)) of
        e -> [{Pc, Ix} | places(Heads, Ix + 1, Ops)];
        c -> [{Pc, -Ix} | places(Heads, Ix + 1, Ops)]
    end;
places([], _, _) -> [].

%% finds the heads, the pcs that go in the table: those reached from more than
%% one place, from further on, or from outside. Every other closure has just
%% one holder, so copying a function's code never multiplies it. Falls is 1
%% when the op before Pc goes on to it; Into counts the jumps to each pc, and
%% one from outside or from further on counts for two. Also gathers the names
%% whose text has to be compared, so that every use of one shares it
survey(Ops, Pc, Last, Falls, Into, Joins, Keys) when Pc =< Last ->
    Joins1 = case Into of
        #{Pc := Count} when Count + Falls > 1 -> [Pc | Joins];
        _ -> Joins
    end,
    Op = element(Pc, Ops),
    case edges(Op, Pc) of
        %% see after_next/2
        on when Op =:= iterator_next; Op =:= for_in_next ->
            Joins2 = case element(Pc + 1, Ops) of
                {Tag, _} when Tag =:= jump_if_true; Tag =:= jump_if_false -> Joins1;
                _ -> [Pc + 1 | Joins1]
            end,
            survey(Ops, Pc + 1, Last, 1, Into, Joins2, Keys);
        on -> survey(Ops, Pc + 1, Last, 1, Into, Joins1, shared(Op, Keys));
        {Falls1, Jumps, Outside} ->
            {Into1, Joins2} = jumps(Jumps, 1, Pc, Into, Joins1),
            {Into2, Joins3} = jumps(Outside, 2, Pc, Into1, Joins2),
            survey(Ops, Pc + 1, Last, Falls1, Into2, Joins3, Keys)
    end;
survey(_, _, _, _, _, Joins, Keys) -> {lists:usort(Joins), Keys}.

jumps([To | Rest], Weight, Pc, Into, Joins) when To =< Pc ->
    jumps(Rest, Weight, Pc, Into, [To | Joins]);
jumps([To | Rest], Weight, Pc, Into, Joins) ->
    jumps(Rest, Weight, Pc, Into#{To => maps:get(To, Into, 0) + Weight}, Joins);
jumps([], _, _, Into, Joins) -> {Into, Joins}.

edges(Op, Pc) when is_atom(Op) ->
    case Op of
        return -> {0, [], []};
        throw -> {0, [], []};
        ret -> {0, [], []};
        initial_yield -> {0, [], [Pc + 1]};
        yield -> {0, [], [Pc + 1]};
        async_yield -> {0, [], [Pc + 1]};
        await -> {0, [], [Pc + 1]};
        async_loop_next -> {0, [], [Pc + 1]};
        yield_star -> {0, [], [Pc, Pc + 1]};
        async_yield_star_next -> {0, [], [Pc, Pc + 1]};
        _ -> on
    end;
edges(Op, Pc) ->
    case Op of
        {jump, To} -> {0, [To], []};
        {jump_if_false, To} -> {1, [To], []};
        {jump_if_true, To} -> {1, [To], []};
        {jump_if_nullish, To} -> {1, [To], []};
        {jump_if_not_nullish, To} -> {1, [To], []};
        {jump_if_false_or_pop, To} -> {1, [To], []};
        {jump_if_true_or_pop, To} -> {1, [To], []};
        {jump_if_not_nullish_or_pop, To} -> {1, [To], []};
        {jump_undefined_if_nullish, To} -> {1, [To], []};
        {iterate_view, _, To} -> {1, [To], []};
        {unpack_array, _, To} -> {1, [To], []};
        {spread, To, _} -> {1, [To], []};
        {inc_local_jump, _, To} -> {0, [To], []};
        {jump_if_local, _, Yes, No} -> {0, [Yes, No], []};
        {inc_local_cmp_const_jump, _, _, _, _, Yes, No} -> {0, [Yes, No], []};
        {inc_local_cmp_local_jump, _, _, _, _, Yes, No} -> {0, [Yes, No], []};
        {cmp_local_local_jump, _, _, _, Yes, No} -> {0, [Yes, No], []};
        {cmp_local_const_jump, _, _, _, Yes, No} -> {0, [Yes, No], []};
        {cmp_jump, _, Yes, No} -> {0, [Yes, No], []};
        {cmp_const_jump, _, _, Yes, No} -> {0, [Yes, No], []};
        {switch_on, Cases, To} -> {0, [To | maps:values(Cases)], []};
        {gosub, To} -> {0, [To], [Pc + 1]};
        {push_try, Catch, {finally, Finally}} -> {1, [], [Catch, Finally]};
        {push_try, Catch, _} -> {1, [], [Catch]};
        {async_loop_take, Done, Catch, Close} -> {1, [Done], [Catch, Close]};
        {with_get_var, _, To} -> {0, [], [To, Pc + 1]};
        {with_get_var_this, _, To} -> {0, [], [To, Pc + 1]};
        {with_put_var, _, To} -> {0, [], [To, Pc + 1]};
        {with_delete_var, _, To} -> {0, [], [To, Pc + 1]};
        {with_make_ref, _, To} -> {0, [], [To, Pc + 1]};
        {with_get_ref_value, _, To} -> {0, [], [To, Pc + 1]};
        {with_put_ref_value, _, To} -> {0, [], [To, Pc + 1]};
        {async_yield_star_resume, To} -> {0, [], [To, Pc, Pc + 1]};
        {throw_const_assign, _} -> {0, [], []};
        {throw_reference_error, _} -> {0, [], []};
        _ -> on
    end.

shared({_, {?KEY_NAMED, _, _} = K}, Keys) -> share(K, Keys);
shared({_, {?KEY_NAMED, _, _} = K, _}, Keys) -> share(K, Keys);
shared({_, _, {?KEY_NAMED, _, _} = K}, Keys) -> share(K, Keys);
shared({_, _, _, {?KEY_NAMED, _, _} = K}, Keys) -> share(K, Keys);
shared({new_object_with, Ks, _}, Keys) -> lists:foldl(fun share/2, Keys, Ks);
shared({new_object_shaped, Ks, _}, Keys) -> lists:foldl(fun share/2, Keys, Ks);
shared(_, Keys) -> Keys.

share({?KEY_NAMED, Id, _} = K, Keys) when not ?ID_IS_EXACT(Id), not ?IN_MAP(Id, Keys) ->
    Keys#{Id => K};
share(_, Keys) -> Keys.

name(Text, X) -> key(arc_bytecode_key_ffi:named(Text), X).

key({?KEY_NAMED, Id, Text} = K, #cx{keys = Keys}) when not ?ID_IS_EXACT(Id) ->
    case Keys of
        #{Id := {_, _, Text} = Shared} -> Shared;
        _ -> K
    end;
key(K, _) -> K.

%% where a closure for Op is best handed the top of the stack
wants(Op) when is_atom(Op) ->
    case Op of
        new_object -> e;
        safepoint -> e;
        pop_try -> e;
        return -> e;
        yield -> e;
        async_yield -> e;
        await -> e;
        initial_yield -> e;
        compile_self -> e;
        _ -> c
    end;
wants(Op) ->
    case element(1, Op) of
        async_loop_take -> c;
        put_local -> c;
        lift_iterator -> c;
        lower_iterator -> c;
        put_local_check_init -> c;
        put_global -> c;
        get_field -> c;
        get_field_keep -> c;
        put_field -> c;
        put_field_pop -> c;
        define_field -> c;
        object_rest_copy -> c;
        delete_elem -> c;
        private_in_dyn -> c;
        define_private_method -> c;
        define_method -> c;
        define_accessor -> c;
        delete_field -> c;
        get_field_call -> c;
        get_field_call1 -> c;
        call -> c;
        call_method -> c;
        call_new -> c;
        call_constructor -> c;
        apply_arguments -> c;
        jump_if_false -> c;
        jump_if_true -> c;
        jump_if_nullish -> c;
        jump_if_not_nullish -> c;
        jump_if_false_or_pop -> c;
        jump_if_true_or_pop -> c;
        jump_if_not_nullish_or_pop -> c;
        jump_undefined_if_nullish -> c;
        with_get_var -> c;
        with_get_var_this -> c;
        with_make_ref -> c;
        with_get_ref_value -> c;
        with_put_ref_value -> c;
        iterate_view -> c;
        unpack_array -> c;
        spread -> c;
        array_from_items -> c;
        call_spread -> c;
        call_method_spread -> c;
        call_constructor_spread -> c;
        put_boxed -> c;
        put_grouped -> c;
        put_grouped_boxed -> c;
        put_env_boxed -> c;
        bin_op -> c;
        unary_op -> c;
        cmp_jump -> c;
        cmp_const_jump -> c;
        switch_on -> c;
        bin_op_const -> c;
        bin_op_local -> c;
        bin_op_local_field -> c;
        bin_op_put -> c;
        bin_op_const_put -> c;
        bin_op_local_put -> c;
        _ -> e
    end.

-define(FIRST(C), (element(?TABLE_FIRST, C))).

%% a call starts the registers out undefined, as it does the locals past the
%% parameters. The one for the slot Handed is in T, any other parameter's in L
loader(#func_template{regs = no_regs}, _) -> none;
loader(#func_template{regs = Regs} = Template, Handed) ->
    Given = given(Template),
    From = [case P of
                _ when P > Given -> 0;
                Handed when P > 0 -> -1;
                _ -> P
            end || P <- tl(tuple_to_list(Regs))],
    [P0, P1, P2, P3, P4, P5, P6, P7] = From,
    case [I || {I, P} <- lists:zip(lists:seq(?IN_R0, ?IN_R7), From), P =/= 0] of
        [] -> none;
        [I] when Handed > 0 -> load_top(I);
        [I] when I =< ?IN_R3 -> load_one(I, lists:sum(From));
        _ when Handed > 0 -> load_all_and_top(P0, P1, P2, P3, P4, P5, P6, P7);
        _ -> load_all(P0, P1, P2, P3, P4, P5, P6, P7)
    end.

load_all(P0, P1, P2, P3, P4, P5, P6, P7) ->
    ?FN ->
        Q0 = reg(P0, L), Q1 = reg(P1, L), Q2 = reg(P2, L), Q3 = reg(P3, L),
        Q4 = reg(P4, L), Q5 = reg(P5, L), Q6 = reg(P6, L), Q7 = reg(P7, L),
        N = ?FIRST(C),
        N(T, St, F, L, A, ?NEAR, C, Q0, Q1, Q2, Q3, Q4, Q5, Q6, Q7)
    end.

load_one(I, Slot) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        V = element(Slot, L),
        N = ?FIRST(C),
        ?WR(Here, V, N, T, St)
    end)).

load_top(I) ->
    ?BY_REGISTER(I, Here, ?OP(begin
        N = ?FIRST(C),
        ?WR(Here, T, N, undefined, St)
    end)).

load_all_and_top(P0, P1, P2, P3, P4, P5, P6, P7) ->
    ?FN ->
        Q0 = reg(P0, L, T), Q1 = reg(P1, L, T), Q2 = reg(P2, L, T), Q3 = reg(P3, L, T),
        Q4 = reg(P4, L, T), Q5 = reg(P5, L, T), Q6 = reg(P6, L, T), Q7 = reg(P7, L, T),
        N = ?FIRST(C),
        N(undefined, St, F, L, A, ?NEAR, C, Q0, Q1, Q2, Q3, Q4, Q5, Q6, Q7)
    end.

reg(0, _, _) -> undefined;
reg(-1, _, T) -> T;
reg(I, L, _) -> element(I, L).

%% the parameters kept in registers that the function gives new values, each as
%% {which, slot}. Where a call starts out with what they were given in L too, that stays
%% alive for as long as the call runs. It doesn't matter for a function with no loop and
%% no call, and one that can wait writes its registers back when it does
moved_parameters(#func_template{regs = Regs, arity = Arity, local_count = Count,
                                is_generator = false, is_async = false} = Template)
  when Regs =/= no_regs, Arity > 0 ->
    Given = given(Template),
    First = Given - Arity,
    case [P || P <- tl(tuple_to_list(Regs)), P > First, P =< Given] of
        [_ | _] = Slots when Count >= Given ->
            Ops = tuple_to_list(Template#func_template.bytecode),
            case lists:any(fun ?OPCODE:is_call/1, Ops) orelse goes_back(Ops, 1) of
                true ->
                    Written = [I || Op <- Ops, {I, true} <- ?OPCODE:slot_uses(Op)],
                    [{P - First, P} || P <- lists:sort(Slots), lists:member(P, Written)];
                false -> []
            end;
        _ -> []
    end;
moved_parameters(_) -> [].

goes_back([Op | Ops], Pc) ->
    case ?OPCODE:jump_target(Op) of
        {?SOME, To} when To =< Pc -> true;
        _ -> goes_back(Ops, Pc + 1)
    end;
goes_back([], _) -> false.

%% how many locals a call gives a value
given(#func_template{arity = Arity} = Template) ->
    Arity + case ?CALLS:laid_out(Template) of
        {owned, N} -> N + 4;
        {this, N} -> N + 1;
        {nothing, N} -> N
    end.

%% the property K, whose name is Text, of the prototype in T for the object below it
super_value(Text, K, N, Pc, {super, Base, {V, Place, Id}}) when ?IS_HANDLE(Base) ->
    Otherwise = super_value(Text, K, N, Pc, none),
    fun(T, [_ | St], ?ENV) when T =:= Base, element(1, element(Place, ?CALLEES(A))) =:= Id ->
            ?GO(N, V, St);
       (T, St, ?ENV) -> ?GO(Otherwise, T, St)
    end;
super_value(Text, K, N, Pc, _) ->
    ?FN ->
        case arc_interp_prop_ffi:get_field(A, T, K) of
            miss ->
                case arc_rt_accessors_ffi:find(A, T, K) of
                    {accessor, {?SOME, Getter}, _} ->
                        ?CALLS:call_at(Getter, tl(St), ?ENV, N, Pc, [], hd(St));
                    _ -> via(get_super_value, [Text, T | St], ?ENV, N, Pc, c)
                end;
            V -> ?GO(N, V, tl(St))
        end
    end.

%% the closure that goes on at Pc with the stack found as S says
from(Pc, S, X) ->
    case closure_from(Pc, S, X) of
        N when ?IS_OP(N) -> N
    end.

closure_from(Pc, S, #cx{draft = true, here = Here}) when Pc =< Here -> round_again(Pc, S);
closure_from(Pc, S, #cx{pcs = Pcs} = X) ->
    case Pcs of
        #{Pc := Ix} when Ix > 0, S =:= e -> goto(Ix);
        #{Pc := Ix} when Ix > 0 -> goto_spilling(Ix);
        #{Pc := Ix} when S =:= c -> goto(-Ix);
        #{Pc := Ix} -> goto_filling(-Ix);
        _ -> at(Pc, S, X)
    end.

at(Pc, S, #cx{draft = true, here = Here, ops = Ops, template = Template} = X) when Here =/= Pc ->
    N = at(Pc, S, X#cx{here = Pc}),
    Op = element(Pc, Ops),
    case field_use(Op) of
        %% code with no id runs the once
        _ when Template#func_template.id =:= 0 -> N;
        {below, {?KEY_NAMED, _, _} = K} -> noting(below, S, K, Pc, N);
        {I, {?KEY_NAMED, _, _} = K} when element(1, Op) =:= put_local_local_field;
                                         element(1, Op) =:= put_local_const_field;
                                         element(1, Op) =:= define_local_const_field ->
            noting(place(I, X), S, K, Pc, N);
        none when Op =:= return -> leaving(N);
        _ ->
            case in_tail_position(Pc, X) of
                true -> leaving(N);
                false -> N
            end
    end;
at(Pc, e, #cx{ops = Ops, fields = {{Pc, I, Fields}, Shape}} = X) ->
    Sources = [case From of
                   {_} -> From;
                   _ -> place(From, X)
               end || {_, From, _} <- Fields],
    ?PROPS:first_fields(place(I, X), [?KEY_ID(K) || {K, _, true} <- Fields], Sources, Shape,
                        op(element(Pc, Ops), Pc, e, X), from(Pc + length(Fields), e, X));
at(Pc, c, #cx{fields = {{Pc, _, _}, _}} = X) -> spill(at(Pc, e, X));
at(Pc, S, #cx{ops = Ops, runs = Runs} = X) when ?IN_MAP(Pc, Runs) ->
    waiting(map_get(Pc, Runs), element(Pc, Ops), Pc, S, X);
at(Pc, S, #cx{ops = Ops} = X) -> op(element(Pc, Ops), Pc, S, X).

%% a write that leaves its value on the stack, or stores what others have left too
waiting(waits, {put_local, _}, Pc, S, X) -> from(Pc + 1, S, X);
waiting(Write, Op, Pc, S, X) ->
    N = case Write of
        waits -> from(Pc + 1, c, X);
        Places -> ?LOCALS:store_tops(Places, from(Pc + 1, e, X))
    end,
    case {Op, S} of
        {{bin_op_local_local_put, Kind, I, J, _}, _} ->
            ?ARITH:binop(Kind, local_local, {place(I, X), place(J, X)}, S, N, Pc);
        {_, e} -> fill(taking_waiting(Op, N, Pc, X));
        {_, c} -> taking_waiting(Op, N, Pc, X)
    end.

taking_waiting(Op, N, Pc, X) ->
    case Op of
        {put_local, _} -> N;
        {bin_op_put, Kind, _} -> ?ARITH:binop(Kind, stack, none, c, N, Pc);
        {bin_op_const_put, Kind, V, _} -> ?ARITH:binop(Kind, const, compared(V), c, N, Pc);
        {bin_op_local_put, Kind, J, _} -> ?ARITH:binop(Kind, local, place(J, X), c, N, Pc)
    end.

%% a literal place in the table is quicker to read, and needs no closure made
-define(GOTO(Ix),
goto(Ix) -> ?FN -> ?GO((element(Ix, C)), T, St) end).
-define(GOTO_SPILLING(Ix),
goto_spilling(Ix) -> ?FN -> ?GO((element(Ix, C)), T, [T | St]) end).
-define(GOTO_FILLING(Ix),
goto_filling(Ix) -> fun(_, [T | St], ?ENV) -> ?GO((element(Ix, C)), T, St) end).

?GOTO(7); ?GOTO(8); ?GOTO(9); ?GOTO(10);
?GOTO(11); ?GOTO(12); ?GOTO(13); ?GOTO(14); ?GOTO(15); ?GOTO(16);
?GOTO(17); ?GOTO(18); ?GOTO(19); ?GOTO(20); ?GOTO(21); ?GOTO(22);
?GOTO(23); ?GOTO(24); ?GOTO(25); ?GOTO(26); ?GOTO(27); ?GOTO(28);
?GOTO(29); ?GOTO(30); ?GOTO(31); ?GOTO(32); ?GOTO(33); ?GOTO(34);
?GOTO(35); ?GOTO(36); ?GOTO(37); ?GOTO(38); ?GOTO(39); ?GOTO(40);
?GOTO(Ix).

?GOTO_SPILLING(7); ?GOTO_SPILLING(8);
?GOTO_SPILLING(9); ?GOTO_SPILLING(10); ?GOTO_SPILLING(11); ?GOTO_SPILLING(12);
?GOTO_SPILLING(13); ?GOTO_SPILLING(14); ?GOTO_SPILLING(15); ?GOTO_SPILLING(16);
?GOTO_SPILLING(17); ?GOTO_SPILLING(18); ?GOTO_SPILLING(19); ?GOTO_SPILLING(20);
?GOTO_SPILLING(Ix).

?GOTO_FILLING(7); ?GOTO_FILLING(8);
?GOTO_FILLING(9); ?GOTO_FILLING(10); ?GOTO_FILLING(11); ?GOTO_FILLING(12);
?GOTO_FILLING(Ix).

spill(N) when ?IS_OP(N) -> ?FN -> ?GO(N, T, [T | St]) end.

fill(N) when ?IS_OP(N) -> fun(_, [T | St], ?ENV) -> ?GO(N, T, St) end.

%% a local's place: a register if it has one
place(I, #cx{regs = Regs}) ->
    case Regs of
        {regs, I, _, _, _, _, _, _, _} -> ?IN_R0;
        {regs, _, I, _, _, _, _, _, _} -> ?IN_R1;
        {regs, _, _, I, _, _, _, _, _} -> ?IN_R2;
        {regs, _, _, _, I, _, _, _, _} -> ?IN_R3;
        {regs, _, _, _, _, I, _, _, _} -> ?IN_R4;
        {regs, _, _, _, _, _, I, _, _} -> ?IN_R5;
        {regs, _, _, _, _, _, _, I, _} -> ?IN_R6;
        {regs, _, _, _, _, _, _, _, I} -> ?IN_R7;
        _ -> I
    end.

store_top(?IN_R0, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, T, R1, R2, R3, R4, R5, R6, R7) end;
store_top(?IN_R1, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, R0, T, R2, R3, R4, R5, R6, R7) end;
store_top(?IN_R2, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, R0, R1, T, R3, R4, R5, R6, R7) end;
store_top(?IN_R3, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, R0, R1, R2, T, R4, R5, R6, R7) end;
store_top(?IN_R4, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, T, R5, R6, R7) end;
store_top(?IN_R5, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, T, R6, R7) end;
store_top(?IN_R6, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, R5, T, R7) end;
store_top(?IN_R7, N) when ?IS_OP(N) ->
    ?FN -> N(T, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, R5, R6, T) end;
store_top(D, N) -> ?FN -> put_local(T, St, ?ENV, N, D, T) end.

%% the line and mode of a call at Pc, and whether a loop goes over what it gives
site(N, Pc, #cx{lines = Lines, regs = Regs, ops = Ops} = X) ->
    Keep = case Regs of
        no_regs -> ?KEEP_PLAIN;
        _ when ?FEW(Regs) -> ?KEEP_REGS;
        _ -> ?KEEP_ALL_REGS
    end,
    case in_tail_position(Pc, X) of
        true -> {N, Pc + 1, arc_line_table_ffi:at(Pc, Lines), Keep + ?KEEP_NOTHING};
        false when element(Pc + 1, Ops) =:= get_iterator ->
            {N, Pc + 1, {looped, arc_line_table_ffi:at(Pc, Lines)}, Keep};
        false -> {N, Pc + 1, arc_line_table_ffi:at(Pc, Lines), Keep}
    end.

in_tail_position(Pc, #cx{ops = Ops, template = Template}) ->
    Template#func_template.is_strict andalso Pc < tuple_size(Ops)
        andalso element(Pc + 1, Ops) =:= return
        andalso not Template#func_template.is_derived_constructor.

binop_put(Op, Form, Operand, D, Pc, X) ->
    N = from(Pc + 1, e, X),
    case ?ARITH:fuses_put(Op) of
        true -> ?ARITH:binop_put(Op, Form, Operand, place(D, X), N, Pc);
        false -> ?ARITH:binop(Op, Form, Operand, e, store_top(place(D, X), N), Pc)
    end.

%% the very term typeof gives equals itself without a look at the bytes
compared(V) when is_binary(V) -> arc_interp_ffi:type_name(V);
compared(V) -> V.

-define(ON(S), from(Pc + 1, S, X)).
-define(IS_NAMED(K), element(1, K) =:= ?KEY_NAMED).

-define(OBJECT(Cell, Stack), ?PROPS:new_cell(T, Stack, ?ENV, N, Cell)).
-define(ARGUMENTS(Callee),
        ?OBJECT({?SARGUMENTS_TAG, arc_tree_array_ffi:from_list(F#frame.call_args), Callee,
                 (F#frame.unit)#unit.shared}, St)).
-define(OBJECT_PROTO, ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, A#agent.realm)).
-define(ARRAY(Items, Stack),
        ?PROPS:new_cell(T, Stack, ?ENV, N,
                        {?SARRAY_TAG, Items,
                         ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, A#agent.realm)})).
-define(LITERAL_PROTO(Given),
        (case Given of
             _ when ?IS_HANDLE(Given) -> {?SOME, Given};
             null -> ?NONE;
             _ -> ?OBJECT_PROTO
         end)).
%% whether nobody can tell that an array which nothing else can reach is iterated
-define(ITER_OF_LITERAL,
        arc_rt_iteration_ffi:of_array(
            A, ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, A#agent.realm))).
%% the code another closure over this template has already been given
-define(THREADED(Id, Name, Child),
        (case ?META(A)#store_meta.threaded of
             #{Id := #func_template{name = Name} = Threaded} -> Threaded;
             %% first run under a name given at run time
             #{Id := Threaded} -> Threaded#func_template{name = Name};
             _ -> Child
         end)).
%% as rt/closure makes a function whose prototype can wait
-define(CLOSURE,
        begin
            Env = case Captures of
                [] -> {};
                _ -> arc_rt_env_ffi:capture(Captures, Nested, L, From)
            end,
            ?PROPS:new_function(T, St, F, L, A, ?FAR, C, ?RS, N,
                                #s_closure{template = ?THREADED(Id, Name, Child), env = Env,
                                           home_object = ?NONE, unit = F#frame.unit})
        end).

%% ops that take the stack as they find it
%% super.name
op({push_const, V}, Pc, c, #cx{ops = Ops} = X)
  when is_binary(V), element(Pc + 1, Ops) =:= get_super_value ->
    N = from(Pc + 2, c, X),
    case arc_rt_val_ffi:property_key_of(V) of
        {?KEY_NAMED, _, _} = K -> super_value(V, key(K, X), N, Pc + 1, hint(Pc + 1, X));
        _ -> ?FN -> via(get_super_value, [V, T | St], ?ENV, N, Pc + 1, c) end
    end;
op({push_const, V}, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, ?GO(N, V, St));
op({get_local, Slot}, Pc, S, X) ->
    I = place(Slot, X),
    N = ?ON(c),
    ?PLACED(I, S, V, case V of
                         js_tdz -> tdz(V, St, ?ENV, Pc);
                         _ -> ?GO(N, V, St)
                     end);
op(pop, Pc, c, X) -> ?ON(e);
op(pop, Pc, e, X) ->
    N = ?ON(e),
    fun(T, [_ | St], ?ENV) -> ?GO(N, T, St) end;
op({jump, To}, _, S, X) -> from(To, S, X);
op(return, Pc, S, X) ->
    Return = ?CALLS:return(X#cx.returns, Pc),
    case S of
        c -> Return;
        e ->
            ?FN ->
                case St of
                    [V | St1] -> ?GO(Return, V, St1);
                    [] -> ?GO(Return, undefined, St)
                end
            end
    end;
op({get_env, I}, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, case element(I, element(1, L)) of
                    js_tdz -> tdz(js_tdz, St, ?ENV, Pc);
                    V -> ?GO(N, V, St)
                end);
op({group_locals, _, Groups}, Pc, S, X) ->
    N = ?ON(S),
    ?FN ->
        Before = lists:sublist(tuple_to_list(L), tuple_size(L) - length(Groups)),
        N(T, St, F, list_to_tuple(Before ++ Groups), A, ?NEAR, C, ?RS)
    end;
op({get_grouped, G, I}, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, case element(I, element(G, L)) of
                    js_tdz -> tdz(js_tdz, St, ?ENV, Pc);
                    V -> ?GO(N, V, St)
                end);
op({get_boxed, I}, Pc, S, X) -> ?PROPS:get_boxed(I, S, ?ON(c), Pc);
op({get_env_boxed, I}, Pc, S, X) -> ?PROPS:get_env_boxed(I, S, ?ON(c), Pc);
op({get_boxed_once, I}, Pc, S, X) ->
    case hint(Pc, X) of
        {settled, Box, V} -> ?PROPS:get_settled(place(I, X), Box, V, S, ?ON(c), Pc);
        _ -> ?PROPS:get_boxed(I, S, ?ON(c), Pc)
    end;
op({get_env_boxed_once, I}, Pc, S, X) ->
    case hint(Pc, X) of
        {settled, Box, V} -> ?PROPS:get_env_settled(I, Box, V, S, ?ON(c), Pc);
        _ -> ?PROPS:get_env_boxed(I, S, ?ON(c), Pc)
    end;
op({get_grouped_boxed, G, I}, Pc, S, X) -> ?PROPS:get_grouped_boxed(G, I, S, ?ON(c), Pc);
op({box_local, I}, Pc, S, X) -> ?PROPS:box_local(I, ?ON(S));
op({box_grouped, G, I}, Pc, S, X) -> ?PROPS:box_grouped(G, I, ?ON(S));
op({get_global, K}, Pc, S, X) when ?IS_NAMED(K) ->
    ?PROPS:get_global(key(K, X), S, ?ON(c), Pc);
op({typeof_global, K}, Pc, S, X) when ?IS_NAMED(K) ->
    ?PROPS:typeof_global(key(K, X), S, ?ON(c), Pc);
op({get_local_field, I, K}, Pc, S, X) when ?IS_NAMED(K) ->
    ?PROPS:get_local_field(place(I, X), key(K, X), hint(Pc, X), S, ?ON(c), Pc);
op({get_local_field_keep, I, K}, Pc, S, X) when ?IS_NAMED(K) ->
    ?PROPS:get_local_field_keep(place(I, X), key(K, X), hint(Pc, X), S, ?ON(c), Pc);
op({get_local_field_call, I, K}, Pc, S, X) when ?IS_NAMED(K) ->
    ?PROPS:local_field_call(place(I, X), key(K, X), hint(Pc, X), S, site(?ON(c), Pc, X));
op({bin_op_local_field, Op, I, K}, Pc, c, X) when ?IS_NAMED(K) ->
    N = ?ARITH:binop(Op, stack, none, c, ?ON(c), Pc),
    ?PROPS:get_local_field(place(I, X), key(K, X), hint(Pc, X), c, N, Pc);
op({get_elem_locals, I, J}, Pc, S, X) ->
    ?PROPS:get_elem_locals(place(I, X), place(J, X), S, ?ON(c), Pc);
op({get_elem_post_inc, I, J}, Pc, S, X) ->
    ?PROPS:get_elem_post_inc(place(I, X), place(J, X), S, ?ON(c), Pc);
op({bin_op_local_local, Op, I, J}, Pc, S, X) ->
    ?ARITH:binop(Op, local_local, {place(I, X), place(J, X)}, S, ?ON(c), Pc);
op({bin_op_local_const, add, I, V}, Pc, e, #cx{ops = Ops, runs = Runs} = X)
  when is_binary(V), Pc < tuple_size(Ops), element(1, element(Pc + 1, Ops)) =:= put_local,
       not is_map(Runs) orelse not ?IN_MAP(Pc + 1, Runs) ->
    {put_local, D} = element(Pc + 1, Ops),
    ?ARITH:append(place(I, X), V, place(D, X), from(Pc + 2, e, X), Pc);
op({bin_op_local_const, Op, I, V}, Pc, S, X) ->
    ?ARITH:binop(Op, local_const, {place(I, X), compared(V)}, S, ?ON(c), Pc);
op({post_inc_local, I}, Pc, S, X) -> ?ARITH:step(post, place(I, X), 1, S, ?ON(c), Pc);
op({post_dec_local, I}, Pc, S, X) -> ?ARITH:step(post, place(I, X), -1, S, ?ON(c), Pc);
op({inc_local, I}, Pc, S, X) ->
    ?ARITH:step(plain, place(I, X), 1, S, ?ON(S), ?SIGNED(Pc, S));
op({dec_local, I}, Pc, S, X) ->
    ?ARITH:step(plain, place(I, X), -1, S, ?ON(S), ?SIGNED(Pc, S));
op({inc_local_jump, I, To}, Pc, S, X) ->
    ?ARITH:step(plain, place(I, X), 1, S, from(To, S, X), ?SIGNED(Pc, S));
op({jump_if_local, I, Yes, No}, Pc, S, X) ->
    ?ARITH:branch_local(place(I, X), from(Yes, S, X), from(No, S, X), ?SIGNED(Pc, S));
op({inc_local_cmp_const_jump, I, By, V, Op, Yes, No}, Pc, S, X) ->
    ?ARITH:step_compare(Op, const, place(I, X), By, V, from(Yes, S, X), from(No, S, X),
                        ?SIGNED(Pc, S));
op({inc_local_cmp_local_jump, I, By, J, Op, Yes, No}, Pc, S, X) when I =/= J ->
    ?ARITH:step_compare(Op, local, place(I, X), By, place(J, X), from(Yes, S, X),
                        from(No, S, X), ?SIGNED(Pc, S));
op({inc_local_cmp_local_jump, I, By, I, Op, Yes, No}, Pc, S, X) ->
    Compare = op({cmp_local_local_jump, I, I, Op, Yes, No}, Pc, S, X),
    ?ARITH:step(plain, place(I, X), By, S, Compare, ?SIGNED(Pc, S));
op({cmp_local_local_jump, I, J, Op, Yes, No}, Pc, S, X) ->
    ?ARITH:compare(Op, local_local, place(I, X), place(J, X), from(Yes, S, X),
                   from(No, S, X), ?SIGNED(Pc, S));
op({cmp_local_const_jump, I, V, Op, Yes, No}, Pc, S, X) ->
    ?ARITH:compare(Op, local_const, place(I, X), compared(V), from(Yes, S, X), from(No, S, X),
                   ?SIGNED(Pc, S));
op(new_object, Pc, S, X) ->
    case after_proto(Pc, X) of
        none ->
            N = ?ON(c),
            ?PUSHING(S, ?OBJECT({?PLAIN_EMPTY_HELD, ?OBJECT_PROTO}, St));
        N ->
            ?PUSHING(S, begin
                [Proto | St1] = St,
                ?OBJECT({?PLAIN_EMPTY_HELD, ?LITERAL_PROTO(Proto)}, St1)
            end)
    end;
op({new_object_with, [], 0}, Pc, S, X) -> op(new_object, Pc, S, X);
op({new_object_with, Keys0, Count}, Pc, S, X) ->
    Keys = [key(K, X) || K <- Keys0],
    N = ?ON(c),
    ?PUSHING(S, begin
        {Obj, St1, A1} = arc_interp_prop_ffi:new_object(A, Keys, Count, St),
        ?GO(N, Obj, St1, A1)
    end);
op({new_object_shaped, Keys0, Count}, Pc, S, X) ->
    Keys = [key(K, X) || K <- Keys0],
    Step = 'arc@rt@obj':literal_step(Keys),
    {Proto, N} = case after_proto(Pc, X) of
        none -> {none, ?ON(c)};
        After -> {given, After}
    end,
    case literal_shape(X#cx.shapes, Step) of
        %% a shape is there for good, so a literal that never runs gets none
        miss ->
            ?FN ->
                case literal_shape((A#agent.store)#store.shapes, Step) of
                    miss ->
                        {Shape, A1} = 'arc@rt@obj':literal_shape(A, Keys),
                        ?GO((literal(Proto, Shape, Count, S, N)), T, St, A1);
                    Shape -> ?GO((literal(Proto, Shape, Count, S, N)), T, St)
                end
            end;
        Shape -> literal(Proto, Shape, Count, S, N)
    end;
op({array_from, Count}, Pc, S, #cx{ops = Ops, pcs = Pcs} = X) ->
    case element(Pc + 1, Ops) of
        {unpack_array, Wanted, To} when not ?IN_MAP(Pc + 1, Pcs) ->
            unpacked_literal(Count, Wanted, from(To, c, X), from(Pc + 2, c, X), S);
        _ -> array_of(Count, Pc, S, X)
    end;
op({array_of_constants, Items}, Pc, S, X) ->
    N = ?ON(c),
    case arc_tree_array_ffi:size(Items) > 64 of
        true ->
            ?PUSHING(S, begin
                {Array, A1} = arc_rt_store_ffi:new_array_of(A, Items),
                ?GO(N, Array, St, A1)
            end);
        false -> ?PUSHING(S, ?ARRAY(Items, St))
    end;
op(spread_arguments, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, ?GO(N, F#frame.call_args, St));
op({new_reg_exp, Pattern, Flags}, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, begin
        {RegExp, A1} = 'arc@rt@builtins@regexp':create_literal(A, Pattern, Flags),
        ?GO(N, RegExp, St, A1)
    end);
op({array_from_with_holes, Count, Holes}, Pc, S, X) ->
    N = ?ON(c),
    Last = lists:reverse(Holes),
    ?PUSHING(S, begin
        {Values, St1} = with_holes(Count - 1, Last, St, []),
        ?ARRAY(arc_tree_array_ffi:from_list(Values), St1)
    end);
op({create_rest_array, From}, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, ?ARRAY(arc_tree_array_ffi:from_list(dropped(From, F#frame.call_args)), St));
op({get_template_object, Site, _} = Op, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, begin
        Key = ?UNIT_SITE(F#frame.unit#unit.id, Site),
        case element(?REALM_TEMPLATE_OBJECTS, A#agent.realm) of
            #{Key := Object} -> ?GO(N, Object, St);
            _ -> via(Op, St, ?ENV, N, Pc, c)
        end
    end);
op({create_arguments, Simple}, Pc, S, #cx{template = Template} = X) ->
    N = ?ON(c),
    #func_template{is_strict = Strict, lexical = Lexical} = Template,
    case Simple andalso not Strict andalso 'arc@bytecode@lexical':slot_of(Lexical, active_func_ref) of
        {some, I} ->
            At = I + 1,
            ?PUSHING(S, begin
                Callee = case element(At, L) of
                    Fn when ?IS_HANDLE(Fn) ->
                        case arena_get(Fn, ?CELLS(A)) of
                            {?SBOX_TAG, Boxed} -> Boxed;
                            _ -> Fn
                        end;
                    Fn -> Fn
                end,
                ?ARGUMENTS(Callee)
            end);
        _ -> ?PUSHING(S, ?ARGUMENTS(undefined))
    end;
op({make_closure, Ix}, Pc, S, #cx{template = Parent} = X) ->
    #func_template{id = Id, name = Name, env_descriptors = Slots, nested_captures = Nested} = Child =
        element(Ix + 1, Parent#func_template.functions),
    Captures = 'arc@rt@bytecode':capture_slots(Parent, Slots),
    From = Parent#func_template.nested_captures,
    N = ?ON(c),
    case Child of
        #func_template{is_generator = false, is_class_constructor = false} ->
            ?PUSHING(S, ?CLOSURE);
        _ ->
            ?PUSHING(S, begin
                Env = arc_rt_env_ffi:capture(Captures, Nested, L, From),
                {Fn, A1} = 'arc@rt@closure':new_bytecode_function(
                               A, ?THREADED(Id, Name, Child), Env, F#frame.unit),
                ?GO(N, Fn, St, A1)
            end)
    end;
op({make_lazy_closure, Ix, Record}, Pc, S, X) ->
    N = ?ON(c),
    ?PUSHING(S, begin
        {Fn, A1} = 'arc@interp@lazy':make_closure(A, F#frame.func, F#frame.unit, L, Ix,
                                                  Record),
        ?GO(N, Fn, St, A1)
    end);
op({gosub, To}, Pc, S, X) ->
    N = from(To, c, X),
    Back = Pc + 1,
    ?PUSHING(S, ?GO(N, Back, St));
op(pop_try, Pc, S, X) ->
    N = ?ON(S),
    ?FN ->
        [_ | Tries] = F#frame.try_stack,
        N(T, St, F#frame{try_stack = Tries}, L, A, ?NEAR, C, ?RS)
    end;
op(yield, Pc, c, _) -> ?OP(yielded(T, St, ?ENV, Pc + 1));
op(yield, Pc, e, X) -> fill(op(yield, Pc, c, X));
op(await, Pc, S, _) -> ?PUSHING(S, park(St, ?ENV, Pc, await));
op(async_yield, Pc, S, _) -> ?PUSHING(S, park(St, ?ENV, Pc, await_to_yield));
%% §27.5.3.1, where a call of a generator function returns what it has made
op(initial_yield, Pc, S, _) ->
    Return = ?CALLS:return(collecting, Pc),
    ?PUSHING(S, begin
        [Fn] = St,
        Waits = ?WAITS(parked_start, Pc + 1, flushed(F, L, ?RS), []),
        case generator_proto(F, Fn, A) of
            Proto when ?IS_HANDLE(Proto) ->
                ?PROPS:new_cell(undefined, [], ?ENV, Return,
                                {?SGENERATOR_TAG, Proto, {?BODYWAITS_TAG, Waits}});
            New ->
                {Generator, A1} = 'arc@rt@async':New(A, Fn, Waits),
                ?GO(Return, Generator, [], A1)
        end
    end);
op(yield_star, Pc, S, X) ->
    N = ?ON(c),
    Done = ?FN -> ?GO(N, T, tl(St)) end,
    %% a value of the inner generator's goes straight out, and then this op goes on
    Yield = ?OP(yielded(T, St, ?ENV, Pc)),
    HandOn = ?OP(handed_on(T, St, ?ENV, Pc)),
    Site = step_site(Yield, ?ITER:takes_delegated(HandOn, Done, Pc), Done, Pc, X),
    ?PUSHING(S, case St of
                    [Sent, {?ITERATORRECORD_TAG, _, _} = Record | _] ->
                        delegate(Sent, tl(St), ?ENV, Site, Record);
                    _ -> via_jumping(yield_star, St, ?ENV, Pc)
                end);
op({push_try, Catch, Kind}, Pc, S, X) ->
    N = ?ON(e),
    ?PUSHING(S, begin
        Tries = [{try_frame, Catch, length(St), Kind} | F#frame.try_stack],
        N(T, St, F#frame{try_stack = Tries}, L, A, ?NEAR, C, ?RS)
    end);
op(safepoint, Pc, S, X) ->
    N = ?ON(e),
    ?PUSHING(S, case A of
                    #agent{next_id = Id, gc_at = Due}
                      when ?DUE_IN_RUN(Id, Due, F#frame.began) ->
                        ?GO(N, T, St, collected(St, ?ENV, Pc));
                    _ -> ?GO(N, T, St)
                end);
%% ops built with nothing in T
op({bin_op_local_local_put, Op, I, J, D}, Pc, e, X) ->
    binop_put(Op, local_local, {place(I, X), place(J, X)}, D, Pc, X);
op({put_local_local_field, I, J, K}, Pc, e, X) when ?IS_NAMED(K) ->
    ?PROPS:put_local_field(local, place(I, X), place(J, X), key(K, X), put_hint(Pc, K, X),
                           ?ON(e), Pc);
op({put_local_const_field, I, V, K}, Pc, e, X) when ?IS_NAMED(K) ->
    ?PROPS:put_local_field(const, place(I, X), V, key(K, X), put_hint(Pc, K, X), ?ON(e), Pc);
op({define_local_const_field, I, V, K}, Pc, e, X) when ?IS_NAMED(K) ->
    ?PROPS:define_local_field(place(I, X), V, key(K, X), put_hint(Pc, K, X), ?ON(e), Pc);
op({Tag, _, _, _} = Op, Pc, c, X)
  when Tag =:= put_local_local_field; Tag =:= put_local_const_field;
       Tag =:= define_local_const_field ->
    spill(op(Op, Pc, e, X));
op({bin_op_local_local_put, _, _, _, _} = Op, Pc, c, X) -> spill(op(Op, Pc, e, X));
op(Op, Pc, S, X) ->
    case {wants(Op), S} of
        {c, c} -> taking(Op, Pc, X);
        {c, e} -> fill(taking(Op, Pc, X));
        {e, _} -> general(Op, Pc, S, X)
    end.

%% ops built with the top of the stack in T
taking({put_local, I}, Pc, X) -> store_top(place(I, X), ?ON(e));
taking(dup, Pc, X) -> spill(?ON(c));
taking(swap, Pc, X) ->
    N = ?ON(c),
    fun(T, [U | St], ?ENV) -> ?GO(N, U, [T | St]) end;
taking(rot3, Pc, X) ->
    N = ?ON(c),
    fun(T, [U, V | St], ?ENV) -> ?GO(N, V, [T, U | St]) end;
taking({lift_iterator, 1}, Pc, X) ->
    N = ?ON(c),
    fun(T, [Iter | St], ?ENV) -> ?GO(N, Iter, [T, undefined | St]) end;
taking({lift_iterator, 2}, Pc, X) ->
    N = ?ON(c),
    fun(T, [U, Iter | St], ?ENV) -> ?GO(N, Iter, [T, U, undefined | St]) end;
taking({lower_iterator, 1}, Pc, X) ->
    N = ?ON(c),
    fun(T, [Iter, U, _ | St], ?ENV) -> ?GO(N, T, [U, Iter | St]) end;
taking({lower_iterator, 2}, Pc, X) ->
    N = ?ON(c),
    fun(T, [Iter, U, V, _ | St], ?ENV) -> ?GO(N, T, [U, V, Iter | St]) end;
taking({put_grouped, G, I}, Pc, X) ->
    N = ?ON(e),
    ?FN -> N(T, St, F, ?WITH_GROUPED(G, I, T), A, ?NEAR, C, ?RS) end;
taking({put_grouped_boxed, G, I}, Pc, X) -> ?PROPS:put_grouped_boxed(G, I, ?ON(e), Pc);
taking({put_boxed, I}, Pc, X) -> ?PROPS:put_boxed(I, ?ON(e), Pc);
taking({put_env_boxed, I}, Pc, X) -> ?PROPS:put_env_boxed(I, ?ON(e), Pc);
taking({put_global, K}, Pc, X) when ?IS_NAMED(K) ->
    ?PROPS:put_global(key(K, X), (X#cx.template)#func_template.is_strict, ?ON(e), Pc);
taking({get_field, K}, Pc, X) when ?IS_NAMED(K) ->
    ?PROPS:get_field(key(K, X), hint(Pc, X), ?ON(c), Pc);
taking({get_field_keep, K}, Pc, X) when ?IS_NAMED(K) ->
    ?PROPS:get_field_keep(key(K, X), hint(Pc, X), ?ON(c), Pc);
taking({put_field, K}, Pc, X) when ?IS_NAMED(K) ->
    ?PROPS:put_field(key(K, X), put_hint(Pc, K, X), ?ON(c), Pc);
taking({put_field_pop, K}, Pc, X) when ?IS_NAMED(K) ->
    ?PROPS:put_field_pop(key(K, X), put_hint(Pc, K, X), ?ON(e), Pc);
taking({get_field_call, K}, Pc, X) when ?IS_NAMED(K) ->
    ?PROPS:field_call(key(K, X), hint(Pc, X), site(?ON(c), Pc, X));
taking({get_field_call1, K, J}, Pc, X) when ?IS_NAMED(K) ->
    ?PROPS:field_call1(key(K, X), hint(Pc, X), place(J, X), site(?ON(c), Pc, X));
taking(get_elem, Pc, X) -> ?PROPS:get_elem(?ON(c), Pc);
taking(get_elem_keep, Pc, X) -> ?PROPS:get_elem_keep(?ON(c), Pc);
taking(put_elem, Pc, X) -> ?PROPS:put_elem(?ON(c), Pc);
taking(put_elem_pop, Pc, X) -> ?PROPS:put_elem_pop(?ON(e), Pc);
taking({call, Arity}, Pc, X) -> ?CALLS:call(Arity, site(?ON(c), Pc, X), hint(Pc, X));
taking({call_method, Arity}, Pc, X) ->
    ?CALLS:call_method(Arity, site(?ON(c), Pc, X), hint(Pc, X));
taking({call_new, Arity}, Pc, X) -> ?CALLS:call_new(Arity, site(?ON(c), Pc, X), hint(Pc, X));
taking({call_constructor, Arity}, Pc, X) ->
    ?CALLS:call_constructor(Arity, site(?ON(c), Pc, X), hint(Pc, X));
taking({apply_arguments, Slot, _}, Pc, X) ->
    ?CALLS:apply_arguments(Slot, site(?ON(c), Pc, X));
taking({call_spread, Count}, Pc, X) -> ?CALLS:call_spread(Count, site(?ON(c), Pc, X));
taking({call_method_spread, Count}, Pc, X) ->
    ?CALLS:call_method_spread(Count, site(?ON(c), Pc, X));
taking({call_constructor_spread, Count}, Pc, X) ->
    ?CALLS:call_constructor_spread(Count, site(?ON(c), Pc, X), hint(Pc, X));
taking({bin_op, Op}, Pc, X) -> ?ARITH:binop(Op, stack, none, c, ?ON(c), Pc);
taking({bin_op_const, Op, V}, Pc, X) ->
    ?ARITH:binop(Op, const, compared(V), c, ?ON(c), Pc);
taking({bin_op_local, Op, J}, Pc, X) -> ?ARITH:binop(Op, local, place(J, X), c, ?ON(c), Pc);
taking({bin_op_put, Op, D}, Pc, X) -> binop_put(Op, stack, none, D, Pc, X);
taking({bin_op_const_put, Op, V, D}, Pc, X) -> binop_put(Op, const, V, D, Pc, X);
taking({bin_op_local_put, Op, J, D}, Pc, X) -> binop_put(Op, local, place(J, X), D, Pc, X);
taking({bin_op_local_field, _, _, K} = Op, Pc, X) when ?IS_NAMED(K) -> op(Op, Pc, c, X);
taking({unary_op, Kind}, Pc, X) -> ?ARITH:unary(Kind, ?ON(c), Pc);
taking({cmp_jump, Op, Yes, No}, Pc, X) ->
    ?ARITH:compare(Op, stack, none, none, from(Yes, e, X), from(No, e, X), Pc);
taking({cmp_const_jump, V, Op, Yes, No}, Pc, X) ->
    ?ARITH:compare(Op, const, none, compared(V), from(Yes, e, X), from(No, e, X), Pc);
taking({switch_on, Cases, To}, _, X) ->
    Targets = maps:map(fun(_, At) -> from(At, e, X) end, Cases),
    ?ARITH:switch_on(Targets, from(To, e, X));
taking({jump_if_false, To}, Pc, X) -> ?ARITH:branch(?ON(e), from(To, e, X));
taking({jump_if_true, To}, Pc, X) -> ?ARITH:branch(from(To, e, X), ?ON(e));
taking({jump_if_false_or_pop, To}, Pc, X) -> ?ARITH:branch(?ON(e), from(To, c, X));
taking({jump_if_true_or_pop, To}, Pc, X) -> ?ARITH:branch(from(To, c, X), ?ON(e));
taking({jump_if_nullish, To}, Pc, X) -> on_nullish(from(To, e, X), ?ON(e));
taking({jump_if_not_nullish, To}, Pc, X) -> on_nullish(?ON(e), from(To, e, X));
taking({jump_if_not_nullish_or_pop, To}, Pc, X) -> on_nullish(?ON(e), from(To, c, X));
taking({with_get_var, Name, To} = Op, Pc, X) ->
    ?PROPS:with_get(false, name(Name, X), from(To, c, X), from(Pc + 1, e, X), Op, Pc);
taking({with_get_var_this, Name, To} = Op, Pc, X) ->
    ?PROPS:with_get(true, name(Name, X), from(To, c, X), from(Pc + 1, e, X), Op, Pc);
taking({with_make_ref, Name, To} = Op, Pc, X) ->
    ?PROPS:with_ref(name(Name, X), from(To, c, X), from(Pc + 1, e, X), Op, Pc);
taking({with_get_ref_value, _, _} = Op, Pc, X) -> with_base(from(Pc + 1, e, X), Op, Pc);
taking({with_put_ref_value, _, _} = Op, Pc, X) -> with_base(from(Pc + 1, e, X), Op, Pc);
taking({jump_undefined_if_nullish, To}, Pc, X) ->
    Yes = from(To, c, X),
    No = ?ON(c),
    ?FN ->
        if ?IS_NULLISH(T) -> ?GO(Yes, undefined, St);
           true -> ?GO(No, T, St)
        end
    end;
taking({iterate_view, View, To}, Pc, X) ->
    Hit = from(To, c, X),
    N = ?ON(c),
    ?FN ->
        case arc_rt_iteration_ffi:start_view(A, T, View) of
            miss -> ?GO(N, T, St);
            {learned, Record, Lesson} ->
                ?GO(Hit, Record, St, arc_rt_iteration_ffi:learn(A, Lesson));
            Record -> ?GO(Hit, Record, St)
        end
    end;
taking({spread, To, false}, Pc, X) ->
    Done = from(To, c, X),
    N = ?ON(c),
    ?FN ->
        case arc_rt_iteration_ffi:values(A, T) of
            {plain, Values, A1} -> ?GO(Done, Values, St, A1);
            observable -> ?GO(N, T, St)
        end
    end;
taking({spread, To, true}, Pc, X) ->
    Done = from(To, c, X),
    N = ?ON(c),
    ?FN ->
        case arc_rt_iteration_ffi:spread(A, T) of
            observable -> ?GO(N, T, St);
            {changed, Values, A1} -> ?GO(Done, Values, St, A1);
            Values -> ?GO(Done, Values, St)
        end
    end;
taking(spread_start, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        case is_helper(A, T) of
            true -> via(spread_start, [T | St], ?ENV, N, Pc, c);
            false -> ?GO(N, T, [[] | St])
        end
    end;
%% the last one first, until spread_end
taking(spread_push, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        [Iterator, Values | St1] = St,
        ?GO(N, Iterator, [[T | Values] | St1])
    end;
taking(spread_end, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        [_, Values | St1] = St,
        ?GO(N, lists:reverse(Values), St1)
    end;
taking({array_from_items, 1}, Pc, X) ->
    N = ?ON(c),
    ?FN -> ?ARRAY(followed(T, []), St) end;
taking({array_from_items, Count}, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        {Values, [First | St1]} = values_of(Count - 1, [T | St], []),
        ?ARRAY(followed(First, Values), St1)
    end;
taking({unpack_array, Count, To}, Pc, X) ->
    Missed = from(To, c, X),
    N = ?ON(e),
    fun({iter_pair, Key, V}, St, ?ENV) ->
        case arc_rt_lang_ffi:unpack_pair(A, Key, V, Count, St) of
            miss ->
                {Pair, A1} = arc_rt_store_ffi:new_array(A, [Key, V]),
                ?GO(Missed, Pair, St, A1);
            {St1, true} -> ?GO(N, undefined, St1);
            {St1, Lesson} -> ?GO(N, undefined, St1, arc_rt_iteration_ffi:learn(A, Lesson))
        end;
       (T, St, ?ENV) ->
        case arc_rt_lang_ffi:unpack_array(A, T, Count, St) of
            miss -> ?GO(Missed, T, St);
            {St1, true} -> ?GO(N, T, St1);
            {St1, Lesson} -> ?GO(N, T, St1, arc_rt_iteration_ffi:learn(A, Lesson))
        end
    end;
taking(ret, Pc, _) ->
    ?FN ->
        if ?IS_INT(T), T > 0 -> resume(T, St, ?ENV);
           true -> via(ret, [T | St], ?ENV, none, Pc, e)
        end
    end;
taking(to_object, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        case T of
            Obj when ?IS_HANDLE(Obj) -> ?GO(N, T, St);
            _ -> via(to_object, [T | St], ?ENV, N, Pc, c)
        end
    end;
taking(require_object_coercible = Op, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        if ?IS_NULLISH(T); T =:= js_tdz -> via(Op, [T | St], ?ENV, N, Pc, c);
           true -> ?GO(N, T, St)
        end
    end;
taking(to_string_val, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        if ?IS_STR(T) -> ?GO(N, T, St);
           ?IS_INT(T) -> ?GO(N, integer_to_binary(T), St);
           true -> via(to_string_val, [T | St], ?ENV, N, Pc, c)
        end
    end;
taking(type_of, Pc, #cx{ops = Ops, pcs = Pcs} = X) ->
    case element(Pc + 1, Ops) of
        {cmp_const_jump, Name, Op, Yes, No}
          when is_binary(Name), not ?IN_MAP(Pc + 1, Pcs),
               (Op =:= strict_eq orelse Op =:= loose_eq) ->
            ?ARITH:of_type(Name, from(Yes, e, X), from(No, e, X), Pc);
        {cmp_const_jump, Name, Op, Yes, No}
          when is_binary(Name), not ?IN_MAP(Pc + 1, Pcs),
               (Op =:= strict_not_eq orelse Op =:= loose_not_eq) ->
            ?ARITH:of_type(Name, from(No, e, X), from(Yes, e, X), Pc);
        _ ->
            N = ?ON(c),
            ?FN ->
                case arc_interp_ffi:type_of(A, T) of
                    miss -> via(type_of, [T | St], ?ENV, N, Pc, c);
                    Type -> ?GO(N, Type, St)
                end
            end
    end;
taking(get_prototype_of, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        case arc_interp_ffi:cell_of(A, T) of
            {?SOBJECT_TAG, _, {?SOME, Proto}, _, _, _} -> ?GO(N, Proto, St);
            Cell when ?IS_SHAPED(Cell), element(1, ?SHAPED_PROTO(Cell)) =:= ?SOME ->
                ?GO(N, element(2, ?SHAPED_PROTO(Cell)), St);
            {?SARRAY_TAG, _, {?SOME, Proto}} -> ?GO(N, Proto, St);
            #s_closure{} = Cell -> ?GO(N, element(2, ?PROTO_OF(Cell)), St);
            {?SPROMISE_TAG, _, {?SOME, Proto}, _} -> ?GO(N, Proto, St);
            {?STYPEDARRAY_TAG, _, _, _, _, Proto} -> ?GO(N, Proto, St);
            {?SBUFFER_TAG, _, Proto} -> ?GO(N, Proto, St);
            _ -> via(get_prototype_of, [T | St], ?ENV, N, Pc, c)
        end
    end;
%% only a getter would need this
taking(get_super_value, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        case St of
            [Base, _ | St1] when ?IS_HANDLE(Base), is_binary(T) ->
                case arc_interp_prop_ffi:get_elem(A, Base, T) of
                    miss -> via(get_super_value, [T | St], ?ENV, N, Pc, c);
                    V -> ?GO(N, V, St1)
                end;
            _ -> via(get_super_value, [T | St], ?ENV, N, Pc, c)
        end
    end;
taking({put_local_check_init, I} = Op, Pc, X) ->
    N = ?ON(e),
    ?FN ->
        case element(I, L) of
            js_tdz -> put_local(T, St, ?ENV, N, I, T);
            _ -> via(Op, [T | St], ?ENV, N, Pc, e)
        end
    end;
taking({define_field, K0}, Pc, X) when ?IS_NAMED(K0) -> ?PROPS:define_field(key(K0, X), ?ON(c), Pc);
taking(get_private_field_dyn, Pc, X) -> ?PROPS:get_private(?ON(c), Pc);
taking(get_private_field_dyn_keep, Pc, X) -> ?PROPS:get_private_keep(?ON(c), Pc);
taking(put_private_field_dyn, Pc, X) -> ?PROPS:put_private(?ON(c), Pc);
taking(define_private_field, Pc, X) -> ?PROPS:define_private(?ON(c), Pc);
taking(define_private_method, Pc, X) -> ?PROPS:define_private_method(?ON(c), Pc);
taking(get_iterator, Pc, X) ->
    N = ?ON(c),
    Site = taken_at(?ITER:takes_iterator(N, Pc), Pc, X),
    ?FN ->
        case arc_rt_iteration_ffi:start(A, T) of
            miss -> ?ITER:start(T, St, ?ENV, N, Site);
            {learned, Record, Lesson} ->
                ?GO(N, Record, St, arc_rt_iteration_ffi:learn(A, Lesson));
            Record -> ?GO(N, Record, St)
        end
    end;
taking(async_loop_next, Pc, X) -> ?ITER:async_next(taken_at(?ITER:takes_awaited(Pc), Pc, X));
taking({async_loop_take, Done, Catch, Close}, Pc, X) ->
    ?ITER:async_take(?ON(c), from(Done, c, X), Catch, Close, Pc);
taking(iterator_close, Pc, X) ->
    N = ?ON(e),
    Site = taken_at(?ITER:takes_closed(N, Pc), Pc, X),
    ?FN ->
        case T of
            {?ITERATORRECORD_TAG, Id, _} when ?IS_HANDLE(Id) ->
                ?LOOK(Id),
                case ended_early(Near1, ?CELLS(A)) of
                    none -> ?ITER:close(T, St, ?ENV, N, Site);
                    Cell ->
                        Cells = arc_rt_arena_ffi:set(Id, Cell, ?CELLS(A)),
                        N(T, St, F, L, A#agent{cells = Cells}, Id, Cell, PastId1, Past1, C, ?RS)
                end;
            _ ->
                case T =:= undefined orelse closes_quietly(A, T) of
                    true -> ?GO(N, T, St);
                    false -> via(iterator_close, [T | St], ?ENV, N, Pc, e)
                end
        end
    end;
taking(for_in_next, Pc, X) ->
    {More, Done} = after_next(Pc, X),
    ?FN ->
        case arc_rt_copying_ffi:next_listed(?CELLS(A), T) of
            [Key | Left] -> ?GO(More, Key, [Left | St]);
            done -> ?GO(Done, undefined, [T | St])
        end
    end;
taking(iterator_next, Pc, #cx{ops = Ops} = X) ->
    {More, Done} = after_next(Pc, X),
    Site = step_site(More, ?ITER:takes_step(More, Done, Pc), Done, Pc, X),
    case {element(Pc + 1, Ops), element(Pc + 2, Ops)} of
        {{jump_if_true, _}, {unpack_array, _, _}} when not ?IN_MAP(Pc + 1, X#cx.pcs) ->
            next_to_unpack(Site, Done);
        _ -> next(Site, Done)
    end;
%% §13.2.5.5 {...T}
taking(object_spread = Op, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        [Obj | St1] = St,
        case arc_rt_copying_ffi:copy(A, Obj, T) of
            {copied, A1} -> ?GO(N, Obj, St1, A1);
            copy_miss -> via(Op, [T | St], ?ENV, N, Pc, c)
        end
    end;
%% §14.3.3.3 {a, ...rest} = T, with the keys that were taken on the stack
taking({object_rest_copy, Count} = Op, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        {Names, St1} = popped(Count, St, []),
        Taken = [arc_rt_val_ffi:property_key_of(Name) || Name <- Names],
        case not lists:member(miss, Taken) andalso arc_rt_copying_ffi:rest(A, T, Taken) of
            {made, Obj, A1} -> ?GO(N, Obj, St1, A1);
            _ -> via(Op, [T | St], ?ENV, N, Pc, c)
        end
    end;
%% §13.2.5.5 {[K]: T}
taking(define_field_computed = Op, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        [K, Obj | St1] = St,
        case arc_rt_val_ffi:property_key_of(K) of
            miss -> via(Op, [T | St], ?ENV, N, Pc, c);
            Key ->
                case arc_interp_prop_ffi:define_field(A, Obj, Key, T) of
                    miss -> via(Op, [T | St], ?ENV, N, Pc, c);
                    A1 -> ?GO(N, Obj, St1, A1)
                end
        end
    end;
%% §15.4.4 a method knows the object it was written in
taking(make_method = Op, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        case arena_get(T, ?CELLS(A)) of
            #s_closure{} = Method when ?IS_HANDLE(hd(St)) ->
                Cell = Method#s_closure{home_object = {?SOME, hd(St)}},
                Cells = arc_rt_arena_ffi:set(T, Cell, ?CELLS(A)),
                ?GO(N, T, St, A#agent{cells = Cells});
            _ -> via(Op, [T | St], ?ENV, N, Pc, c)
        end
    end;
taking({define_method, K} = Op, Pc, X) when ?IS_NAMED(K) -> installs(Op, K, ?ON(c), Pc);
taking({define_accessor, K, _, _} = Op, Pc, X) when ?IS_NAMED(K) -> installs(Op, K, ?ON(c), Pc);
%% §13.5.1.2 delete of a name
taking({delete_field, K} = Op, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        case ?IS_HANDLE(T) andalso is_plain(arena_get(T, ?CELLS(A)))
             andalso arc_rt_obj_ffi:delete_named(A, T, K) of
            {true, A1} -> ?GO(N, true, St, A1);
            _ -> via(Op, [T | St], ?ENV, N, Pc, c)
        end
    end;
taking(delete_elem = Op, Pc, X) ->
    N = ?ON(c),
    fun(T, [Obj | St1], ?ENV) ->
        case ?IS_HANDLE(Obj) andalso is_plain(arena_get(Obj, ?CELLS(A)))
             andalso arc_rt_val_ffi:property_key_of(T) of
            K when is_tuple(K) ->
                case arc_rt_obj_ffi:delete_named(A, Obj, K) of
                    {true, A1} -> ?GO(N, true, St1, A1);
                    _ -> via(Op, [T, Obj | St1], ?ENV, N, Pc, c)
                end;
            _ -> via(Op, [T, Obj | St1], ?ENV, N, Pc, c)
        end
    end;
%% §13.10.1 #x in obj
taking(private_in_dyn = Op, Pc, X) ->
    N = ?ON(c),
    fun({?KEY_PRIVATE, Id, _} = T, [Obj | St1], ?ENV) ->
        case ?IS_HANDLE(Obj) andalso arena_get(Obj, ?CELLS(A)) of
            Cell when ?IS_SHAPED(Cell) -> ?GO(N, ?IN_MAP(Id, ?OFFSETS(Cell)), St1);
            {?SOBJECT_TAG, _, _, Props, _, _} -> ?GO(N, ?IN_MAP(Id, Props), St1);
            {?STYPEDARRAY_TAG, _, _, _, _, _} -> ?GO(N, false, St1);
            _ -> via(Op, [T, Obj | St1], ?ENV, N, Pc, c)
        end
    end;
%% §14.7.5.6 every key is looked up at once
taking(for_in_start = Op, Pc, X) ->
    N = ?ON(c),
    ?FN ->
        case arc_rt_copying_ffi:loop(A, T) of
            {Loop, A1} -> ?GO(N, Loop, St, A1);
            _ -> via(Op, [T | St], ?ENV, N, Pc, c)
        end
    end;
taking(throw, Pc, _) -> ?FN -> threw(T, [T | St], ?ENV, Pc) end;
taking(Op, Pc, X) -> general(Op, Pc, c, X).

%% §15.4.5 a method or an accessor T of the object below it
installs(Op, K, N, Pc) ->
    ?FN ->
        case installed(Op, K, T, hd(St), A) of
            miss -> via(Op, [T | St], ?ENV, N, Pc, c);
            A1 -> ?GO(N, hd(St), tl(St), A1)
        end
    end.

%% the agent once Obj has it, where nothing looks at the object yet, as is so for one
%% that a class or a literal has just made, and it has nothing by that name
installed(Op, K, Fn, Obj, #agent{cells = Cells, prop_seq = Seq} = A)
  when ?IS_HANDLE(Fn), ?IS_HANDLE(Obj) ->
    Found = case arena_get(Obj, Cells) of
        Shaped when ?IS_SHAPED(Shaped) -> arc_rt_store_ffi:opened(Shaped);
        Other -> Other
    end,
    case Found of
        {?SOBJECT_TAG, ?ORDINARY, Proto, Props, Elems, true}
          when not ?IN_MAP(?KEY_ID(K), Props) ->
            case arena_get(Fn, Cells) of
                #s_closure{template = #func_template{name = {?SOME, _}}} = Method ->
                    Props1 = Props#{?KEY_ID(K) => installing(Op, K, Fn, Seq)},
                    Cell = {?SOBJECT_TAG, ?ORDINARY, Proto, Props1, Elems, true},
                    Cells1 = arc_rt_arena_ffi:set(Obj, Cell, Cells),
                    Method1 = Method#s_closure{home_object = {?SOME, Obj}},
                    A#agent{cells = arc_rt_arena_ffi:set(Fn, Method1, Cells1),
                            prop_seq = Seq + 1};
                _ -> miss
            end;
        _ -> miss
    end;
installed(_, _, _, _, _) -> miss.

installing({define_method, _}, K, Fn, Seq) -> ?HIDDEN_ENTRY(K, Fn, Seq);
installing({define_accessor, _, Kind, Enumerable}, K, Fn, Seq) ->
    {Get, Set} = case Kind of
        getter -> {{?SOME, Fn}, ?NONE};
        setter -> {?NONE, {?SOME, Fn}}
    end,
    {?KEY_TEXT(K), {?ACCESSORPROPERTY_TAG, Get, Set, Enumerable, true, Seq}}.

is_plain({?SOBJECT_TAG, Kind, _, _, _, _}) -> ?IS_PLAIN_KIND(Kind);
is_plain(Cell) -> ?IS_SHAPED(Cell).

%% the site of a call that the op at Pc makes, whose result goes to Taker. Whatever the
%% next op is, that is not a tail call
taken_at(Taker, Pc, X) ->
    {_, Pc1, Line, Mode} = site(Taker, Pc, X),
    {Taker, Pc1, Line, Mode band (?KEEP_NOTHING - 1)}.

%% the site of a step of a generator, with two more fields: the site of a step of an
%% iterator with a method of its own, and what goes on once there are no more
step_site(N, Taker, Done, Pc, X) ->
    {_, Pc1, Line, Mode} = Taken = taken_at(Taker, Pc, X),
    {N, Pc1, Line, Mode, Taken, Done}.

next(Site, Done) ->
    ?FN ->
        case T of
            {?ARC_ITER, Obj, _, _, ?VIEW_VALUES} when ?IS_HANDLE(Obj) ->
                ?PROPS:next_value(T, St, ?ENV, Site, Done);
            {?ARC_ITER, S, Off, _, _} when is_binary(S) ->
                case S of
                    <<_:Off/binary, Code, _/binary>> ->
                        ?GO(?NEXT, ?ASCII_CHAR(Code), [setelement(3, T, Off + 1) | St]);
                    _ -> ?GO(Done, undefined, [undefined | St])
                end;
            _ -> iterator_next(T, St, ?ENV, Site, Done)
        end
    end.

%% More starts with an unpack_array, which takes {iter_pair, key, value} for the
%% array of the two
next_to_unpack(Site, Done) ->
    ?FN ->
        case T of
            {?ARC_ITER, Obj, _, _, ?VIEW_VALUES} when ?IS_HANDLE(Obj) ->
                ?PROPS:next_value(T, St, ?ENV, Site, Done);
            {?ARC_ITER, Obj, _, _, ?VIEW_ENTRIES} when ?IS_HANDLE(Obj) ->
                ?PROPS:next_entry(T, St, ?ENV, Site, Done);
            {?ARC_ITER, _, _, _, ?VIEW_ENTRIES} -> next_pair(T, St, ?ENV, Site, Done);
            _ -> iterator_next(T, St, ?ENV, Site, Done)
        end
    end.

next_pair(Record, St, ?ENV, Site, Done) ->
    case arc_rt_lang_ffi:array_iter_next(A, Record) of
        {iter_pair, Key, V, Record1} -> ?GO(?NEXT, {iter_pair, Key, V}, [Record1 | St]);
        {iter_step, true, V, Record1} -> ?GO(Done, V, [Record1 | St]);
        _ -> iterator_next(Record, St, ?ENV, Site, Done)
    end.

on_nullish(Yes, No) when ?IS_OP(Yes), ?IS_OP(No) ->
    ?FN ->
        if ?IS_NULLISH(T) -> ?GO(Yes, T, St);
           true -> ?GO(No, T, St)
        end
    end.

%% an op that steps an iteration pushes a value, then whether it was done,
%% which the next op nearly always branches on. These take just the value
after_next(Pc, #cx{ops = Ops, pcs = Pcs} = X) ->
    case element(Pc + 1, Ops) of
        {jump_if_true, To} when not ?IN_MAP(Pc + 1, Pcs) ->
            {from(Pc + 2, c, X), from(To, c, X)};
        {jump_if_false, To} when not ?IN_MAP(Pc + 1, Pcs) ->
            {from(To, c, X), from(Pc + 2, c, X)};
        %% a head, so that holding it twice holds no code twice
        _ ->
            N = ?ON(c),
            {?FN -> ?GO(N, false, [T | St]) end, ?FN -> ?GO(N, true, [T | St]) end}
    end.

%% goes on with what a step of an iterator may have made, which nothing else in the
%% loop has to be collected for
-define(MADE_BY_STEP(Made, Rest, Agent),
        ?GO(?NEXT, Made, Rest,
            made_room([Made | Rest], F, L, Agent, ?FAR, C, ?RS, ?PC1 - 1))).

iterator_next(undefined, St, ?ENV, _, Done) -> ?GO(Done, undefined, [undefined | St]);
iterator_next({?ARC_ITER, _, _, _, _} = Record, St, ?ENV, Site, Done) ->
    case arc_rt_lang_ffi:array_iter_next(A, Record) of
        {iter_step, false, V, Record1} -> ?GO(?NEXT, V, [Record1 | St]);
        {iter_step, true, V, Record1} -> ?GO(Done, V, [Record1 | St]);
        {iter_pair, Key, V, Record1} ->
            {Pair, A1} = arc_rt_store_ffi:new_array(A, [Key, V]),
            ?MADE_BY_STEP(Pair, [Record1 | St], A1);
        iter_miss ->
            via(iterator_next, [Record | St], ?ENV, on_done(?NEXT, Done), ?PC1 - 1, c)
    end;
iterator_next({?ITERATORRECORD_TAG, Id, Next} = Record, St, ?ENV, Site, Done)
  when ?IS_HANDLE(Id), ?IS_HANDLE(Next) ->
    case arena_get(Next, ?CELLS(A)) of
        {?SOBJECT_TAG, {?NATIVEFN_TAG, ?TOKEN_GENERATOR_NEXT, _, _, _, _}, _, _, _, _} ->
            ?LOOK(Id),
            case waiting(Near1, F) of
                #suspended_frame{} = Waits -> step_of(Id, [Record | St], ?ENV1, Site, Waits);
                _ -> step_any(Record, St, ?ENV1, Site, Done)
            end;
        Method -> step_own(Record, St, ?ENV, Site, Done, Method)
    end;
iterator_next(Record, St, ?ENV, Site, Done) -> step_any(Record, St, ?ENV, Site, Done).

step_own(Record, St, ?ENV, Site, Done, Method) ->
    case Method of
        #s_closure{} -> ?ITER:step(Record, St, ?ENV, element(5, Site), Method);
        {?SOBJECT_TAG, #bytecode_fn{} = Kind, _, _, _, _} ->
            ?ITER:step(Record, St, ?ENV, element(5, Site), ?CLOSURE_OF(Kind));
        _ -> step_any(Record, St, ?ENV, Site, Done)
    end.

step_of(Generator, St, ?ENV, Site, Waits) ->
    Saved = ?SAVED({step_of, Generator, loop_value, Site}),
    run_body(Generator, Near, Waits, undefined, Saved, F#frame.began, F#frame.depth, A).

%% whether a loop goes over what map, filter and the like of an iterator returned
is_helper(A, {?ITERATORRECORD_TAG, Id, _}) when ?IS_HANDLE(Id) ->
    case arena_get(Id, ?CELLS(A)) of
        {?SOBJECT_TAG, {?ITERATORHELPEROBJ_TAG, _, _}, _, _, _, _} -> true;
        _ -> false
    end;
is_helper(_, _) -> false.

step_any(Record, St, ?ENV, Site, Done) ->
    case arc_rt_lang_ffi:iter_step(A, Record) of
        {advanced, false, V, A1} -> ?MADE_BY_STEP(V, [Record | St], A1);
        {advanced, true, V, A1} -> ?GO(Done, V, [undefined | St], A1);
        {pair_advanced, Key, V, A1} ->
            {Pair, A2} = arc_rt_store_ffi:new_array(A1, [Key, V]),
            ?MADE_BY_STEP(Pair, [Record | St], A2);
        {step_helper, Helper} -> step_helper(Helper, Record, St, ?ENV, Site, Done);
        Plan -> next_by(Plan, Record, St, ?ENV, Site, Done)
    end.

%% what map, filter and the like returned. Like any iterator, it isn't closed when a step
%% of it throws
step_helper(Helper, Record, St, ?ENV, Site, Done) ->
    try arc_rt_helper_steps_ffi:step('arc@interp@frames':sync(F, A, ?PC1 - 1), Helper) of
        {{?SOME, V}, A1} -> ?MADE_BY_STEP(V, [Record | St], A1);
        {?NONE, A1} -> ?GO(Done, undefined, [undefined | St], A1)
    catch
        error:?JS_THROW(A1, Thrown) ->
            threw(Thrown, [undefined | St], F, L, A1, ?FAR, C, ?RS, ?PC1 - 1)
    end.

next_by(Plan, Record, St, ?ENV, Site, Done) ->
    State = state(?PC1 - 1, [Record | St], F, L, A),
    case 'arc@interp@interpreter':iterator_next_general(State, Record, St, Plan) of
        {ok, #state{agent = A1, stack = [false, V | St1]}} ->
            ?MADE_BY_STEP(V, St1, A1);
        {ok, #state{agent = A1, stack = [true, V | St1]}} -> ?GO(Done, V, St1, A1);
        Exit -> stepped(Exit, ?KEPT, none, ?PC1 - 1, c)
    end.

%% §14.4.14 step 7.a, where the iterator is a generator
delegate(Sent, St, ?ENV, Site, Record) ->
    case arc_rt_lang_ffi:iter_step(A, Record) of
        {resume_generator, Generator} ->
            Cell = arena_get(Generator, ?CELLS(A)),
            case waiting(Cell, F) of
                #suspended_frame{} = Waits ->
                    Saved = ?SAVED({step_of, Generator, bare_value, Site}),
                    run_body(Generator, Cell, Waits, Sent, Saved, F#frame.began, F#frame.depth, A);
                _ -> via_jumping(yield_star, [Sent | St], ?ENV, ?PC1 - 1)
            end;
        _ ->
            case ?ITER:closure_of(A, element(3, Record)) of
                none -> via_jumping(yield_star, [Sent | St], ?ENV, ?PC1 - 1);
                Closure -> ?ITER:delegate(Sent, St, ?ENV, element(5, Site), Closure)
            end
    end.

%% §10.1.14 for a call in F of the generator function Fn, or what does it in full
generator_proto(#frame{func = #func_template{is_async = true}}, _, _) -> asyncgen_new;
generator_proto(_, Fn, #agent{cells = Cells}) ->
    case arena_get(Fn, Cells) of
        {?SOBJECT_TAG, _, _, #{?KEY_ID(?PROTOTYPE_KEY) := [Proto | _]}, _, _}
          when ?IS_HANDLE(Proto) ->
            Proto;
        _ -> gen_new
    end.

%% §27.5.3.3, for a generator with this cell: what its body waits with, when it can
%% go on as a frame on top of F, body_ended, or none when that is for the general path
waiting(Cell, #frame{depth = Depth, unit = #unit{realm = Realm}})
  when is_integer(Depth), 0 =< Depth, Depth < ?MAX_CALL_DEPTH ->
    Body = case Cell of
        {?SGENERATOR_TAG, _, Own} -> Own;
        {?SOBJECT_TAG, {?GENERATOROBJ_TAG, Own}, _, _, _, _} -> Own;
        _ -> none
    end,
    case Body of
        {?BODYWAITS_TAG, #suspended_frame{template = #func_template{code = ?CODE(_, _, _, _)},
                                          unit = #unit{realm = Realm}} = Waits} ->
            Waits;
        ?BODYENDED -> ?BODYENDED;
        _ -> none
    end;
waiting(_, _) -> none.

%% see JsOps. §27.5.3.3 for a builtin, so with no frame that the body could go on top of
take_from_generator(#agent{call_depth = Synced} = A, Generator,
                    #suspended_frame{template = #func_template{code = ?CODE(_, _, _, C)},
                                     unit = #unit{realm = Realm}, parked = Parked} = Waits,
                    Sent, Values, Count, Most, Until)
  when not element(?TABLE_DRAFT, C), Synced < ?MAX_CALL_DEPTH,
       Parked =:= parked_op orelse Parked =:= parked_start,
       element(?REALM_ID, element(?AGENT_REALM, A)) =:= Realm ->
    #suspended_frame{template = Template, pc = Pc, locals = L, stack = St, try_stack = Tries,
                     call_args = Args, unit = Unit} = Waits,
    Cell = ?WITH_BODY(arena_get(Generator, ?CELLS(A)), ?BODYRUNS),
    A1 = A#agent{cells = arc_rt_arena_ffi:set(Generator, Cell, ?CELLS(A))},
    F = #frame{func = Template, unit = Unit, return_to = outermost, began = A#agent.next_id,
               depth = Synced + 1, try_stack = Tries, call_args = Args},
    St1 = case Parked of
        parked_op -> [Sent | St];
        parked_start -> St
    end,
    {?SOME, took(Pc, St1, F, L, A1, A, Generator, Values, Count + 1, Most, Until)};
take_from_generator(_, _, _, _, _, _, _, _) -> ?NONE.

%% the body in F goes on to the value that makes Count, from a call that began with A0
took(Pc, St, #frame{func = #func_template{code = ?CODE(_, _, _, C), regs = Regs}} = F, L, A, A0,
     Generator, Values, Count, Most, Until) ->
    ?LOAD(Regs, L),
    try resume(Pc, St, F, L, A, ?FAR, C, ?RS) of
        {ok, {{suspended, yield, V},
              #state{agent = #agent{next_id = Id} = A1, pc = Pc1, stack = St1, locals = L1,
                     frame = F1}}}
          when Count < Most, Id < Until, A1#agent.gc_at =:= A0#agent.gc_at,
               A1#agent.frames =:= A0#agent.frames,
               A1#agent.call_depth =:= A0#agent.call_depth ->
            %% a collection while it runs must leave alone what came before
            F2 = if ?IS_HANDLE(V) -> F1#frame{began = Id};
                    true -> F1
                 end,
            took(Pc1, [undefined | St1], F2, L1, A1, A0, Generator, [V | Values], Count + 1, Most,
                 Until);
        {ok, {{suspended, yield, V}, #state{agent = A1} = State}} ->
            {{gen_taken, [V | Values], Count, ?NONE},
             stepped_off(A0, A1, Generator, waits_in(State))};
        {ok, {{suspended, hand_on, V}, #state{agent = A1} = State}} ->
            {{gen_taken, Values, Count - 1, {?SOME, {hands_on, V}}},
             stepped_off(A0, A1, Generator, waits_in(State))};
        {ok, {{completed, {?COMPLETION_NORMAL, V}}, #state{agent = A1}}} ->
            {{gen_taken, Values, Count - 1, {?SOME, {ends, V}}},
             stepped_off(A0, A1, Generator, ?BODYENDED)};
        Outcome ->
            {{?STEP_THROW, Thrown}, A1} = 'arc@interp@resume':step_ended(A, Outcome),
            arc_rt_store_ffi:throw(stepped_off(A0, A1, Generator, ?BODYENDED), Thrown)
    catch
        error:?JS_THROW(A1, Thrown) ->
            arc_rt_store_ffi:throw(stepped_off(A0, A1, Generator, ?BODYENDED), Thrown)
    end.

%% A1 as it goes back to what called with A0, with Generator's body so
stepped_off(#agent{call_depth = Synced, frames = Frames, gc_at = Due}, #agent{cells = Cells} = A1,
            Generator, Body) ->
    Cell = ?WITH_BODY(arena_get(Generator, Cells), Body),
    A1#agent{cells = arc_rt_arena_ffi:set(Generator, Cell, Cells), call_depth = Synced,
             frames = Frames, gc_at = ?DUE_AFTER(Due, A1)}.

waits_in(#state{pc = Pc, stack = St, locals = L, frame = F}) ->
    {?BODYWAITS_TAG, ?WAITS(parked_op, Pc, L, St)}.

%% runs Generator's body from there, on top of the frame that Saved keeps, which is at
%% Depth of a run that Began. What it comes to goes to ?CALLS:end_step/9
run_body(Generator, Cell, Waits, Sent, Saved, Began, Depth, A) ->
    #suspended_frame{template = Template, pc = Pc, locals = L, stack = St, try_stack = Tries,
                     parked = Parked, call_args = Args, unit = Unit} = Waits,
    #func_template{code = ?CODE(_, _, _, C), regs = Regs} = Template,
    Cell1 = ?WITH_BODY(Cell, ?BODYRUNS),
    A1 = A#agent{cells = arc_rt_arena_ffi:set(Generator, Cell1, ?CELLS(A))},
    F = #frame{func = Template, unit = Unit, return_to = Saved, began = Began, depth = Depth + 1,
               try_stack = Tries, call_args = Args},
    ?LOAD(Regs, L),
    St1 = case Parked of
        parked_op -> [Sent | St];
        parked_start -> St
    end,
    resume(Pc, St1, F, L, A1, Generator, Cell1, -1, undefined, C, ?RS).

%% §27.5.3.7 the body in F yields V, to go on at Pc
yielded(V, St, ?ENV, Pc) -> gives(V, St, F, flushed(F, L, ?RS), A, ?NEAR, Pc, yield).

%% §27.5.3.8 step 7.a.vi, the same where V is the result of another iterator
handed_on(V, St, ?ENV, Pc) -> gives(V, St, F, flushed(F, L, ?RS), A, ?NEAR, Pc, hand_on).

%% the same for a yield that the general path came to
yielded(#state{agent = A, pc = Pc, stack = St, locals = L, frame = F}, V) ->
    gives(V, St, F, L, A, ?FAR, Pc, yield).

handed_on(#state{agent = A, pc = Pc, stack = St, locals = L, frame = F}, V) ->
    gives(V, St, F, L, A, ?FAR, Pc, hand_on).

gives(V, St, #frame{return_to = outermost} = F, L, A, ?NEAR, Pc, How) ->
    {ok, {{suspended, How, V}, #state{agent = A, pc = Pc, stack = St, locals = L, frame = F}}};
gives(V, St, F, L, A, ?NEAR, Pc, How) ->
    Waits = ?WAITS(parked_op, Pc, L, St),
    ?CALLS:end_step(V, How, {?BODYWAITS_TAG, Waits}, F, A, ?NEAR).

%% see JsOps
resume_async(A, Context, Body, Promise, Value) ->
    case turn(A, Context, Body, Value) of
        {await, V, Body1, A1} ->
            Cell = {?SASYNCCONTEXT_TAG, Body1, Promise},
            Cells = arc_rt_arena_ffi:set(Context, Cell, ?CELLS(A1)),
            {?SOME, 'arc@rt@async':await(A1#agent{cells = Cells}, Context, V)};
        {returned, V, A1} -> {?SOME, 'arc@rt@async':promise_resolve(A1, Promise, V)};
        {threw, Thrown, A1} -> {?SOME, 'arc@rt@async':promise_reject(A1, Promise, Thrown)};
        {ended, Outcome} ->
            {?SOME, 'arc@interp@resume':async_turn_ended(A, Context, Promise, Outcome)};
        general -> ?NONE
    end.

%% §27.6.3 the same for the async generator with that cell, which runs on for a request
%% at the front of its queue
resume_asyncgen(A, Generator, #suspended_frame{parked = parked_yield} = Body, V) ->
    {?SOME, asyncgen_yields(A, Generator, V, Body#suspended_frame{parked = parked_op})};
resume_asyncgen(A, Generator, Body, Value) ->
    case turn(A, Generator, Body, Value) of
        {await, V, Body1, A1} ->
            %% it may have been asked for more meanwhile
            Cell = setelement(?SASYNCGEN_RESUME, arena_get(Generator, ?CELLS(A1)), Body1),
            Cells = arc_rt_arena_ffi:set(Generator, Cell, ?CELLS(A1)),
            {?SOME, 'arc@rt@async':await(A1#agent{cells = Cells}, Generator, V)};
        {yield, V, Body1, A1} -> {?SOME, asyncgen_yields(A1, Generator, V, Body1)};
        {returned, V, A1} -> asyncgen_ended(A1, Generator, {?STEP_RETURN, V});
        {threw, Thrown, A1} -> asyncgen_ended(A1, Generator, {?STEP_THROW, Thrown});
        {ended, Outcome} ->
            {?SOME, 'arc@interp@resume':asyncgen_turn_ended(A, Generator, Outcome)};
        general -> ?NONE
    end.

asyncgen_yields(A, Generator, V, Body) ->
    case arena_get(Generator, ?CELLS(A)) of
        {_, _, _, [{?LOOPREQUEST_TAG, Context, Mapping}], []} ->
            Cell = {?SASYNCGEN_TAG, ?ASYNCGEN_SUSPENDED_YIELD, Body, [], []},
            A1 = A#agent{cells = arc_rt_arena_ffi:set(Generator, Cell, ?CELLS(A))},
            arc_rt_async_ffi:give_loop(A1, Context, V, false, Mapping);
        _ -> 'arc@rt@async':drive_asyncgen_step(A, Generator, {?STEP_YIELD, V, Body})
    end.

asyncgen_ended(A, Generator, Step) ->
    {?SOME, 'arc@rt@async':drive_asyncgen_step(A, Generator, Step)}.

%% has the code that waits with Body go on with Value until it waits again or is over.
%% Nothing is above it, so that A is as it was but for what that did
turn(#agent{call_depth = Synced, frames = Frames, gc_at = Due} = A, Coroutine,
     #suspended_frame{template = #func_template{code = ?CODE(_, _, _, C)} = Template,
                      parked = Parked, unit = #unit{realm = Realm} = Unit} = Body,
     Value)
  when ?IS_HANDLE(Coroutine), not element(?TABLE_DRAFT, C), Synced < ?MAX_CALL_DEPTH,
       element(?REALM_ID, element(?AGENT_REALM, A)) =:= Realm,
       Parked =:= parked_op orelse Parked =:= parked_start ->
    #suspended_frame{pc = Pc, locals = L, stack = St, try_stack = Tries, call_args = Args} = Body,
    F = #frame{func = Template, unit = Unit, return_to = outermost, began = A#agent.next_id,
               depth = Synced + 1, try_stack = Tries, call_args = Args},
    ?LOAD(Template#func_template.regs, L),
    St0 = case Parked of
        parked_op -> [Value | St];
        parked_start -> St
    end,
    try resume(Pc, St0, F, L, A, ?FAR, C, ?RS) of
        {ok, {{suspended, How, V},
              #state{agent = A1, pc = Pc1, stack = St1, locals = L1,
                     frame = #frame{try_stack = Tries1}}}}
          when How =:= await; How =:= yield; How =:= await_to_yield ->
            Body1 = Body#suspended_frame{pc = Pc1, locals = L1, stack = St1, try_stack = Tries1,
                                         parked = parked_op},
            A2 = settled(A1, Synced, Frames, Due),
            case How of
                await_to_yield -> {await, V, Body1#suspended_frame{parked = parked_yield}, A2};
                _ -> {How, V, Body1, A2}
            end;
        {ok, {{completed, {?COMPLETION_NORMAL, V}}, #state{agent = A1}}} ->
            {returned, V, settled(A1, Synced, Frames, Due)};
        Outcome -> {ended, Outcome}
    catch
        error:?JS_THROW(A1, Thrown) -> {threw, Thrown, settled(A1, Synced, Frames, Due)}
    end;
turn(_, _, _, _) -> general.

settled(A, Synced, Frames, Due) ->
    A#agent{call_depth = Synced, frames = Frames, gc_at = ?DUE_AFTER(Due, A)}.

resume_turns(#agent{next_id = Id, gc_at = Due, store = Store} = A) when Id < Due ->
    #store{microtasks = Jobs, meta = #store_meta{waiters = Waiters,
                                                 async_context_mapping = Mapping}} = Store,
    case arc_rt_job_queue_ffi:job_queue_pop(Jobs) of
        {?SOME, {{?FULFILLEDJOB_TAG, {?PASSREACTION_TAG, Context}, V}, Rest}}
          when Waiters =:= [], Mapping =:= undefined ->
            resume_turn(A, Store, Rest, Context, V);
        {?SOME, {{?FULFILLEDJOB_TAG,
                  {?PROMISEREACTION_TAG, ?IDENTITY_PASS_THROUGH, _, Context, _, Mapping}, V}, Rest}}
          when Waiters =:= [] ->
            resume_turn(A, Store, Rest, Context, V);
        {?SOME, {{?FULFILLEDJOB_TAG, {?LOOPREACTION_TAG, Context, Done, Mapping}, V}, Rest}}
          when Waiters =:= [] ->
            resume_turn(A, Store, Rest, Context, {?LOOPSTEP_TAG, Done, V});
        {?SOME, {{?FULFILLEDJOB_TAG, {?LOOPVALUEREACTION_TAG, Context, Done, _, Mapping}, V}, Rest}}
          when Waiters =:= [] ->
            A1 = A#agent{store = Store#store{microtasks = Rest}},
            resume_turns(arc_rt_async_ffi:give_loop(A1, Context, V, Done, Mapping));
        {?SOME, {{?FULFILLEDJOB_TAG, {?THENREACTION_TAG, Fn, Child}, V}, Rest}}
          when Waiters =:= [], Mapping =:= undefined, ?IS_HANDLE(Child) ->
            react(A, Store, Rest, Fn, V, Child);
        {?SOME, {{?REJECTEDJOB_TAG, {?CATCHREACTION_TAG, Fn, Child}, V}, Rest}}
          when Waiters =:= [], Mapping =:= undefined, ?IS_HANDLE(Child) ->
            react(A, Store, Rest, Fn, V, Child);
        {?SOME, {{?FULFILLEDJOB_TAG, {?CATCHREACTION_TAG, _, Child}, V}, Rest}}
          when Waiters =:= [], Mapping =:= undefined ->
            resume_turn(A, Store, Rest, Child, V);
        {?SOME, {{?ADOPTJOB_TAG, Promise, By, _, undefined}, Rest}}
          when Waiters =:= [], Mapping =:= undefined ->
            A1 = A#agent{store = Store#store{microtasks = Rest}},
            case arc_rt_async_ffi:quick_adopt(A1, Promise, By) of
                {?SOME, A2} -> resume_turns(A2);
                ?NONE -> A
            end;
        {?SOME, {{?FULFILLEDJOB_TAG, {?GATHERREACTION_TAG, Into, Index}, V}, Rest}}
          when Waiters =:= [], Mapping =:= undefined ->
            case arc_rt_gather_ffi:gathered(A, Rest, Into, Index, V) of
                none -> A;
                A1 -> resume_turns(A1)
            end;
        {?SOME, {{?RELAYJOB_TAG, Fulfills, V, Child, _}, Rest}}
          when Waiters =:= [], Mapping =:= undefined ->
            A1 = A#agent{store = Store#store{microtasks = Rest}},
            case arc_rt_async_ffi:relay(A1, Fulfills, V, Child) of
                {?SOME, A2} -> resume_turns(A2);
                ?NONE -> A
            end;
        {?SOME, {{Tag, {?FINALLYREACTION_TAG, Fn, Child}, V}, Rest}}
          when Waiters =:= [], Mapping =:= undefined ->
            Cell = arena_get(Fn, ?CELLS(A)),
            case ?CALLS:closure_in(Cell) of
                none -> A;
                _ ->
                    A1 = A#agent{store = Store#store{microtasks = Rest}},
                    Fulfills = Tag =:= ?FULFILLEDJOB_TAG,
                    resume_turns(try ?CALLS:call_bytecode(A1, Fn, Cell, undefined, []) of
                        {Result, A2} ->
                            'arc@rt@async':after_finally(A2, Result, Fulfills, V, Child)
                    catch
                        error:?JS_THROW(A2, Thrown) ->
                            'arc@rt@async':promise_reject(A2, Child, Thrown)
                    end)
            end;
        _ -> A
    end;
resume_turns(A) -> A.

%% §27.2.2.1 newpromisereactionjob
react(A, Store, Rest, Fn, V, Child) ->
    Cell = arena_get(Fn, ?CELLS(A)),
    case ?CALLS:closure_in(Cell) =/= none
         andalso element(1, arena_get(Child, ?CELLS(A))) =:= ?SPROMISE_TAG of
        true ->
            A1 = A#agent{store = Store#store{microtasks = Rest}},
            resume_turns(try ?CALLS:call_bytecode(A1, Fn, Cell, undefined, [V]) of
                {Result, A2} -> arc_rt_async_ffi:resolve(A2, Child, Result)
            catch
                error:?JS_THROW(A2, Thrown) -> 'arc@rt@async':promise_reject(A2, Child, Thrown)
            end);
        false -> A
    end.

resume_turn(A, Store, Rest, Context, V) when ?IS_HANDLE(Context) ->
    case arena_get(Context, ?CELLS(A)) of
        {?SASYNCCONTEXT_TAG, Resume, Promise} ->
            A1 = A#agent{store = Store#store{microtasks = Rest}},
            case resume_async(A1, Context, Resume, Promise, V) of
                {?SOME, A2} -> resume_turns(A2);
                ?NONE -> A
            end;
        {?SASYNCGEN_TAG, _, Resume, _, _} ->
            A1 = A#agent{store = Store#store{microtasks = Rest}},
            case resume_asyncgen(A1, Context, Resume, V) of
                {?SOME, A2} -> resume_turns(A2);
                ?NONE -> A
            end;
        {?SPROMISE_TAG, _, _, _} ->
            A1 = A#agent{store = Store#store{microtasks = Rest}},
            resume_turns(arc_rt_async_ffi:resolve(A1, Context, V));
        _ -> A
    end;
resume_turn(A, _, _, _, _) -> A.


on_done(More, Done) ->
    fun(false, [V | St], ?ENV) -> ?GO(More, V, St);
       (true, [V | St], ?ENV) -> ?GO(Done, V, St)
    end.

%% §27.5.3.4 what the cell of a generator becomes when a loop over it stops, or none
%% when something has to run for that
ended_early({?SGENERATOR_TAG, Proto, {?BODYWAITS_TAG, #suspended_frame{} = Waits}}, Cells) ->
    #suspended_frame{template = Template, pc = Pc, try_stack = Tries} = Waits,
    case Tries =:= [] andalso ?OPS:at(Pc, Template#func_template.bytecode) =/= yield_star
         andalso arc_rt_iteration_ffi:returns_as_made(Cells, Proto) of
        true -> {?SGENERATOR_TAG, Proto, ?BODYENDED};
        false -> none
    end;
ended_early(_, _) -> none.

closes_quietly(A, {?ARC_ITER, _, _, _, _} = Record) ->
    Proto = arc_rt_lang_ffi:array_iter_proto(A, Record),
    arc_interp_prop_ffi:get_field(A, Proto, ?RETURN_KEY) =:= undefined;
closes_quietly(_, _) -> false.

array_of(Count, Pc, S, X) ->
    N = ?ON(c),
    case {Count, S} of
        {0, _} -> ?PUSHING(S, ?ARRAY({}, St));
        {1, c} -> ?FN -> ?ARRAY({T}, St) end;
        {2, c} -> fun(T, [U | St], ?ENV) -> ?ARRAY({U, T}, St) end;
        {3, c} -> fun(T, [V, U | St], ?ENV) -> ?ARRAY({U, V, T}, St) end;
        _ when Count > 64 ->
            ?PUSHING(S, begin
                {Items, St1} = popped(Count, St, []),
                {Array, A1} = arc_rt_store_ffi:new_array(A, Items),
                ?GO(N, Array, St1, A1)
            end);
        _ ->
            ?PUSHING(S, begin
                {Items, St1} = popped(Count, St, []),
                ?ARRAY(arc_tree_array_ffi:from_list(Items), St1)
            end)
    end.

%% [a, b] = [b, a]: no array is made, for as long as nobody can tell. N takes the first
%% of the values in T, and Missed the array
unpacked_literal(2, 2, Missed, N, c) ->
    fun(T, [V | St] = St0, ?ENV) ->
        case ?ITER_OF_LITERAL of
            true -> ?GO(N, V, [T | St]);
            Lesson -> unpacked_literal(Lesson, 2, 2, Missed, N, [T | St0], ?ENV)
        end
    end;
unpacked_literal(Count, Wanted, Missed, N, S) ->
    ?PUSHING(S, unpacked_literal(?ITER_OF_LITERAL, Count, Wanted, Missed, N, St, ?ENV)).

unpacked_literal(Lesson, Count, Wanted, Missed, N, St, ?ENV) ->
    {Values, St1} = popped(Count, St, []),
    case Lesson of
        false ->
            {Array, A1} = arc_rt_store_ffi:new_array(A, Values),
            ?GO(Missed, Array, St1, A1);
        _ ->
            [T | St2] = first_of(Wanted, Values, St1),
            case Lesson of
                true -> ?GO(N, T, St2);
                _ -> ?GO(N, T, St2, arc_rt_iteration_ffi:learn(A, Lesson))
            end
    end.

first_of(0, _, St) -> St;
first_of(Wanted, [V | Values], St) -> [V | first_of(Wanted - 1, Values, St)];
first_of(Wanted, [], St) -> [undefined | first_of(Wanted - 1, [], St)].

popped(0, St, Items) -> {Items, St};
popped(Count, [V | St], Items) -> popped(Count - 1, St, [V | Items]).

%% the values of that many items of the stack, each of which may be all that a spread
%% gave, before Values, and the stack below them
values_of(0, St, Values) -> {Values, St};
values_of(Left, [T | St], Values) -> values_of(Left - 1, St, values_and(T, Values)).

values_and(T, []) when is_list(T) -> T;
values_and(T, Values) when is_list(T) -> T ++ Values;
values_and({spread, Items}, Values) -> arc_tree_array_ffi:to_list(Items) ++ Values;
values_and(T, Values) -> [T | Values].

%% the items of an array that has those of one item of the stack and then Values
followed({spread, Items}, Values) -> arc_tree_array_ffi:joined(Items, Values);
followed(T, Values) -> arc_tree_array_ffi:from_list(values_and(T, Values)).

%% the same for elements up to I, of which those in Holes, the last one first, aren't
%% on the stack
with_holes(-1, _, St, Values) -> {Values, St};
with_holes(I, [I | Holes], St, Values) -> with_holes(I - 1, Holes, St, [?ELEMS_HOLE | Values]);
with_holes(I, Holes, [T | St], Values) -> with_holes(I - 1, Holes, St, values_and(T, Values)).

dropped(0, List) -> List;
dropped(_, []) -> [];
dropped(Count, [_ | List]) -> dropped(Count - 1, List).

literal_shape(Shapes, Step) -> arc_rt_shapes_ffi:next(Shapes, ?BEFORE_LITERALS_SHAPE, Step).

%% {__proto__: p, ..}: where to go on after the two ops that give the object its prototype,
%% which lies below the values of its first properties
after_proto(Pc, #cx{ops = Ops, pcs = Pcs} = X)
  when element(Pc + 1, Ops) =:= swap, element(Pc + 2, Ops) =:= set_proto,
       not ?IN_MAP(Pc + 1, Pcs), not ?IN_MAP(Pc + 2, Pcs) ->
    from(Pc + 3, c, X);
after_proto(_, _) -> none.

literal(given, Shape, Count, S, N) when ?IS_OP(N) ->
    ?PUSHING(S, begin
        {Values, [Proto | St1]} = popped(Count, St, []),
        ?OBJECT(list_to_tuple([Shape, ?LITERAL_PROTO(Proto) | Values]), St1)
    end);
literal(none, Shape, Count, S, N) when ?IS_OP(N) ->
    case {Count, S} of
        {1, c} -> ?FN -> ?OBJECT({Shape, ?OBJECT_PROTO, T}, St) end;
        {2, c} -> fun(T, [U | St], ?ENV) -> ?OBJECT({Shape, ?OBJECT_PROTO, U, T}, St) end;
        {3, c} -> fun(T, [V, U | St], ?ENV) -> ?OBJECT({Shape, ?OBJECT_PROTO, U, V, T}, St) end;
        {4, c} ->
            fun(T, [W, V, U | St], ?ENV) -> ?OBJECT({Shape, ?OBJECT_PROTO, U, V, W, T}, St) end;
        {5, c} ->
            fun(T, [V4, V3, V2, V1 | St], ?ENV) ->
                ?OBJECT({Shape, ?OBJECT_PROTO, V1, V2, V3, V4, T}, St)
            end;
        {6, c} ->
            fun(T, [V5, V4, V3, V2, V1 | St], ?ENV) ->
                ?OBJECT({Shape, ?OBJECT_PROTO, V1, V2, V3, V4, V5, T}, St)
            end;
        {7, c} ->
            fun(T, [V6, V5, V4, V3, V2, V1 | St], ?ENV) ->
                ?OBJECT({Shape, ?OBJECT_PROTO, V1, V2, V3, V4, V5, V6, T}, St)
            end;
        {8, c} ->
            fun(T, [V7, V6, V5, V4, V3, V2, V1 | St], ?ENV) ->
                ?OBJECT({Shape, ?OBJECT_PROTO, V1, V2, V3, V4, V5, V6, V7, T}, St)
            end;
        _ ->
            ?PUSHING(S, begin
                {Values, St1} = popped(Count, St, []),
                ?OBJECT(list_to_tuple([Shape, ?OBJECT_PROTO | Values]), St1)
            end)
    end.

%% How is await or await_to_yield, the latter for a value that the body yields
park(St, ?ENV, Pc, How) ->
    {V, St1} = case St of
        [Top | Rest] -> {Top, Rest};
        [] -> {undefined, []}
    end,
    {ok, {{suspended, How, V},
          #state{agent = A, pc = Pc + 1, stack = St1, locals = flushed(F, L, ?RS), frame = F}}}.

%% the agent after an op that may have run any code, and a collection if one is due.
%% The code can't collect what it makes, and a loop that only looks things up has no
%% safepoint. St is all that the frame still wants
made_room(St, F, L, A, ?NEAR, C, ?RS, Pc) when ?MAY_COLLECT(A, F) ->
    collected(St, ?ENV, Pc);
made_room(_, _, _, A, _, _, _, _, _, ?RS, _) -> A.

%% the agent after a collection at Pc, with St all that the frame still wants
collected(St, ?ENV, Pc) ->
    case 'arc@rt@gc':put_off(A, F#frame.began) of
        {?SOME, A1} -> A1;
        ?NONE ->
            State = state(Pc, St, F, flushed(F, L, ?RS), A),
            A1 = ('arc@interp@safepoint':maybe_collect_at_return(State))#state.agent,
            arc_rt_store_ffi:collected(),
            A1
    end.

%% a reference made inside `with` whose base is in T, or not an object when the name
%% wasn't found in one
with_base(N, Op, Pc) when ?IS_OP(N) ->
    ?FN ->
        case T of
            _ when ?IS_HANDLE(T) -> via_jumping(Op, [T | St], ?ENV, Pc);
            _ -> ?GO(N, undefined, St)
        end
    end.

%% whatever is left goes by the general path
general(Op, Pc, S, #cx{ops = Ops} = X) ->
    case edges(Op, Pc) of
        on ->
            Out = wants(element(Pc + 1, Ops)),
            N = ?ON(Out),
            case reads_locals(Op) of
                true -> ?PUSHING(S, flushing(Op, St, ?ENV, N, Pc, Out));
                false -> ?PUSHING(S, via(Op, St, ?ENV, N, Pc, Out))
            end;
        _ -> ?PUSHING(S, via_jumping(Op, St, ?ENV, Pc))
    end.

reads_locals(Op) -> 'arc@bytecode@opcode':slot_uses(Op) =/= [].
