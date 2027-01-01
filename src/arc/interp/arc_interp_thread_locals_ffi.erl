%% writes several locals with one copy of the frame's tuple. Each write of a local
%% that has no register copies all of it, which a function with many variables
%% feels. So where nothing needs a local between its write and the next ones, its
%% value stays on the stack until the last of them, which writes them all
-module(arc_interp_thread_locals_ffi).
-export([has_runs/1, runs/1, is_in_run/2, padded/1, sized/2, store_tops/2]).

-include("arc_interp_thread.hrl").

-compile({inline, [pick/4]}).

-define(OPCODE, 'arc@bytecode@opcode').
%% the writes to this many neighbours take one copy
-define(WIDE, 8).
%% which needs code of its own for each size of a tuple
-define(SMALLEST, 17).
-define(LARGEST, 64).
%% how many values wait at most
-define(MOST, 16).

%% whether a function has as many locals as it takes to look for runs of writes. One
%% with groups of locals finds these by their distance from the end of the frame
has_runs(#func_template{bytecode = Ops}) when element(1, element(1, Ops)) =:= group_locals ->
    false;
has_runs(#func_template{local_count = Count}) -> Count >= ?SMALLEST andalso Count =< ?LARGEST.

%% the frames of a function that has some come in few sizes
padded(Count) -> (Count + ?WIDE - 1) div ?WIDE * ?WIDE.

%% a frame laid out before its function was built for that
sized(L, Count) when tuple_size(L) < Count -> sized(erlang:append_element(L, undefined), Count);
sized(L, _) -> L.

%% finding the writes

%% some writes that may take one copy. Here wrote is [{Pc, Place}] with the last
%% one first, and the rest is about what comes after that one: how much it has put
%% on the stack, or none behind a jump, how far it jumps, and how much is on the
%% stack where it does
-record(run, {wrote, height = 0, far = 0, landing = #{}}).

%% by pc, which writes only wait and which one writes what has waited, as the places
%% for the top of the stack and what is below it
runs(#func_template{bytecode = Ops, regs = Regs} = Template) ->
    case has_runs(Template) andalso sources(Ops, 1, #{}) of
        false -> none;
        none -> none;
        Sources ->
            Kept = case Regs of
                no_regs -> [];
                _ -> tl(tuple_to_list(Regs))
            end,
            case find(1, none, Ops, Sources, Kept) of
                [] -> none;
                Writes -> maps:from_list(Writes)
            end
    end.

%% whether something waits at Pc
is_in_run(_, none) -> false;
is_in_run(Pc, Runs) ->
    case [Write || {Write, _} <- maps:to_list(Runs), Write < Pc] of
        [] -> false;
        Before -> map_get(lists:max(Before), Runs) =:= waits
    end.

%% the first and the last pc that go to each one but by falling through, or none
%% for a function with a try, whose catch would find the old values
sources(Ops, Pc, Into) when Pc =< tuple_size(Ops) ->
    case ?CORE:edges(element(Pc, Ops), Pc) of
        on -> sources(Ops, Pc + 1, Into);
        {_, _, [_ | _]} -> none;
        {_, Jumps, []} -> sources(Ops, Pc + 1, lists:foldl(fun(To, Acc) ->
            case Acc of
                #{To := {First, _}} -> Acc#{To := {First, Pc}};
                _ -> Acc#{To => {Pc, Pc}}
            end
        end, Into, Jumps))
    end;
sources(_, _, Into) -> Into.

find(Pc, Run, Ops, _, _) when Pc > tuple_size(Ops) -> writes(Run);
find(Pc, none, Ops, Sources, Kept) ->
    Run = case written(element(Pc, Ops), Kept) of
        {Place, _} -> #run{wrote = [{Pc, Place}]};
        none -> none
    end,
    find(Pc + 1, Run, Ops, Sources, Kept);
find(Pc, Run, Ops, Sources, Kept) ->
    case joined(Pc, Run, Sources) of
        none -> writes(Run) ++ find(Pc, none, Ops, Sources, Kept);
        Joined ->
            case longer(Pc, element(Pc, Ops), Joined, Kept) of
                none -> writes(Run) ++ find(Pc, none, Ops, Sources, Kept);
                Longer -> find(Pc + 1, Longer, Ops, Sources, Kept)
            end
    end.

%% whoever comes to Pc has to have all that waits on the stack
joined(Pc, #run{wrote = [{Since, _} | _], height = Height, landing = Landing} = Run, Sources) ->
    case Sources of
        #{Pc := {First, Last}} when First > Since, Last < Pc ->
            #{Pc := There} = Landing,
            case Height =:= none orelse Height =:= There of
                true -> Run#run{height = There};
                false -> none
            end;
        #{Pc := _} -> none;
        _ when Height =:= none -> none;
        _ -> Run
    end.

%% the run with the op at Pc, unless that can't come before the writes
longer(Pc, Op, #run{wrote = Wrote, height = Height, far = Far, landing = Landing} = Run, Kept) ->
    Waits = fun(I) -> lists:keymember(I, 2, Wrote) end,
    case lists:any(Waits, named(Op)) of
        true -> none;
        false ->
            case written(Op, Kept) of
                {Place, Height} when Far =< Pc, length(Wrote) < ?MOST ->
                    #run{wrote = [{Pc, Place} | Wrote]};
                {_, _} -> none;
                none ->
                    case {?CORE:edges(Op, Pc), effect(Op)} of
                        {on, {Takes, Leaves}} when Takes =< Height ->
                            Run#run{height = Height - Takes + Leaves};
                        {{Falls, Jumps, []}, {Takes, There, Here}} when Takes =< Height ->
                            Rest = Height - Takes,
                            case lists:all(fun(To) -> To > Pc end, Jumps) of
                                true ->
                                    Run#run{height = case Falls of
                                                1 -> Rest + Here;
                                                0 -> none
                                            end,
                                            far = lists:max([Far | Jumps]),
                                            landing = lists:foldl(fun(To, Acc) ->
                                                Acc#{To => Rest + There}
                                            end, Landing, Jumps)};
                                false -> none
                            end;
                        _ -> none
                    end
            end
    end.

writes(#run{wrote = [{Last, _} | Before] = Wrote}) ->
    Places = [Place || {_, Place} <- Wrote],
    case length(windows(Places)) < length(Places) of
        true -> [{Last, Places} | [{Pc, waits} || {Pc, _} <- Before]];
        false -> []
    end;
writes(none) -> [].

windows(Places) -> lists:usort([window(Place) || Place <- Places]).

window(Place) -> (Place - 1) div ?WIDE.

%% the place an op writes, the last thing it does, and how much it takes off the stack
written(Op, Kept) ->
    Written = case Op of
        {put_local, D} -> {D, 1};
        {bin_op_put, _, D} -> {D, 2};
        {bin_op_const_put, _, _, D} -> {D, 1};
        {bin_op_local_put, _, _, D} -> {D, 1};
        {bin_op_local_local_put, _, _, _, D} -> {D, 0};
        _ -> none
    end,
    case Written of
        {Place, _} ->
            case lists:member(Place, Kept) of
                true -> none;
                false -> Written
            end;
        none -> none
    end.

named(Op) -> [I || {I, _} <- ?OPCODE:slot_uses(Op)] ++ ?OPCODE:pinned_slots(Op).

%% how much an op takes off the stack and leaves there, for a jump where it goes and
%% behind it. None for one that may look at a local it doesn't name
effect(Op) ->
    case Op of
        {make_closure, _} -> none;
        pop -> {1, 0};
        dup -> {1, 2};
        swap -> {2, 2};
        rot3 -> {3, 3};
        get_elem_keep -> {2, 3};
        put_elem -> {3, 1};
        put_elem_pop -> {3, 0};
        type_of -> {1, 1};
        to_string_val -> {1, 1};
        new_object -> {0, 1};
        new_reg_exp -> {2, 1};
        {typeof_global, _} -> {0, 1};
        {put_local, _} -> {1, 0};
        {put_boxed, _} -> {1, 0};
        {put_env_boxed, _} -> {1, 0};
        {put_global, _} -> {1, 0};
        {put_field, _} -> {2, 1};
        {put_field_pop, _} -> {2, 0};
        {define_field, _} -> {2, 1};
        {put_local_local_field, _, _, _} -> {0, 0};
        {put_local_const_field, _, _, _} -> {0, 0};
        {new_object_with, _, Count} -> {Count, 1};
        {bin_op_put, _, _} -> {2, 0};
        {bin_op_const_put, _, _, _} -> {1, 0};
        {bin_op_local_put, _, _, _} -> {1, 0};
        {bin_op_local_local_put, _, _, _, _} -> {0, 0};
        {jump, _} -> {0, 0, 0};
        {jump_if_false, _} -> {1, 0, 0};
        {jump_if_true, _} -> {1, 0, 0};
        {jump_if_nullish, _} -> {1, 0, 0};
        {jump_if_not_nullish, _} -> {1, 0, 0};
        {jump_if_false_or_pop, _} -> {1, 1, 0};
        {jump_if_true_or_pop, _} -> {1, 1, 0};
        {jump_if_not_nullish_or_pop, _} -> {1, 1, 0};
        {jump_undefined_if_nullish, _} -> {1, 1, 1};
        {jump_if_local, _, _, _} -> {0, 0, 0};
        {cmp_local_local_jump, _, _, _, _, _} -> {0, 0, 0};
        {cmp_local_const_jump, _, _, _, _, _} -> {0, 0, 0};
        {cmp_const_jump, _, _, _, _} -> {1, 0, 0};
        {cmp_jump, _, _, _} -> {2, 0, 0};
        _ -> ?CORE:moves(Op)
    end.

%% writing

%% the closure that stores the top of the stack and what is below it in Places
store_tops(Places, N) ->
    Writes = lists:zip(Places, lists:seq(1, length(Places))),
    Plan = [copy(Window * ?WIDE, [Write || {Place, _} = Write <- Writes, window(Place) =:= Window])
            || Window <- windows(Places)],
    store(length(Places), Plan, N).

%% {Place, From} for one write, or {Base, From1, .., From8}, where 0 leaves one be
copy(_, [Write]) -> Write;
copy(Base, Group) ->
    list_to_tuple([Base | [proplists:get_value(Base + I, Group, 0) || I <- lists:seq(1, ?WIDE)]]).

-define(STORE(Waiting, Taken, Values),
store(Waiting, Plan, N) when ?IS_OP(N) ->
    fun(T, Taken, ?ENV) ->
        N(T, St, F, filled(Plan, Values, L), A, ?NEAR, C, ?RS)
    end).

-define(BELOW1, V2).
-define(BELOW2, ?BELOW1, V3).
-define(BELOW3, ?BELOW2, V4).
-define(BELOW4, ?BELOW3, V5).
-define(BELOW5, ?BELOW4, V6).
-define(BELOW6, ?BELOW5, V7).
-define(BELOW7, ?BELOW6, V8).
-define(BELOW8, ?BELOW7, V9).
-define(BELOW9, ?BELOW8, V10).
-define(BELOW10, ?BELOW9, V11).
-define(BELOW11, ?BELOW10, V12).
-define(BELOW12, ?BELOW11, V13).
-define(BELOW13, ?BELOW12, V14).
-define(BELOW14, ?BELOW13, V15).
-define(BELOW15, ?BELOW14, V16).

?STORE(2, [?BELOW1 | St], {T, ?BELOW1});
?STORE(3, [?BELOW2 | St], {T, ?BELOW2});
?STORE(4, [?BELOW3 | St], {T, ?BELOW3});
?STORE(5, [?BELOW4 | St], {T, ?BELOW4});
?STORE(6, [?BELOW5 | St], {T, ?BELOW5});
?STORE(7, [?BELOW6 | St], {T, ?BELOW6});
?STORE(8, [?BELOW7 | St], {T, ?BELOW7});
?STORE(9, [?BELOW8 | St], {T, ?BELOW8});
?STORE(10, [?BELOW9 | St], {T, ?BELOW9});
?STORE(11, [?BELOW10 | St], {T, ?BELOW10});
?STORE(12, [?BELOW11 | St], {T, ?BELOW11});
?STORE(13, [?BELOW12 | St], {T, ?BELOW12});
?STORE(14, [?BELOW13 | St], {T, ?BELOW13});
?STORE(15, [?BELOW14 | St], {T, ?BELOW14});
?STORE(16, [?BELOW15 | St], {T, ?BELOW15}).

filled([], _, L) -> L;
filled([{Place, From} | Plan], Values, L) ->
    filled(Plan, Values, setelement(Place, L, element(From, Values)));
filled([{Base, I1, I2, I3, I4, I5, I6, I7, I8} | Plan], Values, L) ->
    V1 = pick(I1, Base + 1, Values, L),
    V2 = pick(I2, Base + 2, Values, L),
    V3 = pick(I3, Base + 3, Values, L),
    V4 = pick(I4, Base + 4, Values, L),
    V5 = pick(I5, Base + 5, Values, L),
    V6 = pick(I6, Base + 6, Values, L),
    V7 = pick(I7, Base + 7, Values, L),
    V8 = pick(I8, Base + 8, Values, L),
    filled(Plan, Values, copied(Base, L, V1, V2, V3, V4, V5, V6, V7, V8)).

pick(0, Place, _, L) -> element(Place, L);
pick(From, _, Values, _) -> element(From, Values).

%% with literal places in a tuple of known size all of these are one copy
-define(COPY(Base),
        Base ->
            setelement(Base + 1, setelement(Base + 2, setelement(Base + 3, setelement(Base + 4,
            setelement(Base + 5, setelement(Base + 6, setelement(Base + 7, setelement(Base + 8,
            L, V8), V7), V6), V5), V4), V3), V2), V1)).

copied(Base, L, V1, V2, V3, V4, V5, V6, V7, V8) ->
    if
        tuple_size(L) =:= 24 ->
            case Base of
                ?COPY(0); ?COPY(8); ?COPY(16)
            end;
        tuple_size(L) =:= 32 ->
            case Base of
                ?COPY(0); ?COPY(8); ?COPY(16); ?COPY(24)
            end;
        tuple_size(L) =:= 40 ->
            case Base of
                ?COPY(0); ?COPY(8); ?COPY(16); ?COPY(24); ?COPY(32)
            end;
        tuple_size(L) =:= 48 ->
            case Base of
                ?COPY(0); ?COPY(8); ?COPY(16); ?COPY(24); ?COPY(32); ?COPY(40)
            end;
        tuple_size(L) =:= 56 ->
            case Base of
                ?COPY(0); ?COPY(8); ?COPY(16); ?COPY(24); ?COPY(32); ?COPY(40);
                ?COPY(48)
            end;
        tuple_size(L) =:= 64 ->
            case Base of
                ?COPY(0); ?COPY(8); ?COPY(16); ?COPY(24); ?COPY(32); ?COPY(40);
                ?COPY(48); ?COPY(56)
            end
    end.
