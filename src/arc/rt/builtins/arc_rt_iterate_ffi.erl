%% Takes many steps through an iterator for the builtins that call a function for each
%% value or keep them all. What stays the same between the steps is looked up once
-module(arc_rt_iterate_ffi).
-export([stepper/2, from/2, next/2, quiet/2, aloud/2, over/6, until/4, for_helper/7, taken/5,
         skipped/4, or_broken/3]).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_arena.hrl").
-compile({inline, [alone/1, quiet/2]}).

-define(ITERATOR, 'arc@rt@builtins@iterator').
-define(PROTOCOL, 'arc@rt@builtins@iter_protocol').
-define(HELPERS, arc_rt_helper_steps_ffi).
%% what may have got better code after so many calls is looked up again, and then every so
%% often, which is also when the garbage of the calls is collected
-define(FEW, 8).
-define(STRETCH, 64).

%% whose iterator it is: the one of a record, and the helper that it is for or none
-record(way, {rec, fn, helper}).

%% iter_protocol.Stepper
stepper(St, Rec) ->
    case from(St, Rec) of
        {calls, Call} ->
            fun(St1) ->
                {Result, St2} = Call(St1, []),
                case arc_rt_lang_ffi:plain_result(St2, Result) of
                    {plain_value, V} -> {{?SOME, V}, St2};
                    plain_done -> {?NONE, St2};
                    result_miss -> ?PROTOCOL:value_in(St2, Result)
                end
            end;
        {generator, Id} -> fun(St1) -> generated(St1, Id) end;
        From ->
            fun(St1) ->
                case next(St1, From) of
                    {advanced, false, V, St2} -> {{?SOME, V}, St2};
                    {advanced, true, _, St2} -> {?NONE, St2}
                end
            end
    end.

%% what next/2 steps through: the record Rec itself, or what it comes down to
from(St, {?ITERATORRECORD_TAG, Id, NextId} = Rec) when ?IS_HANDLE(Id), ?IS_HANDLE(NextId) ->
    Cells = element(?AGENT_CELLS, St),
    Next = arena_get(NextId, Cells),
    case ?NATIVE_TOKEN(Next) of
        none ->
            case 'arc@rt@call':try_prepare_closure_call(St, NextId, Id) of
                {?SOME, Call} -> {calls, Call};
                ?NONE -> Rec
            end;
        ?TOKEN_GENERATOR_NEXT ->
            case arc_rt_lang_ffi:iter_step(St, Rec) of
                {resume_generator, Id} -> {generator, Id};
                _ -> Rec
            end;
        {?ITERATORN_TAG, iterator_helper_next} -> ?HELPERS:from(St, Id, Rec);
        {?ITERATORN_TAG, wrap_for_valid_iterator_next} ->
            case arena_get(Id, Cells) of
                {?SOBJECT_TAG, {wrap_for_valid_iterator_obj, Inner}, _, _, _, _} ->
                    from(St, Inner);
                _ -> Rec
            end;
        {?ITERATORN_TAG, _} = Token -> {engine, Token, Id, Rec};
        _ -> Rec
    end;
from(_, Rec) -> Rec.

%% {advanced, whether it has ended, the next value, agent}
next(St, From) ->
    case quiet(St, From) of
        miss -> aloud(St, From);
        Step -> Step
    end.

%% the same, or miss where a step runs code that somebody wrote
quiet(St, {engine, Token, Id, _}) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        {?SOBJECT_TAG, Kind, _, _, _, _} = Cell ->
            alone(arc_rt_lang_ffi:iter_step_with(Token, Kind, St, Cells, Id, Cell));
        _ -> miss
    end;
quiet(St, {?ITERATORRECORD_TAG, _, _} = Rec) -> alone(arc_rt_lang_ffi:iter_step(St, Rec));
quiet(_, _) -> miss.

alone({advanced, _, _, _} = Step) -> Step;
alone({pair_advanced, K, V, St}) ->
    {Pair, St1} = arc_rt_store_ffi:new_array(St, [K, V]),
    {advanced, false, Pair, St1};
alone(_) -> miss.

aloud(St, {calls, Call}) ->
    {Result, St1} = Call(St, []),
    case arc_rt_lang_ffi:plain_result(St1, Result) of
        {plain_value, V} -> {advanced, false, V, St1};
        plain_done -> {advanced, true, undefined, St1};
        result_miss -> told(?PROTOCOL:value_in(St1, Result))
    end;
aloud(St, {generator, Id}) -> told(generated(St, Id));
aloud(St, {helper, Id, Call, Under}) -> told(?HELPERS:step(St, Id, Call, Under));
aloud(St, {engine, _, _, Rec}) -> told(?PROTOCOL:iterator_step_value(St, Rec));
aloud(St, Rec) -> told(?PROTOCOL:iterator_step_value(St, Rec)).

generated(St, Id) ->
    case arc_rt_generators_ffi:step(St, Id, undefined) of
        {{yields, V}, St1} -> {{?SOME, V}, St1};
        {{ends, _}, St1} -> {?NONE, St1};
        {{hands_on, Result}, St1} -> ?PROTOCOL:value_in(St1, Result)
    end.

told({{?SOME, V}, St}) -> {advanced, false, V, St};
told({?NONE, St}) -> {advanced, true, undefined, St}.

%% Calls Fn with each value that Rec still gives and how many came before it, and ends in
%% {what that made of Acc, agent}. How is each or reduce. A throw from Fn closes the
%% iterator
over(St, How, Rec, Fn, Acc, Count) ->
    ended(stretch(How, St, #way{rec = Rec, fn = Fn, helper = none}, Acc, Count)).

%% the same until the truth of a result is Wanted, for {{some, the value} | none, agent}
until(St, Rec, Fn, Wanted) ->
    case stretch(Wanted, St, #way{rec = Rec, fn = Fn, helper = none}, none, 0) of
        {found, V, St1} -> {{?SOME, V}, St1};
        {ended, _, St1} -> {?NONE, St1}
    end.

%% the same for the executing helper Id, where How is map, filter or flat and Acc what it
%% gave so far with the last first
for_helper(How, St, Id, Rec, Fn, Acc, Count) ->
    ended(stretch(How, St, #way{rec = Rec, fn = Fn, helper = Id}, Acc, Count)).

ended({ended, Acc, St}) -> {Acc, St}.

stretch(How, St, Way, Acc, Count) ->
    stretch(How, St, Way, Acc, Count, 0, 1, 'arc@rt@gc':watch(St)).

stretch(How, St, #way{rec = Rec, fn = Fn} = Way, Acc, Count, Kept, Left, Watch) ->
    Call = 'arc@rt@call':prepare_call(St, Fn, undefined),
    case go(How, St, from(St, Rec), Call, Way, Acc, Count, Kept, Left) of
        {more, Acc1, Kept1, St1} ->
            Count1 = Count + Left,
            {Watch1, St2} = case How of
                reduce -> arc_rt_gc_ffi:between_calls(St1, Watch, [Acc1], Count1);
                _ when is_list(Acc1) -> arc_rt_gc_ffi:between_calls(St1, Watch, Acc1, Kept1);
                _ -> arc_rt_gc_ffi:between_calls(St1, Watch, [], 0)
            end,
            Left1 = case Left of
                1 -> ?FEW;
                _ -> ?STRETCH
            end,
            stretch(How, St2, Way, Acc1, Count1, Kept1, Left1, Watch1);
        Ended -> Ended
    end.

-define(ON(Acc1, Kept1), go(How, St2, From, Call, Way, Acc1, Count + 1, Kept1, Left - 1)).

go(_, St, _, _, _, Acc, _, Kept, 0) -> {more, Acc, Kept, St};
go(How, St, From, Call, #way{helper = Helper} = Way, Acc, Count, Kept, Left) ->
    Step = case quiet(St, From) of
        miss when Helper =:= none -> aloud(St, From);
        miss -> or_broken(St, Helper, fun(S) -> aloud(S, From) end);
        Quiet -> Quiet
    end,
    case Step of
        {advanced, true, _, St1} -> {ended, Acc, St1};
        {advanced, false, V, St1} ->
            Args = case How of
                reduce -> [Acc, V, Count];
                _ -> [V, Count]
            end,
            try Call(St1, Args) of
                {R, St2} ->
                    case How of
                        each -> ?ON(Acc, Kept);
                        reduce -> ?ON(R, Kept);
                        map -> ?ON([R | Acc], Kept + 1);
                        filter ->
                            case arc_rt_val_ffi:to_boolean(R) of
                                true -> ?ON([V | Acc], Kept + 1);
                                false -> ?ON(Acc, Kept)
                            end;
                        flat ->
                            {Vs, St3} = flattened(St2, Way, R),
                            go(How, St3, From, Call, Way, lists:reverse(Vs, Acc), Count + 1,
                               Kept + length(Vs), Left - 1);
                        Wanted ->
                            case arc_rt_val_ffi:to_boolean(R) of
                                Wanted -> {found, V, St2};
                                _ -> ?ON(Acc, Kept)
                            end
                    end
            catch
                error:?JS_THROW(St2, Thrown) -> closed(St2, Way, Thrown)
            end
    end.

%% a throw from the function closes the iterator
closed(St, #way{rec = {?ITERATORRECORD_TAG, Iter, _}, helper = none}, Thrown) ->
    ?PROTOCOL:close_throw(St, Iter, Thrown);
closed(St, #way{rec = Rec, helper = Id}, Thrown) ->
    ?ITERATOR:close_throw_done(St, Id, Rec, Thrown).

%% and one from the iterator breaks the helper that reads it, which closes nothing
or_broken(St, Id, Step) ->
    try
        Step(St)
    catch
        error:?JS_THROW(St1, Thrown) ->
            arc_rt_store_ffi:throw(?ITERATOR:mark_done(St1, Id), Thrown)
    end.

%% all that iterating R gives, which the function of flatMap returned
flattened(St, Way, R) ->
    case ?IS_HANDLE(R) andalso arc_rt_iteration_ffi:values(St, R) of
        {plain, Vs, St1} -> {Vs, St1};
        _ ->
            try
                ?ITERATOR:flattened(St, R)
            catch
                error:?JS_THROW(St1, Thrown) -> closed(St1, Way, Thrown)
            end
    end.

%% {whether there were so many, the next Count values that Rec gives the executing helper
%% Id in front of Acc with the last first, agent}
taken(St, Id, Rec, Count, Acc) ->
    From = from(St, Rec),
    case several(St, From, Count) of
        {Enough, Vs, St1} -> {Enough, lists:reverse(Vs, Acc), St1};
        miss -> taken(St, Id, From, Count, Acc, 0, 'arc@rt@gc':watch(St))
    end.

taken(St, _, _, 0, Acc, _, _) -> {true, Acc, St};
taken(St, Id, From, Count, Acc, Kept, Watch) ->
    case pulled(St, Id, From) of
        {advanced, true, _, St1} -> {false, Acc, St1};
        {advanced, false, V, St1} ->
            Acc1 = [V | Acc],
            {Watch1, St2} = arc_rt_gc_ffi:between_calls(St1, Watch, Acc1, Kept + 1),
            taken(St2, Id, From, Count - 1, Acc1, Kept + 1, Watch1)
    end.

%% {whether there were so many, agent} after leaving out the next Count values, which
%% nothing reads
skipped(St, Id, Rec, Count) ->
    From = from(St, Rec),
    case several(St, From, Count) of
        {Enough, _, St1} -> {Enough, St1};
        miss -> skipped(St, Id, Rec, From, Count, 'arc@rt@gc':watch(St))
    end.

skipped(St, _, _, _, 0, _) -> {true, St};
skipped(St, Id, Rec, From, Count, Watch) ->
    {Done, St1} = case quiet(St, From) of
        {advanced, IsLast, _, S} -> {IsLast, S};
        miss -> or_broken(St, Id, fun(S) -> ?PROTOCOL:iterator_step_done(S, Rec) end)
    end,
    case Done of
        true -> {false, St1};
        false ->
            {Watch1, St2} = arc_rt_gc_ffi:between_calls(St1, Watch, [], 0),
            skipped(St2, Id, Rec, From, Count - 1, Watch1)
    end.

pulled(St, Id, From) ->
    case quiet(St, From) of
        miss -> or_broken(St, Id, fun(S) -> aloud(S, From) end);
        Step -> Step
    end.

%% the same at once for an iterator that gives the values of an array without holes
several(St, {engine, ?TOKEN_ARRAY_ITER_NEXT, Id, _}, Count) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYITERATOR_TAG = Tag, Of, At, ?ARRAYITER_VALUES}, _, _, _, _} = Cell
          when At >= 0, ?IS_HANDLE(Of) ->
            case arena_get(Of, Cells) of
                {?SARRAY_TAG, Items, _} ->
                    Left = max(0, ?ITEM_COUNT(Items) - At),
                    case arc_tree_array_ffi:range_list(Items, At, min(Left, Count)) of
                        {?SOME, Vs} ->
                            At1 = case Left < Count of
                                true -> -1;
                                false -> At + Count
                            end,
                            Kind = {Tag, Of, At1, ?ARRAYITER_VALUES},
                            Cell1 = setelement(?SOBJECT_KIND, Cell, Kind),
                            {Left >= Count, Vs, arc_rt_store_ffi:cell_set(St, Id, Cell1)};
                        ?NONE -> miss
                    end;
                _ -> miss
            end;
        _ -> miss
    end;
several(_, _, _) -> miss.
