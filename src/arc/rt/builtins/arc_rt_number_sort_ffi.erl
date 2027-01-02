%% sorts packed numbers a run at a time, so that only few of them are on the heap at
%% once. The sorted runs are then cut at the same few values, and what lies between
%% two cuts is merged
-module(arc_rt_number_sort_ffi).
-export([sort/2, in_order/2]).

-define(MIN_RUN, 4096).
-define(MAX_RUNS, 32).
%% fewer runs are less work to merge
-define(LONG_RUNS, 16).
-define(NUMBERS, {num_kind, float64_kind}).
-define(PART, 65536).
%% integers are below this, and what is from here on is a float
-define(FLOATS_FROM, 9007199254740992).
-define(IS_EXACT(V), (is_integer(V) andalso abs(V) < ?FLOATS_FROM orelse is_float(V) andalso V =/= -0.0)).
%% a whole one is kept as an integer, as they take less memory
-define(NUMBER(V), (case abs(V) < ?FLOATS_FROM andalso trunc(V) of
                        N when N == V -> N;
                        _ -> V
                    end)).

%% the elements of a typed array in the order of §23.2.4.7: nan last, -0 before 0
sort(Kind, Bin) ->
    Size = element_size(Kind),
    Count = byte_size(Bin) div Size,
    PerRun = max(?MIN_RUN, Count div ?MAX_RUNS + 1),
    {Runs, Apart} = runs(Kind, Bin, PerRun * Size, [], {0, 0, 0, 0}),
    Sorted = case Runs of
        [Run] -> Run;
        _ -> merged(Kind, Size, PerRun * Size, Runs)
    end,
    arc_bytes_ffi:kept(with_apart(Kind, Apart, Sorted)).

%% the numbers of a tree array from the lowest up, or for -1 from the highest down. False
%% when something else or a -0 is among them
in_order(Items, Sign) ->
    Count = arc_tree_array_ffi:size(Items),
    PerRun = Count div ?LONG_RUNS + 1,
    case runs_of(Items, 0, Count, PerRun, []) of
        false -> false;
        Runs ->
            arc_tree_array_ffi:from_parts(
                fun(Bin) -> next_part(Bin, Sign) end,
                merged(?NUMBERS, 8, PerRun * 8, Runs))
    end.

runs_of(_, Count, Count, _, Runs) -> Runs;
runs_of(Items, From, Count, PerRun, Runs) ->
    N = min(PerRun, Count - From),
    maybe
        {some, Numbers} ?= arc_tree_array_ffi:range_list(Items, From, N),
        true ?= are_exact(Numbers),
        Run = encoded(?NUMBERS, lists:sort(Numbers), <<>>),
        runs_of(Items, From + N, Count, PerRun, [Run | Runs])
    else
        _ -> false
    end.

%% whether the numbers stay what they are as floats
are_exact([A, B, C, D | Vs]) when ?IS_EXACT(A), ?IS_EXACT(B), ?IS_EXACT(C), ?IS_EXACT(D) ->
    are_exact(Vs);
are_exact([V | Vs]) when ?IS_EXACT(V) -> are_exact(Vs);
are_exact(Rest) -> Rest =:= [].

next_part(<<>>, _) -> done;
next_part(Bin, 1) ->
    {Part, Rest} = split_binary(Bin, min(?PART, byte_size(Bin))),
    {numbers(Part), Rest};
next_part(Bin, -1) ->
    {Rest, Part} = split_binary(Bin, max(0, byte_size(Bin) - ?PART)),
    {lists:reverse(numbers(Part)), Rest}.

numbers(<<A:64/little-float, B:64/little-float, C:64/little-float, D:64/little-float, R/binary>>) ->
    [?NUMBER(A), ?NUMBER(B), ?NUMBER(C), ?NUMBER(D) | numbers(R)];
numbers(<<V:64/little-float, R/binary>>) -> [?NUMBER(V) | numbers(R)];
numbers(<<>>) -> [].

element_size({_, Kind}) ->
    case Kind of
        _ when Kind =:= float64_kind; Kind =:= big_int64_kind; Kind =:= big_uint64_kind -> 8;
        _ when Kind =:= float32_kind; Kind =:= int32_kind; Kind =:= uint32_kind -> 4;
        _ when Kind =:= float16_kind; Kind =:= int16_kind; Kind =:= uint16_kind -> 2;
        _ -> 1
    end.

runs(Kind, Bin, Bytes, Runs, Apart) ->
    case Bin of
        <<Part:Bytes/binary, Rest/binary>> when Rest =/= <<>> ->
            {Run, Apart1} = run(Kind, Part, Apart),
            runs(Kind, Rest, Bytes, [Run | Runs], Apart1);
        _ ->
            {Run, Apart1} = run(Kind, Bin, Apart),
            {[Run | Runs], Apart1}
    end.

run({_, Float} = Kind, Bin, Apart)
  when Float =:= float64_kind; Float =:= float32_kind; Float =:= float16_kind ->
    {Numbers, Apart1} = finite(decoded(Kind, Bin), [], Apart),
    {encoded(Kind, lists:sort(Numbers), <<>>), Apart1};
run(Kind, Bin, Apart) -> {encoded(Kind, lists:sort(decoded(Kind, Bin)), <<>>), Apart}.

decoded(Kind, Bin) -> arc_rt_typed_elements_ffi:decode(Kind, Bin, []).
encoded(Kind, Numbers, Acc) -> arc_rt_typed_elements_ffi:encode_numbers(Kind, Numbers, Acc).

%% the vm has no order for what it takes for equal or has no number for, so those are
%% only counted: {-infinities, -0s, infinities, nans}
finite([V | Vs], Acc, Apart) when is_float(V), V /= 0.0 -> finite(Vs, [V | Acc], Apart);
finite([V | Vs], Acc, {Lowest, Zeros, Highest, Nans} = Apart) ->
    case V of
        js_neg_inf -> finite(Vs, Acc, {Lowest + 1, Zeros, Highest, Nans});
        js_inf -> finite(Vs, Acc, {Lowest, Zeros, Highest + 1, Nans});
        js_nan -> finite(Vs, Acc, {Lowest, Zeros, Highest, Nans + 1});
        _ ->
            case <<V/float>> of
                <<1:1, _:63>> -> finite(Vs, Acc, {Lowest, Zeros + 1, Highest, Nans});
                _ -> finite(Vs, [V | Acc], Apart)
            end
    end;
finite([], Acc, Apart) -> {Acc, Apart}.

with_apart(_, {0, 0, 0, 0}, Sorted) -> Sorted;
with_apart(Kind, {Lowest, Zeros, Highest, Nans}, Sorted) ->
    Size = element_size(Kind),
    {Below, Above} = case Zeros of
        0 -> {<<>>, Sorted};
        _ -> split_binary(Sorted, Size * first(Kind, Size, Sorted, 0.0, false))
    end,
    Times = fun(N, V) -> arc_rt_utf8_ffi:repeat(encoded(Kind, [V], <<>>), N) end,
    iolist_to_binary([Times(Lowest, js_neg_inf), Below, Times(Zeros, -0.0), Above,
                      Times(Highest, js_inf), Times(Nans, js_nan)]).

%% Every run has Bytes bytes at most
merged(Kind, Size, Bytes, Runs) ->
    Step = max(Size, Bytes div length(Runs) div Size * Size),
    Sample = lists:sort(lists:append([sample(Kind, Run, Size, Step) || Run <- Runs])),
    merge(Kind, Size, cuts(Sample, length(Runs)), Runs, <<>>).

sample(Kind, Run, Size, Step) ->
    case Run of
        <<V:Size/binary, _/binary>> ->
            Rest = binary:part(Run, min(Step, byte_size(Run)), max(byte_size(Run) - Step, 0)),
            decoded(Kind, V) ++ sample(Kind, Rest, Size, Step);
        <<>> -> []
    end.

%% one of every N, each with whether it came up again
cuts(Sample, N) ->
    case length(Sample) =< N of
        true -> [];
        false ->
            [V | Rest] = lists:nthtail(N, Sample),
            cut(V, cuts([V | Rest], N))
    end.

cut(V, [{Next, _} | Cuts]) when V == Next -> [{V, true} | Cuts];
cut(V, Cuts) -> [{V, false} | Cuts].

%% what is below the next cut comes out first. Equal numbers that are too many to be
%% between two cuts need no merging
merge(Kind, Size, [{Cut, Often} | Cuts], Runs, Acc) ->
    {Below, Above} = divide(Kind, Size, Runs, Cut, false),
    Acc1 = merge_parts(Kind, Below, Acc),
    case Often of
        false -> merge(Kind, Size, Cuts, Above, Acc1);
        true ->
            {Equal, Above1} = divide(Kind, Size, Above, Cut, true),
            merge(Kind, Size, Cuts, Above1, append(Equal, Acc1))
    end;
merge(Kind, _, [], Runs, Acc) -> merge_parts(Kind, Runs, Acc).

divide(Kind, Size, Runs, Cut, Through) ->
    lists:unzip([split_binary(Run, Size * first(Kind, Size, Run, Cut, Through))
                 || Run <- Runs, Run =/= <<>>]).

append([Bin | Bins], Acc) -> append(Bins, <<Acc/binary, Bin/binary>>);
append([], Acc) -> Acc.

merge_parts(Kind, Parts, Acc) ->
    case [decoded(Kind, Part) || Part <- Parts, Part =/= <<>>] of
        [] -> Acc;
        Lists -> encoded(Kind, merge_lists(Lists), Acc)
    end.

merge_lists([L]) -> L;
merge_lists(Lists) -> merge_lists(merge_pairs(Lists)).

merge_pairs([A, B | Lists]) -> [lists:merge(A, B) | merge_pairs(Lists)];
merge_pairs(Lists) -> Lists.

%% how many of a run are less than V, or no more than V when Through
first(Kind, Size, Run, V, Through) ->
    first(Kind, Size, Run, V, Through, 0, byte_size(Run) div Size).

first(_, _, _, _, _, Count, Count) -> Count;
first(Kind, Size, Run, V, Through, Low, High) ->
    Mid = (Low + High) div 2,
    [At] = decoded(Kind, binary:part(Run, Mid * Size, Size)),
    case At < V orelse (Through andalso At == V) of
        true -> first(Kind, Size, Run, V, Through, Mid + 1, High);
        false -> first(Kind, Size, Run, V, Through, Low, Mid)
    end.
