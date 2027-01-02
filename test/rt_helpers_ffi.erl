-module(rt_helpers_ffi).
-export([record/1, recorded/0, counter_state_machine/0, reductions/1,
         improper_list/1, in_another_process/1, least_binary_room/0, binary_room/0, held_in_binaries/0,
         old_garbage/0, collect/0, collect_small/0,
         heap_words/0, with_a_message_waiting/1]).

record(Term) ->
    self() ! {rt_test_record, Term},
    nil.

recorded() ->
    receive
        {rt_test_record, T} -> [T | recorded()]
    after 0 -> []
    end.

counter_state_machine() ->
    fun(St, 0, _Sent, {A, _, _} = Loc) -> {{yield, A, 1, Loc}, St};
       (St, 1, _Sent, {_, B, _} = Loc) -> {{yield, B, 2, Loc}, St};
       (St, 2, _Sent, {_, _, Done}) -> {{return, Done}, St}
    end.

%% what Run costs, as the vm counts it whatever the machine
reductions(Run) ->
    {reductions, Before} = process_info(self(), reductions),
    Run(),
    {reductions, After} = process_info(self(), reductions),
    After - Before.

improper_list(Head) -> [Head | <<"tail">>].

in_another_process(Work) ->
    {Pid, Monitor} = spawn_monitor(fun() -> exit({done, Work()}) end),
    receive
        {'DOWN', Monitor, process, Pid, {done, Result}} -> Result;
        {'DOWN', Monitor, process, Pid, Reason} -> exit(Reason)
    end.

%% in bytes
held_in_binaries() ->
    {binary, Held} = process_info(self(), binary),
    lists:sum([Size || {_, Size, _} <- Held]).

%% in words
least_binary_room() ->
    {garbage_collection, Flags} = process_info(self(), garbage_collection),
    proplists:get_value(min_bin_vheap_size, Flags).

collect() ->
    true = erlang:garbage_collect(),
    nil.

collect_small() ->
    true = erlang:garbage_collect(self(), [{type, minor}]),
    nil.

%% the old ones may have room already, and then the least isn't raised
binary_room() ->
    {_, Info} = process_info(self(), garbage_collection_info),
    max(least_binary_room(), proplists:get_value(bin_old_vheap_block_size, Info)).

%% leaves binaries that nothing holds any more, but that only a full collection
%% would find
old_garbage() ->
    put(held, [binary:copy(<<0>>, 10000) || _ <- lists:seq(1, 30)]),
    [erlang:garbage_collect(self(), [{type, minor}]) || _ <- [1, 2, 3]],
    erase(held),
    nil.

heap_words() ->
    {total_heap_size, Words} = process_info(self(), total_heap_size),
    Words.

with_a_message_waiting(Work) ->
    self() ! waiting,
    Result = Work(),
    receive waiting -> Result end.
