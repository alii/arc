%% worker catches and ships its crash so caller re-raises same class
-module(arc_compile_task_ffi).
-export([run/3]).

-define(COMPILE_TASK_THRESHOLD, 262144).         %% bytes
-define(COMPILE_HEAP_MAX_WORDS, 134217728).      %% ~1GB

run(SourceBytes, _, Task) when SourceBytes < ?COMPILE_TASK_THRESHOLD ->
    Task();
run(SourceBytes, WordsPerByte, Task) ->
    Heap = min(trunc(SourceBytes * WordsPerByte), ?COMPILE_HEAP_MAX_WORDS),
    Self = self(),
    Ref = make_ref(),
    {Pid, MRef} = spawn_opt(
        fun() ->
            make_room_for_text(),
            watch_caller(Self, self()),
            Reply = try {ok, Task()}
                    catch Class:Reason:Stack -> {raise, Class, Reason, Stack}
                    end,
            Self ! {Ref, Reply}
        end,
        [monitor, {min_heap_size, Heap}]),
    receive
        {Ref, {ok, Result}} ->
            erlang:demonitor(MRef, [flush]),
            Result;
        {Ref, {raise, Class, Reason, Stack}} ->
            erlang:demonitor(MRef, [flush]),
            erlang:raise(Class, Reason, Stack);
        {'DOWN', MRef, process, Pid, Reason} ->
            erlang:exit(Reason)
    end.

%% The text that the code comes from lies outside the heap, all of it even for one
%% function. Without room for it there, every other collection would be a full one
make_room_for_text() ->
    try
        {_, Info} = process_info(self(), garbage_collection_info),
        {_, Held} = lists:keyfind(bin_vheap_size, 1, Info),
        process_flag(min_bin_vheap_size, max(46422, 3 * Held))
    catch
        %% not something atomvm has
        error:badarg -> ok
    end.

%% kills worker if caller dies mid-compile
watch_caller(Caller, Worker) ->
    spawn(fun() ->
        CallerRef = erlang:monitor(process, Caller),
        WorkerRef = erlang:monitor(process, Worker),
        receive
            {'DOWN', CallerRef, process, Caller, _} -> erlang:exit(Worker, kill);
            {'DOWN', WorkerRef, process, Worker, _} -> ok
        end
    end),
    ok.
