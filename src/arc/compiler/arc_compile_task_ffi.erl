%% worker catches and ships its crash so caller re-raises same class
-module(arc_compile_task_ffi).
-export([run/3, after_full_collection/0, between_steps/0]).

-define(COMPILE_TASK_THRESHOLD, 262144).         %% bytes
-define(LARGE_YOUNG_WORDS, 1000000).
-define(COMPILE_HEAP_MAX_WORDS, 134217728).      %% ~1GB
-define(OWN_PROCESS, '$arc_compile_task').

run(SourceBytes, _, Task) when SourceBytes < ?COMPILE_TASK_THRESHOLD ->
    Task();
run(SourceBytes, WordsPerByte, Task) ->
    Heap = min(trunc(SourceBytes * WordsPerByte), ?COMPILE_HEAP_MAX_WORDS),
    Self = self(),
    Ref = make_ref(),
    {Pid, MRef} = spawn_opt(
        fun() ->
            put(?OWN_PROCESS, true),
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

%% A full collection leaves what is alive in a block that had to have room for all there
%% was. Left alone, that fills up with garbage, and next comes a block for what is old
%% that is larger still, which is when the process is biggest. A small collection right
%% away moves the little that is alive out and lets go of the rest
after_full_collection() ->
    case process_info(self(), heap_size) of
        {_, Young} when Young >= ?LARGE_YOUNG_WORDS ->
            case process_info(self(), total_heap_size) of
                %% there is nothing old, so no small one has come since
                {_, Young} -> collect([{type, minor}]);
                _ -> nil
            end;
        _ -> nil
    end.

%% Once a program is read, little of what reading it made is wanted. What a shorter one
%% made is little next to what the engine has, which is alive and would be copied too
between_steps() ->
    case get(?OWN_PROCESS) =:= true andalso process_info(self(), total_heap_size) of
        {_, Total} when Total >= 3 * ?LARGE_YOUNG_WORDS ->
            collect([{type, major}]),
            after_full_collection();
        _ -> nil
    end.

collect(How) ->
    try erlang:garbage_collect(self(), How) of
        _ -> nil
    catch
        %% not something atomvm has
        error:undef -> nil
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
