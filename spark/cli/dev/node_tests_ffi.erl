-module(node_tests_ffi).
-export([get_env/2, share/1, end_process/0, limit_heap/1, end_children/1]).

get_env(Name, Default) ->
    case os:getenv(binary_to_list(Name)) of
        false -> Default;
        Value -> unicode:characters_to_binary(Value)
    end.

%% every test starts from the same compiled engine, and sending it to each of
%% them would copy all of it
share(Value) ->
    persistent_term:put(?MODULE, Value),
    fun() -> persistent_term:get(?MODULE) end.

end_process() -> exit(normal).

limit_heap(Megabytes) ->
    Words = Megabytes * 1024 * 1024 div erlang:system_info(wordsize),
    %% long strings aren't on the heap, and inspecting a big object can make 10 GB
    %% of them
    process_flag(max_heap_size, #{
        size => Words,
        include_shared_binaries => true,
        kill => true,
        error_logger => false
    }),
    nil.

%% ends the programs that a test started and left behind. They and whatever they
%% started have the mark in their environment, and only linux shows us that. One
%% may start another while we look, so this looks until there are none
end_children(Mark) ->
    case [pid_of(Environ) || Environ <- filelib:wildcard("/proc/[0-9]*/environ"),
                             has_mark(Environ, Mark)] of
        [] -> nil;
        Pids ->
            os:cmd(lists:join($\s, ["kill -9" | Pids])),
            end_children(Mark)
    end.

pid_of(Environ) ->
    ["/", "proc", Pid, "environ"] = filename:split(Environ),
    Pid.

has_mark(Environ, Mark) ->
    case file:read_file(Environ) of
        {ok, Env} -> binary:match(Env, Mark) =/= nomatch;
        {error, _} -> false
    end.
