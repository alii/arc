-module(node_tests_ffi).
-export([get_env/2, share/1, end_process/0, limit_heap/1]).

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
    process_flag(max_heap_size, #{size => Words, kill => true, error_logger => false}),
    nil.
