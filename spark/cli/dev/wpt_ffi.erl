-module(wpt_ffi).
-export([serve/1, run_node/4]).

-define(HOST, "web-platform.test").
-define(PORT, 8000).
-define(CERTIFICATES, "tools/certs/cacert.pem").

%% starts the tests' own server, which ends with this program. Its hosts only
%% exist in here, so the machine's hosts file doesn't need them
serve(Folder) ->
    add_hosts(),
    ok = public_key:cacerts_load(filename:join(Folder, ?CERTIFICATES)),
    case running() of
        true -> {ok, nil};
        false -> start(Folder)
    end.

add_hosts() ->
    Subs = ["", "www.", "www1.", "www2.", "www.www.", "www1.www.", "www2.www.",
            "www.www1.", "www1.www1.", "www2.www1.", "www.www2.", "www1.www2.",
            "www2.www2.", "xn--lve-6lad.", "xn--n8j6ds53lwwkrqhv28a."],
    Names = [Sub ++ Host || Sub <- Subs, Host <- [?HOST, "not-" ++ ?HOST]],
    inet_db:add_host({127, 0, 0, 1}, Names),
    inet_db:set_lookup([file, native]).

start(Folder) ->
    %% it ends once its input does, which is when this program is over
    Script = "config=$(mktemp); log=$(mktemp); "
        "echo '{\"server_host\": \"127.0.0.1\", \"check_subdomains\": false}' > $config; "
        "setsid python3 wpt serve --no-h2 --config $config > $log 2>&1 & "
        "read -r _; kill -- -$!",
    Port = open_port({spawn_executable, "/bin/sh"},
                     [{args, ["-c", Script]}, {cd, Folder}, binary]),
    wait(Port, 100).

wait(_Port, 0) -> {error, <<"the tests' server didn't start">>};
wait(Port, Tries) ->
    case running() of
        true -> {ok, nil};
        false -> timer:sleep(200), wait(Port, Tries - 1)
    end.

running() ->
    case gen_tcp:connect({127, 0, 0, 1}, ?PORT, []) of
        {ok, Socket} -> gen_tcp:close(Socket), true;
        {error, _} -> false
    end.

%% runs a page in node to its end and gives all that it prints
run_node(File, Args, Folder, Timeout) ->
    Certificates = binary_to_list(filename:join(Folder, ?CERTIFICATES)),
    Port = open_port({spawn_executable, File},
                     [{args, Args}, {env, [{"NODE_EXTRA_CA_CERTS", Certificates}]},
                      binary, exit_status, stderr_to_stdout]),
    {os_pid, Pid} = erlang:port_info(Port, os_pid),
    End = erlang:monotonic_time(millisecond) + Timeout,
    collect(Port, Pid, End, []).

collect(Port, Pid, End, Output) ->
    receive
        {Port, {data, Data}} -> collect(Port, Pid, End, [Output, Data]);
        {Port, {exit_status, _}} -> {{ok, nil}, iolist_to_binary(Output)}
    after max(End - erlang:monotonic_time(millisecond), 0) ->
        os:cmd("kill -9 " ++ integer_to_list(Pid)),
        {{error, <<"took too long">>}, iolist_to_binary(Output)}
    end.
