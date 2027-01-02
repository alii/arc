%% what libuv reads from /proc on linux and asks sysctl for on macos
-module(spark_cli_load_ffi).
-export([now/0, priority/1, set_priority/2]).

now() ->
    case file:read_file("/proc/meminfo") of
        {ok, Memory} ->
            {load, number(field("/proc/uptime", 1)), kilobytes(Memory, "MemTotal"),
             kilobytes(Memory, "MemAvailable"),
             [number(field("/proc/loadavg", N)) || N <- [1, 2, 3]], cpus()};
        {error, enoent} -> from_sysctl()
    end.

field(File, N) ->
    {ok, Text} = file:read_file(File),
    lists:nth(N, words(Text)).

number(Text) ->
    try binary_to_float(iolist_to_binary(Text))
    catch error:badarg -> float(element(1, string:to_integer(Text)))
    end.

kilobytes(Memory, Name) ->
    case re:run(Memory, "^" ++ Name ++ ":\\s*(\\d+)", [multiline, {capture, [1], binary}]) of
        {match, [Size]} -> binary_to_integer(Size) * 1024;
        nomatch -> 0
    end.

%% the kernel counts these in hundredths of a second
cpus() ->
    {ok, Stat} = file:read_file("/proc/stat"),
    Lines = [words(Line) || <<"cpu", C, _/binary>> = Line <- lines(Stat), C =/= $\s],
    Info = case file:read_file("/proc/cpuinfo") of
               {ok, Text} -> lines(Text);
               {error, _} -> []
           end,
    Models = values(Info, <<"model name">>),
    Speeds = values(Info, <<"cpu MHz">>),
    [begin
         [User, Nice, Sys, Idle, _Wait, Irq] =
             [binary_to_integer(T) * 10 || T <- lists:sublist(Times, 6)],
         {cpu, nth(N, Models, <<"unknown">>), trunc(number(nth(N, Speeds, <<"0.0">>))),
          User, Nice, Sys, Idle, Irq}
     end || {N, [_Name | Times]} <- lists:enumerate(Lines)].

lines(Text) -> binary:split(Text, <<"\n">>, [global]).

words(Text) -> binary:split(Text, [<<" ">>, <<"\n">>], [global, trim_all]).

values(Info, Name) ->
    [arc_rt_utf8_ffi:trim_js_ws(Value) || Line <- Info, [Key, Value] <- [binary:split(Line, <<":">>)],
                           arc_rt_utf8_ffi:trim_js_ws(Key) =:= Name].

nth(N, Items, _) when N =< length(Items) -> lists:nth(N, Items);
nth(_, _, Default) -> Default.

from_sysctl() ->
    Boot = sysctl("kern.boottime"),
    Started = case re:run(Boot, "sec = (\\d+)", [{capture, [1], list}]) of
                  {match, [Seconds]} -> list_to_integer(Seconds);
                  nomatch -> os:system_time(second)
              end,
    Averages = [number(A) || A <- string:lexemes(sysctl("vm.loadavg"), "{} ")],
    Model = unicode:characters_to_binary(sysctl("machdep.cpu.brand_string")),
    %% there's no command that says how much time each has spent on what
    Cpus = lists:duplicate(whole(sysctl("hw.ncpu")), {cpu, Model, 0, 0, 0, 0, 0, 0}),
    {load, float(os:system_time(second) - Started), whole(sysctl("hw.memsize")),
     whole(sysctl("vm.page_free_count")) * whole(sysctl("hw.pagesize")), Averages, Cpus}.

sysctl(Name) ->
    case run("sysctl", ["-n", Name]) of
        {0, Text} -> Text;
        {_, _} -> ""
    end.

whole(Text) ->
    case string:to_integer(Text) of
        {error, _} -> 0;
        {Number, _} -> Number
    end.

priority(0) -> priority(list_to_integer(os:getpid()));
priority(Pid) ->
    case run("ps", ["-o", "nice=", "-p", integer_to_list(Pid)]) of
        {0, Text} -> {ok, {number, whole(string:trim(Text))}};
        {_, _} -> {error, {failure, <<"ESRCH">>}}
    end.

set_priority(0, Priority) -> set_priority(list_to_integer(os:getpid()), Priority);
set_priority(Pid, Priority) ->
    case run("renice", [integer_to_list(Priority), "-p", integer_to_list(Pid)]) of
        {0, _} -> {ok, done};
        {_, Said} ->
            Code = case {string:find(Said, "No such process"), string:find(Said, "not permitted")} of
                       {nomatch, nomatch} -> <<"EACCES">>;
                       {nomatch, _} -> <<"EPERM">>;
                       {_, _} -> <<"ESRCH">>
                   end,
            {error, {failure, Code}}
    end.

run(Name, Arguments) ->
    case os:find_executable(Name) of
        false -> {1, ""};
        Path ->
            Port = open_port({spawn_executable, Path},
                             [exit_status, stderr_to_stdout, {args, Arguments}]),
            said(Port, [])
    end.

said(Port, Text) ->
    receive
        {Port, {data, More}} -> said(Port, Text ++ More);
        {Port, {exit_status, Status}} -> {Status, string:trim(Text)}
    end.
