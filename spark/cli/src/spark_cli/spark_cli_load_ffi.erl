%% what libuv reads from /proc on linux and asks sysctl for on macos
-module(spark_cli_load_ffi).
-export([now/0, memory_limits/0, priority/1, set_priority/2]).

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
    lists:nth(N, string:lexemes(Text, " \n")).

number(Text) ->
    case string:to_float(Text) of
        {error, no_float} -> float(element(1, string:to_integer(Text)));
        {Number, _} -> Number
    end.

kilobytes(Memory, Name) ->
    case re:run(Memory, "^" ++ Name ++ ":\\s*(\\d+)", [multiline, {capture, [1], binary}]) of
        {match, [Size]} -> binary_to_integer(Size) * 1024;
        nomatch -> 0
    end.

memory_limits() ->
    {ok, {numbers, case file:read_file("/proc/meminfo") of
        {ok, Memory} ->
            Total = kilobytes(Memory, "MemTotal"),
            case limit_of_group(Total) of
                {Limit, Taken} -> [Limit, max(0, Limit - Taken), Total];
                none -> [0, kilobytes(Memory, "MemAvailable"), Total]
            end;
        {error, enoent} -> [0, free_pages(), whole(sysctl("hw.memsize"))]
    end}}.

%% what the control group of a container or service sets. One that is higher than
%% what the machine has is how a group says that it has no limit
limit_of_group(Total) ->
    Files = case file:read_file("/proc/self/cgroup") of
                {ok, Groups} -> files_of_group(Groups);
                {error, _} -> none
            end,
    case Files of
        none -> none;
        {Folders, Limits, Taken} ->
            Set = [L || File <- Limits, L <- [in_group(Folders, File)], is_integer(L), L < Total],
            case {Set, in_group(Folders, Taken)} of
                {[], _} -> none;
                {_, unknown} -> {lists:min(Set), 0};
                {_, Used} -> {lists:min(Set), Used}
            end
    end.

%% a program inside a container may be told the path that its group has outside,
%% and then finds its own at the top
files_of_group(Groups) ->
    case {re:run(Groups, "^\\d+:(?:[^:]*,)?memory(?:,[^:]*)?:(.*)$", [multiline, {capture, [1], binary}]),
          re:run(Groups, "^0::(.*)$", [multiline, {capture, [1], binary}])} of
        {{match, [Path]}, _} ->
            {[<<"/sys/fs/cgroup/memory", Path/binary, "/">>, <<"/sys/fs/cgroup/memory/">>],
             [<<"memory.limit_in_bytes">>, <<"memory.soft_limit_in_bytes">>],
             <<"memory.usage_in_bytes">>};
        {nomatch, {match, [Path]}} ->
            {[<<"/sys/fs/cgroup", Path/binary, "/">>, <<"/sys/fs/cgroup/">>],
             [<<"memory.max">>, <<"memory.high">>], <<"memory.current">>};
        {nomatch, nomatch} -> none
    end.

in_group([], _) -> unknown;
in_group([Folder | Others], File) ->
    case file:read_file(<<Folder/binary, File/binary>>) of
        {ok, <<Digit, _/binary>> = Text} when Digit >= $0, Digit =< $9 ->
            binary_to_integer(string:trim(Text));
        {ok, _} -> unknown;
        {error, enoent} -> in_group(Others, File);
        {error, _} -> unknown
    end.

%% the kernel counts these in hundredths of a second
cpus() ->
    {ok, Stat} = file:read_file("/proc/stat"),
    Lines = [string:lexemes(Line, " ") || <<"cpu", C, _/binary>> = Line <- lines(Stat), C =/= $\s],
    Info = case file:read_file("/proc/cpuinfo") of
               {ok, Text} -> lines(Text);
               {error, _} -> []
           end,
    Models = values(Info, <<"model name">>),
    Speeds = values(Info, <<"cpu MHz">>),
    [begin
         [User, Nice, Sys, Idle, _Wait, Irq] =
             [binary_to_integer(T) * 10 || T <- lists:sublist(Times, 6)],
         {cpu, nth(N, Models, <<"unknown">>), trunc(number(nth(N, Speeds, <<"0">>))),
          User, Nice, Sys, Idle, Irq}
     end || {N, [_Name | Times]} <- lists:enumerate(Lines)].

lines(Text) -> binary:split(Text, <<"\n">>, [global]).

values(Info, Name) ->
    [string:trim(Value) || Line <- Info, [Key, Value] <- [binary:split(Line, <<":">>)],
                           string:trim(Key) =:= Name].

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
     free_pages(), Averages, Cpus}.

free_pages() -> whole(sysctl("vm.page_free_count")) * whole(sysctl("hw.pagesize")).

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
