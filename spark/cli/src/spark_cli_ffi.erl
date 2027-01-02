-module(spark_cli_ffi).
-export([roomy_binaries/0]).
-export([start_output/0, write/2, stop/1, kill/2, cpu_time/0, memory/0, clock/0, now_ms/0]).
-export([env/0, cwd/0, platform/0, arch/0, pid/0, ppid/0, umask/0, exec_path/0]).
-export([openssl_version/0, user/0, certificates/0]).
-export([kept_for/4, in_a_process_of_its_own/1, text/1, code_name/1]).
-export([worth_tidying/0, tidied/1]).
-export([os_release/0, os_version/0, machine/0, hostname/0,
         homedir/0, tmpdir/0, little_endian/0, parallelism/0]).

-include_lib("kernel/include/file.hrl").

%% bytes go out through ports of our own, since erlang's own standard output
%% takes text and may lose the end of it when the program halts
start_output() ->
    %% without erlang's terminal, one of its own functions that prints would wait
    %% for good
    group_leader(whereis(standard_error), self()),
    Self = self(),
    Ready = make_ref(),
    spawn(fun() ->
        %% one of them can close without the other
        process_flag(trap_exit, true),
        Ports = {open_port({fd, 1, 1}, [out, binary]), open_port({fd, 2, 2}, [out, binary])},
        persistent_term:put({?MODULE, output}, Ports),
        Self ! Ready,
        receive never -> ok end
    end),
    receive Ready -> nil end.

write(Stream, Data) ->
    {Out, Err} = persistent_term:get({?MODULE, output}),
    Port = case Stream of stdout -> Out; stderr -> Err end,
    try port_command(Port, Data) of
        true -> {ok, done}
    catch
        error:badarg -> {error, {failure, <<"EPIPE">>}}
    end.

stop(Code) -> erlang:halt(Code, [{flush, true}]).

kill(Pid, Signal) ->
    Args = ["-c", "kill -" ++ integer_to_list(Signal) ++ " \"$0\"", integer_to_list(Pid)],
    Port = open_port({spawn_executable, "/bin/sh"},
                     [binary, exit_status, stderr_to_stdout, {args, Args}]),
    killed(Port, <<>>).

killed(Port, Out) ->
    receive
        {Port, {data, More}} -> killed(Port, <<Out/binary, More/binary>>);
        {Port, {exit_status, 0}} -> {ok, done};
        {Port, {exit_status, _}} ->
            Code = case re:run(Out, "permitted") of
                nomatch -> case re:run(Out, "process") of
                    nomatch -> <<"EINVAL">>;
                    _ -> <<"ESRCH">>
                end;
                _ -> <<"EPERM">>
            end,
            {error, {failure, Code}}
    end.

%% erlang doesn't split this into its own time and the system's
cpu_time() ->
    {Ms, _} = erlang:statistics(runtime),
    {ok, {numbers, [Ms * 1000, 0]}}.

memory() ->
    {ok, {numbers, [erlang:memory(total), erlang:memory(processes),
                    erlang:memory(binary)]}}.

clock() ->
    Up = erlang:monotonic_time() - erlang:system_info(start_time),
    {ok, {number, erlang:convert_time_unit(Up, native, nanosecond)}}.

now_ms() -> erlang:system_time(millisecond).

umask() ->
    case file:read_file("/proc/self/status") of
        {ok, Status} ->
            case re:run(Status, "Umask:\\s*([0-7]+)", [{capture, all_but_first, list}]) of
                {match, [Mask]} -> list_to_integer(Mask, 8);
                nomatch -> 8#022
            end;
        {error, _} -> 8#022
    end.

%% a program that an erlang vm started has a helper of that vm's for its parent,
%% so then it's the helper's
ppid() ->
    {_, Parent} = name_and_parent("self"),
    case name_and_parent(integer_to_list(Parent)) of
        {<<"erl_child_setup">>, Vm} -> Vm;
        _ -> Parent
    end.

name_and_parent(Process) ->
    case file:read_file("/proc/" ++ Process ++ "/stat") of
        {ok, Stat} ->
            [Start, After] = binary:split(Stat, <<") ">>),
            [_, Name] = binary:split(Start, <<"(">>),
            [_, Parent | _] = binary:split(After, <<" ">>, [global]),
            {Name, binary_to_integer(Parent)};
        {error, _} -> {<<>>, 1}
    end.

%% the launcher that started this program, or erlang itself without one
exec_path() ->
    case os:getenv("SPARK_EXEC_PATH") of
        false ->
            unicode:characters_to_binary(filename:join(
                [code:root_dir(), "bin", "erl"]));
        Path -> text(Path)
    end.

%% erlang gives names from the system as one number for each byte, unless it
%% was started in a utf-8 locale
text(Name) when is_binary(Name) -> Name;
text(Name) ->
    case file:native_name_encoding() of
        latin1 -> list_to_binary(Name);
        utf8 -> unicode:characters_to_binary(Name)
    end.

%% without what the launcher set for the vm alone
env() ->
    Hidden = [text(Name) || {hidden_from_programs, Names} <- init:get_arguments(), Name <- Names],
    All = lists:map(fun(Entry) ->
        case binary:split(text(Entry), <<"=">>) of
            [Name, Value] -> {Name, Value};
            [Name] -> {Name, <<>>}
        end
    end, os:getenv()),
    [Variable || {Name, _} = Variable <- All, not lists:member(Name, Hidden)].

cwd() ->
    {ok, Dir} = file:get_cwd(),
    text(Dir).

platform() ->
    case os:type() of
        {unix, darwin} -> {ok, darwin};
        {unix, linux} -> {ok, linux};
        {_, Name} -> {error, atom_to_binary(Name, utf8)}
    end.

%% ENOENT for enoent. string:uppercase loads a megabyte of unicode tables
code_name(Reason) ->
    list_to_binary([upper(C) || C <- atom_to_list(Reason)]).

upper(C) when $a =< C, C =< $z -> C - 32;
upper(C) -> C.

arch() ->
    Triple = erlang:system_info(system_architecture),
    %% string:split loads a megabyte of unicode tables
    case lists:takewhile(fun(C) -> C =/= $- end, Triple) of
        "aarch64" -> <<"arm64">>;
        "arm64" -> <<"arm64">>;
        "x86_64" -> <<"x64">>;
        "amd64" -> <<"x64">>;
        Other -> unicode:characters_to_binary(Other)
    end.

pid() -> list_to_integer(os:getpid()).

os_release() ->
    case os:version() of
        {Major, Minor, Patch} ->
            iolist_to_binary(io_lib:format("~b.~b.~b", [Major, Minor, Patch]));
        Text ->
            unicode:characters_to_binary(Text)
    end.

os_version() -> uname("-v").

machine() -> uname("-m").

uname(Flag) ->
    case os:type() of
        {unix, _} ->
            unicode:characters_to_binary(string:trim(os:cmd("uname " ++ Flag)));
        _ ->
            <<>>
    end.

hostname() ->
    {ok, Name} = inet:gethostname(),
    unicode:characters_to_binary(Name).

%% erlang can't ask who it runs as, so this uses the owner of the home
%% directory and the names the shell left in the environment
user() ->
    Home = case os:getenv("HOME") of false -> "/"; H -> H end,
    {Uid, Gid} = case file:read_file_info(Home) of
        {ok, #file_info{uid = U, gid = G}} -> {U, G};
        {error, _} -> {0, 0}
    end,
    Name = case os:getenv("USER") of false -> ""; N -> N end,
    Shell = case os:getenv("SHELL") of
        false -> none;
        S -> {some, unicode:characters_to_binary(S)}
    end,
    {user, Uid, Gid, unicode:characters_to_binary(Name), Shell}.

%% the machine's trusted roots as PEM text, or none if they can't be read
certificates() ->
    try public_key:cacerts_get() of
        Certs -> [pem(Der) || {cert, Der, _} <- Certs]
    catch
        _:_ -> []
    end.

pem(Der) ->
    Lines = lines(base64:encode(Der)),
    iolist_to_binary(["-----BEGIN CERTIFICATE-----\n", Lines,
                      "-----END CERTIFICATE-----"]).

lines(<<Line:64/binary, Rest/binary>>) -> [Line, $\n | lines(Rest)];
lines(<<>>) -> [];
lines(Last) -> [Last, $\n].

homedir() ->
    case os:getenv("HOME") of
        false -> <<"/">>;
        Home -> text(Home)
    end.

%% the first of node's temp variables that is set, else /tmp
tmpdir() ->
    Found = [V || Name <- ["TMPDIR", "TMP", "TEMP", "TEMPDIR"],
                  V <- [os:getenv(Name)], V =/= false, V =/= ""],
    Dir = case Found of
        [First | _] -> First;
        [] -> "/tmp"
    end,
    text(drop_trailing_slash(Dir)).

drop_trailing_slash(Dir) ->
    case lists:reverse(Dir) of
        [$/, Next | Rest] -> lists:reverse([Next | Rest]);
        _ -> Dir
    end.

little_endian() -> <<1:16/native>> =:= <<1:16/little>>.

parallelism() ->
    %% macos tells only how many there are
    case [N || Of <- [logical_processors_available, logical_processors],
               N <- [erlang:system_info(Of)], is_integer(N)] of
        [N | _] -> N;
        [] -> erlang:system_info(schedulers_online)
    end.

%% openssl has to be in memory to say what version it is, which takes 4 MB that
%% few programs have another use for. So what it said is kept next to spark's
%% prepared builtins, with the files it came from
openssl_version() ->
    Path = kept("openssl_version"),
    Crypto = code:lib_dir(crypto),
    try
        {ok, Bytes} = file:read_file(Path, [raw]),
        {Crypto, Files, Version} = binary_to_term(Bytes),
        Files = stamped([File || {File, _, _} <- Files]),
        Version
    catch
        error:_ ->
            Asked = ask_openssl(),
            case stamped(openssl_files()) of
                [] -> ok;
                From -> keep(Path, term_to_binary({Crypto, From, Asked}))
            end,
            Asked
    end.

ask_openssl() ->
    try crypto:info_lib() of
        [{_, _, <<"OpenSSL ", Rest/binary>>} | _] -> hd(binary:split(Rest, <<" ">>));
        [{_, _, Text} | _] -> Text
    catch
        _:_ -> <<>>
    end.

%% what of it this vm has loaded, or none where the system doesn't say
openssl_files() ->
    case file:read_file("/proc/self/maps") of
        {ok, Maps} ->
            case re:run(Maps, "/.*crypto.*", [global, {capture, first, binary}]) of
                {match, Files} -> lists:usort(lists:append(Files));
                nomatch -> []
            end;
        {error, _} -> []
    end.

stamped(Files) ->
    [{File, Size, Changed}
     || File <- Files,
        {ok, #file_info{size = Size, mtime = Changed}} <-
            [file:read_file_info(File, [raw, {time, posix}])]].

%% a file in the folder of this build
kept(Name) -> filename:join(filename:dirname(filename:dirname(code:which(?MODULE))), Name).

%% spark with its builtins set up, which each build does once for a machine and
%% keeps in its own folder. One that can't be written there is made every time,
%% and so is one that another build or erlang made or that isn't as it was
%% written. That's no guard against someone who can write to the folder, who could
%% change its modules too
kept_for(About, Prepare, Save, Load) ->
    Path = kept("prepared"),
    Build = erlang:md5([spark_cli_modules_ffi:build(), term_to_binary(About)]),
    %% that went through the name of every module
    erlang:garbage_collect(),
    %% read any other way, the whole file would stay in memory with the process that
    %% reads files for the others
    Kept = case file:read_file(Path, [raw]) of
        {ok, <<Seal:20/binary, Saved/binary>>} -> {Seal =:= seal(Build, Saved), Saved};
        _ -> none
    end,
    case Kept of
        {true, Bytes} -> Load(Bytes, Build);
        _ ->
            Prepared = Prepare(),
            New = Save(Prepared, Build),
            keep(Path, [seal(Build, New), New]),
            Prepared
    end.

in_a_process_of_its_own(Work) ->
    Self = self(),
    Done = make_ref(),
    {_, Monitor} = spawn_monitor(fun() ->
        roomy_binaries(),
        %% a message leaves what the vm shares where it is. An exit reason
        %% would copy it
        Self ! {Done, Work()}
    end),
    receive
        {Done, Result} ->
            erlang:demonitor(Monitor, [flush]),
            Result;
        {'DOWN', Monitor, process, _, Reason} -> exit(Reason)
    end.

%% a collection takes time by how much there is to go through, so there has to
%% have been about that much work
worth_tidying() ->
    [{reductions, Done}, {total_heap_size, Words}] =
        process_info(self(), [reductions, total_heap_size]),
    Before = case get({?MODULE, tidied}) of
        undefined -> 0;
        Then -> Then
    end,
    Done - Before > Words.

tidied(Collect) ->
    Result = Collect(),
    erlang:garbage_collect(),
    {reductions, Done} = process_info(self(), reductions),
    put({?MODULE, tidied}, Done),
    Result.

%% a crc for the file itself, which is large, and takes eight times less time
seal(Build, Saved) -> <<Build/binary, (erlang:crc32(Saved)):32>>.

%% other programs that start now see all of the file or none of it
keep(Path, Bytes) ->
    New = [Path, $., os:getpid()],
    case file:write_file(New, Bytes, [raw]) of
        ok -> file:rename(New, Path);
        _ -> file:delete(New)
    end.

%% script text and strings soon pass the vm's own floor of 46422 words of
%% long-lived off-heap binaries, and past it every other collection is full. This
%% much can be garbage, though, and arc asks for more when a program keeps more
roomy_binaries() ->
    erlang:process_flag(min_bin_vheap_size, 2000000),
    nil.
