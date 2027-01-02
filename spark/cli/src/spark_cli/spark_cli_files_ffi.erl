-module(spark_cli_files_ffi).
-export([start/0, open/4, close/2, path/2, read/4, write/4, stat_open/2, truncate/3, sync/2]).
-export([access/2, realpath/1, stat/2, readlink/1, readdir/1, read_file/1]).
-export([mkdir/2, rmdir/1, unlink/1, rename/2, link/2, symlink/2]).
-export([set_mode/3, set_owner/4, set_times/4, stat_fs/1]).
-export([watch_interrupts/3, lend_input/1]).

-include_lib("kernel/include/file.hrl").

-define(O_ACCMODE, 8#3).
-define(O_CREAT, 8#100).
-define(O_EXCL, 8#200).
-define(O_TRUNC, 8#1000).
-define(O_APPEND, 8#2000).
-define(O_SYNC, 8#10000).
-define(O_DIRECTORY, 8#200000).
-define(O_NOFOLLOW, 8#400000).

%% standard input when it isn't a file. `held` is what came and nobody has asked
%% for yet
-record(input, {port = none, held = [], readers = [], watchers = []}).

%% only the process that opened a raw file can use it, and a program's reads
%% and writes come from many. So each open file has a process of its own, all
%% linked to the one started here, which ends with the program
start() ->
    Program = self(),
    Started = make_ref(),
    Files = spawn(fun() ->
        monitor(process, Program),
        Table = ets:new(files, [protected]),
        Program ! {Started, Table},
        serve(Table)
    end),
    receive {Started, Table} -> {files, Files, Table} end.

serve(Table) ->
    receive
        {'DOWN', _, process, _, _} -> exit(kill);
        {add, From, Ref, File} ->
            Fd = lowest(Table, 3),
            link(File),
            ets:insert(Table, {Fd, File}),
            From ! {Ref, Fd},
            serve(Table);
        {stdin, From, Ref, File} ->
            link(File),
            ets:insert(Table, {0, File}),
            From ! {Ref, ok},
            serve(Table);
        {remove, From, Ref, Fd} ->
            Found = ets:take(Table, Fd),
            From ! {Ref, Found},
            serve(Table)
    end.

lowest(Table, Fd) ->
    case ets:member(Table, Fd) of
        true -> lowest(Table, Fd + 1);
        false -> Fd
    end.

ask(Pid, Request) ->
    Ref = monitor(process, Pid),
    Pid ! erlang:insert_element(2, erlang:insert_element(2, Request, Ref), self()),
    receive
        {Ref, Answer} -> demonitor(Ref, [flush]), Answer;
        {'DOWN', Ref, _, _, _} -> gone
    end.

open({files, Files, _}, Path, Flags, Mode) ->
    case start_file(Path, Flags, Mode) of
        {ok, File} -> {ok, {number, ask(Files, {add, File})}};
        {error, Reason} -> failure(Reason)
    end.

start_file(Path, Flags, Mode) ->
    From = self(),
    Ref = make_ref(),
    File = spawn(fun() ->
        case open_file(Path, Flags, Mode) of
            {ok, Raw, Real} -> From ! {Ref, ok}, hold(Raw, Real);
            {error, Reason} -> From ! {Ref, {error, Reason}}
        end
    end),
    receive
        {Ref, ok} -> {ok, File};
        {Ref, Error} -> Error
    end.

open_file(Path, Flags, Mode) ->
    Info = case Flags band ?O_NOFOLLOW of
        0 -> file:read_file_info(Path, [raw]);
        _ -> file:read_link_info(Path, [raw])
    end,
    case Info of
        {ok, #file_info{type = symlink}} -> {error, eloop};
        {ok, _} when Flags band ?O_CREAT =/= 0, Flags band ?O_EXCL =/= 0 ->
            {error, eexist};
        {ok, #file_info{type = directory}}
                when Flags band ?O_ACCMODE =:= 0, Flags band ?O_CREAT =:= 0 ->
            opened(Path, [read, directory, binary]);
        {ok, #file_info{type = directory}} -> {error, eisdir};
        {ok, _} when Flags band ?O_DIRECTORY =/= 0 -> {error, enotdir};
        {ok, _} ->
            case opened(Path, modes(Flags)) of
                {ok, Raw, _} = Opened when Flags band ?O_TRUNC =/= 0 ->
                    _ = file:truncate(Raw),
                    Opened;
                Opened -> Opened
            end;
        {error, enoent} when Flags band ?O_CREAT =/= 0 ->
            case opened(Path, modes(Flags)) of
                {ok, _, _} = Opened ->
                    _ = file:change_mode(Path, Mode),
                    Opened;
                Error -> Error
            end;
        {error, Reason} -> {error, Reason}
    end.

opened(Path, Modes) ->
    case prim_file:open(Path, Modes) of
        {ok, Raw} -> {ok, Raw, filename:absname(Path)};
        Error -> Error
    end.

%% erlang empties a file opened with `write` alone, so that takes `read` too
modes(Flags) ->
    Access = case Flags band ?O_ACCMODE of
        0 when Flags band ?O_CREAT =/= 0 -> [read, write];
        0 -> [read];
        _ when Flags band ?O_APPEND =/= 0 -> [read, append];
        _ -> [read, write]
    end,
    Sync = case Flags band ?O_SYNC of 0 -> []; _ -> [sync] end,
    [binary, skip_type_check | Access ++ Sync].

hold(Raw, Real) ->
    receive
        {Request, From, Ref} ->
            From ! {Ref, answer(Request, none, Raw, Real)},
            case Request of close -> ok; _ -> hold(Raw, Real) end;
        {Request, From, Ref, Args} ->
            From ! {Ref, answer(Request, Args, Raw, Real)},
            hold(Raw, Real)
    end.

answer(close, _, Raw, _) -> file:close(Raw);
answer(path, _, _, Real) -> {ok, Real};
answer(info, _, Raw, _) -> file:read_file_info(Raw, [{time, posix}]);
answer(sync, _, Raw, _) -> file:sync(Raw);
answer(read, {Length, current}, Raw, _) -> file:read(Raw, Length);
answer(read, {Length, At}, Raw, _) -> file:pread(Raw, At, Length);
answer(write, {Data, current}, Raw, _) -> file:write(Raw, Data);
answer(write, {Data, At}, Raw, _) -> file:pwrite(Raw, At, Data);
answer(truncate, Length, Raw, _) ->
    {ok, Here} = file:position(Raw, cur),
    {ok, Size} = file:position(Raw, eof),
    Result = case Length > Size of
        true ->
            {ok, _} = file:position(Raw, Length - 1),
            file:write(Raw, <<0>>);
        false ->
            {ok, _} = file:position(Raw, Length),
            file:truncate(Raw)
    end,
    {ok, _} = file:position(Raw, Here),
    Result.

use({files, _, Table}, Fd, Request) ->
    case ets:lookup(Table, Fd) of
        [{_, File}] ->
            case ask(File, Request) of
                gone -> {error, ebadf};
                Answer -> Answer
            end;
        [] -> {error, ebadf}
    end.

close({files, Files, _}, Fd) ->
    case ask(Files, {remove, Fd}) of
        [{_, File}] -> done(ask(File, {close}));
        [] when Fd >= 0, Fd < 3 -> {ok, done};
        [] -> failure(ebadf)
    end.

path(Files, Fd) ->
    case use(Files, Fd, {path}) of
        {ok, Path} -> {some, unicode:characters_to_binary(Path)};
        {error, _} -> none
    end.

place(none) -> current;
place({some, At}) -> At.

%% standard input is opened on its first read, since erlang has no raw file for
%% it
read({files, Files, Table} = All, 0, Length, At) ->
    case ets:member(Table, 0) of
        true -> read_open(All, 0, Length, At);
        false ->
            case start_input() of
                {ok, File} ->
                    ok = ask(Files, {stdin, File}),
                    read_open(All, 0, Length, none);
                {error, Reason} -> failure(Reason)
            end
    end;
read(Files, Fd, Length, At) -> read_open(Files, Fd, Length, At).

start_input() ->
    case spark_cli_terminal_ffi:kind(0) of
        <<"FILE">> -> start_file("/dev/stdin", 0, 0);
        <<"UNKNOWN">> -> {error, ebadf};
        _ -> {ok, spawn(fun() -> take_input(#input{}) end)}
    end.

%% a file would wait for a pipe or a terminal to fill all of `Length`, so a port
%% reads those. It's only open while somebody wants more, since another program
%% may be given what's left, or while the program watches for Ctrl-C
take_input(Before) ->
    #input{port = Port, held = Held} = Input = settle(hand_out(Before)),
    receive
        {read, From, Ref, {Length, current}} ->
            take_input(Input#input{readers = Input#input.readers ++ [{From, Ref, Length}]});
        {read, From, Ref, _} -> From ! {Ref, {error, espipe}}, take_input(Input);
        {Port, {data, Data}} ->
            take_input(Input#input{held = Held ++ uninterrupted(Data, Input)});
        {Port, eof} ->
            port_close(Port),
            Ended = Input#input{port = none, held = Held ++ [eof]},
            %% a terminal that is gone says this over and over
            take_input(case Input#input.readers of [] -> unwatched(Ended, []); _ -> Ended end);
        {watch, From, Ref, Watcher, Tell} ->
            case spark_cli_terminal_ffi:keep_interrupts() of
                true ->
                    monitor(process, Watcher),
                    From ! {Ref, ok},
                    Watchers = [{Watcher, Tell} | Input#input.watchers],
                    take_input(Input#input{watchers = Watchers});
                false -> From ! {Ref, ok}, take_input(Input)
            end;
        {'DOWN', _, process, Watcher, _} ->
            take_input(unwatched(Input, lists:keydelete(Watcher, 1, Input#input.watchers)));
        {lend, From, Ref} ->
            Lent = settle(unwatched(Input, [])),
            From ! {Ref, ok},
            take_input(Lent);
        {close, From, Ref} -> settle(unwatched(Input#input{readers = []}, [])), From ! {Ref, ok};
        {_, From, Ref} -> From ! {Ref, {error, einval}}, take_input(Input);
        {_, From, Ref, _} -> From ! {Ref, {error, ebadf}}, take_input(Input)
    end.

hand_out(#input{readers = [{From, Ref, Length} | Readers], held = [Next | Held]} = Input) ->
    {Answer, Left} = case Next of
        eof -> {eof, Held};
        <<Some:Length/binary, Rest/binary>> when Rest =/= <<>> -> {{ok, Some}, [Rest | Held]};
        _ -> {{ok, Next}, Held}
    end,
    From ! {Ref, Answer},
    hand_out(Input#input{readers = Readers, held = Left});
hand_out(Input) -> Input.

%% opens the port or closes it
settle(#input{port = Port, held = Held, readers = Readers, watchers = Watchers} = Input) ->
    case {Port, Readers =/= [] orelse Watchers =/= []} of
        {none, true} -> Input#input{port = open_port({fd, 0, 0}, [in, eof, binary])};
        {none, false} -> Input;
        {_, true} -> Input;
        {_, false} ->
            port_close(Port),
            Input#input{port = none, held = Held ++ left_by(Port)}
    end.

%% what a port sent before it was closed
left_by(Port) ->
    receive
        {Port, {data, More}} -> [More | left_by(Port)];
        {Port, eof} -> []
    after 0 -> []
    end.

%% a terminal drops what was typed ahead of Ctrl-C
uninterrupted(Data, #input{watchers = Watchers}) ->
    Parts = case spark_cli_terminal_ffi:keeps_interrupts() of
        true -> binary:split(Data, <<3>>, [global]);
        false -> [Data]
    end,
    [Tell() || {_, Tell} <- Watchers, _ <- tl(Parts)],
    [Last || Last <- [lists:last(Parts)], Last =/= <<>>].

unwatched(#input{watchers = Before} = Input, Watchers) ->
    Before =/= [] andalso Watchers =:= [] andalso spark_cli_terminal_ffi:leave_interrupts(),
    Input#input{watchers = Watchers}.

%% Erlang can't watch for SIGINT. So while a program does, its terminal hands on
%% Ctrl-C as it is, and this looks for that
watch_interrupts({files, Files, Table}, Watcher, Tell) ->
    Reads = ets:member(Table, 0),
    case spark_cli_terminal_ffi:kind(0) of
        <<"TTY">> when Reads -> ask_input(Table, {watch, Watcher, Tell});
        <<"TTY">> ->
            {ok, File} = start_input(),
            ok = ask(Files, {stdin, File}),
            ask_input(Table, {watch, Watcher, Tell});
        _ -> nil
    end.

%% another program is about to read the terminal
lend_input({files, _, Table}) -> ask_input(Table, {lend}).

ask_input(Table, Request) ->
    case ets:lookup(Table, 0) of
        [{_, Input}] -> _ = ask(Input, Request), nil;
        [] -> nil
    end.

read_open(Files, Fd, Length, At) ->
    case use(Files, Fd, {read, {Length, place(At)}}) of
        {ok, Data} -> {ok, {bytes, Data}};
        eof -> {ok, {bytes, <<>>}};
        {error, Reason} -> failure(Reason)
    end.

write(Files, Fd, Data, At) ->
    case use(Files, Fd, {write, {Data, place(At)}}) of
        ok -> {ok, {number, byte_size(Data)}};
        {error, Reason} -> failure(Reason)
    end.

stat_open(_, Fd) when Fd >= 0, Fd < 3 ->
    stat("/dev/fd/" ++ integer_to_list(Fd), true);
stat_open(Files, Fd) ->
    case use(Files, Fd, {info}) of
        {ok, Info} -> {ok, {info, info(Info)}};
        {error, Reason} -> failure(Reason)
    end.

truncate(Files, Fd, Length) -> done(use(Files, Fd, {truncate, Length})).

sync(Files, Fd) -> done(use(Files, Fd, {sync})).

done(ok) -> {ok, done};
done({ok, _}) -> {ok, done};
done({error, Reason}) -> failure(Reason).

failure(Reason) when is_atom(Reason) ->
    {error, {failure, string:uppercase(atom_to_binary(Reason, utf8))}};
failure(_) ->
    {error, {failure, <<"EIO">>}}.

%% node's access modes: 4 read, 2 write, 1 execute, 0 exists
access(Path, Mode) ->
    case file:read_file_info(Path, [raw]) of
        {ok, Info} ->
            case allowed(Info, Mode) of
                true -> {ok, done};
                false -> failure(eacces)
            end;
        {error, Reason} -> failure(Reason)
    end.

allowed(#file_info{access = Access, mode = Bits}, Mode) ->
    (Mode band 4 =:= 0 orelse Access =:= read orelse Access =:= read_write)
        andalso
        (Mode band 2 =:= 0 orelse Access =:= write orelse Access =:= read_write)
        andalso
        (Mode band 1 =:= 0 orelse Bits band 8#111 =/= 0).

stat(Path, Follow) ->
    Read = case Follow of
        true -> fun file:read_file_info/2;
        false -> fun file:read_link_info/2
    end,
    case Read(Path, [raw, {time, posix}]) of
        {ok, Info} -> {ok, {info, info(Info)}};
        {error, Reason} -> failure(Reason)
    end.

%% erlang reports times in whole seconds and has no block counts or birth
%% time, so those are filled in: blocks from the size, birth as the change time
info(#file_info{size = Size, mode = Mode, links = Links,
                major_device = Dev, minor_device = Rdev, inode = Ino,
                uid = Uid, gid = Gid,
                atime = Atime, mtime = Mtime, ctime = Ctime}) ->
    Second = 1000000000,
    {file_info, kind(Mode), Mode band 8#7777, Size, Dev,
     Ino, Links, Uid, Gid, Rdev, 4096, (Size + 511) div 512,
     Atime * Second, Mtime * Second, Ctime * Second, Ctime * Second}.

kind(Mode) ->
    case Mode band 8#170000 of
        8#040000 -> directory;
        8#120000 -> symlink;
        8#010000 -> fifo;
        8#140000 -> socket;
        8#020000 -> char_device;
        8#060000 -> block_device;
        _ -> file
    end.

readlink(Path) ->
    case file:read_link_all(Path) of
        {ok, Target} -> {ok, {text, spark_cli_ffi:text(Target)}};
        {error, Reason} -> failure(Reason)
    end.

readdir(Path) ->
    case file:list_dir_all(Path) of
        {ok, Names} ->
            {ok, {entries, [entry(Path, Name) || Name <- Names]}};
        {error, Reason} -> failure(Reason)
    end.

entry(Dir, Name) ->
    Text = spark_cli_ffi:text(Name),
    Kind = case file:read_link_info(filename:join(Dir, Text), [raw]) of
        {ok, #file_info{mode = Mode}} -> kind(Mode);
        {error, _} -> file
    end,
    {entry, Text, Kind}.

read_file(Path) ->
    case file:read_file(Path, [raw]) of
        {ok, Bytes} -> {ok, {bytes, Bytes}};
        {error, Reason} -> failure(Reason)
    end.

mkdir(Path, Mode) ->
    case file:make_dir(Path) of
        ok -> done(file:change_mode(Path, Mode));
        {error, Reason} -> failure(Reason)
    end.

rmdir(Path) ->
    case file:del_dir(Path) of
        {error, eexist} -> failure(enotempty);
        Result -> done(Result)
    end.

unlink(Path) ->
    case file:delete(Path, [raw]) of
        {error, eperm} ->
            case file:read_link_info(Path, [raw]) of
                {ok, #file_info{type = directory}} -> failure(eisdir);
                _ -> failure(eperm)
            end;
        Result -> done(Result)
    end.

rename(From, To) -> done(file:rename(From, To)).

link(Existing, Path) -> done(file:make_link(Existing, Path)).

symlink(Target, Path) -> done(file:make_symlink(Target, Path)).

%% erlang changes files by path only, so an open one goes by the path it was
%% opened at
path_of(_, {at_path, Path, true}) -> {ok, Path};
path_of(_, {at_path, Path, false}) ->
    case file:read_link_info(Path, [raw]) of
        {ok, #file_info{type = symlink}} -> {link, Path};
        {ok, _} -> {ok, Path};
        Error -> Error
    end;
path_of(Files, {open_file, Fd}) -> use(Files, Fd, {path}).

set_mode(Files, Of, Mode) ->
    case path_of(Files, Of) of
        {ok, Path} -> done(file:change_mode(Path, Mode));
        {link, _} -> failure(enotsup);
        {error, Reason} -> failure(Reason)
    end.

set_owner(Files, Of, Uid, Gid) ->
    case path_of(Files, Of) of
        {ok, Path} -> done(file:change_owner(Path, Uid, Gid));
        {link, Path} ->
            Ids = io_lib:format("~b:~b", [Uid, Gid]),
            tool("chown", ["-h", Ids, Path], fun(_) -> {ok, done} end);
        {error, Reason} -> failure(Reason)
    end.

%% erlang sets whole seconds only and never a symlink's own times, so the rest
%% goes through touch
set_times(Files, Of, Atime, Mtime) ->
    Second = 1000000000,
    case path_of(Files, Of) of
        {ok, Path} when Atime rem Second =:= 0, Mtime rem Second =:= 0 ->
            Info = #file_info{atime = Atime div Second, mtime = Mtime div Second},
            done(file:write_file_info(Path, Info, [raw, {time, posix}]));
        {error, Reason} -> failure(Reason);
        {_, Path} ->
            case file:read_link_info(Path, [raw]) of
                {error, Reason} -> failure(Reason);
                {ok, _} ->
                    Touch = fun(Flag, Time) ->
                        tool("touch", ["-h", Flag, "-d", at(Time), Path],
                             fun(_) -> {ok, done} end)
                    end,
                    case Touch("-a", Atime) of
                        {ok, done} -> Touch("-m", Mtime);
                        Failed -> Failed
                    end
            end
    end.

at(Time) ->
    Second = 1000000000,
    Whole = floor(Time / Second),
    io_lib:format("@~b.~9..0b", [Whole, Time - Whole * Second]).

stat_fs(Path) ->
    case file:read_file_info(Path, [raw]) of
        {error, Reason} -> failure(Reason);
        {ok, _} ->
            tool("stat", ["-f", "-c", "%t %S %b %f %a %c %d", Path], fun(Out) ->
                [Type | Rest] = string:lexemes(Out, " \n"),
                {ok, {numbers, [binary_to_integer(Type, 16)
                                | [binary_to_integer(N) || N <- Rest]]}}
            end)
    end.

tool(Name, Args, Then) ->
    case os:find_executable(Name) of
        false -> failure(enosys);
        Found ->
            Port = open_port({spawn_executable, Found},
                             [binary, exit_status, stderr_to_stdout,
                              {args, [unicode:characters_to_binary(A) || A <- Args]}]),
            collect(Port, <<>>, Then)
    end.

collect(Port, Out, Then) ->
    receive
        {Port, {data, More}} -> collect(Port, <<Out/binary, More/binary>>, Then);
        {Port, {exit_status, 0}} -> Then(Out);
        {Port, {exit_status, _}} -> failure(eperm)
    end.

%% follows every symlink, one path part at a time
realpath(Path) ->
    follow(filename:split(filename:absname(Path)), [], 0).

follow(_Parts, _Done, Hops) when Hops > 40 ->
    failure(eloop);
follow([], Done, _Hops) ->
    {ok, {text, filename:join(Done)}};
follow([<<".">> | Rest], Done, Hops) ->
    follow(Rest, Done, Hops);
follow([<<"..">> | Rest], Done, Hops) ->
    follow(Rest, parent(Done), Hops);
follow([Part | Rest], Done, Hops) ->
    Here = filename:join(Done ++ [Part]),
    case file:read_link_info(Here, [raw]) of
        {ok, #file_info{type = symlink}} ->
            case file:read_link_all(Here) of
                {ok, Target} ->
                    Text = spark_cli_ffi:text(Target),
                    case filename:pathtype(Text) of
                        absolute -> follow(filename:split(Text) ++ Rest, [], Hops + 1);
                        _ -> follow(filename:split(Text) ++ Rest, Done, Hops + 1)
                    end;
                {error, Reason} -> failure(Reason)
            end;
        {ok, _Info} ->
            follow(Rest, Done ++ [Part], Hops);
        {error, Reason} -> failure(Reason)
    end.

parent([Root]) -> [Root];
parent(Done) -> lists:droplast(Done).
