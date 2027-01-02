-module(spark_cli_watch_ffi).
-export([start/2, next/2]).

-include_lib("kernel/include/file.hrl").

%% Each watched path has a process that looks at it over and over, and says what
%% inotify would say of the difference. What came and went between two looks is
%% missed.

%% milliseconds between two looks, and how many times longer than the looking
%% itself all the waiting is at least
-define(PAUSE, 50).
-define(REST, 10).
%% erlang's times are whole seconds, so what changes again within one may only
%% show in the file's content. That's compared up to this size
-define(SMALL, 65536).

%% `id` tells one file from another by the same name
-record(seen, {id, state, content = unknown}).

start({handles, _, Table} = Handles, Path) ->
    case look(Path, #{}) of
        {error, Reason} ->
            {error, {failure, string:uppercase(atom_to_binary(Reason))}};
        Look ->
            Watcher = spark_cli_handles_ffi:start_kept(Handles, fun() ->
                ets:update_counter(Table, watchers, 1, {watchers, 0}),
                pause(Table, 0),
                watch(Table, Path, Look, []),
                ets:update_counter(Table, watchers, -1)
            end),
            {ok, {number, spark_cli_handles_ffi:add(Handles, {watch, Watcher})}}
    end.

next(Handles, Fd) ->
    case spark_cli_handles_ffi:find(Handles, Fd) of
        {watch, Watcher} ->
            case spark_cli_handles_ffi:ask(Watcher, {next}) of
                gone -> {error, {failure, <<"ECANCELED">>}};
                Changes -> {ok, {changes, Changes}}
            end;
        _ -> {error, {failure, <<"EBADF">>}}
    end.

watch(Table, Path, Look, Changes) ->
    receive
        {finish, _, _} -> ok;
        {next, From, Ref} when Changes =/= [] ->
            From ! {Ref, Changes},
            watch(Table, Path, Look, []);
        look ->
            Start = erlang:monotonic_time(microsecond),
            {New, Look1} = compare(Path, Look, look(Path, Look)),
            case Look1 of
                gone -> ok;
                _ -> pause(Table, erlang:monotonic_time(microsecond) - Start)
            end,
            watch(Table, Path, Look1, Changes ++ New)
    end.

%% the more there are to look at, the longer each waits
pause(Table, Took) ->
    Watchers = ets:lookup_element(Table, watchers, 2),
    erlang:send_after(max(?PAUSE, ?REST * Watchers * Took div 1000), self(), look).

%% the file at a path, or the files in the directory there
look(Path, Before) ->
    Now = os:system_time(second),
    case file:read_file_info(Path, [raw, {time, posix}]) of
        {ok, #file_info{type = directory, inode = Inode}} ->
            Files = case Before of
                {directory, _, Files0} -> Files0;
                _ -> #{}
            end,
            case file:list_dir_all(Path) of
                {ok, Names} -> {directory, Inode, files(Path, Names, Files, Now)};
                {error, _} = Error -> Error
            end;
        {ok, Info} ->
            Seen = case Before of
                {file, Seen0} -> Seen0;
                _ -> none
            end,
            {file, seen(Path, Info, Seen, Now)};
        {error, _} = Error -> Error
    end.

files(Path, Names, Before, Now) ->
    lists:foldl(fun(Name, Files) ->
        Text = spark_cli_ffi:text(Name),
        File = filename:join(Path, Text),
        case file:read_link_info(File, [raw, {time, posix}]) of
            {ok, Info} ->
                Files#{Text => seen(File, Info, maps:get(Text, Before, none), Now)};
            {error, _} -> Files
        end
    end, #{}, Names).

seen(Path, #file_info{type = regular} = Info, Before, Now) ->
    #file_info{inode = Inode, major_device = Device, mode = Mode, uid = Uid, gid = Gid,
               links = Links, size = Size, mtime = Changed, ctime = Touched} = Info,
    IsNew = Touched >= Now - 1,
    WasNew = is_record(Before, seen) andalso is_integer(Before#seen.content),
    Content = case (IsNew orelse WasNew) andalso Size =< ?SMALL andalso
                   file:read_file(Path, [raw]) of
        {ok, Bytes} when IsNew -> erlang:crc32(Bytes);
        {ok, Bytes} -> {last, erlang:crc32(Bytes)};
        _ -> unknown
    end,
    #seen{id = {Device, Inode}, state = {Mode, Uid, Gid, Links, Size, Changed, Touched},
          content = Content};
%% what's in a directory doesn't count as a change to it
seen(_, #file_info{inode = Inode, major_device = Device, mode = Mode, uid = Uid, gid = Gid}, _, _) ->
    #seen{id = {Device, Inode}, state = {Mode, Uid, Gid}}.

%% the changes, and the look to compare the next one with. Like inotify, it has
%% two notes on a watched path that's gone, and nothing more to say after that
compare(Path, {file, Old}, {file, New}) when Old#seen.id =:= New#seen.id ->
    {[{changed, name(Path)} || differs(Old, New)], {file, New}};
compare(Path, {file, _}, _) ->
    Name = name(Path),
    {[{changed, Name}, {renamed, Name}, {renamed, Name}], gone};
compare(_, {directory, Inode, Old}, {directory, Inode, New} = Look) ->
    Gone = [Name || Name <- names(Old), not is_map_key(Name, New)],
    Moved = #{(maps:get(Name, Old))#seen.id => moved || Name <- Gone},
    News = lists:flatmap(fun(Name) -> news(Name, Old, New, Moved) end, names(New)),
    {[{renamed, Name} || Name <- Gone] ++ News, Look};
compare(Path, {directory, _, Old}, _) ->
    Name = name(Path),
    {[{renamed, File} || File <- names(Old)] ++ [{renamed, Name}, {renamed, Name}], gone}.

news(Name, Old, New, Moved) ->
    Seen = maps:get(Name, New),
    IsWritten = has_content(Seen) andalso not is_map_key(Seen#seen.id, Moved),
    case Old of
        #{Name := Before} when Before#seen.id =:= Seen#seen.id ->
            [{changed, Name} || differs(Before, Seen)];
        #{Name := _} -> [{renamed, Name}];
        _ -> [{renamed, Name} | [{changed, Name} || IsWritten]]
    end.

names(Files) -> lists:sort(maps:keys(Files)).

name(Path) -> filename:basename(Path).

differs(#seen{state = State, content = Old}, #seen{state = State, content = New}) ->
    is_integer(Old) andalso New =/= unknown andalso Old =/= New andalso {last, Old} =/= New;
differs(_, _) -> true.

has_content(#seen{state = {_, _, _, _, Size, _, _}}) -> Size > 0;
has_content(_) -> false.
