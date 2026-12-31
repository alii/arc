-module(spark_cli_terminal_ffi).
-export([kind/1, size/1, set_raw/2, restore/0]).

-include_lib("kernel/include/file.hrl").

kind(Fd) ->
    case prim_tty:isatty(element(Fd + 1, {stdin, stdout, stderr})) of
        true -> <<"TTY">>;
        false ->
            case file:read_file_info("/dev/fd/" ++ integer_to_list(Fd), [raw]) of
                {ok, #file_info{type = other}} -> <<"PIPE">>;
                {ok, _} -> <<"FILE">>;
                %% a socket can't be opened by its name
                {error, enxio} -> <<"PIPE">>;
                {error, _} -> <<"UNKNOWN">>
            end;
        ebadf -> <<"UNKNOWN">>
    end.

size(Fd) ->
    case stty(Fd, "size") of
        {ok, Text} ->
            [Rows, Columns] = string:lexemes(Text, " "),
            {ok, {numbers, [list_to_integer(Columns), list_to_integer(Rows)]}};
        error -> {error, {failure, <<"ENOTTY">>}}
    end.

set_raw(Fd, true) ->
    case {persistent_term:get(?MODULE, none), stty(Fd, "-g")} of
        {none, {ok, Before}} -> persistent_term:put(?MODULE, {Fd, Before});
        _ -> ok
    end,
    %% what libuv sets
    set(Fd, "-brkint -icrnl -inpck -istrip -ixon onlcr cs8 "
            "-echo -icanon -iexten -isig min 1 time 0");
set_raw(_, false) ->
    case persistent_term:get(?MODULE, none) of
        none -> {ok, done};
        {Fd, Before} -> set(Fd, Before)
    end.

restore() ->
    _ = set_raw(0, false),
    nil.

set(Fd, Settings) ->
    case stty(Fd, Settings) of
        {ok, _} -> {ok, done};
        error -> {error, {failure, <<"ENOTTY">>}}
    end.

%% erlang has no call for any of these. Its children have no terminal of their
%% own, so they open ours by name
stty(Fd, What) ->
    Command = "T=/proc/$0/fd/$1; [ -e $T ] || T=/dev/$(ps -o tty= -p $0); exec stty $2 < $T",
    Port = open_port({spawn_executable, "/bin/sh"},
                     [exit_status, stderr_to_stdout,
                      {args, ["-c", Command, os:getpid(), integer_to_list(Fd), What]}]),
    said(Port, []).

said(Port, Text) ->
    receive
        {Port, {data, More}} -> said(Port, Text ++ More);
        {Port, {exit_status, 0}} -> {ok, string:trim(Text)};
        {Port, {exit_status, _}} -> error
    end.
