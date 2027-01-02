-module(spark_cli_terminal_ffi).
-export([kind/1, size/1, set_raw/2, restore/0]).
-export([keep_interrupts/0, leave_interrupts/0, keeps_interrupts/0]).

-include_lib("kernel/include/file.hrl").

%% ends a command unless this program is in front at its terminal, or has none
-define(IF_OURS, "case $(ps -o stat= -p $0) in *+*) ;; "
        "*) case $(ps -o tty= -p $0) in *\\?*) ;; *) exit 1;; esac;; esac; ").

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

%% `before` is what stty says of the terminal as we found it, `raw` whether the
%% program wants each key as it is, and `interrupts` whether it wants Ctrl-C
known(What) -> persistent_term:get({?MODULE, What}, false).
know(What, Value) -> persistent_term:put({?MODULE, What}, Value).

set_raw(Fd, Raw) ->
    case {known(before), Raw} of
        {false, false} -> {ok, done};
        {false, true} ->
            case stty(Fd, "-g") of
                {ok, Before} -> know(before, {Fd, Before}), set_raw(Fd, Raw);
                error -> {error, {failure, <<"ENOTTY">>}}
            end;
        _ -> know(raw, Raw), settle()
    end.

restore() ->
    know(interrupts, false),
    _ = set_raw(0, false),
    nil.

%% says whether Ctrl-C comes as input from now on. It doesn't where another
%% program has the terminal
keep_interrupts() ->
    case known(before) =/= false orelse stty(?IF_OURS, 0, "-g") of
        true -> know(interrupts, true), settle() =:= {ok, done};
        {ok, Before} -> know(before, {0, Before}), keep_interrupts();
        error -> false
    end.

leave_interrupts() -> know(interrupts, false), settle().

keeps_interrupts() -> wanted() =:= interrupts.

wanted() ->
    case {known(raw), known(interrupts)} of
        {true, _} -> raw;
        {false, true} -> interrupts;
        {false, false} -> plain
    end.

%% two processes can be here at once, and the last one to look is right
settle() ->
    {Fd, Before} = known(before),
    Wanted = wanted(),
    Done = case Wanted of
        plain -> set(Fd, Before);
        %% as the end of a line it comes at once
        interrupts -> _ = set(Fd, Before), set(Fd, "intr ^- eol ^C");
        %% what libuv sets
        raw ->
            set(Fd, "-brkint -icrnl -inpck -istrip -ixon onlcr cs8 "
                    "-echo -icanon -iexten -isig min 1 time 0")
    end,
    case wanted() of Wanted -> Done; _ -> settle() end.

set(Fd, Settings) ->
    case stty(Fd, Settings) of
        {ok, _} -> {ok, done};
        error -> {error, {failure, <<"ENOTTY">>}}
    end.

%% erlang has no call for any of these. Its children have no terminal of their
%% own, so they open ours by name
stty(Fd, What) -> stty("", Fd, What).

stty(First, Fd, What) ->
    Command = First ++ "T=/proc/$0/fd/$1; [ -e $T ] || T=/dev/$(ps -o tty= -p $0); exec stty $2 < $T",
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
