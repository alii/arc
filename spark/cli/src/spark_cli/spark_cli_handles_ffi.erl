-module(spark_cli_handles_ffi).
-export([start/0, close/2, clean/1, kind/2]).
-export([start_kept/2, add/2, find/2, ask/2]).
-export([bind/3, listen/3, connect/4, accept/2, name_of/3]).
-export([configure/3, buffer_size/3, reset/2]).
-export([bind_datagram/3, send_to/4, offer_to/4, receive_from/2]).
-export([receive_some/2, offer/3, send/3, shutdown/2]).
-export([spawn_child/3, wait_for/2, run/7]).
-export([lookup/2]).
-export([start_zlib/2, feed_zlib/4]).
-export([pass/5, receive_passed/2]).
-export([watch_signal/3, next_signal/2, take_signal/2, hold_signal/3,
         plain_signals/0]).
%% for erl_signal_server
-behaviour(gen_event).
-export([init/1, handle_event/2, handle_call/2]).

-include_lib("kernel/include/file.hrl").

%% one process looks after everything a program has open, and ends with it.
%% Erlang closes a socket when the process it belongs to ends, so they all
%% belong to this one
start() ->
    Program = self(),
    Started = make_ref(),
    Keeper = spawn(fun() ->
        process_flag(trap_exit, true),
        monitor(process, Program),
        Table = ets:new(handles, [public]),
        ets:insert(Table, {next, 1000}),
        Program ! {Started, Table},
        keep()
    end),
    receive {Started, Table} -> {handles, Keeper, Table} end.

keep() ->
    receive
        {'DOWN', _, process, _, _} -> exit(kill);
        {'EXIT', _, _} -> keep();
        {keep, From, Ref, Pid} -> link(Pid), From ! {Ref, ok}, keep();
        {let_go, From, Ref, Socket} -> let_go(Socket), From ! {Ref, ok}, keep()
    end.

%% socket:close makes the socket block first, and with it any other program's
%% copy, whose whole vm then stops at its next accept. A socket whose owner ends
%% is closed as it is
let_go(Socket) ->
    {Owner, Monitor} = spawn_monitor(fun() -> receive finish -> ok end end),
    _ = socket:setopt(Socket, {otp, controlling_process}, Owner),
    Owner ! finish,
    receive {'DOWN', Monitor, process, _, _} -> ok end.

%% runs a function in a process that ends when the program does
start_kept({handles, Keeper, _}, Fun) ->
    Pid = spawn(fun() -> receive go -> Fun() end end),
    ask(Keeper, {keep, Pid}),
    Pid ! go,
    Pid.

add({handles, Keeper, Table}, Thing) ->
    case Thing of
        {socket, Socket} ->
            %% how much one read can bring
            ok = socket:setopt(Socket, {otp, rcvbuf}, 65536),
            ok = socket:setopt(Socket, {otp, controlling_process}, Keeper);
        _ -> ok
    end,
    Fd = ets:update_counter(Table, next, 1),
    ets:insert(Table, {Fd, Thing}),
    Fd.

find({handles, _, Table}, Fd) ->
    case ets:lookup(Table, Fd) of
        [{_, Thing}] -> Thing;
        [] -> none
    end.

kind(Handles, Fd) ->
    case find(Handles, Fd) of
        {socket, Socket} ->
            case socket:info(Socket) of
                #{type := dgram} -> <<"UDP">>;
                #{domain := local} -> <<"PIPE">>;
                _ -> <<"TCP">>
            end;
        {Way, _} when Way =:= reader; Way =:= writer; Way =:= channel -> <<"PIPE">>;
        _ -> <<"UNKNOWN">>
    end.

ask(Pid, Request) ->
    Ref = monitor(process, Pid),
    Pid ! erlang:insert_element(2, erlang:insert_element(2, Request, Ref), self()),
    receive
        {Ref, Answer} -> demonitor(Ref, [flush]), Answer;
        {'DOWN', Ref, _, _, _} -> gone
    end.

%% erlang itself turned down what it was given
failure({invalid, _}) -> failure(einval);
failure({Reason, _Rest}) -> failure(Reason);
failure(closed) -> failure(ecanceled);
failure(timeout) -> failure(etimedout);
failure(Reason) when is_atom(Reason) ->
    {error, {failure, string:uppercase(atom_to_binary(Reason))}};
failure(_) -> {error, {failure, <<"UNKNOWN">>}}.

done(ok) -> {ok, done};
done({error, Reason}) -> failure(Reason).

%% sockets

domain({local, _}) -> local;
domain({internet, Host, _}) ->
    case binary:match(Host, <<":">>) of nomatch -> inet; _ -> inet6 end.

address({local, Path}) -> #{family => local, path => Path};
address({internet, Host, Port}) ->
    [Plain | Zone] = binary:split(Host, <<"%">>),
    case inet:parse_strict_address(binary_to_list(Plain)) of
        {ok, Ip} when tuple_size(Ip) =:= 4 -> #{family => inet, addr => Ip, port => Port};
        {ok, Ip} -> #{family => inet6, addr => Ip, port => Port, scope_id => scope(Zone)};
        {error, einval} -> throw({error, einval})
    end.

scope([]) -> 0;
scope([Zone]) ->
    case net:if_name2index(binary_to_list(Zone)) of {ok, Index} -> Index; _ -> 0 end.

opened(Address, Type, Then) ->
    Protocol = case {domain(Address), Type} of
        {local, _} -> default;
        {_, stream} -> tcp;
        {_, dgram} -> udp
    end,
    case socket:open(domain(Address), Type, Protocol) of
        {ok, Socket} ->
            case try Then(Socket) catch throw:Error -> Error end of
                ok -> {ok, Socket};
                {error, Reason} -> socket:close(Socket), {error, Reason}
            end;
        Error -> Error
    end.

bound(Socket, {local, _} = Address, _) -> socket:bind(Socket, address(Address));
bound(Socket, Address, How) ->
    On = fun(Option) -> lists:member(Option, How) end,
    socket:setopt(Socket, {socket, reuseaddr}, On(share_address)),
    On(reuse_port) andalso socket:setopt(Socket, {socket, reuseport}, true),
    domain(Address) =:= inet6 andalso socket:setopt(Socket, {ipv6, v6only}, On(only_v6)),
    socket:bind(Socket, address(Address)).

added(Handles, {ok, Socket}) -> {ok, {number, add(Handles, {socket, Socket})}};
added(_, {error, Reason}) -> failure(Reason).

%% without share_address a server couldn't start again until connections to the one
%% before it are long gone
bind(Handles, Address, How) ->
    added(Handles, opened(Address, stream, fun(S) -> bound(S, Address, [share_address | How]) end)).

with_socket(Handles, Fd, Then) ->
    case find(Handles, Fd) of
        {socket, Socket} ->
            try Then(Socket) catch throw:{error, Reason} -> failure(Reason) end;
        {channel, Pid} ->
            case ask(Pid, {socket}) of
                {socket, Socket} -> Then(Socket);
                _ -> {error, {failure, <<"EPIPE">>}}
            end;
        _ -> {error, {failure, <<"EBADF">>}}
    end.

listen(Handles, Fd, Backlog) ->
    with_socket(Handles, Fd, fun(S) -> done(socket:listen(S, Backlog)) end).

%% `none`, or the socket that Bind made for this
connect(Handles, none, Address, Timeout) ->
    added(Handles, opened(Address, stream, fun(S) -> reach(S, Address, Timeout) end));
connect(Handles, {some, Fd}, Address, Timeout) ->
    with_socket(Handles, Fd, fun(S) ->
        case reach(S, Address, Timeout) of
            ok -> {ok, {number, Fd}};
            {error, Reason} -> failure(Reason)
        end
    end).

reach(Socket, Address, Timeout) ->
    socket:connect(Socket, address(Address), Timeout).

accept(Handles, Fd) ->
    with_socket(Handles, Fd, fun(S) ->
        case next_connection(S, none) of
            {ok, Accepted} -> {ok, {number, add(Handles, {socket, Accepted})}};
            {error, Reason} -> failure(Reason)
        end
    end).

%% Another program that listens on the same socket can take the connection we
%% woke up for. After that Erlang's accept only ever says select_sent, until the
%% wait that woke us is cancelled
next_connection(Socket, Woken) ->
    case socket:accept(Socket, nowait) of
        {select, {select_info, _, Ref}} ->
            receive
                {'$socket', Socket, select, Ref} -> next_connection(Socket, Ref);
                {'$socket', Socket, abort, {Ref, Reason}} -> {error, Reason}
            end;
        {error, {invalid, select_sent}} when Woken =/= none ->
            _ = socket:cancel(Socket, {select_info, accept, Woken}),
            next_connection(Socket, none);
        Result -> Result
    end.

name_of(Handles, Fd, Peer) ->
    with_socket(Handles, Fd, fun(S) ->
        Name = case Peer of true -> socket:peername(S); false -> socket:sockname(S) end,
        case Name of
            {ok, Address} -> {ok, endpoint(Address)};
            {error, Reason} -> failure(Reason)
        end
    end).

endpoint(#{family := local, path := Path}) -> {endpoint, unicode:characters_to_binary(Path), 0};
endpoint(#{family := local}) -> {endpoint, <<>>, 0};
endpoint(#{addr := Ip, port := Port, scope_id := Scope}) when Scope =/= 0 ->
    Zone = case net:if_index2name(Scope) of
        {ok, Name} -> Name;
        {error, _} -> integer_to_list(Scope)
    end,
    {endpoint, unicode:characters_to_binary([inet:ntoa(Ip), "%", Zone]), Port};
endpoint(#{addr := Ip, port := Port}) -> {endpoint, list_to_binary(inet:ntoa(Ip)), Port}.

configure(Handles, Fd, Setting) ->
    with_socket(Handles, Fd, fun(Socket) ->
        #{domain := Domain} = socket:info(Socket),
        done(set_all(Socket, options(Setting, Domain)))
    end).

set_all(_, []) -> ok;
set_all(Socket, [{Option, Value} | Rest]) ->
    case socket:setopt(Socket, Option, Value) of
        ok -> set_all(Socket, Rest);
        Error -> Error
    end.

options({no_delay, On}, _) -> [{{tcp, nodelay}, On}];
options({keep_alive, On, After, Every, Times}, _) ->
    [{{socket, keepalive}, On}
     | [{{tcp, Name}, Value} || {Name, Value} <- [{keepidle, After}, {keepintvl, Every},
                                                  {keepcnt, Times}],
                                On, Value > 0]];
options({time_to_live, Hops}, _) when Hops < 1 -> throw({error, einval});
options({time_to_live, Hops}, inet) -> [{{ip, ttl}, Hops}];
options({time_to_live, Hops}, inet6) -> [{{ipv6, unicast_hops}, Hops}];
options({multicast_time_to_live, Hops}, inet) -> [{{ip, multicast_ttl}, Hops}];
options({multicast_time_to_live, Hops}, inet6) -> [{{ipv6, multicast_hops}, Hops}];
options({broadcast, On}, _) -> [{{socket, broadcast}, On}];
options({multicast_loopback, On}, inet) -> [{{ip, multicast_loop}, On}];
options({multicast_loopback, On}, inet6) -> [{{ipv6, multicast_loop}, On}];
options({multicast_interface, Text}, inet) -> [{{ip, multicast_if}, v4(Text)}];
options({multicast_interface, Text}, inet6) -> [{{ipv6, multicast_if}, zone(Text)}];
options({join_group, Group, Interface, Source}, Domain) ->
    member(Domain, Group, Interface, Source, add_membership, add_source_membership);
options({leave_group, Group, Interface, Source}, Domain) ->
    member(Domain, Group, Interface, Source, drop_membership, drop_source_membership);
options({send_buffer, Bytes}, _) -> [{{socket, sndbuf}, Bytes}];
options({receive_buffer, Bytes}, _) -> [{{socket, rcvbuf}, Bytes}].

member(inet, Group, Interface, <<>>, Name, _) ->
    [{{ip, Name}, #{multiaddr => v4(Group), interface => v4_or_any(Interface)}}];
member(inet, Group, Interface, Source, _, Name) ->
    [{{ip, Name}, #{multiaddr => v4(Group), interface => v4_or_any(Interface),
                    sourceaddr => v4(Source)}}];
member(inet6, Group, Interface, <<>>, Name, _) ->
    #{family := inet6, addr := Address} = address({internet, Group, 0}),
    Index = case Interface of <<>> -> 0; _ -> zone(Interface) end,
    [{{ipv6, Name}, #{multiaddr => Address, interface => Index}}];
%% erlang has no option for these
member(inet6, _, _, _, _, _) -> throw({error, enotsup}).

v4_or_any(<<>>) -> any;
v4_or_any(Text) -> v4(Text).

v4(Text) ->
    case address({internet, Text, 0}) of
        #{family := inet, addr := Ip} -> Ip;
        _ -> throw({error, einval})
    end.

%% the number of an interface, from an address in its zone
zone(Text) ->
    case address({internet, Text, 0}) of
        #{family := inet6, scope_id := Index} -> Index;
        _ -> throw({error, einval})
    end.

buffer_size(Handles, Fd, Receiving) ->
    Name = case Receiving of true -> rcvbuf; false -> sndbuf end,
    with_socket(Handles, Fd, fun(Socket) ->
        case socket:getopt(Socket, {socket, Name}) of
            {ok, Size} -> {ok, {number, Size}};
            {error, Reason} -> failure(Reason)
        end
    end).

%% closing with nothing allowed to linger is what sends a reset
reset(Handles, Fd) ->
    with_socket(Handles, Fd, fun(Socket) ->
        _ = socket:setopt(Socket, {socket, linger}, #{onoff => true, linger => 0}),
        close(Handles, Fd)
    end).

bind_datagram(Handles, Address, How) ->
    added(Handles, opened(Address, dgram, fun(S) -> bound(S, Address, How) end)).

send_to(Handles, Fd, Data, Address) ->
    with_socket(Handles, Fd, fun(S) -> done(socket:sendto(S, Data, address(Address))) end).

offer_to(Handles, Fd, Data, Address) ->
    with_socket(Handles, Fd, fun(S) ->
        case socket:sendto(S, Data, address(Address), [], 0) of
            {error, timeout} -> failure(eagain);
            Sent -> done(Sent)
        end
    end).

receive_from(Handles, Fd) ->
    with_socket(Handles, Fd, fun(S) ->
        case socket:recvfrom(S, 65536, [], infinity) of
            {ok, {Source, Data}} ->
                {endpoint, Host, Port} = endpoint(Source),
                {ok, {datagram, Data, Host, Port}};
            {error, Reason} -> failure(Reason)
        end
    end).

%% bytes, from sockets and from the pipes of a child

receive_some(Handles, Fd) ->
    case find(Handles, Fd) of
        {reader, Pid} -> piped(ask(Pid, {'receive'}));
        {channel, Pid} ->
            case ask(Pid, {socket}) of
                {socket, Socket} -> receive_from_socket(Socket);
                _ -> {ok, {bytes, <<>>}}
            end;
        {socket, Socket} -> receive_from_socket(Socket);
        _ -> {error, {failure, <<"EBADF">>}}
    end.

piped({bytes, Data}) -> {ok, {bytes, Data}};
piped(canceled) -> failure(ecanceled);
piped(_) -> {ok, {bytes, <<>>}}.

%% a socket holds on to a buffer as big as what was last asked of it, also while
%% nothing comes, so the wait is for a first byte that stays where it is
receive_from_socket(Socket) ->
    case socket:recv(Socket, 1, [peek], infinity) of
        {ok, _} -> received(socket:recv(Socket, 0, [], infinity));
        {error, _} = Error -> received(Error)
    end.

received(Answer) ->
    case Answer of
        {ok, Data} -> {ok, {bytes, Data}};
        {error, {closed, Data}} -> {ok, {bytes, Data}};
        {error, closed} -> {ok, {bytes, <<>>}};
        {error, Reason} -> failure(Reason)
    end.

send(Handles, Fd, Data) ->
    case find(Handles, Fd) of
        {writer, Pid} ->
            case ask(Pid, {send, Data}) of
                ok -> {ok, done};
                _ -> {error, {failure, <<"EPIPE">>}}
            end;
        _ -> with_socket(Handles, Fd, fun(S) -> done(socket:send(S, Data, infinity)) end)
    end.

%% as many of these bytes as can go without waiting
offer(Handles, Fd, Data) ->
    case find(Handles, Fd) of
        {writer, Pid} ->
            case ask(Pid, {offer, Data}) of
                Taken when is_integer(Taken) -> {ok, {number, Taken}};
                _ -> {error, {failure, <<"EPIPE">>}}
            end;
        _ ->
            case ready(Handles, Fd) of
                true -> offer_socket(Handles, Fd, Data);
                false -> {ok, {number, 0}}
            end
    end.

%% whether the program at the other end of a channel has come to it yet
ready(Handles, Fd) ->
    case find(Handles, Fd) of
        {channel, Pid} -> ask(Pid, {ready}) =/= false;
        _ -> true
    end.

offer_socket(Handles, Fd, Data) ->
    with_socket(Handles, Fd, fun(S) ->
        case socket:send(S, Data, [nosignal], 0) of
            ok -> {ok, {number, byte_size(Data)}};
            {error, {timeout, Left}} -> {ok, {number, byte_size(Data) - byte_size(Left)}};
            {error, timeout} -> {ok, {number, 0}};
            {error, Reason} -> failure(Reason)
        end
    end).

%% bytes with an open socket, between programs that fork made

pass(Handles, Fd, Data, Passed, Timeout) ->
    Wait = case Timeout < 0 of true -> infinity; false -> Timeout end,
    case Wait =:= infinity orelse ready(Handles, Fd) of
        true -> pass(Handles, Fd, Data, Passed, Wait, rights);
        false -> {ok, {number, 0}}
    end.

pass(Handles, Fd, Data, Passed, Wait, rights) ->
    with_socket(Handles, Passed, fun(Socket) ->
        with_socket(Handles, Fd, fun(Channel) ->
            {ok, Number} = socket:getopt(Socket, {otp, fd}),
            Rights = #{level => socket, type => rights, data => <<Number:32/native>>},
            case socket:sendmsg(Channel, #{iov => [Data], ctrl => [Rights]}, [], Wait) of
                ok -> {ok, {number, byte_size(Data)}};
                {ok, Rest} ->
                    case socket:send(Channel, Rest, infinity) of
                        ok -> {ok, {number, byte_size(Data)}};
                        {error, Reason} -> failure(Reason)
                    end;
                {error, {timeout, Rest}} ->
                    {ok, {number, byte_size(Data) - iolist_size(Rest)}};
                {error, timeout} -> {ok, {number, 0}};
                {error, {Reason, _}} -> failure(Reason);
                {error, Reason} -> failure(Reason)
            end
        end)
    end).

receive_passed(Handles, Fd) ->
    with_socket(Handles, Fd, fun(Channel) ->
        case socket:recvmsg(Channel, 65536, 256, [], infinity) of
            {ok, #{iov := Data, ctrl := Control}} ->
                Sockets = [adopted(Handles, Number)
                           || #{type := rights, data := Numbers} <- Control,
                              <<Number:32/native>> <= Numbers],
                {ok, {passed, iolist_to_binary(Data), case Sockets of
                    [] -> none;
                    [Socket | _] -> {some, Socket}
                end}};
            {error, closed} -> {ok, {passed, <<>>, none}};
            {error, Reason} -> failure(Reason)
        end
    end).

adopted(Handles, Number) ->
    {ok, Socket} = socket:open(Number, #{}),
    Kind = case socket:info(Socket) of
        #{type := dgram} -> udp;
        #{domain := local} -> local_socket;
        _ -> tcp
    end,
    {add(Handles, {socket, Socket}), Kind}.

shutdown(Handles, Fd) ->
    case find(Handles, Fd) of
        {writer, Pid} -> ask(Pid, {finish}), {ok, done};
        _ -> with_socket(Handles, Fd, fun(S) -> done(socket:shutdown(S, write)) end)
    end.

close({handles, Keeper, Table} = Handles, Fd) ->
    Thing = find(Handles, Fd),
    ets:delete(Table, Fd),
    ets:match_delete(Table, {{signal, '_', Fd}, '_'}),
    case Thing of
        {socket, Socket} -> ask(Keeper, {let_go, Socket}), {ok, done};
        none -> {error, {failure, <<"EBADF">>}};
        {zlib, Stream} -> spark_inflate_ffi:close(Stream), {ok, done};
        {_, Pid} ->
            Pid ! {finish, self(), make_ref()},
            {ok, done}
    end.

%% compressed streams. Only the process that opened one can use it, and that is the
%% program's own, since all of these come through `now`

start_zlib(Handles, Stream) ->
    {ok, {number, add(Handles, {zlib, spark_inflate_ffi:open(Stream)})}}.

feed_zlib({handles, _, Table} = Handles, Fd, Data, IsLast) ->
    case find(Handles, Fd) of
        {zlib, Stream} ->
            {Answer, Next} = spark_inflate_ffi:feed(Stream, Data, IsLast),
            ets:insert(Table, {Fd, {zlib, Next}}),
            case Answer of
                {ok, Out} when is_binary(Out) -> {ok, {bytes, Out}};
                {ok, Left} -> {ok, {number, Left}};
                {error, Code} -> {error, {failure, Code}}
            end;
        _ -> failure(ebadf)
    end.

%% children. Each of a child's pipes is a named one, which is open on both ends
%% before anyone hears of the child, and which another child can open too.
%% Erlang's own ports can't give a child three separate pipes, or close one of
%% them early

%% what a child gets as a stream:
%%   nothing | piped | channel | {same, Fd}
%%
%% `Vm` is {vm, OwnsStdio, Write, FilePath}
spawn_child(Handles, {command, File, Called, Args, Env, Cwd, Stdio}, Vm) ->
    case with_room(find_program(File, Env, Cwd)) of
        {error, Reason} -> failure(Reason);
        {ok, Path} ->
            Folder = private_folder(),
            Plans = [plan(Handles, Kind, N, Vm, filename:join(Folder, integer_to_list(N)))
                     || {N, Kind} <- lists:enumerate(0, Stdio)],
            Ready = filename:join(Folder, "ready"),
            make_pipes([Ready | [Pipe || {_, Pipe, _} <- Plans, Pipe =/= none]]),
            %% opening a pipe waits for its other end, which a reused one may not
            %% have any more
            Held = [element(2, file:open(Pipe, [read, write, raw]))
                    || {_, _, {reused, Pipe}} <- Plans],
            Listener = channel_listener(Plans),
            Started = case iolist_to_binary(Path) =:= spark_cli_ffi:exec_path() of
                true -> filename:join(Folder, "started");
                false -> none
            end,
            %% 3 and 4 are erlang's own, which holds back the news of an exit for as
            %% long as anything that the child started still has them open
            Script = lists:append(
                shell_settings(Env)
                ++ ["exec \"$0\" \"$@\" 3<&- 4>&-" | [Redirect || {Redirect, _, _} <- Plans]]
                ++ [" 9>'", Ready, "' 9>&-"]),
            Self = self(),
            Ref = make_ref(),
            Watcher = start_kept(Handles, fun() ->
                process_flag(trap_exit, true),
                Options = [
                    nouse_stdio, exit_status, hide, {cd, Cwd},
                    {env, child_env(Env, Listener, Started, [Called || Called =/= File])},
                    {args, ["-c", Script, Path | Args]}
                ],
                %% caught, since a crash report would show the environment
                try open_port({spawn_executable, "/bin/sh"}, Options) of
                    Port ->
                        {os_pid, OsPid} = erlang:port_info(Port, os_pid),
                        starts(Handles, OsPid, Started),
                        Self ! {Ref, OsPid},
                        %% what it took to start one can come to 2 MB
                        erlang:garbage_collect(),
                        Ending = watch(Port, Listener, Folder, []),
                        drop(Handles, {started, OsPid}),
                        ended(Handles, OsPid, Ending)
                catch
                    error:Reason -> Self ! {Ref, refused, Reason}
                end
            end),
            Monitor = monitor(process, Watcher),
            receive
                {Ref, OsPid} ->
                    demonitor(Monitor, [flush]),
                    Opened = [open_plan(Handles, Plan, Listener, Vm) || Plan <- Plans],
                    spawn(fun() ->
                        {ok, Fd} = file:open(Ready, [read, raw]),
                        Self ! {opened, Ready},
                        file:close(Fd)
                    end),
                    all_open([Ready | [Pipe || {_, Pipe, _} <- Plans, Pipe =/= none]]),
                    [file:close(Pipe) || Pipe <- Held],
                    Watcher ! {copiers, [Pid || {copied_by, Pid} <- Opened]},
                    Fds = [case Fd of {copied_by, _} -> -1; _ -> Fd end || Fd <- Opened],
                    {handles, _, Table} = Handles,
                    ets:insert(Table, {had_children, true}),
                    ets:insert(Table, {{child, OsPid}, Watcher}),
                    {ok, {numbers, [OsPid | Fds]}};
                {Ref, refused, Reason} ->
                    demonitor(Monitor, [flush]),
                    _ = file:del_dir_r(Folder),
                    failure(case Reason of badarg -> einval; _ -> Reason end)
            end
    end.

%% a child takes some open files for its pipes, and when there are too many already
%% it's better to hear of that before there is one
with_room({error, _} = Failed) -> Failed;
with_room(Found) ->
    Tried = [prim_file:open("/dev/null", [read]) || _ <- lists:seq(1, 9)],
    [prim_file:close(File) || {ok, File} <- Tried],
    case [Failed || {error, _} = Failed <- Tried] of
        [] -> Found;
        [Failed | _] -> Failed
    end.

%% what the shell does for a stream, the pipe that this needs, and what we do with
%% our end of it
plan(Handles, Kind, N, {vm, Owns, _, FilePath}, Pipe) ->
    To = fun(Name) ->
        " " ++ integer_to_list(N) ++ case N of 0 -> "<"; _ -> ">" end ++ quoted(Name)
    end,
    Nothing = case N > 2 of true -> {"", none, nothing}; false -> {To("/dev/null"), none, nothing} end,
    case Kind of
        nothing -> Nothing;
        channel -> {"", none, {channel, Pipe}};
        piped when N =:= 0 -> {To(Pipe), Pipe, writer};
        piped -> {To(Pipe), Pipe, reader};
        {same, N} when N < 3, Owns; N =:= 0 -> {"", none, nothing};
        {same, Fd} when N > 0, Fd =:= 1 -> {To(Pipe), Pipe, {copied, stdout}};
        {same, Fd} when N > 0, Fd =:= 2 -> {To(Pipe), Pipe, {copied, stderr}};
        {same, Fd} ->
            case find(Handles, Fd) of
                {Way, Pid} when Way =:= reader, N =:= 0; Way =:= writer, N > 0 ->
                    case ask(Pid, {pipe}) of
                        gone -> Nothing;
                        Theirs -> {To(Theirs), none, {reused, Theirs}}
                    end;
                {socket, Socket} when N =:= 0 -> {To(Pipe), Pipe, {fed_by, Socket}};
                {socket, Socket} -> {To(Pipe), Pipe, {copied, Socket}};
                _ ->
                    case FilePath(Fd) of
                        {some, Path} when N =:= 0 -> {To(native(Path)), none, nothing};
                        {some, Path} ->
                            {" " ++ integer_to_list(N) ++ ">>" ++ quoted(native(Path)), none, nothing};
                        none -> Nothing
                    end
            end
    end.

%% a child that ends before it has opened its pipes would leave our ends waiting
%% for it, so nobody hears of the child until it has
all_open([]) -> ok;
all_open([Pipe | Rest]) ->
    receive {opened, Pipe} -> all_open(Rest) after 5000 -> ok end.

make_pipes([]) -> ok;
make_pipes(Pipes) ->
    Port = open_port({spawn_executable, "/usr/bin/mkfifo"}, [exit_status, {args, Pipes}]),
    receive {Port, {exit_status, _}} -> ok end.

clean({handles, _, Table}) ->
    _ = ets:member(Table, had_children)
        andalso [file:del_dir_r(Folder) || Folder <- filelib:wildcard(private_name("*"))],
    nil.

private_name(End) ->
    filename:join(case os:getenv("TMPDIR") of false -> "/tmp"; T -> T end,
                  "spark-" ++ os:getpid() ++ "-" ++ End).

%% a killed program with the same pid may have left a folder behind
private_folder() ->
    Folder = private_name(integer_to_list(erlang:unique_integer([positive]))),
    case file:make_dir(Folder) of
        ok ->
            ok = file:change_mode(Folder, 8#700),
            Folder;
        {error, eexist} -> private_folder()
    end.

channel_listener(Plans) ->
    case [Path || {_, _, {channel, Path}} <- Plans] of
        [] -> none;
        [Path | _] ->
            {ok, Socket} = socket:open(local, stream),
            ok = socket:bind(Socket, #{family => local, path => Path}),
            ok = socket:listen(Socket, 1),
            {Socket, Path}
    end.

%% erlang wants characters where the system's names are utf-8, and the bytes
%% themselves where it takes them for latin1
native(Bytes) ->
    case file:native_name_encoding() of
        utf8 -> unicode:characters_to_list(Bytes);
        latin1 -> binary_to_list(Bytes)
    end.

%% a child gets exactly the environment it was given
child_env(Env, Listener, Started, Names) ->
    Ours = [{Name, false} || {Name, _} <- os:env()],
    Theirs = [{native(Name), native(Value)} || {Name, Value} <- Env],
    Channel = case Listener of
        none -> [];
        {_, Path} -> [{"SPARK_CHANNEL", Path}]
    end,
    Mark = case Started of
        none -> [];
        _ -> [{"SPARK_STARTED", Started} | [{"SPARK_ARGV0", native(Name)} || Name <- Names]]
    end,
    Ours ++ Theirs ++ Channel ++ Mark.

%% erlang leaves out a variable that is empty, and the shell adds or changes this
%% one of its own
shell_settings(Env) ->
    Pwd = case proplists:get_value(<<"PWD">>, Env, none) of
        none -> "unset PWD; ";
        Value -> "export PWD=" ++ quoted(native(Value)) ++ "; "
    end,
    [Pwd | ["export " ++ binary_to_list(Name) ++ "=; "
            || {Name, <<>>} <- Env, re:run(Name, "^[A-Za-z_][A-Za-z0-9_]*$") =/= nomatch]].

quoted(Text) -> "'" ++ lists:flatten(string:replace(Text, "'", "'\\''", all)) ++ "'".

open_plan(_, {_, _, nothing}, _, _) -> -1;
open_plan(_, {_, _, {reused, _}}, _, _) -> -1;
open_plan(Handles, {_, Pipe, writer}, _, _) ->
    Self = self(),
    add(Handles, {writer, start_kept(Handles, fun() -> writer(Pipe, Self) end)});
open_plan(Handles, {_, Pipe, reader}, _, _) ->
    Self = self(),
    add(Handles, {reader, start_kept(Handles, fun() -> reader(Pipe, Self) end)});
open_plan(Handles, {_, Pipe, {copied, To}}, _, {vm, _, Write, _}) ->
    Self = self(),
    Reader = start_kept(Handles, fun() -> reader(Pipe, Self) end),
    Give = case To of
        stdout -> fun(Data) -> Write(stdout, Data) end;
        stderr -> fun(Data) -> Write(stderr, Data) end;
        Socket -> fun(Data) -> socket:send(Socket, Data, infinity) end
    end,
    {copied_by, start_kept(Handles, fun() -> copy(Reader, Give) end)};
open_plan(Handles, {_, Pipe, {fed_by, Socket}}, _, _) ->
    Self = self(),
    Writer = start_kept(Handles, fun() -> writer(Pipe, Self) end),
    start_kept(Handles, fun() -> feed(Socket, Writer) end),
    -1;
open_plan({handles, Keeper, _} = Handles, {_, _, {channel, _}}, {Listener, _}, _) ->
    ok = socket:setopt(Listener, {otp, controlling_process}, Keeper),
    add(Handles, {channel, start_kept(Handles, fun() -> channel(Listener, Keeper) end)}).

copy(Reader, Give) ->
    case ask(Reader, {'receive'}) of
        {bytes, Data} when Data =/= <<>> -> Give(Data), copy(Reader, Give);
        _ -> ask(Reader, {finish})
    end.

feed(Socket, Writer) ->
    case receive_from_socket(Socket) of
        {ok, {bytes, Data}} when Data =/= <<>> ->
            case ask(Writer, {send, Data}) of
                ok -> feed(Socket, Writer);
                _ -> ok
            end;
        _ -> ask(Writer, {finish})
    end.

%% waits for the child to come to its end of the channel
channel(Listener, Keeper) ->
    Self = self(),
    spawn_link(fun() ->
        Accepted = socket:accept(Listener, infinity),
        _ = socket:close(Listener),
        case Accepted of
            {ok, Socket} -> ok = socket:setopt(Socket, {otp, controlling_process}, Keeper);
            _ -> ok
        end,
        Self ! {accepted, Accepted}
    end),
    await_channel().

await_channel() ->
    receive
        {accepted, {ok, Socket}} -> hold_channel(Socket);
        {accepted, _} -> ok;
        {ready, From, Ref} -> From ! {Ref, false}, await_channel();
        {finish, _, _} -> ok
    end.

hold_channel(Socket) ->
    receive
        {socket, From, Ref} -> From ! {Ref, {socket, Socket}}, hold_channel(Socket);
        {ready, From, Ref} -> From ! {Ref, true}, hold_channel(Socket);
        {finish, _, _} -> socket:close(Socket)
    end.

open_end(Pipe, Mode, Asker) ->
    {ok, File} = file:open(Pipe, [Mode, raw, binary]),
    Asker ! {opened, Pipe},
    <<Fd:32/native>> = prim_file:get_handle(File),
    {File, Fd}.

%% only takes bytes while somebody here wants some, since another child may be
%% given what's left
reader(Pipe, Asker) ->
    process_flag(trap_exit, true),
    {File, Fd} = open_end(Pipe, read, Asker),
    read_on({Pipe, Fd}, paused, queue:new(), []),
    file:close(File),
    forget(Pipe).

%% the last to go takes the folder along
forget(Pipe) ->
    _ = file:delete(Pipe),
    file:del_dir(filename:dirname(Pipe)).

read_on({Pipe, Fd} = End, Port, Queue, Askers) ->
    receive
        {Port, {data, Data}} ->
            case lists:reverse(Askers) of
                [{From, Ref}] ->
                    From ! {Ref, {bytes, Data}},
                    port_close(Port),
                    read_on(End, paused, left_by(Port, Queue), []);
                [{From, Ref} | Others] ->
                    From ! {Ref, {bytes, Data}},
                    read_on(End, Port, Queue, lists:reverse(Others))
            end;
        {Port, eof} ->
            [From ! {Ref, {bytes, <<>>}} || {From, Ref} <- Askers],
            port_close(Port),
            read_on(End, ended, Queue, []);
        {'receive', From, Ref} ->
            case queue:out(Queue) of
                {{value, eof}, _} ->
                    From ! {Ref, {bytes, <<>>}},
                    read_on(End, ended, queue:new(), Askers);
                {{value, Data}, Rest} ->
                    From ! {Ref, {bytes, Data}},
                    read_on(End, Port, Rest, Askers);
                {empty, _} when Port =:= ended ->
                    From ! {Ref, {bytes, <<>>}},
                    read_on(End, Port, Queue, Askers);
                {empty, _} when Port =:= paused ->
                    Reading = open_port({fd, Fd, Fd}, [in, eof, binary]),
                    read_on(End, Reading, Queue, [{From, Ref} | Askers]);
                {empty, _} -> read_on(End, Port, Queue, [{From, Ref} | Askers])
            end;
        %% another child reads from here now
        {pipe, From, Ref} ->
            [Asker ! {Asked, canceled} || {Asker, Asked} <- Askers],
            From ! {Ref, Pipe},
            case is_port(Port) of
                true -> port_close(Port), read_on(End, paused, left_by(Port, Queue), []);
                false -> read_on(End, Port, Queue, [])
            end;
        {finish, From, Ref} ->
            From ! {Ref, ok},
            is_port(Port) andalso port_close(Port);
        {'EXIT', Port, _} -> self() ! {Port, eof}, read_on(End, Port, Queue, Askers);
        {'EXIT', Other, Reason} when is_pid(Other) -> exit(Reason);
        _ -> read_on(End, Port, Queue, Askers)
    end.

%% what a port sent before it was closed
left_by(Port, Queue) ->
    receive
        {Port, {data, Data}} -> left_by(Port, queue:in(Data, Queue));
        {Port, eof} -> queue:in(eof, Queue)
    after 0 -> Queue
    end.

writer(Pipe, Asker) ->
    process_flag(trap_exit, true),
    {File, Fd} = open_end(Pipe, write, Asker),
    write_on(Pipe, open_port({fd, Fd, Fd}, [out, binary])),
    file:close(File),
    forget(Pipe).

write_on(Pipe, Port) ->
    receive
        {send, From, Ref, Data} ->
            From ! {Ref, try port_command(Port, Data) of _ -> ok catch error:_ -> epipe end},
            write_on(Pipe, Port);
        {offer, From, Ref, Data} ->
            From ! {Ref, try port_command(Port, Data, [nosuspend]) of
                true -> byte_size(Data);
                false -> 0
            catch error:_ -> epipe end},
            write_on(Pipe, Port);
        {pipe, From, Ref} -> From ! {Ref, Pipe}, write_on(Pipe, Port);
        {finish, From, Ref} -> written(Port), From ! {Ref, ok};
        {'EXIT', Port, _} -> refuse();
        {'EXIT', Pid, Reason} when is_pid(Pid) -> exit(Reason);
        _ -> write_on(Pipe, Port)
    end.

refuse() ->
    receive
        {send, From, Ref, _} -> From ! {Ref, epipe}, refuse();
        {offer, From, Ref, _} -> From ! {Ref, epipe}, refuse();
        {finish, From, Ref} -> From ! {Ref, ok}
    end.

%% closing the port wouldn't wait for what it still holds
written(Port) ->
    case erlang:port_info(Port, queue_size) of
        {queue_size, N} when N > 0 -> timer:sleep(1), written(Port);
        undefined -> ok;
        _ -> port_close(Port)
    end.

%% a child has ended once its output has been copied too, unless something it
%% started still holds on to that
watch(Port, Listener, Folder, Copiers) ->
    receive
        {copiers, Pids} -> watch(Port, Listener, Folder, Pids);
        {Port, {exit_status, Status}} ->
            case Listener of {Socket, _} -> _ = socket:close(Socket); none -> ok end,
            [begin
                Ref = monitor(process, Pid),
                receive {'DOWN', Ref, _, _, _} -> ok after 1000 -> ok end
             end || Pid <- Copiers],
            _ = [file:delete(filename:join(Folder, Name)) || Name <- ["ready", "started"]],
            case Listener of {_, Path} -> _ = file:delete(Path); none -> ok end,
            _ = file:del_dir(Folder),
            ending(Status);
        {'EXIT', Pid, Reason} when is_pid(Pid) -> exit(Reason)
    end.

%% as with a system's own, nothing is left of a child once somebody has heard how
%% it ended
ended(Handles, OsPid, Ending) ->
    receive
        {wait, From, Ref} ->
            drop(Handles, {child, OsPid}),
            From ! {Ref, Ending};
        {'EXIT', Pid, Reason} when is_pid(Pid) -> exit(Reason);
        _ -> ended(Handles, OsPid, Ending)
    end.

%% erlang adds 128 to the signal that ended a program, as a shell does
ending(Status) when Status > 128, Status =< 128 + 31 -> [0, Status - 128];
ending(Status) -> [Status, 0].

wait_for({handles, _, Table}, OsPid) ->
    case ets:lookup(Table, {child, OsPid}) of
        [{_, Watcher}] ->
            case ask(Watcher, {wait}) of
                gone -> {error, {failure, <<"ECHILD">>}};
                Ending -> {ok, {numbers, Ending}}
            end;
        [] -> {error, {failure, <<"ECHILD">>}}
    end.

%% what execvp would run
find_program(File, Env, Cwd) ->
    case filelib:is_dir(Cwd) of
        false -> {error, enoent};
        true ->
            case binary:match(File, <<"/">>) of
                nomatch when File =:= <<>> -> {error, enoent};
                nomatch ->
                    Path = proplists:get_value(<<"PATH">>, Env, <<"/usr/local/bin:/bin:/usr/bin">>),
                    first_program([filename:join(filename:absname(Folder, Cwd), File)
                                   || Folder <- binary:split(Path, <<":">>, [global]), Folder =/= <<>>],
                                  enoent);
                _ -> first_program([filename:absname(File, Cwd)], enoent)
            end
    end.

first_program([], Reason) -> {error, Reason};
first_program([Path | Rest], Reason) ->
    case file:read_file_info(Path) of
        {ok, #file_info{type = regular, mode = Mode}} when Mode band 8#111 =/= 0 -> {ok, Path};
        {ok, _} -> first_program(Rest, eacces);
        {error, eacces} -> first_program(Rest, eacces);
        {error, _} -> first_program(Rest, Reason)
    end.

%% runs a child to its end, for the sync apis
run(Handles, {command, _, _, _, _, _, Stdio} = Command, Input, Timeout, Limit, Signal, Vm) ->
    case spawn_child(Handles, Command, Vm) of
        {ok, {numbers, [OsPid | Fds]}} ->
            %% what a killed child still sends must not reach the next run
            Watch = alias(),
            Streams = lists:zip3(lists:seq(0, length(Fds) - 1), Stdio, Fds),
            case Fds of
                [In | _] when In =/= -1 ->
                    spawn(fun() ->
                        case Input of <<>> -> ok; _ -> send(Handles, In, Input) end,
                        shutdown(Handles, In)
                    end);
                _ -> ok
            end,
            Outputs = [{N, Fd} || {N, _, Fd} <- Streams, N > 0, Fd =/= -1],
            [spawn(fun() -> collect(Handles, Watch, N, Fd) end) || {N, Fd} <- Outputs],
            spawn(fun() -> Watch ! {Watch, ended, wait_for(Handles, OsPid)} end),
            Timer = case Timeout of 0 -> none; _ -> erlang:send_after(Timeout, self(), {Watch, timeout}) end,
            Kill = fun() ->
                hold_signal(Handles, OsPid, Signal) orelse spark_cli_ffi:kill(OsPid, Signal)
            end,
            {Ending, Kept, Error} =
                gather(Watch, length(Outputs), none, #{}, Limit, Kill, <<>>),
            _ = Timer =/= none andalso erlang:cancel_timer(Timer),
            unalias(Watch),
            forget_run(Watch),
            [close(Handles, Fd) || Fd <- Fds, Fd =/= -1],
            [Code, By] = Ending,
            Bytes = [{N, iolist_to_binary(lists:reverse(maps:get(N, Kept, [])))} || {N, _} <- Outputs],
            {ok, {ran, OsPid, Code, By, Bytes, Error}};
        Error -> Error
    end.

collect(Handles, Watch, N, Fd) ->
    case receive_some(Handles, Fd) of
        {ok, {bytes, Data}} when Data =/= <<>> ->
            Watch ! {Watch, output, N, Data},
            collect(Handles, Watch, N, Fd);
        _ -> Watch ! {Watch, output_ended}
    end.

forget_run(Watch) ->
    receive
        {Watch, _} -> forget_run(Watch);
        {Watch, _, _} -> forget_run(Watch);
        {Watch, _, _, _} -> forget_run(Watch)
    after 0 -> ok
    end.

gather(_, 0, Ending, Kept, _, _, Error) when Ending =/= none -> {Ending, Kept, Error};
gather(Watch, Open, Ending, Kept, Limit, Kill, Error) ->
    receive
        {Watch, output, N, Data} ->
            Before = maps:get(N, Kept, []),
            Size = iolist_size(Before),
            case Limit >= 0 andalso Size + byte_size(Data) > Limit of
                true ->
                    Kill(),
                    gather(Watch, Open, Ending, Kept#{N => [Data | Before]}, Limit, Kill, <<"ENOBUFS">>);
                false ->
                    gather(Watch, Open, Ending, Kept#{N => [Data | Before]}, Limit, Kill, Error)
            end;
        {Watch, output_ended} -> gather(Watch, Open - 1, Ending, Kept, Limit, Kill, Error);
        {Watch, timeout} ->
            Kill(),
            gather(Watch, Open, Ending, Kept, Limit, Kill, <<"ETIMEDOUT">>);
        {Watch, ended, {ok, {numbers, Ended}}} when Error =/= <<>> -> {Ended, Kept, Error};
        {Watch, ended, {ok, {numbers, Ended}}} ->
            gather(Watch, Open, Ended, Kept, Limit, Kill, Error);
        {Watch, ended, _} -> {[0, 0], Kept, Error}
    end.

%% signals. A program watches one through a process that counts how often it came

watch_signal({handles, _, Table} = Handles, Signal, Real) ->
    case Signal =:= 9 orelse signal_name(Signal) =:= sigstop of
        true -> {error, {failure, <<"EINVAL">>}};
        false ->
            Watcher = start_kept(Handles, fun() -> count_signals(0) end),
            Fd = add(Handles, {signal, Watcher}),
            ets:insert(Table, {{signal, Signal, Fd}, Watcher}),
            case Real andalso signal_name(Signal) of
                false -> ok;
                Name ->
                    Handler = {?MODULE, Fd},
                    ok = gen_event:add_handler(erl_signal_server, Handler, {Handles, Name, Signal}),
                    ok = os:set_signal(Name, handle),
                    start_kept(Handles, fun() -> unwatch(Watcher, Handles, Handler, Name, Signal) end)
            end,
            {ok, {number, Fd}}
    end.

unwatch(Watcher, Handles, Handler, Name, Signal) ->
    Ref = monitor(process, Watcher),
    receive {'DOWN', Ref, _, _, _} -> ok end,
    _ = gen_event:delete_handler(erl_signal_server, Handler, done),
    case watchers(Handles, Signal) of
        [] -> os:set_signal(Name, default);
        _ -> ok
    end.

count_signals(N) ->
    receive
        {finish, _, _} -> ok;
        arrived -> count_signals(N + 1);
        {next, From, Ref} when N > 0 -> From ! {Ref, ok}, count_signals(N - 1)
    end.

next_signal(Handles, Fd) ->
    case find(Handles, Fd) of
        {signal, Watcher} ->
            case ask(Watcher, {next}) of
                ok -> {ok, done};
                gone -> {error, {failure, <<"ECANCELED">>}}
            end;
        _ -> {error, {failure, <<"EBADF">>}}
    end.

watchers({handles, _, Table}, Signal) ->
    [Watcher || [Watcher] <- ets:match(Table, {{signal, Signal, '_'}, '$1'})].

take_signal(Handles, Signal) ->
    Watchers = watchers(Handles, Signal),
    [Watcher ! arrived || Watcher <- Watchers],
    Watchers =/= [].

%% erlang loses or misreads a signal that comes while it starts, so one for a
%% child that is another spark waits until that is over. False if it needn't wait
hold_signal({handles, _, Table} = Handles, OsPid, Signal) ->
    case ets:lookup(Table, {started, OsPid}) of
        [{_, Started}] when Started =/= none, Signal =/= 9, Signal =/= 0 ->
            case starting(Started) of
                false -> false;
                true ->
                    start_kept(Handles, fun() -> late_signal(Started, OsPid, Signal, 1000) end),
                    true
            end;
        _ -> false
    end.

%% the table may be gone, since a watcher outlives a program that was stopped
starts({handles, _, Table}, OsPid, Started) ->
    try ets:insert(Table, {{started, OsPid}, Started}) catch error:badarg -> true end.

drop({handles, _, Table}, Key) ->
    try ets:delete(Table, Key) catch error:badarg -> true end.

starting(Started) ->
    not filelib:is_file(Started) andalso filelib:is_dir(filename:dirname(Started)).

late_signal(Started, OsPid, Signal, Tries) ->
    case Tries > 0 andalso starting(Started) of
        true -> timer:sleep(5), late_signal(Started, OsPid, Signal, Tries - 1);
        false ->
            filelib:is_dir(filename:dirname(Started)) andalso spark_cli_ffi:kill(OsPid, Signal)
    end.

%% false for the ones that erlang can't watch, sigint above all
signal_name(1) -> sighup;
signal_name(3) -> sigquit;
signal_name(6) -> sigabrt;
signal_name(14) -> sigalrm;
signal_name(15) -> sigterm;
signal_name(28) -> sigwinch;
signal_name(Signal) ->
    case {os:type(), Signal} of
        {{unix, linux}, 10} -> sigusr1;
        {{unix, linux}, 12} -> sigusr2;
        {{unix, linux}, 18} -> sigcont;
        {{unix, linux}, 19} -> sigstop;
        {{unix, linux}, 20} -> sigtstp;
        {{unix, darwin}, 17} -> sigstop;
        {{unix, darwin}, 18} -> sigtstp;
        {{unix, darwin}, 19} -> sigcont;
        {{unix, darwin}, 30} -> sigusr1;
        {{unix, darwin}, 31} -> sigusr2;
        _ -> false
    end.

plain_signals() ->
    _ = gen_event:delete_handler(erl_signal_server, erl_signal_handler, done),
    ok = os:set_signal(sigterm, default),
    ok = os:set_signal(sigquit, default),
    %% node starts its debugger at this one
    ok = os:set_signal(sigusr1, ignore),
    case os:getenv("SPARK_STARTED") of
        false -> ok;
        Started ->
            os:unsetenv("SPARK_STARTED"),
            _ = file:write_file(Started, <<>>)
    end,
    nil.

init({Handles, Name, Signal}) -> {ok, {Handles, Name, Signal}}.

handle_event(Name, {Handles, Name, Signal} = State) ->
    _ = take_signal(Handles, Signal),
    {ok, State};
handle_event(_, State) -> {ok, State}.

handle_call(_, State) -> {ok, ok, State}.

%% every address a name has. `Family` is 4, 6, or 0 for both
lookup(Host, Family) ->
    Families = case Family of 4 -> [inet]; 6 -> [inet6]; _ -> [inet, inet6] end,
    Found = lists:append([addresses(unicode:characters_to_list(Host), F) || F <- Families]),
    case Found of
        [] -> {error, {failure, <<"EAI_NONAME">>}};
        _ -> {ok, {names, Found}}
    end.

addresses(Host, Family) ->
    case inet:getaddrs(Host, Family) of
        {ok, Ips} ->
            lists:uniq([list_to_binary(inet:ntoa(Ip)) || Ip <- Ips, not mapped(Ip)]);
        {error, _} -> []
    end.

%% erlang gives a name with no ipv6 address its ipv4 one in ipv6 form
mapped({0, 0, 0, 0, 0, 16#ffff, _, _}) -> true;
mapped(_) -> false.
