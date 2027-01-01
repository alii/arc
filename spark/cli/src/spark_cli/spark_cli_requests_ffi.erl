-module(spark_cli_requests_ffi).
-export([start/0, fetch/6, read_body/2, drop_body/2]).

%% http/1.1 with a socket of its own for each request, which is enough for
%% fetch.
%%
%% Each request has a process, which owns the socket and hands the body out a
%% piece at a time as it is asked for, so nothing is read ahead of the
%% script. Ending that process closes the socket, wherever the request had got
%% to. A keeper knows each of them by the number the script gave it, and takes
%% them with it when the program ends. There is no connection reuse and no proxy.

start() ->
    Program = self(),
    spawn(fun() ->
        process_flag(trap_exit, true),
        monitor(process, Program),
        keep(#{})
    end).

%% Requests has each number's process, the other way round too, and the numbers
%% that were dropped before their request got here
keep(Requests) ->
    receive
        {start, From, Id, Request} ->
            case maps:take(Id, Requests) of
                {dropped, Rest} ->
                    From ! {self(), dropped},
                    keep(Rest);
                error ->
                    Owner = spawn_link(fun() -> request(From, Request) end),
                    From ! {self(), Owner},
                    keep(Requests#{Id => Owner, Owner => Id})
            end;
        {find, From, Id} ->
            From ! {self(), maps:get(Id, Requests, dropped)},
            keep(Requests);
        {drop, Id} ->
            case Requests of
                #{Id := Owner} when is_pid(Owner) ->
                    exit(Owner, kill),
                    keep(Requests);
                _ ->
                    keep(Requests#{Id => dropped})
            end;
        {'EXIT', Owner, _} ->
            {Id, Rest} = maps:take(Owner, Requests),
            keep(maps:remove(Id, Rest));
        {'DOWN', _, process, _, _} ->
            exit(shutdown)
    end.

fetch(Keeper, Id, Method, Url, Headers, Body) ->
    answer(ask(Keeper, {start, self(), Id, {Method, Url, Headers, Body}})).

read_body(Keeper, Id) ->
    Owner = ask(Keeper, {find, self(), Id}),
    is_pid(Owner) andalso (Owner ! {read, self()}),
    answer(Owner).

drop_body(Keeper, Id) ->
    Keeper ! {drop, Id},
    {ok, done}.

ask(Keeper, Question) ->
    Keeper ! Question,
    receive {Keeper, Reply} -> Reply end.

%% what a request's process says next. It says nothing more once it was dropped
answer(dropped) ->
    {error, {failure, <<"ECANCELED">>}};
answer(Owner) ->
    Watch = monitor(process, Owner),
    receive
        {Owner, Answer} -> demonitor(Watch, [flush]), Answer;
        {'DOWN', Watch, process, Owner, _} -> answer(dropped)
    end.

request(Caller, {Method, Url, Headers, Body}) ->
    try
        {Scheme, Host, Port, Target} = parts(Url),
        Socket = connect(Scheme, Host, Port),
        ok = send(Socket, [Method, " ", Target, " HTTP/1.1\r\n",
                           lines(Scheme, Host, Port, Method, Headers, Body),
                           "\r\n", Body]),
        {Status, Reason, Received, Rest} = head(Socket, <<>>),
        Framing = framing(Method, Status, Received),
        {Socket, Framing, Rest, {ok, {head, Status, Reason, Received}}}
    of
        {Open, Frames, Buffer, Head} ->
            Caller ! {self(), Head},
            body(Open, Frames, Buffer)
    catch
        throw:{failed, Code} -> Caller ! {self(), {error, {failure, Code}}}
    end.

%% the url comes from spark's own parser, so it has nothing but these parts
parts(Url) ->
    [Scheme, Rest] = binary:split(Url, <<"://">>),
    {At, _} = binary:match(Rest, <<"/">>),
    <<Named:At/binary, Target/binary>> = Rest,
    {Host, Port} = case re:run(Named, "^(.*):([0-9]+)$", [{capture, all_but_first, binary}]) of
        {match, [Name, Digits]} -> {Name, binary_to_integer(Digits)};
        nomatch -> {Named, default_port(Scheme)}
    end,
    {Scheme, Host, Port, Target}.

default_port(<<"https">>) -> 443;
default_port(<<"http">>) -> 80.

%% the headers as given, and those the connection itself needs
lines(Scheme, Host, Port, Method, Headers, Body) ->
    Named = case Port =:= default_port(Scheme) of
        true -> Host;
        false -> [Host, ":", integer_to_binary(Port)]
    end,
    Sends = Body =/= <<>> orelse lists:member(Method, [<<"POST">>, <<"PUT">>, <<"PATCH">>]),
    Length = case Sends of
        true -> ["content-length: ", integer_to_binary(byte_size(Body)), "\r\n"];
        false -> []
    end,
    ["host: ", Named, "\r\n", "connection: close\r\n",
     [[to_bytes(Name), ": ", to_bytes(Value), "\r\n"] || {Name, Value} <- Headers],
     Length].

%% a header's bytes are the characters up to 255 in javascript
to_bytes(Text) ->
    unicode:characters_to_binary(Text, utf8, latin1).

to_text(Bytes) ->
    unicode:characters_to_binary(Bytes, latin1, utf8).

%% ---- the socket, plain or tls

connect(Scheme, Host, Port) ->
    Name = binary_to_list(string:trim(Host, both, "[]")),
    Address = case inet:parse_address(Name) of
        {ok, Parsed} -> Parsed;
        {error, _} -> Name
    end,
    %% the buffer is how much one read can bring
    Options = [binary, {active, false}, {packet, raw}, {buffer, 65536}],
    case Scheme of
        <<"https">> ->
            {ok, _} = application:ensure_all_started(ssl),
            Tls = [{verify, verify_peer}, {cacerts, public_key:cacerts_get()},
                   {alpn_advertised_protocols, [<<"http/1.1">>]},
                   {customize_hostname_check,
                    [{match_fun, public_key:pkix_verify_hostname_match_fun(https)}]}]
                ++ [{server_name_indication, Name} || not is_tuple(Address)],
            case ssl:connect(Address, Port, Options ++ Tls, 30000) of
                {ok, Socket} -> {ssl, Socket};
                {error, Reason} -> throw({failed, failure(Reason)})
            end;
        _ ->
            case gen_tcp:connect(Address, Port, [{nodelay, true} | Options], 30000) of
                {ok, Socket} -> {tcp, Socket};
                {error, Reason} -> throw({failed, failure(Reason)})
            end
    end.

send({tcp, Socket}, Data) -> sent(gen_tcp:send(Socket, Data));
send({ssl, Socket}, Data) -> sent(ssl:send(Socket, Data)).

sent(ok) -> ok;
sent({error, Reason}) -> throw({failed, failure(Reason)}).

%% blocks until some bytes are in, or the other side has closed
recv({tcp, Socket}) -> gen_tcp:recv(Socket, 0);
recv({ssl, Socket}) -> ssl:recv(Socket, 0).

close({tcp, Socket}) -> gen_tcp:close(Socket);
close({ssl, Socket}) -> ssl:close(Socket).

failure(closed) -> <<"ECONNRESET">>;
failure(timeout) -> <<"ETIMEDOUT">>;
failure(nxdomain) -> <<"ENOTFOUND">>;
failure({tls_alert, _}) -> <<"EPROTO">>;
failure(Reason) when is_atom(Reason) -> string:uppercase(atom_to_binary(Reason));
failure(_) -> <<"EIO">>.

%% ---- the status line and the headers

%% as node does, we take no more than this of them
-define(HEAD_LIMIT, 16384).

head(Socket, Buffer) ->
    {Line, After} = line(Socket, Buffer, ?HEAD_LIMIT),
    case re:run(Line, "^HTTP/[0-9]\\.[0-9] ([0-9]{3})(?: (.*))?$",
                [{capture, all_but_first, binary}, dotall]) of
        {match, [Digits | Reason]} ->
            {Headers, Rest} = headers(Socket, After, ?HEAD_LIMIT - byte_size(Line), []),
            %% a 1xx answer other than a protocol switch comes before the real one
            case binary_to_integer(Digits) of
                Status when Status >= 100, Status < 200, Status =/= 101 ->
                    head(Socket, Rest);
                Status ->
                    {Status, to_text(iolist_to_binary(Reason)), Headers, Rest}
            end;
        nomatch ->
            throw({failed, <<"HPE_INVALID_CONSTANT">>})
    end.

headers(Socket, Buffer, Left, Acc) ->
    case line(Socket, Buffer, Left) of
        {<<>>, Rest} ->
            {lists:reverse(Acc), Rest};
        {Line, Rest} ->
            headers(Socket, Rest, Left - byte_size(Line), [header(Line) | Acc])
    end.

header(Line) ->
    case re:run(Line, "^([!#$%&'*+.^_`|~0-9A-Za-z-]+):[ \t]*([^\\0]*?)[ \t]*$",
                [{capture, all_but_first, binary}, dotall, dollar_endonly]) of
        {match, [Name, Value]} -> {Name, to_text(Value)};
        nomatch -> throw({failed, <<"HPE_INVALID_HEADER_TOKEN">>})
    end.

%% the next line, without its end. A line feed or a carriage return by itself
%% doesn't end one and can't be in one either
line(Socket, Buffer, Left) ->
    case binary:match(Buffer, [<<"\r">>, <<"\n">>]) of
        {At, 1} when At > Left ->
            throw({failed, <<"HPE_HEADER_OVERFLOW">>});
        {At, 1} ->
            case Buffer of
                <<Line:At/binary, "\r\n", Rest/binary>> -> {Line, Rest};
                <<_:At/binary, "\r">> -> line(Socket, more(Socket, Buffer), Left);
                _ -> throw({failed, <<"HPE_LF_EXPECTED">>})
            end;
        nomatch when byte_size(Buffer) > Left ->
            throw({failed, <<"HPE_HEADER_OVERFLOW">>});
        nomatch ->
            line(Socket, more(Socket, Buffer), Left)
    end.

more(Socket, Buffer) ->
    case recv(Socket) of
        {ok, Data} -> <<Buffer/binary, Data/binary>>;
        {error, Reason} -> throw({failed, failure(Reason)})
    end.

%% how we tell where the body ends
framing(Method, Status, Headers) ->
    Values = fun(Wanted) ->
        [string:lowercase(Value) || {Name, Value} <- Headers, string:lowercase(Name) =:= Wanted]
    end,
    Chunked = lists:any(fun(Value) -> string:find(Value, <<"chunked">>) =/= nomatch end,
                        Values(<<"transfer-encoding">>)),
    if
        Method =:= <<"HEAD">>; Status =:= 204; Status =:= 304; Status < 200 -> none;
        Chunked -> {chunked, size};
        true -> length_of(Values(<<"content-length">>))
    end.

%% a server may say the length more than once, if it always says the same
length_of(Values) ->
    Said = [string:trim(Value) || Value <- binary:split(iolist_to_binary(lists:join(",", Values)),
                                                        <<",">>, [global])],
    case lists:usort(Said) of
        [One] ->
            case re:run(One, "^[0-9]+$", [{capture, none}]) of
                match -> {length, binary_to_integer(One)};
                nomatch -> until_close
            end;
        _ ->
            throw({failed, <<"HPE_UNEXPECTED_CONTENT_LENGTH">>})
    end.

%% ---- the body, a piece for each time it is asked for

body(Socket, none, _Buffer) ->
    close(Socket),
    receive {read, From} -> From ! {self(), {ok, done}} end;
body(Socket, Framing, Buffer) ->
    receive {read, From} -> piece(Socket, Framing, Buffer, From) end.

piece(Socket, Framing, Buffer, From) ->
    case take(Framing, Buffer) of
        {bytes, Bytes, Next, Rest} ->
            From ! {self(), {ok, {bytes, Bytes}}},
            body(Socket, Next, Rest);
        done ->
            From ! {self(), {ok, done}};
        {failed, Code} ->
            From ! {self(), {error, {failure, Code}}};
        more ->
            case recv(Socket) of
                {ok, Data} ->
                    piece(Socket, Framing, <<Buffer/binary, Data/binary>>, From);
                {error, closed} when Framing =:= until_close ->
                    From ! {self(), {ok, done}};
                {error, Reason} ->
                    From ! {self(), {error, {failure, failure(Reason)}}}
            end
    end.

%% whether the bytes in hand hold a piece of the body, its end, or not enough
take({length, 0}, _Buffer) ->
    done;
take({length, _}, <<>>) ->
    more;
take({length, Left}, Buffer) ->
    Size = min(Left, byte_size(Buffer)),
    <<Bytes:Size/binary, Rest/binary>> = Buffer,
    {bytes, Bytes, {length, Left - Size}, Rest};
take(until_close, <<>>) ->
    more;
take(until_close, Buffer) ->
    {bytes, Buffer, until_close, <<>>};
take({chunked, {data, _}}, <<>>) ->
    more;
take({chunked, {data, Left}}, Buffer) ->
    Size = min(Left, byte_size(Buffer)),
    <<Bytes:Size/binary, Rest/binary>> = Buffer,
    Next = case Left - Size of
        0 -> {chunked, ending};
        Still -> {chunked, {data, Still}}
    end,
    {bytes, Bytes, Next, Rest};
take({chunked, ending}, <<"\r\n", Rest/binary>>) ->
    take({chunked, size}, Rest);
take({chunked, ending}, Buffer) when Buffer =:= <<>>; Buffer =:= <<"\r">> ->
    more;
take({chunked, ending}, _Buffer) ->
    {failed, <<"HPE_STRICT">>};
take({chunked, Part}, Buffer) ->
    case binary:split(Buffer, <<"\r\n">>) of
        [Line, Rest] when Part =:= size -> chunk(Line, Rest);
        [<<>>, _Rest] -> done;
        [_Trailer, Rest] -> take({chunked, trailers}, Rest);
        [_] when byte_size(Buffer) > ?HEAD_LIMIT -> {failed, <<"HPE_INVALID_CHUNK_SIZE">>};
        [<<>>] -> more;
        %% a server that sends nonsense may not close after it, so we have to
        %% know it from its start
        [Start] when Part =:= size ->
            case chunk_size(string:trim(Start, trailing, "\r")) of
                {ok, _} -> more;
                error -> {failed, <<"HPE_INVALID_CHUNK_SIZE">>}
            end;
        [_] -> more
    end.

chunk(Line, Rest) ->
    case chunk_size(Line) of
        {ok, 0} -> take({chunked, trailers}, Rest);
        {ok, Size} -> take({chunked, {data, Size}}, Rest);
        error -> {failed, <<"HPE_INVALID_CHUNK_SIZE">>}
    end.

chunk_size(Line) ->
    case re:run(Line, "^([0-9a-fA-F]+)(?:;[^\r\n]*)?$",
                [{capture, all_but_first, binary}, dollar_endonly]) of
        {match, [Hex]} -> {ok, binary_to_integer(Hex, 16)};
        nomatch -> error
    end.
