-module(spark_cli_network_ffi).
-export([interfaces/0, name_servers/0, names_of/1]).

%% each address of the interfaces that are up. The hardware's own addresses come
%% as entries of their own
interfaces() ->
    {ok, All} = net:getifaddrs(all),
    Up = [Entry || #{flags := Flags, addr := _} = Entry <- All,
                   lists:member(up, Flags), lists:member(running, Flags)],
    Macs = #{Name => Mac || #{name := Name, addr := #{family := Link, addr := Mac}} <- Up,
                            Link =:= packet orelse Link =:= link, byte_size(Mac) =:= 6},
    [{interface, unicode:characters_to_binary(Name), text(Ip), netmask(Entry),
      mac(maps:get(Name, Macs, <<0:48>>)), lists:member(loopback, Flags),
      maps:get(scope_id, Address, 0)}
     || #{name := Name, flags := Flags, addr := #{family := Family, addr := Ip} = Address}
            = Entry <- Up,
        Family =:= inet orelse Family =:= inet6].

netmask(#{netmask := #{addr := Mask}}) -> text(Mask);
netmask(#{addr := #{family := inet}}) -> <<"255.255.255.255">>;
netmask(_) -> <<"ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff">>.

text(Ip) -> list_to_binary(inet:ntoa(Ip)).

mac(Bytes) ->
    Pairs = [io_lib:format("~2.16.0b", [Byte]) || <<Byte>> <= Bytes],
    iolist_to_binary(lists:join($:, Pairs)).

name_servers() ->
    case file:read_file("/etc/resolv.conf") of
        {ok, Text} ->
            [Address || Line <- binary:split(Text, <<"\n">>, [global]),
                        [<<"nameserver">>, Address | _] <- [words(Line)]];
        {error, _} -> []
    end.

names_of(Address) ->
    maybe
        {ok, Ip} ?= inet:parse_strict_address(binary_to_list(Address)),
        {ok, Text} ?= file:read_file("/etc/hosts"),
        lists:append([Names || Line <- binary:split(Text, <<"\n">>, [global]),
                               [First | Names] <- [words(hd(binary:split(Line, <<"#">>)))],
                               inet:parse_address(binary_to_list(First)) =:= {ok, Ip}])
    else
        {error, _} -> []
    end.

words(Line) -> [Word || Word <- re:split(Line, "\\s+"), Word =/= <<>>].
