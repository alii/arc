-module(time_zone_test_ffi).

-export([zones_with_tz/1, is_kept_once/1, is_same_twice/0]).

%% other tests run in this vm, and TZ is for all of it
in_another_vm(Run) ->
    {ok, Peer, _} = peer:start_link(#{connection => standard_io,
                                      args => ["-pa" | code:get_path()]}),
    try Run(fun(M, F, Args) -> peer:call(Peer, M, F, Args) end)
    after peer:stop(Peer)
    end.

zones_with_tz(Names) ->
    in_another_vm(fun(Call) ->
        [begin
            true = Call(os, putenv, ["TZ", binary_to_list(Name)]),
            Call(arc_zoneinfo_ffi, system_time_zone, [])
         end || Name <- Names]
    end).

is_kept_once(Name) ->
    in_another_vm(fun(Call) ->
        true = Call(os, putenv, ["TZ", binary_to_list(Name)]),
        Call(?MODULE, is_same_twice, [])
    end).

is_same_twice() ->
    erts_debug:same(arc_zoneinfo_ffi:system_time_zone(), arc_zoneinfo_ffi:system_time_zone()).
