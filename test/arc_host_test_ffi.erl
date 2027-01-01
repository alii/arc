-module(arc_host_test_ffi).

-export([in_another_process/1]).

in_another_process(Run) ->
    {Pid, Ref} = spawn_monitor(fun() -> exit({gave, Run()}) end),
    receive
        {'DOWN', Ref, process, Pid, {gave, Result}} -> Result;
        {'DOWN', Ref, process, Pid, Reason} -> error(Reason)
    end.
