-module(spark_test_ffi).
-export([main/0, note/1, notes/0, keep/1, kept/0, stash/2, unstash/1, outside_calls/0]).

main() ->
    Modules = [list_to_atom(filename:rootname(F))
               || F <- filelib:wildcard("*.gleam", "test")],
    Tests = [{M, F} || M <- Modules,
                       {F, 0} <- M:module_info(exports),
                       lists:suffix("_test", atom_to_list(F))],
    Failed = lists:filter(fun({M, F}) ->
        empty_mailbox(),
        try M:F() of
            _ -> false
        catch Class:Reason:Stack ->
            io:format("FAIL ~s:~s~n  ~p:~p~n  ~p~n",
                      [M, F, Class, Reason, Stack]),
            true
        end
    end, Tests),
    io:format("~p passed, ~p failed~n",
              [length(Tests) - length(Failed), length(Failed)]),
    case Failed of
        [] -> nil;
        _ -> erlang:halt(1)
    end.

%% the calls in spark's own modules that would touch the machine without asking
%% through Io
outside_calls() ->
    Names = [begin
        Path = filename:rootname(File),
        case filename:extension(File) of
            ".erl" -> filename:basename(Path);
            ".gleam" -> string:replace(Path, "/", "@", all)
        end
    end || File <- filelib:wildcard("**/*.{gleam,erl}", "src")],
    Outside = [file, prim_file, filelib, os, socket, gen_tcp, gen_udp, ssl,
               httpc, inet, inet_res, io, simplifile, 'gleam@io',
               'arc@module@file_loader'],
    lists:append([begin
        Module = list_to_atom(lists:flatten(Name)),
        {ok, {_, [{imports, Imports}]}} =
            beam_lib:chunks(code:which(Module), [imports]),
        [iolist_to_binary(io_lib:format("~s calls ~s:~s", [Module, M, F]))
         || {M, F, _} <- Imports,
            lists:member(M, Outside) orelse {M, F} =:= {erlang, open_port},
            {M, F} =/= {'arc@module@file_loader', file_resolve},
            {M, F} =/= {'arc@module@file_loader', source_of}]
    end || Name <- Names]).

%% every test runs in this process, so it starts without what the last one left
empty_mailbox() ->
    receive _ -> empty_mailbox() after 0 -> ok end.

note(Term) ->
    self() ! {spark_test_note, Term},
    nil.

notes() ->
    receive {spark_test_note, Term} -> [Term | notes()]
    after 0 -> []
    end.

keep(Term) ->
    self() ! {spark_test_keep, Term},
    nil.

kept() ->
    receive {spark_test_keep, Term} -> [Term | kept()]
    after 0 -> []
    end.

%% puts things by under a key. unstash takes them back one at a time, oldest
%% first
stash(Key, Term) ->
    self() ! {spark_test_stash, Key, Term},
    nil.

unstash(Key) ->
    receive {spark_test_stash, Key, Term} -> {ok, Term}
    after 0 -> {error, nil}
    end.
