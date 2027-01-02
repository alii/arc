-module(spark_test_ffi).
-export([main/0, note/1, notes/0, keep/1, kept/0, stash/2, unstash/1, outside_calls/0,
         asked_of_machine/1, sleep/1]).
-export([start_zlib/1, feed_zlib/3, tune_zlib/3, close_zlib/1]).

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

%% the calls in spark's own modules that would touch the machine, or read
%% anything from it, without asking through Io
outside_calls() ->
    Names = [begin
        Path = filename:rootname(File),
        case filename:extension(File) of
            ".erl" -> filename:basename(Path);
            ".gleam" -> string:replace(Path, "/", "@", all)
        end
    end || File <- filelib:wildcard("**/*.{gleam,erl}", "src")],
    lists:append([begin
        Module = list_to_atom(lists:flatten(Name)),
        {ok, {_, [{imports, Imports}]}} =
            beam_lib:chunks(code:which(Module), [imports]),
        [iolist_to_binary(io_lib:format("~s calls ~s:~s/~b", [Module, M, F, A]))
         || {M, F, A} <- Imports, outside(M, F), not for_embedder(Module, M, F, A)]
    end || Name <- Names]).

%% `spark/crypto/work.perform` is there for an embedder to answer with, and these
%% give it random numbers. With a third argument generate_key only works out a
%% key's public half
for_embedder('spark@crypto@generate', crypto, strong_rand_bytes, 1) -> true;
for_embedder('spark@crypto@prime', crypto, strong_rand_bytes, 1) -> true;
for_embedder('spark@crypto@signing', crypto, strong_rand_bytes, 1) -> true;
for_embedder(spark_keys_ffi, crypto, generate_key, 2) -> true;
for_embedder(_, crypto, generate_key, 3) -> true;
for_embedder(spark_keys_ffi, crypto, sign, _) -> true;
for_embedder(_, _, _, _) -> false.

outside('arc@module@file_loader', F) -> not lists:member(F, [file_resolve, source_of]);
outside('arc@host_hooks', default) -> true;
outside('arc@engine', new) -> true;
outside('gleam@list', F) -> lists:member(F, [shuffle, sample]);
outside(M, random) when M =:= 'gleam@float'; M =:= 'gleam@int' -> true;
outside(erlang, F) -> lists:member(F, [open_port, halt | erlang_reads()]);
outside(crypto, F) ->
    not lists:member(F, [hash, hash_xof, hash_info, hash_init, hash_update, hash_final,
                         hash_final_xof, hash_equals, mac, pbkdf2_hmac, exor,
                         crypto_one_time, crypto_one_time_aead, mod_pow, compute_key,
                         public_encrypt, private_decrypt, verify]);
outside(M, _) ->
    lists:member(M, [application, code, init, io, ssl, httpc, simplifile, 'gleam@io',
                     'gleam@erlang@process', 'arc@zoneinfo', 'arc@internal@clock'
                     | machine_modules()]).

machine_modules() ->
    [file, prim_file, filelib, os, socket, gen_tcp, gen_udp, inet, inet_res, rand, timer].

erlang_reads() ->
    [system_time, monotonic_time, timestamp, now, date, time, localtime,
     universaltime, memory, statistics, node].

sleep(Ms) -> receive after Ms -> nil end.

%% runs a function and says what it and all it calls, the engine too, asked the
%% machine
asked_of_machine(Fun) ->
    Program = self(),
    Listener = spawn_link(fun() -> heard(Program, []) end),
    %% loading a module reads its file, so they are all loaded before
    ok = load_everything(),
    Patterns = [{M, '_', '_'} || M <- machine_modules()]
        ++ [{crypto, strong_rand_bytes, '_'}, {crypto, generate_key, 2}]
        ++ [{erlang, F, '_'} || F <- erlang_reads()],
    [begin
        code:ensure_loaded(M),
        erlang:trace_pattern(Pattern, true, [global])
     end || {M, _, _} = Pattern <- Patterns],
    erlang:trace(self(), true, [call, set_on_spawn, {tracer, Listener}]),
    Result = Fun(),
    erlang:trace(self(), false, [call, set_on_spawn]),
    [erlang:trace_pattern(Pattern, false, [global]) || Pattern <- Patterns],
    Done = erlang:trace_delivered(self()),
    receive {trace_delivered, Program, Done} -> ok end,
    Listener ! {finish, Program},
    receive {Listener, Calls} -> {Result, lists:usort(Calls)} end.

load_everything() ->
    Built = filename:dirname(filename:dirname(filename:dirname(code:which(?MODULE)))),
    Beams = filelib:wildcard(filename:join(Built, "*/ebin/*.beam")),
    lists:foreach(fun(Beam) ->
        code:ensure_loaded(list_to_atom(filename:basename(Beam, ".beam")))
    end, Beams).

heard(Program, Calls) ->
    receive
        {trace, _, call, {M, F, Args}} ->
            Arity = case Args of N when is_integer(N) -> N; _ -> length(Args) end,
            heard(Program, [iolist_to_binary(io_lib:format("~s:~s/~b", [M, F, Arity])) | Calls]);
        {finish, Program} -> Program ! {self(), Calls};
        _ -> heard(Program, Calls)
    end.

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

%% compressed streams, numbered from 200
start_zlib(Stream) ->
    {ok, Opened} = spark_zlib_ffi:open(Stream),
    Fd = 200 + length([open || {{zlib, _}, _} <- get()]),
    put({zlib, Fd}, Opened),
    Fd.

feed_zlib(Fd, Data, Flush) -> spark_zlib_ffi:feed(get({zlib, Fd}), Data, Flush).

tune_zlib(Fd, Level, Strategy) ->
    ok = spark_zlib_ffi:tune(get({zlib, Fd}), Level, Strategy),
    nil.

close_zlib(Fd) ->
    ok = spark_zlib_ffi:close(get({zlib, Fd})),
    put({zlib, Fd}, closed),
    nil.
