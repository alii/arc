-module(spark_compiled_ffi).
-export([tag/0, pack/1, unpack/1]).

%% what makes the code, lays it out and runs it
-define(MODULES,
        [arc@parser, arc@parser@lexer, arc@compiler, arc@compiler@assemble,
         arc@compiler@const_fold, arc@compiler@emit, arc@compiler@peephole,
         arc@compiler@registers, arc@compiler@scope, arc@compiler@scope_analysis,
         arc@compiler@scope_builder, arc@bytecode@lazy, arc@bytecode@lexical,
         arc@bytecode@line_table, arc@bytecode@opcode, arc@rt@bytecode, arc@module,
         arc@module@graph, arc@module@summary, arc@interp@interpreter, arc@interp@lazy,
         arc_interp_thread_ffi, spark@compiled]).

tag() ->
    Crc = lists:foldl(fun(M, Crc) -> erlang:crc32(Crc, M:module_info(md5)) end, 0, ?MODULES),
    binary:encode_hex(<<Crc:32>>, lowercase).

%% the lowest level is much faster than the usual one, and the names of ops
%% repeat enough for it to make them about as small
pack(Saved) ->
    term_to_binary(Saved, [{compressed, 1}]).

unpack(Bytes) ->
    try {ok, binary_to_term(Bytes, [safe])}
    catch error:badarg -> {error, nil}
    end.
