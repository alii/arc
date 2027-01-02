%% which modules are in memory, and when they get there
-module(spark_cli_modules_ffi).
-export([preload/0, load_apart/0, build/0]).
-export([undefined_function/3, undefined_lambda/3, breakpoint/3, raise_undef_exception/3]).

-include_lib("kernel/include/file.hrl").

%% what few programs use: these modules, and all of the library that formats
%% dates. The rest is loaded before the program starts, as loading many at once
%% takes less work
-define(RARELY_USED, [
    'spark_cli@watch', spark_cli_watch_ffi,
    arc_regex_charset, arc_regex_prop_tables_ffi, arc_regex_props_ffi, arc_regex_uni17_ffi,
    arc_regex_vclass, arc_rt_call_ic_ffi, arc_rt_layout_root_ffi, arc_rt_obj_ic_ffi, arc_rt_sab_ffi,
    arc_rt_uri_ffi, arc_test_ffi, arc_wasm_ffi, 'arc@dis', 'arc@internal@gregorian',
    'arc@internal@temporal_calendar', 'arc@internal@temporal_calendar_data',
    'arc@internal@tree_array', 'arc@interp@eval', 'arc@interp@kernel', 'arc@interp@using',
    'arc@module@dynamic_import', 'arc@module@file_loader', 'arc@module@import_hook',
    'arc@module@registry', 'arc@parser@error', 'arc@parser@regex_error',
    'arc@rt@builtins@array_from_async', 'arc@rt@builtins@async_from_sync',
    'arc@rt@builtins@atomics', 'arc@rt@builtins@data_view', 'arc@rt@builtins@date',
    'arc@rt@builtins@date_parse', 'arc@rt@builtins@disposable_stack', 'arc@rt@builtins@intl',
    'arc@rt@builtins@intl_casing', 'arc@rt@builtins@intl_collate', 'arc@rt@builtins@intl_date_time',
    'arc@rt@builtins@intl_format', 'arc@rt@builtins@intl_locale', 'arc@rt@builtins@intl_segment',
    'arc@rt@builtins@intl_timezone', 'arc@rt@builtins@json_error', 'arc@rt@builtins@options',
    'arc@rt@builtins@shadow_realm', 'arc@rt@builtins@temporal', 'arc@rt@builtins@temporal_common',
    'arc@rt@builtins@temporal_diff', 'arc@rt@builtins@temporal_duration',
    'arc@rt@builtins@temporal_fields', 'arc@rt@builtins@temporal_instant',
    'arc@rt@builtins@temporal_iso', 'arc@rt@builtins@temporal_options',
    'arc@rt@builtins@temporal_plain_date', 'arc@rt@builtins@temporal_plain_date_time',
    'arc@rt@builtins@temporal_plain_month_day', 'arc@rt@builtins@temporal_plain_time',
    'arc@rt@builtins@temporal_plain_year_month', 'arc@rt@builtins@temporal_rounding',
    'arc@rt@builtins@temporal_time_zone', 'arc@rt@builtins@temporal_zoned_date_time',
    'arc@rt@builtins@temporal_zoned_ops', 'arc@rt@builtins@uint8_codec', 'arc@rt@env',
    'arc@rt@inspect', 'arc@rt@intl_data', 'arc@rt@unicode_case', 'arc@rt@utf8', 'arc@time_zone',
    filepath, 'gleam@dynamic@decode', 'gleam@uri', node_tests, node_tests_ffi, rt_helpers_ffi,
    simplifile, simplifile_erl, spark_brotli_decode_ffi, spark_brotli_encode_ffi,
    spark_brotli_words_ffi, 'spark_cli@@main', 'spark_cli@files', 'spark_cli@handles',
    spark_cli_http_ffi, 'spark_cli@load', spark_cli_load_ffi, spark_cli_network_ffi,
    spark_deflate_ffi, spark_idna, spark_idna_tables, spark_inflate_ffi, 'spark@js',
    spark_test_ffi, 'spark@wasm@code', spark_wasm_code_ffi, 'spark@wasm@decode', spark_wasm_ffi,
    'spark@wasm@instance', 'spark@wasm@link', 'spark@wasm@lower', spark_wasm_memory_ffi,
    'spark@wasm@module', spark_wasm_numbers_ffi, 'spark@wasm@ops', spark_zlib_ffi,
    test262_exec_ffi,
    wpt, wpt_ffi
]).

%% What the vm allocates to load a module is freed once all those loaded with it
%% are in place, but seldom goes back to the system. So only a few go together
preload() ->
    load_apart(),
    Names = [filename:basename(Beam, ".beam") || Beam <- beams()],
    load([list_to_atom(Name) || Name <- Names, not lists:prefix("glintl", Name)] -- ?RARELY_USED).

load([]) -> nil;
load(Modules) ->
    {Now, Later} = lists:split(min(32, length(Modules)), Modules),
    _ = code:ensure_modules_loaded(Now),
    load(Later).

%% A process that calls a module which isn't loaded yet loads it and then goes
%% through all of its own memory, which is slow once a big script is in there.
%% From here on this one leaves the loading to another process
load_apart() ->
    {module, ?MODULE} = code:ensure_loaded(?MODULE),
    _ = process_flag(error_handler, ?MODULE),
    nil.

undefined_function(Module, Name, Arguments) ->
    fetch(Module),
    error_handler:undefined_function(Module, Name, Arguments).

undefined_lambda(Module, Function, Arguments) ->
    fetch(Module),
    error_handler:undefined_lambda(Module, Function, Arguments).

breakpoint(Module, Name, Arguments) ->
    error_handler:breakpoint(Module, Name, Arguments).

raise_undef_exception(Module, Name, Arguments) ->
    error_handler:raise_undef_exception(Module, Name, Arguments).

%% what is wrong with a module that can't be loaded comes out when the vm's own
%% handler tries it again
fetch(Module) ->
    {Pid, Monitor} = spawn_monitor(fun() -> fetch_code(Module) end),
    receive {'DOWN', Monitor, process, Pid, _} -> ok end.

%% Erlang would read the whole file, and most of it can be what only its debugger
%% uses: 20 of the 25 MB that hold how each language writes a date
fetch_code(Module) ->
    case code:where_is_file(atom_to_list(Module) ++ ".beam") of
        non_existing -> nil;
        Beam ->
            {ok, File} = file:open(Beam, [read, raw, binary]),
            Code = read_code(File),
            ok = file:close(File),
            load_code(Module, Beam, Code)
    end.

load_code(Module, _Beam, compressed) -> code:ensure_loaded(Module);
load_code(Module, Beam, Code) ->
    case code:prepare_loading([{Module, Beam, Code}]) of
        {ok, Prepared} -> code:finish_loading(Prepared);
        {error, _} = Error -> Error
    end.

%% a module's file has a size, and parts that each have a name and a size
read_code(File) ->
    case file:read(File, 12) of
        {ok, <<"FOR1", Size:32, "BEAM">>} ->
            Code = [read_range(File, Range) || Range <- code_ranges(File, 12, 12, Size + 8)],
            iolist_to_binary(["FOR1", <<(iolist_size(Code) + 4):32>>, "BEAM" | Code]);
        {ok, _} -> compressed
    end.

read_range(File, {From, To}) ->
    {ok, Read} = file:pread(File, From, To - From),
    Read.

%% from where to where there is something other than what the debugger uses
code_ranges(_File, From, End, End) -> [{From, End} || From < End];
code_ranges(File, From, At, End) ->
    {ok, <<Name:4/binary, Size:32>>} = file:pread(File, At, 8),
    Next = At + 8 + (Size + 3) band bnot 3,
    case Name of
        <<"Dbgi">> -> [{From, At} | code_ranges(File, Next, Next, End)];
        _ -> code_ranges(File, From, Next, End)
    end.

%% what tells this build from any other
build() ->
    [erlang:system_info(version)
     | [begin
            {ok, #file_info{size = Size, mtime = Changed}} =
                file:read_file_info(Beam, [raw, {time, posix}]),
            <<Size:64, Changed:64>>
        end || Beam <- beams()]].

beams() ->
    Packages = filename:dirname(filename:dirname(filename:dirname(code:which(?MODULE)))),
    filelib:wildcard(filename:join(Packages, "*/ebin/*.beam")).
