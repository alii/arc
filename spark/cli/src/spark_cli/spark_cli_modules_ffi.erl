%% which modules are in memory, and when they get there
-module(spark_cli_modules_ffi).
-export([preload_first/0, preload/0, load_apart/0, build/0]).
-export([undefined_function/3, undefined_lambda/3, breakpoint/3, raise_undef_exception/3]).

-include_lib("kernel/include/file.hrl").

%% what some programs do without. The rest is loaded before the program starts, as loading many at
%% once takes less work
-define(NOT_ALWAYS_USED, [
    'arc@bytecode@error_kind', 'arc@bytecode@lazy', 'arc@bytecode@line_table',
    'arc@bytecode@names', 'arc@bytecode@packed_ops', 'arc@bytecode@symbol', 'arc@dis',
    'arc@hints', 'arc@internal@bytes', 'arc@internal@clock', 'arc@internal@gregorian',
    'arc@internal@int_math', 'arc@internal@temporal_calendar',
    'arc@internal@temporal_calendar_data', 'arc@internal@tree_array',
    'arc@internal@tuple_array', 'arc@internal@unsafe', 'arc@internal@utf16',
    'arc@interp@kernel', 'arc@interp@lazy', 'arc@interp@park', 'arc@interp@using',
    'arc@module', 'arc@module@dynamic_import', 'arc@module@file_loader', 'arc@module@graph',
    'arc@module@import_hook', 'arc@module@linkable', 'arc@module@loader',
    'arc@module@registry', 'arc@module@specifier', 'arc@module@summary', 'arc@parser@error',
    'arc@parser@regex', 'arc@parser@regex_error', 'arc@rt@arena', 'arc@rt@async_loop',
    'arc@rt@builtins@array_from', 'arc@rt@builtins@array_from_async',
    'arc@rt@builtins@array_sort', 'arc@rt@builtins@async_from_sync', 'arc@rt@builtins@atomics',
    'arc@rt@builtins@collections', 'arc@rt@builtins@console', 'arc@rt@builtins@data_view',
    'arc@rt@builtins@date', 'arc@rt@builtins@date_parse', 'arc@rt@builtins@disposable_stack',
    'arc@rt@builtins@function', 'arc@rt@builtins@generator', 'arc@rt@builtins@global_fns',
    'arc@rt@builtins@intl', 'arc@rt@builtins@intl_casing', 'arc@rt@builtins@intl_collate',
    'arc@rt@builtins@intl_date_time', 'arc@rt@builtins@intl_format',
    'arc@rt@builtins@intl_locale', 'arc@rt@builtins@intl_memo', 'arc@rt@builtins@intl_segment',
    'arc@rt@builtins@intl_timezone', 'arc@rt@builtins@iter_protocol',
    'arc@rt@builtins@iterator', 'arc@rt@builtins@json', 'arc@rt@builtins@json_callback',
    'arc@rt@builtins@json_error', 'arc@rt@builtins@json_keys', 'arc@rt@builtins@json_revive',
    'arc@rt@builtins@json_write', 'arc@rt@builtins@math', 'arc@rt@builtins@options',
    'arc@rt@builtins@promise', 'arc@rt@builtins@reflect', 'arc@rt@builtins@set',
    'arc@rt@builtins@shadow_realm', 'arc@rt@builtins@sorting', 'arc@rt@builtins@substitution',
    'arc@rt@builtins@symbol', 'arc@rt@builtins@temporal', 'arc@rt@builtins@temporal_common',
    'arc@rt@builtins@temporal_diff', 'arc@rt@builtins@temporal_duration',
    'arc@rt@builtins@temporal_fields', 'arc@rt@builtins@temporal_instant',
    'arc@rt@builtins@temporal_iso', 'arc@rt@builtins@temporal_options',
    'arc@rt@builtins@temporal_plain_date', 'arc@rt@builtins@temporal_plain_date_time',
    'arc@rt@builtins@temporal_plain_month_day', 'arc@rt@builtins@temporal_plain_time',
    'arc@rt@builtins@temporal_plain_year_month', 'arc@rt@builtins@temporal_rounding',
    'arc@rt@builtins@temporal_time_zone', 'arc@rt@builtins@temporal_zoned_date_time',
    'arc@rt@builtins@temporal_zoned_ops', 'arc@rt@builtins@uint8_codec',
    'arc@rt@builtins@weak', 'arc@rt@env', 'arc@rt@gather', 'arc@rt@inspect',
    'arc@rt@integrity', 'arc@rt@intl_data', 'arc@rt@js_string', 'arc@rt@limits',
    'arc@rt@realm', 'arc@rt@sab', 'arc@rt@temporal_data', 'arc@rt@typed_elements',
    'arc@rt@unicode_case', 'arc@rt@utf8', 'arc@rt@wire', 'arc@script', 'arc@time_zone',
    'arc@wasm@playground', 'arc@zoneinfo', arc_clock_ffi, arc_interp_sort_ffi, arc_number_ffi,
    arc_parser_ffi, arc_regex_charset, arc_regex_prop_tables_ffi, arc_regex_props_ffi,
    arc_regex_uni17_ffi, arc_regex_vclass, arc_rt_async_ffi, arc_rt_bytecode_ffi,
    arc_rt_call_ic_ffi, arc_rt_codec_ffi, arc_rt_collate_ffi, arc_rt_copied_realm_ffi,
    arc_rt_data_view_ffi, arc_rt_date_ffi, arc_rt_decimal_ffi, arc_rt_float_ffi, arc_rt_gather_ffi,
    arc_rt_in_order_ffi, arc_rt_intl_memo_ffi, arc_rt_json_ffi, arc_rt_json_write_ffi,
    arc_rt_layout_root_ffi, arc_rt_number_sort_ffi, arc_rt_obj_ic_ffi, arc_rt_sab_ffi,
    arc_rt_to_primitive_ffi, arc_rt_typed_elements_ffi, arc_rt_typed_regions_ffi,
    arc_rt_typed_search_ffi, arc_rt_uri_ffi, arc_rt_v8_format_ffi, arc_test_ffi, arc_unicode_ffi,
    arc_wasm_ffi,
    filepath, filepath_ffi, 'gleam@bit_array', 'gleam@bytes_tree', 'gleam@dynamic',
    'gleam@dynamic@decode', 'gleam@erlang@application', 'gleam@erlang@atom',
    'gleam@erlang@charlist', 'gleam@erlang@node', 'gleam@erlang@port',
    'gleam@erlang@reference', 'gleam@float', 'gleam@function', 'gleam@io', 'gleam@order',
    'gleam@pair', 'gleam@string_tree', 'gleam@time@calendar', 'gleam@time@duration',
    'gleam@time@timestamp', 'gleam@uri', gleam_time_ffi, node_tests, node_tests_ffi,
    rt_helpers_ffi, simplifile, simplifile_erl, 'spark@builtin', 'spark@http_parser',
    'spark@js', 'spark@platform', 'spark@syntax', spark_brotli_decode_ffi,
    spark_brotli_encode_ffi, spark_brotli_words_ffi, 'spark_cli@@main', 'spark_cli@files',
    'spark_cli@handles', 'spark_cli@load', 'spark_cli@terminal', 'spark_cli@watch',
    spark_cli_http_ffi, spark_cli_load_ffi, spark_cli_network_ffi, spark_cli_watch_ffi,
    spark_crypto_ffi, spark_deflate_ffi, spark_idna, spark_idna_tables, spark_inflate_ffi,
    spark_test_ffi, spark_url_ffi, 'spark@wasm@code', 'spark@wasm@decode', 'spark@wasm@instance',
    'spark@wasm@link', 'spark@wasm@lower', 'spark@wasm@module', 'spark@wasm@ops',
    spark_wasm_code_ffi, spark_wasm_ffi, spark_wasm_memory_ffi, spark_wasm_numbers_ffi,
    spark_zlib_ffi, test262_exec_ffi, wpt, wpt_ffi
]).

%% what it takes to read spark's builtins with everything set up, besides spark
-define(USED_FIRST, [
    'arc@engine', 'arc@host', 'arc@host_hooks', 'arc@internal@ordered_entries',
    'arc@interp@entry', 'arc@rt@builtins', 'arc@rt@gc', 'arc@rt@snapshot', 'arc@rt@store',
    'arc@rt@types', arc_rt_arena_ffi, arc_rt_callees_ffi, arc_rt_gc_ffi, arc_rt_job_queue_ffi,
    arc_rt_js_string_ffi, arc_rt_prop_map_ffi, arc_rt_snapshot_ffi, arc_rt_store_ffi,
    arc_rt_val_ffi, arc_time_zone_ffi, arc_tree_array_ffi, 'gleam@dict', 'gleam@int',
    'gleam@list', 'gleam@option', 'gleam@result', 'gleam@set'
]).

%% every vm starts with these, which are for its own shell. What they took up
%% goes to the modules loaded next
-define(NEVER_USED, [erl_parse, erl_lint, erl_eval]).

unload(Module) -> code:delete(Module) andalso code:soft_purge(Module).

preload_first() ->
    lists:foreach(fun unload/1, ?NEVER_USED),
    load_apart(),
    ok = code:add_pathsa([Folder || {_, Folder} <- folders()]),
    load([Module || {Name, _} = Module <- modules(),
                    lists:member(Name, ?USED_FIRST)
                        orelse lists:prefix("spark", atom_to_list(Name))]),
    erlang:garbage_collect(),
    nil.

preload() -> load(modules()).

%% those that most programs use and that aren't loaded yet, with their files
modules() ->
    [{Name, Beam}
     || Beam <- beams(), Name <- [list_to_atom(filename:basename(Beam, ".beam"))],
        not lists:member(Name, ?NOT_ALWAYS_USED), not erlang:module_loaded(Name)].

%% What the vm allocates to load a module is freed once all those loaded with it
%% are in place, but seldom goes back to the system, and a program that needs much
%% memory soon after gets new memory all the same. So only a few go together, and in
%% a process of their own, which keeps none of the files.
%%
%% The files are read here. Erlang would look for each module in every package, with
%% several processes taking turns
load([]) -> nil;
load(Modules) ->
    {Now, Later} = lists:split(min(8, length(Modules)), Modules),
    {Pid, Monitor} = spawn_monitor(fun() -> load_files(Now) end),
    receive {'DOWN', Monitor, process, Pid, _} -> load(Later) end.

%% what is wrong with a module that can't be loaded comes out when a program calls it
load_files(Modules) ->
    case code:prepare_loading([{Name, Beam, read(Beam)} || {Name, Beam} <- Modules]) of
        {ok, Prepared} -> code:finish_loading(Prepared);
        {error, _} = Error -> Error
    end.

read(Beam) ->
    {ok, Code} = file:read_file(Beam, [raw]),
    Code.

%% A process that calls a module which isn't loaded yet loads it and then goes
%% through all of its own memory, which is slow once a big script is in there.
%% From here on this one leaves the loading to another process
load_apart() ->
    {module, ?MODULE} = code:ensure_loaded(?MODULE),
    _ = process_flag(error_handler, ?MODULE),
    hold_back(),
    nil.

%% a file that is open only so that a module can still be read once a program can't open
%% any more files
hold_back() ->
    case file:open("/dev/null", [read, raw]) of
        {ok, File} -> put(held_back, File);
        {error, _} = Error -> Error
    end.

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
    fetch_in_another(Module),
    erlang:module_loaded(Module) orelse
        case erase(held_back) of
            undefined -> ok;
            File ->
                ok = file:close(File),
                fetch_in_another(Module),
                hold_back()
        end.

fetch_in_another(Module) ->
    {Pid, Monitor} = spawn_monitor(fun() -> fetch_code(Module) end),
    receive {'DOWN', Monitor, process, Pid, _} -> ok end.

%% Erlang would read the whole file, and most of it can be what only its debugger
%% uses: 20 of the 25 MB that hold how each language writes a date
fetch_code(Module) ->
    case code:where_is_file(atom_to_list(Module) ++ ".beam") of
        non_existing -> nil;
        Beam ->
            case file:open(Beam, [read, raw, binary]) of
                {ok, File} ->
                    Code = read_code(File),
                    ok = file:close(File),
                    load_code(Module, Beam, Code);
                {error, _} = Error -> Error
            end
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

%% without the library that formats dates, which has more files than all the rest.
%% Programs find those when they need them, and setting spark up doesn't
beams() ->
    [filename:join(Folder, File)
     || {Name, Folder} <- folders(), Name =/= "glintl",
        {ok, Files} <- [file:list_dir(Folder)],
        File <- lists:sort(Files), lists:suffix(".beam", File)].

%% where the modules of each package are
folders() ->
    Packages = filename:dirname(filename:dirname(filename:dirname(code:which(?MODULE)))),
    {ok, Names} = file:list_dir(Packages),
    [{Name, filename:join([Packages, Name, "ebin"])} || Name <- lists:sort(Names)].
