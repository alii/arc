%% a saved engine is what sets it apart from the one every engine starts as, so
%% it only loads next to the very same start and the very same build of arc, which
%% the fingerprint sees to.
%% erlang's own format writes a term out again wherever it is pointed at, so what
%% many cells share goes in once here: a function's code, its ops, and the
%% offsets of a shape. It is in several parts, as reading one leaves much behind
%% that can go before the next
%% we don't pass [safe], so only decode bytes this library produced
-module(arc_rt_snapshot_ffi).
-export([build/0, encode/3, decode/3]).

-include("arc_rt_layout.hrl").

-define(TAG, "arc-engine").
-define(TERM_TAG, arc_snapshot).
-define(IS_KEY(Term), (tuple_size(Term) =:= 3 andalso element(1, Term) =:= ?KEY_NAMED)).
%% how many templates a part has
-define(BLOCK, 64).

%% Start and Image are {Cells, NextId, Shapes, Rest}, Start's cells an arena and
%% the image's the ones that differ, as {Id, Cell}
encode(Build, Start, {Cells, NextId, Shapes, Rest}) ->
    {StartCells, StartNext, StartShapes, StartRest} = Start,
    {Packed, {Places, Values, _, Templates}} =
        lists:mapfoldl(
            fun({Id, Cell}, Code) when Id < StartNext ->
                   {{Id, changes(Cell, arc_rt_arena_ffi:probe(Id, StartCells))}, Code};
               ({Id, Cell}, Code) ->
                   {Cell1, Code1} = pack_cell(Cell, Shapes, Code),
                   {{Id, Cell1}, Code1}
            end, {#{}, #{}, #{}, []}, Cells),
    {Ops, Keys} = lists:mapfoldl(fun pack_op/2, #{}, in_order(Places)),
    Blocks = blocks(lists:reverse(Templates)),
    Parts = [{?TERM_TAG, in_order(Keys), Ops, in_order(Values), length(Blocks)}
             | Blocks] ++ [{Packed, NextId, changes(Shapes, StartShapes), changes(Rest, StartRest)}],
    iolist_to_binary([?TAG, fingerprint(Build, Start) | [part(Part) || Part <- Parts]]).

blocks([]) -> [];
blocks(Templates) ->
    {Block, More} = lists:split(min(?BLOCK, length(Templates)), Templates),
    [[T || {_, T} <- Block] | blocks(More)].

part(Term) ->
    Bytes = term_to_binary(Term),
    [<<(byte_size(Bytes)):32>>, Bytes].

read_part(<<Size:32, Bytes:Size/binary, More/binary>>) -> {binary_to_term(Bytes), More};
read_part(_) -> error(badarg).

%% error atoms mirror snapshot.DeserializeError constructors
decode(Build, Start, <<?TAG, Print:16/binary, Bytes/binary>>) ->
    try fingerprint(Build, Start) =:= Print andalso unpack(Start, Bytes) of
        false -> {error, incompatible_snapshot};
        Parts -> {ok, Parts}
    catch
        error:badarg -> {error, incompatible_snapshot}
    end;
decode(_, _, <<?TAG, _/binary>>) -> {error, incompatible_snapshot};
decode(_, _, _) -> {error, malformed_binary}.

unpack({StartCells, StartNext, StartShapes, StartRest}, Bytes) ->
    {Code, Last} = unpack_code(read_part(Bytes)),
    {{Packed, NextId, Shapes, Rest}, _} = read_part(Last),
    Shapes1 = with_changes(StartShapes, Shapes),
    {Cells, _} = lists:foldl(
        fun({Id, Changes}, {Arena, Seen}) when Id < StartNext ->
               Cell = with_changes(arc_rt_arena_ffi:probe(Id, StartCells), Changes),
               {arc_rt_arena_ffi:set(Id, Cell, Arena), Seen};
           ({Id, Packed1}, {Arena, Seen}) ->
               {Cell, Seen1} = unpack_cell(Packed1, Shapes1, Code, Seen),
               {arc_rt_arena_ffi:set(Id, Cell, Arena), Seen1}
        end, {StartCells, #{}}, Packed),
    {Cells, NextId, Shapes1, with_changes(StartRest, Rest)}.

%% of arc's build, and of everything in an engine that has run nothing. One
%% without builtins has nothing of its own that could differ
fingerprint(Build, {_, 0, _, _}) -> erlang:md5(Build);
fingerprint(Build, Start) ->
    Made = arc_rt_store_ffi:once_for_start(
        ?MODULE, fun() -> erlang:md5(term_to_binary(Start, [deterministic])) end),
    erlang:md5([Build, Made]).

%% what tells this build of arc from any other: the code of all its modules. Any
%% of them may have a say in what an engine is made of or in what that means
build() ->
    {Modules, Waiting} = case persistent_term:get(?MODULE, none) of
        none -> modules();
        Known -> Known
    end,
    erlang:md5([case erlang:module_loaded(M) of
                    false when is_map_key(M, Waiting) -> map_get(M, Waiting);
                    _ -> M:module_info(md5)
                end || M <- Modules]).

%% the names of arc's modules, and what those have that aren't loaded. Many never
%% are, and loading them for this would keep them all in memory, so it comes from
%% their files. They are read in a process of its own, whose end frees them
modules() ->
    {Reader, Ref} = spawn_monitor(fun() -> exit({modules, read_modules()}) end),
    receive
        {'DOWN', Ref, process, Reader, {modules, Modules}} ->
            persistent_term:put(?MODULE, Modules),
            Modules;
        {'DOWN', Ref, process, Reader, Reason} -> error(Reason)
    end.

%% one that only erlang's loader can read, out of an archive, gets loaded after all
read_modules() ->
    Folder = filename:dirname(code:where_is_file(?MODULE_STRING ".beam")),
    {ok, Files} = erl_prim_loader:list_dir(Folder),
    Modules = [list_to_atom(filename:basename(File, ".beam"))
               || File <- lists:sort(Files), filename:extension(File) =:= ".beam"],
    Waiting = [{M, filename:join(Folder, atom_to_list(M) ++ ".beam")}
               || M <- Modules, not erlang:module_loaded(M)],
    {Modules, #{M => Md5 || {M, File} <- Waiting, {ok, Md5} <- [md5_of(File)]}}.

md5_of(File) ->
    %% so that only one file is in memory at a time
    erlang:garbage_collect(),
    maybe
        {ok, Code} ?= file:read_file(File, [raw]),
        {ok, code:module_md5(Code)}
    end.

%% how to make New from Old, naming only the parts that differ
changes(Same, Same) -> same;
changes(New, Old) when is_tuple(New), tuple_size(New) =:= tuple_size(Old), New =/= {} ->
    {parts, [{I, changes(element(I, New), element(I, Old))}
             || I <- lists:seq(1, tuple_size(New)), element(I, New) =/= element(I, Old)]};
changes(New, Old) when is_map(New), is_map(Old) ->
    Put = maps:filtermap(
        fun(K, V) ->
            case Old of
                #{K := V} -> false;
                #{K := Was} -> {true, changes(V, Was)};
                _ -> {true, {is, V}}
            end
        end, New),
    {entries, maps:keys(maps:without(maps:keys(New), Old)), Put};
changes(New, _) -> {is, New}.

with_changes(Old, same) -> Old;
with_changes(_, {is, New}) -> New;
with_changes(Old, {parts, Parts}) ->
    lists:foldl(fun({I, Part}, T) -> setelement(I, T, with_changes(element(I, T), Part)) end,
                Old, Parts);
with_changes(Old, {entries, Gone, Put}) ->
    maps:fold(fun(K, Change, M) -> M#{K => with_changes(maps:get(K, M, none), Change)} end,
              maps:without(Gone, Old), Put).

pack_cell({?SSHAPEDOBJECT_TAG, Shape, Proto, Slots, Offsets} = Cell, Shapes, Code) ->
    case Shapes of
        #{Shape := Desc} when element(?SHAPE_OFFSETS, Desc) =:= Offsets ->
            {[Shape, Proto | Slots], Code};
        _ -> {Cell, Code}
    end;
pack_cell({?SOBJECT_TAG, Kind, _, _, _, _, _} = Cell, _, Code)
  when element(1, Kind) =:= ?BYTECODEFN_TAG ->
    {Ref, Code1} = pack_template(element(?BYTECODEFN_TEMPLATE, Kind), Code),
    {setelement(?SOBJECT_KIND, Cell, setelement(?BYTECODEFN_TEMPLATE, Kind, Ref)), Code1};
pack_cell(Cell, _, Code) ->
    case resume_at(Cell) of
        none -> {Cell, Code};
        At ->
            {?RESUMEFRAME_TAG, Frame} = element(At, Cell),
            {Ref, Code1} = pack_template(element(?SUSPENDEDFRAME_TEMPLATE, Frame), Code),
            {with_frame_template(At, Cell, Ref), Code1}
    end.

%% where a parked function's cell has its frame
resume_at({?SGENERATOR_TAG, _, {?RESUMEFRAME_TAG, _}}) -> 3;
resume_at({?SASYNCGEN_TAG, _, {?RESUMEFRAME_TAG, _}, _, _}) -> 3;
resume_at({?SASYNCCONTEXT_TAG, {?RESUMEFRAME_TAG, _}, _}) -> 2;
resume_at(_) -> none.

with_frame_template(At, Cell, Template) ->
    {?RESUMEFRAME_TAG, Frame} = element(At, Cell),
    setelement(At, Cell, {?RESUMEFRAME_TAG, setelement(?SUSPENDEDFRAME_TEMPLATE, Frame, Template)}).

unpack_cell([Shape, Proto | Slots], Shapes, _, Seen) ->
    {Proto1, Seen1} = once(Proto, Seen),
    Offsets = element(?SHAPE_OFFSETS, map_get(Shape, Shapes)),
    {{?SSHAPEDOBJECT_TAG, Shape, Proto1, Slots, Offsets}, Seen1};
unpack_cell({?SOBJECT_TAG, Kind, Proto, Props, Symbols, Els, Extensible}, _, Code, Seen) ->
    {Proto1, Seen1} = once(Proto, Seen),
    {Kind1, Seen2} = unpack_kind(Kind, Code, Seen1),
    {{?SOBJECT_TAG, Kind1, Proto1, Props, Symbols, Els, Extensible}, Seen2};
unpack_cell(Cell, _, Code, Seen) ->
    case resume_at(Cell) of
        none -> {Cell, Seen};
        At ->
            {?RESUMEFRAME_TAG, Frame} = element(At, Cell),
            {Template, Seen1} = template_at(element(?SUSPENDEDFRAME_TEMPLATE, Frame), Code, Seen),
            {with_frame_template(At, Cell, Template), Seen1}
    end.

unpack_kind({?BYTECODEFN_TAG, Ref, Env, Home, Flags, Init, Realm, Unit, Birth}, Code, Seen) ->
    {Template, Seen1} = template_at(Ref, Code, Seen),
    {Flags1, Seen2} = once(Flags, Seen1),
    {Birth1, Seen3} = once(Birth, Seen2),
    {{?BYTECODEFN_TAG, Template, Env, Home, Flags1, Init, Realm, Unit, Birth1}, Seen3};
unpack_kind(Kind, _, Seen) ->
    {Kind, Seen}.

once(Term, Seen) ->
    case Seen of
        #{Term := Known} -> {Known, Seen};
        _ -> {Term, Seen#{Term => Term}}
    end.

template_at({Ix, Name} = Ref, Code, Seen) ->
    case Seen of
        #{Ref := Known} -> {Known, Seen};
        _ ->
            Named = setelement(?FUNCTEMPLATE_NAME, template(Ix, Code, []), Name),
            {Named, Seen#{Ref => Named}}
    end;
template_at(Ix, Code, Seen) ->
    {template(Ix, Code, []), Seen}.

%% a template by its place in the list, or that and the name it was given at run
%% time. Code is {the place of each op, that of each other thing that many
%% templates have the same of, that of each template by id, templates}
pack_template(T, {_, _, Known, _} = Code) ->
    Id = element(?FUNCTEMPLATE_ID, T),
    Name = element(?FUNCTEMPLATE_NAME, T),
    case Known of
        #{Id := {Ix, Name}} -> {Ix, Code};
        #{Id := {Ix, _}} -> {{Ix, Name}, Code};
        _ -> add_template(T, Id, Name, Code)
    end.

add_template(T, Id, Name, Code) ->
    {Functions, {Ops, Values, Known, Templates}} =
        lists:mapfoldl(fun pack_template/2, Code, tuple_to_list(element(?FUNCTEMPLATE_FUNCTIONS, T))),
    {Places, Ops1} = places(tuple_to_list(element(?FUNCTEMPLATE_BYTECODE, T)), Ops, <<>>),
    {Captures, Values1} = ix(element(?FUNCTEMPLATE_ENV_DESCRIPTORS, T), Values),
    {Lexical, Values2} = ix(element(?FUNCTEMPLATE_LEXICAL, T), Values1),
    {Regs, Values3} = ix(element(?FUNCTEMPLATE_REGS, T), Values2),
    {NameIx, Values4} = ix(Name, Values3),
    T1 = with_parts(T, NameIx, Places, Functions, Captures, Lexical, Regs),
    Ix = case Templates of
        [{Last, _} | _] -> Last + 1;
        [] -> 0
    end,
    %% 0 is the id of every template that hasn't one yet
    Known1 = case Id of
        0 -> Known;
        _ -> Known#{Id => {Ix, Name}}
    end,
    {Ix, {Ops1, Values4, Known1, [{Ix, setelement(?FUNCTEMPLATE_CODE, T1, {})} | Templates]}}.

%% knowing its size, erlang makes one new tuple here and not six
with_parts(T, Name, Bytecode, Functions, Captures, Lexical, Regs)
  when tuple_size(T) =:= ?FUNCTEMPLATE_SIZE ->
    T1 = setelement(?FUNCTEMPLATE_REGS, T, Regs),
    T2 = setelement(?FUNCTEMPLATE_LEXICAL, T1, Lexical),
    T3 = setelement(?FUNCTEMPLATE_ENV_DESCRIPTORS, T2, Captures),
    T4 = setelement(?FUNCTEMPLATE_FUNCTIONS, T3, Functions),
    T5 = setelement(?FUNCTEMPLATE_BYTECODE, T4, Bytecode),
    setelement(?FUNCTEMPLATE_NAME, T5, Name).

%% seven bits to a byte, and ops get their places as they turn up, so the common
%% ones take a byte each
places([Op | Rest], Ops, Acc) ->
    case Ops of
        #{Op := Ix} -> places(Rest, Ops, place(Ix, Acc));
        _ ->
            Ix = map_size(Ops),
            places(Rest, Ops#{Op => Ix}, place(Ix, Acc))
    end;
places([], Ops, Acc) -> {Acc, Ops}.

place(Ix, Acc) when Ix < 16#80 -> <<Acc/binary, Ix>>;
place(Ix, Acc) when Ix < 16#4000 -> <<Acc/binary, 2:2, Ix:14>>;
place(Ix, Acc) -> <<Acc/binary, 3:2, Ix:30>>.

ops_at(<<0:1, Ix:7, Rest/binary>>, Ops) -> [element(Ix + 1, Ops) | ops_at(Rest, Ops)];
ops_at(<<2:2, Ix:14, Rest/binary>>, Ops) -> [element(Ix + 1, Ops) | ops_at(Rest, Ops)];
ops_at(<<3:2, Ix:30, Rest/binary>>, Ops) -> [element(Ix + 1, Ops) | ops_at(Rest, Ops)];
ops_at(<<>>, _) -> [].

%% most ops with a property key are one of several with that key
pack_op(Op, Keys) ->
    case key_at(Op) of
        none -> {Op, Keys};
        At ->
            {Packed, Keys1} = case element(At, Op) of
                Names when is_list(Names) -> lists:mapfoldl(fun ix/2, Keys, Names);
                Name -> ix(Name, Keys)
            end,
            {[At | setelement(At, Op, Packed)], Keys1}
    end.

key_at(Op) when ?IS_KEY(element(2, Op)) -> 2;
key_at(Op) when ?IS_KEY(element(3, Op)) -> 3;
key_at(Op) when ?IS_KEY(element(4, Op)) -> 4;
key_at({_, [Key | _] = Names, _}) when ?IS_KEY(Key) ->
    case lists:all(fun(Name) -> ?IS_KEY(Name) end, Names) of
        true -> 2;
        false -> none
    end;
key_at(_) -> none.

ix(Term, Places) ->
    case Places of
        #{Term := Ix} -> {Ix, Places};
        _ ->
            Ix = map_size(Places) + 1,
            {Ix, Places#{Term => Ix}}
    end.

unpack_ops(Ops, Keys) -> list_to_tuple([unpack_op(Op, Keys) || Op <- Ops]).

unpack_op([At | Op], Keys) ->
    Unpacked = case element(At, Op) of
        Ixs when is_list(Ixs) -> [element(Ix, Keys) || Ix <- Ixs];
        Ix -> element(Ix, Keys)
    end,
    setelement(At, Op, Unpacked);
unpack_op(Op, _) -> Op.

in_order(Places) ->
    [Term || {_, Term} <- lists:sort([{Ix, Term} || {Term, Ix} <- maps:to_list(Places)])].

%% the templates in tuples of a block each, and the bytes that come after them
unpack_code({{?TERM_TAG, Keys, Ops, Values, Blocks}, Bytes}) ->
    unpack_blocks(Blocks, Bytes, unpack_ops(Ops, list_to_tuple(Keys)), list_to_tuple(Values), #{});
unpack_code(_) -> error(badarg).

unpack_blocks(0, Bytes, _, _, Code) -> {Code, Bytes};
unpack_blocks(N, Bytes, Ops, Values, Code) ->
    %% often enough that what is left behind never adds up to much, and the heap
    %% only grows to what the engine takes
    _ = N rem 4 =:= 0 andalso erlang:garbage_collect(self(), [{type, minor}]),
    {Templates, More} = read_part(Bytes),
    Block = lists:foldl(
        fun(T, Block) -> [unpack_template(T, Ops, Values, Code, Block) | Block] end,
        [], Templates),
    Code1 = Code#{map_size(Code) => list_to_tuple(lists:reverse(Block))},
    unpack_blocks(N - 1, More, Ops, Values, Code1).

unpack_template(T, Ops, Values, Code, Block) ->
    Functions = [case Ref of
                     {Ix, Name} -> setelement(?FUNCTEMPLATE_NAME, template(Ix, Code, Block), Name);
                     Ix -> template(Ix, Code, Block)
                 end || Ref <- element(?FUNCTEMPLATE_FUNCTIONS, T)],
    with_parts(T, element(element(?FUNCTEMPLATE_NAME, T), Values),
               list_to_tuple(ops_at(element(?FUNCTEMPLATE_BYTECODE, T), Ops)),
               list_to_tuple(Functions),
               element(element(?FUNCTEMPLATE_ENV_DESCRIPTORS, T), Values),
               element(element(?FUNCTEMPLATE_LEXICAL, T), Values),
               element(element(?FUNCTEMPLATE_REGS, T), Values)).

%% a template comes after the ones inside it. Block has those of a block that
%% isn't all there yet, the last one first
template(Ix, Code, Block) ->
    case Code of
        #{Ix div ?BLOCK := Full} -> element(Ix rem ?BLOCK + 1, Full);
        _ -> lists:nth(length(Block) - Ix rem ?BLOCK, Block)
    end.
