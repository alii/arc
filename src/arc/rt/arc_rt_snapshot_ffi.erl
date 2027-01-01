%% a saved engine is what sets it apart from the one every engine starts as, so
%% it only loads next to the very same start, which the fingerprint sees to.
%% erlang's own format writes a term out again wherever it is pointed at, so what
%% many cells share goes in once here: a function's code, its ops, and the
%% offsets of a shape
%% we don't pass [safe], so only decode bytes this library produced
-module(arc_rt_snapshot_ffi).
-export([encode/3, decode/3]).

-include("arc_rt_layout.hrl").

-define(TAG, "arc-engine").
-define(TERM_TAG, arc_snapshot).
-define(IS_KEY(Term), (tuple_size(Term) =:= 3 andalso element(1, Term) =:= ?KEY_NAMED)).
%% what many templates have the same of
-define(FUNCTEMPLATE_ALIKE,
        [?FUNCTEMPLATE_NAME, ?FUNCTEMPLATE_ENV_DESCRIPTORS, ?FUNCTEMPLATE_LEXICAL, ?FUNCTEMPLATE_REGS]).

%% Start and Image are {Cells, NextId, Shapes, Rest}, Start's cells an arena and
%% the image's the ones that differ, as {Id, Cell}
encode(Version, Start, {Cells, NextId, Shapes, Rest}) when is_integer(Version) ->
    {StartCells, StartNext, StartShapes, StartRest} = Start,
    {Packed, {Places, _, Templates}} =
        lists:mapfoldl(
            fun({Id, Cell}, Code) when Id < StartNext ->
                   {{Id, changes(Cell, arc_rt_arena_ffi:probe(Id, StartCells))}, Code};
               ({Id, Cell}, Code) ->
                   {Cell1, Code1} = pack_cell(Cell, Shapes, Code),
                   {{Id, Cell1}, Code1}
            end, {#{}, #{}, []}, Cells),
    {Ops, Keys} = lists:mapfoldl(fun pack_op/2, #{}, in_order(Places)),
    Term = {?TERM_TAG, Packed, NextId, in_order(Keys), Ops, lists:reverse(Templates),
            changes(Shapes, StartShapes), changes(Rest, StartRest)},
    <<?TAG, Version:32, (fingerprint(Start))/binary, (term_to_binary(Term))/binary>>.

%% error atoms mirror snapshot.DeserializeError constructors
decode(Version, Start, <<?TAG, Version:32, Print:16/binary, Bytes/binary>>) ->
    try fingerprint(Start) =:= Print andalso binary_to_term(Bytes) of
        {?TERM_TAG, Packed, NextId, Keys, Ops, Templates, Shapes, Rest} ->
            {StartCells, StartNext, StartShapes, StartRest} = Start,
            Shapes1 = with_changes(StartShapes, Shapes),
            Code = unpack_templates(Templates, unpack_ops(Ops, list_to_tuple(Keys))),
            {Cells, _} = lists:foldl(
                fun({Id, Changes}, {Arena, Seen}) when Id < StartNext ->
                       Cell = with_changes(arc_rt_arena_ffi:probe(Id, StartCells), Changes),
                       {arc_rt_arena_ffi:set(Id, Cell, Arena), Seen};
                   ({Id, Packed1}, {Arena, Seen}) ->
                       {Cell, Seen1} = unpack_cell(Packed1, Shapes1, Code, Seen),
                       {arc_rt_arena_ffi:set(Id, Cell, Arena), Seen1}
                end, {StartCells, #{}}, Packed),
            {ok, {Cells, NextId, Shapes1, with_changes(StartRest, Rest)}};
        _ -> {error, incompatible_snapshot}
    catch
        error:badarg -> {error, incompatible_snapshot}
    end;
decode(_, _, <<?TAG, _/binary>>) -> {error, incompatible_snapshot};
decode(_, _, _) -> {error, malformed_binary}.

%% of everything in an engine that has run nothing
fingerprint(Start) ->
    arc_rt_store_ffi:once_for_start(
        ?MODULE, fun() -> erlang:md5(term_to_binary(Start, [deterministic])) end).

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
    case frame_at(Cell) of
        none -> {Cell, Code};
        Path ->
            {Ref, Code1} = pack_template(at(Path ++ [?SUSPENDEDFRAME_TEMPLATE], Cell), Code),
            {with_frame_template(Path, Cell, Ref), Code1}
    end.

%% the way to where a parked function's cell has its frame
frame_at({?SOBJECT_TAG, {?GENERATOROBJ_TAG, {?BODYWAITS_TAG, Resume}}, _, _, _, _, _})
  when element(1, Resume) =:= ?SUSPENDEDFRAME_TAG ->
    [?SOBJECT_KIND, ?GENERATOROBJ_BODY, ?BODYWAITS_RESUME];
frame_at({?SASYNCGEN_TAG, _, Resume, _, _}) when element(1, Resume) =:= ?SUSPENDEDFRAME_TAG -> [3];
frame_at({?SASYNCCONTEXT_TAG, Resume, _}) when element(1, Resume) =:= ?SUSPENDEDFRAME_TAG -> [2];
frame_at(_) -> none.

with_frame_template(Path, Cell, Template) ->
    put_at(Path ++ [?SUSPENDEDFRAME_TEMPLATE], Cell, Template).

at([], Term) -> Term;
at([I | Path], Term) -> at(Path, element(I, Term)).

put_at([], _, New) -> New;
put_at([I | Path], Term, New) -> setelement(I, Term, put_at(Path, element(I, Term), New)).

unpack_cell([Shape, Proto | Slots], Shapes, _, Seen) ->
    {Proto1, Seen1} = once(Proto, Seen),
    Offsets = element(?SHAPE_OFFSETS, map_get(Shape, Shapes)),
    {{?SSHAPEDOBJECT_TAG, Shape, Proto1, Slots, Offsets}, Seen1};
unpack_cell({?SOBJECT_TAG, Kind, Proto, Props, Symbols, Els, Extensible}, _, Code, Seen) ->
    {Proto1, Seen1} = once(Proto, Seen),
    {Kind1, Seen2} = unpack_kind(Kind, Code, Seen1),
    unpack_frame({?SOBJECT_TAG, Kind1, Proto1, Props, Symbols, Els, Extensible}, Code, Seen2);
unpack_cell(Cell, _, Code, Seen) -> unpack_frame(Cell, Code, Seen).

unpack_frame(Cell, Code, Seen) ->
    case frame_at(Cell) of
        none -> {Cell, Seen};
        Path ->
            {Template, Seen1} =
                template_at(at(Path ++ [?SUSPENDEDFRAME_TEMPLATE], Cell), Code, Seen),
            {with_frame_template(Path, Cell, Template), Seen1}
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
            Named = setelement(?FUNCTEMPLATE_NAME, map_get(Ix, Code), Name),
            {Named, Seen#{Ref => Named}}
    end;
template_at(Ix, Code, Seen) ->
    {map_get(Ix, Code), Seen}.

%% a template by its place in the list, or that and the name it was given at run
%% time. Code is {the place of each op, that of each template by id, templates}
pack_template(T, {_, Known, _} = Code) ->
    Id = element(?FUNCTEMPLATE_ID, T),
    Name = element(?FUNCTEMPLATE_NAME, T),
    case Known of
        #{Id := {Ix, Name}} -> {Ix, Code};
        #{Id := {Ix, _}} -> {{Ix, Name}, Code};
        _ -> add_template(T, Id, Name, Code)
    end.

add_template(T, Id, Name, Code) ->
    {Functions, {Ops, Known, Templates}} =
        lists:mapfoldl(fun pack_template/2, Code, tuple_to_list(element(?FUNCTEMPLATE_FUNCTIONS, T))),
    {Places, Ops1} = places(tuple_to_list(element(?FUNCTEMPLATE_BYTECODE, T)), Ops, <<>>),
    T1 = setelement(?FUNCTEMPLATE_FUNCTIONS, setelement(?FUNCTEMPLATE_BYTECODE, T, Places), Functions),
    Ix = case Templates of
        [{Last, _} | _] -> Last + 1;
        [] -> 0
    end,
    %% 0 is the id of every template that hasn't one yet
    Known1 = case Id of
        0 -> Known;
        _ -> Known#{Id => {Ix, Name}}
    end,
    {Ix, {Ops1, Known1, [{Ix, setelement(?FUNCTEMPLATE_CODE, T1, {})} | Templates]}}.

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
                Names when is_list(Names) -> lists:mapfoldl(fun key_place/2, Keys, Names);
                Name -> key_place(Name, Keys)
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

key_place(Key, Keys) ->
    case Keys of
        #{Key := Ix} -> {Ix, Keys};
        _ ->
            Ix = map_size(Keys) + 1,
            {Ix, Keys#{Key => Ix}}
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

%% a template comes after the ones inside it
unpack_templates(Templates, Ops) ->
    {Code, _} = lists:foldl(
        fun({Ix, T}, {Code, Seen}) ->
            {T1, Seen1} = lists:foldl(
                fun(Field, {Acc, Seen0}) ->
                    {Value, Seen2} = once(element(Field, Acc), Seen0),
                    {setelement(Field, Acc, Value), Seen2}
                end, {T, Seen}, ?FUNCTEMPLATE_ALIKE),
            Functions = [element(1, template_at(Ref, Code, #{}))
                         || Ref <- element(?FUNCTEMPLATE_FUNCTIONS, T)],
            Bytecode = list_to_tuple(ops_at(element(?FUNCTEMPLATE_BYTECODE, T), Ops)),
            T2 = setelement(?FUNCTEMPLATE_FUNCTIONS,
                            setelement(?FUNCTEMPLATE_BYTECODE, T1, Bytecode),
                            list_to_tuple(Functions)),
            {Code#{Ix => T2}, Seen1}
        end, {#{}, #{}}, Templates),
    Code.
