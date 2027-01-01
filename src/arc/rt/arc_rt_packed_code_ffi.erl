%% the ops and lines of a saved engine's functions, packed in one binary until a
%% function first runs. A binary isn't copied with what points to it, and an op is
%% a byte or two in it where a tuple of ops takes eight for each and as much again
%% for what they are
-module(arc_rt_packed_code_ffi).
-export([new/0, add/2, library/1, packed/2, unpacked/1]).

-include("arc_rt_layout.hrl").

-define(IS_KEY(Term), (tuple_size(Term) =:= 3 andalso element(1, Term) =:= ?KEY_NAMED)).

%% the code of the functions so far, and the place of each op that they have
new() -> {<<>>, #{}}.

%% the template with where its code starts in place of its ops. One that stands in
%% for a function yet to be compiled has to show that it does
add(Template, {Code, Ops} = Packed) ->
    case element(?FUNCTEMPLATE_BYTECODE, Template) of
        {?COMPILE_SELF_TAG, _} -> {Template, Packed};
        ?PACKED_CODE(_, _) -> add(unpacked(Template), Packed);
        Own ->
            Lines = lines_of(Template, tuple_size(Own)),
            {Code1, Ops1} = add_ops(tuple_to_list(Own), number(tuple_size(Own), Code), Ops),
            {with_code(Template, byte_size(Code), none), {add_lines(Lines, 0, Code1), Ops1}}
    end.

%% has the template read its code out of Library
packed(Template, Library) ->
    case element(?FUNCTEMPLATE_BYTECODE, Template) of
        Start when is_integer(Start) ->
            setelement(?FUNCTEMPLATE_BYTECODE, Template, ?PACKED_CODE(Library, Start));
        _ -> Template
    end.

unpacked(Template) ->
    case element(?FUNCTEMPLATE_BYTECODE, Template) of
        ?PACKED_CODE(Library, Start) ->
            <<_:96, At:32, _/binary>> = Library,
            Skip = At + Start,
            <<_:Skip/binary, Code/binary>> = Library,
            {Count, Code1} = take(Code),
            {Ops, Lines} = ops(Count, Code1, Library, #{}, []),
            with_code(Template, list_to_tuple(Ops),
                      arc_line_table_ffi:from_list(lines(Count, Lines, 0)));
        _ -> Template
    end.

with_code(Template, Code, Lines) ->
    setelement(?FUNCTEMPLATE_LINES, setelement(?FUNCTEMPLATE_BYTECODE, Template, Code), Lines).

%% first where each of four things starts: the names of ops, property keys, ops,
%% and code. Each but the last is a table of what is at each place
library({Code, Ops}) ->
    {Packed, {Names, Keys}} = lists:mapfoldl(fun pack_op/2, {#{}, #{}}, in_order(Ops)),
    Tables = [[atom_to_binary(Name) || Name <- in_order(Names)],
              [term_to_binary(Key) || Key <- in_order(Keys)],
              Packed],
    {Parts, {Starts, _}} = lists:mapfoldl(
        fun(Table, {Starts, At}) ->
            Part = table(Table, At),
            {Part, {[At | Starts], At + iolist_size(Part)}}
        end, {[], 16}, Tables),
    Last = 16 + iolist_size(Parts),
    iolist_to_binary([[<<At:32>> || At <- lists:reverse(Starts)], <<Last:32>>, Parts, Code]).

%% where each starts in the library and where the last ends, then all of them
table(Things, At) ->
    {Starts, End} = lists:mapfoldl(fun(Thing, Next) -> {<<Next:32>>, Next + iolist_size(Thing)} end,
                                   At + 4 * (length(Things) + 1), Things),
    [Starts, <<End:32>>, Things].

at(Place, Table, Library) ->
    Skip = Table + 4 * Place,
    <<_:Skip/binary, Start:32, End:32, _/binary>> = Library,
    binary:part(Library, Start, End - Start).

in_order(Places) ->
    [Term || {_, Term} <- lists:sort([{Place, Term} || {Term, Place} <- maps:to_list(Places)])].

place(Term, Places) ->
    case Places of
        #{Term := Place} -> {Place, Places};
        _ -> {map_size(Places), Places#{Term => map_size(Places)}}
    end.

%% its name by place, and what else it has. Most with a property key are one of
%% several with that key, so that goes by place as well, and first comes where in
%% the op it is
pack_op(Op, {Names, Keys}) when is_atom(Op) ->
    {Place, Names1} = place(Op, Names),
    {<<0, Place:16>>, {Names1, Keys}};
pack_op(Op, {Names, Keys}) ->
    {Place, Names1} = place(element(1, Op), Names),
    Key = key_in(Op),
    {Op1, Keys1} = case Key of
        0 -> {Op, Keys};
        _ ->
            {Known, More} = case element(Key, Op) of
                Several when is_list(Several) -> lists:mapfoldl(fun place/2, Keys, Several);
                One -> place(One, Keys)
            end,
            {setelement(Key, Op, Known), More}
    end,
    {[<<Key, Place:16>>, term_to_binary(erlang:delete_element(1, Op1))], {Names1, Keys1}}.

key_in(Op) when ?IS_KEY(element(2, Op)) -> 2;
key_in(Op) when ?IS_KEY(element(3, Op)) -> 3;
key_in(Op) when ?IS_KEY(element(4, Op)) -> 4;
key_in({_, [Key | _] = Keys, _}) when ?IS_KEY(Key) ->
    case lists:all(fun(K) -> ?IS_KEY(K) end, Keys) of
        true -> 2;
        false -> 0
    end;
key_in(_) -> 0.

op(Place, Library) ->
    <<Names:32, Keys:32, Ops:32, _/binary>> = Library,
    <<Key, Name:16, Rest/binary>> = at(Place, Ops, Library),
    Tag = binary_to_atom(at(Name, Names, Library)),
    case Rest of
        <<>> -> Tag;
        _ ->
            Op = erlang:insert_element(1, binary_to_term(Rest), Tag),
            case Key of
                0 -> Op;
                _ -> setelement(Key, Op, keys(element(Key, Op), Keys, Library))
            end
    end.

keys(Places, Keys, Library) when is_list(Places) ->
    [keys(Place, Keys, Library) || Place <- Places];
keys(Place, Keys, Library) -> binary_to_term(at(Place, Keys, Library)).

%% they get their places as they turn up, so the common ones take a byte each
add_ops([Op | Rest], Code, Ops) ->
    {Place, Ops1} = place(Op, Ops),
    add_ops(Rest, number(Place, Code), Ops1);
add_ops([], Code, Ops) -> {Code, Ops}.

%% and the bytes after them
ops(0, Rest, _, _, Ops) -> {lists:reverse(Ops), Rest};
ops(N, Code, Library, Seen, Ops) ->
    {Place, Rest} = take(Code),
    case Seen of
        #{Place := Op} -> ops(N - 1, Rest, Library, Seen, [Op | Ops]);
        _ ->
            Op = op(Place, Library),
            ops(N - 1, Rest, Library, Seen#{Place => Op}, [Op | Ops])
    end.

lines_of(Template, Count) ->
    Table = element(?FUNCTEMPLATE_LINES, Template),
    [arc_line_table_ffi:at(Pc, Table) || Pc <- lists:seq(1, Count)].

%% for how many ops a line holds, and how far it is from the last one
add_lines([], _, Code) -> Code;
add_lines([Line | _] = Lines, Last, Code) ->
    {Same, Rest} = lists:splitwith(fun(L) -> L =:= Line end, Lines),
    Step = case Line - Last of
        Back when Back < 0 -> -2 * Back - 1;
        On -> 2 * On
    end,
    add_lines(Rest, Line, number(Step, number(length(Same), Code))).

lines(0, _, _) -> [];
lines(N, Code, Last) ->
    {Same, Rest} = take(Code),
    {Step, Rest1} = take(Rest),
    Line = case Step band 1 of
        1 -> Last - ((Step + 1) bsr 1);
        0 -> Last + (Step bsr 1)
    end,
    lists:duplicate(Same, Line) ++ lines(N - Same, Rest1, Line).

%% seven bits to a byte where that is enough
number(N, Code) when N < 16#80 -> <<Code/binary, N>>;
number(N, Code) when N < 16#4000 -> <<Code/binary, 2:2, N:14>>;
number(N, Code) -> <<Code/binary, 3:2, N:30>>.

take(<<0:1, N:7, Rest/binary>>) -> {N, Rest};
take(<<2:2, N:14, Rest/binary>>) -> {N, Rest};
take(<<3:2, N:30, Rest/binary>>) -> {N, Rest}.
