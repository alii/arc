%% the code of a saved engine's functions, packed in one binary until a function
%% first runs: its ops, its lines and the functions inside it, which nothing asks
%% for before. A binary isn't copied with what points to it, and an op is a byte or
%% two in it where a tuple of ops takes eight for each and as much again for what
%% they are
-module(arc_rt_packed_code_ffi).
-export([new/0, add/2, library/1, packed/2, unpacked/1]).

-include("arc_rt_layout.hrl").

-define(IS_KEY(Term), (tuple_size(Term) =:= 3 andalso element(1, Term) =:= ?KEY_NAMED)).

%% the code of the functions so far, the place of each op that they have, that of
%% each other thing that an inner function has, and where the code of each function
%% with an id starts
new() -> {<<>>, #{}, #{}, #{}}.

%% the template with where its code starts in place of its ops. One that stands in
%% for a function yet to be compiled has to show that it does
add(Template, Packed) ->
    case element(?FUNCTEMPLATE_BYTECODE, Template) of
        {?COMPILE_SELF_TAG, _} -> {Template, Packed};
        _ ->
            {Start, Packed1} = code(Template, Packed),
            {with_code(Template, Start, none, {}), Packed1}
    end.

code(Template, {_, _, _, Starts} = Packed) ->
    Id = element(?FUNCTEMPLATE_ID, Template),
    case Starts of
        #{Id := Start} -> {Start, Packed};
        _ -> add_code(unpacked(Template), Id, Packed)
    end.

%% 0 is the id of every template that hasn't one yet
add_code(Template, Id, Packed) ->
    Own = element(?FUNCTEMPLATE_BYTECODE, Template),
    {Inner, {Code, Ops, Values, Starts}} =
        lists:mapfoldl(fun inner/2, Packed, tuple_to_list(element(?FUNCTEMPLATE_FUNCTIONS, Template))),
    {Code1, Ops1} = add_ops(tuple_to_list(Own), number(tuple_size(Own), Code), Ops),
    Code2 = add_lines(lines_of(Template, tuple_size(Own)), 0, Code1),
    Code3 = lists:foldl(fun number/2, number(length(Inner), Code2), lists:append(Inner)),
    Start = byte_size(Code),
    Starts1 = case Id of
        0 -> Starts;
        _ -> Starts#{Id => Start}
    end,
    {Start, {Code3, Ops1, Values, Starts1}}.

%% a function inside another, as numbers: one for where its code starts, and the
%% small ones and the places of the rest. One that is yet to be compiled is a
%% thing of its own, which an odd number says
inner(Template, Packed) ->
    case element(?FUNCTEMPLATE_BYTECODE, Template) of
        {?COMPILE_SELF_TAG, _} ->
            {Code, Ops, Values, Starts} = Packed,
            {Place, Values1} = place(Template, Values),
            {[2 * Place + 1], {Code, Ops, Values1, Starts}};
        _ ->
            {Start, {Code, Ops, Values, Starts}} = code(Template, Packed),
            {_, Name, Arity, Length, Locals, _, _, _, Captures, Strict, Arrow, Derived,
             Generator, Async, Constructor, Class, Names, Lexical, Kind, Regs, Nested, _, Id} =
                Template,
            {Places, Values1} = lists:mapfoldl(fun place/2, Values, [
                Name, Captures, Lexical, Regs,
                {Strict, Arrow, Derived, Generator, Async, Constructor, Class, Names, Kind}]),
            {[2 * Start, Arity, Length, Locals, Nested, Id | Places], {Code, Ops, Values1, Starts}}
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
            <<_:128, At:32, _/binary>> = Library,
            Skip = At + Start,
            <<_:Skip/binary, Code/binary>> = Library,
            {Count, Code1} = take(Code),
            {Ops, Code2} = ops(Count, Code1, Library, #{}, []),
            {Lines, Code3} = lines(Count, Code2, 0, []),
            {Inside, Code4} = take(Code3),
            with_code(Template, list_to_tuple(Ops), arc_line_table_ffi:from_list(Lines),
                      list_to_tuple(inside(Inside, Code4, Library, #{})));
        _ -> Template
    end.

inside(0, _, _, _) -> [];
inside(N, Code, Library, Seen) ->
    {What, Code1} = take(Code),
    case What band 1 of
        1 ->
            {Template, Seen1} = value(What bsr 1, Library, Seen),
            [Template | inside(N - 1, Code1, Library, Seen1)];
        0 ->
            {[Arity, Length, Locals, Nested, Id | Places], Code2} = take(10, Code1, []),
            {[Name, Captures, Lexical, Regs, Rest], Seen1} =
                lists:mapfoldl(fun(Place, S) -> value(Place, Library, S) end, Seen, Places),
            {Strict, Arrow, Derived, Generator, Async, Constructor, Class, Names, Kind} = Rest,
            [{?FUNCTEMPLATE_TAG, Name, Arity, Length, Locals, ?PACKED_CODE(Library, What bsr 1),
              none, {}, Captures, Strict, Arrow, Derived, Generator, Async, Constructor, Class,
              Names, Lexical, Kind, Regs, Nested, {}, Id}
             | inside(N - 1, Code2, Library, Seen1)]
    end.

value(Place, Library, Seen) ->
    case Seen of
        #{Place := Value} -> {Value, Seen};
        _ ->
            <<_:96, Values:32, _/binary>> = Library,
            Value = binary_to_term(at(Place, Values, Library)),
            {Value, Seen#{Place => Value}}
    end.

with_code(Template, Code, Lines, Functions) when tuple_size(Template) =:= ?FUNCTEMPLATE_SIZE ->
    Template1 = setelement(?FUNCTEMPLATE_BYTECODE, Template, Code),
    Template2 = setelement(?FUNCTEMPLATE_LINES, Template1, Lines),
    setelement(?FUNCTEMPLATE_FUNCTIONS, Template2, Functions).

%% first where each of five things starts: the names of ops, property keys, ops,
%% what inner functions have, and code. Each but the last is a table of what is at
%% each place
library({Code, Ops, Values, _}) ->
    {Packed, {Names, Keys}} = lists:mapfoldl(fun pack_op/2, {#{}, #{}}, in_order(Ops)),
    Tables = [[atom_to_binary(Name) || Name <- in_order(Names)],
              [term_to_binary(Key) || Key <- in_order(Keys)],
              Packed,
              [term_to_binary(Value) || Value <- in_order(Values)]],
    {Parts, {Starts, _}} = lists:mapfoldl(
        fun(Table, {Starts, At}) ->
            Part = table(Table, At),
            {Part, {[At | Starts], At + iolist_size(Part)}}
        end, {[], 20}, Tables),
    Last = 20 + iolist_size(Parts),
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

%% and the bytes after them
lines(0, Code, _, Lines) -> {lists:append(lists:reverse(Lines)), Code};
lines(N, Code, Last, Lines) ->
    {Same, Rest} = take(Code),
    {Step, Rest1} = take(Rest),
    Line = case Step band 1 of
        1 -> Last - ((Step + 1) bsr 1);
        0 -> Last + (Step bsr 1)
    end,
    lines(N - Same, Rest1, Line, [lists:duplicate(Same, Line) | Lines]).

%% seven bits to a byte where that is enough
number(N, Code) when N < 16#80 -> <<Code/binary, N>>;
number(N, Code) when N < 16#4000 -> <<Code/binary, 2:2, N:14>>;
number(N, Code) -> <<Code/binary, 3:2, N:30>>.

take(<<0:1, N:7, Rest/binary>>) -> {N, Rest};
take(<<2:2, N:14, Rest/binary>>) -> {N, Rest};
take(<<3:2, N:30, Rest/binary>>) -> {N, Rest}.

take(0, Code, Taken) -> {lists:reverse(Taken), Code};
take(N, Code, Taken) ->
    {Number, Rest} = take(Code),
    take(N - 1, Rest, [Number | Taken]).
