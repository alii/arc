%% the code of a saved engine's functions, packed in one binary until a function
%% first runs: its ops, its lines and the functions inside it, which nothing asks
%% for before. A binary isn't copied with what points to it. The ops are packed
%% already, see arc_bytecode_ops_ffi, and here only share their literals
-module(arc_rt_packed_code_ffi).
-export([new/0, add/2, library/1, packed/2, unpacked/1]).

-include("arc_rt_layout.hrl").

-define(OPS, arc_bytecode_ops_ffi).

-define(IS_KEY(Term), (tuple_size(Term) =:= 3 andalso element(1, Term) =:= ?KEY_NAMED)).

%% the code of the functions so far, the place of each literal in their ops, that of
%% each other thing that an inner function has, and where the code of each function
%% with an id starts
new() -> {<<>>, #{}, #{}, #{}}.

%% the template with where its code starts in place of its ops. One that stands in
%% for a function yet to be compiled has to show that it does
add(Template, Packed) ->
    case element(?FUNCTEMPLATE_BYTECODE, Template) of
        ?COMPILE_SELF_TAG -> {Template, Packed};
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
    [Bytes | Used] = Ops = element(?FUNCTEMPLATE_BYTECODE, Template),
    {Inner, {Code, Literals, Values, Starts}} =
        lists:mapfoldl(fun inner/2, Packed,
                       tuple_to_list(element(?FUNCTEMPLATE_FUNCTIONS, Template))),
    Code0 = <<(number(byte_size(Bytes), Code))/binary, Bytes/binary>>,
    {Code1, Literals1} =
        add_literals(tuple_to_list(Used), number(tuple_size(Used), Code0), Literals),
    Code2 = add_lines(lines_of(Template, ?OPS:count(Ops)), 0, Code1),
    Code3 = lists:foldl(fun number/2, number(length(Inner), Code2), lists:append(Inner)),
    Start = byte_size(Code),
    Starts1 = case Id of
        0 -> Starts;
        _ -> Starts#{Id => Start}
    end,
    {Start, {Code3, Literals1, Values, Starts1}}.

%% a function inside another, as numbers: one for where its code starts, and the
%% small ones and the places of the rest. One that is yet to be compiled is a
%% thing of its own, which an odd number says. Few can show their text, and for
%% those the one with Nested in it is odd and where the text is comes last
inner(Template, Packed) ->
    case element(?FUNCTEMPLATE_BYTECODE, Template) of
        ?COMPILE_SELF_TAG ->
            {Code, Literals, Values, Starts} = Packed,
            {Place, Values1} = place(Template, Values),
            {[2 * Place + 1], {Code, Literals, Values1, Starts}};
        _ ->
            {Start, {Code, Literals, Values, Starts}} = code(Template, Packed),
            {_, Name, Arity, Length, Locals, _, _, _, Captures, Strict, Arrow, Derived,
             Generator, Async, Constructor, Class, Names, Lexical, Kind, Regs, Nested, _, Id, Text} =
                Template,
            {Places, Values1} = lists:mapfoldl(fun place/2, Values, [
                Name, Captures, Lexical, Regs,
                {Strict, Arrow, Derived, Generator, Async, Constructor, Class, Names, Kind}]),
            {HasText, TextAt} = case Text of
                0 -> {0, []};
                _ -> {1, [Text bsr 32, Text band 16#FFFFFFFF]}
            end,
            {[2 * Start, Arity, Length, Locals, 2 * Nested + HasText, Id | Places ++ TextAt],
             {Code, Literals, Values1, Starts}}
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
            {Size, Code0} = take(Code),
            <<Bytes:Size/binary, Code1/binary>> = Code0,
            {Count, Code2} = take(Code1),
            {Places, Code3} = take(Count, Code2, []),
            %% Bytes stays a part of the library, which isn't going away
            Ops = [Bytes | list_to_tuple([literal(Place, Library) || Place <- Places])],
            {Lines, Code4} = lines(?OPS:count(Ops), Code3, 0, []),
            {Inside, Code5} = take(Code4),
            with_code(Template, Ops, arc_line_table_ffi:from_list(Lines),
                      list_to_tuple(inside(Inside, Code5, Library, #{})));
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
            {Text, Code3} = case Nested band 1 of
                0 -> {0, Code2};
                1 ->
                    {[From, To], After} = take(2, Code2, []),
                    {From bsl 32 + To, After}
            end,
            {[Name, Captures, Lexical, Regs, Rest], Seen1} =
                lists:mapfoldl(fun(Place, S) -> value(Place, Library, S) end, Seen, Places),
            {Strict, Arrow, Derived, Generator, Async, Constructor, Class, Names, Kind} = Rest,
            [{?FUNCTEMPLATE_TAG, Name, Arity, Length, Locals, ?PACKED_CODE(Library, What bsr 1),
              none, {}, Captures, Strict, Arrow, Derived, Generator, Async, Constructor, Class,
              Names, Lexical, Kind, Regs, Nested bsr 1, {}, Id, Text}
             | inside(N - 1, Code3, Library, Seen1)]
    end.

value(Place, Library, Seen) ->
    case Seen of
        #{Place := Value} -> {Value, Seen};
        _ ->
            <<_:64, Values:32, _/binary>> = Library,
            Value = binary_to_term(at(Place, Values, Library)),
            {Value, Seen#{Place => Value}}
    end.

with_code(Template, Code, Lines, Functions) when tuple_size(Template) =:= ?FUNCTEMPLATE_SIZE ->
    Template1 = setelement(?FUNCTEMPLATE_BYTECODE, Template, Code),
    Template2 = setelement(?FUNCTEMPLATE_LINES, Template1, Lines),
    setelement(?FUNCTEMPLATE_FUNCTIONS, Template2, Functions).

%% first where each of four things starts: property keys, the literals of ops, what
%% inner functions have, and code. Each but the last is a table of what is at each
%% place
library({Code, Literals, Values, _}) ->
    {Packed, Keys} = lists:mapfoldl(fun pack_literal/2, #{}, in_order(Literals)),
    Tables = [[term_to_binary(Key) || Key <- in_order(Keys)],
              Packed,
              [term_to_binary(Value) || Value <- in_order(Values)]],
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

%% many have a property key that others have too, so that goes by place. First comes
%% where in the literal it is
-define(NO_KEY, 0).
-define(IS_A_KEY, 1).
-define(ALL_KEYS, 5).

pack_literal(Key, Keys) when ?IS_KEY(Key) ->
    {Place, Keys1} = place(Key, Keys),
    {<<?IS_A_KEY, Place:24>>, Keys1};
pack_literal(Literal, Keys) ->
    case key_in(Literal) of
        ?NO_KEY -> {[?NO_KEY, term_to_binary(Literal)], Keys};
        ?ALL_KEYS ->
            {Places, Keys1} = lists:mapfoldl(fun place/2, Keys, Literal),
            {[?ALL_KEYS | [<<Place:24>> || Place <- Places]], Keys1};
        At ->
            {Place, Keys1} = place(element(At, Literal), Keys),
            {[<<At, Place:24>>, term_to_binary(setelement(At, Literal, key))], Keys1}
    end.

key_in(Literal) when ?IS_KEY(element(2, Literal)) -> 2;
key_in(Literal) when ?IS_KEY(element(3, Literal)) -> 3;
key_in(Literal) when ?IS_KEY(element(4, Literal)) -> 4;
key_in([Key | _] = Keys) when ?IS_KEY(Key) ->
    case lists:all(fun(K) -> ?IS_KEY(K) end, Keys) of
        true -> ?ALL_KEYS;
        false -> ?NO_KEY
    end;
key_in(_) -> ?NO_KEY.

literal(Place, Library) ->
    <<Keys:32, Literals:32, _/binary>> = Library,
    case at(Place, Literals, Library) of
        <<?NO_KEY, Literal/binary>> -> binary_to_term(Literal);
        <<?IS_A_KEY, Key:24>> -> key(Key, Keys, Library);
        <<?ALL_KEYS, Places/binary>> -> [key(Key, Keys, Library) || <<Key:24>> <= Places];
        <<At, Key:24, Literal/binary>> ->
            setelement(At, binary_to_term(Literal), key(Key, Keys, Library))
    end.

key(Place, Keys, Library) -> binary_to_term(at(Place, Keys, Library)).

%% they get their places as they turn up, so the common ones take a byte each
add_literals([Literal | Rest], Code, Literals) ->
    {Place, Literals1} = place(Literal, Literals),
    add_literals(Rest, number(Place, Code), Literals1);
add_literals([], Code, Literals) -> {Code, Literals}.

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
