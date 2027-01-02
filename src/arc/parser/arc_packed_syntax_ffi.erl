%% Packs the syntax of a function in one binary and builds it again, for
%% arc@parser@packed_syntax.
%%
%% A node is written after its parts, as one byte that says what it is, so
%% reading is a loop that takes the parts off a stack and puts the node on it.
%% Names and strings are numbers in a table that the functions of a script or
%% module share. Spans are not kept: they read back as 0.
-module(arc_packed_syntax_ffi).
-export([no_names/0, pack/3, joined/3, text_start/2, size/2, outline/2, unpack/2]).
-compile({inline, [op/3, parts/8, function/11, float/2, int/2, key/1]}).

%% a list that is packed in pieces, and how many nodes go in one
-define(LONG_LIST, 64).
-define(PIECE, 32).

%% The number of each kind of node. The common ones are the byte itself
-define(OPS, #{
    none => 0, some => 1, true => 2, false => 3, this_expression => 4, null_literal => 5,
    undefined_expression => 6, number_literal => 7, boolean_literal => 8,
    member_expression => 9, bracket => 10, call_expression => 11, new_expression => 12,
    parenthesized_expression => 13, sequence_expression => 14, conditional_expression => 15,
    array_expression => 16, object_expression => 17, init_property => 18, string_name => 19,
    function_expression => 20, arrow_function_expression => 21, arrow_body_expression => 22,
    arrow_body_block => 23, template_literal => 24, template_parts => 25, template_span => 26,
    reg_exp_literal => 27, update_expression => 28, increment => 29, assign => 30,
    add_assign => 31, add => 32, subtract => 33, strict_equal => 34, strict_not_equal => 35,
    equal => 36, not_equal => 37, less_than => 38, greater_than => 39, less_than_equal => 40,
    greater_than_equal => 41, bitwise_and => 42, in => 43, instance_of => 44, logical_and => 45,
    logical_or => 46, nullish_coalescing => 47, logical_not => 48, negate => 49, type_of => 50,
    void => 51, variable_declaration => 52, var => 53, 'let' => 54, const => 55,
    variable_declarator => 56, block_statement => 57, if_statement => 58,
    return_statement => 59, expression_statement => 60, throw_statement => 61,
    for_statement => 62, for_init_declaration => 63, for_of_statement => 64,
    while_statement => 65, switch_statement => 66, switch_case => 67, break_statement => 68,
    continue_statement => 69, try_statement => 70, function_declaration => 71,
    function_literal => 72, plain_method => 73, class_method => 74, method_property => 75,
    object_pattern => 76, pattern_property => 77, assignment_pattern => 78, scope_node => 79,
    function => 80, block => 81, waiting_scope => 82, boxed => 83, boxed_once => 84, hoisted => 85,
    new_target => 86, import_meta => 87, empty_statement => 88, debugger_statement => 89,
    constructor_method => 90, getter_method => 91, setter_method => 92, using => 93,
    await_using => 94, infinite_number => 95, phase_evaluation => 96, phase_source => 97,
    phase_defer => 98, get_accessor => 99, set_accessor => 100, decrement => 101,
    'catch' => 102, class_body => 103, class_static_block => 104, multiply => 105,
    divide => 106, modulo => 107, exponentiation => 108, left_shift => 109, right_shift => 110,
    unsigned_right_shift => 111, bitwise_or => 112, bitwise_xor => 113, subtract_assign => 114,
    multiply_assign => 115, divide_assign => 116, modulo_assign => 117,
    exponentiation_assign => 118, left_shift_assign => 119, right_shift_assign => 120,
    unsigned_right_shift_assign => 121, bitwise_and_assign => 122, bitwise_or_assign => 123,
    bitwise_xor_assign => 124, logical_and_assign => 125, logical_or_assign => 126,
    nullish_coalesce_assign => 127, unary_plus => 128, bitwise_not => 129, delete => 130,
    template_quasi => 131, do_while_statement => 132, for_in_statement => 133,
    labeled_statement => 134, with_statement => 135, class_declaration => 136,
    for_init_expression => 137, for_init_pattern => 138, catch_clause => 139, try_catch => 140,
    try_finally => 141, try_catch_finally => 142, class_field => 143, static_block => 144,
    big_int_literal => 145, optional_member_expression => 146, optional_call_expression => 147,
    super_expression => 148, class_expression => 149, yield_expression => 150,
    await_expression => 151, spread_element => 152, meta_property => 153,
    import_expression => 154, number_name => 155, big_int_name => 156, private_name => 157,
    computed_name => 158, accessor_property => 159, spread_property => 160,
    array_pattern => 161, rest_element => 162, rest_property => 163, with => 164, blocked => 165,
    twin => 166
}).

%% What each of those numbers stands for, in the same order. The letters say what
%% a node is made of: s is its span, and a to e the parts that are packed ahead of
%% it, with n for what a number literal holds
%% and k for a name that is filed. An operator stands for the node that
%% it is in
-define(NODES, {
    none, {some, a}, true, false, {this_expression, s}, {null_literal, s},
    {undefined_expression, s}, {number_literal, sa}, {boolean_literal, sa},
    {member_expression, sab}, {bracket, a}, {call_expression, sab}, {new_expression, sab},
    {parenthesized_expression, sa}, {sequence_expression, sa}, {conditional_expression, sabc},
    {array_expression, sa}, {object_expression, sa}, {init_property, abc}, {string_name, as},
    {function_expression, sabcde}, {arrow_function_expression, sabc},
    {arrow_body_expression, a}, {arrow_body_block, a}, {template_literal, sa},
    {template_parts, ab}, {template_span, ab}, {reg_exp_literal, sab},
    {update_expression, sabc}, increment, {assignment_expression, assign},
    {assignment_expression, add_assign}, {binary_expression, add},
    {binary_expression, subtract}, {binary_expression, strict_equal},
    {binary_expression, strict_not_equal}, {binary_expression, equal},
    {binary_expression, not_equal}, {binary_expression, less_than},
    {binary_expression, greater_than}, {binary_expression, less_than_equal},
    {binary_expression, greater_than_equal}, {binary_expression, bitwise_and},
    {binary_expression, in}, {binary_expression, instance_of},
    {logical_expression, logical_and}, {logical_expression, logical_or},
    {logical_expression, nullish_coalescing}, {unary_expression, logical_not},
    {unary_expression, negate}, {unary_expression, type_of}, {unary_expression, void},
    {variable_declaration, ab}, var, 'let', const, {variable_declarator, ab},
    {block_statement, a}, {if_statement, abc}, {return_statement, a},
    {expression_statement, ab}, {throw_statement, a}, {for_statement, abcd},
    {for_init_declaration, ab}, {for_of_statement, abcd}, {while_statement, ab},
    {switch_statement, ab}, {switch_case, ab}, {break_statement, a}, {continue_statement, a},
    {try_statement, ab}, {function_declaration, abcde}, {function_literal, abcde}, plain_method,
    {class_method, abcd}, {method_property, ab}, {object_pattern, a}, {pattern_property, abc},
    {assignment_pattern, ab}, {scope_node, abcd}, function, block, {waiting_scope, a},
    boxed, boxed_once, {hoisted, k}, new_target, import_meta, empty_statement,
    debugger_statement, constructor_method, getter_method, setter_method, using, await_using,
    infinite_number, phase_evaluation, phase_source, phase_defer, get_accessor, set_accessor,
    decrement, 'catch', class_body, class_static_block, {binary_expression, multiply},
    {binary_expression, divide}, {binary_expression, modulo},
    {binary_expression, exponentiation}, {binary_expression, left_shift},
    {binary_expression, right_shift}, {binary_expression, unsigned_right_shift},
    {binary_expression, bitwise_or}, {binary_expression, bitwise_xor},
    {assignment_expression, subtract_assign}, {assignment_expression, multiply_assign},
    {assignment_expression, divide_assign}, {assignment_expression, modulo_assign},
    {assignment_expression, exponentiation_assign}, {assignment_expression, left_shift_assign},
    {assignment_expression, right_shift_assign},
    {assignment_expression, unsigned_right_shift_assign},
    {assignment_expression, bitwise_and_assign}, {assignment_expression, bitwise_or_assign},
    {assignment_expression, bitwise_xor_assign}, {assignment_expression, logical_and_assign},
    {assignment_expression, logical_or_assign},
    {assignment_expression, nullish_coalesce_assign}, {unary_expression, unary_plus},
    {unary_expression, bitwise_not}, {unary_expression, delete}, {template_quasi, ab},
    {do_while_statement, ab}, {for_in_statement, abc}, {labeled_statement, ab},
    {with_statement, ab}, {class_declaration, abc}, {for_init_expression, a},
    {for_init_pattern, a}, {catch_clause, ab}, {try_catch, a}, {try_finally, a},
    {try_catch_finally, ab}, {class_field, abc}, {static_block, a}, {big_int_literal, sa},
    {optional_member_expression, sab}, {optional_call_expression, sab}, {super_expression, s},
    {class_expression, sabc}, {yield_expression, sab}, {await_expression, sa},
    {spread_element, sa}, {meta_property, sa}, {import_expression, sabc}, {number_name, n},
    {big_int_name, as}, {private_name, as}, {computed_name, a}, {accessor_property, abc},
    {spread_property, a}, {array_pattern, a}, {rest_element, a}, {rest_property, as}, {with, a},
    {blocked, k}, {twin, k}
}).
-define(COMMON, 86).

%% and a byte with how far past the common ones the number is
-define(RARE, 86).
%% a function that is no generator and not async, which goes ahead of it
-define(NO_FLAGS, 87).
%% a statement with no directive, a return with a value, a declarator with one,
%% and an a?.b
-define(EXPRESSION, 88).
-define(RETURN, 89).
-define(DECLARATOR, 90).
-define(OPTIONAL_DOT, 91).
%% and the 32 bits of where a tagged template ends, which tells it from others
-define(TAGGED, 92).
%% whole numbers, the last with how many bytes it takes in 32 bits
-define(INT8, 93).
-define(INT16, 94).
-define(INT32, 95).
-define(BIG, 96).
%% a number literal, whose value is a float in any case
-define(WHOLE8, 97).
-define(WHOLE32, 98).
-define(FLOAT, 99).
%% and how many items: one byte, or 255 and 32 bits
-define(LIST, 100).
%% a list of 0 to 3 items
-define(SHORT_LIST, 101).
%% a call with 0 to 3 arguments
-define(CALL, 105).
%% a statement, and how many lines on the next is: 0, 1, or the bits given
-define(SAME_LINE, 109).
-define(NEXT_LINE, 110).
-define(LINE8, 111).
-define(LINE32, 112).
%% and a name's number in 32 bits, for the one below that comes next
-define(WIDE, 113).
%% each with the number of a name in 8 bits, or in 16 for the byte after it
-define(NAME, 114).
-define(IDENTIFIER, 116).
-define(DOT, 118).
-define(STRING, 120).
-define(KEY, 122).
-define(PATTERN, 124).
-define(BINDING, 126).
-define(VAR, 128).
-define(PARAM, 130).
-define(LET, 132).
-define(CONST, 134).
-define(FN_NAME, 136).
-define(EARLY_LET, 138).
-define(EARLY_CONST, 140).
-define(USES, 142).
%% an identifier with one of the first names
-define(FIRST_IDENTIFIER, 144).
-define(SHORT_NAMES, 112).

%% The names met so far, each with its number, the same newest first, and the
%% tables above. A name is filed as arc_compiler_name_ffi has it, which for a short
%% one is a number, and a number is quicker to look up than a text. The browser's vm makes a literal anew each time it is used, so
%% these are handed on from here
no_names() -> {#{}, [], {?OPS, ?NODES}}.

%% Where its text starts and its size, what the code around it needs to know,
%% and then its syntax
pack({packed_function, {outline, Info, Free}, Function, Top}, Start, {Ids, Names, T}) ->
    {Numbers, Ids1, Names1} = numbers(Free, [], Ids, Names),
    {Line, Out, Ids2, Names2} = pack([Top, Function], 0, [], Ids1, Names1, T),
    Bytes = iolist_to_binary([<<Info:16>>, number(length(Free)), Numbers, number(Line) | Out]),
    {iolist_to_binary([number(Start), number(byte_size(Bytes)), Bytes]), {Ids2, Names2, T}}.

numbers([Name | Left], Numbers, Ids, Names) ->
    case Ids of
        #{Name := Id} ->
            numbers(Left, [number(Id) | Numbers], Ids, Names);
        _ ->
            Id = map_size(Ids),
            numbers(Left, [number(Id) | Numbers], Ids#{Name => Id}, [arc_compiler_name_ffi:to_text(Name) | Names])
    end;
numbers([], Numbers, Ids, Names) ->
    {lists:reverse(Numbers), Ids, Names}.

number(N) when N < 16#8000 -> <<N:16>>;
number(N) when N < 16#400000 -> <<2#10:2, N:22>>;
number(N) when N < 16#40000000 -> <<2#11:2, N:30>>.

%% Goes from the last byte to the first, so a node comes up before its parts and
%% its last part comes up first. Left is the nodes still to do, and Out the bytes
%% after them. Line is where the statement after them is
pack([{identifier, _, Name} | Left], Line, Out, Ids, Names, T) ->
    Key = key(Name),
    case Ids of
        #{Key := Id} when Id < ?SHORT_NAMES ->
            pack(Left, Line, [?FIRST_IDENTIFIER + Id | Out], Ids, Names, T);
        #{Key := Id} ->
            numbered(?IDENTIFIER, Id, Left, Line, Out, Ids, Names, T);
        _ ->
            new_name(?IDENTIFIER, Key, Left, Line, Out, Ids, Names, T)
    end;
pack([{member_expression, _, A, {dot, Name, _}} | Left], Line, Out, Ids, Names, T) ->
    name(?DOT, key(Name), [A | Left], Line, Out, Ids, Names, T);
pack([{call_expression, _, A, List} | Left], Line, Out, Ids, Names, T) when length(List) =< 3 ->
    Left1 = lists:reverse(List, [A | Left]),
    pack(Left1, Line, [?CALL + length(List) | Out], Ids, Names, T);
pack([{string_literal, _, Text} | Left], Line, Out, Ids, Names, T) ->
    name(?STRING, key(Text), Left, Line, Out, Ids, Names, T);
pack([{stmt_with_line, At, A} | Left], Line, Out, Ids, Names, T) ->
    Out1 =
        case Line - At of
            0 -> [?SAME_LINE | Out];
            1 -> [?NEXT_LINE | Out];
            By when By >= -128, By < 128 -> [?LINE8, By band 255 | Out];
            By -> [?LINE32, <<By:32>> | Out]
        end,
    pack([A | Left], At, Out1, Ids, Names, T);
pack([{expression_statement, A, none} | Left], Line, Out, Ids, Names, T) ->
    pack([A | Left], Line, [?EXPRESSION | Out], Ids, Names, T);
pack([{return_statement, {some, A}} | Left], Line, Out, Ids, Names, T) ->
    pack([A | Left], Line, [?RETURN | Out], Ids, Names, T);
pack([{variable_declarator, A, {some, B}} | Left], Line, Out, Ids, Names, T) ->
    pack([B, A | Left], Line, [?DECLARATOR | Out], Ids, Names, T);
pack([{Kind, _, Operator, A, B} | Left], Line, Out, Ids, Names, T) when
    Kind =:= binary_expression; Kind =:= logical_expression; Kind =:= assignment_expression
->
    pack([B, A | Left], Line, op(Operator, Out, T), Ids, Names, T);
pack([{unary_expression, _, Operator, A} | Left], Line, Out, Ids, Names, T) ->
    pack([A | Left], Line, op(Operator, Out, T), Ids, Names, T);
%% the browser's vm reads 1e400 as a float that no bytes stand for
pack([{number_literal, Span, {finite_number, Value}} | Left], Line, Out, Ids, Names, T) when
    Value > 1.7976931348623157e308
->
    pack([{number_literal, Span, infinite_number} | Left], Line, Out, Ids, Names, T);
pack([{number_literal, _, {finite_number, Value}} | Left], Line, Out, Ids, Names, T) ->
    pack(Left, Line, float(Value, Out), Ids, Names, T);
pack([{identifier_name, Name, _} | Left], Line, Out, Ids, Names, T) ->
    name(?KEY, key(Name), Left, Line, Out, Ids, Names, T);
pack([{identifier_pattern, Name, _} | Left], Line, Out, Ids, Names, T) ->
    name(?PATTERN, key(Name), Left, Line, Out, Ids, Names, T);
pack([{some, {named_binding, Name, _}} | Left], Line, Out, Ids, Names, T) ->
    name(?BINDING, key(Name), Left, Line, Out, Ids, Names, T);
pack([{declared_var, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?VAR, Name, Left, Line, Out, Ids, Names, T);
pack([{declared_param, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?PARAM, Name, Left, Line, Out, Ids, Names, T);
pack([{declared_let, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?LET, Name, Left, Line, Out, Ids, Names, T);
pack([{declared_const, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?CONST, Name, Left, Line, Out, Ids, Names, T);
pack([{declared_fn_name, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?FN_NAME, Name, Left, Line, Out, Ids, Names, T);
pack([{early_let, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?EARLY_LET, Name, Left, Line, Out, Ids, Names, T);
pack([{early_const, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?EARLY_CONST, Name, Left, Line, Out, Ids, Names, T);
pack([{uses, Name} | Left], Line, Out, Ids, Names, T) ->
    name(?USES, Name, Left, Line, Out, Ids, Names, T);
pack([{optional_member_expression, _, A, {dot, Name, _}} | Left], Line, Out, Ids, Names, T) ->
    pack([Name, A | Left], Line, [?OPTIONAL_DOT | Out], Ids, Names, T);
pack([{tagged_template_expression, Span, A, B} | Left], Line, Out, Ids, Names, T) ->
    pack([B, A | Left], Line, [?TAGGED, <<Span:32>> | Out], Ids, Names, T);
pack([Name | Left], Line, Out, Ids, Names, T) when is_binary(Name) ->
    name(?NAME, key(Name), Left, Line, Out, Ids, Names, T);
pack([Atom | Left], Line, Out, Ids, Names, T) when is_atom(Atom) ->
    pack(Left, Line, op(Atom, Out, T), Ids, Names, T);
pack([Value | Left], Line, Out, Ids, Names, T) when is_integer(Value) ->
    pack(Left, Line, int(Value, Out), Ids, Names, T);
pack([Node | Left], Line, Out, Ids, Names, T) when is_tuple(Node) ->
    Kind = element(1, Node),
    {Ops, Nodes} = T,
    {_, Shape} = element(map_get(Kind, Ops) + 1, Nodes),
    parts(Shape, Node, Left, Line, op(Kind, Out, T), Ids, Names, T);
pack([List | Left], Line, Out, Ids, Names, T) ->
    case length(List) of
        Length when Length =< 3 ->
            pack(lists:reverse(List, Left), Line, [?SHORT_LIST + Length | Out], Ids, Names, T);
        Length when Length < ?LONG_LIST ->
            pack(lists:reverse(List, Left), Line, [?LIST, Length | Out], Ids, Names, T);
        Length ->
            Out1 = case Length < 255 of
                true -> [?LIST, Length | Out];
                false -> [?LIST, 255, <<Length:32>> | Out]
            end,
            {Line1, Out2, Ids1, Names1} =
                in_pieces(lists:reverse(List), Length, Line, Out1, Ids, Names, T),
            pack(Left, Line1, Out2, Ids1, Names1, T)
    end;
pack([], Line, Out, Ids, Names, _) ->
    {Line, Out, Ids, Names}.

%% A byte takes two words in Out, more than the syntax itself does. So what the many
%% statements of a big function come to is put in binaries on the way
in_pieces([], _, Line, Out, Ids, Names, _) ->
    {Line, Out, Ids, Names};
in_pieces(Nodes, Left, Line, Out, Ids, Names, T) ->
    {Piece, Nodes1} = lists:split(min(?PIECE, Left), Nodes),
    {Line1, Bytes, Ids1, Names1} = pack(Piece, Line, [], Ids, Names, T),
    in_pieces(Nodes1, Left - ?PIECE, Line1, [iolist_to_binary(Bytes) | Out], Ids1, Names1, T).

op(Kind, Out, {Ops, _}) ->
    case map_get(Kind, Ops) of
        Op when Op < ?COMMON -> [Op | Out];
        Op -> [?RARE, Op - ?COMMON | Out]
    end.

key(Name) -> arc_compiler_name_ffi:of_text(Name).

name(Op, Key, Left, Line, Out, Ids, Names, T) ->
    case Ids of
        #{Key := Id} -> numbered(Op, Id, Left, Line, Out, Ids, Names, T);
        _ -> new_name(Op, Key, Left, Line, Out, Ids, Names, T)
    end.

new_name(Op, Key, Left, Line, Out, Ids, Names, T) ->
    Id = map_size(Ids),
    Names1 = [arc_compiler_name_ffi:to_text(Key) | Names],
    numbered(Op, Id, Left, Line, Out, Ids#{Key => Id}, Names1, T).

numbered(Op, Id, Left, Line, Out, Ids, Names, T) when Id < 16#100 ->
    pack(Left, Line, [Op, Id | Out], Ids, Names, T);
numbered(Op, Id, Left, Line, Out, Ids, Names, T) when Id < 16#10000 ->
    pack(Left, Line, [Op + 1, Id bsr 8, Id band 255 | Out], Ids, Names, T);
numbered(Op, Id, Left, Line, Out, Ids, Names, T) ->
    pack(Left, Line, [?WIDE, <<Id:32>>, Op | Out], Ids, Names, T).

parts(s, _, Left, Line, Out, Ids, Names, T) ->
    pack(Left, Line, Out, Ids, Names, T);
parts(a, {_, A}, Left, Line, Out, Ids, Names, T) ->
    pack([A | Left], Line, Out, Ids, Names, T);
parts(k, {_, Key}, Left, Line, Out, Ids, Names, T) ->
    name(?NAME, Key, Left, Line, Out, Ids, Names, T);
parts(sa, {_, _, A}, Left, Line, Out, Ids, Names, T) ->
    pack([A | Left], Line, Out, Ids, Names, T);
parts(as, {_, A, _}, Left, Line, Out, Ids, Names, T) ->
    pack([A | Left], Line, Out, Ids, Names, T);
parts(n, {_, A, _}, Left, Line, Out, Ids, Names, T) ->
    pack([{number_literal, 0, A} | Left], Line, Out, Ids, Names, T);
parts(ab, {_, A, B}, Left, Line, Out, Ids, Names, T) ->
    pack([B, A | Left], Line, Out, Ids, Names, T);
parts(sab, {_, _, A, B}, Left, Line, Out, Ids, Names, T) ->
    pack([B, A | Left], Line, Out, Ids, Names, T);
parts(abc, {_, A, B, C}, Left, Line, Out, Ids, Names, T) ->
    pack([C, B, A | Left], Line, Out, Ids, Names, T);
parts(sabc, {_, _, A, B, C}, Left, Line, Out, Ids, Names, T) ->
    pack([C, B, A | Left], Line, Out, Ids, Names, T);
parts(abcd, {_, A, B, C, D}, Left, Line, Out, Ids, Names, T) ->
    pack([D, C, B, A | Left], Line, Out, Ids, Names, T);
parts(abcde, {_, A, B, C, D, E}, Left, Line, Out, Ids, Names, T) ->
    function(A, B, C, D, E, Left, Line, Out, Ids, Names, T);
parts(sabcde, {_, _, A, B, C, D, E}, Left, Line, Out, Ids, Names, T) ->
    function(A, B, C, D, E, Left, Line, Out, Ids, Names, T).

function(A, B, C, false, false, Left, Line, Out, Ids, Names, T) ->
    pack([C, B, A | Left], Line, [?NO_FLAGS | Out], Ids, Names, T);
function(A, B, C, D, E, Left, Line, Out, Ids, Names, T) ->
    pack([E, D, C, B, A | Left], Line, Out, Ids, Names, T).

%% not every vm can make a whole number of a big float
float(Value, Out) when Value >= 0.0, Value < 4294967296.0 ->
    case trunc(Value) of
        0 when Value =:= +0.0 -> [?WHOLE8, 0 | Out];
        Whole when Whole > 0, Whole < 16#100, Whole == Value -> [?WHOLE8, Whole | Out];
        Whole when Whole > 0, Whole == Value -> [?WHOLE32, <<Whole:32>> | Out];
        _ -> [?FLOAT, <<Value/float>> | Out]
    end;
float(Value, Out) ->
    [?FLOAT, <<Value/float>> | Out].

int(Value, Out) when Value < 16#100 -> [?INT8, Value | Out];
int(Value, Out) when Value < 16#10000 -> [?INT16, <<Value:16>> | Out];
int(Value, Out) when Value < 16#100000000 -> [?INT32, <<Value:32>> | Out];
int(Value, Out) ->
    Digits = integer_to_binary(Value),
    [?BIG, <<(byte_size(Digits)):32>>, Digits | Out].

%% Where the table of names starts, the functions, where each name starts and
%% the last one ends, then the names. Size counts the first of these too
joined(Functions, Size, {_, NewestFirst, _}) ->
    Names = lists:reverse(NewestFirst),
    Starts = starts(Names, Size + 4 * (length(Names) + 1), <<>>),
    iolist_to_binary([<<Size:32>>, lists:reverse(Functions), Starts, Names]).

starts([Name | Names], At, Starts) ->
    starts(Names, At + byte_size(Name), <<Starts/binary, At:32>>);
starts([], End, Starts) ->
    <<Starts/binary, End:32>>.

text_start(Packed, At) ->
    <<_:At/binary, Rest/binary>> = Packed,
    {Start, _} = read_number(Rest),
    Start.

size(Packed, At) ->
    {Size, _} = function_at(Packed, At),
    Size.

outline(Packed, At) ->
    {_, Rest} = function_at(Packed, At),
    {{outline, Info, Free}, _} = read_outline(Rest, Packed),
    {outline, Info, [key(Name) || Name <- Free]}.

%% reads back what pack wrote
unpack(Packed, At) ->
    {Size, Rest} = function_at(Packed, At),
    <<Bytes:Size/binary, _/binary>> = Rest,
    {Outline, Rest1} = read_outline(Bytes, Packed),
    {Line, Syntax} = read_number(Rest1),
    [Top, Function] = unpack(Syntax, names(Packed, Size), ?NODES, Line, []),
    {packed_function, Outline, Function, Top}.

function_at(Packed, At) ->
    <<_:At/binary, Rest/binary>> = Packed,
    {_, Rest1} = read_number(Rest),
    read_number(Rest1).

read_outline(<<Info:16, Rest/binary>>, Packed) ->
    {Length, Rest1} = read_number(Rest),
    {Free, Rest2} = read_names(Length, Rest1, Packed, []),
    {{outline, Info, Free}, Rest2}.

read_names(0, Rest, _, Names) ->
    {lists:reverse(Names), Rest};
read_names(Length, Rest, Packed, Names) ->
    {Id, Rest1} = read_number(Rest),
    read_names(Length - 1, Rest1, Packed, [name(Id, Packed) | Names]).

read_number(<<0:1, N:15, Rest/binary>>) -> {N, Rest};
read_number(<<2#10:2, N:22, Rest/binary>>) -> {N, Rest};
read_number(<<2#11:2, N:30, Rest/binary>>) -> {N, Rest}.

unpack(<<Op, Rest/binary>>, Packed, Nodes, Line, Stack) when Op >= ?FIRST_IDENTIFIER ->
    Name = name(Op - ?FIRST_IDENTIFIER, Packed),
    unpack(Rest, Packed, Nodes, Line, [{identifier, 0, Name} | Stack]);
unpack(<<Op, Id, Rest/binary>>, Packed, Nodes, Line, Stack) when Op >= ?NAME, (Op - ?NAME) band 1 =:= 0 ->
    unpack(Rest, Packed, Nodes, Line, named(Op, name(Id, Packed), Stack));
unpack(<<Op, Id:16, Rest/binary>>, Packed, Nodes, Line, Stack) when Op >= ?NAME ->
    unpack(Rest, Packed, Nodes, Line, named(Op - 1, name(Id, Packed), Stack));
unpack(<<?WIDE, Id:32, Op, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, named(Op, name(Id, Packed), Stack));
unpack(<<?SAME_LINE, Rest/binary>>, Packed, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line, [{stmt_with_line, Line, A} | Stack]);
unpack(<<?NEXT_LINE, Rest/binary>>, Packed, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line + 1, [{stmt_with_line, Line, A} | Stack]);
unpack(<<?LINE8, By/signed, Rest/binary>>, Packed, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line + By, [{stmt_with_line, Line, A} | Stack]);
unpack(<<?LINE32, By:32/signed, Rest/binary>>, Packed, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line + By, [{stmt_with_line, Line, A} | Stack]);
unpack(<<Op, Rest/binary>>, Packed, Nodes, Line, Stack) when Op >= ?CALL ->
    {List, [A | Stack1]} = take(Op - ?CALL, Stack, []),
    unpack(Rest, Packed, Nodes, Line, [{call_expression, 0, A, List} | Stack1]);
unpack(<<Op, Rest/binary>>, Packed, Nodes, Line, Stack) when Op >= ?SHORT_LIST ->
    unpack(Rest, Packed, Nodes, Line, list(Op - ?SHORT_LIST, Stack));
unpack(<<?LIST, 255, Length:32, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, list(Length, Stack));
unpack(<<?LIST, Length, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, list(Length, Stack));
unpack(<<?WHOLE8, Value, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [{number_literal, 0, {finite_number, float(Value)}} | Stack]);
unpack(<<?WHOLE32, Value:32, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [{number_literal, 0, {finite_number, float(Value)}} | Stack]);
unpack(<<?FLOAT, Value/float, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [{number_literal, 0, {finite_number, Value}} | Stack]);
unpack(<<?INT8, Value, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [Value | Stack]);
unpack(<<?INT16, Value:16, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [Value | Stack]);
unpack(<<?INT32, Value:32, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [Value | Stack]);
unpack(<<?BIG, Size:32, Digits:Size/binary, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [binary_to_integer(Digits) | Stack]);
unpack(<<?TAGGED, End:32, Rest/binary>>, Packed, Nodes, Line, [B, A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line, [{tagged_template_expression, End, A, B} | Stack]);
unpack(<<?EXPRESSION, Rest/binary>>, Packed, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line, [{expression_statement, A, none} | Stack]);
unpack(<<?RETURN, Rest/binary>>, Packed, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line, [{return_statement, {some, A}} | Stack]);
unpack(<<?DECLARATOR, Rest/binary>>, Packed, Nodes, Line, [B, A | Stack]) ->
    unpack(Rest, Packed, Nodes, Line, [{variable_declarator, A, {some, B}} | Stack]);
unpack(<<?OPTIONAL_DOT, Rest/binary>>, Packed, Nodes, Line, [Name, A | Stack]) ->
    Node = {optional_member_expression, 0, A, {dot, Name, 0}},
    unpack(Rest, Packed, Nodes, Line, [Node | Stack]);
unpack(<<?NO_FLAGS, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, [false, false | Stack]);
unpack(<<?RARE, Op, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, node(element(?COMMON + Op + 1, Nodes), Stack));
unpack(<<Op, Rest/binary>>, Packed, Nodes, Line, Stack) ->
    unpack(Rest, Packed, Nodes, Line, node(element(Op + 1, Nodes), Stack));
unpack(<<>>, _, _, _, Stack) ->
    Stack.

named(?IDENTIFIER, Name, Stack) -> [{identifier, 0, Name} | Stack];
named(?DOT, Name, [A | Stack]) -> [{member_expression, 0, A, {dot, Name, 0}} | Stack];
named(?STRING, Name, Stack) -> [{string_literal, 0, Name} | Stack];
named(?KEY, Name, Stack) -> [{identifier_name, Name, 0} | Stack];
named(?PATTERN, Name, Stack) -> [{identifier_pattern, Name, 0} | Stack];
named(?BINDING, Name, Stack) -> [{some, {named_binding, Name, 0}} | Stack];
named(?VAR, Name, Stack) -> [{declared_var, key(Name)} | Stack];
named(?PARAM, Name, Stack) -> [{declared_param, key(Name)} | Stack];
named(?LET, Name, Stack) -> [{declared_let, key(Name)} | Stack];
named(?CONST, Name, Stack) -> [{declared_const, key(Name)} | Stack];
named(?FN_NAME, Name, Stack) -> [{declared_fn_name, key(Name)} | Stack];
named(?EARLY_LET, Name, Stack) -> [{early_let, key(Name)} | Stack];
named(?EARLY_CONST, Name, Stack) -> [{early_const, key(Name)} | Stack];
named(?USES, Name, Stack) -> [{uses, key(Name)} | Stack];
named(?NAME, Name, Stack) -> [Name | Stack].

%% A function as big as where all the names start uses many of them, and most more than
%% once. So these are then all made ahead, and each is in memory once
names(<<Table:32, _/binary>> = Packed, Size) ->
    <<_:Table/binary, First:32, _/binary>> = Packed,
    case First - Table of
        Starts when Size > Starts ->
            list_to_tuple([name(Id, Packed) || Id <- lists:seq(0, Starts div 4 - 2)]);
        _ -> Packed
    end.

%% a short one is copied, since a piece of a binary takes more room than it
name(Id, Names) when is_tuple(Names) -> element(Id + 1, Names);
name(Id, Packed) ->
    <<Table:32, _/binary>> = Packed,
    Skip = Table + 4 * Id,
    <<_:Skip/binary, Start:32, End:32, _/binary>> = Packed,
    case binary:part(Packed, Start, End - Start) of
        Name when End - Start =< 64 -> binary:copy(Name);
        Text -> Text
    end.

list(Length, Stack) ->
    {List, Stack1} = take(Length, Stack, []),
    [List | Stack1].

take(0, Stack, Taken) -> {Taken, Stack};
take(Length, [A | Stack], Taken) -> take(Length - 1, Stack, [A | Taken]).

node(Atom, Stack) when is_atom(Atom) -> [Atom | Stack];
node({Kind, s}, Stack) -> [{Kind, 0} | Stack];
node({Kind, a}, [A | Stack]) -> [{Kind, A} | Stack];
node({Kind, k}, [Name | Stack]) -> [{Kind, key(Name)} | Stack];
node({Kind, sa}, [A | Stack]) -> [{Kind, 0, A} | Stack];
node({Kind, as}, [A | Stack]) -> [{Kind, A, 0} | Stack];
node({Kind, n}, [{number_literal, _, A} | Stack]) -> [{Kind, A, 0} | Stack];
node({Kind, ab}, [B, A | Stack]) -> [{Kind, A, B} | Stack];
node({Kind, sab}, [B, A | Stack]) -> [{Kind, 0, A, B} | Stack];
node({Kind, abc}, [C, B, A | Stack]) -> [{Kind, A, B, C} | Stack];
node({Kind, sabc}, [C, B, A | Stack]) -> [{Kind, 0, A, B, C} | Stack];
node({Kind, abcd}, [D, C, B, A | Stack]) -> [{Kind, A, B, C, D} | Stack];
node({Kind, abcde}, [E, D, C, B, A | Stack]) -> [{Kind, A, B, C, D, E} | Stack];
node({Kind, sabcde}, [E, D, C, B, A | Stack]) -> [{Kind, 0, A, B, C, D, E} | Stack];
node({unary_expression, Operator}, [A | Stack]) -> [{unary_expression, 0, Operator, A} | Stack];
node({Kind, Operator}, [B, A | Stack]) -> [{Kind, 0, Operator, A, B} | Stack].
