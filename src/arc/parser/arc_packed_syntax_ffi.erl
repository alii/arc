%% Packs the syntax of a function in one binary and builds it again, for
%% arc@parser@packed_syntax.
%%
%% A node is written after its parts, as one byte that says what it is, so
%% reading is a loop that takes the parts off a stack and puts the node on it.
%% Names and strings are numbers in a list that each function starts with, so that
%% its first call reads each only once. What the list has are again numbers, in a
%% table that the functions of a script or module share. Spans are not kept: they
%% read back as 0.
-module(arc_packed_syntax_ffi).
-export([no_names/0, pack/4, joined/3, text/2, size/2, outline/2, unpack/2]).
-compile({inline, [op/3, numbered_op/2, numbered/9, parts/9, function/12, float/2, int/2, key/1, own/2, word/2]}).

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
%% the compiler works this out
-define(OP(Kind), map_get(Kind, ?OPS)).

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
%% where in the text around it a function's is, as two numbers
-define(TEXT, 114).
%% each with the number of a name in 8 bits, or in 16 for the byte after it
-define(NAME, 115).
-define(IDENTIFIER, 117).
-define(DOT, 119).
-define(STRING, 121).
-define(KEY, 123).
-define(PATTERN, 125).
-define(BINDING, 127).
-define(VAR, 129).
-define(PARAM, 131).
-define(LET, 133).
-define(CONST, 135).
-define(FN_NAME, 137).
-define(EARLY_LET, 139).
-define(EARLY_CONST, 141).
-define(USES, 143).
%% an identifier with one of the first names
-define(FIRST_IDENTIFIER, 145).
-define(SHORT_NAMES, 111).

%% What a name is filed under in the function's own list. To look for a text in a small map
%% is slow, so a long name goes by its number in the table
own(Name, _) when is_integer(Name) -> Name;
own(_, Id) -> -1 - Id.

%% The names met so far, each with its number, the same newest first, and the tables
%% above. A name is filed as name_id.gleam has it, which is most often a number, and that
%% is quicker to look up than a text. The browser's vm makes a literal anew each time it
%% is used, so these are handed on from here
no_names() -> {#{}, [], {?OPS, ?NODES}}.

%% Where its text starts and how long that is, the size of the rest, what the code
%% around it needs to know, the names it has, of which that knows the first, and then
%% its syntax
pack({packed_function, {outline, Info, Free}, Function, Top}, Start, TextSize, {Ids, Names, T}) ->
    {Own, Newest, Table} = listed(Free, #{}, [], {Ids, Names}),
    {Line, Out, Own1, Newest1, {Ids1, Names1}} =
        pack([Top, Function], 0, [], Own, Newest, Table, T),
    Count = map_size(Own),
    Others = map_size(Own1) - Count,
    {First, Out1} = numbers(Others, Newest1, number(Line, Out)),
    {[], Out2} = numbers(Count, First, number(Others, Out1)),
    Bytes = bytes([Info bsr 8, Info band 255 | number(Count, Out2)], <<>>),
    Packed = number(Start, number(TextSize, number(iolist_size(Bytes), Bytes))),
    {iolist_to_binary(Packed), {Ids1, Names1, T}}.

%% the list of a function's names as it starts out. Own has where each is in it, and
%% Newest their numbers in the table, newest first
listed([Name | Left], Own, Newest, Table) ->
    {Id, Table1} = in_table(Name, Table),
    listed(Left, Own#{own(Name, Id) => map_size(Own)}, [Id | Newest], Table1);
listed([], Own, Newest, Table) ->
    {Own, Newest, Table}.

in_table(Name, {Ids, Names} = Table) ->
    case Ids of
        #{Name := Id} ->
            {Id, Table};
        _ ->
            Id = map_size(Ids),
            {Id, {Ids#{Name => Id}, [arc_compiler_name_ffi:to_text(Name) | Names]}}
    end.

%% These put what they are given ahead of Out, which has single bytes and now and then
%% a binary. First a number that is most often small, and then a row of them
number(N, Out) when N < 16#8000 -> [N bsr 8, N band 255 | Out];
number(N, Out) when N < 16#400000 -> [16#80 bor (N bsr 16), (N bsr 8) band 255, N band 255 | Out];
number(N, Out) when N < 16#40000000 -> word(16#C0000000 bor N, Out).

numbers(0, Ids, Out) -> {Ids, Out};
numbers(Count, [Id | Ids], Out) -> numbers(Count - 1, Ids, number(Id, Out)).

word(N, Out) ->
    [(N bsr 24) band 255, (N bsr 16) band 255, (N bsr 8) band 255, N band 255 | Out].

%% Puts most of Out in one binary, sixteen bytes at a time, which is a good deal quicker
%% than iolist_to_binary is with single ones. That gets the rest
bytes([A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P | Out], Bytes) when
    is_integer(A), is_integer(B), is_integer(C), is_integer(D), is_integer(E), is_integer(F),
    is_integer(G), is_integer(H), is_integer(I), is_integer(J), is_integer(K), is_integer(L),
    is_integer(M), is_integer(N), is_integer(O), is_integer(P)
->
    bytes(Out, <<Bytes/binary, A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P>>);
bytes([Piece | [_, _, _, _, _, _, _, _, _, _, _, _, _, _, _ | _] = Out], Bytes) ->
    case is_binary(Piece) of
        true -> bytes(Out, <<Bytes/binary, Piece/binary>>);
        false -> bytes(Out, <<Bytes/binary, Piece>>)
    end;
bytes(Out, Bytes) ->
    [Bytes | Out].

%% Goes from the last byte to the first, so a node comes up before its parts and
%% its last part comes up first. Left is the nodes still to do, and Out the bytes
%% after them. Line is where the statement after them is. The kinds that come up most
%% have clauses of their own
pack([{identifier, _, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?IDENTIFIER, key(Name), Left, Line, Out, Own, Newest, Table, T);
pack([{member_expression, _, A, {dot, Name, _}} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?DOT, key(Name), [A | Left], Line, Out, Own, Newest, Table, T);
pack([{call_expression, _, A, []} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, [?CALL | Out], Own, Newest, Table, T);
pack([{call_expression, _, A, [B]} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([B, A | Left], Line, [?CALL + 1 | Out], Own, Newest, Table, T);
pack([{call_expression, _, A, [B, C]} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([C, B, A | Left], Line, [?CALL + 2 | Out], Own, Newest, Table, T);
pack([{call_expression, _, A, [B, C, D]} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([D, C, B, A | Left], Line, [?CALL + 3 | Out], Own, Newest, Table, T);
pack([{string_literal, _, Text} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?STRING, key(Text), Left, Line, Out, Own, Newest, Table, T);
pack([{stmt_with_line, At, A} | Left], Line, Out, Own, Newest, Table, T) ->
    Out1 =
        case Line - At of
            0 -> [?SAME_LINE | Out];
            1 -> [?NEXT_LINE | Out];
            By when By >= -128, By < 128 -> [?LINE8, By band 255 | Out];
            By -> [?LINE32 | word(By, Out)]
        end,
    pack([A | Left], At, Out1, Own, Newest, Table, T);
pack([{expression_statement, A, none} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, [?EXPRESSION | Out], Own, Newest, Table, T);
pack([{return_statement, {some, A}} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, [?RETURN | Out], Own, Newest, Table, T);
pack([{variable_declarator, A, {some, B}} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([B, A | Left], Line, [?DECLARATOR | Out], Own, Newest, Table, T);
pack([{Kind, _, Operator, A, B} | Left], Line, Out, Own, Newest, Table, T) when
    Kind =:= binary_expression; Kind =:= logical_expression; Kind =:= assignment_expression
->
    pack([B, A | Left], Line, op(Operator, Out, T), Own, Newest, Table, T);
pack([{unary_expression, _, Operator, A} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, op(Operator, Out, T), Own, Newest, Table, T);
%% the browser's vm reads 1e400 as a float that no bytes stand for
pack([{number_literal, Span, {finite_number, Value}} | Left], Line, Out, Own, Newest, Table, T) when
    Value > 1.7976931348623157e308
->
    pack([{number_literal, Span, infinite_number} | Left], Line, Out, Own, Newest, Table, T);
pack([{number_literal, _, {finite_number, Value}} | Left], Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, float(Value, Out), Own, Newest, Table, T);
pack([{constant_array, _, Values} | Left], Line, Out, Own, Newest, Table, T) ->
    Literals = arc@compiler@const_fold:literals(Values),
    pack([{array_expression, 0, Literals} | Left], Line, Out, Own, Newest, Table, T);
pack([{identifier_name, Name, _} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?KEY, key(Name), Left, Line, Out, Own, Newest, Table, T);
pack([{identifier_pattern, Name, _} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?PATTERN, key(Name), Left, Line, Out, Own, Newest, Table, T);
pack([{some, {named_binding, Name, _}} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?BINDING, key(Name), Left, Line, Out, Own, Newest, Table, T);
pack([{some, A} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, [?OP(some) | Out], Own, Newest, Table, T);
pack([{this_expression, _} | Left], Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, [?OP(this_expression) | Out], Own, Newest, Table, T);
pack([{variable_declaration, A, B} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([B, A | Left], Line, [?OP(variable_declaration) | Out], Own, Newest, Table, T);
pack([{block_statement, A} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, [?OP(block_statement) | Out], Own, Newest, Table, T);
pack([{if_statement, A, B, C} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([C, B, A | Left], Line, [?OP(if_statement) | Out], Own, Newest, Table, T);
pack([{scope_node, A, B, C, D} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([D, C, B, A | Left], Line, [?OP(scope_node) | Out], Own, Newest, Table, T);
pack([{declared_var, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?VAR, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{declared_param, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?PARAM, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{declared_let, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?LET, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{declared_const, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?CONST, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{declared_fn_name, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?FN_NAME, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{early_let, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?EARLY_LET, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{early_const, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?EARLY_CONST, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{uses, Name} | Left], Line, Out, Own, Newest, Table, T) ->
    name(?USES, Name, Left, Line, Out, Own, Newest, Table, T);
pack([{text_at, From, Size} | Left], Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, [?TEXT | number(From, number(Size, Out))], Own, Newest, Table, T);
pack([{optional_member_expression, _, A, {dot, Name, _}} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([Name, A | Left], Line, [?OPTIONAL_DOT | Out], Own, Newest, Table, T);
pack([{tagged_template_expression, Span, A, B} | Left], Line, Out, Own, Newest, Table, T) ->
    pack([B, A | Left], Line, [?TAGGED | word(Span, Out)], Own, Newest, Table, T);
pack([none | Left], Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, [?OP(none) | Out], Own, Newest, Table, T);
pack([false | Left], Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, [?OP(false) | Out], Own, Newest, Table, T);
pack([Atom | Left], Line, Out, Own, Newest, Table, T) when is_atom(Atom) ->
    pack(Left, Line, op(Atom, Out, T), Own, Newest, Table, T);
pack([Value | Left], Line, Out, Own, Newest, Table, T) when is_integer(Value) ->
    pack(Left, Line, int(Value, Out), Own, Newest, Table, T);
pack([Node | Left], Line, Out, Own, Newest, Table, {Ops, Nodes} = T) when is_tuple(Node) ->
    Op = map_get(element(1, Node), Ops),
    {_, Shape} = element(Op + 1, Nodes),
    parts(Shape, Node, Left, Line, numbered_op(Op, Out), Own, Newest, Table, T);
pack([[] | Left], Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, [?SHORT_LIST | Out], Own, Newest, Table, T);
pack([[A] | Left], Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, [?SHORT_LIST + 1 | Out], Own, Newest, Table, T);
pack([[A, B] | Left], Line, Out, Own, Newest, Table, T) ->
    pack([B, A | Left], Line, [?SHORT_LIST + 2 | Out], Own, Newest, Table, T);
pack([[A, B, C] | Left], Line, Out, Own, Newest, Table, T) ->
    pack([C, B, A | Left], Line, [?SHORT_LIST + 3 | Out], Own, Newest, Table, T);
pack([List | Left], Line, Out, Own, Newest, Table, T) when is_list(List) ->
    case length(List) of
        Length when Length < ?LONG_LIST ->
            pack(lists:reverse(List, Left), Line, [?LIST, Length | Out], Own, Newest, Table, T);
        Length ->
            Out1 = case Length < 255 of
                true -> [?LIST, Length | Out];
                false -> [?LIST, 255 | word(Length, Out)]
            end,
            {Line1, Out2, Own1, Newest1, Table1} =
                in_pieces(lists:reverse(List), Length, Line, Out1, Own, Newest, Table, T),
            pack(Left, Line1, Out2, Own1, Newest1, Table1, T)
    end;
pack([Name | Left], Line, Out, Own, Newest, Table, T) ->
    name(?NAME, key(Name), Left, Line, Out, Own, Newest, Table, T);
pack([], Line, Out, Own, Newest, Table, _) ->
    {Line, Out, Own, Newest, Table}.

%% A byte takes two words in Out, more than the syntax itself does. So what the many
%% statements of a big function come to is put in binaries on the way
in_pieces([], _, Line, Out, Own, Newest, Table, _) ->
    {Line, Out, Own, Newest, Table};
in_pieces(Nodes, Left, Line, Out, Own, Newest, Table, T) ->
    {Piece, Nodes1} = lists:split(min(?PIECE, Left), Nodes),
    {Line1, Out1, Own1, Newest1, Table1} = pack(Piece, Line, [], Own, Newest, Table, T),
    Bytes = iolist_to_binary(bytes(Out1, <<>>)),
    in_pieces(Nodes1, Left - ?PIECE, Line1, [Bytes | Out], Own1, Newest1, Table1, T).

op(Kind, Out, {Ops, _}) -> numbered_op(map_get(Kind, Ops), Out).

numbered_op(Op, Out) when Op < ?COMMON -> [Op | Out];
numbered_op(Op, Out) -> [?RARE, Op - ?COMMON | Out].

key(Name) -> arc_bytecode_key_ffi:exact(Name).

name(Op, Key, Left, Line, Out, Own, Newest, Table, T) when is_integer(Key) ->
    case Own of
        #{Key := Id} -> numbered(Op, Id, Left, Line, Out, Own, Newest, Table, T);
        _ -> new_name(Op, Key, in_table(Key, Table), Left, Line, Out, Own, Newest, T)
    end;
name(Op, Key, Left, Line, Out, Own, Newest, Table, T) ->
    {TableId, Table1} = Found = in_table(Key, Table),
    OwnKey = own(Key, TableId),
    case Own of
        #{OwnKey := Id} -> numbered(Op, Id, Left, Line, Out, Own, Newest, Table1, T);
        _ -> new_name(Op, Key, Found, Left, Line, Out, Own, Newest, T)
    end.

new_name(Op, Key, {TableId, Table}, Left, Line, Out, Own, Newest, T) ->
    Id = map_size(Own),
    Own1 = Own#{own(Key, TableId) => Id},
    numbered(Op, Id, Left, Line, Out, Own1, [TableId | Newest], Table, T).

numbered(?IDENTIFIER, Id, Left, Line, Out, Own, Newest, Table, T) when Id < ?SHORT_NAMES ->
    pack(Left, Line, [?FIRST_IDENTIFIER + Id | Out], Own, Newest, Table, T);
numbered(Op, Id, Left, Line, Out, Own, Newest, Table, T) when Id < 16#100 ->
    pack(Left, Line, [Op, Id | Out], Own, Newest, Table, T);
numbered(Op, Id, Left, Line, Out, Own, Newest, Table, T) when Id < 16#10000 ->
    pack(Left, Line, [Op + 1, Id bsr 8, Id band 255 | Out], Own, Newest, Table, T);
numbered(Op, Id, Left, Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, [?WIDE | word(Id, [Op | Out])], Own, Newest, Table, T).

parts(s, _, Left, Line, Out, Own, Newest, Table, T) ->
    pack(Left, Line, Out, Own, Newest, Table, T);
parts(a, {_, A}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, Out, Own, Newest, Table, T);
parts(k, {_, Key}, Left, Line, Out, Own, Newest, Table, T) ->
    name(?NAME, Key, Left, Line, Out, Own, Newest, Table, T);
parts(sa, {_, _, A}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, Out, Own, Newest, Table, T);
parts(as, {_, A, _}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([A | Left], Line, Out, Own, Newest, Table, T);
parts(n, {_, A, _}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([{number_literal, 0, A} | Left], Line, Out, Own, Newest, Table, T);
parts(ab, {_, A, B}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([B, A | Left], Line, Out, Own, Newest, Table, T);
parts(sab, {_, _, A, B}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([B, A | Left], Line, Out, Own, Newest, Table, T);
parts(abc, {_, A, B, C}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([C, B, A | Left], Line, Out, Own, Newest, Table, T);
parts(sabc, {_, _, A, B, C}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([C, B, A | Left], Line, Out, Own, Newest, Table, T);
parts(abcd, {_, A, B, C, D}, Left, Line, Out, Own, Newest, Table, T) ->
    pack([D, C, B, A | Left], Line, Out, Own, Newest, Table, T);
parts(abcde, {_, A, B, C, D, E}, Left, Line, Out, Own, Newest, Table, T) ->
    function(A, B, C, D, E, Left, Line, Out, Own, Newest, Table, T);
parts(sabcde, {_, _, A, B, C, D, E}, Left, Line, Out, Own, Newest, Table, T) ->
    function(A, B, C, D, E, Left, Line, Out, Own, Newest, Table, T).

function(A, B, C, false, false, Left, Line, Out, Own, Newest, Table, T) ->
    pack([C, B, A | Left], Line, [?NO_FLAGS | Out], Own, Newest, Table, T);
function(A, B, C, D, E, Left, Line, Out, Own, Newest, Table, T) ->
    pack([E, D, C, B, A | Left], Line, Out, Own, Newest, Table, T).

%% not every vm can make a whole number of a big float
float(Value, Out) when Value >= 0.0, Value < 4294967296.0 ->
    case trunc(Value) of
        0 when Value =:= +0.0 -> [?WHOLE8, 0 | Out];
        Whole when Whole > 0, Whole < 16#100, Whole == Value -> [?WHOLE8, Whole | Out];
        Whole when Whole > 0, Whole == Value -> [?WHOLE32 | word(Whole, Out)];
        _ -> bits(Value, Out)
    end;
float(Value, Out) ->
    bits(Value, Out).

bits(Value, Out) ->
    <<First:32, Last:32>> = <<Value/float>>,
    [?FLOAT | word(First, word(Last, Out))].

int(Value, Out) when Value < 16#100 -> [?INT8, Value | Out];
int(Value, Out) when Value < 16#10000 -> [?INT16, Value bsr 8, Value band 255 | Out];
int(Value, Out) when Value < 16#100000000 -> [?INT32 | word(Value, Out)];
int(Value, Out) ->
    Digits = integer_to_binary(Value),
    [?BIG | word(byte_size(Digits), [Digits | Out])].

%% Where the table of names starts, the functions, where each name starts and
%% the last one ends, then the names. Size counts the first of these too
joined(Functions, Size, {_, NewestFirst, _}) ->
    Names = lists:reverse(NewestFirst),
    Starts = starts(Names, Size + 4 * (length(Names) + 1), <<>>),
    iolist_to_binary([<<Size:32>>, lists:reverse(Functions), Starts, Names]).

starts([Name | Names], At, Starts) when is_binary(Name) ->
    starts(Names, At + byte_size(Name), <<Starts/binary, At:32>>);
starts([], End, Starts) ->
    <<Starts/binary, End:32>>.

%% as an ast span
text(Packed, At) ->
    <<_:At/binary, Rest/binary>> = Packed,
    {Start, Rest1} = read_number(Rest),
    {Size, _} = read_number(Rest1),
    Start bsl 32 + Start + Size.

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
    {{outline, _, Free} = Outline, Rest1} = read_outline(Bytes, Packed),
    {Others, Rest2} = read_names(Rest1, Packed),
    {Line, Syntax} = read_number(Rest2),
    [Top, Function] = unpack(Syntax, list_to_tuple(Free ++ Others), ?NODES, Line, []),
    {packed_function, Outline, Function, Top}.

function_at(Packed, At) ->
    <<_:At/binary, Rest/binary>> = Packed,
    {_, Rest1} = read_number(Rest),
    {_, Rest2} = read_number(Rest1),
    read_number(Rest2).

read_outline(<<Info:16, Rest/binary>>, Packed) ->
    {Free, Rest1} = read_names(Rest, Packed),
    {{outline, Info, Free}, Rest1}.

read_names(Bytes, <<Table:32, _/binary>> = Packed) ->
    {Length, Rest} = read_number(Bytes),
    read_names(Length, Rest, Table, Packed, []).

read_names(0, Rest, _, _, Names) ->
    {lists:reverse(Names), Rest};
read_names(Length, <<0:1, Id:15, Rest/binary>>, Table, Packed, Names) ->
    read_names(Length - 1, Rest, Table, Packed, [name(Table + 4 * Id, Packed) | Names]);
read_names(Length, Rest, Table, Packed, Names) ->
    {Id, Rest1} = read_number(Rest),
    read_names(Length - 1, Rest1, Table, Packed, [name(Table + 4 * Id, Packed) | Names]).

%% a short one is copied, since a piece of a binary takes more room than it
name(At, Packed) ->
    <<_:At/binary, Start:32, End:32, _/binary>> = Packed,
    case binary:part(Packed, Start, End - Start) of
        Name when End - Start =< 64 -> binary:copy(Name);
        Text -> Text
    end.

read_number(<<0:1, N:15, Rest/binary>>) -> {N, Rest};
read_number(<<2#10:2, N:22, Rest/binary>>) -> {N, Rest};
read_number(<<2#11:2, N:30, Rest/binary>>) -> {N, Rest}.

unpack(<<Op, Rest/binary>>, Names, Nodes, Line, Stack) when Op >= ?FIRST_IDENTIFIER ->
    Name = element(Op - ?FIRST_IDENTIFIER + 1, Names),
    unpack(Rest, Names, Nodes, Line, [{identifier, 0, Name} | Stack]);
unpack(<<Op, Id, Rest/binary>>, Names, Nodes, Line, Stack) when Op >= ?NAME, (Op - ?NAME) band 1 =:= 0 ->
    unpack(Rest, Names, Nodes, Line, named(Op, element(Id + 1, Names), Stack));
unpack(<<Op, Id:16, Rest/binary>>, Names, Nodes, Line, Stack) when Op >= ?NAME ->
    unpack(Rest, Names, Nodes, Line, named(Op - 1, element(Id + 1, Names), Stack));
unpack(<<?WIDE, Id:32, Op, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, named(Op, element(Id + 1, Names), Stack));
unpack(<<?TEXT, Rest/binary>>, Names, Nodes, Line, Stack) ->
    {From, Rest1} = read_number(Rest),
    {Size, Rest2} = read_number(Rest1),
    unpack(Rest2, Names, Nodes, Line, [{text_at, From, Size} | Stack]);
unpack(<<?SAME_LINE, Rest/binary>>, Names, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Names, Nodes, Line, [{stmt_with_line, Line, A} | Stack]);
unpack(<<?NEXT_LINE, Rest/binary>>, Names, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Names, Nodes, Line + 1, [{stmt_with_line, Line, A} | Stack]);
unpack(<<?LINE8, By/signed, Rest/binary>>, Names, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Names, Nodes, Line + By, [{stmt_with_line, Line, A} | Stack]);
unpack(<<?LINE32, By:32/signed, Rest/binary>>, Names, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Names, Nodes, Line + By, [{stmt_with_line, Line, A} | Stack]);
unpack(<<Op, Rest/binary>>, Names, Nodes, Line, Stack) when Op >= ?CALL ->
    {List, [A | Stack1]} = take(Op - ?CALL, Stack, []),
    unpack(Rest, Names, Nodes, Line, [{call_expression, 0, A, List} | Stack1]);
unpack(<<Op, Rest/binary>>, Names, Nodes, Line, Stack) when Op >= ?SHORT_LIST ->
    unpack(Rest, Names, Nodes, Line, list(Op - ?SHORT_LIST, Stack));
unpack(<<?LIST, 255, Length:32, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, list(Length, Stack));
unpack(<<?LIST, Length, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, list(Length, Stack));
unpack(<<?WHOLE8, Value, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [{number_literal, 0, {finite_number, float(Value)}} | Stack]);
unpack(<<?WHOLE32, Value:32, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [{number_literal, 0, {finite_number, float(Value)}} | Stack]);
unpack(<<?FLOAT, Value/float, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [{number_literal, 0, {finite_number, Value}} | Stack]);
unpack(<<?INT8, Value, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [Value | Stack]);
unpack(<<?INT16, Value:16, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [Value | Stack]);
unpack(<<?INT32, Value:32, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [Value | Stack]);
unpack(<<?BIG, Size:32, Digits:Size/binary, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [binary_to_integer(Digits) | Stack]);
unpack(<<?TAGGED, End:32, Rest/binary>>, Names, Nodes, Line, [B, A | Stack]) ->
    unpack(Rest, Names, Nodes, Line, [{tagged_template_expression, End, A, B} | Stack]);
unpack(<<?EXPRESSION, Rest/binary>>, Names, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Names, Nodes, Line, [{expression_statement, A, none} | Stack]);
unpack(<<?RETURN, Rest/binary>>, Names, Nodes, Line, [A | Stack]) ->
    unpack(Rest, Names, Nodes, Line, [{return_statement, {some, A}} | Stack]);
unpack(<<?DECLARATOR, Rest/binary>>, Names, Nodes, Line, [B, A | Stack]) ->
    unpack(Rest, Names, Nodes, Line, [{variable_declarator, A, {some, B}} | Stack]);
unpack(<<?OPTIONAL_DOT, Rest/binary>>, Names, Nodes, Line, [Name, A | Stack]) ->
    Node = {optional_member_expression, 0, A, {dot, Name, 0}},
    unpack(Rest, Names, Nodes, Line, [Node | Stack]);
unpack(<<?NO_FLAGS, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, [false, false | Stack]);
unpack(<<?RARE, Op, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, node(element(?COMMON + Op + 1, Nodes), Stack));
unpack(<<Op, Rest/binary>>, Names, Nodes, Line, Stack) ->
    unpack(Rest, Names, Nodes, Line, node(element(Op + 1, Nodes), Stack));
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
