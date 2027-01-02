-module(arc_parser_ffi).
-export([decode_string_escapes/1, cook_template_string/1, unix_lines/1, attempt/1]).

-include("../rt/arc_rt_wtf8.hrl").

%% a syntax error leaves every parse function still running at once, like a js
%% throw leaves the interpreter's; parser.gleam throws it
attempt(Parse) ->
    try
        {ok, Parse()}
    catch
        throw:{syntax_error, Error} -> {error, Error}
    end.

-define(IS_HEX1(C),
    ((C >= $0 andalso C =< $9) orelse
     (C >= $a andalso C =< $f) orelse
     (C >= $A andalso C =< $F))).
-define(IS_HEX4(A, B, C, D),
    (?IS_HEX1(A) andalso ?IS_HEX1(B) andalso ?IS_HEX1(C) andalso ?IS_HEX1(D))).

%% lexer already validated escapes, so an error here is a bug
decode_string_escapes(S) when is_binary(S) ->
    case decode_escapes(S, string) of
        {ok, Cooked} -> Cooked;
        {error, invalid_escape} -> erlang:error({invalid_string_escape, S})
    end.

%% §12.9.6 template value; {error, nil} on a notescapesequence
cook_template_string(S) when is_binary(S) ->
    case decode_escapes(S, template) of
        {ok, Cooked} -> {ok, Cooked};
        {error, invalid_escape} -> {error, nil}
    end.

decode_escapes(S, Mode) ->
    case binary:match(S, <<"\\">>) of
        nomatch -> {ok, S};
        _ ->
            try
                {ok, paired(iolist_to_binary(text(S, S, 0, 0, Mode)))}
            catch
                throw:invalid_escape -> {error, invalid_escape}
            end
    end.

%% an escape and a half that is in the text itself can make a codepoint. A half begins
%% with the byte 16#ED
paired(Text) ->
    case binary:match(Text, <<16#ED>>) of
        nomatch -> Text;
        _ -> arc_rt_wtf8_ffi:paired(Text)
    end.

%% S from From on as an iolist. Text between escapes is one piece of S: the
%% first Len bytes are such text, and T comes after them
text(<<A, B, C, D, E, F, G, H, T/binary>>, S, From, Len, Mode)
    when A =/= $\\, B =/= $\\, C =/= $\\, D =/= $\\,
         E =/= $\\, F =/= $\\, G =/= $\\, H =/= $\\ ->
    text(T, S, From, Len + 8, Mode);
text(<<"\\", T/binary>>, S, From, 0, Mode) ->
    escape(T, S, From + 1, Mode);
text(<<"\\", T/binary>>, S, From, Len, Mode) ->
    [binary_part(S, From, Len) | escape(T, S, From + Len + 1, Mode)];
text(<<_, T/binary>>, S, From, Len, Mode) ->
    text(T, S, From, Len + 1, Mode);
text(<<>>, _S, _From, 0, _Mode) ->
    [];
text(<<>>, S, From, Len, _Mode) ->
    [binary_part(S, From, Len)].

%% T is what comes after a backslash, at At in S
escape(<<"n", T/binary>>, S, At, Mode) -> [$\n | text(T, S, At + 1, 0, Mode)];
escape(<<"\\", T/binary>>, S, At, Mode) -> [$\\ | text(T, S, At + 1, 0, Mode)];
escape(<<"u{", T/binary>>, S, At, Mode) ->
    case braced_hex(T, 0, 0) of
        {Unit, Len} -> unicode_escape(Unit, S, At + 2 + Len, Mode);
        error -> throw(invalid_escape)
    end;
escape(<<"u", H1, H2, H3, H4, _/binary>>, S, At, Mode)
    when ?IS_HEX4(H1, H2, H3, H4) ->
    unicode_escape(hex4(H1, H2, H3, H4), S, At + 5, Mode);
escape(<<"u", _/binary>>, _S, _At, _Mode) -> throw(invalid_escape);
escape(<<"x", H1, H2, T/binary>>, S, At, Mode) when ?IS_HEX1(H1), ?IS_HEX1(H2) ->
    [char(hex(H1) * 16 + hex(H2)) | text(T, S, At + 3, 0, Mode)];
escape(<<"x", _/binary>>, _S, _At, _Mode) -> throw(invalid_escape);
escape(<<"b", T/binary>>, S, At, Mode) -> [$\b | text(T, S, At + 1, 0, Mode)];
escape(<<"t", T/binary>>, S, At, Mode) -> [$\t | text(T, S, At + 1, 0, Mode)];
escape(<<"v", T/binary>>, S, At, Mode) -> [$\v | text(T, S, At + 1, 0, Mode)];
escape(<<"f", T/binary>>, S, At, Mode) -> [$\f | text(T, S, At + 1, 0, Mode)];
escape(<<"r", T/binary>>, S, At, Mode) -> [$\r | text(T, S, At + 1, 0, Mode)];
%% line continuations
escape(<<"\r\n", T/binary>>, S, At, Mode) -> text(T, S, At + 2, 0, Mode);
escape(<<"\r", T/binary>>, S, At, Mode) -> text(T, S, At + 1, 0, Mode);
escape(<<"\n", T/binary>>, S, At, Mode) -> text(T, S, At + 1, 0, Mode);
escape(<<16#2028/utf8, T/binary>>, S, At, Mode) -> text(T, S, At + 3, 0, Mode);
escape(<<16#2029/utf8, T/binary>>, S, At, Mode) -> text(T, S, At + 3, 0, Mode);
%% annex b: legacy octal and \8 \9 only in string literals
escape(<<"0", D, _/binary>>, _S, _At, template) when D >= $0, D =< $9 ->
    throw(invalid_escape);
escape(<<D, _/binary>>, _S, _At, template) when D >= $1, D =< $9 ->
    throw(invalid_escape);
escape(<<A, B, C, T/binary>>, S, At, Mode)
    when A >= $0, A =< $3, B >= $0, B =< $7, C >= $0, C =< $7 ->
    Code = (A - $0) * 64 + (B - $0) * 8 + C - $0,
    [char(Code) | text(T, S, At + 3, 0, Mode)];
escape(<<A, B, T/binary>>, S, At, Mode)
    when A >= $0, A =< $7, B >= $0, B =< $7 ->
    [(A - $0) * 8 + B - $0 | text(T, S, At + 2, 0, Mode)];
escape(<<A, T/binary>>, S, At, Mode) when A >= $0, A =< $7 ->
    [A - $0 | text(T, S, At + 1, 0, Mode)];
escape(<<>>, _S, _At, _Mode) -> throw(invalid_escape);
%% any other character stands for itself
escape(T, S, At, Mode) -> text(T, S, At, 0, Mode).

%% the value of the digits before a }, and how many bytes they are with it
braced_hex(_, _Len, Value) when Value > 16#10FFFF -> error;
braced_hex(<<"}", _/binary>>, Len, Value) when Len > 0 -> {Value, Len + 1};
braced_hex(<<C, T/binary>>, Len, Value) when ?IS_HEX1(C) ->
    braced_hex(T, Len + 1, Value * 16 + hex(C));
braced_hex(_, _Len, _Value) -> error.

%% After is where the escape ends in S. Two that are a surrogate pair are one
%% character
unicode_escape(High, S, After, Mode) when High >= 16#D800, High =< 16#DBFF ->
    <<_:After/binary, T/binary>> = S,
    case low_surrogate(T) of
        {Low, Len} ->
            Code = 16#10000 + (High - 16#D800) * 16#400 + (Low - 16#DC00),
            <<_:Len/binary, Rest/binary>> = T,
            [char(Code) | text(Rest, S, After + Len, 0, Mode)];
        none -> [char(High) | text(T, S, After, 0, Mode)]
    end;
unicode_escape(Code, S, After, Mode) ->
    <<_:After/binary, T/binary>> = S,
    [char(Code) | text(T, S, After, 0, Mode)].

low_surrogate(<<"\\u{", T/binary>>) ->
    case braced_hex(T, 0, 0) of
        {Low, Len} when Low >= 16#DC00, Low =< 16#DFFF -> {Low, Len + 3};
        _ -> none
    end;
low_surrogate(<<"\\u", H1, H2, H3, H4, _/binary>>) when ?IS_HEX4(H1, H2, H3, H4) ->
    case hex4(H1, H2, H3, H4) of
        Low when Low >= 16#DC00, Low =< 16#DFFF -> {Low, 6};
        _ -> none
    end;
low_surrogate(_) -> none.

hex4(H1, H2, H3, H4) ->
    ((hex(H1) * 16 + hex(H2)) * 16 + hex(H3)) * 16 + hex(H4).

hex(C) when C =< $9 -> C - $0;
hex(C) when C >= $a -> C - $a + 10;
hex(C) -> C - $A + 10.

%% a byte or the bytes of a character, for an iolist
char(Code) when Code =< 16#7F -> Code;
char(Code) when ?IS_HALF(Code) -> <<?HALF(Code)>>;
char(Code) -> <<Code/utf8>>.

%% text with a \n for every other end of a line there can be before it is parsed
unix_lines(S) ->
    case binary:match(S, <<"\r">>) of
        nomatch -> S;
        _ ->
            Single = binary:replace(S, <<"\r\n">>, <<"\n">>, [global]),
            binary:replace(Single, <<"\r">>, <<"\n">>, [global])
    end.
