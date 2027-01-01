-module(arc_parser_ffi).
-export([decode_string_escapes/1, cook_template_string/1]).
-compile({inline, [escape/5, with_run/4, encode_codepoint/1]}).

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
                {ok, iolist_to_binary(unescape(S, S, 0, 0, Mode, []))}
            catch
                throw:invalid_escape -> {error, invalid_escape}
            end
    end.

%% the Len bytes of S at From hold no backslash and are taken in one piece
unescape(<<A, B, C, D, E, F, G, H, T/binary>>, S, From, Len, Mode, Acc)
    when A =/= $\\, B =/= $\\, C =/= $\\, D =/= $\\,
         E =/= $\\, F =/= $\\, G =/= $\\, H =/= $\\ ->
    unescape(T, S, From, Len + 8, Mode, Acc);
unescape(<<"\\", T/binary>>, S, From, Len, Mode, Acc) ->
    escape(T, S, From + Len + 1, Mode, with_run(S, From, Len, Acc));
unescape(<<_, T/binary>>, S, From, Len, Mode, Acc) ->
    unescape(T, S, From, Len + 1, Mode, Acc);
unescape(<<>>, S, From, Len, _Mode, Acc) ->
    lists:reverse(with_run(S, From, Len, Acc)).

with_run(_S, _From, 0, Acc) -> Acc;
with_run(S, From, Len, Acc) -> [binary_part(S, From, Len) | Acc].

%% At is where the character after the backslash is
escape(Bin, S, At, Mode, Acc) ->
    case Bin of
        <<>> -> throw(invalid_escape);
        <<"b", T/binary>> -> unescape(T, S, At + 1, 0, Mode, [8 | Acc]);
        <<"t", T/binary>> -> unescape(T, S, At + 1, 0, Mode, [9 | Acc]);
        <<"n", T/binary>> -> unescape(T, S, At + 1, 0, Mode, [10 | Acc]);
        <<"v", T/binary>> -> unescape(T, S, At + 1, 0, Mode, [11 | Acc]);
        <<"f", T/binary>> -> unescape(T, S, At + 1, 0, Mode, [12 | Acc]);
        <<"r", T/binary>> -> unescape(T, S, At + 1, 0, Mode, [13 | Acc]);
        <<"\r\n", T/binary>> -> unescape(T, S, At + 2, 0, Mode, Acc);
        <<"\r", T/binary>> -> unescape(T, S, At + 1, 0, Mode, Acc);
        <<"\n", T/binary>> -> unescape(T, S, At + 1, 0, Mode, Acc);
        %% u+2028 / u+2029 line continuations
        <<16#E2, 16#80, 16#A8, T/binary>> -> unescape(T, S, At + 3, 0, Mode, Acc);
        <<16#E2, 16#80, 16#A9, T/binary>> -> unescape(T, S, At + 3, 0, Mode, Acc);
        <<"x", H1, H2, T/binary>> when ?IS_HEX1(H1), ?IS_HEX1(H2) ->
            CP = list_to_integer([H1, H2], 16),
            unescape(T, S, At + 3, 0, Mode, [encode_codepoint(CP) | Acc]);
        <<"x", _/binary>> -> throw(invalid_escape);
        <<"u{", T/binary>> ->
            case read_braced_hex(T) of
                {ok, CU, Rest} -> unicode_escape(CU, Rest, S, Mode, Acc);
                error -> throw(invalid_escape)
            end;
        <<"u", H1, H2, H3, H4, T/binary>> when ?IS_HEX4(H1, H2, H3, H4) ->
            case list_to_integer([H1, H2, H3, H4], 16) of
                High when High >= 16#D800, High =< 16#DBFF ->
                    unicode_escape(High, T, S, Mode, Acc);
                CU ->
                    unescape(T, S, At + 5, 0, Mode, [encode_codepoint(CU) | Acc])
            end;
        <<"u", _/binary>> -> throw(invalid_escape);
        <<"0", D, _/binary>> when D >= $0, D =< $9 ->
            octal_escape(Bin, S, At, Mode, Acc);
        <<"0", T/binary>> -> unescape(T, S, At + 1, 0, Mode, [0 | Acc]);
        <<D, _/binary>> when D >= $1, D =< $7 ->
            octal_escape(Bin, S, At, Mode, Acc);
        <<D, _/binary>> when D =:= $8; D =:= $9 ->
            ok = require_legacy_octal(Mode),
            unescape(Bin, S, At, 0, Mode, Acc);
        %% any other character, a backslash too, stands for itself
        <<_, T/binary>> -> unescape(T, S, At, 1, Mode, Acc)
    end.

%% annex b: legacy octal and \8 \9 only in string literals
require_legacy_octal(string) -> ok;
require_legacy_octal(template) -> throw(invalid_escape).

octal_escape(Bin, S, At, Mode, Acc) ->
    ok = require_legacy_octal(Mode),
    {Digits, T} = octal_digits(Bin),
    CP = list_to_integer(Digits, 8),
    unescape(T, S, At + length(Digits), 0, Mode, [encode_codepoint(CP) | Acc]).

octal_digits(<<D1, D2, D3, T/binary>>)
    when D1 =< $3, D2 >= $0, D2 =< $7, D3 >= $0, D3 =< $7 ->
    {[D1, D2, D3], T};
octal_digits(<<D1, D2, T/binary>>) when D2 >= $0, D2 =< $7 ->
    {[D1, D2], T};
octal_digits(<<D1, T/binary>>) ->
    {[D1], T}.

read_braced_hex(Bin) -> read_braced_hex(Bin, []).

read_braced_hex(<<"}", _/binary>>, []) ->
    error;
read_braced_hex(<<"}", Rest/binary>>, Acc) ->
    CU = list_to_integer(lists:reverse(Acc), 16),
    case CU =< 16#10FFFF of
        true -> {ok, CU, Rest};
        false -> error
    end;
read_braced_hex(<<C, Rest/binary>>, Acc) when ?IS_HEX1(C) ->
    read_braced_hex(Rest, [C | Acc]);
read_braced_hex(_, _Acc) ->
    error.

unicode_escape(CU, Rest, S, Mode, Acc) when CU >= 16#D800, CU =< 16#DBFF ->
    case read_low_surrogate_escape(Rest) of
        {ok, Low, Rest1} ->
            CP = 16#10000 + (CU - 16#D800) * 16#400 + (Low - 16#DC00),
            unescape_rest(CP, Rest1, S, Mode, Acc);
        error ->
            unescape_rest(CU, Rest, S, Mode, Acc)
    end;
unicode_escape(CU, Rest, S, Mode, Acc) ->
    unescape_rest(CU, Rest, S, Mode, Acc).

unescape_rest(CP, Rest, S, Mode, Acc) ->
    From = byte_size(S) - byte_size(Rest),
    unescape(Rest, S, From, 0, Mode, [encode_codepoint(CP) | Acc]).

read_low_surrogate_escape(<<"\\u{", T/binary>>) ->
    case read_braced_hex(T) of
        {ok, CU, Rest} -> classify_low_surrogate(CU, Rest);
        error -> error
    end;
read_low_surrogate_escape(<<"\\u", H1, H2, H3, H4, T/binary>>)
    when ?IS_HEX4(H1, H2, H3, H4) ->
    classify_low_surrogate(list_to_integer([H1, H2, H3, H4], 16), T);
read_low_surrogate_escape(_) ->
    error.

classify_low_surrogate(Low, Rest) when Low >= 16#DC00, Low =< 16#DFFF ->
    {ok, Low, Rest};
classify_low_surrogate(_, _) ->
    error.

encode_codepoint(CP) when CP =< 16#7F ->
    CP;
%% a lone surrogate has no utf-8 encoding, so it becomes u+fffd
encode_codepoint(CP) when CP >= 16#D800, CP =< 16#DFFF ->
    <<16#EF, 16#BF, 16#BD>>;
encode_codepoint(CP) when CP =< 16#10FFFF ->
    <<CP/utf8>>;
encode_codepoint(_) ->
    <<16#EF, 16#BF, 16#BD>>.
