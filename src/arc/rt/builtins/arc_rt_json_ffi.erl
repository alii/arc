%% §25.5.1 json text to json.gleam's JsonValue, by offset into one binary.
%% plain_stringify may return json_miss
-module(arc_rt_json_ffi).
-export([parse_value/2, parsed_object/2, plain_enumerable_keys/1, shaped_keys/1, quote_tree/1,
         plain_stringify/4, plain_parse/2, put_plainly/4]).

-include("../arc_rt_layout.hrl").

-compile({inline, [hex/1]}).

-define(DIGIT(C), (C >= $0 andalso C =< $9)).
-define(IS_FUNCTION_KIND(Kind),
        (element(1, Kind) =:= ?BYTECODEFN_TAG orelse element(1, Kind) =:= ?NATIVEFN_TAG orelse
         element(1, Kind) =:= ?COMPILEDFN_TAG orelse element(1, Kind) =:= ?BOUNDFN_TAG)).
-define(IS_LEFT_OUT(V),
        (V =:= undefined orelse (tuple_size(V) =:= 3 andalso element(1, V) =:= ?KEY_SYMBOL))).

%% §10.1.11 order over a props map: indices ascending, names by seq
plain_enumerable_keys(Props) ->
    {Idx, Named} = maps:fold(fun plain_key/3, {[], []}, Props),
    NamedKeys = [K || {_, K} <- lists:keysort(1, Named)],
    case Idx of
        [] -> NamedKeys;
        _ -> [{?KEY_INDEX, I} || I <- lists:sort(Idx)] ++ NamedKeys
    end.

%% enumerable and seq sit at the same positions in both property records
plain_key(Slot, Entry, {Idx, Named} = Acc) ->
    Prop = element(2, Entry),
    case element(?DATAPROPERTY_ENUMERABLE, Prop) of
        false -> Acc;
        true ->
            case arc_rt_prop_map_ffi:key_at(Slot, Entry) of
                {?KEY_INDEX, I} -> {[I | Idx], Named};
                {?KEY_NAMED, _, _} = K ->
                    {Idx, [{element(?DATAPROPERTY_SEQ, Prop), K} | Named]};
                _ -> Acc
            end
    end.

shaped_keys(Offs) ->
    [K || {{?KEY_NAMED, _, _} = K, _} <- lists:keysort(2, maps:values(Offs))].

%% gives a property that is already plain another value
put_plainly(St, {?HANDLE_TAG, Id} = Holder, K, V) ->
    case plainly(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)), K) of
        miss -> {error, nil};
        Was when Was =:= V -> {ok, St};
        _ ->
            Written = case K of
                {?KEY_INDEX, I} -> arc_rt_obj_ffi:set_elem(St, Holder, I, V);
                _ -> arc_rt_obj_ffi:set_prop_own_data(St, Holder, K, V)
            end,
            case Written of
                miss -> {error, nil};
                St1 -> {ok, St1}
            end
    end.

%% the value an object holds as a writable, enumerable and configurable property
plainly(Cell, {?KEY_NAMED, KId, _} = K) when ?IS_SHAPED(Cell) ->
    case ?OFFSETS(Cell) of
        #{KId := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(Cell, Off);
        _ -> miss
    end;
plainly({?SARRAY_TAG, Items, _}, {?KEY_INDEX, I}) ->
    case arc_tree_array_ffi:get_or_hole(I, Items) of
        ?ELEMS_HOLE -> miss;
        V -> V
    end;
plainly({?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, Els, true}, {?KEY_INDEX, I})
  when I < Len, map_size(Props) =:= 0 ->
    case ?ELEM_AT(Els, I) of
        ?ELEMS_HOLE -> miss;
        V -> V
    end;
plainly({?SOBJECT_TAG, ?ORDINARY, _, Props, ?ELEMS_NONE, _}, K) ->
    case arc_rt_prop_map_ffi:get(Props, K) of
        {ok, {?DATAPROPERTY_TAG, V, true, true, true, _}} -> V;
        _ -> miss
    end;
plainly(_, _) -> miss.

%% §25.5.2.3 quotejsonstring as iodata
quote_tree(Bin) ->
    case clean(Bin, 0) of
        true -> [$", Bin, $"];
        P ->
            Quoted = escaped_from(Bin, P, <<$">>),
            ?SETTLED(Quoted)
    end.

-define(SAFE(C), (C =/= $" andalso C =/= $\\ andalso C >= 16#20)).

clean(Bin, P) ->
    <<_:P/binary, Rest/binary>> = Bin,
    clean_from(Rest, P).

clean_from(<<A, B, C, D, Rest/binary>>, P) when ?SAFE(A), ?SAFE(B), ?SAFE(C), ?SAFE(D) ->
    clean_from(Rest, P + 4);
clean_from(<<A, Rest/binary>>, P) when ?SAFE(A) -> clean_from(Rest, P + 1);
clean_from(<<>>, _) -> true;
clean_from(_, P) -> P.

escaped_from(Bin, P, Acc) ->
    <<_:P/binary, Rest/binary>> = Bin,
    escaped(Rest, Bin, 0, P, Acc).

%% Acc with the text from Start on, escaped, and the closing quote. Before P, where
%% the match is, nothing needs escaping
escaped(<<A, B, C, D, R/binary>>, Bin, Start, P, Acc)
  when ?SAFE(A), ?SAFE(B), ?SAFE(C), ?SAFE(D) ->
    escaped(R, Bin, Start, P + 4, Acc);
escaped(<<C, R/binary>>, Bin, Start, P, Acc) when ?SAFE(C) ->
    escaped(R, Bin, Start, P + 1, Acc);
escaped(<<C, R/binary>>, Bin, Start, P, Acc) ->
    Part = binary_part(Bin, Start, P - Start),
    Acc1 = case C of
        $" -> <<Acc/binary, Part/binary, $\\, $">>;
        $\\ -> <<Acc/binary, Part/binary, $\\, $\\>>;
        $\b -> <<Acc/binary, Part/binary, $\\, $b>>;
        $\t -> <<Acc/binary, Part/binary, $\\, $t>>;
        $\n -> <<Acc/binary, Part/binary, $\\, $n>>;
        $\f -> <<Acc/binary, Part/binary, $\\, $f>>;
        $\r -> <<Acc/binary, Part/binary, $\\, $r>>;
        _ -> <<Acc/binary, Part/binary, "\\u00", (hexc(C bsr 4)), (hexc(C band 15))>>
    end,
    escaped(R, Bin, P + 1, P + 1, Acc1);
escaped(<<>>, _, P, P, Acc) -> <<Acc/binary, $">>;
escaped(<<>>, Bin, Start, P, Acc) ->
    Part = binary_part(Bin, Start, P - Start),
    <<Acc/binary, Part/binary, $">>.

hexc(N) when N < 10 -> $0 + N;
hexc(N) -> $a + N - 10.

%% own data props from parsed entries, or props_miss when two keys want one slot
plain_props([{Name, V} | Rest], Seq, Acc) ->
    Prop = ?PLAIN_PROPERTY(V, Seq),
    plain_props(Rest, Seq + 1, [entry(Name, Prop) | Acc]);
plain_props([], Seq, Acc) ->
    Map = maps:from_list(Acc),
    case map_size(Map) =:= length(Acc) of
        true -> {plain_props, Map, Seq};
        false -> props_miss
    end.

entry(<<C, _/binary>> = B, Prop) when ?DIGIT(C) ->
    try binary_to_integer(B) of
        N when N >= 0, N =< ?MAX_ARRAY_INDEX ->
            case integer_to_binary(N) =:= B of
                true -> {?INDEX_SLOT(N), ?INDEX_ENTRY(Prop)};
                false -> named_entry(B, Prop)
            end;
        _ -> named_entry(B, Prop)
    catch
        error:badarg -> named_entry(B, Prop)
    end;
entry(B, Prop) -> named_entry(B, Prop).

named_entry(B, Prop) -> {arc_bytecode_key_ffi:hash(B) * 2, {B, Prop}}.
-define(PLAIN(C), (C =/= $" andalso C =/= $\\ andalso C >= 16#20)).
%% Acc with the N bytes of Bin from Start and a character after it. It is a plain
%% copy for as long as it is short, and then grows in place. Not a function, as a
%% call between two reads of Bin makes the match on it start over
-define(ADDED(Acc, Bin, Start, N, Char),
        (case N of
             0 when byte_size(Acc) > 60 -> <<Acc/binary, Char/utf8>>;
             Len ->
                 Part = binary_part(Bin, Start, Len),
                 case byte_size(Acc) of
                     Size when Size + Len =< 60; Size < Len ->
                         <<Acc:Size/binary, Part/binary, Char/utf8>>;
                     _ -> <<Acc/binary, Part/binary, Char/utf8>>
                 end
         end)).
%% past 16#FFFF when one of the four is no hex digit
-define(HEX4(A, B, C, D),
        ((hex(A) bsl 12) bor (hex(B) bsl 8) bor (hex(C) bsl 4) bor hex(D))).

%% part of the text. a long one would keep all of the text with it, so unless it
%% is most of it, it gets a copy
-define(TEXT_PART(Bin, P, Len),
        (case Len of
             0 -> <<>>;
             Long when Long > 64, Long * 2 < byte_size(Bin) ->
                 binary:copy(binary_part(Bin, P, Long));
             Short -> binary_part(Bin, P, Short)
         end)).

%% src: keep source slices for the reviver context
parse_value(Bin, Src) ->
    try value(Bin, ws(Bin, 0), Src) of
        {V, P} -> {ok, {V, binary:part(Bin, P, byte_size(Bin) - P)}}
    catch
        throw:{json, Reason} -> {error, Reason}
    end.

ws(Bin, P) ->
    case Bin of
        <<_:P/binary, C, _/binary>>
          when C =:= $\s; C =:= $\t; C =:= $\n; C =:= $\r ->
            ws(Bin, P + 1);
        _ -> P
    end.

value(Bin, P, Src) ->
    case Bin of
        <<_:P/binary, $", _/binary>> ->
            {Str, End} = str(Bin, P + 1, P + 1),
            Source = case Src of
                true -> binary:part(Bin, P, End - P);
                false -> <<>>
            end,
            {{json_string, Str, Source}, End};
        <<_:P/binary, ${, _/binary>> -> object(Bin, ws(Bin, P + 1), Src, []);
        <<_:P/binary, $[, _/binary>> -> array(Bin, ws(Bin, P + 1), Src, []);
        <<_:P/binary, "null", _/binary>> -> {{json_null, <<"null">>}, P + 4};
        <<_:P/binary, "true", _/binary>> -> {{json_bool, true, <<"true">>}, P + 4};
        <<_:P/binary, "false", _/binary>> ->
            {{json_bool, false, <<"false">>}, P + 5};
        <<_:P/binary, C, _/binary>> when C =:= $-; ?DIGIT(C) -> number(Bin, P, Src);
        <<_:P/binary, $n, _/binary>> -> literal(Bin, P + 1, <<"ull">>);
        <<_:P/binary, $t, _/binary>> -> literal(Bin, P + 1, <<"rue">>);
        <<_:P/binary, $f, _/binary>> -> literal(Bin, P + 1, <<"alse">>);
        <<_:P/binary>> -> fail(unexpected_end, P);
        <<_:P/binary, _/utf8, _/binary>> -> fail(unexpected_character, P);
        _ -> fail(invalid_utf8, P)
    end.

%% a literal that went wrong. fail at the first byte that differs
literal(Bin, P, <<C, Rest/binary>>) ->
    case Bin of
        <<_:P/binary, C, _/binary>> -> literal(Bin, P + 1, Rest);
        <<_:P/binary>> -> fail(unexpected_end, P);
        _ -> fail(unexpected_character, P)
    end.

%% p is a byte offset into the text
fail(Kind, P) -> throw({json, {parse_failure, Kind, P}}).

%% p is past the opening quote, start marks the pending literal run
str(Bin, Start, P) ->
    case Bin of
        <<_:P/binary, A, B, C, D, E, F, G, H, _/binary>>
          when ?PLAIN(A), ?PLAIN(B), ?PLAIN(C), ?PLAIN(D), ?PLAIN(E), ?PLAIN(F),
               ?PLAIN(G), ?PLAIN(H) ->
            str(Bin, Start, P + 8);
        <<_:P/binary, $", _/binary>> ->
            {?TEXT_PART(Bin, Start, P - Start), P + 1};
        <<_:P/binary, $\\, _/binary>> ->
            str_acc(Bin, Start, P, <<>>);
        <<_:P/binary, C, _/binary>> when C < 16#20 ->
            fail(bad_control_character, P);
        <<_:P/binary, _, _/binary>> -> str(Bin, Start, P + 1);
        _ -> fail(unterminated_string, P)
    end.

%% the same from the first escape on, with what came before in Acc
str_acc(Bin, Start, P, Acc) ->
    case Bin of
        <<_:P/binary, A, B, C, D, _/binary>>
          when ?PLAIN(A), ?PLAIN(B), ?PLAIN(C), ?PLAIN(D) ->
            str_acc(Bin, Start, P + 4, Acc);
        <<_:P/binary, $", _/binary>> when Start =:= P -> {Acc, P + 1};
        <<_:P/binary, $", _/binary>> ->
            Part = binary_part(Bin, Start, P - Start),
            {?JOINED(Acc, Part), P + 1};
        <<_:P/binary, $\\, C, _/binary>>
          when C =:= $n; C =:= $"; C =:= $\\; C =:= $/; C =:= $t; C =:= $r; C =:= $b;
               C =:= $f ->
            Char = case C of
                $n -> $\n;
                $t -> $\t;
                $r -> $\r;
                $b -> $\b;
                $f -> $\f;
                _ -> C
            end,
            str_acc(Bin, P + 2, P + 2, ?ADDED(Acc, Bin, Start, P - Start, Char));
        <<_:P/binary, $\\, $u, A, B, C, D, _/binary>> ->
            {Char, P1} = case ?HEX4(A, B, C, D) of
                High when High >= 16#D800, High =< 16#DBFF ->
                    case low_surrogate(Bin, P + 6) of
                        none -> {16#FFFD, P + 6};
                        Low -> {16#10000 + (High - 16#D800) * 1024 + (Low - 16#DC00), P + 12}
                    end;
                Low when Low >= 16#DC00, Low =< 16#DFFF -> {16#FFFD, P + 6};
                Unit when Unit =< 16#FFFF -> {Unit, P + 6};
                _ -> fail(bad_unicode_escape, not_hex(Bin, P + 2))
            end,
            str_acc(Bin, P1, P1, ?ADDED(Acc, Bin, Start, P - Start, Char));
        <<_:P/binary, $\\, _/binary>> -> bad_escape(Bin, P + 1);
        <<_:P/binary, C, _/binary>> when C < 16#20 ->
            fail(bad_control_character, P);
        <<_:P/binary, _, _/binary>> -> str_acc(Bin, Start, P + 1, Acc);
        _ -> fail(unterminated_string, P)
    end.

%% P is past the backslash
bad_escape(Bin, P) ->
    case Bin of
        <<_:P/binary, $u, _/binary>> -> fail(bad_unicode_escape, not_hex(Bin, P + 1));
        <<_:P/binary>> -> fail(unexpected_end, P);
        <<_:P/binary, C/utf8, _/binary>> when C > 16#FF ->
            fail(unexpected_character, P);
        _ -> fail(bad_escaped_character, P)
    end.

low_surrogate(Bin, P) ->
    case Bin of
        <<_:P/binary, $\\, $u, A, B, C, D, _/binary>> ->
            case ?HEX4(A, B, C, D) of
                Low when Low >= 16#DC00, Low =< 16#DFFF -> Low;
                _ -> none
            end;
        _ -> none
    end.

not_hex(Bin, P) ->
    case Bin of
        <<_:P/binary, C, _/binary>> ->
            case hex(C) > 15 of
                true -> P;
                false -> not_hex(Bin, P + 1)
            end;
        _ -> P
    end.

hex(C) when C >= $0, C =< $9 -> C - $0;
hex(C) when C >= $a, C =< $f -> C - $a + 10;
hex(C) when C >= $A, C =< $F -> C - $A + 10;
hex(_) -> 16#10000.

number(Bin, P, Src) ->
    P1 = case Bin of
        <<_:P/binary, $-, _/binary>> -> P + 1;
        _ -> P
    end,
    {P2, Int} = case Bin of
        <<_:P1/binary, $0, D, _/binary>> when ?DIGIT(D) ->
            fail(unexpected_character, P1 + 1);
        <<_:P1/binary, $0, _/binary>> -> {P1 + 1, 0};
        <<_:P1/binary, D1, _/binary>> when ?DIGIT(D1) ->
            int_digits(Bin, P1 + 1, D1 - $0);
        _ -> fail(no_number_after_minus, P1)
    end,
    P3 = case Bin of
        <<_:P2/binary, $., D2, _/binary>> when ?DIGIT(D2) -> digits(Bin, P2 + 2);
        <<_:P2/binary, $., _/binary>> -> fail(unterminated_fraction, P2 + 1);
        _ -> P2
    end,
    P4 = case Bin of
        <<_:P3/binary, E, S, D3, _/binary>>
          when (E =:= $e orelse E =:= $E), (S =:= $+ orelse S =:= $-),
               ?DIGIT(D3) ->
            digits(Bin, P3 + 3);
        <<_:P3/binary, E, D3, _/binary>>
          when (E =:= $e orelse E =:= $E), ?DIGIT(D3) ->
            digits(Bin, P3 + 2);
        <<_:P3/binary, E, S, _/binary>>
          when (E =:= $e orelse E =:= $E), (S =:= $+ orelse S =:= $-) ->
            fail(exponent_missing_number, P3 + 2);
        <<_:P3/binary, E, _/binary>> when E =:= $e; E =:= $E ->
            fail(exponent_missing_number, P3 + 1);
        _ -> P3
    end,
    Num = case P4 =:= P2 andalso P2 - P1 =< 15 of
        true when Int =:= 0, P1 > P -> {j_float, -0.0};
        true when P1 > P -> {j_int, -Int};
        true -> {j_int, Int};
        false when P3 > P2 ->
            Text = binary:part(Bin, P, P4 - P),
            try {j_float, binary_to_float(Text)}
            catch error:badarg -> arc_rt_val_ffi:string_to_number(Text)
            end;
        false -> arc_rt_val_ffi:string_to_number(binary:part(Bin, P, P4 - P))
    end,
    Source = case Src of
        true -> binary:part(Bin, P, P4 - P);
        false -> <<>>
    end,
    {{json_number, Num, Source}, P4}.

int_digits(Bin, P, Acc) ->
    case Bin of
        <<_:P/binary, D, _/binary>> when ?DIGIT(D) ->
            int_digits(Bin, P + 1, Acc * 10 + (D - $0));
        _ -> {P, Acc}
    end.

digits(Bin, P) ->
    case Bin of
        <<_:P/binary, D, _/binary>> when ?DIGIT(D) -> digits(Bin, P + 1);
        _ -> P
    end.

array(Bin, P, Src, Acc) ->
    case Bin of
        <<_:P/binary, $], _/binary>> -> {{json_array, lists:reverse(Acc)}, P + 1};
        _ ->
            P1 = case Acc of
                [] -> P;
                _ ->
                    case Bin of
                        <<_:P/binary, $,, _/binary>> -> ws(Bin, P + 1);
                        _ -> fail(expected_comma_or_bracket, P)
                    end
            end,
            {V, P2} = value(Bin, P1, Src),
            array(Bin, ws(Bin, P2), Src, [V | Acc])
    end.

object(Bin, P, Src, Acc) ->
    case Bin of
        <<_:P/binary, $}, _/binary>> ->
            {{json_object, lists:reverse(Acc)}, P + 1};
        _ ->
            P1 = case Acc of
                [] -> P;
                _ ->
                    case Bin of
                        <<_:P/binary, $,, _/binary>> -> ws(Bin, P + 1);
                        _ -> fail(expected_comma_or_brace, P)
                    end
            end,
            {Key, P2} = case {Bin, Acc} of
                {<<_:P1/binary, $", _/binary>>, _} -> str(Bin, P1 + 1, P1 + 1);
                {_, []} -> fail(expected_property_name_or_brace, P1);
                _ -> fail(expected_property_name, P1)
            end,
            Colon = ws(Bin, P2),
            P3 = case Bin of
                <<_:Colon/binary, $:, _/binary>> -> ws(Bin, Colon + 1);
                _ -> fail(expected_colon, Colon)
            end,
            {V, P4} = value(Bin, P3, Src),
            object(Bin, ws(Bin, P4), Src, [{Key, V} | Acc])
    end.

-define(SEEN(St), element(?STOREMETA_JSON_KEYS, ?STORED(?STORE_META, St))).
%% lists of keys remembered between texts
-define(MAX_SEEN, 1024).

%% §25.5.1 with no reviver, straight to cells in one pass over the text. text
%% with anything wrong in it returns parse_miss, for parse_value/2 to say what.
%% Stack holds the arrays and objects still open, and Seen the lists of keys
%% met once so far, here or in a text before it
plain_parse(St, Bin) ->
    try p_value(Bin, Bin, 0, [], St, ?SEEN(St))
    catch throw:{json, _} -> parse_miss
    end.

seen_keys(St, Seen) ->
    Kept = case map_size(Seen) =< ?MAX_SEEN of
        true -> Seen;
        false -> #{}
    end,
    Meta = ?STORED(?STORE_META, St),
    ?SET_STORED(?STORE_META, St, setelement(?STOREMETA_JSON_KEYS, Meta, Kept)).

-define(WS(C), (C =:= $\s orelse C =:= $\n orelse C =:= $\t orelse C =:= $\r)).
-define(ASCII(C), (C >= 16#20 andalso C < 16#80 andalso C =/= $" andalso C =/= $\\)).
%% one character of space has been read, and indented text has long runs of them
-define(SKIP_SPACE(Again),
        case R of
            <<"   ", Past/binary>> -> Again(Past, Bin, P + 4, Stack, St, Seen);
            _ -> Again(R, Bin, P + 1, Stack, St, Seen)
        end).

p_value(<<$", R/binary>>, Bin, P, Stack, St, Seen) ->
    p_string(R, Bin, P + 1, 0, Stack, St, Seen);
p_value(<<C, R/binary>>, Bin, P, Stack, St, Seen) when C >= $1, C =< $9 ->
    p_int(R, Bin, P, 1, C - $0, Stack, St, Seen);
p_value(<<${, R/binary>>, Bin, P, Stack, St, Seen) -> p_first_key(R, Bin, P + 1, Stack, St, Seen);
p_value(<<$[, R/binary>>, Bin, P, Stack, St, Seen) -> p_first_item(R, Bin, P + 1, Stack, St, Seen);
p_value(<<"true", R/binary>>, Bin, P, Stack, St, Seen) ->
    p_next(R, Bin, P + 4, Stack, St, Seen, true);
p_value(<<"false", R/binary>>, Bin, P, Stack, St, Seen) ->
    p_next(R, Bin, P + 5, Stack, St, Seen, false);
p_value(<<"null", R/binary>>, Bin, P, Stack, St, Seen) ->
    p_next(R, Bin, P + 4, Stack, St, Seen, null);
p_value(<<C, R/binary>>, Bin, P, Stack, St, Seen) when ?WS(C) -> ?SKIP_SPACE(p_value);
p_value(<<$0, R/binary>>, Bin, P, Stack, St, Seen) ->
    case R of
        <<C, _/binary>> when ?DIGIT(C) -> parse_miss;
        _ -> p_int(R, Bin, P, 1, 0, Stack, St, Seen)
    end;
p_value(<<$-, R/binary>>, Bin, P, Stack, St, Seen) ->
    p_minus(R, Bin, P + 1, Stack, St, Seen);
p_value(_, _, _, _, _, _) -> parse_miss.

p_int(<<C, R/binary>>, Bin, P, Len, N, Stack, St, Seen) when ?DIGIT(C), Len < 15 ->
    p_int(R, Bin, P, Len + 1, N * 10 + (C - $0), Stack, St, Seen);
p_int(<<$., C, R/binary>>, Bin, P, Len, N, Stack, St, Seen) when ?DIGIT(C), Len < 15 ->
    p_fraction(R, Bin, P, Len + 2, N * 10 + (C - $0), 1, Stack, St, Seen);
p_int(<<C, _/binary>>, Bin, P, _, _, Stack, St, Seen)
  when ?DIGIT(C); C =:= $.; C =:= $e; C =:= $E ->
    p_number(Bin, P, Stack, St, Seen);
p_int(R, Bin, P, Len, N, Stack, St, Seen) -> p_next(R, Bin, P + Len, Stack, St, Seen, N).

p_minus(<<C, _/binary>> = R, Bin, P, Stack, St, Seen) when ?DIGIT(C) ->
    p_value(R, Bin, P, [minus | Stack], St, Seen);
p_minus(_, _, _, _, _, _) -> parse_miss.

-define(TENS(N),
        element(N, {1.0e1, 1.0e2, 1.0e3, 1.0e4, 1.0e5, 1.0e6, 1.0e7, 1.0e8, 1.0e9, 1.0e10,
                    1.0e11, 1.0e12, 1.0e13, 1.0e14, 1.0e15})).

%% N has the digits so far, Places of them after the point. doubles hold it and
%% the power of ten exactly, so what one division gives is the nearest there is
p_fraction(<<C, R/binary>>, Bin, P, Len, N, Places, Stack, St, Seen)
  when ?DIGIT(C), Len =< 15 ->
    p_fraction(R, Bin, P, Len + 1, N * 10 + (C - $0), Places + 1, Stack, St, Seen);
p_fraction(<<C, _/binary>>, Bin, P, _, _, _, Stack, St, Seen)
  when ?DIGIT(C); C =:= $e; C =:= $E ->
    p_number(Bin, P, Stack, St, Seen);
p_fraction(R, Bin, P, Len, N, Places, Stack, St, Seen) ->
    p_next(R, Bin, P + Len, Stack, St, Seen, N / ?TENS(Places)).

%% from the first digit
p_number(Bin, P, Stack, St, Seen) ->
    {{json_number, Num, _}, P1} = number(Bin, P, false),
    <<_:P1/binary, R/binary>> = Bin,
    p_next(R, Bin, P1, Stack, St, Seen, arc_rt_val_ffi:mk_number(Num)).

p_string(<<A, B, C, D, R/binary>>, Bin, P, Len, Stack, St, Seen)
  when ?ASCII(A), ?ASCII(B), ?ASCII(C), ?ASCII(D) ->
    p_string(R, Bin, P, Len + 4, Stack, St, Seen);
p_string(<<$", R/binary>>, Bin, P, Len, Stack, St, Seen) ->
    p_next(R, Bin, P + Len + 1, Stack, St, Seen, ?TEXT_PART(Bin, P, Len));
p_string(<<C, R/binary>>, Bin, P, Len, Stack, St, Seen) when ?ASCII(C) ->
    p_string(R, Bin, P, Len + 1, Stack, St, Seen);
p_string(_, Bin, P, Len, Stack, St, Seen) ->
    {Text, P1} = str(Bin, P, P + Len),
    <<_:P1/binary, R/binary>> = Bin,
    Str = case Stack of
        [key | _] -> Text;
        _ -> arc_rt_js_string_ffi:from_text(Text)
    end,
    p_next(R, Bin, P1, Stack, St, Seen, Str).

p_first_item(<<$], R/binary>>, Bin, P, Stack, St, Seen) ->
    p_made(R, Bin, P + 1, Stack, St, Seen, array_cell(St, []));
p_first_item(<<C, R/binary>>, Bin, P, Stack, St, Seen) when ?WS(C) -> ?SKIP_SPACE(p_first_item);
p_first_item(R, Bin, P, Stack, St, Seen) -> p_value(R, Bin, P, [item, [] | Stack], St, Seen).

p_first_key(<<$}, R/binary>>, Bin, P, Stack, St, Seen) ->
    Cell = {?PLAIN_EMPTY_HELD, object_proto(St)},
    p_made(R, Bin, P + 1, Stack, St, Seen, Cell);
p_first_key(<<C, R/binary>>, Bin, P, Stack, St, Seen) when ?WS(C) -> ?SKIP_SPACE(p_first_key);
p_first_key(R, Bin, P, Stack, St, Seen) -> p_key(R, Bin, P, [[], [] | Stack], St, Seen).

p_key(<<$", R/binary>>, Bin, P, Stack, St, Seen) ->
    p_string(R, Bin, P + 1, 0, [key | Stack], St, Seen);
p_key(<<C, R/binary>>, Bin, P, Stack, St, Seen) when ?WS(C) -> ?SKIP_SPACE(p_key);
p_key(_, _, _, _, _, _) -> parse_miss.

%% V has just been read; what may follow depends on what it is in
p_next(<<R/binary>>, Bin, P, [minus | Below], St, Seen, V) ->
    p_next(R, Bin, P, Below, St, Seen, minus(V));
p_next(<<C, R/binary>>, Bin, P, Stack, St, Seen, V) ->
    case Stack of
        _ when ?WS(C) ->
            case R of
                <<"   ", Past/binary>> -> p_next(Past, Bin, P + 4, Stack, St, Seen, V);
                _ -> p_next(R, Bin, P + 1, Stack, St, Seen, V)
            end;
        [item, Items | Below] when C =:= $, ->
            p_value(R, Bin, P + 1, [item, [V | Items] | Below], St, Seen);
        [item, Items | Below] when C =:= $] ->
            p_made(R, Bin, P + 1, Below, St, Seen, array_cell(St, lists:reverse(Items, [V])));
        [key, Keys | Below] when C =:= $: ->
            p_value(R, Bin, P + 1, [member, [V | Keys] | Below], St, Seen);
        [member, Keys, Values | Below] when C =:= $, ->
            p_key(R, Bin, P + 1, [Keys, [V | Values] | Below], St, Seen);
        [member, Keys, Values | Below] when C =:= $} ->
            case object_cell(St, Seen, Keys, [V | Values]) of
                {Cell, St1, Seen1} -> p_made(R, Bin, P + 1, Below, St1, Seen1, Cell);
                miss -> parse_miss
            end;
        _ -> parse_miss
    end;
p_next(<<>>, _, _, [], St, Seen, V) when Seen =:= ?SEEN(St) -> {parsed, V, St};
p_next(<<>>, _, _, [], St, Seen, V) -> {parsed, V, seen_keys(St, Seen)};
p_next(_, _, _, _, _, _, _) -> parse_miss.

minus(0) -> -0.0;
minus(js_inf) -> js_neg_inf;
minus(N) -> -N.

p_made(<<R/binary>>, Bin, P, Stack, St, Seen, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    Id = element(?AGENT_NEXT_ID, St),
    St1 = ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, Cell),
    St2 = case Cell of
        {?SARRAY_TAG, {?VEC_TAG, Len, _, _, _, _}, _} when Len > 64 ->
            arc_rt_store_ffi:weighed(St1, Len);
        _ -> St1
    end,
    p_next(R, Bin, P, Stack, St2, Seen, {?HANDLE_TAG, Id}).

object_proto(St) -> ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)).

array_cell(St, Items) ->
    {?SARRAY_TAG, arc_tree_array_ffi:from_list(Items),
     ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St))}.

%% the cell for an object of entries that were read some other way
parsed_object(St, Entries) -> parsed_object(Entries, St, [], []).

parsed_object([{Key, V} | Entries], St, Keys, Values) ->
    parsed_object(Entries, St, [Key | Keys], [V | Values]);
parsed_object([], St, Keys, Values) ->
    Seen = ?SEEN(St),
    case object_cell(St, Seen, Keys, Values) of
        {Cell, St1, Seen} -> {parsed_object, Cell, St1};
        {Cell, St1, Seen1} -> {parsed_object, Cell, seen_keys(St1, Seen1)};
        miss -> repeated_key
    end.

%% Keys and Values come last first. a shape is there for good, so keys get one
%% only when they turn up a second time, as a record's do, and only while there
%% are few enough shapes that text nobody vouches for cannot fill memory with them
object_cell(St, Seen, Keys, Values) when length(Keys) =< ?MAX_SHAPE_SLOTS ->
    Step = iolist_to_binary(joined(Keys, [])),
    case ?SHAPED_NEXT(?STORED(?STORE_SHAPES, St), 0, Step) of
        {_, _} = Shape -> {shaped_cell(St, Shape, Values), St, Seen};
        miss -> new_keys(erlang:crc32(Step), St, Seen, Keys, Values)
    end;
object_cell(St, Seen, Keys, Values) -> dict_cell(St, Seen, Keys, Values).

%% Seen has whether to give keys with this sum a shape. two lists with one sum
%% only get theirs sooner
new_keys(Sum, St, Seen, Keys, Values) ->
    case Seen of
        #{Sum := true} ->
            case new_shape(St, Keys) of
                {Shape, St1} -> {shaped_cell(St1, Shape, Values), St1, Seen};
                miss -> dict_cell(St, Seen#{Sum := false}, Keys, Values)
            end;
        #{Sum := false} -> dict_cell(St, Seen, Keys, Values);
        _ -> dict_cell(St, Seen#{Sum => true}, Keys, Values)
    end.

new_shape(St, Keys) ->
    case ?STORED(?STORE_NEXT_SHAPE, St) < ?SHAPES_TO_SPARE
         andalso shape_keys(Keys, [], #{?KEY_ID(?PROTO_KEY) => nil}) of
        Named when is_list(Named) -> 'arc@rt@obj':literal_shape(St, Named);
        _ -> miss
    end.

%% as rt/obj.literal_shape files a list of keys
joined([Key | Keys], Acc) -> joined(Keys, [255, Key | Acc]);
joined([], Acc) -> Acc.

%% names with ids of their own. the shape outlives the text, so it gets copies
shape_keys([<<C, _/binary>> | _], _, _) when ?DIGIT(C) -> miss;
shape_keys([Text | Texts], Acc, Ids) ->
    case arc_bytecode_key_ffi:named(binary:copy(Text)) of
        K when is_map_key(?KEY_ID(K), Ids) -> miss;
        K -> shape_keys(Texts, [K | Acc], Ids#{?KEY_ID(K) => nil})
    end;
shape_keys([], Acc, _) -> Acc.

shaped_cell(St, Shape, Values) ->
    list_to_tuple([Shape, object_proto(St) | lists:reverse(Values)]).

dict_cell(St, Seen, Keys, Values) when tuple_size(St) =:= ?AGENT_SIZE ->
    Entries = lists:reverse(lists:zip(Keys, Values)),
    case plain_props(Entries, element(?AGENT_PROP_SEQ, St), []) of
        {plain_props, Props, Seq} ->
            {{?SOBJECT_TAG, ?ORDINARY, object_proto(St), Props, ?ELEMS_NONE, true},
             setelement(?AGENT_PROP_SEQ, St, Seq), Seen};
        props_miss -> miss
    end.

%% §25.5.2 for data that runs no code when read, anything else being json_miss.
%% Pick is all or {only, Keys}, from a list of names given as the replacer
plain_stringify(St, {?HANDLE_TAG, Id}, Gap, Pick) ->
    Realm = element(?AGENT_REALM, St),
    Cells = element(?AGENT_CELLS, St),
    ObjectProto = element(?BUILTINPAIR_PROTOTYPE, element(?REALM_OBJECT, Realm)),
    ArrayProto = element(?BUILTINPAIR_PROTOTYPE, element(?REALM_ARRAY, Realm)),
    DateProto = element(?BUILTINPAIR_PROTOTYPE, element(?REALM_DATE, Realm)),
    Line = case Gap of <<>> -> <<>>; _ -> <<"\n">> end,
    Cx = {Cells, ObjectProto, ArrayProto, DateProto, Gap, Pick, St},
    try
        without_to_json(Cells, {?SOME, ObjectProto}, ?MAX_PROTO_HOPS),
        without_to_json(Cells, {?SOME, ArrayProto}, ?MAX_PROTO_HOPS),
        case written_cell(Id, Cx) of
            skip -> json_miss;
            Cell ->
                {Text, _} = object(Cell, Id, Cx, Line, [], <<>>, #{}),
                {json_done, ?SETTLED(Text)}
        end
    catch
        throw:json_miss -> json_miss
    end;
plain_stringify(_, V, _, _) when ?IS_LEFT_OUT(V) -> json_miss;
plain_stringify(_, V, _, _) ->
    try scalar(V, <<>>) of
        Text -> {json_done, ?SETTLED(Text)}
    catch throw:json_miss -> json_miss
    end.

scalar(S, Acc) when is_binary(S) -> quoted(S, Acc);
scalar(N, Acc) when is_integer(N) -> <<Acc/binary, (integer_to_binary(N))/binary>>;
scalar(F, Acc) when is_float(F) -> <<Acc/binary, (arc_rt_val_ffi:js_format_float(F))/binary>>;
scalar(true, Acc) -> <<Acc/binary, "true">>;
scalar(false, Acc) -> <<Acc/binary, "false">>;
scalar(V, Acc) when V =:= null; V =:= js_nan; ?IS_INF(V) -> <<Acc/binary, "null">>;
scalar({?STR_TAG, S, _, _}, Acc) -> quoted(S, Acc);
scalar(_, _) -> throw(json_miss).

quoted(S, Acc) ->
    case clean(S, 0) of
        true -> <<Acc/binary, $", S/binary, $">>;
        P -> escaped_from(S, P, <<Acc/binary, $">>)
    end.

%% skip for a function, which is left out
written_cell(Id, Cx) ->
    Cells = element(1, Cx),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, _, _} when ?IS_FUNCTION_KIND(Kind) ->
            case Props of
                #{?KEY_ID(?TO_JSON_KEY) := _} -> throw(json_miss);
                _ -> without_to_json(Cells, Proto, ?MAX_PROTO_HOPS)
            end,
            skip;
        {?SCLOSURE_TAG, _, _, _, _} = Cell ->
            without_to_json(Cells, ?PROTO_OF(Cell), ?MAX_PROTO_HOPS),
            skip;
        Cell -> Cell
    end.

%% throws unless nothing from Proto up has a toJSON to call
without_to_json(_, ?NONE, _) -> ok;
without_to_json(Cells, {?SOME, {?HANDLE_TAG, Id}}, Hops) when Hops > 0 ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, _, _}
          when not is_map_key(?KEY_ID(?TO_JSON_KEY), Props),
               (?IS_PLAIN_KIND(Kind) orelse ?IS_FUNCTION_KIND(Kind)
                orelse element(1, Kind) =:= ?ARRAYOBJ_TAG) ->
            without_to_json(Cells, Proto, Hops - 1);
        Cell when ?IS_SHAPED(Cell), not is_map_key(?KEY_ID(?TO_JSON_KEY), ?OFFSETS(Cell)) ->
            without_to_json(Cells, ?SHAPED_PROTO(Cell), Hops - 1);
        {?SARRAY_TAG, _, Proto} -> without_to_json(Cells, Proto, Hops - 1);
        {?SCLOSURE_TAG, _, _, _, _} = Cell ->
            without_to_json(Cells, ?PROTO_OF(Cell), Hops - 1);
        _ -> throw(json_miss)
    end;
without_to_json(_, _, _) -> throw(json_miss).

%% Line starts the line that the object is on, and is empty with no gap. Memo
%% holds how each shape met so far is written, for objects with one prototype
object(Cell, Id, Cx, Line, Seen, Acc, Memo) when ?IS_SHAPED(Cell) ->
    {Shape, Offs} = ?HELD_SHAPE(Cell),
    Proto = ?SHAPED_PROTO(Cell),
    Line1 = deeper(Line, Cx),
    Key = case Line of <<>> -> Shape; _ -> [Shape | byte_size(Line)] end,
    case Memo of
        #{Key := {Proto, Names, Picked}} ->
            Values = case Picked of
                all -> ?SLOT_VALUES(Cell);
                _ -> [?SLOT_AT(Cell, Off) || Off <- Picked]
            end,
            members(Names, Values, Cx, Line1, ended(Line, $}), entered(Id, Seen), Acc, Memo, ${);
        _ ->
            Plan = shape_plan(Proto, Offs, Cx, Line1),
            object(Cell, Id, Cx, Line, Seen, Acc, Memo#{Key => Plan})
    end;
object({?SOBJECT_TAG, Kind, Proto, Props, ?ELEMS_NONE, _}, Id, Cx, Line, Seen, Acc, Memo)
  when ?IS_PLAIN_KIND(Kind), not is_map_key(?KEY_ID(?TO_JSON_KEY), Props) ->
    Seen1 = entered(Id, Seen),
    Line1 = deeper(Line, Cx),
    inherits_plainly(Proto, Cx),
    Entries = case element(6, Cx) of
        all -> lists:keysort(1, plain_entries(maps:to_list(Props)));
        {only, Pick} -> picked_entries(Pick, Props, Proto, element(1, Cx))
    end,
    Names = [name(Text, Line1) || {_, Text, _} <- Entries],
    Values = [V || {_, _, V} <- Entries],
    members(Names, Values, Cx, Line1, ended(Line, $}), Seen1, Acc, Memo, ${);
object({?SARRAY_TAG, Items, Proto}, Id, Cx, Line, Seen, Acc, Memo) ->
    array(elems({?ELEMS_DENSE, Items}, ?ITEM_COUNT(Items)), Proto, Id, Cx, Line, Seen, Acc, Memo);
object({?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Els, _}, Id, Cx, Line, Seen, Acc, Memo)
  when map_size(Props) =:= 0 ->
    array(elems(Els, Len), Proto, Id, Cx, Line, Seen, Acc, Memo);
object({?SOBJECT_TAG, {?DATEOBJ_TAG, Ms}, {?SOME, P}, Props, ?ELEMS_NONE, _}, _, Cx, _, _,
       Acc, Memo)
  when map_size(Props) =:= 0, P =:= element(4, Cx) ->
    Memo1 = case Memo of
        #{dates := plain} -> Memo;
        _ ->
            'arc@rt@builtins@date':json_is_iso_text(element(7, Cx)) orelse throw(json_miss),
            Memo#{dates => plain}
    end,
    {case 'arc@rt@builtins@date':iso_text(Ms) of
        {?SOME, Text} -> <<Acc/binary, $", Text/binary, $">>;
        ?NONE -> <<Acc/binary, "null">>
    end, Memo1};
object(_, _, _, _, _, _, _) -> throw(json_miss).

array(Items, Proto, Id, Cx, Line, Seen, Acc, Memo) ->
    Seen1 = entered(Id, Seen),
    case Proto of
        {?SOME, P} when P =:= element(3, Cx) -> ok;
        _ -> without_to_json(element(1, Cx), Proto, ?MAX_PROTO_HOPS)
    end,
    case Items of
        [] -> {<<Acc/binary, "[]">>, Memo};
        _ when Line =:= <<>> ->
            items(Items, Cx, <<>>, <<",">>, <<"]">>, Seen1, Acc, Memo, <<"[">>);
        _ ->
            Line1 = deeper(Line, Cx),
            items(Items, Cx, Line1, <<$,, Line1/binary>>, ended(Line, $]), Seen1, Acc, Memo,
                  <<$[, Line1/binary>>)
    end.

deeper(<<>>, _) -> <<>>;
deeper(Line, Cx) -> <<Line:(byte_size(Line))/binary, (element(5, Cx))/binary>>.

ended(<<>>, $}) -> <<"}">>;
ended(Line, Bracket) -> <<Line:(byte_size(Line))/binary, Bracket>>.

name(Text, Line) ->
    Quoted = case clean(Text, 0) of
        true -> <<$", Text/binary, $">>;
        _ -> iolist_to_binary(quote_tree(Text))
    end,
    case Line of
        <<>> -> <<Quoted:(byte_size(Quoted))/binary, $:>>;
        _ -> <<Line:(byte_size(Line))/binary, Quoted/binary, ": ">>
    end.

inherits_plainly({?SOME, P}, Cx) when P =:= element(2, Cx) -> ok;
inherits_plainly(Proto, Cx) -> without_to_json(element(1, Cx), Proto, ?MAX_PROTO_HOPS).

%% the names of a shape's properties as they are written, and which slots they're for
shape_plan(Proto, Offs, Cx, Line) ->
    is_map_key(?KEY_ID(?TO_JSON_KEY), Offs) andalso throw(json_miss),
    inherits_plainly(Proto, Cx),
    case element(6, Cx) of
        all ->
            Named = [{name(Text, Line), Off}
                     || {{?KEY_NAMED, _, Text}, Off} <- lists:keysort(2, maps:values(Offs))],
            {Names, Slots} = lists:unzip(Named),
            Plan = if length(Slots) =:= map_size(Offs) -> all; true -> Slots end,
            {Proto, Names, Plan};
        {only, Pick} ->
            Picked = [{?KEY_TEXT(K), Off}
                      || K <- Pick, Off <- picked_slot(K, Offs, Proto, element(1, Cx))],
            {Proto, [name(Text, Line) || {Text, _} <- Picked], [Off || {_, Off} <- Picked]}
    end.

picked_slot(K, Offs, Proto, Cells) ->
    case Offs of
        #{?KEY_ID(K) := {K, Off}} -> [Off];
        _ ->
            not_inherited(K, Proto, Cells),
            []
    end.

picked_entries(Pick, Props, Proto, Cells) ->
    [Entry || K <- Pick, Entry <- picked_entry(K, Props, Proto, Cells)].

picked_entry(K, Props, Proto, Cells) ->
    case arc_rt_prop_map_ffi:get(Props, K) of
        {ok, P} -> [{K, picked_text(K), value_of(P)}];
        {error, nil} ->
            not_inherited(K, Proto, Cells),
            []
    end.

picked_text({?KEY_INDEX, I}) -> integer_to_binary(I);
picked_text(K) -> ?KEY_TEXT(K).

%% a list may name what only a prototype has
not_inherited(_, ?NONE, _) -> ok;
not_inherited(K, {?SOME, {?HANDLE_TAG, Id}}, Cells) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, Proto, Props, ?ELEMS_NONE, _} when ?IS_PLAIN_KIND(Kind) ->
            arc_rt_prop_map_ffi:has_key(Props, K) andalso throw(json_miss),
            not_inherited(K, Proto, Cells);
        _ -> throw(json_miss)
    end.

%% throws on an object that is inside itself. a few are quicker to look through
%% as a list, but not many
entered(Id, Seen) when is_map(Seen) ->
    is_map_key(Id, Seen) andalso throw(json_miss),
    Seen#{Id => []};
entered(Id, Seen) when length(Seen) >= 64 -> entered(Id, maps:from_keys(Seen, []));
entered(Id, Seen) ->
    lists:member(Id, Seen) andalso throw(json_miss),
    [Id | Seen].

%% each name comes with the line it is on. Before is the bracket until something
%% has been written, then the comma, and End closes the object
members([Name | Names], [V | Values], Cx, Line, End, Seen, Acc, Memo, Before) ->
    case V of
        {?HANDLE_TAG, Id} ->
            case written_cell(Id, Cx) of
                skip -> members(Names, Values, Cx, Line, End, Seen, Acc, Memo, Before);
                Cell ->
                    {Acc1, Memo1} = object(Cell, Id, Cx, Line, Seen,
                                           <<Acc/binary, Before, Name/binary>>, Memo),
                    members(Names, Values, Cx, Line, End, Seen, Acc1, Memo1, $,)
            end;
        _ when ?IS_LEFT_OUT(V) ->
            members(Names, Values, Cx, Line, End, Seen, Acc, Memo, Before);
        _ ->
            Acc1 = scalar(V, <<Acc/binary, Before, Name/binary>>),
            members(Names, Values, Cx, Line, End, Seen, Acc1, Memo, $,)
    end;
members([], [], _, _, End, _, Acc, Memo, $,) -> {<<Acc/binary, End/binary>>, Memo};
members([], [], _, _, _, _, Acc, Memo, _) -> {<<Acc/binary, "{}">>, Memo}.

%% Before goes in front of the next item, and Comma of those after it
items([V | Items], Cx, Line, Comma, End, Seen, Acc, Memo, Before) when is_integer(V) ->
    Acc1 = <<Acc/binary, Before/binary, (integer_to_binary(V))/binary>>,
    items(Items, Cx, Line, Comma, End, Seen, Acc1, Memo, Comma);
items([{?HANDLE_TAG, Id} | Items], Cx, Line, Comma, End, Seen, Acc, Memo, Before) ->
    Acc1 = <<Acc/binary, Before/binary>>,
    {Acc2, Memo1} = case written_cell(Id, Cx) of
        skip -> {<<Acc1/binary, "null">>, Memo};
        Cell -> object(Cell, Id, Cx, Line, Seen, Acc1, Memo)
    end,
    items(Items, Cx, Line, Comma, End, Seen, Acc2, Memo1, Comma);
items([V | Items], Cx, Line, Comma, End, Seen, Acc, Memo, Before) ->
    Item = case V of
        _ when ?IS_LEFT_OUT(V) -> null;
        _ -> V
    end,
    Acc1 = scalar(Item, <<Acc/binary, Before/binary>>),
    items(Items, Cx, Line, Comma, End, Seen, Acc1, Memo, Comma);
items([], _, _, _, End, _, Acc, Memo, _) -> {<<Acc/binary, End/binary>>, Memo}.

%% place in the order, name and value of each property that is written. Indices
%% come first, so theirs are below 0
plain_entries([{Slot, Entry} | Rest]) ->
    case element(2, Entry) of
        _ when ?IS_PRIVATE_SLOT(Slot); ?IS_SYMBOL_SLOT(Slot) -> plain_entries(Rest);
        P when element(1, P) =/= ?DATAPROPERTY_TAG -> throw(json_miss);
        P when element(?DATAPROPERTY_ENUMERABLE, P) =/= true -> plain_entries(Rest);
        P when Slot < 0 ->
            I = -1 - Slot,
            [{I - 16#100000000, integer_to_binary(I), element(?DATAPROPERTY_VALUE, P)}
             | plain_entries(Rest)];
        P ->
            [{element(?DATAPROPERTY_SEQ, P), element(1, Entry), element(?DATAPROPERTY_VALUE, P)}
             | plain_entries(Rest)]
    end;
plain_entries([]) -> [].

value_of(P) when element(1, P) =:= ?DATAPROPERTY_TAG -> element(?DATAPROPERTY_VALUE, P);
value_of(_) -> throw(json_miss).

elems(_, 0) -> [];
elems({?ELEMS_DENSE, A}, Len) ->
    case arc_tree_array_ffi:dense_list(A, Len) of
        {?SOME, L} -> L;
        ?NONE -> throw(json_miss)
    end;
elems({?ELEMS_SHIFTED, Off, A}, Len) ->
    case arc_tree_array_ffi:range_list(A, Off, Len) of
        {?SOME, L} -> L;
        ?NONE -> throw(json_miss)
    end;
elems(_, _) -> throw(json_miss).
