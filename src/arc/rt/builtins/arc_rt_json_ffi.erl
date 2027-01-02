%% §25.5.1 json text to json.gleam's JsonValue, by offset into one binary.
-module(arc_rt_json_ffi).
-export([parse_value/2, parsed_object/2, env/1, object_cell/3, learnt_by/1, plain_enumerable_keys/1, shaped_keys/1,
         plain_parse/2, put_plainly/4]).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_wtf8.hrl").

-compile({inline, [hex/1]}).

-define(MOST, 1.7976931348623157e308).
-define(DIGIT(C), (C >= $0 andalso C =< $9)).

%% §10.1.11 order over a props map: indices ascending, names by seq
plain_enumerable_keys(Props) ->
    {Names, _} = arc_rt_json_write_ffi:all_entries(Props, ?ELEMS_NONE),
    Names.

shaped_keys(Shape) ->
    Offs = element(2, Shape),
    [K || {{?KEY_NAMED, _, _} = K, _} <- lists:keysort(2, maps:values(Offs))].

%% gives a property that is already plain another value
put_plainly(St, Holder, K, V) when ?IS_HANDLE(Holder) ->
    case plainly(arc_rt_arena_ffi:get(Holder, element(?AGENT_CELLS, St)), K) of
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
plainly(Cell, {?KEY_NAMED, KId, _} = K) when ?IS_SHAPED(Cell), ?CAN_GROW(Cell) ->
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
plainly({?SOBJECT_TAG, Kind, _, _, Els, true}, {?KEY_INDEX, I})
  when ?IS_PLAIN_KIND(Kind), Els =/= ?ELEMS_NONE ->
    case ?ELEM_AT(Els, I) of
        ?ELEMS_HOLE -> miss;
        V -> V
    end;
plainly({?SOBJECT_TAG, Kind, _, Props, _, _}, K) when ?IS_PLAIN_KIND(Kind) ->
    case arc_rt_prop_map_ffi:get(Props, K) of
        {ok, {?DATAPROPERTY_TAG, V, true, true, true, _}} -> V;
        _ -> miss
    end;
plainly(_, _) -> miss.

%% own data properties from names and values in turns, or props_miss when two
%% names want one slot. For a number given twice the last value counts, as it does for any other
plain_props([Name, V | Rest], Seq, Acc, Els) ->
    case arc_rt_val_ffi:property_key_of(Name) of
        {?KEY_INDEX, I} ->
            plain_props(Rest, Seq, Acc, arc_rt_elements_ffi:set_numbered(Els, I, V));
        K ->
            plain_props(Rest, Seq + 1, [{?KEY_ID(K), ?NAMED_ENTRY(K, V, Seq)} | Acc], Els)
    end;
plain_props([], Seq, Acc, Els) ->
    Map = maps:from_list(Acc),
    case map_size(Map) =:= length(Acc) of
        true -> {plain_props, Map, Els, Seq};
        false -> props_miss
    end.
-define(PLAIN(C), (C =/= $" andalso C =/= $\\ andalso C >= 16#20)).
%% Acc with the N bytes of Bin from Start and a character after it. It is a plain
%% copy for as long as it is short, and then grows in place. Not a function, as a
%% call between two reads of Bin makes the match on it start over
-define(ADDED(Acc, Bin, Start, N, Char),
        (case N of
             0 when is_binary(Acc), byte_size(Acc) > 60 -> <<Acc/binary, Char/utf8>>;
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
             Long when Long > 64, Long * 2 < byte_size(Bin) ->
                 binary:copy(binary_part(Bin, P, Long));
             Short -> ?PIECE(Bin, P, Short)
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
        _ -> fail(unexpected_character, P)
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
                High when ?IS_HIGH_HALF(High) ->
                    case low_half(Bin, P + 6) of
                        none -> {High, P + 6};
                        {Low, P2} -> {?WHOLE(High, Low), P2}
                    end;
                Unit when Unit =< 16#FFFF -> {Unit, P + 6};
                _ -> fail(bad_unicode_escape, not_hex(Bin, P + 2))
            end,
            Acc1 = case ?IS_HALF(Char) of
                true ->
                    Part = binary_part(Bin, Start, P - Start),
                    arc_rt_wtf8_ffi:joined(<<Acc/binary, Part/binary>>, <<?HALF(Char)>>);
                false -> ?ADDED(Acc, Bin, Start, P - Start, Char)
            end,
            str_acc(Bin, P1, P1, Acc1);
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

%% the second half of a codepoint, escaped or not, and where it ends
low_half(Bin, P) ->
    case Bin of
        <<_:P/binary, $\\, $u, A, B, C, D, _/binary>> ->
            case ?HEX4(A, B, C, D) of
                Low when ?IS_LOW_HALF(Low) -> {Low, P + 6};
                _ -> none
            end;
        <<_:P/binary, ?HALF(Hi, Lo), _/binary>> when Hi >= 48 -> {?HALF_OF(Hi, Lo), P + 3};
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
            try binary_to_float(Text) of
                %% an infinite one, which the browser playground's vm gives in place of badarg
                F when F > ?MOST; F < -?MOST -> arc_rt_val_ffi:string_to_number(Text);
                F -> {j_float, F}
            catch error:badarg -> arc_rt_val_ffi:string_to_number(Text)
            end;
        false -> arc_rt_val_ffi:string_to_number(binary:part(Bin, P, P4 - P))
    end,
    Source = case Src of
        true -> binary:part(Bin, P, P4 - P);
        false -> <<>>
    end,
    {{json_number, Num, Source}, P4}.

%% past 15 digits the text is read again for a double, so nobody needs their sum, which
%% takes longer to add to with every digit
int_digits(Bin, P, Acc) ->
    case Bin of
        <<_:P/binary, D, _/binary>> when ?DIGIT(D), Acc < 1_000_000_000_000_000 ->
            int_digits(Bin, P + 1, Acc * 10 + (D - $0));
        _ -> {digits(Bin, P), Acc}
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
%%
%% In is what is being read: top, item, key or member, which is a key's value. Acc holds
%% the items so far, or the keys and values in turns, the last first, and Stack the In and
%% Acc of each array and object still open. A minus there is for the number being read.
%% Env is {agent, lists of keys met once so far, here or in a text before it, shapes}, where
%% shapes has the last one by its last key, and Made the next id with the cells made so far,
%% the last first
plain_parse(St, Bin) ->
    Made = [element(?AGENT_NEXT_ID, St)],
    try p_value(Bin, Bin, 0, top, [], [], {St, ?SEEN(St), #{}}, Made)
    catch throw:{json, _} -> parse_miss
    end.

%% they move to the heap that many at a time
-define(MADE_MASK, 1023).

stored(St, [_]) -> St;
stored(St, [_, Cell]) when tuple_size(St) =:= ?AGENT_SIZE ->
    ?ALLOC_CELL(St, element(?AGENT_CELLS, St), element(?AGENT_NEXT_ID, St), Cell);
stored(St, [_ | Cells]) -> arc_rt_store_ffi:cells_new(St, lists:reverse(Cells)).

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
            <<"   ", Past/binary>> -> Again(Past, Bin, P + 4, In, Acc, Stack, Env, Made);
            _ -> Again(R, Bin, P + 1, In, Acc, Stack, Env, Made)
        end).

p_value(<<$", R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_string(R, Bin, P + 1, 0, In, Acc, Stack, Env, Made);
p_value(<<C, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) when C >= $1, C =< $9 ->
    p_int(R, Bin, P, 1, C - $0, In, Acc, Stack, Env, Made);
p_value(<<${, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_first_key(R, Bin, P + 1, In, Acc, Stack, Env, Made);
p_value(<<$[, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_first_item(R, Bin, P + 1, In, Acc, Stack, Env, Made);
p_value(<<"true", R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_next(R, Bin, P + 4, In, Acc, Stack, Env, Made, true);
p_value(<<"false", R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_next(R, Bin, P + 5, In, Acc, Stack, Env, Made, false);
p_value(<<"null", R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_next(R, Bin, P + 4, In, Acc, Stack, Env, Made, null);
p_value(<<C, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) when ?WS(C) -> ?SKIP_SPACE(p_value);
p_value(<<$0, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    case R of
        <<C, _/binary>> when ?DIGIT(C) -> parse_miss;
        _ -> p_int(R, Bin, P, 1, 0, In, Acc, Stack, Env, Made)
    end;
p_value(<<$-, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_minus(R, Bin, P + 1, In, Acc, Stack, Env, Made);
p_value(_, _, _, _, _, _, _, _) -> parse_miss.

p_int(<<C, R/binary>>, Bin, P, Len, N, In, Acc, Stack, Env, Made) when ?DIGIT(C), Len < 15 ->
    p_int(R, Bin, P, Len + 1, N * 10 + (C - $0), In, Acc, Stack, Env, Made);
p_int(<<$., C, R/binary>>, Bin, P, Len, N, In, Acc, Stack, Env, Made) when ?DIGIT(C), Len < 15 ->
    p_fraction(R, Bin, P, Len + 2, N * 10 + (C - $0), 1, In, Acc, Stack, Env, Made);
p_int(<<C, _/binary>>, Bin, P, _, _, In, Acc, Stack, Env, Made)
  when ?DIGIT(C); C =:= $.; C =:= $e; C =:= $E ->
    p_number(Bin, P, In, Acc, Stack, Env, Made);
p_int(R, Bin, P, Len, N, In, Acc, Stack, Env, Made) ->
    p_next(R, Bin, P + Len, In, Acc, Stack, Env, Made, N).

p_minus(<<C, _/binary>> = R, Bin, P, In, Acc, Stack, Env, Made) when ?DIGIT(C) ->
    p_value(R, Bin, P, In, Acc, [minus | Stack], Env, Made);
p_minus(_, _, _, _, _, _, _, _) -> parse_miss.

-define(TENS(N),
        element(N, {1.0e1, 1.0e2, 1.0e3, 1.0e4, 1.0e5, 1.0e6, 1.0e7, 1.0e8, 1.0e9, 1.0e10,
                    1.0e11, 1.0e12, 1.0e13, 1.0e14, 1.0e15})).

%% N has the digits so far, Places of them after the point. doubles hold it and
%% the power of ten exactly, so what one division gives is the nearest there is
p_fraction(<<C, R/binary>>, Bin, P, Len, N, Places, In, Acc, Stack, Env, Made)
  when ?DIGIT(C), Len =< 15 ->
    p_fraction(R, Bin, P, Len + 1, N * 10 + (C - $0), Places + 1, In, Acc, Stack, Env, Made);
p_fraction(<<C, _/binary>>, Bin, P, _, _, _, In, Acc, Stack, Env, Made)
  when ?DIGIT(C); C =:= $e; C =:= $E ->
    p_number(Bin, P, In, Acc, Stack, Env, Made);
p_fraction(R, Bin, P, Len, N, Places, In, Acc, Stack, Env, Made) ->
    p_next(R, Bin, P + Len, In, Acc, Stack, Env, Made, N / ?TENS(Places)).

%% from the first digit
p_number(Bin, P, In, Acc, Stack, Env, Made) ->
    {{json_number, Num, _}, P1} = number(Bin, P, false),
    <<_:P1/binary, R/binary>> = Bin,
    p_next(R, Bin, P1, In, Acc, Stack, Env, Made, arc_rt_val_ffi:mk_number(Num)).

p_string(<<A, B, C, D, R/binary>>, Bin, P, Len, In, Acc, Stack, Env, Made)
  when ?ASCII(A), ?ASCII(B), ?ASCII(C), ?ASCII(D) ->
    p_string(R, Bin, P, Len + 4, In, Acc, Stack, Env, Made);
p_string(<<$", R/binary>>, Bin, P, Len, In, Acc, Stack, Env, Made) ->
    p_next(R, Bin, P + Len + 1, In, Acc, Stack, Env, Made, ?TEXT_PART(Bin, P, Len));
p_string(<<C, R/binary>>, Bin, P, Len, In, Acc, Stack, Env, Made) when ?ASCII(C) ->
    p_string(R, Bin, P, Len + 1, In, Acc, Stack, Env, Made);
p_string(_, Bin, P, Len, In, Acc, Stack, Env, Made) ->
    {Text, P1} = str(Bin, P, P + Len),
    <<_:P1/binary, R/binary>> = Bin,
    Str = case In of
        key -> Text;
        _ -> arc_rt_js_string_ffi:from_text(Text)
    end,
    p_next(R, Bin, P1, In, Acc, Stack, Env, Made, Str).

p_first_item(<<$], R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_made(R, Bin, P + 1, In, Acc, Stack, Env, Made, array_cell(element(1, Env), []));
p_first_item(<<C, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) when ?WS(C) ->
    ?SKIP_SPACE(p_first_item);
p_first_item(R, Bin, P, In, Acc, Stack, Env, Made) ->
    p_value(R, Bin, P, item, [], [In, Acc | Stack], Env, Made).

p_first_key(<<$}, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    Cell = {?PLAIN_EMPTY_HELD, object_proto(element(1, Env))},
    p_made(R, Bin, P + 1, In, Acc, Stack, Env, Made, Cell);
p_first_key(<<C, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) when ?WS(C) ->
    ?SKIP_SPACE(p_first_key);
p_first_key(R, Bin, P, In, Acc, Stack, Env, Made) ->
    p_key(R, Bin, P, key, [], [In, Acc | Stack], Env, Made).

p_key(<<$", R/binary>>, Bin, P, In, Acc, Stack, Env, Made) ->
    p_string(R, Bin, P + 1, 0, In, Acc, Stack, Env, Made);
p_key(<<C, R/binary>>, Bin, P, In, Acc, Stack, Env, Made) when ?WS(C) -> ?SKIP_SPACE(p_key);
p_key(_, _, _, _, _, _, _, _) -> parse_miss.

%% V has just been read; what may follow depends on what it is in
p_next(<<R/binary>>, Bin, P, In, Acc, [minus | Stack], Env, Made, V) ->
    p_next(R, Bin, P, In, Acc, Stack, Env, Made, minus(V));
p_next(<<C, R/binary>>, Bin, P, In, Acc, Stack, Env, Made, V) ->
    case In of
        _ when ?WS(C) ->
            case R of
                <<"   ", Past/binary>> ->
                    p_next(Past, Bin, P + 4, In, Acc, Stack, Env, Made, V);
                _ -> p_next(R, Bin, P + 1, In, Acc, Stack, Env, Made, V)
            end;
        item when C =:= $, -> p_value(R, Bin, P + 1, item, [V | Acc], Stack, Env, Made);
        item when C =:= $] ->
            [Around, Before | Below] = Stack,
            Cell = array_cell(element(1, Env), lists:reverse(Acc, [V])),
            p_made(R, Bin, P + 1, Around, Before, Below, Env, Made, Cell);
        key when C =:= $: -> p_value(R, Bin, P + 1, member, [V | Acc], Stack, Env, Made);
        member when C =:= $, -> p_key(R, Bin, P + 1, key, [V | Acc], Stack, Env, Made);
        member when C =:= $} ->
            [Around, Before | Below] = Stack,
            case known_cell(Env, Acc, V) of
                miss ->
                    case object_cell(Env, [V | Acc]) of
                        {Cell, Env1} ->
                            Env2 = learnt(Env1, Cell, Acc, Made),
                            p_made(R, Bin, P + 1, Around, Before, Below, Env2, Made, Cell);
                        miss -> parse_miss
                    end;
                Cell -> p_made(R, Bin, P + 1, Around, Before, Below, Env, Made, Cell)
            end;
        _ -> parse_miss
    end;
p_next(<<>>, _, _, top, _, _, {St, Seen, _}, Made, V) ->
    St1 = stored(St, Made),
    case ?SEEN(St) of
        Seen -> {parsed, V, St1};
        _ -> {parsed, V, seen_keys(St1, Seen)}
    end;
p_next(_, _, _, _, _, _, _, _, _) -> parse_miss.

%% the cell for an object with the keys of the last one in this text with the same last key
known_cell({St, _, Shapes}, [Key | Acc], V) ->
    case Shapes of
        #{Key := {Shape, Keys}} ->
            case known_values(Acc, Keys, [V]) of
                miss -> miss;
                Values -> shaped_cell(St, Shape, Values)
            end;
        _ -> miss
    end.

known_values([V, Key | Acc], [Key | Keys], Values) -> known_values(Acc, Keys, [V | Values]);
known_values([], [], Values) -> Values;
known_values(_, _, _) -> miss.

%% a text with few objects has nothing to gain from it
-define(FEW_OBJECTS, 8).

learnt({St, Seen, Shapes}, Cell, [Key | Acc], [Id | _])
  when ?IS_SHAPED(Cell), Id - element(?AGENT_NEXT_ID, St) >= ?FEW_OBJECTS ->
    {St, Seen, Shapes#{Key => {?HELD_SHAPE(Cell), other_keys(Acc)}}};
learnt(Env, _, _, _) -> Env.

other_keys([_, Key | Acc]) -> [Key | other_keys(Acc)];
other_keys([]) -> [].

minus(0) -> -0.0;
minus(js_inf) -> js_neg_inf;
minus(N) -> -N.

p_made(<<R/binary>>, Bin, P, In, Acc, Stack, Env, [Id | Cells], Cell) ->
    Made = [Id + 1, Cell | Cells],
    Env1 = case Cell of
        {?SARRAY_TAG, {?VEC_TAG, Len, _, _, _, _}, _} when Len > 64 ->
            setelement(1, Env, arc_rt_store_ffi:weighed(element(1, Env), Len));
        {?SOBJECT_TAG, _, _, Props, Els, _} when ?MAY_BE_LARGE(Props, Els) ->
            setelement(1, Env, arc_rt_store_ffi:with_large(element(1, Env), Props, Els));
        _ -> Env
    end,
    case Id band ?MADE_MASK of
        ?MADE_MASK ->
            Env2 = setelement(1, Env1, stored(element(1, Env1), Made)),
            p_next(R, Bin, P, In, Acc, Stack, Env2, [Id + 1], Id);
        _ -> p_next(R, Bin, P, In, Acc, Stack, Env1, Made, Id)
    end.

object_proto(St) -> ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)).

array_cell(St, Items) ->
    {?SARRAY_TAG, arc_tree_array_ffi:from_list(Items),
     ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St))}.

%% the cell for an object of entries that were read some other way
parsed_object(St, Entries) -> parsed_object(Entries, St, []).

parsed_object([{Key, V} | Entries], St, Members) ->
    parsed_object(Entries, St, [V, Key | Members]);
parsed_object([], St, Members) ->
    Seen = ?SEEN(St),
    case object_cell({St, Seen, #{}}, Members) of
        {Cell, {St1, Seen, _}} -> {parsed_object, Cell, St1};
        {Cell, {St1, Seen1, _}} -> {parsed_object, Cell, seen_keys(St1, Seen1)};
        miss -> repeated_key
    end.

%% for what reads objects from something else than text

env(St) -> {St, ?SEEN(St), #{}}.

%% {cell, Env} for an object of Members, after Nth others, or miss where it has a name twice
object_cell(Env, [V | Acc] = Members, Nth) ->
    case known_cell(Env, Acc, V) of
        miss ->
            case object_cell(Env, Members) of
                {Cell, Env1} ->
                    Made = [element(?AGENT_NEXT_ID, element(1, Env1)) + Nth],
                    {Cell, learnt(Env1, Cell, Acc, Made)};
                miss -> miss
            end;
        Cell -> {Cell, Env}
    end;
object_cell(Env, [], _) ->
    {{?PLAIN_EMPTY_HELD, object_proto(element(1, Env))}, Env}.

%% the agent, with the lists of keys that were met
learnt_by({St, Seen, _}) ->
    case ?SEEN(St) of
        Seen -> St;
        _ -> seen_keys(St, Seen)
    end.

%% Members has the values and keys in turns, the last first. a shape is there for good,
%% so keys get one only when they turn up a second time, as a record's do, and only while
%% there are few enough shapes that text nobody vouches for cannot fill memory with them
object_cell(Env, Members) when length(Members) =< 2 * ?MAX_SHAPE_SLOTS ->
    St = element(1, Env),
    {Keys, Values} = apart(Members, [], []),
    %% as rt/obj.literal_shape files a list of keys
    Step = iolist_to_binary(Keys),
    case arc_rt_shapes_ffi:taken(?STORED(?STORE_SHAPES, St), ?BEFORE_LITERALS_SHAPE, Step) of
        {taken, Shape} -> {shaped_cell(St, Shape, Values), Env};
        {woken, Shape, Shapes} ->
            St1 = ?SET_STORED(?STORE_SHAPES, St, Shapes),
            {shaped_cell(St1, Shape, Values), setelement(1, Env, St1)};
        not_taken -> new_keys(erlang:crc32(Step), Env, Members, Values)
    end;
object_cell(Env, Members) -> dict_cell(Env, Members).

apart([V, Key | Members], Keys, Values) -> apart(Members, [255, Key | Keys], [V | Values]);
apart([], Keys, Values) -> {Keys, Values}.

%% Seen has whether to give keys with this sum a shape. two lists with one sum
%% only get theirs sooner
new_keys(Sum, {St, Seen, Shapes} = Env, Members, Values) ->
    case Seen of
        #{Sum := true} ->
            case new_shape(St, Members) of
                {Shape, St1} -> {shaped_cell(St1, Shape, Values), {St1, Seen, Shapes}};
                miss -> dict_cell({St, Seen#{Sum := false}, Shapes}, Members)
            end;
        #{Sum := false} -> dict_cell(Env, Members);
        _ -> dict_cell({St, Seen#{Sum => true}, Shapes}, Members)
    end.

new_shape(St, Members) ->
    case ?STORED(?STORE_NEXT_SHAPE, St) < ?SHAPES_TO_SPARE
         andalso shape_keys(Members, [], #{?KEY_ID(?PROTO_KEY) => nil}) of
        Named when is_list(Named) -> 'arc@rt@obj':literal_shape(St, Named);
        _ -> miss
    end.

%% names with ids of their own. the shape outlives the text, so it gets copies
shape_keys([_, <<C, _/binary>> | _], _, _) when ?DIGIT(C) -> miss;
shape_keys([_, Text | Members], Acc, Ids) ->
    case arc_bytecode_key_ffi:named(binary:copy(Text)) of
        K when is_map_key(?KEY_ID(K), Ids) -> miss;
        K -> shape_keys(Members, [K | Acc], Ids#{?KEY_ID(K) => nil})
    end;
shape_keys([], Acc, _) -> Acc.

shaped_cell(St, Shape, Values) -> list_to_tuple([Shape, object_proto(St) | Values]).

dict_cell({St, Seen, Shapes}, Members) when tuple_size(St) =:= ?AGENT_SIZE ->
    case plain_props(lists:reverse(Members), element(?AGENT_PROP_SEQ, St), [], ?ELEMS_NONE) of
        {plain_props, Props, Els, Seq} ->
            {{?SOBJECT_TAG, ?ORDINARY, object_proto(St), Props, Els, true},
             {?SET_AGENT(?AGENT_PROP_SEQ, St, Seq), Seen, Shapes}};
        props_miss -> miss
    end.
