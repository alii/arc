%% what string methods answer without running any code. they miss unless the
%% receiver is a string and the arguments need no converting
-module(arc_rt_string_ffi).
-export([method/3, split/2, function/2, made/2]).

-include("../arc_rt_layout.hrl").

-compile({inline, [joined/2, size/1, text/1, clamped/2]}).
-compile({no_auto_import, [size/1]}).

-define(STRING, arc_rt_js_string_ffi).
-define(TEXT, arc_rt_utf8_ffi).
%% nothing longer is made here, so no limit on strings can be passed
-define(MAX_ANSWER, 1048576).
%% whether text can have a codepoint past U+FFFF or half of one. Without, a byte is at
%% the start of a code unit or within one, and never halfway
-define(IS_WIDE(S), (is_tuple(S) andalso is_tuple(element(4, S)))).

%% Found is about the ascii character C there, and Look finds any other
-define(AT(I, S, Found, Look, Nothing),
        case S of
            <<_:I/binary, C, _/binary>> -> Found;
            _ when is_binary(S) -> Nothing;
            _ -> ?STRING:Look(S, I, Nothing)
        end).

method(string_prototype_char_at, S, [I]) when ?IS_INT(I) ->
    ?AT(I, S, ?ASCII_CHAR(C), char_at, <<>>);
method(string_prototype_at, S, [I]) when ?IS_INT(I) ->
    At = case I < 0 of true -> size(S) + I; false -> I end,
    ?AT(At, S, ?ASCII_CHAR(C), char_at, undefined);
method(string_prototype_char_code_at, S, [I]) when ?IS_INT(I) ->
    ?AT(I, S, C, unit_at, js_nan);
method(string_prototype_code_point_at, S, [I]) when ?IS_INT(I) ->
    ?AT(I, S, C, codepoint_at, undefined);
method(string_prototype_slice, S, [From]) when ?IS_INT(From) ->
    between(S, relative(From, size(S)), size(S));
method(string_prototype_slice, S, [From, To]) when ?IS_INT(From), ?IS_INT(To) ->
    between(S, relative(From, size(S)), relative(To, size(S)));
method(string_prototype_substring, S, [From]) when ?IS_INT(From) ->
    between(S, clamped(From, size(S)), size(S));
method(string_prototype_substring, S, [From, To]) when ?IS_INT(From), ?IS_INT(To) ->
    A = clamped(From, size(S)),
    B = clamped(To, size(S)),
    between(S, min(A, B), max(A, B));
method(string_prototype_substr, S, [From]) when ?IS_INT(From) ->
    between(S, relative(From, size(S)), size(S));
method(string_prototype_substr, S, [From, Count]) when ?IS_INT(From), ?IS_INT(Count) ->
    Start = relative(From, size(S)),
    between(S, Start, min(Start + Count, size(S)));
method(string_prototype_index_of, S, [Search]) when ?IS_STR(Search) ->
    index_of(S, text(Search), 0);
method(string_prototype_index_of, S, [Search, From]) when ?IS_STR(Search), ?IS_INT(From) ->
    index_of(S, text(Search), clamped(From, size(S)));
method(string_prototype_last_index_of, S, [Search]) when ?IS_STR(Search) ->
    last_index_of(S, text(Search), size(S));
method(string_prototype_last_index_of, S, [Search, From])
  when ?IS_STR(Search), ?IS_INT(From) ->
    last_index_of(S, text(Search), clamped(From, size(S)));
method(string_prototype_includes, S, [Search]) when ?IS_STR(Search), ?IS_WIDE(S) ->
    ?STRING:includes(S, text(Search), 0);
method(string_prototype_includes, S, [Search]) when ?IS_STR(Search) ->
    ?TEXT:contains(text(S), text(Search), 0);
method(string_prototype_starts_with, S, [Search]) when ?IS_STR(Search), ?IS_WIDE(S) ->
    ?STRING:starts_with(S, text(Search), 0);
method(string_prototype_starts_with, S, [Search]) when ?IS_STR(Search) ->
    ?TEXT:is_at(text(S), text(Search), 0);
method(string_prototype_starts_with, S, [Search, From])
  when ?IS_STR(Search), ?IS_INT(From) ->
    ?STRING:starts_with(S, text(Search), clamped(From, size(S)));
method(string_prototype_ends_with, S, [Search]) when ?IS_STR(Search), ?IS_WIDE(S) ->
    ?STRING:ends_with(S, text(Search), size(S));
method(string_prototype_ends_with, S, [Search]) when ?IS_STR(Search) ->
    Text = text(S),
    End = text(Search),
    ?TEXT:is_at(Text, End, byte_size(Text) - byte_size(End));
method(string_prototype_concat, S, [B])
  when is_binary(S), is_binary(B), byte_size(S) + byte_size(B) =< ?MAX_ANSWER ->
    ?JOINED(S, B);
method(string_prototype_concat, S, Args) -> all_joined(S, Args);
method(string_prototype_repeat, S, [N]) when ?IS_INT(N), N >= 0 ->
    case text(S) of
        Text when byte_size(Text) * N > ?MAX_ANSWER -> miss;
        S -> ?TEXT:repeat(S, N);
        Text -> ?STRING:from_text_of(?TEXT:repeat(Text, N), S, S)
    end;
method(string_prototype_pad_start, S, [To]) when ?IS_INT(To), To =< ?MAX_ANSWER ->
    joined(filler(To - size(S), <<" ">>), S);
method(string_prototype_pad_start, S, [To, With])
  when ?IS_INT(To), To =< ?MAX_ANSWER, ?IS_STR(With) ->
    joined(filler(To - size(S), With), S);
method(string_prototype_pad_end, S, [To]) when ?IS_INT(To), To =< ?MAX_ANSWER ->
    joined(S, filler(To - size(S), <<" ">>));
method(string_prototype_pad_end, S, [To, With])
  when ?IS_INT(To), To =< ?MAX_ANSWER, ?IS_STR(With) ->
    joined(S, filler(To - size(S), With));
method(string_prototype_trim, S, _) when is_binary(S) -> ?TEXT:trim_js_ws(S);
method(string_prototype_trim, S, _) -> ?STRING:trim(S);
method(string_prototype_trim_start, S, _) -> ?STRING:trim_start(S);
method(string_prototype_trim_end, S, _) -> ?STRING:trim_end(S);
method(string_prototype_to_lower_case, S, _) when is_binary(S) ->
    element(2, ?TEXT:ascii_lower(S));
method(string_prototype_to_lower_case, {_, Text, _, _}, _) ->
    ?STRING:from_text('arc@rt@unicode_case':to_lower_case(Text));
method(string_prototype_to_upper_case, S, _) when is_binary(S) ->
    element(2, ?TEXT:ascii_upper(S));
method(string_prototype_to_upper_case, {_, Text, _, _}, _) ->
    ?STRING:from_text('arc@rt@unicode_case':to_upper_case(Text));
method(string_prototype_replace, S, [Search, With]) when ?IS_STR(Search), ?IS_STR(With) ->
    replaced(S, text(Search), With, false);
method(string_prototype_replace_all, S, [Search, With]) when ?IS_STR(Search), ?IS_STR(With) ->
    replaced(S, text(Search), With, true);
method(string_prototype_normalize, S, []) -> ?STRING:normalize(S, <<"NFC">>);
method(string_prototype_is_well_formed, S, _) -> ?STRING:is_well_formed(S);
method(string_prototype_to_well_formed, S, _) when not ?IS_WIDE(S) -> S;
method(string_prototype_to_well_formed, S, _) -> ?STRING:from_text(?STRING:text(S));
method(string_prototype_to_string, S, _) -> S;
method(string_prototype_value_of, S, _) -> S;
method(_, _, _) -> miss.

%% the pieces that split puts in its array
split(S, [Sep]) when ?IS_STR(Sep) -> ?STRING:split(S, text(Sep), 16#FFFFFFFF);
split(S, [Sep, undefined]) when ?IS_STR(Sep) -> ?STRING:split(S, text(Sep), 16#FFFFFFFF);
split(S, [Sep, Limit])
  when ?IS_STR(Sep), ?IS_INT(Limit), Limit > 0, Limit =< 16#FFFFFFFF ->
    ?STRING:split(S, text(Sep), Limit);
split(_, _) -> miss.

%% the ones that don't look at a receiver
function(string_constructor, [V | _]) when is_binary(V) -> V;
function(string_constructor, [V | _]) when ?IS_INT(V) -> integer_to_binary(V);
function(string_constructor, [V | _]) when is_float(V) -> arc_rt_val_ffi:js_format_float(V);
function(string_constructor, [V | _]) -> arc_rt_ops_ffi:str_of(V);
function(string_constructor, []) -> <<>>;
function(string_from_char_code, [C]) when ?IS_INT(C), C >= 0, C < 16#80 -> ?ASCII_CHAR(C);
function(string_from_char_code, Codes) -> ?STRING:from_char_codes(Codes);
function(string_from_code_point, [C]) when ?IS_INT(C), C >= 0, C =< 16#10FFFF ->
    ?STRING:char(C);
function(_, _) -> miss.

%% with the halves that arc_rt_wtf8.hrl is about
text(S) when is_binary(S) -> S;
text({?STR_TAG, Text, _, _}) when is_binary(Text) -> Text.

size(S) when is_binary(S) -> byte_size(S);
size({?STR_TAG, _, Length, _}) -> Length.

joined(A, B) when is_binary(A), is_binary(B) -> ?JOINED(A, B);
joined(A, B) -> ?STRING:concat(A, B).

all_joined(S, [V | More]) ->
    case arc_rt_ops_ffi:str_of(V) of
        miss -> miss;
        B ->
            case byte_size(text(S)) + byte_size(text(B)) of
                Size when Size > ?MAX_ANSWER -> miss;
                _ -> all_joined(joined(S, B), More)
            end
    end;
all_joined(S, []) -> S.

%% a $ in With stands for something else
replaced(_, <<>>, _, _) -> miss;
replaced(S, Search, With, All) when is_binary(Search) ->
    Text = text(S),
    Most = case All of
        true -> byte_size(Text) div byte_size(Search);
        false -> 1
    end,
    case byte_size(Text) + Most * byte_size(text(With)) > ?MAX_ANSWER
         orelse ?TEXT:has_byte(text(With), $$) of
        true -> miss;
        false ->
            case ?IS_WIDE(S) andalso arc_rt_wtf8_ffi:can_split(Search) of
                true -> miss;
                false ->
                    Replaced = ?TEXT:replace_literal(Text, Search, text(With), All),
                    ?STRING:from_text_of(Replaced, S, With)
            end
    end.

%% what the builtin Which made in St, which brings the next collection nearer when it
%% is a long text. A piece of a text, or one that was there, takes nothing new
made({V, St} = Made, Which) when is_binary(V), byte_size(V) >= ?LONG_TEXT ->
    case makes_text(Which) of
        true -> {V, arc_rt_store_ffi:with_made(St, V)};
        by_append -> {V, arc_rt_store_ffi:with_joined(St, V)};
        false -> Made
    end;
made({{?STR_TAG, Text, _, _} = V, St} = Made, Which)
  when is_binary(Text), byte_size(Text) >= ?LONG_TEXT ->
    case makes_text(Which) of
        true -> {V, arc_rt_store_ffi:with_made(St, Text)};
        by_append -> {V, arc_rt_store_ffi:with_joined(St, Text)};
        false -> Made
    end;
made(Made, _) -> Made.

makes_text(string_prototype_repeat) -> true;
makes_text(string_prototype_replace) -> true;
makes_text(string_prototype_replace_all) -> true;
makes_text(string_prototype_to_lower_case) -> true;
makes_text(string_prototype_to_upper_case) -> true;
makes_text(string_prototype_normalize) -> true;
makes_text(string_raw) -> true;
makes_text(string_from_char_code) -> true;
makes_text(string_from_code_point) -> true;
makes_text({json_stringify, _}) -> true;
makes_text(array_prototype_join) -> true;
makes_text(string_prototype_concat) -> by_append;
makes_text(string_prototype_pad_start) -> by_append;
makes_text(string_prototype_pad_end) -> by_append;
makes_text(global_encode_uri) -> true;
makes_text(global_encode_uri_component) -> true;
makes_text(global_decode_uri) -> true;
makes_text(global_decode_uri_component) -> true;
makes_text(global_escape) -> true;
makes_text(global_unescape) -> true;
%% it may be one that the host has kept, and then this takes it for more than it is
makes_text(by_host) -> true;
makes_text(_) -> false.

filler(Needed, With) when Needed =< 0; With =:= <<>> -> <<>>;
filler(Needed, With) when is_binary(With), Needed =< byte_size(With) ->
    binary_part(With, 0, Needed);
filler(Needed, With) when is_binary(With) ->
    Copies = ?TEXT:repeat(With, Needed div byte_size(With) + 1),
    binary_part(Copies, 0, Needed);
filler(Needed, {?STR_TAG, Text, Length, _}) ->
    Copies = ?TEXT:repeat(Text, Needed div Length + 1),
    ?STRING:substring(?STRING:from_text(Copies), 0, Needed).

relative(I, Size) when I < 0 -> max(Size + I, 0);
relative(I, Size) -> min(I, Size).

clamped(I, _) when I < 0 -> 0;
clamped(I, Size) -> min(I, Size).

between(_, From, To) when From >= To -> <<>>;
between(S, From, To) when is_binary(S) -> ?PIECE(S, From, (To - From));
between(S, From, To) -> ?STRING:substring(S, From, To - From).

index_of(S, Search, From) when is_binary(S), Search =/= <<>> ->
    case ?TEXT:find(S, Search, From) of
        nomatch -> -1;
        At -> At
    end;
index_of(S, Search, From) -> ?STRING:index_of(S, Search, From).

last_index_of(S, Search, From) when is_binary(S), Search =/= <<>> ->
    case ?TEXT:find_last(S, Search, From) of
        nomatch -> -1;
        At -> At
    end;
last_index_of(S, Search, From) -> ?STRING:last_index_of(S, Search, From).
