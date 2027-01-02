%% string methods on an ascii receiver, where a byte is a character. misses
%% unless the arguments need no converting
-module(arc_rt_string_ffi).
-export([ascii_method/3, made/2]).

-include("../arc_rt_layout.hrl").

-compile({inline, [padded/2]}).

%% nothing longer is made here, so no limit on strings can be passed
-define(MAX_ANSWER, 1048576).

ascii_method(string_prototype_char_at, S, [I]) when ?IS_INT(I), I >= 0 ->
    case S of
        <<_:I/binary, C, _/binary>> -> ?ASCII_CHAR(C);
        _ -> <<>>
    end;
ascii_method(string_prototype_at, S, [I]) when ?IS_INT(I) ->
    At = case I < 0 of true -> byte_size(S) + I; false -> I end,
    case S of
        <<_:At/binary, C, _/binary>> when At >= 0 -> ?ASCII_CHAR(C);
        _ -> undefined
    end;
ascii_method(string_prototype_code_point_at, S, [I]) when ?IS_INT(I), I >= 0 ->
    case S of
        <<_:I/binary, C, _/binary>> -> C;
        _ -> undefined
    end;
ascii_method(string_prototype_slice, S, [From]) when ?IS_INT(From) ->
    between(S, relative(From, byte_size(S)), byte_size(S));
ascii_method(string_prototype_slice, S, [From, To]) when ?IS_INT(From), ?IS_INT(To) ->
    between(S, relative(From, byte_size(S)), relative(To, byte_size(S)));
ascii_method(string_prototype_substring, S, [From]) when ?IS_INT(From) ->
    between(S, clamped(From, byte_size(S)), byte_size(S));
ascii_method(string_prototype_substring, S, [From, To]) when ?IS_INT(From), ?IS_INT(To) ->
    A = clamped(From, byte_size(S)),
    B = clamped(To, byte_size(S)),
    between(S, min(A, B), max(A, B));
ascii_method(string_prototype_substr, S, [From, Count])
  when ?IS_INT(From), ?IS_INT(Count) ->
    Start = relative(From, byte_size(S)),
    between(S, Start, min(Start + Count, byte_size(S)));
ascii_method(string_prototype_index_of, S, [Search]) when is_binary(Search) ->
    index_of(S, Search, 0);
ascii_method(string_prototype_index_of, S, [Search, From])
  when is_binary(Search), ?IS_INT(From) ->
    index_of(S, Search, clamped(From, byte_size(S)));
ascii_method(string_prototype_last_index_of, S, [Search]) when is_binary(Search) ->
    last_index_of(S, Search, byte_size(S));
ascii_method(string_prototype_last_index_of, S, [Search, From])
  when is_binary(Search), ?IS_INT(From) ->
    last_index_of(S, Search, clamped(From, byte_size(S)));
ascii_method(string_prototype_concat, S, [B])
  when is_binary(B), byte_size(S) + byte_size(B) =< ?MAX_ANSWER ->
    ?JOINED(S, B);
ascii_method(string_prototype_repeat, S, [N])
  when ?IS_INT(N), N >= 0, byte_size(S) * N =< ?MAX_ANSWER ->
    arc_rt_utf8_ffi:repeat(S, N);
ascii_method(string_prototype_pad_start, S, [To]) when ?IS_INT(To), To =< ?MAX_ANSWER ->
    padded(filler(To - byte_size(S), <<" ">>), S);
ascii_method(string_prototype_pad_start, S, [To, With])
  when ?IS_INT(To), To =< ?MAX_ANSWER, is_binary(With) ->
    padded(filler(To - byte_size(S), With), S);
ascii_method(string_prototype_pad_end, S, [To]) when ?IS_INT(To), To =< ?MAX_ANSWER ->
    padded(S, filler(To - byte_size(S), <<" ">>));
ascii_method(string_prototype_pad_end, S, [To, With])
  when ?IS_INT(To), To =< ?MAX_ANSWER, is_binary(With) ->
    padded(S, filler(To - byte_size(S), With));
ascii_method(string_prototype_includes, S, [Search]) when is_binary(Search) ->
    index_of(S, Search, 0) >= 0;
ascii_method(string_prototype_starts_with, S, [Search]) when is_binary(Search) ->
    arc_rt_utf8_ffi:is_at(S, Search, 0);
ascii_method(string_prototype_starts_with, S, [Search, From])
  when is_binary(Search), ?IS_INT(From) ->
    arc_rt_utf8_ffi:is_at(S, Search, clamped(From, byte_size(S)));
ascii_method(string_prototype_ends_with, S, [Search]) when is_binary(Search) ->
    arc_rt_utf8_ffi:is_at(S, Search, byte_size(S) - byte_size(Search));
ascii_method(string_prototype_trim, S, []) -> arc_rt_utf8_ffi:trim_js_ws(S);
ascii_method(string_prototype_trim_start, S, []) -> arc_rt_utf8_ffi:trim_leading_js_ws(S);
ascii_method(string_prototype_trim_end, S, []) -> arc_rt_utf8_ffi:trim_trailing_js_ws(S);
ascii_method(string_prototype_to_lower_case, S, []) -> element(2, arc_rt_utf8_ffi:ascii_lower(S));
ascii_method(string_prototype_to_upper_case, S, []) -> element(2, arc_rt_utf8_ffi:ascii_upper(S));
ascii_method(string_prototype_to_string, S, _) -> S;
ascii_method(string_prototype_value_of, S, _) -> S;
ascii_method(_, _, _) -> miss.

%% in one piece, as ?JOINED would leave room for as much again
padded(A, B) ->
    Size = byte_size(A),
    <<A:Size/binary, B/binary>>.

%% what the builtin Which made in St, which brings the next collection nearer when it
%% is a long text. A piece of a text, or one that was there, takes nothing new
made({V, St} = Made, Which) when byte_size(V) >= ?LONG_TEXT ->
    case makes_text(Which) of
        true -> {V, arc_rt_store_ffi:with_made(St, V)};
        by_append -> {V, arc_rt_store_ffi:with_joined(St, V)};
        false -> Made
    end;
made({{?STR_TAG, Text, _, _} = V, St} = Made, Which) when byte_size(Text) >= ?LONG_TEXT ->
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
filler(Needed, With) when Needed =< byte_size(With) -> binary_part(With, 0, Needed);
filler(Needed, With) ->
    Copies = arc_rt_utf8_ffi:repeat(With, Needed div byte_size(With) + 1),
    binary_part(Copies, 0, Needed).

relative(I, Size) when I < 0 -> max(Size + I, 0);
relative(I, Size) -> min(I, Size).

clamped(I, _) when I < 0 -> 0;
clamped(I, Size) -> min(I, Size).

between(S, From, To) when From < To -> ?PIECE(S, From, (To - From));
between(_, _, _) -> <<>>.

last_index_of(_, <<>>, From) -> From;
last_index_of(S, Search, From) ->
    case arc_rt_utf8_ffi:find_last(S, Search, From) of
        nomatch -> -1;
        At -> At
    end.

index_of(_, <<>>, From) -> From;
index_of(S, Search, From) ->
    case arc_rt_utf8_ffi:find(S, Search, From) of
        nomatch -> -1;
        At -> At
    end.
