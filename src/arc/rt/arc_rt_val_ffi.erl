%% value constructors and coercion heads; exports may answer miss
-module(arc_rt_val_ffi).
-include("arc_rt_layout.hrl").

-export([as_integer/1]).
-export([
    classify/1, private_name_key/1, type_of/2,
    mk_undefined/0, mk_hole/0, mk_array_lit/1, mk_null/0, mk_bool/1, mk_number/1, mk_int/1,
    mk_string/1, mk_built_string/1, mk_bigint/1, mk_symbol/1, mk_tdz/0,
    to_boolean_i32/1, to_boolean/1, logical_not/1, is_nullish/1, is_object/1,
    strict_eq/2, same_value_zero/2,
    property_key_of/1, map_key/1, map_key_value/1,
    js_format_float/1,
    to_primitive/3, to_string/2, to_wtf8/2, to_js_string/2, to_number/2, to_integer_or_infinity/2, to_length/2,
    string_to_number/1,
    is_neg_zero/1, float_same_term/2, is_miss/1
]).

is_miss(V) -> V =:= miss.

%% no catch-all: a bad wire term should crash
private_name_key({?KEY_PRIVATE, _, _} = K) -> K.

classify(H) when ?IS_HANDLE(H) -> {k_handle, H};
classify({?STR_TAG, _, _, {half, _}} = S) -> {k_str, arc_rt_js_string_ffi:text(S)};
classify({?STR_TAG, B, _, _}) -> {k_str, B};
classify({js_bigint, N}) -> {k_big, N};
classify({?KEY_SYMBOL, _, S}) -> {k_sym, S};
classify(N) when ?IS_INT(N) -> {k_num, {j_int, N}};
classify(B) when is_binary(B) -> {k_str, B};
classify(undefined) -> k_undef;
classify(null) -> k_null;
classify(true) -> {k_bool, true};
classify(false) -> {k_bool, false};
classify(N) when is_float(N) -> {k_num, {j_float, N}};
classify(js_nan) -> {k_num, j_nan};
classify(js_inf) -> {k_num, j_pos_inf};
classify(js_neg_inf) -> {k_num, j_neg_inf};
classify(js_tdz) -> k_tdz.

type_of(_, undefined) -> <<"undefined">>;
type_of(_, null) -> <<"object">>;
type_of(_, B) when is_boolean(B) -> <<"boolean">>;
type_of(_, N) when ?IS_NUM(N) -> <<"number">>;
type_of(_, B) when is_binary(B) -> <<"string">>;
type_of(St, V) when ?IS_HANDLE(V) ->
    case arc_rt_arena_ffi:get(V, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> <<"object">>;
        {?SARRAY_TAG, _, _} -> <<"object">>;
        {?SARGUMENTS_TAG, _, _, _} -> <<"object">>;
        {?SGENERATOR_TAG, _, _} -> <<"object">>;
        {?SCLOSURE_TAG, _, _, _, _} -> <<"function">>;
        {?SPROMISE_TAG, _, _, _} -> <<"object">>;
        {?STYPEDARRAY_TAG, _, _, _, _, _} -> <<"object">>;
        {?SBUFFER_TAG, _, _} -> <<"object">>;
        {?SOBJECT_TAG, Kind, _, _, _, _} when is_atom(Kind) -> <<"object">>;
        {?SOBJECT_TAG, Kind, _, _, _, _} ->
            case element(1, Kind) of
                ?COMPILEDFN_TAG -> <<"function">>;
                ?BYTECODEFN_TAG -> <<"function">>;
                ?NATIVEFN_TAG -> <<"function">>;
                ?BOUNDFN_TAG -> <<"function">>;
                ?PROXYOBJ_TAG -> 'arc@rt@val':type_of_general(St, V);
                _ -> <<"object">>
            end;
        _ -> 'arc@rt@val':type_of_general(St, V)
    end;
type_of(St, V) -> 'arc@rt@val':type_of_general(St, V).

to_boolean_i32(undefined) -> 0;
to_boolean_i32(null) -> 0;
to_boolean_i32(false) -> 0;
to_boolean_i32(true) -> 1;
to_boolean_i32(0) -> 0;
to_boolean_i32(N) when ?IS_INT(N) -> 1;
to_boolean_i32(F) when is_float(F) ->
    case F == 0.0 of true -> 0; false -> 1 end;
to_boolean_i32(js_nan) -> 0;
to_boolean_i32(js_inf) -> 1;
to_boolean_i32(js_neg_inf) -> 1;
to_boolean_i32(<<>>) -> 0;
to_boolean_i32(B) when is_binary(B) -> 1;
to_boolean_i32({?STR_TAG, _, _, _}) -> 1;
to_boolean_i32({js_bigint, 0}) -> 0;
to_boolean_i32({js_bigint, _}) -> 1;
to_boolean_i32({?KEY_SYMBOL, _, _}) -> 1;
to_boolean_i32(Obj) when ?IS_HANDLE(Obj) -> 1;
to_boolean_i32(js_tdz) -> 0.

%% not dead: carder rewrites to_boolean_i32 to this
to_boolean(undefined) -> false;
to_boolean(null) -> false;
to_boolean(false) -> false;
to_boolean(true) -> true;
to_boolean(0) -> false;
to_boolean(N) when ?IS_INT(N) -> true;
to_boolean(F) when is_float(F) -> F /= 0.0;
to_boolean(js_nan) -> false;
to_boolean(js_inf) -> true;
to_boolean(js_neg_inf) -> true;
to_boolean(<<>>) -> false;
to_boolean(B) when is_binary(B) -> true;
to_boolean({?STR_TAG, _, _, _}) -> true;
to_boolean({js_bigint, 0}) -> false;
to_boolean({js_bigint, _}) -> true;
to_boolean({?KEY_SYMBOL, _, _}) -> true;
to_boolean(Obj) when ?IS_HANDLE(Obj) -> true;
to_boolean(js_tdz) -> false.

logical_not(V) -> not to_boolean(V).

is_nullish(V) -> ?IS_NULLISH(V).

is_object(V) -> ?IS_HANDLE(V).

as_integer(N) when ?IS_INT(N) -> {?SOME, N};
as_integer(_) -> ?NONE.

strict_eq(js_nan, _) -> false;
strict_eq(_, js_nan) -> false;
strict_eq(A, B) when ?IS_NUM(A), ?IS_NUM(B) -> A == B;
strict_eq({?STR_TAG, A, _, _}, {?STR_TAG, B, _, _}) -> A =:= B;
strict_eq(A, B) -> A =:= B.

same_value_zero(js_nan, js_nan) -> true;
same_value_zero(A, B) -> strict_eq(A, B).

property_key_of(N)
  when is_integer(N), N >= 0, N =< ?MAX_ARRAY_INDEX ->
    {?KEY_INDEX, N};
property_key_of(B) when is_binary(B) ->
    arc_bytecode_key_ffi:of_text(B);
property_key_of({?STR_TAG, B, _, _}) ->
    arc_bytecode_key_ffi:named(B);
property_key_of({?KEY_SYMBOL, _, _} = K) ->
    K;
property_key_of(N) when ?IS_INT(N) ->
    arc_bytecode_key_ffi:named(integer_to_binary(N));
property_key_of(F) when is_float(F) ->
    arc_bytecode_key_ffi:of_text(arc_rt_ops_ffi:str_of(F));
property_key_of(undefined) -> ?UNDEFINED_KEY;
property_key_of(null) -> ?NULL_KEY;
property_key_of(true) -> ?TRUE_KEY;
property_key_of(false) -> ?FALSE_KEY;
property_key_of(_) -> miss.

%% not a jsval, classify has no clause for it
mk_hole() -> ?ELEMS_HOLE.

mk_array_lit(Elems) -> {js_alit, Elems}.

mk_undefined() -> undefined.

mk_null() -> null.

mk_bool(B) -> B.

%% A short string is a number below all others here: its bytes after a leading 1, which
%% keeps their count. That is quicker to find than text, and takes no room of its own
-define(SHORT_TEXTS, ((1 bsl 59) - 1)).
-define(SHORT_TEXT(Bits), begin <<N:Bits>> = V, ((1 bsl Bits) bor N) - ?SHORT_TEXTS end).
-define(IS_SHORT_TEXT(K), (is_integer(K) andalso K < -?MAX_SAFE_INT)).

%% most other values are their own key. a whole float goes as the integer, which also
%% makes -0 into 0, and a string as no more than its text
map_key(V) when is_binary(V) ->
    case byte_size(V) of
        1 -> ?SHORT_TEXT(8);
        2 -> ?SHORT_TEXT(16);
        3 -> ?SHORT_TEXT(24);
        4 -> ?SHORT_TEXT(32);
        5 -> ?SHORT_TEXT(40);
        6 -> ?SHORT_TEXT(48);
        7 -> ?SHORT_TEXT(56);
        _ -> V
    end;
map_key(F) when is_float(F), F >= -?MAX_SAFE_INT, F =< ?MAX_SAFE_INT ->
    case trunc(F) of
        N when N == F -> N;
        _ -> F
    end;
map_key({?STR_TAG, Text, _, _}) -> {?STR_TAG, Text};
map_key(V) -> V.

map_key_value(K) when ?IS_SHORT_TEXT(K) ->
    N = K + ?SHORT_TEXTS,
    if
        N < 1 bsl 9 -> <<N:8>>;
        N < 1 bsl 17 -> <<N:16>>;
        N < 1 bsl 25 -> <<N:24>>;
        N < 1 bsl 33 -> <<N:32>>;
        N < 1 bsl 41 -> <<N:40>>;
        N < 1 bsl 49 -> <<N:48>>;
        true -> <<N:56>>
    end;
map_key_value({?STR_TAG, Text}) -> arc_rt_js_string_ffi:from_text(Text);
map_key_value(V) -> V.

mk_number({j_int, N}) -> mk_int(N);
mk_number({j_float, F}) -> F;
mk_number(j_nan) -> js_nan;
mk_number(j_pos_inf) -> js_inf;
mk_number(j_neg_inf) -> js_neg_inf.

mk_int(N) when N > ?MAX_SAFE_INT; N < -?MAX_SAFE_INT ->
    mk_number('arc@rt@val':num_from_int(N));
mk_int(N) -> N.

mk_string(S) -> arc_rt_js_string_ffi:from_text(S).

mk_built_string(S) -> arc_rt_js_string_ffi:from_text(?SETTLED(S)).

mk_bigint(N) -> {js_bigint, N}.

%% so that a symbol is the key of the properties it names
mk_symbol(S) -> arc_bytecode_key_ffi:symbol(S).


mk_tdz() -> js_tdz.

%% hot heads of the val.gleam coercions, the rest calls back into it by name
to_primitive(St, V, Hint) when ?IS_HANDLE(V) -> arc_rt_to_primitive_ffi:object(St, V, Hint);
to_primitive(St, V, _) when V =/= js_tdz -> {V, St}.

to_string(St, V) when is_binary(V) -> {V, St};
to_string(St, {?STR_TAG, _, _, _} = S) -> {arc_rt_js_string_ffi:text(S), St};
to_string(St, V) when ?IS_INT(V) -> {integer_to_binary(V), St};
to_string(St, V) when is_float(V) -> {js_format_float(V), St};
to_string(St, V) -> 'arc@rt@val':to_string_general(St, V).

%% to_string/2 with the halves that a js string can have, see js_string.gleam
to_wtf8(St, V) when is_binary(V) -> {V, St};
to_wtf8(St, V) when ?IS_INT(V) -> {integer_to_binary(V), St};
to_wtf8(St, V) ->
    {S, St1} = to_js_string(St, V),
    {arc_rt_js_string_ffi:wtf8(S), St1}.

%% to_string/2, but the js string itself, so what is known of one is kept
to_js_string(St, V) when ?IS_STR(V) -> {V, St};
to_js_string(St, V) when ?IS_HANDLE(V) ->
    {Prim, St1} = 'arc@rt@val':to_primitive(St, V, hint_string),
    to_js_string(St1, Prim);
to_js_string(St, V) ->
    {S, St1} = to_string(St, V),
    {mk_string(S), St1}.

to_number(St, V) when ?IS_INT(V) -> {{j_int, V}, St};
to_number(St, V) when is_float(V) -> {{j_float, V}, St};
to_number(St, V) -> 'arc@rt@val':to_number_general(St, V).

to_integer_or_infinity(St, V) when ?IS_INT(V) -> {V, St};
to_integer_or_infinity(St, V) when is_float(V), V < 1.0e15, V > -1.0e15 -> {trunc(V), St};
to_integer_or_infinity(St, V) when is_float(V) -> {arc_rt_bigint_ffi:whole(V), St};
to_integer_or_infinity(St, undefined) -> {0, St};
to_integer_or_infinity(St, V) -> 'arc@rt@val':to_integer_or_infinity_general(St, V).

to_length(St, V) when ?IS_INT(V), V >= 0 -> {V, St};
to_length(St, V) when ?IS_INT(V) -> {0, St};
to_length(St, V) -> 'arc@rt@val':to_length_general(St, V).

%% §6.1.6.1.20 number tostring
js_format_float(N) when is_float(N) ->
    case N == 0.0 of
        true -> <<"0">>;
        false when N < 0.0 -> <<"-", (js_positive_to_string(-N))/binary>>;
        false -> js_positive_to_string(N)
    end.

js_positive_to_string(X) ->
    try short_fixed(float_to_binary(X, [short])) of
        general -> js_positive_digits(X);
        Bin -> Bin
    catch
        error:badarg -> js_positive_digits(X)
    end.

%% erlang's fixed-notation window sits inside js's, so only ".0" differs
short_fixed(<<$0, _/binary>>) -> general;
short_fixed(Bin) -> short_fixed(Bin, Bin, 0, 0).

short_fixed(<<$e, _/binary>>, _, _, _) -> general;
short_fixed(<<$., R/binary>>, Bin, I, _) -> short_fixed(R, Bin, I + 1, I);
short_fixed(<<_, R/binary>>, Bin, I, Dot) -> short_fixed(R, Bin, I + 1, Dot);
short_fixed(<<>>, _, _, Dot) when Dot > 21 -> general;
short_fixed(<<>>, Bin, Size, Dot) when Size - Dot =:= 2 ->
    case binary:last(Bin) of
        $0 -> binary:part(Bin, 0, Dot);
        _ -> Bin
    end;
short_fixed(<<>>, Bin, _, _) -> Bin.

js_positive_digits(X) ->
    {Digits, E} = arc_rt_float_ffi:shortest_digits(X),
    K = length(Digits),
    if
        E >= K - 1, E =< 20 ->
            list_to_binary(Digits ++ lists:duplicate(E + 1 - K, $0));
        E >= 0, E =< 20 ->
            {I, F} = lists:split(E + 1, Digits),
            list_to_binary(I ++ "." ++ F);
        E >= -6, E < 0 ->
            list_to_binary("0." ++ lists:duplicate(-E - 1, $0) ++ Digits);
        true ->
            format_exponential(Digits, E)
    end.

format_exponential([D | Rest], E) ->
    Frac = case Rest of
        [] -> "";
        _ -> [$. | Rest]
    end,
    Sign = case E < 0 of
        true -> $-;
        false -> $+
    end,
    list_to_binary([D, Frac, $e, Sign, integer_to_list(abs(E))]).

is_neg_zero(X) when is_float(X) ->
    case <<X/float>> of
        <<1:1, 0:63>> -> true;
        _ -> false
    end.

float_same_term(A, B) -> A =:= B.

%% §7.1.4.1.1 stringtonumber, as the jsnum
string_to_number(S) ->
    {k_num, N} = classify(arc_rt_number_text_ffi:number(S)),
    N.
