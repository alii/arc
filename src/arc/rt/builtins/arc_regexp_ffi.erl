-module(arc_regexp_ffi).
-export([compile/2, find/6, find_short/5, find_all/6, run/6, is_well_formed/1]).
-export([pair_trail/1, has_flag/2, take_hex/1]).

%% for find_all/6
-define(PATIENCE, 8).
-define(NEAR, 48).

has_flag(<<C, _/binary>>, <<C>>) -> true;
has_flag(<<_, R/binary>>, F) -> has_flag(R, F);
has_flag(<<>>, _) -> false.

%% inclass: false | true | atom (prev item can start a range)
-define(IN_CLASS(X), (X =:= true orelse X =:= atom)).

%% m and s are desugared in tr, never pcre options
flags_to_opts(Flags) ->
    flags_to_opts(Flags, [unicode]).

flags_to_opts(<<>>, Acc) -> Acc;
flags_to_opts(<<"i", Rest/binary>>, Acc) -> flags_to_opts(Rest, [caseless | Acc]);
flags_to_opts(<<_, Rest/binary>>, Acc) -> flags_to_opts(Rest, Acc).

newline_mode(Flags) -> newline_mode(Flags, false, false).

newline_mode(<<>>, M, S) -> {M, S};
newline_mode(<<"m", Rest/binary>>, _M, S) -> newline_mode(Rest, true, S);
newline_mode(<<"s", Rest/binary>>, M, _S) -> newline_mode(Rest, M, true);
newline_mode(<<_, Rest/binary>>, M, S) -> newline_mode(Rest, M, S).

%% {Program, how many groups, [{Name, Group}]}
compile(Pattern, Flags) ->
    Opts = flags_to_opts(Flags),
    Mode = unicode_mode(Flags),
    NL = newline_mode(Flags),
    CI = lists:member(caseless, Opts),
    {GroupCount, Names} = count_groups(Pattern, false, 0, []),
    Env = {Mode, CI, index_by_name(Names)},
    Body = tr(Pattern, false, [NL], Env, []),
    Translated = iolist_to_binary([leading_star_prefix(Pattern, NL) | Body]),
    Program = case re:compile(Translated, Opts) of
        {ok, MP} -> {MP, arc_regexp_short_ffi:compile(Pattern, Flags), can_skip_check()};
        %% a pattern pcre won't take matches nothing
        {error, _Reason} -> never
    end,
    {Program, GroupCount, Names}.

count_groups(<<>>, _InClass, N, Names) ->
    {N, lists:reverse(Names)};
count_groups(<<$\\, _, R/binary>>, InClass, N, Names) ->
    count_groups(R, InClass, N, Names);
count_groups(<<$[, R/binary>>, false, N, Names) ->
    count_groups(R, true, N, Names);
count_groups(<<$], R/binary>>, true, N, Names) ->
    count_groups(R, false, N, Names);
count_groups(<<$(, $?, $<, C, _/binary>> = B, false, N, Names)
  when C =/= $=, C =/= $! ->
    <<_:3/binary, R/binary>> = B,
    {Name, R2, _Terminated} = take_group_name(R),
    count_groups(R2, false, N + 1, [{Name, N + 1} | Names]);
count_groups(<<$(, $?, R/binary>>, false, N, Names) ->
    count_groups(R, false, N, Names);
count_groups(<<$(, R/binary>>, false, N, Names) ->
    count_groups(R, false, N + 1, Names);
count_groups(<<_, R/binary>>, InClass, N, Names) ->
    count_groups(R, InClass, N, Names).

index_by_name(Names) ->
    lists:foldl(
      fun({Name, Idx}, Acc) ->
              case lists:keyfind(Name, 1, Acc) of
                  {Name, Idxs} ->
                      lists:keyreplace(Name, 1, Acc, {Name, Idxs ++ [Idx]});
                  false ->
                      Acc ++ [{Name, [Idx]}]
              end
      end, [], Names).

unicode_mode(<<>>) -> none;
unicode_mode(<<"v", _/binary>>) -> v;
unicode_mode(<<"u", Rest/binary>>) ->
    case unicode_mode(Rest) of
        v -> v;
        _ -> u
    end;
unicode_mode(<<_, Rest/binary>>) -> unicode_mode(Rest).

-define(WORD_BODY, "0-9A-Za-z_").
-define(WORD, "[" ?WORD_BODY "]").
-define(NWORD, "[^" ?WORD_BODY "]").

-define(JSS_CHARS,
        "\\t\\n\\x0B\\f\\r \\x{A0}\\x{1680}\\x{2000}-\\x{200A}"
        "\\x{2028}\\x{2029}\\x{202F}\\x{205F}\\x{3000}\\x{FEFF}").

-define(JS_LT, "\\n\\r\\x{2028}\\x{2029}").

%% restores pcre startline optimisation lost by desugaring dot
leading_star_prefix(<<$., Star, _/binary>>, {_Multiline, DotAll})
  when Star =:= $*; Star =:= $+ ->
    case DotAll of
        true -> "\\G";
        false -> "(?:\\G|(?<=[" ?JS_LT "]))"
    end;
leading_star_prefix(_Pattern, _NewlineMode) ->
    "".

hex_escape(V) -> ["\\x{", integer_to_list(V, 16), "}"].

%% acc is the output chunks, reversed
tr(<<>>, _InClass, _MS, _Env, Acc) ->
    lists:reverse(Acc);
tr(<<$\\, $u, ${, R/binary>>, InClass, MS, Env, Acc) ->
    case take_hex(R) of
        {V, N, <<$}, R2/binary>>} when N > 0 ->
            case V >= 16#D800 andalso V =< 16#DFFF of
                true ->
                    emit_surrogate(?IN_CLASS(InClass), R2, MS, Env, Acc);
                false ->
                    tr(R2, after_atom(InClass), MS, Env, [hex_escape(V) | Acc])
            end;
        _ ->
            tr(R, InClass, MS, Env, [<<"\\u{">> | Acc])
    end;
tr(<<$\\, $u, A, B, C, D, R/binary>> = In, InClass, MS, {Mode, _, _} = Env, Acc) ->
    case is_hex(A) andalso is_hex(B) andalso is_hex(C) andalso is_hex(D) of
        true ->
            V = list_to_integer([A, B, C, D], 16),
            if
                V >= 16#D800, V =< 16#DBFF,
                (InClass =:= false orelse Mode =/= none) ->
                    case pair_trail(R) of
                        {ok, W, R2} ->
                            Hex = hex_escape(combine_surrogates(V, W)),
                            tr(R2, after_atom(InClass), MS, Env, [Hex | Acc]);
                        none ->
                            emit_surrogate(?IN_CLASS(InClass), R, MS, Env, Acc)
                    end;
                V >= 16#D800, V =< 16#DFFF ->
                    emit_surrogate(?IN_CLASS(InClass), R, MS, Env, Acc);
                true ->
                    tr(R, after_atom(InClass), MS, Env,
                       [<<$\\, $x, ${, A, B, C, D, $}>> | Acc])
            end;
        false ->
            <<_:2/binary, R1/binary>> = In,
            tr(R1, InClass, MS, Env, [<<"\\u">> | Acc])
    end;
tr(<<$\\, P, ${, R/binary>>, InClass, MS, {Mode, _, _} = Env, Acc)
  when (P =:= $p orelse P =:= $P), Mode =/= none ->
    case take_prop(R) of
        {Payload, R2} ->
            case prop_translation(Payload, P =:= $P, ?IN_CLASS(InClass), Mode) of
                {ok, Io} ->
                    tr(R2, after_class_item(InClass), MS, Env, [Io | Acc]);
                error ->
                    tr(R, InClass, MS, Env, [<<$\\, P, ${>> | Acc])
            end;
        none ->
            tr(R, InClass, MS, Env, [<<$\\, P, ${>> | Acc])
    end;
tr(<<$\\, $s, R/binary>>, false, MS, Env, Acc) ->
    tr(R, false, MS, Env, ["[" ?JSS_CHARS "]" | Acc]);
tr(<<$\\, $S, R/binary>>, false, MS, Env, Acc) ->
    tr(R, false, MS, Env, ["[^" ?JSS_CHARS "]" | Acc]);
tr(<<$\\, $w, R/binary>>, false, MS, {Mode, _, _} = Env, Acc) ->
    tr(R, false, MS, Env, [word_atom(Mode) | Acc]);
tr(<<$\\, $W, R/binary>>, false, MS, {Mode, _, _} = Env, Acc) ->
    tr(R, false, MS, Env, [nword_atom(Mode) | Acc]);
tr(<<$\\, $s, R/binary>>, IC, MS, Env, Acc) when ?IN_CLASS(IC) ->
    splice_in_class(?JSS_CHARS, R, MS, Env, Acc);
tr(<<$\\, $S, R/binary>>, IC, MS, {_, CI, _} = Env, Acc) when ?IN_CLASS(IC) ->
    splice_in_class(arc_regex_charset:emit_complement(arc_regex_charset:vspace(), CI), R, MS, Env, Acc);
tr(<<$\\, $w, R/binary>>, IC, MS, {Mode, _, _} = Env, Acc) when ?IN_CLASS(IC) ->
    splice_in_class(word_items(Mode), R, MS, Env, Acc);
tr(<<$\\, $W, R/binary>>, IC, MS, {Mode, CI, _} = Env, Acc) when ?IN_CLASS(IC) ->
    splice_in_class(nword_items(Mode, CI), R, MS, Env, Acc);
tr(<<$\\, D, R/binary>>, IC, MS, Env, Acc)
  when ?IN_CLASS(IC), D =:= $d orelse D =:= $D ->
    splice_in_class([$\\, D], R, MS, Env, Acc);
tr(<<$-, $\\, E, _/binary>> = In, IC, MS, Env, Acc)
  when ?IN_CLASS(IC),
       E =:= $d orelse E =:= $D orelse E =:= $s orelse E =:= $S
       orelse E =:= $w orelse E =:= $W ->
    <<_, R/binary>> = In,
    tr(R, true, MS, Env, [<<"\\-">> | Acc]);
tr(<<$-, C, _/binary>> = In, atom, MS, Env, Acc) when C =/= $] ->
    <<_, R/binary>> = In,
    translate_range_hi(R, MS, Env, Acc);
tr(<<$-, R/binary>>, IC, MS, Env, Acc) when ?IN_CLASS(IC) ->
    tr(R, atom, MS, Env, [<<"\\-">> | Acc]);
%% pcre's own knows only ascii words, as js does when neither u nor v is set
tr(<<$\\, B, R/binary>>, false, MS, {none, _, _} = Env, Acc) when B =:= $b; B =:= $B ->
    tr(R, false, MS, Env, [<<$\\, B>> | Acc]);
tr(<<$\\, $b, R/binary>>, false, MS, {Mode, _, _} = Env, Acc) ->
    W = word_atom(Mode),
    Src = ["(?:(?<=", W, ")(?!", W, ")|(?<!", W, ")(?=", W, "))"],
    tr(R, false, MS, Env, [Src | Acc]);
tr(<<$\\, $B, R/binary>>, false, MS, {Mode, _, _} = Env, Acc) ->
    W = word_atom(Mode),
    Src = ["(?:(?<=", W, ")(?=", W, ")|(?<!", W, ")(?!", W, "))"],
    tr(R, false, MS, Env, [Src | Acc]);
tr(<<$\\, $k, $<, R/binary>> = In, false, MS, {_, _, ByName} = Env, Acc) ->
    {Name, R2, _Terminated} = take_group_name(R),
    case lists:keyfind(Name, 1, ByName) of
        {_, [Idx]} ->
            tr(R2, false, MS, Env, [["\\g{", integer_to_list(Idx), "}"] | Acc]);
        {_, Idxs} ->
            Refs = [["\\g{", integer_to_list(I), "}"] || I <- Idxs],
            tr(R2, false, MS, Env, [["(?:", lists:join("|", Refs), ")"] | Acc]);
        false ->
            <<_:2/binary, R1/binary>> = In,
            tr(R1, false, MS, Env, [<<"\\k">> | Acc])
    end;
tr(<<$\\, C, R/binary>>, InClass, MS, Env, Acc)
  when C =:= $v; C =:= $a; C =:= $e; C =:= $g;
       C =:= $h; C =:= $H; C =:= $V; C =:= $R; C =:= $X; C =:= $N;
       C =:= $z; C =:= $Z; C =:= $A; C =:= $G; C =:= $C; C =:= $K ->
    tr(R, after_atom(InClass), MS, Env, [hex_escape(js_escape_cp(C)) | Acc]);
tr(<<$\\, C, R/binary>>, InClass, MS, Env, Acc) ->
    tr(R, after_atom(InClass), MS, Env, [<<$\\, C>> | Acc]);
tr(<<$[, R/binary>>, false, MS, {v, CI, _} = Env, Acc) ->
    case arc_regex_vclass:parse(R, CI) of
        {ok, Ranges0, Strings, R2} ->
            Ranges = case CI of
                         true -> arc_regex_charset:vclose(Ranges0);
                         false -> Ranges0
                     end,
            tr(R2, false, MS, Env, [arc_regex_charset:emit_vclass(Ranges, Strings) | Acc]);
        error ->
            open_class(R, MS, Env, Acc)
    end;
tr(<<$[, R/binary>>, false, MS, Env, Acc) ->
    open_class(R, MS, Env, Acc);
tr(<<$], R/binary>>, IC, MS, Env, Acc) when ?IN_CLASS(IC) ->
    tr(R, false, MS, Env, [$] | Acc]);
%% group names live in Names, pcre only sees the index
tr(<<$(, $?, $<, C, _/binary>> = In, false, [Cur | _] = MS, Env, Acc)
  when C =/= $=, C =/= $! ->
    <<_:3/binary, R/binary>> = In,
    {_Name, R2, _Terminated} = take_group_name(R),
    tr(R2, false, [Cur | MS], Env, [$( | Acc]);
tr(<<$(, R/binary>>, false, [Cur | _] = MS, Env, Acc) ->
    case take_modifiers(R, Cur) of
        {ok, Src, Cur2, R2} ->
            tr(R2, false, [Cur2 | MS], Env, [[$( | Src] | Acc]);
        none ->
            tr(R, false, [Cur | MS], Env, [$( | Acc])
    end;
tr(<<$), R/binary>>, false, MS, Env, Acc) ->
    tr(R, false, pop_ms(MS), Env, [$) | Acc]);
tr(<<$., R/binary>>, false, [{_M, false} | _] = MS, Env, Acc) ->
    tr(R, false, MS, Env, ["[^" ?JS_LT "]" | Acc]);
tr(<<$., R/binary>>, false, [{_M, true} | _] = MS, Env, Acc) ->
    tr(R, false, MS, Env, ["(?s:.)" | Acc]);
tr(<<$^, R/binary>>, false, [{false, _S} | _] = MS, Env, Acc) ->
    tr(R, false, MS, Env, ["\\A" | Acc]);
tr(<<$^, R/binary>>, false, [{true, _S} | _] = MS, Env, Acc) ->
    tr(R, false, MS, Env, ["(?:\\A|(?<=[" ?JS_LT "]))" | Acc]);
tr(<<$$, R/binary>>, false, [{false, _S} | _] = MS, Env, Acc) ->
    tr(R, false, MS, Env, ["\\z" | Acc]);
tr(<<$$, R/binary>>, false, [{true, _S} | _] = MS, Env, Acc) ->
    tr(R, false, MS, Env, ["(?=[" ?JS_LT "]|\\z)" | Acc]);
tr(In, InClass, MS, Env, Acc) ->
    case plain_len(In, 0) of
        0 ->
            <<C, R/binary>> = In,
            tr(R, after_atom(InClass), MS, Env, [C | Acc]);
        N ->
            <<Run:N/binary, R/binary>> = In,
            tr(R, after_atom(InClass), MS, Env, [Run | Acc])
    end.

%% bytes with no clause of their own in tr
plain_len(<<C, R/binary>>, N)
  when C =/= $\\, C =/= $[, C =/= $], C =/= $(, C =/= $), C =/= $.,
       C =/= $^, C =/= $$, C =/= $- ->
    plain_len(R, N + 1);
plain_len(_, N) ->
    N.

%% js lets a class be empty, and pcre takes the ] as its first character
open_class(<<"^]", R/binary>>, MS, Env, Acc) ->
    tr(R, false, MS, Env, ["(?s:.)" | Acc]);
open_class(<<$], R/binary>>, MS, Env, Acc) ->
    tr(R, false, MS, Env, ["(?!)" | Acc]);
open_class(<<$^, Body/binary>>, MS, Env, Acc) ->
    tr(Body, true, MS, Env, [<<"[^">> | Acc]);
open_class(Body, MS, Env, Acc) ->
    tr(Body, true, MS, Env, [$[ | Acc]).

after_atom(false) -> false;
after_atom(_InClass) -> atom.

after_class_item(false) -> false;
after_class_item(_InClass) -> true.

js_escape_cp($v) -> 16#0B;
js_escape_cp(C) -> C.

translate_range_hi(<<$\\, $u, R0/binary>> = L, MS, {Mode, _, _} = Env, Acc) ->
    Braced = case R0 of <<${, _/binary>> -> true; _ -> false end,
    case parse_uescape(R0) of
        {ok, V, R1} when V < 16#D800; V > 16#DFFF ->
            tr(R1, true, MS, Env, [[$- | hex_escape(V)] | Acc]);
        {ok, V, R1} ->
            case (not Braced) andalso Mode =/= none andalso V =< 16#DBFF
                andalso pair_trail(R1) of
                {ok, W, R2} ->
                    Hex = hex_escape(combine_surrogates(V, W)),
                    tr(R2, true, MS, Env, [[$- | Hex] | Acc]);
                _ ->
                    tr(R1, true, MS, Env, [<<"-\\x{D7FF}">> | Acc])
            end;
        none ->
            range_hi_verbatim(L, MS, Env, Acc)
    end;
translate_range_hi(L, MS, Env, Acc) ->
    range_hi_verbatim(L, MS, Env, Acc).

range_hi_verbatim(<<$\\, $x, A, B, R/binary>> = L, MS, Env, Acc) ->
    case is_hex(A) andalso is_hex(B) of
        true -> tr(R, true, MS, Env, [<<$-, $\\, $x, A, B>> | Acc]);
        false -> range_hi_escape(L, MS, Env, Acc)
    end;
range_hi_verbatim(<<$\\, $c, C, R/binary>> = L, MS, Env, Acc) ->
    case (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) of
        true -> tr(R, true, MS, Env, [<<$-, $\\, $c, C>> | Acc]);
        false -> range_hi_escape(L, MS, Env, Acc)
    end;
range_hi_verbatim(L, MS, Env, Acc) ->
    range_hi_escape(L, MS, Env, Acc).

range_hi_escape(<<$\\, C, R/binary>>, MS, Env, Acc)
  when C =:= $v; C =:= $a; C =:= $e; C =:= $g;
       C =:= $h; C =:= $H; C =:= $V; C =:= $R; C =:= $X; C =:= $N;
       C =:= $z; C =:= $Z; C =:= $A; C =:= $G; C =:= $C; C =:= $K ->
    tr(R, true, MS, Env, [[$- | hex_escape(js_escape_cp(C))] | Acc]);
range_hi_escape(<<$\\, C/utf8, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, $\\, C/utf8>> | Acc]);
range_hi_escape(<<$\\, C, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, $\\, C>> | Acc]);
range_hi_escape(<<C/utf8, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, C/utf8>> | Acc]);
range_hi_escape(<<C, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, C>> | Acc]).

take_modifiers(<<$?, Rest/binary>>, Cur) ->
    {Add, R1} = take_ims(Rest, []),
    case R1 of
        <<$:, R2/binary>> ->
            {ok, [$? | Add] ++ ":", apply_ims(Cur, Add, []), R2};
        <<$-, R1b/binary>> ->
            case take_ims(R1b, []) of
                {Rem, <<$:, R2/binary>>} ->
                    {ok, [$? | Add] ++ [$- | Rem] ++ ":",
                     apply_ims(Cur, Add, Rem), R2};
                _ -> none
            end;
        _ -> none
    end;
take_modifiers(_Rest, _Cur) -> none.

take_ims(<<C, Rest/binary>>, Acc) when C =:= $i; C =:= $m; C =:= $s ->
    take_ims(Rest, [C | Acc]);
take_ims(Rest, Acc) -> {lists:reverse(Acc), Rest}.

apply_ims({M, S}, Add, Rem) ->
    {ims_bit($m, Add, Rem, M), ims_bit($s, Add, Rem, S)}.

ims_bit(C, Add, Rem, Cur) ->
    case {lists:member(C, Add), lists:member(C, Rem)} of
        {true, _} -> true;
        {_, true} -> false;
        _ -> Cur
    end.

pop_ms([_Inner, Outer | Rest]) -> [Outer | Rest];
pop_ms([Bottom]) -> [Bottom].

%% a dash right after a class escape is literal, escape it
splice_in_class(Items, <<$-, C, _/binary>> = In, MS, Env, Acc) when C =/= $] ->
    <<_, R/binary>> = In,
    tr(R, true, MS, Env, [[Items, "\\-"] | Acc]);
splice_in_class(Items, R, MS, Env, Acc) ->
    tr(R, true, MS, Env, [Items | Acc]).

word_atom(none) -> "\\w";
word_atom(_UOrV) -> ?WORD.

nword_atom(none) -> "\\W";
nword_atom(_UOrV) -> ?NWORD.

word_items(none) -> "\\w";
word_items(_UOrV) -> ?WORD_BODY.

nword_items(none, _CI) -> "\\W";
nword_items(_UOrV, CI) -> arc_regex_charset:emit_complement(arc_regex_charset:vword(), CI).

take_prop(Bin) -> take_prop(Bin, 0, Bin).

take_prop(<<$}, Rest/binary>>, N, Orig) -> {binary:part(Orig, 0, N), Rest};
take_prop(<<C, Rest/binary>>, N, Orig)
  when (C >= $a andalso C =< $z); (C >= $A andalso C =< $Z);
       (C >= $0 andalso C =< $9); C =:= $_; C =:= $= ->
    take_prop(Rest, N + 1, Orig);
take_prop(_, _N, _Orig) -> none.

prop_translation(Payload, Negated, InClass, Mode) ->
    case binary:split(Payload, <<"=">>) of
        [Name, Value] ->
            arc_regex_props_ffi:translate_pair(Name, Value, Negated, InClass);
        [Name] ->
            arc_regex_props_ffi:translate_lone(Name, Negated, InClass, Mode =:= v)
    end.

%% {value, digit count, rest}; value saturates past 0x10ffff
take_hex(Bin) -> take_hex(Bin, 0, 0).

take_hex(<<C, Rest/binary>>, V, N) when C >= $0, C =< $9 ->
    take_hex(Rest, hex_acc(V, C - $0), N + 1);
take_hex(<<C, Rest/binary>>, V, N) when C >= $a, C =< $f ->
    take_hex(Rest, hex_acc(V, C - $a + 10), N + 1);
take_hex(<<C, Rest/binary>>, V, N) when C >= $A, C =< $F ->
    take_hex(Rest, hex_acc(V, C - $A + 10), N + 1);
take_hex(Rest, V, N) -> {V, N, Rest}.

hex_acc(V, _D) when V > 16#10FFFF -> V;
hex_acc(V, D) -> V * 16 + D.

is_hex(C) ->
    (C >= $0 andalso C =< $9)
        orelse (C >= $a andalso C =< $f)
        orelse (C >= $A andalso C =< $F).

%% lone surrogates never match, so emit an unmatchable stand-in
emit_surrogate(false, Rest, MS, Env, Acc) ->
    tr(Rest, false, MS, Env, [<<"(?!)">> | Acc]);
emit_surrogate(true, Rest, MS, Env, Acc) ->
    {Item, Rest2} = class_surrogate_item(Rest),
    tr(Rest2, true, MS, Env, [Item | Acc]).

class_surrogate_item(<<$-, C, _/binary>> = Rest) when C =/= $] ->
    <<_, T/binary>> = Rest,
    case class_range_hi(T) of
        {ok, Hi, Rest2} when Hi > 16#DFFF ->
            {["\\x{E000}-\\x{", integer_to_list(Hi, 16), "}"], Rest2};
        {ok, _Hi, Rest2} ->
            {"\\p{Cs}", Rest2};
        none ->
            {"\\p{Cs}\\-", T}
    end;
class_surrogate_item(Rest) ->
    {"\\p{Cs}", Rest}.

class_range_hi(<<$\\, $u, R0/binary>>) -> parse_uescape(R0);
class_range_hi(<<C/utf8, R/binary>>) when C > 16#DFFF -> {ok, C, R};
class_range_hi(_) -> none.

parse_uescape(<<${, R/binary>>) ->
    case take_hex(R) of
        {V, N, <<$}, R2/binary>>} when N > 0 -> {ok, V, R2};
        _ -> none
    end;
parse_uescape(<<A, B, C, D, R/binary>>) ->
    case is_hex(A) andalso is_hex(B) andalso is_hex(C) andalso is_hex(D) of
        true -> {ok, list_to_integer([A, B, C, D], 16), R};
        false -> none
    end;
parse_uescape(_) -> none.

combine_surrogates(Lead, Trail) ->
    16#10000 + (Lead - 16#D800) * 16#400 + (Trail - 16#DC00).

pair_trail(<<$\\, $u, E, F, G, H, Rest/binary>>) ->
    case is_hex(E) andalso is_hex(F) andalso is_hex(G) andalso is_hex(H) of
        true ->
            case list_to_integer([E, F, G, H], 16) of
                W when W >= 16#DC00, W =< 16#DFFF -> {ok, W, Rest};
                _ -> none
            end;
        false -> none
    end;
pair_trail(_) -> none.

%% The first match at or after a byte offset, or right there if Sticky, as
%% {match, {Start, Length}, Groups} in bytes, or no_match. Checked says that
%% is_well_formed/1 passed String
find(Program, GroupCount, String, Offset, Sticky, Checked) ->
    case find_short(Program, GroupCount, String, Offset, Sticky) of
        {ok, Found} -> Found;
        {error, nil} -> run(Program, GroupCount, String, Offset, Sticky, Checked)
    end.

%% the same in ok, or an error when it is pcre's to give
find_short(never, _, _, _, _) -> {ok, no_match};
find_short({_, Short, _}, GroupCount, String, Offset, Sticky) ->
    case is_boundary(String, Offset) of
        false -> {ok, no_match};
        true when Short =:= none -> {error, nil};
        true ->
            case arc_regexp_short_ffi:run(Short, String, Offset, Sticky, GroupCount) of
                give_up -> {error, nil};
                Found -> {ok, Found}
            end
    end.

%% every match, the last first, up to AtMost of them
find_all(never, _, _, _, _, _) -> [];
find_all({_, Short, _} = Program, GroupCount, String, Sticky, Checked, AtMost) ->
    Task = {Program, GroupCount, String, Sticky, Checked},
    if Sticky -> one_by_one(Task, 0, AtMost, []);
       Short =:= none -> far(Task, 0, AtMost, [], 0);
       true -> near(Task, 0, AtMost, [], ?PATIENCE)
    end.

one_by_one({Program, GroupCount, String, Sticky, Checked} = Task, From, Left, Found) ->
    case find(Program, GroupCount, String, From, Sticky, Checked) of
        {match, Whole, _} = Match when Left > 1 ->
            one_by_one(Task, past(Whole, String), Left - 1, [Match | Found]);
        {match, _, _} = Match -> [Match | Found];
        no_match -> Found
    end.

%% matches close together are found without pcre. Patience is how often more that
%% can come to a stop over what is in the text, having found next to nothing
near({{_, Short, _}, GroupCount, String, _, _} = Task, From, AtMost, Found, Patience) ->
    case arc_regexp_short_ffi:all(Short, String, From, GroupCount, AtMost) of
        {done, More} -> More ++ Found;
        {stopped, Why, At, Left, More} ->
            Patience1 = if Why =:= far; AtMost - Left >= 4 -> Patience; true -> Patience - 1 end,
            %% it can stop in the middle of a character that it passes over
            At1 = arc_bytes_ffi:next_char_boundary(String, At - 1),
            far(Task, At1, Left, More ++ Found, Patience1)
    end.

far({Program, GroupCount, String, Sticky, Checked} = Task, From, Left, Found, Patience) ->
    case run(Program, GroupCount, String, From, Sticky, Checked) of
        {match, {Start, _} = Whole, _} = Match when Left > 1 ->
            case past(Whole, String) of
                At when At > byte_size(String) -> [Match | Found];
                At when Patience > 0, Start - From < ?NEAR ->
                    near(Task, At, Left - 1, [Match | Found], Patience);
                At -> far(Task, At, Left - 1, [Match | Found], Patience)
            end;
        {match, _, _} = Match -> [Match | Found];
        no_match -> Found
    end.

past({Start, 0}, String) -> arc_bytes_ffi:next_char_boundary(String, Start);
past({Start, Length}, _) -> Start + Length.

is_boundary(String, Offset) when Offset < byte_size(String) ->
    binary:at(String, Offset) band 16#C0 =/= 16#80;
is_boundary(String, Offset) -> Offset =:= byte_size(String).

run({MP, _, CanSkipCheck}, GroupCount, String, Offset, Sticky, Checked) ->
    Opts0 = [{offset, Offset}, {capture, all, index}],
    Opts = case Sticky of
        true -> [anchored | Opts0];
        false -> Opts0
    end,
    Found = case Checked andalso CanSkipCheck of
        true -> re:internal_run(String, MP, Opts, false);
        false -> re:run(String, MP, Opts)
    end,
    case Found of
        {match, [Whole | Groups]} -> {match, Whole, pad_captures(Groups, GroupCount)};
        nomatch -> no_match
    end.

%% pcre checks the subject from the offset on at every run, and internal_run/4 is
%% how re's own global loop says the check has been made. It is not documented,
%% so only in the release it was read in
can_skip_check() -> erlang:system_info(otp_release) =:= "29".

is_well_formed(<<W1:56, W2:56, W3:56, W4:56, R/binary>>)
  when (W1 bor W2 bor W3 bor W4) band 16#80808080808080 =:= 0 ->
    is_well_formed(R);
is_well_formed(<<W:56, R/binary>>) when W band 16#80808080808080 =:= 0 -> is_well_formed(R);
is_well_formed(<<_/utf8, R/binary>>) -> is_well_formed(R);
is_well_formed(<<>>) -> true;
is_well_formed(_) -> false.

pad_captures(Caps, N) when length(Caps) >= N -> Caps;
pad_captures(Caps, N) -> Caps ++ lists:duplicate(N - length(Caps), {-1, 0}).

take_group_name(Bin) ->
    case binary:match(Bin, <<">">>) of
        {P, 1} ->
            {binary:part(Bin, 0, P),
             binary:part(Bin, P + 1, byte_size(Bin) - P - 1), true};
        nomatch ->
            {Bin, <<>>, false}
    end.
