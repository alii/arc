-module(arc_regexp_ffi).
-export([compile/2, find_short/5, find_few/5, find_all/7, run/6, is_well_formed/1]).
-export([pair_trail/1, has_flag/2, take_hex/1]).

-include("../arc_rt_wtf8.hrl").

%% for find_all/7
-define(PATIENCE, 8).
-define(NEAR, 48).

%% what some of a pattern does to codepoints past U+FFFF, for wide_reading/1. A loop over
%% those takes both halves of one, unless what follows can take the second
-record(reads, {
    %% always takes something
    takes = false,
    %% can begin with such a loop
    open = false,
    %% the kind of a loop that it can end in, which is none, greedy or lazy
    loop = none,
    %% can take nothing that isn't such a codepoint
    through = true,
    %% has such a loop
    wide = false,
    %% has something that can hold halfway a codepoint, or that depends on a group
    inner = false}).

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

%% {Program, how many groups, [{Name, Group}]}. A program is never, or
%% {Matcher, Short, CanSkipCheck, Wide}, where Wide is units if it has to read each
%% half of a codepoint past U+FFFF by itself, else the matcher for a text that has
%% halves by themselves, which is the same one if the pattern can't tell. That is
%% {loops, Matcher} if it has to read by half only from halfway a codepoint
compile(Written, Flags) ->
    Opts = flags_to_opts(Flags),
    Mode = unicode_mode(Flags),
    Pattern = spelled_out(Written, Mode),
    NL = newline_mode(Flags),
    CI = lists:member(caseless, Opts),
    {GroupCount, Names} = count_groups(Pattern, false, 0, []),
    Groups = {GroupCount, index_by_name(Names)},
    Case = if not CI -> false; Mode =:= none -> apart; true -> true end,
    Prefix = [["(?r)" || Case =:= apart] | leading_star_prefix(Pattern, NL)],
    %% a class of the v flag has others in it, and can take nothing or more than one
    Differs = Mode =:= v orelse can_differ(Pattern),
    Grouped = case Mode of
        v -> Pattern;
        _ -> arc_regexp_words_ffi:grouped(Pattern, CI)
    end,
    Compiled = fun(Halves) ->
        Body = iolist_to_binary(tr(Grouped, false, [NL], {Mode, CI, Groups, Halves}, [])),
        {Body, matcher(Prefix, Body, Opts, Case, Differs, GroupCount)}
    end,
    Program = case matchers(Mode, Compiled) of
        {ok, Matcher, units} ->
            Wide = case wide_reading(Pattern) of
                character -> Matcher;
                loops -> {loops, Matcher};
                units -> units
            end,
            {Matcher, arc_regexp_short_ffi:compile(Pattern, Flags), can_skip_check(), Wide};
        {ok, Matcher, Wide} ->
            {Matcher, arc_regexp_short_ffi:compile(Pattern, Flags), can_skip_check(), Wide};
        %% a pattern that neither pcre nor arc_regexp_exact_ffi takes matches nothing
        {error, _Reason} -> never
    end,
    {Program, GroupCount, Names}.

matchers(Mode, Compiled) ->
    case Compiled(stand_ins) of
        {_, {ok, Matcher}} when Mode =:= none -> {ok, Matcher, units};
        {WithHalves, {ok, Matcher}} ->
            %% the stand-ins are all there is to tell the two apart by
            case binary:match(WithHalves, [<<"\\x{10D">>, <<"\\x{10E000}">>]) of
                nomatch -> {ok, Matcher, Matcher};
                _ ->
                    case Compiled(absent) of
                        {_, {ok, WithNone}} -> {ok, WithNone, Matcher};
                        {_, {error, _} = Error} -> Error
                    end
            end;
        {_, {error, _} = Error} -> Error
    end.

%% A matcher is one of pcre's, {exact, Exact} for a pattern that only arc_regexp_exact_ffi
%% can do, or {spans, Matcher, Wrong, Exact} where pcre finds the match, but may be wrong in
%% what the groups in Wrong have
matcher(Prefix, Pattern, Opts, Case, false, GroupCount) ->
    case re:compile([Prefix | Pattern], Opts) of
        {ok, _} = Ok -> Ok;
        %% it has a limit for how long a pattern is and how often a loop goes round
        {error, _} -> matcher(Prefix, Pattern, Opts, Case, true, GroupCount)
    end;
matcher(Prefix, Pattern, Opts, Case, true, GroupCount) ->
    case arc_regexp_exact_ffi:read(Pattern, Case) of
        {ok, Ways} ->
            case arc_regexp_exact_ffi:kind(Ways) of
                {finds, Refs, Wrong} ->
                    Checked = arc_regexp_exact_ffi:with_checked_refs(Pattern, Refs),
                    found_by(re:compile([Prefix | Checked], Opts), Wrong, Ways, GroupCount);
                other -> exact(Ways, GroupCount)
            end;
        {error, _} -> re:compile([Prefix | Pattern], Opts)
    end.

found_by({ok, _} = Ok, [], _, _) -> Ok;
found_by({ok, Matcher}, Wrong, Ways, GroupCount) ->
    case exact(Ways, GroupCount) of
        {ok, {exact, Exact}} -> {ok, {spans, Matcher, Wrong, Exact}};
        {error, _} = Error -> Error
    end;
found_by({error, _}, _, Ways, GroupCount) -> exact(Ways, GroupCount).

exact(Ways, GroupCount) ->
    case arc_regexp_exact_ffi:compile(Ways, GroupCount) of
        {ok, Exact} -> {ok, {exact, Exact}};
        {error, _} = Error -> Error
    end.

%% Whether pcre may do otherwise than js, in doubt true. That takes a backreference, a group
%% in a lookbehind or a loop, or a loop over what can take nothing. Takes is whether the way
%% so far has to take something, None whether one before it in the same group may take
%% nothing, and Groups whether there are groups in this one
can_differ(Pattern) -> can_differ(Pattern, false, false, false, []).

can_differ(<<$\\, C, R/binary>>, Takes, None, Groups, Around) ->
    if
        C >= $1, C =< $9; C =:= $k -> true;
        C =:= $b; C =:= $B -> can_differ(R, Takes, None, Groups, Around);
        C =:= $x; C =:= $u; C =:= $c; C =:= $p; C =:= $P; C =:= $0 ->
            R1 = after_escape(R),
            can_differ(R1, Takes orelse takes(R) andalso takes(R1), None, Groups, Around);
        true -> can_differ(R, Takes orelse takes(R), None, Groups, Around)
    end;
can_differ(<<$[, R/binary>>, Takes, None, Groups, Around) ->
    R1 = after_class(R),
    can_differ(R1, Takes orelse takes(R1), None, Groups, Around);
can_differ(<<$|, R/binary>>, Takes, None, Groups, Around) ->
    can_differ(R, false, None orelse not Takes, Groups, Around);
can_differ(<<$(, R/binary>>, Takes, None, Groups, Around) ->
    {Kind, R1} = case R of
        <<"?:", Body/binary>> -> {ways, Body};
        <<"?", C, Body/binary>> when C =:= $=; C =:= $! -> {ahead, Body};
        <<"?<", C, Body/binary>> when C =:= $=; C =:= $! -> {behind, Body};
        <<"?<", Name/binary>> -> {group, element(2, take_group_name(Name))};
        <<"?", Modifiers/binary>> -> {ways, lists:last(binary:split(Modifiers, <<$:>>))};
        _ -> {group, R}
    end,
    can_differ(R1, false, false, false, [{Kind, Takes, None, Groups} | Around]);
can_differ(<<$), R/binary>>, Takes, None, Groups, [{Kind, Takes1, None1, Groups1} | Around]) ->
    Takes2 = Takes andalso not None andalso (Kind =:= ways orelse Kind =:= group),
    Groups2 = Groups orelse Kind =:= group,
    Differs = Groups andalso Kind =:= behind orelse case R of
        <<$?, _/binary>> -> not Takes2;
        <<C, _/binary>> when C =:= $*; C =:= $+; C =:= ${ -> Groups2 orelse not Takes2;
        _ -> false
    end,
    Differs orelse can_differ(R, Takes1 orelse Takes2 andalso takes(R), None1,
                              Groups1 orelse Groups2, Around);
can_differ(<<${, C, R/binary>>, Takes, None, Groups, Around)
  when C >= $0, C =< $9 ->
    can_differ(after_brace(R), Takes, None, Groups, Around);
can_differ(<<C, R/binary>>, Takes, None, Groups, Around)
  when Takes; C =:= $*; C =:= $+; C =:= $?; C =:= $^; C =:= $$ ->
    can_differ(R, Takes, None, Groups, Around);
can_differ(<<_, R/binary>>, _, None, Groups, Around) ->
    can_differ(R, takes(R), None, Groups, Around);
can_differ(<<>>, _, _, _, _) -> false.

%% whether a character has to be taken, by what comes after it or after its first byte
takes(<<C, _/binary>>) when C =:= $*; C =:= $?; C >= 16#80, C < 16#C0 -> false;
takes(<<"{0", _/binary>>) -> false;
takes(_) -> true.

after_escape(<<${, R/binary>>) -> after_brace(R);
after_escape(R) -> after_word(R).

after_word(<<C, R/binary>>)
  when C >= $0, C =< $9; C >= $a, C =< $z; C >= $A, C =< $Z -> after_word(R);
after_word(R) -> R.

after_brace(R) -> lists:last(binary:split(R, <<$}>>)).

after_class(<<$\\, _, R/binary>>) -> after_class(R);
after_class(<<$], R/binary>>) -> R;
after_class(<<_, R/binary>>) -> after_class(R);
after_class(<<>>) -> <<>>.

%% How a pattern without u or v can read a codepoint past U+FFFF:
%%   character   as one character, since it passes it by
%%   loops       the same unless a run begins halfway one, as it takes those only in
%%               loops that take both halves
%%   units       as two
%% For the first two no match can begin or end halfway a codepoint, so each match has to
%% take something. In doubt it is units
wide_reading(Pattern) ->
    try alternatives(Pattern, #reads{}) of
        {#reads{takes = true, wide = false}, <<>>} -> character;
        %% what can hold halfway a codepoint could make a loop end there
        {#reads{takes = true, inner = false, loop = Loop}, <<>>} when Loop =/= lazy -> loops;
        _ -> units
    catch
        throw:units -> units
    end.

%% a character that stands for itself
-define(IS_PLAIN(C), (C >= $a andalso C =< $z orelse C >= $A andalso C =< $Z
                      orelse C >= $0 andalso C =< $9 orelse C =:= $_ orelse C =:= $-
                      orelse C =:= $\s orelse C =:= $:)).

%% what some of a pattern reads, and the pattern after it. Before is the same of what
%% comes before it in this alternative
alternatives(<<C, R/binary>>, Before) when ?IS_PLAIN(C) ->
    after_plain(R, Before, Before#reads{takes = true, loop = none, through = false});
alternatives(Pattern, Before) ->
    case Pattern of
        <<$|, R/binary>> ->
            {More, R1} = alternatives(R, #reads{}),
            {either(Before, More), R1};
        <<$), _/binary>> -> {Before, Pattern};
        <<>> -> {Before, <<>>};
        <<"(?:", R/binary>> -> group(R, Before);
        <<"(?", C, R/binary>> when C =:= $=; C =:= $! -> look(R, Before);
        <<"(?<", C, R/binary>> when C =:= $=; C =:= $! -> look(R, Before);
        <<"(?<", R/binary>> -> group(element(2, take_group_name(R)), Before);
        <<"(?", _/binary>> -> throw(units);
        <<$(, R/binary>> -> group(R, Before);
        <<C, R/binary>> when C =:= $^; C =:= $$ -> alternatives(R, Before);
        <<$\\, $b, R/binary>> -> alternatives(R, Before);
        <<$\\, $B, R/binary>> -> alternatives(R, Before#reads{inner = true});
        <<$\\, $k, _/binary>> -> throw(units);
        <<$\\, C, R/binary>> when C >= $0, C =< $9 ->
            %% a group can have taken nothing
            {_, R1} = times(past_digits(R)),
            alternatives(R1, Before#reads{inner = true});
        <<$., R/binary>> -> character(wide, R, Before);
        <<"[^", R/binary>> ->
            case class(R, narrow) of
                {narrow, R1} -> character(wide, R1, Before);
                {wide, R1} -> character(narrow, R1, Before)
            end;
        <<$[, R/binary>> ->
            {Kind, R1} = class(R, narrow),
            character(Kind, R1, Before);
        _ ->
            {Kind, R} = character(Pattern),
            character(Kind, R, Before)
    end.

%% the same after a plain character, with what there is without it and with it once
after_plain(<<C, R/binary>>, _, With) when ?IS_PLAIN(C) -> after_plain(R, With, With);
after_plain(<<C, _/binary>> = R, Before, _) when C =:= $*; C =:= $+; C =:= $?; C =:= ${ ->
    character(narrow, R, Before);
after_plain(R, _, With) -> alternatives(R, With).

group(Pattern, Before) ->
    {Reads, R} = in_group(Pattern),
    case times(R) of
        {{_, Most, _}, _} when Most =/= one, Reads#reads.open, Reads#reads.loop =/= none ->
            throw(units);
        {{0, _, _}, R1} ->
            alternatives(R1, then(Before, Reads#reads{takes = false, through = true}));
        {_, R1} -> alternatives(R1, then(Before, Reads))
    end.

look(Pattern, Before) ->
    {#reads{wide = Wide}, R} = in_group(Pattern),
    {_, R1} = times(R),
    alternatives(R1, Before#reads{inner = true, wide = Wide orelse Before#reads.wide}).

in_group(Pattern) ->
    case alternatives(Pattern, #reads{}) of
        {Reads, <<$), R/binary>>} -> {Reads, R};
        _ -> throw(units)
    end.

character(Kind, Pattern, Before) ->
    {Times, R} = times(Pattern),
    alternatives(R, then(Before, case {Kind, Times} of
        {narrow, {0, _, _}} -> #reads{};
        {narrow, _} -> #reads{takes = true, through = false};
        {wide, {Least, many, Loop}} ->
            #reads{takes = Least =:= 1, open = true, loop = Loop, wide = true};
        _ -> throw(units)
    end)).

%% one after the other
then(#reads{loop = Loop}, #reads{open = true}) when Loop =/= none -> throw(units);
then(A, B) ->
    #reads{takes = A#reads.takes orelse B#reads.takes,
           open = A#reads.open orelse A#reads.through andalso B#reads.open,
           loop = case B#reads.through of
               true -> either_loop(A#reads.loop, B#reads.loop);
               false -> B#reads.loop
           end,
           through = A#reads.through andalso B#reads.through,
           wide = A#reads.wide orelse B#reads.wide,
           inner = A#reads.inner orelse B#reads.inner}.

either(A, B) ->
    #reads{takes = A#reads.takes andalso B#reads.takes,
           open = A#reads.open orelse B#reads.open,
           loop = either_loop(A#reads.loop, B#reads.loop),
           through = A#reads.through orelse B#reads.through,
           wide = A#reads.wide orelse B#reads.wide,
           inner = A#reads.inner orelse B#reads.inner}.

either_loop(none, Loop) -> Loop;
either_loop(Loop, none) -> Loop;
either_loop(greedy, greedy) -> greedy;
either_loop(_, _) -> lazy.

%% {{at least 0 or 1, one or many or counted, greedy or lazy}, the pattern after that}
times(<<$*, R/binary>>) -> times(0, many, R);
times(<<$+, R/binary>>) -> times(1, many, R);
times(<<$?, R/binary>>) -> times(0, one, R);
times(<<${, C, R/binary>>) when C >= $0, C =< $9 ->
    R1 = case past_digits(R) of
        <<$,, R2/binary>> -> past_digits(R2);
        R2 -> R2
    end,
    case R1 of
        <<$}, R3/binary>> when C =:= $0 -> times(0, counted, R3);
        <<$}, R3/binary>> -> times(1, counted, R3);
        _ -> throw(units)
    end;
times(Pattern) -> {{1, one, greedy}, Pattern}.

times(Least, Most, <<$?, R/binary>>) -> {{Least, Most, lazy}, R};
times(Least, Most, R) -> {{Least, Most, greedy}, R}.

past_digits(<<C, R/binary>>) when C >= $0, C =< $9 -> past_digits(R);
past_digits(R) -> R.

%% whether a class has all that is past U+D7FF or nothing of it
class(<<$], R/binary>>, Kind) -> {Kind, R};
class(<<C, R/binary>>, Kind) when C < 16#80, C =/= $\\ -> class(R, Kind);
class(<<$\\, C, R/binary>>, Kind) when C >= $0, C =< $9; C =:= $k -> class(R, Kind);
class(Pattern, Kind) ->
    case character(Pattern) of
        {wide, R} -> class(R, wide);
        {narrow, R} -> class(R, Kind)
    end.

%% the same of a character or an escape
character(<<$\\, C, R/binary>>) when C =:= $D; C =:= $W; C =:= $S -> {wide, R};
character(<<$\\, $c, _/binary>>) -> throw(units);
character(<<$\\, $x, A, B, R/binary>> = Pattern) ->
    case is_hex(A) andalso is_hex(B) of
        true -> {narrow, R};
        false -> {narrow, binary_part(Pattern, 2, byte_size(Pattern) - 2)}
    end;
character(<<$\\, $u, A, B, C, D, R/binary>> = Pattern) ->
    case is_hex(A) andalso is_hex(B) andalso is_hex(C) andalso is_hex(D) of
        true ->
            case list_to_integer([A, B, C, D], 16) < 16#D800 of
                true -> {narrow, R};
                false -> throw(units)
            end;
        false -> {narrow, binary_part(Pattern, 2, byte_size(Pattern) - 2)}
    end;
character(<<$\\, R/binary>>) when R =/= <<>> -> character(R);
character(<<C/utf8, R/binary>>) when C < 16#D800 -> {narrow, R};
character(_) -> throw(units).

%% a pattern with \u for each half of a surrogate pair, and for both of each codepoint
%% past U+FFFF when those are two characters
spelled_out(Pattern, Mode) -> spelled_out(Pattern, Mode, Pattern).

%% most have nothing like that
spelled_out(<<W:56, R/binary>>, Mode, Pattern) when ?FROM_ED(W) =:= 0 ->
    spelled_out(R, Mode, Pattern);
spelled_out(<<C, R/binary>>, Mode, Pattern) when C < 16#ED -> spelled_out(R, Mode, Pattern);
spelled_out(<<>>, _, Pattern) -> Pattern;
spelled_out(_, Mode, Pattern) -> spell_out(Pattern, Mode, <<>>).

spell_out(<<$\\, C/utf8, R/binary>>, none, Acc) when C >= 16#10000 ->
    %% it goes with the first half, which it does nothing to
    spell_out(<<C/utf8, R/binary>>, none, Acc);
spell_out(<<$\\, ?HALF(Hi, Lo), R/binary>>, none, Acc) when Hi >= 32 ->
    spell_out(<<?HALF(?HALF_OF(Hi, Lo)), R/binary>>, none, Acc);
spell_out(<<$\\, C, R/binary>>, Mode, Acc) -> spell_out(R, Mode, <<Acc/binary, $\\, C>>);
spell_out(<<C/utf8, R/binary>>, none, Acc) when C >= 16#10000 ->
    High = spelled(?HIGH_HALF(C), none),
    Low = spelled(?LOW_HALF(C), none),
    spell_out(R, none, <<Acc/binary, High/binary, Low/binary>>);
spell_out(<<?HALF(Hi, Lo), R/binary>>, Mode, Acc) when Hi >= 32 ->
    spell_out(R, Mode, <<Acc/binary, (spelled(?HALF_OF(Hi, Lo), Mode))/binary>>);
spell_out(<<C, R/binary>>, Mode, Acc) -> spell_out(R, Mode, <<Acc/binary, C>>);
spell_out(<<>>, _, Acc) -> Acc.

spelled(Half, none) -> <<"\\u", (integer_to_binary(Half, 16))/binary>>;
%% one without braces could make a pair with the next
spelled(Half, _) -> <<"\\u{", (integer_to_binary(Half, 16))/binary, $}>>.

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
    {Name, R2} = take_group_name(R),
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
tr(<<$\\, $u, ${, R/binary>>, InClass, MS, {Mode, _, _, _} = Env, Acc) when Mode =/= none ->
    case take_hex(R) of
        {V, N, <<$}, R2/binary>>} when N > 0, ?IS_HALF(V) ->
            emit_half(V, ?IN_CLASS(InClass), R2, MS, Env, Acc);
        {V, N, <<$}, R2/binary>>} when N > 0 ->
            tr(R2, after_atom(InClass), MS, Env, [hex_escape(V) | Acc]);
        _ ->
            tr(R, InClass, MS, Env, [<<"\\u{">> | Acc])
    end;
tr(<<$\\, $u, A, B, C, D, R/binary>> = In, InClass, MS, {Mode, _, _, _} = Env, Acc) ->
    case is_hex(A) andalso is_hex(B) andalso is_hex(C) andalso is_hex(D) of
        true ->
            case joined(list_to_integer([A, B, C, D], 16), R, Mode) of
                {V, R1} when ?IS_HALF(V) ->
                    emit_half(V, ?IN_CLASS(InClass), R1, MS, Env, Acc);
                {V, R1} -> tr(R1, after_atom(InClass), MS, Env, [hex_escape(V) | Acc])
            end;
        false ->
            <<_:2/binary, R1/binary>> = In,
            tr(R1, after_atom(InClass), MS, Env, [$u | Acc])
    end;
%% without u or v it is a letter like any other
tr(<<$\\, $u, R/binary>>, InClass, MS, Env, Acc) ->
    tr(R, after_atom(InClass), MS, Env, [$u | Acc]);
tr(<<$\\, P, ${, R/binary>>, InClass, MS, {Mode, _, _, Halves} = Env, Acc)
  when (P =:= $p orelse P =:= $P), Mode =/= none ->
    case take_prop(R) of
        {Payload, R2} ->
            case prop_translation(Payload, P =:= $P, ?IN_CLASS(InClass), Mode, Halves) of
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
tr(<<$\\, $w, R/binary>>, false, MS, {Mode, _, _, _} = Env, Acc) ->
    tr(R, false, MS, Env, [word_atom(Mode) | Acc]);
tr(<<$\\, $W, R/binary>>, false, MS, {Mode, _, _, _} = Env, Acc) ->
    tr(R, false, MS, Env, [nword_atom(Mode) | Acc]);
tr(<<$\\, $s, R/binary>>, IC, MS, Env, Acc) when ?IN_CLASS(IC) ->
    splice_in_class(?JSS_CHARS, R, MS, Env, Acc);
tr(<<$\\, $S, R/binary>>, IC, MS, {_, CI, _, _} = Env, Acc) when ?IN_CLASS(IC) ->
    splice_in_class(arc_regex_charset:emit_complement(arc_regex_charset:vspace(), CI), R, MS, Env, Acc);
tr(<<$\\, $w, R/binary>>, IC, MS, {Mode, _, _, _} = Env, Acc) when ?IN_CLASS(IC) ->
    splice_in_class(word_items(Mode), R, MS, Env, Acc);
tr(<<$\\, $W, R/binary>>, IC, MS, {Mode, CI, _, _} = Env, Acc) when ?IN_CLASS(IC) ->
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
tr(<<$\\, B, R/binary>>, false, MS, {none, _, _, _} = Env, Acc) when B =:= $b; B =:= $B ->
    tr(R, false, MS, Env, [<<$\\, B>> | Acc]);
tr(<<$\\, $b, R/binary>>, false, MS, {Mode, _, _, _} = Env, Acc) ->
    W = word_atom(Mode),
    Src = ["(?:(?<=", W, ")(?!", W, ")|(?<!", W, ")(?=", W, "))"],
    tr(R, false, MS, Env, [Src | Acc]);
tr(<<$\\, $B, R/binary>>, false, MS, {Mode, _, _, _} = Env, Acc) ->
    W = word_atom(Mode),
    Src = ["(?:(?<=", W, ")(?=", W, ")|(?<!", W, ")(?!", W, "))"],
    tr(R, false, MS, Env, [Src | Acc]);
tr(<<$\\, $k, $<, R/binary>>, false, MS, {_, _, {_, [_ | _] = ByName}, _} = Env, Acc) ->
    {Name, R2} = take_group_name(R),
    {_, Idxs} = lists:keyfind(Name, 1, ByName),
    %% at most one of them has a capture, and the others match nothing
    Refs = case [backreference(Idx) || Idx <- Idxs] of
        [Ref] -> Ref;
        Several -> ["(?:", Several, ")"]
    end,
    tr(R2, false, MS, Env, [Refs | Acc]);
tr(<<$\\, D, Digits/binary>> = In, false, MS, {Mode, _, {GroupCount, _}, _} = Env, Acc)
  when D >= $1, D =< $9 ->
    R = past_digits(Digits),
    Size = byte_size(In) - byte_size(R) - 1,
    case binary_to_integer(binary_part(In, 1, Size)) of
        N when N =< GroupCount; Mode =/= none ->
            tr(R, false, MS, Env, [backreference(N) | Acc]);
        _ -> tr_old_escape(In, false, MS, Env, Acc)
    end;
tr(<<$\\, _, _/binary>> = In, InClass, MS, {none, _, _, _} = Env, Acc) ->
    tr_old_escape(In, InClass, MS, Env, Acc);
tr(<<$\\, $v, R/binary>>, InClass, MS, Env, Acc) ->
    tr(R, after_atom(InClass), MS, Env, [hex_escape($\v) | Acc]);
tr(<<$\\, C, R/binary>>, InClass, MS, Env, Acc) ->
    tr(R, after_atom(InClass), MS, Env, [<<$\\, C>> | Acc]);
tr(<<$[, R/binary>>, false, MS, {v, CI, _, Halves} = Env, Acc) ->
    case arc_regex_vclass:parse(R, CI) of
        {ok, Ranges0, Strings, R2} ->
            Ranges = case CI of
                         true -> arc_regex_charset:vclose(Ranges0);
                         false -> Ranges0
                     end,
            Class = arc_regex_charset:emit_vclass(Ranges, Strings, Halves),
            tr(R2, false, MS, Env, [Class | Acc]);
        error ->
            open_class(R, MS, Env, Acc)
    end;
tr(<<$[, R/binary>>, false, MS, Env, Acc) ->
    open_class(R, MS, Env, Acc);
tr(<<$], R/binary>>, IC, MS, Env, Acc) when ?IN_CLASS(IC) ->
    tr(R, false, MS, Env, [$] | Acc]);
%% pcre has names for classes that begin with one, as in [[:alpha:]]
tr(<<$[, R/binary>>, _, MS, Env, Acc) ->
    tr(R, atom, MS, Env, [<<"\\[">> | Acc]);
%% group names live in Names, pcre only sees the index
tr(<<$(, $?, $<, C, _/binary>> = In, false, [Cur | _] = MS, Env, Acc)
  when C =/= $=, C =/= $! ->
    <<_:3/binary, R/binary>> = In,
    {_Name, R2} = take_group_name(R),
    tr(R2, false, [Cur | MS], Env, [$( | Acc]);
tr(<<$(, R/binary>>, false, [Cur | _] = MS, {Mode, _, _, _} = Env, Acc) ->
    case take_modifiers(R, Mode, Cur) of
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
%% pcre takes {,2} and { 1, 2 } for loops
tr(<<${, R/binary>>, false, MS, Env, Acc) ->
    case is_times(R) of
        true -> tr(R, false, MS, Env, [${ | Acc]);
        false -> tr(R, false, MS, Env, [<<"\\{">> | Acc])
    end;
tr(In, InClass, MS, Env, Acc) ->
    case plain_len(In, 0) of
        0 ->
            <<C, R/binary>> = In,
            tr(R, after_atom(InClass), MS, Env, [C | Acc]);
        N ->
            <<Run:N/binary, R/binary>> = In,
            tr(R, after_atom(InClass), MS, Env, [Run | Acc])
    end.

is_times(<<D, R/binary>>) when D >= $0, D =< $9 ->
    case past_digits(R) of
        <<$}, _/binary>> -> true;
        <<$,, R1/binary>> -> binary:first(<<(past_digits(R1))/binary, 0>>) =:= $};
        _ -> false
    end;
is_times(_) -> false.

backreference(N) -> ["\\g{", integer_to_list(N), "}"].

tr_old_escape(<<$\\, C, R/binary>> = In, InClass, MS, Env, Acc) ->
    case old_escape(In, ?IN_CLASS(InClass)) of
        {V, R1} -> tr(R1, after_atom(InClass), MS, Env, [hex_escape(V) | Acc]);
        none -> tr(R, after_atom(InClass), MS, Env, [<<$\\, C>> | Acc])
    end.

%% the character that an escape stands for without u or v, where a letter with no meaning
%% is itself, and what comes after it. It is none if pcre reads the escape as js does
old_escape(<<"\\c", C, R/binary>>, InClass)
  when C >= $a, C =< $z; C >= $A, C =< $Z;
       InClass, C >= $0, C =< $9; InClass, C =:= $_ ->
    {C band 31, R};
%% that is a backslash with a c after it
old_escape(<<$\\, $c, _/binary>> = In, _) -> {$\\, binary_part(In, 1, byte_size(In) - 1)};
old_escape(<<"\\x", A, B, R/binary>> = In, _) ->
    case is_hex(A) andalso is_hex(B) of
        true -> {list_to_integer([A, B], 16), R};
        false -> {$x, binary_part(In, 2, byte_size(In) - 2)}
    end;
old_escape(<<$\\, A, B, C, R/binary>>, _)
  when A >= $0, A =< $3, B >= $0, B =< $7, C >= $0, C =< $7 ->
    {(A - $0) * 64 + (B - $0) * 8 + C - $0, R};
old_escape(<<$\\, A, B, R/binary>>, _) when A >= $0, A =< $7, B >= $0, B =< $7 ->
    {(A - $0) * 8 + B - $0, R};
old_escape(<<$\\, A, R/binary>>, _) when A >= $0, A =< $7 -> {A - $0, R};
old_escape(<<$\\, $v, R/binary>>, _) -> {$\v, R};
old_escape(<<$\\, $B, R/binary>>, true) -> {$B, R};
old_escape(<<$\\, C, _/binary>>, _)
  when C =:= $b; C =:= $B; C =:= $d; C =:= $D; C =:= $f; C =:= $n; C =:= $r; C =:= $s;
       C =:= $S; C =:= $t; C =:= $w; C =:= $W ->
    none;
old_escape(<<$\\, C, R/binary>>, _)
  when C >= $a, C =< $z; C >= $A, C =< $Z; C =:= $8; C =:= $9 ->
    {C, R};
old_escape(_, _) -> none.

%% bytes with no clause of their own in tr
plain_len(<<C, R/binary>>, N)
  when C =/= $\\, C =/= $[, C =/= $], C =/= $(, C =/= $), C =/= $.,
       C =/= $^, C =/= $$, C =/= $-, C =/= ${ ->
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

%% the first character of the range is the last of what there is
translate_range_hi(L, MS, {Mode, _, _, Halves} = Env, [Last | _] = Acc) ->
    case range_end(L, Mode) of
        {Hi, R} -> tr(R, true, MS, Env, [rest_of_range(Last, Hi, Halves) | Acc]);
        none -> range_hi_verbatim(L, MS, Env, Acc)
    end.

%% the codepoint that a range ends with, if that is written as an escape with a u or is
%% past the halves of surrogate pairs
range_end(<<$\\, $u, ${, _/binary>> = In, none) -> {$u, binary_part(In, 2, byte_size(In) - 2)};
range_end(<<$\\, $u, R/binary>>, Mode) ->
    case parse_uescape(R) of
        {ok, V, R1} when binary_part(R, 0, 1) =/= <<"{">> -> joined(V, R1, Mode);
        {ok, V, R1} -> {V, R1};
        none -> {$u, R}
    end;
range_end(<<$\\, C/utf8, R/binary>>, _) when C >= 16#E000 -> {C, R};
range_end(<<$\\, _, _/binary>> = In, none) -> old_escape(In, true);
range_end(<<C/utf8, R/binary>>, _) when C >= 16#E000 -> {C, R};
range_end(_, _) -> none.

rest_of_range(_, Hi, _) when Hi < 16#D800 -> [$- | hex_escape(Hi)];
rest_of_range(Last, Hi, Halves) ->
    Lo = last_codepoint(Last),
    case arc_regex_charset:readable([{Lo, Hi}], Halves) of
        [{Lo, To} | Ranges] ->
            [$-, hex_escape(To) | arc_regex_charset:vrender_ranges(Ranges)];
        %% it begins with a codepoint that stands for a half
        _ -> [$- | hex_escape(Hi)]
    end.

%% of some of a class. Where it isn't written as a codepoint, it is one before U+D800
last_codepoint(Chunk) ->
    case iolist_to_binary([Chunk]) of
        <<"\\x{", R/binary>> -> element(1, take_hex(R));
        Text -> lists:last([C || <<C/utf8>> <= Text])
    end.

range_hi_verbatim(<<$\\, $v, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [[$- | hex_escape($\v)] | Acc]);
range_hi_verbatim(<<$\\, $x, A, B, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, $\\, $x, A, B>> | Acc]);
range_hi_verbatim(<<$\\, $c, C, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, $\\, $c, C>> | Acc]);
range_hi_verbatim(<<$\\, C/utf8, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, $\\, C/utf8>> | Acc]);
range_hi_verbatim(<<$[, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<"-\\[">> | Acc]);
range_hi_verbatim(<<C/utf8, R/binary>>, MS, Env, Acc) ->
    tr(R, true, MS, Env, [<<$-, C/utf8>> | Acc]).

take_modifiers(<<$?, Rest/binary>>, Mode, Cur) ->
    {Add, R1} = take_ims(Rest, []),
    %% without u or v no letter past ascii has k or s for its other case
    Added = [$? | [$r || Mode =:= none, lists:member($i, Add)]] ++ Add,
    case R1 of
        <<$:, R2/binary>> -> {ok, Added ++ ":", apply_ims(Cur, Add, []), R2};
        <<$-, R1b/binary>> ->
            case take_ims(R1b, []) of
                {Rem, <<$:, R2/binary>>} ->
                    {ok, Added ++ [$- | Rem] ++ ":", apply_ims(Cur, Add, Rem), R2};
                _ -> none
            end;
        _ -> none
    end;
take_modifiers(_Rest, _Mode, _Cur) -> none.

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

prop_translation(Payload, Negated, InClass, Mode, Halves) ->
    case binary:split(Payload, <<"=">>) of
        [Name, Value] ->
            arc_regex_props_ffi:translate_pair(Name, Value, Negated, InClass, Halves);
        [Name] ->
            arc_regex_props_ffi:translate_lone(Name, Negated, InClass, Mode =:= v, Halves)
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

%% half of a surrogate pair by itself
emit_half(V, true, R, MS, Env, Acc) ->
    {Items, R1} = half_items(V, R, Env),
    tr(R1, true, MS, Env, [Items | Acc]);
emit_half(V, false, R, MS, {_, _, _, stand_ins} = Env, Acc) ->
    tr(R, false, MS, Env, [hex_escape(?STAND_IN(V)) | Acc]);
emit_half(_, false, R, MS, {_, _, _, absent} = Env, Acc) ->
    tr(R, false, MS, Env, ["(?!)" | Acc]).

%% one in a class, with the rest of a range that it begins
half_items(V, <<$-, C, _/binary>> = R, {Mode, _, _, Halves}) when C =/= $] ->
    <<_, R1/binary>> = R,
    case range_end(R1, Mode) of
        {Hi, R2} -> {arc_regex_charset:class_body([{V, Hi}], Halves), R2};
        none -> {[arc_regex_charset:class_body([{V, V}], Halves), "\\-"], R1}
    end;
half_items(V, R, {_, _, _, Halves}) ->
    {arc_regex_charset:class_body([{V, V}], Halves), R}.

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

%% with u or v the two escapes of a surrogate pair are one codepoint
joined(V, R, Mode) when ?IS_HIGH_HALF(V), Mode =/= none ->
    case pair_trail(R) of
        {ok, Low, R1} -> {?WHOLE(V, Low), R1};
        none -> {V, R}
    end;
joined(V, R, _) -> {V, R}.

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
        give_up -> run(Program, GroupCount, String, Offset, Sticky, Checked);
        Found -> Found
    end.

%% the same, or give_up when it is pcre's to find. Offset is where a character begins,
%% or past the end
find_short(never, _, _, _, _) -> no_match;
find_short(_, _, String, Offset, _) when is_binary(String), Offset > byte_size(String) -> no_match;
find_short({_, none, _, _}, _, _, _, _) -> give_up;
find_short({_, Short, _, _}, GroupCount, String, Offset, Sticky) ->
    arc_regexp_short_ffi:run(Short, String, Offset, Sticky, GroupCount).

%% as arc_regexp_short_ffi:all gives them, or give_up
find_few({_, Short, _, _}, GroupCount, String, From, AtMost) ->
    arc_regexp_short_ffi:all(Short, String, From, GroupCount, AtMost).

%% every match from a byte offset on, the last first, as {done, Found}. A text can have
%% millions, so after Batch of them it is {part, Found, Next}, where Next() finds more
find_all(never, _, _, _, _, _, _) -> {done, []};
find_all(_, _, String, From, _, _, _) when is_binary(String), From > byte_size(String) ->
    {done, []};
find_all({_, Short, _, _} = Program, GroupCount, String, From, Sticky, Checked, Batch) ->
    Near = Short =/= none andalso not Sticky
        andalso arc_regexp_short_ffi:all(Short, String, From, GroupCount, Batch),
    case Near of
        {done, Found} when length(Found) < Batch -> Near;
        _ ->
            Task = {Program, GroupCount, String, Sticky, Checked},
            Found = case Near of
                false -> some(Task, From, Batch);
                {done, Batched} -> Batched;
                _ -> went(Near, Task, Batch, [], ?PATIENCE)
            end,
            and_more(Found, Task, Batch)
    end.

and_more(Found, _, Batch) when length(Found) < Batch -> {done, Found};
and_more([{match, Whole, _} | _] = Found, Task, Batch) ->
    {part, Found, fun() -> and_more(after_match(Whole, Task, Batch), Task, Batch) end}.

after_match(Whole, {_, _, String, _, _} = Task, AtMost) ->
    case past(Whole, String) of
        At when is_binary(String), At > byte_size(String) -> [];
        At -> some(Task, At, AtMost)
    end.

some({{_, Short, _, _}, _, _, Sticky, _} = Task, From, AtMost) ->
    if Sticky -> one_by_one(Task, From, AtMost, []);
       Short =:= none -> far(Task, From, AtMost, [], 0);
       true -> near(Task, From, AtMost, [], ?PATIENCE)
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
near({{_, Short, _, _}, GroupCount, String, _, _} = Task, From, AtMost, Found, Patience) ->
    Went = arc_regexp_short_ffi:all(Short, String, From, GroupCount, AtMost),
    went(Went, Task, AtMost, Found, Patience).

went({done, More}, _, _, Found, _) -> More ++ Found;
went({stopped, Why, At, Left, More}, {_, _, String, _, _} = Task, AtMost, Found, Patience) ->
    Patience1 = if Why =:= far; AtMost - Left >= 4 -> Patience; true -> Patience - 1 end,
    %% it can stop in the middle of a character that it passes over
    At1 = arc_bytes_ffi:next_char_boundary(String, At - 1),
    far(Task, At1, Left, More ++ Found, Patience1).

far({Program, GroupCount, String, Sticky, Checked} = Task, From, Left, Found, Patience) ->
    case run(Program, GroupCount, String, From, Sticky, Checked) of
        {match, {Start, _} = Whole, _} = Match when Left > 1 ->
            case past(Whole, String) of
                At when is_binary(String), At > byte_size(String) -> [Match | Found];
                At when Patience > 0, Start - From < ?NEAR ->
                    near(Task, At, Left - 1, [Match | Found], Patience);
                At -> far(Task, At, Left - 1, [Match | Found], Patience)
            end;
        {match, _, _} = Match -> [Match | Found];
        no_match -> Found
    end.

past({Start, 0}, String) -> arc_bytes_ffi:next_char_boundary(String, Start);
past({Start, Length}, _) -> Start + Length.

run({{exact, Exact}, _, _, _}, _, String, Offset, Sticky, _) ->
    arc_regexp_exact_ffi:find(Exact, String, Offset, Sticky);
run({{spans, MP, Wrong, Exact}, _, CanSkipCheck, _}, GroupCount, String, Offset, Sticky,
    Checked) ->
    case with_pcre(MP, CanSkipCheck, GroupCount, String, Offset, Sticky, Checked) of
        {match, {Start, _}, Groups} = Found ->
            case has_any(Wrong, 1, Groups) of
                true -> arc_regexp_exact_ffi:match_at(Exact, String, Start, Found);
                false -> Found
            end;
        no_match -> no_match
    end;
run({MP, _, CanSkipCheck, _}, GroupCount, String, Offset, Sticky, Checked) ->
    with_pcre(MP, CanSkipCheck, GroupCount, String, Offset, Sticky, Checked).

%% whether any of the groups that are listed, in order, has a capture
has_any([N | _], N, [{Start, _} | _]) when Start >= 0 -> true;
has_any([N | Listed], N, [_ | Groups]) -> has_any(Listed, N + 1, Groups);
has_any([_ | _] = Listed, N, [_ | Groups]) -> has_any(Listed, N + 1, Groups);
has_any(_, _, _) -> false.

with_pcre(MP, CanSkipCheck, GroupCount, String, Offset, Sticky, Checked) ->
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

is_well_formed(Text) -> is_binary(unicode:characters_to_binary(Text)).

pad_captures(Caps, N) when length(Caps) >= N -> Caps;
pad_captures(Caps, N) -> Caps ++ lists:duplicate(N - length(Caps), {-1, 0}).

take_group_name(Bin) ->
    case binary:split(Bin, <<">">>) of
        [Name, R] -> {unescaped(Name), R};
        [Name] -> {unescaped(Name), <<>>}
    end.

unescaped(Name) ->
    case binary:match(Name, <<$\\>>) of
        nomatch -> Name;
        _ -> arc_rt_wtf8_ffi:from_units(codepoints(Name))
    end.

codepoints(<<"\\u", R/binary>>) ->
    {ok, C, R1} = parse_uescape(R),
    [C | codepoints(R1)];
codepoints(<<C/utf8, R/binary>>) -> [C | codepoints(R)];
codepoints(<<>>) -> [].
