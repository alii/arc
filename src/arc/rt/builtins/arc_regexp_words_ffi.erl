%% Long lists of words in a pattern, grouped by how they begin. pcre tries the ways of a|b|c
%% one after the other, so a list of 2,000 names takes that many steps at each place. Ways
%% that begin with different characters can't both match there, so these can change places:
%%   new|throw|try|null    n(?:ew|ull)|t(?:hrow|ry)
%% Those with the same one stay in order, as one can be the beginning of another
-module(arc_regexp_words_ffi).
-export([grouped/2]).
-include("../arc_rt_wtf8.hrl").

%% fewer ways than this are left as they are, in the pattern and in each of the groups
-define(MANY, 16).
%% pcre takes groups in groups up to a limit
-define(DEEPEST, 30).
-define(IS_HEX(C), (C >= $0 andalso C =< $9 orelse C >= $a andalso C =< $f
                    orelse C >= $A andalso C =< $F)).

%% A js pattern without the v flag that takes the same as Pattern, with the same groups.
%% AnyCase is whether it has the i flag
grouped(Pattern, AnyCase) ->
    case binary:matches(Pattern, <<$|>>) of
        Bars when length(Bars) >= ?MANY - 1 ->
            try iolist_to_binary(at_way(Pattern, AnyCase))
            catch throw:modifiers -> Pattern
            end;
        _ -> Pattern
    end.

%% B begins with a way
at_way(B, AnyCase) ->
    {Words, Bar, Rest} = words(B, []),
    Count = length(Words),
    Ways = if Count >= ?MANY -> ways(Words, AnyCase, 1); true -> Words end,
    case length(Ways) * 4 =< Count * 3 of
        true when Count > 0 -> [lists:join($|, Ways), Bar | in_way(Rest, AnyCase)];
        _ ->
            Same = byte_size(B) - byte_size(Rest),
            [binary_part(B, 0, Same) | in_way(Rest, AnyCase)]
    end.

%% what comes up to the next way, and after it
in_way(B, AnyCase) ->
    Size = to_way(B, 0),
    case B of
        <<Before:Size/binary, $|, R/binary>> -> [Before, $| | at_way(R, AnyCase)];
        <<Before:Size/binary, "(?<", C, R/binary>> when C =:= $=; C =:= $! ->
            %% one that is as long as its ways are is what pcre does best
            Inside = byte_size(R) - byte_size(after_group(R)),
            <<Look:Inside/binary, R1/binary>> = R,
            [Before, "(?<", C, Look | in_way(R1, AnyCase)];
        <<Before:Size/binary, "(?<", R/binary>> ->
            [Name, R1] = binary:split(R, <<">">>),
            [Before, "(?<", Name, $> | at_way(R1, AnyCase)];
        <<Before:Size/binary, "(?", C, R/binary>> when C =:= $:; C =:= $=; C =:= $! ->
            [Before, "(?", C | at_way(R, AnyCase)];
        <<_:Size/binary, "(?", _/binary>> -> throw(modifiers);
        <<Before:Size/binary, $(, R/binary>> -> [Before, $( | at_way(R, AnyCase)];
        _ -> [B]
    end.

to_way(B, At) ->
    case B of
        <<_:At/binary, $\\, _, _/binary>> -> to_way(B, At + 2);
        <<_:At/binary, $[, R/binary>> -> to_way(B, byte_size(B) - byte_size(after_class(R)));
        <<_:At/binary, C, _/binary>> when C =/= $|, C =/= $( -> to_way(B, At + 1);
        _ -> At
    end.

after_class(<<$\\, _, R/binary>>) -> after_class(R);
after_class(<<$], R/binary>>) -> R;
after_class(<<_, R/binary>>) -> after_class(R);
after_class(<<>>) -> <<>>.

after_group(<<$\\, _, R/binary>>) -> after_group(R);
after_group(<<$[, R/binary>>) -> after_group(after_class(R));
after_group(<<$(, R/binary>>) -> after_group(after_group(R));
after_group(<<$), R/binary>>) -> R;
after_group(<<_, R/binary>>) -> after_group(R);
after_group(<<>>) -> <<>>.

%% the ways from B on that have no group, and what is after them, with the | before that if
%% it is one more way
words(B, Words) ->
    case way_size(B, 0) of
        none -> {lists:reverse(Words), [$| || Words =/= []], B};
        Size ->
            case B of
                <<Word:Size/binary, $|, R/binary>> -> words(R, [Word | Words]);
                <<Word:Size/binary, R/binary>> -> {lists:reverse(Words, [Word]), [], R}
            end
    end.

way_size(<<$\\, _, R/binary>>, Size) -> way_size(R, Size + 2);
way_size(<<$[, R/binary>>, Size) ->
    R1 = after_class(R),
    way_size(R1, Size + 1 + byte_size(R) - byte_size(R1));
way_size(<<$(, _/binary>>, _) -> none;
way_size(<<C, R/binary>>, Size) when C =/= $|, C =/= $) -> way_size(R, Size + 1);
way_size(_, Size) -> Size.

%% the ways that take what Words do, in an order that gives the same
ways(Words, _, ?DEEPEST) -> Words;
ways([Word | Words], AnyCase, Depth) ->
    case first(Word, AnyCase) of
        none -> [Word | ways(Words, AnyCase, Depth)];
        {C, _} when is_integer(C) -> by_first([Word | Words], AnyCase, [], #{}, Depth);
        {Edge, R} -> with_edge(Words, Edge, AnyCase, [R], Depth)
    end;
ways([], _, _) -> [].

%% Same has what comes after the same \b or \B in the words up to here
with_edge([Word | Words] = All, Edge, AnyCase, Same, Depth) ->
    case first(Word, AnyCase) of
        {Edge, R} -> with_edge(Words, Edge, AnyCase, [R | Same], Depth);
        _ -> [together(Edge, Same, AnyCase, Depth) | ways(All, AnyCase, Depth)]
    end;
with_edge([], Edge, AnyCase, Same, Depth) -> [together(Edge, Same, AnyCase, Depth)].

%% Order has what the words up to here begin with, the last one first, and ByFirst what comes
%% after it in each
by_first([Word | Words], AnyCase, Order, ByFirst, Depth) ->
    case first(Word, AnyCase) of
        {C, R} when is_map_key(C, ByFirst) ->
            #{C := Same} = ByFirst,
            by_first(Words, AnyCase, Order, ByFirst#{C := [R | Same]}, Depth);
        {C, R} when is_integer(C) ->
            by_first(Words, AnyCase, [C | Order], ByFirst#{C => [R]}, Depth);
        _ -> in_order(Order, ByFirst, AnyCase, Depth, ways([Word | Words], AnyCase, Depth))
    end;
by_first([], AnyCase, Order, ByFirst, Depth) -> in_order(Order, ByFirst, AnyCase, Depth, []).

in_order(Order, ByFirst, AnyCase, Depth, After) ->
    lists:foldl(fun(C, Ways) -> [together(C, map_get(C, ByFirst), AnyCase, Depth) | Ways] end,
                After, Order).

%% one way for some that begin with the same, of which Rests has the rest, the last one first
together(First, [Rest], _, _) -> [source(First) | Rest];
together(First, Rests, AnyCase, Depth) ->
    Words = lists:reverse(Rests),
    case if length(Words) < ?MANY -> Words; true -> ways(Words, AnyCase, Depth + 1) end of
        [Way] -> [source(First) | Way];
        Ways -> [source(First), "(?:", lists:join($|, Ways), $)]
    end.

%% the character that a way has to begin with, and the rest. It can be a \b or \B too, as
%% there is one way to match them as well, but they can match where others do
first(Word, AnyCase) ->
    case item(Word) of
        {_, <<Q, _/binary>>} when Q =:= $*; Q =:= $+; Q =:= $?; Q =:= ${ -> none;
        {C, R} when AnyCase, C >= $A, C =< $Z -> {C + 32, R};
        {C, _} when AnyCase, is_integer(C), C >= 128 -> none;
        Item -> Item
    end.

-define(IS_SPECIAL(C), (C =:= $^ orelse C =:= $$ orelse C =:= $\\ orelse C =:= $.
                        orelse C =:= $* orelse C =:= $+ orelse C =:= $? orelse C =:= $(
                        orelse C =:= $) orelse C =:= $[ orelse C =:= $] orelse C =:= ${
                        orelse C =:= $} orelse C =:= $|)).

item(<<C, R/binary>>) when C < 128, not ?IS_SPECIAL(C) -> {C, R};
item(<<$\\, C, R/binary>>) when C =:= $b -> {edge, R};
item(<<$\\, C, R/binary>>) when C =:= $B -> {no_edge, R};
item(<<$\\, R/binary>>) -> escaped(R);
item(<<C/utf8, R/binary>>) when C >= 128 -> {C, R};
item(_) -> none.

escaped(<<$n, R/binary>>) -> {$\n, R};
escaped(<<$r, R/binary>>) -> {$\r, R};
escaped(<<$t, R/binary>>) -> {$\t, R};
escaped(<<$x, A, B, R/binary>>) when ?IS_HEX(A), ?IS_HEX(B) ->
    {binary_to_integer(<<A, B>>, 16), R};
escaped(<<$u, H:4/binary, R/binary>>) ->
    case codepoint(H) of
        Half when Half >= 16#D800, Half < 16#E000 -> both_halves(Half, R);
        none -> none;
        C -> {C, R}
    end;
escaped(<<C, R/binary>>)
  when C < $0; C > $9, C < $A; C > $Z, C < $a, C =/= $_; C > $z, C < 128 -> {C, R};
escaped(_) -> none.

both_halves(Hi, <<"\\u", L:4/binary, R/binary>>) when Hi < 16#DC00 ->
    case codepoint(L) of
        Lo when Lo >= 16#DC00, Lo < 16#E000 -> {?WHOLE(Hi, Lo), R};
        _ -> none
    end;
both_halves(_, _) -> none.

codepoint(<<A, B, C, D>> = Hex) when ?IS_HEX(A), ?IS_HEX(B), ?IS_HEX(C), ?IS_HEX(D) ->
    binary_to_integer(Hex, 16);
codepoint(_) -> none.

source(C) when ?IS_SPECIAL(C) -> [$\\, C];
source(C) when C < 128 -> C;
source(C) when C < 16#10000 -> <<C/utf8>>;
source(edge) -> "\\b";
source(no_edge) -> "\\B";
source(C) -> io_lib:format("\\u~4.16.0B\\u~4.16.0B", [?HIGH_HALF(C), ?LOW_HALF(C)]).
