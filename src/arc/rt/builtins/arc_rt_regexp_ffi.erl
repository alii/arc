%% what regexp.gleam does once or more for every match
-module(arc_rt_regexp_ffi).
-export([test/3, exec/3, string_method/5, replaced_by/5, plain/3, run/6, find_plain/5, find/4,
         offset/2, exec_answer/4, next_match/3, all_matches/3]).
-export([exec_result/5, captures/2, captures/3, by_name/2]).
-export([replace_spans/4, fill_spans/4, spliced/5]).
-export([replace_part/6, fill_part/6, with_rest/4, pack/2, unpack/2]).
-export([reading/2, program_from/3, for_halves/1, in_original/4, all_in_original/4]).
-export([escaped_source/1]).
-compile({inline, [joined/5, filled/5, replacer/1, plain_cell/3, first/3, began/3, statics/3,
                   offset/2, text/1, index_at/2, slice/3, past_empty/3, go_on/4, ahead/4,
                   advanced/8]}).

-include("../arc_rt_layout.hrl").
-include("../arc_rt_arena.hrl").
-include("../arc_rt_wtf8.hrl").

-define(REGEXP, 'arc@rt@builtins@regexp').
-define(REGEXP_SYMBOL, 'arc@rt@builtins@regexp_symbol').
%% how many matches a loop over them looks ahead
-define(AHEAD, 8).
%% of a split
-define(NO_LIMIT, 16#FFFFFFFF).
%% under limits.max_string_bytes
-define(MAX_ANSWER, 16#8000000).

%% The first three are for the interpreter, and give {value, agent}, or not_plain when
%% the call could run code or throw, which it then has to prepare for

test(St, Regexp, S) ->
    case plain_cell(itself_and_prototype, St, arena_get(Regexp, element(?AGENT_CELLS, St))) of
        {plain, Compiled, LastIndex} -> run(test, St, Regexp, Compiled, LastIndex, S);
        _ -> not_plain
    end.

exec(St, Regexp, S) ->
    case plain_cell(itself, St, arena_get(Regexp, element(?AGENT_CELLS, St))) of
        {plain, Compiled, LastIndex} -> run(exec, St, Regexp, Compiled, LastIndex, S);
        _ -> not_plain
    end.

%% a method of the string S that is given a regexp first
string_method(Method, St, S, Regexp, More) ->
    case plain_cell(itself_and_symbols, St, arena_get(Regexp, element(?AGENT_CELLS, St))) of
        {plain, Compiled, LastIndex} ->
            string_method(Method, St, S, Regexp, Compiled, LastIndex, More);
        _ -> not_plain
    end.

string_method(string_prototype_match, St, S, Regexp, Compiled, LastIndex, _) ->
    ?REGEXP_SYMBOL:match_plain(St, Regexp, Compiled, LastIndex, S);
string_method(string_prototype_search, St, S, Regexp, Compiled, LastIndex, _) ->
    run(search, St, Regexp, Compiled, LastIndex, S);
string_method(Method, St, S, Regexp, ?COMPILED_REGEXP(_, _, _, Global, _, _) = Compiled, LastIndex,
              [With | _])
  when ?IS_STR(With),
       Method =:= string_prototype_replace
         orelse Method =:= string_prototype_replace_all andalso Global ->
    Size = byte_size(text(S)) + 1,
    %% $' puts in up to all of S at every match
    case Size * Size * (byte_size(text(With)) + 1) =< ?MAX_ANSWER of
        true -> ?REGEXP_SYMBOL:replace_plain(St, Regexp, Compiled, LastIndex, S, replacer(text(With)));
        false -> not_plain
    end;
string_method(string_prototype_split, St, S, _, Compiled, _, More) ->
    Limit = case More of
        [N | _] when is_integer(N), N >= 0, N < ?NO_LIMIT -> N;
        [V | _] when V =/= undefined -> none;
        _ -> ?NO_LIMIT
    end,
    case is_integer(Limit) andalso makes_regexps(St) of
        true -> ?REGEXP_SYMBOL:split_known(St, Compiled, S, Limit);
        false -> not_plain
    end;
string_method(string_prototype_match_all, St, S, Regexp,
              ?COMPILED_REGEXP(_, _, _, true, _, _) = Compiled, LastIndex, _) ->
    case makes_regexps(St) of
        true -> ?REGEXP_SYMBOL:match_all_known(St, Regexp, Compiled, LastIndex, S);
        false -> not_plain
    end;
string_method(_, _, _, _, _, _, _) -> not_plain.

%% replace or replaceAll with the function Fn, for a caller that is prepared for code to run
replaced_by(Method, St, S, Regexp, Fn) ->
    case plain_cell(itself_and_symbols, St, arena_get(Regexp, element(?AGENT_CELLS, St))) of
        {plain, ?COMPILED_REGEXP(_, _, _, Global, _, _) = Compiled, LastIndex}
          when Global; Method =:= string_prototype_replace ->
            case 'arc@rt@call':try_prepare_call(St, Fn, undefined) of
                {?SOME, Call} ->
                    ?REGEXP_SYMBOL:replace_plain(St, Regexp, Compiled, LastIndex, S,
                                                 {function, Call});
                ?NONE -> not_plain
            end;
        _ -> not_plain
    end.

%% whether what a method of a plain regexp has work on a copy is a plain one too
makes_regexps(St) ->
    arc_rt_species_ffi:species_intact(St, element(?REALM_REGEXP, element(?AGENT_REALM, St))).

%% replace.gleam's, for a text
replacer(With) ->
    case arc_rt_utf8_ffi:has_byte(With, $$) of
        true -> {template, With};
        false -> {text, With}
    end.

%% {plain, matcher, lastIndex} when nobody can tell what is read of a regexp, be it
%%   itself                 its lastIndex
%%   itself_and_prototype   exec and flags too, which its prototype has
%%   itself_and_symbols     and what that has under symbols
%% and its lastIndex is an index that can be written. Else not_plain
plain(St, Regexp, Read) ->
    case plain_cell(Read, St, arena_get(Regexp, element(?AGENT_CELLS, St))) of
        unknown ->
            St1 = ?REGEXP:looked_into(St, Regexp),
            case plain_cell(Read, St1, arena_get(Regexp, element(?AGENT_CELLS, St1))) of
                unknown -> {not_plain, St1};
                Plain -> {Plain, St1}
            end;
        Plain -> {Plain, St}
    end.

%% or unknown, when there is no matcher yet or the prototype isn't as it was last seen
plain_cell(Read, St, Cell) ->
    case Cell of
        {?SOBJECT_TAG, {?REGEXPOBJ_TAG, _, _, Compiled}, Proto,
         #{?KEY_ID(?LAST_INDEX_KEY) := [LastIndex | Meta]} = Props,
         _, _}
          when ?IS_INT(LastIndex), LastIndex >= 0, ?IS_WRITABLE(Meta),
               (Read =:= itself orelse map_size(Props) =:= 1) ->
            case Read =:= itself orelse untouched(Read, St, Proto) of
                true when Compiled =:= ?NOT_COMPILED -> unknown;
                true -> {plain, Compiled, LastIndex};
                false -> not_plain;
                unknown -> unknown
            end;
        _ -> not_plain
    end.

%% whether Proto is the realm's own, as it was made
untouched(Read, St, {?SOME, Proto}) ->
    Cells = element(?AGENT_CELLS, St),
    case element(?REALM_REGEXP, element(?AGENT_REALM, St)) of
        {?BUILTINPAIR_TAG, Proto, Constructor, _} ->
            case arena_get(Constructor, Cells) of
                {?SOBJECT_TAG, ?REGEXP_CONSTRUCTOR(Seen, Symbols), _, _, _, _} ->
                    case arena_get(Proto, Cells) of
                        Seen -> Symbols orelse Read =:= itself_and_prototype;
                        _ -> unknown
                    end;
                _ -> unknown
            end;
        _ -> false
    end;
untouched(_, _, ?NONE) -> false.

%% One run of a plain regexp on S: what the caller wants to know of it, which is for
%%   test     whether there is a match
%%   exec     the array about it, or null
%%   search   the index where it begins, or -1
%%   find     the match itself, or no_match
%% and the agent with lastIndex and RegExp's statics written in one go
run(Want, St, Regexp, ?COMPILED_REGEXP(_, _, _, Global, Sticky, _) = Compiled, LastIndex, S) ->
    %% search puts lastIndex back to what it was
    Moves = Want =/= search andalso (Global orelse Sticky),
    Offset = case Moves of
        true -> began(Compiled, S, offset(S, LastIndex));
        false -> 0
    end,
    case first(Compiled, S, Offset) of
        give_up ->
            {Found, St1} = ?REGEXP:find_long(St, Compiled, S, Offset),
            ran(Want, St1, Regexp, Compiled, Moves, LastIndex, S, Found);
        Found -> ran(Want, St, Regexp, Compiled, Moves, LastIndex, S, Found)
    end.

%% a step of the iterator that matchAll gave, which Cell is, as iter_step gives it.
%% iter_miss if it could run somebody's code
next_match(St, Id, Cell) -> go_on(one, St, Id, Cell).

%% {matches, arrays, agent} for all that are still to come of it, or iter_miss
all_matches(St, Id, Cell) -> go_on(all, St, Id, Cell).

go_on(Want, St, _, {?SOBJECT_TAG, {?REGEXPSTRINGITERATOR_TAG, _, ?MATCHES_DONE}, _, _, _, _}) ->
    case Want of
        one -> {advanced, true, undefined, St};
        all -> {matches, [], St}
    end;
go_on(Want, St, Id,
      {?SOBJECT_TAG, {?REGEXPSTRINGITERATOR_TAG, S, ?MATCH_FROM(Offset, Matcher, Ahead)},
       _, _, _, _} = Cell) ->
    {?SOBJECT_TAG, {?REGEXPOBJ_TAG, _, _, Compiled}, Proto, _, _, _} = Matcher,
    case Compiled =/= ?NOT_COMPILED andalso untouched(itself_and_prototype, St, Proto) of
        true when Want =:= one -> step(St, Id, Cell, S, Offset, Matcher, Ahead, Compiled);
        true -> rest(St, Id, Cell, S, Offset, Compiled);
        unknown ->
            case ?REGEXP:proto_pristine(St) of
                {true, St1} when Want =:= one ->
                    step(St1, Id, Cell, S, Offset, Matcher, Ahead, Compiled);
                {true, St1} -> rest(St1, Id, Cell, S, Offset, Compiled);
                {false, _} -> iter_miss
            end;
        false -> iter_miss
    end;
go_on(_, _, _, _) -> iter_miss.

step(St, Id, Cell, S, _, Matcher, [Match | Ahead], Compiled) ->
    advanced(St, Id, Cell, S, Matcher, Match, Ahead, Compiled);
step(St, Id, Cell, S, Offset, Matcher, [], Compiled) ->
    case ahead(St, Compiled, S, Offset) of
        [] -> ended(St, Id, Cell, S);
        {no_match, St1} -> ended(St1, Id, Cell, S);
        [Match | Ahead] -> advanced(St, Id, Cell, S, Matcher, Match, Ahead, Compiled);
        {Match, St1} -> advanced(St1, Id, Cell, S, Matcher, Match, [], Compiled)
    end.

ended(St, Id, Cell, S) ->
    Cells = stepped(St, Id, Cell, S, ?MATCHES_DONE),
    {advanced, true, undefined, ?SET_AGENT(?AGENT_CELLS, St, Cells)}.

advanced(St, Id, Cell, S, Matcher, {match, {Start, Size}, _} = Match, Ahead, Compiled) ->
    Next = case Size of
        0 -> past_empty(Compiled, S, Start);
        _ -> Start + Size
    end,
    Cells = stepped(St, Id, Cell, S, ?MATCH_FROM(Next, Matcher, Ahead)),
    {Array, St1} = exec_answer(St, Cells, Compiled, S, Match),
    {advanced, false, Array, St1}.

%% what find/4 gives, or a list of the next match and a few that are close to it. Not
%% for the first, which may be all that is wanted
ahead(St, ?COMPILED_REGEXP({_, Short, _, Wide} = Program, Groups, _, _, false, _) = Compiled, S, From)
  when Short =/= none, From > 0,
       (Wide =/= units orelse is_binary(S) orelse not is_tuple(element(4, S))) ->
    Text = text(S),
    Offset = began(Compiled, S, From),
    case Offset =< byte_size(Text)
         andalso arc_regexp_ffi:find_few(Program, Groups, Text, Offset, ?AHEAD) of
        false -> [];
        give_up -> find(St, Compiled, S, Offset);
        {stopped, _, _, _, []} -> ?REGEXP:find_long(St, Compiled, S, Offset);
        {stopped, _, _, _, Found} -> lists:reverse(Found);
        {done, Found} -> lists:reverse(Found)
    end;
ahead(St, Compiled, S, From) -> find(St, Compiled, S, From).

rest(St, Id, Cell, S, Offset, Compiled) ->
    {Hits, St1} = ?REGEXP:find_rest(St, Compiled, S, began(Compiled, S, Offset)),
    Cells = stepped(St1, Id, Cell, S, ?MATCHES_DONE),
    St2 = ?SET_AGENT(?AGENT_CELLS, St1, Cells),
    case {Hits, Compiled} of
        {{done, []}, _} -> {matches, [], St2};
        {_, ?COMPILED_REGEXP(_, _, ?NO_GROUP_NAMES, _, _, false)} ->
            First = element(?AGENT_NEXT_ID, St2),
            {Last, St3} = all_results(Hits, no_match, St2, S),
            {matches, lists:seq(First, element(?AGENT_NEXT_ID, St3) - 1),
             ?SET_AGENT(?AGENT_REGEXP_STATICS, St3, statics(St3, S, Last))};
        _ ->
            Answer = fun(Match, A) -> exec_answer(A, Compiled, S, Match) end,
            {Arrays, St3} = answers(Hits, Answer, St2),
            {matches, Arrays, St3}
    end.

%% makes the results of all the matches, and gives the last match
all_results({done, []}, Last, St, _) -> {Last, St};
all_results({done, [Last | _] = Found}, _, St, S) ->
    {Last, arc_rt_store_ffi:cells_new(St, results(St, S, Found, []))};
all_results({part, [Last | _] = Found, Next}, _, St, S) ->
    St1 = arc_rt_store_ffi:cells_new(St, results(St, S, Found, [])),
    all_results(Next(), Last, St1, S).

answers({done, Found}, Answer, St) -> lists:mapfoldl(Answer, St, lists:reverse(Found));
answers({part, Found, Next}, Answer, St) ->
    {Arrays, St1} = lists:mapfoldl(Answer, St, lists:reverse(Found)),
    {More, St2} = answers(Next(), Answer, St1),
    {Arrays ++ More, St2}.

%% Found has the last first
results(_, _, [], Results) -> Results;
results(St, S, [{match, {Start, Size}, Groups} | Found], Results) ->
    Values = [slice(S, Start, Size) | captures(S, Groups, [])],
    Result = exec_result(St, Values, index_at(S, Start), S, undefined),
    results(St, S, Found, [Result | Results]).

stepped(St, Id, Cell, S, Step) ->
    Kind = {?REGEXPSTRINGITERATOR_TAG, S, Step},
    arc_rt_arena_ffi:set(Id, setelement(?SOBJECT_KIND, Cell, Kind), element(?AGENT_CELLS, St)).

find_plain(St, Regexp, Compiled, LastIndex, S) ->
    run(find, St, Regexp, Compiled, LastIndex, S).

%% {match, agent} for the first match at or after a byte offset, or right there if the
%% regexp is sticky. A long string is only gone through if that takes more than a look
find(St, Compiled, S, From) ->
    Offset = began(Compiled, S, From),
    case first(Compiled, S, Offset) of
        give_up -> ?REGEXP:find_long(St, Compiled, S, Offset);
        Found -> {Found, St}
    end.

first(?COMPILED_REGEXP(Program, Groups, _, _, Sticky, _), S, Offset) ->
    arc_regexp_ffi:find_short(Program, Groups, text(S), Offset, Sticky).

%% a run from halfway a codepoint is one from where that begins, unless the regexp goes
%% by unit
began(Compiled, {?STR_TAG, Text, _, {_, _}}, Offset) ->
    case Compiled of
        ?COMPILED_REGEXP({_, _, _, units}, _, _, _, _, _) -> Offset;
        ?COMPILED_REGEXP({_, _, _, {loops, _}}, _, _, _, _, _) -> Offset;
        _ -> arc_rt_wtf8_ffi:codepoint_start(Text, Offset)
    end;
began(_, _, Offset) -> Offset.

%% where to look on after an empty match
past_empty(_, S, At) when is_binary(S) -> At + 1;
past_empty(?COMPILED_REGEXP({_, _, _, units}, _, _, _, _, _), {?STR_TAG, Text, _, {_, _}}, At) ->
    arc_rt_wtf8_ffi:after_unit(Text, At);
past_empty(_, {?STR_TAG, Text, _, _}, At) -> arc_bytes_ffi:next_char_boundary(Text, At).

%% What a program reads instead of the string S, as arc_rt_wtf8_ffi:stand_ins/2 makes it,
%% or as_it_is for its text. The playground's programs, which begin with js, run where
%% halves can be read
reading({js, _, _, _}, _) -> as_it_is;
reading({_, _, _, units}, {?STR_TAG, _, _, {_, _}}) -> units;
reading({_, _, _, _}, {?STR_TAG, Text, _, {half, _}}) ->
    case arc_rt_wtf8_ffi:half_at(Text, 0) of
        none -> as_it_is;
        _ -> halves
    end;
reading(_, _) -> as_it_is.

%% the program for a run from a byte offset, which has to read by half if it begins halfway
%% a codepoint and can otherwise take both halves at once
program_from({Matcher, Short, CanSkipCheck, {loops, _}} = Program, S, Offset) ->
    Text = text(S),
    case arc_rt_wtf8_ffi:codepoint_start(Text, Offset) of
        Offset -> Program;
        _ -> {Matcher, Short, CanSkipCheck, units}
    end;
program_from(Program, _, _) -> Program.

%% the program for such a text with only halves that are by themselves replaced
for_halves({_, Short, CanSkipCheck, {loops, Wide}}) -> {Wide, Short, CanSkipCheck, Wide};
for_halves({_, Short, CanSkipCheck, Wide}) -> {Wide, Short, CanSkipCheck, Wide}.

%% a match in a text with stand-ins, with the spans that it has in the string's own. The
%% string is what follows the first Cut bytes of the one that Map is for
in_original({match, Whole, Groups}, Map, Cut, CutThere) ->
    {match, original(Whole, Map, Cut, CutThere),
     [original(Group, Map, Cut, CutThere) || Group <- Groups]};
in_original(no_match, _, _, _) -> no_match.

%% the same for matches that come last first. Each is looked for from where the one
%% before it was, as they can be close together
all_in_original([{match, {Start, Size}, _} | _] = Found, Map, Cut, CutThere) ->
    Near = arc_rt_wtf8_ffi:pairs_before(Map, CutThere + Start + Size),
    all_in_original(Found, Map, Cut, CutThere, Near);
all_in_original([], _, _, _) -> [].

all_in_original([{match, {Start, Size}, Groups} | Found], Map, Cut, CutThere, Near) ->
    From = CutThere + Start,
    Last = arc_rt_wtf8_ffi:last_near(Map, From + Size, Near),
    First = arc_rt_wtf8_ffi:last_near(Map, From, Last),
    Start1 = arc_rt_wtf8_ffi:back_by(Map, First, From) - Cut,
    Until = arc_rt_wtf8_ffi:back_by(Map, Last, From + Size) - Cut,
    [{match, {Start1, Until - Start1},
      [original(Group, Map, Cut, CutThere) || Group <- Groups]}
     | all_in_original(Found, Map, Cut, CutThere, First)];
all_in_original([], _, _, _, _) -> [].

original({-1, _} = None, _, _, _) -> None;
original({Start, Size}, Map, Cut, CutThere) ->
    From = arc_rt_wtf8_ffi:back(Map, CutThere + Start),
    {From - Cut, arc_rt_wtf8_ffi:back(Map, CutThere + Start + Size) - From}.

ran(Want, St, Regexp, _, Moves, LastIndex, _, no_match) ->
    Answer = case Want of
        test -> false;
        exec -> null;
        search -> -1;
        find -> no_match
    end,
    case Moves andalso LastIndex =/= 0 of
        true ->
            Cells = moved(element(?AGENT_CELLS, St), Regexp, 0),
            {Answer, ?SET_AGENT(?AGENT_CELLS, St, Cells)};
        false -> {Answer, St}
    end;
ran(Want, St, Regexp, Compiled, Moves, LastIndex, S, {match, {Start, Size}, _} = Match) ->
    Cells = element(?AGENT_CELLS, St),
    Cells1 = case Moves andalso index_at(S, Start + Size) of
        Next when is_integer(Next), Next =/= LastIndex -> moved(Cells, Regexp, Next);
        _ -> Cells
    end,
    case Want of
        test -> {true, matched(St, Cells1, S, Match)};
        exec -> exec_answer(St, Cells1, Compiled, S, Match);
        search -> {index_at(S, Start), matched(St, Cells1, S, Match)};
        find -> {Match, matched(St, Cells1, S, Match)}
    end.

%% the cells with a plain regexp's lastIndex at Next
moved(Cells, Regexp, Next) ->
    arc_rt_arena_ffi:set(Regexp, with_last_index(arena_get(Regexp, Cells), Next), Cells).

with_last_index(
  {?SOBJECT_TAG, Kind, Proto,
   #{?KEY_ID(?LAST_INDEX_KEY) := [_ | Meta]} = Props,
   Els, Extensible}, Next) ->
    {?SOBJECT_TAG, Kind, Proto, Props#{?KEY_ID(?LAST_INDEX_KEY) := [Next | Meta]},
     Els, Extensible}.

%% always, like v8, because leaving one out would leave stale statics
matched(St, Cells, S, Match) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_REGEXP_STATICS, ?SET_AGENT(?AGENT_CELLS, St, Cells), statics(St, S, Match)).

statics(St, S, Match) ->
    Regexp = element(?REALM_REGEXP, element(?AGENT_REALM, St)),
    {?BUILTINPAIR_TAG, _, Constructor, _} = Regexp,
    Text = text(S),
    case element(?AGENT_REGEXP_STATICS, St) of
        ?LEGACY_STATICS(Constructor, _, _, _, Others) ->
            ?LEGACY_STATICS(Constructor, Text, Text, Match, Others);
        _ -> ?REGEXP:legacy_statics_after(St, Text, Match)
    end.

%% the array for a match, for which a regexp's lastIndex has been set
exec_answer(St, Compiled, S, Match) ->
    exec_answer(St, element(?AGENT_CELLS, St), Compiled, S, Match).

exec_answer(St, Cells, ?COMPILED_REGEXP(_, _, ?NO_GROUP_NAMES, _, _, false), S,
            {match, {Start, Size}, Groups} = Match) when tuple_size(St) =:= ?AGENT_SIZE ->
    Values = [slice(S, Start, Size) | captures(S, Groups, [])],
    Id = element(?AGENT_NEXT_ID, St),
    Cell = exec_result(St, Values, index_at(S, Start), S, undefined),
    Cells1 = arc_rt_arena_ffi:set(Id, Cell, Cells),
    {Id,
     setelement(?AGENT_REGEXP_STATICS,
                setelement(?AGENT_NEXT_ID, ?SET_AGENT(?AGENT_CELLS, St, Cells1), Id + 1),
                statics(St, S, Match))};
exec_answer(St, Cells, Compiled, S, {match, Whole, Groups} = Match) ->
    ?REGEXP:exec_with_names(matched(St, Cells, S, Match), Compiled, S, Whole, Groups).

text(S) when is_binary(S) -> S;
text({?STR_TAG, Text, _, _}) when is_binary(Text) -> Text.

%% where an index is in the text, or one past the end
offset(S, I) when is_binary(S); I =:= 0 -> I;
offset({?STR_TAG, Text, Length, _}, I) when I > Length, is_binary(Text) -> byte_size(Text) + 1;
offset(S, I) -> arc_rt_js_string_ffi:byte_offset(S, I).

index_at(S, Offset) when is_binary(S) -> Offset;
index_at(S, Offset) -> arc_rt_js_string_ffi:index_at(S, Offset).

slice(S, Start, Size) when is_binary(S) -> ?PIECE(S, Start, Size);
slice(S, Start, Size) -> arc_rt_js_string_ffi:byte_slice(S, Start, Size).

%% §22.2.7.2 from step 20, with no indices. Values are the match and its groups.
%% No seq handed out since is below 3, so what gets added later comes after these
exec_result(St, Values, Index, Subject, GroupsValue) ->
    Groups = case GroupsValue of
        undefined -> ?NAMED_ENTRY(?GROUPS_KEY, undefined, 2);
        _ -> ?NAMED_ENTRY(?GROUPS_KEY, GroupsValue, 2)
    end,
    Props = #{?KEY_ID(?INDEX_KEY) => ?NAMED_ENTRY(?INDEX_KEY, Index, 0),
              ?KEY_ID(?INPUT_KEY) => ?NAMED_ENTRY(?INPUT_KEY, Subject, 1),
              ?KEY_ID(?GROUPS_KEY) => Groups},
    {?SOBJECT_TAG, {?ARRAYOBJ_TAG, length(Values)},
     ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)), Props,
     {?ELEMS_DENSE, arc_tree_array_ffi:from_list(Values)}, true}.

%% §22.2.6.13.1, a pattern as a literal can have it
escaped_source(<<>>) -> <<"(?:)">>;
escaped_source(Pattern) ->
    case needs_escape(Pattern, false) of
        true -> escaped_source(Pattern, false, <<>>);
        false -> Pattern
    end.

%% whether a literal couldn't hold the pattern as it is, for a line terminator or for
%% a slash that has no backslash and is in no class
-define(AS_IS(C), (C > $] andalso C < 16#E2 orelse
                   C < $[ andalso C =/= $/ andalso C =/= $\n andalso C =/= $\r)).
needs_escape(<<A, B, C, D, Rest/binary>>, InClass)
  when ?AS_IS(A), ?AS_IS(B), ?AS_IS(C), ?AS_IS(D) -> needs_escape(Rest, InClass);
needs_escape(<<C, Rest/binary>>, InClass) when ?AS_IS(C) -> needs_escape(Rest, InClass);
needs_escape(<<$\\, C, Rest/binary>>, InClass) when C =:= $\\; C =:= $/; C =:= $[; C =:= $] ->
    needs_escape(Rest, InClass);
needs_escape(<<C, _/binary>>, _) when C =:= $\n; C =:= $\r -> true;
needs_escape(<<C/utf8, _/binary>>, _) when C =:= 16#2028; C =:= 16#2029 -> true;
needs_escape(<<$/, _/binary>>, false) -> true;
needs_escape(<<$[, Rest/binary>>, _) -> needs_escape(Rest, true);
needs_escape(<<$], Rest/binary>>, _) -> needs_escape(Rest, false);
needs_escape(<<_, Rest/binary>>, InClass) -> needs_escape(Rest, InClass);
needs_escape(<<>>, _) -> false.

escaped_source(<<$\\, R/binary>>, InClass, Acc) ->
    case R of
        <<C, _/binary>> when C =:= $\n; C =:= $\r -> escaped_source(R, InClass, Acc);
        <<C/utf8, _/binary>> when C =:= 16#2028; C =:= 16#2029 ->
            escaped_source(R, InClass, Acc);
        <<C, R1/binary>> -> escaped_source(R1, InClass, <<Acc/binary, $\\, C>>);
        <<>> -> Acc
    end;
escaped_source(<<$/, R/binary>>, false, Acc) -> escaped_source(R, false, <<Acc/binary, "\\/">>);
escaped_source(<<$[, R/binary>>, _, Acc) -> escaped_source(R, true, <<Acc/binary, $[>>);
escaped_source(<<$], R/binary>>, _, Acc) -> escaped_source(R, false, <<Acc/binary, $]>>);
escaped_source(<<$\n, R/binary>>, InClass, Acc) ->
    escaped_source(R, InClass, <<Acc/binary, "\\n">>);
escaped_source(<<$\r, R/binary>>, InClass, Acc) ->
    escaped_source(R, InClass, <<Acc/binary, "\\r">>);
escaped_source(<<16#2028/utf8, R/binary>>, InClass, Acc) ->
    escaped_source(R, InClass, <<Acc/binary, "\\u2028">>);
escaped_source(<<16#2029/utf8, R/binary>>, InClass, Acc) ->
    escaped_source(R, InClass, <<Acc/binary, "\\u2029">>);
escaped_source(<<C, R/binary>>, InClass, Acc) ->
    escaped_source(R, InClass, <<Acc/binary, C>>);
escaped_source(<<>>, _, Acc) -> Acc.

%% Subject is a js string and the spans are in bytes
captures(_, []) -> [];
captures(Subject, Spans) -> captures(Subject, Spans, []).

%% a group that took no part starts at -1
captures(Subject, [{-1, _} | Spans], Rest) -> [undefined | captures(Subject, Spans, Rest)];
captures(Subject, [{Start, Size} | Spans], Rest) ->
    [slice(Subject, Start, Size) | captures(Subject, Spans, Rest)];
captures(_, [], Rest) -> Rest.

%% the value of each name, which is that of the group with it that took part
by_name(Names, Values) ->
    Groups = list_to_tuple(Values),
    [taken(Numbers, Groups) || {_, Numbers} <- Names].

taken([N], Groups) -> element(N, Groups);
taken([N | Ns], Groups) ->
    case element(N, Groups) of
        undefined -> taken(Ns, Groups);
        Value -> Value
    end.

%% the text of S with each of the spans, which are in order, replaced by the same text,
%% or an error past Most bytes
replace_spans({?STR_TAG, Text, _, {_, _}} = S, Spans, Replacement, Most) ->
    whole(S, wide(Text, Spans, Replacement, Most, 0, <<>>), Most);
replace_spans(S, Spans, Replacement, Most) ->
    replace_spans(text(S), Spans, Replacement, Most, 0, <<>>, whole).

%% Acc with the text from From up to the end of the last of the spans, and where that is
replace_part(S, Spans, Replacement, Most, From, Acc) ->
    Room = Most - byte_size(Acc),
    Part = case S of
        {?STR_TAG, Text, _, {_, _}} -> wide(Text, Spans, Replacement, Room, From, <<>>);
        _ -> replace_spans(text(S), Spans, Replacement, Room, From, <<>>, part)
    end,
    part_onto(Acc, Part).

part_onto(Acc, {ok, {From, Part}}) -> {ok, {From, <<Acc/binary, Part/binary>>}};
part_onto(_, Error) -> Error.

whole(S, {ok, {From, Acc}}, Most) -> with_rest(S, Most, From, Acc);
whole(_, Error, _) -> Error.

%% here a span can begin or end halfway a codepoint. Fill is a text or a template's segments
wide(Text, [{match, {Start, Length} = Whole, Groups} | Spans], Fill, Most, From, Acc) ->
    Before = arc_rt_wtf8_ffi:part(Text, From, Start),
    case filled(Fill, Text, Whole, Groups, Most - byte_size(Acc) - byte_size(Before)) of
        too_long -> {error, nil};
        More ->
            wide(Text, Spans, Fill, Most, Start + Length,
                 <<Acc/binary, Before/binary, More/binary>>)
    end;
wide(_, [], _, _, From, Acc) -> {ok, {From, Acc}}.

filled(Fill, _, _, _, Room) when is_binary(Fill), byte_size(Fill) =< Room -> Fill;
filled(Fill, _, _, _, _) when is_binary(Fill) -> too_long;
filled(Segments, Text, Whole, Groups, Room) ->
    More = [wide_segment(Segment, Text, Whole, Groups) || Segment <- Segments],
    case iolist_size(More) =< Room of
        true -> iolist_to_binary(More);
        false -> too_long
    end.

%% End is whole if Spans are all there are, or else part
replace_spans(Text, [{match, {Start, Length}, _} | Spans], Replacement, Most, From, Acc, End)
  when is_binary(Acc), is_binary(Replacement),
       byte_size(Acc) + Start - From + byte_size(Replacement) =< Most ->
    replace_spans(Text, Spans, Replacement, Most, Start + Length,
                  joined(Acc, Text, From, Start, Replacement), End);
replace_spans(Text, [], _, Most, From, Acc, whole) -> rest_onto(Text, Most, From, Acc);
replace_spans(_, [], _, _, From, Acc, part) -> {ok, {From, Acc}};
replace_spans(_, _, _, _, _, _, _) -> {error, nil}.

%% Acc with the text from From on
with_rest({?STR_TAG, Text, _, {_, _}}, Most, From, Acc) ->
    Rest = arc_rt_wtf8_ffi:part(Text, From, byte_size(Text)),
    rest_onto(Rest, Most, 0, Acc);
with_rest(S, Most, From, Acc) -> rest_onto(text(S), Most, From, Acc).

rest_onto(Text, Most, From, Acc)
  when is_binary(Acc), is_binary(Text), byte_size(Acc) + byte_size(Text) - From =< Most ->
    {ok, joined(Acc, Text, From, byte_size(Text), <<>>)};
rest_onto(_, _, _, _) -> {error, nil}.

%% matches, the last first, in 8 bytes for each place, as a text can have millions
pack(Found, GroupCount) -> pack(lists:reverse(Found), GroupCount, <<>>).

pack([{match, {Start, Length}, _} | Hits], 0, Acc) ->
    pack(Hits, 0, <<Acc/binary, Start:32, Length:32>>);
pack([{match, Whole, Groups} | Hits], GroupCount, Acc) ->
    pack(Hits, GroupCount, pack_places([Whole | Groups], Acc));
pack([], _, Acc) -> Acc.

pack_places([{At, Size} | Places], Acc) ->
    pack_places(Places, <<Acc/binary, At:32/signed, Size:32>>);
pack_places([], Acc) -> Acc.

unpack(Packed, GroupCount) -> unpack(Packed, GroupCount, []).

unpack(<<Start:32, Length:32, Rest/binary>>, 0, Acc) ->
    unpack(Rest, 0, [{match, {Start, Length}, []} | Acc]);
unpack(<<Start:32, Length:32, At:32/signed, Size:32, Rest/binary>>, 1, Acc) ->
    unpack(Rest, 1, [{match, {Start, Length}, [{At, Size}]} | Acc]);
unpack(<<Start:32, Length:32, Packed/binary>>, GroupCount, Acc) ->
    <<Places:(8 * GroupCount)/binary, Rest/binary>> = Packed,
    Groups = [{At, Size} || <<At:32/signed, Size:32>> <= Places],
    unpack(Rest, GroupCount, [{match, {Start, Length}, Groups} | Acc]);
unpack(<<>>, _, Acc) -> Acc.

%% Acc with the text of S from From to Until and then More after it
spliced(Acc, {?STR_TAG, Text, _, {_, _}}, From, Until, More) ->
    <<Acc/binary, (arc_rt_wtf8_ffi:part(Text, From, Until))/binary, More/binary>>;
spliced(Acc, S, From, Until, More) -> joined(Acc, text(S), From, Until, More).

joined(Acc, Text, From, Until, More) ->
    <<Acc/binary, (binary_part(Text, From, Until - From))/binary, More/binary>>.

%% the same with a template's segments for each match
fill_spans({?STR_TAG, Text, _, {_, _}} = S, Spans, Segments, Most) ->
    whole(S, wide(Text, Spans, Segments, Most, 0, <<>>), Most);
fill_spans(S, Spans, Segments, Most) ->
    fill_spans(text(S), Spans, Segments, Most, 0, <<>>, whole).

fill_part(S, Spans, Segments, Most, From, Acc) ->
    Room = Most - byte_size(Acc),
    Part = case S of
        {?STR_TAG, Text, _, {_, _}} -> wide(Text, Spans, Segments, Room, From, <<>>);
        _ -> fill_spans(text(S), Spans, Segments, Room, From, <<>>, part)
    end,
    part_onto(Acc, Part).

wide_segment({literal, More}, _, _, _) -> More;
wide_segment(matched, Text, {Start, Length}, _) ->
    arc_rt_wtf8_ffi:part(Text, Start, Start + Length);
wide_segment({capture, N}, Text, _, Groups) ->
    case lists:nth(N, Groups) of
        {-1, _} -> <<>>;
        {At, Size} -> arc_rt_wtf8_ffi:part(Text, At, At + Size)
    end;
wide_segment(before, Text, {Start, _}, _) -> arc_rt_wtf8_ffi:part(Text, 0, Start);
wide_segment('after', Text, {Start, Length}, _) ->
    arc_rt_wtf8_ffi:part(Text, Start + Length, byte_size(Text)).

fill_spans(Text, [{match, {Start, _} = Whole, Groups} | Spans], Segments, Most, From, Acc, End)
  when is_binary(Acc), byte_size(Acc) + Start - From =< Most ->
    fill(Segments, Text, Whole, Groups, Spans, Segments, Most,
         joined(Acc, Text, From, Start, <<>>), End);
fill_spans(Text, [], _, Most, From, Acc, whole) -> rest_onto(Text, Most, From, Acc);
fill_spans(_, [], _, _, From, Acc, part) -> {ok, {From, Acc}};
fill_spans(_, _, _, _, _, _, _) -> {error, nil}.

fill([Segment | Left], Text, {Start, Length} = Whole, Groups, Spans, Segments, Most, Acc,
     End) ->
    Piece = case Segment of
        {literal, More} -> More;
        matched -> binary_part(Text, Start, Length);
        {capture, N} ->
            case lists:nth(N, Groups) of
                {-1, _} -> <<>>;
                {At, Size} -> binary_part(Text, At, Size)
            end;
        before -> binary_part(Text, 0, Start);
        'after' -> binary_part(Text, Start + Length, byte_size(Text) - Start - Length)
    end,
    case byte_size(Acc) + byte_size(Piece) =< Most of
        true ->
            fill(Left, Text, Whole, Groups, Spans, Segments, Most,
                 <<Acc/binary, Piece/binary>>, End);
        false -> {error, nil}
    end;
fill([], Text, {Start, Length}, _, Spans, Segments, Most, Acc, End) ->
    fill_spans(Text, Spans, Segments, Most, Start + Length, Acc, End).
