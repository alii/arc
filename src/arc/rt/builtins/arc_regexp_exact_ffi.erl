%% A backtracking matcher for the patterns that pcre reads differently from js:
%%   a group in a loop that an iteration goes past has no capture after it, where pcre
%%   keeps the one from before, and an iteration that takes nothing doesn't count
%%   a backreference to a group without a capture matches nothing, where pcre fails
%%   a lookbehind goes from right to left and can be of any length
%% It reads what arc_regexp_ffi makes of a pattern for pcre, so that it runs over the same
%% text, and lets pcre say what a class takes
-module(arc_regexp_exact_ffi).
-export([read/2, kind/1, with_checked_refs/2, compile/2, find/4, match_at/4]).

-define(IS_DIGIT(C), (C >= $0 andalso C =< $9)).
-define(BIT(N), (1 bsl (N))).
-define(BEYOND, ?BIT(128)).

%% Reading. A pattern is a list of ways, each a list of terms:
%%   {atom, Source, Case}   a character, an escape or a class
%%   {ref, Group, Case, {At, Size}}   with where that is in the pattern
%%   {group, Group, Ways}, {ways, Ways}, {look, ahead | behind, Wanted, Ways}
%%   {loop, Term, Least, Most, greedy | lazy}
%%   start, 'end', {edge, Wanted}
%% Case is false if it matters, apart if no character past ascii is another case of an ascii
%% one, and else true

%% {ok, Ways}, or an error if it has something else
read(Pattern, Case) ->
    try ways(Pattern, 0, Case, 1) of
        {Ways, At, _} when At =:= byte_size(Pattern) -> {ok, Ways};
        _ -> {error, unsupported}
    catch throw:unsupported -> {error, unsupported}
    end.

%% Next is the number that the next group gets
ways(B, At, Case, Next) ->
    {Way, At1, Next1} = way(B, At, Case, Next, []),
    case B of
        <<_:At1/binary, $|, _/binary>> ->
            {Ways, At2, Next2} = ways(B, At1 + 1, Case, Next1),
            {[Way | Ways], At2, Next2};
        _ -> {[Way], At1, Next1}
    end.

way(B, At, Case, Next, Terms) ->
    case B of
        <<_:At/binary, C, _/binary>> when C =/= $|, C =/= $) ->
            {Term, At1, Next1} = term(B, At, Case, Next),
            {Term1, At2} = looped(B, At1, Term),
            way(B, At2, Case, Next1, [Term1 | Terms]);
        _ -> {lists:reverse(Terms), At, Next}
    end.

term(B, At, Case, Next) ->
    <<_:At/binary, R/binary>> = B,
    case R of
        <<"(?:", _/binary>> -> inside(B, At + 3, Case, Next, fun together/1);
        <<"(?=", _/binary>> -> look(B, At + 3, Case, Next, ahead, true);
        <<"(?!", _/binary>> -> look(B, At + 3, Case, Next, ahead, false);
        <<"(?<=", _/binary>> -> look(B, At + 4, Case, Next, behind, true);
        <<"(?<!", _/binary>> -> look(B, At + 4, Case, Next, behind, false);
        <<"(?", Flags/binary>> ->
            {Case1, Size} = modified(Flags, Case, 1, true),
            inside(B, At + 2 + Size, Case1, Next, fun together/1);
        <<$(, _/binary>> ->
            inside(B, At + 1, Case, Next + 1, fun(Ways) -> {group, Next, Ways} end);
        <<"\\A", _/binary>> -> {start, At + 2, Next};
        <<"\\z", _/binary>> -> {'end', At + 2, Next};
        <<"\\b", _/binary>> -> {{edge, true}, At + 2, Next};
        <<"\\B", _/binary>> -> {{edge, false}, At + 2, Next};
        <<"\\g{", Digits/binary>> ->
            {Group, <<$}, Rest/binary>>} = digits(Digits, 0),
            Size = byte_size(R) - byte_size(Rest),
            {{ref, Group, Case, {At, Size}}, At + Size, Next};
        _ ->
            Size = atom_size(R),
            {{atom, binary_part(R, 0, Size), Case}, At + Size, Next}
    end.

inside(B, At, Case, Next, Wrap) ->
    {Ways, At1, Next1} = ways(B, At, Case, Next),
    case B of
        <<_:At1/binary, $), _/binary>> -> {Wrap(Ways), At1 + 1, Next1};
        _ -> throw(unsupported)
    end.

together([[Term]]) -> Term;
together(Ways) -> {ways, Ways}.

look(B, At, Case, Next, Side, Wanted) ->
    inside(B, At, Case, Next, fun(Ways) -> {look, Side, Wanted, Ways} end).

%% m and s are written out already, and r comes before an i for apart
modified(<<$:, _/binary>>, Case, Size, _) -> {Case, Size};
modified(<<$-, R/binary>>, Case, Size, _) -> modified(R, Case, Size + 1, false);
modified(<<$r, R/binary>>, Case, Size, _) -> modified(R, Case, Size + 1, apart);
modified(<<$i, R/binary>>, _, Size, I) -> modified(R, I, Size + 1, I);
modified(<<C, R/binary>>, Case, Size, I) when C =:= $m; C =:= $s ->
    modified(R, Case, Size + 1, I);
modified(_, _, _, _) -> throw(unsupported).

atom_size(<<"\\x{", R/binary>>) -> 3 + to_brace(R);
atom_size(<<$\\, P, ${, R/binary>>) when P =:= $p; P =:= $P -> 3 + to_brace(R);
atom_size(<<"\\x", _, _, _/binary>>) -> 4;
atom_size(<<"\\c", _, _/binary>>) -> 3;
atom_size(<<$\\, C/utf8, _/binary>>) -> 1 + byte_size(<<C/utf8>>);
atom_size(<<$[, _/binary>> = B) ->
    case binary:match(B, <<$]>>) of
        {At, 1} when binary_part(B, At - 1, 1) =/= <<$\\>> -> At + 1;
        _ -> byte_size(B) - byte_size(past_class(B))
    end;
atom_size(<<C, _/binary>>) when C =:= $*; C =:= $+; C =:= $? -> throw(unsupported);
atom_size(<<C/utf8, _/binary>>) -> byte_size(<<C/utf8>>);
atom_size(_) -> throw(unsupported).

past_class(<<$\\, _, R/binary>>) -> past_class(R);
past_class(<<$], R/binary>>) -> R;
past_class(<<_, R/binary>>) -> past_class(R);
past_class(<<>>) -> throw(unsupported).

to_brace(R) ->
    case binary:match(R, <<$}>>) of
        {At, 1} -> At + 1;
        nomatch -> throw(unsupported)
    end.

digits(<<D, R/binary>>, N) when ?IS_DIGIT(D) -> digits(R, N * 10 + D - $0);
digits(R, N) -> {N, R}.

%% the term with the loop that is at At, if there is one
looped(B, At, Term) ->
    case B of
        <<_:At/binary, $*, _/binary>> -> looped(B, At + 1, Term, 0, many);
        <<_:At/binary, $+, _/binary>> -> looped(B, At + 1, Term, 1, many);
        <<_:At/binary, $?, _/binary>> -> looped(B, At + 1, Term, 0, 1);
        <<_:At/binary, ${, Digits/binary>> ->
            {Least, R} = digits(Digits, 0),
            {Most, <<$}, R1/binary>>} = case R of
                <<",}", _/binary>> -> {many, binary_part(R, 1, byte_size(R) - 1)};
                <<$,, More/binary>> -> digits(More, 0);
                _ -> {Least, R}
            end,
            looped(B, byte_size(B) - byte_size(R1), Term, Least, Most);
        _ -> {Term, At}
    end.

looped(B, At, Term, Least, Most) ->
    case B of
        <<_:At/binary, $?, _/binary>> -> {{loop, Term, Least, Most, lazy}, At + 1};
        _ -> {{loop, Term, Least, Most, greedy}, At}
    end.

%% What pcre can do with a pattern:
%%   {finds, Refs, Wrong}   find all that matches, once the references at Refs are checked for
%%                          a capture. It can have captures for the groups in Wrong where
%%                          there should be none or another
%%   other                  nothing
%% Groups are bits, and sure those that have a capture by then, whatever way it came. Used
%% are those that a reference after them is to

-record(seen, {refs = [], used = 0, wrong = 0}).
%% of one term or more: the groups sure to have a capture after it, those in it, whether
%% it can take nothing, those that can have a capture then, and whether it tries that while
%% there are ways left that take something
-record(is, {sure, groups = 0, empty = false, hollow = 0, early = false}).

kind(Ways) ->
    try either(Ways, 0, #seen{}) of
        {_, #seen{used = Used, wrong = Wrong}} when Used band Wrong =/= 0 -> other;
        {_, #seen{refs = Refs, wrong = Wrong}} ->
            {finds, [Place || {ref, _, _, Place} <- Refs], listed(Wrong)}
    catch throw:other -> other
    end.

%% the groups of some bits, in order
listed(Groups) -> listed(Groups, 1).

listed(0, _) -> [];
listed(Groups, N) ->
    case Groups band ?BIT(N) of
        0 -> listed(Groups, N + 1);
        Bit -> [N | listed(Groups - Bit, N + 1)]
    end.

either([Way], Sure, Seen) -> in_order(Way, #is{sure = Sure, empty = true}, Seen);
either([Way | Ways], Sure, Seen) ->
    {#is{sure = S1, groups = G1, empty = E1, hollow = H1, early = A1}, Seen1} =
        in_order(Way, #is{sure = Sure, empty = true}, Seen),
    {#is{sure = S2, groups = G2, empty = E2, hollow = H2, early = A2}, Seen2} =
        either(Ways, Sure, Seen1),
    {#is{sure = S1 band S2, groups = G1 bor G2, empty = E1 orelse E2, hollow = H1 bor H2,
         early = E1 orelse A1 orelse A2}, Seen2}.

in_order([Term | Terms], #is{groups = Groups, empty = Empty, hollow = Hollow, early = Early,
                             sure = Sure}, Seen) ->
    {#is{sure = S1, groups = G1, empty = E1, hollow = H1, early = A1}, Seen1} =
        is(Term, Sure, Seen),
    in_order(Terms, #is{sure = S1, groups = Groups bor G1, empty = Empty andalso E1,
                        hollow = if Empty, E1 -> Hollow bor H1; true -> 0 end,
                        early = Early orelse A1}, Seen1);
in_order([], Is, Seen) -> {Is, Seen}.

is({atom, _, _}, Sure, Seen) -> {#is{sure = Sure}, Seen};
is({ref, N, _, _} = Ref, Sure, #seen{refs = Refs, used = Used} = Seen) ->
    Refs1 = case Sure band ?BIT(N) of
        0 -> [Ref | Refs];
        _ -> Refs
    end,
    {#is{sure = Sure, empty = true}, Seen#seen{refs = Refs1, used = Used bor ?BIT(N)}};
is({ways, Ways}, Sure, Seen) -> either(Ways, Sure, Seen);
is({group, N, Ways}, Sure, Seen) ->
    {#is{sure = Sure1, groups = Groups, empty = Empty, hollow = Hollow} = Is, Seen1} =
        either(Ways, Sure, Seen),
    Hollow1 = if Empty -> Hollow bor ?BIT(N); true -> 0 end,
    {Is#is{sure = Sure1 bor ?BIT(N), groups = Groups bor ?BIT(N), hollow = Hollow1}, Seen1};
is({look, Side, Wanted, Ways}, Sure, #seen{used = Used} = Seen) ->
    {#is{sure = Sure1, groups = Groups}, Seen1} =
        either(Ways, Sure, Seen#seen{used = 0}),
    Side =:= behind andalso (Groups bor Seen1#seen.used) =/= 0 andalso throw(other),
    Seen2 = Seen1#seen{used = Used bor Seen1#seen.used},
    case Wanted of
        true -> {#is{sure = Sure1, groups = Groups, empty = true, hollow = Groups}, Seen2};
        false -> {#is{sure = Sure, groups = Groups, empty = true}, Seen2}
    end;
is({loop, Term, Least, Most, Order}, Sure, #seen{refs = Refs, used = Used} = Seen) ->
    {#is{sure = Sure1, groups = Inside, empty = Empty, hollow = Hollow, early = Early},
     Seen1} = is(Term, Sure, Seen),
    TakesNone = Empty andalso Most > Least,
    TakesNone andalso Early andalso throw(other),
    %% a reference can be to what an iteration before had
    Most > 1 andalso Inside =/= 0
        andalso refers(Seen1#seen.refs, Refs, Inside) andalso throw(other),
    Wrong = if Most > 1 -> Inside band bnot Sure1; true -> 0 end
        bor if TakesNone -> Hollow; true -> 0 end,
    %% the references in it to its own groups are to what the same iteration had
    Seen2 = Seen1#seen{used = Used bor (Seen1#seen.used band bnot Inside),
                       wrong = Seen1#seen.wrong bor Wrong},
    After = if Least > 0 -> Sure1 bor Sure; true -> Sure end,
    {#is{sure = After, groups = Inside, empty = Least =:= 0 orelse Empty, hollow = Hollow,
         early = Early orelse Order =:= lazy}, Seen2};
is(_, Sure, Seen) -> {#is{sure = Sure, empty = true}, Seen}.

%% whether any of the references up to Before is to one of Groups
refers(Before, Before, _) -> false;
refers([{ref, N, _, _} | Refs], Before, Groups) ->
    Groups band ?BIT(N) =/= 0 orelse refers(Refs, Before, Groups).

groups_of({group, N, Ways}) -> ?BIT(N) bor groups_in(Ways);
groups_of({ways, Ways}) -> groups_in(Ways);
groups_of({look, _, _, Ways}) -> groups_in(Ways);
groups_of({loop, Term, _, _, _}) -> groups_of(Term);
groups_of(_) -> 0.

groups_in(Ways) ->
    lists:foldl(fun(Term, Groups) -> groups_of(Term) bor Groups end, 0, lists:append(Ways)).

%% the pattern with the references at Places only for when there is a capture
with_checked_refs(Pattern, Places) ->
    iolist_to_binary(checked(Pattern, 0, lists:sort(Places))).

checked(Pattern, From, [{At, Size} | Places]) ->
    <<_:From/binary, Before:(At - From)/binary, Ref:Size/binary, _/binary>> = Pattern,
    N = [C || <<C>> <= Ref, ?IS_DIGIT(C)],
    [Before, "(?(", N, ")\\g{", N, "})" | checked(Pattern, At + Size, Places)];
checked(Pattern, From, []) -> [binary_part(Pattern, From, byte_size(Pattern) - From)].

%% Matching. A program is a list of steps, and what is left to do is one too:
%%   {text, Text, Size}, {one, Ascii, Matcher}, {ref, Group, Case}
%%   {run, One, Least, Most, Order}   a loop over single characters
%%   {loop, Steps, Least, Most, Order, Groups}, {group, Group, Steps}, {ways, [Steps]}
%%   {look, Wanted, Steps}, start, 'end', {edge, Wanted}
%% The first five have back after the name in a lookbehind, which goes the other way.
%% Ascii has a bit for each character it takes, and ?BEYOND if there may be others, which
%% the matcher is for

-record(exact, {steps, first, groups}).

compile(Ways, GroupCount) ->
    try steps_of(Ways, ahead, sets(Ways, #{})) of
        Steps -> {ok, #exact{steps = Steps, first = first(Steps, any),
                             groups = erlang:make_tuple(GroupCount, {-1, 0})}}
    catch throw:{error, _} = Error -> Error
    end.

sets(Ways, Sets) -> lists:foldl(fun(Way, S) -> lists:foldl(fun set/2, S, Way) end, Sets, Ways).

set({atom, Source, Case} = Atom, Sets) when not is_map_key(Atom, Sets) ->
    Sets#{Atom => taken(Source, Case)};
set({group, _, Ways}, Sets) -> sets(Ways, Sets);
set({ways, Ways}, Sets) -> sets(Ways, Sets);
set({look, _, _, Ways}, Sets) -> sets(Ways, Sets);
set({loop, Term, _, _, _}, Sets) -> set(Term, Sets);
set(_, Sets) -> Sets.

%% Sets has what each of the atoms takes, as the same ones come up again and again
steps_of([Way], Side, Sets) -> steps(Way, Side, Sets);
steps_of(Ways, Side, Sets) -> [{ways, [steps(Way, Side, Sets) || Way <- Ways]}].

steps(Way, ahead, Sets) ->
    joined(lists:flatmap(fun(Term) -> step(Term, ahead, Sets) end, Way));
steps(Way, behind, Sets) ->
    lists:flatmap(fun(Term) -> step(Term, behind, Sets) end, lists:reverse(Way)).

joined([{text, A, N}, {text, B, M} | Steps]) ->
    joined([{text, <<A/binary, B/binary>>, N + M} | Steps]);
joined([Step | Steps]) -> [Step | joined(Steps)];
joined([]) -> [].

step({atom, Source, Case} = Atom, Side, Sets) ->
    case Case =:= false andalso character(Source) of
        false ->
            #{Atom := {one, Ascii, Matcher} = One} = Sets,
            [sided(Side, One, {one_back, Ascii, Matcher})];
        Text -> [sided(Side, {text, Text, byte_size(Text)}, {text_back, Text, byte_size(Text)})]
    end;
step({ref, N, Case, _}, Side, _) -> [sided(Side, {ref, N, Case}, {ref_back, N, Case})];
step({group, N, Ways}, Side, Sets) ->
    Inner = steps_of(Ways, Side, Sets),
    [sided(Side, {group, N, Inner}, {group_back, N, Inner})];
step({ways, Ways}, Side, Sets) -> steps_of(Ways, Side, Sets);
step({look, Side, Wanted, Ways}, _, Sets) -> [{look, Wanted, steps_of(Ways, Side, Sets)}];
step({loop, _, _, 0, _}, _, _) -> [];
step({loop, {atom, _, _} = Atom, Least, Most, Order}, Side, Sets) ->
    #{Atom := One} = Sets,
    [sided(Side, {run, One, Least, Most, Order}, {run_back, One, Least, Most, Order})];
step({loop, Term, Least, Most, Order}, Side, Sets) ->
    [{loop, step(Term, Side, Sets), Least, Most, Order, listed(groups_of(Term))}];
step(Term, _, _) -> [Term].

%% the character that an atom stands for, or false if there can be more than one
character(<<$.>>) -> false;
character(<<C/utf8>>) -> <<C/utf8>>;
character(<<"\\x{", R/binary>>) -> <<(element(1, arc_regexp_ffi:take_hex(R)))/utf8>>;
character(<<$\\, C>>) when C < $0; C > $9, C < $A; C > $Z, C < $a; C > $z, C < 128 -> <<C>>;
character(_) -> false.

sided(ahead, Ahead, _) -> Ahead;
sided(behind, _, Back) -> Back.

%% what an atom takes
taken(<<C>>, false) when C < 128, C =/= $. -> {one, ?BIT(C), none};
taken(Source, Case) ->
    Opts = [unicode | [caseless || Case =/= false]],
    Whole = case Source of <<$.>> -> [dotall | Opts]; _ -> Opts end,
    case re:compile([["(?r)" || Case =:= apart] | Source], Whole) of
        {ok, Matcher} ->
            Ascii = << <<C>> || C <- lists:seq(0, 127) >>,
            Found = case re:run(Ascii, Matcher, [global, {capture, first, index}]) of
                {match, All} -> All;
                nomatch -> []
            end,
            Far = takes_beyond(Source) orelse Case =:= true andalso is_far_in_case(Found),
            Beyond = if Far -> ?BEYOND; true -> 0 end,
            Bits = lists:foldl(fun([{C, _}], Acc) -> Acc bor ?BIT(C) end, Beyond, Found),
            {one, Bits, Matcher};
        {error, _} = Error -> throw(Error)
    end.

%% whether an atom may take something past ascii
takes_beyond(<<$.>>) -> true;
takes_beyond(<<"[^", _/binary>>) -> true;
takes_beyond(<<"\\x{", R/binary>>) ->
    {C, _, R1} = arc_regexp_ffi:take_hex(R),
    C > 127 orelse takes_beyond(R1);
takes_beyond(<<$\\, C, R/binary>>) ->
    not lists:member(C, "bdfnrtw\\/|()[]{}^$.*+?-") orelse takes_beyond(R);
takes_beyond(<<C, R/binary>>) -> C > 127 orelse takes_beyond(R);
takes_beyond(<<>>) -> false.

%% two letters past ascii have s and k for their other case
is_far_in_case(Found) ->
    lists:any(fun([{C, _}]) -> C =:= $s orelse C =:= $k end, Found).

%% the ascii characters a match can begin with, or any if it can with others or none
first([{text, <<C, _/binary>>, _} | _], _) when C < 128 -> ?BIT(C);
first([{one, Ascii, _} | _], _) when Ascii < ?BEYOND -> Ascii;
first([{run, {one, Ascii, _}, Least, _, _} | Steps], Next) ->
    case {if Ascii < ?BEYOND -> Ascii; true -> any end, Least} of
        {any, _} -> any;
        {Bits, 0} -> or_first(Bits, first(Steps, Next));
        {Bits, _} -> Bits
    end;
first([{group, _, Inner} | Steps], Next) -> first(Inner, first(Steps, Next));
first([{loop, Inner, 0, _, _, _} | Steps], Next) ->
    After = first(Steps, Next),
    or_first(first(Inner, After), After);
first([{loop, Inner, _, _, _, _} | Steps], Next) -> first(Inner, first(Steps, Next));
first([{ways, Ways} | Steps], Next) ->
    After = first(Steps, Next),
    lists:foldl(fun(Way, Bits) -> or_first(first(Way, After), Bits) end, 0, Ways);
first([{look, _, _} | Steps], Next) -> first(Steps, Next);
first([{edge, _} | Steps], Next) -> first(Steps, Next);
first([start | _], _) -> start;
first([], Next) -> Next;
first(_, _) -> any.

or_first(A, B) when is_integer(A), is_integer(B) -> A bor B;
or_first(_, _) -> any.

%% the first match at or after a byte offset, as {match, {Start, Length}, Groups} or
%% no_match. Only right there if Sticky
find(#exact{first = start}, _, Offset, _) when Offset > 0 -> no_match;
find(#exact{first = start} = Exact, Text, _, _) -> match_at(Exact, Text, 0, no_match);
find(Exact, Text, Offset, true) -> match_at(Exact, Text, Offset, no_match);
find(#exact{first = First} = Exact, Text, Offset, false) ->
    case next_start(First, Text, Offset) of
        none -> no_match;
        At ->
            case match_at(Exact, Text, At, no_match) of
                no_match when At < byte_size(Text) ->
                    find(Exact, Text, arc_bytes_ffi:next_char_boundary(Text, At), false);
                Found -> Found
            end
    end.

next_start(any, _, At) -> At;
next_start(First, Text, At) ->
    <<_:At/binary, R/binary>> = Text,
    next_start(R, First, Text, At).

next_start(<<C, _/binary>>, First, _, At) when C < 128, First band ?BIT(C) =/= 0 -> At;
next_start(<<_, R/binary>>, First, Text, At) -> next_start(R, First, Text, At + 1);
next_start(<<>>, _, _, _) -> none.

match_at(#exact{steps = Steps, groups = Groups}, Text, At, Else) ->
    case go(Steps, At, Groups, Text) of
        fail -> Else;
        {End, Groups1} -> {match, {At, End - At}, tuple_to_list(Groups1)}
    end.

%% {End, Groups}, or fail
go([{text, Text, Size} | Steps], P, Groups, B) ->
    case B of
        <<_:P/binary, Text:Size/binary, _/binary>> -> go(Steps, P + Size, Groups, B);
        _ -> fail
    end;
go([{one, _, _} = One | Steps], P, Groups, B) ->
    case after_one(One, P, B) of
        none -> fail;
        P1 -> go(Steps, P1, Groups, B)
    end;
go([{run, One, Least, Most, greedy} | Steps], P, Groups, B) ->
    case as_many(One, 0, Most, P, B) of
        {Count, _} when Count < Least -> fail;
        {Count, P1} -> fewer(Steps, P1, Count - Least, Groups, B)
    end;
go([{run, One, Least, Most, lazy} | Steps], P, Groups, B) ->
    case as_many(One, 0, Least, P, B) of
        {Least, P1} -> more(Steps, One, P1, less(Most, Least), Groups, B, fun after_one/3);
        _ -> fail
    end;
go([{group, N, Inner} | Steps], P, Groups, B) ->
    go(Inner ++ [{close, N, P} | Steps], P, Groups, B);
go([{close, N, From} | Steps], P, Groups, B) ->
    go(Steps, P, setelement(N, Groups, {From, P - From}), B);
go([{ways, Ways} | Steps], P, Groups, B) -> one_of(Ways, Steps, P, Groups, B);
go([{loop, _, Least, Most, _, _} = Loop | Steps], P, Groups, B) ->
    loop(Loop, Least, Most, Steps, P, Groups, B);
%% an iteration that took nothing, and that there had to be none of
go([{again, _, 0, _, P} | _], P, _, _) -> fail;
go([{again, Loop, Least, Most, _} | Steps], P, Groups, B) ->
    loop(Loop, max(Least - 1, 0), less(Most, 1), Steps, P, Groups, B);
go([{ref, N, Case} | Steps], P, Groups, B) ->
    case element(N, Groups) of
        {-1, _} -> go(Steps, P, Groups, B);
        {At, Size} ->
            case after_same(Case, binary_part(B, At, Size), P, B) of
                none -> fail;
                P1 -> go(Steps, P1, Groups, B)
            end
    end;
go([{look, Wanted, Inner} | Steps], P, Groups, B) ->
    case go(Inner, P, Groups, B) of
        {_, Groups1} when Wanted -> go(Steps, P, Groups1, B);
        fail when not Wanted -> go(Steps, P, Groups, B);
        _ -> fail
    end;
go([start | Steps], P, Groups, B) -> if P =:= 0 -> go(Steps, P, Groups, B); true -> fail end;
go(['end' | Steps], P, Groups, B) ->
    if P =:= byte_size(B) -> go(Steps, P, Groups, B); true -> fail end;
go([{edge, Wanted} | Steps], P, Groups, B) ->
    case (is_word_at(P - 1, B) =/= is_word_at(P, B)) =:= Wanted of
        true -> go(Steps, P, Groups, B);
        false -> fail
    end;
go([{text_back, Text, Size} | Steps], P, Groups, B) ->
    From = P - Size,
    case B of
        <<_:From/binary, Text:Size/binary, _/binary>> when From >= 0 ->
            go(Steps, From, Groups, B);
        _ -> fail
    end;
go([{one_back, Ascii, Matcher} | Steps], P, Groups, B) ->
    case before_one({one, Ascii, Matcher}, P, B) of
        none -> fail;
        P1 -> go(Steps, P1, Groups, B)
    end;
go([{run_back, One, Least, Most, greedy} | Steps], P, Groups, B) ->
    case as_many_back(One, 0, Most, P, B) of
        {Count, _} when Count < Least -> fail;
        {Count, P1} -> fewer_back(Steps, P1, Count - Least, Groups, B)
    end;
go([{run_back, One, Least, Most, lazy} | Steps], P, Groups, B) ->
    case as_many_back(One, 0, Least, P, B) of
        {Least, P1} -> more(Steps, One, P1, less(Most, Least), Groups, B, fun before_one/3);
        _ -> fail
    end;
go([{group_back, N, Inner} | Steps], P, Groups, B) ->
    go(Inner ++ [{close_back, N, P} | Steps], P, Groups, B);
go([{close_back, N, To} | Steps], P, Groups, B) ->
    go(Steps, P, setelement(N, Groups, {P, To - P}), B);
go([{ref_back, N, Case} | Steps], P, Groups, B) ->
    case element(N, Groups) of
        {-1, _} -> go(Steps, P, Groups, B);
        {At, Size} ->
            case before_same(Case, binary_part(B, At, Size), P, B) of
                none -> fail;
                P1 -> go(Steps, P1, Groups, B)
            end
    end;
go([], P, Groups, _) -> {P, Groups}.

less(many, _) -> many;
less(Most, N) -> Most - N.

one_of([Way], Steps, P, Groups, B) -> go(Way ++ Steps, P, Groups, B);
one_of([Way | Ways], Steps, P, Groups, B) ->
    case go(Way ++ Steps, P, Groups, B) of
        fail -> one_of(Ways, Steps, P, Groups, B);
        Found -> Found
    end.

loop(_, _, 0, Steps, P, Groups, B) -> go(Steps, P, Groups, B);
loop({loop, Inner, _, _, Order, Lost} = Loop, Least, Most, Steps, P, Groups, B) ->
    Groups1 = without(Lost, Groups),
    Again = Inner ++ [{again, Loop, Least, Most, P} | Steps],
    if Least > 0 -> go(Again, P, Groups1, B);
       Order =:= greedy ->
           case go(Again, P, Groups1, B) of
               fail -> go(Steps, P, Groups, B);
               Found -> Found
           end;
       true ->
           case go(Steps, P, Groups, B) of
               fail -> go(Again, P, Groups1, B);
               Found -> Found
           end
    end.

without([N | Lost], Groups) ->
    case element(N, Groups) of
        {-1, _} -> without(Lost, Groups);
        _ -> without(Lost, setelement(N, Groups, {-1, 0}))
    end;
without([], Groups) -> Groups.

%% where the character at P ends if it is one of those, or none
after_one({one, Ascii, Matcher}, P, B) ->
    case B of
        <<_:P/binary, C, _/binary>> when C < 128 ->
            case Ascii band ?BIT(C) of
                0 -> none;
                _ -> P + 1
            end;
        <<_:P/binary, C/utf8, _/binary>> when Ascii >= ?BEYOND ->
            Char = <<C/utf8>>,
            case re:run(Char, Matcher, [{capture, none}]) of
                match -> P + byte_size(Char);
                nomatch -> none
            end;
        _ -> none
    end.

%% where the one before P begins
before_one(_, 0, _) -> none;
before_one(One, P, B) ->
    From = char_before(P, B),
    case after_one(One, From, B) of
        none -> none;
        _ -> From
    end.

char_before(P, B) ->
    case binary:at(B, P - 1) of
        C when C band 16#C0 =:= 16#80 -> char_before(P - 1, B);
        _ -> P - 1
    end.

as_many(One, N, Most, P, B) when N < Most ->
    case after_one(One, P, B) of
        none -> {N, P};
        P1 -> as_many(One, N + 1, Most, P1, B)
    end;
as_many(_, N, _, P, _) -> {N, P}.

as_many_back(One, N, Most, P, B) when N < Most ->
    case before_one(One, P, B) of
        none -> {N, P};
        P1 -> as_many_back(One, N + 1, Most, P1, B)
    end;
as_many_back(_, N, _, P, _) -> {N, P}.

%% gives characters back one at a time
fewer(Steps, P, 0, Groups, B) -> go(Steps, P, Groups, B);
fewer(Steps, P, Spare, Groups, B) ->
    case go(Steps, P, Groups, B) of
        fail -> fewer(Steps, char_before(P, B), Spare - 1, Groups, B);
        Found -> Found
    end.

fewer_back(Steps, P, 0, Groups, B) -> go(Steps, P, Groups, B);
fewer_back(Steps, P, Spare, Groups, B) ->
    case go(Steps, P, Groups, B) of
        fail ->
            fewer_back(Steps, arc_bytes_ffi:next_char_boundary(B, P), Spare - 1, Groups, B);
        Found -> Found
    end.

%% and takes more that way
more(Steps, _, P, 0, Groups, B, _) -> go(Steps, P, Groups, B);
more(Steps, One, P, Most, Groups, B, Past) ->
    case go(Steps, P, Groups, B) of
        fail ->
            case Past(One, P, B) of
                none -> fail;
                P1 -> more(Steps, One, P1, less(Most, 1), Groups, B, Past)
            end;
        Found -> Found
    end.

is_word_at(P, B) when P >= 0, P < byte_size(B) ->
    case binary:at(B, P) of
        C when ?IS_DIGIT(C); C >= $a, C =< $z; C >= $A, C =< $Z; C =:= $_ -> true;
        _ -> false
    end;
is_word_at(_, _) -> false.

%% where Text ends if it is at P, or none
after_same(false, Text, P, B) ->
    Size = byte_size(Text),
    case B of
        <<_:P/binary, Text:Size/binary, _/binary>> -> P + Size;
        _ -> none
    end;
after_same(Case, Text, P, B) ->
    <<_:P/binary, R/binary>> = B,
    after_alike(Case, Text, R, P).

after_alike(_, <<>>, _, P) -> P;
after_alike(Case, <<C/utf8, Text/binary>>, <<D/utf8, R/binary>>, P) ->
    case is_alike(Case, C, D) of
        true -> after_alike(Case, Text, R, P + byte_size(<<D/utf8>>));
        false -> none
    end;
after_alike(_, _, _, _) -> none.

before_same(false, Text, P, B) ->
    Size = byte_size(Text),
    From = P - Size,
    case B of
        <<_:From/binary, Text:Size/binary, _/binary>> when From >= 0 -> From;
        _ -> none
    end;
before_same(Case, Text, P, B) ->
    Before = binary_part(B, 0, P),
    Chars = fun(Binary) -> lists:reverse(unicode:characters_to_list(Binary)) end,
    before_alike(Case, Chars(Text), Chars(Before), P).

before_alike(_, [], _, P) -> P;
before_alike(Case, [C | Text], [D | Before], P) ->
    case is_alike(Case, C, D) of
        true -> before_alike(Case, Text, Before, P - byte_size(<<D/utf8>>));
        false -> none
    end;
before_alike(_, _, _, _) -> none.

is_alike(_, C, C) -> true;
is_alike(_, C, D) when C < 128, D < 128 ->
    (C bor 32) =:= (D bor 32) andalso (C bor 32) >= $a andalso (C bor 32) =< $z;
is_alike(Case, C, D) ->
    re:run(<<C/utf8, D/utf8>>, [["(?r)" || Case =:= apart] | "\\A(.)\\g{1}\\z"],
           [unicode, caseless, dotall, {capture, none}]) =:= match.
