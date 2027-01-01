%% Runs RegExp for the browser playground on the page's own JavaScript engine.
%%
%% AtomVM has no `re` (PCRE), so the real arc_regexp_ffi cannot run there.
%% The browser, though, has the one regular-expression engine that matches
%% JS semantics exactly. This shim keeps the real FFI's API and result shapes
%% (regexp.gleam's @externals) and does the matching by round-tripping to the
%% page through arc_js_bridge; the JS half is `__arcJsBridge.regexp*` in
%% website/src/playground/use-atomvm.ts.
%%
%% Offsets in and out are UTF-8 BYTE offsets, as the Gleam side expects; the
%% JS half converts to and from UTF-16 indices. The second half of a surrogate
%% pair is 2 bytes into its character, and half of one by itself has 3 bytes.
%% As in the real FFI, an offset past the end or anywhere else inside a
%% character matches nothing.
-module(arc_regexp_ffi).
-export([compile/2, find_short/5, find_few/5, find_all/7, run/6, is_well_formed/1, has_flag/2]).

-define(RS, 30).   %% U+001E record separator inside a payload
-define(GS, 29).   %% U+001D between matches

%% {{js, Pattern, Flags, units | whole} | never, how many groups, [{Name, Group}]}.
%% A pattern without the u or v flag goes over text by UTF-16 unit, as the real
%% programs say in the same place
compile(Pattern, Flags) ->
    Script = <<"globalThis.__arcJsBridge.regexpCompile(",
               (arc_js_bridge:js_string(Pattern))/binary, ", ",
               (arc_js_bridge:js_string(Flags))/binary, ")">>,
    case arc_js_bridge:call(Script) of
        {ok, Reply} ->
            [CountBin, NamesBin] = binary:split(Reply, <<?RS>>),
            Steps = case has_flag(Flags, <<"u">>) orelse has_flag(Flags, <<"v">>) of
                true -> whole;
                false -> units
            end,
            {{js, Pattern, Flags, Steps}, binary_to_integer(CountBin), parse_names(NamesBin)};
        %% a pattern the browser won't take matches nothing
        {error, _Reason} ->
            {never, 0, []}
    end.

has_flag(<<C, _/binary>>, <<C>>) -> true;
has_flag(<<_, R/binary>>, F) -> has_flag(R, F);
has_flag(<<>>, _) -> false.

%% the browser's engine runs everything, and has no check to skip
find_short(_, _, _, _, _) -> give_up.
find_few(_, _, _, _, _) -> give_up.
is_well_formed(_) -> false.
run(Program, GroupCount, String, Offset, Sticky, Checked) ->
    find(Program, GroupCount, String, Offset, Sticky, Checked).

%% {match, {Start, Length}, Groups} in bytes, or no_match
find(never, _, _, _, _, _) ->
    no_match;
find(Program, GroupCount, String, Offset, Sticky, _Checked) ->
    case some(Program, GroupCount, String, Offset, Sticky, 1) of
        {[], _} -> no_match;
        {[Match], _} -> Match
    end.

%% up to Most matches, each from the end of the one before it, the last first, and if
%% there may be more
some({js, Pattern, Flags, _}, GroupCount, String, Offset, Sticky, Most) ->
    Script = <<"globalThis.__arcJsBridge.regexpExec(",
               (arc_js_bridge:js_string(Pattern))/binary, ", ",
               (arc_js_bridge:js_string(Flags))/binary, ", ",
               (arc_js_bridge:js_string(String))/binary, ", ",
               (integer_to_binary(Offset))/binary, ", ",
               (atom_to_binary(Sticky))/binary, ", ",
               (integer_to_binary(Most))/binary, ")">>,
    case arc_js_bridge:call(Script) of
        {ok, <<>>} -> {[], false};
        {ok, Reply} ->
            parse_matches(binary:split(Reply, <<?GS>>, [global]), GroupCount, []);
        {error, Reason} ->
            erlang:error({regexp_bridge_failed, Reason})
    end.

parse_matches([<<>>], _, Found) -> {Found, true};
parse_matches([Match | Matches], GroupCount, Found) ->
    [Whole, Spans] = binary:split(Match, <<?RS>>),
    Groups = [parse_span(G) || G <- binary:split(Spans, <<";">>, [global]), G =/= <<>>],
    Padded = Groups ++ lists:duplicate(max(0, GroupCount - length(Groups)), {-1, 0}),
    parse_matches(Matches, GroupCount, [{match, parse_span(Whole), Padded} | Found]);
parse_matches([], _, Found) -> {Found, false}.

%% every match from a byte offset on, the last first, as {done, Found}, or
%% {part, Found, Next} after Batch of them, where Next() finds more
find_all(never, _, _, _, _, _, _) -> {done, []};
find_all(Program, GroupCount, String, From, Sticky, _Checked, Batch) ->
    find_more({Program, GroupCount, String, Sticky}, From, Batch).

find_more({Program, GroupCount, String, Sticky} = Task, From, Batch) ->
    case some(Program, GroupCount, String, From, Sticky, Batch) of
        {Found, false} -> {done, Found};
        {[{match, {Start, Length}, _} | _] = Found, true} ->
            Next = case Program of
                _ when Length > 0 -> Start + Length;
                {js, _, _, units} -> arc_rt_wtf8_ffi:after_unit(String, Start);
                _ -> arc_bytes_ffi:next_char_boundary(String, Start)
            end,
            {part, Found, fun() -> find_more(Task, Next, Batch) end}
    end.

parse_span(Bin) ->
    [S, L] = binary:split(Bin, <<",">>),
    {binary_to_integer(S), binary_to_integer(L)}.

parse_names(<<>>) -> [];
parse_names(Bin) ->
    [begin
         [Name, Idx] = binary:split(Entry, <<"=">>),
         {Name, binary_to_integer(Idx)}
     end || Entry <- binary:split(Bin, <<",">>, [global]), Entry =/= <<>>].
