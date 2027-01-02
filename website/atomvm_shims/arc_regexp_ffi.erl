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
%% JS half converts to and from UTF-16 indices. As in the real FFI, an offset
%% past the end or inside a character matches nothing.
-module(arc_regexp_ffi).
-export([compile/2, find_short/5, find_few/5, find_all/7, run/6, is_well_formed/1, has_flag/2]).

-define(RS, 30).   %% U+001E record separator inside a payload

%% {{js, Pattern, Flags} | never, how many groups, [{Name, Group}]}
compile(Pattern, Flags) ->
    Script = <<"globalThis.__arcJsBridge.regexpCompile(",
               (arc_js_bridge:js_string(Pattern))/binary, ", ",
               (arc_js_bridge:js_string(Flags))/binary, ")">>,
    case arc_js_bridge:call(Script) of
        {ok, Reply} ->
            [CountBin, NamesBin] = binary:split(Reply, <<?RS>>),
            {{js, Pattern, Flags}, binary_to_integer(CountBin), parse_names(NamesBin)};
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
find({js, Pattern, Flags}, GroupCount, String, Offset, Sticky, _Checked) ->
    case is_boundary(String, Offset) of
        false ->
            no_match;
        true ->
            Script = <<"globalThis.__arcJsBridge.regexpExec(",
                       (arc_js_bridge:js_string(Pattern))/binary, ", ",
                       (arc_js_bridge:js_string(Flags))/binary, ", ",
                       (arc_js_bridge:js_string(String))/binary, ", ",
                       (integer_to_binary(Offset))/binary, ", ",
                       (atom_to_binary(Sticky))/binary, ")">>,
            case arc_js_bridge:call(Script) of
                {ok, <<"nomatch">>} ->
                    no_match;
                {ok, Reply} ->
                    [WholeBin, GroupsBin] = binary:split(Reply, <<?RS>>),
                    Groups = [parse_span(G) || G <- binary:split(GroupsBin, <<";">>, [global]), G =/= <<>>],
                    Padded = Groups ++ lists:duplicate(max(0, GroupCount - length(Groups)), {-1, 0}),
                    {match, parse_span(WholeBin), Padded};
                {error, Reason} ->
                    erlang:error({regexp_bridge_failed, Reason})
            end
    end.

%% every match from a byte offset on, the last first, up to AtMost of them
find_all(Program, GroupCount, String, From, Sticky, Checked, AtMost) ->
    find_all(Program, GroupCount, String, Sticky, Checked, AtMost, From, []).

find_all(_, _, _, _, _, 0, _, Found) -> Found;
find_all(Program, GroupCount, String, Sticky, Checked, Left, From, Found) ->
    case find(Program, GroupCount, String, From, Sticky, Checked) of
        {match, {Start, Length}, _} = Match ->
            Next = case Length of
                0 -> arc_bytes_ffi:next_char_boundary(String, Start);
                _ -> Start + Length
            end,
            find_all(Program, GroupCount, String, Sticky, Checked, Left - 1, Next,
                     [Match | Found]);
        no_match -> Found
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

is_boundary(String, Offset) when Offset < byte_size(String) ->
    binary:at(String, Offset) band 16#C0 =/= 16#80;
is_boundary(String, Offset) ->
    Offset =:= byte_size(String).
