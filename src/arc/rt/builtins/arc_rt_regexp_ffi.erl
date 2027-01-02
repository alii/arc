%% what regexp.gleam does once or more for every match
-module(arc_rt_regexp_ffi).
-export([only_last_index/1, exec_result/5, captures/2, captures/3, by_name/2]).
-export([replace_spans/4, fill_spans/4, spliced/5]).
-compile({inline, [spliced/5]}).

-include("../arc_rt_layout.hrl").

%% a regexp's own lastIndex when it has nothing else and neither reading nor writing
%% it can run code or fail, else -1
only_last_index(#{?KEY_ID(?LAST_INDEX_KEY) := {_, {?DATAPROPERTY_TAG, N, true, _, _, _}}} = Props)
  when is_integer(N), N >= 0, map_size(Props) =:= 1 -> N;
only_last_index(_) -> -1.

%% §22.2.7.2 from step 20, with no indices. Values are the match and its groups.
%% No seq handed out since is below 3, so what gets added later comes after these
exec_result(St, Values, Index, Subject, GroupsValue) ->
    Groups = case GroupsValue of
        undefined -> ?NAMED_ENTRY(?GROUPS_KEY, ?PLAIN_PROPERTY(undefined, 2));
        _ -> ?NAMED_ENTRY(?GROUPS_KEY, ?PLAIN_PROPERTY(GroupsValue, 2))
    end,
    Props = #{?KEY_ID(?INDEX_KEY) => ?NAMED_ENTRY(?INDEX_KEY, ?PLAIN_PROPERTY(Index, 0)),
              ?KEY_ID(?INPUT_KEY) => ?NAMED_ENTRY(?INPUT_KEY, ?PLAIN_PROPERTY(Subject, 1)),
              ?KEY_ID(?GROUPS_KEY) => Groups},
    {?SOBJECT_TAG, {?ARRAYOBJ_TAG, length(Values)},
     ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)), Props, [],
     {?ELEMS_DENSE, arc_tree_array_ffi:from_list(Values)}, true}.

%% Subject is a js string and the spans are in bytes
captures(_, []) -> [];
captures(Subject, Spans) -> captures(Subject, Spans, []).

captures(Subject, [Span | Spans], Rest) ->
    [capture(Subject, Span) | captures(Subject, Spans, Rest)];
captures(_, [], Rest) -> Rest.

%% a group that took no part starts at -1
capture(_, {-1, _}) -> undefined;
capture(Subject, {Start, Length}) -> arc_rt_js_string_ffi:byte_slice(Subject, Start, Length).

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

%% Text with each of the spans, which are in order, replaced by the same text, or an
%% error past Most bytes
replace_spans(Text, Spans, Replacement, Most) ->
    replace_spans(Text, Spans, Replacement, Most, 0, <<>>).

replace_spans(Text, [{match, {Start, Length}, _} | Spans], Replacement, Most, From, Acc)
  when byte_size(Acc) + Start - From + byte_size(Replacement) =< Most ->
    replace_spans(Text, Spans, Replacement, Most, Start + Length,
                  spliced(Acc, Text, From, Start, Replacement));
replace_spans(Text, [], _, Most, From, Acc) -> with_rest(Text, Most, From, Acc);
replace_spans(_, _, _, _, _, _) -> {error, nil}.

with_rest(Text, Most, From, Acc) when byte_size(Acc) + byte_size(Text) - From =< Most ->
    {ok, spliced(Acc, Text, From, byte_size(Text), <<>>)};
with_rest(_, _, _, _) -> {error, nil}.

%% Acc with Text from From to Until and then More after it
spliced(Acc, Text, From, Until, More) ->
    <<Acc/binary, (binary_part(Text, From, Until - From))/binary, More/binary>>.

%% the same with a template's segments for each match
fill_spans(Text, Spans, Segments, Most) -> fill_spans(Text, Spans, Segments, Most, 0, <<>>).

fill_spans(Text, [{match, {Start, _} = Whole, Groups} | Spans], Segments, Most, From, Acc)
  when byte_size(Acc) + Start - From =< Most ->
    fill(Segments, Text, Whole, Groups, Spans, Segments, Most,
         spliced(Acc, Text, From, Start, <<>>));
fill_spans(Text, [], _, Most, From, Acc) -> with_rest(Text, Most, From, Acc);
fill_spans(_, _, _, _, _, _) -> {error, nil}.

fill([Segment | Left], Text, {Start, Length} = Whole, Groups, Spans, Segments, Most, Acc) ->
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
                 <<Acc/binary, Piece/binary>>);
        false -> {error, nil}
    end;
fill([], Text, {Start, Length}, _, Spans, Segments, Most, Acc) ->
    fill_spans(Text, Spans, Segments, Most, Start + Length, Acc).
