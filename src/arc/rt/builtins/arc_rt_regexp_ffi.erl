%% what regexp.gleam does once or more for every match
-module(arc_rt_regexp_ffi).
-export([last_index/1, exec_result/5, captures/2, by_name/2, replace_spans/3]).

-include("../arc_rt_layout.hrl").

%% a regexp's own lastIndex when reading it can run nobody's code, else -1
last_index(#{?KEY_ID(?LAST_INDEX_KEY) := {_, {?DATAPROPERTY_TAG, N, _, _, _, _}}})
  when is_integer(N), N >= 0 -> N;
last_index(_) -> -1.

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
captures(Subject, [Span | Spans]) -> [capture(Subject, Span) | captures(Subject, Spans)];
captures(_, []) -> [].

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

%% Text with each of the spans, which are in order, replaced by the same text
replace_spans(Text, Spans, Replacement) -> replace_spans(Text, Spans, Replacement, 0, <<>>).

replace_spans(Text, [{match, {Start, Length}, _} | Spans], Replacement, From, Acc) ->
    Kept = Start - From,
    <<_:From/binary, Before:Kept/binary, _/binary>> = Text,
    replace_spans(Text, Spans, Replacement, Start + Length,
                  <<Acc/binary, Before/binary, Replacement/binary>>);
replace_spans(Text, [], _, From, Acc) ->
    <<_:From/binary, Rest/binary>> = Text,
    <<Acc/binary, Rest/binary>>.
