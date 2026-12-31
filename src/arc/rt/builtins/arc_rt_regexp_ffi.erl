%% what regexp.gleam does once or more for every match
-module(arc_rt_regexp_ffi).
-export([last_index/1, exec_result/7, captures/2, replace_spans/3]).

-include("../arc_rt_layout.hrl").

-define(PLAIN_ENTRY(Key, V, Seq), ?KEY_ID(Key) => ?NAMED_ENTRY(Key, ?PLAIN_PROPERTY(V, Seq))).

%% a regexp's own lastIndex when reading it can run nobody's code, else -1
last_index(#{?KEY_ID(?LAST_INDEX_KEY) := {_, {?DATAPROPERTY_TAG, N, _, _, _, _}}})
  when is_integer(N), N >= 0 -> N;
last_index(_) -> -1.

%% §22.2.7.2 from step 20, with no indices. Subject is a js string and the
%% spans are in bytes
exec_result(St, Subject, Whole, Groups, Index, GroupsValue, Seq) ->
    Values = [capture(Subject, Whole) | captures(Subject, Groups)],
    Props = #{?PLAIN_ENTRY(?INDEX_KEY, Index, Seq),
              ?PLAIN_ENTRY(?INPUT_KEY, Subject, Seq + 1),
              ?PLAIN_ENTRY(?GROUPS_KEY, GroupsValue, Seq + 2)},
    {?SOBJECT_TAG, {?ARRAYOBJ_TAG, length(Values)},
     ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, element(?AGENT_REALM, St)), Props, [],
     {?ELEMS_DENSE, arc_tree_array_ffi:from_list(Values)}, true}.

captures(Subject, [Span | Spans]) -> [capture(Subject, Span) | captures(Subject, Spans)];
captures(_, []) -> [].

%% a group that took no part starts at -1
capture(_, {-1, _}) -> undefined;
capture(Subject, {Start, Length}) -> arc_rt_js_string_ffi:byte_slice(Subject, Start, Length).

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
