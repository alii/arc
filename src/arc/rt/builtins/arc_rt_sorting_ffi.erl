%% sorts by the vm's own order of terms
-module(arc_rt_sorting_ffi).
-export([plain/1, text_key/2, by_text/1, merge/7]).

-include("../arc_rt_layout.hrl").
-compile({inline, [digits_key/1, number/1]}).

%% {sorted, in the order of their text}, or {unsorted, Items} when some are neither
%% all strings nor all whole numbers
plain([V | _] = Items) when is_binary(V) ->
    case lists:all(fun is_binary/1, Items) of
        true -> {sorted, lists:sort(Items)};
        false -> {unsorted, Items}
    end;
plain([V | _] = Items) when is_integer(V) ->
    case are_whole(Items) of
        true -> {sorted, numbers_of(lists:sort(keys(Items)))};
        false -> {unsorted, Items}
    end;
plain(Items) -> {unsorted, Items}.

%% A whole number of up to 16 digits stands in the order of its text by these digits
%% followed by zeros and how many they are, all in a small integer
-define(DIGITS, 10000000000000000).
-define(BELOW_0, 400000000000000000).
-define(KEY(N, Digits, Scale), N * (Scale * 32) + Digits).
%% what makes 16 digits of a number, by how many it has
-define(SCALES, {1000000000000000, 100000000000000, 10000000000000, 1000000000000,
                 100000000000, 10000000000, 1000000000, 100000000,
                 10000000, 1000000, 100000, 10000, 1000, 100, 10, 1}).

are_whole([N | Ns]) when is_integer(N), N > -?DIGITS, N < ?DIGITS -> are_whole(Ns);
are_whole(Rest) -> Rest =:= [].

keys([N | Ns]) when N < 0 -> [digits_key(-N) - ?BELOW_0 | keys(Ns)];
keys([N | Ns]) -> [digits_key(N) | keys(Ns)];
keys([]) -> [].

numbers_of([Key | Keys]) -> [number(Key) | numbers_of(Keys)];
numbers_of([]) -> [].

digits_key(N) when N < 10 -> ?KEY(N, 1, 1000000000000000);
digits_key(N) when N < 100 -> ?KEY(N, 2, 100000000000000);
digits_key(N) when N < 1000 -> ?KEY(N, 3, 10000000000000);
digits_key(N) when N < 10000 -> ?KEY(N, 4, 1000000000000);
digits_key(N) when N < 100000 -> ?KEY(N, 5, 100000000000);
digits_key(N) when N < 1000000 -> ?KEY(N, 6, 10000000000);
digits_key(N) when N < 10000000 -> ?KEY(N, 7, 1000000000);
digits_key(N) when N < 100000000 -> ?KEY(N, 8, 100000000);
digits_key(N) when N < 1000000000 -> ?KEY(N, 9, 10000000);
digits_key(N) when N < 10000000000 -> ?KEY(N, 10, 1000000);
digits_key(N) when N < 100000000000 -> ?KEY(N, 11, 100000);
digits_key(N) when N < 1000000000000 -> ?KEY(N, 12, 10000);
digits_key(N) when N < 10000000000000 -> ?KEY(N, 13, 1000);
digits_key(N) when N < 100000000000000 -> ?KEY(N, 14, 100);
digits_key(N) when N < 1000000000000000 -> ?KEY(N, 15, 10);
digits_key(N) -> ?KEY(N, 16, 1).

number(Key) when Key < 0 -> -(((Key + ?BELOW_0) bsr 5) div element((Key + ?BELOW_0) band 31, ?SCALES));
number(Key) -> (Key bsr 5) div element(Key band 31, ?SCALES).

%% what to sort a value by, whose bytes have the order of the units of its text
text_key(St, V) when is_binary(V) -> {V, St};
text_key(St, {?STR_TAG, Text, _, {_, _}}) -> {arc_rt_wtf8_ffi:sort_key(Text), St};
text_key(St, {?STR_TAG, Text, _, _}) -> {Text, St};
text_key(St, V) when ?IS_HANDLE(V) ->
    {S, St1} = arc_rt_val_ffi:to_js_string(St, V),
    text_key(St1, S);
text_key(St, V) -> arc_rt_val_ffi:to_string(St, V).
by_text(Pairs) -> [Value || {_, Value} <- lists:keysort(1, Pairs)].

%% calls of the comparator between two looks at whether to collect
-define(STRETCH, 256).

%% The later item goes first to the comparator, as in other engines. One that never gives
%% 0, such as (a, b) => a < b ? -1 : 1, then keeps equal items in order
merge(St, Left, Right, Ascending, Compare, Acc, Watch) ->
    merge(St, Left, Right, Ascending, Compare, Acc, Watch, ?STRETCH).

merge(St, [L | Ls] = Left, [R | Rs] = Right, Ascending, Compare, Acc, Watch, Rounds)
  when Rounds > 0 ->
    {Res, St1} = Compare(St, [R, L]),
    {InOrder, St2} = if
        ?IS_NUM(Res) -> {Res >= 0, St1};
        true -> 'arc@rt@builtins@sorting':is_in_order(St1, Res)
    end,
    case InOrder of
        Ascending -> merge(St2, Ls, Right, Ascending, Compare, [L | Acc], Watch, Rounds - 1);
        _ -> merge(St2, Left, Rs, Ascending, Compare, [R | Acc], Watch, Rounds - 1)
    end;
merge(St, [], Right, _, _, Acc, Watch, _) -> {lists:reverse(Right, Acc), Watch, St};
merge(St, Left, [], _, _, Acc, Watch, _) -> {lists:reverse(Left, Acc), Watch, St};
merge(St, Left, Right, Ascending, Compare, Acc, Watch, 0) ->
    %% all that is being sorted was there before the watch began
    {Watch1, St1} = arc_rt_gc_ffi:between_calls(St, Watch, [], 0),
    merge(St1, Left, Right, Ascending, Compare, Acc, Watch1, ?STRETCH).
