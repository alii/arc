%% what Map and Set do with all that they hold, on tables of arc_ordered_entries_ffi
-module(arc_rt_collections_ffi).
-export([of_entries/2, of_values/2, each/5, each/6, union/2, intersection/2, difference/2,
         symmetric_difference/2, is_within/2, is_apart/2]).

-include("../arc_rt_layout.hrl").

-compile({inline, [held/1]}).

-define(HAS(K, Table), is_map_key(K, element(?ORDERED_ENTRIES, Table))).
-define(SIZE(Table), map_size(element(?ORDERED_ENTRIES, Table))).
%% a change to less than one in this many of them is made to the table as it is
-define(FEW_OF, 4).

%% What a map made from Iterable holds, when nobody could tell going through that. A copy
%% of another map has the same table, which a change to either leaves alone
of_entries(St, Iterable) ->
    case arc_rt_iteration_ffi:entries_or_table(St, Iterable) of
        {plain, Entries, St1} -> made([{arc_rt_val_ffi:map_key(K), V} || {K, V} <- Entries], St1);
        {table, Table, St1} -> {?SOME, {Table, St1}};
        observable -> ?NONE
    end.

%% the same for a set
of_values(St, Iterable) ->
    case arc_rt_iteration_ffi:values_or_table(St, Iterable, ?SETOBJ_TAG) of
        {plain, Values, St1} ->
            made([held(V) || V <- Values], St1);
        {table, Table, St1} -> {?SOME, {Table, St1}};
        observable -> ?NONE
    end.

%% -0 goes in as 0
held(V) when V == 0 -> {0, 0};
held(V) -> {arc_rt_val_ffi:map_key(V), V}.

made(Entries, St) -> {?SOME, {arc_ordered_entries_ffi:from_list(Entries), St}}.

%% calls Call with each entry of the map or set Id, the ones added on the way too
each(St, Id, Call, This, Watch) -> each(St, Id, 0, Call, This, Watch).

%% the same from the cursor From on
each(St, Id, From, Call, This, Watch) ->
    {?SOBJECT_TAG, {Tag, Table}, _, _, _, _} =
        arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)),
    case arc_ordered_entries_ffi:next_key(Table, From) of
        none -> St;
        {Next, K} ->
            V = arc_ordered_entries_ffi:value(K, Table),
            Key = case Tag of
                ?SETOBJ_TAG -> V;
                ?MAPOBJ_TAG -> arc_rt_val_ffi:map_key_value(K)
            end,
            {_, St1} = Call(St, [V, Key, This]),
            {Watch1, St2} = arc_rt_gc_ffi:between_calls(St1, Watch, [], 0),
            each(St2, Id, Next, Call, This, Watch1)
    end.

union(A, B) when ?SIZE(A) =:= 0 -> B;
union(A, B) -> with_more(A, left_out(B, A)).

%% in the order of the smaller one, or of A
intersection(A, B) when ?SIZE(A) > ?SIZE(B) -> intersection(B, A);
intersection(A, B) -> only([E || {K, _} = E <- listed(A), ?HAS(K, B)], A).

difference(A, B) when ?SIZE(B) * ?FEW_OF < ?SIZE(A) ->
    lists:foldl(fun({K, _}, Left) -> element(2, arc_ordered_entries_ffi:delete(Left, K)) end,
                A, listed(B));
difference(A, B) -> only(left_out(A, B), A).

symmetric_difference(A, B) -> with_more(difference(A, B), left_out(B, A)).

%% whether all that A has is in B
is_within(A, B) -> ?SIZE(A) =< ?SIZE(B) andalso each_is(true, A, 0, B).

is_apart(A, B) when ?SIZE(A) =< ?SIZE(B) -> each_is(false, A, 0, B);
is_apart(A, B) -> each_is(false, B, 0, A).

each_is(In, A, From, B) ->
    case arc_ordered_entries_ffi:next_key(A, From) of
        {Next, K} when ?HAS(K, B) =:= In -> each_is(In, A, Next, B);
        none -> true;
        _ -> false
    end.

listed(Table) -> arc_ordered_entries_ffi:to_list(Table, 0).

left_out(A, B) -> [E || {K, _} = E <- listed(A), not ?HAS(K, B)].

only(Some, Table) when length(Some) =:= ?SIZE(Table) -> Table;
only(Some, _) -> arc_ordered_entries_ffi:from_list(Some).

with_more(Table, More) when length(More) * ?FEW_OF < ?SIZE(Table) ->
    lists:foldl(fun({K, V}, T) -> arc_ordered_entries_ffi:insert(T, K, V) end, Table, More);
with_more(Table, More) -> arc_ordered_entries_ffi:from_list(listed(Table) ++ More).
