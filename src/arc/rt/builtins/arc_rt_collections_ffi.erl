%% what Map and Set do with all that they hold, on tables of arc_ordered_entries_ffi
-module(arc_rt_collections_ffi).
-export([of_entries/2, of_values/2, each/5, each/6, union/2, intersection/2, difference/2,
         symmetric_difference/2, is_within/2, is_apart/2, grouped/2]).

-include("../arc_rt_layout.hrl").

-compile({inline, [held/1, entry/1]}).

%% a change to less than one in this many of them is made to the table as it is
-define(FEW_OF, 4).

%% What a map made from Iterable holds, when nobody could tell going through that. A copy
%% of another map has the same table, which a change to either leaves alone
of_entries(St, Iterable) ->
    case arc_rt_iteration_ffi:entries_or_table(St, Iterable) of
        {plain, Entries, St1} -> made([entry(E) || E <- Entries], St1);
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

held(V) when is_integer(V) -> {V, V};
%% -0 goes in as 0
held(V) when V == 0 -> {0, 0};
held(V) -> {arc_rt_val_ffi:map_key(V), V}.

entry({K, _} = Entry) when is_integer(K) -> Entry;
entry({K, V}) -> {arc_rt_val_ffi:map_key(K), V}.

made(Entries, St) -> {?SOME, {arc_ordered_entries_ffi:from_list(Entries), St}}.

%% calls Call with each entry of the map or set Id, the ones added on the way too
each(St, Id, Call, This, Watch) ->
    element(2, ?COUNTED(St, St1, {undefined, each(St1, Id, 0, Call, This, Watch)})).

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

union(A, B) ->
    case ?TABLE_SIZE(A) of
        0 -> B;
        _ -> with_more(A, left_out(B, A))
    end.

%% in the order of the smaller one, or of A
intersection(A, B) ->
    {Less, More} = case ?TABLE_SIZE(A) =< ?TABLE_SIZE(B) of
        true -> {A, B};
        false -> {B, A}
    end,
    only([E || {K, _} = E <- listed(Less), ?TABLE_HAS(K, More)], Less).

difference(A, B) ->
    case ?TABLE_SIZE(B) * ?FEW_OF < ?TABLE_SIZE(A) of
        true ->
            lists:foldl(fun({K, _}, Left) ->
                            element(2, arc_ordered_entries_ffi:delete(Left, K))
                        end, A, listed(B));
        false -> only(left_out(A, B), A)
    end.

symmetric_difference(A, B) -> with_more(difference(A, B), left_out(B, A)).

%% whether all that A has is in B
is_within(A, B) -> ?TABLE_SIZE(A) =< ?TABLE_SIZE(B) andalso each_is(true, A, 0, B).

is_apart(A, B) ->
    case ?TABLE_SIZE(A) =< ?TABLE_SIZE(B) of
        true -> each_is(false, A, 0, B);
        false -> each_is(false, B, 0, A)
    end.

each_is(In, A, From, B) ->
    case arc_ordered_entries_ffi:next_key(A, From) of
        none -> true;
        {Next, K} -> (?TABLE_HAS(K, B)) =:= In andalso each_is(In, A, Next, B)
    end.

listed(Table) -> arc_ordered_entries_ffi:to_list(Table, 0).

left_out(A, B) -> [E || {K, _} = E <- listed(A), not (?TABLE_HAS(K, B))].

only(Some, Table) ->
    case length(Some) =:= ?TABLE_SIZE(Table) of
        true -> Table;
        false -> arc_ordered_entries_ffi:from_list(Some)
    end.

with_more(Table, More) ->
    case length(More) * ?FEW_OF < ?TABLE_SIZE(Table) of
        true ->
            lists:foldl(fun({K, V}, T) -> arc_ordered_entries_ffi:insert(T, K, V) end, Table, More);
        false -> arc_ordered_entries_ffi:from_list(listed(Table) ++ More)
    end.

%% helpers.grouped. KeyOf is asked once for each key that looks different. When two of them
%% turn out to be the same, as 1 and "1" are to an object, it's asked for every item
grouped(Held, KeyOf) ->
    Groups = [{KeyOf(Key), Group} || {Key, Group} <- maps:to_list(by_key(Held, 0, #{}))],
    case length(Groups) =:= map_size(maps:from_list(Groups)) of
        true -> in_turn(Groups);
        false -> in_turn(maps:to_list(by_key(with_keys(Held, KeyOf), 0, #{})))
    end.

%% from the last item to the first, so what was seen last came first
by_key([Item, Key | Held], Seen, Groups) ->
    case Groups of
        #{Key := {_, Items}} -> by_key(Held, Seen + 1, Groups#{Key := {Seen, [Item | Items]}});
        _ -> by_key(Held, Seen + 1, Groups#{Key => {Seen, [Item]}})
    end;
by_key([], _, Groups) -> Groups.

with_keys([Item, Key | Held], KeyOf) -> [Item, KeyOf(Key) | with_keys(Held, KeyOf)];
with_keys([], _) -> [].

in_turn(Groups) ->
    Latest = lists:sort(fun({_, {A, _}}, {_, {B, _}}) -> A >= B end, Groups),
    [{Key, Items} || {Key, {_, Items}} <- Latest].
