-module(arc_rt_gc_ffi).
-export([push_refs/2, push_props_refs/2,
         cell_refs/2, diff_cells/3, diff_refs/3, diffed/1, mark/4, mark_by_key/4,
         is_marked/2, with_mark/2, push_marked/2, live_entries/3, between_calls/4, lend/2]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-define(EPHEMERON, ephemeron).

%% so many that a list of them would weigh
-define(FEW_PROPS, 1024).

%% mostly there is nothing to do yet
between_calls(St, {?WATCH_TAG, _, NextAt, GcAt, _, _} = Watch, Held, Count)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    if
        element(?AGENT_NEXT_ID, St) < NextAt, element(?AGENT_GC_AT, St) =:= GcAt -> {Watch, St};
        true -> 'arc@rt@gc':between_calls_when_near(St, Watch, Held, Count)
    end.

%% as arc@rt@gc:is_due_in_run has it
lend(St, Began) ->
    GcAt = element(?AGENT_GC_AT, St),
    Due = if
        GcAt > Began + ?NESTED_ROOM; Began - GcAt >= ?NESTED_ROOM -> GcAt;
        true -> Began + ?NESTED_ROOM
    end,
    {lent, ?SET_AGENT(?AGENT_CELLS, St, none), element(?AGENT_CELLS, St),
     element(?AGENT_NEXT_ID, St), Due}.

%% walks fun env too so closures keep captured handles alive
push_refs(Id, Acc) when ?IS_HANDLE(Id) -> [Id | Acc];
push_refs(F, Acc) when is_function(F) ->
    {env, Env} = erlang:fun_info(F, env),
    lists:foldl(fun push_refs/2, Acc, Env);
push_refs({untraced, _}, Acc) -> Acc;
%% compiled code holds primitives only
push_refs(T, Acc) when tuple_size(T) =:= ?FUNCTEMPLATE_SIZE,
                       element(1, T) =:= ?FUNCTEMPLATE_TAG ->
    Acc;
push_refs(T, Acc) when is_tuple(T) -> push_tuple_refs(T, tuple_size(T), Acc);
push_refs([H | T], Acc) -> push_refs(T, push_refs(H, Acc));
push_refs(M, Acc) when is_map(M) -> push_map_refs(maps:next(maps:iterator(M)), Acc);
push_refs(_, Acc) -> Acc.

push_tuple_refs(_, 0, Acc) -> Acc;
push_tuple_refs(T, I, Acc) -> push_tuple_refs(T, I - 1, push_refs(element(I, T), Acc)).

push_map_refs({K, V, Rest}, Acc) ->
    push_map_refs(?NEXT_ENTRY(Rest), val(V, 0, val(K, 0, Acc)));
push_map_refs(none, Acc) -> Acc.

push_props_refs(Props, Acc) when map_size(Props) > ?FEW_PROPS ->
    push_entry_refs(maps:next(maps:iterator(Props)), Acc);
push_props_refs(Props, Acc) -> push_prop_list_refs(maps:values(Props), Acc).

push_entry_refs({_, [V | _], Rest}, Acc) ->
    push_entry_refs(?NEXT_ENTRY(Rest), val(V, 0, Acc));
push_entry_refs({_, Entry, Rest}, Acc) ->
    push_entry_refs(?NEXT_ENTRY(Rest), push_prop_list_refs([Entry], Acc));
push_entry_refs(none, Acc) -> Acc.

push_prop_list_refs([[V | _] | T], Acc) -> push_prop_list_refs(T, val(V, 0, Acc));
push_prop_list_refs([{_, V, _} | T], Acc) -> push_prop_list_refs(T, val(V, 0, Acc));
push_prop_list_refs([{_, {?ACCESSORPROPERTY_TAG, G, S, _, _, _}} | T], Acc) ->
    push_prop_list_refs(T, push_refs(G, push_refs(S, Acc)));
push_prop_list_refs([{?MOVED, _, _, Entry} | T], Acc) -> push_prop_list_refs([Entry | T], Acc);
push_prop_list_refs([], Acc) -> Acc.

%% refs of a cell as the arena has it
cell_refs(Cell, Acc) when ?IS_SHAPED(Cell) ->
    shaped(Cell, 0, proto(?SHAPED_PROTO(Cell), 0, Acc));
cell_refs(Cell, Acc) -> 'arc@rt@gc':push_cell_refs(Cell, Acc).

%% diff_refs for two cells
diff_cells(Old, New, Acc) when ?IS_SHAPED(New) ->
    case ?IS_SHAPED(Old) of
        true -> diff_values(tl(tuple_to_list(Old)), tl(tuple_to_list(New)), Acc);
        false -> cell_refs(New, Acc)
    end;
diff_cells(Old, New, Acc) -> diff_refs(Old, New, Acc).

diff_values([V | Old], [V | New], Acc) -> diff_values(Old, New, Acc);
%% an opaque object can have a long array there
diff_values([O | Old], [V | New], Acc) when is_tuple(V) ->
    diff_values(Old, New, diff_changed(O, V, Acc));
diff_values([_ | Old], [V | New], Acc) -> diff_values(Old, New, push_refs(V, Acc));
diff_values(_, New, Acc) -> push_refs(New, Acc).

%% refs in the parts of New that differ from Old; =:= is cheap on shared parts.
%% A negative number among them, which is no cell, is how much it went through
%% to find them
diff_refs(Old, New, Acc) ->
    case Old =:= New of
        true -> Acc;
        false -> diff_changed(Old, New, Acc)
    end.

diff_changed(_, Id, Acc) when ?IS_HANDLE(Id) -> [Id | Acc];
diff_changed(_, {untraced, _}, Acc) -> Acc;
diff_changed(_, New, Acc) when tuple_size(New) =:= ?FUNCTEMPLATE_SIZE,
                               element(1, New) =:= ?FUNCTEMPLATE_TAG ->
    Acc;
%% the order has only keys the entries have too
diff_changed({Form, Old, _, _, _, _}, {Form, New, _, _, _, _}, Acc)
  when Form =:= ?APPENDED_TAG; Form =:= ?ORDERED_TAG ->
    diff_refs(Old, New, Acc);
diff_changed(Old, New, Acc) when is_tuple(Old), is_tuple(New),
                          tuple_size(Old) =:= tuple_size(New) ->
    diff_tuple(Old, New, tuple_size(New), Acc);
%% an improper list has no length, and is left to the last clause
diff_changed([_ | _] = Old, [_ | _] = New, Acc) when length(Old) > 0, length(New) > 0 ->
    Length = length(New),
    diff_list(Old, New, Length - length(Old), Length, Acc);
diff_changed(Old, New, Acc) when is_map(Old), is_map(New) ->
    diff_map(maps:next(maps:iterator(New)), Old, [-map_size(New) - 1 | Acc]);
diff_changed(_, New, Acc) -> push_refs(New, Acc).

diff_map({K, V, Rest}, Old, Acc) ->
    Acc1 = case Old of
        #{K := V} -> Acc;
        #{K := OV} -> diff_changed(OV, V, Acc);
        _ -> push_refs(V, push_refs(K, Acc))
    end,
    diff_map(?NEXT_ENTRY(Rest), Old, Acc1);
diff_map(none, _, Acc) -> Acc.

%% a list mostly grows or shrinks at the front, and then is only measured, which
%% is far quicker than going through it
diff_list(Old, New, Added, Length, Acc) ->
    Shared = if Added > 0 -> lists:nthtail(Added, New) =:= Old;
                Added < 0 -> lists:nthtail(-Added, Old) =:= New;
                true -> false
             end,
    case Shared of
        true -> push_first(New, Added, [-(Length bsr 3) - 1 | Acc]);
        false -> diff_pairs(Old, New, [-Length | Acc])
    end.

push_first([H | T], Count, Acc) when Count > 0 -> push_first(T, Count - 1, push_refs(H, Acc));
push_first(_, _, Acc) -> Acc.

diff_pairs([OH | OT], [NH | NT], Acc) -> diff_pairs(OT, NT, diff_refs(OH, NH, Acc));
diff_pairs(_, New, Acc) -> push_refs(New, Acc).

diffed(Roots) -> diffed(Roots, 0).

diffed([N | Roots], Sum) when N < 0 -> diffed(Roots, Sum - N);
diffed([_ | Roots], Sum) -> diffed(Roots, Sum);
diffed([], Sum) -> Sum.

diff_tuple(_, _, 0, Acc) -> Acc;
diff_tuple(O, N, I, Acc) ->
    diff_tuple(O, N, I - 1, diff_refs(element(I, O), element(I, N), Acc)).

%% marks what Roots reach among the ids from W up, as {Marks, their weight, the weak
%% containers among them onto Weak, one past the highest}. Marks holds a word of
%% bits for each run of ids that has any; cells made together point at each
%% other, so the word last written rides along outside the map. A root may be no cell, as
%% a number a cell keeps for itself can look like an id
mark(Cells, Roots, W, Weak) -> summed(W, reach(Roots, Cells, W, #{}, 0, Weak)).

%% the same, save that a weak map's value is reached only once its key is. Weak
%% names the weak containers below W, whose values are not among the roots
mark_by_key(Cells, Roots, W, Weak) ->
    summed(W, by_key(Weak, [], Cells, W, reach(Roots, Cells, W, #{}, 0, {by_key, []}))).

summed(W, {Marks, N, Weak}) -> {Marks, N, Weak, max(W, past_highest(Marks))}.

by_key([], Seen, _, _, {Marks, N, {by_key, []}}) -> {Marks, N, Seen};
by_key(Before, Seen, Cells, W, {Marks, N, {by_key, Found}}) ->
    Weak = joined(Found, Before),
    {Ids, Cells1} = lists:foldl(
        fun(Id, Acc) -> weak_values(arc_rt_arena_ffi:probe(Id, Cells), W, Marks, Acc) end,
        {[], Cells}, Weak),
    by_key([], joined(Weak, Seen), Cells1, W, reach(Ids, Cells1, W, Marks, N, {by_key, []})).

%% ++ copies its first list even if the second is empty
joined(Ids, []) -> Ids;
joined(Ids, More) -> Ids ++ More.

%% a key that isn't marked yet gets what its values point at put next to its cell
weak_values({?EPHEMERON, _, Cell}, W, Marks, Acc) -> weak_values(Cell, W, Marks, Acc);
weak_values({?SOBJECT_TAG, {?WEAKMAPOBJ_TAG, Entries}, _, _, _, _}, W, Marks, Acc) ->
    maps:fold(
        fun(Key, V, {Ids, Cells}) ->
            case val(V, W, []) of
                [] -> {Ids, Cells};
                Refs -> weak_value(Key, Refs, W, Marks, Ids, Cells)
            end
        end, Acc, Entries);
weak_values(_, _, _, Acc) -> Acc.

weak_value(Id, Refs, W, Marks, Ids, Cells) when ?IS_HANDLE(Id), Id >= W ->
    case is_marked(Id, Marks) of
        true -> {Refs ++ Ids, Cells};
        false ->
            case arc_rt_arena_ffi:probe(Id, Cells) of
                ?STORE_FREE_CELL -> {Ids, Cells};
                {?EPHEMERON, Refs1, Cell} ->
                    {Ids, arc_rt_arena_ffi:set(Id, {?EPHEMERON, Refs ++ Refs1, Cell}, Cells)};
                Cell -> {Ids, arc_rt_arena_ffi:set(Id, {?EPHEMERON, Refs, Cell}, Cells)}
            end
    end;
weak_value(_, Refs, _, _, Ids, Cells) -> {Refs ++ Ids, Cells}.

reach(Ids, Cells, W, Marks, N, Weak) -> mark(Ids, Cells, W, -1, 0, Marks, N, Weak).

mark([Id | Rest], Cells, W, Ix, Bits, Marks, N, Weak) when ?IS_CELL_ID(Id), Id >= W ->
    Bit = 1 bsl (Id band ?MARK_MASK),
    case ?MARK_NO(Id) of
        Ix when Bits band Bit =/= 0 -> mark(Rest, Cells, W, Ix, Bits, Marks, N, Weak);
        Ix -> visit(Id, Rest, Cells, W, Ix, Bits bor Bit, Marks, N, Weak);
        Ix1 ->
            case Marks of
                #{Ix1 := Bits1} when Bits1 band Bit =/= 0 ->
                    mark(Rest, Cells, W, Ix, Bits, Marks, N, Weak);
                #{Ix1 := Bits1} ->
                    visit(Id, Rest, Cells, W, Ix1, Bits1 bor Bit, Marks#{Ix => Bits}, N, Weak);
                _ -> visit(Id, Rest, Cells, W, Ix1, Bit, Marks#{Ix => Bits}, N, Weak)
            end
    end;
mark([{Shift, Node, I} | Rest], Cells, W, Ix, Bits, Marks, N, Weak) ->
    mark(part(Shift, Node, I, W, Rest), Cells, W, Ix, Bits, Marks, N, Weak);
mark([_ | Rest], Cells, W, Ix, Bits, Marks, N, Weak) ->
    mark(Rest, Cells, W, Ix, Bits, Marks, N, Weak);
mark([], _, _, Ix, Bits, Marks, N, Weak) -> {maps:remove(-1, Marks#{Ix => Bits}), N, Weak}.

visit(Id, Rest, Cells, W, Ix, Bits, Marks, N, Weak) ->
    case arc_rt_arena_ffi:probe(Id, Cells) of
        {?SBOX_TAG, V} -> mark(val(V, W, Rest), Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {?SARRAY_TAG, Items, Proto} = Cell ->
            mark(dense(Items, W, proto(Proto, W, Rest)), Cells, W, Ix, Bits, Marks,
                 N + weight(Cell), Weak);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, Proto, Props, {?ELEMS_DENSE, Els}, _} = Cell
          when Props =:= #{} ->
            mark(dense(Els, W, proto(Proto, W, Rest)), Cells, W, Ix, Bits, Marks,
                 N + weight(Cell), Weak);
        {?SOBJECT_TAG, Kind, Proto, Props, ?ELEMS_NONE, _} when ?IS_PLAIN_KIND(Kind) ->
            Rest1 = push_props_refs(Props, proto(Proto, W, Rest)),
            mark(Rest1, Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {?SOBJECT_TAG, Kind, Proto, Props, {?ELEMS_DENSE, Els}, _} = Cell
          when ?IS_PLAIN_KIND(Kind) ->
            Rest1 = push_props_refs(Props, proto(Proto, W, Rest)),
            mark(dense(Els, W, Rest1), Cells, W, Ix, Bits, Marks, N + weight(Cell), Weak);
        {?SOBJECT_TAG, Kind, Proto, Props, {?ELEMS_SPARSE, Els}, _} when ?IS_PLAIN_KIND(Kind) ->
            Rest1 = push_props_refs(Props, proto(Proto, W, Rest)),
            mark(vals(maps:values(Els), W, Rest1), Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {?SCLOSURE_TAG, _, Env, Home, Unit} ->
            Rest1 = proto(Home, W, val(element(?UNIT_REALM, Unit), W, Rest)),
            mark(slots(Env, W, Rest1), Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {?SARGUMENTS_TAG, Items, Callee, _} = Cell ->
            mark(dense(Items, W, val(Callee, W, Rest)), Cells, W, Ix, Bits, Marks,
                 N + weight(Cell), Weak);
        {?SPROMISE_TAG, ?STAGE_PENDING, Proto, Reactions} ->
            mark(push_refs(Reactions, proto(Proto, W, Rest)), Cells, W, Ix, Bits, Marks, N + 1,
                 Weak);
        {?SPROMISE_TAG, _, Proto, V} ->
            mark(val(V, W, proto(Proto, W, Rest)), Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {?STYPEDARRAY_TAG, Buf, _, _, _, Proto} ->
            mark(val(Buf, W, val(Proto, W, Rest)), Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {?SBUFFER_TAG, _, Proto} ->
            mark(val(Proto, W, Rest), Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {{?OPAQUE_SHAPE, _, _, _}, _, {?VEC_TAG, Size, _, _, _, _} = Vec} ->
            mark(dense(Vec, W, Rest), Cells, W, Ix, Bits, Marks, N + 1 + (Size bsr ?ELEMENTS_PER_CELL_BITS),
                 Weak);
        Cell when ?IS_SHAPED(Cell) ->
            Rest1 = proto(?SHAPED_PROTO(Cell), W, Rest),
            mark(shaped(Cell, W, Rest1), Cells, W, Ix, Bits, Marks, N + shaped_weight(Cell), Weak);
        ?STORE_FREE_CELL -> mark(Rest, Cells, W, Ix, Bits, Marks, N + 1, Weak);
        {?EPHEMERON, Refs, Cell} ->
            visit_other(Id, Cell, Refs ++ Rest, Cells, W, Ix, Bits, Marks, N, Weak);
        Cell -> visit_other(Id, Cell, Rest, Cells, W, Ix, Bits, Marks, N, Weak)
    end.

visit_other(Id, {?SOBJECT_TAG, {?WEAKREFOBJ_TAG, _}, Proto, Props, ?ELEMS_NONE, _}, Rest, Cells, W,
            Ix, Bits, Marks, N, Weak) ->
    Weak1 = case Weak of
        {by_key, Ids} -> {by_key, [Id | Ids]};
        Ids -> [Id | Ids]
    end,
    mark(push_props_refs(Props, proto(Proto, W, Rest)), Cells, W, Ix, Bits, Marks, N + 1, Weak1);
visit_other(Id, Cell, Rest, Cells, W, Ix, Bits, Marks, N, Weak) ->
    {Strong, Weak1} = case 'arc@rt@gc':is_weak_cell(Cell) of
        false -> {Cell, Weak};
        true ->
            case Weak of
                {by_key, Ids} -> {'arc@rt@gc':without_weak(Cell), {by_key, [Id | Ids]}};
                Ids -> {Cell, [Id | Ids]}
            end
    end,
    Rest1 = cell_refs(Strong, Rest),
    mark(Rest1, Cells, W, Ix, Bits, Marks, N + weight(Cell), Weak1).

%% in cells, as arc_rt_store_ffi counts them when they are made
weight({?SARRAY_TAG, {?VEC_TAG, Size, _, _, _, _}, _}) ->
    1 + (Size bsr ?ELEMENTS_PER_CELL_BITS);
weight({?SARGUMENTS_TAG, {?VEC_TAG, Size, _, _, _, _}, _, _}) ->
    1 + (Size bsr ?ELEMENTS_PER_CELL_BITS);
weight({?SOBJECT_TAG, {Tag, Table}, _, _, _, _})
  when Tag =:= ?MAPOBJ_TAG, not ?IS_FEW(Table); Tag =:= ?SETOBJ_TAG, not ?IS_FEW(Table) ->
    1 + (map_size(element(?ORDERED_ENTRIES, Table)) bsr (?ELEMENTS_PER_CELL_BITS - 2));
weight({?SOBJECT_TAG, _, _, _, {?ELEMS_DENSE, {?VEC_TAG, Size, _, _, _, _}}, _}) ->
    1 + (Size bsr ?ELEMENTS_PER_CELL_BITS);
weight({?SOBJECT_TAG, _, _, _, {?ELEMS_SHIFTED, _, Slots}, _}) ->
    1 + (arc_tree_array_ffi:size(Slots) bsr ?ELEMENTS_PER_CELL_BITS);
weight({?SOBJECT_TAG, _, _, Props, Elems, _}) when ?MAY_BE_LARGE(Props, Elems) ->
    1 + (arc_rt_store_ffi:much_in(Props, Elems) bsr ?ELEMENTS_PER_CELL_BITS);
weight(_) -> 1.

%% only an opaque object can have much
shaped_weight(Cell) when tuple_size(element(1, Cell)) =:= 2 -> 1;
shaped_weight({_, _, {untraced, Vec}}) -> untraced_weight(Vec);
shaped_weight({_, _, _, {untraced, Vec}}) -> untraced_weight(Vec);
shaped_weight(_) -> 1.

untraced_weight({?VEC_TAG, Size, _, _, _, _}) -> 1 + (Size bsr ?ELEMENTS_PER_CELL_BITS);
untraced_weight(_) -> 1.

proto({?SOME, Id}, W, Acc) when Id >= W -> [Id | Acc];
proto(_, _, Acc) -> Acc.

-compile({inline, [proto/3, val/3, weight/1, shaped_weight/1]}).
val(Id, W, Acc) when ?IS_HANDLE(Id), Id >= W -> [Id | Acc];
val({?STR_TAG, _, _, _}, _, Acc) -> Acc;
val(V, _, Acc) when is_integer(V); is_atom(V); is_binary(V); is_float(V) -> Acc;
val(V, _, Acc) -> push_refs(V, Acc).

slots({}, _, Acc) -> Acc;
slots({A}, W, Acc) -> val(A, W, Acc);
slots({A, B}, W, Acc) -> val(A, W, val(B, W, Acc));
slots({A, B, C}, W, Acc) -> val(A, W, val(B, W, val(C, W, Acc)));
slots({A, B, C, D}, W, Acc) -> val(A, W, val(B, W, val(C, W, val(D, W, Acc))));
slots(Slots, W, Acc) -> vals(tuple_to_list(Slots), W, Acc).

shaped({_, _}, _, Acc) -> Acc;
shaped({_, _, A}, W, Acc) -> val(A, W, Acc);
shaped({_, _, A, B}, W, Acc) -> val(A, W, val(B, W, Acc));
shaped({_, _, A, B, C}, W, Acc) -> val(A, W, val(B, W, val(C, W, Acc)));
shaped({_, _, A, B, C, D}, W, Acc) -> val(A, W, val(B, W, val(C, W, val(D, W, Acc))));
shaped(Cell, W, Acc) -> vals(?SLOT_VALUES(Cell), W, Acc).

vals([V | Vs], W, Acc) -> vals(Vs, W, val(V, W, Acc));
vals([], _, Acc) -> Acc.

%% an array can hold more than all else there is to mark, so a long one goes on the
%% list as {Shift, Node, I}, a part of its trie with the kids after I done. Going
%% backwards suits vals/3, which ends up with the last value first
dense({?VEC_TAG, _, _, _, _, _} = Vec, W, Acc) ->
    {Shift, Root} = arc_tree_array_ffi:settled(Vec),
    part(Shift, Root, tuple_size(Root), W, Acc);
dense(Flat, W, Acc) -> slots(Flat, W, Acc).

part(0, Leaf, _, W, Acc) -> vals(tuple_to_list(Leaf), W, Acc);
part(_, _, 0, _, Acc) -> Acc;
part(Shift, Node, I, W, Acc) ->
    Acc1 = [{Shift, Node, I - 1} | Acc],
    case element(I, Node) of
        Leaf when Shift =:= ?LEAF_BITS, is_tuple(Leaf) -> vals(tuple_to_list(Leaf), W, Acc1);
        Kid when is_tuple(Kid) -> [{Shift - ?LEAF_BITS, Kid, tuple_size(Kid)} | Acc1];
        _ -> part(Shift, Node, I - 1, W, Acc)
    end.

past_highest(Marks) when map_size(Marks) =:= 0 -> ?FIRST_ID;
past_highest(Marks) ->
    Ix = lists:max(maps:keys(Marks)),
    ?MARKS_FROM(Ix) + width(map_get(Ix, Marks), 0).

width(0, N) -> N;
width(Bits, N) -> width(Bits bsr 1, N + 1).

%% most of the time none are dead. The table stays as it is then, since a new one would take
%% as much memory again
live_entries(Entries, W, Marks) ->
    Dead = maps:fold(
        fun(Id, _, Ids) ->
            case is_dead(Id, W, Marks) of
                true -> [Id | Ids];
                false -> Ids
            end
        end, [], Entries),
    case length(Dead) > map_size(Entries) div 2 of
        true -> maps:filter(fun(Id, _) -> not is_dead(Id, W, Marks) end, Entries);
        false -> lists:foldl(fun maps:remove/2, Entries, Dead)
    end.

with_mark(Id, Marks) ->
    Ix = ?MARK_NO(Id),
    Bit = 1 bsl (Id band ?MARK_MASK),
    case Marks of
        #{Ix := Bits} -> Marks#{Ix := Bits bor Bit};
        _ -> Marks#{Ix => Bit}
    end.

push_marked(Marks, Acc) ->
    maps:fold(fun(Ix, Bits, Ids) -> ids_from(?MARKS_FROM(Ix), Bits, Ids) end, Acc, Marks).

ids_from(_, 0, Acc) -> Acc;
ids_from(Id, Bits, Acc) when Bits band 1 =:= 1 -> ids_from(Id + 1, Bits bsr 1, [Id | Acc]);
ids_from(Id, Bits, Acc) -> ids_from(Id + 1, Bits bsr 1, Acc).

is_dead(Key, W, Marks) -> ?IS_HANDLE(Key) andalso Key >= W andalso not is_marked(Key, Marks).

is_marked(Id, Marks) ->
    Ix = ?MARK_NO(Id),
    case Marks of
        #{Ix := Bits} -> Bits band (1 bsl (Id band ?MARK_MASK)) =/= 0;
        _ -> false
    end.
