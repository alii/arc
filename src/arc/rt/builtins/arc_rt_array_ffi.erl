%% array kernels. an export may return miss
-module(arc_rt_array_ffi).
-export([index_range_plain/5, scan_forward/5, scan_backward/4, push/3, push_one/4, pop/2, join/3,
         join_long/4, join_nothing/3, scan_plain_array/4, chain_free/5, chain_index_range_plain/4]).

-include("../arc_rt_layout.hrl").
-compile({inline, [elem_at/2]}).

%% a number that == compares right with any value. A whole float past the safe
%% integers could be equal to an object's id
-define(IS_NEAR(S),
        (is_number(S) andalso S >= -?MAX_SAFE_INT andalso S =< ?MAX_SAFE_INT)).
%% the slots of a leaf of arc_tree_array_ffi
-define(RUN, 16).
-define(ENDS(V, Equals, S), (V =:= ?ELEMS_HOLE orelse V Equals S)).
-define(ANY_ENDS(Equals, S),
        (?ENDS(A, Equals, S) orelse ?ENDS(B, Equals, S) orelse ?ENDS(C, Equals, S)
         orelse ?ENDS(D, Equals, S) orelse ?ENDS(E, Equals, S) orelse ?ENDS(F, Equals, S)
         orelse ?ENDS(G, Equals, S) orelse ?ENDS(H, Equals, S) orelse ?ENDS(I, Equals, S)
         orelse ?ENDS(J, Equals, S) orelse ?ENDS(K, Equals, S) orelse ?ENDS(L, Equals, S)
         orelse ?ENDS(M, Equals, S) orelse ?ENDS(N, Equals, S) orelse ?ENDS(O, Equals, S)
         orelse ?ENDS(P, Equals, S))).

elem_at(Els, Idx) -> ?ELEM_AT(Els, Idx).

index_range_plain(St, Props, Proto, Start, Count) ->
    (not props_have_index(Props, Start, Count))
        andalso chain_index_range_plain(St, Proto, Start, Count).

chain_index_range_plain(St, Proto, Start, Count) ->
    Memo = element(?STOREMETA_PLAIN_INDEX_PROTOS, ?STORED(?STORE_META, St)),
    chain_plain(element(?AGENT_CELLS, St), Memo, Proto, Start, Count).

chain_plain(_, _, ?NONE, _, _) -> true;
chain_plain(Cells, Memo, {?SOME, Id}, Start, Count) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, Proto, _, _, _}
          when Start >= Length ->
            chain_plain(Cells, Memo, Proto, Start, Count);
        {?SOBJECT_TAG, Kind, Proto, Props, Els, _} ->
            arc_rt_elements_ffi:index_kind_is_plain(Kind)
                andalso (Els =:= ?ELEMS_NONE
                    orelse not elements_have_index(Els, Start, Count))
                andalso (arc_rt_obj_ffi:known_without_index(Memo, Id, Props)
                    orelse not props_have_index(Props, Start, Count))
                andalso chain_plain(Cells, Memo, Proto, Start, Count);
        Shaped when ?IS_SHAPED(Shaped) ->
            chain_plain(Cells, Memo, ?SHAPED_PROTO(Shaped), Start, Count);
        {?SARRAY_TAG, Items, Proto} ->
            (Start >= ?ITEM_COUNT(Items)
                orelse not elements_have_index({?ELEMS_DENSE, Items}, Start, Count))
            andalso chain_plain(Cells, Memo, Proto, Start, Count);
        %% arguments and functions have a cell of their own, and may have indices
        _ -> false
    end.

props_have_index(Props, Start, 1) -> is_map_key(?INDEX_SLOT(Start), Props);
props_have_index(_, _, Count) when Count =< 0 -> false;
props_have_index(Props, _, _) when map_size(Props) =:= 0 -> false;
props_have_index(Props, _, Count) when Count > 4 -> any_index_key(maps:keys(Props));
props_have_index(Props, Start, Count) -> probe_keys(Props, Start, Start + Count).

any_index_key([Slot | _]) when ?IS_INDEX_SLOT(Slot) -> true;
any_index_key([_ | Slots]) -> any_index_key(Slots);
any_index_key([]) -> false.

probe_keys(_, Idx, End) when Idx >= End -> false;
probe_keys(Props, Idx, End) ->
    is_map_key(?INDEX_SLOT(Idx), Props) orelse probe_keys(Props, Idx + 1, End).

elements_have_index({?ELEMS_DENSE, A}, Start, Count) ->
    arc_tree_array_ffi:size(A) > 0
        andalso (Count > 64 orelse probe_dense(A, Start, Start + Count));
elements_have_index({?ELEMS_SPARSE, M}, Start, Count) ->
    map_size(M) > 0
        andalso (Count > 64 orelse probe_sparse(M, Start, Start + Count));
elements_have_index({?ELEMS_SHIFTED, Off, A}, Start, Count) ->
    elements_have_index({?ELEMS_DENSE, A}, Off + Start, Count);
elements_have_index(_, _, _) -> false.

probe_dense(_, Idx, End) when Idx >= End -> false;
probe_dense(A, Idx, End) ->
    arc_tree_array_ffi:get_or_hole(Idx, A) =/= ?ELEMS_HOLE orelse probe_dense(A, Idx + 1, End).

probe_sparse(_, Idx, End) when Idx >= End -> false;
probe_sparse(M, Idx, End) ->
    is_map_key(Idx, M) orelse probe_sparse(M, Idx + 1, End).

%% a whole array, or what comes from a slot on; a hole means take the long way, and an
%% element that isn't plain data leaves one
scan_plain_array(St, Id, [Search], Eq) -> scan_from(St, Id, Search, 0, Eq);
scan_plain_array(St, Id, [Search, From], Eq) when ?IS_INT(From), From >= 0 ->
    scan_from(St, Id, Search, From, Eq);
scan_plain_array(_, _, _, _) -> {hole_at, 0}.

scan_from(St, Id, Search, From, Eq) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, _} ->
            scan_forward({?ELEMS_DENSE, Items}, Search, From, ?ITEM_COUNT(Items), Eq);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, _, _, Els, _} ->
            scan_forward(Els, Search, From, Length, Eq);
        _ -> {hole_at, 0}
    end;
scan_from(_, _, _, _, _) -> {hole_at, 0}.

%% how Search compares is settled once: a number by ==, nan by the mode,
%% anything else by =:=, save long text
scan_forward(Els, js_nan, Idx, End, strict) ->
    forward_hole(Els, Idx, End);
scan_forward(Els, {?STR_TAG, Text, _, _} = Search, Idx, End, _) when not ?IS_ONE_TERM(Search) ->
    forward_text(Els, Text, Idx, End);
scan_forward({?ELEMS_DENSE, Slots}, Search, Idx, End, _) ->
    forward(compared(Search), Slots, Search, Idx, End);
scan_forward({?ELEMS_SHIFTED, Off, Slots}, Search, Idx, End, _) ->
    case forward(compared(Search), Slots, Search, Off + Idx, Off + End) of
        {Found, At} -> {Found, At - Off};
        absent -> absent
    end;
scan_forward(Els, Search, Idx, End, _) ->
    forward_each(Els, Search, Idx, End).

%% no object is equal to a number as small as Search
compared(Search) when ?IS_NEAR(Search) -> number;
compared(_) -> exact.

%% goes over a run of slots at a time, and over each slot only where one of them
%% ends the search
forward(_, _, _, Idx, End) when Idx >= End -> absent;
forward(How, Slots, Search, Idx, End) ->
    case arc_tree_array_ffi:run_at(Idx, Slots) of
        none -> {hole_at, Idx};
        {Idx, Run} when End - Idx >= ?RUN, is_tuple(Run), tuple_size(Run) =:= ?RUN ->
            case ends_search(Run, Search) of
                false -> forward(How, Slots, Search, Idx + ?RUN, End);
                true -> in_run(How, Slots, Search, Idx, End, Idx, Run)
            end;
        {From, Run} -> in_run(How, Slots, Search, Idx, End, From, Run)
    end.

in_run(How, Slots, Search, Idx, End, From, Run) ->
    Stop = min(End - From, tuple_size(Run)),
    Found = case How of
        exact -> exact_in(Run, Search, Idx - From, Stop);
        number -> number_in(Run, Search, Idx - From, Stop)
    end,
    if
        Found =:= Stop -> forward(How, Slots, Search, From + Stop, End);
        element(Found + 1, Run) =:= ?ELEMS_HOLE -> {hole_at, From + Found};
        true -> {match, From + Found}
    end.

ends_search({A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P}, S) when ?IS_NEAR(S) ->
    ?ANY_ENDS(==, S);
ends_search({A, B, C, D, E, F, G, H, I, J, K, L, M, N, O, P}, S) ->
    ?ANY_ENDS(=:=, S).

%% both give the first slot before Stop that is Search or a hole, or else Stop
-define(NOT_EXACT(K), element(K, Run) =/= Search, element(K, Run) =/= ?ELEMS_HOLE).
-define(NOT_NUMBER(K), element(K, Run) /= Search, element(K, Run) =/= ?ELEMS_HOLE).

exact_in(Run, Search, I, Stop)
  when Stop - I >= 8,
       ?NOT_EXACT(I + 1), ?NOT_EXACT(I + 2), ?NOT_EXACT(I + 3), ?NOT_EXACT(I + 4),
       ?NOT_EXACT(I + 5), ?NOT_EXACT(I + 6), ?NOT_EXACT(I + 7), ?NOT_EXACT(I + 8) ->
    exact_in(Run, Search, I + 8, Stop);
exact_in(Run, Search, I, Stop) -> exact_from(Run, Search, I, Stop).

exact_from(Run, Search, I, Stop) when I < Stop, ?NOT_EXACT(I + 1) ->
    exact_from(Run, Search, I + 1, Stop);
exact_from(_, _, I, _) -> I.

number_in(Run, Search, I, Stop)
  when Stop - I >= 8,
       ?NOT_NUMBER(I + 1), ?NOT_NUMBER(I + 2), ?NOT_NUMBER(I + 3), ?NOT_NUMBER(I + 4),
       ?NOT_NUMBER(I + 5), ?NOT_NUMBER(I + 6), ?NOT_NUMBER(I + 7), ?NOT_NUMBER(I + 8) ->
    number_in(Run, Search, I + 8, Stop);
number_in(Run, Search, I, Stop) -> number_from(Run, Search, I, Stop).

number_from(Run, Search, I, Stop) when I < Stop, ?NOT_NUMBER(I + 1) ->
    number_from(Run, Search, I + 1, Stop);
number_from(_, _, I, _) -> I.

forward_each(_, _, Idx, End) when Idx >= End -> absent;
forward_each(Els, Search, Idx, End) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        V when V =:= Search -> {match, Idx};
        V when V == Search, ?IS_NEAR(Search) -> {match, Idx};
        _ -> forward_each(Els, Search, Idx + 1, End)
    end.

forward_text(_, _, Idx, End) when Idx >= End -> absent;
forward_text(Els, Text, Idx, End) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        {?STR_TAG, Text, _, _} -> {match, Idx};
        _ -> forward_text(Els, Text, Idx + 1, End)
    end.

forward_hole(_, Idx, End) when Idx >= End -> absent;
forward_hole(Els, Idx, End) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        _ -> forward_hole(Els, Idx + 1, End)
    end.

scan_backward(Els, {?STR_TAG, _, _, _} = Search, Idx, Eq) when not ?IS_ONE_TERM(Search) ->
    backward_each(Els, Search, Idx, Eq);
scan_backward({?ELEMS_DENSE, Slots}, Search, Idx, strict) when Search =/= js_nan ->
    backward(compared(Search), Slots, Search, Idx);
scan_backward(Els, Search, Idx, Eq) -> backward_each(Els, Search, Idx, Eq).

backward_each(_, _, Idx, _) when Idx < 0 -> absent;
backward_each(Els, Search, Idx, Eq) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        V ->
            case eq(Eq, V, Search) of
                true -> {match, Idx};
                false -> backward_each(Els, Search, Idx - 1, Eq)
            end
    end.

%% a run of slots at a time
backward(_, _, _, Idx) when Idx < 0 -> absent;
backward(How, Slots, Search, Idx) ->
    case arc_tree_array_ffi:run_at(Idx, Slots) of
        none -> {hole_at, Idx};
        {From, Run} ->
            Found = case How of
                exact -> exact_before(Run, Search, Idx - From + 1);
                number -> number_before(Run, Search, Idx - From + 1)
            end,
            if
                Found =:= 0 -> backward(How, Slots, Search, From - 1);
                element(Found, Run) =:= ?ELEMS_HOLE -> {hole_at, From + Found - 1};
                true -> {match, From + Found - 1}
            end
    end.

%% both give the last of the first K slots that is Search or a hole, or else 0
exact_before(Run, Search, K)
  when K >= 4, ?NOT_EXACT(K), ?NOT_EXACT(K - 1), ?NOT_EXACT(K - 2), ?NOT_EXACT(K - 3) ->
    exact_before(Run, Search, K - 4);
exact_before(Run, Search, K) when K > 0, ?NOT_EXACT(K) -> exact_before(Run, Search, K - 1);
exact_before(_, _, K) -> K.

number_before(Run, Search, K)
  when K >= 4, ?NOT_NUMBER(K), ?NOT_NUMBER(K - 1), ?NOT_NUMBER(K - 2), ?NOT_NUMBER(K - 3) ->
    number_before(Run, Search, K - 4);
number_before(Run, Search, K) when K > 0, ?NOT_NUMBER(K) -> number_before(Run, Search, K - 1);
number_before(_, _, K) -> K.

eq(strict, A, B) -> arc_rt_val_ffi:strict_eq(A, B);
eq(same_value_zero, A, B) -> arc_rt_val_ffi:same_value_zero(A, B).

%% only for an extensible array whose length may change, with a free proto chain
push(St, Id, Args) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SARRAY_TAG, Items, Proto} ->
            Len = ?ITEM_COUNT(Items),
            N = length(Args),
            NewLen = Len + N,
            case NewLen =< ?MAX_DENSE_INDEX
                 andalso chain_free(St, Cells, Proto, Len, N) of
                false -> push_miss;
                Free ->
                    Items1 = case Args of
                        [V] -> arc_tree_array_ffi:set(Len, V, Items);
                        _ when N =< 3 -> set_each(Args, Len, Items);
                        _ -> arc_tree_array_ffi:joined(Items, Args)
                    end,
                    Cell = {?SARRAY_TAG, Items1, Proto},
                    St0 = arc_rt_obj_ffi:remembering(Free, St),
                    St1 = ?SET_AGENT(?AGENT_CELLS, St0, arc_rt_arena_ffi:set(Id, Cell, Cells)),
                    {pushed, NewLen, ?GROWN(St1, Len, NewLen)}
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Els, true}
          when not is_map_key(?KEY_ID(?LENGTH_KEY), Props) ->
            N = length(Args),
            NewLen = Len + N,
            case NewLen =< ?MAX_DENSE_INDEX
                 andalso chain_free(St, Cells, Proto, Len, N) of
                false -> push_miss;
                Free ->
                    case append(Els, Len, Args) of
                        miss -> push_miss;
                        NewEls ->
                            Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, NewLen}, Proto, Props, NewEls, true},
                            St0 = arc_rt_obj_ffi:remembering(Free, St),
                            St1 = ?SET_AGENT(?AGENT_CELLS, St0,
                                             arc_rt_arena_ffi:set(Id, Cell, Cells)),
                            {pushed, NewLen, ?GROWN(St1, Len, NewLen)}
                    end
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} -> push_miss;
        _ -> push_to_object(St, Id, Args)
    end;
push(_, _, _) -> push_miss.

%% one with a plain length of its own, when what it gets are plain properties too
push_to_object(St, Id, Args) ->
    case arc_rt_obj_ffi:get_named_data(St, Id, ?LENGTH_KEY) of
        Len when ?IS_INT(Len), Len >= 0, Len =< ?MAX_DENSE_INDEX ->
            case arc_rt_obj_ffi:set_prop_own_data(St, Id, ?LENGTH_KEY, Len + length(Args)) of
                miss -> push_miss;
                St1 -> put_after(Args, Len, Id, St1)
            end;
        _ -> push_miss
    end.

put_after([V | Vs], Len, Id, St) ->
    case arc_rt_obj_ffi:set_elem(St, Id, Len, V) of
        miss -> push_miss;
        St1 -> put_after(Vs, Len + 1, Id, St1)
    end;
put_after([], Len, _, St) -> {pushed, Len, St}.

%% the same for one value, when Cell is the array's
push_one(St, Id, {?SARRAY_TAG, Items, Proto}, V) ->
    Cells = element(?AGENT_CELLS, St),
    case ?ITEM_COUNT(Items) of
        Len when Len < ?MAX_DENSE_INDEX ->
            case ?WITH_FREE_INDEX(St, Cells, Proto, Len) of
                miss -> push_miss;
                St1 ->
                    Cell = {?SARRAY_TAG, arc_tree_array_ffi:set(Len, V, Items), Proto},
                    St2 = ?SET_AGENT(?AGENT_CELLS, St1, arc_rt_arena_ffi:set(Id, Cell, Cells)),
                    {pushed, Len + 1, ?GROWN(St2, Len, Len + 1)}
            end;
        _ -> push_miss
    end;
push_one(St, Id, {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_SHIFTED, Off, A}, true}, V)
  when Props =:= #{}, Len < ?MAX_DENSE_INDEX ->
    Cells = element(?AGENT_CELLS, St),
    case arc_tree_array_ffi:size(A) =:= Off + Len andalso ?WITH_FREE_INDEX(St, Cells, Proto, Len) of
        St1 when is_tuple(St1) ->
            Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len + 1}, Proto, Props,
                    {?ELEMS_SHIFTED, Off, arc_tree_array_ffi:set(Off + Len, V, A)}, true},
            St2 = ?SET_AGENT(?AGENT_CELLS, St1, arc_rt_arena_ffi:set(Id, Cell, Cells)),
            {pushed, Len + 1, ?GROWN(St2, Len, Len + 1)};
        _ -> push(St, Id, [V])
    end;
push_one(St, Id, _, V) -> push(St, Id, [V]).

%% true | false | {true, St1}
chain_free(St, Cells, Proto, Start, Count) ->
    case arc_rt_obj_ffi:index_chain_plain(St, Cells, Proto) of
        false -> chain_index_range_plain(St, Proto, Start, Count);
        Plain -> Plain
    end.

-define(MANY, 32).

append(?ELEMS_NONE, 0, Args) -> {?ELEMS_DENSE, arc_tree_array_ffi:from_list(Args)};
append(?ELEMS_NONE, Len, Args) when Len =< ?MAX_GAP ->
    {?ELEMS_DENSE, set_each(Args, Len, {})};
append({?ELEMS_DENSE, A}, Len, Args) ->
    case arc_tree_array_ffi:size(A) of
        %% so many more that making it anew is less work
        Len when length(Args) > ?MANY, length(Args) >= 4 * Len ->
            {?ELEMS_DENSE, arc_tree_array_ffi:joined(A, Args)};
        Size when Size =< Len, Len - Size =< ?MAX_GAP ->
            {?ELEMS_DENSE, set_each(Args, Len, A)};
        _ -> miss
    end;
append({?ELEMS_SHIFTED, Off, A}, Len, Args) ->
    case append({?ELEMS_DENSE, A}, Off + Len, Args) of
        {?ELEMS_DENSE, A1} -> {?ELEMS_SHIFTED, Off, A1};
        miss -> miss
    end;
append(_, _, _) -> miss.

set_each([V | Vs], I, A) -> set_each(Vs, I + 1, arc_tree_array_ffi:set(I, V, A));
set_each([], _, A) -> A.

pop(St, Id) when ?IS_HANDLE(Id) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SARRAY_TAG, {}, _} -> {popped, undefined, St};
        {?SARRAY_TAG, Items, Proto} ->
            Last = ?ITEM_COUNT(Items) - 1,
            case arc_tree_array_ffi:get_or_hole(Last, Items) of
                ?ELEMS_HOLE -> pop_miss;
                V ->
                    Cell = {?SARRAY_TAG, arc_tree_array_ffi:resize(Items, Last), Proto},
                    {popped, V,
                     ?SET_AGENT(?AGENT_CELLS, St,
                                           arc_rt_arena_ffi:set(Id, Cell, Cells))}
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_DENSE, Items}, true}
          when Len > 0, not is_map_key(?KEY_ID(?LENGTH_KEY), Props) ->
            case ?ITEM_COUNT(Items) =:= Len andalso arc_tree_array_ffi:get_or_hole(Len - 1, Items) of
                None when None =:= false; None =:= ?ELEMS_HOLE -> pop_miss;
                V ->
                    Els = {?ELEMS_DENSE, arc_tree_array_ffi:resize(Items, Len - 1)},
                    Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len - 1}, Proto, Props, Els, true},
                    {popped, V,
                     ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells))}
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, {?ELEMS_SHIFTED, Off, Slots}, true}
          when Len > 0, Props =:= #{} ->
            case arc_tree_array_ffi:get_or_hole(Off + Len - 1, Slots) of
                ?ELEMS_HOLE -> pop_miss;
                V ->
                    Els = {?ELEMS_SHIFTED, Off, arc_tree_array_ffi:resize(Slots, Off + Len - 1)},
                    Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len - 1}, Proto, Props, Els, true},
                    {popped, V,
                     ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells))}
            end;
        _ -> pop_miss
    end;
pop(_, _) -> pop_miss.

%% the string of some values between Sep, missing on any whose own string might
%% take running code
join([], _, _) -> {joined, <<>>};
join([S], _, _) when ?IS_STR(S) -> {joined, S};
join([First | Rest], Sep, MaxBytes) ->
    try [text(First) | texts(Rest, arc_rt_js_string_ffi:text(Sep))] of
        Texts ->
            case iolist_size(Texts) > MaxBytes of
                true -> too_long;
                false -> {joined, arc_rt_js_string_ffi:from_text(iolist_to_binary(Texts))}
            end
    catch
        throw:join_miss -> join_miss
    end.

%% The same for an array that has a length but no elements, as in new Array(4).join("ab")
join_nothing(Len, _, _) when Len < 2 -> {joined, <<>>};
join_nothing(Len, Sep, MaxBytes) ->
    Text = arc_rt_js_string_ffi:text(Sep),
    case byte_size(Text) * (Len - 1) > MaxBytes of
        true -> too_long;
        false ->
            Joined = arc_rt_utf8_ffi:repeat(Text, Len - 1),
            {joined, arc_rt_js_string_ffi:from_text_of(Joined, Sep, Sep)}
    end.

%% The same for all Len elements of an array. It goes by a piece at a time, as a list of
%% all the texts takes up several times what they do. Where a piece has a hole or needs
%% running code, {joined_until, its index, the texts before it, last one first}
join_long(Els, Len, Sep, MaxBytes) ->
    pieces(Els, 0, Len, arc_rt_js_string_ffi:text(Sep), MaxBytes, []).

-define(PIECE, 512).

pieces(_, Len, Len, Sep, _, Acc) ->
    Joined = iolist_to_binary(lists:join(Sep, lists:reverse(Acc))),
    {joined, arc_rt_js_string_ffi:from_text(Joined)};
pieces(Els, Idx, Len, Sep, Left, Acc) ->
    Count = min(?PIECE, Len - Idx),
    case piece(Els, Idx, Count, Sep) of
        none -> {joined_until, Idx, Acc};
        Texts ->
            Size = iolist_size(Texts),
            if
                Size > Left -> too_long;
                %% long ones aren't copied twice
                Size > ?PIECE * 64 ->
                    Acc1 = without_seps(Texts, Acc),
                    pieces(Els, Idx + Count, Len, Sep, Left - Size, Acc1);
                true ->
                    Acc1 = [iolist_to_binary(Texts) | Acc],
                    pieces(Els, Idx + Count, Len, Sep, Left - Size, Acc1)
            end
    end.

piece(Els, Idx, Count, Sep) ->
    Values = case Els of
        {?ELEMS_DENSE, A} -> arc_tree_array_ffi:range_list(A, Idx, Count);
        {?ELEMS_SHIFTED, Off, A} -> arc_tree_array_ffi:range_list(A, Off + Idx, Count);
        _ -> ?NONE
    end,
    case Values of
        {?SOME, [First | Rest]} ->
            try [text(First) | texts(Rest, Sep)]
            catch throw:join_miss -> none
            end;
        ?NONE -> none
    end.

without_seps([Text], Acc) -> [Text | Acc];
without_seps([Text, _ | Rest], Acc) -> without_seps(Rest, [Text | Acc]).

texts([V | Rest], Sep) when is_binary(V) -> [Sep, V | texts(Rest, Sep)];
texts([V | Rest], Sep) -> [Sep, text(V) | texts(Rest, Sep)];
texts([], _) -> [].

text(V) when is_binary(V) -> V;
text(V) when ?IS_INT(V) -> integer_to_binary(V);
text(V) when ?IS_NULLISH(V) -> <<>>;
text(V) when is_float(V) -> arc_rt_val_ffi:js_format_float(V);
text({?STR_TAG, Text, _, _}) -> Text;
text(true) -> <<"true">>;
text(false) -> <<"false">>;
text(_) -> throw(join_miss).
