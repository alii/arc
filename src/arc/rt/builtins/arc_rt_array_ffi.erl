%% array kernels. an export may return miss
-module(arc_rt_array_ffi).
-export([index_range_plain/5, scan_forward/5, scan_backward/4, push/3, pop/2, join/3, joined/3, to_text/2,
         join_long/4, scan_whole_array/4]).

-include("../arc_rt_layout.hrl").
-compile({inline, [elem_at/2]}).

elem_at(Els, Idx) -> ?ELEM_AT(Els, Idx).

index_range_plain(St, Props, Proto, Start, Count) ->
    (not props_have_index(Props, Start, Count))
        andalso chain_index_range_plain(element(?AGENT_CELLS, St),
                           Proto, Start, Count).

chain_index_range_plain(_, ?NONE, _, _) -> true;
chain_index_range_plain(Cells, {?SOME, {?HANDLE_TAG, Id}}, Start, Count) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, Proto, _, _, _, _}
          when Start >= Length ->
            chain_index_range_plain(Cells, Proto, Start, Count);
        {?SOBJECT_TAG, Kind, Proto, Props, _, Els, _} ->
            case Kind of
                _ when element(1, Kind) =:= ?PROXYOBJ_TAG -> false;
                {?STRINGOBJ_TAG, S} when S =/= <<>> -> false;
                _ ->
                    (Els =:= ?ELEMS_NONE
                        orelse not elements_have_index(Els, Start, Count))
                    andalso (not props_have_index(Props, Start, Count))
                    andalso chain_index_range_plain(Cells, Proto, Start, Count)
            end;
        Shaped when element(1, Shaped) =:= ?SSHAPEDOBJECT_TAG ->
            chain_index_range_plain(Cells, element(?SSHAPEDOBJECT_PROTO, Shaped), Start, Count);
        _ -> true
    end.

props_have_index(Props, Start, 1) -> is_map_key(?INDEX_SLOT(Start), Props);
props_have_index(_, _, Count) when Count =< 0 -> false;
props_have_index(Props, _, _) when map_size(Props) =:= 0 -> false;
props_have_index(Props, _, Count) when Count > 4 -> any_index_key(maps:next(maps:iterator(Props)));
props_have_index(Props, Start, Count) -> probe_keys(Props, Start, Start + Count).

any_index_key(none) -> false;
any_index_key({Slot, _, _}) when Slot < 0 -> true;
any_index_key({_, _, I}) -> any_index_key(maps:next(I)).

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

%% a whole array with no properties of its own; a hole means take the long way
scan_whole_array(St, {?HANDLE_TAG, Id}, Search, Eq) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, _, Props, _, Els, _}
          when map_size(Props) =:= 0 ->
            scan_forward(Els, Search, 0, Length, Eq);
        _ -> {hole_at, 0}
    end;
scan_whole_array(_, _, _, _) -> {hole_at, 0}.

%% how Search compares is settled once: a number by ==, nan by the mode,
%% anything else by =:=, save long text
scan_forward(Els, Search, Idx, End, _) when is_number(Search) ->
    forward_number(Els, Search, Idx, End);
scan_forward(Els, js_nan, Idx, End, strict) ->
    forward_hole(Els, Idx, End);
scan_forward(Els, {?STR_TAG, Text, _, _} = Search, Idx, End, _) when not ?IS_ONE_TERM(Search) ->
    forward_text(Els, Text, Idx, End);
scan_forward(Els, Search, Idx, End, _) ->
    forward_exact(Els, Search, Idx, End).

forward_exact(_, _, Idx, End) when Idx >= End -> absent;
forward_exact(Els, Search, Idx, End) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        V when V =:= Search -> {match, Idx};
        _ -> forward_exact(Els, Search, Idx + 1, End)
    end.

forward_text(_, _, Idx, End) when Idx >= End -> absent;
forward_text(Els, Text, Idx, End) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        {?STR_TAG, Text, _, _} -> {match, Idx};
        _ -> forward_text(Els, Text, Idx + 1, End)
    end.

forward_number(_, _, Idx, End) when Idx >= End -> absent;
forward_number(Els, Search, Idx, End) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        V when is_number(V), V == Search -> {match, Idx};
        _ -> forward_number(Els, Search, Idx + 1, End)
    end.

forward_hole(_, Idx, End) when Idx >= End -> absent;
forward_hole(Els, Idx, End) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        _ -> forward_hole(Els, Idx + 1, End)
    end.

scan_backward(_, _, Idx, _) when Idx < 0 -> absent;
scan_backward(Els, Search, Idx, Eq) ->
    case elem_at(Els, Idx) of
        ?ELEMS_HOLE -> {hole_at, Idx};
        V ->
            case eq(Eq, V, Search) of
                true -> {match, Idx};
                false -> scan_backward(Els, Search, Idx - 1, Eq)
            end
    end.

eq(strict, A, B) -> arc_rt_val_ffi:strict_eq(A, B);
eq(same_value_zero, A, B) -> arc_rt_val_ffi:same_value_zero(A, B).

%% only for a plain extensible array with no own props and a free proto chain
push(St, {?HANDLE_TAG, Id}, Args) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Sym, Els, true}
          when Props =:= #{} ->
            N = length(Args),
            NewLen = Len + N,
            case NewLen =< ?MAX_DENSE_INDEX
                 andalso chain_free(St, Cells, Proto, Len, N) of
                false -> push_miss;
                Free ->
                    case append(Els, Len, Args) of
                        miss -> push_miss;
                        NewEls ->
                            Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, NewLen}, Proto, Props,
                                    Sym, NewEls, true},
                            St1 = setelement(?AGENT_CELLS, arc_rt_obj_ffi:remembering(Free, St),
                                             arc_rt_arena_ffi:set(Id, Cell, Cells)),
                            {pushed, NewLen, ?GROWN(St1, Len, NewLen)}
                    end
            end;
        _ -> push_miss
    end;
push(_, _, _) -> push_miss.

%% true | false | {true, St1}
chain_free(St, Cells, Proto, Start, Count) ->
    case arc_rt_obj_ffi:index_chain_plain(St, Cells, Proto) of
        false -> chain_index_range_plain(Cells, Proto, Start, Count);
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
            {?ELEMS_DENSE, arc_tree_array_ffi:from_list(arc_tree_array_ffi:to_list(A) ++ Args)};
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

pop(St, {?HANDLE_TAG, Id}) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Sym, {?ELEMS_DENSE, A}, true}
          when Props =:= #{}, Len > 0 ->
            Last = Len - 1,
            case arc_tree_array_ffi:size(A) =:= Len
                 andalso arc_tree_array_ffi:get_or_hole(Last, A) of
                false -> pop_miss;
                ?ELEMS_HOLE -> pop_miss;
                V ->
                    Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Last}, Proto, Props, Sym,
                            {?ELEMS_DENSE, arc_tree_array_ffi:resize(A, Last)}, true},
                    {popped, V,
                     setelement(?AGENT_CELLS, St,
                                           arc_rt_arena_ffi:set(Id, Cell, Cells))}
            end;
        _ -> pop_miss
    end;
pop(_, _) -> pop_miss.

%% what join answers, or miss unless nothing can tell how it got there
joined(St, {?HANDLE_TAG, Id}, Args) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _} when Props =:= #{} ->
            case separator(Args) of
                miss -> miss;
                Sep -> joined_slots(Els, Len, Sep)
            end;
        _ -> miss
    end;
joined(_, _, _) -> miss.

%% array.gleam's long_join
-define(LONG_JOIN, 1024).

%% a long array takes less memory by join_long
joined_slots(_, Len, _) when Len > ?LONG_JOIN -> miss;
joined_slots(Els, Len, Sep) ->
    case all_slots(Els, Len) of
        miss -> miss;
        Values ->
            case join(Values, Sep, ?MAX_STRING_BYTES) of
                {joined, S} -> S;
                _ -> miss
            end
    end.

%% §7.1.1 the string that an array becomes, whatever the hint, or miss unless the
%% engine's own toString and join would make it of plain values
to_text(St, {?HANDLE_TAG, Id}) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, {?SOME, Proto}, Props, [], Els, _}
          when Props =:= #{} ->
            case becomes_its_values(Cells, element(?AGENT_REALM, St), Proto) of
                true -> joined_slots(Els, Len, <<",">>);
                false -> miss
            end;
        _ -> miss
    end;
to_text(_, _) -> miss.

becomes_its_values(Cells, Realm, {?HANDLE_TAG, P} = Proto) ->
    {?HANDLE_TAG, O} = Base = element(?BUILTINPAIR_PROTOTYPE, element(?REALM_OBJECT, Realm)),
    case Proto =:= element(?BUILTINPAIR_PROTOTYPE, element(?REALM_ARRAY, Realm))
         andalso arc_rt_arena_ffi:get(P, Cells) of
        {?SOBJECT_TAG, _, {?SOME, Base},
         #{?KEY_ID(?TO_STRING_KEY) := {_, ToString}, ?KEY_ID(?JOIN_KEY) := {_, Join}} = Props,
         Syms, _, _}
          when not is_map_key(?KEY_ID(?VALUE_OF_KEY), Props) ->
            case arc_rt_arena_ffi:get(O, Cells) of
                {?SOBJECT_TAG, _, _, #{?KEY_ID(?VALUE_OF_KEY) := {_, ValueOf}}, [], _, _} ->
                    is_native(Cells, ToString, ?TOKEN_ARRAY_TO_STRING)
                        andalso is_native(Cells, Join, ?TOKEN_ARRAY_JOIN)
                        andalso is_native(Cells, ValueOf, ?TOKEN_OBJECT_VALUE_OF)
                        andalso not lists:keymember(?SYMBOL_TO_PRIMITIVE, 1, Syms);
                _ -> false
            end;
        _ -> false
    end.

is_native(Cells, {?DATAPROPERTY_TAG, {?HANDLE_TAG, Id}, _, _, _, _}, Token) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    ?NATIVE_TOKEN(Cell) =:= Token;
is_native(_, _, _) -> false.

separator([Sep | _]) when ?IS_STR(Sep) -> Sep;
separator([Sep | _]) when Sep =/= undefined -> miss;
separator(_) -> <<",">>.

%% with any hole among them, which join misses on
all_slots(_, 0) -> [];
all_slots({?ELEMS_DENSE, A}, Len) ->
    case arc_tree_array_ffi:size(A) of
        Len -> arc_tree_array_ffi:to_list(A);
        _ -> miss
    end;
all_slots({?ELEMS_SHIFTED, Off, A}, Len) ->
    case arc_tree_array_ffi:range_list(A, Off, Len) of
        {?SOME, Values} -> Values;
        ?NONE -> miss
    end;
all_slots(_, _) -> miss.

%% the string of some values between Sep, missing on any whose own string might
%% take running code
join([], _, _) -> {joined, <<>>};
join([First | Rest], Sep, MaxBytes) ->
    try [text(First) | texts(Rest, arc_rt_js_string_ffi:wtf8(Sep))] of
        Texts ->
            case iolist_size(Texts) > MaxBytes of
                true -> too_long;
                false -> {joined, arc_rt_js_string_ffi:from_text(iolist_to_binary(Texts))}
            end
    catch
        throw:join_miss -> join_miss
    end.

%% The same for all Len elements of an array. It goes by a piece at a time, as a list of
%% all the texts takes up several times what they do. Where a piece has a hole or needs
%% running code, {joined_until, its index, the texts before it, last one first}
join_long(Els, Len, Sep, MaxBytes) ->
    pieces(Els, 0, Len, arc_rt_js_string_ffi:wtf8(Sep), MaxBytes, []).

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
text(V) when is_integer(V) -> integer_to_binary(V);
text(V) when ?IS_NULLISH(V) -> <<>>;
text(V) when is_float(V) -> arc_rt_val_ffi:js_format_float(V);
text({?STR_TAG, Text, _, _}) -> Text;
text(true) -> <<"true">>;
text(false) -> <<"false">>;
text(_) -> throw(join_miss).
