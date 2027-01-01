%% Array.prototype's methods for an array that has all of its elements and no other
%% properties, when nothing on the way could run the program's code. An export answers
%% none for any other
-module(arc_rt_whole_array_ffi).
-export([slice/3, concat/3, join/4, shift/2, unshift/3, splice/3]).

-include("../arc_rt_layout.hrl").

slice(St, This, Args) ->
    Whole = case copied_by_array(St, This) of
        ?NONE -> arguments(St, This);
        Array -> Array
    end,
    case Whole of
        ?NONE -> ?NONE;
        {Len, Els} ->
            case Args of
                [] -> part(Els, Len, 0, Len);
                [From] -> part(Els, Len, at(From, Len, 0), Len);
                [From, To | _] -> part(Els, Len, at(From, Len, 0), at(To, Len, Len))
            end
    end.

%% where a relative index is, if it is a number of the plain sort
at(undefined, _, Default) -> Default;
at(I, Len, _) when is_integer(I), I >= 0 -> min(I, Len);
at(I, Len, _) when is_integer(I) -> max(Len + I, 0);
at(_, _, _) -> ?NONE.

%% {Length, Elements} of a copy
part(_, _, From, To) when not is_integer(From); not is_integer(To) -> ?NONE;
part(_, _, From, To) when From >= To -> {?SOME, {0, ?ELEMS_NONE}};
part({?ELEMS_DENSE, _} = Els, Len, 0, Len) ->
    case values(Els, Len) of
        ?NONE -> ?NONE;
        _ -> {?SOME, {Len, Els}}
    end;
part(Els, _, From, To) ->
    Range = case Els of
        {?ELEMS_DENSE, A} -> arc_tree_array_ffi:range_list(A, From, To - From);
        {?ELEMS_SHIFTED, Off, A} -> arc_tree_array_ffi:range_list(A, Off + From, To - From);
        _ -> ?NONE
    end,
    case Range of
        {?SOME, L} -> {?SOME, {To - From, {?ELEMS_DENSE, arc_tree_array_ffi:from_list(L)}}};
        ?NONE -> ?NONE
    end.

concat(St, This, Items) ->
    Cells = element(?AGENT_CELLS, St),
    case copied_by_array(St, This) of
        ?NONE -> ?NONE;
        {Len, Els} ->
            {?HANDLE_TAG, Id} = This,
            {?SOBJECT_TAG, _, Proto, _, Symbols, _, _} = arc_rt_arena_ffi:get(Id, Cells),
            case Symbols =:= [] andalso says_nothing_above(Cells, Proto)
                 andalso all_spread(Cells, Proto, Items) of
                More when is_list(More) -> followed(Els, Len, More);
                _ -> ?NONE
            end
    end.

followed(Els, Len, []) -> part(Els, Len, 0, Len);
followed(Els, 0, More) when Els =:= ?ELEMS_NONE ->
    {?SOME, {length(More), {?ELEMS_DENSE, arc_tree_array_ffi:from_list(More)}}};
followed(Els, Len, More) ->
    Total = Len + length(More),
    case Total < ?MAX_DENSE_INDEX andalso part(Els, Len, 0, Len) of
        {?SOME, {_, {?ELEMS_DENSE, A}}} ->
            {?SOME, {Total, {?ELEMS_DENSE, arc_tree_array_ffi:append_list(A, More)}}};
        {?SOME, {_, ?ELEMS_NONE}} -> followed(?ELEMS_NONE, 0, More);
        _ -> ?NONE
    end.

%% what concat takes of each, Silent being a prototype known to say nothing of that
all_spread(_, _, []) -> [];
all_spread(Cells, Silent, [Item | Items]) ->
    case spread(Cells, Silent, Item) of
        ?NONE -> ?NONE;
        L ->
            case all_spread(Cells, Silent, Items) of
                ?NONE -> ?NONE;
                [] -> L;
                More -> L ++ More
            end
    end.

spread(Cells, Silent, {?HANDLE_TAG, Id} = Item) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, [], Els, _} when Props =:= #{} ->
            case Proto =:= Silent orelse says_nothing_above(Cells, Proto) of
                true -> values(Els, Len);
                false -> ?NONE
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _, _} -> ?NONE;
        Cell ->
            case says_nothing(Cells, Cell) of
                true -> [Item];
                false -> ?NONE
            end
    end;
spread(_, _, Value) -> [Value].

%% whether an object and its prototypes lack @@isConcatSpreadable
says_nothing(_, {?SOBJECT_TAG, Kind, _, _, _, _, _}) when element(1, Kind) =:= ?PROXYOBJ_TAG ->
    false;
says_nothing(Cells, {?SOBJECT_TAG, _, Proto, _, Symbols, _, _}) ->
    (Symbols =:= [] orelse not lists:keymember(?SYMBOL_IS_CONCAT_SPREADABLE, 1, Symbols))
        andalso says_nothing_above(Cells, Proto);
says_nothing(Cells, Cell) when element(1, Cell) =:= ?SSHAPEDOBJECT_TAG ->
    says_nothing_above(Cells, element(?SSHAPEDOBJECT_PROTO, Cell));
says_nothing(_, _) -> false.

says_nothing_above(_, ?NONE) -> true;
says_nothing_above(Cells, {?SOME, {?HANDLE_TAG, Id}}) ->
    says_nothing(Cells, arc_rt_arena_ffi:get(Id, Cells)).

%% {joined, String} | too_long | join_miss
join(St, {?HANDLE_TAG, Id}, Args, MaxBytes) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, Props, _, Els, _} ->
            Sep = case Args of
                [Given | _] when Given =/= undefined -> Given;
                _ -> <<",">>
            end,
            case arc_rt_js_string_ffi:is_str(Sep)
                 andalso (Props =:= #{} orelse not arc_rt_array_ffi:has_index_key(Props))
                 andalso values(Els, Len) of
                L when is_list(L) -> arc_rt_array_ffi:join(L, Sep, MaxBytes);
                _ -> join_miss
            end;
        _ -> join_miss
    end;
join(_, _, _, _) -> join_miss.

%% {First, St1}
shift(St, This) ->
    case moving(St, This, 0) of
        {Len, Off, A, Free, Id, Cell} when Len > 0 ->
            First = case arc_tree_array_ffi:get_or_hole(Off, A) of
                ?ELEMS_HOLE -> undefined;
                V -> V
            end,
            {?SOME,
             {First,
              with_elements(St, Free, Id, Cell, Len - 1, arc_tree_array_ffi:drop_first(Off, A, 1))}};
        _ -> ?NONE
    end.

%% {Length, St1}
unshift(_, _, []) -> ?NONE;
unshift(St, This, Items) ->
    Count = length(Items),
    case moving(St, This, Count) of
        {Len, Off, A, Free, Id, Cell} ->
            {?SOME,
             {Len + Count,
              with_elements(St, Free, Id, Cell, Len + Count,
                            arc_tree_array_ffi:prepend(Off, A, Items))}};
        ?NONE -> ?NONE
    end.

%% {{Length, Elements} of what is taken out, St1}, for an array short enough to be a tuple
splice(St, {?HANDLE_TAG, Id} = This, [Start | Args]) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, {?ELEMS_DENSE, A}, _}
          when tuple_size(A) =:= Len, element(1, A) =/= ?VEC_TAG ->
            From = at(Start, Len, 0),
            case Args of
                _ when not is_integer(From) -> ?NONE;
                [] -> splice(St, This, A, From, Len - From, []);
                [Count | Items] when is_integer(Count) ->
                    splice(St, This, A, From, max(0, min(Count, Len - From)), Items);
                _ -> ?NONE
            end;
        _ -> ?NONE
    end;
splice(_, _, _) -> ?NONE.

splice(St, This, A, From, Count, Items) ->
    More = length(Items),
    case copied_by_array(St, This) =/= ?NONE andalso moving(St, This, More) of
        {Len, 0, A, Free, Id, Cell} ->
            {Removed, A1} = spliced(Count, Items, From, A),
            {?SOME, {{Count, Removed},
                     with_elements(St, Free, Id, Cell, Len - Count + More, {0, A1})}};
        _ -> ?NONE
    end.

spliced(0, [], _, A) -> {?ELEMS_NONE, A};
spliced(1, [], From, A) -> {one(From, A), erlang:delete_element(From + 1, A)};
spliced(1, [Item], From, A) -> {one(From, A), setelement(From + 1, A, Item)};
spliced(Count, Items, From, A) ->
    {Before, Rest} = lists:split(From, tuple_to_list(A)),
    {Removed, After} = lists:split(Count, Rest),
    {case Removed of
         [] -> ?ELEMS_NONE;
         _ -> {?ELEMS_DENSE, list_to_tuple(Removed)}
     end,
     arc_tree_array_ffi:from_list(Before ++ Items ++ After)}.

one(From, A) -> {?ELEMS_DENSE, {element(From + 1, A)}}.

%% an array whose elements may all move within Len + More slots
moving(St, {?HANDLE_TAG, Id}, More) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, _, Els, true} = Cell
          when Props =:= #{}, Len + More < ?MAX_DENSE_INDEX ->
            case slots(Els, Len) of
                ?NONE -> ?NONE;
                {Off, A} ->
                    case moves_freely(St, Cells, Proto, Len + More, A) of
                        false -> ?NONE;
                        Free -> {Len, Off, A, Free, Id, Cell}
                    end
            end;
        _ -> ?NONE
    end;
moving(_, _, _) -> ?NONE.

%% a hole would show what a prototype has there
moves_freely(St, Cells, Proto, Count, A) ->
    case is_full(A) of
        true -> arc_rt_obj_ffi:index_chain_plain(St, Cells, Proto);
        false -> arc_rt_array_ffi:chain_index_range_plain(Cells, Proto, 0, Count)
    end.

is_full({?VEC_TAG, _, _, _, _, _}) -> false;
is_full(T) -> is_full(T, tuple_size(T)).

is_full(_, 0) -> true;
is_full(T, K) -> element(K, T) =/= ?ELEMS_HOLE andalso is_full(T, K - 1).

slots(?ELEMS_NONE, 0) -> {0, {}};
slots({?ELEMS_DENSE, A}, Len) -> whole_slots(0, A, Len);
slots({?ELEMS_SHIFTED, Off, A}, Len) -> whole_slots(Off, A, Len);
slots(_, _) -> ?NONE.

whole_slots(Off, A, Len) ->
    case arc_tree_array_ffi:size(A) - Off of
        Len -> {Off, A};
        _ -> ?NONE
    end.

with_elements(St, Free, Id, {Tag, _, Proto, Props, Symbols, _, Extensible}, Len, {Off, A}) ->
    Els = case Off of
        0 -> {?ELEMS_DENSE, A};
        _ -> {?ELEMS_SHIFTED, Off, A}
    end,
    Cell = {Tag, {?ARRAYOBJ_TAG, Len}, Proto, Props, Symbols, Els, Extensible},
    setelement(?AGENT_CELLS, arc_rt_obj_ffi:remembering(Free, St),
               arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).

arguments(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARGUMENTSOBJ_TAG, _, _}, _,
         #{?KEY_ID(?LENGTH_KEY) := {_, Len}, ?KEY_ID(?CALLEE_KEY) := _} = Props, _, Els, _}
          when map_size(Props) =:= 2, element(1, Len) =:= ?DATAPROPERTY_TAG,
               is_integer(element(?DATAPROPERTY_VALUE, Len)),
               element(?DATAPROPERTY_VALUE, Len) >= 0 ->
            {element(?DATAPROPERTY_VALUE, Len), Els};
        _ -> ?NONE
    end;
arguments(_, _) -> ?NONE.

%% {Length, Elements} of an array without other properties, and whose copies the
%% realm's own Array makes
copied_by_array(St, {?HANDLE_TAG, Id}) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, {?SOME, Proto}, Props, _, Els, _}
          when Props =:= #{} ->
            Array = element(?REALM_ARRAY, element(?AGENT_REALM, St)),
            case element(2, Array) =:= Proto andalso arc_rt_species_ffi:species_intact(St, Array) of
                true -> {Len, Els};
                false -> ?NONE
            end;
        _ -> ?NONE
    end;
copied_by_array(_, _) -> ?NONE.

%% all the elements, when none is a hole
values(_, 0) -> [];
values(Els, Len) ->
    Listed = case slots(Els, Len) of
        {0, A} -> arc_tree_array_ffi:dense_list(A, Len);
        {Off, A} -> arc_tree_array_ffi:range_list(A, Off, Len);
        ?NONE -> ?NONE
    end,
    case Listed of
        {?SOME, L} -> L;
        ?NONE -> ?NONE
    end.
