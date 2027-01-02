%% What Object.getOwnPropertyNames, Object.getOwnPropertySymbols and Reflect.ownKeys list
%% of a plain object or an array, as a new array. They say {made, Id, Agent}, or not_plain
%% for what own_keys in obj.gleam has to find out
-module(arc_rt_own_keys_ffi).
-export([own/3]).

-include("arc_rt_layout.hrl").

-compile({inline, [list/3]}).

%% an index takes its place by this among names, which go by their seqs, and a list's
%% length comes between them
-define(BEFORE_NAMES(Idx), ((Idx) - (1 bsl 33))).
-define(AFTER_INDICES, -1).

%% Which is names, symbols or both
own(St, Id, Which) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> in_shape(St, Id, Cell, Which);
        {?SARRAY_TAG, _, _} when Which =:= symbols -> arc_rt_copying_ffi:array_of(St, {});
        {?SARRAY_TAG, _, _} = Cell ->
            list(St, arc_rt_copying_ffi:items(keys, Cell), [?KEY_TEXT(?LENGTH_KEY)]);
        {?SOBJECT_TAG, Kind, _, Props, Elems, _} when ?IS_PLAIN_KIND(Kind) ->
            in_dictionary(St, Props, Elems, Which, []);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, Props, Elems, _} ->
            %% a length that can't be written is among the props too
            Others = maps:remove(?KEY_ID(?LENGTH_KEY), Props),
            in_dictionary(St, Others, Elems, Which, [{?AFTER_INDICES, ?KEY_TEXT(?LENGTH_KEY)}]);
        _ -> not_plain
    end.

list(St, First, Last) ->
    arc_rt_copying_ffi:array_of(St, arc_tree_array_ffi:from_list(First ++ Last)).

%% the names are the same tuple as last time
in_shape(St, Id, _, names) -> arc_rt_copying_ffi:keys(St, Id);
in_shape(St, _, Cell, Which) ->
    {Names, St1} = arc_rt_copying_ffi:names(St, Cell),
    case tuple_size(Names) =:= ?SLOT_COUNT(Cell) of
        true when Which =:= symbols -> arc_rt_copying_ffi:array_of(St1, {});
        true -> arc_rt_copying_ffi:array_of(St1, Names);
        false ->
            Shape = map_get(?SHAPE_ID(Cell), ?STORED(?STORE_SHAPES, St1)),
            Symbols = lists:reverse([K || {?KEY_SYMBOL, _, _} = K <- element(?SHAPE_KEYS, Shape)]),
            case Which of
                symbols -> list(St1, Symbols, []);
                both -> list(St1, tuple_to_list(Names), Symbols)
            end
    end.

in_dictionary(St, Props, _, symbols, _) ->
    Found = [{seq(Entry), {?KEY_SYMBOL, Slot, element(1, Entry)}}
             || {Slot, Entry} <- maps:to_list(Props), ?IS_SYMBOL_SLOT(Slot)],
    list(St, in_order(Found), []);
in_dictionary(St, Props, Elems, Which, Length) ->
    Numbers = [{?BEFORE_NAMES(I), integer_to_binary(I)}
               || {I, _} <- arc_rt_elements_ffi:numbered(Elems)],
    case named(maps:to_list(Props), Numbers ++ Length, []) of
        miss -> not_plain;
        {Names, Symbols} when Which =:= both -> list(St, in_order(Names), in_order(Symbols));
        {Names, _} -> list(St, in_order(Names), [])
    end.

named([{Slot, [_ | Meta]} | Rest], Names, Symbols) ->
    Text = arc_rt_js_string_ffi:from_text(arc_bytecode_key_ffi:spelled(Slot)),
    named(Rest, [{?META_SEQ(Meta), Text} | Names], Symbols);
named([{_, {?MOVED, _, _, _}} | _], _, _) -> miss;
named([{Slot, Entry} | Rest], Names, Symbols) when ?IS_NAMED_SLOT(Slot) ->
    Name = {seq(Entry), arc_rt_js_string_ffi:from_text(element(1, Entry))},
    named(Rest, [Name | Names], Symbols);
named([{Slot, _} | Rest], Names, Symbols) when ?IS_INDEX_SLOT(Slot) ->
    Idx = ?INDEX_SLOT(Slot),
    named(Rest, [{?BEFORE_NAMES(Idx), integer_to_binary(Idx)} | Names], Symbols);
named([{Slot, Entry} | Rest], Names, Symbols) when ?IS_SYMBOL_SLOT(Slot) ->
    named(Rest, Names, [{seq(Entry), {?KEY_SYMBOL, Slot, element(1, Entry)}} | Symbols]);
named([_ | Rest], Names, Symbols) -> named(Rest, Names, Symbols);
named([], Names, Symbols) -> {Names, Symbols}.

seq({_, _, Meta}) -> ?META_SEQ(Meta);
seq({_, Accessor}) -> element(?ACCESSORPROPERTY_SEQ, Accessor).

in_order([]) -> [];
in_order(Found) -> arc_rt_copying_ffi:in_order(Found, length(Found)).
