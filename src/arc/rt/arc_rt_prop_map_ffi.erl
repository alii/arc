%% rt/prop_map: an object's own properties.
%%
%% They're stored as #{Slot => Entry}. A name's slot is its key's id, a small integer,
%% which the vm finds in a map far faster than it finds a text. Two names can
%% share an id. The second to arrive goes to the next free slot four further on
%% (the two low bits of an id say what kind it is), as {moved, Id, Text, Entry}. So:
%%   nothing at a name's id    -> the object does not have it
%%   its own text there        -> found
%%   anything else there       -> keep looking four further on
%% The kernels elsewhere only handle the first two and answer miss on the third.
%% An index n has slot -1 - n, which no id is, and an empty text. A symbol's id is
%% below all of those, and what stands for its text is its SymbolId.
%%
%% What an entry looks like is in arc_rt_layout.hrl. A Property, which Gleam reads and
%% writes, takes 7 words.
-module(arc_rt_prop_map_ffi).
-export([get/2, data_value/2, has_key/2, insert/3, delete/2, to_list/1, keys/1, values/1, fold/3,
         map_values/2, filter/2, from_list/1, key_at/2, own_keys/1]).

-include("arc_rt_layout.hrl").

-compile({inline, [entry/3, value/1, property/2]}).

%% one clause for each set of flags is quicker than working them out
entry(Slot, Text, {?DATAPROPERTY_TAG, V, true, true, true, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 7));
entry(Slot, Text, {?DATAPROPERTY_TAG, V, true, false, true, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 5));
entry(Slot, Text, {?DATAPROPERTY_TAG, V, false, false, true, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 4));
entry(Slot, Text, {?DATAPROPERTY_TAG, V, false, false, false, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 0));
entry(Slot, Text, {?DATAPROPERTY_TAG, V, true, false, false, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 1));
entry(Slot, Text, {?DATAPROPERTY_TAG, V, false, true, false, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 2));
entry(Slot, Text, {?DATAPROPERTY_TAG, V, true, true, false, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 3));
entry(Slot, Text, {?DATAPROPERTY_TAG, V, false, true, true, Seq}) ->
    ?DATA_ENTRY(Slot, Text, V, ?META(Seq, 6));
entry(_, Text, V) -> {Text, V}.

value([V | Meta]) -> property(V, Meta);
value({_, V, Meta}) -> property(V, Meta);
value({_, V}) -> V;
value({?MOVED, _, _, {_, V, Meta}}) -> property(V, Meta);
value({?MOVED, _, _, {_, V}}) -> V.

property(V, Meta) ->
    Seq = ?META_SEQ(Meta),
    case Meta band ?PLAIN_FLAGS of
        0 -> {?DATAPROPERTY_TAG, V, false, false, false, Seq};
        1 -> {?DATAPROPERTY_TAG, V, true, false, false, Seq};
        2 -> {?DATAPROPERTY_TAG, V, false, true, false, Seq};
        3 -> {?DATAPROPERTY_TAG, V, true, true, false, Seq};
        4 -> {?DATAPROPERTY_TAG, V, false, false, true, Seq};
        5 -> {?DATAPROPERTY_TAG, V, true, false, true, Seq};
        6 -> {?DATAPROPERTY_TAG, V, false, true, true, Seq};
        7 -> {?DATAPROPERTY_TAG, V, true, true, true, Seq}
    end.

get(Props, {?KEY_INDEX, N}) ->
    case Props of
        #{?INDEX_SLOT(N) := Entry} -> {ok, value(Entry)};
        _ -> {error, nil}
    end;
get(Props, {_, Id, Text}) ->
    case Props of
        #{Id := [V | Meta]} -> {ok, property(V, Meta)};
        #{Id := {Text, V, Meta}} -> {ok, property(V, Meta)};
        #{Id := {Text, V}} -> {ok, V};
        #{Id := _} ->
            case moved(Props, Id + 4, Id, Text) of
                {at, _, Entry} -> {ok, value(Entry)};
                {free, _} -> {error, nil}
            end;
        _ -> {error, nil}
    end.

data_value(Props, {?KEY_INDEX, N}) ->
    case Props of
        #{?INDEX_SLOT(N) := {_, V, _}} -> {?SOME, V};
        _ -> ?NONE
    end;
data_value(Props, {_, Id, Text}) ->
    case Props of
        #{Id := [V | _]} -> {?SOME, V};
        #{Id := {Text, V, _}} -> {?SOME, V};
        #{Id := Entry} when element(1, Entry) =/= Text ->
            case moved(Props, Id + 4, Id, Text) of
                {at, _, {_, V, _}} -> {?SOME, V};
                _ -> ?NONE
            end;
        _ -> ?NONE
    end.

has_key(Props, {?KEY_INDEX, N}) -> is_map_key(?INDEX_SLOT(N), Props);
has_key(Props, {_, Id, Text}) ->
    case Props of
        #{Id := [_ | _]} -> true;
        #{Id := Entry} when element(1, Entry) =:= Text -> true;
        #{Id := _} -> element(1, moved(Props, Id + 4, Id, Text)) =:= at;
        _ -> false
    end.

%% where Text sits past its id, or the first free slot there
moved(Props, Slot, Id, Text) ->
    case Props of
        #{Slot := {?MOVED, Id, Text, Entry}} -> {at, Slot, Entry};
        #{Slot := _} -> moved(Props, Slot + 4, Id, Text);
        _ -> {free, Slot}
    end.

insert(Props, {?KEY_INDEX, N}, V) -> Props#{?INDEX_SLOT(N) => entry(?INDEX_SLOT(N), <<>>, V)};
insert(Props, {_, Id, Text}, V) -> put_entry(Props, Id, Text, entry(Id, Text, V)).

put_entry(Props, Id, Text, Entry) ->
    case Props of
        #{Id := Old} when element(1, Old) =/= Text ->
            Slot = element(2, moved(Props, Id + 4, Id, Text)),
            Props#{Slot => {?MOVED, Id, Text, Entry}};
        _ -> Props#{Id => Entry}
    end.

delete(Props, {?KEY_INDEX, N}) -> maps:remove(?INDEX_SLOT(N), Props);
delete(Props, {_, Id, Text}) ->
    case Props of
        #{Id := [_ | _]} -> maps:remove(Id, Props);
        #{Id := Entry} when element(1, Entry) =:= Text ->
            close_up(maps:remove(Id, Props), Id + 4);
        #{Id := _} ->
            case moved(Props, Id + 4, Id, Text) of
                {at, Slot, _} -> close_up(maps:remove(Slot, Props), Slot + 4);
                {free, _} -> Props
            end;
        _ -> Props
    end.

%% a slot came free: whatever follows without a gap may have been waiting for it
close_up(Props, Slot) ->
    case Props of
        #{Slot := {?MOVED, Id, Text, Entry}} ->
            close_up(put_entry(maps:remove(Slot, Props), Id, Text, Entry), Slot + 4);
        #{Slot := _} -> close_up(Props, Slot + 4);
        _ -> Props
    end.

key_at(Slot, _) when ?IS_INDEX_SLOT(Slot) -> {?KEY_INDEX, -1 - Slot};
key_at(Slot, [_ | _]) -> {?KEY_NAMED, Slot, arc_bytecode_key_ffi:spelled(Slot)};
key_at(_, {?MOVED, Id, Text, _}) -> text_key(Id, Text);
key_at(Slot, Entry) -> text_key(Slot, element(1, Entry)).

text_key(Id, Text) when ?IS_NAMED_SLOT(Id) -> {?KEY_NAMED, Id, Text};
text_key(Id, Text) when ?IS_SYMBOL_SLOT(Id) -> {?KEY_SYMBOL, Id, Text};
text_key(Id, Text) -> {?KEY_PRIVATE, Id, Text}.

from_list(Pairs) -> lists:foldl(fun({K, V}, Props) -> insert(Props, K, V) end, #{}, Pairs).

to_list(Props) ->
    maps:fold(fun(Slot, E, Acc) -> [{key_at(Slot, E), value(E)} | Acc] end, [], Props).

keys(Props) -> maps:fold(fun(Slot, E, Acc) -> [key_at(Slot, E) | Acc] end, [], Props).

%% the numbers of the indices, the names and the symbols that an object says it has, each
%% in the order it tells them
own_keys(Props) when Props =:= #{} -> {[], [], []};
own_keys(Props) -> own_keys(maps:to_list(Props), [], [], []).

own_keys([{Slot, _} | Rest], Idxs, Names, Symbols) when ?IS_INDEX_SLOT(Slot) ->
    own_keys(Rest, [?INDEX_SLOT(Slot) | Idxs], Names, Symbols);
own_keys([{Slot, Entry} | Rest], Idxs, Names, Symbols) ->
    case key_at(Slot, Entry) of
        {?KEY_NAMED, _, _} = K -> own_keys(Rest, Idxs, [{seq(Entry), K} | Names], Symbols);
        {?KEY_SYMBOL, _, _} = K -> own_keys(Rest, Idxs, Names, [{seq(Entry), K} | Symbols]);
        _ -> own_keys(Rest, Idxs, Names, Symbols)
    end;
own_keys([], Idxs, Names, Symbols) -> {lists:sort(Idxs), in_order(Names), in_order(Symbols)}.

in_order(Keys) -> [K || {_, K} <- lists:keysort(1, Keys)].

seq([_ | Meta]) -> ?META_SEQ(Meta);
seq({_, _, Meta}) -> ?META_SEQ(Meta);
seq({_, Accessor}) -> element(?ACCESSORPROPERTY_SEQ, Accessor);
seq({?MOVED, _, _, Entry}) -> seq(Entry).

values(Props) -> [value(E) || E <- maps:values(Props)].

fold(Props, Acc0, F) ->
    maps:fold(fun(Slot, E, Acc) -> F(Acc, key_at(Slot, E), value(E)) end, Acc0, Props).

map_values(Props, _) when Props =:= #{} -> #{};
map_values(Props, F) ->
    maps:map(fun(Slot, E) ->
                     K = key_at(Slot, E),
                     mapped(Slot, K, E, F(K, value(E)))
             end, Props).

mapped(Slot, {?KEY_INDEX, _}, _, V) -> entry(Slot, <<>>, V);
mapped(_, {_, Id, Text}, {?MOVED, _, _, _}, V) -> {?MOVED, Id, Text, entry(Id, Text, V)};
mapped(Slot, {_, _, Text}, _, V) -> entry(Slot, Text, V).

%% through delete, so that what stays can still be found
filter(Props, Keep) ->
    maps:fold(fun(Slot, E, Acc) ->
                  K = key_at(Slot, E),
                  case Keep(K, value(E)) of
                      true -> Acc;
                      false -> delete(Acc, K)
                  end
              end, Props, Props).
