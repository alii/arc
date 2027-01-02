%% v8's format for values as bytes, as v8.serialize writes it. Only for plain data, where
%% neither way runs any code. For anything else, and for bytes that aren't well formed, they
%% say not_written and not_read, and the embedder goes on by its own way
-module(arc_rt_v8_format_ffi).
-export([write/5, read/5]).

-include("arc_rt_layout.hrl").

-define(NAN, 0, 0, 0, 0, 0, 0, 16#F8, 16#7F).
-define(INFINITY, 0, 0, 0, 0, 0, 0, 16#F0, 16#7F).
-define(MINUS_INFINITY, 0, 0, 0, 0, 0, 0, 16#F0, 16#FF).
-define(IS_INT32(N), (N >= -16#80000000 andalso N =< 16#7FFFFFFF)).
-define(LATEST_TIME, 8.64e15).

%% how views are written, which v8 leaves to the embedder: none for not at all, or what
%% comes before the number of their kind, with the prototype of node's Buffer
-define(NUMBERED_VIEWS(Before, BufferProto), {?SOME, {Before, BufferProto}}).
-define(BUFFER_VIEW, 10).

%% what goes along while writing: the number of each object so far, all of them with
%% the last first, the names of each shape as they are written, the prototypes that are known
%% not to be Apart, how views are written and how many bytes come before these
-record(w, {st, seen = #{}, count = 0, ids = [], shapes = #{}, protos, apart, views, base}).

%% {written, Bytes, Ids}, where Ids are the objects by their number. What inherits from one
%% of Apart is something the embedder writes in its own way
write(St, V, Base, Views, Apart) ->
    Plain = ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)),
    W = #w{st = St, views = Views, base = Base, apart = Apart, protos = #{Plain => true}},
    try items([V], <<>>, W) of
        {Bytes, #w{ids = Ids}} -> {written, Bytes, lists:reverse(Ids)}
    catch
        throw:not_plain -> not_written
    end.

items([N | Vs], Acc, W) when is_integer(N), N >= 0, N < 64 ->
    items(Vs, <<Acc/binary, $I, (N bsl 1)>>, W);
items([Id | Vs], Acc, W) when ?IS_HANDLE(Id) ->
    {Acc1, W1} = object(Id, Acc, W),
    items(Vs, Acc1, W1);
items([N | Vs], Acc, W) when is_integer(N), ?IS_INT32(N) ->
    Zigzag = if N < 0 -> -2 * N - 1; true -> 2 * N end,
    items(Vs, varint(Zigzag, <<Acc/binary, $I>>), W);
items([Ascii | Vs], Acc, W) when is_binary(Ascii) -> items(Vs, one_byte(Ascii, Acc), W);
items([{name, Name} | Vs], Acc, W) -> items(Vs, text(Name, Acc, W), W);
items([{written, Bytes} | Vs], Acc, W) -> items(Vs, <<Acc/binary, Bytes/binary>>, W);
items([true | Vs], Acc, W) -> items(Vs, <<Acc/binary, $T>>, W);
items([false | Vs], Acc, W) -> items(Vs, <<Acc/binary, $F>>, W);
items([null | Vs], Acc, W) -> items(Vs, <<Acc/binary, $0>>, W);
items([undefined | Vs], Acc, W) -> items(Vs, <<Acc/binary, $_>>, W);
items([{?STR_TAG, Text, _, _} | Vs], Acc, W) -> items(Vs, text(Text, Acc, W), W);
items([N | Vs], Acc, W) when is_float(N) ->
    case whole(N) of
        I when is_integer(I), ?IS_INT32(I) -> items([I | Vs], Acc, W);
        _ -> items(Vs, double(N, <<Acc/binary, $N>>), W)
    end;
items([N | Vs], Acc, W) when ?IS_JS_NUMBER(N) -> items(Vs, double(N, <<Acc/binary, $N>>), W);
items([{js_bigint, N} | Vs], Acc, W) -> items(Vs, bigint(N, <<Acc/binary, $Z>>), W);
items([], Acc, W) -> {Acc, W};
items(_, _, _) -> throw(not_plain).

%% the integer that a float is, or the float. -0 is none
whole(F) when F > -9007199254740992.0, F < 9007199254740992.0 ->
    case trunc(F) of
        0 when <<F/float>> =/= <<0:64>> -> F;
        I when I == F -> I;
        _ -> F
    end;
whole(F) -> F.

double(js_nan, Acc) -> <<Acc/binary, ?NAN>>;
double(js_inf, Acc) -> <<Acc/binary, ?INFINITY>>;
double(js_neg_inf, Acc) -> <<Acc/binary, ?MINUS_INFINITY>>;
double(N, Acc) -> <<Acc/binary, N:64/float-little>>.

varint(N, Acc) when N < 128 -> <<Acc/binary, N>>;
varint(N, Acc) -> varint(N bsr 7, <<Acc/binary, 1:1, N:7>>).

varint_size(N) when N < 128 -> 1;
varint_size(N) -> 1 + varint_size(N bsr 7).

bigint(N, Acc) ->
    Words = (bits(abs(N), 0) + 63) div 64,
    Sign = if N < 0 -> 1; true -> 0 end,
    <<(varint(Words * 16 + Sign, Acc))/binary, (abs(N)):(Words * 64)/little>>.

bits(0, Bits) -> Bits;
bits(N, Bits) when N < 1 bsl 64 -> Bits + length(integer_to_list(N, 2));
bits(N, Bits) -> bits(N bsr 64, Bits + 64).

one_byte(Bytes, Acc) when byte_size(Bytes) < 128 ->
    <<Acc/binary, $", (byte_size(Bytes)), Bytes/binary>>;
one_byte(Bytes, Acc) ->
    <<(varint(byte_size(Bytes), <<Acc/binary, $">>))/binary, Bytes/binary>>.

text(Text, Acc, #w{base = Base}) ->
    case latin1(Text) of
        none ->
            Units = utf16(Text),
            Size = byte_size(Units),
            %% the characters start at an even place
            Acc1 = case (Base + byte_size(Acc) + 1 + varint_size(Size)) band 1 of
                0 -> Acc;
                1 -> <<Acc/binary, 0>>
            end,
            <<(varint(Size, <<Acc1/binary, $c>>))/binary, Units/binary>>;
        Bytes -> one_byte(Bytes, Acc)
    end.

latin1(Text) ->
    case is_ascii(Text) orelse unicode:characters_to_binary(Text, utf8, latin1) of
        true -> Text;
        Bytes when is_binary(Bytes) -> Bytes;
        _ -> none
    end.

utf16(Text) ->
    case unicode:characters_to_binary(Text, utf8, {utf16, little}) of
        Units when is_binary(Units) -> Units;
        _ -> throw(not_plain)
    end.

is_ascii(<<Word:56, Rest/binary>>) when Word band 16#80808080808080 =:= 0 -> is_ascii(Rest);
is_ascii(<<_:56, _/binary>>) -> false;
is_ascii(Bytes) ->
    Bits = bit_size(Bytes),
    <<Word:Bits>> = Bytes,
    Word band 16#80808080808080 =:= 0.

object(Id, Acc, #w{seen = Seen, count = Count, ids = Ids} = W) ->
    case Seen of
        #{Id := Number} -> {varint(Number, <<Acc/binary, $^>>), W};
        _ ->
            W1 = W#w{seen = Seen#{Id => Count}, count = Count + 1, ids = [Id | Ids]},
            cell(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, W#w.st)), Acc, W1)
    end.

cell(Cell, Acc, W) when ?IS_SHAPED(Cell) ->
    Sid = ?SHAPE_ID(Cell),
    #w{shapes = #{Sid := Names}} = W1 = with_names(Sid, not_apart(element(2, Cell), W)),
    Acc1 = <<Acc/binary, $o>>,
    case Names of
        by_pair -> members(pairs_of(Cell, W1), ${, Acc1, W1);
        {Count, Written} ->
            {Acc2, W2} = items(in_turns(Written, ?SLOT_VALUES(Cell)), Acc1, W1),
            {varint(Count, <<Acc2/binary, ${>>), W2}
    end;
cell({?SARRAY_TAG, Items, _}, Acc, W) ->
    array(arc_tree_array_ffi:to_list(Items), [], Acc, W);
cell({?SOBJECT_TAG, Kind, Proto, _, _, _} = Cell, Acc, W) when ?IS_PLAIN_KIND(Kind) ->
    W1 = not_apart(Proto, W),
    members(pairs_of(Cell, W1), ${, <<Acc/binary, $o>>, W1);
cell({?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, _, _, _, _} = Cell, Acc, W) ->
    {Numbered, Named} =
        lists:partition(fun({K, _}) -> element(1, K) =:= ?KEY_INDEX end, pairs_of(Cell, W)),
    case length(Numbered) of
        Len -> array([V || {_, V} <- Numbered], Named, Acc, W);
        _ -> sparse_array(Numbered ++ Named, Len, Acc, W)
    end;
cell({?SOBJECT_TAG, {?MAPOBJ_TAG, Table}, _, _, _, _}, Acc, W) ->
    Entries = arc_ordered_entries_ffi:to_list(Table, 0),
    KVs = lists:append([[arc_rt_val_ffi:map_key_value(K), V] || {K, V} <- Entries]),
    {Acc1, W1} = items(KVs, <<Acc/binary, $;>>, W),
    {varint(length(KVs), <<Acc1/binary, $:>>), W1};
cell({?SOBJECT_TAG, {?SETOBJ_TAG, Table}, _, _, _, _}, Acc, W) ->
    Values = [arc_rt_val_ffi:map_key_value(K) || K <- arc_ordered_entries_ffi:keys(Table, 0)],
    {Acc1, W1} = items(Values, <<Acc/binary, $'>>, W),
    {varint(length(Values), <<Acc1/binary, $,>>), W1};
cell({?SOBJECT_TAG, {?DATEOBJ_TAG, Time}, _, _, _, _}, Acc, W) ->
    {double(Time, <<Acc/binary, $D>>), W};
cell({?STYPEDARRAY_TAG, Buffer, Kind, Offset, Len, Proto}, Acc,
     #w{st = St, views = ?NUMBERED_VIEWS(Before, BufferProto)} = W) ->
    Number = case proto_of(Kind, St) of
        _ when Proto =:= BufferProto -> ?BUFFER_VIEW;
        Proto -> view_number(Kind);
        _ -> throw(not_plain)
    end,
    Size = Len * 'arc@rt@typed_array_bytes':elem_size(Kind),
    case 'arc@rt@buffer':read_region(St, Buffer, Offset, Size) of
        {?SOME, Bytes} ->
            Acc1 = varint(Size, <<Acc/binary, $\\, Before/binary, Number>>),
            {<<Acc1/binary, Bytes/binary>>, W};
        ?NONE -> throw(not_plain)
    end;
cell(_, _, _) -> throw(not_plain).

not_apart(Proto, #w{protos = Protos} = W) when is_map_key(Proto, Protos) -> W;
not_apart(?NONE, W) -> W;
not_apart({?SOME, Id} = Proto, #w{apart = Apart, st = St} = W) ->
    lists:member(Id, Apart) andalso throw(not_plain),
    Above = case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, Kind, _, _, _, _} when element(1, Kind) =:= ?PROXYOBJ_TAG ->
            throw(not_plain);
        Cell -> ?PROTO_OF(Cell)
    end,
    #w{protos = Protos} = W1 = not_apart(Above, W),
    W1#w{protos = Protos#{Proto => true}}.

%% W with the names of a shape, or by_pair where its objects have to be looked through
with_names(Sid, #w{shapes = Shapes} = W) when is_map_key(Sid, Shapes) -> W;
with_names(?OPAQUE_SHAPE, _) -> throw(not_plain);
with_names(Sid, #w{shapes = Shapes, st = St} = W) ->
    Shape = map_get(Sid, ?STORED(?STORE_SHAPES, St)),
    Keys = element(?SHAPE_KEYS, Shape),
    Unnamed = [nil || K <- Keys, element(1, K) =/= ?KEY_NAMED],
    Names = case element(?SHAPE_COPIES, Shape) andalso Unnamed of
        [] -> {length(Keys), [name(?KEY_TEXT(K)) || K <- lists:reverse(Keys)]};
        _ -> by_pair
    end,
    W#w{shapes = Shapes#{Sid => Names}}.

%% where characters of two bytes start depends on what comes before them
name(Text) ->
    case latin1(Text) of
        none -> {name, Text};
        Bytes -> {written, one_byte(Bytes, <<>>)}
    end.

in_turns([K | Keys], [V | Values]) -> [K, V | in_turns(Keys, Values)];
in_turns([], []) -> [].

%% what Object.entries would give
pairs_of(Cell, W) ->
    case arc_rt_copying_ffi:all_pairs(W#w.st, Cell) of
        miss -> throw(not_plain);
        Pairs -> [Pair || {K, _} = Pair <- Pairs, element(1, K) =/= ?KEY_SYMBOL]
    end.

members(Pairs, End, Acc, W) ->
    {Acc1, W1} = items(lists:append([member(Pair) || Pair <- Pairs]), Acc, W),
    {varint(length(Pairs), <<Acc1/binary, End>>), W1}.

member({{?KEY_INDEX, I}, V}) -> [I, V];
member({K, V}) -> [{name, ?KEY_TEXT(K)}, V].

array(Items, Named, Acc, W) ->
    Len = length(Items),
    case lists:member(?ELEMS_HOLE, Items) of
        true ->
            Numbered = [{{?KEY_INDEX, I}, V} || {I, V} <- lists:enumerate(0, Items),
                                                V =/= ?ELEMS_HOLE],
            sparse_array(Numbered ++ Named, Len, Acc, W);
        false ->
            Acc1 = varint(Len, <<Acc/binary, $A>>),
            {Acc2, W1} = case are_doubles(Items, false) of
                true -> {doubles(Items, Acc1), W};
                false -> items(Items, Acc1, W)
            end,
            {Acc3, W2} = members(Named, $$, Acc2, W1),
            {varint(Len, Acc3), W2}
    end.

sparse_array(Pairs, Len, Acc, W) ->
    {Acc1, W1} = members(Pairs, $@, varint(Len, <<Acc/binary, $a>>), W),
    {varint(Len, Acc1), W1}.

%% v8 writes each number of an array as a double where one of them is no small integer
are_doubles([N | Items], Any) when is_integer(N), ?IS_INT32(N) -> are_doubles(Items, Any);
are_doubles([N | Items], Any) when is_float(N) ->
    case Any orelse whole(N) of
        I when is_integer(I), ?IS_INT32(I) -> are_doubles(Items, false);
        _ -> are_doubles(Items, true)
    end;
are_doubles([N | Items], _) when ?IS_JS_NUMBER(N) -> are_doubles(Items, true);
are_doubles([], Any) -> Any;
are_doubles(_, _) -> false.

doubles([N | Items], Acc) -> doubles(Items, double(N, <<Acc/binary, $N>>));
doubles([], Acc) -> Acc.

proto_of(Kind, St) ->
    {_, #{Kind := Pair}} = element(?REALM_TYPED_ARRAYS, element(?AGENT_REALM, St)),
    element(?BUILTINPAIR_PROTOTYPE, Pair).

view_number({num_kind, int8_kind}) -> 0;
view_number({num_kind, uint8_kind}) -> 1;
view_number({num_kind, uint8_clamped_kind}) -> 2;
view_number({num_kind, int16_kind}) -> 3;
view_number({num_kind, uint16_kind}) -> 4;
view_number({num_kind, int32_kind}) -> 5;
view_number({num_kind, uint32_kind}) -> 6;
view_number({num_kind, float32_kind}) -> 7;
view_number({num_kind, float64_kind}) -> 8;
view_number({big_kind, big_int64_kind}) -> 11;
view_number({big_kind, big_uint64_kind}) -> 12;
view_number({num_kind, float16_kind}) -> 13.

%% what goes along while reading: {agent, and what json has learnt of lists of keys}, the
%% next id, and the place and form of the views' own bytes
-record(r, {env, first, next, views, source, size}).

%% {read, V, Left, Ids, agent}, where Ids are the objects by their number if there are
%% bytes Left that could name them. All are the bytes that the view Source covers
read(St, All, Offset, Source, Views) ->
    <<_:Offset/binary, Bin/binary>> = All,
    First = element(?AGENT_NEXT_ID, St),
    R = #r{env = arc_rt_json_ffi:env(St), first = First, next = First, views = Views,
           source = Source, size = byte_size(All)},
    try value(Bin, top, [], [], [], R) of
        {V, Rest, Made, #r{env = Env, next = Next}} ->
            {Cells, Copies} = in_order(Made, Next, [], []),
            St1 = arc_rt_store_ffi:cells_new(arc_rt_json_ffi:learnt_by(Env), Cells ++ Copies),
            Ids = case Rest of
                <<>> -> [];
                _ -> lists:seq(First, Next - 1)
            end,
            {read, V, byte_size(Rest), Ids,
             arc_rt_store_ffi:weighed(St1, arc_rt_cloning_ffi:weight(Cells))}
    catch
        throw:not_plain -> not_read
    end.

%% In is what is being read: top, key, member, which is a key's value, item with how many
%% are still to come, or entry. Acc has the parts of it so far, the last first, and Made the
%% cells of the objects in it, each one a list with those of the objects in it where it has
%% any. Stack is the In, Acc and Made of what is around it, and its own id
value(<<$I, 0:1, Zigzag:6, 0:1, Rest/binary>>, In, Acc, Made, Stack, R) ->
    next(Rest, Zigzag, In, Acc, Made, Stack, R);
value(<<$", Len, Bytes:Len/binary, Rest/binary>>, In, Acc, Made, Stack, R) when Len < 128 ->
    next(Rest, string(Bytes), In, Acc, Made, Stack, R);
value(<<$o, Rest/binary>>, In, Acc, Made, Stack, R) ->
    Id = R#r.next,
    key(Rest, [], [], [Id, In, Acc, Made | Stack], R#r{next = Id + 1});
value(<<$A, Rest/binary>>, In, Acc, Made, Stack, R) ->
    {Len, Rest1} = varint(Rest),
    %% each takes a byte at least
    Len > byte_size(Rest1) andalso throw(not_plain),
    Id = R#r.next,
    item(Rest1, Len, [], [], [Id, Len, In, Acc, Made | Stack], R#r{next = Id + 1});
value(<<$a, Rest/binary>>, In, Acc, Made, Stack, R) ->
    {Len, Rest1} = varint(Rest),
    Id = R#r.next,
    key(Rest1, [], [], [Id, {sparse, Len}, In, Acc, Made | Stack], R#r{next = Id + 1});
value(<<$^, Rest/binary>>, In, Acc, Made, Stack, #r{first = First, next = Next} = R) ->
    case varint(Rest) of
        {N, Rest1} when First + N < Next -> next(Rest1, First + N, In, Acc, Made, Stack, R);
        _ -> throw(not_plain)
    end;
value(<<$;, Rest/binary>>, In, Acc, Made, Stack, R) ->
    Id = R#r.next,
    entry(Rest, [], [], [$:, Id, In, Acc, Made | Stack], R#r{next = Id + 1});
value(<<$', Rest/binary>>, In, Acc, Made, Stack, R) ->
    Id = R#r.next,
    entry(Rest, [], [], [$,, Id, In, Acc, Made | Stack], R#r{next = Id + 1});
value(<<$I, Rest/binary>>, In, Acc, Made, Stack, R) ->
    {Zigzag, Rest1} = varint(Rest),
    N = case Zigzag band 1 of
        0 -> Zigzag bsr 1;
        1 -> -((Zigzag + 1) bsr 1)
    end,
    next(Rest1, N, In, Acc, Made, Stack, R);
value(<<$N, N:64/float-little, Rest/binary>>, In, Acc, Made, Stack, R) ->
    next(Rest, N, In, Acc, Made, Stack, R);
value(<<$N, Bits:8/binary, Rest/binary>>, In, Acc, Made, Stack, R) ->
    next(Rest, no_number(Bits), In, Acc, Made, Stack, R);
value(<<$T, Rest/binary>>, In, Acc, Made, Stack, R) -> next(Rest, true, In, Acc, Made, Stack, R);
value(<<$F, Rest/binary>>, In, Acc, Made, Stack, R) -> next(Rest, false, In, Acc, Made, Stack, R);
value(<<$0, Rest/binary>>, In, Acc, Made, Stack, R) -> next(Rest, null, In, Acc, Made, Stack, R);
value(<<$_, Rest/binary>>, In, Acc, Made, Stack, R) ->
    next(Rest, undefined, In, Acc, Made, Stack, R);
value(<<0, Rest/binary>>, In, Acc, Made, Stack, R) -> value(Rest, In, Acc, Made, Stack, R);
value(<<$", Rest/binary>>, In, Acc, Made, Stack, R) ->
    {Bytes, Rest1} = counted(Rest),
    next(Rest1, string(Bytes), In, Acc, Made, Stack, R);
value(<<$c, Rest/binary>>, In, Acc, Made, Stack, R) ->
    {Units, Rest1} = counted(Rest),
    next(Rest1, utf16_string(Units), In, Acc, Made, Stack, R);
value(<<$D, Time:8/binary, Rest/binary>>, In, Acc, Made, Stack, R) ->
    Id = R#r.next,
    Proto = element(?BUILTINPAIR_AS_PROTO, element(?REALM_DATE, realm(R))),
    next(Rest, Id, In, Acc, [bare({?DATEOBJ_TAG, time(Time)}, Proto) | Made], Stack,
         R#r{next = Id + 1});
value(<<$Z, Rest/binary>>, In, Acc, Made, Stack, R) ->
    {Sizes, Rest1} = varint(Rest),
    Size = Sizes bsr 1,
    case Rest1 of
        <<N:Size/unit:8-little, Rest2/binary>> ->
            Signed = case Sizes band 1 of 0 -> N; 1 -> -N end,
            next(Rest2, {js_bigint, Signed}, In, Acc, Made, Stack, R);
        _ -> throw(not_plain)
    end;
value(<<$\\, Rest/binary>>, In, Acc, Made, Stack, #r{views = ?NUMBERED_VIEWS(Before, _)} = R) ->
    Size = byte_size(Before),
    case Rest of
        <<Before:Size/binary, Number, Rest1/binary>> ->
            {Bytes, Rest2} = counted(Rest1),
            Id = R#r.next,
            Cell = view(Number, Bytes, R#r.size - byte_size(Rest2) - byte_size(Bytes), R),
            next(Rest2, Id, In, Acc, [Cell | Made], Stack, R#r{next = Id + 1});
        _ -> throw(not_plain)
    end;
value(_, _, _, _, _, _) -> throw(not_plain).

%% goes on after V
next(Rest, V, member, Acc, Made, Stack, R) -> key(Rest, [V | Acc], Made, Stack, R);
next(Rest, V, key, Acc, Made, Stack, R) when is_binary(V) ->
    value(Rest, member, [V | Acc], Made, Stack, R);
next(Rest, V, key, Acc, Made, Stack, R) when is_integer(V), not ?IS_HANDLE(V), V >= 0 ->
    value(Rest, member, [integer_to_binary(V) | Acc], Made, Stack, R);
next(Rest, {?STR_TAG, Text, _, _}, key, Acc, Made, Stack, R) ->
    value(Rest, member, [Text | Acc], Made, Stack, R);
next(Rest, V, Left, Acc, Made, Stack, R) when is_integer(Left) ->
    item(Rest, Left, [V | Acc], Made, Stack, R);
next(Rest, V, entry, Acc, Made, Stack, R) -> entry(Rest, [V | Acc], Made, Stack, R);
next(Rest, V, top, [], Made, [], R) -> {V, Rest, Made, R};
next(_, _, _, _, _, _, _) -> throw(not_plain).

key(<<$", Len, Bytes:Len/binary, Rest/binary>>, Acc, Made, Stack, R) when Len < 128 ->
    case is_ascii(Bytes) of
        true -> value(Rest, member, [Bytes | Acc], Made, Stack, R);
        false -> next(Rest, string(Bytes), key, Acc, Made, Stack, R)
    end;
key(<<${, Rest/binary>>, Acc, Made, [Id, In, Acc1, Made1 | Stack], R) when not is_tuple(In) ->
    made(after_count(Rest, length(Acc) div 2), object, Acc, Made, Id, In, Acc1, Made1, Stack, R);
key(<<$@, Rest/binary>>, Acc, Made, [Id, {sparse, Len}, In, Acc1, Made1 | Stack], R) ->
    Rest1 = after_count(after_count(Rest, length(Acc) div 2), Len),
    Items = full(Acc, Len, []),
    made(Rest1, array, Items, Made, Id, In, Acc1, Made1, Stack, R);
key(<<0, Rest/binary>>, Acc, Made, Stack, R) -> key(Rest, Acc, Made, Stack, R);
key(Rest, Acc, Made, Stack, R) -> value(Rest, key, Acc, Made, Stack, R).

item(Rest, Left, Acc, Made, Stack, R) when Left > 0 ->
    value(Rest, Left - 1, Acc, Made, Stack, R);
%% with no names beside them
item(<<$$, 0, Rest/binary>>, 0, Acc, Made, [Id, Len, In, Acc1, Made1 | Stack], R) ->
    made(after_count(Rest, Len), array, lists:reverse(Acc), Made, Id, In, Acc1, Made1, Stack, R);
item(<<0, Rest/binary>>, 0, Acc, Made, Stack, R) -> item(Rest, 0, Acc, Made, Stack, R);
item(_, _, _, _, _, _) -> throw(not_plain).

entry(<<End, Rest/binary>>, Acc, Made, [End, Id, In, Acc1, Made1 | Stack], R) ->
    Kind = case End of $: -> map; $, -> set end,
    made(after_count(Rest, length(Acc)), Kind, Acc, Made, Id, In, Acc1, Made1, Stack, R);
entry(<<0, Rest/binary>>, Acc, Made, Stack, R) -> entry(Rest, Acc, Made, Stack, R);
entry(Rest, Acc, Made, Stack, R) -> value(Rest, entry, Acc, Made, Stack, R).

%% goes on after the object Id, of which everything is read. Within is what was made for it
made(Rest, Kind, Parts, Within, Id, In, Acc, Made, Stack, #r{env = Env} = R) ->
    {Cell, Env1} = case Kind of
        object -> object_of(Env, Parts, Id - R#r.first);
        array ->
            Proto = ?REALM_SHARES(?REALMSHARED_ARRAY_PROTO, realm(R)),
            {{?SARRAY_TAG, arc_tree_array_ffi:from_list(Parts), Proto}, Env};
        map ->
            Proto = ?REALM_SHARES(?REALMSHARED_MAP_PROTO, realm(R)),
            {bare({?MAPOBJ_TAG, arc_ordered_entries_ffi:from_list(entries(Parts, []))}, Proto), Env};
        set ->
            Proto = ?REALM_SHARES(?REALMSHARED_SET_PROTO, realm(R)),
            Table = arc_ordered_entries_ffi:from_list(
                      [{arc_rt_val_ffi:map_key(V), V} || V <- lists:reverse(Parts)]),
            {bare({?SETOBJ_TAG, Table}, Proto), Env}
    end,
    Made1 = case Within of
        [] -> [Cell | Made];
        _ -> [[Cell | lists:reverse(Within)] | Made]
    end,
    next(Rest, Id, In, Acc, Made1, Stack, R#r{env = Env1}).

object_of(Env, Members, Nth) ->
    case arc_rt_json_ffi:object_cell(Env, Members, Nth) of
        miss -> throw(not_plain);
        Made -> Made
    end.

bare(Kind, {?SOME, _} = Proto) -> {?SOBJECT_TAG, Kind, Proto, #{}, ?ELEMS_NONE, true}.

entries([V, K | Parts], Entries) -> entries(Parts, [{arc_rt_val_ffi:map_key(K), V} | Entries]);
entries([], Entries) -> Entries;
entries(_, _) -> throw(not_plain).

%% the items of an array that was written by index, unless there are holes or names
full([V, K | Members], N, Items) when N > 0 ->
    case integer_to_binary(N - 1) of
        K -> full(Members, N - 1, [V | Items]);
        _ -> throw(not_plain)
    end;
full([], 0, Items) -> Items;
full(_, _, _) -> throw(not_plain).

%% a view is one of the bytes that are being read, as in node, where its elements can
%% start there. Else it gets a copy
view(Number, Bytes, At, #r{env = Env, views = ?NUMBERED_VIEWS(_, BufferProto)} = R) ->
    St = element(1, Env),
    Kind = view_kind(Number),
    Proto = case Number of
        ?BUFFER_VIEW -> BufferProto;
        _ -> proto_of(Kind, St)
    end,
    Size = 'arc@rt@typed_array_bytes':elem_size(Kind),
    byte_size(Bytes) rem Size =:= 0 orelse throw(not_plain),
    {Source, Offset} = source(R#r.source, St),
    Len = byte_size(Bytes) div Size,
    case (Offset + At) rem Size of
        0 -> {?STYPEDARRAY_TAG, Source, Kind, Offset + At, Len, Proto};
        _ ->
            Pair = element(?REALM_ARRAY_BUFFER, realm(R)),
            Buffer = {?SBUFFER_TAG, binary:copy(Bytes), element(?BUILTINPAIR_PROTOTYPE, Pair)},
            {with_copy, Buffer, {?STYPEDARRAY_TAG, none, Kind, 0, Len, Proto}}
    end.

source(Id, St) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?STYPEDARRAY_TAG, Buffer, _, Offset, _, _} ->
            case arc_rt_arena_ffi:get(Buffer, Cells) of
                {?SBUFFER_TAG, _, _} -> {Buffer, Offset};
                _ -> throw(not_plain)
            end;
        _ -> throw(not_plain)
    end.

view_kind(0) -> {num_kind, int8_kind};
view_kind(1) -> {num_kind, uint8_kind};
view_kind(2) -> {num_kind, uint8_clamped_kind};
view_kind(3) -> {num_kind, int16_kind};
view_kind(4) -> {num_kind, uint16_kind};
view_kind(5) -> {num_kind, int32_kind};
view_kind(6) -> {num_kind, uint32_kind};
view_kind(7) -> {num_kind, float32_kind};
view_kind(8) -> {num_kind, float64_kind};
view_kind(?BUFFER_VIEW) -> {num_kind, uint8_kind};
view_kind(11) -> {big_kind, big_int64_kind};
view_kind(12) -> {big_kind, big_uint64_kind};
view_kind(13) -> {num_kind, float16_kind};
view_kind(_) -> throw(not_plain).

%% the cells by their ids, and the buffers that views got for their own, from Next on
in_order(Made, Next, Cells, Copies) ->
    {Cells1, Copies1, _} = lists:foldl(fun placed/2, {Cells, Copies, Next}, lists:reverse(Made)),
    {lists:reverse(Cells1), lists:reverse(Copies1)}.

placed([_ | _] = Nested, Placed) -> lists:foldl(fun placed/2, Placed, Nested);
placed({with_copy, Buffer, View}, {Cells, Copies, Next}) ->
    {[setelement(2, View, Next) | Cells], [Buffer | Copies], Next + 1};
placed(Cell, {Cells, Copies, Next}) -> {[Cell | Cells], Copies, Next}.

varint(Bin) -> varint(Bin, 0, 0).

varint(<<More:1, Low:7, Rest/binary>>, N, Shift) when Shift < 35 ->
    case More of
        0 when N bor (Low bsl Shift) < 1 bsl 32 -> {N bor (Low bsl Shift), Rest};
        1 -> varint(Rest, N bor (Low bsl Shift), Shift + 7);
        _ -> throw(not_plain)
    end;
varint(_, _, _) -> throw(not_plain).

after_count(Bin, Count) ->
    case varint(Bin) of
        {Count, Rest} -> Rest;
        _ -> throw(not_plain)
    end.

counted(Bin) ->
    case varint(Bin) of
        {Len, <<Rest/binary>>} when byte_size(Rest) >= Len ->
            <<Bytes:Len/binary, Rest1/binary>> = Rest,
            {Bytes, Rest1};
        _ -> throw(not_plain)
    end.

no_number(<<?INFINITY>>) -> js_inf;
no_number(<<?MINUS_INFINITY>>) -> js_neg_inf;
no_number(_) -> js_nan.

time(<<Time:64/float-little>>) when abs(Time) =< ?LATEST_TIME ->
    case whole(Time) of
        N when is_integer(N) -> N;
        _ -> throw(not_plain)
    end;
time(Bits) ->
    case no_number(Bits) of
        js_nan -> js_nan;
        _ -> throw(not_plain)
    end.

%% a long one would keep all of the bytes that it came with
string(Bytes) ->
    case is_ascii(Bytes) of
        true when byte_size(Bytes) > 64 -> binary:copy(Bytes);
        true -> Bytes;
        false -> arc_rt_js_string_ffi:from_text(unicode:characters_to_binary(Bytes, latin1, utf8))
    end.

utf16_string(Units) ->
    case unicode:characters_to_binary(Units, {utf16, little}, utf8) of
        Text when is_binary(Text) -> arc_rt_js_string_ffi:from_text(Text);
        _ -> throw(not_plain)
    end.

realm(#r{env = Env}) -> element(?AGENT_REALM, element(1, Env)).
