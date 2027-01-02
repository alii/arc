%% The structs and arrays of WebAssembly. Each is an opaque object in arc's heap, see
%% `arc/host.opaque_head`, so js can hold one and it can hold what js has, and one collector
%% frees both. A reference to one is its number in the heap, which is what js has of an
%% object too.
%%
%% A struct is {Head, none, Field, ...}, where the head has the struct's type. An array
%% of references or numbers is the same up to ?FLAT elements, and has a tree of them as
%% its only value above that, which for numbers is {untraced, Tree}. An array of i8 or
%% i16 has its length and then words, of 7 or 3 elements each with the first one lowest,
%% so that text takes little room
-module(spark_wasm_objects_ffi).
-export([head/1, field/3, set_field/4, length/2, element/4, set_element/5, test/1, cast/3,
         new_array/4, new_fixed/3, new_from_data/3, size_limit/3, weight/2, check/4, fill/6, copy/7,
         set_all/4, set_bytes/5, bytes/4, numbers_in/2, width/1, descends/3, of_any/1, is_one_of/3,
         defined/2, text/4, with_text/4]).
-compile({no_auto_import, [element/2]}).

-include("spark_wasm.hrl").

-define(FLAT, 32).
-define(IS_HANDLE(V), (is_integer(V) andalso V >= 16#400000000000000)).
-define(IS_I31(V), (is_integer(V) andalso V >= -16#40000000 andalso V < 16#40000000)).
-define(AT(I, T), erlang:element(I, T)).

head(Type) -> arc@host:opaque_head(Type).

get(?NULL, S) -> trap(null_reference, S);
get(Id, #state{cells = Cells}) -> arc_rt_arena_ffi:get(Id, Cells).

put(Id, Cell, #state{cells = Cells} = S) ->
    S#state{cells = arc_rt_arena_ffi:set(Id, Cell, Cells)}.

trap(What, S) -> spark_wasm_memory_ffi:trap(What, S).

%% --- structs

field(_, ?NULL, S) -> trap(null_reference, S);
field(At, Id, #state{cells = Cells}) -> ?AT(At, arc_rt_arena_ffi:get(Id, Cells)).

set_field(_, ?NULL, _, S) -> trap(null_reference, S);
set_field(At, Id, V, #state{cells = Cells} = S) ->
    Cell = setelement(At, arc_rt_arena_ffi:get(Id, Cells), V),
    S#state{cells = arc_rt_arena_ffi:set(Id, Cell, Cells)}.

%% --- arrays

length(Id, S) -> elements_in(get(Id, S)).

elements_in(Cell) ->
    case ?AT(4, ?AT(1, Cell)) of
        {defined, packed_form, _, _} -> ?AT(3, Cell);
        _ ->
            case Cell of
                {_, _, {js_vec, Size, _, _, _, _}} -> Size;
                {_, _, {untraced, Tree}} -> ?TREE:size(Tree);
                _ -> tuple_size(Cell) - 2
            end
    end.

element(bytes, I, Id, S) ->
    case get(Id, S) of
        Cell when I < ?AT(3, Cell) ->
            (word(I div 7, Cell) bsr ((I rem 7) bsl 3)) band 16#FF;
        _ -> trap(array_out_of_bounds, S)
    end;
element(shorts, I, Id, S) ->
    case get(Id, S) of
        Cell when I < ?AT(3, Cell) ->
            (word(I div 3, Cell) bsr ((I rem 3) bsl 4)) band 16#FFFF;
        _ -> trap(array_out_of_bounds, S)
    end;
element(_, I, Id, S) ->
    case get(Id, S) of
        {_, _, {js_vec, Size, _, _, _, _} = Tree} when I < Size -> ?TREE:get_or_hole(I, Tree);
        {_, _, {untraced, {js_vec, Size, _, _, _, _} = Tree}} when I < Size ->
            ?TREE:get_or_hole(I, Tree);
        {_, _, {js_vec, _, _, _, _, _}} -> trap(array_out_of_bounds, S);
        {_, _, {untraced, _}} -> trap(array_out_of_bounds, S);
        Cell when I + 3 =< tuple_size(Cell) -> ?AT(I + 3, Cell);
        _ -> trap(array_out_of_bounds, S)
    end.

-compile({inline, [word/2]}).
word(At, {_, _, _, {untraced, Tree}}) -> ?TREE:get_or_hole(At, Tree);
word(At, Cell) -> ?AT(At + 4, Cell).

set_word(At, Word, {Head, None, Length, {untraced, Tree}}) ->
    {Head, None, Length, {untraced, ?TREE:set(At, Word, Tree)}};
set_word(At, Word, Cell) -> setelement(At + 4, Cell, Word).

set_element(bytes, I, V, Id, S) ->
    case get(Id, S) of
        Cell when I < ?AT(3, Cell) ->
            At = I div 7,
            put(Id, set_word(At, with_bits(word(At, Cell), (I rem 7) bsl 3, 16#FF, V), Cell), S);
        _ -> trap(array_out_of_bounds, S)
    end;
set_element(shorts, I, V, Id, S) ->
    case get(Id, S) of
        Cell when I < ?AT(3, Cell) ->
            At = I div 3,
            put(Id, set_word(At, with_bits(word(At, Cell), (I rem 3) bsl 4, 16#FFFF, V), Cell), S);
        _ -> trap(array_out_of_bounds, S)
    end;
set_element(_, I, V, Id, S) ->
    case get(Id, S) of
        {Head, None, {js_vec, Size, _, _, _, _} = Tree} when I < Size ->
            put(Id, {Head, None, ?TREE:set(I, V, Tree)}, S);
        {Head, None, {untraced, {js_vec, Size, _, _, _, _} = Tree}} when I < Size ->
            put(Id, {Head, None, {untraced, ?TREE:set(I, V, Tree)}}, S);
        {_, _, {js_vec, _, _, _, _, _}} -> trap(array_out_of_bounds, S);
        {_, _, {untraced, _}} -> trap(array_out_of_bounds, S);
        Cell when I + 3 =< tuple_size(Cell) -> put(Id, setelement(I + 3, Cell, V), S);
        _ -> trap(array_out_of_bounds, S)
    end.

with_bits(Word, Shift, Mask, V) -> (Word band bnot (Mask bsl Shift)) bor (V bsl Shift).

%% how many bytes an element has in the data of a module
width(packed8) -> 1;
width(packed16) -> 2;
width({whole, Type}) when Type =:= i32; Type =:= f32 -> 4;
width({whole, v128}) -> 16;
width({whole, _}) -> 8.

%% as in V8, where no object is larger than this
size_limit(Of, Size, S) ->
    Width = case Of of bytes -> 1; shorts -> 2; _ -> 8 end,
    Size > (16#3FFFFFFF - 24) div Width andalso trap(array_too_large, S).

%% in words
weight(bytes, Size) -> Size div 7;
weight(shorts, Size) -> Size div 3;
weight(_, Size) -> Size.

new_array(Head, bytes, V, Size) -> of_words(Head, Size, V * 16#01010101010101, (Size + 6) div 7);
new_array(Head, shorts, V, Size) -> of_words(Head, Size, V * 16#000100010001, (Size + 2) div 3);
new_array(Head, _, V, Size) when Size =< ?FLAT ->
    erlang:make_tuple(Size + 2, V, [{1, Head}, {2, none}]);
new_array(Head, references, V, Size) -> {Head, none, ?TREE:filled_in_parts(Size, V)};
new_array(Head, numbers, V, Size) -> {Head, none, {untraced, ?TREE:filled_in_parts(Size, V)}}.

of_words(Head, Size, Word, Count) when Count =< ?FLAT ->
    erlang:make_tuple(Count + 3, Word, [{1, Head}, {2, none}, {3, Size}]);
of_words(Head, Size, Word, Count) ->
    {Head, none, Size, {untraced, ?TREE:filled_in_parts(Count, Word)}}.

new_fixed(Head, bytes, Values) -> new_from_bytes(Head, bytes, list_to_binary(Values));
new_fixed(Head, shorts, Values) ->
    new_from_bytes(Head, shorts, << <<V:16/little>> || V <- Values >>);
new_fixed(Head, Kind, Values) ->
    Size = erlang:length(Values),
    if
        Size =< ?FLAT -> list_to_tuple([Head, none | Values]);
        Kind =:= references -> {Head, none, tree(Values, Size)};
        true -> {Head, none, {untraced, tree(Values, Size)}}
    end.

%% from_list gives a longer one without parts, which every write would copy whole
tree(Values, Size) -> ?TREE:set_list(0, Values, ?TREE:filled_in_parts(Size, ?NULL)).

new_from_data(Head, packed8, Bytes) -> new_from_bytes(Head, bytes, Bytes);
new_from_data(Head, packed16, Bytes) -> new_from_bytes(Head, shorts, Bytes);
new_from_data(Head, Storage, Bytes) -> new_fixed(Head, numbers, numbers_in(Storage, Bytes)).

new_from_bytes(Head, Kind, Bytes) ->
    Words = words(Kind, Bytes),
    Count = erlang:length(Words),
    Size = case Kind of bytes -> byte_size(Bytes); shorts -> byte_size(Bytes) bsr 1 end,
    if
        Count =< ?FLAT -> list_to_tuple([Head, none, Size | Words]);
        true -> {Head, none, Size, {untraced, tree(Words, Count)}}
    end.

words(bytes, Bytes) -> words_of(7, Bytes);
words(shorts, Bytes) -> words_of(6, Bytes).

words_of(Width, Bytes) ->
    Bits = Width bsl 3,
    Whole = [Word || <<Word:Bits/little>> <= Bytes],
    case byte_size(Bytes) rem Width of
        0 -> Whole;
        Rest ->
            RestBits = Rest bsl 3,
            <<Last:RestBits/little>> = binary:part(Bytes, byte_size(Bytes), -Rest),
            Whole ++ [Last]
    end.

numbers_in({whole, i32}, Bytes) -> [V || <<V:32/little>> <= Bytes];
numbers_in({whole, v128}, Bytes) -> [V || <<V:128/little>> <= Bytes];
numbers_in({whole, i64}, Bytes) -> [V || <<V:64/little-signed>> <= Bytes];
numbers_in({whole, f32}, Bytes) ->
    [spark_wasm_numbers_ffi:f32_from_bits(V) || <<V:32/little>> <= Bytes];
numbers_in({whole, f64}, Bytes) ->
    [spark_wasm_numbers_ffi:f64_from_bits(V) || <<V:64/little>> <= Bytes].

%% --- many elements at once

check(Id, From, Size, S) -> within(From, Size, get(Id, S), S).

within(From, Size, Cell, S) ->
    From + Size =< elements_in(Cell) orelse trap(array_out_of_bounds, S).

fill(Kind, Id, At, V, Size, S) ->
    Cell = get(Id, S),
    within(At, Size, Cell, S),
    case Kind of
        _ when Size =:= 0 -> S;
        bytes -> put(Id, written(7, At, binary:copy(<<V>>, Size), Cell), S);
        shorts -> put(Id, written(6, At bsl 1, binary:copy(<<V:16/little>>, Size), Cell), S);
        _ when Size > ?FLAT, At =:= 0 ->
            case elements_in(Cell) of
                Size -> put(Id, new_array(?AT(1, Cell), Kind, V, Size), S);
                _ -> put(Id, with_values(At, lists:duplicate(Size, V), Cell), S)
            end;
        _ -> put(Id, with_values(At, lists:duplicate(Size, V), Cell), S)
    end.

copy(Kind, To, At, FromId, From, Size, S) ->
    Cell = get(To, S),
    Source = get(FromId, S),
    within(At, Size, Cell, S),
    within(From, Size, Source, S),
    case Kind of
        _ when Size =:= 0 -> S;
        bytes -> put(To, written(7, At, read(7, From, Size, Source), Cell), S);
        shorts -> put(To, written(6, At bsl 1, read(6, From bsl 1, Size bsl 1, Source), Cell), S);
        _ -> put(To, with_values(At, read_values(From, Size, Source), Cell), S)
    end.

set_all(_, _, [], S) -> S;
set_all(Id, At, Values, S) -> put(Id, with_values(At, Values, get(Id, S)), S).

set_bytes(_, _, _, <<>>, S) -> S;
set_bytes(Kind, Id, At, Bytes, S) ->
    {Width, Unit} = units(Kind),
    put(Id, written(Width, At * Unit, Bytes, get(Id, S)), S).

units(bytes) -> {7, 1};
units(shorts) -> {6, 2}.

%% a part of a packed array as bytes
bytes(Kind, From, Size, Cell) ->
    {Width, Unit} = units(Kind),
    case Size of
        0 -> <<>>;
        _ -> read(Width, From * Unit, Size * Unit, Cell)
    end.

read_values(From, Size, {_, _, {js_vec, _, _, _, _, _} = Tree}) ->
    ?TREE:between(Tree, From, From + Size - 1);
read_values(From, Size, {_, _, {untraced, Tree}}) -> ?TREE:between(Tree, From, From + Size - 1);
read_values(From, Size, Cell) -> elements(Cell, From + 3, From + Size + 2).

elements(Cell, I, To) when I =< To -> [?AT(I, Cell) | elements(Cell, I + 1, To)];
elements(_, _, _) -> [].

with_values(At, Values, {Head, None, {js_vec, _, _, _, _, _} = Tree}) ->
    {Head, None, ?TREE:set_list(At, Values, Tree)};
with_values(At, Values, {Head, None, {untraced, Tree}}) ->
    {Head, None, {untraced, ?TREE:set_list(At, Values, Tree)}};
with_values(At, Values, Cell) -> ?TREE:set_list(At + 2, Values, Cell).

%% so many bytes from one on, where words have that many each
read(Width, From, Size, Cell) ->
    First = From div Width,
    Last = (From + Size - 1) div Width,
    Bits = Width bsl 3,
    Words = << <<Word:Bits/little>> || Word <- words_between(First, Last, Cell) >>,
    binary:part(Words, From - First * Width, Size).

words_between(First, Last, {_, _, _, {untraced, Tree}}) -> ?TREE:between(Tree, First, Last);
words_between(First, Last, Cell) -> elements(Cell, First + 4, Last + 4).

written(Width, At, Bytes, Cell) ->
    First = At div Width,
    Before = At - First * Width,
    End = At + byte_size(Bytes),
    Last = (End - 1) div Width,
    After = (Last + 1) * Width - End,
    BeforeBits = Before bsl 3,
    AfterBits = After bsl 3,
    EndBits = (Width - After) bsl 3,
    Head = word(First, Cell) band ((1 bsl BeforeBits) - 1),
    Tail = (word(Last, Cell) band ((1 bsl (Width bsl 3)) - 1)) bsr EndBits,
    Words = words_of(Width, <<Head:BeforeBits/little, Bytes/binary, Tail:AfterBits/little>>),
    with_words(First, Words, Cell).

with_words(At, Words, {Head, None, Length, {untraced, Tree}}) ->
    {Head, None, Length, {untraced, ?TREE:set_list(At, Words, Tree)}};
with_words(At, Words, Cell) -> ?TREE:set_list(At + 3, Words, Cell).

%% --- what something is

cast(Test, V, S) ->
    case Test(V, S) of
        true -> V;
        false -> trap(illegal_cast, S)
    end.

%% a function that says whether a value is one of those
test({test, Heap, Nullable}) ->
    case Heap of
        _ when Heap =:= any; Heap =:= any_func; Heap =:= any_extern; Heap =:= any_exn ->
            fun(?NULL, _) -> Nullable; (_, _) -> true end;
        _ when Heap =:= no_any; Heap =:= no_func; Heap =:= no_extern; Heap =:= no_exn ->
            fun(?NULL, _) -> Nullable; (_, _) -> false end;
        i31 -> fun(?NULL, _) -> Nullable; (V, _) -> ?IS_I31(V) end;
        eq ->
            fun(?NULL, _) -> Nullable;
               (V, _) when ?IS_I31(V) -> true;
               (V, S) -> type_of(V, S) =/= none
            end;
        any_struct ->
            fun(?NULL, _) -> Nullable;
               (V, S) ->
                    case type_of(V, S) of
                        {defined, struct_form, _, _} -> true;
                        _ -> false
                    end
            end;
        any_array ->
            fun(?NULL, _) -> Nullable;
               (V, S) ->
                    case type_of(V, S) of
                        {defined, Form, _, _} -> Form =/= struct_form;
                        none -> false
                    end
            end;
        {'of', {defined, func_form, Id, Line}} ->
            Depth = tuple_size(Line),
            fun(?NULL, _) -> Nullable;
               ({reference, {untraced, {signature, Type, _}}, _, _}, _) ->
                    descends(Type, Id, Depth)
            end;
        {'of', {defined, _, Id, Line}} ->
            Depth = tuple_size(Line),
            fun(?NULL, _) -> Nullable;
               (V, #state{cells = Cells}) when ?IS_HANDLE(V) ->
                    case ?AT(1, arc_rt_arena_ffi:get(V, Cells)) of
                        {_, _, _, {defined, _, Id, _}} -> true;
                        {_, _, _, Type} when ?AT(1, Type) =:= defined -> descends(Type, Id, Depth);
                        _ -> false
                    end;
               (_, _) -> false
            end
    end.

%% of a struct or an array, and none for what js has
type_of(V, #state{cells = Cells}) when ?IS_HANDLE(V) ->
    case ?AT(1, arc_rt_arena_ffi:get(V, Cells)) of
        {_, _, _, Type} when ?AT(1, Type) =:= defined -> Type;
        _ -> none
    end;
type_of(_, _) -> none.

descends({defined, _, _, Line}, Id, Depth) ->
    tuple_size(Line) >= Depth andalso ?AT(Depth, Line) =:= Id.

%% --- for js

%% a whole number is the same one however js has it, except for -0
of_any(V) when is_float(V), V >= -1073741824.0, V < 1073741824.0, V =/= -0.0 ->
    case trunc(V) of
        Whole when Whole == V -> Whole;
        _ -> V
    end;
of_any(V) -> V.

is_one_of(Test, V, Cells) -> (test(Test))(V, #state{cells = Cells}).

defined(V, Cells) ->
    case type_of(V, #state{cells = Cells}) of
        none -> none;
        Type -> {some, Type}
    end.

text(?NULL, _, _, _) -> {error, <<"null_reference">>};
text(Id, From, To, Cells) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    case From =< To andalso To =< elements_in(Cell) of
        true -> {ok, spark_buffer_ffi:decode(bytes(shorts, From, To - From, Cell), utf16le)};
        false -> {error, <<"array_out_of_bounds">>}
    end.

with_text(?NULL, _, _, _) -> {error, <<"null_reference">>};
with_text(Id, At, Text, Cells) ->
    Bytes = spark_buffer_ffi:encode(Text, utf16le, infinity),
    Length = byte_size(Bytes) bsr 1,
    case At + Length =< elements_in(arc_rt_arena_ffi:get(Id, Cells)) of
        true ->
            #state{cells = Cells1} = set_bytes(shorts, Id, At, Bytes, #state{cells = Cells}),
            {ok, {Length, Cells1}};
        false -> {error, <<"array_out_of_bounds">>}
    end.
