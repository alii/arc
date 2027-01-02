%% Instances of WebAssembly modules while their code runs: what the code does that
%% reaches outside of its own locals and memory. `instance.gleam` has what they are
%% in the heap
-module(spark_wasm_ffi).
-export([state/1, parts/1, unsettled/1, after_collection/5, call/3,
         run_reference/3, resume/3, resume_with_error/3, initialised/2, grown_table/4]).
%% for spark_wasm_code_ffi
-export([throw/5, grow_memory/2, init_memory/5, set_table/4, get_table/3, grow_table/4,
         fill_table/5, copy_table/6, init_table/6, reference/2, call_reference/4,
         call_import/4, with_function/2, values_of/3, switched/2, drop/2, collected/3, weighed/2,
         array_of_data/6, array_of_elements/5, init_array_data/7, init_array_elements/6]).

-include("spark_wasm.hrl").

-compile({inline, [unsettled/2, with_room/3]}).

-define(MEMORY, spark_wasm_memory_ffi).
-define(CODE, spark_wasm_code_ffi).
-define(INSTANCE, 'spark@wasm@instance').
-define(OBJECTS, spark_wasm_objects_ffi).
-define(MOST_ENTRIES, 10000000).

state({parts, Blocks, _, Size, Globals, Tables, Codes, Cells, NextId, Due, Segments,
       Entered, Context}) ->
    #state{blocks = Blocks, size = Size, globals = Globals, tables = Tables, codes = Codes,
           cells = Cells, next_id = NextId,
           rest = #rest{due = Due, segments = Segments, entered = Entered, context = Context}}.

parts(#state{touched = Touched} = S) -> unsettled(?MEMORY:settled(S), Touched =/= []).

%% with the memory as it was when the run began
unsettled(S) -> unsettled(S, false).

unsettled(#state{blocks = Blocks, size = Size, globals = Globals, tables = Tables, codes = Codes,
                 cells = Cells, next_id = NextId,
                 rest = #rest{due = Due, segments = Segments, entered = Entered,
                              context = Context}}, IsWritten) ->
    {parts, Blocks, IsWritten, Size, Globals, Tables, Codes, Cells, NextId, Due, Segments, Entered,
     Context}.

%% --- from outside. Each gives an Outcome

call(Index, Arguments, S) ->
    running(fun() -> ?CODE:call(Index, Arguments, S, base()) end).

run_reference(Reference, Arguments, S) ->
    running(fun() -> call_reference(Reference, Arguments, S, base()) end).

%% with what the promise gave
resume(Values, Frames, S) ->
    running(fun() -> ?CODE:return(packed(Values), S, Frames) end).

resume_with_error(Exception, Frames, S) ->
    running(fun() -> ?CODE:unwind(Exception, none, S, Frames) end).

running(Run) ->
    try Run()
    catch
        throw:{trap, What, S} when is_atom(What) -> {trapped, S, atom_to_binary(What)};
        throw:{trap, What, S} -> {trapped, S, What}
    end.

base() -> {fun(Value, _, S, _) -> {done, S, unpacked(Value)} end, none, none, 0}.

packed([]) -> none;
packed([Value]) -> Value;
packed(Values) -> Values.

unpacked(none) -> [];
unpacked(Values) when is_list(Values) -> Values;
unpacked(Value) -> [Value].

%% the js objects that the frames hold. A number can look like one, which then only
%% stays for longer
held(none, Found) -> Found;
held({'catch', _, K, _}, Found) -> held(K, Found);
held({_, none, K, _}, Found) -> held(K, Found);
held({_, L, K, _}, Found) ->
    held(K, in_places(L, tuple_size(L), Found)).

%% without the first, which has the function's own loops
in_places(_, 1, Found) -> Found;
in_places(L, I, Found) -> in_places(L, I - 1, arc_rt_gc_ffi:push_refs(element(I, L), Found)).

%% --- garbage

%% once there are enough new objects
collected(L, S, K) -> ?INSTANCE:collected(S, held(K, in_places(L, tuple_size(L), []))).

after_collection(#state{rest = Rest} = S, Cells, Due, Entered, Context) ->
    arc_rt_store_ffi:collected(),
    S#state{cells = Cells, rest = Rest#rest{due = Due, entered = Entered, context = Context}}.

%% after something came into the heap with that many elements
weighed(Elements, #state{rest = Rest} = S) ->
    {Due, Context} = ?INSTANCE:weighed(Rest#rest.context, Rest#rest.entered, Elements),
    S#state{rest = Rest#rest{
        due = case Rest#rest.due of never -> never; _ -> Due end,
        context = Context
    }}.

%% Does it with none of it in the way, for what has objects where no collection would
%% see them. An atom is more than any number
undisturbed(Do, #state{rest = #rest{due = Due} = Rest} = S) ->
    {Result, S1} = Do(S#state{rest = Rest#rest{due = never}}),
    {Result, S1#state{rest = (S1#state.rest)#rest{due = Due}}}.

%% --- what an instance starts with

%% does these in order
initialised(Steps, #state{rest = Rest} = S0) ->
    S = S0#state{rest = Rest#rest{due = never}},
    running(fun() -> {done, lists:foldl(fun initialise/2, S, Steps), []} end).

initialise({set_global, Index, Code}, S) ->
    {Value, S1} = constant(Code, S),
    S1#state{globals = setelement(Index + 1, S1#state.globals, Value)};
initialise({fill_new_table, Table, Code}, #state{tables = Tables} = S) ->
    Size = ?TREE:size(element(Table + 1, Tables)),
    {Value, S1} = constant(Code, S),
    fill_table(Table, 0, Value, Size, S1);
initialise({place_elements, Index, Table, Offset}, S0) ->
    {Values, S1} = segment(Index, S0),
    {At, S} = constant(Offset, S1),
    At + length(Values) =< ?TREE:size(element(Table + 1, S#state.tables))
        orelse ?MEMORY:trap(<<"@table index is out of bounds">>, S),
    drop({dropped_elements, Index}, placed(Table, At, Values, S));
initialise({place_data, Index, Offset}, S0) ->
    Bytes = data(Index, S0),
    {At, S} = constant(Offset, S0),
    At + byte_size(Bytes) =< S#state.size
        orelse ?MEMORY:trap(no_room_for_data(Index, At, byte_size(Bytes), S#state.size), S),
    drop({dropped_data, Index}, ?MEMORY:write(At, Bytes, S));
initialise({drop_elements, Index}, S) -> drop({dropped_elements, Index}, S).

%% js puts the name of what it was called with in place of the @
no_room_for_data(Index, At, Length, Size) ->
    iolist_to_binary(io_lib:format(
        "@data segment ~b is out of bounds (offset ~b, length ~b, memory size ~b)",
        [Index, At, Length, Size])).

constant(Code, S) -> (?CODE:constant(Code))(S).

drop({dropped_elements, Index} = What, #state{rest = #rest{segments = Segments} = Rest} = S) ->
    Others = [Segment || Segment <- Segments, not is_made(Index, Segment)],
    S#state{rest = Rest#rest{segments = [What | Others]}};
drop(What, #state{rest = #rest{segments = Segments} = Rest} = S) ->
    S#state{rest = Rest#rest{segments = [What | Segments]}}.

is_made(Index, #made_elements{index = At}) -> At =:= Index;
is_made(_, _) -> false.

%% --- memory

grow_memory(By, S) -> ?INSTANCE:grow_running(S, By).

data(Index, #state{rest = #rest{segments = Segments, entered = Entered}}) ->
    case lists:member({dropped_data, Index}, Segments) of
        true -> <<>>;
        false -> ?INSTANCE:data(Entered, Index)
    end.

init_memory(Index, To, From, Size, S) ->
    Bytes = data(Index, S),
    To + Size =< S#state.size orelse ?MEMORY:trap(memory_out_of_bounds, S),
    From + Size =< byte_size(Bytes) orelse ?MEMORY:trap(memory_out_of_bounds, S),
    ?MEMORY:write(To, binary:part(Bytes, From, Size), S).

%% --- tables

get_table(Table, At, #state{tables = Tables} = S) ->
    Entries = element(Table + 1, Tables),
    case At < ?TREE:size(Entries) of
        true -> ?TREE:get_or_hole(At, Entries);
        false -> ?MEMORY:trap(table_out_of_bounds, S)
    end.

set_table(Table, At, Value, #state{tables = Tables} = S) ->
    Entries = element(Table + 1, Tables),
    case At < ?TREE:size(Entries) of
        true -> with_table(Table, ?TREE:set(At, Value, Entries), S);
        false -> ?MEMORY:trap(table_out_of_bounds, S)
    end.

with_table(Table, Entries, #state{tables = Tables} = S) ->
    S#state{tables = setelement(Table + 1, Tables, Entries)}.

grow_table(Table, By, Value, #state{tables = Tables} = S) ->
    Most = ?INSTANCE:most_entries(S, Table),
    Entries = element(Table + 1, Tables),
    case grown_table(Entries, By, Value, Most) of
        {ok, Grown} -> {?TREE:size(Entries), with_table(Table, Grown, S)};
        {error, nil} -> {?INSTANCE:no_room_in_table(S, Table), S}
    end.

grown_table(Entries, By, Value, Most) ->
    Size = ?TREE:size(Entries),
    if
        Size + By > Most; Size + By > ?MOST_ENTRIES -> {error, nil};
        By =:= 0 -> {ok, Entries};
        Size =:= 0, By > 32 -> {ok, ?TREE:filled_in_parts(By, Value)};
        true -> {ok, ?TREE:append_list(Entries, lists:duplicate(By, Value))}
    end.

fill_table(Table, At, Value, Size, #state{tables = Tables} = S) ->
    Entries = element(Table + 1, Tables),
    Whole = ?TREE:size(Entries),
    if
        At + Size > Whole -> ?MEMORY:trap(table_out_of_bounds, S);
        Size =:= Whole, Size > 32 -> with_table(Table, ?TREE:filled_in_parts(Size, Value), S);
        true -> placed(Table, At, lists:duplicate(Size, Value), S)
    end.

%% from one place on
placed(Table, At, Values, #state{tables = Tables} = S) ->
    Entries = element(Table + 1, Tables),
    At + length(Values) =< ?TREE:size(Entries) orelse ?MEMORY:trap(table_out_of_bounds, S),
    with_table(Table, ?TREE:set_list(At, Values, Entries), S).

copy_table(Table, FromTable, To, From, Size, #state{tables = Tables} = S) ->
    Source = element(FromTable + 1, Tables),
    From + Size =< ?TREE:size(Source) orelse ?MEMORY:trap(table_out_of_bounds, S),
    placed(Table, To, entries(Source, From, Size), S).

entries(_, _, 0) -> [];
entries(Entries, From, Size) -> ?TREE:between(Entries, From, From + Size - 1).

init_table(Table, Index, To, From, Size, S0) ->
    {Values, S} = segment(Index, S0),
    To + Size =< ?TREE:size(element(Table + 1, S#state.tables))
        orelse ?MEMORY:trap(table_out_of_bounds, S),
    From + Size =< length(Values) orelse ?MEMORY:trap(elements_out_of_bounds, S),
    placed(Table, To, lists:sublist(Values, From + 1, Size), S).

%% the values of a segment. Objects among them are made once, for the first time that
%% they are asked for
segment(Index, #state{rest = #rest{segments = Segments, entered = Entered}} = S) ->
    case values_in(Segments, Index) of
        none ->
            case ?INSTANCE:elements(Entered, Index) of
                {functions, Functions} -> {[reference(I, S) || I <- Functions], S};
                {expressions, Codes} -> made_segment(Index, Codes, S)
            end;
        Values -> {Values, S}
    end.

values_in([#made_elements{index = Index, values = Values} | _], Index) -> Values;
values_in([{dropped_elements, Index} | _], Index) -> [];
values_in([_ | Segments], Index) -> values_in(Segments, Index);
values_in([], _) -> none.

made_segment(Index, Codes, #state{next_id = Before} = S) ->
    {Values, S1} = undisturbed(fun(S0) -> lists:mapfoldl(fun constant/2, S0, Codes) end, S),
    case S1 of
        #state{next_id = Before} -> {Values, S1};
        #state{rest = #rest{segments = Segments} = Rest} ->
            Made = #made_elements{index = Index, values = Values},
            {Values, S1#state{rest = Rest#rest{segments = [Made | Segments]}}}
    end.

%% --- arrays of what segments have

array_of_data(Head, Storage, Data, From, Size, S) ->
    ?OBJECTS:new_from_data(Head, Storage, part_of_data(Storage, Data, From, Size, S)).

part_of_data(Storage, Data, From, Size, S) ->
    Bytes = data(Data, S),
    Length = Size * ?OBJECTS:width(Storage),
    From + Length =< byte_size(Bytes) orelse ?MEMORY:trap(data_out_of_bounds, S),
    binary:part(Bytes, From, Length).

array_of_elements(Head, Elements, From, Size, S) ->
    {Values, S1} = part_of_elements(Elements, From, Size, S),
    {?OBJECTS:new_fixed(Head, references, Values), S1}.

part_of_elements(Elements, From, Size, S) ->
    {Values, S1} = segment(Elements, S),
    From + Size =< length(Values) orelse ?MEMORY:trap(elements_out_of_bounds, S1),
    {lists:sublist(Values, From + 1, Size), S1}.

init_array_data(Storage, Data, Array, At, From, Size, S) ->
    ?OBJECTS:check(Array, At, Size, S),
    Bytes = part_of_data(Storage, Data, From, Size, S),
    case Storage of
        packed8 -> ?OBJECTS:set_bytes(bytes, Array, At, Bytes, S);
        packed16 -> ?OBJECTS:set_bytes(shorts, Array, At, Bytes, S);
        _ -> ?OBJECTS:set_all(Array, At, ?OBJECTS:numbers_in(Storage, Bytes), S)
    end.

init_array_elements(Elements, Array, At, From, Size, S) ->
    ?OBJECTS:check(Array, 0, 0, S),
    {Values, S1} = part_of_elements(Elements, From, Size, S),
    ?OBJECTS:check(Array, At, Size, S1),
    ?OBJECTS:set_all(Array, At, Values, S1).

%% --- calls

with_function(Index, #state{codes = Codes} = S) ->
    Code = ?CODE:function(?INSTANCE:function_code(?ENTERED(S), Index)),
    S#state{codes = setelement(Index + 1, Codes, Code)}.

reference(Index, S) -> ?INSTANCE:reference(?ENTERED(S), Index).

call_reference({reference, _, At, Index}, Arguments, S, K) ->
    case element(2, ?ENTERED(S)) of
        At -> ?CODE:call(Index, Arguments, S, K);
        Here ->
            Back = {fun(Value, _, S1, K1) -> ?CODE:return(Value, switched(Here, S1), K1) end,
                    {instance, Here}, K, element(4, K) + 1},
            ?CODE:call(Index, Arguments, switched(At, S), Back)
    end.

%% another instance goes on
switched(At, S) -> ?INSTANCE:switch(S, At).

call_import(Index, Arguments, S, K) ->
    case ?INSTANCE:imported(?ENTERED(S), Index) of
        {wasm_function, Reference} -> call_reference(Reference, Arguments, S, K);
        {js_function, Function, Type, false} ->
            case ?INSTANCE:call_js(S, Function, Type, Arguments) of
                {{ok, Values}, S1} -> ?CODE:return(packed(Values), with_room(Values, S1, K), K);
                {{error, Exception}, S1} ->
                    ?CODE:unwind(Exception, none, with_room(Exception, S1, K), K)
            end;
        {js_function, Function, Type, true} ->
            case ?INSTANCE:call_suspending(S, Function, Type, Arguments) of
                {{failed, Exception}, S1} -> ?CODE:unwind(Exception, none, S1, K);
                {{waiting, Promise}, S1} ->
                    {suspended, S1, Promise, Type, K, held(K, [])}
            end
    end.

%% js can have made a lot
with_room(Held, #state{next_id = Id, rest = #rest{due = Due}} = S, K) when Id >= Due ->
    ?INSTANCE:collected(S, held(K, arc_rt_gc_ffi:push_refs(Held, [])));
with_room(_, S, _) -> S.

%% --- exceptions

throw(Tag, Values, L, S, K) ->
    ?CODE:unwind(?INSTANCE:exception(?ENTERED(S), Tag, Values), L, S, K).

%% those of an exception that has this tag
values_of({exception, Tag, _, Values, _}, Index, S) ->
    case ?INSTANCE:tag(?ENTERED(S), Index) of
        Tag -> Values;
        _ -> no
    end.
