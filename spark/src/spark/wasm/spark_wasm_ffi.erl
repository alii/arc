%% Instances of WebAssembly modules while their code runs: what the code does that
%% reaches outside of its own locals and memory. `instance.gleam` has what they are
%% in the heap
-module(spark_wasm_ffi).
-export([state/1, parts/1, call/3, run_reference/3, resume/3, resume_with_error/3, initialised/2,
         grown_table/4]).
%% for spark_wasm_code_ffi
-export([throw/5, grow_memory/2, init_memory/5, set_table/4, get_table/3, grow_table/4,
         fill_table/5, copy_table/6, init_table/6, reference/2, call_reference/4,
         call_import/4, with_function/2, values_of/3, switched/2]).

-include("spark_wasm.hrl").

-define(MEMORY, spark_wasm_memory_ffi).
-define(CODE, spark_wasm_code_ffi).
-define(INSTANCE, 'spark@wasm@instance').
-define(MOST_ENTRIES, 10000000).

state({parts, Blocks, _, Size, Globals, Tables, Codes, Dropped, Entered, Context}) ->
    #state{blocks = Blocks, size = Size, globals = Globals, tables = Tables, codes = Codes,
           dropped = Dropped, entered = Entered, context = Context}.

parts(#state{touched = Touched} = S) ->
    #state{blocks = Blocks, size = Size, globals = Globals, tables = Tables, codes = Codes,
           dropped = Dropped, entered = Entered, context = Context} = ?MEMORY:settled(S),
    {parts, Blocks, Touched =/= [], Size, Globals, Tables, Codes, Dropped, Entered, Context}.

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

%% all that the frames hold that isn't a number
held(none, Found) -> Found;
held({'catch', _, K, _}, Found) -> held(K, Found);
held({_, none, K, _}, Found) -> held(K, Found);
held({_, L, K, _}, Found) ->
    held(K, [Value || Value <- tl(tuple_to_list(L)), is_tuple(Value)] ++ Found).

%% --- what an instance starts with

%% does these in order
initialised(Steps, S) ->
    running(fun() -> {done, lists:foldl(fun initialise/2, S, Steps), []} end).

initialise({set_global, Index, Value}, #state{globals = Globals} = S) ->
    S#state{globals = setelement(Index + 1, Globals, constant(Value, S))};
initialise({fill_new_table, Table, Value}, #state{tables = Tables} = S) ->
    Size = ?TREE:size(element(Table + 1, Tables)),
    fill_table(Table, 0, constant(Value, S), Size, S);
initialise({place_elements, Index, Table, Offset}, S) ->
    Values = segment(Index, S),
    At = constant(Offset, S),
    At + length(Values) =< ?TREE:size(element(Table + 1, S#state.tables))
        orelse ?MEMORY:trap(<<"@table index is out of bounds">>, S),
    drop({dropped_elements, Index}, placed(Table, At, Values, S));
initialise({place_data, Index, Offset}, S) ->
    Bytes = data(Index, S),
    At = constant(Offset, S),
    At + byte_size(Bytes) =< S#state.size
        orelse ?MEMORY:trap(no_room_for_data(Index, At, byte_size(Bytes), S#state.size), S),
    drop({dropped_data, Index}, ?MEMORY:write(At, Bytes, S));
initialise({drop_elements, Index}, S) -> drop({dropped_elements, Index}, S).

%% js puts the name of what it was called with in place of the @
no_room_for_data(Index, At, Length, Size) ->
    iolist_to_binary(io_lib:format(
        "@data segment ~b is out of bounds (offset ~b, length ~b, memory size ~b)",
        [Index, At, Length, Size])).

constant(Expression, S) -> (?CODE:expression(Expression))({}, S).

drop(What, #state{dropped = Dropped} = S) -> S#state{dropped = [What | Dropped]}.

%% --- memory

grow_memory(By, S) -> ?INSTANCE:grow_running(S, By).

data(Index, #state{dropped = Dropped, entered = Entered}) ->
    case lists:member({dropped_data, Index}, Dropped) of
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

grow_table(Table, By, Value, #state{tables = Tables, entered = Entered, context = Context} = S) ->
    Most = ?INSTANCE:most_entries(Context, Entered, Table),
    Entries = element(Table + 1, Tables),
    case grown_table(Entries, By, Value, Most) of
        {ok, Grown} -> {?TREE:size(Entries), with_table(Table, Grown, S)};
        {error, nil} -> {?INSTANCE:no_room_in_table(Context, Entered, Table), S}
    end.

grown_table(Entries, By, Value, Most) ->
    Size = ?TREE:size(Entries),
    if
        Size + By > Most; Size + By > ?MOST_ENTRIES -> {error, nil};
        By =:= 0 -> {ok, Entries};
        Size =:= 0, By > 32 -> {ok, ?TREE:repeated(By, Value)};
        true -> {ok, ?TREE:append_list(Entries, lists:duplicate(By, Value))}
    end.

fill_table(Table, At, Value, Size, #state{tables = Tables} = S) ->
    Entries = element(Table + 1, Tables),
    Whole = ?TREE:size(Entries),
    if
        At + Size > Whole -> ?MEMORY:trap(table_out_of_bounds, S);
        Size =:= Whole, Size > 32 -> with_table(Table, ?TREE:repeated(Size, Value), S);
        true -> placed(Table, At, lists:duplicate(Size, Value), S)
    end.

%% from one place on
placed(Table, At, Values, #state{tables = Tables} = S) ->
    Entries = element(Table + 1, Tables),
    At + length(Values) =< ?TREE:size(Entries) orelse ?MEMORY:trap(table_out_of_bounds, S),
    {Placed, _} = lists:foldl(fun(Value, {So, I}) -> {?TREE:set(I, Value, So), I + 1} end,
                              {Entries, At}, Values),
    with_table(Table, Placed, S).

copy_table(Table, FromTable, To, From, Size, #state{tables = Tables} = S) ->
    Source = element(FromTable + 1, Tables),
    From + Size =< ?TREE:size(Source) orelse ?MEMORY:trap(table_out_of_bounds, S),
    placed(Table, To, [?TREE:get_or_hole(I, Source) || I <- lists:seq(From, From + Size - 1)], S).

init_table(Table, Index, To, From, Size, S) ->
    Values = segment(Index, S),
    To + Size =< ?TREE:size(element(Table + 1, S#state.tables))
        orelse ?MEMORY:trap(table_out_of_bounds, S),
    From + Size =< length(Values) orelse ?MEMORY:trap(elements_out_of_bounds, S),
    placed(Table, To, lists:sublist(Values, From + 1, Size), S).

segment(Index, #state{dropped = Dropped, entered = Entered} = S) ->
    case lists:member({dropped_elements, Index}, Dropped) of
        true -> [];
        false ->
            case ?INSTANCE:elements(Entered, Index) of
                {functions, Functions} -> [reference(I, S) || I <- Functions];
                {expressions, Expressions} -> [constant(Expression, S) || Expression <- Expressions]
            end
    end.

%% --- calls

with_function(Index, #state{codes = Codes, entered = Entered} = S) ->
    Code = ?CODE:function(?INSTANCE:function_code(Entered, Index)),
    S#state{codes = setelement(Index + 1, Codes, Code)}.

reference(Index, #state{entered = Entered}) -> ?INSTANCE:reference(Entered, Index).

call_reference({reference, _, At, Index}, Arguments, #state{entered = Entered} = S, K) ->
    case element(2, Entered) of
        At -> ?CODE:call(Index, Arguments, S, K);
        Here ->
            Back = {fun(Value, _, S1, K1) -> ?CODE:return(Value, switched(Here, S1), K1) end,
                    {instance, Here}, K, element(4, K) + 1},
            ?CODE:call(Index, Arguments, switched(At, S), Back)
    end.

%% another instance goes on
switched(At, S) -> ?INSTANCE:switch(S, At).

call_import(Index, Arguments, #state{entered = Entered} = S, K) ->
    case ?INSTANCE:imported(Entered, Index) of
        {wasm_function, Reference} -> call_reference(Reference, Arguments, S, K);
        {js_function, Function, Type, false} ->
            case ?INSTANCE:call_js(S, Function, Type, Arguments) of
                {{ok, Values}, S1} -> ?CODE:return(packed(Values), S1, K);
                {{error, Exception}, S1} -> ?CODE:unwind(Exception, none, S1, K)
            end;
        {js_function, Function, Type, true} ->
            case ?INSTANCE:call_suspending(S, Function, Type, Arguments) of
                {{ready, Values}, S1} -> ?CODE:return(packed(Values), S1, K);
                {{failed, Exception}, S1} -> ?CODE:unwind(Exception, none, S1, K);
                {{waiting, Promise}, S1} ->
                    {suspended, S1, Promise, Type, K, held(K, [])};
                {cannot_wait, S1} -> ?MEMORY:trap(cannot_suspend, S1)
            end
    end.

%% --- exceptions

throw(Tag, Values, L, #state{entered = Entered} = S, K) ->
    ?CODE:unwind(?INSTANCE:exception(Entered, Tag, Values), L, S, K).

%% those of an exception that has this tag
values_of({exception, Tag, _, Values, _}, Index, #state{entered = Entered}) ->
    case ?INSTANCE:tag(Entered, Index) of
        Tag -> Values;
        _ -> no
    end.
