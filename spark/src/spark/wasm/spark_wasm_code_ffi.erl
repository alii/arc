%% Makes Erlang functions of the code that `spark/wasm/lower` leaves.
%%
%% An expression becomes a function of the locals L and the state S. A step becomes
%% one of L, S and the frames K, and ends by calling the step after it, which it
%% knows from the start. So is the end of each block known, and only the start of a
%% loop is looked up, in the tuple that is the first of the locals. No step returns
%% before the whole code is done: what a call returns to is in its frame, which makes
%% the frames a value that can be kept and gone on with later
%%
%% A frame is {Return, L, K, Depth}, with what to do with the results, or {catch,
%% Handler, K, Depth}
-module(spark_wasm_code_ffi).
-export([function/1, constant/1, unwind/4, call/4, return/3]).

-include("spark_wasm.hrl").

-define(MEMORY, spark_wasm_memory_ffi).
-define(NUMBERS, spark_wasm_numbers_ffi).
-define(OBJECTS, spark_wasm_objects_ffi).
%% how deep calls go
-define(MOST_FRAMES, 20000).

-record(scope, {
    %% by depth: the step at the block's label, and how many tries that is in
    labels = [],
    tries = 0
}).

%% {Body, Loops, Rest}, for the locals [Loops, Params | Rest]
function({function, _, _, Rest, Count, Steps}) ->
    {Body, Found} = steps(Steps, fun(_, _, _) -> error(no_end) end, #scope{}, []),
    Loops = lists:foldl(fun({Number, Start}, Table) -> setelement(Number, Table, Start) end,
                        erlang:make_tuple(Count, none), Found),
    {Body, Loops, Rest}.

%% one without params, as a function that gives its value and the state after it
constant({function, _, _, _, _, [{return, [Value]}]}) ->
    V = expression(Value),
    fun(S) -> {V({}, S), S} end;
constant(Function) ->
    {Body, Loops, Rest} = function(Function),
    fun(S) -> Body(locals(Loops, Rest), S, {fun(V, _, S1, _) -> {V, S1} end, none, none, 0}) end.

return(Value, S, {Return, L, K, _}) -> Return(Value, L, S, K).

%% --- steps, from the last to the first

steps([], Next, _, Loops) -> {Next, Loops};
steps([Step | Rest], Next, Scope, Loops) ->
    {After, Loops1} = steps(Rest, Next, Scope, Loops),
    step(Step, After, Scope, Loops1).

step({set, At, Value}, Next, _, Loops) -> {set(At, Value, Next), Loops};
step({store, Op, Offset, Address, Value}, Next, _, Loops) ->
    {store(Op, at(Address, Offset), expression(Value), Next), Loops};
step({global_set, Index, Value}, Next, _, Loops) ->
    I = Index + 1,
    V = expression(Value),
    {fun(L, #state{globals = Globals} = S, K) ->
        Next(L, S#state{globals = set_global(I, Globals, V(L, S))}, K)
    end, Loops};
step({evaluate, Value}, Next, _, Loops) ->
    V = expression(Value),
    {fun(L, S, K) -> _ = V(L, S), Next(L, S, K) end, Loops};
step({block, Steps}, Next, #scope{labels = Labels, tries = Tries} = Scope, Loops) ->
    steps(Steps, Next, Scope#scope{labels = [{Next, Tries} | Labels]}, Loops);
step({loop, Number, Steps}, Next, #scope{labels = Labels, tries = Tries} = Scope, Loops) ->
    Again = fun(L, S, K) -> (element(Number, element(1, L)))(L, S, K) end,
    {Start, Loops1} = steps(Steps, Next, Scope#scope{labels = [{Again, Tries} | Labels]}, Loops),
    {Start, [{Number, Start} | Loops1]};
step({'if', Condition, Yes, No}, Next, #scope{labels = Labels, tries = Tries} = Scope, Loops) ->
    Inner = Scope#scope{labels = [{Next, Tries} | Labels]},
    {Y, Loops1} = steps(Yes, Next, Inner, Loops),
    {N, Loops2} = steps(No, Next, Inner, Loops1),
    {test(Condition, Y, N), Loops2};
step({branch, Depth}, _, Scope, Loops) -> {label(Depth, Scope), Loops};
step({branch_if, Condition, Depth}, Next, Scope, Loops) ->
    {test(Condition, label(Depth, Scope), Next), Loops};
step({branch_table, Index, Targets}, Next, Scope, Loops) ->
    {Ways, Loops1} = lists:mapfoldl(fun(Steps, Found) -> steps(Steps, Next, Scope, Found) end,
                                    Loops, Targets),
    Table = list_to_tuple(Ways),
    Last = tuple_size(Table),
    I = expression(Index),
    {fun(L, S, K) ->
        case I(L, S) of
            At when At < Last -> (element(At + 1, Table))(L, S, K);
            _ -> (element(Last, Table))(L, S, K)
        end
    end, Loops1};
step({return, Values}, _, #scope{tries = Tries}, Loops) -> {returning(Values, Tries), Loops};
step(unreachable, _, _, Loops) ->
    {fun(_, S, _) -> ?MEMORY:trap(unreachable, S) end, Loops};
step({call, Callee, Arguments, To}, Next, _, Loops) ->
    {calling(Callee, Arguments, returns(To, Next)), Loops};
step({tail_call, Callee, Arguments}, _, #scope{tries = Tries}, Loops) ->
    Call = calling(Callee, Arguments, tail),
    {out_of(Tries, Call), Loops};
step({'try', Steps, Catches}, Next, #scope{tries = Tries} = Scope, Loops) ->
    %% the handler is gone once the steps are done
    Done = fun(L, S, {'catch', _, K, _}) -> Next(L, S, K) end,
    {Body, Loops1} = steps(Steps, Done, Scope#scope{tries = Tries + 1}, Loops),
    {Handlers, Loops2} = lists:mapfoldl(fun(Catch, Found) -> handler(Catch, Next, Scope, Found) end,
                                        Loops1, Catches),
    Handler = fun(Exception, L, S, K) -> handled(Handlers, Exception, L, S, K) end,
    {fun(L, S, K) -> Body(L, S, {'catch', Handler, K, element(4, K)}) end, Loops2};
step({throw, Tag, Values}, _, _, Loops) ->
    Vs = [expression(Value) || Value <- Values],
    {fun(L, S, K) ->
        spark_wasm_ffi:throw(Tag, [V(L, S) || V <- Vs], L, S, K)
    end, Loops};
step({throw_ref, Exception}, _, _, Loops) ->
    E = expression(Exception),
    {fun(L, S, K) ->
        case E(L, S) of
            ?NULL -> ?MEMORY:trap(rethrow_null, S);
            Thrown -> unwind(Thrown, L, S, K)
        end
    end, Loops};
step({memory_grow, By, To}, Next, _, Loops) ->
    B = expression(By),
    {fun(L, S, K) ->
        {Before, S1} = spark_wasm_ffi:grow_memory(B(L, S), S),
        Next(setelement(To, L, Before), S1, K)
    end, Loops};
step({memory_fill, At, Byte, Size}, Next, _, Loops) ->
    {three(At, Byte, Size, Next, fun(A, B, C, S) -> ?MEMORY:fill(A, B, C, S) end), Loops};
step({memory_copy, To, From, Size}, Next, _, Loops) ->
    {three(To, From, Size, Next, fun(A, B, C, S) -> ?MEMORY:copy(A, B, C, S) end), Loops};
step({memory_init, Data, To, From, Size}, Next, _, Loops) ->
    {three(To, From, Size, Next, fun(A, B, C, S) ->
        spark_wasm_ffi:init_memory(Data, A, B, C, S)
    end), Loops};
step({data_drop, Data}, Next, _, Loops) ->
    {fun(L, S, K) -> Next(L, spark_wasm_ffi:drop({dropped_data, Data}, S), K) end, Loops};
step({elements_drop, Elements}, Next, _, Loops) ->
    {fun(L, S, K) ->
        Next(L, spark_wasm_ffi:drop({dropped_elements, Elements}, S), K)
    end, Loops};
step({table_set, Table, Index, Value}, Next, _, Loops) ->
    I = expression(Index),
    V = expression(Value),
    {fun(L, S, K) -> Next(L, spark_wasm_ffi:set_table(Table, I(L, S), V(L, S), S), K) end, Loops};
step({table_grow, Table, By, Value, To}, Next, _, Loops) ->
    B = expression(By),
    V = expression(Value),
    {fun(L, S, K) ->
        {Before, S1} = spark_wasm_ffi:grow_table(Table, B(L, S), V(L, S), S),
        Next(setelement(To, L, Before), S1, K)
    end, Loops};
step({table_fill, Table, At, Value, Size}, Next, _, Loops) ->
    {three(At, Value, Size, Next, fun(A, B, C, S) ->
        spark_wasm_ffi:fill_table(Table, A, B, C, S)
    end), Loops};
step({table_copy, Table, FromTable, To, From, Size}, Next, _, Loops) ->
    {three(To, From, Size, Next, fun(A, B, C, S) ->
        spark_wasm_ffi:copy_table(Table, FromTable, A, B, C, S)
    end), Loops};
step({table_init, Table, Elements, To, From, Size}, Next, _, Loops) ->
    {three(To, From, Size, Next, fun(A, B, C, S) ->
        spark_wasm_ffi:init_table(Table, Elements, A, B, C, S)
    end), Loops};
step({struct_new, Type, Values, To}, Next, _, Loops) ->
    {new_struct(?OBJECTS:head(Type), Values, To, Next), Loops};
step({struct_set, Field, Object, Value}, Next, _, Loops) ->
    At = Field + 3,
    O = expression(Object),
    V = expression(Value),
    {fun(L, S, K) -> Next(L, ?OBJECTS:set_field(At, O(L, S), V(L, S), S), K) end, Loops};
step({array_new, Type, Kind, Value, Size, To}, Next, _, Loops) ->
    Head = ?OBJECTS:head(Type),
    V = expression(Value),
    N = expression(Size),
    {made(To, Next, fun(L, S) ->
        First = V(L, S),
        Count = N(L, S),
        ?OBJECTS:size_limit(Kind, Count, S),
        {?OBJECTS:new_array(Head, Kind, First, Count), ?OBJECTS:weight(Kind, Count), S}
    end), Loops};
step({array_new_fixed, Type, Kind, Values, To}, Next, _, Loops) ->
    Head = ?OBJECTS:head(Type),
    Vs = [expression(Value) || Value <- Values],
    Count = length(Vs),
    {made(To, Next, fun(L, S) ->
        {?OBJECTS:new_fixed(Head, Kind, arguments(Vs, L, S, [])),
         ?OBJECTS:weight(Kind, Count), S}
    end), Loops};
step({array_new_data, Type, Storage, Data, From, Size, To}, Next, _, Loops) ->
    Head = ?OBJECTS:head(Type),
    Kind = case Storage of packed8 -> bytes; packed16 -> shorts; _ -> numbers end,
    F = expression(From),
    N = expression(Size),
    {made(To, Next, fun(L, S) ->
        At = F(L, S),
        Count = N(L, S),
        ?OBJECTS:size_limit(Kind, Count, S),
        {spark_wasm_ffi:array_of_data(Head, Storage, Data, At, Count, S),
         ?OBJECTS:weight(Kind, Count), S}
    end), Loops};
step({array_new_elements, Type, Elements, From, Size, To}, Next, _, Loops) ->
    Head = ?OBJECTS:head(Type),
    F = expression(From),
    N = expression(Size),
    {made(To, Next, fun(L, S) ->
        At = F(L, S),
        Count = N(L, S),
        ?OBJECTS:size_limit(references, Count, S),
        {Cell, S1} = spark_wasm_ffi:array_of_elements(Head, Elements, At, Count, S),
        {Cell, Count, S1}
    end), Loops};
step({array_set, Kind, Array, Index, Value}, Next, _, Loops) ->
    {three(Array, Index, Value, Next, fun(A, B, C, S) ->
        ?OBJECTS:set_element(Kind, B, C, A, S)
    end), Loops};
step({array_fill, Kind, Array, At, Value, Size}, Next, _, Loops) ->
    N = expression(Size),
    V = expression(Value),
    {fourth(Array, At, V, N, Next, fun(A, B, C, D, S) ->
        ?OBJECTS:fill(Kind, A, B, C, D, S)
    end), Loops};
step({array_copy, Kind, Array, At, FromArray, From, Size}, Next, _, Loops) ->
    Fa = expression(FromArray),
    F = expression(From),
    N = expression(Size),
    A = expression(Array),
    I = expression(At),
    {fun(L, S, K) ->
        Next(L, ?OBJECTS:copy(Kind, A(L, S), I(L, S), Fa(L, S), F(L, S), N(L, S), S), K)
    end, Loops};
step({array_init_data, Storage, Data, Array, At, From, Size}, Next, _, Loops) ->
    F = expression(From),
    N = expression(Size),
    {fourth(Array, At, F, N, Next, fun(A, B, C, D, S) ->
        spark_wasm_ffi:init_array_data(Storage, Data, A, B, C, D, S)
    end), Loops};
step({array_init_elements, Elements, Array, At, From, Size}, Next, _, Loops) ->
    F = expression(From),
    N = expression(Size),
    {fourth(Array, At, F, N, Next, fun(A, B, C, D, S) ->
        spark_wasm_ffi:init_array_elements(Elements, A, B, C, D, S)
    end), Loops}.

%% puts a new object in the heap and its number in a place, and then is where garbage
%% may be collected: nothing is anywhere but in L, S and K
-define(MADE(Cell),
    Id = S#state.next_id,
    With = S#state{cells = arc_rt_arena_ffi:set(Id, Cell, S#state.cells), next_id = Id + 1},
    L1 = setelement(To, L, Id),
    case Id < (S#state.rest)#rest.due of
        true -> Next(L1, With, K);
        false -> Next(L1, spark_wasm_ffi:collected(L1, With, K), K)
    end).

new_struct(Head, [], To, Next) ->
    Cell = {Head, none},
    fun(L, S, K) -> ?MADE(Cell) end;
new_struct(Head, [A], To, Next) ->
    Fa = expression(A),
    fun(L, S, K) -> ?MADE({Head, none, Fa(L, S)}) end;
new_struct(Head, [A, B], To, Next) ->
    Fa = expression(A),
    Fb = expression(B),
    fun(L, S, K) -> ?MADE({Head, none, Fa(L, S), Fb(L, S)}) end;
new_struct(Head, [A, B, C], To, Next) ->
    Fa = expression(A),
    Fb = expression(B),
    Fc = expression(C),
    fun(L, S, K) -> ?MADE({Head, none, Fa(L, S), Fb(L, S), Fc(L, S)}) end;
new_struct(Head, [A, B, C, D], To, Next) ->
    Fa = expression(A),
    Fb = expression(B),
    Fc = expression(C),
    Fd = expression(D),
    fun(L, S, K) -> ?MADE({Head, none, Fa(L, S), Fb(L, S), Fc(L, S), Fd(L, S)}) end;
new_struct(Head, Values, To, Next) ->
    Vs = [expression(Value) || Value <- Values],
    fun(L, S, K) -> ?MADE(list_to_tuple([Head, none | arguments(Vs, L, S, [])])) end.

%% for what Make gives, with how many words that has
made(To, Next, Make) ->
    fun(L, S0, K) ->
        {Cell, Weight, S1} = Make(L, S0),
        S = if Weight > 256 -> spark_wasm_ffi:weighed(Weight, S1); true -> S1 end,
        ?MADE(Cell)
    end.

fourth(A, B, Fc, Fd, Next, Do) ->
    Fa = expression(A),
    Fb = expression(B),
    fun(L, S, K) -> Next(L, Do(Fa(L, S), Fb(L, S), Fc(L, S), Fd(L, S), S), K) end.

three(A, B, C, Next, Do) ->
    Fa = expression(A),
    Fb = expression(B),
    Fc = expression(C),
    fun(L, S, K) -> Next(L, Do(Fa(L, S), Fb(L, S), Fc(L, S), S), K) end.

set_global(I, Globals, Value) -> setelement(I, Globals, Value).

set(At, {local, From}, Next) ->
    fun(L, S, K) -> Next(setelement(At, L, element(From, L)), S, K) end;
set(At, {const, Value}, Next) ->
    fun(L, S, K) -> Next(setelement(At, L, Value), S, K) end;
set(At, {binary, i32_add, {local, A}, {const, B}}, Next) ->
    fun(L, S, K) ->
        Next(setelement(At, L, (element(A, L) + B) band ?MASK32), S, K)
    end;
set(At, {load, load32, Offset, {local, A}}, Next) ->
    fun(L, S, K) ->
        Next(setelement(At, L, ?MEMORY:load32(element(A, L) + Offset, S)), S, K)
    end;
set(At, Value, Next) ->
    V = expression(Value),
    fun(L, S, K) -> Next(setelement(At, L, V(L, S)), S, K) end.

store(store32, A, V, Next) ->
    fun(L, S, K) -> Next(L, ?MEMORY:store32(A(L, S), V(L, S), S), K) end;
store(store8, A, V, Next) ->
    fun(L, S, K) -> Next(L, ?MEMORY:store8(A(L, S), V(L, S), S), K) end;
store(store64, A, V, Next) ->
    fun(L, S, K) -> Next(L, ?MEMORY:store64(A(L, S), V(L, S), S), K) end;
store(store_f64, A, V, Next) ->
    fun(L, S, K) -> Next(L, ?MEMORY:store_f64(A(L, S), V(L, S), S), K) end;
store(Op, A, V, Next) ->
    fun(L, S, K) -> Next(L, ?MEMORY:store(Op, A(L, S), V(L, S), S), K) end.

label(Depth, #scope{labels = Labels, tries = Tries}) ->
    {Step, Outside} = lists:nth(Depth + 1, Labels),
    out_of(Tries - Outside, Step).

%% leaves that many tries first
out_of(0, Step) -> Step;
out_of(1, Step) -> fun(L, S, {'catch', _, K, _}) -> Step(L, S, K) end;
out_of(N, Step) -> fun(L, S, K) -> Step(L, S, without(N, K)) end.

without(0, K) -> K;
without(N, {'catch', _, K, _}) -> without(N - 1, K).

returning([], 0) -> fun(_, S, {Return, L, K, _}) -> Return(none, L, S, K) end;
returning([{local, I}], 0) ->
    fun(L0, S, {Return, L, K, _}) -> Return(element(I, L0), L, S, K) end;
returning([Value], 0) ->
    V = expression(Value),
    fun(L0, S, {Return, L, K, _}) -> Return(V(L0, S), L, S, K) end;
returning(Values, 0) ->
    Vs = [expression(Value) || Value <- Values],
    fun(L0, S, {Return, L, K, _}) -> Return([V(L0, S) || V <- Vs], L, S, K) end;
returning(Values, Tries) -> out_of(Tries, returning(Values, 0)).

%% what a call does with its results: none, one value, or a list of more
returns([], Next) -> fun(_, L, S, K) -> Next(L, S, K) end;
returns([At], Next) -> fun(Value, L, S, K) -> Next(setelement(At, L, Value), S, K) end;
returns(To, Next) -> fun(Values, L, S, K) -> Next(all_set(To, Values, L), S, K) end.

all_set([At | To], [Value | Values], L) -> all_set(To, Values, setelement(At, L, Value));
all_set([], [], L) -> L.

%% --- calls

calling({direct, Index}, [], Return) ->
    F = Index + 1,
    fun(L, #state{codes = Codes} = S, K) ->
        case element(F, Codes) of
            {Body, Loops, Rest} -> Body(locals(Loops, Rest), S, framed(Return, L, S, K));
            _ -> call(Index, [], S, framed(Return, L, S, K))
        end
    end;
calling({direct, Index}, [A], Return) ->
    F = Index + 1,
    Fa = expression(A),
    fun(L, #state{codes = Codes} = S, K) ->
        case element(F, Codes) of
            {Body, Loops, Rest} ->
                Body(locals(Loops, Fa(L, S), Rest), S, framed(Return, L, S, K));
            _ -> call(Index, [Fa(L, S)], S, framed(Return, L, S, K))
        end
    end;
calling({direct, Index}, [A, B], Return) ->
    F = Index + 1,
    Fa = expression(A),
    Fb = expression(B),
    fun(L, #state{codes = Codes} = S, K) ->
        case element(F, Codes) of
            {Body, Loops, Rest} ->
                Body(locals(Loops, Fa(L, S), Fb(L, S), Rest), S, framed(Return, L, S, K));
            _ -> call(Index, [Fa(L, S), Fb(L, S)], S, framed(Return, L, S, K))
        end
    end;
calling({direct, Index}, Arguments, Return) ->
    F = Index + 1,
    As = [expression(A) || A <- Arguments],
    fun(L, #state{codes = Codes} = S, K) ->
        case element(F, Codes) of
            {Body, Loops, Rest} ->
                Body(list_to_tuple([Loops | arguments(As, L, S, Rest)]), S, framed(Return, L, S, K));
            _ -> call(Index, arguments(As, L, S, []), S, framed(Return, L, S, K))
        end
    end;
calling({in_table, Table, Index, Type}, Arguments, Return) ->
    I = expression(Index),
    As = [expression(A) || A <- Arguments],
    T = Table + 1,
    {defined, _, Wanted, Line} = Type,
    fun(L, #state{tables = Tables} = S, K) ->
        Given = arguments(As, L, S, []),
        case ?TREE:get_or_hole(I(L, S), element(T, Tables)) of
            {reference, {untraced, {signature, {defined, _, Wanted, _}, _}}, _, _} = Reference ->
                spark_wasm_ffi:call_reference(Reference, Given, S, framed(Return, L, S, K));
            {reference, {untraced, {signature, Found, _}}, _, _} = Reference ->
                ?OBJECTS:descends(Found, Wanted, tuple_size(Line))
                    orelse ?MEMORY:trap(signature_mismatch, S),
                spark_wasm_ffi:call_reference(Reference, Given, S, framed(Return, L, S, K));
            ?NULL -> ?MEMORY:trap(signature_mismatch, S);
            _ -> ?MEMORY:trap(table_out_of_bounds, S)
        end
    end;
calling({reference, Function}, Arguments, Return) ->
    F = expression(Function),
    As = [expression(A) || A <- Arguments],
    fun(L, S, K) ->
        Given = arguments(As, L, S, []),
        case F(L, S) of
            ?NULL -> ?MEMORY:trap(null_reference, S);
            Found -> spark_wasm_ffi:call_reference(Found, Given, S, framed(Return, L, S, K))
        end
    end.

-compile({inline, [framed/4, locals/2, locals/3, locals/4]}).
framed(tail, _, _, K) -> K;
framed(Return, L, _, {_, _, _, Depth} = K) when Depth < ?MOST_FRAMES ->
    {Return, L, K, Depth + 1};
framed(_, _, S, _) -> ?MEMORY:trap(stack_overflow, S).

locals(Loops, []) -> {Loops};
locals(Loops, Rest) -> list_to_tuple([Loops | Rest]).
locals(Loops, A, []) -> {Loops, A};
locals(Loops, A, [B]) -> {Loops, A, B};
locals(Loops, A, [B, C]) -> {Loops, A, B, C};
locals(Loops, A, Rest) -> list_to_tuple([Loops, A | Rest]).
locals(Loops, A, B, []) -> {Loops, A, B};
locals(Loops, A, B, [C]) -> {Loops, A, B, C};
locals(Loops, A, B, Rest) -> list_to_tuple([Loops, A, B | Rest]).

arguments([A | As], L, S, Rest) -> [A(L, S) | arguments(As, L, S, Rest)];
arguments([], _, _, Rest) -> Rest.

%% by its number. One that hasn't run before is made first
call(Index, Arguments, #state{codes = Codes} = S, K) ->
    case element(Index + 1, Codes) of
        {Body, Loops, Rest} -> Body(list_to_tuple([Loops | Arguments ++ Rest]), S, K);
        imported -> spark_wasm_ffi:call_import(Index, Arguments, S, K);
        not_made -> call(Index, Arguments, spark_wasm_ffi:with_function(Index, S), K)
    end.

%% --- exceptions

%% goes up the frames to the next handler. What the locals were at each call is in
%% its frame
unwind(Exception, L, S, {'catch', Handler, K, _}) -> Handler(Exception, L, S, K);
unwind(Exception, _, S, {_, none, none, 0}) -> {thrown, S, Exception};
%% back to the instance that called another one's function
unwind(Exception, _, S, {_, {instance, At} = L, K, _}) ->
    unwind(Exception, L, spark_wasm_ffi:switched(At, S), K);
unwind(Exception, _, S, {_, L, K, _}) -> unwind(Exception, L, S, K).

handled([Handler | Handlers], Exception, L, S, K) ->
    case Handler(Exception, L, S, K) of
        next -> handled(Handlers, Exception, L, S, K);
        {go, Step, L1} -> Step(L1, S, K)
    end;
handled([], Exception, L, S, K) -> unwind(Exception, L, S, K).

handler({delegate, Depth}, _, #scope{labels = Labels, tries = Tries}, Loops) ->
    Outside = case Depth < length(Labels) of
        true -> element(2, lists:nth(Depth + 1, Labels));
        false -> 0
    end,
    N = Tries - Outside,
    {fun(Exception, L, S, K) ->
        {go, fun(_, _, _) -> unwind(Exception, L, S, without(N, K)) end, L}
    end, Loops};
handler({'catch', Tag, To, Whole, Steps}, Next, Scope, Loops) ->
    {Step, Loops1} = steps(Steps, Next, Scope, Loops),
    {fun(Exception, L, S, _) ->
        case caught(Tag, Exception, S) of
            no -> next;
            Values ->
                L1 = all_set(To, Values, L),
                {go, Step, case Whole of
                    none -> L1;
                    {some, At} -> setelement(At, L1, Exception)
                end}
        end
    end, Loops1}.

caught(_, {exception, undefined, _, _, _}, _) -> no;
caught(none, _, _) -> [];
caught({some, Tag}, Exception, S) -> spark_wasm_ffi:values_of(Exception, Tag, S).

%% --- what a step does next depends on a test

-define(TEST(Test),
    case {A, B} of
        {{local, I}, {const, Y}} ->
            fun(L, S, K) ->
                X = element(I, L),
                case Test of true -> Yes(L, S, K); false -> No(L, S, K) end
            end;
        {{local, I}, {local, J}} ->
            fun(L, S, K) ->
                X = element(I, L),
                Y = element(J, L),
                case Test of true -> Yes(L, S, K); false -> No(L, S, K) end
            end;
        {_, {const, Y}} ->
            F = expression(A),
            fun(L, S, K) ->
                X = F(L, S),
                case Test of true -> Yes(L, S, K); false -> No(L, S, K) end
            end;
        _ ->
            F = expression(A),
            G = expression(B),
            fun(L, S, K) ->
                X = F(L, S),
                Y = G(L, S),
                case Test of true -> Yes(L, S, K); false -> No(L, S, K) end
            end
    end).

test({unary, Op, {binary, Comparison, A, B}}, Yes, No) when Op =:= i32_eqz ->
    case is_comparison(Comparison) of
        true -> test({binary, Comparison, A, B}, No, Yes);
        false -> test_zero({binary, Comparison, A, B}, No, Yes)
    end;
test({unary, i32_eqz, A}, Yes, No) -> test(A, No, Yes);
test({unary, i64_eqz, A}, Yes, No) -> test_zero(A, No, Yes);
test({unary, ref_is_null, A}, Yes, No) ->
    F = expression(A),
    fun(L, S, K) ->
        case F(L, S) of ?NULL -> Yes(L, S, K); _ -> No(L, S, K) end
    end;
test({is_a, Test, Value}, Yes, No) ->
    Is = ?OBJECTS:test(Test),
    V = expression(Value),
    fun(L, S, K) ->
        case Is(V(L, S), S) of true -> Yes(L, S, K); false -> No(L, S, K) end
    end;
test({binary, i32_eq, A, B}, Yes, No) -> ?TEST(X =:= Y);
test({binary, i32_ne, A, B}, Yes, No) -> ?TEST(X =/= Y);
test({binary, i32_lt_u, A, B}, Yes, No) -> ?TEST(X < Y);
test({binary, i32_gt_u, A, B}, Yes, No) -> ?TEST(X > Y);
test({binary, i32_le_u, A, B}, Yes, No) -> ?TEST(X =< Y);
test({binary, i32_ge_u, A, B}, Yes, No) -> ?TEST(X >= Y);
test({binary, i32_lt_s, A, B}, Yes, No) -> ?TEST(?FLIPPED32(X) < ?FLIPPED32(Y));
test({binary, i32_gt_s, A, B}, Yes, No) -> ?TEST(?FLIPPED32(X) > ?FLIPPED32(Y));
test({binary, i32_le_s, A, B}, Yes, No) -> ?TEST(?FLIPPED32(X) =< ?FLIPPED32(Y));
test({binary, i32_ge_s, A, B}, Yes, No) -> ?TEST(?FLIPPED32(X) >= ?FLIPPED32(Y));
test({binary, i32_and, A, B}, Yes, No) -> ?TEST(X band Y =/= 0);
test({binary, i64_eq, A, B}, Yes, No) -> ?TEST(X =:= Y);
test({binary, i64_ne, A, B}, Yes, No) -> ?TEST(X =/= Y);
test({binary, i64_lt_s, A, B}, Yes, No) -> ?TEST(X < Y);
test({binary, i64_gt_s, A, B}, Yes, No) -> ?TEST(X > Y);
test({binary, i64_le_s, A, B}, Yes, No) -> ?TEST(X =< Y);
test({binary, i64_ge_s, A, B}, Yes, No) -> ?TEST(X >= Y);
test({binary, Op, A, B}, Yes, No) ->
    case is_comparison(Op) of
        true -> ?TEST(?NUMBERS:compare(Op, X, Y));
        false -> test_zero({binary, Op, A, B}, Yes, No)
    end;
test({const, 0}, _, No) -> No;
test({const, _}, Yes, _) -> Yes;
test(A, Yes, No) -> test_zero(A, Yes, No).

test_zero({local, I}, Yes, No) ->
    fun(L, S, K) ->
        case element(I, L) of 0 -> No(L, S, K); _ -> Yes(L, S, K) end
    end;
test_zero(A, Yes, No) ->
    F = expression(A),
    fun(L, S, K) ->
        case F(L, S) of 0 -> No(L, S, K); _ -> Yes(L, S, K) end
    end.

is_comparison(Op) ->
    case Op of
        i32_eq -> true; i32_ne -> true; i32_lt_s -> true; i32_lt_u -> true;
        i32_gt_s -> true; i32_gt_u -> true; i32_le_s -> true; i32_le_u -> true;
        i32_ge_s -> true; i32_ge_u -> true;
        i64_eq -> true; i64_ne -> true; i64_lt_s -> true; i64_lt_u -> true;
        i64_gt_s -> true; i64_gt_u -> true; i64_le_s -> true; i64_le_u -> true;
        i64_ge_s -> true; i64_ge_u -> true;
        f_eq -> true; f_ne -> true; f_lt -> true; f_gt -> true; f_le -> true; f_ge -> true;
        _ -> false
    end.

%% --- expressions

-define(BINARY(Value),
    case {A, B} of
        {{local, I}, {const, Y}} ->
            fun(L, _) -> X = element(I, L), Value end;
        {{local, I}, {local, J}} ->
            fun(L, _) -> X = element(I, L), Y = element(J, L), Value end;
        {_, {const, Y}} ->
            F = expression(A),
            fun(L, S) -> X = F(L, S), Value end;
        {_, {local, J}} ->
            F = expression(A),
            fun(L, S) -> X = F(L, S), Y = element(J, L), Value end;
        {{local, I}, _} ->
            G = expression(B),
            fun(L, S) -> X = element(I, L), Y = G(L, S), Value end;
        _ ->
            F = expression(A),
            G = expression(B),
            fun(L, S) -> X = F(L, S), Y = G(L, S), Value end
    end).

expression({local, I}) -> fun(L, _) -> element(I, L) end;
expression({const, Value}) -> fun(_, _) -> Value end;
expression({global_get, Index}) ->
    I = Index + 1,
    fun(_, #state{globals = Globals}) -> element(I, Globals) end;
expression({load, Op, Offset, Address}) -> load(Op, Offset, Address);
expression({select, Condition, Yes, No}) ->
    Y = expression(Yes),
    N = expression(No),
    test_value(Condition, Y, N);
expression(memory_size) -> fun(_, #state{size = Size}) -> Size bsr 16 end;
expression({table_size, Table}) ->
    T = Table + 1,
    fun(_, #state{tables = Tables}) -> ?TREE:size(element(T, Tables)) end;
expression({table_get, Table, Index}) ->
    I = expression(Index),
    fun(L, S) -> spark_wasm_ffi:get_table(Table, I(L, S), S) end;
expression({ref_func, Index}) -> fun(_, S) -> spark_wasm_ffi:reference(Index, S) end;
expression({struct_get, Field, {local, I}}) ->
    At = Field + 3,
    fun(L, S) -> ?OBJECTS:field(At, element(I, L), S) end;
expression({struct_get, Field, Object}) ->
    At = Field + 3,
    O = expression(Object),
    fun(L, S) -> ?OBJECTS:field(At, O(L, S), S) end;
expression({array_get, Kind, Array, Index}) ->
    A = expression(Array),
    I = expression(Index),
    fun(L, S) ->
        Id = A(L, S),
        ?OBJECTS:element(Kind, I(L, S), Id, S)
    end;
expression({array_length, Array}) ->
    A = expression(Array),
    fun(L, S) -> ?OBJECTS:length(A(L, S), S) end;
expression({is_a, Test, Value}) ->
    Is = ?OBJECTS:test(Test),
    V = expression(Value),
    fun(L, S) -> ?BOOL(Is(V(L, S), S)) end;
expression({cast, Test, Value}) ->
    Is = ?OBJECTS:test(Test),
    V = expression(Value),
    fun(L, S) -> ?OBJECTS:cast(Is, V(L, S), S) end;

expression({unary, Op, {const, Value}}) when Op =/= ref_as_non_null ->
    try ?NUMBERS:unary(Op, Value) of
        Result -> fun(_, _) -> Result end
    catch throw:{trap, What} -> fun(_, S) -> ?MEMORY:trap(What, S) end
    end;
expression({unary, i32_eqz, A}) ->
    F = expression(A),
    fun(L, S) -> case F(L, S) of 0 -> 1; _ -> 0 end end;
expression({unary, i32_wrap_i64, A}) ->
    F = expression(A),
    fun(L, S) -> F(L, S) band ?MASK32 end;
expression({unary, i64_extend_i32_u, A}) -> expression(A);
expression({unary, i64_extend_i32_s, A}) ->
    F = expression(A),
    fun(L, S) -> X = F(L, S), ?SIGNED32(X) end;
expression({unary, Op, A}) ->
    F = expression(A),
    case spark@wasm@ops:can_fail(Op) of
        true ->
            fun(L, S) ->
                X = F(L, S),
                try ?NUMBERS:unary(Op, X)
                catch throw:{trap, What} -> ?MEMORY:trap(What, S)
                end
            end;
        false -> fun(L, S) -> ?NUMBERS:unary(Op, F(L, S)) end
    end;

expression({binary, i32_add, A, B}) -> ?BINARY((X + Y) band ?MASK32);
expression({binary, i32_sub, A, B}) -> ?BINARY((X - Y) band ?MASK32);
expression({binary, i32_mul, A, B}) -> ?BINARY((X * Y) band ?MASK32);
expression({binary, i32_and, A, B}) -> ?BINARY(X band Y);
expression({binary, i32_or, A, B}) -> ?BINARY(X bor Y);
expression({binary, i32_xor, A, B}) -> ?BINARY(X bxor Y);
expression({binary, i32_shl, A, B}) -> ?BINARY((X bsl (Y band 31)) band ?MASK32);
expression({binary, i32_shr_u, A, B}) -> ?BINARY(X bsr (Y band 31));
expression({binary, i32_shr_s, A, B}) ->
    ?BINARY((?SIGNED32(X) bsr (Y band 31)) band ?MASK32);
expression({binary, i32_eq, A, B}) -> ?BINARY(?BOOL(X =:= Y));
expression({binary, i32_ne, A, B}) -> ?BINARY(?BOOL(X =/= Y));
expression({binary, i32_lt_u, A, B}) -> ?BINARY(?BOOL(X < Y));
expression({binary, i32_gt_u, A, B}) -> ?BINARY(?BOOL(X > Y));
expression({binary, i32_lt_s, A, B}) -> ?BINARY(?BOOL(?FLIPPED32(X) < ?FLIPPED32(Y)));
expression({binary, i32_gt_s, A, B}) -> ?BINARY(?BOOL(?FLIPPED32(X) > ?FLIPPED32(Y)));
expression({binary, i64_add, A, B}) -> ?BINARY(fitted(X + Y));
expression({binary, i64_sub, A, B}) -> ?BINARY(fitted(X - Y));
expression({binary, i64_mul, A, B}) -> ?BINARY(fitted(X * Y));
expression({binary, i64_and, A, B}) -> ?BINARY(X band Y);
expression({binary, i64_or, A, B}) -> ?BINARY(X bor Y);
expression({binary, i64_xor, A, B}) -> ?BINARY(X bxor Y);
expression({binary, i64_shl, A, B}) -> ?BINARY(fitted(X bsl (Y band 63)));
expression({binary, i64_shr_s, A, B}) -> ?BINARY(X bsr (Y band 63));
expression({binary, f64_add, A, B}) ->
    ?BINARY(if
        is_float(X), is_float(Y), abs(X) < 1.0e300, abs(Y) < 1.0e300 -> X + Y;
        true -> ?NUMBERS:binary(f64_add, X, Y)
    end);
expression({binary, f64_sub, A, B}) ->
    ?BINARY(if
        is_float(X), is_float(Y), abs(X) < 1.0e300, abs(Y) < 1.0e300 -> X - Y;
        true -> ?NUMBERS:binary(f64_sub, X, Y)
    end);
expression({binary, f64_mul, A, B}) ->
    ?BINARY(if
        is_float(X), is_float(Y), abs(X) < 1.0e150, abs(Y) < 1.0e150 -> X * Y;
        true -> ?NUMBERS:binary(f64_mul, X, Y)
    end);
expression({binary, Op, A, B}) ->
    case spark@wasm@ops:can_fail(Op) of
        true ->
            F = expression(A),
            G = expression(B),
            fun(L, S) ->
                X = F(L, S),
                Y = G(L, S),
                try ?NUMBERS:binary(Op, X, Y)
                catch throw:{trap, What} -> ?MEMORY:trap(What, S)
                end
            end;
        false -> ?BINARY(?NUMBERS:binary(Op, X, Y))
    end.

%% most i64s are small, and then there's nothing to cut off
-compile({inline, [fitted/1]}).
fitted(Value) when Value < 16#400000000000000, Value > -16#400000000000000 -> Value;
fitted(Value) -> ?SIGNED64(Value band ?MASK64).

test_value(Condition, Yes, No) ->
    C = expression(Condition),
    fun(L, S) ->
        case C(L, S) of 0 -> No(L, S); _ -> Yes(L, S) end
    end.

at({const, Value}, Offset) -> Sum = Value + Offset, fun(_, _) -> Sum end;
at(Address, 0) -> expression(Address);
at({local, I}, Offset) -> fun(L, _) -> element(I, L) + Offset end;
at(Address, Offset) -> A = expression(Address), fun(L, S) -> A(L, S) + Offset end.

-define(LOAD(Load),
    case Address of
        {local, I} -> fun(L, S) -> At = element(I, L) + Offset, Load end;
        _ -> A = at(Address, Offset), fun(L, S) -> At = A(L, S), Load end
    end).

load(load32, Offset, Address) -> ?LOAD(?MEMORY:load32(At, S));
load(load8_u, Offset, Address) -> ?LOAD(?MEMORY:load8_u(At, S));
load(load64, Offset, Address) -> ?LOAD(?MEMORY:load64(At, S));
load(load_f64, Offset, Address) -> ?LOAD(?MEMORY:load_f64(At, S));
load(Op, Offset, Address) -> ?LOAD(?MEMORY:load(Op, At, S)).
