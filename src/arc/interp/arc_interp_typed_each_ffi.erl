%% The methods of typed arrays that call a function for each element, for an array of
%% numbers and a function that runs as bytecode
-module(arc_interp_typed_each_ffi).
-export([call/5]).

-include("../rt/arc_rt_layout.hrl").
-include("../rt/arc_rt_arena.hrl").
-include("arc_interp_thread.hrl").

-define(TYPED_ARRAY, 'arc@rt@builtins@typed_array').
-define(EACH, arc_interp_each_ffi).
-define(MADE_OF, arc_rt_typed_elements_ffi).
%% how many numbers of a new array are a list until they become bytes
-define(BATCH, 4096).
-define(MOST, 10000000).
-define(UP(From, To), {way, From, To, 1}).

call(typed_array_from = Which, A, Token, This, [Of, Fn | More] = Args)
  when ?IS_HANDLE(This), ?IS_HANDLE(Fn), ?IS_HANDLE(Of) orelse ?IS_STR(Of) ->
    case ?TYPED_ARRAY:intrinsic_kind(A, This) of
        {?SOME, {num_kind, _} = Kind} ->
            called(Which, A, Of, Kind, Fn, More, {Token, This, Args});
        _ -> generally(A, Token, This, Args)
    end;
call(Which, A, Token, This, [Fn | More] = Args) when ?IS_HANDLE(This), ?IS_HANDLE(Fn) ->
    Cells = ?CELLS(A),
    case arena_get(This, Cells) of
        {?STYPEDARRAY_TAG, _, {num_kind, _}, _, _, _} = View ->
            case arc_rt_buffer_ffi:is_in_bounds(Cells, View) of
                true -> called(Which, A, This, View, Fn, More, {Token, This, Args});
                false -> generally(A, Token, This, Args)
            end;
        _ -> generally(A, Token, This, Args)
    end;
call(_, A, Token, This, Args) -> generally(A, Token, This, Args).

called(Which, A, Obj, Of, Fn, More, {Token, This, Args}) ->
    case arc_interp_thread_calls_ffi:closure_in(arena_get(Fn, ?CELLS(A))) of
        #s_closure{} = Closure ->
            try over(Which, A, Obj, Of, {Fn, Closure}, More) of
                miss -> generally(A, Token, This, Args);
                Done -> Done
            catch
                error:?JS_THROW(A1, Thrown) ->
                    Due = ?DUE_AFTER(A#agent.gc_at, A1),
                    erlang:error(?JS_THROW(A1#agent{gc_at = Due}, Thrown))
            end;
        _ -> generally(A, Token, This, Args)
    end.

generally(A, Token, This, Args) -> 'arc@rt@builtins':dispatch_native(A, Token, This, Args).

%% going over it ends early where the program changed the array on the way, and the method
%% itself goes on from there
over(typed_array_prototype_for_each, A, Obj, {_, _, _, _, Len, _} = View, Fn, More) ->
    This = this(More),
    case ?EACH:each(each, 0, Len, undefined, A, Obj, View, Fn, This) of
        {Len, _, A1} -> {undefined, A1};
        {Idx, _, A1} ->
            Call = ?EACH:prepared(A1, Fn, This),
            {undefined, ?TYPED_ARRAY:for_each(A1, Obj, ?UP(Idx, Len), Call)}
    end;
over(typed_array_prototype_map, A, Obj, {_, _, Kind, _, _, _} = View, Fn, More) ->
    case arc_rt_typed_calls_ffi:is_usual(A, Obj, Kind) of
        true ->
            {Bytes, A1} = mapped(0, <<>>, A, Obj, View, Fn, this(More)),
            arc_rt_typed_calls_ffi:made(A1, Kind, Bytes);
        false -> miss
    end;
over(typed_array_from, A, Of, Kind, Fn, More) ->
    This = this(More),
    Cell = if ?IS_HANDLE(Of) -> arena_get(Of, ?CELLS(A)); true -> text end,
    case ?EACH:length_alone(A, Of, Cell) of
        none ->
            case ?TYPED_ARRAY:values_of(A, Of) of
                {{?SOME, Values}, A1} -> from_values(Values, A1, Kind, Fn, This);
                {?NONE, A1} ->
                    ?TYPED_ARRAY:from_indices(A1, Kind, Of, ?EACH:prepared(A1, Fn, This))
            end;
        Len when Len =< ?MOST -> from_indices(0, <<>>, A, Of, Len, Kind, Fn, This);
        _ -> miss
    end;
over(typed_array_prototype_filter, A, Obj, View, Fn, More) ->
    filtered(0, <<>>, A, Obj, View, Fn, this(More));
over(typed_array_prototype_reduce, A, Obj, View, Fn, [Init | _]) ->
    reduced(0, Init, A, Obj, View, Fn);
over(typed_array_prototype_reduce, A, Obj, View, Fn, []) ->
    case arc_rt_buffer_ffi:number_at(?CELLS(A), View, 0) of
        miss -> miss;
        First -> reduced(1, First, A, Obj, View, Fn)
    end;
over(typed_array_prototype_some, A, Obj, View, Fn, More) ->
    {Found, A1} = found(true, A, Obj, View, Fn, More),
    {Found =/= not_found, A1};
over(typed_array_prototype_every, A, Obj, View, Fn, More) ->
    {Found, A1} = found(false, A, Obj, View, Fn, More),
    {Found =:= not_found, A1};
over(typed_array_prototype_find, A, Obj, View, Fn, More) ->
    case found(true, A, Obj, View, Fn, More) of
        {{found, V, _}, A1} -> {V, A1};
        {not_found, A1} -> {undefined, A1}
    end;
over(typed_array_prototype_find_index, A, Obj, View, Fn, More) ->
    case found(true, A, Obj, View, Fn, More) of
        {{found, _, Idx}, A1} -> {Idx, A1};
        {not_found, A1} -> {-1, A1}
    end.

this([V | _]) -> V;
this([]) -> undefined.

mapped(From, Bytes, A, Obj, {_, _, Kind, _, Len, _} = View, Fn, This) ->
    To = min(From + ?BATCH, Len),
    {Idx, Made, A1} = ?EACH:each(numbers, From, To, [], A, Obj, View, Fn, This),
    Bytes1 = ?MADE_OF:append_all(Kind, Bytes, lists:reverse(Made)),
    if
        Idx =:= Len -> {Bytes1, A1};
        Idx =:= To -> mapped(Idx, Bytes1, A1, Obj, View, Fn, This);
        true ->
            Call = ?EACH:prepared(A1, Fn, This),
            ?TYPED_ARRAY:mapped(A1, Obj, Kind, Idx, Len, Call, Bytes1)
    end.

%% the values are all there before the first call
from_values(Values, A, Kind, Fn, This) ->
    case ?EACH:listed(Values, A, Kind, Fn, This) of
        {miss, A1} ->
            ?TYPED_ARRAY:from_values(A1, Kind, Values, ?EACH:prepared(A1, Fn, This));
        {Bytes, A1} -> ?TYPED_ARRAY:same_type_holding(A1, Kind, Bytes)
    end.

from_indices(From, Bytes, A, Obj, Len, Kind, Fn, This) ->
    To = min(From + ?BATCH, Len),
    Cell = arena_get(Obj, ?CELLS(A)),
    {Idx, Made, A1} = ?EACH:each(numbers_like, From, To, [], A, Obj, Cell, Fn, This),
    Bytes1 = ?MADE_OF:append_all(Kind, Bytes, lists:reverse(Made)),
    if
        Idx =:= Len -> ?TYPED_ARRAY:same_type_holding(A1, Kind, Bytes1);
        Idx =:= To -> from_indices(Idx, Bytes1, A1, Obj, Len, Kind, Fn, This);
        true ->
            Call = ?EACH:prepared(A1, Fn, This),
            ?TYPED_ARRAY:from_indices_on(A1, Kind, Obj, Len, Call, Idx, Bytes1)
    end.

filtered(From, Bytes, A, Obj, {_, _, Kind, _, Len, _} = View, Fn, This) ->
    To = min(From + ?BATCH, Len),
    {Idx, Chosen, A1} = ?EACH:each(chosen, From, To, [], A, Obj, View, Fn, This),
    Bytes1 = ?MADE_OF:append_all(Kind, Bytes, lists:reverse(Chosen)),
    if
        Idx =:= Len ->
            case arc_rt_typed_calls_ffi:is_usual(A1, Obj, Kind) of
                true -> arc_rt_typed_calls_ffi:made(A1, Kind, Bytes1);
                false -> ?TYPED_ARRAY:kept(A1, Obj, Kind, Bytes1, [])
            end;
        Idx =:= To -> filtered(Idx, Bytes1, A1, Obj, View, Fn, This);
        true ->
            Call = ?EACH:prepared(A1, Fn, This),
            ?TYPED_ARRAY:filtered(A1, Obj, Kind, Idx, Len, Call, Bytes1)
    end.

reduced(From, Init, A, Obj, {_, _, _, _, Len, _} = View, Fn) ->
    case ?EACH:each(reduce, From, Len, Init, A, Obj, View, Fn, undefined) of
        {Len, Made, A1} -> {Made, A1};
        {Idx, Made, A1} ->
            Call = ?EACH:prepared(A1, Fn, undefined),
            ?TYPED_ARRAY:reduce(A1, Obj, ?UP(Idx, Len), Call, Made)
    end.

%% the first element for which the truth of what Fn gives is Wanted
found(Wanted, A, Obj, {_, _, _, _, Len, _} = View, Fn, More) ->
    This = this(More),
    case ?EACH:each(until, 0, Len, Wanted, A, Obj, View, Fn, This) of
        {found, V, Idx, A1} -> {{found, V, Idx}, A1};
        {Len, _, A1} -> {not_found, A1};
        {Idx, _, A1} ->
            Call = ?EACH:prepared(A1, Fn, This),
            ?TYPED_ARRAY:until(A1, Obj, ?UP(Idx, Len), Call, Wanted)
    end.
