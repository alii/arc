%% The time a date has, and its setters when it has one and they get whole numbers, which
%% runs none of the program's code and can't throw
-module(arc_rt_date_set_ffi).
-export([held/2, time/1, set/4]).

-include("../arc_rt_layout.hrl").

%% the time of This, if that is a date
held(St, This) when ?IS_HANDLE(This) ->
    case arc_rt_arena_ffi:get(This, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?DATEOBJ_TAG, Time}, _, _, _, _} -> {?SOME, time(Time)};
        _ -> ?NONE
    end;
held(_, _) -> ?NONE.

%% as a JsNum
time(T) when is_integer(T) -> {j_int, T};
time(js_nan) -> j_nan.

%% {done, value, agent}, or miss, which leaves the call to the method itself
set(St, Which, This, Args) when ?IS_HANDLE(This), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(This, Cells) of
        {?SOBJECT_TAG, {?DATEOBJ_TAG, T}, Proto, Props, Els, Ext} when is_integer(T) ->
            case all_ints(Args) andalso 'arc@rt@builtins@date':with_ints(St, Which, T, Args) of
                {?SOME, New} ->
                    Time = arc_rt_val_ffi:mk_number(New),
                    Cell = {?SOBJECT_TAG, {?DATEOBJ_TAG, Time}, Proto, Props, Els, Ext},
                    {done, Time,
                     ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(This, Cell, Cells))};
                _ -> miss
            end;
        _ -> miss
    end;
set(_, _, _, _) -> miss.

all_ints([V | Vs]) when ?IS_INT(V) -> all_ints(Vs);
all_ints(Left) -> Left =:= [].
