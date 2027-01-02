%% A date's setters when it holds a time and they get whole numbers, which runs none of
%% the program's code and can't throw
-module(arc_rt_date_set_ffi).
-export([set/4]).

-include("../arc_rt_layout.hrl").

%% {done, value, agent}, or miss, which leaves the call to the method itself
set(St, Which, This, Args) when ?IS_HANDLE(This), tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(This, Cells) of
        {?SOBJECT_TAG, {?DATEOBJ_TAG, {j_int, T}}, Proto, Props, Els, Ext} ->
            case all_ints(Args) andalso 'arc@rt@builtins@date':with_ints(St, Which, T, Args) of
                {?SOME, Time} ->
                    Cell = {?SOBJECT_TAG, {?DATEOBJ_TAG, Time}, Proto, Props, Els, Ext},
                    {done, arc_rt_val_ffi:mk_number(Time),
                     setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(This, Cell, Cells))};
                _ -> miss
            end;
        _ -> miss
    end;
set(_, _, _, _) -> miss.

all_ints([V | Vs]) when ?IS_INT(V) -> all_ints(Vs);
all_ints(Left) -> Left =:= [].
