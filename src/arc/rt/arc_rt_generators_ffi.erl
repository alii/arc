%% a step of a generator whose body was compiled ahead of time
-module(arc_rt_generators_ffi).
-export([step/3]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-define(ASYNC, 'arc@rt@async').
-define(SENT_NEXT, 0).

%% §27.5.3.3 GeneratorResume, {GenStep, agent}
step(St, Id, Sent) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    Depth = element(?AGENT_CALL_DEPTH, St),
    case arena_get(Id, Cells) of
        {?SGENERATOR_TAG, Proto,
         {?BODYWAITS_TAG, {?RESUMECOMPILED_TAG, Machine, Point, Locals}}}
          when Depth < ?MAX_CALL_DEPTH ->
            Cells1 = arc_rt_arena_ffi:set(Id, {?SGENERATOR_TAG, Proto, ?BODYRUNS}, Cells),
            St1 = setelement(?AGENT_CALL_DEPTH, setelement(?AGENT_CELLS, St, Cells1), Depth + 1),
            try Machine(St1, Point, {?SENT_NEXT, Sent}, Locals) of
                {{yield, V, Next, Kept}, St2} ->
                    {{yields, V}, suspended(St2, Id, Depth, Machine, Next, Kept)};
                {{hand_on, V, Next, Kept}, St2} ->
                    {{hands_on, V}, suspended(St2, Id, Depth, Machine, Next, Kept)};
                {{return, V}, St2} -> {{ends, V}, with_body(St2, Id, Depth, ?BODYENDED)};
                {{throw, V}, St2} -> thrown(St2, Id, Depth, V)
            catch
                error:?JS_THROW(St2, V) -> thrown(St2, Id, Depth, V)
            end;
        _ -> ?ASYNC:gen_step_general(St, Id, Sent)
    end.

suspended(St, Id, Depth, Machine, Point, Locals) ->
    with_body(St, Id, Depth, {?BODYWAITS_TAG, {?RESUMECOMPILED_TAG, Machine, Point, Locals}}).

thrown(St, Id, Depth, V) ->
    arc_rt_store_ffi:throw(with_body(St, Id, Depth, ?BODYENDED), V).

%% the body may have made it another kind of cell, by giving it a property
with_body(St, Id, Depth, Body) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cells = element(?AGENT_CELLS, St),
    St1 = setelement(?AGENT_CALL_DEPTH, St, Depth),
    case arena_get(Id, Cells) of
        {?SGENERATOR_TAG, Proto, _} ->
            setelement(?AGENT_CELLS, St1,
                       arc_rt_arena_ffi:set(Id, {?SGENERATOR_TAG, Proto, Body}, Cells));
        _ -> ?ASYNC:set_generator_body(St1, Id, Body)
    end.
