%% The steps of Promise.all and its like that need nothing but the engine's own promises
-module(arc_rt_gather_ffi).
-export([all_plain/2, at_once/4, gathered/5]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-define(TREE, arc_tree_array_ffi).
%% the place of a promise that is waited for, which no value looks like
-define(WAITS, waits).

%% whether each of Values is a primitive or a promise that is_plain
all_plain(St, Values) ->
    Proto = element(?BUILTINPAIR_AS_PROTO, element(?REALM_PROMISE, element(?AGENT_REALM, St))),
    all_plain(St, element(?AGENT_CELLS, St), Proto, Values).

all_plain(St, Cells, Proto, [V | Values]) when ?IS_HANDLE(V) ->
    case arena_get(V, Cells) of
        {?SPROMISE_TAG, _, Proto, _} -> true;
        _ -> 'arc@rt@async':is_plain(St, V)
    end andalso all_plain(St, Cells, Proto, Values);
all_plain(St, Cells, Proto, [_ | Values]) -> all_plain(St, Cells, Proto, Values);
all_plain(_, _, _, []) -> true.

%% has Promise settled by all of Values, which are all_plain. The jobs of those that have
%% settled by now come right after one another, so that only the last of them matters
at_once(St, Kind, Promise, Values) ->
    Into = element(?AGENT_NEXT_ID, St),
    case waiting(Values, 0, Into, St, 0, []) of
        {0, Ready, St1} ->
            Job = {?GATHERJOB_TAG, Kind, Promise, ?TREE:from_list(Ready)},
            'arc@rt@async':enqueue_job(St1, Job);
        {Left, Ready, St1} ->
            Cell = {?SGATHER_TAG, Kind, Promise, Left, []},
            St2 = ?ALLOC_CELL(St1, element(?AGENT_CELLS, St1), Into, Cell),
            {Known, St3} = known(Kind, Ready, St2),
            put_cell(St3, Into, setelement(?SGATHER_VALUES, Cell, ?TREE:from_list(Known)))
    end.

%% {how many have yet to settle, what the others are fulfilled with, agent}
waiting([], _, _, St, Left, Ready) -> {Left, lists:reverse(Ready), St};
waiting([V | Values], Index, Into, St, Left, Ready) when ?IS_HANDLE(V) ->
    case arena_get(V, element(?AGENT_CELLS, St)) of
        {?SPROMISE_TAG, ?STAGE_FULFILLED, _, Held} ->
            waiting(Values, Index + 1, Into, St, Left, [Held | Ready]);
        {?SPROMISE_TAG, ?STAGE_PENDING, Of, Reactions} ->
            Cell = {?SPROMISE_TAG, ?STAGE_PENDING, Of,
                    [{?GATHERREACTION_TAG, Into, Index} | Reactions]},
            waiting(Values, Index + 1, Into, put_cell(St, V, Cell), Left + 1, [?WAITS | Ready]);
        _ ->
            case arc_rt_async_ffi:promise_data(St, V) of
                {_, _, {?PROMISEFULFILLED_TAG, Held}, _} ->
                    waiting(Values, Index + 1, Into, St, Left, [Held | Ready]);
                _ ->
                    St1 = 'arc@rt@async':add_reaction(St, V, {?GATHERREACTION_TAG, Into, Index}),
                    waiting(Values, Index + 1, Into, St1, Left + 1, [?WAITS | Ready])
            end
    end;
waiting([V | Values], Index, Into, St, Left, Ready) ->
    waiting(Values, Index + 1, Into, St, Left, [V | Ready]).

known(?GATHER_OUTCOMES, Ready, St) ->
    lists:mapfoldl(fun(?WAITS, St1) -> {?WAITS, St1};
                      (V, St1) -> 'arc@rt@gather':settled_record(St1, true, V)
                   end, St, Ready);
known(_, Ready, St) -> {Ready, St}.

%% the agent after the promise at Index was fulfilled with V, and with it those that the
%% next of Jobs are about, or none if this takes more. Jobs are those after that one
gathered(St, Jobs, Into, Index, V) ->
    case arena_get(Into, element(?AGENT_CELLS, St)) of
        {?SGATHER_TAG, ?GATHER_VALUES = Kind, Promise, Left, Values} ->
            case following(Jobs, Into, Left - 1, ?TREE:set(Index, V, Values)) of
                {Jobs1, 0, Values1} ->
                    St1 = ?SET_STORED(?STORE_MICROTASKS, St, Jobs1),
                    'arc@rt@async':gather_ends(St1, Kind, Promise, Values1);
                {Jobs1, Left1, Values1} ->
                    put_cell(?SET_STORED(?STORE_MICROTASKS, St, Jobs1), Into,
                             {?SGATHER_TAG, Kind, Promise, Left1, Values1})
            end;
        _ -> none
    end.

following(Jobs, Into, Left, Values) ->
    case arc_rt_job_queue_ffi:job_queue_pop(Jobs) of
        {?SOME, {{?FULFILLEDJOB_TAG, {?GATHERREACTION_TAG, Into, Index}, V}, Jobs1}} ->
            following(Jobs1, Into, Left - 1, ?TREE:set(Index, V, Values));
        _ -> {Jobs, Left, Values}
    end.

put_cell(St, Id, Cell) when tuple_size(St) =:= ?AGENT_SIZE ->
    setelement(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).
