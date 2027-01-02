%% proxies of objects that have nothing odd about them. What isn't answered here is
%% in obj.gleam, as are all the errors
-module(arc_rt_proxy_ffi).
-export([trap/3, known_trap/3, read/3, has/3, hold/3, all_free/2, repeats/1, first_not_in/2,
         write/5, sets_through/5, set_through/5]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

birth_plain(Birth, K) -> ?LAZY_KEY_IS_PLAIN(Birth, K).

%% §10.5 the function that Handler has under Name, none if it leaves that to the
%% target, or miss if it takes running code to tell or is an error
trap(St, Handler, Name) ->
    case arc_rt_obj_ffi:get_named_data(St, Handler, Name) of
        undefined -> none;
        null -> none;
        Trap when ?IS_HANDLE(Trap) ->
            case is_callable(St, Trap) of
                true -> Trap;
                false -> miss
            end;
        _ -> miss
    end.

known_trap(St, Handler, Name) ->
    case trap(St, Handler, Name) of
        miss -> unknown;
        none -> {known, ?NONE};
        Trap -> {known, {?SOME, Trap}}
    end.

%% what Target gives for K when that runs no code
read(St, Target, K) ->
    case data_of(St, Target, K) of
        miss -> ?NONE;
        V -> {?SOME, V}
    end.

data_of(St, Target, {?KEY_INDEX, I}) -> arc_rt_obj_ffi:get_elem(St, Target, I);
data_of(St, Target, K) -> arc_rt_obj_ffi:get_named(St, Target, K).

%% the same for whether it has K
has(St, Target, {?KEY_INDEX, I}) ->
    case arc_rt_obj_ffi:get_elem(St, Target, I) of
        miss ->
            Cells = element(?AGENT_CELLS, St),
            case arc_rt_elements_ffi:chain_lacks_index(Cells, {?SOME, Target}, I,
                                                       ?MAX_PROTO_HOPS) of
                true -> {?SOME, false};
                false -> ?NONE
            end;
        _ -> {?SOME, true}
    end;
has(St, Target, K) ->
    case arc_rt_obj_ffi:has_named(St, Target, K) of
        miss -> ?NONE;
        Has -> {?SOME, Has}
    end.

is_callable(St, Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        {?SCLOSURE_TAG, _, _, _, _} -> true;
        _ -> 'arc@rt@val':is_callable(St, Id)
    end.

%% what §10.5.5-10 let a trap say about K of Target. free: anything, as K is
%% absent or configurable and the target can still get properties. kept: any value,
%% but that it is there. unclear: look at the property
hold(St, Target, K) ->
    case arena_get(Target, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?CAN_GROW(Cell) of
                true -> free;
                false -> unclear
            end;
        {?SARRAY_TAG, _, _} when K =:= ?LENGTH_KEY -> kept;
        {?SARRAY_TAG, _, _} -> free;
        {?SOBJECT_TAG, Kind, _, Props, _, true} -> hold_in(Kind, Props, K);
        {?SCLOSURE_TAG, Template, _, _, _}
          when element(1, K) =/= ?KEY_INDEX, ?CLOSURE_KEY_IS_PLAIN(Template, K) ->
            free;
        _ -> unclear
    end.

hold_in({?ARRAYOBJ_TAG, _}, Props, {?KEY_INDEX, _}) when map_size(Props) =:= 0 -> free;
hold_in(_, _, {?KEY_INDEX, _}) -> unclear;
hold_in(Kind, Props, K) ->
    case ?NAMED_KEY_IS_PLAIN(Kind, K) andalso Props of
        false -> unclear;
        #{?KEY_ID(K) := [_ | Meta]} when ?IS_CONFIGURABLE(Meta) -> free;
        #{?KEY_ID(K) := {Text, _, Meta}} when ?IS_TEXT_OF(Text, K), ?IS_CONFIGURABLE(Meta) ->
            free;
        #{?KEY_ID(K) := _} -> unclear;
        _ -> free
    end.

%% whether any property of Target could go and others come
all_free(St, Target) ->
    case arena_get(Target, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> ?CAN_GROW(Cell);
        _ -> false
    end.

repeats(Keys) -> length(lists:usort(Keys)) =/= length(Keys).

first_not_in(Wanted, Keys) -> first_not_of(Wanted, maps:from_keys(Keys, true)).

first_not_of([K | Wanted], Keys) when is_map_key(K, Keys) -> first_not_of(Wanted, Keys);
first_not_of([K | _], _) -> {ok, K};
first_not_of([], _) -> {error, nil}.

%% §10.5.9 of a proxy whose handler has no set trap, when the proxy is what the write
%% is for. Ends with the proxy defining the property, which has traps of its own
%% the agent after it, or miss
write(St, Target, Handler, K, V) ->
    case trap(St, Handler, ?DESCRIPTOR_TRAP_KEY) =:= none
         andalso trap(St, Handler, ?DEFINE_TRAP_KEY) =:= none of
        true -> put_in(St, Target, K, V);
        false -> miss
    end.

put_in(St, Target, {?KEY_INDEX, I}, V) ->
    case arena_get(Target, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, _, _} -> arc_rt_obj_ffi:set_elem(St, Target, I, V);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} ->
            arc_rt_obj_ffi:set_elem(St, Target, I, V);
        _ -> miss
    end;
%% push and the like end with a length that the array already has, pop and the like
%% with a smaller one
put_in(St, Target, ?LENGTH_KEY = K, V) ->
    case arena_get(Target, element(?AGENT_CELLS, St)) of
        {?SARRAY_TAG, Items, Proto} ->
            case ?ITEM_COUNT(Items) of
                V -> St;
                Len when is_integer(V), V >= 0, V < Len ->
                    Cell = {?SARRAY_TAG, arc_tree_array_ffi:resize(Items, V), Proto},
                    arc_rt_store_ffi:cell_set(St, Target, Cell);
                _ -> miss
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, V}, _, Props, _, _} when map_size(Props) =:= 0 -> St;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Len}, Proto, Props, Els, true}
          when map_size(Props) =:= 0, is_integer(V), V >= 0, V < Len ->
            Cell = {?SOBJECT_TAG, {?ARRAYOBJ_TAG, V}, Proto, Props,
                    'arc@rt@elements':truncate(Els, V), true},
            arc_rt_store_ffi:cell_set(St, Target, Cell);
        _ -> arc_rt_obj_ffi:set_prop_own_data(St, Target, K, V)
    end;
put_in(St, Target, K, V) -> arc_rt_obj_ffi:set_prop_own_data(St, Target, K, V).

%% the same for Reflect.set(Target, K, V, Receiver), as a set trap calls it
sets_through(St, Target, K, V, Receiver) when ?IS_HANDLE(Receiver) ->
    case arena_get(Receiver, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, {?PROXYOBJ_TAG, Target, Handler, false}, _, _, _, _} ->
            write(St, Target, Handler, K, V);
        _ when Receiver =:= Target -> put_in(St, Target, K, V);
        _ -> miss
    end;
sets_through(_, _, _, _, _) -> miss.

set_through(St, Target, K, V, Receiver) ->
    case sets_through(St, Target, K, V, Receiver) of
        miss -> {error, nil};
        St1 -> {ok, St1}
    end.
