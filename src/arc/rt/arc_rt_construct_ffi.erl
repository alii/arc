%% `new` and super() of compiled constructors, and `new` of the engine's own classes
-module(arc_rt_construct_ffi).
-export([super_call/4, new/5]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

%% §13.3.7.1, as arc@rt@class has it for any other parent
super_call(St, Active, Args, NewTarget) when ?IS_HANDLE(Active) ->
    Cells = element(?AGENT_CELLS, St),
    Made = case ?PROTO_OF(arena_get(Active, Cells)) of
        {?SOME, Parent} ->
            case arena_get(Parent, Cells) of
                {?SOBJECT_TAG, ?COMPILEDFN(_, _, _, _, _) = Kind, _, _, _, _} ->
                    new(St, Parent, Kind, Args, NewTarget);
                _ -> {miss, St}
            end;
        ?NONE -> {miss, St}
    end,
    case Made of
        {miss, _} -> 'arc@rt@class':super_call(St, Active, Args, NewTarget);
        _ -> Made
    end.

%% §10.2.2 and §10.3.2, for a Ctor of this Kind. {id, agent}, or {miss, agent} before
%% anything ran
new(St, Ctor, ?COMPILEDFN(Code, Home, Flags, Fields, DirectEntry), Args, NewTarget)
  when element(?FNFLAGS_IS_CONSTRUCTOR, Flags) =:= true,
       element(?FNFLAGS_IS_GENERATOR, Flags) =:= false,
       element(?FNFLAGS_IS_ASYNC, Flags) =:= false ->
    HomeValue = case Home of
        {?SOME, H} -> H;
        ?NONE -> undefined
    end,
    case element(?FNFLAGS_IS_DERIVED_CONSTRUCTOR, Flags) of
        true ->
            {V, St1} = Made = Code(St, ?FRAME(js_tdz, Ctor, HomeValue, NewTarget), Args),
            if
                ?IS_HANDLE(V) -> Made;
                true -> 'arc@rt@call':derived_return_override(St1, V)
            end;
        false ->
            case prototype_of(St, NewTarget) of
                miss -> {miss, St};
                Proto ->
                    This = element(?AGENT_NEXT_ID, St),
                    St1 = with_fields(allocated(St, This, Proto), Fields, This),
                    {V, St2} = case DirectEntry of
                        {?SOME, ?DIRECT_ENTRY(Direct, Arity, true)} when length(Args) =:= Arity ->
                            erlang:apply(Direct, [St1, This | Args]);
                        {?SOME, ?DIRECT_ENTRY(Direct, Arity, false)} when length(Args) =:= Arity ->
                            erlang:apply(Direct, [St1 | Args]);
                        _ -> Code(St1, ?FRAME(This, Ctor, HomeValue, NewTarget), Args)
                    end,
                    if
                        ?IS_HANDLE(V) -> {V, St2};
                        true -> {This, St2}
                    end
            end
    end;
new(St, Ctor, {?NATIVEFN_TAG, {array_n, Which} = Token, _, _, true, _}, Args, Ctor) ->
    case arc_rt_plain_array_ffi:call(Which, St, Ctor, Args) of
        {done, Array, St1} -> {Array, St1};
        miss -> 'arc@rt@builtins':dispatch_native_construct(St, Token, Args, Ctor)
    end;
new(St, Ctor, {?NATIVEFN_TAG, {Group, Which} = Token, _, _, true, _}, Args, Ctor) ->
    Realm = element(?AGENT_REALM, St),
    Class = case Group of
        map_n -> element(?REALM_MAP, Realm);
        set_n -> element(?REALM_SET, Realm);
        _ -> none
    end,
    Made = case Class of
        {?BUILTINPAIR_TAG, _, Ctor, _} -> arc_rt_new_table_ffi:new(Which, St, Args);
        _ -> miss
    end,
    case Made of
        miss -> 'arc@rt@builtins':dispatch_native_construct(St, Token, Args, Ctor);
        _ -> Made
    end;
new(St, _, _, _, _) -> {miss, St}.

%% where NewTarget has it as a plain property of its own
prototype_of(St, NewTarget) when ?IS_HANDLE(NewTarget) ->
    case arena_get(NewTarget, element(?AGENT_CELLS, St)) of
        {?SOBJECT_TAG, Kind, _, #{?KEY_ID(?PROTOTYPE_KEY) := [Proto | _]}, _, _}
          when element(1, Kind) =:= ?COMPILEDFN_TAG, ?IS_HANDLE(Proto) ->
            Proto;
        _ -> miss
    end;
prototype_of(_, _) -> miss.

allocated(St, Id, Proto) when tuple_size(St) =:= ?AGENT_SIZE ->
    Cell = {?RECEIVER_HELD, {?SOME, Proto}},
    ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, Cell).

with_fields(St, ?NONE, _) -> St;
with_fields(St, {?SOME, Init}, This) ->
    {_, St1} = arc_rt_call_ic_ffi:call_by_kind0(St, Init, This),
    St1.
