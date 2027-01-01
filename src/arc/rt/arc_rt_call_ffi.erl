%% try_run calls and frames; direct_callee may answer miss
-module(arc_rt_call_ffi).
-export([try_call_code/4, try_run/2, try_call_native/4,
         new_frame/4, direct_callee/3, birth_props/2]).

-include("arc_rt_layout.hrl").

-define(BIRTH_PROPS(LengthV, Name),
        #{?KEY_ID(?LENGTH_KEY) =>
              {?KEY_TEXT(?LENGTH_KEY), LengthV, ?META(0, ?CONFIGURABLE)},
          ?KEY_ID(?NAME_KEY) =>
              {?KEY_TEXT(?NAME_KEY), Name, ?META(1, ?CONFIGURABLE)}}).

direct_callee(St, Id, This) when ?IS_HANDLE(Id) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case element(?SOBJECT_KIND, Cell) of
                ?COMPILEDFN(Code, ?NONE, Flags, _, DirectEntry) when ?IS_PLAIN_FN(Flags) ->
                    %% §10.2.1.2 binds this; a primitive this in sloppy code misses
                    case element(?FNFLAGS_IS_ARROW, Flags)
                         orelse element(?FNFLAGS_IS_STRICT, Flags) of
                        true -> {Code, This, DirectEntry};
                        false when This =:= undefined; This =:= null ->
                            {Code,
                             element(?REALM_GLOBAL_OBJECT,
                                     element(?AGENT_REALM, St)),
                             DirectEntry};
                        false when ?IS_HANDLE(This) ->
                            {Code, This, DirectEntry};
                        false -> miss
                    end;
                _ -> miss
            end;
        _ -> miss
    end;
direct_callee(_, _, _) -> miss.

%% runs body under the js guard and answers a Completion
-define(PROTECT(Body),
        try Body of
            {V, St2} -> {{?COMPLETION_NORMAL, V}, St2}
        catch
            error:?JS_THROW(St2, E) -> {{?COMPLETION_THROW, E}, St2}
        end).

try_call_code(St, Code, Frame, Args) -> ?PROTECT(Code(St, Frame, Args)).

try_call_native(St, Token, This, Args) ->
    ?PROTECT('arc@rt@builtins':dispatch_native(St, Token, This, Args)).

try_run(St, Body) -> ?PROTECT(Body(St)).

new_frame(This, ActiveFunc, HomeObj, NewTarget) ->
    ?FRAME(This, ActiveFunc, HomeObj, NewTarget).

%% what the functions that settle a promise, and others without a name, all share
birth_props(0, <<>>) -> ?BIRTH_PROPS(0, <<>>);
birth_props(1, <<>>) -> ?BIRTH_PROPS(1, <<>>);
birth_props(LengthV, Name) -> ?BIRTH_PROPS(LengthV, Name).
