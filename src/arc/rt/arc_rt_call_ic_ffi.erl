%% aot call site ics and direct entry; exports may answer {miss, St}
-module(arc_rt_call_ic_ffi).
-export([call_by_kind/4, call_by_kind0/3, call_by_kind1/4, call_by_kind2/5,
         call_by_kind3/6, getter/3, setter/4,
         call_method_ic/6, call_method_ic0/5,
         call_method_ic1/6, call_method_ic2/7, call_method_ic3/8,
         new_direct/3, prepare_compiled_call/4]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-compile({inline, [arg_list/4, ic_plain/3]}).

%% deltablue proto chains reach 3 hops
-define(WALK_MAX_HOPS, 4).
-define(IC_CALL_WAYS, 16).

%% args travel as a count n with a, b, c, or as a list in place of n
call_by_kind(St, F, This, Args) ->
    dispatch_kind(St, F, This, Args, undefined, undefined, undefined).

call_by_kind0(St, F, This) ->
    dispatch_kind(St, F, This, 0, undefined, undefined, undefined).
call_by_kind1(St, F, This, A) ->
    dispatch_kind(St, F, This, 1, A, undefined, undefined).
call_by_kind2(St, F, This, A, B) ->
    dispatch_kind(St, F, This, 2, A, B, undefined).
call_by_kind3(St, F, This, A, B, C) ->
    dispatch_kind(St, F, This, 3, A, B, C).

%% these count, as they aren't seen to be calls
getter(St, F, This) ->
    ?COUNTED(St, St1, dispatch_kind(St1, F, This, 0, undefined, undefined, undefined)).
setter(St, F, This, V) ->
    ?COUNTED(St, St1, dispatch_kind(St1, F, This, 1, V, undefined, undefined)).

dispatch_kind(St, F, This, N, A, B, C) when ?IS_HANDLE(F) ->
    case arena_get(F, element(?AGENT_CELLS, St)) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            case element(?SOBJECT_KIND, Cell) of
                ?COMPILEDFN(Code, Home, Flags, _, DirectEntry) when ?IS_PLAIN_FN(Flags) ->
                    case element(?FNFLAGS_IS_ARROW, Flags)
                         orelse element(?FNFLAGS_IS_STRICT, Flags) of
                        true ->
                            enter_compiled(St, F, Code, Home, DirectEntry, This, N,
                                           A, B, C);
                        false when This =:= undefined; This =:= null ->
                            G = element(?REALM_GLOBAL_OBJECT, element(?AGENT_REALM, St)),
                            enter_compiled(St, F, Code, Home, DirectEntry, G, N, A,
                                           B, C);
                        false when ?IS_HANDLE(This) ->
                            enter_compiled(St, F, Code, Home, DirectEntry, This, N,
                                           A, B, C);
                        false -> call_general(St, F, This, N, A, B, C)
                    end;
                %% a generator or an async function. Its calls don't wait for all of it, but what
                %% it does with its arguments can go on without end
                ?COMPILEDFN(Code, Home, Flags, _, _)
                  when element(?FNFLAGS_IS_CLASS_CONSTRUCTOR, Flags) =:= false ->
                    {ThisR, St1} = 'arc@rt@call':callee_this(St, Flags, This),
                    arc_rt_call_ffi:call_compiled(St1, F, Code, Home, ThisR,
                                                  arg_list(N, A, B, C));
                Kind when element(1, Kind) =:= ?NATIVEFN_TAG ->
                    Args = arg_list(N, A, B, C),
                    Token = element(?NATIVEFN_TOKEN, Kind),
                    case arc_rt_native_answers_ffi:answer(St, Token, This, Args) of
                        miss -> 'arc@rt@call':call(St, F, This, Args);
                        Answer -> Answer
                    end;
                {?BOUNDFN_TAG, Target, Bound, First, _, _, _} ->
                    Args = First ++ arg_list(N, A, B, C),
                    bound(St, Target, Bound, Args);
                _ -> call_general(St, F, This, N, A, B, C)
            end;
        _ -> call_general(St, F, This, N, A, B, C)
    end;
dispatch_kind(St, F, This, N, A, B, C) -> call_general(St, F, This, N, A, B, C).

bound(St, F, This, Args) ->
    ?COUNTED(St, St1, dispatch_kind(St1, F, This, Args, undefined, undefined, undefined)).

call_general(St, F, This, N, A, B, C) ->
    'arc@rt@call':call(St, F, This, arg_list(N, A, B, C)).

enter_compiled(St, _, _, _, {?SOME, ?DIRECT_ENTRY(DirectCode, Arity, TakesThis)},
               ThisR, Args, _, _, _)
  when is_list(Args), length(Args) =:= Arity ->
    case TakesThis of
        true -> apply_this(DirectCode, St, ThisR, Args);
        false -> erlang:apply(DirectCode, [St | Args])
    end;
enter_compiled(St, _, _, _, {?SOME, ?DIRECT_ENTRY(DirectCode, N, true)}, ThisR, N,
               A, B, C) ->
    case N of
        0 -> DirectCode(St, ThisR);
        1 -> DirectCode(St, ThisR, A);
        2 -> DirectCode(St, ThisR, A, B);
        3 -> DirectCode(St, ThisR, A, B, C)
    end;
enter_compiled(St, _, _, _, {?SOME, ?DIRECT_ENTRY(DirectCode, N, false)}, _, N, A,
               B, C) ->
    case N of
        0 -> DirectCode(St);
        1 -> DirectCode(St, A);
        2 -> DirectCode(St, A, B);
        3 -> DirectCode(St, A, B, C)
    end;
enter_compiled(St, F, Code, Home, _, ThisR, N, A, B, C) ->
    Code(St, ?FRAME(ThisR, F, home_or_undefined(Home), undefined),
         arg_list(N, A, B, C)).

home_or_undefined({?SOME, H}) -> H;
home_or_undefined(?NONE) -> undefined.

call_method_ic(St, Recv, K, Args, Site, RSite) ->
    call_via_ic(St, Recv, K, Site, RSite, Args, undefined, undefined,
                undefined).

call_method_ic0(St, Recv, K, Site, RSite) ->
    call_via_ic(St, Recv, K, Site, RSite, 0, undefined, undefined,
                undefined).
call_method_ic1(St, Recv, K, Site, RSite, A) ->
    call_via_ic(St, Recv, K, Site, RSite, 1, A, undefined, undefined).
call_method_ic2(St, Recv, K, Site, RSite, A, B) ->
    call_via_ic(St, Recv, K, Site, RSite, 2, A, B, undefined).
call_method_ic3(St, Recv, K, Site, RSite, A, B, C) ->
    call_via_ic(St, Recv, K, Site, RSite, 3, A, B, C).

call_via_ic(St, Recv, K, Site, RSite, N, A, B, C) when ?IS_HANDLE(Recv) ->
    Cells = element(?AGENT_CELLS, St),
    RCell = arena_get(Recv, Cells),
    case ?STORED(?STORE_ICS, St) of
        #{Site := {?IC_CALL, K, _, Shaped}}
          when ?IS_SHAPED(RCell) ->
            %% shaped ways nest sid then proto id, so there is no tuple key to build
            %% a sid that holds the key itself maps to {offset, callee, kind}
            case Shaped of
                #{?SHAPE_ID(RCell) := Protos} ->
                    case ?SHAPED_PROTO(RCell) of
                        {?SOME, PId} = Proto ->
                            case Protos of
                                #{PId := {Chain, Fn, Kind}} ->
                                    case ic_chain_ok(Cells, Proto, Chain) of
                                        true ->
                                            call_kind(St, Kind, Fn, Recv, N,
                                                      A, B, C);
                                        false ->
                                            ic_miss(St, Recv, RCell, K,
                                                    Site, RSite, N, A, B, C)
                                    end;
                                Own when is_tuple(Own) ->
                                    call_own_slot(St, Cells, RCell, Own, Recv,
                                                  K, RSite, N, A, B, C);
                                _ ->
                                    ic_miss(St, Recv, RCell, K,
                                            ways_room(Protos, Site), RSite,
                                            N, A, B, C)
                            end;
                        _ when is_tuple(Protos) ->
                            call_own_slot(St, Cells, RCell, Protos, Recv,
                                          K, RSite, N, A, B, C);
                        _ ->
                            ic_miss(St, Recv, RCell, K, none, RSite, N,
                                    A, B, C)
                    end;
                _ ->
                    ic_miss(St, Recv, RCell, K, ways_room(Shaped, Site),
                            RSite, N, A, B, C)
            end;
        #{Site := {?IC_CALL, K, Ways, _}} ->
            Probe = case ic_probe(Cells, Recv, RCell, K, Ways) of
                {hit, _, _} = Hit -> Hit;
                stale -> Site;
                spent -> none;
                miss -> ways_room(Ways, Site)
            end,
            case Probe of
                {hit, Fn1, Kind1} ->
                    call_kind(St, Kind1, Fn1, Recv, N, A, B, C);
                _ ->
                    ic_miss(St, Recv, RCell, K, Probe, RSite, N, A, B, C)
            end;
        #{Site := _} ->
            ic_miss(St, Recv, RCell, K, none, RSite, N, A, B, C);
        _ -> ic_miss(St, Recv, RCell, K, Site, RSite, N, A, B, C)
    end;
call_via_ic(St, Recv, K, Site, RSite, N, A, B, C) ->
    case prim_wrapper(Recv, K) of
        none -> after_lookup({miss, St}, Recv, K, RSite, N, A, B, C);
        W -> call_on_primitive(St, Recv, W, K, Site, RSite, N, A, B, C)
    end.

prim_wrapper(Recv, K) when ?IS_STR(Recv), ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
    ?REALM_STRING;
prim_wrapper(Recv, _) when ?IS_NUM(Recv) -> ?REALM_NUMBER;
prim_wrapper(_, _) -> none.

call_on_primitive(St, Recv, W, K, Site, RSite, N, A, B, C) ->
    Cells = element(?AGENT_CELLS, St),
    Proto = {?SOME, PId} =
        element(?BUILTINPAIR_AS_PROTO, element(W, element(?AGENT_REALM, St))),
    Probe = case ?STORED(?STORE_ICS, St) of
        #{Site := {?IC_CALL, K, Ways, _}} ->
            case Ways of
                #{{?ICPRIM_TAG, W, PId} := {Chain, Fn0, Kind0}} ->
                    case ic_chain_ok(Cells, Proto, Chain) of
                        true -> {hit, Fn0, Kind0};
                        false -> Site
                    end;
                _ when map_size(Ways) < ?IC_CALL_WAYS -> Site;
                _ -> none
            end;
        #{Site := _} -> none;
        _ -> Site
    end,
    case Probe of
        {hit, Fn, Kind} -> call_kind(St, Kind, Fn, Recv, N, A, B, C);
        none -> after_lookup({miss, St}, Recv, K, RSite, N, A, B, C);
        _ ->
            after_lookup(walk_chain(St, Cells, PId, K, Recv,
                                    arg_list(N, A, B, C), ?WALK_MAX_HOPS,
                                    {Probe, {?ICPRIM_TAG, W}, []}),
                         Recv, K, RSite, N, A, B, C)
    end.

%% another object of the shape may hold another callee
call_own_slot(St, Cells, RCell, {Off, Fn0, Kind0}, Recv, K, RSite, N, A,
              B, C) ->
    case ?SLOT_AT(RCell, Off) of
        Fn0 -> call_kind(St, Kind0, Fn0, Recv, N, A, B, C);
        Fn when ?IS_HANDLE(Fn) ->
            case plain_callee_kind(Cells, Fn) of
                miss ->
                    after_lookup({miss, St}, Recv, K, RSite, N, A, B, C);
                Kind -> call_kind(St, Kind, Fn, Recv, N, A, B, C)
            end;
        _ -> after_lookup({miss, St}, Recv, K, RSite, N, A, B, C)
    end.

ways_room(Ways, Site) when map_size(Ways) < ?IC_CALL_WAYS -> Site;
ways_room(_, _) -> none.

%% FillSite is the site to refill after the walk, or none when the ways are full
ic_miss(St, Recv, RCell, K, FillSite, RSite, N, A, B, C) ->
    after_lookup(call_via_walk(St, Recv, RCell, K, arg_list(N, A, B, C),
                               FillSite),
                 Recv, K, RSite, N, A, B, C).

after_lookup({miss, St}, Recv, K, RSite, N, A, B, C) ->
    {F, St1} = arc_rt_obj_ffi:get_named_site(St, Recv, K, RSite),
    dispatch_kind(St1, F, Recv, N, A, B, C);
after_lookup(Hit, _, _, _, _, _, _, _) -> Hit.

arg_list(L, _, _, _) when is_list(L) -> L;
arg_list(0, _, _, _) -> [];
arg_list(1, A, _, _) -> [A];
arg_list(2, A, B, _) -> [A, B];
arg_list(3, A, B, C) -> [A, B, C].

call_kind(St, Kind, Fn, Recv, Args, _, _, _) when is_list(Args) ->
    call_kind_list(St, Kind, Fn, Recv, Args);
call_kind(St, ?COMPILEDFN(Code, Home, _, _, DirectEntry), Fn, Recv, N, A, B, C) ->
    case DirectEntry of
        {?SOME, ?DIRECT_ENTRY(DirectCode, N, true)} ->
            case N of
                0 -> DirectCode(St, Recv);
                1 -> DirectCode(St, Recv, A);
                2 -> DirectCode(St, Recv, A, B);
                3 -> DirectCode(St, Recv, A, B, C)
            end;
        {?SOME, ?DIRECT_ENTRY(DirectCode, N, false)} ->
            case N of
                0 -> DirectCode(St);
                1 -> DirectCode(St, A);
                2 -> DirectCode(St, A, B);
                3 -> DirectCode(St, A, B, C)
            end;
        _ ->
            Code(St, ?FRAME(Recv, Fn, home_or_undefined(Home), undefined),
                 arg_list(N, A, B, C))
    end;
call_kind(St, {?NATIVEFN_TAG, Token, _, _, _, _}, _, Recv, N, A, B, C) ->
    arc_rt_native_answers_ffi:call(St, Token, Recv, arg_list(N, A, B, C)).

birth_plain(Birth, K) -> ?LAZY_KEY_IS_PLAIN(Birth, K).

%% {hit, Fn, Kind} | miss | stale (chain changed) | spent (own way mismatch)
ic_probe(Cells, RId, RCell, K, Ways) when element(1, RCell) =:= ?SOBJECT_TAG ->
    case Ways of
        #{{?ICOWN_TAG, RId} := {[{_, Cell}], Fn, Kind}} ->
            case Cell =:= RCell of
                true -> {hit, Fn, Kind};
                false -> spent
            end;
        _ ->
            Own = is_map_key(?KEY_ID(K), element(?SOBJECT_PROPS, RCell))
                orelse not ?NAMED_KEY_IS_PLAIN(element(?SOBJECT_KIND, RCell), K),
            case Own of
                true -> miss;
                false -> ic_plain(Cells, element(?SOBJECT_PROTO, RCell), Ways)
            end
    end;
ic_probe(Cells, _, {?SARRAY_TAG, _, Proto}, K, Ways)
  when ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) ->
    ic_plain(Cells, Proto, Ways);
ic_probe(Cells, _, {?SPROMISE_TAG, _, Proto, _}, _, Ways) -> ic_plain(Cells, Proto, Ways);
ic_probe(Cells, _, {?STYPEDARRAY_TAG, _, _, _, _, Proto}, K, Ways) ->
    case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
        true -> ic_plain(Cells, {?SOME, Proto}, Ways);
        false -> miss
    end;
ic_probe(Cells, _, {?SBUFFER_TAG, _, Proto}, _, Ways) -> ic_plain(Cells, {?SOME, Proto}, Ways);
ic_probe(Cells, _, {?SGENERATOR_TAG, Proto, _}, _, Ways) ->
    ic_plain(Cells, {?SOME, Proto}, Ways);
ic_probe(_, _, _, _, _) -> miss.

ic_plain(Cells, {?SOME, PId} = Proto, Ways) ->
    case Ways of
        %% found right on the prototype
        #{{?ICPLAIN_TAG, PId} := {[{PId, PCell}], Fn, Kind}} ->
            case arena_get(PId, Cells) of
                PCell -> {hit, Fn, Kind};
                _ -> stale
            end;
        #{{?ICPLAIN_TAG, PId} := {Chain, Fn, Kind}} ->
            case ic_chain_ok(Cells, Proto, Chain) of
                true -> {hit, Fn, Kind};
                false -> stale
            end;
        _ -> miss
    end;
ic_plain(_, _, _) -> miss.

ic_chain_ok(_, _, []) -> true;
ic_chain_ok(Cells, {?SOME, PId}, [{PId, PCell} | Rest]) ->
    case arena_get(PId, Cells) of
        PCell -> ic_chain_ok(Cells, ?PROTO_OF(PCell), Rest);
        _ -> false
    end;
ic_chain_ok(_, _, _) -> false.

-define(HAS_NO_PROPERTIES(Tag),
        (Tag =:= ?SARRAY_TAG orelse Tag =:= ?SPROMISE_TAG orelse Tag =:= ?SBUFFER_TAG
             orelse Tag =:= ?SGENERATOR_TAG)).

%% resolves keybin along a plain chain, filling site when one is given
call_via_walk(St, Recv, RCell, K, Args, Site)
  when ?IS_HANDLE(Recv), is_tuple(RCell) ->
    Cells = element(?AGENT_CELLS, St),
    {Own, Ic} = case element(1, RCell) of
        ?SOBJECT_TAG when Site =:= none ->
            {own_named(RCell, K), none};
        ?SOBJECT_TAG ->
            case arc_rt_obj_ffi:named_plain(element(?SOBJECT_KIND, RCell),
                                            K) of
                true -> {own_named(RCell, K), {Site, ?ICPLAIN_TAG, []}};
                false -> {own_named(RCell, K), none}
            end;
        ?SARRAY_TAG when ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) -> {miss, none};
        ?STYPEDARRAY_TAG ->
            case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
                true when Site =:= none -> {absent, none};
                true -> {absent, {Site, ?ICPLAIN_TAG, []}};
                false -> {miss, none}
            end;
        Bare when Site =:= none, ?HAS_NO_PROPERTIES(Bare) -> {absent, none};
        Bare when ?HAS_NO_PROPERTIES(Bare) -> {absent, {Site, ?ICPLAIN_TAG, []}};
        Held when is_tuple(Held), Site =:= none -> {own_shaped(RCell, K), none};
        Held when is_tuple(Held) ->
            {own_shaped(RCell, K), {Site, {ic_shaped, element(1, Held)}, []}};
        _ -> {miss, none}
    end,
    case Own of
        absent ->
            walk_proto(St, Cells, ?PROTO_OF(RCell), K, Recv,
                       Args, Ic);
        miss -> {miss, St};
        V when Ic =/= none, element(1, RCell) =:= ?SOBJECT_TAG ->
            call_found_fill(St, Cells, V, K, Recv, Args,
                            {Site, {?ICOWN_TAG, Recv, RCell}, []});
        V when Ic =/= none ->
            #{?KEY_ID(K) := {_, Off}} = ?OFFSETS(RCell),
            call_found_fill(St, Cells, V, K, Recv, Args,
                            {Site, {ic_shaped_own, ?SHAPE_ID(RCell), Off}, []});
        V -> call_found(St, Cells, V, Recv, Args)
    end;
call_via_walk(St, _, _, _, _, _) -> {miss, St}.

walk_proto(St, Cells, {?SOME, PId}, K, Recv, Args, Ic) ->
    walk_chain(St, Cells, PId, K, Recv, Args, ?WALK_MAX_HOPS, Ic);
walk_proto(St, _, _, _, _, _, _) -> {miss, St}.

walk_chain(St, _, _, _, _, _, 0, _) -> {miss, St};
walk_chain(St, Cells, Id, K, Recv, Args, Fuel, Ic) ->
    case arena_get(Id, Cells) of
        Cell when element(1, Cell) =:= ?SOBJECT_TAG ->
            walk_hop(St, Cells, Id, Cell, own_named(Cell, K), K,
                     Recv, Args, Fuel, Ic);
        Cell when ?IS_SHAPED(Cell) ->
            walk_hop(St, Cells, Id, Cell, own_shaped(Cell, K), K,
                     Recv, Args, Fuel, Ic);
        _ -> {miss, St}
    end.

walk_hop(St, Cells, Id, Cell, absent, K, Recv, Args, Fuel, Ic) ->
    case ?PROTO_OF(Cell) of
        {?SOME, NId} ->
            walk_chain(St, Cells, NId, K, Recv, Args, Fuel - 1,
                       ic_hop(Ic, Id, Cell));
        _ -> {miss, St}
    end;
walk_hop(St, Cells, Id, Cell, V, K, Recv, Args, _, Ic) when Ic =/= none ->
    call_found_fill(St, Cells, V, K, Recv, Args, ic_hop(Ic, Id, Cell));
walk_hop(St, Cells, _, _, V, _, Recv, Args, _, _) ->
    call_found(St, Cells, V, Recv, Args).

call_found_fill(St, Cells, Fn, K, Recv, Args, Ic) when ?IS_HANDLE(Fn) ->
    case plain_callee_kind(Cells, Fn) of
        miss -> {miss, St};
        ?COMPILEDFN(_, _, Flags, _, _)
          when not ?IS_HANDLE(Recv),
               element(?FNFLAGS_IS_STRICT, Flags) =/= true ->
            {miss, St};
        Kind ->
            call_kind_list(ic_fill(St, Ic, Fn, Kind, K), Kind, Fn, Recv,
                           Args)
    end;
call_found_fill(St, _, _, _, _, _, _) -> {miss, St}.

ic_hop(none, _, _) -> none;
ic_hop({Site, Match, Chain}, Id, Cell) -> {Site, Match, [{Id, Cell} | Chain]}.

ic_fill(St, {Site, Match0, RevChain}, Fn, Kind, K)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Ics = ?STORED(?STORE_ICS, St),
    Chain = lists:reverse(RevChain),
    {Ways, Shaped} = case Ics of
        #{Site := {?IC_CALL, K, Ways0, Shaped0}} -> {Ways0, Shaped0};
        _ -> {#{}, #{}}
    end,
    Way = {Chain, Fn, Kind},
    IcE = case {Match0, Chain} of
        {{ic_shaped, Sid}, [{PId, _} | _]} ->
            case Shaped of
                #{Sid := Protos} when map_size(Protos) < ?IC_CALL_WAYS ->
                    {?IC_CALL, K, Ways, Shaped#{Sid := Protos#{PId => Way}}};
                #{Sid := _} ->
                    {?IC_CALL, K, Ways, Shaped#{Sid := #{PId => Way}}};
                _ when map_size(Shaped) < ?IC_CALL_WAYS ->
                    {?IC_CALL, K, Ways, Shaped#{Sid => #{PId => Way}}};
                _ -> full
            end;
        {{ic_shaped_own, Sid, Off}, []}
          when is_map_key(Sid, Shaped); map_size(Shaped) < ?IC_CALL_WAYS ->
            {?IC_CALL, K, Ways, Shaped#{Sid => {Off, Fn, Kind}}};
        {{ic_shaped_own, _, _}, []} -> full;
        {?ICPLAIN_TAG, [{PId, _} | _]} ->
            ways_put(K, Ways, Shaped, {?ICPLAIN_TAG, PId}, Way);
        {{?ICOWN_TAG, RId, RCell}, []} ->
            ways_put(K, Ways, Shaped, {?ICOWN_TAG, RId},
                     {[{RId, RCell}], Fn, Kind});
        {{?ICPRIM_TAG, W}, [{PId, _} | _]} ->
            ways_put(K, Ways, Shaped, {?ICPRIM_TAG, W, PId}, Way)
    end,
    case IcE of
        full -> St;
        _ ->
            ?SET_STORED(?STORE_ICS, St, Ics#{Site => IcE})
    end.

ways_put(K, Ways, Shaped, Match, Way) ->
    case is_map_key(Match, Ways) orelse map_size(Ways) < ?IC_CALL_WAYS of
        true -> {?IC_CALL, K, Ways#{Match => Way}, Shaped};
        false -> full
    end.

%% an own accessor shadows proto, so miss rather than absent
own_named(Cell, K) ->
    case element(?SOBJECT_PROPS, Cell) of
        #{?KEY_ID(K) := [V | _]} -> V;
        #{?KEY_ID(K) := {T, V, _}} when ?IS_TEXT_OF(T, K) -> V;
        #{?KEY_ID(K) := _} -> miss;
        _ -> absent
    end.

own_shaped(RCell, K) ->
    case ?OFFSETS(RCell) of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> ?SLOT_AT(RCell, Off);
        _ -> absent
    end.

call_found(St, Cells, Fn, Recv, Args) when ?IS_HANDLE(Fn) ->
    case plain_callee_kind(Cells, Fn) of
        miss -> {miss, St};
        Kind -> call_kind_list(St, Kind, Fn, Recv, Args)
    end;
call_found(St, _, _, _, _) -> {miss, St}.

plain_callee_kind(Cells, FnId) when ?IS_HANDLE(FnId) ->
    case arena_get(FnId, Cells) of
        FCell when element(1, FCell) =:= ?SOBJECT_TAG ->
            case element(?SOBJECT_KIND, FCell) of
                Kind = ?COMPILEDFN(_, _, Flags, _, _) when ?IS_PLAIN_FN(Flags) -> Kind;
                Kind when element(1, Kind) =:= ?NATIVEFN_TAG -> Kind;
                _ -> miss
            end;
        _ -> miss
    end.

call_kind_list(St, ?COMPILEDFN(Code, Home, _, _, DirectEntry), Fn, Recv, Args) ->
    case DirectEntry of
        {?SOME, ?DIRECT_ENTRY(DirectCode, Arity, true)} when length(Args) =:= Arity ->
            apply_this(DirectCode, St, Recv, Args);
        {?SOME, ?DIRECT_ENTRY(DirectCode, Arity, false)} when length(Args) =:= Arity ->
            erlang:apply(DirectCode, [St | Args]);
        _ -> Code(St, ?FRAME(Recv, Fn, home_or_undefined(Home), undefined), Args)
    end;
call_kind_list(St, {?NATIVEFN_TAG, Token, _, _, _, _}, _, Recv, Args) ->
    arc_rt_native_answers_ffi:call(St, Token, Recv, Args).

apply_this(DirectCode, St, Recv, []) -> DirectCode(St, Recv);
apply_this(DirectCode, St, Recv, [A]) -> DirectCode(St, Recv, A);
apply_this(DirectCode, St, Recv, [A, B]) -> DirectCode(St, Recv, A, B);
apply_this(DirectCode, St, Recv, [A, B, C]) -> DirectCode(St, Recv, A, B, C);
apply_this(DirectCode, St, Recv, Args) -> erlang:apply(DirectCode, [St, Recv | Args]).

new_direct(St, Ctor, Args) when ?IS_HANDLE(Ctor) ->
    Cells = element(?AGENT_CELLS, St),
    case arena_get(Ctor, Cells) of
        {?SOBJECT_TAG, ?COMPILEDFN(_, _, Flags, ?NONE, _) = Kind, _,
         #{?KEY_ID(?PROTOTYPE_KEY) := [Proto | _]}, _, _}
          when element(?FNFLAGS_IS_CONSTRUCTOR, Flags) =:= true,
               element(?FNFLAGS_IS_DERIVED_CONSTRUCTOR, Flags) =:= false,
               element(?FNFLAGS_IS_GENERATOR, Flags) =:= false,
               element(?FNFLAGS_IS_ASYNC, Flags) =:= false, ?IS_HANDLE(Proto) ->
            new_direct_apply(St, Cells, Ctor, Kind, Proto, Args);
        {?SOBJECT_TAG, Kind, _, _, _, _} ->
            ?COUNTED(St, St1, arc_rt_construct_ffi:new(St1, Ctor, Kind, Args, Ctor));
        _ -> {miss, St}
    end;
new_direct(St, _, _) -> {miss, St}.

new_direct_apply(St, Cells, Ctor, ?COMPILEDFN(Code, Home, _, _, DirectEntry), Proto,
                 Args)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    NewCell = {?RECEIVER_HELD, {?SOME, Proto}},
    NewThis = element(?AGENT_NEXT_ID, St),
    St2 = ?ALLOC_CELL(St, Cells, NewThis, NewCell),
    {V, St3} = case DirectEntry of
        {?SOME, ?DIRECT_ENTRY(DirectCode, Arity, true)} when length(Args) =:= Arity ->
            apply_this(DirectCode, St2, NewThis, Args);
        {?SOME, ?DIRECT_ENTRY(DirectCode, Arity, false)} when length(Args) =:= Arity ->
            erlang:apply(DirectCode, [St2 | Args]);
        _ -> Code(St2, ?FRAME(NewThis, Ctor, home_or_undefined(Home), Ctor), Args)
    end,
    case V of
        _ when ?IS_HANDLE(V) -> {V, St3};
        _ -> {NewThis, St3}
    end.

%% prepares once for natives that call back per element; none means take the frame path
prepare_compiled_call(St, F, ?COMPILEDFN(Code, Home, Flags, _, DirectEntry), This)
  when ?IS_PLAIN_FN(Flags) ->
    ThisR = case element(?FNFLAGS_IS_ARROW, Flags)
                 orelse element(?FNFLAGS_IS_STRICT, Flags) of
        true -> This;
        false when This =:= undefined; This =:= null ->
            element(?REALM_GLOBAL_OBJECT, element(?AGENT_REALM, St));
        false when ?IS_HANDLE(This) -> This;
        false -> prim
    end,
    case ThisR of
        prim -> ?NONE;
        _ ->
            Frame = ?FRAME(ThisR, F, home_or_undefined(Home), undefined),
            General = fun(S, Args) -> Code(S, Frame, Args) end,
            {?SOME, prepared_direct_entry(DirectEntry, ThisR, General)}
    end;
prepare_compiled_call(_, _, _, _) -> ?NONE.

prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 0, true)}, T, _) ->
    fun(S, _) -> DirectCode(S, T) end;
prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 1, true)}, T, _) ->
    fun(S, [A | _]) -> DirectCode(S, T, A);
       (S, []) -> DirectCode(S, T, undefined)
    end;
prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 2, true)}, T, General) ->
    fun(S, [A, B | _]) -> DirectCode(S, T, A, B);
       (S, Args) -> General(S, Args)
    end;
prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 3, true)}, T, General) ->
    fun(S, [A, B, C | _]) -> DirectCode(S, T, A, B, C);
       (S, Args) -> General(S, Args)
    end;
prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 0, false)}, _, _) ->
    fun(S, _) -> DirectCode(S) end;
prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 1, false)}, _, _) ->
    fun(S, [A | _]) -> DirectCode(S, A);
       (S, []) -> DirectCode(S, undefined)
    end;
prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 2, false)}, _, General) ->
    fun(S, [A, B | _]) -> DirectCode(S, A, B);
       (S, Args) -> General(S, Args)
    end;
prepared_direct_entry({?SOME, ?DIRECT_ENTRY(DirectCode, 3, false)}, _, General) ->
    fun(S, [A, B, C | _]) -> DirectCode(S, A, B, C);
       (S, Args) -> General(S, Args)
    end;
prepared_direct_entry(_, _, General) -> General.
