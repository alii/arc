%% A realm like the one that every agent starts with, in cells of its own. Names, tokens
%% and all else without a handle in it stay the same terms, which the vm has anyway
-module(arc_rt_copied_realm_ffi).
-export([copied/2]).

-include("arc_rt_layout.hrl").

%% the realm and St with it, from an agent that has only its first realm
copied(Start, St) ->
    From = element(?AGENT_CELLS, Start),
    Next = element(?AGENT_NEXT_ID, St),
    Past = element(?AGENT_NEXT_ID, Start),
    By = Next - ?FIRST_ID,
    Cells = cells(?FIRST_ID, Past, From, By, #{}),
    Arena = arc_rt_arena_ffi:add(Next, Cells, element(?AGENT_CELLS, St)),
    {moved(element(?AGENT_REALM, Start), By),
     setelement(?AGENT_CELLS, ?SET_AGENT(?AGENT_NEXT_ID, St, Past + By), Arena)}.

cells(Past, Past, _, _, _) -> [];
cells(Id, Past, From, By, Known) ->
    {Cell, Known1} = cell(arc_rt_arena_ffi:probe(Id, From), By, Known),
    [Cell | cells(Id + 1, Past, From, By, Known1)].

%% Most are functions, which have the same prototype and no properties yet. Those of
%% Temporal have the same prototypes in their tokens too
cell({?SOBJECT_TAG, Kind, Proto, Props, Els, Extensible}, By, Known) ->
    {Proto1, Known1} = known(Proto, By, Known),
    {Kind1, Known2} = case Kind of
        {?NATIVEFN_TAG, {_, Name}, _, _, _, {_, ?NONE}} when is_atom(Name) -> {Kind, Known1};
        {?NATIVEFN_TAG, {_, {_, Name, Protos}}, _, _, _, {_, ?NONE}}
          when is_atom(Name), is_tuple(Protos) ->
            {Moved, Known3} = known(Protos, By, Known1),
            {?NATIVEFN_TAG, {Group, {Of, _, _}}, Text, Length, Constructible, Birth} = Kind,
            {{?NATIVEFN_TAG, {Group, {Of, Name, Moved}}, Text, Length, Constructible, Birth},
             Known3};
        _ -> {moved(Kind, By), Known1}
    end,
    {{?SOBJECT_TAG, Kind1, Proto1, moved(Props, By), moved(Els, By), Extensible}, Known2};
cell(Cell, By, Known) -> {moved(Cell, By), Known}.

known(T, By, Known) ->
    case Known of
        #{T := Moved} -> {Moved, Known};
        _ -> Moved = moved(T, By), {Moved, Known#{T => Moved}}
    end.

%% a term with By added to each handle in it
moved(Id, By) when ?IS_HANDLE(Id) -> Id + By;
moved(T, By) when is_tuple(T) -> parts(T, tuple_size(T), By);
moved([H | Rest] = List, By) ->
    case {moved(H, By), moved(Rest, By)} of
        {H, Rest} -> List;
        {H1, Rest1} -> [H1 | Rest1]
    end;
%% the keys have none, and a map that only gets other values keeps them
moved(Map, By) when is_map(Map), map_size(Map) > 0 ->
    maps:fold(
        fun(K, V, M) ->
            case moved(V, By) of
                V -> M;
                V1 -> M#{K := V1}
            end
        end, Map, Map);
moved(Plain, _) -> Plain.

parts(T, 0, _) -> T;
parts(T, I, By) ->
    V = element(I, T),
    case moved(V, By) of
        V -> parts(T, I - 1, By);
        V1 -> parts(setelement(I, T, V1), I - 1, By)
    end.
