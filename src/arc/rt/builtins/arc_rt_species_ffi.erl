%% Whether a class still says of itself what the engine wrote there
-module(arc_rt_species_ffi).
-export([makes/2, species_intact/2]).

-include("../arc_rt_layout.hrl").

%% the prototype's constructor is the class
makes(St, Pair) -> makes_in(element(?AGENT_CELLS, St), Pair).

makes_in(Cells, {?BUILTINPAIR_TAG, P, C}) when ?IS_HANDLE(C), ?IS_HANDLE(P) ->
    case arc_rt_arena_ffi:get(P, Cells) of
        {?SOBJECT_TAG, _, _, #{?KEY_ID(?CONSTRUCTOR_KEY) := {_, C, _}}, _, _} when ?IS_HANDLE(C) ->
            true;
        _ -> false
    end.

%% and the species of the class is itself, without running the program's code
species_intact(St, {?BUILTINPAIR_TAG, _, C} = Pair) when ?IS_HANDLE(C) ->
    Cells = element(?AGENT_CELLS, St),
    makes_in(Cells, Pair)
        andalso case arc_rt_arena_ffi:get(C, Cells) of
            {?SOBJECT_TAG, _, _, #{?KEY_ID(?SYMBOL_SPECIES) := {_, Prop}}, _, _} ->
                returns_this(Cells, element(?ACCESSORPROPERTY_GET, Prop));
            _ -> false
        end.

returns_this(Cells, {?SOME, Id}) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    ?NATIVE_TOKEN(Cell) =:= ?TOKEN_RETURN_THIS;
returns_this(_, _) -> false.
