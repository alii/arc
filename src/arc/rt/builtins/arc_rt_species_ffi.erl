%% Whether a class still says of itself what the engine wrote there
-module(arc_rt_species_ffi).
-export([makes/2, species_intact/2, species_inherited/2, own_class/3]).

-include("../arc_rt_layout.hrl").

%% the prototype's constructor is the class
makes(St, Pair) -> makes_in(element(?AGENT_CELLS, St), Pair).

makes_in(Cells, {?BUILTINPAIR_TAG, P, C, _}) when ?IS_HANDLE(C), ?IS_HANDLE(P) ->
    case arc_rt_arena_ffi:get(P, Cells) of
        {?SOBJECT_TAG, _, _, #{?KEY_ID(?CONSTRUCTOR_KEY) := {_, C, _}}, _, _} when ?IS_HANDLE(C) ->
            true;
        _ -> false
    end.

%% and the species of the class is itself, without running the program's code
species_intact(St, {?BUILTINPAIR_TAG, _, C, _} = Pair) when ?IS_HANDLE(C) ->
    Cells = element(?AGENT_CELLS, St),
    makes_in(Cells, Pair)
        andalso species_of(Cells, C) =:= itself.

%% the same for a class that has its species from the one it extends
species_inherited(St, {?BUILTINPAIR_TAG, _, C, _} = Pair) ->
    Cells = element(?AGENT_CELLS, St),
    makes_in(Cells, Pair)
        andalso species_of(Cells, C) =:= none
        andalso case element(?SOBJECT_PROTO, arc_rt_arena_ffi:get(C, Cells)) of
            {?SOME, Parent} -> species_of(Cells, Parent) =:= itself;
            _ -> false
        end.

%% an object is one of the class and has no constructor of its own
own_class(Cells, Id, {?BUILTINPAIR_TAG, Proto, _, _}) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, _, {?SOME, Proto}, Props, _, _} ->
            not is_map_key(?KEY_ID(?CONSTRUCTOR_KEY), Props);
        {?STYPEDARRAY_TAG, _, _, _, _, Proto} -> true;
        {?SBUFFER_TAG, _, Proto} -> true;
        _ -> false
    end.

%% itself, none when the class doesn't say, or other
species_of(Cells, C) ->
    case arc_rt_arena_ffi:get(C, Cells) of
        {?SOBJECT_TAG, _, _, #{?KEY_ID(?SYMBOL_SPECIES) := {_, Prop}}, _, _}
          when element(1, Prop) =:= ?ACCESSORPROPERTY_TAG ->
            case returns_this(Cells, element(?ACCESSORPROPERTY_GET, Prop)) of
                true -> itself;
                false -> other
            end;
        {?SOBJECT_TAG, _, _, Props, _, _} when not is_map_key(?KEY_ID(?SYMBOL_SPECIES), Props) ->
            none;
        _ -> other
    end.

returns_this(Cells, {?SOME, Id}) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    ?NATIVE_TOKEN(Cell) =:= ?TOKEN_RETURN_THIS;
returns_this(_, _) -> false.
