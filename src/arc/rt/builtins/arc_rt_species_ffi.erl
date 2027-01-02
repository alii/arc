%% Whether a class still says of itself what the engine wrote there
-module(arc_rt_species_ffi).
-export([makes/2, species_intact/2, species_inherited/2, own_class/3]).

-include("../arc_rt_layout.hrl").

%% the prototype's constructor is the class
makes(St, Pair) -> makes_in(element(?AGENT_CELLS, St), Pair).

makes_in(Cells, {?BUILTINPAIR_TAG, {?HANDLE_TAG, P}, {?HANDLE_TAG, C}}) ->
    case arc_rt_arena_ffi:get(P, Cells) of
        {?SOBJECT_TAG, _, _, #{?KEY_ID(?CONSTRUCTOR_KEY) := {_, Prop}}, _, _, _}
          when element(1, Prop) =:= ?DATAPROPERTY_TAG,
               element(2, element(?DATAPROPERTY_VALUE, Prop)) =:= C -> true;
        _ -> false
    end.

%% and the species of the class is itself, without running the program's code
species_intact(St, {?BUILTINPAIR_TAG, _, {?HANDLE_TAG, C}} = Pair) ->
    Cells = element(?AGENT_CELLS, St),
    makes_in(Cells, Pair)
        andalso species_of(Cells, C) =:= itself.

%% the same for a class that has its species from the one it extends
species_inherited(St, {?BUILTINPAIR_TAG, _, {?HANDLE_TAG, C}} = Pair) ->
    Cells = element(?AGENT_CELLS, St),
    makes_in(Cells, Pair)
        andalso species_of(Cells, C) =:= none
        andalso case element(?SOBJECT_PROTO, arc_rt_arena_ffi:get(C, Cells)) of
            {?SOME, {?HANDLE_TAG, Parent}} -> species_of(Cells, Parent) =:= itself;
            _ -> false
        end.

%% an object is one of the class and has no constructor of its own
own_class(Cells, Id, {?BUILTINPAIR_TAG, Proto, _}) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, _, {?SOME, Proto}, Props, _, _, _} ->
            not is_map_key(?KEY_ID(?CONSTRUCTOR_KEY), Props);
        _ -> false
    end.

%% itself, none when the class doesn't say, or other
species_of(Cells, C) ->
    case arc_rt_arena_ffi:get(C, Cells) of
        {?SOBJECT_TAG, _, _, _, Syms, _, _} ->
            case lists:keyfind(?SYMBOL_SPECIES, 1, Syms) of
                {_, Prop} when element(1, Prop) =:= ?ACCESSORPROPERTY_TAG ->
                    case returns_this(Cells, element(?ACCESSORPROPERTY_GET, Prop)) of
                        true -> itself;
                        false -> other
                    end;
                false -> none;
                _ -> other
            end;
        _ -> other
    end.

returns_this(Cells, {?SOME, {?HANDLE_TAG, Id}}) ->
    Cell = arc_rt_arena_ffi:get(Id, Cells),
    ?NATIVE_TOKEN(Cell) =:= ?TOKEN_RETURN_THIS;
returns_this(_, _) -> false.
