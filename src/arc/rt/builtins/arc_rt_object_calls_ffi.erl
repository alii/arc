%% What functions of Object and Reflect give for objects that answer by themselves, while
%% none of the program's code could run on the way and nothing could be thrown
-module(arc_rt_object_calls_ffi).
-export([object/3, of_this/4, reflect/3]).

-include("../arc_rt_layout.hrl").

-compile({inline, [asks_nobody/2, asks_nobody/1]}).

-define(OBJ, 'arc@rt@obj').

%% All three say {done, value, agent}, or miss, which leaves the call to the function
%% itself. What was done to the agent until then is forgotten
object(object_is, St, [A, B | _]) -> {done, 'arc@rt@val':same_value(A, B), St};
object(object_create, St, [Proto | More]) -> created(St, Proto, More);
object(Which, St, [Of | More] = Args) when ?IS_HANDLE(Of) ->
    case Which of
        object_keys -> made(arc_rt_copying_ffi:keys(St, Of));
        object_values -> made(arc_rt_copying_ffi:values(St, Of));
        object_entries -> made(arc_rt_copying_ffi:entries(St, Of));
        object_get_own_property_names -> made(arc_rt_own_keys_ffi:own(St, Of, names));
        object_get_own_property_symbols -> made(arc_rt_own_keys_ffi:own(St, Of, symbols));
        object_from_entries -> made(arc_rt_copying_ffi:from_entries(St, Of));
        object_assign -> assigned(St, Of, More);
        object_define_property -> arc_rt_descriptor_ffi:define_named(St, Args);
        object_get_own_property_descriptor -> arc_rt_descriptor_ffi:describe_named(St, Args);
        object_define_properties when More =/= [] ->
            arc_rt_descriptor_ffi:define_all(St, Of, hd(More));
        object_get_own_property_descriptors ->
            case asks_nobody(St, Of) of
                true -> arc_rt_descriptor_ffi:describe_all(St, Of);
                false -> miss
            end;
        _ when Which =:= object_freeze; Which =:= object_seal;
               Which =:= object_prevent_extensions; Which =:= object_is_frozen;
               Which =:= object_is_sealed; Which =:= object_is_extensible;
               Which =:= object_get_prototype_of; Which =:= object_set_prototype_of ->
            Cell = arc_rt_arena_ffi:get(Of, element(?AGENT_CELLS, St)),
            case asks_nobody(Cell) of
                true -> by_itself(Which, St, Of, Cell, More);
                false -> miss
            end;
        _ -> miss
    end;
object(_, _, _) -> miss.

by_itself(object_freeze, St, Of, Cell, _) -> locked(St, Of, Cell, ?FROZEN);
by_itself(object_seal, St, Of, Cell, _) -> locked(St, Of, Cell, ?SEALED);
by_itself(object_prevent_extensions, St, Of, Cell, _) -> locked(St, Of, Cell, false);
by_itself(object_is_frozen, St, Of, _, _) -> is_locked(St, Of, ?FROZEN);
by_itself(object_is_sealed, St, Of, _, _) -> is_locked(St, Of, ?SEALED);
by_itself(object_is_extensible, St, Of, _, _) -> {done, ?OBJ:ordinary_is_extensible(St, Of), St};
by_itself(object_get_prototype_of, St, _, Cell, _) -> prototype(St, Cell);
by_itself(object_set_prototype_of, St, Of, _, [Proto | _]) ->
    case with_prototype(St, Of, Proto) of
        {{ok, _}, St1} -> {done, Of, St1};
        _ -> miss
    end;
by_itself(_, _, _, _, _) -> miss.

reflect(reflect_define_property, St, [Of | _] = Args) when ?IS_HANDLE(Of) ->
    case arc_rt_descriptor_ffi:define_named(St, Args) of
        {done, _, St1} -> {done, true, St1};
        miss -> miss
    end;
reflect(reflect_get_own_property_descriptor, St, [Of | _] = Args) when ?IS_HANDLE(Of) ->
    arc_rt_descriptor_ffi:describe_named(St, Args);
reflect(Which, St, [Of | More]) when ?IS_HANDLE(Of), Which =/= reflect_construct ->
    Cell = arc_rt_arena_ffi:get(Of, element(?AGENT_CELLS, St)),
    case asks_nobody(Cell) of
        true -> reflect_itself(Which, St, Of, Cell, More);
        false -> miss
    end;
reflect(_, _, _) -> miss.

reflect_itself(reflect_own_keys, St, Of, _, _) ->
    case arc_rt_own_keys_ffi:own(St, Of, both) of
        not_plain ->
            {Keys, St1} = ?OBJ:own_keys(St, Of),
            Items = arc_tree_array_ffi:from_list([?OBJ:object_key_value(K) || K <- Keys]),
            made(arc_rt_copying_ffi:array_of(St1, Items));
        Made -> made(Made)
    end;
reflect_itself(reflect_delete_property, St, Of, _, [Name | _]) ->
    case arc_rt_val_ffi:property_key_of(Name) of
        miss -> miss;
        K ->
            {Gone, St1} = ?OBJ:delete_prop(St, Of, K),
            {done, Gone, St1}
    end;
reflect_itself(reflect_get_prototype_of, St, _, Cell, _) -> prototype(St, Cell);
reflect_itself(reflect_set_prototype_of, St, Of, _, [Proto | _]) ->
    case with_prototype(St, Of, Proto) of
        {{Ok, _}, St1} -> {done, Ok =:= ok, St1};
        miss -> miss
    end;
reflect_itself(reflect_is_extensible, St, Of, _, _) ->
    {done, ?OBJ:ordinary_is_extensible(St, Of), St};
reflect_itself(reflect_prevent_extensions, St, Of, _, _) ->
    {Done, St1} = ?OBJ:prevent_extensions(St, Of),
    {done, Done, St1};
reflect_itself(reflect_set, St, Of, _, [Name, V | More]) ->
    Receiver = case More of
        [] -> Of;
        [R | _] -> R
    end,
    case arc_rt_val_ffi:property_key_of(Name) of
        miss -> miss;
        K ->
            case arc_rt_proxy_ffi:sets_through(St, Of, K, V, Receiver) of
                miss -> miss;
                St1 -> {done, true, St1}
            end
    end;
reflect_itself(_, _, _, _, _) -> miss.

%% methods that are called on the object
of_this(object_prototype_is_prototype_of, St, This, [V | _]) when ?IS_HANDLE(This), ?IS_HANDLE(V) ->
    Cells = element(?AGENT_CELLS, St),
    case is_above(Cells, This, arc_rt_arena_ffi:get(V, Cells)) of
        miss -> miss;
        Is -> {done, Is, St}
    end;
of_this(object_prototype_property_is_enumerable, St, This, [Name | _]) when ?IS_HANDLE(This) ->
    case asks_nobody(St, This)
         andalso arc_rt_val_ffi:property_key_of(Name) of
        {_, _} = K -> is_enumerable(St, This, K);
        {_, _, _} = K -> is_enumerable(St, This, K);
        _ -> miss
    end;
of_this(_, _, _, _) -> miss.

is_enumerable(St, This, K) ->
    case ?OBJ:get_own_property(St, This, K) of
        {?NONE, St1} -> {done, false, St1};
        {{?SOME, Property}, St1} -> {done, 'arc@rt@types':prop_enumerable(Property), St1}
    end.

is_above(Cells, Id, Cell) ->
    case asks_nobody(Cell) andalso ?PROTO_OF(Cell) of
        false -> miss;
        ?NONE -> false;
        {?SOME, Id} -> true;
        {?SOME, Next} -> is_above(Cells, Id, arc_rt_arena_ffi:get(Next, Cells))
    end.

%% no traps answer for the object, no module's bindings are behind it, and it is not one
%% that throws at every change
asks_nobody(St, Id) -> asks_nobody(arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St))).

asks_nobody({?SOBJECT_TAG, Kind, _, _, _, _}) when not is_atom(Kind) ->
    element(1, Kind) =/= ?PROXYOBJ_TAG andalso element(1, Kind) =/= ?MODULENS_TAG;
asks_nobody(Cell) -> not ?IS_SHAPED(Cell) orelse ?SHAPE_ID(Cell) =/= ?OPAQUE_SHAPE.

made({made, Id, St}) -> {done, Id, St};
made(not_plain) -> miss.

created(St, Proto, More) when More =:= []; hd(More) =:= undefined ->
    case Proto of
        null -> new(St, ?NONE);
        _ when ?IS_HANDLE(Proto) -> new(St, {?SOME, Proto});
        _ -> miss
    end;
created(St, Proto, [Given | _]) ->
    case created(St, Proto, []) of
        {done, Id, St1} -> arc_rt_descriptor_ffi:define_all(St1, Id, Given);
        miss -> miss
    end.

new(St, Proto) ->
    {Id, St1} = ?OBJ:new_object(St, Proto),
    {done, Id, St1}.

%% §20.1.2.1. What has no properties of its own gives none
assigned(St, To, [From | More]) when ?IS_HANDLE(From) ->
    case arc_rt_copying_ffi:assign(St, To, From) of
        {copied, St1} -> assigned(St1, To, More);
        copy_miss -> miss
    end;
assigned(St, To, [From | More]) when is_atom(From) -> assigned(St, To, More);
assigned(St, To, []) -> {done, To, St};
assigned(_, _, _) -> miss.

%% a shape knows the one that its objects go to when they are locked
locked(St, Of, Cell, Level) when ?IS_SHAPED(Cell) ->
    case ?HELD_SHAPE(Cell) of
        {Sid, _} ->
            case ?SHAPED_NEXT(?STORED(?STORE_SHAPES, St), Sid, Level) of
                miss -> locked_slowly(St, Of, Level);
                To -> {done, Of, arc_rt_store_ffi:cell_set(St, Of, setelement(1, Cell, To))}
            end;
        {_, _, Is, _} when Is =:= Level; Is =:= ?FROZEN -> {done, Of, St};
        _ -> locked_slowly(St, Of, Level)
    end;
%% and the elements of an array have no attributes of their own
locked(St, Of, Cell, Level) when element(1, Cell) =:= ?SARRAY_TAG ->
    Opened = setelement(?SOBJECT_EXTENSIBLE, arc_rt_store_ffi:cell_get(St, Of), Level),
    {done, Of, arc_rt_store_ffi:cell_set(St, Of, Opened)};
locked(St, Of, _, Level) -> locked_slowly(St, Of, Level).

locked_slowly(St, Of, false) ->
    case ?OBJ:prevent_extensions(St, Of) of
        {true, St1} -> {done, Of, St1};
        _ -> miss
    end;
locked_slowly(St, Of, Level) ->
    case ?OBJ:lock_at_once(St, Of, Level) of
        {?SOME, St1} -> {done, Of, St1};
        ?NONE -> miss
    end.

is_locked(St, Of, Level) ->
    case ?OBJ:ordinary_is_extensible(St, Of) of
        true -> {done, false, St};
        false ->
            case ?OBJ:locked_at_once(St, Of, Level) of
                {?SOME, {Is, St1}} -> {done, Is, St1};
                ?NONE -> miss
            end
    end.

prototype(St, Cell) ->
    case ?PROTO_OF(Cell) of
        {?SOME, Proto} -> {done, Proto, St};
        ?NONE -> {done, null, St}
    end.

with_prototype(St, Of, null) -> ?OBJ:set_prototype_of(St, Of, ?NONE);
with_prototype(St, Of, Proto) when ?IS_HANDLE(Proto) ->
    ?OBJ:set_prototype_of(St, Of, {?SOME, Proto});
with_prototype(_, _, _) -> miss.
