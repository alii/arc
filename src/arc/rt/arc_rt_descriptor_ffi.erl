%% What a property descriptor says, and properties defined by one and described in one,
%% while none of the program's code could run on the way and nothing could be thrown
-module(arc_rt_descriptor_ffi).
-export([read/2, define/4, describe/2, define_named/2, describe_named/2, define_all/3,
         describe_all/2]).

-include("arc_rt_layout.hrl").

-compile({inline, [read_field/3, boolean/1, flag/3, value/2, accessor/2]}).

-define(TRUE, {?SOME, true}).
-define(FALSE, {?SOME, false}).
%% how 'arc@rt@obj':literal_shape files the shape of what describes a property
-define(OF_DATA, <<255, "value", 255, "writable", 255, "enumerable", 255, "configurable">>).
-define(OF_ACCESSOR, <<255, "get", 255, "set", 255, "enumerable", 255, "configurable">>).

%% §6.2.6.5
read(St, Given) ->
    case said(St, Given) of
        miss -> 'arc@rt@obj':to_property_descriptor_general(St, Given);
        Desc -> {Desc, St}
    end.

%% §10.1.6
define(St, Id, K, Desc) ->
    case defined(St, Id, K, Desc) of
        miss -> 'arc@rt@obj':define_own_prop_general(St, Id, K, Desc);
        St1 -> {true, St1}
    end.

%% §6.2.6.4 of a property
describe(St, Property) ->
    Described = case Property of
        {?DATAPROPERTY_TAG, V, W, E, C, _} -> described_as(St, ?OF_DATA, V, W, E, C);
        {?ACCESSORPROPERTY_TAG, G, S, E, C, _} ->
            described_as(St, ?OF_ACCESSOR, value(G, undefined), value(S, undefined), E, C)
    end,
    case Described of
        {done, Id, St1} -> {Id, St1};
        miss -> 'arc@rt@obj':describe_property_general(St, Property)
    end.

%% §20.1.2.4 and §20.1.2.8 with the object and what else was given. They say {done, value,
%% agent}, or miss, which leaves the call to the function itself
define_named(St, [Id, Name, Given | _]) ->
    case arc_rt_val_ffi:property_key_of(Name) of
        {_, _, _} = K ->
            case said(St, Given) of
                miss -> miss;
                Desc ->
                    case defined(St, Id, K, Desc) of
                        miss -> miss;
                        St1 -> {done, Id, St1}
                    end
            end;
        _ -> miss
    end;
define_named(_, _) -> miss.

describe_named(St, [Id, Name | _]) ->
    case arc_rt_val_ffi:property_key_of(Name) of
        {_, _, _} = K -> described(St, Id, K);
        _ -> miss
    end;
describe_named(_, _) -> miss.

%% §20.1.2.3, when what Given describes is all there to read. The names of an object with a
%% shape have shapes already, so the object that gets them keeps one too
define_all(St, Id, Given) when ?IS_HANDLE(Given) ->
    Cell = arc_rt_arena_ffi:get(Given, element(?AGENT_CELLS, St)),
    case all_said(arc_rt_copying_ffi:all_pairs(St, Cell), St) of
        miss -> miss;
        Said -> define_each(Said, St, Id, ?IS_SHAPED(Cell))
    end;
define_all(_, _, _) -> miss.

all_said([{K, Given} | Pairs], St) when element(1, K) =/= ?KEY_INDEX ->
    case said(St, Given) of
        miss -> miss;
        Desc ->
            case all_said(Pairs, St) of
                miss -> miss;
                Said -> [{K, Desc} | Said]
            end
    end;
all_said([], _) -> [];
all_said(_, _) -> miss.

define_each([], St, Id, _) -> {done, Id, St};
define_each([{K, Desc} | Said], St, Id, AreShaped) ->
    Cell = arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)),
    Defined = case Desc of
        {_, Value, ?NONE, ?NONE, ?TRUE, ?TRUE, ?TRUE}
          when AreShaped, ?IS_SHAPED(Cell), ?CAN_GROW(Cell) ->
            {true, St1} = arc_rt_obj_ffi:create_data_prop(St, Id, K, value(Value, undefined)),
            St1;
        _ -> defined(St, Id, K, Desc)
    end,
    case Defined of
        miss -> miss;
        St2 -> define_each(Said, St2, Id, AreShaped)
    end.

%% §20.1.2.9 of an object without traps. What has a shape has nothing but properties as an
%% assignment makes them, so the objects that describe them go in one of the same shape
describe_all(St, Id) ->
    Cell = arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)),
    Proto = object_proto(St),
    case ?IS_SHAPED(Cell) andalso ?CAN_GROW(Cell)
        andalso arc_rt_copying_ffi:same_but_proto(St, Proto, Cell) of
        Copy when is_tuple(Copy) ->
            case ?SHAPED_NEXT(?STORED(?STORE_SHAPES, St), 0, ?OF_DATA) of
                miss -> describe_each(St, Id);
                Shape ->
                    [Held, _ | Values] = tuple_to_list(Copy),
                    Cells = element(?AGENT_CELLS, St),
                    Next = element(?AGENT_NEXT_ID, St),
                    describe_slots(Values, St, Cells, Next, Shape, Proto, [Proto, Held])
            end;
        _ -> describe_each(St, Id)
    end.

describe_slots([V | Values], St, Cells, Id, Shape, Proto, Made) ->
    Cells1 = arc_rt_arena_ffi:set(Id, {Shape, Proto, V, true, true, true}, Cells),
    describe_slots(Values, St, Cells1, Id + 1, Shape, Proto, [Id | Made]);
describe_slots([], St, Cells, Id, _, _, Made) ->
    {done, Id, ?ALLOC_CELL(St, Cells, Id, list_to_tuple(lists:reverse(Made)))}.

describe_each(St, Id) ->
    {Keys, St1} = 'arc@rt@obj':own_keys(St, Id),
    case describe_keys(Keys, St1, Id) of
        miss -> miss;
        {Pairs, St2} ->
            case arc_rt_copying_ffi:of_pairs(St2, Pairs) of
                {made, Made, St3} -> {done, Made, St3};
                not_plain -> miss
            end
    end.

describe_keys([], St, _) -> {[], St};
describe_keys([K | Keys], St, Id) ->
    {{?SOME, Property}, Read} = 'arc@rt@obj':get_own_property(St, Id, K),
    case has_no_value_yet(Read, Property) of
        true -> miss;
        false ->
            {Described, St1} = describe(Read, Property),
            case describe_keys(Keys, St1, Id) of
                miss -> miss;
                {Pairs, St2} -> {[{K, Described} | Pairs], St2}
            end
    end.

%% a host's own code then has to give it one, see host.lazy_getter
has_no_value_yet(St, {?ACCESSORPROPERTY_TAG, {?SOME, Get}, _, _, _, _}) ->
    'arc@rt@obj':is_lazy_getter(St, Get);
has_no_value_yet(_, _) -> false.

object_proto(St) -> ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)).

said(St, Given) when ?IS_HANDLE(Given) ->
    Cells = element(?AGENT_CELLS, St),
    case arc_rt_arena_ffi:get(Given, Cells) of
        Cell when ?IS_SHAPED(Cell) ->
            case adds_nothing(?SHAPED_PROTO(Cell), Cells) of
                true -> said_by(St, Cell, ?OFFSETS(Cell));
                false -> miss
            end;
        _ -> miss
    end;
said(_, _) -> miss.

%% no name of a descriptor's fields is found in Proto
adds_nothing({?SOME, Id}, Cells) ->
    case arc_rt_arena_ffi:get(Id, Cells) of
        {?SOBJECT_TAG, Kind, ?NONE, Props, _, _}
          when ?IS_PLAIN_KIND(Kind),
               not is_map_key(?KEY_ID(?VALUE_KEY), Props),
               not is_map_key(?KEY_ID(?WRITABLE_KEY), Props),
               not is_map_key(?KEY_ID(?GET_KEY), Props),
               not is_map_key(?KEY_ID(?SET_KEY), Props),
               not is_map_key(?KEY_ID(?ENUMERABLE_KEY), Props),
               not is_map_key(?KEY_ID(?CONFIGURABLE_KEY), Props) ->
            true;
        _ -> false
    end;
adds_nothing(Proto, _) -> Proto =:= ?NONE.

said_by(St, Cell, Offs) ->
    Value = read_field(?VALUE_KEY, Cell, Offs),
    Writable = boolean(read_field(?WRITABLE_KEY, Cell, Offs)),
    Enumerable = boolean(read_field(?ENUMERABLE_KEY, Cell, Offs)),
    Configurable = boolean(read_field(?CONFIGURABLE_KEY, Cell, Offs)),
    case {read_field(?GET_KEY, Cell, Offs), read_field(?SET_KEY, Cell, Offs)} of
        {?NONE, ?NONE} ->
            {?PARSEDDESC_TAG, Value, ?NONE, ?NONE, Writable, Enumerable, Configurable};
        {Get, Set} when Value =:= ?NONE, Writable =:= ?NONE ->
            case may_access(St, Get) andalso may_access(St, Set) of
                true -> {?PARSEDDESC_TAG, ?NONE, Get, Set, ?NONE, Enumerable, Configurable};
                false -> miss
            end;
        _ -> miss
    end.

read_field(K, Cell, Offs) ->
    case Offs of
        #{?KEY_ID(K) := {SK, Off}} when ?SAME_TEXT(SK, K) -> {?SOME, ?SLOT_AT(Cell, Off)};
        _ -> ?NONE
    end.

boolean(?NONE) -> ?NONE;
boolean(?TRUE) -> ?TRUE;
boolean(?FALSE) -> ?FALSE;
boolean({?SOME, V}) -> {?SOME, arc_rt_val_ffi:to_boolean(V)}.

may_access(_, ?NONE) -> true;
may_access(_, {?SOME, undefined}) -> true;
may_access(St, {?SOME, F}) -> 'arc@rt@val':is_callable(St, F).

%% the agent once the object has the property
defined(St, Id, K, Desc)
  when element(1, K) =:= ?KEY_NAMED; element(1, K) =:= ?KEY_SYMBOL ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> defined_on_shaped(St, Id, Cell, K, Desc);
        {?SOBJECT_TAG, Kind, _, _, _, true} = Cell ->
            case ?NAMED_KEY_IS_PLAIN(Kind, K) of
                true -> entered(St, Id, Cell, K, Desc);
                false -> miss
            end;
        _ -> miss
    end;
defined(_, _, _, _) -> miss.

birth_plain(Birth, K) -> ?LAZY_KEY_IS_PLAIN(Birth, K).

%% a shape's properties are what an assignment makes, so an object that gets any
%% other leaves its shape. One that could be a dictionary does too, for each new
%% name of it would make a shape
defined_on_shaped(St, Id, Cell, K, Desc) ->
    case ?HELD_SHAPE(Cell) of
        {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
            case Desc of
                {_, Value, ?NONE, ?NONE, W, E, C} when W =/= ?FALSE, E =/= ?FALSE, C =/= ?FALSE ->
                    case Value of
                        {?SOME, V} -> put_cell(St, Id, ?SLOT_SET(Cell, Off, V));
                        ?NONE -> St
                    end;
                _ -> entered(St, Id, arc_rt_obj_ffi:as_dictionary(Cell), K, Desc)
            end;
        {_, _} ->
            case Desc of
                {_, Value, ?NONE, ?NONE, ?TRUE, ?TRUE, ?TRUE}
                  when ?SHAPED_PROTO(Cell)
                       =/= ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)) ->
                    {true, St1} = arc_rt_obj_ffi:create_data_prop(St, Id, K,
                                                                  value(Value, undefined)),
                    St1;
                _ -> entered(St, Id, arc_rt_obj_ffi:as_dictionary(Cell), K, Desc)
            end;
        _ -> miss
    end.

%% §10.1.6.3, where nothing forbids it. What the descriptor leaves out is as it was, or
%% as it is for a new property
entered(St, Id, Cell, K, Desc) ->
    Props = element(?SOBJECT_PROPS, Cell),
    case Props of
        #{?KEY_ID(K) := [V | Meta]} when ?IS_CONFIGURABLE(Meta) ->
            changed(St, Id, Cell, Props, K, Desc, V, Meta);
        #{?KEY_ID(K) := {T, V, Meta}} when ?IS_TEXT_OF(T, K), ?IS_CONFIGURABLE(Meta) ->
            changed(St, Id, Cell, Props, K, Desc, V, Meta);
        #{?KEY_ID(K) := {T, {?ACCESSORPROPERTY_TAG, G, S, E, true, Seq}}} when ?IS_TEXT_OF(T, K) ->
            case Desc of
                {_, ?NONE, ?NONE, ?NONE, ?NONE, _, _} -> miss;
                _ ->
                    Flags = case E of true -> ?ENUMERABLE bor ?CONFIGURABLE; false -> ?CONFIGURABLE end,
                    Entry = entry(K, Desc, undefined, G, S, Flags, Seq),
                    with_entry(St, Id, Cell, Props#{?KEY_ID(K) := Entry})
            end;
        #{?KEY_ID(K) := _} -> miss;
        _ ->
            Seq = element(?AGENT_PROP_SEQ, St),
            Entry = entry(K, Desc, undefined, ?NONE, ?NONE, 0, Seq),
            with_entry(?SET_AGENT(?AGENT_PROP_SEQ, St, Seq + 1), Id, Cell,
                       Props#{?KEY_ID(K) => Entry})
    end.

changed(St, Id, Cell, Props, K, Desc, V, Meta) ->
    Entry = entry(K, Desc, V, ?NONE, ?NONE, Meta, ?META_SEQ(Meta)),
    with_entry(St, Id, Cell, Props#{?KEY_ID(K) := Entry}).

with_entry(St, Id, Cell, Props) ->
    arc_rt_store_ffi:cell_set(St, Id, setelement(?SOBJECT_PROPS, Cell, Props)).

entry(K, {_, Value, ?NONE, ?NONE, W, E, C}, V, _, _, Flags, Seq) ->
    Meta = ?META(Seq, flag(W, Flags, ?WRITABLE) bor flag(E, Flags, ?ENUMERABLE)
                      bor flag(C, Flags, ?CONFIGURABLE)),
    ?DATA_ENTRY(?KEY_ID(K), ?KEY_TEXT(K), value(Value, V), Meta);
entry(K, {_, _, Get, Set, _, E, C}, _, G, S, Flags, Seq) ->
    {?KEY_TEXT(K), {?ACCESSORPROPERTY_TAG, accessor(Get, G), accessor(Set, S),
            flag(E, Flags, ?ENUMERABLE) =/= 0, flag(C, Flags, ?CONFIGURABLE) =/= 0, Seq}}.

value({?SOME, V}, _) -> V;
value(?NONE, V) -> V.

accessor(?NONE, Was) -> Was;
accessor({?SOME, undefined}, _) -> ?NONE;
accessor(Some, _) -> Some.

flag(?TRUE, _, Bit) -> Bit;
flag(?FALSE, _, _) -> 0;
flag(?NONE, Flags, Bit) -> Flags band Bit.

put_cell(St, Id, Cell) ->
    ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).

%% §20.1.2.8
described(St, Id, K) ->
    case arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) ->
            case ?HELD_SHAPE(Cell) of
                {_, #{?KEY_ID(K) := {SK, Off}}} when ?SAME_TEXT(SK, K) ->
                    described_as(St, ?OF_DATA, ?SLOT_AT(Cell, Off), true, true, true);
                {_, _} -> {done, undefined, St};
                _ -> miss
            end;
        {?SOBJECT_TAG, Kind, _, Props, _, true} ->
            case ?NAMED_KEY_IS_PLAIN(Kind, K) of
                true -> described_in(St, Props, K);
                false -> miss
            end;
        _ -> miss
    end.

described_in(St, Props, K) ->
    case Props of
        #{?KEY_ID(K) := [V | Meta]} -> described_data(St, V, Meta);
        #{?KEY_ID(K) := {T, V, Meta}} when ?IS_TEXT_OF(T, K) -> described_data(St, V, Meta);
        #{?KEY_ID(K) := {T, {?ACCESSORPROPERTY_TAG, G, S, E, C, _} = Property}} when ?IS_TEXT_OF(T, K) ->
            case has_no_value_yet(St, Property) of
                true -> miss;
                false ->
                    described_as(St, ?OF_ACCESSOR, value(G, undefined), value(S, undefined), E, C)
            end;
        #{?KEY_ID(K) := _} -> miss;
        _ -> {done, undefined, St}
    end.

described_data(St, V, Meta) ->
    described_as(St, ?OF_DATA, V, ?IS_WRITABLE(Meta), ?IS_ENUMERABLE(Meta),
                 ?IS_CONFIGURABLE(Meta)).

described_as(St, Step, A, B, C, D) ->
    Shapes = ?STORED(?STORE_SHAPES, St),
    case ?SHAPED_NEXT(Shapes, ?BEFORE_LITERALS_SHAPE, Step) of
        miss -> miss;
        Shape ->
            Proto = object_proto(St),
            Id = element(?AGENT_NEXT_ID, St),
            {done, Id, ?ALLOC_CELL(St, element(?AGENT_CELLS, St), Id, {Shape, Proto, A, B, C, D})}
    end.
