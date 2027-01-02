%% §7.1.1 toprimitive of an object. What the builtin methods give for the objects
%% they are meant for is worked out here, without a call of them
-module(arc_rt_to_primitive_ffi).
-export([object/3, ordinary/3, joined/2, date_number/2, on_dates/4, method/3]).

-include("arc_rt_layout.hrl").
-include("arc_rt_arena.hrl").

-compile({inline, [token/2, kind/2]}).

-define(GENERAL, 'arc@rt@val').
-define(PLAIN_ARRAY, arc_rt_plain_array_ffi).

object(St, V, Hint) ->
    case arc_rt_obj_ffi:get_symbol_data(St, V, ?SYMBOL_TO_PRIMITIVE) of
        undefined -> ordinary(St, V, Hint);
        miss -> ?GENERAL:object_to_primitive(St, V, Hint);
        null -> ordinary(St, V, Hint);
        Exotic ->
            case token(St, Exotic) of
                ?TOKEN_DATE_TO_PRIMITIVE when Hint =:= hint_default ->
                    ordinary(St, V, hint_string);
                ?TOKEN_DATE_TO_PRIMITIVE -> ordinary(St, V, Hint);
                _ -> ?GENERAL:exotic_to_primitive(St, V, Exotic, Hint)
            end
    end.

%% §7.1.1.1
ordinary(St, V, hint_string) -> by_methods(St, V, ?TO_STRING_KEY, [?VALUE_OF_KEY]);
ordinary(St, V, _) -> by_methods(St, V, ?VALUE_OF_KEY, [?TO_STRING_KEY]).

by_methods(St, V, Name, Others) ->
    case arc_rt_obj_ffi:get_named_data(St, V, Name) of
        miss -> ?GENERAL:primitive_by_methods(St, V, [Name | Others]);
        Method ->
            case token(St, Method) of
                ?TOKEN_OBJECT_VALUE_OF when Others =/= [] -> by_methods(St, V, hd(Others), []);
                none -> ?GENERAL:primitive_by_method(St, V, Method, Others);
                ?TOKEN_ARRAY_TO_STRING ->
                    case joined(St, V) of
                        {done, Text, St1} -> {Text, St1};
                        miss -> ?GENERAL:primitive_by_method(St, V, Method, Others)
                    end;
                Token ->
                    case method(St, V, Token) of
                        miss -> ?GENERAL:primitive_by_method(St, V, Method, Others);
                        Prim -> {Prim, St}
                    end
            end
    end.

%% §23.1.3.36 with the builtin join, of an array whose elements run no code
joined(St, V) ->
    case arc_rt_obj_ffi:get_named_data(St, V, ?JOIN_KEY) of
        miss -> miss;
        Join ->
            case token(St, Join) of
                ?TOKEN_ARRAY_JOIN -> ?PLAIN_ARRAY:call(array_prototype_join, St, V, []);
                _ -> miss
            end
    end.

%% what Op gives for a date and another or a primitive, or miss. Only for ops that
%% turn both into numbers
on_dates(St, Op, X, Y) ->
    case (Op =:= sub orelse Op =:= less orelse Op =:= greater orelse Op =:= less_eq
          orelse Op =:= greater_eq orelse Op =:= 'div')
         andalso operand(St, X) of
        false -> miss;
        miss -> miss;
        A ->
            case operand(St, Y) of
                miss -> miss;
                B -> arc_rt_ops_ffi:binop(Op, A, B)
            end
    end.

operand(St, V) when ?IS_HANDLE(V) -> date_number(St, V);
operand(_, V) -> V.

%% the number that arithmetic takes a date for, or miss
date_number(St, V) ->
    case kind(St, V) of
        {?DATEOBJ_TAG, _} ->
            case arc_rt_obj_ffi:get_symbol_data(St, V, ?SYMBOL_TO_PRIMITIVE) of
                Exotic when ?IS_HANDLE(Exotic) ->
                    case token(St, Exotic) of
                        ?TOKEN_DATE_TO_PRIMITIVE ->
                            case arc_rt_obj_ffi:get_named_data(St, V, ?VALUE_OF_KEY) of
                                miss -> miss;
                                ValueOf -> method(St, V, token(St, ValueOf))
                            end;
                        _ -> miss
                    end;
                _ -> miss
            end;
        _ -> miss
    end.

%% what the builtin method that Token stands for gives for V, or miss if it throws
%% or runs code for that, or isn't one of these
method(St, V, Token)
  when Token =:= ?TOKEN_DATE_VALUE_OF; Token =:= ?TOKEN_DATE_GET_TIME ->
    case kind(St, V) of
        {?DATEOBJ_TAG, Time} -> Time;
        _ -> miss
    end;
method(St, V, ?TOKEN_DATE_TO_STRING) ->
    case kind(St, V) of
        {?DATEOBJ_TAG, Time} -> 'arc@rt@builtins@date':usual_text(St, arc_rt_date_set_ffi:time(Time));
        _ -> miss
    end;
method(St, V, ?TOKEN_OBJECT_TO_STRING) -> tagged(St, V);
method(St, V, ?TOKEN_ERROR_TO_STRING) when ?IS_HANDLE(V) ->
    case text_or(<<"Error">>, arc_rt_obj_ffi:get_named_data(St, V, ?NAME_KEY)) of
        miss -> miss;
        Name ->
            case text_or(<<>>, arc_rt_obj_ffi:get_named_data(St, V, ?MESSAGE_KEY)) of
                miss -> miss;
                <<>> -> arc_rt_val_ffi:mk_string(Name);
                Message when Name =:= <<>> -> arc_rt_val_ffi:mk_string(Message);
                Message ->
                    arc_rt_val_ffi:mk_built_string(<<Name/binary, ": ", Message/binary>>)
            end
    end;
method(_, _, _) -> miss.

%% §20.1.3.6
tagged(_, undefined) -> <<"[object Undefined]">>;
tagged(_, null) -> <<"[object Null]">>;
tagged(St, V) when ?IS_HANDLE(V) ->
    case is_typed_array(St, V) orelse arc_rt_obj_ffi:get_symbol_data(St, V, ?SYMBOL_TO_STRING_TAG) of
        true -> tagged_by_getter(St, V);
        miss -> tagged_by_getter(St, V);
        Tag when ?IS_STR(Tag) -> in_brackets(Tag);
        _ -> tagged_by_kind(St, V)
    end;
tagged(St, V) ->
    Which = if
        ?IS_STR(V) -> ?REALM_STRING;
        ?IS_JS_NUMBER(V) -> ?REALM_NUMBER;
        is_boolean(V) -> ?REALM_BOOLEAN;
        true -> none
    end,
    case Which =/= none andalso element(Which, element(?AGENT_REALM, St)) of
        false -> miss;
        Pair ->
            Proto = element(?BUILTINPAIR_PROTOTYPE, Pair),
            case arc_rt_obj_ffi:get_symbol_data(St, Proto, ?SYMBOL_TO_STRING_TAG) of
                undefined when Which =:= ?REALM_STRING -> <<"[object String]">>;
                undefined when Which =:= ?REALM_NUMBER -> <<"[object Number]">>;
                undefined -> <<"[object Boolean]">>;
                _ -> miss
            end
    end.

tagged_by_kind(St, V) ->
    case arena_get(V, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> <<"[object Object]">>;
        {?SARRAY_TAG, _, _} -> <<"[object Array]">>;
        {?SOBJECT_TAG, Kind, _, _, _, _} when ?IS_PLAIN_KIND(Kind) -> <<"[object Object]">>;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, _} -> <<"[object Array]">>;
        Cell when element(1, Cell) =:= ?SCLOSURE_TAG -> <<"[object Function]">>;
        Cell when element(1, Cell) =:= ?SARGUMENTS_TAG -> <<"[object Arguments]">>;
        _ -> in_brackets('arc@rt@builtins@object':builtin_tag(St, V))
    end.

is_typed_array(St, V) ->
    element(1, arena_get(V, element(?AGENT_CELLS, St))) =:= ?STYPEDARRAY_TAG.

%% §23.2.3.38 the getter that typed arrays have
tagged_by_getter(St, V) ->
    case arc_rt_accessors_ffi:find(St, V, ?SYMBOL_TO_STRING_TAG) of
        {accessor, {?SOME, Getter}, _} ->
            case token(St, Getter) of
                {typed_array_n, typed_array_get_to_string_tag} ->
                    case 'arc@rt@builtins@typed_array':get_to_string_tag(St, V) of
                        {undefined, _} -> tagged_by_kind(St, V);
                        {Name, _} -> in_brackets(Name)
                    end;
                _ -> miss
            end;
        _ -> miss
    end.

%% a string is a bare binary when all of it is ascii
in_brackets(Tag) when is_binary(Tag), byte_size(Tag) < 50 -> <<"[object ", Tag/binary, "]">>;
in_brackets(Tag) ->
    Text = arc_rt_js_string_ffi:text(Tag),
    arc_rt_val_ffi:mk_built_string(<<"[object ", Text/binary, "]">>).

text_or(Default, undefined) -> Default;
text_or(_, V) when ?IS_STR(V) -> arc_rt_js_string_ffi:text(V);
text_or(_, _) -> miss.

%% what an object is, and none for a primitive
kind(St, Id) when ?IS_HANDLE(Id) ->
    case arena_get(Id, element(?AGENT_CELLS, St)) of
        Cell when ?IS_SHAPED(Cell) -> ?ORDINARY;
        {?SOBJECT_TAG, Kind, _, _, _, _} -> Kind;
        {?SARRAY_TAG, Items, _} -> {?ARRAYOBJ_TAG, ?ITEM_COUNT(Items)};
        _ -> none
    end;
kind(_, _) -> none.

%% which builtin V is, or none
token(St, V) when ?IS_HANDLE(V) ->
    Cell = arena_get(V, element(?AGENT_CELLS, St)),
    ?NATIVE_TOKEN(Cell);
token(_, _) -> none.
