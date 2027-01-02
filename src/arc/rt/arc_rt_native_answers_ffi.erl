%% What a call of a builtin comes to where there is a short way to it, for compiled code.
%% The interpreter asks the same modules in arc_interp_thread_calls_ffi, where it goes on
%% with the answer at once
-module(arc_rt_native_answers_ffi).
-export([call/4, answer/4]).

-include("arc_rt_layout.hrl").

-define(REALM_OPS, 'arc@rt@builtins@realm_ops').
-define(JSON_WRITE, 'arc@rt@builtins@json_write').
-define(CELL_AT(St, Id), (arc_rt_arena_ffi:get(Id, element(?AGENT_CELLS, St)))).
-define(UNLESS_MISS(St, Call), (case Call of miss -> miss; V -> {V, St} end)).
-define(PLAINLY(Call), (case Call of not_plain -> miss; Answer -> Answer end)).
-define(IF_DONE(Call), (case Call of {done, V, St1} -> {V, St1}; miss -> miss end)).

%% the value, and the agent after it
call(St, Token, This, Args) ->
    case answer(St, Token, This, Args) of
        miss -> 'arc@rt@builtins':dispatch_native(St, Token, This, Args);
        Answer -> Answer
    end.

%% the same, or miss for what isn't asked for often. It runs code of the program only
%% where there is no miss any more
answer(St, {Group, Which} = Token, This, Args) ->
    case Group of
        array_n -> of_array(St, Which, This, Args, Token);
        string_n -> of_string(St, Which, This, Args, Token);
        map_n -> of_keyed(St, Which, This, Args, Token);
        set_n -> of_keyed(St, Which, This, Args, Token);
        math_n -> ?UNLESS_MISS(St, arc_rt_math_ffi:math_kernel(Which, Args));
        object_n -> of_object(St, Which, This, Args);
        number_n -> of_number(St, Which, This, Args);
        global_n when Args =/= [] ->
            case Which of
                global_parse_int -> ?UNLESS_MISS(St, arc_rt_number_ffi:kernel(Which, This, Args));
                global_parse_float -> ?UNLESS_MISS(St, arc_rt_number_ffi:kernel(Which, This, Args));
                global_is_na_n -> ?UNLESS_MISS(St, arc_rt_number_ffi:kernel(Which, This, Args));
                global_is_finite -> ?UNLESS_MISS(St, arc_rt_number_ffi:kernel(Which, This, Args));
                _ -> miss
            end;
        reg_exp_n -> of_regexp(St, Which, This, Args);
        promise_n -> of_promise(St, Token, This, Args);
        typed_array_n -> of_typed_array(St, Which, This, Args, Token);
        array_buffer_n -> ?PLAINLY(arc_rt_typed_calls_ffi:method(St, Token, This, Args));
        data_view_n when is_tuple(Which) -> of_data_view(St, Which, This, Args);
        date_n -> of_date(St, Which, This, Args, Token);
        weak_n -> of_weak(St, Which, This, Args);
        json_n -> of_json(St, Which, Args);
        reflect_n -> ?IF_DONE(arc_rt_object_calls_ffi:reflect(Which, St, Args));
        function_n -> of_function(St, Which, This, Args);
        generator_n when Which =:= generator_next, ?IS_HANDLE(This) ->
            case ?CELL_AT(St, This) of
                {?SGENERATOR_TAG, _, _} -> 'arc@rt@async':gen_next(St, This, first(Args));
                _ -> miss
            end;
        iterator_n -> ?IF_DONE(arc_rt_iterators_ffi:next(St, This, Token));
        intl_n when Which =:= {intl_host_override, string_locale_compare} ->
            locale_compare(St, This, Args);
        big_int_n -> ?UNLESS_MISS(St, arc_rt_number_ffi:bigint_kernel(Which, This, Args));
        _ -> miss
    end;
answer(_, _, _, _) -> miss.

plain(St, Token, This, Args) ->
    case 'arc@rt@builtins':plain_answer(St, Token, This, Args) of
        {?SOME, V} -> {V, St};
        ?NONE -> miss
    end.

first([V | _]) -> V;
first([]) -> undefined.

locale_compare(St, This, [That]) when ?IS_STR(This), ?IS_STR(That) ->
    {'arc@rt@builtins@intl_collate':default_compare(arc_rt_js_string_ffi:text(This),
                                                    arc_rt_js_string_ffi:text(That)), St};
locale_compare(_, _, _) -> miss.

of_function(St, function_call, Fn, [This | Args]) ->
    called(St, Fn, This, Args);
of_function(St, function_apply, Fn, [This | More]) ->
    Listed = case More of
        [V | _] when ?IS_HANDLE(V) -> arc_rt_elements_ffi:arg_list(St, V);
        [V | _] when V =/= undefined, V =/= null -> ?NONE;
        _ -> {?SOME, []}
    end,
    case Listed of
        {?SOME, Args} -> called(St, Fn, This, Args);
        ?NONE -> miss
    end;
of_function(_, _, _, _) -> miss.

called(St, Fn, This, Args) ->
    ?COUNTED(St, St1, arc_rt_call_ic_ffi:call_by_kind(St1, Fn, This, Args)).

of_string(St, string_prototype_char_code_at, This, [I], _)
  when is_binary(This), is_integer(I), I >= 0, I < byte_size(This) ->
    <<_:I/binary, Code, _/binary>> = This,
    {Code, St};
of_string(St, string_prototype_symbol_iterator = Which, This, _, _) ->
    ?IF_DONE(arc_rt_iterators_ffi:made(St, Which, This));
of_string(St, string_prototype_split = Which, This, Args, _) when ?IS_STR(This) ->
    case arc_rt_string_ffi:split(This, Args) of
        miss -> of_regexp(St, Which, This, Args);
        Pieces -> ?REALM_OPS:new_array_of(St, Pieces)
    end;
of_string(St, Which, This, Args, _) when ?IS_STR(This) ->
    case arc_rt_string_ffi:method(Which, This, Args) of
        miss -> of_regexp(St, Which, This, Args);
        V when ?IS_LONG_STR(V) -> arc_rt_string_ffi:made({V, St}, Which);
        V -> {V, St}
    end;
of_string(St, Which, _, Args, _)
  when Which =:= string_constructor; Which =:= string_from_char_code;
       Which =:= string_from_code_point ->
    case arc_rt_string_ffi:function(Which, Args) of
        V when ?IS_LONG_STR(V) -> arc_rt_string_ffi:made({V, St}, Which);
        V -> ?UNLESS_MISS(St, V)
    end;
of_string(St, Which, This, Args, _) -> of_regexp(St, Which, This, Args).

of_regexp(St, Which, This, [S | _]) when ?IS_HANDLE(This), ?IS_STR(S) ->
    case Which of
        reg_exp_prototype_test -> ?PLAINLY(arc_rt_regexp_ffi:test(St, This, S));
        reg_exp_prototype_exec -> ?PLAINLY(arc_rt_regexp_ffi:exec(St, This, S));
        _ -> miss
    end;
%% a method of a string that is given a regexp first
of_regexp(St, Which, This, [Regexp, With | _])
  when ?IS_HANDLE(With), ?IS_HANDLE(Regexp), ?IS_STR(This),
       Which =:= string_prototype_replace orelse Which =:= string_prototype_replace_all ->
    ?PLAINLY(arc_rt_regexp_ffi:replaced_by(Which, St, This, Regexp, With));
of_regexp(St, Which, This, [Regexp | More])
  when ?IS_HANDLE(Regexp), ?IS_STR(This),
       Which =:= string_prototype_match orelse Which =:= string_prototype_replace
         orelse Which =:= string_prototype_split orelse Which =:= string_prototype_match_all
         orelse Which =:= string_prototype_search orelse Which =:= string_prototype_replace_all ->
    ?PLAINLY(arc_rt_regexp_ffi:string_method(Which, St, This, Regexp, More));
of_regexp(_, _, _, _) -> miss.

of_promise(St, Token, This, Args) ->
    Made = case Args of
        _ when Token =:= ?TOKEN_PROMISE_THEN -> arc_rt_async_ffi:quick_then(St, This, Args);
        [OnRejected | _] when Token =:= ?TOKEN_PROMISE_CATCH ->
            arc_rt_async_ffi:quick_catch(St, This, OnRejected);
        _ -> ?NONE
    end,
    case Made of
        {?SOME, Answer} -> Answer;
        ?NONE -> miss
    end.

of_array(St, Which, This, Args, Token) ->
    case Which of
        array_prototype_push ->
            Pushed = case Args of
                [V] when ?IS_HANDLE(This) ->
                    arc_rt_array_ffi:push_one(St, This, ?CELL_AT(St, This), V);
                _ -> arc_rt_array_ffi:push(St, This, Args)
            end,
            case Pushed of
                {pushed, Length, St1} -> {Length, St1};
                push_miss -> miss
            end;
        array_prototype_pop ->
            case arc_rt_array_ffi:pop(St, This) of
                {popped, Popped, St1} -> {Popped, St1};
                pop_miss -> miss
            end;
        array_prototype_includes -> plain(St, Token, This, Args);
        array_prototype_index_of -> plain(St, Token, This, Args);
        array_prototype_values -> ?IF_DONE(arc_rt_iterators_ffi:made(St, Which, This));
        array_prototype_keys -> ?IF_DONE(arc_rt_iterators_ffi:made(St, Which, This));
        array_prototype_entries -> ?IF_DONE(arc_rt_iterators_ffi:made(St, Which, This));
        array_prototype_to_string when ?IS_HANDLE(This) ->
            ?IF_DONE(arc_rt_to_primitive_ffi:joined(St, This));
        _ when Which =:= array_prototype_for_each; Which =:= array_prototype_map;
               Which =:= array_prototype_filter; Which =:= array_prototype_reduce;
               Which =:= array_prototype_some; Which =:= array_prototype_every;
               Which =:= array_prototype_find; Which =:= array_prototype_find_index;
               Which =:= array_prototype_sort; Which =:= array_prototype_to_sorted ->
            arc_rt_array_callbacks_ffi:call(St, Which, This, Args);
        _ -> ?IF_DONE(arc_rt_plain_array_ffi:call(Which, St, This, Args))
    end.

of_keyed(St, Which, This, [Key | More], _) when ?IS_HANDLE(This) ->
    case ?CELL_AT(St, This) of
        {?SOBJECT_TAG, {?MAPOBJ_TAG, Table}, _, _, _, _} = Cell ->
            K = arc_rt_val_ffi:map_key(Key),
            case Which of
                map_get -> {in_table(K, Table), St};
                map_has -> {?TABLE_HAS(K, Table), St};
                map_set when More =/= [] ->
                    Table1 = arc_ordered_entries_ffi:insert(Table, K, hd(More)),
                    {This, with_table(St, This, Cell, Table1)};
                map_delete -> without(St, This, Cell, arc_ordered_entries_ffi:delete(Table, K));
                _ -> miss
            end;
        {?SOBJECT_TAG, {?SETOBJ_TAG, Table}, _, _, _, _} = Cell ->
            K = arc_rt_val_ffi:map_key(Key),
            case Which of
                set_has -> {?TABLE_HAS(K, Table), St};
                %% -0 goes in as 0
                set_add when not is_float(Key) ->
                    case ?TABLE_HAS(K, Table) of
                        true -> {This, St};
                        false ->
                            Table1 = arc_ordered_entries_ffi:insert(Table, K, Key),
                            {This, with_table(St, This, Cell, Table1)}
                    end;
                set_delete -> without(St, This, Cell, arc_ordered_entries_ffi:delete(Table, K));
                _ -> miss
            end;
        _ -> miss
    end;
of_keyed(St, Which, This, [], Token) ->
    case Which of
        map_get_size -> plain(St, Token, This, []);
        set_get_size -> plain(St, Token, This, []);
        _ when Which =:= map_entries; Which =:= map_keys; Which =:= map_values;
               Which =:= set_values; Which =:= set_entries ->
            ?IF_DONE(arc_rt_iterators_ffi:made(St, Which, This));
        _ -> miss
    end;
of_keyed(_, _, _, _, _) -> miss.

in_table(K, Table) ->
    case Table of
        {?APPENDED_TAG, #{K := V}, _, _, _, _} -> V;
        {?ORDERED_TAG, #{K := {_, V}}, _, _, _, _} -> V;
        _ when ?IS_FEW(Table) ->
            case ?PLACE_IN_FEW(K, Table) of
                0 -> undefined;
                At -> element(At + 1, Table)
            end;
        _ -> undefined
    end.

without(St, This, Cell, {true, Left}) -> {true, with_table(St, This, Cell, Left)};
without(St, _, _, {false, _}) -> {false, St}.

with_table(St, Id, {_, {Tag, Was}, _, _, _, _} = Cell, Table) ->
    ?TABLE_GROWN(with_kind(St, Id, Cell, {Tag, Table}), Was, Table).

with_kind(St, Id, {Tag, _, Proto, Props, Els, Extensible}, Kind)
  when tuple_size(St) =:= ?AGENT_SIZE ->
    Cell = {Tag, Kind, Proto, Props, Els, Extensible},
    ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, element(?AGENT_CELLS, St))).

of_weak(St, Which, This, [Key | More]) when ?IS_HANDLE(This), ?IS_HANDLE(Key) ->
    case ?CELL_AT(St, This) of
        {?SOBJECT_TAG, {?WEAKMAPOBJ_TAG = Tag, Entries}, _, _, _, _} = Cell ->
            case Which of
                weak_map_get ->
                    case Entries of
                        #{Key := V} -> {V, St};
                        _ -> {undefined, St}
                    end;
                weak_map_has -> {is_map_key(Key, Entries), St};
                weak_map_set when More =/= [] ->
                    {This, with_kind(St, This, Cell, {Tag, Entries#{Key => hd(More)}})};
                weak_map_delete -> without_weak(St, This, Cell, Tag, Entries, Key);
                _ -> miss
            end;
        {?SOBJECT_TAG, {?WEAKSETOBJ_TAG = Tag, Entries}, _, _, _, _} = Cell ->
            case Which of
                weak_set_has -> {is_map_key(Key, Entries), St};
                weak_set_add -> {This, with_kind(St, This, Cell, {Tag, Entries#{Key => nil}})};
                weak_set_delete -> without_weak(St, This, Cell, Tag, Entries, Key);
                _ -> miss
            end;
        _ -> miss
    end;
of_weak(_, _, _, _) -> miss.

without_weak(St, This, Cell, Tag, Entries, Key) when is_map_key(Key, Entries) ->
    {true, with_kind(St, This, Cell, {Tag, maps:remove(Key, Entries)})};
without_weak(St, _, _, _, _, _) -> {false, St}.

%% those of the running realm
of_json(St, {json_stringify, Realm} = Which, [V])
  when Realm =:= element(?REALM_ID, element(?AGENT_REALM, St)) ->
    arc_rt_string_ffi:made(?JSON_WRITE:stringify_alone(St, V), Which);
of_json(St, {json_parse, Realm}, [S])
  when ?IS_STR(S), Realm =:= element(?REALM_ID, element(?AGENT_REALM, St)) ->
    case arc_rt_json_ffi:plain_parse(St, arc_rt_js_string_ffi:text(S)) of
        {parsed, V, St1} -> {V, St1};
        parse_miss -> miss
    end;
of_json(_, _, _) -> miss.

of_number(St, number_prototype_to_string, This, []) when ?IS_NUM(This) ->
    {arc_rt_ops_ffi:str_of(This), St};
of_number(St, number_constructor, _, [V | _]) when ?IS_NUM(V) -> {V, St};
of_number(St, number_constructor, _, [V | _]) when ?IS_COERCIBLE(V) ->
    {arc_rt_ops_ffi:plus(V), St};
of_number(_, number_constructor, _, _) -> miss;
of_number(St, Which, This, [_ | _] = Args) ->
    ?UNLESS_MISS(St, arc_rt_number_ffi:kernel(Which, This, Args));
of_number(_, _, _, _) -> miss.

of_object(St, object_prototype_has_own_property, This, [Key]) ->
    ?UNLESS_MISS(St, arc_rt_has_ffi:has_own(St, This, Key));
of_object(St, object_has_own, _, [Of, Key | _]) ->
    ?UNLESS_MISS(St, arc_rt_has_ffi:has_own(St, Of, Key));
of_object(St, object_constructor, _, [Object | _]) when ?IS_HANDLE(Object) -> {Object, St};
of_object(St, object_prototype_to_string = Which, This, _) ->
    ?UNLESS_MISS(St, arc_rt_to_primitive_ffi:method(St, This, {object_n, Which}));
of_object(St, Which, This, Args)
  when Which =:= object_prototype_is_prototype_of;
       Which =:= object_prototype_property_is_enumerable ->
    ?IF_DONE(arc_rt_object_calls_ffi:of_this(Which, St, This, Args));
of_object(St, Which, _, Args) -> ?IF_DONE(arc_rt_object_calls_ffi:object(Which, St, Args)).

of_date(St, Which, This, _, Token)
  when Which =:= date_prototype_value_of; Which =:= date_prototype_get_time ->
    ?UNLESS_MISS(St, arc_rt_to_primitive_ffi:method(St, This, Token));
of_date(_, date_now, _, _, _) -> miss;
of_date(St, _, This, [], Token) -> plain(St, Token, This, []);
of_date(St, Which, This, Args, _) -> ?IF_DONE(arc_rt_date_set_ffi:set(St, Which, This, Args)).

of_typed_array(St, Which, This, Args, Token) ->
    case Which of
        typed_array_get_length -> plain(St, Token, This, Args);
        typed_array_get_byte_length -> plain(St, Token, This, Args);
        typed_array_get_byte_offset -> plain(St, Token, This, Args);
        typed_array_get_buffer -> plain(St, Token, This, Args);
        _ -> ?PLAINLY(arc_rt_typed_calls_ffi:method(St, Token, This, Args))
    end.

of_data_view(St, Which, This, [Idx | More]) when ?IS_HANDLE(This) ->
    case ?CELL_AT(St, This) of
        {?SOBJECT_TAG, {?DATAVIEWOBJ_TAG, Buf, _, _} = View, _, _, _, _} ->
            Held = ?CELL_AT(St, Buf),
            case {Which, More} of
                {{data_view_get, Element}, _} ->
                    ?UNLESS_MISS(St, arc_rt_data_view_ffi:get(Held, View, Element, Idx, More));
                {{data_view_set, Element}, [V | More1]} ->
                    case arc_rt_data_view_ffi:set(Held, View, Element, Idx, V, More1) of
                        miss -> miss;
                        Held1 ->
                            Cells = element(?AGENT_CELLS, St),
                            {undefined,
                             ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Buf, Held1, Cells))}
                    end;
                _ -> miss
            end;
        _ -> miss
    end;
of_data_view(_, _, _, _) -> miss.
