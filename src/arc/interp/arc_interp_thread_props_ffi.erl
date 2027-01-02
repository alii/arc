%% threaded code for properties, elements, globals and boxes
-module(arc_interp_thread_props_ffi).
-export([get_field/4, get_field_keep/4, get_local_field/6, get_local_field_keep/6,
         field_call/3, field_call1/4, local_field_call/5,
         put_field/4, put_field_pop/4, put_local_field/7,
         define_field/3, define_local_field/6, get_private/2, get_private_keep/2, put_private/2, define_private/2,
         get_elem/2, get_elem_keep/2, get_elem_locals/5, get_elem_post_inc/5,
         put_elem/2, put_elem_pop/2,
         get_global/4, typeof_global/4, put_global/4,
         with_get/6, with_ref/5,
         get_boxed/4, get_env_boxed/4, get_settled/6, get_env_settled/6, put_boxed/3, put_env_boxed/3, box_local/2,
         get_grouped_boxed/5, put_grouped_boxed/4, box_grouped/3,
         first_fields/6, next_value/20, next_entry/20, new_cell/20, new_function/20,
         define_private_method/2]).

-include("arc_interp_thread.hrl").
-include("../rt/arc_rt_buffer.hrl").

-compile({inline, [named_plain/2, birth_plain/2]}).
named_plain(Kind, K) -> ?NAMED_KEY_IS_PLAIN(Kind, K).

birth_plain(Birth, K) -> ?LAZY_KEY_IS_PLAIN(Birth, K).

%% the first few slots are quicker to find by their literal positions
-define(SLOT(Cell, Off),
        (case Off of
             0 -> ?SLOT_AT(Cell, 0);
             1 -> ?SLOT_AT(Cell, 1);
             2 -> ?SLOT_AT(Cell, 2);
             3 -> ?SLOT_AT(Cell, 3);
             4 -> ?SLOT_AT(Cell, 4);
             5 -> ?SLOT_AT(Cell, 5);
             6 -> ?SLOT_AT(Cell, 6);
             7 -> ?SLOT_AT(Cell, 7);
             _ -> ?SLOT_AT(Cell, Off)
         end)).

%% §10.1.8.1 ordinary get of key K, whose id is Id, from Recv. Found is what to
%% do with V and Missed what to do when the lookup could be observed; More is
%% whatever those need. ShapeKey and PropText say an entry under Id is K's
-define(GET(Name, Walk, More, ShapeKey, PropText, Found, Missed),
Name(Recv, St, ?ENV, More, Id, K) ->
    case Recv of
        H when ?IS_HANDLE(H) ->
            Cells = ?CELLS(A),
            ?LOOK(H),
            case Near1 of
                {?SOBJECT_TAG, Kind, Proto, Props, _, _} ->
                    case named_plain(Kind, K) of
                        true ->
                            case Props of
                                #{Id := [V | _]} -> Found;
                                #{Id := {Text, V, _}} when PropText -> Found;
                                #{Id := _} -> Missed;
                                _ ->
                                    Walk(Recv, St, ?ENV1, More, Id, K, Cells, Proto,
                                         ?MAX_PROTO_HOPS)
                            end;
                        false ->
                            case Kind of
                                {?ARRAYOBJ_TAG, V} -> Found;
                                _ -> Missed
                            end
                    end;
                _ when ?IS_SHAPED(Near1) ->
                    case ?OFFSETS(Near1) of
                        #{Id := {SK, Off}} when ShapeKey ->
                            V = ?SLOT(Near1, Off),
                            Found;
                        _ ->
                            Walk(Recv, St, ?ENV1, More, Id, K, Cells, ?SHAPED_PROTO(Near1),
                                 ?MAX_PROTO_HOPS)
                    end;
                {?SARRAY_TAG, Items, _} when Id =:= ?KEY_ID(?LENGTH_KEY) ->
                    V = ?ITEM_COUNT(Items),
                    Found;
                {?SARRAY_TAG, _, Proto} ->
                    Walk(Recv, St, ?ENV1, More, Id, K, Cells, Proto, ?MAX_PROTO_HOPS);
                {?SARGUMENTS_TAG, Items, _, _} when Id =:= ?KEY_ID(?LENGTH_KEY) ->
                    V = ?ITEM_COUNT(Items),
                    Found;
                #s_closure{template = Template, unit = Unit}
                  when ?CLOSURE_KEY_IS_PLAIN(Template, K) ->
                    Walk(Recv, St, ?ENV1, More, Id, K, Cells, ?CLOSURE_PROTO(Template, Unit),
                         ?MAX_PROTO_HOPS);
                {?SGENERATOR_TAG, Proto, _} ->
                    Walk(Recv, St, ?ENV1, More, Id, K, Cells, {?SOME, Proto}, ?MAX_PROTO_HOPS);
                {?SPROMISE_TAG, _, Proto, _} ->
                    Walk(Recv, St, ?ENV1, More, Id, K, Cells, Proto, ?MAX_PROTO_HOPS);
                {?SBUFFER_TAG, _, Proto} ->
                    Walk(Recv, St, ?ENV1, More, Id, K, Cells, {?SOME, Proto}, ?MAX_PROTO_HOPS);
                {?STYPEDARRAY_TAG, _, _, _, _, Proto} ->
                    case ?TYPED_ARRAY_KEY_IS_PLAIN(K) of
                        true ->
                            Walk(Recv, St, ?ENV1, More, Id, K, Cells, {?SOME, Proto},
                                 ?MAX_PROTO_HOPS);
                        false -> Missed
                    end;
                _ -> Missed
            end;
        _ when is_binary(Recv), Id =:= ?KEY_ID(?LENGTH_KEY) ->
            V = byte_size(Recv),
            ?STAY,
            Found;
        {?STR_TAG, _, V, _} when Id =:= ?KEY_ID(?LENGTH_KEY) ->
            ?STAY,
            Found;
        _ when ?IS_STR(Recv) ->
            Pair = element(?REALM_STRING, A#agent.realm),
            Walk(Recv, St, ?ENV, More, Id, K, ?CELLS(A),
                 element(?BUILTINPAIR_AS_PROTO, Pair), ?MAX_PROTO_HOPS);
        _ when ?IS_NUM(Recv) ->
            Pair = element(?REALM_NUMBER, A#agent.realm),
            Walk(Recv, St, ?ENV, More, Id, K, ?CELLS(A),
                 element(?BUILTINPAIR_AS_PROTO, Pair), ?MAX_PROTO_HOPS);
        _ ->
            ?STAY,
            Missed
    end).

%% what an object with Kind, Proto and Props on the way up has for K
-define(ON_PLAIN(Walk, More, PropText, Found, Gets, Missed, Left),
        case named_plain(Kind, K) of
            true ->
                case Props of
                    #{Id := [V | _]} -> Found;
                    #{Id := {Text, V, _}} when PropText -> Found;
                    #{Id := {Text, {?ACCESSORPROPERTY_TAG, {?SOME, Getter}, _, _, _, _}}}
                      when PropText ->
                        Gets;
                    #{Id := _} -> Missed;
                    _ -> Walk(Recv, St, ?ENV1, More, Id, K, Cells, Proto, Left)
                end;
            false -> Missed
        end).

-define(WALK(Walk, More, ShapeKey, PropText, Found, Gets, Missed),
Walk(Recv, St, ?ENV, More, Id, K, Cells, From, Fuel) ->
    ?STAY,
    case From of
        {?SOME, H} when Fuel > 1 ->
            case arena_get(H, Cells) of
                {?SOBJECT_TAG, Kind, Proto, Props, _, _} ->
                    ?ON_PLAIN(Walk, More, PropText, Found, Gets, Missed, Fuel - 1);
                Cell when ?IS_SHAPED(Cell) ->
                    case ?OFFSETS(Cell) of
                        #{Id := {SK, Off}} when ShapeKey ->
                            V = ?SLOT(Cell, Off),
                            Found;
                        _ ->
                            Walk(Recv, St, ?ENV, More, Id, K, Cells, ?SHAPED_PROTO(Cell),
                                 Fuel - 1)
                    end;
                _ -> Missed
            end;
        ?NONE ->
            V = undefined,
            Found;
        _ -> Missed
    end).

-define(PUSH_MORE, N, Pc).
-define(CALL_MORE, Site, Args).

-define(PUSH_FOUND, ?GO1(N, V, St)).
-define(PUSH_MISSED, get_missed(Recv, St, ?ENV1, N, Pc, K)).
-define(PUSH_GOT, got(Getter, Recv, St, ?ENV1, N, Pc)).
-define(CALL_FOUND, ?CALLS:call(V, St, ?ENV1, Site, Args, Recv)).
-define(CALL_MISSED, call_missed(Recv, St, ?ENV1, ?CALL_MORE, K)).
-define(SAME_KEY, ?KEY_TEXT(SK) =:= ?KEY_TEXT(K)).
-define(SAME_NAME, Text =:= ?KEY_TEXT(K)).

?GET(get_exact, walk_exact, ?PUSH_MORE, true, true, ?PUSH_FOUND, ?PUSH_MISSED).
?WALK(walk_exact, ?PUSH_MORE, true, true, ?PUSH_FOUND, ?PUSH_GOT, ?PUSH_MISSED).
?GET(get_hashed, walk_hashed, ?PUSH_MORE, ?SAME_KEY, ?SAME_NAME, ?PUSH_FOUND, ?PUSH_MISSED).
?WALK(walk_hashed, ?PUSH_MORE, ?SAME_KEY, ?SAME_NAME, ?PUSH_FOUND, ?PUSH_GOT, ?PUSH_MISSED).
?GET(call_exact, call_walk_exact, ?CALL_MORE, true, true, ?CALL_FOUND, ?CALL_MISSED).
?WALK(call_walk_exact, ?CALL_MORE, true, true, ?CALL_FOUND, ?CALL_MISSED, ?CALL_MISSED).
?GET(call_hashed, call_walk_hashed, ?CALL_MORE, ?SAME_KEY, ?SAME_NAME, ?CALL_FOUND,
     ?CALL_MISSED).
?WALK(call_walk_hashed, ?CALL_MORE, ?SAME_KEY, ?SAME_NAME, ?CALL_FOUND, ?CALL_MISSED,
      ?CALL_MISSED).

%% goes on with what Getter gives for Recv
got(Getter, Recv, St, ?ENV, N, Pc) when ?IS_HANDLE(Getter), Recv =:= NearId ->
    case arena_get(Getter, ?CELLS(A)) of
        {?SOBJECT_TAG, {?NATIVEFN_TAG, Token, _, _, _, _}, _, _, _, _} ->
            case counted(Token, Near, ?CELLS(A)) of
                miss -> ?CALLS:call_at(Getter, St, ?ENV, N, Pc, [], Recv);
                Count -> ?GO(N, Count, St)
            end;
        _ -> ?CALLS:call_at(Getter, St, ?ENV, N, Pc, [], Recv)
    end;
got(Getter, Recv, St, ?ENV, N, Pc) -> ?CALLS:call_at(Getter, St, ?ENV, N, Pc, [], Recv).

%% size and length of the engine's own collections, when there is nothing to throw
counted({map_n, map_get_size}, {?SOBJECT_TAG, {?MAPOBJ_TAG, Table}, _, _, _, _}, _) ->
    ?TABLE_SIZE(Table);
counted({set_n, set_get_size}, {?SOBJECT_TAG, {?SETOBJ_TAG, Table}, _, _, _, _}, _) ->
    ?TABLE_SIZE(Table);
counted({typed_array_n, Which}, {?STYPEDARRAY_TAG, Buffer, Kind, From, Len, _} = View, Cells)
  when Which =:= typed_array_get_length; Which =:= typed_array_get_byte_length;
       Which =:= typed_array_get_byte_offset; Which =:= typed_array_get_buffer ->
    case arc_rt_buffer_ffi:is_in_bounds(Cells, View) of
        true ->
            case Which of
                typed_array_get_length -> Len;
                typed_array_get_byte_length -> Len * 'arc@rt@typed_array_bytes':elem_size(Kind);
                typed_array_get_byte_offset -> From;
                typed_array_get_buffer -> Buffer
            end;
        false -> miss
    end;
counted({typed_array_n, _} = Token,
        {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, _, _, _, _},
        Cells) ->
    counted(Token, ?WITHOUT_PROPERTIES(Buf, Kind, Offset, Len), Cells);
counted(_, _, _) -> miss.

get_missed(js_tdz, St, ?ENV, _, Pc, _) -> ?CORE:tdz(js_tdz, St, ?ENV, Pc);
get_missed(Recv, St, ?ENV, N, Pc, K) ->
    case arc_rt_accessors_ffi:find(A, Recv, K) of
        {accessor, {?SOME, Getter}, _} -> ?CALLS:call_at(Getter, St, ?ENV, N, Pc, [], Recv);
        _ ->
            Op = {get_field, K},
            case ?PROXY:behind(A, Recv) of
                none ->
                    case arc_interp_prop_ffi:of_function(A, Recv, K) of
                        miss -> ?CORE:via(Op, [Recv | St], ?ENV, N, Pc, c);
                        V -> ?GO(N, V, St)
                    end;
                Behind -> ?PROXY:get(Recv, St, ?ENV, N, Pc, K, Op, [Recv | St], Behind)
            end
    end.

call_missed(Recv, St, ?ENV, Site, Args, K) ->
    Call = fun(Method, [This | St1], F1, L1, A1, ?NEAR1, C1, Q0, Q1, Q2, Q3, Q4, Q5, Q6, Q7) ->
        ?CALLS:call(Method, St1, F1, L1, A1, ?NEAR1, C1, Q0, Q1, Q2, Q3, Q4, Q5, Q6, Q7,
                    Site, Args, This)
    end,
    get_missed(Recv, [Recv | St], ?ENV, Call, ?PC1 - 1, K).

%% A site is built with the shape it has seen and where in that its key is, -1
%% for nowhere. One that has seen a shape looks for it in its own closure, which
%% saves a call when it is there, and leaves any other to Slow. Both go on with
%% ?ENV1, as the registers of ?NEAR can only serve ?NEAR1 when nothing wants it

%% no other cell has anything there to compare
-define(OF_SHAPE(Cell, Seen), element(1, element(1, Cell)) =:= Seen).
%% the slot is the object's own
-define(OWN_SLOT(Found, Slow),
        case Recv of
            H when ?IS_HANDLE(H) ->
                ?LOOKING(H, case Near1 of
                                _ when ?OF_SHAPE(Near1, Seen) ->
                                    V = ?SLOT(Near1, At),
                                    Found;
                                _ -> Slow
                            end);
            _ ->
                ?STAY,
                Slow
        end).
%% the object hasn't the key, so its prototype likely has, as with a method
-define(ON_PROTO(Walk, More, PropText, Found, Gets, Missed, Slow),
        case Recv of
            H when ?IS_HANDLE(H) ->
                Cells = ?CELLS(A),
                ?LOOK(H),
                case Near1 of
                    _ when ?OF_SHAPE(Near1, Seen), ?SHAPED_PROTO(Near1) =/= ?NONE ->
                        {?SOME, P} = Above = ?SHAPED_PROTO(Near1),
                        case arena_get(P, Cells) of
                            {?SOBJECT_TAG, Kind, Proto, Props, _, _} ->
                                ?ON_PLAIN(Walk, More, PropText, Found, Gets, Missed,
                                          ?MAX_PROTO_HOPS - 1);
                            _ -> Walk(Recv, St, ?ENV1, More, Id, K, Cells, Above, ?MAX_PROTO_HOPS)
                        end;
                    _ -> Slow
                end;
            _ ->
                ?STAY,
                Slow
        end).
-define(HAS_SLOT(Seen, At), is_integer(Seen), is_integer(At), At >= 0,
        At < ?MAX_SHAPE_SLOTS).
-define(GET_ON_PROTO,
        case ?ID_IS_EXACT(Id) of
            true ->
                ?ON_PROTO(walk_exact, ?PUSH_MORE, true, ?PUSH_FOUND, ?PUSH_GOT, ?PUSH_MISSED,
                          get_exact(Recv, St, ?ENV1, ?PUSH_MORE, Id, K));
            false ->
                ?ON_PROTO(walk_hashed, ?PUSH_MORE, ?SAME_NAME, ?PUSH_FOUND, ?PUSH_GOT, ?PUSH_MISSED,
                          get_hashed(Recv, St, ?ENV1, ?PUSH_MORE, Id, K))
        end).
-define(CALL_ON_PROTO,
        case ?ID_IS_EXACT(Id) of
            true ->
                ?ON_PROTO(call_walk_exact, ?CALL_MORE, true, ?CALL_FOUND, ?CALL_MISSED,
                          ?CALL_MISSED,
                          call_exact(Recv, St, ?ENV1, ?CALL_MORE, Id, K));
            false ->
                ?ON_PROTO(call_walk_hashed, ?CALL_MORE, ?SAME_NAME, ?CALL_FOUND, ?CALL_MISSED,
                          ?CALL_MISSED,
                          call_hashed(Recv, St, ?ENV1, ?CALL_MORE, Id, K))
        end).

%% a local operand, with fewer closures than ?PLACED for ones this large
-define(PLACED_FEW(I, S, X, Body),
        case I of
            ?IN_R0 -> ?PUSHING(S, begin X = R0, Body end);
            ?IN_R1 -> ?PUSHING(S, begin X = R1, Body end);
            ?IN_R2 -> ?PUSHING(S, begin X = R2, Body end);
            ?IN_R3 -> ?PUSHING(S, begin X = R3, Body end);
            ?IN_R4 -> ?PUSHING(S, begin X = R4, Body end);
            ?IN_R5 -> ?PUSHING(S, begin X = R5, Body end);
            ?IN_R6 -> ?PUSHING(S, begin X = R6, Body end);
            ?IN_R7 -> ?PUSHING(S, begin X = R7, Body end);
            1 -> ?PUSHING(S, begin X = element(1, L), Body end);
            _ -> ?PUSHING(S, begin X = element(I, L), Body end)
        end).

%% Seen has no such key, but its prototype At had when this was built, or one further
%% up. What is left at Place tells if that still holds, and Above, the prototype the
%% object has, is looked at if not
-define(ON_KNOWN(Hit, Slow),
        case Recv of
            H when ?IS_HANDLE(H) ->
                ?LOOKING(H, case Near1 of
                                _ when ?OF_SHAPE(Near1, Seen),
                                       ?SHAPED_PROTO(Near1) =/= ?NONE ->
                                    {?SOME, P} = Above = ?SHAPED_PROTO(Near1),
                                    Hit;
                                _ -> Slow
                            end);
            _ ->
                ?STAY,
                Slow
        end).
-define(ON_ABOVE(Walk, More, Found, Gets, Missed),
        case arena_get(P, ?CELLS(A)) of
            {?SOBJECT_TAG, Kind, Proto, Props, _, _} ->
                Cells = ?CELLS(A),
                ?ON_PLAIN(Walk, More, ?ID_IS_EXACT(Id) orelse ?SAME_NAME, Found, Gets, Missed,
                          ?MAX_PROTO_HOPS - 1);
            _ -> Walk(Recv, St, ?ENV1, More, Id, K, ?CELLS(A), Above, ?MAX_PROTO_HOPS)
        end).
-define(CALL_ON_KNOWN,
        ?ON_KNOWN(?CALL_METHOD(_, P =:= At, Place, Id1,
                               ?CALLS:call(Method, St, ?ENV1, Site, Args, Recv),
                               ?ON_ABOVE(call_walk_hashed, ?CALL_MORE, ?CALL_FOUND, ?CALL_MISSED,
                                         ?CALL_MISSED)),
                  call(Recv, St, ?ENV1, ?CALL_MORE, Id, K))).
%% the object has the method itself
-define(CALL_OWN_KNOWN,
        ?OWN_SLOT(begin
                      Method = V,
                      ?CALL_METHOD(Method, true, Place, Id1, ?CALL_FOUND, ?CALL_FOUND)
                  end,
                  call(Recv, St, ?ENV1, ?CALL_MORE, Id, K))).
-define(GET_ON_KNOWN,
        ?ON_KNOWN(case element(Place, ?CALLEES(A)) of
                      Left when P =:= At, element(1, Left) =:= Id1 -> ?GO1(N, Known, St);
                      _ -> ?ON_ABOVE(walk_hashed, ?PUSH_MORE, ?PUSH_FOUND, ?PUSH_GOT, ?PUSH_MISSED)
                  end,
                  get(Recv, St, ?ENV1, N, Pc, Id, K))).

%% The same for a receiver without a shape. Is tells what it is: a string, a closure,
%% this for At itself, or the tag of an object's kind
-define(ON_UNSHAPED(Is, Hit, Slow),
        case Recv of
            H when ?IS_HANDLE(H) ->
                ?LOOKING(H, case Near1 of
                                {?SARRAY_TAG, _, {_, P}} when P =:= At -> Hit;
                                {?SOBJECT_TAG, Kind, {_, P}, Props, _, _}
                                  when P =:= At, element(1, Kind) =:= Is,
                                       not ?IN_MAP(Id, Props) -> Hit;
                                {?SPROMISE_TAG, _, {_, P}, _} when P =:= At -> Hit;
                                {?STYPEDARRAY_TAG, _, _, _, _, P}
                                  when P =:= At, Is =:= ?TYPEDARRAYOBJ_TAG -> Hit;
                                {?SBUFFER_TAG, _, P} when P =:= At -> Hit;
                                _ -> Slow
                            end);
            _ ->
                ?STAY,
                Slow
        end).
-define(ON_STRING(Hit, Slow),
        begin
            ?STAY,
            case ?IS_STR(Recv) andalso
                 element(?BUILTINPAIR_PROTOTYPE, element(?REALM_STRING, A#agent.realm)) of
                At -> Hit;
                _ -> Slow
            end
        end).
-define(ON_CLOSURE(Hit, Slow),
        case Recv of
            H when ?IS_HANDLE(H) ->
                ?LOOKING(H, case Near1 of
                                #s_closure{template = Template, unit = Unit} ->
                                    case ?CLOSURE_PROTO(Template, Unit) of
                                        {_, At} when ?CLOSURE_KEY_IS_PLAIN(Template, K) -> Hit;
                                        _ -> Slow
                                    end;
                                _ -> Slow
                            end);
            _ ->
                ?STAY,
                Slow
        end).
-define(ON_THIS(Hit, Slow),
        begin
            ?STAY,
            case Recv of
                At -> Hit;
                _ -> Slow
            end
        end).
-define(KEEPING_LOCAL(I, S, Recv, Body),
        case S of
            e -> fun(_, St0, ?ENV) -> Recv = ?RD(I), St = [Recv | St0], Body end;
            c -> fun(T, St0, ?ENV) -> Recv = ?RD(I), St = [Recv, T | St0], Body end
        end).
-define(GETS_KNOWN(Slow),
        case element(Place, ?CALLEES(A)) of
            Left when element(1, Left) =:= Id1 -> ?GO1(N, Known, St);
            _ -> Slow
        end).
-define(KEEPING(Recv, Body), fun(Recv, St0, ?ENV) -> St = [Recv | St0], Body end).
-define(GET_SLOW, get(Recv, St, ?ENV1, N, Pc, Id, K)).
-define(CALLS_KNOWN(Slow),
        case element(Place, ?CALLEES(A)) of
            {Id1, _, builtin, Token} ->
                ?CALLS:call_native(Method, St, ?ENV1, Site, Args, Recv, Token);
            Left when element(1, Left) =:= Id1 ->
                ?CALLS:call(Method, St, ?ENV1, Site, Args, Recv);
            _ -> Slow
        end).
-define(CALL_SLOW, call(Recv, St, ?ENV1, ?CALL_MORE, Id, K)).
%% the same where the method is likely one of the program's own
-define(THIS_KNOWN,
        ?CALL_METHOD(_, true, Place, Id1, ?CALLS:call(Method, St, ?ENV1, Site, Args, Recv),
                     ?CALL_SLOW)).

get_field({_, Id, _} = K, {Seen, At}, N, Pc) when ?IS_OP(N), ?HAS_SLOT(Seen, At) ->
    fun(Recv, St, ?ENV) -> ?OWN_SLOT(?PUSH_FOUND, get(Recv, St, ?ENV1, N, Pc, Id, K)) end;
get_field({_, Id, _} = K, {Seen, -1}, N, Pc) when ?IS_OP(N), is_integer(Seen) ->
    fun(Recv, St, ?ENV) -> ?GET_ON_PROTO end;
get_field({_, Id, _} = K, {this, At, {Known, Place, Id1}}, N, Pc) when ?IS_OP(N) ->
    fun(Recv, St, ?ENV) -> ?ON_THIS(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW) end;
get_field({_, Id, _} = K, {Seen, At, {Known, Place, Id1}}, N, Pc) when ?IS_OP(N) ->
    fun(Recv, St, ?ENV) -> ?GET_ON_KNOWN end;
get_field({_, Id, _} = K, _, N, Pc) when ?IS_OP(N), ?ID_IS_EXACT(Id) ->
    ?FN -> get_exact(T, St, ?ENV, N, Pc, Id, K) end;
get_field({_, Id, _} = K, _, N, Pc) when ?IS_OP(N) ->
    ?FN -> get_hashed(T, St, ?ENV, N, Pc, Id, K) end.

get_field_keep({_, Id, _} = K, {Seen, At}, N, Pc) when ?IS_OP(N), ?HAS_SLOT(Seen, At) ->
    fun(Recv, St0, ?ENV) ->
        St = [Recv | St0],
        ?OWN_SLOT(?PUSH_FOUND, get(Recv, St, ?ENV1, N, Pc, Id, K))
    end;
get_field_keep({_, Id, _} = K, {Seen, -1}, N, Pc) when ?IS_OP(N), is_integer(Seen) ->
    fun(Recv, St0, ?ENV) ->
        St = [Recv | St0],
        ?GET_ON_PROTO
    end;
get_field_keep({_, Id, _} = K, {Is, At, {Known, Place, Id1}}, N, Pc)
  when ?IS_OP(N), is_atom(Is) ->
    case Is of
        string -> ?KEEPING(Recv, ?ON_STRING(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW));
        closure -> ?KEEPING(Recv, ?ON_CLOSURE(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW));
        this -> ?KEEPING(Recv, ?ON_THIS(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW));
        _ -> ?KEEPING(Recv, ?ON_UNSHAPED(Is, ?GETS_KNOWN(?GET_SLOW), ?GET_SLOW))
    end;
get_field_keep({_, Id, _} = K, {Seen, At, {Known, Place, Id1}}, N, Pc) when ?IS_OP(N) ->
    fun(Recv, St0, ?ENV) ->
        St = [Recv | St0],
        ?GET_ON_KNOWN
    end;
get_field_keep({_, Id, _} = K, _, N, Pc) when ?IS_OP(N), ?ID_IS_EXACT(Id) ->
    ?FN -> get_exact(T, [T | St], ?ENV, N, Pc, Id, K) end;
get_field_keep({_, Id, _} = K, _, N, Pc) when ?IS_OP(N) ->
    ?FN -> get_hashed(T, [T | St], ?ENV, N, Pc, Id, K) end.

get_local_field(I, {_, Id, _} = K, {Seen, At}, S, N, Pc)
  when ?IS_OP(N), ?HAS_SLOT(Seen, At), ?IS_PLACE(I) ->
    ?PLACED_FEW(I, S, Recv, ?OWN_SLOT(?PUSH_FOUND, get(Recv, St, ?ENV1, N, Pc, Id, K)));
get_local_field(I, {_, Id, _} = K, {Seen, -1}, S, N, Pc)
  when ?IS_OP(N), is_integer(Seen), ?IS_PLACE(I) ->
    ?PUSHING(S, begin Recv = ?RD(I), ?GET_ON_PROTO end);
get_local_field(I, {_, Id, _} = K, {this, At, {Known, Place, Id1}}, S, N, Pc)
  when ?IS_OP(N), ?IS_PLACE(I) ->
    ?PLACED_FEW(I, S, Recv, ?ON_THIS(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW));
get_local_field(I, {_, Id, _} = K, {Seen, At, {Known, Place, Id1}}, S, N, Pc)
  when ?IS_OP(N), ?IS_PLACE(I) ->
    ?PUSHING(S, begin Recv = ?RD(I), ?GET_ON_KNOWN end);
get_local_field(I, {_, Id, _} = K, _, S, N, Pc) when ?IS_OP(N), ?ID_IS_EXACT(Id), ?IS_PLACE(I) ->
    ?PLACED(I, S, X, get_exact(X, St, ?ENV, N, Pc, Id, K));
get_local_field(I, {_, Id, _} = K, _, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I) ->
    ?PLACED(I, S, X, get_hashed(X, St, ?ENV, N, Pc, Id, K)).

get_local_field_keep(I, {_, Id, _} = K, {Seen, At}, S, N, Pc)
  when ?IS_OP(N), ?HAS_SLOT(Seen, At), ?IS_PLACE(I) ->
    ?PLACED_FEW(I, S, Recv,
                ?OWN_SLOT(?GO1(N, V, [Recv | St]), get(Recv, [Recv | St], ?ENV1, N, Pc, Id, K)));
get_local_field_keep(I, {_, Id, _} = K, {Seen, -1}, S, N, Pc)
  when ?IS_OP(N), is_integer(Seen), ?IS_PLACE(I) ->
    case S of
        e ->
            fun(_, St0, ?ENV) ->
                Recv = ?RD(I),
                St = [Recv | St0],
                ?GET_ON_PROTO
            end;
        c ->
            fun(T, St0, ?ENV) ->
                Recv = ?RD(I),
                St = [Recv, T | St0],
                ?GET_ON_PROTO
            end
    end;
get_local_field_keep(I, {_, Id, _} = K, {Is, At, {Known, Place, Id1}}, S, N, Pc)
  when ?IS_OP(N), ?IS_PLACE(I), is_atom(Is) ->
    case Is of
        string -> ?KEEPING_LOCAL(I, S, Recv, ?ON_STRING(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW));
        closure -> ?KEEPING_LOCAL(I, S, Recv, ?ON_CLOSURE(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW));
        this -> ?KEEPING_LOCAL(I, S, Recv, ?ON_THIS(?GETS_KNOWN(?GET_SLOW), ?GET_SLOW));
        _ -> ?KEEPING_LOCAL(I, S, Recv, ?ON_UNSHAPED(Is, ?GETS_KNOWN(?GET_SLOW), ?GET_SLOW))
    end;
get_local_field_keep(I, {_, Id, _} = K, {Seen, At, {Known, Place, Id1}}, S, N, Pc)
  when ?IS_OP(N), ?IS_PLACE(I) ->
    case S of
        e ->
            fun(_, St0, ?ENV) ->
                Recv = ?RD(I),
                St = [Recv | St0],
                ?GET_ON_KNOWN
            end;
        c ->
            fun(T, St0, ?ENV) ->
                Recv = ?RD(I),
                St = [Recv, T | St0],
                ?GET_ON_KNOWN
            end
    end;
get_local_field_keep(I, {_, Id, _} = K, _, S, N, Pc)
  when ?IS_OP(N), ?ID_IS_EXACT(Id), ?IS_PLACE(I) ->
    ?PLACED(I, S, X, get_exact(X, [X | St], ?ENV, N, Pc, Id, K));
get_local_field_keep(I, {_, Id, _} = K, _, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I) ->
    ?PLACED(I, S, X, get_hashed(X, [X | St], ?ENV, N, Pc, Id, K)).

-compile({inline, [get/22]}).
get(Recv, St, ?ENV, N, Pc, Id, K) when ?ID_IS_EXACT(Id) ->
    get_exact(Recv, St, ?ENV, N, Pc, Id, K);
get(Recv, St, ?ENV, N, Pc, Id, K) -> get_hashed(Recv, St, ?ENV, N, Pc, Id, K).

-compile({inline, [call/22]}).
call(Recv, St, ?ENV, Site, Args, Id, K) when ?ID_IS_EXACT(Id) ->
    call_exact(Recv, St, ?ENV, Site, Args, Id, K);
call(Recv, St, ?ENV, Site, Args, Id, K) ->
    call_hashed(Recv, St, ?ENV, Site, Args, Id, K).

field_call({_, Id, _} = K, {Seen, At}, Site) when ?HAS_SLOT(Seen, At), ?IS_SITE(Site) ->
    Args = [],
    fun(Recv, St, ?ENV) -> ?OWN_SLOT(?CALL_FOUND, call(Recv, St, ?ENV1, ?CALL_MORE, Id, K)) end;
field_call({_, Id, _} = K, {own, Seen, At, Place, Id1}, {Next, Pc1, _, Mode} = Site)
  when ?HAS_SLOT(Seen, At), ?IS_SITE(Site) ->
    Args = [],
    fun(Recv, St, ?ENV) -> ?CALL_OWN_KNOWN end;
field_call({_, Id, _} = K, {Seen, -1}, Site) when is_integer(Seen), ?IS_SITE(Site) ->
    Args = [],
    fun(Recv, St, ?ENV) -> ?CALL_ON_PROTO end;
field_call({_, Id, _} = K, {Is, At, {Method, Place, Id1}}, {Next, Pc1, _, Mode} = Site)
  when ?IS_SITE(Site), is_atom(Is) ->
    Args = [],
    case Is of
        string -> fun(Recv, St, ?ENV) -> ?ON_STRING(?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW) end;
        closure -> fun(Recv, St, ?ENV) -> ?ON_CLOSURE(?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW) end;
        this -> fun(Recv, St, ?ENV) -> ?ON_THIS(?THIS_KNOWN, ?CALL_SLOW) end;
        _ -> fun(Recv, St, ?ENV) -> ?ON_UNSHAPED(Is, ?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW) end
    end;
field_call({_, Id, _} = K, {Seen, At, {Method, Place, Id1}}, {Next, Pc1, _, Mode} = Site)
  when ?IS_SITE(Site) ->
    Args = [],
    fun(Recv, St, ?ENV) -> ?CALL_ON_KNOWN end;
field_call({_, Id, _} = K, _, Site) when ?ID_IS_EXACT(Id), ?IS_SITE(Site) ->
    ?FN -> call_exact(T, St, ?ENV, Site, [], Id, K) end;
field_call({_, Id, _} = K, _, Site) when ?IS_SITE(Site) ->
    ?FN -> call_hashed(T, St, ?ENV, Site, [], Id, K) end.

%% the method is read before the argument can throw
-define(WITH_ARG(Call),
        case ?RD(J) of
            js_tdz -> ?CORE:via_flushed(undefined, [Recv | St], ?ENV, ?NEXT, ?PC1 - 1, c);
            Arg ->
                Args = [Arg],
                Call
        end).
field_call1({_, Id, _} = K, {Seen, At}, J, Site)
  when ?HAS_SLOT(Seen, At), ?IS_PLACE(J), ?IS_SITE(Site) ->
    fun(Recv, St, ?ENV) ->
        ?WITH_ARG(?OWN_SLOT(?CALL_FOUND, call(Recv, St, ?ENV1, ?CALL_MORE, Id, K)))
    end;
field_call1({_, Id, _} = K, {own, Seen, At, Place, Id1}, J, {Next, Pc1, _, Mode} = Site)
  when ?HAS_SLOT(Seen, At), ?IS_PLACE(J), ?IS_SITE(Site) ->
    fun(Recv, St, ?ENV) -> ?WITH_ARG(?CALL_OWN_KNOWN) end;
field_call1({_, Id, _} = K, {Seen, -1}, J, Site)
  when is_integer(Seen), ?IS_PLACE(J), ?IS_SITE(Site) ->
    fun(Recv, St, ?ENV) -> ?WITH_ARG(?CALL_ON_PROTO) end;
field_call1({_, Id, _} = K, {Is, At, {Method, Place, Id1}}, J, {Next, Pc1, _, Mode} = Site)
  when ?IS_PLACE(J), ?IS_SITE(Site), is_atom(Is) ->
    case Is of
        string ->
            fun(Recv, St, ?ENV) ->
                ?WITH_ARG(?ON_STRING(?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW))
            end;
        closure ->
            fun(Recv, St, ?ENV) ->
                ?WITH_ARG(?ON_CLOSURE(?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW))
            end;
        this ->
            fun(Recv, St, ?ENV) ->
                ?WITH_ARG(?ON_THIS(?THIS_KNOWN, ?CALL_SLOW))
            end;
        _ ->
            fun(Recv, St, ?ENV) ->
                ?WITH_ARG(?ON_UNSHAPED(Is, ?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW))
            end
    end;
field_call1({_, Id, _} = K, {Seen, At, {Method, Place, Id1}}, J, {Next, Pc1, _, Mode} = Site)
  when ?IS_PLACE(J), ?IS_SITE(Site) ->
    fun(Recv, St, ?ENV) -> ?WITH_ARG(?CALL_ON_KNOWN) end;
field_call1({_, Id, _} = K, _, J, Site) when ?ID_IS_EXACT(Id), ?IS_PLACE(J), ?IS_SITE(Site) ->
    fun(Recv, St, ?ENV) ->
        ?WITH_ARG(call_exact(Recv, St, ?ENV, Site, Args, Id, K))
    end;
field_call1({_, Id, _} = K, _, J, Site) when ?IS_PLACE(J), ?IS_SITE(Site) ->
    fun(Recv, St, ?ENV) ->
        ?WITH_ARG(call_hashed(Recv, St, ?ENV, Site, Args, Id, K))
    end.

local_field_call(I, {_, Id, _} = K, {Seen, At}, S, Site)
  when ?HAS_SLOT(Seen, At), ?IS_PLACE(I), ?IS_SITE(Site) ->
    Args = [],
    ?PUSHING(S, begin
        Recv = ?RD(I),
        ?OWN_SLOT(?CALL_FOUND, call(Recv, St, ?ENV1, ?CALL_MORE, Id, K))
    end);
local_field_call(I, {_, Id, _} = K, {own, Seen, At, Place, Id1}, S, {Next, Pc1, _, Mode} = Site)
  when ?HAS_SLOT(Seen, At), ?IS_PLACE(I), ?IS_SITE(Site) ->
    Args = [],
    ?PUSHING(S, begin Recv = ?RD(I), ?CALL_OWN_KNOWN end);
local_field_call(I, {_, Id, _} = K, {Seen, -1}, S, Site)
  when is_integer(Seen), ?IS_PLACE(I), ?IS_SITE(Site) ->
    Args = [],
    ?PUSHING(S, begin Recv = ?RD(I), ?CALL_ON_PROTO end);
local_field_call(I, {_, Id, _} = K, {Is, At, {Method, Place, Id1}}, S,
                 {Next, Pc1, _, Mode} = Site)
  when ?IS_PLACE(I), ?IS_SITE(Site), is_atom(Is) ->
    Args = [],
    case Is of
        string ->
            ?PUSHING(S, begin
                Recv = ?RD(I),
                ?ON_STRING(?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW)
            end);
        closure ->
            ?PUSHING(S, begin
                Recv = ?RD(I),
                ?ON_CLOSURE(?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW)
            end);
        this ->
            ?PUSHING(S, begin
                Recv = ?RD(I),
                ?ON_THIS(?THIS_KNOWN, ?CALL_SLOW)
            end);
        _ ->
            ?PUSHING(S, begin
                Recv = ?RD(I),
                ?ON_UNSHAPED(Is, ?CALLS_KNOWN(?CALL_SLOW), ?CALL_SLOW)
            end)
    end;
local_field_call(I, {_, Id, _} = K, {Seen, At, {Method, Place, Id1}}, S,
                 {Next, Pc1, _, Mode} = Site)
  when ?IS_PLACE(I), ?IS_SITE(Site) ->
    Args = [],
    ?PUSHING(S, begin Recv = ?RD(I), ?CALL_ON_KNOWN end);
local_field_call(I, {_, Id, _} = K, _, S, Site)
  when ?ID_IS_EXACT(Id), ?IS_PLACE(I), ?IS_SITE(Site) ->
    ?PLACED(I, S, X, call_exact(X, St, ?ENV, Site, [], Id, K));
local_field_call(I, {_, Id, _} = K, _, S, Site) when ?IS_PLACE(I), ?IS_SITE(Site) ->
    ?PLACED(I, S, X, call_hashed(X, St, ?ENV, Site, [], Id, K)).

-define(SIZED(Of, Off, At), {_, _, Of} -> case Off of At end).
-define(FEW_SLOTS(Cell), tuple_size(Cell) =< 12).
-define(IN1(Cell, V), 0 -> ?SLOT_SET(Cell, 0, V)).
-define(IN2(Cell, V), ?IN1(Cell, V); 1 -> ?SLOT_SET(Cell, 1, V)).
-define(IN3(Cell, V), ?IN2(Cell, V); 2 -> ?SLOT_SET(Cell, 2, V)).
-define(IN4(Cell, V), ?IN3(Cell, V); 3 -> ?SLOT_SET(Cell, 3, V)).
-define(IN5(Cell, V), ?IN4(Cell, V); 4 -> ?SLOT_SET(Cell, 4, V)).
-define(IN6(Cell, V), ?IN5(Cell, V); 5 -> ?SLOT_SET(Cell, 5, V)).
-define(IN7(Cell, V), ?IN6(Cell, V); 6 -> ?SLOT_SET(Cell, 6, V)).
-define(IN8(Cell, V), ?IN7(Cell, V); 7 -> ?SLOT_SET(Cell, 7, V)).
-define(IN9(Cell, V), ?IN8(Cell, V); 8 -> ?SLOT_SET(Cell, 8, V)).
-define(IN10(Cell, V), ?IN9(Cell, V); 9 -> ?SLOT_SET(Cell, 9, V)).
-define(WITH_SLOT(Cell, Off, V),
        case Cell of
            ?SIZED(?OF1, Off, ?IN1(Cell, V));
            ?SIZED(?OF2, Off, ?IN2(Cell, V));
            ?SIZED(?OF3, Off, ?IN3(Cell, V));
            ?SIZED(?OF4, Off, ?IN4(Cell, V));
            ?SIZED(?OF5, Off, ?IN5(Cell, V));
            ?SIZED(?OF6, Off, ?IN6(Cell, V));
            ?SIZED(?OF7, Off, ?IN7(Cell, V));
            ?SIZED(?OF8, Off, ?IN8(Cell, V));
            ?SIZED(?OF9, Off, ?IN9(Cell, V));
            ?SIZED(?OF10, Off, ?IN10(Cell, V))
        end).

%% an object is often written to several times in a row, and then it is the cell that
%% the arena touched last
-define(SET_LAST(Cell),
        case ?CELLS(A) of
            ?ARENA(H, _, HotIx, Hot, WarmIx, Warm, Low, Shift, Root) ->
                Cells = ?ARENA(H, Cell, HotIx, Hot, WarmIx, Warm, Low, Shift, Root),
                N(V, St, F, L, A#agent{cells = Cells}, H, Cell, PastId1, Past1, C, ?RS);
            _ -> set_cell(V, St, ?ENV1, N, H, Cell)
        end).

%% the write that goes with ?OWN_SLOT. More than ?FEW_SLOTS are left to put, since the
%% call they take would have this save its arguments on the stack for all sizes
-define(OVER_SLOT,
        case Recv of
            H when ?IS_HANDLE(H) ->
                ?LOOK(H),
                case Near1 of
                    _ when ?OF_SHAPE(Near1, Seen), ?FEW_SLOTS(Near1) ->
                        Cell = ?WITH_SLOT(Near1, At, V),
                        ?SET_LAST(Cell);
                    _ -> put(V, St, ?ENV1, N, Pc, Out, Id, K, Recv)
                end;
            _ -> put(V, St, ?ENV, N, Pc, Out, Id, K, Recv)
        end).

-define(ONE_MORE(Cell, To, V),
        case Cell of
            {_, Proto, S1} -> {To, Proto, S1, V};
            {_, Proto, S1, S2} -> {To, Proto, S1, S2, V};
            {_, Proto, S1, S2, S3} -> {To, Proto, S1, S2, S3, V};
            {_, Proto, S1, S2, S3, S4} -> {To, Proto, S1, S2, S3, S4, V};
            {_, Proto, S1, S2, S3, S4, S5} -> {To, Proto, S1, S2, S3, S4, S5, V};
            {_, Proto} -> {To, Proto, V};
            _ -> ?SLOT_ADDED(Cell, To, V)
        end).

%% the next slot of an object of the shape Seen, which takes it to Next, unless what it
%% inherits has a say in that
-define(NEXT_SLOT,
        case Recv of
            H when ?IS_HANDLE(H) ->
                ?LOOK(H),
                case Near1 of
                    _ when ?OF_SHAPE(Near1, Seen), ?SHAPED_PROTO(Near1) =/= ?NONE ->
                        {?SOME, Above} = ?SHAPED_PROTO(Near1),
                        case (A#agent.store)#store.plain_write_protos of
                            #{Above := Memo} when ?LETS_WRITE(Memo, Id) ->
                                Cell = ?ONE_MORE(Near1, Next, V),
                                ?SET_LAST(Cell);
                            _ -> put(V, St, ?ENV1, N, Pc, Out, Id, K, Recv)
                        end;
                    _ -> put(V, St, ?ENV1, N, Pc, Out, Id, K, Recv)
                end;
            _ -> put(V, St, ?ENV, N, Pc, Out, Id, K, Recv)
        end).

%% §10.1.9.2 ordinary set. The value stays in T for whoever wants it, and Out
%% says whether N does
put_field(K, Hint, N, Pc) when ?IS_OP(N) -> put_top(K, Hint, N, Pc, c).

put_field_pop(K, Hint, N, Pc) when ?IS_OP(N) -> put_top(K, Hint, N, Pc, e).

put_top({_, Id, _} = K, {Seen, At}, N, Pc, Out) when ?HAS_SLOT(Seen, At) ->
    fun(V, [Recv | St], ?ENV) -> ?OVER_SLOT end;
put_top({_, Id, _} = K, {adds, Seen, Next}, N, Pc, Out) when is_integer(Seen) ->
    fun(V, [Recv | St], ?ENV) -> ?NEXT_SLOT end;
put_top({_, Id, _} = K, _, N, Pc, Out) when ?ID_IS_EXACT(Id) ->
    fun(T, [Recv | St], ?ENV) -> put_exact(T, St, ?ENV, N, Pc, Out, Id, K, Recv) end;
put_top({_, Id, _} = K, _, N, Pc, Out) ->
    fun(T, [Recv | St], ?ENV) -> put_hashed(T, St, ?ENV, N, Pc, Out, Id, K, Recv) end.

-compile({inline, [put/24]}).
put(V, St, ?ENV, N, Pc, Out, Id, K, Recv) when ?ID_IS_EXACT(Id) ->
    put_exact(V, St, ?ENV, N, Pc, Out, Id, K, Recv);
put(V, St, ?ENV, N, Pc, Out, Id, K, Recv) -> put_hashed(V, St, ?ENV, N, Pc, Out, Id, K, Recv).

-define(UNLESS_TDZ(X, Body),
        case X of
            js_tdz -> ?CORE:tdz(T, St, ?ENV, Pc);
            V -> Body
        end).
-define(PUT_FROM(Put, From, Recv),
        ?OP(?UNLESS_TDZ(From, Put(V, St, ?ENV, N, Pc, e, Id, K, Recv)))).
%% the object is nearly always this, and the value an early parameter
-define(PUT_LOCAL_LOCAL(Put),
        case {I, J} of
            {1, 2} -> ?PUT_FROM(Put, element(2, L), element(1, L));
            {1, 3} -> ?PUT_FROM(Put, element(3, L), element(1, L));
            {1, 4} -> ?PUT_FROM(Put, element(4, L), element(1, L));
            {1, _} -> ?PUT_FROM(Put, ?RD(J), element(1, L));
            _ -> ?PUT_FROM(Put, ?RD(J), ?RD(I))
        end).

%% built with nothing in T
put_local_field(local, I, J, {_, Id, _} = K, {Seen, At}, N, Pc)
  when ?IS_OP(N), ?HAS_SLOT(Seen, At), ?IS_PLACE(I), ?IS_PLACE(J) ->
    Out = e,
    ?FN -> ?UNLESS_TDZ(?RD(J), begin Recv = ?RD(I), ?OVER_SLOT end) end;
put_local_field(const, I, V, {_, Id, _} = K, {Seen, At}, N, Pc)
  when ?IS_OP(N), ?HAS_SLOT(Seen, At), ?IS_PLACE(I) ->
    Out = e,
    ?FN ->
        Recv = ?RD(I),
        ?OVER_SLOT
    end;
put_local_field(local, I, J, {_, Id, _} = K, {adds, Seen, Next}, N, Pc)
  when ?IS_OP(N), is_integer(Seen), ?IS_PLACE(I), ?IS_PLACE(J) ->
    Out = e,
    ?FN -> ?UNLESS_TDZ(?RD(J), begin Recv = ?RD(I), ?NEXT_SLOT end) end;
put_local_field(const, I, V, {_, Id, _} = K, {adds, Seen, Next}, N, Pc)
  when ?IS_OP(N), is_integer(Seen), ?IS_PLACE(I) ->
    Out = e,
    ?FN ->
        Recv = ?RD(I),
        ?NEXT_SLOT
    end;
put_local_field(local, I, J, {_, Id, _} = K, _, N, Pc)
  when ?IS_OP(N), ?ID_IS_EXACT(Id), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?PUT_LOCAL_LOCAL(put_exact);
put_local_field(local, I, J, {_, Id, _} = K, _, N, Pc) when ?IS_OP(N), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?PUT_LOCAL_LOCAL(put_hashed);
put_local_field(const, 1, V, {_, Id, _} = K, _, N, Pc) when ?IS_OP(N), ?ID_IS_EXACT(Id) ->
    ?FN -> put_exact(V, St, ?ENV, N, Pc, e, Id, K, element(1, L)) end;
put_local_field(const, I, V, {_, Id, _} = K, _, N, Pc)
  when ?IS_OP(N), ?ID_IS_EXACT(Id), ?IS_PLACE(I) ->
    ?FN -> put_exact(V, St, ?ENV, N, Pc, e, Id, K, ?RD(I)) end;
put_local_field(const, I, V, {_, Id, _} = K, _, N, Pc) when ?IS_OP(N), ?IS_PLACE(I) ->
    ?FN -> put_hashed(V, St, ?ENV, N, Pc, e, Id, K, ?RD(I)) end.

-define(FILLING(This, Slots, Unset),
        ?FN ->
            case F#frame.return_to of
                Saved when element(#saved_frame.expects, Saved) =/= any_value ->
                    case Slots of
                        Unset -> ?GO(OneByOne, T, St);
                        Filled -> fill(T, St, ?ENV, OneByOne, N, This, Ids, Shape, Filled)
                    end;
                _ -> ?GO(OneByOne, T, St)
            end
        end).
-define(SET(V), V =/= js_tdz).

%% the writes a constructor opens with, made at once when they find the object
%% as new. built with nothing in T
first_fields(1, Ids, [2, 3], Shape, OneByOne, N) when ?IS_OP(OneByOne), ?IS_OP(N) ->
    ?FILLING(element(1, L), {element(2, L), element(3, L)},
             {V1, V2} when not (?SET(V1) andalso ?SET(V2)));
first_fields(1, Ids, [2, 3, 4], Shape, OneByOne, N) when ?IS_OP(OneByOne), ?IS_OP(N) ->
    ?FILLING(element(1, L), {element(2, L), element(3, L), element(4, L)},
             {V1, V2, V3} when not (?SET(V1) andalso ?SET(V2) andalso ?SET(V3)));
first_fields(I, Ids, Sources, Shape, OneByOne, N)
  when ?IS_OP(OneByOne), ?IS_OP(N), ?IS_PLACE(I) ->
    %% the object with its constants
    Cell = list_to_tuple([Shape, none | [case From of {V} -> V; _ -> none end || From <- Sources]]),
    %% and the places of the others, without lists:enumerate, which atomvm lacks
    Places = lists:seq(3, length(Sources) + 2),
    case [Other || {_, J} = Other <- lists:zip(Places, Sources), is_integer(J)] of
        [] ->
            Made = {made, Cell},
            ?FILLING(?RD(I), Made, {});
        [{At, J}] when ?IS_PLACE(J), is_integer(At), 3 =< At, At < 64 ->
            ?FILLING(?RD(I),
                     case ?RD(J) of
                         js_tdz -> unset;
                         V -> {made, setelement(At, Cell, V)}
                     end, unset);
        [{At1, J1}, {At2, J2}] when ?IS_PLACE(J1), ?IS_PLACE(J2), is_integer(At1), 3 =< At1,
                                    At1 < 64, is_integer(At2), 3 =< At2, At2 < 64 ->
            ?FILLING(?RD(I),
                     case {?RD(J1), ?RD(J2)} of
                         {V1, V2} when ?SET(V1), ?SET(V2) ->
                             {made, setelement(At1, setelement(At2, Cell, V2), V1)};
                         _ -> unset
                     end, unset);
        _ -> ?FILLING(?RD(I), gather(Sources, L, ?RS, []), unset)
    end.

gather([{V} | Sources], L, ?RS, Acc) -> gather(Sources, L, ?RS, [V | Acc]);
gather([J | Sources], L, ?RS, Acc) ->
    case ?RD(J) of
        js_tdz -> unset;
        V -> gather(Sources, L, ?RS, [V | Acc])
    end;
gather([], _, _, _, _, _, _, _, _, _, Acc) -> lists:reverse(Acc).

fill(T, St, ?ENV, OneByOne, N, H, Ids, Shape, Values) when ?IS_HANDLE(H) ->
    ?LOOK(H),
    case Near1 of
        %% what it inherits has no say in the fields of its class
        {{0, _}, Proto} when Ids =:= [] ->
            set_cell(T, St, ?ENV1, N, H, filled(Shape, Proto, Values));
        {{0, _}, {?SOME, P} = Proto} ->
            case (A#agent.store)#store.plain_write_protos of
                #{P := nil} ->
                    set_cell(T, St, ?ENV1, N, H, filled(Shape, Proto, Values));
                #{P := Memo} ->
                    case lists:any(fun(Id) -> ?IN_MAP(Id, Memo) end, Ids) of
                        true -> ?GO(OneByOne, T, St);
                        false -> set_cell(T, St, ?ENV1, N, H, filled(Shape, Proto, Values))
                    end;
                _ -> ?GO(OneByOne, T, St)
            end;
        _ -> ?GO(OneByOne, T, St)
    end;
fill(T, St, ?ENV, OneByOne, _, _, _, _, _) -> ?GO(OneByOne, T, St).

-compile({inline, [filled/3]}).
filled(_, Proto, {made, Cell}) -> setelement(2, Cell, Proto);
filled(Shape, Proto, {V1, V2}) -> {Shape, Proto, V1, V2};
filled(Shape, Proto, {V1, V2, V3}) -> {Shape, Proto, V1, V2, V3};
filled(Shape, Proto, Values) -> list_to_tuple([Shape, Proto | Values]).

-define(PUT(Name, ShapeKey, Step),
Name(V, St, ?ENV, N, Pc, Out, Id, K, Recv) ->
    case Recv of
        H when ?IS_HANDLE(H) ->
            ?LOOK(H),
            case Near1 of
                _ when ?IS_SHAPED(Near1) ->
                    case ?HELD_SHAPE(Near1) of
                        {_, #{Id := {SK, Off}}} when ShapeKey ->
                            put_slot(V, St, ?ENV1, N, H, Off);
                        {Shape, _} ->
                            add_slot(V, St, ?ENV1, N, Pc, Out, Id, K, Recv, Shape, Step);
                        {_, #{Id := {SK, Off}}, Integrity, _}
                          when Integrity =/= ?FROZEN, ShapeKey ->
                            put_slot(V, St, ?ENV1, N, H, Off);
                        _ -> put_general(V, St, ?ENV1, N, Pc, Out, K, Recv)
                    end;
                _ -> put_general(V, St, ?ENV1, N, Pc, Out, K, Recv)
            end;
        _ -> put_general(V, St, ?ENV, N, Pc, Out, K, Recv)
    end).

?PUT(put_exact, true, Id).
?PUT(put_hashed, ?SAME_KEY, ?KEY_TEXT(K)).

%% Near is the cell at H
put_slot(V, St, ?ENV, N, H, Off) ->
    Cell = if
        ?FEW_SLOTS(Near) -> ?WITH_SLOT(Near, Off, V);
        true -> ?SLOT_SET(Near, Off, V)
    end,
    set_cell(V, St, ?ENV, N, H, Cell).

%% along a transition already taken, under a prototype known not to interfere. Near
%% is the cell at H
add_slot(V, St, ?ENV, N, Pc, Out, Id, K, Recv, Shape, Step) ->
    case {?SHAPED_PROTO(Near), A#agent.store} of
        {{?SOME, P},
         #store{shapes = #{Shape := {?SHAPE_TAG, _, _, #{Step := To}, _, _, _}},
                plain_write_protos = Memos}} when is_tuple(To) ->
            case Memos of
                #{P := Memo} when ?LETS_WRITE(Memo, Id) ->
                    set_cell(V, St, ?ENV, N, Recv, ?ONE_MORE(Near, To, V));
                _ -> put_general(V, St, ?ENV, N, Pc, Out, K, Recv)
            end;
        _ -> put_general(V, St, ?ENV, N, Pc, Out, K, Recv)
    end.

put_general(V, St, ?ENV, N, Pc, Out, K, Recv) ->
    case arc_interp_prop_ffi:put_field(A, Recv, K, V, true) of
        miss when Recv =:= js_tdz -> ?CORE:tdz(V, St, ?ENV, Pc);
        miss ->
            case arc_rt_accessors_ffi:find(A, Recv, K) of
                %% what a setter returns lands in T, where nothing looks for it
                {accessor, _, {?SOME, Setter}} when Out =:= e ->
                    ?CALLS:call_at(Setter, St, ?ENV, N, Pc, [V], Recv);
                {accessor, _, {?SOME, Setter}} ->
                    ?CALLS:call_at(Setter, [V | St], ?ENV, popping(N), Pc, [V], Recv);
                _ ->
                    Op = case Out of
                        e -> {put_field_pop, K};
                        _ -> {put_field, K}
                    end,
                    case ?PROXY:behind(A, Recv) of
                        none -> ?CORE:via(Op, [V, Recv | St], ?ENV, N, Pc, Out);
                        Behind ->
                            ?PROXY:put(V, St, ?ENV, N, Pc, Out, K, Recv, Op, [V, Recv | St], Behind)
                    end
            end;
        A1 -> ?GO(N, V, St, A1)
    end.

%% goes on without what T has
popping(N) -> fun(_, [V | St], ?ENV) -> ?GO(N, V, St) end.

%% gives Recv a slot with V in it, along a transition already taken, and leaves Recv
%% in T
-define(DEFINE_SLOT(Step, Missed),
        case A#agent.store of
            #store{shapes = #{?SHAPE_ID(Near1) := {?SHAPE_TAG, _, _, #{Step := To}, _, _, _}}}
              when is_tuple(To) ->
                set_cell(Recv, St, ?ENV1, N, Recv, ?ONE_MORE(Near1, To, V));
            _ -> Missed
        end).

%% §7.3.5 CreateDataProperty of a field of a class
define_field({_, Id, _} = K, N, Pc) when ?IS_OP(N) ->
    Step = ?SHAPE_STEP(K),
    fun(V, [Recv | St], ?ENV) ->
        ?LOOK(Recv),
        case Near1 of
            _ when ?IS_SHAPED(Near1), not ?IN_MAP(Id, ?OFFSETS(Near1)) ->
                ?DEFINE_SLOT(Step, field(V, St, ?ENV1, N, Pc, K, Recv));
            _ -> field(V, St, ?ENV1, N, Pc, K, Recv)
        end
    end.

%% the same of a constant, on what a local holds. Built with nothing in T, and what it
%% leaves there is for nobody
define_local_field(I, V, K, {adds, Seen, Next}, N, Pc)
  when ?IS_OP(N), ?IS_PLACE(I), is_integer(Seen) ->
    ?FN ->
        Recv = ?RD(I),
        ?LOOK(Recv),
        case Near1 of
            _ when ?OF_SHAPE(Near1, Seen) ->
                H = Recv,
                Cell = ?ONE_MORE(Near1, Next, V),
                ?SET_LAST(Cell);
            _ -> define(V, St, ?ENV1, N, Pc, K, Recv)
        end
    end;
define_local_field(I, V, K, _, N, Pc) when ?IS_OP(N), ?IS_PLACE(I) ->
    ?FN ->
        Recv = ?RD(I),
        ?LOOK(Recv),
        define(V, St, ?ENV1, N, Pc, K, Recv)
    end.

%% Near is the cell at Recv
define(V, St, ?ENV, N, Pc, {_, Id, _} = K, Recv) ->
    case Near of
        _ when ?IS_SHAPED(Near), not ?IN_MAP(Id, ?OFFSETS(Near)) ->
            Step = ?SHAPE_STEP(K),
            ?STAY,
            ?DEFINE_SLOT(Step, field(V, St, ?ENV, N, Pc, K, Recv));
        _ -> field(V, St, ?ENV, N, Pc, K, Recv)
    end.

field(V, St, ?ENV, N, Pc, K, Recv) ->
    case arc_interp_prop_ffi:define_field(A, Recv, K, V) of
        miss -> ?CORE:via({define_field, K}, [V, Recv | St], ?ENV, N, Pc, c);
        A1 -> ?GO(N, Recv, St, A1)
    end.

%% §7.3.30 PrivateGet, by the private name in T. No other key has its id
get_private(N, Pc) when ?IS_OP(N) ->
    fun(K, [Recv | St], ?ENV) ->
        private(K, St, ?ENV, N, Pc, get_private_field_dyn, Recv)
    end.

get_private_keep(N, Pc) when ?IS_OP(N) ->
    fun(K, [Recv | _] = St, ?ENV) ->
        private(K, St, ?ENV, N, Pc, get_private_field_dyn_keep, Recv)
    end.

private({?KEY_PRIVATE, Id, _} = K, St, ?ENV, N, Pc, Op, Recv) when ?IS_HANDLE(Recv) ->
    ?LOOKING(Recv, case Near1 of
                    _ when ?IS_SHAPED(Near1) ->
                        case ?OFFSETS(Near1) of
                            #{Id := {_, Off}} -> ?GO1(N, ?SLOT(Near1, Off), St);
                            _ -> private_missed(K, St, ?ENV1, N, Pc, Op, Recv)
                        end;
                    {?SOBJECT_TAG, _, _, #{Id := {_, V, _}}, _, _} -> ?GO1(N, V, St);
                    {?SOBJECT_TAG, _, _,
                     #{Id := {_, {?ACCESSORPROPERTY_TAG, {?SOME, Getter}, _, _, _, _}}}, _, _} ->
                        ?CALLS:call_at(Getter, St, ?ENV1, N, Pc, [], Recv);
                    _ -> private_missed(K, St, ?ENV1, N, Pc, Op, Recv)
                end);
private(K, St, ?ENV, N, Pc, Op, Recv) -> private_missed(K, St, ?ENV, N, Pc, Op, Recv).

private_missed(K, St, ?ENV, N, Pc, get_private_field_dyn, Recv) ->
    ?CORE:via(get_private_field_dyn, [K, Recv | St], ?ENV, N, Pc, c);
private_missed(K, St, ?ENV, N, Pc, Op, _) -> ?CORE:via(Op, [K | St], ?ENV, N, Pc, c).

%% §7.3.31 PrivateSet. A method is there as another kind of key
put_private(N, Pc) when ?IS_OP(N) ->
    fun(K, [V, Recv | St], ?ENV) -> put_private(K, St, ?ENV, N, Pc, V, Recv) end.

put_private({?KEY_PRIVATE, Id, _} = K, St, ?ENV, N, Pc, V, Recv) when ?IS_HANDLE(Recv) ->
    ?LOOK(Recv),
    case Near1 of
        _ when ?IS_SHAPED(Near1) ->
            case ?OFFSETS(Near1) of
                #{Id := {{?KEY_PRIVATE, _, _}, Off}} -> put_slot(V, St, ?ENV1, N, Recv, Off);
                _ -> ?CORE:via(put_private_field_dyn, [K, V, Recv | St], ?ENV1, N, Pc, c)
            end;
        {?SOBJECT_TAG, Kind, Proto,
         #{Id := {Text, _, Meta}} = Props, Els, Extensible}
          when ?IS_WRITABLE(Meta), (is_tuple(Kind) orelse Kind =:= ?ORDINARY) ->
            set_cell(V, St, ?ENV1, N, Recv,
                     {?SOBJECT_TAG, Kind, Proto, Props#{Id := {Text, V, Meta}}, Els, Extensible});
        _ -> ?CORE:via(put_private_field_dyn, [K, V, Recv | St], ?ENV1, N, Pc, c)
    end;
put_private(K, St, ?ENV, N, Pc, V, Recv) ->
    ?CORE:via(put_private_field_dyn, [K, V, Recv | St], ?ENV, N, Pc, c).

%% §7.3.28 PrivateFieldAdd
define_private(N, Pc) when ?IS_OP(N) ->
    fun(V, [K, Recv | St], ?ENV) -> define_private(V, St, ?ENV, N, Pc, K, Recv) end.

define_private(V, St, ?ENV, N, Pc, {?KEY_PRIVATE, Id, _} = K, Recv) when ?IS_HANDLE(Recv) ->
    ?LOOK(Recv),
    case Near1 of
        _ when ?IS_SHAPED(Near1), not ?IN_MAP(Id, ?OFFSETS(Near1)) ->
            ?DEFINE_SLOT(Id, ?CORE:via(define_private_field, [V, K, Recv | St], ?ENV1, N, Pc, c));
        _ ->
            case arc_interp_prop_ffi:private_define(A, Recv, K, V) of
                miss -> ?CORE:via(define_private_field, [V, K, Recv | St], ?ENV1, N, Pc, c);
                A1 -> ?GO(N, Recv, St, A1)
            end
    end;
define_private(V, St, ?ENV, N, Pc, K, Recv) ->
    ?CORE:via(define_private_field, [V, K, Recv | St], ?ENV, N, Pc, c).

%% §7.3.29 PrivateMethodOrAccessorAdd of a method
define_private_method(N, Pc) when ?IS_OP(N) ->
    fun(V, [K, Recv | St], ?ENV) -> define_private_method(V, St, ?ENV, N, Pc, K, Recv) end.

define_private_method(V, St, ?ENV, N, Pc, {?KEY_PRIVATE, Id, _} = K, Recv) when ?IS_HANDLE(Recv) ->
    ?LOOK(Recv),
    case Near1 of
        _ when ?IS_SHAPED(Near1), not ?IN_MAP(Id, ?OFFSETS(Near1)) ->
            ?DEFINE_SLOT(Id, ?CORE:via(define_private_method, [V, K, Recv | St], ?ENV1, N, Pc, c));
        _ -> ?CORE:via(define_private_method, [V, K, Recv | St], ?ENV1, N, Pc, c)
    end;
define_private_method(V, St, ?ENV, N, Pc, K, Recv) ->
    ?CORE:via(define_private_method, [V, K, Recv | St], ?ENV, N, Pc, c).

-define(IN_LEAF_SET(Leaf, H, Cell), (case ((H) band ?LEAF_MASK) + 1 of ?AT16(Leaf, Cell) end)).

%% arc_rt_arena_ffi:set/3, for a cell nothing is remembered of
-define(SET_CELL(Name, Hold),
Name(T, St, ?ENV, N, H, Cell) ->
    Hold,
    case ?CELLS(A) of
        ?ARENA(H, _, HotIx, Hot, WarmIx, Warm, Low, Shift, Root) ->
            Cells = ?ARENA(H, Cell, HotIx, Hot, WarmIx, Warm, Low, Shift, Root),
            ?GO1(N, T, St, A#agent{cells = Cells});
        ?ARENA(LastId, Last, HotIx, {?OF16} = Hot, WarmIx, Warm, Low, Shift, Root)
          when ?IS_CELL_ID(H), ?IS_CELL_ID(LastId), ?LEAF_NO(H) =:= HotIx ->
            Cells = ?ARENA(H, Cell, HotIx, ?IN_LEAF_SET(Hot, LastId, Last), WarmIx, Warm, Low,
                           Shift, Root),
            ?GO1(N, T, St, A#agent{cells = Cells});
        ?ARENA(LastId, Last, HotIx, {?OF16} = Hot, WarmIx, Warm, Low, Shift, Root)
          when ?IS_CELL_ID(H), ?IS_CELL_ID(LastId), ?LEAF_NO(H) =:= WarmIx ->
            Cells = ?ARENA(H, Cell, WarmIx, Warm, HotIx, ?IN_LEAF_SET(Hot, LastId, Last), Low,
                           Shift, Root),
            ?GO1(N, T, St, A#agent{cells = Cells});
        Cells -> ?GO1(N, T, St, A#agent{cells = arc_rt_arena_ffi:set(H, Cell, Cells)})
    end).
?SET_CELL(set_cell, ?BRING(H, Cell)).
%% a box is never Near, and leaves what is
?SET_CELL(set_box_cell, ?STAY).

%% pushes a handle to a new cell
-define(NEW_CELL(Name, Hold),
Name(_, St, ?ENV, N, Cell) when ?IS_OP(N) ->
    case A of
        #agent{cells = ?ARENA(LastId, Last, HotIx, {?OF16} = Hot, WarmIx, Warm, Low, Shift, Root),
               next_id = H}
          when ?IS_CELL_ID(H), ?IS_CELL_ID(LastId), ?LEAF_NO(H) =:= HotIx ->
            Cells = ?ARENA(H, Cell, HotIx, ?IN_LEAF_SET(Hot, LastId, Last), WarmIx, Warm, Low,
                           Shift, Root),
            Hold,
            ?GO1(N, H, St, A#agent{cells = Cells, next_id = H + 1});
        #agent{cells = Cells, next_id = H} ->
            Hold,
            ?GO1(N, H, St,
                 A#agent{cells = arc_rt_arena_ffi:set(H, Cell, Cells), next_id = H + 1})
    end).
?NEW_CELL(new_cell, ?BRING(H, Cell)).
%% a function is seldom looked at for its own sake
?NEW_CELL(new_function, ?STAY).

get_elem(N, Pc) when ?IS_OP(N) ->
    ?FN ->
        [Recv | St1] = St,
        elem(T, St1, ?ENV, N, Pc, Recv)
    end.

%% only an integer key is its own canonical key
get_elem_keep(N, Pc) when ?IS_OP(N) ->
    ?FN ->
        case St of
            [Recv | _] when ?IS_INT(T) -> elem(T, [T | St], ?ENV, N, Pc, Recv);
            [Recv | _] when is_binary(T) ->
                case arc_interp_prop_ffi:get_elem(A, Recv, T) of
                    miss -> ?CORE:via(get_elem_keep, [T | St], ?ENV, N, Pc, c);
                    V -> ?GO(N, V, [T | St])
                end;
            [Recv | _] ->
                case T of
                    {?KEY_SYMBOL, Id, _} when ?ID_IS_EXACT(Id) ->
                        get_exact(Recv, [T | St], ?ENV, N, Pc, Id, T);
                    _ -> ?CORE:via(get_elem_keep, [T | St], ?ENV, N, Pc, c)
                end
        end
    end.

get_elem_locals(I, J, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?PUSHING(S, elem(?RD_AT_ONCE(J), St, ?ENV, N, Pc, ?RD_AT_ONCE(I))).

get_elem_post_inc(I, J, S, N, Pc) when ?IS_OP(N), ?IS_PLACE(I), ?IS_PLACE(J) ->
    ?PUSHING(S, begin
        Recv = ?RD_AT_ONCE(I),
        case ?RD(J) of
            X when ?IS_INT(X), X < ?MAX_SAFE_INT, Recv =/= js_tdz ->
                Y = X + 1,
                case J of
                    ?IN_R0 ->
                        elem(X, St, F, L, A, ?NEAR, C, Y, R1, R2, R3, R4, R5, R6, R7, N, Pc, Recv);
                    ?IN_R1 ->
                        elem(X, St, F, L, A, ?NEAR, C, R0, Y, R2, R3, R4, R5, R6, R7, N, Pc, Recv);
                    ?IN_R2 ->
                        elem(X, St, F, L, A, ?NEAR, C, R0, R1, Y, R3, R4, R5, R6, R7, N, Pc, Recv);
                    ?IN_R3 ->
                        elem(X, St, F, L, A, ?NEAR, C, R0, R1, R2, Y, R4, R5, R6, R7, N, Pc, Recv);
                    ?IN_R4 ->
                        elem(X, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, Y, R5, R6, R7, N, Pc, Recv);
                    ?IN_R5 ->
                        elem(X, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, Y, R6, R7, N, Pc, Recv);
                    ?IN_R6 ->
                        elem(X, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, R5, Y, R7, N, Pc, Recv);
                    ?IN_R7 ->
                        elem(X, St, F, L, A, ?NEAR, C, R0, R1, R2, R3, R4, R5, R6, Y, N, Pc, Recv);
                    _ -> elem(X, St, F, setelement(J, L, Y), A, ?NEAR, C, ?RS, N, Pc, Recv)
                end;
            _ -> ?CORE:via_flushed(undefined, St, ?ENV, N, Pc, c)
        end
    end).

-define(UNLESS_HOLE(Expr, Found, Missed),
        case Expr of
            ?ELEMS_HOLE -> Missed;
            V -> Found
        end).

%% Found has the element at I as V
-define(READ_SLOT(I, Els, Found, Missed),
        case Els of
            {?VEC_TAG, _, _, _, HotIx, Hot} when I bsr 4 =:= HotIx ->
                ?UNLESS_HOLE(?IN_NODE(I, 0, Hot), Found, Missed);
            {?VEC_TAG, Size, Shift, Root, _, _} when I < Size ->
                case Shift of
                    4 -> ?UNLESS_HOLE(?IN_NODE(I, 0, ?IN_NODE(I, 4, Root)), Found, Missed);
                    8 ->
                        ?UNLESS_HOLE(?IN_NODE(I, 0, ?IN_NODE(I, 4, ?IN_NODE(I, 8, Root))),
                                     Found, Missed);
                    12 ->
                        ?UNLESS_HOLE(?IN_NODE(I, 0, ?IN_NODE(I, 4,
                                     ?IN_NODE(I, 8, ?IN_NODE(I, 12, Root)))), Found, Missed);
                    16 ->
                        ?UNLESS_HOLE(?IN_NODE(I, 0, ?IN_NODE(I, 4,
                                     ?IN_NODE(I, 8, ?IN_NODE(I, 12, ?IN_NODE(I, 16, Root))))),
                                     Found, Missed);
                    _ -> Missed
                end;
            {?VEC_TAG, _, _, _, _, _} -> Missed;
            %% past the end of the tuple fails the guard
            _ when element(I + 1, Els) =/= ?ELEMS_HOLE ->
                V = element(I + 1, Els),
                Found;
            _ -> Missed
        end).

%% An element that isn't a hole is what its index reads: only an array and arguments
%% have elements, none past their length, and an index that has a property has a hole
elem(Key, St, ?ENV, N, Pc, Recv) ->
    case Recv of
        H when ?IS_HANDLE(H), is_integer(Key), Key >= 0, Key =< ?MAX_ARRAY_INDEX ->
            ?LOOKING(H, case Near1 of
                {?SARRAY_TAG, Els, _} ->
                    ?READ_SLOT(Key, Els, ?GO1(N, V, St),
                               elem_missed(Key, St, ?ENV1, N, Pc, Recv));
                {?SOBJECT_TAG, _, _, _, {?ELEMS_DENSE, Els}, _} ->
                    ?READ_SLOT(Key, Els, ?GO1(N, V, St),
                               elem_missed(Key, St, ?ENV1, N, Pc, Recv));
                {?SOBJECT_TAG, _, _, _, {?ELEMS_SHIFTED, Off, Els}, _} ->
                    I = Off + Key,
                    ?READ_SLOT(I, Els, ?GO1(N, V, St),
                               elem_missed(Key, St, ?ENV1, N, Pc, Recv));
                {?SARGUMENTS_TAG, Els, _, _} ->
                    ?READ_SLOT(Key, Els, ?GO1(N, V, St),
                               elem_missed(Key, St, ?ENV1, N, Pc, Recv));
                {?STYPEDARRAY_TAG, _, _, _, _, _} = View ->
                    typed_elem(Key, St, ?ENV1, N, Pc, Recv, View);
                {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, _, _, _,
                 _} ->
                    typed_elem(Key, St, ?ENV1, N, Pc, Recv,
                               ?WITHOUT_PROPERTIES(Buf, Kind, Offset, Len));
                _ -> elem_missed(Key, St, ?ENV1, N, Pc, Recv)
            end);
        _ -> elem_general(Key, St, ?ENV, N, Pc, Recv)
    end.

%% what isn't in its place, which is most often because there is no such element
elem_missed(Key, St, ?ENV, N, Pc, Recv) ->
    case Near of
        {?SARRAY_TAG, {?VEC_TAG, Size, Shift, _, _, _} = Els, {?SOME, P}}
          when Shift > 16, Key < Size ->
            case arc_tree_array_ffi:get_or_hole(Key, Els) of
                ?ELEMS_HOLE -> elem_lacking(Key, St, ?ENV, N, Pc, Recv, P);
                V -> ?GO(N, V, St)
            end;
        {?SARRAY_TAG, _, {?SOME, P}} -> elem_lacking(Key, St, ?ENV, N, Pc, Recv, P);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length}, {?SOME, P}, _, _, _} when Key >= Length ->
            elem_lacking(Key, St, ?ENV, N, Pc, Recv, P);
        {?SOBJECT_TAG, Kind, {?SOME, P}, Props, Els, _}
          when element(1, Kind) =:= ?ARRAYOBJ_TAG; ?IS_PLAIN_KIND(Kind) ->
            case Els of
                {?ELEMS_SPARSE, #{Key := V}} -> ?GO(N, V, St);
                %% a deep one may have it
                {_, {?VEC_TAG, _, Shift, _, _, _}} when Shift > 16 ->
                    elem_general(Key, St, ?ENV, N, Pc, Recv);
                {_, _, {?VEC_TAG, _, Shift, _, _, _}} when Shift > 16 ->
                    elem_general(Key, St, ?ENV, N, Pc, Recv);
                _ when Props =/= #{}, ?IN_MAP(?INDEX_SLOT(Key), Props) ->
                    elem_general(Key, St, ?ENV, N, Pc, Recv);
                _ -> elem_lacking(Key, St, ?ENV, N, Pc, Recv, P)
            end;
        %% a shape holds names only, and no name spells an index
        _ when ?IS_SHAPED(Near) ->
            case ?SHAPED_PROTO(Near) of
                {?SOME, P} -> elem_lacking(Key, St, ?ENV, N, Pc, Recv, P);
                _ -> elem_general(Key, St, ?ENV, N, Pc, Recv)
            end;
        _ -> elem_general(Key, St, ?ENV, N, Pc, Recv)
    end.

%% Recv has no element Key of its own, and P is its prototype
elem_lacking(Key, St, ?ENV, N, Pc, Recv, P) ->
    case element(?CALLEES_INDEXLESS, ?CALLEES(A)) of
        {_, P} -> ?GO(N, undefined, St);
        {P, _} ->
            case arena_get(P, ?CELLS(A)) of
                {?SOBJECT_TAG, {?ARRAYOBJ_TAG, 0}, _, _, _, _} -> ?GO(N, undefined, St);
                _ -> elem_general(Key, St, ?ENV, N, Pc, Recv)
            end;
        {none, _} ->
            A1 = arc_interp_prop_ffi:knowing_indexless(A, P),
            elem_general(Key, St, F, L, A1, ?NEAR, C, ?RS, N, Pc, Recv);
        _ -> elem_general(Key, St, ?ENV, N, Pc, Recv)
    end.

%% what a map or a set has under K, see arc_ordered_entries_ffi
-define(HELD_BY(K, Form, Entries),
        case map_get(K, Entries) of
            {_, InOrder} when Form =:= ?ORDERED_TAG -> InOrder;
            Alone -> Alone
        end).

%% the next step of a for-of over the values of an array, when that is to go on
next_value(Record, St, ?ENV, Site, Done) ->
    {?ARC_ITER, H, I, _, _} = Record,
    ?LOOKING(H, case Near1 of
        {?SARRAY_TAG, Els, _}
          when is_integer(I), 0 =< I, I =< ?MAX_ARRAY_INDEX ->
            ?READ_SLOT(I, Els, ?GO1(?NEXT, V, [setelement(3, Record, I + 1) | St]),
                       ?CORE:iterator_next(Record, St, ?ENV1, Site, Done));
        _ -> next_held(Record, St, ?ENV1, Site, Done)
    end).

%% the next number of a typed array that an array's own iterator walks
next_number(Record, St, ?ENV, Site, Done, {_, Buf, Kind, Offset, Len, _}) ->
    ?LOOK(Buf),
    case arc_rt_buffer_ffi:element_at(?STORAGE_IN(Near1), Kind, Offset, Len, element(3, Record)) of
        miss -> ?CORE:iterator_next(Record, St, ?ENV1, Site, Done);
        V -> ?GO1(?NEXT, V, [setelement(3, Record, element(3, Record) + 1) | St])
    end.

%% in a function of its own, so that a loop over an array has one tag to check
next_held(Record, St, ?ENV, Site, Done) ->
    case Near of
        {?SOBJECT_TAG, {Tag, Few}, _, _, _, _}
          when Tag =:= ?SETOBJ_TAG, ?IS_FEW(Few); Tag =:= ?MAPOBJ_TAG, ?IS_FEW(Few) ->
            I = max(element(3, Record) - ?FEW_BASE(Few), 0),
            case I < ?FEW_SLOT_COUNT(Few) andalso ?FEW_KEY(I, Few) =/= ?ELEMS_HOLE of
                true ->
                    ?GO(?NEXT, ?FEW_VALUE(I, Few),
                        [setelement(3, Record, ?FEW_BASE(Few) + I + 1) | St]);
                false -> ?CORE:iterator_next(Record, St, ?ENV, Site, Done)
            end;
        {?SOBJECT_TAG, {Tag, {Form, Entries, Order, _, First, Base}}, _, _, _, _}
          when Tag =:= ?SETOBJ_TAG; Tag =:= ?MAPOBJ_TAG ->
            I = max(element(3, Record), First) - Base,
            ?READ_SLOT(I, Order,
                       ?GO(?NEXT, ?HELD_BY(V, Form, Entries),
                           [setelement(3, Record, Base + I + 1) | St]),
                       ?CORE:iterator_next(Record, St, ?ENV, Site, Done));
        {?SARGUMENTS_TAG, Els, _, _}
          when is_integer(element(3, Record)), 0 =< element(3, Record),
               element(3, Record) =< ?MAX_ARRAY_INDEX ->
            I = element(3, Record),
            ?READ_SLOT(I, Els, ?GO(?NEXT, V, [setelement(3, Record, I + 1) | St]),
                       ?CORE:iterator_next(Record, St, ?ENV, Site, Done));
        {?STYPEDARRAY_TAG, Buf, _, _, _, _} = View when ?IS_HANDLE(Buf) ->
            next_number(Record, St, ?ENV, Site, Done, View);
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, {?ELEMS_SHIFTED, Off, Els}, _}
          when is_integer(element(3, Record)), 0 =< element(3, Record),
               element(3, Record) =< ?MAX_ARRAY_INDEX ->
            I = Off + element(3, Record),
            ?READ_SLOT(I, Els,
                       ?GO(?NEXT, V, [setelement(3, Record, element(3, Record) + 1) | St]),
                       ?CORE:iterator_next(Record, St, ?ENV, Site, Done));
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, {?ELEMS_DENSE, Els}, _}
          when is_integer(element(3, Record)), 0 =< element(3, Record),
               element(3, Record) =< ?MAX_ARRAY_INDEX ->
            I = element(3, Record),
            ?READ_SLOT(I, Els, ?GO(?NEXT, V, [setelement(3, Record, I + 1) | St]),
                       ?CORE:iterator_next(Record, St, ?ENV, Site, Done));
        _ -> ?CORE:iterator_next(Record, St, ?ENV, Site, Done)
    end.

%% the same for what goes on with {iter_pair, key, value}
next_entry(Record, St, ?ENV, Site, Done) ->
    {?ARC_ITER, H, From, _, _} = Record,
    ?LOOKING(H, case Near1 of
        {?SOBJECT_TAG, {?MAPOBJ_TAG, Few}, _, _, _, _} when ?IS_FEW(Few) ->
            I = max(From - ?FEW_BASE(Few), 0),
            case I < ?FEW_SLOT_COUNT(Few) andalso ?FEW_KEY(I, Few) of
                K when K =/= false, K =/= ?ELEMS_HOLE ->
                    ?GO1(?NEXT, {iter_pair, arc_rt_val_ffi:map_key_value(K), ?FEW_VALUE(I, Few)},
                         [setelement(3, Record, ?FEW_BASE(Few) + I + 1) | St]);
                _ -> ?CORE:next_pair(Record, St, ?ENV1, Site, Done)
            end;
        {?SOBJECT_TAG, {?MAPOBJ_TAG, {Form, Entries, Order, _, First, Base}}, _, _, _, _} ->
            I = max(From, First) - Base,
            ?READ_SLOT(I, Order,
                       ?GO1(?NEXT, {iter_pair, arc_rt_val_ffi:map_key_value(V),
                                    ?HELD_BY(V, Form, Entries)},
                            [setelement(3, Record, Base + I + 1) | St]),
                       ?CORE:next_pair(Record, St, ?ENV1, Site, Done));
        _ -> ?CORE:next_pair(Record, St, ?ENV1, Site, Done)
    end).

%% where the element Key of a typed array is in its buffer and where the array ends
-define(FIND_ELEMENT,
        case Kind of
            uint8_kind -> Off = Offset + Key, End = Offset + Len;
            uint16_kind -> Off = Offset + Key * 2, End = Offset + Len * 2;
            _ -> Off = Offset + (Key bsl ?SIZE_BITS(Kind)), End = Offset + (Len bsl ?SIZE_BITS(Kind))
        end).

typed_elem(Key, St, ?ENV, N, Pc, Recv, {_, Buf, Kind, Offset, Len, _})
  when ?IS_HANDLE(Buf) ->
    ?LOOK(Buf),
    case arc_rt_buffer_ffi:element_at(?STORAGE_IN(Near1), Kind, Offset, Len, Key) of
        miss -> elem_general(Key, St, ?ENV1, N, Pc, Recv);
        V -> ?GO1(N, V, St)
    end.

elem_general(Key, St, ?ENV, N, _, Recv)
  when is_binary(Recv), is_integer(Key), Key >= 0, Key < byte_size(Recv) ->
    <<_:Key/binary, Code, _/binary>> = Recv,
    ?GO(N, <<Code>>, St);
elem_general({?KEY_SYMBOL, Id, _} = K, St, ?ENV, N, Pc, Recv) when ?ID_IS_EXACT(Id) ->
    get_exact(Recv, St, ?ENV, N, Pc, Id, K);
elem_general(Key, St, ?ENV, N, Pc, Recv) ->
    case arc_interp_prop_ffi:get_elem(A, Recv, Key) of
        miss when Recv =:= js_tdz; Key =:= js_tdz -> ?CORE:tdz(Key, St, ?ENV, Pc);
        miss ->
            Operands = [Key, Recv | St],
            case by_proxy(A, Recv, Key) of
                {K, Behind} -> ?PROXY:get(Recv, St, ?ENV, N, Pc, K, get_elem, Operands, Behind);
                none ->
                    case by_accessor(A, Recv, Key) of
                        {accessor, {?SOME, Getter}, _} ->
                            ?CALLS:call_at(Getter, St, ?ENV, N, Pc, [], Recv);
                        _ -> ?CORE:via(get_elem, Operands, ?ENV, N, Pc, c)
                    end
            end;
        V -> ?GO(N, V, St)
    end.

by_accessor(A, Recv, Key) ->
    case arc_rt_val_ffi:property_key_of(Key) of
        {_, _, _} = K -> arc_rt_accessors_ffi:find(A, Recv, K);
        _ -> no_accessor
    end.

%% what Key is to a proxy, and what the proxy is for
by_proxy(A, Recv, Key) ->
    case ?PROXY:behind(A, Recv) of
        none -> none;
        Behind ->
            case arc_rt_val_ffi:property_key_of(Key) of
                miss -> none;
                K -> {K, Behind}
            end
    end.

put_elem(N, Pc) when ?IS_OP(N) ->
    fun(T, [Key, Recv | St], ?ENV) -> put_elem(T, St, ?ENV, N, Pc, c, Key, Recv) end.

put_elem_pop(N, Pc) when ?IS_OP(N) ->
    fun(T, [Key, Recv | St], ?ENV) -> put_elem(T, St, ?ENV, N, Pc, e, Key, Recv) end.

%% over a value already there
put_elem(V, St, ?ENV, N, Pc, Out, Key, Recv) ->
    case Recv of
        H when ?IS_HANDLE(H), is_integer(Key), Key >= 0, Key =< ?MAX_ARRAY_INDEX ->
            ?LOOK(H),
            case Near1 of
                {?SARRAY_TAG, Items, Proto} ->
                    case Items of
                        {?VEC_TAG, Size, Shift, Root, HotIx, {?OF16} = Hot}
                          when Key bsr 4 =:= HotIx, ?IN_NODE(Key, 0, Hot) =/= ?ELEMS_HOLE ->
                            Items1 = {?VEC_TAG, Size, Shift, Root, HotIx,
                                      ?IN_LEAF_SET(Hot, Key, V)},
                            set_cell(V, St, ?ENV1, N, H, {?SARRAY_TAG, Items1, Proto});
                        {?VEC_TAG, _, _, _, _, _} ->
                            case arc_tree_array_ffi:overwrite(Key, V, Items) of
                                hole -> fill_elem(V, St, ?ENV1, N, Pc, Out, Key, Recv);
                                Items1 ->
                                    set_cell(V, St, ?ENV1, N, H, {?SARRAY_TAG, Items1, Proto})
                            end;
                        _ when element(Key + 1, Items) =/= ?ELEMS_HOLE ->
                            set_cell(V, St, ?ENV1, N, H,
                                     {?SARRAY_TAG, setelement(Key + 1, Items, V), Proto});
                        _ -> fill_elem(V, St, ?ENV1, N, Pc, Out, Key, Recv)
                    end;
                {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _} = Kind, Proto, Props,
                 {?ELEMS_SHIFTED, Off, Els}, true} ->
                    case arc_tree_array_ffi:overwrite(Off + Key, V, Els) of
                        hole -> put_elem_general(V, St, ?ENV1, N, Pc, Out, Key, Recv);
                        Els1 ->
                            set_cell(V, St, ?ENV1, N, H,
                                     {?SOBJECT_TAG, Kind, Proto, Props,
                                      {?ELEMS_SHIFTED, Off, Els1}, true})
                    end;
                {?SOBJECT_TAG, {?ARRAYOBJ_TAG, _}, _, _, _, true} ->
                    fill_elem(V, St, ?ENV1, N, Pc, Out, Key, Recv);
                {?SARGUMENTS_TAG, Items, Callee, Shared} ->
                    case arc_tree_array_ffi:overwrite(Key, V, Items) of
                        hole -> put_elem_general(V, St, ?ENV1, N, Pc, Out, Key, Recv);
                        Items1 ->
                            set_cell(V, St, ?ENV1, N, H,
                                     {?SARGUMENTS_TAG, Items1, Callee, Shared})
                    end;
                {?STYPEDARRAY_TAG, _, _, _, _, _} = View ->
                    put_typed_elem(V, St, ?ENV1, N, Pc, Out, Key, Recv, View);
                {?SOBJECT_TAG, {?TYPEDARRAYOBJ_TAG, Buf, Kind, Offset, {?SOME, Len}}, _, _, _,
                 _} ->
                    put_typed_elem(V, St, ?ENV1, N, Pc, Out, Key, Recv,
                                   ?WITHOUT_PROPERTIES(Buf, Kind, Offset, Len));
                _ -> put_elem_general(V, St, ?ENV1, N, Pc, Out, Key, Recv)
            end;
        _ -> put_elem_general(V, St, ?ENV, N, Pc, Out, Key, Recv)
    end.

-define(NO_INDEX_ABOVE(P),
        ?IN_MAP(P, A#agent.store#store.meta#store_meta.plain_index_protos)).

%% in a hole of an array or behind its end, when the prototypes are known to have no index.
%% Near is the cell at H. An array like new Array(n) is a plain one from its last place on,
%% which general sees to
fill_elem(V, St, ?ENV, N, Pc, Out, Key, H) ->
    case Near of
        {?SARRAY_TAG, Items, {?SOME, P} = Proto} when ?NO_INDEX_ABOVE(P) ->
            case with_elem(Items, Key, V) of
                general -> put_elem_general(V, St, ?ENV, N, Pc, Out, Key, H);
                Items1 -> set_cell(V, St, ?ENV, N, H, {?SARRAY_TAG, Items1, Proto})
            end;
        {?SOBJECT_TAG, {?ARRAYOBJ_TAG, Length} = Kind, {?SOME, P} = Proto, Props,
         {?ELEMS_DENSE, Items}, true}
          when Props =:= #{}, Key + 1 < Length, ?NO_INDEX_ABOVE(P) ->
            case with_elem(Items, Key, V) of
                general -> put_elem_general(V, St, ?ENV, N, Pc, Out, Key, H);
                Items1 ->
                    set_cell(V, St, ?ENV, N, H,
                             {?SOBJECT_TAG, Kind, Proto, Props, {?ELEMS_DENSE, Items1}, true})
            end;
        _ -> put_elem_general(V, St, ?ENV, N, Pc, Out, Key, H)
    end.

%% one place in 256 is left to general, which counts what the array grew by
with_elem({?VEC_TAG, Size, Shift, Root, HotIx, {?OF16} = Hot}, Key, V)
  when Key =< Size, Key bsr 4 =:= HotIx, Key band 255 =/= 255 ->
    {?VEC_TAG, max(Size, Key + 1), Shift, Root, HotIx, ?IN_LEAF_SET(Hot, Key, V)};
with_elem({?VEC_TAG, _, _, _, _, _}, _, _) -> general;
with_elem(Items, Key, V) when Key =:= tuple_size(Items), Key < ?FLAT_MAX ->
    erlang:append_element(Items, V);
with_elem(Items, Key, V) when Key < tuple_size(Items) -> setelement(Key + 1, Items, V);
with_elem(_, _, _) -> general.

%% most writes are to the piece that was written last, and take no call
put_typed_elem(V, St, ?ENV, N, Pc, Out, Key, Recv, {_, H, {num_kind, Kind}, Offset, Len, _})
  when ?IS_HANDLE(H), ?IS_SIZE(Offset), ?IS_SIZE(Len), is_integer(Key), 0 =< Key, Key < Len ->
    ?LOOK(H),
    ?FIND_ELEMENT,
    case Near1 of
        {?SOBJECT_TAG,
         {?ARRAYBUFFEROBJ_TAG, ?CHUNKED(Tree, Total, Max, Written, No, {?OF16} = Words)},
         Proto, Props, Els, Extensible}
          when ?PIECE_NO(Off) =:= No, End =< Total, Kind =/= float64_kind, Kind =/= float32_kind,
               Kind =/= float16_kind, ?IS_EXACT(V) ->
            I = case Kind of
                uint8_clamped_kind -> max(0, min(V, 255));
                _ -> V
            end,
            Piece = ?WITH_LOW(Words, Off, ?MASK(Kind), I),
            Cell = {?SOBJECT_TAG,
                    {?ARRAYBUFFEROBJ_TAG, ?CHUNKED(Tree, Total, Max, Written, No, Piece)},
                    Proto, Props, Els, Extensible},
            ?SET_LAST(Cell);
        {?SOBJECT_TAG,
         {?ARRAYBUFFEROBJ_TAG, ?CHUNKED(Tree, Total, Max, Written, No, {?OF8} = Floats)},
         Proto, Props, Els, Extensible}
          when ?PIECE_NO(Off) =:= No, End =< Total, Kind =:= float64_kind, is_float(V);
               ?PIECE_NO(Off) =:= No, End =< Total, Kind =:= float64_kind, ?IS_EXACT(V) ->
            Piece = ?WITH_FLOAT(Floats, Off, V),
            Cell = {?SOBJECT_TAG,
                    {?ARRAYBUFFEROBJ_TAG, ?CHUNKED(Tree, Total, Max, Written, No, Piece)},
                    Proto, Props, Els, Extensible},
            ?SET_LAST(Cell);
        _ ->
            case arc_rt_buffer_ffi:with_number(?STORAGE_IN(Near1), Kind, Off, End, V) of
                miss -> put_elem_general(V, St, ?ENV1, N, Pc, Out, Key, Recv);
                Bytes when is_binary(Bytes) ->
                    {_, _, Proto} = Near1,
                    set_cell(V, St, ?ENV1, N, H, {?SBUFFER_TAG, Bytes, Proto});
                Storage1 ->
                    {_, _, Proto, Props, Els, Extensible} = Near1,
                    set_cell(V, St, ?ENV1, N, H,
                             {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, Storage1}, Proto, Props, Els,
                              Extensible})
            end
    end;
put_typed_elem(V, St, ?ENV, N, Pc, Out, Key, Recv, _) ->
    put_elem_general(V, St, ?ENV, N, Pc, Out, Key, Recv).

put_elem_general(V, St, ?ENV, N, Pc, Out, {?KEY_SYMBOL, Id, _} = K, Recv)
  when ?ID_IS_EXACT(Id) ->
    put_exact(V, St, ?ENV, N, Pc, Out, Id, K, Recv);
put_elem_general(V, St, ?ENV, N, Pc, Out, Key, Recv) ->
    case arc_interp_prop_ffi:put_elem(A, Recv, Key, V) of
        miss ->
            Operands = [V, Key, Recv | St],
            Op = case Out of
                c -> put_elem;
                e -> put_elem_pop
            end,
            case by_proxy(A, Recv, Key) of
                {K, Behind} ->
                    ?PROXY:put(V, St, ?ENV, N, Pc, Out, K, Recv, Op, Operands, Behind);
                _ -> ?CORE:via(Op, Operands, ?ENV, N, Pc, Out)
            end;
        A1 -> ?GO(N, V, St, A1)
    end.

%% §9.1.1.4.6 global getbindingvalue
get_global({?KEY_NAMED, Id, _} = K, S, N, Pc) when ?IS_OP(N), ?ID_IS_EXACT(Id) ->
    ?PUSHING(S, case A#agent.globals of
                    #{Id := {_, V}} -> ?GO(N, V, St);
                    _ -> read_global(T, St, ?ENV, N, Pc, K)
                end);
get_global({?KEY_NAMED, Id, Text} = K, S, N, Pc) when ?IS_OP(N) ->
    ?PUSHING(S, case A#agent.globals of
                    #{Id := {Text, V}} -> ?GO(N, V, St);
                    _ -> read_global(T, St, ?ENV, N, Pc, K)
                end).

%% a binding, or a data property of the global object's own, is worth remembering
read_global(_, St, ?ENV, N, Pc, {_, Id, Text} = K) ->
    #agent{realm = Realm, globals = Globals} = A,
    Lex = element(?REALM_LEXICAL_GLOBALS, Realm),
    G = element(?REALM_GLOBAL_OBJECT, Realm),
    case Lex of
        #{Id := {Text, {_, V}}} when V =/= js_tdz ->
            ?GO(N, V, St, A#agent{globals = Globals#{Id => {Text, V}}});
        #{Id := _} -> ?CORE:via({get_global, K}, St, ?ENV, N, Pc, c);
        _ ->
            case arc_rt_arena_ffi:get(G, ?CELLS(A)) of
                {?SOBJECT_TAG, ?GLOBALOBJ, _, #{Id := [V | _]}, _, _} ->
                    ?GO(N, V, St, A#agent{globals = Globals#{Id => {Text, V}}});
                {?SOBJECT_TAG, ?GLOBALOBJ, _, #{Id := {Text, V, _}}, _, _} ->
                    ?GO(N, V, St, A#agent{globals = Globals#{Id => {Text, V}}});
                _ ->
                    case arc_interp_prop_ffi:get_global(A, Lex, K, miss) of
                        miss -> global_getter(St, ?ENV, N, Pc, K, G);
                        V -> ?GO(N, V, St)
                    end
            end
    end.

%% `process` and `Buffer` are getters in node
global_getter(St, ?ENV, N, Pc, K, Global) ->
    case arc_rt_accessors_ffi:find(A, Global, K) of
        {accessor, {?SOME, Getter}, _} -> ?CALLS:call_at(Getter, St, ?ENV, N, Pc, [], Global);
        _ -> ?CORE:via({get_global, K}, St, ?ENV, N, Pc, c)
    end.

typeof_global(K, S, N, Pc) when ?IS_OP(N) ->
    ?PUSHING(S, begin
        Lex = element(?REALM_LEXICAL_GLOBALS, A#agent.realm),
        Type = case arc_interp_prop_ffi:get_global(A, Lex, K, undefined) of
            miss -> miss;
            V -> arc_interp_ffi:type_of(A, V)
        end,
        case Type of
            miss -> ?CORE:via({typeof_global, K}, St, ?ENV, N, Pc, c);
            _ -> ?GO(N, Type, St)
        end
    end).

%% §9.1.1.4.5 setmutablebinding; a plain write changes no other name's answer
put_global({_, Id, Text} = K, Strict, N, Pc) when ?IS_OP(N) ->
    ?FN ->
        #agent{realm = Realm, globals = Globals} = A,
        case element(?REALM_LEXICAL_GLOBALS, Realm) of
            #{Id := {Text, {'let', Old}}} = Lex when Old =/= js_tdz ->
                Realm1 = setelement(?REALM_LEXICAL_GLOBALS, Realm,
                                    Lex#{Id := {Text, {'let', T}}}),
                ?STAY,
                ?GO1(N, T, St, A#agent{realm = Realm1, globals = Globals#{Id => {Text, T}}});
            Lex ->
                Global = element(?REALM_GLOBAL_OBJECT, Realm),
                case arc_interp_prop_ffi:put_global(A, Lex, Global, K, T, Strict) of
                    miss -> ?CORE:via({put_global, K}, [T | St], ?ENV, N, Pc, e);
                    A1 -> ?GO(N, T, St, A1#agent{globals = Globals#{Id => {Text, T}}})
                end
        end
    end.

-define(IN_SCOPE(K, Miss, Op, Pc, V, Found),
        case T of
            H when ?IS_HANDLE(H) ->
                ?LOOK(H),
                case in_scope(Near1, K, ?CELLS(A)) of
                    absent -> ?GO1(Miss, undefined, St);
                    miss -> ?CORE:via_jumping(Op, [T | St], ?ENV1, Pc);
                    V -> Found
                end;
            _ -> ?GO(Miss, undefined, St)
        end).

%% a name inside `with`, whose object is in T
with_get(KeepThis, K, Hit, Miss, Op, Pc) when ?IS_OP(Hit), ?IS_OP(Miss) ->
    ?FN -> ?IN_SCOPE(K, Miss, Op, Pc, V,
                     case KeepThis of
                         true -> ?GO1(Hit, V, [T | St]);
                         false -> ?GO1(Hit, V, St)
                     end)
    end.

with_ref(K, Hit, Miss, Op, Pc) when ?IS_OP(Hit), ?IS_OP(Miss) ->
    ?FN -> ?IN_SCOPE(K, Miss, Op, Pc, _, ?GO1(Hit, T, St)) end.

-define(HIDES_NAMES(Props), ?IN_MAP(?KEY_ID(?SYMBOL_UNSCOPABLES), Props)).

%% §9.1.1.2.1 hasbinding and the value: absent when the object has no K, and miss
%% when finding out could be observed
in_scope(Cell, {_, Id, Text} = K, Cells) ->
    case Cell of
        {?SOBJECT_TAG, _, _, Props, _, _} when ?HIDES_NAMES(Props) -> miss;
        {?SOBJECT_TAG, Kind, Above, Props, _, _} ->
            case named_plain(Kind, K) of
                true ->
                    case Props of
                        #{Id := [V | _]} -> unless_hidden(Above, V, Cells);
                        #{Id := {Text, V, _}} -> unless_hidden(Above, V, Cells);
                        #{Id := _} -> miss;
                        _ -> in_scope_above(Above, K, Cells)
                    end;
                false -> miss
            end;
        _ when ?IS_SHAPED(Cell) ->
            case ?OFFSETS(Cell) of
                Offs when ?HIDES_NAMES(Offs) -> miss;
                #{Id := {{_, _, Text}, Off}} ->
                    unless_hidden(?SHAPED_PROTO(Cell), ?SLOT(Cell, Off), Cells);
                _ -> in_scope_above(?SHAPED_PROTO(Cell), K, Cells)
            end;
        _ -> miss
    end.

in_scope_above({?SOME, P}, K, Cells) -> in_scope(arena_get(P, Cells), K, Cells);
in_scope_above(?NONE, _, _) -> absent.

%% V, unless the objects from here on could have a Symbol.unscopables
unless_hidden(?NONE, V, _) -> V;
unless_hidden({?SOME, P}, V, Cells) ->
    case arena_get(P, Cells) of
        {?SOBJECT_TAG, Kind, Above, Props, _, _} when not ?HIDES_NAMES(Props) ->
            case named_plain(Kind, ?SYMBOL_UNSCOPABLES) of
                true -> unless_hidden(Above, V, Cells);
                false -> miss
            end;
        Cell when ?IS_SHAPED(Cell), not ?HIDES_NAMES(?OFFSETS(Cell)) ->
            unless_hidden(?SHAPED_PROTO(Cell), V, Cells);
        _ -> miss
    end.

get_boxed(I, S, N, Pc) when ?IS_OP(N) -> ?PLACED(I, S, X, unbox(X, St, ?ENV, N, Pc)).

-define(ENV_BOXED(I), ?PUSHING(S, unbox(element(I, element(1, L)), St, ?ENV, N, Pc))).
get_env_boxed(1, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(1);
get_env_boxed(2, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(2);
get_env_boxed(3, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(3);
get_env_boxed(4, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(4);
get_env_boxed(5, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(5);
get_env_boxed(6, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(6);
get_env_boxed(7, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(7);
get_env_boxed(8, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(8);
get_env_boxed(I, S, N, Pc) when ?IS_OP(N) -> ?ENV_BOXED(I).

%% V is what the box Known holds for good
get_settled(I, Known, V, S, N, Pc) when ?IS_OP(N) ->
    ?PLACED_FEW(I, S, X,
                case X of
                    Known -> ?GO(N, V, St);
                    Box -> unbox(Box, St, ?ENV, N, Pc)
                end).

-define(ENV_SETTLED(I),
        ?PUSHING(S, case element(I, element(1, L)) of
                        Known -> ?GO(N, V, St);
                        Box -> unbox(Box, St, ?ENV, N, Pc)
                    end)).
get_env_settled(1, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(1);
get_env_settled(2, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(2);
get_env_settled(3, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(3);
get_env_settled(4, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(4);
get_env_settled(5, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(5);
get_env_settled(6, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(6);
get_env_settled(7, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(7);
get_env_settled(8, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(8);
get_env_settled(I, Known, V, S, N, Pc) when ?IS_OP(N) -> ?ENV_SETTLED(I).

get_grouped_boxed(G, I, S, N, Pc) when ?IS_OP(N) ->
    ?PUSHING(S, unbox(element(I, element(G, L)), St, ?ENV, N, Pc)).

unbox(Box, St, ?ENV, N, Pc) ->
    case Box of
        H when ?IS_HANDLE(H) ->
            case arena_get(H, ?CELLS(A)) of
                {?SBOX_TAG, V} when V =/= js_tdz -> ?GO(N, V, St);
                _ -> ?CORE:via_op(undefined, St, ?ENV, N, Pc, c)
            end;
        _ -> ?CORE:via_op(undefined, St, ?ENV, N, Pc, c)
    end.

put_boxed(I, N, Pc) when ?IS_OP(N) -> ?FN -> set_box(T, St, ?ENV, N, Pc, element(I, L)) end.

put_env_boxed(I, N, Pc) when ?IS_OP(N) ->
    ?FN -> set_box(T, St, ?ENV, N, Pc, element(I, element(1, L))) end.

put_grouped_boxed(G, I, N, Pc) when ?IS_OP(N) ->
    ?FN -> set_box(T, St, ?ENV, N, Pc, element(I, element(G, L))) end.

set_box(V, St, ?ENV, N, Pc, Box) ->
    case Box of
        H when ?IS_HANDLE(H) -> set_box_cell(V, St, ?ENV, N, H, {?SBOX_TAG, V});
        _ -> ?CORE:via_op(undefined, [V | St], ?ENV, N, Pc, e)
    end.

box_local(I, N) ->
    ?FN ->
        #agent{cells = Cells, next_id = Id} = A,
        Cells1 = arc_rt_arena_ffi:set(Id, {?SBOX_TAG, element(I, L)}, Cells),
        ?CORE:put_local(T, St, F, L, A#agent{cells = Cells1, next_id = Id + 1}, ?NEAR, C, ?RS, N, I,
                        Id)
    end.

box_grouped(G, I, N) ->
    ?FN ->
        #agent{cells = Cells, next_id = Id} = A,
        Cells1 = arc_rt_arena_ffi:set(Id, {?SBOX_TAG, element(I, element(G, L))}, Cells),
        N(T, St, F, ?WITH_GROUPED(G, I, Id), A#agent{cells = Cells1, next_id = Id + 1}, ?NEAR, C,
          ?RS)
    end.
