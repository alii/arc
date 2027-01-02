%% gleam record layouts and shared constants, checked by arc_rt_layout_test
%% <CTOR>_TAG is the record atom, <CTOR>_<FIELD> a 1-based position,
%% <CTOR>_SIZE the tuple size including the tag

-ifndef(ARC_RT_LAYOUT_HRL).
-define(ARC_RT_LAYOUT_HRL, true).

%% gleam option
-define(SOME, some).
-define(NONE, none).

%% Agent
-define(AGENT_TAG, agent).
-define(AGENT_CELLS, 2).
-define(AGENT_NEXT_ID, 3).
-define(AGENT_GC_AT, 4).
%% as arc@rt@gc:nested_room
-define(NESTED_ROOM, 4096).
-define(AGENT_PROP_SEQ, 5).
-define(AGENT_CALL_DEPTH, 6).
-define(AGENT_REALM, 8).
-define(AGENT_STORE, 9).
-define(AGENT_REGEXP_STATICS, 10).
-define(AGENT_GLOBALS, 11).
-define(AGENT_SIZE, 11).
%% limits.max_call_depth
-define(MAX_CALL_DEPTH, 10000).

%% arc@rt@gc:watch
-define(WATCH_TAG, watch).
-define(WATCH_NEXT_AT, 3).
-define(WATCH_GC_AT, 4).
-define(WATCH_SIZE, 6).

%% Store
-define(STORE_TAG, store).
-define(STORE_CALLEES, 2).
%% the place in them that arc_rt_iteration_ffi keeps
-define(CALLEES_ITERATION, 2).
-define(CALLEES_SPECIES, 3).
-define(CALLEES_PROMISES, 4).
-define(CALLEES_INDEXLESS, 5).
-define(CALLEES_UNLISTED, 6).
-define(STORE_SHAPES, 3).
-define(STORE_NEXT_SHAPE, 4).
-define(STORE_ICS, 5).
-define(STORE_PLAIN_WRITE_PROTOS, 6).
-define(STORE_GLOBAL_EPOCH, 7).
-define(STORE_OPS, 8).
-define(STORE_MICROTASKS, 9).
-define(STORE_ROOTS, 10).
-define(STORE_META, 11).
-define(STORE_SIZE, 11).
-define(STOREMETA_PLAIN_INDEX_PROTOS, 12).
-define(STOREMETA_ASYNC_CONTEXT, 13).
-define(STOREMETA_NAMES_MET, 21).
-define(STOREMETA_HOOKS, 22).
-define(STOREMETA_JSON_KEYS, 35).
-define(STOREMETA_SIZE, 42).
%% a field of an agent's store, and the agent with it set
-define(STORED(Field, St), element(Field, element(?AGENT_STORE, St))).
%% setelement for an agent and its store, which is a few instructions where the compiler
%% knows how large the tuple is and a call into the VM where not
-define(SET_AGENT(Field, St, V),
        (case tuple_size(St) of ?AGENT_SIZE -> setelement(Field, St, V) end)).
-define(SET_STORE(Field, Store, V),
        (case tuple_size(Store) of ?STORE_SIZE -> setelement(Field, Store, V) end)).
-define(SET_STORED(Field, St, V),
        (case tuple_size(St) =:= ?AGENT_SIZE
              andalso tuple_size(element(?AGENT_STORE, St)) =:= ?STORE_SIZE of
             true ->
                 setelement(?AGENT_STORE, St, setelement(Field, element(?AGENT_STORE, St), V))
         end)).
%% the agent, for a write at an index that an object hasn't got itself, or miss when a
%% prototype may have a say in it. Most chains are known to have none
-define(WITH_FREE_INDEX(St, Cells, Proto, Idx),
        (case Proto of
             {?SOME, Nearest}
               when ?IN_MAP(Nearest, element(?STOREMETA_PLAIN_INDEX_PROTOS,
                                                ?STORED(?STORE_META, St))) ->
                 St;
             _ -> arc_rt_obj_ffi:with_free_index(St, Cells, Proto, Idx)
         end)).
-define(IS_TYPED_ARRAY(Cell),
        (element(1, Cell) =:= ?STYPEDARRAY_TAG
         orelse element(1, Cell) =:= ?SOBJECT_TAG
         andalso element(1, element(?SOBJECT_KIND, Cell)) =:= ?TYPEDARRAYOBJ_TAG)).
%% arena marker for a freed cell id
-define(STORE_FREE_CELL, js_free).

%% Realm and BuiltinPair
-define(REALM_TAG, realm).
-define(REALM_OBJECT, 2).
-define(REALM_FUNCTION, 3).
-define(REALM_ARRAY, 4).
-define(REALM_STRING, 5).
-define(REALM_NUMBER, 6).
-define(REALM_BOOLEAN, 7).
-define(REALM_SYMBOL, 8).
-define(REALM_MAP, 18).
-define(REALM_SET, 19).
-define(REALM_DATE, 24).
-define(REALM_PROMISE, 26).
-define(REALM_ARRAY_BUFFER, 28).
-define(REALM_TYPED_ARRAYS, 30).
-define(REALM_ITERATOR_PROTO, 36).
-define(REALM_ARRAY_ITER_PROTO, 37).
-define(REALM_STRING_ITER_PROTO, 38).
-define(REALM_MAP_ITER_PROTO, 39).
-define(REALM_SET_ITER_PROTO, 40).
-define(REALM_GENERATOR, 46).
-define(REALM_GLOBAL_OBJECT, 51).
-define(REALM_ID, 53).
-define(REALM_LEXICAL_GLOBALS, 54).
-define(REALM_SHARED, 56).
-define(REALM_REGEXP, 25).
%% the prototype of what matchAll gives
-define(REALM_MATCHES_PROTO, 57).
-define(REALM_TEMPLATE_OBJECTS, 58).
-define(REALM_SIZE, 58).

%% RealmShared
-define(REALMSHARED_OBJECT_PROTO, 2).
-define(REALMSHARED_ARRAY_PROTO, 3).
-define(REALMSHARED_FUNCTION_PROTO, 4).
-define(REALMSHARED_ASYNC_PROTO, 5).
-define(REALMSHARED_CONSTRUCTOR_BIRTH, 6).
-define(REALMSHARED_ARRAY_VALUES, 7).
-define(REALMSHARED_THROW_TYPE_ERROR, 8).
-define(REALMSHARED_PROMISE_PROTO, 9).
-define(REALMSHARED_MAP_PROTO, 10).
-define(REALMSHARED_SET_PROTO, 11).
-define(REALM_SHARES(Field, Realm), element(Field, element(?REALM_SHARED, Realm))).
-define(BUILTINPAIR_TAG, builtin_pair).
-define(BUILTINPAIR_PROTOTYPE, 2).
-define(BUILTINPAIR_CONSTRUCTOR, 3).
-define(BUILTINPAIR_AS_PROTO, 4).
%% UnitSite, a TemplateSite
-define(UNIT_SITE(Unit, Site), {unit_site, Unit, Site}).

%% LexicalGlobal, Let and Const alike
-define(LEXICAL_GLOBAL_VALUE, 2).

%% JsVal
%% a reference to an object is its cell's id, and ids start far above every
%% integer that is a number in JS, which is how the two are told apart
-define(FIRST_ID, 16#400000000000000).
-define(LAST_ID, 16#403FFFFFFFFFFFF).
%% two bounds are one test on the beam. atomvm makes a box for each use of a constant
%% past 28 bits, so there the top bits are read instead
-ifdef(ATOMVM).
-define(IS_HANDLE(V), (is_integer(V) andalso V bsr 58 =:= 1)).
-define(IS_INT(V), (is_integer(V) andalso V bsr 58 < 1)).
-else.
-define(IS_HANDLE(V), (is_integer(V) andalso V >= ?FIRST_ID andalso V =< ?LAST_ID)).
-define(IS_INT(V),
        (is_integer(V) andalso V >= -?MAX_SAFE_INT andalso V =< ?MAX_SAFE_INT)).
-endif.
-define(IS_NUM(V), (?IS_INT(V) orelse is_float(V))).
%% the whole part of a float, if it is one to work with further. Atomvm has no integers
%% past 256 bits
-ifdef(ATOMVM).
-define(WHOLE_PART(F), (case F < 1.0e15 andalso F > -1.0e15 of true -> trunc(F); _ -> none end)).
-else.
-define(WHOLE_PART(F), trunc(F)).
-endif.
%% whether I, which is the whole part of the float F, is an index that F names
-define(IS_INDEX_OF(I, F),
        (is_integer(I) andalso I >= 0 andalso I =< ?MAX_ARRAY_INDEX andalso float(I) == F)).
%% a float away from zero, where rounding could give -0, and from where floats are whole
-define(ROUNDS(X),
        is_float(X), X < 1.0e15, X > -1.0e15, (X >= 1.0 orelse X =< -1.0)).
%% The VM looks a key up in place only where the compiler knows that it is in a map, and
%% calls a function in C otherwise. So do byte_size and tuple_size
-define(IN_MAP(Key, Map), (is_map(Map) andalso is_map_key(Key, Map))).
-define(STR_TAG, js_str).
-define(IS_STR(V), (is_binary(V) orelse
                    (is_tuple(V) andalso tuple_size(V) =:= 4
                     andalso element(1, V) =:= ?STR_TAG))).
%% text longer than this has an index that depends on how it was made, so the same text
%% can be different terms
-define(UNINDEXED_LEN, 32).
-define(IS_ONE_TERM(S), (is_binary(S) orelse element(3, S) =< ?UNINDEXED_LEN)).
%% appending moves A off the heap, into room to grow. that only pays for what
%% looks like a long string being built up; a sized segment is a plain copy. A huge B
%% gets that room too: more often comes after it, and room not used is never touched.
%% Where one is empty the other is given back itself, as the next append to a copy
%% would have to copy it all again
-define(HUGE_TEXT, 1048576).
-define(JOINED(A, B),
        (case byte_size(A) of
             0 -> B;
             JoinedSize when JoinedSize + byte_size(B) =< 64
                             orelse (JoinedSize < byte_size(B)
                                     andalso byte_size(B) < ?HUGE_TEXT) ->
                 <<A:JoinedSize/binary, B/binary>>;
             _ when byte_size(B) =:= 0 -> A;
             _ -> <<A/binary, B/binary>>
         end)).
%% the text of an integer. erlc doesn't know that it is a binary, and then asks for its
%% size in C
-define(DIGITS(I), (case integer_to_binary(I) of Written when is_binary(Written) -> Written end)).
%% a binary built by appending is off the heap, with room for more. a short one
%% takes less on the heap
-define(SETTLED(B),
        (case B of
             Built when byte_size(Built) =< 64 -> binary:copy(Built);
             Built -> Built
         end)).
%% the string of one ascii character, made once
-define(ASCII_CHAR(C), element((C) + 1, ?ASCII_CHARS)).
-define(ASCII_CHARS,
        {<<0>>,<<1>>,<<2>>,<<3>>,<<4>>,<<5>>,<<6>>,<<7>>,
         <<8>>,<<9>>,<<10>>,<<11>>,<<12>>,<<13>>,<<14>>,<<15>>,
         <<16>>,<<17>>,<<18>>,<<19>>,<<20>>,<<21>>,<<22>>,<<23>>,
         <<24>>,<<25>>,<<26>>,<<27>>,<<28>>,<<29>>,<<30>>,<<31>>,
         <<32>>,<<33>>,<<34>>,<<35>>,<<36>>,<<37>>,<<38>>,<<39>>,
         <<40>>,<<41>>,<<42>>,<<43>>,<<44>>,<<45>>,<<46>>,<<47>>,
         <<48>>,<<49>>,<<50>>,<<51>>,<<52>>,<<53>>,<<54>>,<<55>>,
         <<56>>,<<57>>,<<58>>,<<59>>,<<60>>,<<61>>,<<62>>,<<63>>,
         <<64>>,<<65>>,<<66>>,<<67>>,<<68>>,<<69>>,<<70>>,<<71>>,
         <<72>>,<<73>>,<<74>>,<<75>>,<<76>>,<<77>>,<<78>>,<<79>>,
         <<80>>,<<81>>,<<82>>,<<83>>,<<84>>,<<85>>,<<86>>,<<87>>,
         <<88>>,<<89>>,<<90>>,<<91>>,<<92>>,<<93>>,<<94>>,<<95>>,
         <<96>>,<<97>>,<<98>>,<<99>>,<<100>>,<<101>>,<<102>>,<<103>>,
         <<104>>,<<105>>,<<106>>,<<107>>,<<108>>,<<109>>,<<110>>,<<111>>,
         <<112>>,<<113>>,<<114>>,<<115>>,<<116>>,<<117>>,<<118>>,<<119>>,
         <<120>>,<<121>>,<<122>>,<<123>>,<<124>>,<<125>>,<<126>>,<<127>>}).
%% part of a text, which for one character or none is there already
-define(PIECE(B, From, Size),
        (case Size of
             1 -> ?ASCII_CHAR(binary:at(B, From));
             0 -> <<>>;
             Long when Long > 64, Long =:= byte_size(B) -> B;
             %% the vm copies a shorter one by itself, and this may too
             Long when Long > 64 -> arc_bytes_ffi:part(B, From, Long);
             _ -> binary_part(B, From, Size)
         end)).
-define(IS_INF(V), (V =:= js_inf orelse V =:= js_neg_inf)).
-define(IS_NULLISH(V), (V =:= undefined orelse V =:= null)).
-define(IS_JS_NUMBER(V),
        (?IS_NUM(V) orelse V =:= js_nan orelse ?IS_INF(V))).
%% a primitive that tonumber takes: no object, symbol or bigint
-define(IS_COERCIBLE(V),
        ((not is_tuple(V) andalso not ?IS_HANDLE(V)) orelse element(1, V) =:= ?STR_TAG)).

%% cells
-define(SBOX_TAG, s_box).
-define(SBOX_VALUE, 2).

-define(SASYNCGEN_TAG, s_async_gen).
-define(SASYNCGEN_RESUME, 3).
-define(ASYNCGEN_SUSPENDED_YIELD, async_gen_suspended_yield).
-define(SASYNCCONTEXT_TAG, s_async_context).

-define(SOBJECT_TAG, s_object).
-define(SOBJECT_KIND, 2).
-define(SOBJECT_PROTO, 3).
-define(SOBJECT_PROPS, 4).
-define(SOBJECT_ELEMENTS, 5).
-define(SOBJECT_EXTENSIBLE, 6).
%% what that holds besides a boolean, where it matters here
-define(SEALED, sealed).
-define(FROZEN, frozen).
-define(SOBJECT_SIZE, 6).

%% an object with a shape is {{ShapeId, Offsets}, Prototype, V1, .., Vn}, its values
%% in the order the keys were added. The pair is one term for all objects of the
%% shape, and no other cell has a tuple there. Only kernels that read the arena
%% themselves see this: cell_get gives an SShapedObject, with the cell as its slots
-define(IS_SHAPED(Cell), is_tuple(element(1, Cell))).
-define(HELD_SHAPE(Cell), element(1, Cell)).
-define(SHAPE_ID(Cell), element(1, element(1, Cell))).
-define(OFFSETS(Cell), element(2, element(1, Cell))).
-define(SHAPED_PROTO(Cell), element(2, Cell)).
-define(SLOT_AT(Cell, Off), element((Off) + 3, Cell)).
-define(SLOT_SET(Cell, Off, V), setelement((Off) + 3, Cell, V)).
-define(SLOT_COUNT(Cell), (tuple_size(Cell) - 2)).
-define(SLOT_VALUES(Cell), tl(tl(tuple_to_list(Cell)))).
%% the cell once it has one more, which takes it to Shape
-define(SLOT_ADDED(Cell, Shape, V), erlang:append_element(setelement(1, Cell, Shape), V)).
%% and once it has one less
-define(SLOT_DROPPED(Cell, Shape, Off),
        erlang:delete_element((Off) + 3, setelement(1, Cell, Shape))).
%% an object that is frozen, sealed or takes no new property has {ShapeId, Offsets,
%% Integrity, Shape} there, a shape of its own beside the pair it had before. That is
%% a shape like any other to read. Nothing may add to it, nor write to a frozen one:
%% what writes matches the pair
-define(CAN_GROW(Cell), tuple_size(element(1, Cell)) =:= 2).
-define(IS_FROZEN(Cell), element(3, element(1, Cell)) =:= ?FROZEN).

-define(SSHAPEDOBJECT_TAG, s_shaped_object).
-define(SSHAPEDOBJECT_SHAPE, 2).
-define(SSHAPEDOBJECT_PROTO, 3).
-define(SSHAPEDOBJECT_SLOTS, 4).
-define(SSHAPEDOBJECT_SIZE, 4).

%% an array that is as long as its items, can grow and has no other property. Only
%% kernels that read the arena themselves see one: cell_get gives it as an SObject
-define(SARRAY_TAG, s_array).
-define(SARRAY_ITEMS, 2).
-define(SARRAY_PROTO, 3).
-define(SARRAY_SIZE, 3).
-define(ITEM_COUNT(Items),
        (case Items of
             {?VEC_TAG, ItemCount, _, _, _, _} -> ItemCount;
             _ when is_tuple(Items) -> tuple_size(Items)
         end)).

%% a function of the interpreter's that is as it was made, and made without a
%% prototype property. What is not here follows from these. Only kernels that read
%% the arena themselves see one: cell_get gives it as an SObject
-define(SCLOSURE_TAG, s_closure).
-define(SCLOSURE_TEMPLATE, 2).
-define(SCLOSURE_ENV, 3).
-define(SCLOSURE_HOME_OBJECT, 4).
-define(SCLOSURE_UNIT, 5).
-define(SCLOSURE_SIZE, 5).
-define(CLOSURE_PROTO(Template, Unit),
        (case element(?FUNCTEMPLATE_IS_ASYNC, Template) of
             true -> element(?REALMSHARED_ASYNC_PROTO, element(?UNIT_SHARED, Unit));
             false -> element(?REALMSHARED_FUNCTION_PROTO, element(?UNIT_SHARED, Unit))
         end)).
-define(CLOSURE_BIRTH(Template, Unit),
        (case element(?FUNCTEMPLATE_IS_CONSTRUCTOR, Template) of
             true -> element(?REALMSHARED_CONSTRUCTOR_BIRTH, element(?UNIT_SHARED, Unit));
             false -> {?BIRTHPENDING_TAG, ?NONE}
         end)).

%% an arguments object of which nothing but elements has changed since it was made.
%% Its callee is undefined when it is not to be told
-define(SARGUMENTS_TAG, s_arguments).
-define(SARGUMENTS_ITEMS, 2).
-define(SARGUMENTS_CALLEE, 3).
-define(SARGUMENTS_SHARED, 4).
-define(SARGUMENTS_SIZE, 4).
-define(ARGUMENTS_KEY_IS_PLAIN(K),
        (?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) andalso ?KEY_ID(K) =/= ?KEY_ID(?CALLEE_KEY) andalso
         ?KEY_ID(K) =/= ?KEY_ID(?SYMBOL_ITERATOR))).

%% a generator of which nothing but how far its body has come has changed since it
%% was made. Its proto is always an object, and is held bare
-define(SGENERATOR_TAG, s_generator).
-define(SGATHER_TAG, s_gather).
-define(SGATHER_VALUES, 5).
%% GatherKind
-define(GATHER_VALUES, gather_values).
-define(GATHER_OUTCOMES, gather_outcomes).
-define(SGENERATOR_PROTO, 2).
-define(SGENERATOR_BODY, 3).
-define(SGENERATOR_SIZE, 3).

-define(UNIT_TAG, unit).
-define(UNIT_ID, 2).
-define(UNIT_REALM, 3).
-define(UNIT_SHARED, 4).
-define(UNIT_SIZE, 4).

%% {s_promise, Stage, Proto, Held}: a promise that can grow, has no properties and that
%% no thenable is settling. cell_get gives it as an SObject too
-define(SPROMISE_TAG, s_promise).
-define(STAGE_PENDING, stage_pending).
-define(STAGE_FULFILLED, stage_fulfilled).
-define(STAGE_REJECTED, stage_rejected).
-define(STAGE_CAUGHT, stage_caught).

%% {s_typed_array, Buffer, Kind, Offset, Length, Proto}: a typed array of a fixed
%% length that can grow and has no properties, and {s_buffer, Bytes, Proto}: an
%% ArrayBuffer like that, with its bytes in one piece and no maximum length. Each has a
%% prototype, which is held bare. cell_get gives them as an SObject too
-define(STYPEDARRAY_TAG, s_typed_array).
-define(STYPEDARRAY_PROTO, 6).
-define(SBUFFER_TAG, s_buffer).
-define(SBUFFER_PROTO, 3).
%% what an ArrayBuffer has its bytes in, which may be just a binary, and none when Cell
%% isn't one
-define(STORAGE_IN(Cell),
        (case Cell of
             {?SBUFFER_TAG, InOnePiece, _} -> InOnePiece;
             {?SOBJECT_TAG, {?ARRAYBUFFEROBJ_TAG, AsItIs}, _, _, _, _} -> AsItIs;
             _ -> none
         end)).
%% one with properties, as the kernels want it
-define(WITHOUT_PROPERTIES(Buffer, Kind, Offset, Length),
        {?STYPEDARRAY_TAG, Buffer, Kind, Offset, Length, none}).
%% §10.4.5 only a numeric string is special, and none starts with a small letter
-define(TYPED_ARRAY_KEY_IS_PLAIN(K),
        (case K of
             {?KEY_NAMED, _, <<KeyC, _/binary>>} when KeyC >= $a, KeyC =< $z -> true;
             _ -> element(1, K) =/= ?KEY_NAMED
         end)).

%% the prototype of any kind of object
-define(PROTO_OF(Cell),
        (case element(1, Cell) of
             Tag when is_tuple(Tag) -> ?SHAPED_PROTO(Cell);
             ?SCLOSURE_TAG ->
                 ?CLOSURE_PROTO(element(?SCLOSURE_TEMPLATE, Cell), element(?SCLOSURE_UNIT, Cell));
             ?SARGUMENTS_TAG ->
                 element(?REALMSHARED_OBJECT_PROTO, element(?SARGUMENTS_SHARED, Cell));
             ?SGENERATOR_TAG -> {?SOME, element(?SGENERATOR_PROTO, Cell)};
             ?STYPEDARRAY_TAG -> {?SOME, element(?STYPEDARRAY_PROTO, Cell)};
             ?SBUFFER_TAG -> {?SOME, element(?SBUFFER_PROTO, Cell)};
             _ -> element(?SOBJECT_PROTO, Cell)
         end)).

%% the shape an empty `{}` is born on; `new` receivers are born on 0
-define(PLAIN_EMPTY_SHAPE, 1).
-define(PLAIN_EMPTY_HELD, {?PLAIN_EMPTY_SHAPE, #{}}).
-define(RECEIVER_HELD, {0, #{}}).
-define(ITER_RESULT_SHAPE, 2).
%% no object has this one: what literals make is filed after it
-define(BEFORE_LITERALS_SHAPE, 3).
%% ShapeDesc
-define(SHAPE_TAG, shape_desc).
-define(SHAPE_SLOT_COUNT, 2).
-define(SHAPE_HELD, 3).
-define(SHAPE_TRANSITIONS, 4).
-define(SHAPE_KEYS, 5).
-define(SHAPE_COPIES, 6).
-define(SHAPE_NAMES, 7).
-define(SHAPE_SIZE, 7).

%% ObjKind
-define(ORDINARY, ordinary).
-define(GLOBALOBJ, global_obj).
-define(WATCHEDOBJ, watched_obj).
%% neither has anything to it but its properties
-define(IS_PLAIN_KIND(Kind), (Kind =:= ?ORDINARY orelse Kind =:= ?WATCHEDOBJ)).

-define(COMPILEDFN_TAG, compiled_fn).
-define(COMPILEDFN_CODE, 2).
-define(COMPILEDFN_HOME_OBJECT, 3).
-define(COMPILEDFN_FLAGS, 4).
-define(COMPILEDFN_FIELDS_INIT, 5).
-define(COMPILEDFN_DIRECT_ENTRY, 6).
-define(COMPILEDFN_NAME, 7).
-define(COMPILEDFN_LENGTH, 8).
-define(COMPILEDFN_BIRTH, 9).
-define(COMPILEDFN_SIZE, 9).
%% pattern over the fields the call paths read
-define(COMPILEDFN(Code, Home, Flags, FieldsInit, DirectEntry),
        {?COMPILEDFN_TAG, Code, Home, Flags, FieldsInit, DirectEntry, _, _, _}).
%% the direct_entry field holds some ?DIRECT_ENTRY or none
-define(DIRECT_ENTRY_TAG, direct_entry).
-define(DIRECT_ENTRY(Code, Arity, TakesThis),
        {?DIRECT_ENTRY_TAG, Code, Arity, TakesThis}).
-define(DIRECT_ENTRY_SIZE, 4).

-define(BYTECODEFN_TAG, bytecode_fn).
-define(BYTECODEFN_TEMPLATE, 2).
-define(BYTECODEFN_ENV, 3).
-define(BYTECODEFN_UNIT, 6).
-define(BYTECODEFN_BIRTH, 7).
-define(BYTECODEFN_SIZE, 7).

-define(FUNCTEMPLATE_TAG, func_template).
-define(FUNCTEMPLATE_NAME, 2).
-define(FUNCTEMPLATE_BYTECODE, 6).
-define(FUNCTEMPLATE_LINES, 7).
-define(FUNCTEMPLATE_FUNCTIONS, 8).
-define(FUNCTEMPLATE_ENV_DESCRIPTORS, 9).
-define(FUNCTEMPLATE_IS_ASYNC, 14).
-define(FUNCTEMPLATE_IS_CONSTRUCTOR, 15).
-define(FUNCTEMPLATE_LEXICAL, 18).
-define(FUNCTEMPLATE_REGS, 20).
-define(FUNCTEMPLATE_CODE, 22).
-define(FUNCTEMPLATE_ID, 23).
-define(FUNCTEMPLATE_SIZE, 23).
%% what a function of a saved engine has for its ops until it first runs, see
%% arc_rt_packed_code_ffi
-define(PACKED_CODE(Library, Start), {packed_code, Library, Start}).
%% the first of the two ops that stand in for a function yet to be compiled
-define(COMPILE_SELF_TAG, compile_self).

-define(BIRTH_SETTLED, birth_settled).
-define(BIRTHPENDING_TAG, birth_pending).
-define(BIRTHPENDING_PROTOTYPE_PARENT, 2).

-define(NATIVEFN_TAG, native_fn).
-define(NATIVEFN_TOKEN, 2).
-define(NATIVEFN_NAME, 3).
-define(NATIVEFN_LENGTH, 4).
-define(NATIVEFN_CONSTRUCTIBLE, 5).
-define(NATIVEFN_BIRTH, 6).
-define(NATIVEFN_SIZE, 6).

-define(BOUNDFN_TAG, bound_fn).
-define(BOUNDFN_BIRTH, 7).
-define(IS_FUNCTION_KIND(Kind),
        (element(1, Kind) =:= ?BYTECODEFN_TAG orelse element(1, Kind) =:= ?NATIVEFN_TAG orelse
         element(1, Kind) =:= ?COMPILEDFN_TAG orelse element(1, Kind) =:= ?BOUNDFN_TAG)).

-define(ARRAYOBJ_TAG, array_obj).
-define(ARRAYOBJ_LENGTH, 2).
-define(ARRAYOBJ_SIZE, 2).

-define(ARGUMENTSOBJ_TAG, arguments_obj).
-define(ARGUMENTSOBJ_MAPPED, 3).
-define(ARGUMENTSOBJ_SIZE, 3).

-define(ARRAYITERATOR_TAG, array_iterator).
-define(ARRAYITERATOR_TARGET, 2).
-define(ARRAYITERATOR_INDEX, 3).
-define(ARRAYITERATOR_KIND, 4).
-define(ARRAYITERATOR_SIZE, 4).
-define(ARRAYITER_KEYS, array_iter_keys).
-define(ARRAYITER_VALUES, array_iter_values).
-define(ARRAYITER_ENTRIES, array_iter_entries).

-define(MAPITERATOR_TAG, map_iterator).
-define(MAPITER_KEYS, map_iter_keys).
-define(MAPITER_VALUES, map_iter_values).
-define(MAPITER_ENTRIES, map_iter_entries).
-define(SETITERATOR_TAG, set_iterator).
-define(STRINGITERATOR_TAG, string_iterator).
-define(SETITER_VALUES, set_iter_values).
-define(SETITER_ENTRIES, set_iter_entries).

-define(PROMISEOBJ_TAG, promise_obj).
-define(PROMISEPENDING_TAG, promise_pending).
-define(PROMISEFULFILLED_TAG, promise_fulfilled).
-define(PROMISEREJECTED_TAG, promise_rejected).
-define(PROMISEREACTION_TAG, promise_reaction).
-define(THENREACTION_TAG, then_reaction).
-define(CATCHREACTION_TAG, catch_reaction).
-define(FINALLYREACTION_TAG, finally_reaction).
-define(PASSREACTION_TAG, pass_reaction).
-define(GATHERREACTION_TAG, gather_reaction).
-define(LOOPREACTION_TAG, loop_reaction).
-define(LOOPVALUEREACTION_TAG, loop_value_reaction).
-define(LOOPASKS_TAG, loop_asks).
-define(LOOPVALUE_TAG, loop_value).
-define(LOOPTHREW_TAG, loop_threw).
-define(LOOPSTEP_TAG, loop_step).
-define(LOOPREQUEST_TAG, loop_request).
%% async_loop's LoopIterator
-define(ITERATOR_TAG, iterator).
-define(OWNGENERATOR_TAG, own_generator).
-define(FROMSYNC_TAG, from_sync).
-define(HANDLER_TAG, handler).
-define(FULFILLEDJOB_TAG, fulfilled_job).
-define(REJECTEDJOB_TAG, rejected_job).
-define(ADOPTJOB_TAG, adopt_job).
-define(RELAYJOB_TAG, relay_job).
-define(GATHERJOB_TAG, gather_job).
-define(TOKEN_PROMISE_THEN, {promise_n, promise_then}).
-define(TOKEN_PROMISE_CATCH, {promise_n, promise_catch}).
-define(TOKEN_PROMISE, {promise_n, promise_constructor}).
-define(TOKEN_PROMISE_RESOLVE, {promise_n, promise_resolve_static}).
-define(PROMISERESOLVEFN_TAG, promise_resolve_fn).
-define(PROMISEREJECTFN_TAG, promise_reject_fn).
-define(IDENTITY_PASS_THROUGH, identity_pass_through).
-define(THROWER_PASS_THROUGH, thrower_pass_through).

-define(GENERATOROBJ_TAG, generator_obj).
-define(ITERATORHELPEROBJ_TAG, iterator_helper_obj).
-define(GENERATOROBJ_BODY, 2).
-define(GENERATOROBJ_SIZE, 2).
%% GeneratorBody
-define(BODYWAITS_TAG, body_waits).
-define(BODYWAITS_RESUME, 2).
-define(BODYRUNS, body_runs).
-define(BODYENDED, body_ended).

-define(WEAKMAPOBJ_TAG, weak_map_obj).
-define(WEAKREFOBJ_TAG, weak_ref_obj).
-define(WEAKSETOBJ_TAG, weak_set_obj).
-define(DATAVIEWOBJ_TAG, data_view_obj).
-define(MAPOBJ_TAG, map_obj).
-define(SETOBJ_TAG, set_obj).
%% the two forms of an OrderedEntries, and where it has its entries by key
%% {few_entries, Base bsl 3 bor Holes, K1, V1, K2, V2, ...}, see arc_ordered_entries_ffi
-define(FEW_TAG, few_entries).
-define(IS_FEW(Table), (element(1, Table) =:= ?FEW_TAG)).
-define(FEW_BASE(Table), (element(2, Table) bsr 3)).
-define(FEW_SLOT_COUNT(Table), (tuple_size(Table) bsr 1 - 1)).
-define(FEW_KEY(Slot, Table), element(3 + 2 * (Slot), Table)).
-define(FEW_VALUE(Slot, Table), element(4 + 2 * (Slot), Table)).
%% where K is, or 0. A guard that asks for a slot past the last one is false
-define(PLACE_IN_FEW(K, Table),
        if
            element(3, Table) =:= K -> 3;
            element(5, Table) =:= K -> 5;
            tuple_size(Table) =< 6 -> 0;
            element(7, Table) =:= K -> 7;
            element(9, Table) =:= K -> 9;
            tuple_size(Table) =< 10 -> 0;
            element(11, Table) =:= K -> 11;
            element(13, Table) =:= K -> 13;
            element(15, Table) =:= K -> 15;
            element(17, Table) =:= K -> 17;
            true -> 0
        end).
-define(ORDERED_TAG, ordered_entries).
-define(APPENDED_TAG, appended_entries).
-define(ORDERED_ENTRIES, 2).
%% and how many it has ever been given
-define(ORDERED_NEXT_SEQ, 4).
%% of any form
-define(TABLE_HAS(K, Table),
        case ?IS_FEW(Table) of
            true -> ?PLACE_IN_FEW(K, Table) > 0;
            false -> ?IN_MAP(K, element(?ORDERED_ENTRIES, Table))
        end).
-define(TABLE_SIZE(Table),
        case ?IS_FEW(Table) of
            true -> ?FEW_SLOT_COUNT(Table) - (element(2, Table) band 7);
            false -> map_size(element(?ORDERED_ENTRIES, Table))
        end).
-define(DATEOBJ_TAG, date_obj).
-define(PROXYOBJ_TAG, proxy_obj).
-define(REGEXPOBJ_TAG, reg_exp_obj).
-define(NOT_COMPILED, not_compiled).
-define(COMPILED_REGEXP(Program, Groups, Names, Global, Sticky, HasIndices),
        {compiled_reg_exp, Program, Groups, Names, Global, Sticky, HasIndices}).
-define(NO_GROUP_NAMES, no_group_names).
-define(REGEXPSTRINGITERATOR_TAG, reg_exp_string_iterator).
-define(MATCH_FROM(Offset, Matcher, Ahead), {match_from, Offset, Matcher, Ahead}).
-define(MATCHES_DONE, matches_done).
%% the kind of RegExp itself, once its prototype has been found to be untouched
-define(REGEXP_CONSTRUCTOR(Seen, Symbols),
        {?NATIVEFN_TAG,
         {reg_exp_n, {reg_exp_constructor,
                      {reg_exp_memo, {?SOME, {untouched_proto, Seen, Symbols}}, _}}},
         _, _, _, _}).
-define(LEGACY_STATICS(Constructor, Input, Subject, Found, Others),
        {legacy_statics, Constructor, Input, Subject, Found, Others}).
-define(STRINGOBJ_TAG, string_obj).
-define(STRINGOBJ_VALUE, 2).
-define(TYPEDARRAYOBJ_TAG, typed_array_obj).
-define(ARRAYBUFFEROBJ_TAG, array_buffer_obj).
-define(MODULENS_TAG, module_namespace).

-define(FNFLAGS_TAG, fn_flags).
-define(FNFLAGS_IS_CONSTRUCTOR, 2).
-define(FNFLAGS_IS_CLASS_CONSTRUCTOR, 3).
-define(FNFLAGS_IS_DERIVED_CONSTRUCTOR, 4).
-define(FNFLAGS_IS_ARROW, 5).
-define(FNFLAGS_IS_GENERATOR, 6).
-define(FNFLAGS_IS_ASYNC, 7).
-define(FNFLAGS_IS_STRICT, 8).
-define(FNFLAGS_SIZE, 8).
%% neither class constructor nor generator nor async
-define(IS_PLAIN_FN(Flags),
        (element(?FNFLAGS_IS_CLASS_CONSTRUCTOR, Flags) =:= false andalso
         element(?FNFLAGS_IS_GENERATOR, Flags) =:= false andalso
         element(?FNFLAGS_IS_ASYNC, Flags) =:= false)).

%% NativeToken values the kernels recognise
-define(ITERATORN_TAG, iterator_n).
-define(TOKEN_RETURN_THIS, return_this).
-define(TOKEN_ARRAY_ITER_NEXT, {?ITERATORN_TAG, array_iterator_next}).
-define(TOKEN_GENERATOR_NEXT, {generator_n, generator_next}).
-define(TOKEN_OBJECT_VALUE_OF, {object_n, object_prototype_value_of}).
-define(TOKEN_OBJECT_TO_STRING, {object_n, object_prototype_to_string}).
-define(TOKEN_DATE_VALUE_OF, {date_n, date_prototype_value_of}).
-define(TOKEN_DATE_GET_TIME, {date_n, date_prototype_get_time}).
-define(TOKEN_DATE_TO_STRING, {date_n, date_prototype_to_string}).
-define(TOKEN_DATE_TO_PRIMITIVE, {date_n, date_prototype_symbol_to_primitive}).
-define(TOKEN_ERROR_TO_STRING, {error_n, error_prototype_to_string}).
-define(TOKEN_GENERATOR_RETURN, {generator_n, generator_return}).
-define(TOKEN_ARRAY_TO_STRING, {array_n, array_prototype_to_string}).
-define(TOKEN_ARRAY_JOIN, {array_n, array_prototype_join}).
-define(TOKEN_ARRAY_KEYS, {array_n, array_prototype_keys}).
-define(TOKEN_ARRAY_VALUES, {array_n, array_prototype_values}).
-define(TOKEN_ARRAY_ENTRIES, {array_n, array_prototype_entries}).
-define(TOKEN_TYPED_ARRAY_VALUES, {typed_array_n, typed_array_prototype_values}).
-define(TOKEN_STRING_ITER, {string_n, string_prototype_symbol_iterator}).
-define(TOKEN_STRING_ITER_NEXT, {?ITERATORN_TAG, string_iterator_next}).
-define(TOKEN_MATCHES_NEXT, {?ITERATORN_TAG, reg_exp_string_iterator_next}).
-define(TOKEN_MAP_KEYS, {map_n, map_keys}).
-define(TOKEN_MAP_VALUES, {map_n, map_values}).
-define(TOKEN_MAP_ENTRIES, {map_n, map_entries}).
-define(TOKEN_MAP_ITER_NEXT, {?ITERATORN_TAG, map_iterator_next}).
-define(TOKEN_SET_HAS, {set_n, set_has}).
-define(TOKEN_SET_SIZE, {set_n, set_get_size}).
-define(TOKEN_SET_VALUES, {set_n, set_values}).
-define(TOKEN_SET_ENTRIES, {set_n, set_entries}).
-define(TOKEN_SET_ITER_NEXT, {?ITERATORN_TAG, set_iterator_next}).

%% Property
-define(DATAPROPERTY_TAG, data_property).
-define(PARSEDDESC_TAG, parsed_desc).
-define(ACCESSORPROPERTY_TAG, accessor_property).
-define(ACCESSORPROPERTY_GET, 2).
-define(ACCESSORPROPERTY_SET, 3).
-define(ACCESSORPROPERTY_ENUMERABLE, 4).
-define(ACCESSORPROPERTY_SEQ, 6).
-define(ACCESSORPROPERTY_SIZE, 6).

%% PropertyKey
-define(KEY_NAMED, named).
-define(KEY_INDEX, index).
-define(KEY_PRIVATE, private).
-define(KEY_PRIVATE_METHOD, private_method).
-define(KEY_SYMBOL, symbol).
%% every key but an index is {Tag, Id, Text}. A symbol's "text" is its SymbolId,
%% and a symbol as a value is its key
-define(KEY_ID(K), element(2, K)).
-define(KEY_TEXT(K), element(3, K)).
%% an object's props are #{Slot => Entry}. A name's slot is its id, or, when another
%% name had that first, the next free one four further on, where its entry is
%% {moved, Id, Text, Entry}. Kernels only look in the first place: if some other text is
%% there they answer miss, and if nothing is there the name is absent. An index has a
%% slot no id can be, and no text.
%% The entry of a data property is {Text, Value, Meta}. Most names are short, though, and
%% a slot that spells the name has it as [Value | Meta], half of that, and never for
%% another name. An accessor's is {Text, AccessorProperty} in either. Meta is its seq
%% above three bits that say what may be done with it. rt/prop_map gives Gleam a
%% Property for any
-define(MOVED, moved).
-define(WRITABLE, 1).
-define(ENUMERABLE, 2).
-define(CONFIGURABLE, 4).
-define(META(Seq, Flags), ((Seq) bsl 3 bor (Flags))).
-define(META_SEQ(Meta), ((Meta) bsr 3)).
-define(IS_WRITABLE(Meta), ((Meta) band ?WRITABLE =/= 0)).
-define(IS_ENUMERABLE(Meta), ((Meta) band ?ENUMERABLE =/= 0)).
-define(IS_CONFIGURABLE(Meta), ((Meta) band ?CONFIGURABLE =/= 0)).
%% writable, enumerable and configurable, as an assignment makes them
-define(PLAIN_FLAGS, 7).
-define(IS_PLAIN_META(Meta), ((Meta) band ?PLAIN_FLAGS =:= ?PLAIN_FLAGS)).
-define(INDEX_SLOT(Idx), (-1 - (Idx))).
%% an index takes its place among names, which go by their seqs, by this, and a symbol
-define(BEFORE_NAMES(Idx), ((Idx) - (1 bsl 33))).
-define(AFTER_NAMES(Seq), ((Seq) + (1 bsl 33))).
%% what a slot tells of the key in it
-define(IS_NAMED_SLOT(Slot), (Slot >= 0 andalso Slot band 1 =:= 0)).
-define(IS_PRIVATE_SLOT(Slot), (Slot >= 0 andalso Slot band 1 =:= 1)).
-define(IS_INDEX_SLOT(Slot), (Slot < 0 andalso Slot >= -(1 bsl 33))).
-define(IS_SYMBOL_SLOT(Slot), (Slot < -(1 bsl 33))).
%% does the slot spell the name? arc_bytecode_key_ffi:spelled/1 gives it back
-define(IS_SPELLED(Slot), (Slot >= 0 andalso Slot band 3 =:= 2)).
-define(DATA_ENTRY(Slot, Text, V, Meta),
        case ?IS_SPELLED(Slot) of
            true -> [V | Meta];
            false -> {Text, V, Meta}
        end).
%% one as an assignment makes it
-define(PLAIN_ENTRY(Slot, Text, V, Seq),
        ?DATA_ENTRY(Slot, Text, V, ?META(Seq, ?PLAIN_FLAGS))).
-define(NAMED_ENTRY(K, V, Seq), ?PLAIN_ENTRY(?KEY_ID(K), ?KEY_TEXT(K), V, Seq)).
%% and one that listing an object's keys leaves out
-define(HIDDEN_ENTRY(K, V, Seq),
        ?DATA_ENTRY(?KEY_ID(K), ?KEY_TEXT(K), V, ?META(Seq, ?WRITABLE bor ?CONFIGURABLE))).
%% an id with this bit holds its whole text, so equal ids are equal keys
-define(ID_IS_EXACT(Id), ((Id) band 2 =:= 2)).
%% T was found under K's id: is it K's text?
-define(IS_TEXT_OF(T, K), (?ID_IS_EXACT(?KEY_ID(K)) orelse T =:= ?KEY_TEXT(K))).
-define(SAME_TEXT(A, B), ?IS_TEXT_OF(element(3, A), B)).
%% ids as arc_bytecode_key_ffi:named/1 gives them, checked by arc_rt_layout_test
-define(LENGTH_KEY, {?KEY_NAMED, 1602631505924514, <<"length">>}).
% matches length by id alone, since the id tells it apart
-define(LENGTH_KEY_BY_ID, {_, 1602631505924514, _}).
-define(NAME_KEY, {?KEY_NAMED, 24587384214, <<"name">>}).
%% what those values are as keys
-define(UNDEFINED_KEY, {?KEY_NAMED, 132549586770961810, <<"undefined">>}).
-define(NULL_KEY, {?KEY_NAMED, 24592626098, <<"null">>}).
-define(TRUE_KEY, {?KEY_NAMED, 24994502038, <<"true">>}).
-define(FALSE_KEY, {?KEY_NAMED, 6156931157398, <<"false">>}).
-define(PROTOTYPE_KEY, {?KEY_NAMED, 126993544678109334, <<"prototype">>}).
-define(CALLEE_KEY, {?KEY_NAMED, 1562980234925462, <<"callee">>}).
-define(PROTO_KEY, {?KEY_NAMED, 107519261014744958, <<"__proto__">>}).
-define(TO_JSON_KEY, {?KEY_NAMED, 1637985255505210, <<"toJSON">>}).
-define(TO_STRING_KEY, {?KEY_NAMED, 3179597896773278, <<"toString">>}).
-define(VALUE_OF_KEY, {?KEY_NAMED, 421515038974885274, <<"valueOf">>}).
-define(MESSAGE_KEY, {?KEY_NAMED, 411399652123188630, <<"message">>}).
-define(JOIN_KEY, {?KEY_NAMED, 24322614714, <<"join">>}).
-define(DONE_KEY, {?KEY_NAMED, 23919966614, <<"done">>}).
-define(VALUE_KEY, {?KEY_NAMED, 6431809066390, <<"value">>}).
-define(WRITABLE_KEY, {?KEY_NAMED, 3233293559966870, <<"writable">>}).
-define(ENUMERABLE_KEY, {?KEY_NAMED, 175309964748154260, <<"enumerable">>}).
-define(CONFIGURABLE_KEY, {?KEY_NAMED, 235373970354751756, <<"configurable">>}).
-define(GET_KEY, {?KEY_NAMED, 94213586, <<"get">>}).
-define(SET_KEY, {?KEY_NAMED, 97359314, <<"set">>}).
-define(ITERATOR_KEY, {?KEY_NAMED, 2987535397367754, <<"iterator">>}).
-define(NEXT_KEY, {?KEY_NAMED, 24588444114, <<"next">>}).
-define(CONSTRUCTOR_KEY, {?KEY_NAMED, 194569011983933316, <<"constructor">>}).
-define(SIZE_KEY, {?KEY_NAMED, 24925038998, <<"size">>}).
-define(HAS_KEY, {?KEY_NAMED, 94471630, <<"has">>}).
-define(APPLY_KEY, {?KEY_NAMED, 6072039485926, <<"apply">>}).
-define(DESCRIPTOR_TRAP_KEY,
        {?KEY_NAMED, 471225987528501664, <<"getOwnPropertyDescriptor">>}).
-define(DEFINE_TRAP_KEY, {?KEY_NAMED, 83510746034852200, <<"defineProperty">>}).
-define(KEYS_KEY, {?KEY_NAMED, 24387118542, <<"keys">>}).
-define(VALUES_KEY, {?KEY_NAMED, 1646543120995790, <<"values">>}).
-define(ENTRIES_KEY, {?KEY_NAMED, 402432052401903054, <<"entries">>}).
-define(RETURN_KEY, {?KEY_NAMED, 1629020191312314, <<"return">>}).
-define(LAST_INDEX_KEY, {?KEY_NAMED, 122191974842836450, <<"lastIndex">>}).
-define(INDEX_KEY, {?KEY_NAMED, 6209341068770, <<"index">>}).
-define(INPUT_KEY, {?KEY_NAMED, 6209344230866, <<"input">>}).
-define(GROUPS_KEY, {?KEY_NAMED, 1580864682443214, <<"groups">>}).
-define(THEN_KEY, {?KEY_NAMED, 24991864250, <<"then">>}).
-define(RESOLVE_KEY, {?KEY_NAMED, 417029151391865238, <<"resolve">>}).
-define(ADD_KEY, {?KEY_NAMED, 92639634, <<"add">>}).
-define(WELL_KNOWN(N, Which), {?KEY_SYMBOL, -(1 bsl 33) + 2 - 4 * (N), {well_known_symbol, Which}}).
-define(SYMBOL_TO_STRING_TAG, ?WELL_KNOWN(1, sym_to_string_tag)).
-define(SYMBOL_ITERATOR, ?WELL_KNOWN(2, sym_iterator)).
-define(SYMBOL_HAS_INSTANCE, ?WELL_KNOWN(3, sym_has_instance)).
-define(SYMBOL_IS_CONCAT_SPREADABLE, ?WELL_KNOWN(4, sym_is_concat_spreadable)).
-define(SYMBOL_TO_PRIMITIVE, ?WELL_KNOWN(5, sym_to_primitive)).
-define(SYMBOL_SPECIES, ?WELL_KNOWN(6, sym_species)).
-define(SYMBOL_UNSCOPABLES, ?WELL_KNOWN(13, sym_unscopables)).

%% Elements
-define(ELEMS_NONE, no_elements).
-define(ELEMS_DENSE, dense).
-define(ELEMS_SPARSE, sparse).
%% dense, with element 0 at an offset
-define(ELEMS_SHIFTED, shifted).
-define(IS_DENSE(Els), (element(1, Els) =:= ?ELEMS_DENSE orelse element(1, Els) =:= ?ELEMS_SHIFTED)).
-define(ELEMS_HOLE, js_hole).
-define(VEC_TAG, js_vec).
%% a step down its trie, as arc_tree_array_ffi lays it out
-define(IN_NODE(I, Shift, Node), element((((I) bsr (Shift)) band 15) + 1, Node)).

%% a literal position in a tuple of known size is a copy, not a bif call
-define(AT1(Tuple, V), 1 -> setelement(1, Tuple, V)).
-define(AT2(Tuple, V), ?AT1(Tuple, V); 2 -> setelement(2, Tuple, V)).
-define(AT3(Tuple, V), ?AT2(Tuple, V); 3 -> setelement(3, Tuple, V)).
-define(AT4(Tuple, V), ?AT3(Tuple, V); 4 -> setelement(4, Tuple, V)).
-define(AT5(Tuple, V), ?AT4(Tuple, V); 5 -> setelement(5, Tuple, V)).
-define(AT6(Tuple, V), ?AT5(Tuple, V); 6 -> setelement(6, Tuple, V)).
-define(AT7(Tuple, V), ?AT6(Tuple, V); 7 -> setelement(7, Tuple, V)).
-define(AT8(Tuple, V), ?AT7(Tuple, V); 8 -> setelement(8, Tuple, V)).
-define(AT9(Tuple, V), ?AT8(Tuple, V); 9 -> setelement(9, Tuple, V)).
-define(AT10(Tuple, V), ?AT9(Tuple, V); 10 -> setelement(10, Tuple, V)).
-define(AT11(Tuple, V), ?AT10(Tuple, V); 11 -> setelement(11, Tuple, V)).
-define(AT12(Tuple, V), ?AT11(Tuple, V); 12 -> setelement(12, Tuple, V)).
-define(AT13(Tuple, V), ?AT12(Tuple, V); 13 -> setelement(13, Tuple, V)).
-define(AT14(Tuple, V), ?AT13(Tuple, V); 14 -> setelement(14, Tuple, V)).
-define(AT15(Tuple, V), ?AT14(Tuple, V); 15 -> setelement(15, Tuple, V)).
-define(AT16(Tuple, V), ?AT15(Tuple, V); 16 -> setelement(16, Tuple, V)).
-define(OF1, _).
-define(OF2, ?OF1, _).
-define(OF3, ?OF2, _).
-define(OF4, ?OF3, _).
-define(OF5, ?OF4, _).
-define(OF6, ?OF5, _).
-define(OF7, ?OF6, _).
-define(OF8, ?OF7, _).
-define(OF9, ?OF8, _).
-define(OF10, ?OF9, _).
-define(OF11, ?OF10, _).
-define(OF12, ?OF11, _).
-define(OF13, ?OF12, _).
-define(OF14, ?OF13, _).
-define(OF15, ?OF14, _).
-define(OF16, ?OF15, _).

%% Completion, coroutine steps, iterator records
-define(COMPLETION_NORMAL, normal_completion).
-define(COMPLETION_THROW, throw_completion).
-define(STEP_RETURN, step_return).
-define(STEP_THROW, step_throw).
-define(STEP_YIELD, step_yield).
-define(STEP_HAND_ON, step_hand_on).
-define(STEP_AWAIT, step_await).
-define(RESUMECOMPILED_TAG, resume_compiled).
-define(SUSPENDEDFRAME_TAG, suspended_frame).
-define(SUSPENDEDFRAME_TEMPLATE, 2).
-define(SUSPENDEDFRAME_UNIT, 9).
-define(ITERATORRECORD_TAG, iterator_record).
-define(ARC_ITER, arc_iter).
%% IterView
-define(VIEW_KEYS, keys_view).
-define(VIEW_VALUES, values_view).
-define(VIEW_ENTRIES, entries_view).

%% shapes shared with emitted code
%% the js exception as it is raised and caught, fixed by carder rt_exn
-define(JS_THROW(St, E), {wasm_exn, 0, [St, E]}).
%% what Call gives, where its agent is the variable Deeper, and it counts towards the depth
%% of calls, so that one without an end is a RangeError. Only once in a function
-define(COUNTED(St, Deeper, Call),
        case element(?AGENT_CALL_DEPTH, St) of
            Depth when Depth < ?MAX_CALL_DEPTH, tuple_size(St) =:= ?AGENT_SIZE ->
                Deeper = ?SET_AGENT(?AGENT_CALL_DEPTH, St, Depth + 1),
                try Call of
                    {Given, After} when tuple_size(After) =:= ?AGENT_SIZE ->
                        {Given, ?SET_AGENT(?AGENT_CALL_DEPTH, After, Depth)};
                    miss -> miss
                catch
                    error:?JS_THROW(After, Thrown) ->
                        arc_rt_store_ffi:throw(?SET_AGENT(?AGENT_CALL_DEPTH, After, Depth),
                                               Thrown)
                end;
            _ -> 'arc@rt@store':stack_overflow(St)
        end).
%% call frame handed to compiled code
-define(FRAME(This, Fn, Home, NewTarget), {This, Fn, Home, NewTarget}).

%% constants
%% bytecode key.max_array_index, 2^32 - 2
-define(MAX_ARRAY_INDEX, 4294967294).
%% limits.max_string_bytes
-define(MAX_STRING_BYTES, 268435456).
%% limits.max_safe_integer, 2^53 - 1
-define(MAX_SAFE_INT, 9007199254740991).
%% proto chain hops a kernel walks before it answers miss
-define(MAX_PROTO_HOPS, 64).
%% limits.shapes_to_spare
-define(SHAPES_TO_SPARE, 4096).
%% limits.max_names_met
-define(MAX_NAMES_MET, 256).
%% limits.max_shape_slots
-define(MAX_SHAPE_SLOTS, 64).
%% an index up to here, or this far past the end, needs no map to hold it
-define(MAX_GAP, 1024).
-define(MAX_DENSE_INDEX, 10000000).

%% the agent after a write to a global object, which its readers have to hear of
-define(GLOBAL_WRITTEN(St), arc_rt_store_ffi:global_written(St)).
%% and after one to a prototype that calls go straight past
-define(WATCHED_WRITTEN(St, Id), arc_rt_store_ffi:watched_written(St, Id)).
%% a prototype of the engine's own or a function, which keeps its kind when calls go
%% past it, as others look at that kind. arc_rt_callees_ffi knows which ones do
-define(IS_LISTED_KIND(Kind),
        (element(1, Kind) =:= ?NATIVEFN_TAG orelse element(1, Kind) =:= ?ARRAYOBJ_TAG
         orelse element(1, Kind) =:= ?STRINGOBJ_TAG orelse element(1, Kind) =:= ?BYTECODEFN_TAG)).
-define(LISTED_WRITTEN(St, Id), arc_rt_store_ffi:listed_written(St, Id)).

%% this many elements count as one cell towards the next collection
-define(ELEMENTS_PER_CELL_BITS, 4).

%% and so does this much text. It's made faster than what fills an array
-define(TEXT_PER_CELL_BITS, 11).
%% a shorter one is taken for what an object may have
-define(LONG_TEXT, 4096).
%% whether V is such a text, in either form
-define(IS_LONG_STR(V),
        (is_binary(V) andalso byte_size(V) >= ?LONG_TEXT
         orelse is_tuple(V) andalso tuple_size(V) =:= 4 andalso element(1, V) =:= ?STR_TAG
                andalso is_binary(element(2, V)) andalso byte_size(element(2, V)) >= ?LONG_TEXT)).

%% whether an operator that gave the long text V took new room for it, where Room is
%% how much there is of the binary V is in. An append that finds no room behind its
%% first part copies that and takes twice what it needs, and the next ones fill the rest
-define(NEW_ROOM(Room, V), Room =:= 2 * byte_size(V); Room =:= byte_size(V)).
-ifdef(ATOMVM).
-define(ROOM_OF(V), byte_size(V)).
-else.
-define(ROOM_OF(V), binary:referenced_byte_size(V)).
-endif.
%% asking for the room takes more than an append does, so appends ask for one text in
%% this many, and count it for the others. Which one goes by how many objects there are
%% and by the length of V: a loop that keeps such texts has made one or the other since
-define(WEIGHED_ONE_IN, 16).
-define(UNWEIGHED(A, V),
        ((A#agent.next_id bsr 3) + byte_size(V)) band (?WEIGHED_ONE_IN - 1) =/= 0).

%% the agent after an array grew, which brings the next collection nearer
-define(GROWN(St, Was, Len),
        (case (Len) bsr 8 =:= (Was) bsr 8 of
             true -> St;
             false -> arc_rt_store_ffi:weighed(St, max((Len) - (Was), 256))
         end)).

%% and after an object kept as a dictionary got one more than the Size properties it had,
%% of which each takes as much as 4 elements
-define(DICTIONARY_GROWN(St, Size),
        (case (Size) band 63 of
             63 -> arc_rt_store_ffi:weighed(St, 256);
             _ -> St
         end)).

%% and after the elements of a plain object went from Was to Elems
-define(NUMBERS_GROWN(St, Was, Elems),
        (case Elems of
             {?ELEMS_SPARSE, Map} when map_size(Map) band 63 =:= 0 ->
                 arc_rt_store_ffi:numbers_grown(St, Was, Elems);
             {?ELEMS_DENSE, {?VEC_TAG, Size, _, _, _, _}} when Size band 255 =:= 0 ->
                 arc_rt_store_ffi:numbers_grown(St, Was, Elems);
             _ -> St
         end)).

%% what comes behind an entry of a map, as {Key, Value, Rest} or none. The vm reads many at
%% once, so it's mostly there already, which saves a call for each
-define(NEXT_ENTRY(Rest),
        (case Rest of
             {_, _, _} -> Rest;
             _ -> maps:next(Rest)
         end)).

%% whether an object may hold so much that it counts for more than a cell
-define(MAY_BE_LARGE(Props, Elems), map_size(Props) > 64; Elems =/= ?ELEMS_NONE).

%% the same after a map or set went from one OrderedEntries to another
-define(TABLE_GROWN(St, Was, Table),
        (case ?IS_FEW(Table) orelse ?IS_FEW(Was) orelse
              (element(?ORDERED_NEXT_SEQ, Table) bsr 6)
                  - (element(?ORDERED_NEXT_SEQ, Was) bsr 6) of
             true -> St;
             0 -> St;
             Sixtyfours -> arc_rt_store_ffi:weighed(St, Sixtyfours bsl 8)
         end)).

%% shared kernels; each module instantiates them as one-line locals

%% the agent with Cell written at Id and next_id bumped
-define(ALLOC_CELL(St, Cells, Id, Cell),
        setelement(?AGENT_NEXT_ID,
                   ?SET_AGENT(?AGENT_CELLS, St, arc_rt_arena_ffi:set(Id, Cell, Cells)),
                   Id + 1)).

%% §7.4.16 the cell createiteratorresultobject makes
-define(ITER_RESULT_HELD,
        {?ITER_RESULT_SHAPE,
         #{?KEY_ID(?VALUE_KEY) => {?VALUE_KEY, 0}, ?KEY_ID(?DONE_KEY) => {?DONE_KEY, 1}}}).
-define(ITER_RESULT(St, V, Done),
        {?ITER_RESULT_HELD,
         ?REALM_SHARES(?REALMSHARED_OBJECT_PROTO, element(?AGENT_REALM, St)), V, Done}).

%% which builtin a native fn cell dispatches to, else none
-define(NATIVE_TOKEN(Cell),
        (case Cell of
             _ when element(1, Cell) =:= ?SOBJECT_TAG,
                    element(1, element(?SOBJECT_KIND, Cell)) =:= ?NATIVEFN_TAG ->
                 element(?NATIVEFN_TOKEN, element(?SOBJECT_KIND, Cell));
             _ -> none
         end)).

%% element at idx or the hole
-define(ELEM_AT(Els, Idx),
        (case Els of
             {?ELEMS_DENSE, ElemAtVec} -> arc_tree_array_ffi:get_or_hole(Idx, ElemAtVec);
             {?ELEMS_SPARSE, ElemAtMap} ->
                 case ElemAtMap of
                     #{Idx := ElemAtV} -> ElemAtV;
                     _ -> ?ELEMS_HOLE
                 end;
             {?ELEMS_SHIFTED, ElemAtOff, ElemAtVec} ->
                 arc_tree_array_ffi:get_or_hole(ElemAtOff + (Idx), ElemAtVec);
             _ -> ?ELEMS_HOLE
         end)).

%% a value where there was none
-define(ELEM_WRITE_GROW(Els, Idx, V),
        (case Els of
             {?ELEMS_DENSE, GrowVec} ->
                 case Idx =< arc_tree_array_ffi:size(GrowVec)
                      andalso Idx < ?MAX_DENSE_INDEX of
                     true -> {?ELEMS_DENSE, arc_tree_array_ffi:set(Idx, V, GrowVec)};
                     false -> arc_rt_elements_ffi:set(Els, Idx, V)
                 end;
             _ -> arc_rt_elements_ffi:set(Els, Idx, V)
         end)).

%% what a shape files the transition for adding K under
-define(SHAPE_STEP(K),
        (case ?ID_IS_EXACT(?KEY_ID(K)) of
             true -> ?KEY_ID(K);
             false when element(1, K) =:= ?KEY_NAMED -> ?KEY_TEXT(K);
             false -> K
         end)).
-define(WITHOUT_STEP(K), (bnot ?KEY_ID(K))).
%% from this many properties on, a sort is not the fastest way to go over them in order
-define(LARGE_DICTIONARY, 128).
%% known successor shape for a step, as its objects hold it, else miss
-define(SHAPED_NEXT(Shapes, Sid, Step),
        (case Shapes of
             #{Sid := {?SHAPE_TAG, _, _, #{Step := NextShape}, _, _, _}}
               when is_tuple(NextShape) -> NextShape;
             _ -> miss
         end)).

%% Memo is what plain_write_protos holds for a proto: does its chain leave a
%% write under this id alone?
-define(LETS_WRITE(Memo, Id),
        ((Memo =:= nil andalso Id =/= ?KEY_ID(?PROTO_KEY))
         orelse (is_map(Memo) andalso not ?IN_MAP(Id, Memo)))).

%% false for exotic or virtual named keys; needs a local birth_plain/2
%% length and name are short, so their ids alone tell them apart
-define(NAMED_KEY_IS_PLAIN(Kind, K),
        (case Kind of
             ?ORDINARY -> true;
             _ when is_atom(Kind) -> true;
             _ ->
                 case element(1, Kind) of
                     ?PROXYOBJ_TAG -> false;
                     ?MODULENS_TAG -> false;
                     ?TYPEDARRAYOBJ_TAG -> ?TYPED_ARRAY_KEY_IS_PLAIN(K);
                     ?ARRAYOBJ_TAG -> ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY);
                     ?STRINGOBJ_TAG -> ?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY);
                     ?BYTECODEFN_TAG ->
                         birth_plain(element(?BYTECODEFN_BIRTH, Kind), K);
                     ?COMPILEDFN_TAG ->
                         birth_plain(element(?COMPILEDFN_BIRTH, Kind), K);
                     ?NATIVEFN_TAG ->
                         birth_plain(element(?NATIVEFN_BIRTH, Kind), K);
                     ?BOUNDFN_TAG ->
                         birth_plain(element(?BOUNDFN_BIRTH, Kind), K);
                     _ -> true
                 end
         end)).

%% length, name, prototype are not in props until birth settles
-define(LAZY_KEY_IS_PLAIN(Birth, K),
        (case Birth of
             ?BIRTH_SETTLED -> true;
             _ when ?KEY_ID(K) =:= ?KEY_ID(?LENGTH_KEY) -> false;
             _ when ?KEY_ID(K) =:= ?KEY_ID(?NAME_KEY) -> false;
             _ when ?KEY_ID(K) =:= ?KEY_ID(?PROTOTYPE_KEY) ->
                 element(?BIRTHPENDING_PROTOTYPE_PARENT, Birth) =:= ?NONE;
             _ -> true
         end)).

%% the same for a small closure, none of whose properties are in it
-define(CLOSURE_KEY_IS_PLAIN(Template, K),
        (?KEY_ID(K) =/= ?KEY_ID(?LENGTH_KEY) andalso ?KEY_ID(K) =/= ?KEY_ID(?NAME_KEY) andalso
         (?KEY_ID(K) =/= ?KEY_ID(?PROTOTYPE_KEY) orelse
          element(?FUNCTEMPLATE_IS_CONSTRUCTOR, Template) =:= false))).

%% inline cache entry tags in store ics
-define(IC_READ, ic_read).
-define(IC_CALL, ic_call).
-define(IC_INIT, ic_init).
-define(IC_LITERAL, ic_literal).
-define(IC_GLOBAL, ic_global).
-define(IC_OFF, ic_off).
%% IcCallMatch tags
-define(ICPLAIN_TAG, ic_plain).
-define(ICOWN_TAG, ic_own).
-define(ICPRIM_TAG, ic_prim).

-endif.
