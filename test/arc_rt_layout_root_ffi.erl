-module(arc_rt_layout_root_ffi).
-export([idx/1, tag/1, element_of/2, size_of/1,
         compiled_fn_parts/1, direct_entry/3, is_plain_fn/1, plain_entry/3,
         slot_at/2, slot_set/3, frame/4, is_js_number/1, is_inf/1, is_str/1,
         is_nullish/1, elem_at/2, elem_write_grow/3, native_token/1, fields/1,
         named_plain/2, birth_plain/2, shaped_next/3, thread_records/0,
         gleam_record/1, unit_site/2]).

-compile({inline, [birth_plain/2]}).

-include("arc/interp/arc_interp_thread.hrl").

unit_site(Unit, Site) -> ?UNIT_SITE(Unit, Site).

idx(<<"AGENT_SIZE">>) -> ?AGENT_SIZE;
idx(<<"AGENT_STORE">>) -> ?AGENT_STORE;
idx(<<"AGENT_REALM">>) -> ?AGENT_REALM;
idx(<<"AGENT_CELLS">>) -> ?AGENT_CELLS;
idx(<<"AGENT_NEXT_ID">>) -> ?AGENT_NEXT_ID;
idx(<<"STORE_PINNED_ROOTS">>) -> ?STORE_PINNED_ROOTS;
idx(<<"AGENT_PROP_SEQ">>) -> ?AGENT_PROP_SEQ;
idx(<<"STORE_SHAPES">>) -> ?STORE_SHAPES;
idx(<<"STORE_NEXT_SHAPE">>) -> ?STORE_NEXT_SHAPE;
idx(<<"STORE_SIZE">>) -> ?STORE_SIZE;
idx(<<"STORE_ICS">>) -> ?STORE_ICS;
idx(<<"STORE_PLAIN_WRITE_PROTOS">>) -> ?STORE_PLAIN_WRITE_PROTOS;
idx(<<"STORE_META">>) -> ?STORE_META;
idx(<<"STOREMETA_PLAIN_INDEX_PROTOS">>) -> ?STOREMETA_PLAIN_INDEX_PROTOS;
idx(<<"STOREMETA_JSON_KEYS">>) -> ?STOREMETA_JSON_KEYS;
idx(<<"STOREMETA_SIZE">>) -> ?STOREMETA_SIZE;
idx(<<"STORE_GLOBAL_EPOCH">>) -> ?STORE_GLOBAL_EPOCH;
idx(<<"REALM_OBJECT">>) -> ?REALM_OBJECT;
idx(<<"REALM_FUNCTION">>) -> ?REALM_FUNCTION;
idx(<<"REALM_ARRAY">>) -> ?REALM_ARRAY;
idx(<<"REALM_STRING">>) -> ?REALM_STRING;
idx(<<"REALM_NUMBER">>) -> ?REALM_NUMBER;
idx(<<"REALM_ARRAY_BUFFER">>) -> ?REALM_ARRAY_BUFFER;
idx(<<"REALM_TYPED_ARRAYS">>) -> ?REALM_TYPED_ARRAYS;
idx(<<"REALM_ITERATOR_PROTO">>) -> ?REALM_ITERATOR_PROTO;
idx(<<"REALM_ARRAY_ITER_PROTO">>) -> ?REALM_ARRAY_ITER_PROTO;
idx(<<"REALM_STRING_ITER_PROTO">>) -> ?REALM_STRING_ITER_PROTO;
idx(<<"REALM_MAP">>) -> ?REALM_MAP;
idx(<<"REALM_DATE">>) -> ?REALM_DATE;
idx(<<"REALM_REGEXP">>) -> ?REALM_REGEXP;
idx(<<"REALM_SET">>) -> ?REALM_SET;
idx(<<"REALM_MAP_ITER_PROTO">>) -> ?REALM_MAP_ITER_PROTO;
idx(<<"REALM_SET_ITER_PROTO">>) -> ?REALM_SET_ITER_PROTO;
idx(<<"REALM_GLOBAL_OBJECT">>) -> ?REALM_GLOBAL_OBJECT;
idx(<<"REALM_ID">>) -> ?REALM_ID;
idx(<<"REALM_MATCHES_PROTO">>) -> ?REALM_MATCHES_PROTO;
idx(<<"REALM_GENERATOR">>) -> ?REALM_GENERATOR;
idx(<<"REALM_SIZE">>) -> ?REALM_SIZE;
idx(<<"BUILTINPAIR_PROTOTYPE">>) -> ?BUILTINPAIR_PROTOTYPE;
idx(<<"BUILTINPAIR_CONSTRUCTOR">>) -> ?BUILTINPAIR_CONSTRUCTOR;
idx(<<"FIRST_ID">>) -> ?FIRST_ID;
idx(<<"SOBJECT_KIND">>) -> ?SOBJECT_KIND;
idx(<<"SOBJECT_PROTO">>) -> ?SOBJECT_PROTO;
idx(<<"SOBJECT_PROPS">>) -> ?SOBJECT_PROPS;
idx(<<"SOBJECT_ELEMENTS">>) -> ?SOBJECT_ELEMENTS;
idx(<<"SOBJECT_EXTENSIBLE">>) -> ?SOBJECT_EXTENSIBLE;
idx(<<"SOBJECT_SIZE">>) -> ?SOBJECT_SIZE;
idx(<<"SARRAY_ITEMS">>) -> ?SARRAY_ITEMS;
idx(<<"SARRAY_PROTO">>) -> ?SARRAY_PROTO;
idx(<<"SARRAY_SIZE">>) -> ?SARRAY_SIZE;
idx(<<"SSHAPEDOBJECT_SHAPE">>) -> ?SSHAPEDOBJECT_SHAPE;
idx(<<"SSHAPEDOBJECT_PROTO">>) -> ?SSHAPEDOBJECT_PROTO;
idx(<<"SSHAPEDOBJECT_SLOTS">>) -> ?SSHAPEDOBJECT_SLOTS;
idx(<<"SSHAPEDOBJECT_SIZE">>) -> ?SSHAPEDOBJECT_SIZE;
idx(<<"SHAPE_SLOT_COUNT">>) -> ?SHAPE_SLOT_COUNT;
idx(<<"SHAPE_HELD">>) -> ?SHAPE_HELD;
idx(<<"SHAPE_TRANSITIONS">>) -> ?SHAPE_TRANSITIONS;
idx(<<"SHAPE_KEYS">>) -> ?SHAPE_KEYS;
idx(<<"SHAPE_COPIES">>) -> ?SHAPE_COPIES;
idx(<<"SHAPE_NAMES">>) -> ?SHAPE_NAMES;
idx(<<"SHAPE_SIZE">>) -> ?SHAPE_SIZE;
idx(<<"COMPILEDFN_CODE">>) -> ?COMPILEDFN_CODE;
idx(<<"COMPILEDFN_HOME_OBJECT">>) -> ?COMPILEDFN_HOME_OBJECT;
idx(<<"COMPILEDFN_FLAGS">>) -> ?COMPILEDFN_FLAGS;
idx(<<"COMPILEDFN_FIELDS_INIT">>) -> ?COMPILEDFN_FIELDS_INIT;
idx(<<"COMPILEDFN_DIRECT_ENTRY">>) -> ?COMPILEDFN_DIRECT_ENTRY;
idx(<<"DIRECT_ENTRY_SIZE">>) -> ?DIRECT_ENTRY_SIZE;
idx(<<"COMPILEDFN_NAME">>) -> ?COMPILEDFN_NAME;
idx(<<"COMPILEDFN_LENGTH">>) -> ?COMPILEDFN_LENGTH;
idx(<<"COMPILEDFN_BIRTH">>) -> ?COMPILEDFN_BIRTH;
idx(<<"COMPILEDFN_SIZE">>) -> ?COMPILEDFN_SIZE;
idx(<<"BYTECODEFN_TEMPLATE">>) -> ?BYTECODEFN_TEMPLATE;
idx(<<"BYTECODEFN_UNIT">>) -> ?BYTECODEFN_UNIT;
idx(<<"BYTECODEFN_BIRTH">>) -> ?BYTECODEFN_BIRTH;
idx(<<"SARGUMENTS_ITEMS">>) -> ?SARGUMENTS_ITEMS;
idx(<<"SARGUMENTS_CALLEE">>) -> ?SARGUMENTS_CALLEE;
idx(<<"SARGUMENTS_SHARED">>) -> ?SARGUMENTS_SHARED;
idx(<<"SARGUMENTS_SIZE">>) -> ?SARGUMENTS_SIZE;
idx(<<"REALMSHARED_ARRAY_VALUES">>) -> ?REALMSHARED_ARRAY_VALUES;
idx(<<"REALMSHARED_THROW_TYPE_ERROR">>) -> ?REALMSHARED_THROW_TYPE_ERROR;
idx(<<"SCLOSURE_TEMPLATE">>) -> ?SCLOSURE_TEMPLATE;
idx(<<"SCLOSURE_ENV">>) -> ?SCLOSURE_ENV;
idx(<<"SCLOSURE_HOME_OBJECT">>) -> ?SCLOSURE_HOME_OBJECT;
idx(<<"SCLOSURE_UNIT">>) -> ?SCLOSURE_UNIT;
idx(<<"SCLOSURE_SIZE">>) -> ?SCLOSURE_SIZE;
idx(<<"UNIT_ID">>) -> ?UNIT_ID;
idx(<<"UNIT_REALM">>) -> ?UNIT_REALM;
idx(<<"UNIT_SHARED">>) -> ?UNIT_SHARED;
idx(<<"UNIT_SIZE">>) -> ?UNIT_SIZE;
idx(<<"SUSPENDEDFRAME_UNIT">>) -> ?SUSPENDEDFRAME_UNIT;
idx(<<"BOUNDFN_BIRTH">>) -> ?BOUNDFN_BIRTH;
idx(<<"BIRTHPENDING_PROTOTYPE_PARENT">>) -> ?BIRTHPENDING_PROTOTYPE_PARENT;
idx(<<"BYTECODEFN_SIZE">>) -> ?BYTECODEFN_SIZE;
idx(<<"NATIVEFN_TOKEN">>) -> ?NATIVEFN_TOKEN;
idx(<<"NATIVEFN_NAME">>) -> ?NATIVEFN_NAME;
idx(<<"NATIVEFN_LENGTH">>) -> ?NATIVEFN_LENGTH;
idx(<<"NATIVEFN_CONSTRUCTIBLE">>) -> ?NATIVEFN_CONSTRUCTIBLE;
idx(<<"NATIVEFN_BIRTH">>) -> ?NATIVEFN_BIRTH;
idx(<<"NATIVEFN_SIZE">>) -> ?NATIVEFN_SIZE;
idx(<<"ARRAYOBJ_LENGTH">>) -> ?ARRAYOBJ_LENGTH;
idx(<<"ARRAYOBJ_SIZE">>) -> ?ARRAYOBJ_SIZE;
idx(<<"ARGUMENTSOBJ_MAPPED">>) -> ?ARGUMENTSOBJ_MAPPED;
idx(<<"ARGUMENTSOBJ_SIZE">>) -> ?ARGUMENTSOBJ_SIZE;
idx(<<"STRINGOBJ_VALUE">>) -> ?STRINGOBJ_VALUE;
idx(<<"ARRAYITERATOR_TARGET">>) -> ?ARRAYITERATOR_TARGET;
idx(<<"ARRAYITERATOR_INDEX">>) -> ?ARRAYITERATOR_INDEX;
idx(<<"ARRAYITERATOR_KIND">>) -> ?ARRAYITERATOR_KIND;
idx(<<"ARRAYITERATOR_SIZE">>) -> ?ARRAYITERATOR_SIZE;
idx(<<"SGENERATOR_PROTO">>) -> ?SGENERATOR_PROTO;
idx(<<"SGENERATOR_BODY">>) -> ?SGENERATOR_BODY;
idx(<<"SGENERATOR_SIZE">>) -> ?SGENERATOR_SIZE;
idx(<<"GENERATOROBJ_BODY">>) -> ?GENERATOROBJ_BODY;
idx(<<"GENERATOROBJ_SIZE">>) -> ?GENERATOROBJ_SIZE;
idx(<<"BODYWAITS_RESUME">>) -> ?BODYWAITS_RESUME;
idx(<<"SBOX_VALUE">>) -> ?SBOX_VALUE;
idx(<<"FNFLAGS_IS_CONSTRUCTOR">>) -> ?FNFLAGS_IS_CONSTRUCTOR;
idx(<<"FNFLAGS_IS_CLASS_CONSTRUCTOR">>) -> ?FNFLAGS_IS_CLASS_CONSTRUCTOR;
idx(<<"FNFLAGS_IS_DERIVED_CONSTRUCTOR">>) -> ?FNFLAGS_IS_DERIVED_CONSTRUCTOR;
idx(<<"FNFLAGS_IS_ARROW">>) -> ?FNFLAGS_IS_ARROW;
idx(<<"FNFLAGS_IS_GENERATOR">>) -> ?FNFLAGS_IS_GENERATOR;
idx(<<"FNFLAGS_IS_ASYNC">>) -> ?FNFLAGS_IS_ASYNC;
idx(<<"FNFLAGS_IS_STRICT">>) -> ?FNFLAGS_IS_STRICT;
idx(<<"FNFLAGS_SIZE">>) -> ?FNFLAGS_SIZE;
idx(<<"WRITABLE">>) -> ?WRITABLE;
idx(<<"ENUMERABLE">>) -> ?ENUMERABLE;
idx(<<"CONFIGURABLE">>) -> ?CONFIGURABLE;
idx(<<"PLAIN_FLAGS">>) -> ?PLAIN_FLAGS;
idx(<<"ACCESSORPROPERTY_GET">>) -> ?ACCESSORPROPERTY_GET;
idx(<<"ACCESSORPROPERTY_SET">>) -> ?ACCESSORPROPERTY_SET;
idx(<<"ACCESSORPROPERTY_ENUMERABLE">>) -> ?ACCESSORPROPERTY_ENUMERABLE;
idx(<<"ACCESSORPROPERTY_SEQ">>) -> ?ACCESSORPROPERTY_SEQ;
idx(<<"ACCESSORPROPERTY_SIZE">>) -> ?ACCESSORPROPERTY_SIZE;
idx(<<"LEXICAL_GLOBAL_VALUE">>) -> ?LEXICAL_GLOBAL_VALUE;
idx(<<"MAX_ARRAY_INDEX">>) -> ?MAX_ARRAY_INDEX;
idx(<<"MAX_STRING_BYTES">>) -> ?MAX_STRING_BYTES;
idx(<<"MAX_SAFE_INT">>) -> ?MAX_SAFE_INT;
idx(<<"MAX_DENSE_INDEX">>) -> ?MAX_DENSE_INDEX;
idx(<<"MAX_GAP">>) -> ?MAX_GAP;
idx(<<"MAX_SHAPE_SLOTS">>) -> ?MAX_SHAPE_SLOTS;
idx(<<"SHAPES_TO_SPARE">>) -> ?SHAPES_TO_SPARE;
idx(<<"AGENT_GC_AT">>) -> ?AGENT_GC_AT;
idx(<<"WATCH_NEXT_AT">>) -> ?WATCH_NEXT_AT;
idx(<<"WATCH_GC_AT">>) -> ?WATCH_GC_AT;
idx(<<"WATCH_SIZE">>) -> ?WATCH_SIZE;
idx(<<"NESTED_ROOM">>) -> ?NESTED_ROOM;
idx(<<"AGENT_REGEXP_STATICS">>) -> ?AGENT_REGEXP_STATICS;
idx(<<"STORE_CALLEES">>) -> ?STORE_CALLEES;
idx(<<"AGENT_GLOBALS">>) -> ?AGENT_GLOBALS;
idx(<<"STORE_OPS">>) -> ?STORE_OPS;
idx(<<"STORE_MICROTASKS">>) -> ?STORE_MICROTASKS;
idx(<<"STOREMETA_ASYNC_CONTEXT">>) -> ?STOREMETA_ASYNC_CONTEXT;
idx(<<"REALM_PROMISE">>) -> ?REALM_PROMISE;
idx(<<"REALM_LEXICAL_GLOBALS">>) -> ?REALM_LEXICAL_GLOBALS;
idx(<<"REALM_SHARED">>) -> ?REALM_SHARED;
idx(<<"REALMSHARED_OBJECT_PROTO">>) -> ?REALMSHARED_OBJECT_PROTO;
idx(<<"REALMSHARED_ARRAY_PROTO">>) -> ?REALMSHARED_ARRAY_PROTO;
idx(<<"REALMSHARED_FUNCTION_PROTO">>) -> ?REALMSHARED_FUNCTION_PROTO;
idx(<<"REALMSHARED_ASYNC_PROTO">>) -> ?REALMSHARED_ASYNC_PROTO;
idx(<<"REALMSHARED_CONSTRUCTOR_BIRTH">>) -> ?REALMSHARED_CONSTRUCTOR_BIRTH;
idx(<<"REALMSHARED_PROMISE_PROTO">>) -> ?REALMSHARED_PROMISE_PROTO;
idx(<<"PLAIN_EMPTY_SHAPE">>) -> ?PLAIN_EMPTY_SHAPE;
idx(<<"ITER_RESULT_SHAPE">>) -> ?ITER_RESULT_SHAPE;
idx(<<"FUNCTEMPLATE_NAME">>) -> ?FUNCTEMPLATE_NAME;
idx(<<"FUNCTEMPLATE_BYTECODE">>) -> ?FUNCTEMPLATE_BYTECODE;
idx(<<"FUNCTEMPLATE_FUNCTIONS">>) -> ?FUNCTEMPLATE_FUNCTIONS;
idx(<<"FUNCTEMPLATE_ENV_DESCRIPTORS">>) -> ?FUNCTEMPLATE_ENV_DESCRIPTORS;
idx(<<"FUNCTEMPLATE_IS_ASYNC">>) -> ?FUNCTEMPLATE_IS_ASYNC;
idx(<<"FUNCTEMPLATE_IS_CONSTRUCTOR">>) -> ?FUNCTEMPLATE_IS_CONSTRUCTOR;
idx(<<"FUNCTEMPLATE_LEXICAL">>) -> ?FUNCTEMPLATE_LEXICAL;
idx(<<"FUNCTEMPLATE_REGS">>) -> ?FUNCTEMPLATE_REGS;
idx(<<"FUNCTEMPLATE_CODE">>) -> ?FUNCTEMPLATE_CODE;
idx(<<"FUNCTEMPLATE_ID">>) -> ?FUNCTEMPLATE_ID;
idx(<<"SUSPENDEDFRAME_TEMPLATE">>) -> ?SUSPENDEDFRAME_TEMPLATE;
idx(<<"FUNCTEMPLATE_SIZE">>) -> ?FUNCTEMPLATE_SIZE;
idx(<<"ORDERED_ENTRIES">>) -> ?ORDERED_ENTRIES;
idx(<<"ORDERED_NEXT_SEQ">>) -> ?ORDERED_NEXT_SEQ;
idx(<<"MAX_CALL_DEPTH">>) -> ?MAX_CALL_DEPTH.

tag(<<"AGENT_TAG">>) -> ?AGENT_TAG;
tag(<<"WATCH_TAG">>) -> ?WATCH_TAG;
tag(<<"APPENDED_TAG">>) -> ?APPENDED_TAG;
tag(<<"ORDERED_TAG">>) -> ?ORDERED_TAG;
tag(<<"SOME">>) -> ?SOME;
tag(<<"NONE">>) -> ?NONE;
tag(<<"STORE_TAG">>) -> ?STORE_TAG;
tag(<<"REALM_TAG">>) -> ?REALM_TAG;
tag(<<"BUILTINPAIR_TAG">>) -> ?BUILTINPAIR_TAG;
tag(<<"STR_TAG">>) -> ?STR_TAG;
tag(<<"SBOX_TAG">>) -> ?SBOX_TAG;
tag(<<"SOBJECT_TAG">>) -> ?SOBJECT_TAG;
tag(<<"SARRAY_TAG">>) -> ?SARRAY_TAG;
tag(<<"SSHAPEDOBJECT_TAG">>) -> ?SSHAPEDOBJECT_TAG;
tag(<<"SHAPE_TAG">>) -> ?SHAPE_TAG;
tag(<<"STEP_RETURN">>) -> ?STEP_RETURN;
tag(<<"STEP_THROW">>) -> ?STEP_THROW;
tag(<<"STEP_YIELD">>) -> ?STEP_YIELD;
tag(<<"STEP_HAND_ON">>) -> ?STEP_HAND_ON;
tag(<<"STEP_AWAIT">>) -> ?STEP_AWAIT;
tag(<<"RESUMECOMPILED_TAG">>) -> ?RESUMECOMPILED_TAG;
tag(<<"SUSPENDEDFRAME_TAG">>) -> ?SUSPENDEDFRAME_TAG;
tag(<<"BODYWAITS_TAG">>) -> ?BODYWAITS_TAG;
tag(<<"BODYRUNS">>) -> ?BODYRUNS;
tag(<<"BODYENDED">>) -> ?BODYENDED;
tag(<<"COMPILEDFN_TAG">>) -> ?COMPILEDFN_TAG;
tag(<<"DIRECT_ENTRY_TAG">>) -> ?DIRECT_ENTRY_TAG;
tag(<<"BIRTH_SETTLED">>) -> ?BIRTH_SETTLED;
tag(<<"BIRTHPENDING_TAG">>) -> ?BIRTHPENDING_TAG;
tag(<<"SASYNCGEN_TAG">>) -> ?SASYNCGEN_TAG;
tag(<<"SASYNCCONTEXT_TAG">>) -> ?SASYNCCONTEXT_TAG;
tag(<<"BYTECODEFN_TAG">>) -> ?BYTECODEFN_TAG;
tag(<<"SARGUMENTS_TAG">>) -> ?SARGUMENTS_TAG;
tag(<<"SCLOSURE_TAG">>) -> ?SCLOSURE_TAG;
tag(<<"UNIT_TAG">>) -> ?UNIT_TAG;
tag(<<"NATIVEFN_TAG">>) -> ?NATIVEFN_TAG;
tag(<<"ARRAYOBJ_TAG">>) -> ?ARRAYOBJ_TAG;
tag(<<"ARGUMENTSOBJ_TAG">>) -> ?ARGUMENTSOBJ_TAG;
tag(<<"ARRAYITERATOR_TAG">>) -> ?ARRAYITERATOR_TAG;
tag(<<"ARRAYITER_VALUES">>) -> ?ARRAYITER_VALUES;
tag(<<"ARRAYITER_KEYS">>) -> ?ARRAYITER_KEYS;
tag(<<"MAPITERATOR_TAG">>) -> ?MAPITERATOR_TAG;
tag(<<"MAPITER_KEYS">>) -> ?MAPITER_KEYS;
tag(<<"MAPITER_VALUES">>) -> ?MAPITER_VALUES;
tag(<<"SETITERATOR_TAG">>) -> ?SETITERATOR_TAG;
tag(<<"REGEXPSTRINGITERATOR_TAG">>) -> ?REGEXPSTRINGITERATOR_TAG;
tag(<<"MATCHES_DONE">>) -> ?MATCHES_DONE;
tag(<<"SETITER_VALUES">>) -> ?SETITER_VALUES;
tag(<<"SGENERATOR_TAG">>) -> ?SGENERATOR_TAG;
tag(<<"GENERATOROBJ_TAG">>) -> ?GENERATOROBJ_TAG;
tag(<<"TOKEN_ARRAY_ITER_NEXT">>) -> ?TOKEN_ARRAY_ITER_NEXT;
tag(<<"TOKEN_GENERATOR_NEXT">>) -> ?TOKEN_GENERATOR_NEXT;
tag(<<"TOKEN_GENERATOR_RETURN">>) -> ?TOKEN_GENERATOR_RETURN;
tag(<<"TOKEN_ARRAY_VALUES">>) -> ?TOKEN_ARRAY_VALUES;
tag(<<"TOKEN_TYPED_ARRAY_VALUES">>) -> ?TOKEN_TYPED_ARRAY_VALUES;
tag(<<"TOKEN_ARRAY_KEYS">>) -> ?TOKEN_ARRAY_KEYS;
tag(<<"TOKEN_ARRAY_ENTRIES">>) -> ?TOKEN_ARRAY_ENTRIES;
tag(<<"TOKEN_MAP_KEYS">>) -> ?TOKEN_MAP_KEYS;
tag(<<"TOKEN_MAP_VALUES">>) -> ?TOKEN_MAP_VALUES;
tag(<<"TOKEN_SET_ENTRIES">>) -> ?TOKEN_SET_ENTRIES;
tag(<<"TOKEN_RETURN_THIS">>) -> ?TOKEN_RETURN_THIS;
tag(<<"TOKEN_OBJECT_VALUE_OF">>) -> ?TOKEN_OBJECT_VALUE_OF;
tag(<<"TOKEN_OBJECT_TO_STRING">>) -> ?TOKEN_OBJECT_TO_STRING;
tag(<<"TOKEN_DATE_VALUE_OF">>) -> ?TOKEN_DATE_VALUE_OF;
tag(<<"TOKEN_DATE_GET_TIME">>) -> ?TOKEN_DATE_GET_TIME;
tag(<<"TOKEN_DATE_TO_STRING">>) -> ?TOKEN_DATE_TO_STRING;
tag(<<"TOKEN_DATE_TO_PRIMITIVE">>) -> ?TOKEN_DATE_TO_PRIMITIVE;
tag(<<"TOKEN_ERROR_TO_STRING">>) -> ?TOKEN_ERROR_TO_STRING;
tag(<<"VIEW_KEYS">>) -> ?VIEW_KEYS;
tag(<<"VIEW_VALUES">>) -> ?VIEW_VALUES;
tag(<<"VIEW_ENTRIES">>) -> ?VIEW_ENTRIES;
tag(<<"TOKEN_STRING_ITER">>) -> ?TOKEN_STRING_ITER;
tag(<<"TOKEN_STRING_ITER_NEXT">>) -> ?TOKEN_STRING_ITER_NEXT;
tag(<<"TOKEN_MATCHES_NEXT">>) -> ?TOKEN_MATCHES_NEXT;
tag(<<"TOKEN_MAP_ENTRIES">>) -> ?TOKEN_MAP_ENTRIES;
tag(<<"TOKEN_MAP_ITER_NEXT">>) -> ?TOKEN_MAP_ITER_NEXT;
tag(<<"TOKEN_SET_VALUES">>) -> ?TOKEN_SET_VALUES;
tag(<<"TOKEN_SET_ITER_NEXT">>) -> ?TOKEN_SET_ITER_NEXT;
tag(<<"ITERATORN_TAG">>) -> ?ITERATORN_TAG;
tag(<<"VEC_TAG">>) -> ?VEC_TAG;
tag(<<"ORDINARY">>) -> ?ORDINARY;
tag(<<"PROXYOBJ_TAG">>) -> ?PROXYOBJ_TAG;
tag(<<"STRINGOBJ_TAG">>) -> ?STRINGOBJ_TAG;
tag(<<"FNFLAGS_TAG">>) -> ?FNFLAGS_TAG;
tag(<<"ACCESSORPROPERTY_TAG">>) -> ?ACCESSORPROPERTY_TAG;
tag(<<"KEY_NAMED">>) -> ?KEY_NAMED;
tag(<<"KEY_INDEX">>) -> ?KEY_INDEX;
tag(<<"KEY_PRIVATE">>) -> ?KEY_PRIVATE;
tag(<<"KEY_PRIVATE_METHOD">>) -> ?KEY_PRIVATE_METHOD;
tag(<<"KEY_SYMBOL">>) -> ?KEY_SYMBOL;
tag(<<"SYMBOL_HAS_INSTANCE">>) -> ?SYMBOL_HAS_INSTANCE;
tag(<<"ELEMS_NONE">>) -> ?ELEMS_NONE;
tag(<<"FROZEN">>) -> ?FROZEN;
tag(<<"ELEMS_DENSE">>) -> ?ELEMS_DENSE;
tag(<<"ELEMS_SPARSE">>) -> ?ELEMS_SPARSE;
tag(<<"ELEMS_SHIFTED">>) -> ?ELEMS_SHIFTED;
tag(<<"ELEMS_HOLE">>) -> ?ELEMS_HOLE;
tag(<<"COMPLETION_NORMAL">>) -> ?COMPLETION_NORMAL;
tag(<<"COMPLETION_THROW">>) -> ?COMPLETION_THROW;
tag(<<"STORE_FREE_CELL">>) -> ?STORE_FREE_CELL;
tag(<<"BOUNDFN_TAG">>) -> ?BOUNDFN_TAG;
tag(<<"TYPEDARRAYOBJ_TAG">>) -> ?TYPEDARRAYOBJ_TAG;
tag(<<"MODULENS_TAG">>) -> ?MODULENS_TAG;
tag(<<"MAPOBJ_TAG">>) -> ?MAPOBJ_TAG;
tag(<<"WEAKMAPOBJ_TAG">>) -> ?WEAKMAPOBJ_TAG;
tag(<<"WEAKOBJKEY_TAG">>) -> ?WEAKOBJKEY_TAG;
tag(<<"DATEOBJ_TAG">>) -> ?DATEOBJ_TAG;
tag(<<"REGEXPOBJ_TAG">>) -> ?REGEXPOBJ_TAG;
tag(<<"NOT_COMPILED">>) -> ?NOT_COMPILED;
tag(<<"NO_GROUP_NAMES">>) -> ?NO_GROUP_NAMES;
tag(<<"SETOBJ_TAG">>) -> ?SETOBJ_TAG;
tag(<<"GLOBALOBJ">>) -> ?GLOBALOBJ;
tag(<<"WATCHEDOBJ">>) -> ?WATCHEDOBJ;
tag(<<"ITERATORRECORD_TAG">>) -> ?ITERATORRECORD_TAG;
tag(<<"LENGTH_KEY">>) -> ?LENGTH_KEY;
tag(<<"NAME_KEY">>) -> ?NAME_KEY;
tag(<<"PROTOTYPE_KEY">>) -> ?PROTOTYPE_KEY;
tag(<<"CALLEE_KEY">>) -> ?CALLEE_KEY;
tag(<<"PROTO_KEY">>) -> ?PROTO_KEY;
tag(<<"TO_JSON_KEY">>) -> ?TO_JSON_KEY;
tag(<<"DONE_KEY">>) -> ?DONE_KEY;
tag(<<"TO_STRING_KEY">>) -> ?TO_STRING_KEY;
tag(<<"VALUE_OF_KEY">>) -> ?VALUE_OF_KEY;
tag(<<"MESSAGE_KEY">>) -> ?MESSAGE_KEY;
tag(<<"VALUE_KEY">>) -> ?VALUE_KEY;
tag(<<"ITERATOR_KEY">>) -> ?ITERATOR_KEY;
tag(<<"NEXT_KEY">>) -> ?NEXT_KEY;
tag(<<"CONSTRUCTOR_KEY">>) -> ?CONSTRUCTOR_KEY;
tag(<<"KEYS_KEY">>) -> ?KEYS_KEY;
tag(<<"VALUES_KEY">>) -> ?VALUES_KEY;
tag(<<"ENTRIES_KEY">>) -> ?ENTRIES_KEY;
tag(<<"RETURN_KEY">>) -> ?RETURN_KEY;
tag(<<"LAST_INDEX_KEY">>) -> ?LAST_INDEX_KEY;
tag(<<"INDEX_KEY">>) -> ?INDEX_KEY;
tag(<<"INPUT_KEY">>) -> ?INPUT_KEY;
tag(<<"GROUPS_KEY">>) -> ?GROUPS_KEY;
tag(<<"THEN_KEY">>) -> ?THEN_KEY;
tag(<<"SYMBOL_ITERATOR">>) -> ?SYMBOL_ITERATOR;
tag(<<"SYMBOL_IS_CONCAT_SPREADABLE">>) -> ?SYMBOL_IS_CONCAT_SPREADABLE;
tag(<<"SYMBOL_SPECIES">>) -> ?SYMBOL_SPECIES;
tag(<<"SYMBOL_TO_PRIMITIVE">>) -> ?SYMBOL_TO_PRIMITIVE;
tag(<<"SYMBOL_TO_STRING_TAG">>) -> ?SYMBOL_TO_STRING_TAG;
tag(<<"IC_READ">>) -> ?IC_READ;
tag(<<"IC_CALL">>) -> ?IC_CALL;
tag(<<"IC_INIT">>) -> ?IC_INIT;
tag(<<"IC_LITERAL">>) -> ?IC_LITERAL;
tag(<<"IC_GLOBAL">>) -> ?IC_GLOBAL;
tag(<<"IC_OFF">>) -> ?IC_OFF;
tag(<<"ICPLAIN_TAG">>) -> ?ICPLAIN_TAG;
tag(<<"ICOWN_TAG">>) -> ?ICOWN_TAG;
tag(<<"ICPRIM_TAG">>) -> ?ICPRIM_TAG;
tag(<<"FUNCTEMPLATE_TAG">>) -> ?FUNCTEMPLATE_TAG;
tag(<<"PROMISEOBJ_TAG">>) -> ?PROMISEOBJ_TAG;
tag(<<"PROMISEPENDING_TAG">>) -> ?PROMISEPENDING_TAG;
tag(<<"PROMISEFULFILLED_TAG">>) -> ?PROMISEFULFILLED_TAG;
tag(<<"PROMISEREACTION_TAG">>) -> ?PROMISEREACTION_TAG;
tag(<<"PROMISEREJECTED_TAG">>) -> ?PROMISEREJECTED_TAG;
tag(<<"PASSREACTION_TAG">>) -> ?PASSREACTION_TAG;
tag(<<"THENREACTION_TAG">>) -> ?THENREACTION_TAG;
tag(<<"HANDLER_TAG">>) -> ?HANDLER_TAG;
tag(<<"ADOPTJOB_TAG">>) -> ?ADOPTJOB_TAG;
tag(<<"TOKEN_PROMISE_THEN">>) -> ?TOKEN_PROMISE_THEN;
tag(<<"TOKEN_PROMISE">>) -> ?TOKEN_PROMISE;
tag(<<"PROMISERESOLVEFN_TAG">>) -> ?PROMISERESOLVEFN_TAG;
tag(<<"PROMISEREJECTFN_TAG">>) -> ?PROMISEREJECTFN_TAG;
tag(<<"FULFILLEDJOB_TAG">>) -> ?FULFILLEDJOB_TAG;
tag(<<"SPROMISE_TAG">>) -> ?SPROMISE_TAG;
tag(<<"STAGE_PENDING">>) -> ?STAGE_PENDING;
tag(<<"STAGE_FULFILLED">>) -> ?STAGE_FULFILLED;
tag(<<"STAGE_REJECTED">>) -> ?STAGE_REJECTED;
tag(<<"STAGE_CAUGHT">>) -> ?STAGE_CAUGHT;
tag(<<"IDENTITY_PASS_THROUGH">>) -> ?IDENTITY_PASS_THROUGH;
tag(<<"THROWER_PASS_THROUGH">>) -> ?THROWER_PASS_THROUGH;
tag(<<"ARRAYBUFFEROBJ_TAG">>) -> ?ARRAYBUFFEROBJ_TAG;
tag(<<"DATAVIEWOBJ_TAG">>) -> ?DATAVIEWOBJ_TAG.

-define(FIELDS(Header, Record), {<<Header>>, {Record, record_info(fields, Record)}}).

%% each record threaded code declares, by the header gleam writes for it
thread_records() ->
    [?FIELDS("arc@rt@types_Agent", agent),
     ?FIELDS("arc@rt@types_Store", store),
     ?FIELDS("arc@rt@types_StoreMeta", store_meta),
     ?FIELDS("arc@rt@types_BytecodeFn", bytecode_fn),
     ?FIELDS("arc@rt@types_SClosure", s_closure),
     ?FIELDS("arc@rt@types_Unit", unit),
     ?FIELDS("arc@rt@types_FrameInfo", frame_info),
     ?FIELDS("arc@rt@bytecode_FuncTemplate", func_template),
     ?FIELDS("arc@rt@types_SuspendedFrame", suspended_frame),
     ?FIELDS("arc@interp@state_State", state),
     ?FIELDS("arc@interp@state_Frame", frame),
     ?FIELDS("arc@interp@state_SavedFrame", saved_frame),
     ?FIELDS("arc@interp@state_SavedThread", saved_thread),
     ?FIELDS("arc@interp@state_SavedRegs", saved_regs),
     ?FIELDS("arc@interp@state_SavedCont", saved_cont),
     ?FIELDS("arc@interp@state_Resumption", resumption)].

gleam_record(Header) ->
    Ebin = filename:dirname(code:which(?MODULE)),
    Path = filename:join([Ebin, "..", "include", binary_to_list(Header) ++ ".hrl"]),
    {ok, Forms} = epp:parse_file(Path, []),
    [Record] = [{Name, [Field || {typed_record_field, {record_field, _, {atom, _, Field}}, _}
                                     <- Fields]}
                || {attribute, _, record, {Name, Fields}} <- Forms],
    Record.

element_of(N, T) -> element(N, T).

size_of(T) when is_tuple(T) -> tuple_size(T);
size_of(_) -> 0.


compiled_fn_parts(?COMPILEDFN(Code, Home, Flags, FieldsInit, DirectEntry)) ->
    {Code, Home, Flags, FieldsInit, DirectEntry}.

direct_entry(Code, Arity, TakesThis) -> ?DIRECT_ENTRY(Code, Arity, TakesThis).

is_plain_fn(Flags) -> ?IS_PLAIN_FN(Flags).

plain_entry(Text, V, Seq) -> ?PLAIN_ENTRY(Text, V, Seq).

slot_at(Slots, Off) -> ?SLOT_AT(Slots, Off).

slot_set(Slots, Off, V) -> ?SLOT_SET(Slots, Off, V).

frame(This, Fn, Home, NewTarget) -> ?FRAME(This, Fn, Home, NewTarget).

is_js_number(V) -> ?IS_JS_NUMBER(V).

is_inf(V) -> ?IS_INF(V).

is_str(V) -> ?IS_STR(V).

is_nullish(V) -> ?IS_NULLISH(V).

elem_at(Els, Idx) -> ?ELEM_AT(Els, Idx).

elem_write_grow(Els, Idx, V) -> ?ELEM_WRITE_GROW(Els, Idx, V).

native_token(Cell) -> ?NATIVE_TOKEN(Cell).

fields(?COMPILED_REGEXP(Program, Groups, Names, Global, Sticky, HasIndices)) ->
    [Program, Groups, Names, Global, Sticky, HasIndices];
fields(?LEGACY_STATICS(Constructor, Input, Subject, Found, Others)) ->
    [Constructor, Input, Subject, Found, Others];
fields(?REGEXP_CONSTRUCTOR(Seen, Symbols)) -> [Seen, Symbols].

named_plain(Kind, K) -> ?NAMED_KEY_IS_PLAIN(Kind, K).

shaped_next(Shapes, Sid, KeyBin) -> ?SHAPED_NEXT(Shapes, Sid, KeyBin).

birth_plain(Birth, K) -> ?LAZY_KEY_IS_PLAIN(Birth, K).
