// arc_rt_layout.hrl indices must match the gleam records

import arc/bytecode/binop
import arc/bytecode/key.{
  type PropertyKey, Index, Named, max_array_index, named, private,
}
import arc/bytecode/names
import arc/bytecode/opcode
import arc/bytecode/symbol.{SymIterator, WellKnownSymbol}
import arc/compiler
import arc/engine
import arc/host_hooks
import arc/internal/ordered_entries
import arc/internal/tree_array
import arc/internal/tuple_array
import arc/internal/unsafe
import arc/interp/kernel
import arc/parser
import arc/rt/arena
import arc/rt/async_loop
import arc/rt/bytecode.{
  type EnvTuple, type FnFlags, type FuncTemplate, FnFlags, ParkedOp,
}
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/gc as rt_gc
import arc/rt/integrity
import arc/rt/lang as rt_lang
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type CompiledCode, type JsVal, type Property, type ShapeSlots,
  AccessorProperty, ArgumentsObj, ArrayObj, BirthPending, BirthSettled,
  BodyWaits, BoundFn, BytecodeFn, CompiledFn, DataProperty, Dense, DirectEntry,
  GeneratorObj, GlobalObj, IteratorRecord, KHandle, MapObj, ModuleNamespace,
  NativeFn, NoElements, Ordinary, ProxyObj, ResumeCompiled, ReturnThis,
  SArguments, SArray, SAsyncContext, SAsyncGen, SBox, SClosure, SGenerator,
  SObject, SShapedObject, SetObj, ShapeDesc, Sparse, StepAwait, StepHandOn,
  StepReturn, StepThrow, StepYield, Store, StringObj, SuspendedFrame,
  TypedArrayObj, mk_int, plain_object,
}
import arc/rt/val as rt_val
import erlang_kernels
import gleam/dict
import gleam/dynamic.{type Dynamic}
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/set
import rt_helpers

@external(erlang, "arc_rt_layout_root_ffi", "idx")
fn idx(name: String) -> Int

@external(erlang, "arc_rt_layout_root_ffi", "tag")
fn tag(name: String) -> Dynamic

@external(erlang, "arc_rt_layout_root_ffi", "element_of")
fn element_of(n: Int, of: Dynamic) -> Dynamic

@external(erlang, "arc_rt_layout_root_ffi", "size_of")
fn size_of(record: a) -> Int

fn dyn(x: a) -> Dynamic {
  unsafe.coerce(x)
}

fn dummy_code(label: String) -> CompiledCode {
  unsafe.coerce(label)
}

@external(erlang, "arc_rt_layout_root_ffi", "compiled_fn_parts")
fn compiled_fn_parts(kind: types.ObjKind) -> Dynamic

@external(erlang, "arc_rt_layout_root_ffi", "direct_entry")
fn direct_entry(
  code: CompiledCode,
  arity: Int,
  takes_this takes_this: Bool,
) -> Dynamic

@external(erlang, "arc_rt_layout_root_ffi", "is_plain_fn")
fn is_plain_fn(flags: FnFlags) -> Bool

@external(erlang, "arc_rt_layout_root_ffi", "plain_entry")
fn plain_entry(slot: Int, text: String, v: JsVal, seq: Int) -> Dynamic

@external(erlang, "gleam_stdlib", "identity")
fn raw_props(props: PropMap(Property)) -> dict.Dict(Int, Dynamic)

@external(erlang, "arc_rt_layout_root_ffi", "slot_at")
fn slot_at(slots: ShapeSlots, off: Int) -> JsVal

@external(erlang, "arc_rt_layout_root_ffi", "slot_set")
fn slot_set(slots: ShapeSlots, off: Int, v: JsVal) -> ShapeSlots

@external(erlang, "arc_rt_layout_root_ffi", "frame")
fn frame(this: JsVal, f: JsVal, home: JsVal, nt: JsVal) -> Dynamic

@external(erlang, "arc_rt_layout_root_ffi", "is_js_number")
fn is_js_number(v: JsVal) -> Bool

@external(erlang, "arc_rt_layout_root_ffi", "is_inf")
fn is_inf(v: JsVal) -> Bool

@external(erlang, "arc_rt_layout_root_ffi", "unit_site")
fn unit_site(unit: Int, site: Int) -> types.TemplateSite

@external(erlang, "arc_rt_layout_root_ffi", "is_str")
fn is_str(v: JsVal) -> Bool

@external(erlang, "arc_rt_layout_root_ffi", "is_nullish")
fn is_nullish(v: JsVal) -> Bool

@external(erlang, "arc_rt_layout_root_ffi", "elem_at")
fn elem_at(els: types.JsElements, idx: Int) -> JsVal

@external(erlang, "arc_rt_layout_root_ffi", "elem_write_grow")
fn elem_write_grow(els: types.JsElements, idx: Int, v: JsVal) -> Dynamic

@external(erlang, "arc_rt_layout_root_ffi", "native_token")
fn native_token(cell: types.Cell) -> Dynamic

// as the patterns in arc_rt_layout.hrl find them
@external(erlang, "arc_rt_layout_root_ffi", "fields")
fn fields(record: a) -> List(Dynamic)

@external(erlang, "arc_rt_layout_root_ffi", "named_plain")
fn named_plain(kind: types.ObjKind, key: PropertyKey) -> Bool

@external(erlang, "arc_rt_layout_root_ffi", "birth_plain")
fn birth_plain(birth: types.FnBirth, key: PropertyKey) -> Bool

@external(erlang, "arc_rt_layout_root_ffi", "shaped_next")
fn shaped_next(
  shapes: dict.Dict(Int, types.ShapeDesc),
  sid: Int,
  step: types.ShapeStep,
) -> Dynamic

@external(erlang, "arc_rt_layout_root_ffi", "thread_records")
fn thread_records() -> List(#(String, Dynamic))

@external(erlang, "arc_rt_layout_root_ffi", "gleam_record")
fn gleam_record(header: String) -> Dynamic

fn template(label: String) -> FuncTemplate {
  unsafe.coerce(label)
}

fn env(vals: List(JsVal)) -> EnvTuple {
  unsafe.coerce(vals)
}

fn state_machine(label: String) -> types.StateMachine {
  unsafe.coerce(label)
}

fn locals(label: String) -> types.Locals {
  unsafe.coerce(label)
}

fn at(record: a, name: String) -> Dynamic {
  element_of(idx(name), dyn(record))
}

fn tag_of(record: a) -> Dynamic {
  element_of(1, dyn(record))
}

fn seeded() -> Agent {
  rt_helpers.agent()
}

fn no_flags() -> FnFlags {
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: False,
    is_strict: False,
  )
}

pub fn agent_test() {
  let third = arena.first_id + 3
  let st =
    types.Agent(
      ..seeded(),
      next_id: 13,
      gc_at: 14,
      prop_seq: 16,
      call_depth: 17,
    )
  assert tag_of(st) == tag("AGENT_TAG")
  assert size_of(st) == idx("AGENT_SIZE")
  assert at(st, "AGENT_STORE") == dyn(st.store)
  assert at(st, "AGENT_REALM") == dyn(st.realm)
  assert at(st, "AGENT_CELLS") == dyn(st.cells)
  assert at(st, "AGENT_NEXT_ID") == dyn(13)
  assert at(st, "AGENT_GC_AT") == dyn(14)
  assert idx("NESTED_ROOM") == rt_gc.nested_room
  assert at(st, "AGENT_PROP_SEQ") == dyn(16)
  assert at(st, "AGENT_CALL_DEPTH") == dyn(17)
  assert at(st, "AGENT_REGEXP_STATICS") == dyn(st.regexp_statics)
  assert at(st, "AGENT_GLOBALS") == dyn(st.globals)
  assert dyn(arena.get(third, arena.free(third, st.cells)))
    == tag("STORE_FREE_CELL")
  assert tag_of(at(st, "AGENT_STORE")) == tag("STORE_TAG")
  assert tag_of(at(st, "AGENT_REALM")) == tag("REALM_TAG")
  assert rt_store.realm_at(st, st.realm.id) == Some(st.realm)
}

pub fn watch_test() {
  let watch = rt_gc.watch(types.Agent(..seeded(), next_id: 13, gc_at: 9000))
  assert tag_of(watch) == tag("WATCH_TAG")
  assert size_of(watch) == idx("WATCH_SIZE")
  assert at(watch, "WATCH_NEXT_AT") == dyn(9000)
  assert at(watch, "WATCH_GC_AT") == dyn(9000)
  let watch = rt_gc.watch(types.Agent(..seeded(), next_id: 8000, gc_at: 8000))
  assert at(watch, "WATCH_NEXT_AT") == dyn(8000 + rt_gc.nested_room)
}

pub fn store_test() {
  let base = rt_store.new(host_hooks.default())
  let desc =
    ShapeDesc(
      slot_count: 1,
      held: types.held_shape(7, offsets_of(["k"])),
      transitions: dict.new(),
      keys: [named("k")],
      copies: True,
      names: None,
    )
  let store =
    Store(
      ..base,
      roots: types.Roots(
        pinned: set.from_list([object_at(3)]),
        fresh: set.new(),
        host: [],
        seen: None,
      ),
      shapes: dict.from_list([#(7, desc)]),
      next_shape: 15,
      ics: dict.from_list([
        #(1, types.IcRead(named("k"), dict.from_list([#(7, 0)]))),
      ]),
      plain_write_protos: dict.from_list([#(17, plain_memo(Nil))]),
      meta: types.StoreMeta(
        ..rt_store.new(host_hooks.default()).meta,
        plain_index_protos: dict.from_list([#(18, index_memo(Nil))]),
      ),
    )
  assert tag_of(store) == tag("STORE_TAG")
  assert size_of(store) == idx("STORE_SIZE")
  assert at(store, "STORE_MICROTASKS") == dyn(store.microtasks)
  assert at(store, "STORE_ROOTS") == dyn(store.roots)
  assert at(store, "STORE_CALLEES") == dyn(store.callees)
  assert at(store, "STORE_SHAPES") == dyn(store.shapes)
  assert at(store, "STORE_NEXT_SHAPE") == dyn(15)
  assert at(store, "STORE_ICS") == dyn(store.ics)
  assert at(store, "STORE_PLAIN_WRITE_PROTOS") == dyn(store.plain_write_protos)
  assert at(store, "STORE_META") == dyn(store.meta)
  assert size_of(store.meta) == idx("STOREMETA_SIZE")
  assert at(store.meta, "STOREMETA_PLAIN_INDEX_PROTOS")
    == dyn(store.meta.plain_index_protos)
  assert at(store.meta, "STOREMETA_JSON_KEYS") == dyn(store.meta.json_keys)
  assert at(store.meta, "STOREMETA_NAMES_MET") == dyn(store.meta.names_met)
  assert at(store, "STORE_GLOBAL_EPOCH") == dyn(store.global_epoch)
  assert at(store, "STORE_OPS") == dyn(store.ops)
  let mapped = types.StoreMeta(..store.meta, async_context_mapping: mk_int(7))
  assert at(mapped, "STOREMETA_ASYNC_CONTEXT")
    == dyn(mapped.async_context_mapping)
}

pub fn thread_records_test() {
  assert idx("MAX_CALL_DEPTH") == limits.max_call_depth
  use #(header, declared) <- list.each(thread_records())
  assert declared == gleam_record(header)
}

pub fn func_template_test() {
  let assert Ok(#(body, scopes)) = parser.parse_script("function f() {}")
  let assert Ok(script) = compiler.compile_script(body, scopes)
  let script =
    bytecode.FuncTemplate(..script, name: Some("script"), is_async: True)
  assert tag_of(script) == tag("FUNCTEMPLATE_TAG")
  assert size_of(script) == idx("FUNCTEMPLATE_SIZE")
  assert at(script, "FUNCTEMPLATE_NAME") == dyn(script.name)
  assert at(script, "FUNCTEMPLATE_BYTECODE") == dyn(script.bytecode)
  assert at(script, "FUNCTEMPLATE_FUNCTIONS") == dyn(script.functions)
  assert at(script, "FUNCTEMPLATE_ENV_DESCRIPTORS")
    == dyn(script.env_descriptors)
  assert at(script, "FUNCTEMPLATE_LEXICAL") == dyn(script.lexical)
  assert at(script, "FUNCTEMPLATE_REGS") == dyn(script.regs)
  assert at(script, "FUNCTEMPLATE_CODE") == dyn(script.code)
  assert at(script, "FUNCTEMPLATE_ID") == dyn(script.id)
  assert at(script, "FUNCTEMPLATE_IS_ASYNC") == dyn(True)
  assert at(script, "FUNCTEMPLATE_IS_CONSTRUCTOR") == dyn(False)
  let constructor =
    bytecode.FuncTemplate(..script, is_async: False, is_constructor: True)
  assert at(constructor, "FUNCTEMPLATE_IS_ASYNC") == dyn(False)
  assert at(constructor, "FUNCTEMPLATE_IS_CONSTRUCTOR") == dyn(True)
  assert bytecode.shared(script) == script
}

pub fn realm_shared_test() {
  let realm = seeded().realm
  let shared = realm.shared
  assert at(realm, "REALM_LEXICAL_GLOBALS") == dyn(realm.lexical_globals)
  assert at(realm, "REALM_SHARED") == dyn(shared)
  assert at(shared, "REALMSHARED_OBJECT_PROTO")
    == dyn(Some(realm.object.prototype))
  assert at(shared, "REALMSHARED_ARRAY_PROTO")
    == dyn(Some(realm.array.prototype))
  assert at(shared, "REALMSHARED_FUNCTION_PROTO")
    == dyn(Some(realm.function.prototype))
  assert at(shared, "REALMSHARED_ASYNC_PROTO") == dyn(shared.async_proto)
  assert at(shared, "REALMSHARED_CONSTRUCTOR_BIRTH")
    == dyn(shared.constructor_birth)
  assert at(shared, "REALMSHARED_PROMISE_PROTO")
    == dyn(Some(realm.promise.prototype))
  assert at(shared, "REALMSHARED_MAP_PROTO") == dyn(Some(realm.map.prototype))
  assert at(shared, "REALMSHARED_SET_PROTO") == dyn(Some(realm.set.prototype))
  assert at(shared, "REALMSHARED_ARRAY_VALUES") == dyn(shared.array_values)
  assert at(shared, "REALMSHARED_THROW_TYPE_ERROR")
    == dyn(shared.throw_type_error)
}

pub fn born_shapes_test() {
  let st = seeded()
  let #(h, st) = rt_store.new_iter_result(st, mk_int(1), types.mk_bool(True))
  let assert SShapedObject(shape:, ..) = rt_store.cell_get(st, h)
  assert rt_obj.shape_id(shape) == idx("ITER_RESULT_SHAPE")
  let assert Ok(desc) = dict.get(st.store.shapes, rt_obj.shape_id(shape))
  assert desc.held == shape
  assert desc.slot_count == 2
  let assert Ok(empty) = dict.get(st.store.shapes, idx("PLAIN_EMPTY_SHAPE"))
  assert empty.slot_count == 0
}

pub fn kind_tags_test() {
  assert tag_of(types.PromiseObj(types.PromisePending([], 0), False))
    == tag("PROMISEOBJ_TAG")
  let reaction =
    types.PromiseReaction(
      types.IdentityPassThrough,
      types.ThrowerPassThrough,
      mk_int(1),
      mk_int(2),
      mk_int(3),
    )
  assert dyn(types.PromisePending([reaction], 4))
    == dyn(#(
      tag("PROMISEPENDING_TAG"),
      [
        #(
          tag("PROMISEREACTION_TAG"),
          tag("IDENTITY_PASS_THROUGH"),
          tag("THROWER_PASS_THROUGH"),
          1,
          2,
          3,
        ),
      ],
      4,
    ))
  assert dyn(types.PromiseFulfilled(mk_int(1)))
    == dyn(#(tag("PROMISEFULFILLED_TAG"), 1))
  assert dyn(types.PromiseRejected(mk_int(1)))
    == dyn(#(tag("PROMISEREJECTED_TAG"), 1))
  assert dyn(types.FulfilledJob(types.PassReaction(mk_int(1)), mk_int(2)))
    == dyn(#(tag("FULFILLEDJOB_TAG"), #(tag("PASSREACTION_TAG"), 1), 2))
  assert dyn(types.ThenReaction(mk_int(1), mk_int(2)))
    == dyn(#(tag("THENREACTION_TAG"), 1, 2))
  assert dyn(types.RejectedJob(
      types.CatchReaction(mk_int(1), mk_int(2)),
      mk_int(3),
    ))
    == dyn(#(tag("REJECTEDJOB_TAG"), #(tag("CATCHREACTION_TAG"), 1, 2), 3))
  assert dyn(types.FinallyReaction(mk_int(1), mk_int(2)))
    == dyn(#(tag("FINALLYREACTION_TAG"), 1, 2))
  assert dyn(types.Handler(mk_int(1))) == dyn(#(tag("HANDLER_TAG"), 1))
  assert dyn(types.AdoptJob(
      promise: object_at(1),
      by: object_at(2),
      then_fn: mk_int(3),
      snapshot: mk_int(4),
    ))
    == dyn(#(tag("ADOPTJOB_TAG"), object_at(1), object_at(2), 3, 4))
  assert dyn(types.RelayJob(
      fulfills: True,
      value: mk_int(1),
      child: object_at(2),
      then_fn: mk_int(3),
    ))
    == dyn(#(tag("RELAYJOB_TAG"), True, 1, object_at(2), 3))
  let values = tree_array.from_list([mk_int(1)])
  assert dyn(types.GatherJob(types.GatherValues, object_at(1), values))
    == dyn(#(tag("GATHERJOB_TAG"), tag("GATHER_VALUES"), object_at(1), values))
  let gather = types.SGather(types.GatherOutcomes, object_at(1), 2, values)
  assert dyn(gather)
    == dyn(#(
      tag("SGATHER_TAG"),
      tag("GATHER_OUTCOMES"),
      object_at(1),
      2,
      values,
    ))
  assert at(gather, "SGATHER_VALUES") == dyn(values)
  assert dyn(types.GatherReaction(object_at(1), 2))
    == dyn(#(tag("GATHERREACTION_TAG"), object_at(1), 2))
  assert dyn(types.PromiseN(types.PromiseResolveStatic))
    == tag("TOKEN_PROMISE_RESOLVE")
  assert dyn(types.PromiseN(types.PromiseThen)) == tag("TOKEN_PROMISE_THEN")
  assert dyn(types.PromiseN(types.PromiseCatch)) == tag("TOKEN_PROMISE_CATCH")
  assert dyn(types.PromiseN(types.PromiseConstructor)) == tag("TOKEN_PROMISE")
  assert dyn(types.PromiseResolveFn(object_at(1), 2))
    == dyn(#(tag("PROMISERESOLVEFN_TAG"), object_at(1), 2))
  assert dyn(types.PromiseRejectFn(object_at(1), 2))
    == dyn(#(tag("PROMISEREJECTFN_TAG"), object_at(1), 2))
  assert tag_of(types.ArrayBufferObj(unsafe.coerce(Nil)))
    == tag("ARRAYBUFFEROBJ_TAG")
  assert tag_of(types.DataViewObj(unsafe.coerce(Nil), 0, None))
    == tag("DATAVIEWOBJ_TAG")
  assert tag_of(ordered_entries.new()) == tag("FEW_TAG")
  let pairs = int.range(0, 9, [], fn(all, key) { [#(key, key), ..all] })
  let appended = ordered_entries.from_list(pairs)
  assert tag_of(appended) == tag("APPENDED_TAG")
  assert at(appended, "ORDERED_ENTRIES") == dyn(dict.from_list(pairs))
  assert at(appended, "ORDERED_NEXT_SEQ") == dyn(9)
  // enough keys gone from the middle for their places to be written down
  let ordered = {
    let all = int.range(0, 200, [], fn(all, key) { [#(key, key), ..all] })
    use table, key <- int.range(50, 60, ordered_entries.from_list(all))
    ordered_entries.delete(table, key).1
  }
  assert tag_of(ordered) == tag("ORDERED_TAG")
  assert at(ordered, "ORDERED_NEXT_SEQ") == dyn(200)
}

pub fn realm_test() {
  let realm = seeded().realm
  assert tag_of(realm) == tag("REALM_TAG")
  assert size_of(realm) == idx("REALM_SIZE")
  assert at(realm, "REALM_OBJECT") == dyn(realm.object)
  assert at(realm, "REALM_FUNCTION") == dyn(realm.function)
  assert at(realm, "REALM_ARRAY") == dyn(realm.array)
  assert at(realm, "REALM_STRING") == dyn(realm.string)
  assert at(realm, "REALM_NUMBER") == dyn(realm.number)
  assert at(realm, "REALM_ARRAY_BUFFER") == dyn(realm.array_buffer)
  assert at(realm, "REALM_BOOLEAN") == dyn(realm.boolean)
  assert at(realm, "REALM_SYMBOL") == dyn(realm.symbol)
  assert at(realm, "REALM_TYPED_ARRAYS") == dyn(realm.typed_arrays)
  assert at(realm, "REALM_ITERATOR_PROTO") == dyn(realm.iterator_proto)
  assert at(realm, "REALM_ARRAY_ITER_PROTO") == dyn(realm.array_iter_proto)
  assert at(realm, "REALM_STRING_ITER_PROTO") == dyn(realm.string_iter_proto)
  assert at(realm, "REALM_MAP") == dyn(realm.map)
  assert at(realm, "REALM_DATE") == dyn(realm.date)
  assert at(realm, "REALM_REGEXP") == dyn(realm.regexp)
  assert at(realm, "REALM_SET") == dyn(realm.set)
  assert at(realm, "REALM_PROMISE") == dyn(realm.promise)
  assert at(realm, "REALM_MAP_ITER_PROTO") == dyn(realm.map_iter_proto)
  assert at(realm, "REALM_SET_ITER_PROTO") == dyn(realm.set_iter_proto)
  assert at(realm, "REALM_GLOBAL_OBJECT") == dyn(realm.global_object)
  assert at(realm, "REALM_ID") == dyn(realm.id)
  assert at(realm, "REALM_MATCHES_PROTO") == dyn(realm.regexp_string_iter_proto)
  assert at(realm, "REALM_GENERATOR") == dyn(realm.generator)
  assert at(realm, "REALM_TEMPLATE_OBJECTS") == dyn(realm.template_objects)
  assert realm.object != realm.function
  assert realm.function != realm.array
  let pair = realm.object
  assert tag_of(pair) == tag("BUILTINPAIR_TAG")
  assert size_of(pair) == 4
  assert at(pair, "BUILTINPAIR_PROTOTYPE") == dyn(pair.prototype)
  assert at(pair, "BUILTINPAIR_CONSTRUCTOR") == dyn(pair.constructor)
  assert at(pair, "BUILTINPAIR_AS_PROTO") == dyn(pair.as_proto)
  assert pair.prototype != pair.constructor
  assert unit_site(1, 2) == types.UnitSite(unit_id: 1, site: 2)
  let v = types.mk_string("g")
  assert at(types.Let(v), "LEXICAL_GLOBAL_VALUE") == dyn(v)
  assert at(types.Const(v), "LEXICAL_GLOBAL_VALUE") == dyn(v)
}

pub fn jsval_predicates_test() {
  let str = types.mk_string("s")
  let wide = types.mk_string("h\u{e9}")
  assert tag_of(wide) == tag("STR_TAG")
  assert is_str(str)
  assert is_str(wide)
  assert !is_str(types.mk_int(1))
  assert !is_str(types.mk_undefined())
  let nums = [
    types.mk_int(1),
    types.mk_number(types.JFloat(1.5)),
    types.mk_number(types.JNan),
    types.mk_number(types.JPosInf),
    types.mk_number(types.JNegInf),
  ]
  assert list.all(nums, is_js_number)
  assert is_inf(types.mk_number(types.JPosInf))
  assert is_inf(types.mk_number(types.JNegInf))
  assert !is_inf(types.mk_number(types.JNan))
  assert !is_inf(types.mk_int(1))
  assert !is_js_number(str)
  assert !is_js_number(types.mk_bigint(1))
  assert !is_js_number(types.mk_undefined())
  assert is_nullish(types.mk_undefined())
  assert is_nullish(types.mk_null())
  assert !is_nullish(types.mk_int(0))
  assert !is_nullish(str)
}

pub fn constants_test() {
  assert idx("MAX_ARRAY_INDEX") == max_array_index
  assert idx("MAX_STRING_BYTES") == limits.max_string_bytes
  assert idx("MAX_SAFE_INT") == limits.max_safe_integer
  assert idx("MAX_DENSE_INDEX") == limits.max_dense_index
  assert idx("MAX_STRING_BYTES") == limits.max_string_bytes
}

pub fn regexp_test() {
  let statics =
    types.LegacyStatics(1, "in", "on", types.NoMatch, dict.from_list([]))
  assert fields(statics)
    == [
      dyn(statics.constructor),
      dyn(statics.input),
      dyn(statics.subject),
      dyn(statics.found),
      dyn(statics.others),
    ]
  let assert Ok(#(_, eng)) =
    engine.eval(engine.new(), "var r = /a(b)/g; r.test('ab')")
  let assert Ok(#(engine.Returned(r), eng)) = engine.eval(eng, "r")
  let st = engine.agent(eng)
  let assert KHandle(h) = types.classify(r)
  let assert SObject(kind: types.RegExpObj(compiled:, ..) as kind, ..) =
    rt_store.cell_get(st, h)
  assert tag_of(kind) == tag("REGEXPOBJ_TAG")
  assert size_of(kind) == 4
  assert element_of(4, dyn(kind)) == dyn(compiled)
  let assert types.CompiledRegExp(program:, ..) = compiled
  assert fields(compiled)
    == [
      dyn(program),
      dyn(1),
      tag("NO_GROUP_NAMES"),
      dyn(True),
      dyn(False),
      dyn(False),
    ]
  assert dyn(types.NotCompiled) == tag("NOT_COMPILED")
  assert dyn(types.NoGroupNames) == tag("NO_GROUP_NAMES")
  let assert SObject(kind: constructor, ..) =
    rt_store.cell_get(st, st.realm.regexp.constructor)
  assert fields(constructor)
    == [
      dyn(rt_store.cell_get(st, st.realm.regexp.prototype)),
      dyn(True),
    ]
}

fn object_at(nth: Int) -> types.Handle {
  types.handle_at(arena.first_id + nth)
}

pub fn handle_test() {
  let h = object_at(4242)
  assert dyn(h) == dyn(arena.first_id + 4242)
  assert idx("FIRST_ID") == arena.first_id
  assert arena.first_id > limits.max_safe_integer
  assert dyn(types.mk_object(h)) == dyn(h)
  let assert KHandle(back) = types.classify(types.mk_object(h))
  assert back == h
  assert dyn(Some(h)) == dyn(#(tag("SOME"), h))
  assert dyn(None) == tag("NONE")
}

pub fn sobject_test() {
  let proto = object_at(1)
  let vx = types.mk_string("vx")
  let props =
    prop_map.from_list([
      #(
        named("x"),
        DataProperty(
          value: vx,
          writable: True,
          enumerable: True,
          configurable: True,
          seq: 0,
        ),
      ),
      #(
        names.symbol_iterator,
        DataProperty(
          value: vx,
          writable: False,
          enumerable: False,
          configurable: False,
          seq: 1,
        ),
      ),
    ])
  let elements = Sparse(dict.from_list([#(0, types.mk_string("e0"))]))
  let obj =
    SObject(
      kind: ArrayObj(9),
      proto: Some(proto),
      props:,
      elements:,
      extensible: integrity.False,
    )
  assert tag_of(obj) == tag("SOBJECT_TAG")
  assert size_of(obj) == idx("SOBJECT_SIZE")
  assert at(obj, "SOBJECT_KIND") == dyn(ArrayObj(9))
  assert at(obj, "SOBJECT_PROTO") == dyn(Some(proto))
  assert element_of(2, at(obj, "SOBJECT_PROTO")) == dyn(proto)
  assert at(obj, "SOBJECT_PROPS") == dyn(props)
  assert at(obj, "SOBJECT_ELEMENTS") == dyn(elements)
  assert at(obj, "SOBJECT_EXTENSIBLE") == dyn(False)
  assert dyn(Ordinary) == tag("ORDINARY")
  let kind = ArrayObj(9)
  assert tag_of(kind) == tag("ARRAYOBJ_TAG")
  assert size_of(kind) == idx("ARRAYOBJ_SIZE")
  assert at(kind, "ARRAYOBJ_LENGTH") == dyn(9)
  let args = ArgumentsObj(length: 2, mapped: None)
  assert tag_of(args) == tag("ARGUMENTSOBJ_TAG")
  assert size_of(args) == idx("ARGUMENTSOBJ_SIZE")
  assert at(args, "ARGUMENTSOBJ_MAPPED") == dyn(None)
  assert tag_of(ProxyObj(target: proto, handler: proto, revoked: False))
    == tag("PROXYOBJ_TAG")
  let value = types.mk_string("s")
  let wrapper = StringObj(value:)
  assert tag_of(wrapper) == tag("STRINGOBJ_TAG")
  assert at(wrapper, "STRINGOBJ_VALUE") == dyn("s")
  assert dyn(GlobalObj) == tag("GLOBALOBJ")
  assert dyn(types.WatchedObj) == tag("WATCHEDOBJ")
  let bound =
    BoundFn(
      target: proto,
      bound_this: vx,
      bound_args: [],
      length: vx,
      target_name: "f",
      birth: types.BirthSettled,
    )
  assert tag_of(bound) == tag("BOUNDFN_TAG")
  assert at(bound, "BOUNDFN_BIRTH") == tag("BIRTH_SETTLED")
  let view =
    TypedArrayObj(
      buffer: proto,
      elem_kind: types.NumKind(types.Uint8Kind),
      byte_offset: 0,
      length: None,
    )
  assert tag_of(view) == tag("TYPEDARRAYOBJ_TAG")
  assert tag_of(ModuleNamespace(dict.new())) == tag("MODULENS_TAG")
  assert tag_of(MapObj(ordered_entries.new())) == tag("MAPOBJ_TAG")
  assert tag_of(types.WeakMapObj(dict.new())) == tag("WEAKMAPOBJ_TAG")
  assert tag_of(types.WeakRefObj(None)) == tag("WEAKREFOBJ_TAG")
  assert tag_of(types.WeakSetObj(dict.new())) == tag("WEAKSETOBJ_TAG")
  assert tag_of(types.DataViewObj(types.handle_at(1), 0, None))
    == tag("DATAVIEWOBJ_TAG")
  assert tag_of(SetObj(ordered_entries.new())) == tag("SETOBJ_TAG")
  assert tag_of(types.DateObj(types.mk_int(0))) == tag("DATEOBJ_TAG")
  let box = SBox(types.mk_string("b"))
  assert tag_of(box) == tag("SBOX_TAG")
  assert at(box, "SBOX_VALUE") == dyn(types.mk_string("b"))
}

pub fn keys_and_elements_test() {
  assert tag_of(named("x")) == tag("KEY_NAMED")
  assert element_of(3, dyn(named("x"))) == dyn("x")
  assert element_of(3, dyn(private("#p"))) == dyn("#p")
  list.each(
    [
      #("LENGTH_KEY", "length"),
      #("NAME_KEY", "name"),
      #("UNDEFINED_KEY", "undefined"),
      #("NULL_KEY", "null"),
      #("TRUE_KEY", "true"),
      #("FALSE_KEY", "false"),
      #("PROTOTYPE_KEY", "prototype"),
      #("CALLEE_KEY", "callee"),
      #("PROTO_KEY", "__proto__"),
      #("TO_JSON_KEY", "toJSON"),
      #("TO_STRING_KEY", "toString"),
      #("VALUE_OF_KEY", "valueOf"),
      #("MESSAGE_KEY", "message"),
      #("JOIN_KEY", "join"),
      #("DONE_KEY", "done"),
      #("VALUE_KEY", "value"),
      #("WRITABLE_KEY", "writable"),
      #("ENUMERABLE_KEY", "enumerable"),
      #("CONFIGURABLE_KEY", "configurable"),
      #("GET_KEY", "get"),
      #("SET_KEY", "set"),
      #("ITERATOR_KEY", "iterator"),
      #("NEXT_KEY", "next"),
      #("ADD_KEY", "add"),
      #("CONSTRUCTOR_KEY", "constructor"),
      #("KEYS_KEY", "keys"),
      #("SIZE_KEY", "size"),
      #("HAS_KEY", "has"),
      #("APPLY_KEY", "apply"),
      #("DESCRIPTOR_TRAP_KEY", "getOwnPropertyDescriptor"),
      #("DEFINE_TRAP_KEY", "defineProperty"),
      #("VALUES_KEY", "values"),
      #("ENTRIES_KEY", "entries"),
      #("RETURN_KEY", "return"),
      #("LAST_INDEX_KEY", "lastIndex"),
      #("INDEX_KEY", "index"),
      #("INPUT_KEY", "input"),
      #("GROUPS_KEY", "groups"),
      #("THEN_KEY", "then"),
      #("RESOLVE_KEY", "resolve"),
    ],
    fn(pair) {
      assert tag(pair.0) == dyn(named(pair.1))
    },
  )
  assert tag_of(Index(5)) == tag("KEY_INDEX")
  assert element_of(2, dyn(Index(5))) == dyn(5)
  assert tag_of(private("#p")) == tag("KEY_PRIVATE")
  assert tag_of(key.PrivateMethod(3, "#p")) == tag("KEY_PRIVATE_METHOD")
  assert tag_of(names.symbol_iterator) == tag("KEY_SYMBOL")
  assert dyn(types.mk_symbol(WellKnownSymbol(SymIterator)))
    == dyn(names.symbol_iterator)
  assert dyn(names.symbol_iterator) == tag("SYMBOL_ITERATOR")
  assert dyn(names.symbol_has_instance) == tag("SYMBOL_HAS_INSTANCE")
  assert dyn(names.symbol_species) == tag("SYMBOL_SPECIES")
  assert dyn(names.symbol_to_primitive) == tag("SYMBOL_TO_PRIMITIVE")
  assert dyn(names.symbol_to_string_tag) == tag("SYMBOL_TO_STRING_TAG")
  assert dyn(names.symbol_is_concat_spreadable)
    == tag("SYMBOL_IS_CONCAT_SPREADABLE")
  assert dyn(names.symbol_unscopables) == tag("SYMBOL_UNSCOPABLES")
  assert dyn(NoElements) == tag("ELEMS_NONE")
  assert dyn(integrity.Sealed) == tag("SEALED")
  assert dyn(integrity.Frozen) == tag("FROZEN")
  assert dyn(integrity.True) == dyn(True)
  assert dyn(integrity.False) == dyn(False)
  let arr = tree_array.from_list([types.mk_string("a")])
  assert tag_of(Dense(arr)) == tag("ELEMS_DENSE")
  let deep = tree_array.from_list(list.repeat(types.mk_int(0), 65))
  assert tag_of(deep) == tag("VEC_TAG")
  assert element_of(2, dyn(Dense(arr))) == dyn(arr)
  let sparse = dict.from_list([#(0, types.mk_string("s"))])
  assert tag_of(Sparse(sparse)) == tag("ELEMS_SPARSE")
  assert element_of(2, dyn(Sparse(sparse))) == dyn(sparse)
  let shifted = types.Shifted(offset: 1, slots: arr)
  assert tag_of(shifted) == tag("ELEMS_SHIFTED")
  assert element_of(2, dyn(shifted)) == dyn(1)
  assert element_of(3, dyn(shifted)) == dyn(arr)
  assert dyn(types.mk_hole()) == tag("ELEMS_HOLE")
}

pub fn kernel_macros_test() {
  let a = types.mk_string("a")
  let hole = types.mk_hole()
  let dense = Dense(tree_array.from_list([a]))
  let sparse = Sparse(dict.from_list([#(3, a)]))
  assert elem_at(dense, 0) == a
  assert elem_at(dense, 1) == hole
  assert elem_at(sparse, 3) == a
  assert elem_at(sparse, 0) == hole
  assert elem_at(NoElements, 0) == hole
  let shifted = types.Shifted(1, tree_array.from_list([hole, a]))
  assert elem_at(shifted, 0) == a
  assert elem_at(shifted, 1) == hole
  assert elem_write_grow(shifted, 1, a)
    == dyn(types.Shifted(1, tree_array.from_list([hole, a, a])))
  assert elem_write_grow(dense, 1, a)
    == dyn(Dense(tree_array.from_list([a, a])))
  let far = idx("MAX_GAP") + 2
  assert elem_write_grow(dense, far, a)
    == dyn(Sparse(dict.from_list([#(0, a), #(far, a)])))
  assert idx("MAX_SHAPE_SLOTS") == limits.max_shape_slots
  assert idx("SHAPES_TO_SPARE") == limits.shapes_to_spare
  assert idx("MAX_NAMES_MET") == limits.max_names_met
  assert elem_write_grow(NoElements, 0, a)
    == dyn(Dense(tree_array.from_list([a])))
  assert elem_write_grow(sparse, 9, a)
    == dyn(Sparse(dict.from_list([#(3, a), #(9, a)])))
  let native =
    SObject(
      kind: NativeFn(
        token: ReturnThis,
        name: "n",
        length: 0,
        constructible: False,
        birth: types.BirthSettled,
      ),
      proto: None,
      props: prop_map.new(),
      elements: NoElements,
      extensible: integrity.True,
    )
  assert native_token(native) == dyn(ReturnThis)
  assert native_token(SObject(..native, kind: Ordinary)) == tag("NONE")
  assert named_plain(Ordinary, named("length"))
  assert !named_plain(ArrayObj(0), named("length"))
  assert named_plain(ArrayObj(0), named("x"))
  assert birth_plain(BirthSettled, named("name"))
  assert !birth_plain(BirthPending(None), named("name"))
  assert !birth_plain(BirthPending(None), named("length"))
  assert birth_plain(BirthPending(None), named("prototype"))
  assert !birth_plain(BirthPending(Some(object_at(1))), named("prototype"))
  assert birth_plain(BirthPending(Some(object_at(1))), named("x"))
  let k = rt_obj.shape_step(named("k"))
  let to =
    ShapeDesc(
      slot_count: 1,
      held: types.held_shape(9, offsets_of(["k"])),
      transitions: dict.new(),
      keys: [named("k")],
      copies: True,
      names: None,
    )
  let from =
    ShapeDesc(
      slot_count: 0,
      held: types.held_shape(7, dict.new()),
      transitions: dict.from_list([#(k, to.held)]),
      keys: [],
      copies: True,
      names: None,
    )
  let shapes = dict.from_list([#(7, from), #(9, to)])
  assert shaped_next(shapes, 7, k) == dyn(to.held)
  assert shaped_next(shapes, 7, rt_obj.shape_step(named("z"))) == dyn(Miss)
  assert shaped_next(shapes, 3, k) == dyn(Miss)
}

@external(erlang, "gleam_stdlib", "identity")
fn index_memo(x: Nil) -> types.IndexMemo

@external(erlang, "gleam_stdlib", "identity")
fn plain_memo(memo: Nil) -> types.WriteMemo

fn offsets_of(names: List(String)) -> types.ShapeOffsets {
  dict.from_list(
    list.index_map(names, fn(name, slot) {
      #(key.id(named(name)), #(named(name), slot))
    }),
  )
}

pub fn sarray_test() {
  let items = tree_array.from_list([mk_int(1), mk_int(2)])
  let held = unsafe.coerce([1])
  assert dyn(types.SPromise(types.StagePending, Some(object_at(2)), held))
    == dyn(
      #(tag("SPROMISE_TAG"), tag("STAGE_PENDING"), Some(object_at(2)), [1]),
    )
  assert dyn(types.StageFulfilled) == dyn(tag("STAGE_FULFILLED"))
  assert dyn(types.StageRejected) == dyn(tag("STAGE_REJECTED"))
  assert dyn(types.StageCaught) == dyn(tag("STAGE_CAUGHT"))
  let array = SArray(items:, proto: Some(object_at(2)))
  assert tag_of(array) == tag("SARRAY_TAG")
  assert size_of(array) == idx("SARRAY_SIZE")
  assert at(array, "SARRAY_ITEMS") == dyn(items)
  assert at(array, "SARRAY_PROTO") == dyn(Some(object_at(2)))
  // what PROTO_OF reads for either
  assert idx("SOBJECT_PROTO") == idx("SARRAY_PROTO")
}

pub fn typed_array_cells_test() {
  let kind = types.NumKind(types.Uint8Kind)
  let view = types.STypedArray(object_at(2), kind, 8, 4, object_at(3))
  assert dyn(view)
    == dyn(#(tag("STYPEDARRAY_TAG"), object_at(2), kind, 8, 4, object_at(3)))
  assert at(view, "STYPEDARRAY_PROTO") == dyn(object_at(3))
  let buffer = types.SBuffer(<<1, 2>>, object_at(3))
  assert dyn(buffer) == dyn(#(tag("SBUFFER_TAG"), <<1, 2>>, object_at(3)))
  assert at(buffer, "SBUFFER_PROTO") == dyn(object_at(3))
}

pub fn generator_kind_test() {
  let resume =
    ResumeCompiled(
      machine: state_machine("sm"),
      resume_point: 3,
      locals: locals("L"),
    )
  let body = BodyWaits(resume:)
  assert tag_of(body) == tag("BODYWAITS_TAG")
  assert at(body, "BODYWAITS_RESUME") == dyn(resume)
  assert dyn(types.BodyRuns) == tag("BODYRUNS")
  assert dyn(types.BodyEnded) == tag("BODYENDED")
  let generator = SGenerator(proto: object_at(2), body:)
  assert tag_of(generator) == tag("SGENERATOR_TAG")
  assert size_of(generator) == idx("SGENERATOR_SIZE")
  assert at(generator, "SGENERATOR_PROTO") == dyn(object_at(2))
  assert at(generator, "SGENERATOR_BODY") == dyn(body)
  let kind = GeneratorObj(body:)
  assert tag_of(kind) == tag("GENERATOROBJ_TAG")
  assert size_of(kind) == idx("GENERATOROBJ_SIZE")
  assert at(kind, "GENERATOROBJ_BODY") == dyn(body)
}

pub fn iterator_helper_test() {
  let body = types.ConcatHelper(remaining: [], inner: None)
  let kind = types.IteratorHelperObj(gen_state: types.GenCompleted, body:)
  assert tag_of(kind) == tag("ITERATORHELPEROBJ_TAG")
  assert size_of(kind) == 3
}

pub fn sarguments_test() {
  let shared = seeded().realm.shared
  let items = tree_array.from_list([mk_int(1), mk_int(2)])
  let callee = types.mk_object(object_at(7))
  let arguments = SArguments(items:, callee:, shared:)
  assert tag_of(arguments) == tag("SARGUMENTS_TAG")
  assert size_of(arguments) == idx("SARGUMENTS_SIZE")
  assert at(arguments, "SARGUMENTS_ITEMS") == dyn(items)
  assert at(arguments, "SARGUMENTS_CALLEE") == dyn(callee)
  assert at(arguments, "SARGUMENTS_SHARED") == dyn(shared)
  let hidden = fn(value, seq) {
    DataProperty(
      value:,
      writable: True,
      enumerable: False,
      configurable: True,
      seq:,
    )
  }
  assert rt_store.opened(arguments)
    == SObject(
      kind: ArgumentsObj(length: 2, mapped: Some([])),
      proto: shared.object_proto,
      props: prop_map.from_list([
        #(names.length, hidden(mk_int(2), 0)),
        #(names.callee, hidden(callee, 1)),
        #(names.symbol_iterator, hidden(shared.array_values, 2)),
      ]),
      elements: Dense(items),
      extensible: integrity.True,
    )
  let strict = SArguments(items:, callee: types.mk_undefined(), shared:)
  let assert SObject(kind: ArgumentsObj(length: 2, mapped: None), props:, ..) =
    rt_store.opened(strict)
  let thrower = Some(shared.throw_type_error)
  assert prop_map.get(props, names.callee)
    == Ok(AccessorProperty(
      get: thrower,
      set: thrower,
      enumerable: False,
      configurable: False,
      seq: 1,
    ))
}

pub fn sclosure_test() {
  let st = seeded()
  let unit = rt_helpers.unit(st)
  let closure =
    SClosure(
      template: template("tpl"),
      env: env([mk_int(1)]),
      home_object: Some(object_at(2)),
      unit:,
    )
  assert tag_of(closure) == tag("SCLOSURE_TAG")
  assert size_of(closure) == idx("SCLOSURE_SIZE")
  assert at(closure, "SCLOSURE_TEMPLATE") == dyn("tpl")
  assert at(closure, "SCLOSURE_ENV") == dyn([mk_int(1)])
  assert at(closure, "SCLOSURE_HOME_OBJECT") == dyn(Some(object_at(2)))
  assert at(closure, "SCLOSURE_UNIT") == dyn(unit)
  assert tag_of(unit) == tag("UNIT_TAG")
  assert size_of(unit) == idx("UNIT_SIZE")
  assert at(unit, "UNIT_ID") == dyn(unit.id)
  assert at(unit, "UNIT_REALM") == dyn(st.realm.id)
  assert at(unit, "UNIT_SHARED") == dyn(st.realm.shared)
}

pub fn sshaped_object_test() {
  let s0 = types.mk_string("s0")
  let s1 = types.mk_string("s1")
  let shape = types.held_shape(21, offsets_of(["a", "b"]))
  let proto = Some(object_at(2))
  let slots =
    rt_obj.shape_slots_new()
    |> rt_obj.shape_slots_append(s0)
    |> rt_obj.shape_slots_append(s1)
  let obj = SShapedObject(shape:, proto:, slots:)
  assert tag_of(obj) == tag("SSHAPEDOBJECT_TAG")
  assert size_of(obj) == idx("SSHAPEDOBJECT_SIZE")
  assert at(obj, "SSHAPEDOBJECT_SHAPE") == dyn(shape)
  assert at(obj, "SSHAPEDOBJECT_PROTO") == dyn(proto)
  assert at(obj, "SSHAPEDOBJECT_SLOTS") == dyn(slots)

  // in the arena, and back
  let #(h, st) = rt_store.cell_new(seeded(), obj)
  let held = arena.get(types.handle_id(h), st.cells)
  assert size_of(held) == 4
  assert element_of(1, dyn(held)) == dyn(shape)
  assert element_of(2, dyn(held)) == dyn(proto)
  assert element_of(3, dyn(held)) == dyn(s0)
  assert element_of(4, dyn(held)) == dyn(s1)
  let assert SShapedObject(shape: again, proto: above, slots:) =
    rt_store.cell_get(st, h)
  assert again == shape
  assert above == proto
  assert rt_obj.shape_slots_get(slots, 1) == s1
  assert slot_at(slots, 1) == s1
  assert slot_set(slots, 0, s1) == rt_obj.shape_slots_set(slots, 0, s1)
}

pub fn shape_desc_test() {
  let desc =
    ShapeDesc(
      slot_count: 2,
      held: types.held_shape(4, offsets_of(["a", "b"])),
      transitions: dict.from_list([
        #(
          rt_obj.shape_step(named("c")),
          types.held_shape(9, offsets_of(["a", "b", "c"])),
        ),
      ]),
      keys: [named("b"), named("a")],
      copies: True,
      names: None,
    )
  assert tag_of(desc) == tag("SHAPE_TAG")
  assert size_of(desc) == idx("SHAPE_SIZE")
  assert at(desc, "SHAPE_SLOT_COUNT") == dyn(2)
  assert at(desc, "SHAPE_HELD") == dyn(desc.held)
  assert at(desc, "SHAPE_TRANSITIONS") == dyn(desc.transitions)
  assert at(desc, "SHAPE_KEYS") == dyn(desc.keys)
  assert at(desc, "SHAPE_COPIES") == dyn(desc.copies)
  assert at(desc, "SHAPE_NAMES") == dyn(desc.names)
}

pub fn fn_flags_test() {
  let base = no_flags()
  let names = [
    "FNFLAGS_IS_CONSTRUCTOR", "FNFLAGS_IS_CLASS_CONSTRUCTOR",
    "FNFLAGS_IS_DERIVED_CONSTRUCTOR", "FNFLAGS_IS_ARROW", "FNFLAGS_IS_GENERATOR",
    "FNFLAGS_IS_ASYNC", "FNFLAGS_IS_STRICT",
  ]
  let one_hot = [
    #("FNFLAGS_IS_CONSTRUCTOR", FnFlags(..base, is_constructor: True)),
    #(
      "FNFLAGS_IS_CLASS_CONSTRUCTOR",
      FnFlags(..base, is_class_constructor: True),
    ),
    #(
      "FNFLAGS_IS_DERIVED_CONSTRUCTOR",
      FnFlags(..base, is_derived_constructor: True),
    ),
    #("FNFLAGS_IS_ARROW", FnFlags(..base, is_arrow: True)),
    #("FNFLAGS_IS_GENERATOR", FnFlags(..base, is_generator: True)),
    #("FNFLAGS_IS_ASYNC", FnFlags(..base, is_async: True)),
    #("FNFLAGS_IS_STRICT", FnFlags(..base, is_strict: True)),
  ]
  assert list.length(one_hot) == list.length(names)
  use #(set_name, flags) <- list.each(one_hot)
  assert tag_of(flags) == tag("FNFLAGS_TAG")
  assert size_of(flags) == idx("FNFLAGS_SIZE")
  use name <- list.each(names)
  assert at(flags, name) == dyn(name == set_name)
}

pub fn is_plain_fn_test() {
  let base = no_flags()
  assert is_plain_fn(base)
  assert is_plain_fn(FnFlags(..base, is_constructor: True, is_strict: True))
  assert is_plain_fn(FnFlags(..base, is_arrow: True))
  assert !is_plain_fn(FnFlags(..base, is_class_constructor: True))
  assert !is_plain_fn(FnFlags(..base, is_generator: True))
  assert !is_plain_fn(FnFlags(..base, is_async: True))
}

pub fn compiled_fn_test() {
  let code = dummy_code("code")
  let code_s = dummy_code("code_s")
  let flags = FnFlags(..no_flags(), is_arrow: True)
  let compiled =
    CompiledFn(
      code:,
      home_object: Some(object_at(30)),
      flags:,
      fields_init: Some(object_at(31)),
      direct_entry: Some(DirectEntry(code_s, 2, True)),
      name: "nm",
      length: 2,
      birth: BirthPending(Some(object_at(32))),
    )
  assert tag_of(compiled) == tag("COMPILEDFN_TAG")
  assert size_of(compiled) == idx("COMPILEDFN_SIZE")
  assert at(compiled, "COMPILEDFN_CODE") == dyn(code)
  assert at(compiled, "COMPILEDFN_HOME_OBJECT") == dyn(Some(object_at(30)))
  assert at(compiled, "COMPILEDFN_FLAGS") == dyn(flags)
  assert at(compiled, "COMPILEDFN_FIELDS_INIT") == dyn(Some(object_at(31)))
  assert at(compiled, "COMPILEDFN_NAME") == dyn("nm")
  assert at(compiled, "COMPILEDFN_LENGTH") == dyn(2)
  let birth = at(compiled, "COMPILEDFN_BIRTH")
  assert birth == dyn(BirthPending(Some(object_at(32))))
  assert tag_of(birth) == tag("BIRTHPENDING_TAG")
  assert at(birth, "BIRTHPENDING_PROTOTYPE_PARENT") == dyn(Some(object_at(32)))
  let entry = at(compiled, "COMPILEDFN_DIRECT_ENTRY")
  assert tag_of(entry) == tag("SOME")
  let inner = element_of(2, entry)
  assert tag_of(inner) == tag("DIRECT_ENTRY_TAG")
  assert size_of(inner) == idx("DIRECT_ENTRY_SIZE")
  assert element_of(2, inner) == dyn(code_s)
  assert element_of(3, inner) == dyn(2)
  assert element_of(4, inner) == dyn(True)
  assert inner == direct_entry(code_s, 2, takes_this: True)
  assert inner == dyn(DirectEntry(code_s, 2, True))
  assert compiled_fn_parts(compiled)
    == dyn(#(
      code,
      Some(object_at(30)),
      flags,
      Some(object_at(31)),
      Some(DirectEntry(code_s, 2, True)),
    ))
  let bare =
    CompiledFn(
      code:,
      home_object: None,
      flags:,
      fields_init: None,
      direct_entry: None,
      name: "",
      length: 0,
      birth: BirthSettled,
    )
  assert at(bare, "COMPILEDFN_HOME_OBJECT") == tag("NONE")
  assert at(bare, "COMPILEDFN_FIELDS_INIT") == tag("NONE")
  assert at(bare, "COMPILEDFN_DIRECT_ENTRY") == tag("NONE")
  assert at(bare, "COMPILEDFN_BIRTH") == tag("BIRTH_SETTLED")
}

pub fn native_fn_test() {
  let kn =
    NativeFn(
      token: ReturnThis,
      name: "nm",
      length: 3,
      constructible: True,
      birth: types.BirthSettled,
    )
  assert tag_of(kn) == tag("NATIVEFN_TAG")
  assert size_of(kn) == idx("NATIVEFN_SIZE")
  assert at(kn, "NATIVEFN_TOKEN") == dyn(ReturnThis)
  assert at(kn, "NATIVEFN_NAME") == dyn("nm")
  assert at(kn, "NATIVEFN_LENGTH") == dyn(3)
  assert at(kn, "NATIVEFN_CONSTRUCTIBLE") == dyn(True)
  assert at(kn, "NATIVEFN_BIRTH") == tag("BIRTH_SETTLED")
}

// the map itself, which only kernels see
pub fn property_entries_test() {
  let v = types.mk_string("v")
  let data = fn(writable, enumerable, configurable) {
    DataProperty(value: v, writable:, enumerable:, configurable:, seq: 77)
  }
  let entry = fn(prop) {
    let assert [#(slot, entry)] =
      dict.to_list(raw_props(prop_map.from_list([#(Named(8, "k"), prop)])))
    assert slot == 8
    entry
  }
  use #(prop, flag) <- list.each([
    #(data(True, False, False), "WRITABLE"),
    #(data(False, True, False), "ENUMERABLE"),
    #(data(False, False, True), "CONFIGURABLE"),
    #(data(True, True, True), "PLAIN_FLAGS"),
  ])
  assert entry(prop) == dyn(#("k", v, 77 * 8 + idx(flag)))
  assert prop_map.get(
      prop_map.from_list([#(Named(8, "k"), prop)]),
      Named(8, "k"),
    )
    == Ok(prop)
}

pub fn plain_entry_test() {
  let v = types.mk_string("v")
  let prop = types.plain_property(v, 9)
  let assert [#(-4, entry)] =
    dict.to_list(raw_props(prop_map.from_list([#(Index(3), prop)])))
  assert entry == plain_entry(-4, "", v, 9)
  // a short name is left out, as the slot spells it
  use text <- list.each([
    "", "a", "~", "é", "\u{0}", "ab", "abc", "né", "日", "four", "fives",
    "sixsix", "seven77", "日本a", "writable", "__proto__", "@ABCZ_zy", "lastIndex",
    "eight888", "enumerable",
  ])
  let key = key.named(text)
  let props = prop_map.from_list([#(key, prop)])
  let assert [#(slot, entry)] = dict.to_list(raw_props(props))
  assert entry == plain_entry(slot, text, v, 9)
  assert prop_map.to_list(props) == [#(key, prop)]
  assert prop_map.get(props, key) == Ok(prop)
  assert prop_map.has_key(props, key)
  assert prop_map.delete(props, key) |> prop_map.is_empty
}

pub fn accessor_entry_test() {
  let g = types.mk_string("g")
  let s = types.mk_string("s")
  let acc =
    AccessorProperty(
      get: Some(g),
      set: Some(s),
      enumerable: True,
      configurable: False,
      seq: 78,
    )
  let assert [#(8, entry)] =
    dict.to_list(raw_props(prop_map.from_list([#(Named(8, "k"), acc)])))
  assert entry == dyn(#("k", acc))
  assert tag_of(acc) == tag("ACCESSORPROPERTY_TAG")
  assert size_of(acc) == idx("ACCESSORPROPERTY_SIZE")
  assert at(acc, "ACCESSORPROPERTY_GET") == dyn(Some(g))
  assert at(acc, "ACCESSORPROPERTY_SET") == dyn(Some(s))
  assert at(acc, "ACCESSORPROPERTY_ENUMERABLE") == dyn(True)
  assert at(acc, "ACCESSORPROPERTY_SEQ") == dyn(78)
  assert dyn(types.ParsedDesc(
      value: None,
      get: Some(g),
      set: Some(s),
      writable: None,
      enumerable: Some(True),
      configurable: Some(False),
    ))
    == dyn(#(
      tag("PARSEDDESC_TAG"),
      None,
      Some(g),
      Some(s),
      None,
      Some(True),
      Some(False),
    ))
}

pub fn step_and_resume_test() {
  let v = types.mk_string("v")
  let compiled =
    ResumeCompiled(
      machine: state_machine("sm"),
      resume_point: 3,
      locals: locals("L"),
    )
  assert tag_of(compiled) == tag("RESUMECOMPILED_TAG")
  assert size_of(compiled) == 4
  assert element_of(2, dyn(compiled)) == dyn("sm")
  assert element_of(3, dyn(compiled)) == dyn(3)
  assert element_of(4, dyn(compiled)) == dyn("L")
  let parked =
    SuspendedFrame(
      template: template("tpl"),
      pc: 3,
      locals: tuple_array.from_list([]),
      stack: [],
      try_stack: [],
      parked: ParkedOp,
      call_args: [],
      unit: rt_helpers.unit(seeded()),
    )
  assert tag_of(parked) == tag("SUSPENDEDFRAME_TAG")
  assert at(parked, "SUSPENDEDFRAME_TEMPLATE") == dyn("tpl")
  let async_generator =
    SAsyncGen(
      state: types.AsyncGenSuspendedYield,
      resume: parked,
      front: [],
      back: [],
    )
  assert tag_of(async_generator) == tag("SASYNCGEN_TAG")
  assert at(async_generator, "SASYNCGEN_RESUME") == dyn(parked)
  assert element_of(2, dyn(async_generator)) == tag("ASYNCGEN_SUSPENDED_YIELD")
  assert size_of(async_generator) == 5
  let waiting = SAsyncContext(resume: parked, promise: types.handle_at(7))
  assert tag_of(waiting) == tag("SASYNCCONTEXT_TAG")
  assert element_of(2, dyn(waiting)) == dyn(parked)
  assert tag_of(StepReturn(v)) == tag("STEP_RETURN")
  assert element_of(2, dyn(StepReturn(v))) == dyn(v)
  assert tag_of(StepThrow(v)) == tag("STEP_THROW")
  assert tag_of(StepYield(v, compiled)) == tag("STEP_YIELD")
  assert element_of(2, dyn(StepYield(v, compiled))) == dyn(v)
  assert element_of(3, dyn(StepYield(v, compiled))) == dyn(compiled)
  assert tag_of(StepHandOn(v, compiled)) == tag("STEP_HAND_ON")
  assert tag_of(StepAwait(v, parked)) == tag("STEP_AWAIT")
  assert element_of(3, dyn(StepAwait(v, parked))) == dyn(parked)
}

pub fn async_loop_test() {
  let h = types.handle_at(1)
  let v = types.mk_string("v")
  let w = types.mk_string("w")
  assert dyn(types.LoopReaction(context: h, done: True, snapshot: v))
    == dyn(#(tag("LOOPREACTION_TAG"), h, True, v))
  assert dyn(types.LoopValueReaction(
      context: h,
      done: True,
      iterator: w,
      snapshot: v,
    ))
    == dyn(#(tag("LOOPVALUEREACTION_TAG"), h, True, w, v))
  assert dyn(types.LoopAsks(generator: h)) == dyn(#(tag("LOOPASKS_TAG"), h))
  assert dyn(types.LoopValue(done: True, value: v, iterator: w))
    == dyn(#(tag("LOOPVALUE_TAG"), True, v, w))
  assert dyn(types.LoopThrew(reason: v)) == dyn(#(tag("LOOPTHREW_TAG"), v))
  assert dyn(types.LoopStep(done: True, value: v))
    == dyn(#(tag("LOOPSTEP_TAG"), True, v))
  assert dyn(types.LoopRequest(context: h, snapshot: v))
    == dyn(#(tag("LOOPREQUEST_TAG"), h, v))
  let record = IteratorRecord(iterator: v, next_method: w)
  assert dyn(async_loop.Iterator(record:))
    == dyn(#(tag("ITERATOR_TAG"), record))
  assert dyn(async_loop.OwnGenerator(iterator: h, cell: h))
    == dyn(#(tag("OWNGENERATOR_TAG"), h, h))
  assert dyn(async_loop.FromSync(record: v)) == dyn(#(tag("FROMSYNC_TAG"), v))
}

pub fn completion_test() {
  let v = types.mk_string("c")
  assert tag_of(NormalCompletion(v)) == tag("COMPLETION_NORMAL")
  assert element_of(2, dyn(NormalCompletion(v))) == dyn(v)
  assert tag_of(ThrowCompletion(v)) == tag("COMPLETION_THROW")
  assert element_of(2, dyn(ThrowCompletion(v))) == dyn(v)
}

pub fn frame_test() {
  let this = types.mk_string("this")
  let f = types.mk_string("fn")
  let home = types.mk_string("home")
  let nt = types.mk_undefined()
  let built = rt_call.new_frame(this, f, home, nt)
  assert frame(this, f, home, nt) == dyn(built)
  assert dyn(built) == dyn(#(this, f, home, nt))
  assert rt_call.frame_active_func(built) == f
}

@external(erlang, "arc_rt_obj_ffi", "get_elem")
fn get_elem(st: Agent, recv: JsVal, idx: Int) -> Dynamic

@external(erlang, "arc_rt_obj_ffi", "set_elem")
fn set_elem(st: Agent, recv: JsVal, idx: Int, v: JsVal) -> Dynamic

@external(erlang, "arc_rt_obj_ffi", "set_prop_own_data")
fn set_prop_own_data(
  st: Agent,
  recv: JsVal,
  key: PropertyKey,
  v: JsVal,
) -> Dynamic

@external(erlang, "arc_rt_obj_ffi", "instanceof_i32")
fn instanceof_i32(st: Agent, v: JsVal, ctor: JsVal) -> Dynamic

@external(erlang, "arc_rt_call_ffi", "direct_callee")
fn direct_callee(st: Agent, callee: JsVal, this: JsVal) -> Dynamic

@external(erlang, "arc_rt_call_ic_ffi", "new_direct")
fn new_direct(st: Agent, ctor: JsVal, args: List(JsVal)) -> #(Dynamic, Agent)

type Probe {
  Miss
}

pub fn typed_array_kernels_test() {
  let st = seeded()
  let #(ctor, st) = rt_lang.global_get(st, <<"Uint8Array">>)
  let n = types.mk_int(4)
  let #(h, st) = rt_call.construct(st, ctor, [n], ctor)
  let ta = types.mk_object(h)
  let #(_, st) = rt_obj.set_prop(st, ta, named("extra"), types.mk_string("x"))
  assert get_elem(st, ta, 0) == dyn(0)
  assert get_elem(st, ta, 4) == dyn(Miss)
  assert get_elem(unsafe.coerce(set_elem(st, ta, 3, n)), ta, 3) == dyn(n)
  // only a name that could spell a number is the typed array's own business
  assert set_prop_own_data(st, ta, named("1.5"), n) == dyn(Miss)
  assert set_prop_own_data(st, ta, names.infinity, n) == dyn(Miss)
  assert set_prop_own_data(st, ta, named("extra"), n) != dyn(Miss)
}

pub fn proxy_kernels_miss_test() {
  let st = seeded()
  let n = types.mk_int(4)
  let #(arr, st) = rt_obj.new_array(st, [n, n])
  let #(handler, st) = rt_obj.new_object_literal(st)
  let #(proxy_ctor, st) = rt_lang.global_get(st, <<"Proxy">>)
  let #(ph, st) = rt_call.construct(st, proxy_ctor, [arr, handler], proxy_ctor)
  let p = types.mk_object(ph)
  assert get_elem(st, p, 0) == dyn(Miss)
  assert set_elem(st, p, 0, n) == dyn(Miss)
  assert set_prop_own_data(st, p, names.length, n) == dyn(Miss)
  // instanceof over a proxy must reach the getprototypeof trap
  let ctor_flags = FnFlags(..no_flags(), is_constructor: True)
  let #(f, st) =
    rt_call.new_closure(st, dummy_code("F"), ctor_flags, "F", 0, None)
  let #(_, st) = rt_obj.get_prop(st, f, names.prototype)
  let #(plain, st) = rt_obj.new_object_literal(st)
  assert instanceof_i32(st, plain, f) == dyn(0)
  assert instanceof_i32(st, p, f) == dyn(Miss)
  let #(child, st) = rt_obj.new_object(st, Some(ph))
  assert instanceof_i32(st, types.mk_object(child), f) == dyn(Miss)
}

pub fn string_object_kernels_miss_test() {
  let st = seeded()
  let n = types.mk_int(1)
  let #(string_ctor, st) = rt_lang.global_get(st, <<"String">>)
  let #(sh, st) =
    rt_call.construct(st, string_ctor, [types.mk_string("abc")], string_ctor)
  let s = types.mk_object(sh)
  let #(_, st) = rt_obj.set_prop(st, s, named("extra"), types.mk_string("x"))
  assert get_elem(st, s, 0) == dyn(Miss)
  assert set_elem(st, s, 0, n) == dyn(Miss)
  assert set_elem(st, s, 3, n) == dyn(Miss)
  assert set_prop_own_data(st, s, names.length, n) == dyn(Miss)
  assert set_prop_own_data(st, s, named("extra"), n) != dyn(Miss)
}

pub fn bytecode_function_kernels_miss_test() {
  let st = seeded()
  let assert Ok(#(body, scopes)) = parser.parse_script("")
  let assert Ok(template) = compiler.compile_script(body, scopes)
  let template = bytecode.FuncTemplate(..template, is_constructor: True)
  let kind =
    BytecodeFn(
      template:,
      env: env([]),
      home_object: None,
      fields_init: None,
      unit: rt_helpers.unit(st),
      birth: BirthSettled,
    )
  assert tag_of(kind) == tag("BYTECODEFN_TAG")
  assert size_of(kind) == idx("BYTECODEFN_SIZE")
  assert at(kind, "BYTECODEFN_TEMPLATE") == dyn(template)
  assert at(kind, "BYTECODEFN_ENV") == dyn(kind.env)
  assert at(kind, "BYTECODEFN_UNIT") == dyn(kind.unit)
  assert at(kind, "BYTECODEFN_BIRTH") == tag("BIRTH_SETTLED")
  let #(fh, st) =
    rt_store.cell_new(
      st,
      plain_object(kind, Some(st.realm.function.prototype), prop_map.new()),
    )
  let f = types.mk_object(fh)
  assert rt_val.is_callable(st, f)
  assert rt_call.is_constructor(st, f)
  let undef = types.mk_undefined()
  assert direct_callee(st, f, undef) == dyn(Miss)
  let #(o, st) = rt_obj.new_object_literal(st)
  let #(_, st) = rt_obj.set_prop(st, o, named("m"), f)
  assert new_direct(st, f, []).0 == dyn(Miss)
  assert instanceof_i32(st, o, f) == dyn(Miss)
}

fn compiled_code(
  code: fn(Agent, Dynamic, List(JsVal)) -> #(JsVal, Agent),
) -> CompiledCode {
  unsafe.coerce(code)
}

pub fn compiled_function_kernels_hit_test() {
  let st = seeded()
  let undef = types.mk_undefined()
  let code = compiled_code(fn(st, _frame, _args) { #(undef, st) })
  let flags = FnFlags(..no_flags(), is_constructor: True, is_strict: True)
  let #(f, st) = rt_call.new_closure(st, code, flags, "F", 0, None)
  assert direct_callee(st, f, undef) != dyn(Miss)
  assert new_direct(st, f, []).0 == dyn(Miss)
  let #(proto, st) = rt_obj.get_prop(st, f, names.prototype)
  let #(this, _) = new_direct(st, f, [])
  assert this != dyn(Miss)
  assert this != dyn(proto)
}

pub fn binop_kind_terms_test() {
  let six = mk_int(6)
  let three = mk_int(3)
  let answers = [
    #(binop.Add, dyn(mk_int(9))),
    #(binop.Sub, dyn(mk_int(3))),
    #(binop.Mul, dyn(mk_int(18))),
    #(binop.Div, dyn(mk_int(2))),
    #(binop.Mod, dyn(mk_int(0))),
    #(binop.BitAnd, dyn(mk_int(2))),
    #(binop.BitOr, dyn(mk_int(7))),
    #(binop.BitXor, dyn(mk_int(5))),
    #(binop.ShiftLeft, dyn(mk_int(48))),
    #(binop.ShiftRight, dyn(mk_int(0))),
    #(binop.ShiftRightUnsigned, dyn(mk_int(0))),
    #(binop.LooseEq, dyn(False)),
    #(binop.LooseNotEq, dyn(True)),
    #(binop.StrictEq, dyn(False)),
    #(binop.StrictNotEq, dyn(True)),
    #(binop.Less, dyn(False)),
    #(binop.LessEq, dyn(False)),
    #(binop.Greater, dyn(True)),
    #(binop.GreaterEq, dyn(True)),
    #(binop.Exp, dyn(mk_int(216))),
    #(binop.In, dyn(kernel.Miss)),
    #(binop.InstanceOf, dyn(kernel.Miss)),
  ]
  list.each(answers, fn(row) {
    let #(kind, expected) = row
    assert dyn(erlang_kernels.binop(kind, six, three)) == expected
  })
}

pub fn iterator_kinds_test() {
  let h = object_at(9)
  let it = types.ArrayIterator(target: h, index: 4, kind: types.ArrayIterValues)
  assert tag_of(it) == tag("ARRAYITERATOR_TAG")
  assert size_of(it) == idx("ARRAYITERATOR_SIZE")
  assert at(it, "ARRAYITERATOR_TARGET") == dyn(h)
  assert at(it, "ARRAYITERATOR_INDEX") == dyn(4)
  assert at(it, "ARRAYITERATOR_KIND") == tag("ARRAYITER_VALUES")
  assert dyn(types.ArrayIterKeys) == tag("ARRAYITER_KEYS")
  assert dyn(types.ArrayIterEntries) == tag("ARRAYITER_ENTRIES")
  let m = types.MapIterator(target: h, index: 5, kind: types.MapIterValues)
  assert tag_of(m) == tag("MAPITERATOR_TAG")
  assert size_of(m) == idx("ARRAYITERATOR_SIZE")
  assert at(m, "ARRAYITERATOR_TARGET") == dyn(h)
  assert at(m, "ARRAYITERATOR_INDEX") == dyn(5)
  assert at(m, "ARRAYITERATOR_KIND") == tag("MAPITER_VALUES")
  assert dyn(types.MapIterKeys) == tag("MAPITER_KEYS")
  assert dyn(types.MapIterEntries) == tag("MAPITER_ENTRIES")
  let s = types.SetIterator(target: h, index: 6, kind: types.SetIterValues)
  assert tag_of(s) == tag("SETITERATOR_TAG")
  assert size_of(s) == idx("ARRAYITERATOR_SIZE")
  assert at(s, "ARRAYITERATOR_TARGET") == dyn(h)
  assert at(s, "ARRAYITERATOR_INDEX") == dyn(6)
  assert at(s, "ARRAYITERATOR_KIND") == tag("SETITER_VALUES")
  assert dyn(types.SetIterEntries) == tag("SETITER_ENTRIES")
  let text = types.StringIterator(source: "ab", index: 1)
  assert tag_of(text) == tag("STRINGITERATOR_TAG")
  assert element_of(2, dyn(text)) == dyn("ab")
  assert element_of(3, dyn(text)) == dyn(1)
  assert dyn(types.IteratorN(types.ArrayIteratorNext))
    == tag("TOKEN_ARRAY_ITER_NEXT")
  assert dyn(types.GeneratorN(types.GeneratorNext))
    == tag("TOKEN_GENERATOR_NEXT")
  assert dyn(types.GeneratorN(types.GeneratorReturn))
    == tag("TOKEN_GENERATOR_RETURN")
  assert dyn(types.ArrayN(types.ArrayPrototypeKeys)) == tag("TOKEN_ARRAY_KEYS")
  assert dyn(types.ArrayN(types.ArrayPrototypeEntries))
    == tag("TOKEN_ARRAY_ENTRIES")
  assert dyn(types.MapN(types.MapKeys)) == tag("TOKEN_MAP_KEYS")
  assert dyn(types.MapN(types.MapValues)) == tag("TOKEN_MAP_VALUES")
  assert dyn(types.SetN(types.SetEntries)) == tag("TOKEN_SET_ENTRIES")
  assert dyn(opcode.KeysView) == tag("VIEW_KEYS")
  assert dyn(opcode.ValuesView) == tag("VIEW_VALUES")
  assert dyn(opcode.EntriesView) == tag("VIEW_ENTRIES")
  assert tag_of(types.IteratorN(types.ArrayIteratorNext))
    == tag("ITERATORN_TAG")
  assert dyn(types.ArrayN(types.ArrayPrototypeValues))
    == tag("TOKEN_ARRAY_VALUES")
  assert dyn(types.TypedArrayN(types.TypedArrayPrototypeValues))
    == tag("TOKEN_TYPED_ARRAY_VALUES")
  assert dyn(types.StringN(types.StringPrototypeSymbolIterator))
    == tag("TOKEN_STRING_ITER")
  assert dyn(types.IteratorN(types.StringIteratorNext))
    == tag("TOKEN_STRING_ITER_NEXT")
  assert dyn(types.IteratorN(types.RegExpStringIteratorNext))
    == tag("TOKEN_MATCHES_NEXT")
  let r =
    types.RegExpStringIterator(
      subject: types.mk_string("a"),
      step: types.MatchesDone,
    )
  assert tag_of(r) == tag("REGEXPSTRINGITERATOR_TAG")
  assert dyn(types.MatchesDone) == tag("MATCHES_DONE")
  assert dyn(types.MapN(types.MapEntries)) == tag("TOKEN_MAP_ENTRIES")
  assert dyn(types.IteratorN(types.MapIteratorNext))
    == tag("TOKEN_MAP_ITER_NEXT")
  assert dyn(types.SetN(types.SetValues)) == tag("TOKEN_SET_VALUES")
  assert dyn(types.SetN(types.SetHas)) == tag("TOKEN_SET_HAS")
  assert dyn(types.SetN(types.SetGetSize)) == tag("TOKEN_SET_SIZE")
  assert dyn(types.IteratorN(types.SetIteratorNext))
    == tag("TOKEN_SET_ITER_NEXT")
  assert dyn(types.IteratorN(types.RegExpStringIteratorNext))
    == tag("TOKEN_MATCHES_NEXT")
  assert dyn(types.ReturnThis) == tag("TOKEN_RETURN_THIS")
  assert dyn(types.ObjectN(types.ObjectPrototypeValueOf))
    == tag("TOKEN_OBJECT_VALUE_OF")
  assert dyn(types.ObjectN(types.ObjectPrototypeToString))
    == tag("TOKEN_OBJECT_TO_STRING")
  assert dyn(types.DateN(types.DatePrototypeValueOf))
    == tag("TOKEN_DATE_VALUE_OF")
  assert dyn(types.DateN(types.DatePrototypeGetTime))
    == tag("TOKEN_DATE_GET_TIME")
  assert dyn(types.DateN(types.DatePrototypeToString))
    == tag("TOKEN_DATE_TO_STRING")
  assert dyn(types.DateN(types.DatePrototypeSymbolToPrimitive))
    == tag("TOKEN_DATE_TO_PRIMITIVE")
  assert dyn(types.ErrorN(types.ErrorPrototypeToString))
    == tag("TOKEN_ERROR_TO_STRING")
  assert dyn(types.ArrayN(types.ArrayPrototypeToString))
    == tag("TOKEN_ARRAY_TO_STRING")
  assert dyn(types.ArrayN(types.ArrayPrototypeJoin)) == tag("TOKEN_ARRAY_JOIN")
  let v = types.mk_object(h)
  assert tag_of(IteratorRecord(iterator: v, next_method: v))
    == tag("ITERATORRECORD_TAG")
}

pub fn ic_entry_tags_test() {
  let key = named("k")
  assert tag_of(types.IcRead(key, dict.new())) == tag("IC_READ")
  assert tag_of(types.IcCall(key, dict.new(), dict.new())) == tag("IC_CALL")
  let blank = SBox(types.mk_undefined())
  assert tag_of(types.IcInit(0, 1, blank, [])) == tag("IC_INIT")
  assert tag_of(types.IcLiteral(blank)) == tag("IC_LITERAL")
  assert tag_of(types.IcGlobal(key, 0, types.mk_undefined(), 0))
    == tag("IC_GLOBAL")
  assert dyn(types.IcOff) == tag("IC_OFF")
  assert tag_of(types.IcPlain(1)) == tag("ICPLAIN_TAG")
  assert tag_of(types.IcOwn(1)) == tag("ICOWN_TAG")
  assert tag_of(types.IcPrim(1, 2)) == tag("ICPRIM_TAG")
}
