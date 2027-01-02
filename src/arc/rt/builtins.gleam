import arc/bytecode/names
import arc/host_hooks.{type HostHooks}
import arc/rt/async as rt_async
import arc/rt/builtins/array as b_array
import arc/rt/builtins/array_buffer as b_array_buffer
import arc/rt/builtins/array_from
import arc/rt/builtins/array_sort
import arc/rt/builtins/async_from_sync
import arc/rt/builtins/atomics as b_atomics
import arc/rt/builtins/bigint as b_bigint
import arc/rt/builtins/boolean as b_boolean
import arc/rt/builtins/common
import arc/rt/builtins/console as b_console
import arc/rt/builtins/data_view as b_data_view
import arc/rt/builtins/date as b_date
import arc/rt/builtins/disposable_stack as b_disposable_stack
import arc/rt/builtins/error as b_error
import arc/rt/builtins/finalization_registry as b_finalization_registry
import arc/rt/builtins/function as b_function
import arc/rt/builtins/generator
import arc/rt/builtins/global_fns
import arc/rt/builtins/helpers.{first_arg_or_undefined}
import arc/rt/builtins/intl as b_intl
import arc/rt/builtins/iterator as b_iterator
import arc/rt/builtins/json as b_json
import arc/rt/builtins/map as b_map
import arc/rt/builtins/math as b_math
import arc/rt/builtins/number as b_number
import arc/rt/builtins/object as b_object
import arc/rt/builtins/promise as b_promise
import arc/rt/builtins/proxy as b_proxy
import arc/rt/builtins/realm_ops
import arc/rt/builtins/reflect as b_reflect
import arc/rt/builtins/regexp as b_regexp
import arc/rt/builtins/regexp_symbol
import arc/rt/builtins/set as b_set
import arc/rt/builtins/shadow_realm as b_shadow_realm
import arc/rt/builtins/string as b_string
import arc/rt/builtins/symbol as b_symbol
import arc/rt/builtins/temporal as b_temporal
import arc/rt/builtins/typed_array
import arc/rt/builtins/weak
import arc/rt/builtins/weak_ref as b_weak_ref
import arc/rt/call as rt_call
import arc/rt/gc as rt_gc
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type Handle, type JsVal, type NativeToken,
  type Realm, Agent, ArrayBufferN, ArrayN, AsyncGenResume, AtomicsN, BigIntN,
  BooleanConstructor, BooleanN, BooleanObj, ConsoleN, DataProperty, DataViewN,
  DateN, DisposableStackN, ErrorN, FinalizationRegistryN, FunctionN, GeneratorN,
  GlobalN, HostFn, HostFnEntry, IntlN, IteratorN, JInt, JNan, JPosInf, JsOps,
  JsonN, KHandle, MapN, MathN, NumberConstructor, NumberN, NumberObj, ObjectN,
  PromiseN, PromiseRejectFn, PromiseResolveFn, ProxyN, Realm, ReflectN, RegExpN,
  ReturnThis, SetN, Store, StringConstructor, StringN, StringObj,
  SymbolConstructor, SymbolN, TemporalN, Test262N, TypedArrayN, WeakN, WeakRefN,
  classify, mk_number, mk_object, mk_undefined, plain_object,
}
import arc/rt/val as rt_val
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

pub fn new_agent(hooks: HostHooks) -> Agent {
  let st = {
    use <- shared_start
    let #(realm, st) = init_realm(seed_ops(rt_store.new_agent(hooks)))
    let regexp_statics =
      types.no_legacy_statics(types.handle_id(realm.regexp.constructor))
    rt_gc.keep_all(Agent(..st, regexp_statics:))
  }
  seed_ops(rt_store.with_hooks(st, hooks))
}

// every agent starts out the same, so where the vm can share a term between
// processes this makes it once. the hooks and ops are for the caller to fill in
@external(erlang, "arc_rt_store_ffi", "shared_start")
fn shared_start(make: fn() -> Agent) -> Agent

// allocation order matters for prototype wiring
fn init_realm(st: Agent) -> #(Realm, Agent) {
  let id =
    dict.fold(st.store.meta.realms, st.realm.id + 1, fn(next, known, _realm) {
      int.max(next, known + 1)
    })
  let #(object_proto, st) = common.alloc_proto(st, None, prop_map.new())
  let #(#(function, throw_type_error), st) =
    b_function.init(st, object_proto, id)
  let fn_proto = function.prototype
  let fn_ctor = function.constructor
  let #(object, st) = b_object.init(st, object_proto, fn_proto)
  let #(#(array, array_values), st) = b_array.init(st, object_proto, fn_proto)
  let #(errors, st) = b_error.init(st, object_proto, fn_proto, id)
  let #(math, st) = b_math.init(st, object_proto, fn_proto)
  let #(json, st) = b_json.init(st, object_proto, fn_proto, id)
  let #(reflect, st) = b_reflect.init(st, object_proto, fn_proto)
  let #(console, st) = b_console.init(st, object_proto, fn_proto)
  let #(atomics, st) = b_atomics.init(st, object_proto, fn_proto)
  let #(string, st) = b_string.init(st, object_proto, fn_proto)
  let #(nb, st) = b_number.init(st, object_proto, fn_proto)
  let number = nb.pair
  let #(boolean, st) = b_boolean.init(st, object_proto, fn_proto)
  let #(symbol, st) = b_symbol.init(st, object_proto, fn_proto)
  let #(bigint, st) = b_bigint.init(st, object_proto, fn_proto)
  let #(regexp, st) = b_regexp.init(st, object_proto, fn_proto)
  let #(date, st) = b_date.init(st, object_proto, fn_proto)
  let #(promise, st) = b_promise.init(st, object_proto, fn_proto)
  let #(iters, st) = b_iterator.init(st, object_proto, fn_proto)
  let #(#(generator, generator_fn), st) =
    generator.init(st, iters.iterator_proto, fn_proto, fn_ctor, id)
  let #(#(async_gen, _async_gen_fn), st) =
    generator.init_async(st, iters.async_iterator_proto, fn_proto, fn_ctor, id)
  let #(async_fn, st) = generator.init_async_function(st, fn_proto, fn_ctor, id)
  let #(map, st) = b_map.init(st, object_proto, fn_proto)
  let #(set, st) = b_set.init(st, object_proto, fn_proto)
  let #(#(weak_map, weak_set), st) = weak.init(st, object_proto, fn_proto)
  let #(finalization_registry, st) =
    b_finalization_registry.init(st, object_proto, fn_proto)
  let #(weak_ref, st) = b_weak_ref.init(st, object_proto, fn_proto)
  let #(disposable_stack, st) =
    b_disposable_stack.init(st, object_proto, fn_proto)
  let #(async_disposable_stack, st) =
    b_disposable_stack.init_async(st, object_proto, fn_proto)
  let #(shadow_realm, st) = b_shadow_realm.init(st, object_proto, fn_proto, id)
  let #(proxy, st) = b_proxy.init(st, object_proto, fn_proto)
  let #(#(array_buffer, shared_array_buffer), st) =
    b_array_buffer.init(st, object_proto, fn_proto)
  let #(data_view, st) = b_data_view.init(st, object_proto, fn_proto)
  let #(#(_typed_array_base, typed_arrays), st) =
    typed_array.init(st, object_proto, fn_proto, array)
  let #(gfns, st) =
    global_fns.init(
      st,
      fn_proto,
      id,
      parse_int: nb.parse_int,
      parse_float: nb.parse_float,
      is_nan: nb.is_nan,
      is_finite: nb.is_finite,
    )
  let #(temporal, temporal_protos, st) =
    b_temporal.init(st, object_proto, fn_proto)
  let #(intl, st) =
    b_intl.init(
      st,
      object_proto,
      fn_proto,
      number.prototype,
      bigint.prototype,
      string.prototype,
      date.prototype,
      temporal_protos,
    )
  let #(global_object, st) =
    alloc_global_object(
      st,
      object_proto,
      gfns,
      GlobalRefs(
        object:,
        function:,
        array:,
        string:,
        number:,
        boolean:,
        symbol:,
        bigint:,
        errors:,
        map:,
        set:,
        weak_map:,
        weak_set:,
        finalization_registry:,
        weak_ref:,
        disposable_stack:,
        async_disposable_stack:,
        shadow_realm:,
        date:,
        regexp:,
        promise:,
        iterator: iters.iterator,
        proxy:,
        array_buffer:,
        shared_array_buffer:,
        data_view:,
        typed_arrays:,
        math:,
        json:,
        reflect:,
        console:,
        atomics:,
        intl:,
        temporal:,
      ),
    )
  let realm =
    Realm(
      object:,
      function:,
      array:,
      string:,
      number:,
      boolean:,
      symbol:,
      bigint:,
      error: errors.error,
      type_error: errors.type_error,
      reference_error: errors.reference_error,
      range_error: errors.range_error,
      syntax_error: errors.syntax_error,
      eval_error: errors.eval_error,
      uri_error: errors.uri_error,
      aggregate_error: errors.aggregate_error,
      map:,
      set:,
      weak_map:,
      weak_set:,
      weak_ref:,
      finalization_registry:,
      date:,
      regexp:,
      promise:,
      proxy:,
      array_buffer:,
      data_view:,
      typed_arrays:,
      math:,
      json:,
      reflect:,
      console:,
      atomics:,
      iterator_proto: iters.iterator_proto,
      array_iter_proto: iters.array_iter_proto,
      string_iter_proto: iters.string_iter_proto,
      map_iter_proto: iters.map_iter_proto,
      set_iter_proto: iters.set_iter_proto,
      async_iterator_proto: iters.async_iterator_proto,
      async_from_sync_proto: iters.async_from_sync_proto,
      iterator: iters.iterator,
      iterator_helper_proto: iters.iterator_helper_proto,
      wrap_for_valid_proto: iters.wrap_for_valid_proto,
      generator:,
      generator_fn:,
      async_fn:,
      async_gen:,
      throw_type_error:,
      global_object:,
      shared_array_buffer:,
      id:,
      lexical_globals: prop_map.new(),
      suppressed_error: errors.suppressed_error,
      shared: types.RealmShared(
        object_proto: Some(object.prototype),
        array_proto: Some(array.prototype),
        function_proto: Some(function.prototype),
        async_proto: Some(async_fn.prototype),
        constructor_birth: types.BirthPending(Some(object.prototype)),
        array_values:,
        throw_type_error: types.mk_object(throw_type_error),
        promise_proto: Some(promise.prototype),
        map_proto: Some(map.prototype),
        set_proto: Some(set.prototype),
      ),
      regexp_string_iter_proto: iters.regexp_string_iter_proto,
    )
  let assert KHandle(values) = classify(array_values)
  let st = list.fold([values, ..realm_handles(realm)], st, rt_store.pin_root)
  let realms = dict.insert(st.store.meta.realms, id, realm)
  let st = rt_store.with_meta(st, types.StoreMeta(..st.store.meta, realms:))
  let st = Agent(..st, realm:, globals: dict.new())
  #(realm, st)
}

// must stay exhaustive over the realm record fields
fn realm_handles(r: Realm) -> List(Handle) {
  let pair = fn(bt: BuiltinPair) { [bt.prototype, bt.constructor] }
  let typed_arrays =
    dict.fold(r.typed_arrays.by_kind, [], fn(acc, _kind, bt) {
      [bt.prototype, bt.constructor, ..acc]
    })
  list.flatten([
    pair(r.object),
    pair(r.function),
    pair(r.array),
    pair(r.string),
    pair(r.number),
    pair(r.boolean),
    pair(r.symbol),
    pair(r.bigint),
    pair(r.error),
    pair(r.type_error),
    pair(r.reference_error),
    pair(r.range_error),
    pair(r.syntax_error),
    pair(r.eval_error),
    pair(r.uri_error),
    pair(r.aggregate_error),
    pair(r.suppressed_error),
    pair(r.map),
    pair(r.set),
    pair(r.weak_map),
    pair(r.weak_set),
    pair(r.date),
    pair(r.regexp),
    pair(r.promise),
    pair(r.proxy),
    pair(r.array_buffer),
    pair(r.shared_array_buffer),
    pair(r.data_view),
    pair(r.iterator),
    pair(r.generator),
    pair(r.generator_fn),
    pair(r.async_fn),
    pair(r.async_gen),
    typed_arrays,
    [
      r.math,
      r.json,
      r.reflect,
      r.console,
      r.atomics,
      r.iterator_proto,
      r.array_iter_proto,
      r.string_iter_proto,
      r.map_iter_proto,
      r.set_iter_proto,
      r.async_iterator_proto,
      r.async_from_sync_proto,
      r.iterator_helper_proto,
      r.wrap_for_valid_proto,
      r.regexp_string_iter_proto,
      r.throw_type_error,
      r.global_object,
    ],
  ])
}

pub fn create_realm(st: Agent) -> #(Realm, Agent) {
  let origin = st.realm
  let #(realm, st) = init_realm(Agent(..st, realm: types.unset_realm()))
  #(realm, Agent(..st, realm: origin, globals: dict.new()))
}

pub fn seed_ops(st: Agent) -> Agent {
  let store = st.store
  Agent(
    ..st,
    store: Store(
      ..store,
      ops: JsOps(
        get_prop: rt_obj.get_prop,
        call: rt_call.call,
        to_object: realm_ops.wrap_primitive,
        new_error: realm_ops.new_error,
        eval_hook: no_eval,
        call_bytecode: fn(_, _, _, _, _) {
          interpreter_not_linked("call_bytecode")
        },
        prepare_call: fn(_, _, _, _) { interpreter_not_linked("prepare_call") },
        sorted: fn(_, _, _) { interpreter_not_linked("sorted") },
        settle: fn(_, _) { interpreter_not_linked("settle") },
        construct_bytecode: fn(_, _, _, _) {
          interpreter_not_linked("construct_bytecode")
        },
        resume_frame: fn(_, _, _) { interpreter_not_linked("resume_frame") },
        resume_async: fn(_, _, _, _, _) { None },
        resume_asyncgen: fn(_, _, _, _) { None },
        take_from_generator: fn(_, _, _, _, _, _, _, _) { None },
        resume_turns: fn(st) { st },
      ),
    ),
  )
}

fn no_eval(st: Agent, _source: String, _kind: types.EvalKind) -> a {
  rt_val.throw_type_error(
    st,
    "eval is not supported in this environment: no interpreter linked",
  )
}

fn interpreter_not_linked(op: String) -> a {
  panic as { "JsOps." <> op <> ": interpreter not linked" }
}

type GlobalRefs {
  GlobalRefs(
    object: BuiltinPair,
    function: BuiltinPair,
    array: BuiltinPair,
    string: BuiltinPair,
    number: BuiltinPair,
    boolean: BuiltinPair,
    symbol: BuiltinPair,
    bigint: BuiltinPair,
    errors: b_error.ErrorFamily,
    map: BuiltinPair,
    set: BuiltinPair,
    weak_map: BuiltinPair,
    weak_set: BuiltinPair,
    finalization_registry: BuiltinPair,
    weak_ref: BuiltinPair,
    disposable_stack: BuiltinPair,
    async_disposable_stack: BuiltinPair,
    shadow_realm: BuiltinPair,
    date: BuiltinPair,
    regexp: BuiltinPair,
    promise: BuiltinPair,
    iterator: BuiltinPair,
    proxy: BuiltinPair,
    array_buffer: BuiltinPair,
    shared_array_buffer: BuiltinPair,
    data_view: BuiltinPair,
    typed_arrays: types.TypedArrays,
    math: Handle,
    json: Handle,
    reflect: Handle,
    console: Handle,
    atomics: Handle,
    intl: Handle,
    temporal: Handle,
  )
}

type GlobalEntry {
  Immutable(name: String, val: JsVal)
  Builtin(name: String, val: JsVal)
}

fn alloc_global_object(
  st: Agent,
  object_proto: Handle,
  gfns: global_fns.GlobalFns,
  r: GlobalRefs,
) -> #(Handle, Agent) {
  let ctor = fn(bt: BuiltinPair) { mk_object(bt.constructor) }
  let ns = fn(h: Handle) { mk_object(h) }
  let entries = [
    Immutable("NaN", mk_number(JNan)),
    Immutable("Infinity", mk_number(JPosInf)),
    Immutable("undefined", mk_undefined()),
    Builtin("Object", ctor(r.object)),
    Builtin("Function", ctor(r.function)),
    Builtin("Array", ctor(r.array)),
    Builtin("String", ctor(r.string)),
    Builtin("Number", ctor(r.number)),
    Builtin("Boolean", ctor(r.boolean)),
    Builtin("Symbol", ctor(r.symbol)),
    Builtin("BigInt", ctor(r.bigint)),
    Builtin("Error", ctor(r.errors.error)),
    Builtin("TypeError", ctor(r.errors.type_error)),
    Builtin("ReferenceError", ctor(r.errors.reference_error)),
    Builtin("RangeError", ctor(r.errors.range_error)),
    Builtin("SyntaxError", ctor(r.errors.syntax_error)),
    Builtin("EvalError", ctor(r.errors.eval_error)),
    Builtin("URIError", ctor(r.errors.uri_error)),
    Builtin("AggregateError", ctor(r.errors.aggregate_error)),
    Builtin("SuppressedError", ctor(r.errors.suppressed_error)),
    Builtin("Map", ctor(r.map)),
    Builtin("Set", ctor(r.set)),
    Builtin("WeakMap", ctor(r.weak_map)),
    Builtin("WeakSet", ctor(r.weak_set)),
    Builtin("FinalizationRegistry", ctor(r.finalization_registry)),
    Builtin("WeakRef", ctor(r.weak_ref)),
    Builtin("DisposableStack", ctor(r.disposable_stack)),
    Builtin("AsyncDisposableStack", ctor(r.async_disposable_stack)),
    Builtin("ShadowRealm", ctor(r.shadow_realm)),
    Builtin("Date", ctor(r.date)),
    Builtin("RegExp", ctor(r.regexp)),
    Builtin("Promise", ctor(r.promise)),
    Builtin("Iterator", ctor(r.iterator)),
    Builtin("Proxy", ctor(r.proxy)),
    Builtin("ArrayBuffer", ctor(r.array_buffer)),
    Builtin("SharedArrayBuffer", ctor(r.shared_array_buffer)),
    Builtin("DataView", ctor(r.data_view)),
    Builtin("Math", ns(r.math)),
    Builtin("JSON", ns(r.json)),
    Builtin("Reflect", ns(r.reflect)),
    Builtin("console", ns(r.console)),
    Builtin("Atomics", ns(r.atomics)),
    Builtin("Intl", ns(r.intl)),
    Builtin("Temporal", ns(r.temporal)),
    Builtin("eval", ns(gfns.eval)),
    Builtin("parseInt", ns(gfns.parse_int)),
    Builtin("parseFloat", ns(gfns.parse_float)),
    Builtin("isNaN", ns(gfns.is_nan)),
    Builtin("isFinite", ns(gfns.is_finite)),
    Builtin("decodeURI", ns(gfns.decode_uri)),
    Builtin("encodeURI", ns(gfns.encode_uri)),
    Builtin("decodeURIComponent", ns(gfns.decode_uri_component)),
    Builtin("encodeURIComponent", ns(gfns.encode_uri_component)),
    Builtin("escape", ns(gfns.escape)),
    Builtin("unescape", ns(gfns.unescape)),
  ]
  let entries =
    list.append(
      entries,
      list.filter_map(types.all_typed_array_kinds, fn(kind) {
        use bt <- result.map(dict.get(r.typed_arrays.by_kind, kind))
        Builtin(types.typed_array_name(kind), ctor(bt))
      }),
    )
  let #(props, st) = {
    use st, entry <- helpers.map_threaded(st, entries)
    let #(prop, st) = case entry {
      Immutable(val:, ..) -> rt_store.frozen_property(st, val)
      Builtin(val:, ..) -> rt_store.builtin_property(st, val)
    }
    #(#(entry.name, prop), st)
  }
  let #(global_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        types.GlobalObj,
        Some(object_proto),
        common.named_props(props),
      ),
    )
  let st = rt_store.pin_root(st, global_h)
  let #(self_prop, st) = rt_store.builtin_property(st, mk_object(global_h))
  let st = common.add_named_property(st, global_h, "globalThis", self_prop)
  #(global_h, st)
}

// called by name from arc_rt_call_ffi and arc_rt_call_ic_ffi
/// The answer of a call that changes nothing, runs no user code and cannot
/// throw, so the caller need not prepare for any of that. None says nothing
/// about the call: dispatch_native decides.
pub fn plain_answer(
  st: Agent,
  token: NativeToken,
  this: JsVal,
  args: List(JsVal),
) -> Option(JsVal) {
  case token, args {
    StringN(types.StringPrototypeCharCodeAt), [idx] ->
      b_string.plain_char_code_at(this, idx)
    WeakN(types.WeakMapGet), [key] -> weak.plain_map_get(st, this, key)
    WeakN(types.WeakMapHas), [key] -> weak.plain_map_has(st, this, key)
    MapN(types.MapGetSize), [] -> b_map.plain_size(st, this)
    SetN(types.SetGetSize), [] -> b_set.plain_size(st, this)
    ArrayN(types.ArrayPrototypeIncludes), _ ->
      b_array.plain_includes(st, this, args)
    ArrayN(types.ArrayPrototypeIndexOf), _ ->
      b_array.plain_index_of(st, this, args)
    TypedArrayN(types.TypedArrayGetLength as getter), []
    | TypedArrayN(types.TypedArrayGetByteLength as getter), []
    | TypedArrayN(types.TypedArrayGetByteOffset as getter), []
    | TypedArrayN(types.TypedArrayGetBuffer as getter), []
    -> typed_array.plain_getter(st, getter, this)
    DateN(n), _ -> b_date.plain_answer(st, n, this)
    _, _ -> None
  }
}

pub fn dispatch_native(
  st: Agent,
  token: NativeToken,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case token {
    PromiseResolveFn(promise:, turn:) ->
      rt_async.promise_resolve_fn(st, promise, turn, args)
    PromiseRejectFn(promise:, turn:) ->
      rt_async.promise_reject_fn(st, promise, turn, args)
    AsyncGenResume(gen:, is_throw:, kind:) -> #(
      mk_undefined(),
      rt_async.asyncgen_resume(
        st,
        gen,
        is_throw,
        kind,
        first_arg_or_undefined(args),
      ),
    )
    ReturnThis -> #(this, st)
    HostFn(id:) -> call_host_fn(st, id, this, args, mk_undefined())
    ObjectN(n) -> b_object.dispatch(st, n, this, args)
    FunctionN(n) -> b_function.dispatch(st, n, this, args)
    ErrorN(n) -> b_error.dispatch(st, n, this, args, mk_undefined())
    ArrayN(n) ->
      case n {
        types.ArrayPrototypeSort -> array_sort.sort(st, this, args)
        types.ArrayPrototypeToSorted -> array_sort.to_sorted(st, this, args)
        types.ArrayFrom -> array_from.from(st, this, args)
        types.ArrayOf -> array_from.of(st, this, args)
        types.ArrayPrototypeJoin ->
          b_array.dispatch(st, n, this, args) |> list_made(n)
        _ -> b_array.dispatch(st, n, this, args)
      }
    StringN(n) -> b_string.dispatch(st, n, this, args) |> string_made(n)
    NumberN(n) -> b_number.dispatch(st, n, this, args)
    BooleanN(n) -> b_boolean.dispatch(st, n, this, args)
    SymbolN(n) -> b_symbol.dispatch(st, n, this, args)
    BigIntN(n) -> b_bigint.dispatch(st, n, this, args)
    MathN(n) -> b_math.dispatch(st, n, this, args)
    JsonN(n) -> b_json.dispatch(st, n, this, args) |> text_made(n)
    ReflectN(n) -> b_reflect.dispatch(st, n, this, args)
    ConsoleN(n) -> b_console.dispatch(st, n, this, args)
    GlobalN(n) -> global_fns.dispatch(st, n, this, args) |> global_made(n)
    DateN(n) -> b_date.dispatch(st, n, this, args)
    RegExpN(n) ->
      case n {
        types.RegExpSymbolMatch -> regexp_symbol.symbol_match(st, this, args)
        types.RegExpSymbolMatchAll ->
          regexp_symbol.symbol_match_all(st, this, args)
        types.RegExpSymbolReplace ->
          regexp_symbol.symbol_replace(st, this, args)
        types.RegExpSymbolSearch -> regexp_symbol.symbol_search(st, this, args)
        types.RegExpSymbolSplit -> regexp_symbol.symbol_split(st, this, args)
        _ -> b_regexp.dispatch(st, n, this, args)
      }
    PromiseN(n) -> b_promise.dispatch(st, n, this, args)
    ProxyN(n) -> b_proxy.dispatch(st, n, this, args)
    IteratorN(n) ->
      case n {
        types.AsyncFromSyncNext -> async_from_sync.next(st, this, args)
        types.AsyncFromSyncReturn -> async_from_sync.return(st, this, args)
        types.AsyncFromSyncThrow -> async_from_sync.throw(st, this, args)
        types.AsyncFromSyncUnwrap(done:) ->
          async_from_sync.unwrap(st, args, done:)
        types.AsyncFromSyncClose(sync_iter:) ->
          async_from_sync.close(st, args, sync_iter)
        types.RegExpStringIteratorNext ->
          regexp_symbol.string_iterator_next(st, this)
        _ -> b_iterator.dispatch(st, n, this, args)
      }
    GeneratorN(n) -> generator.dispatch(st, n, this, args)
    MapN(n) -> b_map.dispatch(st, n, this, args)
    SetN(n) -> b_set.dispatch(st, n, this, args)
    WeakN(n) -> weak.dispatch(st, n, this, args)
    FinalizationRegistryN(n) ->
      b_finalization_registry.dispatch(st, n, this, args)
    WeakRefN(n) -> b_weak_ref.dispatch(st, n, this, args)
    DisposableStackN(n) -> b_disposable_stack.dispatch(st, n, this, args)
    types.ShadowRealmN(n) -> b_shadow_realm.dispatch(st, n, this, args)
    ArrayBufferN(n) -> b_array_buffer.dispatch(st, n, this, args)
    DataViewN(n) -> b_data_view.dispatch(st, n, this, args)
    TypedArrayN(n) -> typed_array.dispatch(st, n, this, args)
    AtomicsN(n) -> b_atomics.dispatch(st, n, this, args)
    Test262N(n) -> rt_realm.dispatch_test262(st, n, args, create_realm)
    IntlN(n) -> b_intl.dispatch(st, n, this, args)
    TemporalN(n) -> b_temporal.dispatch(st, n, this, args)
  }
}

// called by name from rt/call.gleam
pub fn dispatch_native_construct(
  st: Agent,
  token: NativeToken,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case token {
    ObjectN(n) -> b_object.dispatch_construct(st, n, args, new_target)
    ErrorN(n) -> {
      let #(v, st) = b_error.dispatch(st, n, mk_undefined(), args, new_target)
      #(require_handle(v), st)
    }
    HostFn(id:) -> construct_host_fn(st, id, args, new_target)
    MapN(n) -> b_map.dispatch_construct(st, n, args, new_target)
    SetN(n) -> b_set.dispatch_construct(st, n, args, new_target)
    WeakN(n) -> weak.dispatch_construct(st, n, args, new_target)
    FinalizationRegistryN(n) ->
      b_finalization_registry.dispatch_construct(st, n, args, new_target)
    WeakRefN(n) -> b_weak_ref.dispatch_construct(st, n, args, new_target)
    DisposableStackN(n) ->
      b_disposable_stack.dispatch_construct(st, n, args, new_target)
    types.ShadowRealmN(n) ->
      b_shadow_realm.dispatch_construct(st, n, new_target, create_realm)
    DateN(n) -> b_date.dispatch_construct(st, n, args, new_target)
    RegExpN(n) -> b_regexp.dispatch_construct(st, n, args, new_target)
    ProxyN(n) -> b_proxy.dispatch_construct(st, n, args, new_target)
    PromiseN(_) -> b_promise.dispatch_construct(st, args, new_target)
    ArrayBufferN(n) ->
      b_array_buffer.dispatch_construct(st, n, args, new_target)
    DataViewN(n) -> b_data_view.dispatch_construct(st, n, args, new_target)
    TypedArrayN(n) -> typed_array.dispatch_construct(st, n, args, new_target)
    IntlN(n) -> b_intl.dispatch_construct(st, n, args, new_target)
    TemporalN(n) -> b_temporal.dispatch_construct(st, n, args, new_target)
    ArrayN(n) -> {
      let #(proto, st) =
        rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
          r.array.prototype
        })
      let #(v, st) = b_array.dispatch(st, n, mk_undefined(), args)
      let h = require_handle(v)
      let #(_res, st) = rt_obj.set_prototype_of(st, h, Some(proto))
      #(h, st)
    }
    StringN(StringConstructor) -> {
      let #(s, st) = case args {
        [] -> #(types.mk_string(""), st)
        [v, ..] -> rt_val.to_js_string(st, v)
      }
      let #(proto, st) =
        rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
          r.string.prototype
        })
      realm_ops.alloc_object(st, StringObj(s), proto)
    }
    NumberN(NumberConstructor) -> {
      let #(v, st) =
        b_number.dispatch(st, NumberConstructor, mk_undefined(), args)
      let n = case classify(v) {
        types.KNum(n) -> n
        _ -> JInt(0)
      }
      let #(proto, st) =
        rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
          r.number.prototype
        })
      realm_ops.alloc_object(st, NumberObj(n), proto)
    }
    BooleanN(BooleanConstructor) -> {
      let b = case args {
        [] -> False
        [v, ..] -> rt_val.to_boolean(v)
      }
      let #(proto, st) =
        rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
          r.boolean.prototype
        })
      realm_ops.alloc_object(st, BooleanObj(b), proto)
    }
    SymbolN(SymbolConstructor) ->
      rt_val.throw_type_error(st, "Symbol is not a constructor")
    BigIntN(_) -> rt_val.throw_type_error(st, "BigInt is not a constructor")
    FunctionN(n) -> {
      let #(v, st) = b_function.dispatch_construct(st, n, args, new_target)
      #(require_handle(v), st)
    }
    GeneratorN(n) -> {
      let #(v, st) = generator.dispatch_construct(st, n, args, new_target)
      #(require_handle(v), st)
    }
    StringN(_) | NumberN(_) | BooleanN(_) | SymbolN(_) ->
      rt_val.throw_type_error(st, "not a constructor")
    IteratorN(n) -> b_iterator.dispatch_construct(st, n, args, new_target)
    PromiseResolveFn(..)
    | PromiseRejectFn(..)
    | AsyncGenResume(..)
    | ReturnThis
    | MathN(_)
    | JsonN(_)
    | ReflectN(_)
    | ConsoleN(_)
    | GlobalN(_)
    | AtomicsN(_)
    | Test262N(_) ->
      panic as "dispatch_native_construct: non-constructible token reached [[Construct]]"
  }
}

fn require_handle(v: JsVal) -> Handle {
  case classify(v) {
    KHandle(h) -> h
    _ ->
      panic as "dispatch_native_construct: native constructor returned non-object"
  }
}

// counts a long text that a builtin made towards the next collection
@external(erlang, "arc_rt_string_ffi", "made")
fn string_made(made: #(JsVal, Agent), by: types.StringNative) -> #(JsVal, Agent)

@external(erlang, "arc_rt_string_ffi", "made")
fn text_made(made: #(JsVal, Agent), by: types.JsonNative) -> #(JsVal, Agent)

@external(erlang, "arc_rt_string_ffi", "made")
fn list_made(made: #(JsVal, Agent), by: types.ArrayNative) -> #(JsVal, Agent)

@external(erlang, "arc_rt_string_ffi", "made")
fn global_made(made: #(JsVal, Agent), by: types.GlobalNative) -> #(JsVal, Agent)

type Host {
  ByHost
}

@external(erlang, "arc_rt_string_ffi", "made")
fn host_made(made: #(JsVal, Agent), by: Host) -> #(JsVal, Agent)

fn call_host_fn(
  st: Agent,
  id: Int,
  this: JsVal,
  args: List(JsVal),
  new_target: JsVal,
) -> #(JsVal, Agent) {
  case dict.get(st.store.meta.host_fns, id) {
    Ok(HostFnEntry(call:)) ->
      case call(st, args, this, new_target) {
        #(Ok(v), st) -> host_made(#(v, st), ByHost)
        #(Error(thrown), st) -> rt_store.throw(st, thrown)
      }
    Error(Nil) ->
      rt_val.throw_type_error(
        st,
        "host function #" <> int.to_string(id) <> " is not registered",
      )
  }
}

fn construct_host_fn(
  st: Agent,
  id: Int,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  let #(v, st) = call_host_fn(st, id, mk_undefined(), args, new_target)
  let #(proto, st) = own_data_prototype(st, new_target)
  case classify(v), proto {
    KHandle(h), Some(proto) -> {
      let #(_res, st) = rt_obj.set_prototype_of(st, h, Some(proto))
      #(h, st)
    }
    KHandle(h), None -> #(h, st)
    _, _ ->
      rt_val.throw_type_error(st, "host constructor must return an object")
  }
}

fn own_data_prototype(st: Agent, ctor: JsVal) -> #(Option(Handle), Agent) {
  case rt_val.handle_of(ctor) {
    None -> #(None, st)
    Some(h) -> {
      let #(prop, st) = rt_obj.own_property(st, h, names.prototype)
      case prop {
        Some(DataProperty(value:, ..)) -> #(rt_val.handle_of(value), st)
        _ -> #(None, st)
      }
    }
  }
}
