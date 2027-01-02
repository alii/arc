import arc/bytecode/key.{type PropertyKey}
import arc/bytecode/names
import arc/internal/tree_array
import arc/internal/unsafe
import arc/rt/bytecode.{type CallView, type FnFlags, FnFlags}
import arc/rt/elements.{type Callback}
import arc/rt/integrity
import arc/rt/js_string
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type CompiledCode, type DirectEntry, type Handle,
  type JsVal, type NativeToken, type ObjKind, type Property, type Realm, Agent,
  ArrayObj, BirthPending, BirthSettled, BoundFn, BytecodeFn, CompiledFn,
  DataProperty, Dense, JInt, JPosInf, KHandle, KNull, KNum, KStr, KTdz, KUndef,
  NativeFn, NoElements, ProxyObj, SClosure, SObject, classify, mk_int, mk_number,
  mk_object, mk_tdz, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

// plain erlang 4-tuple {this, func, home, new_target}, not a record
pub type Frame

@external(erlang, "arc_rt_call_ffi", "new_frame")
pub fn new_frame(
  this: JsVal,
  active_func: JsVal,
  home_object: JsVal,
  new_target: JsVal,
) -> Frame

@external(erlang, "erlang", "element")
fn frame_element(n: Int, frame: Frame) -> JsVal

pub fn frame_active_func(frame: Frame) -> JsVal {
  frame_element(2, frame)
}

pub type Completion(a) {
  NormalCompletion(a)
  ThrowCompletion(JsVal)
}

@external(erlang, "arc_rt_call_ffi", "try_call_code")
fn try_call_code(
  st: Agent,
  code: CompiledCode,
  frame: Frame,
  args: List(JsVal),
) -> #(Completion(JsVal), Agent)

@external(erlang, "arc_rt_call_ffi", "try_run")
pub fn try_run(
  st: Agent,
  body: fn(Agent) -> #(a, Agent),
) -> #(Completion(a), Agent)

@external(erlang, "arc_rt_call_ffi", "try_call_native")
fn try_call_native(
  st: Agent,
  token: NativeToken,
  this: JsVal,
  args: List(JsVal),
) -> #(Completion(JsVal), Agent)

@external(erlang, "arc@rt@builtins", "dispatch_native_construct")
fn dispatch_native_construct(
  st: Agent,
  token: NativeToken,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent)

// §7.2.4 isconstructor
pub fn is_constructor(st: Agent, v: JsVal) -> Bool {
  case classify(v) {
    KHandle(h) -> handle_is_constructor(st, h)
    _ -> False
  }
}

fn handle_is_constructor(st: Agent, h: Handle) -> Bool {
  case rt_store.callee_get(st, h) {
    SClosure(template:, ..) -> template.is_constructor
    SObject(kind: CompiledFn(flags:, ..), ..) -> flags.is_constructor
    SObject(kind: NativeFn(constructible:, ..), ..) -> constructible
    SObject(kind: BoundFn(target:, ..), ..) -> handle_is_constructor(st, target)
    // §10.5.15 step 7: stays installed after revocation
    SObject(kind: ProxyObj(target:, ..), ..) ->
      handle_is_constructor(st, target)
    _ -> False
  }
}

// §10.2.1 [[call]], catches a throw into a completion
pub fn try_call(
  st: Agent,
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
) -> #(Completion(JsVal), Agent) {
  case classify(callee) {
    KHandle(h) ->
      case rt_store.callee_get(st, h) {
        SClosure(..) as closure -> {
          use st <- try_run(st)
          st.store.ops.call_bytecode(st, h, closure, this, args)
        }
        cell -> call_cell(st, callee, h, cell, this, args)
      }
    _ -> bracketed(st, fn(st) { not_a_function(st, callee) })
  }
}

fn call_cell(
  st: Agent,
  callee: JsVal,
  h: Handle,
  cell: types.Cell,
  this: JsVal,
  args: List(JsVal),
) -> #(Completion(JsVal), Agent) {
  case cell {
    SObject(kind: CompiledFn(code:, home_object:, flags:, ..), ..) -> {
      use st <- bracketed(st)
      try_call_compiled(st, h, code, home_object, flags, this, args)
    }
    SObject(kind: NativeFn(token:, ..), ..) -> {
      use st <- bracketed(st)
      try_call_native(st, token, this, args)
    }
    SObject(kind: BoundFn(target:, bound_this:, bound_args:, ..), ..) ->
      try_call(st, mk_object(target), bound_this, list.append(bound_args, args))
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..) -> {
      use st <- bracketed(st)
      call_proxy(st, callee, target, handler, revoked, this, args)
    }
    _ -> bracketed(st, fn(st) { not_a_function(st, callee) })
  }
}

fn bracketed(
  st: Agent,
  body: fn(Agent) -> #(Completion(JsVal), Agent),
) -> #(Completion(JsVal), Agent) {
  let depth = st.call_depth
  case depth >= limits.max_call_depth {
    True -> try_run(st, rt_store.stack_overflow)
    False -> {
      let #(c, st) = body(Agent(..st, call_depth: depth + 1))
      #(c, Agent(..st, call_depth: st.call_depth - 1))
    }
  }
}

fn try_call_compiled(
  st: Agent,
  callee_h: Handle,
  code: CompiledCode,
  home_object: Option(Handle),
  flags: FnFlags,
  this: JsVal,
  args: List(JsVal),
) -> #(Completion(JsVal), Agent) {
  case flags.is_class_constructor {
    True ->
      try_run(st, fn(st) {
        rt_val.throw_type_error(
          st,
          "Class constructor cannot be invoked without 'new'",
        )
      })
    False -> {
      let home = case home_object {
        Some(h) -> mk_object(h)
        None -> mk_undefined()
      }
      let #(coerced_this, st) = callee_this(st, flags, this)
      let frame =
        new_frame(coerced_this, mk_object(callee_h), home, mk_undefined())
      try_call_code(st, code, frame, args)
    }
  }
}

// §10.2.1.2 ordinarycallbindthis, arrows keep lexical this
pub fn callee_this(st: Agent, flags: FnFlags, this: JsVal) -> #(JsVal, Agent) {
  case flags.is_arrow || flags.is_strict {
    True -> #(this, st)
    False -> sloppy_this(st, this)
  }
}

pub fn sloppy_this(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KUndef | KNull -> #(mk_object(st.realm.global_object), st)
    KHandle(_) -> #(this, st)
    // tdz sentinel must not escape as this
    KTdz -> panic as "TDZ sentinel escaped as `this` in sloppy_this"
    _ -> {
      let #(h, st) = st.store.ops.to_object(st, this)
      #(mk_object(h), st)
    }
  }
}

// §10.5.12 proxy [[call]]
fn call_proxy(
  st: Agent,
  callee: JsVal,
  target: Handle,
  handler: Handle,
  revoked revoked: Bool,
  this this: JsVal,
  args args: List(JsVal),
) -> #(Completion(JsVal), Agent) {
  try_run(st, fn(st) {
    use <- bool.lazy_guard(!rt_val.is_callable(st, mk_object(target)), fn() {
      not_a_function_raise(st, callee)
    })
    let #(trap, st) = rt_obj.proxy_trap(st, handler, revoked, names.apply)
    case trap {
      None -> call(st, mk_object(target), this, args)
      Some(trap_fn) -> {
        let #(args_arr, st) = alloc_args_array(st, args)
        call(st, trap_fn, mk_object(handler), [
          mk_object(target),
          this,
          mk_object(args_arr),
        ])
      }
    }
  })
}

fn not_a_function(st: Agent, callee: JsVal) -> #(Completion(JsVal), Agent) {
  try_run(st, fn(st) { not_a_function_raise(st, callee) })
}

fn not_a_function_raise(st: Agent, callee: JsVal) -> a {
  rt_val.throw_type_error(
    st,
    rt_val.type_of(st, callee) <> " is not a function",
  )
}

// rethrows; seeds jsops.call; called by name from arc_rt_call_ic_ffi
pub fn call(
  st: Agent,
  callee: JsVal,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case classify(callee) {
    KHandle(h) ->
      case rt_store.callee_get(st, h) {
        SClosure(..) as closure ->
          st.store.ops.call_bytecode(st, h, closure, this, args)
        SObject(kind: NativeFn(token:, ..), ..) ->
          call_native(st, token, this, args)
        SObject(kind: CompiledFn(code:, home_object:, flags:, ..), ..)
          if !flags.is_class_constructor
        -> {
          let #(this, st) = callee_this(st, flags, this)
          call_compiled(st, h, code, home_object, this, args)
        }
        cell -> rethrown(call_cell(st, callee, h, cell, this, args))
      }
    _ -> rethrown(bracketed(st, fn(st) { not_a_function(st, callee) }))
  }
}

/// for a builtin that calls back again and again. One that can't be called
/// throws at the first call
pub fn prepare_call(st: Agent, callee: JsVal, this: JsVal) -> Callback {
  use <- option.lazy_unwrap(try_prepare_call(st, callee, this))
  fn(st, args) { call(st, callee, this, args) }
}

/// the same for a loop that counts as one call itself
pub fn prepare_element_call(st: Agent, callee: JsVal, this: JsVal) -> Callback {
  use <- option.lazy_unwrap(try_prepare_element_call(st, callee, this))
  fn(st, args) { call(st, callee, this, args) }
}

@external(erlang, "arc_rt_call_ffi", "call_compiled")
fn call_compiled(
  st: Agent,
  h: Handle,
  code: CompiledCode,
  home_object: Option(Handle),
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent)

@external(erlang, "arc_rt_call_ffi", "call_native")
fn call_native(
  st: Agent,
  token: NativeToken,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent)

/// gets a function ready for many calls, and says what it can tell about them
pub fn settle(st: Agent, callee: JsVal) -> #(CallView, Agent) {
  case classify(callee) {
    KHandle(h) ->
      case rt_store.callee_get(st, h) {
        SClosure(..) -> st.store.ops.settle(st, h)
        _ -> #(bytecode.full_view, st)
      }
    _ -> #(bytecode.full_view, st)
  }
}

pub fn try_prepare_call(
  st: Agent,
  callee: JsVal,
  this: JsVal,
) -> Option(Callback) {
  try_prepare(st, callee, this, counted: True)
}

/// None for all but functions that the interpreter runs
pub fn try_prepare_closure_call(
  st: Agent,
  callee: JsVal,
  this: JsVal,
) -> Option(Callback) {
  case classify(callee) {
    KHandle(h) ->
      case rt_store.callee_get(st, h) {
        SClosure(..) as closure ->
          Some(st.store.ops.prepare_call(st, h, closure, this))
        _ -> None
      }
    _ -> None
  }
}

/// for the array methods. Calls of a compiled function don't count towards how
/// deep calls may go
pub fn try_prepare_element_call(
  st: Agent,
  callee: JsVal,
  this: JsVal,
) -> Option(Callback) {
  try_prepare(st, callee, this, counted: False)
}

fn try_prepare(
  st: Agent,
  callee: JsVal,
  this: JsVal,
  counted counted: Bool,
) -> Option(Callback) {
  let generic = fn(st, args) { call(st, callee, this, args) }
  case classify(callee) {
    KHandle(h) ->
      case rt_store.callee_get(st, h) {
        SClosure(..) as closure ->
          Some(st.store.ops.prepare_call(st, h, closure, this))
        SObject(kind: NativeFn(token:, ..), ..) ->
          Some(
            prepare_native(token, this, fn(st, args) {
              call_native(st, token, this, args)
            }),
          )
        SObject(kind: CompiledFn(code:, home_object:, flags:, ..) as kind, ..) -> {
          let uncounted = case counted {
            True -> None
            False -> prepare_compiled_call(st, callee, kind, this)
          }
          use <- option.lazy_or(uncounted)
          use <- bool.guard(flags.is_class_constructor, Some(generic))
          Some(fn(st, args) {
            let #(this, st) = callee_this(st, flags, this)
            call_compiled(st, h, code, home_object, this, args)
          })
        }
        SObject(kind: BoundFn(..), ..) -> Some(generic)
        SObject(kind: ProxyObj(target:, ..), ..) ->
          case rt_val.is_callable(st, mk_object(target)) {
            True -> Some(generic)
            False -> None
          }
        _ -> None
      }
    _ -> None
  }
}

@external(erlang, "arc_rt_native_callback_ffi", "prepare")
fn prepare_native(
  token: NativeToken,
  this: JsVal,
  general: Callback,
) -> Callback

@external(erlang, "arc_rt_call_ic_ffi", "prepare_compiled_call")
fn prepare_compiled_call(
  st: Agent,
  callee: JsVal,
  kind: ObjKind,
  this: JsVal,
) -> Option(fn(Agent, List(JsVal)) -> #(JsVal, Agent))

fn rethrown(outcome: #(Completion(JsVal), Agent)) -> #(JsVal, Agent) {
  case outcome {
    #(NormalCompletion(v), st) -> #(v, st)
    #(ThrowCompletion(e), st) -> rt_store.throw(st, e)
  }
}

pub fn call_method(
  st: Agent,
  recv: JsVal,
  key: PropertyKey,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(callee, st) = rt_obj.get_prop(st, recv, key)
  call(st, callee, recv, args)
}

// §10.2.2 [[construct]], isconstructor gate first
pub fn construct(
  st: Agent,
  callee: JsVal,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case classify(callee) {
    KHandle(callee_h) ->
      case handle_is_constructor(st, callee_h) {
        False -> not_a_constructor(st, callee)
        True -> construct_by_kind(st, callee_h, args, new_target)
      }
    _ -> not_a_constructor(st, callee)
  }
}

fn not_a_constructor(st: Agent, callee: JsVal) -> a {
  rt_val.throw_type_error(
    st,
    rt_val.type_of(st, callee) <> " is not a constructor",
  )
}

fn construct_by_kind(
  st: Agent,
  callee_h: Handle,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case rt_store.callee_get(st, callee_h) {
    SObject(kind: CompiledFn(code:, home_object:, flags:, fields_init:, ..), ..) ->
      construct_compiled(
        st,
        callee_h,
        code,
        home_object,
        flags,
        fields_init,
        args,
        new_target,
      )
    SClosure(..) ->
      st.store.ops.construct_bytecode(st, callee_h, args, new_target)
    SObject(kind: NativeFn(token:, ..), ..) ->
      dispatch_native_construct(st, token, args, new_target)
    SObject(kind: BoundFn(target:, bound_args:, ..), ..) -> {
      let nt = case classify(new_target) {
        KHandle(nt_h) if nt_h == callee_h -> mk_object(target)
        _ -> new_target
      }
      construct(st, mk_object(target), list.append(bound_args, args), nt)
    }
    SObject(kind: ProxyObj(target:, handler:, revoked:), ..) ->
      construct_proxy(st, target, handler, revoked, args, new_target)
    _ -> panic as "construct: IsConstructor passed but ObjKind not constructible"
  }
}

fn construct_compiled(
  st: Agent,
  callee_h: Handle,
  code: CompiledCode,
  home_object: Option(Handle),
  flags: FnFlags,
  fields_init: Option(Handle),
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  let callee_v = mk_object(callee_h)
  let home = case home_object {
    Some(h) -> mk_object(h)
    None -> mk_undefined()
  }
  case flags.is_derived_constructor {
    True -> {
      let frame = new_frame(mk_tdz(), callee_v, home, new_target)
      let #(c, st) = apply_ctor(st, code, frame, args)
      derived_return_override(st, c)
    }
    False -> {
      let #(proto, st) =
        get_prototype_from_constructor(st, new_target, object_prototype)
      let #(new_this, st) = rt_obj.new_receiver(st, proto)
      let st = run_fields_init(st, fields_init, new_this)
      let frame = new_frame(mk_object(new_this), callee_v, home, new_target)
      let #(c, st) = apply_ctor(st, code, frame, args)
      base_return_override(st, c, new_this)
    }
  }
}

fn apply_ctor(
  st: Agent,
  code: CompiledCode,
  frame: Frame,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let st = rt_store.enter_call(st)
  let #(c, st) = try_call_code(st, code, frame, args)
  let st = rt_store.leave_call(st)
  case c {
    NormalCompletion(v) -> #(v, st)
    ThrowCompletion(e) -> rt_store.throw(st, e)
  }
}

fn base_return_override(
  st: Agent,
  result: JsVal,
  new_this: Handle,
) -> #(Handle, Agent) {
  case classify(result) {
    KHandle(h) -> #(h, st)
    _ -> #(new_this, st)
  }
}

/// emit rewrites undefined returns to this_local. Called by name from
/// arc_rt_construct_ffi too
pub fn derived_return_override(st: Agent, result: JsVal) -> #(Handle, Agent) {
  case classify(result) {
    KHandle(h) -> #(h, st)
    KTdz ->
      rt_val.throw_reference_error(
        st,
        "Must call super constructor in derived class before returning from derived constructor",
      )
    KUndef ->
      panic as "derived ctor returned KUndef — M18 return-lowering contract violated"
    _ ->
      rt_val.throw_type_error(
        st,
        "Derived constructors may only return object or undefined",
      )
  }
}

// §10.1.14 getprototypefromconstructor, undefined newtarget uses current realm
pub fn get_prototype_from_constructor(
  st: Agent,
  constructor: JsVal,
  intrinsic: fn(Realm) -> Handle,
) -> #(Handle, Agent) {
  case classify(constructor) {
    KHandle(ctor_h) ->
      case own_prototype(st, ctor_h) {
        Some(proto) -> #(proto, st)
        None -> {
          let #(proto, st) = rt_obj.get_prop(st, constructor, names.prototype)
          case classify(proto) {
            KHandle(h) -> #(h, st)
            _ -> #(intrinsic(function_realm(st, ctor_h)), st)
          }
        }
      }
    _ -> #(intrinsic(st.realm), st)
  }
}

/// the same for a built-in class with a prototype property that nobody can change, as
/// the cells of its instances have it
pub fn instance_proto(
  st: Agent,
  new_target: JsVal,
  class: fn(Realm) -> BuiltinPair,
) -> #(Option(Handle), Agent) {
  let own = class(st.realm)
  case new_target == mk_object(own.constructor) {
    True -> #(own.as_proto, st)
    False -> {
      let #(proto, st) =
        get_prototype_from_constructor(st, new_target, fn(realm) {
          class(realm).prototype
        })
      #(Some(proto), st)
    }
  }
}

// what nearly every constructor has. A proxy keeps no properties of its own
fn own_prototype(st: Agent, ctor: Handle) -> Option(Handle) {
  case rt_store.cell_get(st, ctor) {
    SObject(props:, ..) ->
      case prop_map.data_value(props, names.prototype) {
        Some(value) ->
          case classify(value) {
            KHandle(proto) -> Some(proto)
            _ -> None
          }
        _ -> None
      }
    _ -> None
  }
}

pub fn object_prototype(realm: Realm) -> Handle {
  realm.object.prototype
}

pub fn realm_by_id(st: Agent, id: Handle) -> Realm {
  use <- bool.guard(id == st.realm.id, st.realm)
  case rt_store.realm_at(st, id) {
    Some(realm) -> realm
    None ->
      panic as {
        "rt/call.realm_by_id: no realm with id "
        <> int.to_string(types.handle_id(id))
      }
  }
}

pub fn function_realm(st: Agent, obj: Handle) -> Realm {
  realm_by_id(st, get_function_realm(st, obj))
}

// §7.3.24 getfunctionrealm as a realm id
fn get_function_realm(st: Agent, obj: Handle) -> Handle {
  case rt_store.cell_get(st, obj) {
    SObject(kind: BytecodeFn(unit:, ..), ..) -> unit.realm
    SObject(kind: BoundFn(target:, ..), ..) -> get_function_realm(st, target)
    SObject(kind: ProxyObj(revoked: True, ..), ..) ->
      rt_val.throw_type_error(
        st,
        "Cannot perform 'getFunctionRealm' on a proxy that has been revoked",
      )
    SObject(kind: ProxyObj(target:, ..), ..) -> get_function_realm(st, target)
    SObject(kind: NativeFn(token:, ..), proto:, ..) ->
      case native_realm(token) {
        Some(id) -> id
        None -> realm_of_function_proto(st, proto)
      }
    SObject(proto:, ..) -> realm_of_function_proto(st, proto)
    _ -> st.realm.id
  }
}

fn native_realm(token: NativeToken) -> Option(Handle) {
  case token {
    types.GlobalN(types.GlobalEval(realm:))
    | types.FunctionN(types.FunctionConstructor(realm:))
    | types.GeneratorN(types.GeneratorFunctionCtor(realm:))
    | types.GeneratorN(types.AsyncFunctionCtor(realm:))
    | types.GeneratorN(types.AsyncGeneratorFunctionCtor(realm:))
    | types.JsonN(types.JsonParse(realm:))
    | types.JsonN(types.JsonStringify(realm:))
    | types.JsonN(types.JsonRawJson(realm:))
    | types.JsonN(types.JsonIsRawJson(realm:))
    | types.ErrorN(types.ErrorStackSetter(realm:))
    | types.Test262N(types.Test262EvalScript(realm:))
    | types.Test262N(types.Test262CreateRealm(realm:))
    | types.ShadowRealmN(types.ShadowRealmEvaluate(realm:))
    | types.ShadowRealmN(types.ShadowRealmImportValue(realm:))
    | types.ShadowRealmN(types.WrappedFunctionCall(caller_realm: realm, ..)) ->
      Some(realm)
    _ -> None
  }
}

fn realm_of_function_proto(st: Agent, proto: Option(Handle)) -> Handle {
  let current = st.realm
  case proto {
    None -> current.id
    Some(p) -> {
      use <- bool.guard(is_function_proto_of(st, current, p), current.id)
      let found =
        list.find(rt_store.realms(st), fn(r) {
          r.id != current.id && is_function_proto_of(st, r, p)
        })
      case found {
        Ok(r) -> r.id
        Error(Nil) -> current.id
      }
    }
  }
}

fn is_function_proto_of(st: Agent, realm: types.Realm, p: Handle) -> Bool {
  p == realm.function.prototype
  || p == realm.generator_fn.prototype
  || p == realm.async_fn.prototype
  || p == async_generator_fn_prototype(st, realm)
}

pub fn async_generator_fn_prototype(st: Agent, realm: types.Realm) -> Handle {
  case
    rt_obj.ordinary_own_property(
      st,
      realm.async_gen.constructor,
      names.prototype,
    )
  {
    Some(DataProperty(value:, ..)) ->
      case classify(value) {
        KHandle(p) -> p
        _ -> realm.function.prototype
      }
    _ -> realm.function.prototype
  }
}

// §7.3.33 initializeinstanceelements
fn run_fields_init(
  st: Agent,
  fields_init: Option(Handle),
  new_this: Handle,
) -> Agent {
  case fields_init {
    None -> st
    Some(init_h) -> {
      let #(_, st) = call(st, mk_object(init_h), mk_object(new_this), [])
      st
    }
  }
}

// §10.5.13 proxy [[construct]]
fn construct_proxy(
  st: Agent,
  target: Handle,
  handler: Handle,
  revoked revoked: Bool,
  args args: List(JsVal),
  new_target new_target: JsVal,
) -> #(Handle, Agent) {
  let #(trap, st) = rt_obj.proxy_trap(st, handler, revoked, names.construct)
  case trap {
    None -> construct(st, mk_object(target), args, new_target)
    Some(trap_fn) -> {
      let #(args_arr, st) = alloc_args_array(st, args)
      let #(res, st) =
        call(st, trap_fn, mk_object(handler), [
          mk_object(target),
          mk_object(args_arr),
          new_target,
        ])
      case classify(res) {
        KHandle(h) -> #(h, st)
        _ ->
          rt_val.throw_type_error(
            st,
            "'construct' on proxy: trap returned non-object",
          )
      }
    }
  }
}

fn alloc_args_array(st: Agent, items: List(JsVal)) -> #(Handle, Agent) {
  let len = list.length(items)
  let elements = case items {
    [] -> NoElements
    _ -> Dense(tree_array.from_list(items))
  }
  rt_store.cell_new(
    st,
    SObject(
      kind: ArrayObj(length: len),
      proto: st.realm.shared.array_proto,
      props: prop_map.new(),
      elements:,
      extensible: integrity.True,
    ),
  )
}

// birth props take seq 0,1,2; length is a jsval so bind can pass +infinity
@external(erlang, "arc_rt_call_ffi", "birth_props")
fn birth_props(length_v: JsVal, name: String) -> PropMap(Property)

fn alloc_fn_cell(
  st: Agent,
  proto: Option(Handle),
  kind: ObjKind,
  length_v: JsVal,
  name: String,
) -> #(Handle, Agent) {
  rt_store.cell_new(
    st,
    types.SObject(
      kind: kind,
      proto: proto,
      props: birth_props(length_v, name),
      elements: types.NoElements,
      extensible: integrity.True,
    ),
  )
}

fn builtin_function_flags() -> FnFlags {
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: True,
    is_generator: False,
    is_async: False,
    is_strict: True,
  )
}

// a host closure callable as a compiled function, frame ignored
pub fn new_builtin_function(
  st: Agent,
  name: String,
  arity: Int,
  body: fn(Agent, List(JsVal)) -> #(JsVal, Agent),
) -> #(Handle, Agent) {
  let code: CompiledCode =
    unsafe.coerce(fn(st: Agent, _frame: Frame, args: List(JsVal)) {
      body(st, args)
    })
  alloc_compiled_fn(st, code, builtin_function_flags(), name, arity)
}

// no .prototype here, makeconstructor is separate
pub fn alloc_compiled_fn(
  st: Agent,
  code: CompiledCode,
  flags: FnFlags,
  name: String,
  len: Int,
) -> #(Handle, Agent) {
  alloc_fn_cell(
    st,
    Some(st.realm.function.prototype),
    CompiledFn(
      code:,
      home_object: None,
      flags:,
      fields_init: None,
      direct_entry: None,
      name:,
      length: len,
      birth: BirthSettled,
    ),
    mk_int(len),
    name,
  )
}

// closure site of every compiled function
pub fn new_closure(
  st: Agent,
  code: CompiledCode,
  flags: FnFlags,
  name: String,
  len: Int,
  direct_entry: Option(DirectEntry),
) -> #(JsVal, Agent) {
  let realm = st.realm
  let proto = case flags.is_generator, flags.is_async {
    True, False -> realm.generator_fn.prototype
    True, True -> async_generator_fn_prototype(st, realm)
    False, True -> realm.async_fn.prototype
    False, False -> realm.function.prototype
  }
  let prototype_parent = case
    flags.is_constructor && !flags.is_class_constructor && !flags.is_generator
  {
    True -> Some(realm.object.prototype)
    False -> None
  }
  let #(h, st) =
    rt_store.cell_new(
      st,
      types.SObject(
        kind: CompiledFn(
          code:,
          home_object: None,
          flags:,
          fields_init: None,
          direct_entry:,
          name:,
          length: len,
          birth: BirthPending(prototype_parent),
        ),
        proto: Some(proto),
        props: prop_map.new(),
        elements: types.NoElements,
        extensible: integrity.True,
      ),
    )
  let st = case flags.is_generator {
    False -> st
    True -> {
      let gen_proto = case flags.is_async {
        True -> realm.async_gen.prototype
        False -> realm.generator.prototype
      }
      let #(own_proto, st) = rt_obj.new_receiver(st, gen_proto)
      let #(_, st) =
        rt_obj.define_own_data(
          st,
          h,
          names.prototype,
          mk_object(own_proto),
          writable: True,
          enumerable: False,
          configurable: False,
        )
      st
    }
  }
  #(mk_object(h), st)
}

// proto is explicit: called during bootstrap
pub fn native_new(
  st: Agent,
  proto: Option(Handle),
  token: NativeToken,
  name: String,
  len: Int,
  constructible constructible: Bool,
) -> #(Handle, Agent) {
  case constructible {
    True -> {
      let birth = BirthSettled
      let kind = NativeFn(token:, name:, length: len, constructible:, birth:)
      alloc_fn_cell(st, proto, kind, mk_int(len), name)
    }
    False -> {
      let birth = BirthPending(None)
      let kind = NativeFn(token:, name:, length: len, constructible:, birth:)
      rt_store.cell_new(st, types.plain_object(kind, proto, prop_map.new()))
    }
  }
}

// length may be +infinity (wrappedfunctioncreate)
pub fn native_new_computed_length(
  st: Agent,
  proto: Handle,
  token: NativeToken,
  name: String,
  length_v: JsVal,
) -> #(Handle, Agent) {
  let length = case classify(length_v) {
    KNum(JInt(n)) -> n
    _ -> 0
  }
  alloc_fn_cell(
    st,
    Some(proto),
    NativeFn(token:, name:, length:, constructible: False, birth: BirthSettled),
    length_v,
    name,
  )
}

// what a bound function takes over from its target
fn bound_from(
  st: Agent,
  target: Handle,
) -> #(Option(Handle), JsVal, String, Agent) {
  case rt_store.cell_kept(st, target) {
    // nothing has changed it, so no getter or proxy can have a say
    SClosure(template:, env:, unit:, ..) -> {
      let #(name, length) = bytecode.birth_name_and_length(template, env)
      let proto = case template.is_async {
        True -> unit.shared.async_proto
        False -> unit.shared.function_proto
      }
      #(proto, mk_int(length), name, st)
    }
    _ -> {
      let target_v = mk_object(target)
      let #(proto, st) = rt_obj.get_prototype_of(st, target)
      let #(own_length, st) = rt_obj.get_own_property(st, target, names.length)
      let #(length, st) = case own_length {
        Some(_) -> rt_obj.get_prop(st, target_v, names.length)
        None -> #(mk_undefined(), st)
      }
      let #(target_name, st) = rt_obj.get_prop(st, target_v, names.name)
      let name = case classify(target_name) {
        KStr(_) -> js_string.wtf8(target_name)
        _ -> ""
      }
      #(proto, length, name, st)
    }
  }
}

// §20.2.3.2 bind steps 3-10; caller checks iscallable
pub fn bound_new(
  st: Agent,
  target: Handle,
  bound_this: JsVal,
  bound_args: List(JsVal),
) -> #(Handle, Agent) {
  let #(proto, target_len, target_name, st) = bound_from(st, target)
  let n_args = list.length(bound_args)
  let length_v = case classify(target_len) {
    KNum(JPosInf) -> mk_number(JPosInf)
    KNum(n) ->
      mk_int(int.max(rt_val.jsnum_to_integer_or_infinity(n) - n_args, 0))
    _ -> mk_int(0)
  }
  let kind =
    BoundFn(
      target:,
      bound_this:,
      bound_args:,
      length: length_v,
      target_name:,
      birth: BirthPending(None),
    )
  rt_store.cell_new(st, types.plain_object(kind, proto, prop_map.new()))
}
