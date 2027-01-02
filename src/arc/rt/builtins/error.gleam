import arc/bytecode/key.{type PropertyKey, named}
import arc/bytecode/names
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/iter_protocol
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/error_stack
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type Cell, type ErrorNative, type ErrorStack,
  type Handle, type JsVal, type Property, type Realm, AggregateErrorConstructor,
  BytecodeFn, DataProperty, ErrorCaptureStackTrace, ErrorConstructor,
  ErrorIsError, ErrorN, ErrorObj, ErrorPrototypeToString, ErrorStackGetter,
  ErrorStackSetter, HostFnEntry, JFloat, KHandle, KNull, KStr, KUndef, Ordinary,
  ParsedDesc, SObject, Stack, StringKey, SuppressedErrorConstructor, Written,
  classify, mk_bool, mk_built_string, mk_number, mk_object, mk_string,
  mk_undefined,
}
import arc/rt/val as rt_val
import gleam/dict
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

pub type ErrorFamily {
  ErrorFamily(
    error: BuiltinPair,
    type_error: BuiltinPair,
    reference_error: BuiltinPair,
    range_error: BuiltinPair,
    syntax_error: BuiltinPair,
    eval_error: BuiltinPair,
    uri_error: BuiltinPair,
    aggregate_error: BuiltinPair,
    suppressed_error: BuiltinPair,
  )
}

pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
  realm: Int,
) -> #(ErrorFamily, Agent) {
  let #(to_string_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("toString", ErrorN(ErrorPrototypeToString), 0),
    ])
  let #(capture_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("captureStackTrace", ErrorN(ErrorCaptureStackTrace), 2),
      #("isError", ErrorN(ErrorIsError), 1),
    ])
  let #(stl_prop, st) = rt_store.builtin_property(st, mk_number(JFloat(10.0)))
  let error_static = [#("stackTraceLimit", stl_prop), ..capture_methods]
  let #(name_prop, st) = rt_store.builtin_property(st, mk_string("Error"))
  let #(msg_prop, st) = rt_store.builtin_property(st, mk_string(""))
  let #(error, st) =
    common.init_type(
      st,
      object_proto,
      fn_proto,
      [#("name", name_prop), #("message", msg_prop), ..to_string_methods],
      fn(proto) { ErrorN(ErrorConstructor(proto:)) },
      "Error",
      1,
      error_static,
    )
  let #(stack_accessor, st) =
    common.alloc_get_set_accessor(
      st,
      fn_proto,
      ErrorN(ErrorStackGetter(realm:)),
      ErrorN(ErrorStackSetter(realm:)),
      "stack",
    )
  let st =
    common.add_named_property(st, error.prototype, "stack", stack_accessor)
  let #(type_error, st) = subclass(st, error, "TypeError", 1, ErrorConstructor)
  let #(reference_error, st) =
    subclass(st, error, "ReferenceError", 1, ErrorConstructor)
  let #(range_error, st) =
    subclass(st, error, "RangeError", 1, ErrorConstructor)
  let #(syntax_error, st) =
    subclass(st, error, "SyntaxError", 1, ErrorConstructor)
  let #(eval_error, st) = subclass(st, error, "EvalError", 1, ErrorConstructor)
  let #(uri_error, st) = subclass(st, error, "URIError", 1, ErrorConstructor)
  let #(aggregate_error, st) =
    subclass(st, error, "AggregateError", 2, AggregateErrorConstructor)
  let #(suppressed_error, st) =
    subclass(st, error, "SuppressedError", 3, SuppressedErrorConstructor)
  #(
    ErrorFamily(
      error:,
      type_error:,
      reference_error:,
      range_error:,
      syntax_error:,
      eval_error:,
      uri_error:,
      aggregate_error:,
      suppressed_error:,
    ),
    st,
  )
}

fn subclass(
  st: Agent,
  base: BuiltinPair,
  name: String,
  arity: Int,
  native: fn(Handle) -> ErrorNative,
) -> #(BuiltinPair, Agent) {
  let #(name_prop, st) = rt_store.builtin_property(st, mk_string(name))
  common.init_type(
    st,
    base.prototype,
    base.constructor,
    [#("name", name_prop)],
    fn(proto) { ErrorN(native(proto)) },
    name,
    arity,
    [],
  )
}

pub fn dispatch(
  st: Agent,
  native: ErrorNative,
  this: JsVal,
  args: List(JsVal),
  new_target: JsVal,
) -> #(JsVal, Agent) {
  case native {
    ErrorConstructor(proto:) -> call_error_ctor(st, proto, args, new_target)
    AggregateErrorConstructor(proto:) ->
      aggregate_error_ctor(st, proto, args, new_target)
    SuppressedErrorConstructor(proto:) ->
      suppressed_error_ctor(st, proto, args, new_target)
    ErrorPrototypeToString -> error_to_string(st, this)
    ErrorCaptureStackTrace -> capture_stack_trace(st, args)
    ErrorStackGetter(realm:) -> stack_getter(st, realm, this)
    ErrorStackSetter(realm:) -> stack_setter(st, realm, this, args)
    ErrorIsError -> is_error(st, args)
  }
}

fn call_error_ctor(
  st: Agent,
  fallback_proto: Handle,
  args: List(JsVal),
  new_target: JsVal,
) -> #(JsVal, Agent) {
  let #(message, options) = helpers.two_args_or_undefined(args)
  let #(proto, st) = proto_from_new_target(st, new_target, fallback_proto)
  // tostring(message) runs before reading cause
  let #(message, st) = message_string(st, message)
  let #(h, st) = alloc_error(st, proto, message, options, new_target)
  #(mk_object(h), st)
}

// undefined when there is to be no message, else a string
fn message_string(st: Agent, message: JsVal) -> #(JsVal, Agent) {
  case classify(message) {
    KUndef | KStr(_) -> #(message, st)
    _ -> {
      let #(message, st) = rt_val.to_string(st, message)
      #(mk_string(message), st)
    }
  }
}

fn aggregate_error_ctor(
  st: Agent,
  fallback_proto: Handle,
  args: List(JsVal),
  new_target: JsVal,
) -> #(JsVal, Agent) {
  let #(errors, message, options) = helpers.three_args_or_undefined(args)
  let #(proto, st) = proto_from_new_target(st, new_target, fallback_proto)
  let #(message, st) = message_string(st, message)
  let #(h, st) = alloc_error(st, proto, message, options, new_target)
  let #(rec, st) = iter_protocol.get_iterator_sync(st, errors)
  let #(collected, st) = iter_protocol.iterator_to_list(st, rec)
  let #(arr_h, st) = common.alloc_array(st, collected, st.realm.array.prototype)
  let #(errors_prop, st) = rt_store.builtin_property(st, mk_object(arr_h))
  let st = common.add_named_property(st, h, "errors", errors_prop)
  #(mk_object(h), st)
}

fn suppressed_error_ctor(
  st: Agent,
  fallback_proto: Handle,
  args: List(JsVal),
  new_target: JsVal,
) -> #(JsVal, Agent) {
  let #(err, suppressed, message) = helpers.three_args_or_undefined(args)
  let #(proto, st) = proto_from_new_target(st, new_target, fallback_proto)
  let #(message, st) = message_string(st, message)
  alloc_suppressed(st, proto, message, err, suppressed, new_target)
}

fn alloc_suppressed(
  st: Agent,
  proto: Handle,
  message: JsVal,
  err: JsVal,
  suppressed: JsVal,
  new_target: JsVal,
) -> #(JsVal, Agent) {
  let #(message_props, st) = message_properties(st, message)
  let #(err_prop, st) = rt_store.builtin_property(st, err)
  let #(sup_prop, st) = rt_store.builtin_property(st, suppressed)
  let props =
    message_props
    |> prop_map.insert(named("error"), err_prop)
    |> prop_map.insert(named("suppressed"), sup_prop)
  let stack = capture_from(st, "SuppressedError", message, new_target)
  let #(h, st) = common.alloc_error_object(st, proto, props, stack)
  #(mk_object(h), st)
}

fn message_properties(
  st: Agent,
  message: JsVal,
) -> #(PropMap(Property), Agent) {
  case classify(message) {
    KUndef -> #(prop_map.new(), st)
    _ -> {
      let #(property, st) = rt_store.builtin_property(st, message)
      #(prop_map.insert(prop_map.new(), names.message, property), st)
    }
  }
}

pub fn make_suppressed(
  st: Agent,
  err: JsVal,
  suppressed: JsVal,
) -> #(JsVal, Agent) {
  alloc_suppressed(
    st,
    st.realm.suppressed_error.prototype,
    mk_undefined(),
    err,
    suppressed,
    mk_undefined(),
  )
}

fn proto_from_new_target(
  st: Agent,
  new_target: JsVal,
  home: Handle,
) -> #(Handle, Agent) {
  case classify(new_target) {
    KUndef -> #(home, st)
    _ ->
      rt_call.get_prototype_from_constructor(st, new_target, same_error_proto(
        st,
        home,
        _,
      ))
  }
}

// finds the error prototype in realm of the same kind as home
fn same_error_proto(st: Agent, home: Handle, realm: Realm) -> Handle {
  let wanted = error_protos(realm)
  [st.realm, ..dict.values(st.store.meta.realms)]
  |> list.find_map(fn(r) {
    list.key_find(list.zip(error_protos(r), wanted), home)
  })
  |> result.unwrap(home)
}

fn error_protos(r: Realm) -> List(Handle) {
  [
    r.error.prototype,
    r.type_error.prototype,
    r.reference_error.prototype,
    r.range_error.prototype,
    r.syntax_error.prototype,
    r.eval_error.prototype,
    r.uri_error.prototype,
    r.aggregate_error.prototype,
    r.suppressed_error.prototype,
  ]
}

fn alloc_error(
  st: Agent,
  proto: Handle,
  message: JsVal,
  options: JsVal,
  new_target: JsVal,
) -> #(Handle, Agent) {
  let #(props, st) = message_properties(st, message)
  let name = error_name(st, Some(proto), 100)
  let stack = capture_from(st, name, message, new_target)
  let #(h, st) = common.alloc_error_object(st, proto, props, stack)
  install_error_cause(st, h, options)
}

fn install_error_cause(
  st: Agent,
  h: Handle,
  options: JsVal,
) -> #(Handle, Agent) {
  case classify(options) {
    KHandle(_) -> {
      let #(has, st) = rt_obj.has_prop(st, options, StringKey(names.cause))
      case has {
        False -> #(h, st)
        True -> {
          let #(cause, st) =
            rt_obj.get_prop(st, options, StringKey(names.cause))
          let #(cp, st) = rt_store.builtin_property(st, cause)
          let st = common.add_named_property(st, h, "cause", cp)
          #(h, st)
        }
      }
    }
    _ -> #(h, st)
  }
}

fn error_name(st: Agent, proto: Option(Handle), fuel: Int) -> String {
  case proto {
    Some(h) if fuel > 0 ->
      case rt_obj.as_sobject(rt_store.cell_get(st, h)) {
        SObject(kind: Ordinary, proto: parent, props:, ..) ->
          case string_property(props, names.name) {
            Some(#(name, _)) -> name
            None -> error_name(st, parent, fuel - 1)
          }
        SObject(proto: parent, ..) ->
          case rt_obj.ordinary_own_property(st, h, StringKey(names.name)) {
            Some(DataProperty(value: v, ..)) ->
              case classify(v) {
                KStr(n) -> n
                _ -> error_name(st, parent, fuel - 1)
              }
            _ -> error_name(st, parent, fuel - 1)
          }
        _ -> "Error"
      }
    _ -> "Error"
  }
}

fn capture_stack_trace(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(target, above) = helpers.two_args_or_undefined(args)
  case classify(target) {
    KHandle(h) -> #(mk_undefined(), attach_stack(st, h, above))
    _ ->
      rt_val.throw_type_error(
        st,
        "Error.captureStackTrace requires that the first argument be an object",
      )
  }
}

// leaves out the call of the function `above` and those it made
fn attach_stack(st: Agent, h: Handle, above: JsVal) -> Agent {
  case rt_obj.as_sobject(rt_store.cell_get(st, h)) {
    SObject(kind:, props:, ..) as object -> {
      let name = case string_property(props, names.name) {
        Some(#(name, _)) -> name
        None -> "Error"
      }
      let message = case string_property(props, names.message) {
        Some(#(_, message)) -> message
        None -> mk_undefined()
      }
      let stack = capture_from(st, name, message, above)
      case kind {
        ErrorObj(..) -> {
          let props = prop_map.delete(props, names.stack)
          let kind = ErrorObj(stack:)
          rt_store.cell_set(st, h, SObject(..object, kind:, props:))
        }
        _ -> {
          let #(value, st) = written(st, st.realm.id, h, stack)
          let #(property, st) = rt_store.builtin_property(st, value)
          rt_obj.as_sobject(rt_store.cell_get(st, h))
          |> with_property(names.stack, property)
          |> rt_store.cell_set(st, h, _)
        }
      }
    }
    _ -> st
  }
}

fn with_property(cell: Cell, key: PropertyKey, property: Property) -> Cell {
  case cell {
    SObject(props:, ..) ->
      SObject(..cell, props: prop_map.insert(props, key, property))
    _ -> cell
  }
}

// the calls below that of the function `above`. An error of a class is made in
// the class's constructor, which its stack leaves out that way
fn capture_from(
  st: Agent,
  name: String,
  message: JsVal,
  above: JsVal,
) -> ErrorStack {
  case bytecode_function(st, above) {
    Some(function) -> error_stack.capture_below(st, name, message, function)
    None -> error_stack.capture(st, name, message)
  }
}

// how the calls of a function can be told
fn bytecode_function(st: Agent, function: JsVal) -> Option(#(String, Int)) {
  case classify(function) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: BytecodeFn(template:, unit_id:, ..), ..) ->
          Some(#(option.unwrap(template.name, ""), unit_id))
        _ -> None
      }
    _ -> None
  }
}

// both as text and as it stands
fn string_property(
  props: PropMap(Property),
  key: PropertyKey,
) -> Option(#(String, JsVal)) {
  case prop_map.get(props, key) {
    Ok(DataProperty(value:, ..)) ->
      case classify(value) {
        KStr(text) -> Some(#(text, value))
        _ -> None
      }
    _ -> None
  }
}

fn is_error(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let result = case classify(helpers.first_arg_or_undefined(args)) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: ErrorObj(..), ..) -> True
        _ -> False
      }
    _ -> False
  }
  #(mk_bool(result), st)
}

fn stack_getter(st: Agent, realm: Int, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h), st.store.meta.stack_hook {
        SObject(kind: ErrorObj(stack: Written(value:)), ..), _ -> #(value, st)
        SObject(kind: ErrorObj(stack: Stack(..) as stack), ..), Some(_) -> {
          // the hook may read it too
          let st = set_stack(st, h, Written(plain_text(st, stack)))
          let #(result, st) = rt_call.try_run(st, written(_, realm, h, stack))
          case result {
            NormalCompletion(value) -> #(
              value,
              set_stack(st, h, Written(value)),
            )
            ThrowCompletion(thrown) ->
              rt_store.throw(set_stack(st, h, stack), thrown)
          }
        }
        SObject(kind: ErrorObj(stack:), ..), _ -> #(plain_text(st, stack), st)
        _, _ -> #(mk_undefined(), st)
      }
    _ ->
      rt_val.throw_type_error(
        st,
        "get Error.prototype.stack called on non-object",
      )
  }
}

fn plain_text(st: Agent, stack: ErrorStack) -> JsVal {
  mk_built_string(error_stack.text(st, stack) |> option.unwrap(""))
}

fn set_stack(st: Agent, h: Handle, stack: ErrorStack) -> Agent {
  case rt_store.cell_get(st, h) {
    SObject(kind: ErrorObj(..), ..) as cell ->
      rt_store.cell_set(st, h, SObject(..cell, kind: ErrorObj(stack:)))
    _ -> st
  }
}

// what the embedder's hook makes of a stack, or plain text if there's no hook
fn written(
  st: Agent,
  realm: Int,
  h: Handle,
  stack: ErrorStack,
) -> #(JsVal, Agent) {
  case stack, st.store.meta.stack_hook {
    Stack(frames:, ..), Some(HostFnEntry(call:)) -> {
      let #(places, st) =
        error_stack.places(st, frames)
        |> common.alloc_array(st, _, st.realm.array.prototype)
      let global = mk_object(rt_call.realm_by_id(st, realm).global_object)
      let args = [global, mk_object(h), mk_object(places)]
      case call(st, args, mk_undefined(), mk_undefined()) {
        #(Ok(value), st) -> #(value, st)
        #(Error(thrown), st) -> rt_store.throw(st, thrown)
      }
    }
    _, _ -> #(plain_text(st, stack), st)
  }
}

// throws in the setter's realm, property ops in the caller's
fn stack_setter(
  st: Agent,
  realm: Int,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let proto = rt_call.realm_by_id(st, realm).error.prototype
  let stack = helpers.first_arg_or_undefined(args)
  case classify(this), classify(stack) {
    KNull, _ | KUndef, _ ->
      throw_type_error_in(
        st,
        realm,
        "set Error.prototype.stack called on non-object",
      )
    KHandle(h), value ->
      case value, st.store.meta.stack_hook {
        // v8 takes any value
        KStr(_), _ | _, Some(_) ->
          set_stack_ignoring_prototype(st, realm, proto, h, stack)
        _, None ->
          throw_type_error_in(
            st,
            realm,
            "Error.prototype.stack value must be a string",
          )
      }
    _, _ ->
      throw_type_error_in(
        st,
        realm,
        "set Error.prototype.stack called on non-object",
      )
  }
}

fn throw_type_error_in(st: Agent, realm: Int, message: String) -> #(a, Agent) {
  use st <- rt_realm.with_realm(st, realm)
  rt_val.throw_type_error(st, message)
}

fn set_stack_ignoring_prototype(
  st: Agent,
  realm: Int,
  proto: Handle,
  h: Handle,
  stack: JsVal,
) -> #(JsVal, Agent) {
  case h == proto {
    True ->
      throw_type_error_in(
        st,
        realm,
        "Cannot assign to read only property 'stack' of Error.prototype",
      )
    False -> {
      let #(own, st) = rt_obj.get_own_property(st, h, StringKey(names.stack))
      let #(ok, st) = case option.is_some(own) {
        True -> rt_obj.set_prop(st, mk_object(h), StringKey(names.stack), stack)
        False ->
          rt_obj.define_own_prop(
            st,
            h,
            StringKey(names.stack),
            ParsedDesc(
              value: Some(stack),
              get: None,
              set: None,
              writable: Some(True),
              // v8's own stack property isn't enumerable
              enumerable: Some(option.is_none(st.store.meta.stack_hook)),
              configurable: Some(True),
            ),
          )
      }
      case ok {
        True -> #(mk_undefined(), st)
        False ->
          throw_type_error_in(
            st,
            realm,
            "Cannot assign to read only property 'stack'",
          )
      }
    }
  }
}

// §20.5.3.4
fn error_to_string(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KNull | KUndef ->
      rt_val.throw_type_error(
        st,
        "Error.prototype.toString called on non-object",
      )
    KHandle(_) -> {
      let #(name_val, st) = rt_obj.get_prop(st, this, StringKey(names.name))
      let #(name, st) = case classify(name_val) {
        KUndef -> #("Error", st)
        _ -> rt_val.to_string(st, name_val)
      }
      let #(msg_val, st) = rt_obj.get_prop(st, this, StringKey(names.message))
      let #(msg, st) = case classify(msg_val) {
        KUndef -> #("", st)
        _ -> rt_val.to_string(st, msg_val)
      }
      let result = case name, msg {
        "", _ -> msg
        _, "" -> name
        _, _ -> name <> ": " <> msg
      }
      #(mk_built_string(result), st)
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "Error.prototype.toString called on non-object",
      )
  }
}
