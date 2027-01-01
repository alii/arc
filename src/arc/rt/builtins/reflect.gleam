import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/realm_ops
import arc/rt/call as rt_call
import arc/rt/obj as rt_obj
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type ReflectNative, KHandle, KNull,
  ReflectApply, ReflectConstruct, ReflectDefineProperty, ReflectDeleteProperty,
  ReflectGet, ReflectGetOwnPropertyDescriptor, ReflectGetPrototypeOf, ReflectHas,
  ReflectIsExtensible, ReflectN, ReflectOwnKeys, ReflectPreventExtensions,
  ReflectSet, ReflectSetPrototypeOf, classify, mk_bool, mk_null, mk_object,
  mk_undefined,
}
import arc/rt/val as rt_val
import gleam/list
import gleam/option.{None, Some}
import gleam/result

pub fn init(
  st: Agent,
  object_proto: Handle,
  function_proto: Handle,
) -> #(Handle, Agent) {
  let #(methods, st) =
    common.alloc_methods(st, function_proto, [
      #("apply", ReflectN(ReflectApply), 3),
      #("construct", ReflectN(ReflectConstruct), 2),
      #("defineProperty", ReflectN(ReflectDefineProperty), 3),
      #("deleteProperty", ReflectN(ReflectDeleteProperty), 2),
      #("get", ReflectN(ReflectGet), 2),
      #(
        "getOwnPropertyDescriptor",
        ReflectN(ReflectGetOwnPropertyDescriptor),
        2,
      ),
      #("getPrototypeOf", ReflectN(ReflectGetPrototypeOf), 1),
      #("has", ReflectN(ReflectHas), 2),
      #("isExtensible", ReflectN(ReflectIsExtensible), 1),
      #("ownKeys", ReflectN(ReflectOwnKeys), 1),
      #("preventExtensions", ReflectN(ReflectPreventExtensions), 1),
      #("set", ReflectN(ReflectSet), 3),
      #("setPrototypeOf", ReflectN(ReflectSetPrototypeOf), 2),
    ])

  common.init_namespace(st, object_proto, "Reflect", methods)
}

pub fn dispatch(
  st: Agent,
  native: ReflectNative,
  _this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    ReflectApply -> reflect_apply(st, args)
    ReflectConstruct -> reflect_construct(st, args)
    ReflectDefineProperty -> reflect_define_property(st, args)
    ReflectDeleteProperty -> reflect_delete_property(st, args)
    ReflectGet -> reflect_get(st, args)
    ReflectGetOwnPropertyDescriptor ->
      reflect_get_own_property_descriptor(st, args)
    ReflectGetPrototypeOf -> reflect_get_prototype_of(st, args)
    ReflectHas -> reflect_has(st, args)
    ReflectIsExtensible -> reflect_is_extensible(st, args)
    ReflectOwnKeys -> reflect_own_keys(st, args)
    ReflectPreventExtensions -> reflect_prevent_extensions(st, args)
    ReflectSet -> reflect_set(st, args)
    ReflectSetPrototypeOf -> reflect_set_prototype_of(st, args)
  }
}

fn require_object_target(
  st: Agent,
  args: List(JsVal),
  method: String,
  cont: fn(Handle, List(JsVal), Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  case args {
    [first, ..rest] ->
      case classify(first) {
        KHandle(h) -> cont(h, rest, st)
        _ ->
          rt_val.throw_type_error(
            st,
            "Reflect." <> method <> " called on non-object",
          )
      }
    [] ->
      rt_val.throw_type_error(
        st,
        "Reflect." <> method <> " called on non-object",
      )
  }
}

fn reflect_apply(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(target, this_arg, args_list) = helpers.three_args_or_undefined(args)
  case rt_val.is_callable(st, target) {
    False ->
      rt_val.throw_type_error(st, "Reflect.apply: target is not a function")
    True -> {
      let #(call_args, st) =
        rt_abstract_ops.create_list_from_array_like(st, args_list)
      rt_call.call(st, target, this_arg, call_args)
    }
  }
}

fn reflect_construct(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(target, args_list, new_target) = case args {
    [t, a, nt, ..] -> #(t, a, nt)
    [t, a] -> #(t, a, t)
    [t] -> #(t, mk_undefined(), t)
    [] -> #(mk_undefined(), mk_undefined(), mk_undefined())
  }
  case rt_call.is_constructor(st, target) {
    False ->
      rt_val.throw_type_error(
        st,
        "Reflect.construct: target is not a constructor",
      )
    True ->
      case rt_call.is_constructor(st, new_target) {
        False ->
          rt_val.throw_type_error(
            st,
            "Reflect.construct: newTarget is not a constructor",
          )
        True -> {
          let #(ctor_args, st) =
            rt_abstract_ops.create_list_from_array_like(st, args_list)
          let #(h, st) = rt_call.construct(st, target, ctor_args, new_target)
          #(mk_object(h), st)
        }
      }
  }
}

fn reflect_define_property(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, rest, st <- require_object_target(st, args, "defineProperty")
  let #(key_val, desc_val) = helpers.two_args_or_undefined(rest)
  let #(pk, st) = rt_val.to_property_key(st, key_val)
  let #(desc, st) = rt_obj.to_property_descriptor(st, desc_val)
  let #(ok, st) = rt_obj.define_own_prop(st, h, pk, desc)
  #(mk_bool(ok), st)
}

fn reflect_delete_property(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, rest, st <- require_object_target(st, args, "deleteProperty")
  let key_val = helpers.first_arg_or_undefined(rest)
  let #(pk, st) = rt_val.to_property_key(st, key_val)
  let #(ok, st) = rt_obj.delete_prop(st, h, pk)
  #(mk_bool(ok), st)
}

fn reflect_get(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, rest, st <- require_object_target(st, args, "get")
  let #(key_val, receiver) = case rest {
    [k, r, ..] -> #(k, r)
    [k] -> #(k, mk_object(h))
    [] -> #(mk_undefined(), mk_object(h))
  }
  let #(pk, st) = rt_val.to_property_key(st, key_val)
  rt_obj.get_prop_with_receiver(st, h, pk, receiver)
}

fn reflect_get_own_property_descriptor(
  st: Agent,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  use h, rest, st <- require_object_target(st, args, "getOwnPropertyDescriptor")
  let key_val = helpers.first_arg_or_undefined(rest)
  let #(pk, st) = rt_val.to_property_key(st, key_val)
  let #(desc, st) = rt_obj.describe_own_property(st, h, pk)
  case desc {
    Some(prop) -> {
      let #(dh, st) =
        rt_obj.from_property_descriptor(st, rt_obj.parsed_of_property(prop))
      #(mk_object(dh), st)
    }
    None -> #(mk_undefined(), st)
  }
}

fn reflect_get_prototype_of(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, _rest, st <- require_object_target(st, args, "getPrototypeOf")
  let #(proto, st) = rt_obj.get_prototype_of(st, h)
  case proto {
    Some(p) -> #(mk_object(p), st)
    None -> #(mk_null(), st)
  }
}

fn reflect_has(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, rest, st <- require_object_target(st, args, "has")
  let key_val = helpers.first_arg_or_undefined(rest)
  let #(pk, st) = rt_val.to_property_key(st, key_val)
  let #(found, st) = rt_obj.has_prop(st, mk_object(h), pk)
  #(mk_bool(found), st)
}

fn reflect_is_extensible(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, _rest, st <- require_object_target(st, args, "isExtensible")
  let #(extensible, st) = rt_obj.is_extensible(st, h)
  #(mk_bool(extensible), st)
}

fn reflect_own_keys(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, _rest, st <- require_object_target(st, args, "ownKeys")
  let #(keys, st) = rt_obj.own_keys(st, h)
  let #(arr, st) =
    realm_ops.alloc_array(st, list.map(keys, rt_obj.object_key_value))
  #(mk_object(arr), st)
}

fn reflect_prevent_extensions(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, _rest, st <- require_object_target(st, args, "preventExtensions")
  let #(ok, st) = rt_obj.prevent_extensions(st, h)
  #(mk_bool(ok), st)
}

fn reflect_set(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, rest, st <- require_object_target(st, args, "set")
  let #(key_val, val, receiver) = case rest {
    [k, v, r, ..] -> #(k, v, r)
    [k, v] -> #(k, v, mk_object(h))
    [k] -> #(k, mk_undefined(), mk_object(h))
    [] -> #(mk_undefined(), mk_undefined(), mk_object(h))
  }
  let #(pk, st) = rt_val.to_property_key(st, key_val)
  let #(ok, st) = rt_obj.set_prop_with_receiver(st, h, pk, val, receiver)
  #(mk_bool(ok), st)
}

fn reflect_set_prototype_of(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  use h, rest, st <- require_object_target(st, args, "setPrototypeOf")
  let proto_val = helpers.first_arg_or_undefined(rest)
  let new_proto = case classify(proto_val) {
    KHandle(p) -> Ok(Some(p))
    KNull -> Ok(None)
    _ -> Error(Nil)
  }
  case new_proto {
    Error(Nil) ->
      rt_val.throw_type_error(
        st,
        "Object prototype may only be an Object or null",
      )
    Ok(new_proto) -> {
      let #(res, st) = rt_obj.set_prototype_of(st, h, new_proto)
      #(mk_bool(result.is_ok(res)), st)
    }
  }
}
