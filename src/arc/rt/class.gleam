import arc/bytecode/key.{type PropertyKey, private, private_display_name}
import arc/bytecode/names
import arc/rt/call as rt_call
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type MethodInstallKind, type ObjectKey,
  type Property, AccessorProperty, BytecodeFn, CompiledFn, DataProperty,
  InstallGetter, InstallMethod, InstallSetter, KHandle, KNull, KTdz, SObject,
  StringKey, SymbolKey, classify, mk_object,
}
import arc/rt/val as rt_val
import gleam/option.{type Option, None, Some}

// a private name's run-time value is its property key, which no script can
// get hold of: it only sits in the variable the class body reads it from
@external(erlang, "arc_rt_val_ffi", "private_name_key")
fn private_name_key(v: JsVal) -> PropertyKey

@external(erlang, "gleam_stdlib", "identity")
fn private_name_value(key: PropertyKey) -> JsVal

fn object_key_display(k: ObjectKey) -> String {
  case k {
    StringKey(pk) -> key.display_text(pk)
    SymbolKey(sym) -> types.symbol_descriptive_string(sym)
  }
}

// §15.7.14 mint a fresh private name
pub fn new_private_name(st: Agent, source: String) -> #(JsVal, Agent) {
  let #(uid, st) = rt_store.next_private_id(st)
  #(private_name_value(private(key.private_text(source, uid))), st)
}

// §15.4.4 makemethod, no-op on native/bound
pub fn make_method(st: Agent, fn_h: Handle, home: Handle) -> Agent {
  rt_store.cell_update(st, fn_h, fn(cell) {
    case cell {
      SObject(kind: CompiledFn(..) as k, ..) ->
        SObject(..cell, kind: CompiledFn(..k, home_object: Some(home)))
      SObject(kind: BytecodeFn(..) as k, ..) ->
        SObject(..cell, kind: BytecodeFn(..k, home_object: Some(home)))
      _ -> cell
    }
  })
}

pub fn set_fields_init(st: Agent, ctor: Handle, init_h: Handle) -> Agent {
  rt_store.cell_update(st, ctor, fn(cell) {
    case cell {
      SObject(kind: CompiledFn(..) as k, ..) ->
        SObject(..cell, kind: CompiledFn(..k, fields_init: Some(init_h)))
      SObject(kind: BytecodeFn(..) as k, ..) ->
        SObject(..cell, kind: BytecodeFn(..k, fields_init: Some(init_h)))
      _ -> cell
    }
  })
}

// super: tdz = no extends, null = extends null, handle = extends h
fn class_heritage(st: Agent, super: JsVal) -> #(Option(Handle), Handle, Agent) {
  let realm = st.realm
  case classify(super) {
    KTdz -> #(Some(realm.object.prototype), realm.function.prototype, st)
    KNull -> #(None, realm.function.prototype, st)
    KHandle(parent_h) ->
      case rt_call.is_constructor(st, super) {
        False ->
          rt_val.throw_type_error(
            st,
            "Class extends value is not a constructor or null",
          )
        True -> {
          let #(pp, st) = rt_obj.get_prop(st, super, StringKey(names.prototype))
          case classify(pp) {
            KHandle(pph) -> #(Some(pph), parent_h, st)
            KNull -> #(None, parent_h, st)
            _ ->
              rt_val.throw_type_error(
                st,
                "Class extends value does not have valid prototype property",
              )
          }
        }
      }
    _ ->
      rt_val.throw_type_error(
        st,
        "Class extends value is not a constructor or null",
      )
  }
}

// §15.7.14 steps 8-18
pub fn setup(st: Agent, ctor: Handle, super: JsVal) -> #(Handle, Agent) {
  let #(proto_parent, ctor_parent, st) = class_heritage(st, super)
  let #(proto, st) = rt_obj.new_object(st, proto_parent)
  let st =
    rt_store.cell_update(st, ctor, fn(cell) {
      case cell {
        SObject(kind: CompiledFn(..) as k, ..) ->
          SObject(
            ..cell,
            kind: CompiledFn(..k, home_object: Some(proto)),
            proto: Some(ctor_parent),
          )
        SObject(kind: BytecodeFn(..) as k, ..) ->
          SObject(
            ..cell,
            kind: BytecodeFn(..k, home_object: Some(proto)),
            proto: Some(ctor_parent),
          )
        _ -> cell
      }
    })
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      ctor,
      StringKey(names.prototype),
      mk_object(proto),
      writable: False,
      enumerable: False,
      configurable: False,
    )
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      proto,
      StringKey(names.constructor),
      mk_object(ctor),
      writable: True,
      enumerable: False,
      configurable: True,
    )
  #(proto, st)
}

// §14.3.9; enumerable for object literals, not classes
pub fn define_method(
  st: Agent,
  target: Handle,
  key: ObjectKey,
  fn_h: Handle,
  kind: MethodInstallKind,
  enumerable enumerable: Bool,
) -> Agent {
  let _ = case rt_obj.ordinary_own_property(st, target, key) {
    Some(prop) ->
      case types.prop_configurable(prop) {
        False ->
          rt_val.throw_type_error(
            st,
            "Cannot redefine property: " <> object_key_display(key),
          )
        True -> Nil
      }
    None -> Nil
  }
  let st = make_method(st, fn_h, target)
  // only rename when compiled anonymous (computed key)
  let prefix = case kind {
    InstallGetter -> "get "
    InstallSetter -> "set "
    InstallMethod -> ""
  }
  let st = rt_obj.name_if_anonymous(st, fn_h, prefix <> key_fn_name(key))
  let fn_v = mk_object(fn_h)
  case kind {
    InstallMethod -> {
      let #(_, st) =
        rt_obj.define_own_data(
          st,
          target,
          key,
          fn_v,
          writable: True,
          enumerable:,
          configurable: True,
        )
      st
    }
    InstallGetter -> {
      let #(_, st) =
        rt_obj.define_own_accessor(
          st,
          target,
          key,
          Some(fn_v),
          None,
          enumerable,
        )
      st
    }
    InstallSetter -> {
      let #(_, st) =
        rt_obj.define_own_accessor(
          st,
          target,
          key,
          None,
          Some(fn_v),
          enumerable,
        )
      st
    }
  }
}

// symbol key names the fn "[description]"
fn key_fn_name(key: ObjectKey) -> String {
  case key {
    StringKey(pk) -> key.display_text(pk)
    SymbolKey(sym) ->
      case types.symbol_description(sym) {
        Some(d) -> "[" <> d <> "]"
        None -> ""
      }
  }
}

// §7.3.28 privatefieldadd, bypasses defineownproperty
pub fn private_field_add(
  st: Agent,
  obj: Handle,
  priv_key: JsVal,
  v: JsVal,
) -> Agent {
  let key = private_name_key(priv_key)
  let st = check_private_add(st, obj, key)
  write_private_data(st, obj, key, v, writable: True)
}

// §7.3.29; home_object already set at class definition
pub fn private_method_add(
  st: Agent,
  obj: Handle,
  priv_key: JsVal,
  fn_v: JsVal,
  kind: MethodInstallKind,
) -> Agent {
  let text = key.to_text(private_name_key(priv_key))
  let key = private_name_key(priv_key)
  case kind {
    // non-writable so private set rejects methods
    InstallMethod -> {
      let st = check_private_add(st, obj, key)
      write_private_data(st, obj, key, fn_v, writable: False)
    }
    // same accessor half twice is a typeerror
    InstallGetter | InstallSetter -> {
      let is_getter = kind == InstallGetter
      let existing = rt_obj.ordinary_own_property(st, obj, StringKey(key))
      let st = case existing {
        None -> check_private_add(st, obj, key)
        Some(AccessorProperty(get:, set:, ..)) ->
          case
            is_getter
            && option.is_some(get)
            || !is_getter
            && option.is_some(set)
          {
            True -> throw_private_double_init(st, text, "private accessor ")
            False -> st
          }
        Some(DataProperty(..)) ->
          throw_private_double_init(st, text, "private accessor ")
      }
      merge_private_accessor(st, obj, key, existing, fn_v, is_getter)
    }
  }
}

fn check_private_add(st: Agent, obj: Handle, pk: PropertyKey) -> Agent {
  let text = key.to_text(pk)
  case rt_obj.ordinary_own_property(st, obj, StringKey(pk)) {
    Some(_) -> throw_private_double_init(st, text, "")
    None ->
      case rt_obj.ordinary_is_extensible(st, obj) {
        False ->
          rt_val.throw_type_error(
            st,
            "Cannot define private member "
              <> private_display_name(text)
              <> " on a non-extensible object",
          )
        True -> st
      }
  }
}

fn throw_private_double_init(st: Agent, text: String, kind: String) -> a {
  rt_val.throw_type_error(
    st,
    "Cannot initialize "
      <> kind
      <> private_display_name(text)
      <> " twice on the same object",
  )
}

fn write_private_data(
  st: Agent,
  obj: Handle,
  key: PropertyKey,
  v: JsVal,
  writable writable: Bool,
) -> Agent {
  let #(seq, st) = rt_store.next_prop_seq(st)
  rt_store.cell_update(st, obj, fn(cell) {
    let assert SObject(props:, ..) as cell = rt_obj.as_sobject(cell)
      as "private_method_add target is not an SObject"
    SObject(
      ..cell,
      props: prop_map.insert(
        props,
        key,
        DataProperty(
          value: v,
          writable:,
          enumerable: False,
          configurable: True,
          seq:,
        ),
      ),
    )
  })
}

fn merge_private_accessor(
  st: Agent,
  obj: Handle,
  key: PropertyKey,
  existing: Option(Property),
  fn_v: JsVal,
  is_getter is_getter: Bool,
) -> Agent {
  let #(seq, st) = case existing {
    Some(old) -> #(types.prop_seq(old), st)
    None -> rt_store.next_prop_seq(st)
  }
  let #(get, set) = case existing {
    Some(AccessorProperty(get:, set:, ..)) -> #(get, set)
    _ -> #(None, None)
  }
  let #(get, set) = case is_getter {
    True -> #(Some(fn_v), set)
    False -> #(get, Some(fn_v))
  }
  rt_store.cell_update(st, obj, fn(cell) {
    let assert SObject(props:, ..) as cell = rt_obj.as_sobject(cell)
      as "private_method_add target is not an SObject"
    SObject(
      ..cell,
      props: prop_map.insert(
        props,
        key,
        AccessorProperty(
          get:,
          set:,
          enumerable: False,
          configurable: True,
          seq:,
        ),
      ),
    )
  })
}

// §7.3.30 privateget, getter may re-enter js
pub fn private_get(st: Agent, obj: JsVal, priv_key: JsVal) -> #(JsVal, Agent) {
  let text = key.to_text(private_name_key(priv_key))
  let key = private_name_key(priv_key)
  case classify(obj) {
    KHandle(h) ->
      case rt_obj.ordinary_own_property(st, h, StringKey(key)) {
        Some(DataProperty(value:, ..)) -> #(value, st)
        Some(AccessorProperty(get: Some(getter), ..)) ->
          st.store.ops.call(st, getter, obj, [])
        Some(AccessorProperty(get: None, ..)) ->
          rt_val.throw_type_error(
            st,
            "'"
              <> private_display_name(text)
              <> "' was defined without a getter",
          )
        None ->
          rt_val.throw_type_error(
            st,
            "Cannot read private member "
              <> private_display_name(text)
              <> " from an object whose class did not declare it",
          )
      }
    _ ->
      rt_val.throw_type_error(
        st,
        "Cannot read private member "
          <> private_display_name(text)
          <> " from an object whose class did not declare it",
      )
  }
}

// §7.3.31 privateset
pub fn private_set(
  st: Agent,
  obj: JsVal,
  priv_key: JsVal,
  v: JsVal,
) -> #(JsVal, Agent) {
  let text = key.to_text(private_name_key(priv_key))
  let key = private_name_key(priv_key)
  case classify(obj) {
    KHandle(h) ->
      case rt_obj.ordinary_own_property(st, h, StringKey(key)) {
        Some(DataProperty(writable: True, ..)) -> {
          let st =
            rt_store.cell_update(st, h, fn(cell) {
              let assert SObject(props:, ..) = cell
              case prop_map.get(props, key) {
                Ok(DataProperty(seq:, writable:, enumerable:, configurable:, ..)) ->
                  SObject(
                    ..cell,
                    props: prop_map.insert(
                      props,
                      key,
                      DataProperty(
                        value: v,
                        writable:,
                        enumerable:,
                        configurable:,
                        seq:,
                      ),
                    ),
                  )
                _ -> cell
              }
            })
          #(v, st)
        }
        Some(AccessorProperty(set: Some(setter), ..)) -> {
          let #(_, st) = st.store.ops.call(st, setter, obj, [v])
          #(v, st)
        }
        Some(DataProperty(writable: False, ..)) ->
          rt_val.throw_type_error(
            st,
            "Private method '"
              <> private_display_name(text)
              <> "' is not writable",
          )
        Some(AccessorProperty(set: None, ..)) ->
          rt_val.throw_type_error(
            st,
            "'"
              <> private_display_name(text)
              <> "' was defined without a setter",
          )
        None ->
          rt_val.throw_type_error(
            st,
            "Cannot write private member "
              <> private_display_name(text)
              <> " to an object whose class did not declare it",
          )
      }
    _ ->
      rt_val.throw_type_error(
        st,
        "Cannot write private member "
          <> private_display_name(text)
          <> " to an object whose class did not declare it",
      )
  }
}

// §13.10.1 #x in obj
pub fn private_in(st: Agent, obj: JsVal, priv_key: JsVal) -> Bool {
  let text = key.to_text(private_name_key(priv_key))
  let key = private_name_key(priv_key)
  case classify(obj) {
    KHandle(h) ->
      option.is_some(rt_obj.ordinary_own_property(st, h, StringKey(key)))
    _ ->
      rt_val.throw_type_error(
        st,
        "Cannot use 'in' operator to search for '"
          <> private_display_name(text)
          <> "' in "
          <> rt_obj.value_text(st, obj),
      )
  }
}

// super.key read on home.[[prototype]] with receiver as this
pub fn super_get(
  st: Agent,
  home: Handle,
  receiver: JsVal,
  key: ObjectKey,
) -> #(JsVal, Agent) {
  case rt_obj.get_prototype_of(st, home) {
    #(Some(base), st) -> rt_obj.get_prop_with_receiver(st, base, key, receiver)
    #(None, st) ->
      rt_val.throw_type_error(
        st,
        "Cannot read super property when prototype is null",
      )
  }
}

// failure throws only when strict
pub fn super_set(
  st: Agent,
  home: Handle,
  receiver: JsVal,
  key: ObjectKey,
  v: JsVal,
  strict strict: Bool,
) -> #(JsVal, Agent) {
  case rt_obj.get_prototype_of(st, home) {
    #(Some(base), st) -> {
      let #(ok, st) = rt_obj.set_prop_with_receiver(st, base, key, v, receiver)
      case ok || !strict {
        True -> #(v, st)
        False ->
          rt_val.throw_type_error(
            st,
            "Cannot assign to read-only super property",
          )
      }
    }
    #(None, st) ->
      rt_val.throw_type_error(
        st,
        "Cannot write super property when prototype is null",
      )
  }
}

// §13.3.7.1 supercall
pub fn super_call(
  st: Agent,
  active_func: Handle,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case rt_obj.get_prototype_of(st, active_func) {
    #(Some(parent), st) ->
      rt_call.construct(st, mk_object(parent), args, new_target)
    // null proto means setprototypeof(ctor, null): typeerror
    #(None, st) ->
      rt_val.throw_type_error(
        st,
        "Super constructor null of derived class is not a constructor",
      )
  }
}
