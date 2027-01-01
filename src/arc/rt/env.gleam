import arc/bytecode/key.{named}
import arc/rt/obj as rt_obj
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type ObjectKey, AccessorProperty,
  DataProperty, KHandle, KUndef, ProxyObj, SObject, StringKey, SymbolKey,
  classify, mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/option.{type Option, None, Some}

// §9.1.1.2.1 hasbinding, honours @@unscopables
pub fn with_has_binding(
  st: Agent,
  obj: Handle,
  name: String,
) -> #(Bool, Agent) {
  let recv = mk_object(obj)
  let #(found, st) = rt_obj.has_prop(st, recv, StringKey(named(name)))
  case found {
    False -> #(False, st)
    True -> {
      let #(unscopables, st) =
        rt_obj.get_prop(st, recv, SymbolKey(types.symbol_unscopables))
      case classify(unscopables) {
        KHandle(_) -> {
          let #(blocked, st) =
            rt_obj.get_prop(st, unscopables, StringKey(named(name)))
          #(!rt_val.to_boolean(blocked), st)
        }
        _ -> #(True, st)
      }
    }
  }
}

// §9.1.1.2.6, rechecks hasproperty after unscopables getter
pub fn with_get_binding_value(
  st: Agent,
  obj: Handle,
  name: String,
  strict strict: Bool,
) -> #(JsVal, Agent) {
  let recv = mk_object(obj)
  let key = StringKey(named(name))
  let #(still, st) = rt_obj.has_prop(st, recv, key)
  case still, strict {
    False, True -> rt_val.throw_reference_error(st, name <> " is not defined")
    False, False -> #(mk_undefined(), st)
    True, _ -> rt_obj.get_prop(st, recv, key)
  }
}

// §9.1.1.2.5, stores to the original object
pub fn with_set_mutable_binding(
  st: Agent,
  obj: Handle,
  name: String,
  value: JsVal,
  strict strict: Bool,
) -> Agent {
  let recv = mk_object(obj)
  let key = StringKey(named(name))
  let #(still, st) = rt_obj.has_prop(st, recv, key)
  let st = case still, strict {
    False, True -> rt_val.throw_reference_error(st, name <> " is not defined")
    _, _ -> st
  }
  let #(ok, st) = rt_obj.set_prop(st, recv, key, value)
  case ok, strict {
    False, True ->
      rt_val.throw_type_error(
        st,
        "Cannot assign to read only property '" <> name <> "' of object",
      )
    _, _ -> st
  }
}

// §9.1.1.2.7
pub fn with_delete_binding(
  st: Agent,
  obj: Handle,
  name: String,
) -> #(Bool, Agent) {
  rt_obj.delete_prop(st, obj, StringKey(named(name)))
}

/// a global whose object says it has no such property. If that is a proxy, a
/// value it gives all the same counts: the globals of a context of node:vm have
/// what its sandbox inherits, but `in` doesn't say so
pub fn unlisted_global(st: Agent, key: ObjectKey) -> #(Option(JsVal), Agent) {
  let global = st.realm.global_object
  case rt_store.cell_get(st, global) {
    SObject(kind: ProxyObj(..), ..) -> {
      let #(value, st) = rt_obj.get_prop(st, mk_object(global), key)
      case classify(value) {
        KUndef -> #(None, st)
        _ -> #(Some(value), st)
      }
    }
    _ -> #(None, st)
  }
}

// §9.1.1.4.17; deviation: non-extensible global skips the typeerror
pub fn create_global_var_binding(
  st: Agent,
  name: String,
  deletable deletable: Bool,
) -> Agent {
  let global = st.realm.global_object
  let key = StringKey(named(name))
  let #(own, st) = rt_obj.get_own_property(st, global, key)
  case own {
    Some(_) -> st
    None -> {
      let #(_, st) =
        rt_obj.define_own_data(
          st,
          global,
          key,
          mk_undefined(),
          writable: True,
          enumerable: True,
          configurable: deletable,
        )
      st
    }
  }
}

// §9.1.1.4.16 + §9.1.1.4.18 declaration half
pub fn create_global_fn_binding(
  st: Agent,
  name: String,
  deletable deletable: Bool,
) -> Agent {
  let global = st.realm.global_object
  let key = StringKey(named(name))
  let #(own, st) = rt_obj.get_own_property(st, global, key)
  let define = fn(st) {
    let #(_, st) =
      rt_obj.define_own_data(
        st,
        global,
        key,
        mk_undefined(),
        writable: True,
        enumerable: True,
        configurable: deletable,
      )
    st
  }
  case own {
    None -> {
      let #(extensible, st) = rt_obj.is_extensible(st, global)
      case extensible {
        True -> define(st)
        False -> not_definable(st, name)
      }
    }
    Some(DataProperty(configurable: True, ..))
    | Some(AccessorProperty(configurable: True, ..)) -> define(st)
    Some(DataProperty(writable: True, enumerable: True, ..)) -> st
    Some(DataProperty(..)) | Some(AccessorProperty(..)) ->
      not_definable(st, name)
  }
}

fn not_definable(st: Agent, name: String) -> a {
  rt_val.throw_type_error(st, "Cannot declare global function '" <> name <> "'")
}

// §9.1.1.4.7 object record half
pub fn delete_global_var(st: Agent, name: String) -> #(Bool, Agent) {
  rt_obj.delete_prop(st, st.realm.global_object, StringKey(named(name)))
}

// §19.2.1.3 sloppy direct eval var scope, never escapes to js
pub fn new_eval_env(st: Agent) -> #(Handle, Agent) {
  rt_obj.new_object(st, None)
}

pub fn eval_env_lookup(st: Agent, env: Handle, name: String) -> Option(JsVal) {
  case rt_obj.ordinary_own_property(st, env, StringKey(named(name))) {
    Some(DataProperty(value:, ..)) -> Some(value)
    _ -> None
  }
}

pub fn eval_env_has(st: Agent, env: Handle, name: String) -> Bool {
  option.is_some(rt_obj.ordinary_own_property(st, env, StringKey(named(name))))
}

pub fn eval_env_set(
  st: Agent,
  env: Handle,
  name: String,
  value: JsVal,
) -> Agent {
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      env,
      StringKey(named(name)),
      value,
      writable: True,
      enumerable: True,
      configurable: True,
    )
  st
}

pub fn eval_env_declare(st: Agent, env: Handle, name: String) -> Agent {
  case eval_env_has(st, env, name) {
    True -> st
    False -> eval_env_set(st, env, name, mk_undefined())
  }
}
