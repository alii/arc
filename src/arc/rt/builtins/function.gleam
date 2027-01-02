import arc/bytecode/names
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/call as rt_call
import arc/rt/function_text
import arc/rt/integrity
import arc/rt/obj as rt_obj
import arc/rt/ops as rt_ops
import arc/rt/prop_map
import arc/rt/realm as rt_realm
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type FunctionNative, type Handle, type JsVal,
  BoundFn, BytecodeFn, CompiledFn, DataProperty, DynamicFunction, FunctionApply,
  FunctionBind, FunctionCall, FunctionConstructor, FunctionHasInstance,
  FunctionN, FunctionPrototypeCall, FunctionToString, KHandle, KNull, KStr,
  KUndef, NativeFn, NoElements, ProxyObj, SObject, ThrowTypeErrorFn, classify,
  mk_bool, mk_int, mk_object, mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/list
import gleam/option.{None, Some}
import gleam/string

pub fn init(
  st: Agent,
  object_proto: Handle,
  realm: Handle,
) -> #(#(BuiltinPair, Handle), Agent) {
  let #(func_proto, st) =
    common.alloc_proto(st, Some(object_proto), prop_map.new())
  let #(proto_methods, st) =
    common.alloc_methods(st, func_proto, [
      #("call", FunctionN(FunctionCall), 1),
      #("apply", FunctionN(FunctionApply), 2),
      #("bind", FunctionN(FunctionBind), 1),
      #("toString", FunctionN(FunctionToString), 0),
    ])
  // §10.2.4.1 %ThrowTypeError% is frozen
  let #(len_p, st) = rt_store.frozen_property(st, mk_int(0))
  let #(name_p, st) = rt_store.frozen_property(st, mk_string(""))
  let #(thrower_h, st) =
    rt_store.cell_new(
      st,
      SObject(
        kind: NativeFn(
          token: FunctionN(ThrowTypeErrorFn),
          name: "",
          length: 0,
          constructible: False,
          birth: types.BirthSettled,
        ),
        proto: Some(func_proto),
        props: common.named_props([#("length", len_p), #("name", name_p)]),
        elements: NoElements,
        extensible: integrity.False,
      ),
    )
  // §10.2.4 caller and arguments share the one thrower
  let #(restricted, st) =
    common.accessor_property(
      st,
      get: mk_object(thrower_h),
      set: Some(mk_object(thrower_h)),
    )
  let #(restricted2, st) = common.restamp(st, restricted)
  let restricted_props = [
    #("caller", restricted),
    #("arguments", restricted2),
  ]
  let #(has_instance_h, st) =
    common.alloc_rooted_native_fn(
      st,
      func_proto,
      FunctionN(FunctionHasInstance),
      "[Symbol.hasInstance]",
      1,
    )
  let #(has_instance_prop, st) =
    rt_store.frozen_property(st, mk_object(has_instance_h))
  let st =
    common.add_symbol_property(
      st,
      func_proto,
      names.symbol_has_instance,
      has_instance_prop,
    )
  let #(proto_len, st) = common.fn_length_property(st, 0)
  let #(proto_name, st) = common.fn_name_property(st, "")
  let #(bt, st) =
    common.init_type_on(
      st,
      func_proto,
      func_proto,
      list.flatten([
        proto_methods,
        restricted_props,
        [#("length", proto_len), #("name", proto_name)],
      ]),
      fn(_) { FunctionN(FunctionConstructor(realm:)) },
      "Function",
      1,
      [],
      constructible: True,
    )
  // function.prototype is itself callable and returns undefined
  let st =
    rt_store.cell_update(st, func_proto, fn(cell) {
      case cell {
        SObject(..) as cell ->
          SObject(
            ..cell,
            kind: NativeFn(
              token: FunctionN(FunctionPrototypeCall),
              name: "",
              length: 0,
              constructible: False,
              birth: types.BirthSettled,
            ),
          )
        other -> other
      }
    })
  #(#(bt, thrower_h), st)
}

pub fn dispatch(
  st: Agent,
  native: FunctionNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    FunctionCall -> {
      let #(this_arg, call_args) = case args {
        [t, ..rest] -> #(t, rest)
        [] -> #(mk_undefined(), [])
      }
      rt_call.call(st, this, this_arg, call_args)
    }
    FunctionApply -> {
      let #(this_arg, arg_array) = helpers.two_args_or_undefined(args)
      let #(call_args, st) = case classify(arg_array) {
        KUndef | KNull -> #([], st)
        _ -> rt_abstract_ops.create_list_from_array_like(st, arg_array)
      }
      rt_call.call(st, this, this_arg, call_args)
    }
    FunctionBind -> {
      let #(this_arg, bound_args) = case args {
        [t, ..rest] -> #(t, rest)
        [] -> #(mk_undefined(), [])
      }
      case rt_val.is_callable(st, this), classify(this) {
        True, KHandle(target_h) -> {
          let #(h, st) = rt_call.bound_new(st, target_h, this_arg, bound_args)
          #(mk_object(h), st)
        }
        _, _ -> rt_val.throw_type_error(st, "Bind must be called on a function")
      }
    }
    FunctionToString -> function_to_string(st, this)
    FunctionHasInstance -> {
      let v = helpers.first_arg_or_undefined(args)
      case classify(this) {
        KHandle(h) ->
          case rt_val.is_callable(st, this) {
            True -> {
              let #(b, st) = rt_ops.ordinary_has_instance(st, h, v)
              #(mk_bool(b), st)
            }
            False -> #(mk_bool(False), st)
          }
        _ -> #(mk_bool(False), st)
      }
    }
    ThrowTypeErrorFn -> restricted_function_property(st, this)
    FunctionPrototypeCall -> #(mk_undefined(), st)
    FunctionConstructor(realm:) ->
      create_dynamic_function(st, realm, args, DynamicNormal, mk_undefined())
  }
}

pub fn dispatch_construct(
  st: Agent,
  native: FunctionNative,
  args: List(JsVal),
  new_target: JsVal,
) -> #(JsVal, Agent) {
  case native {
    FunctionConstructor(realm:) ->
      create_dynamic_function(st, realm, args, DynamicNormal, new_target)
    FunctionCall
    | FunctionApply
    | FunctionBind
    | FunctionToString
    | FunctionHasInstance
    | ThrowTypeErrorFn
    | FunctionPrototypeCall -> rt_val.throw_type_error(st, "not a constructor")
  }
}

pub type DynamicFunctionKind {
  DynamicNormal
  DynamicGenerator
  DynamicAsync
  DynamicAsyncGenerator
}

// §20.2.1.1.1. there's no self name, and a newline before ) guards against line comments
pub fn create_dynamic_function(
  st: Agent,
  realm: Handle,
  args: List(JsVal),
  kind: DynamicFunctionKind,
  new_target: JsVal,
) -> #(JsVal, Agent) {
  use st <- rt_realm.with_realm(st, realm)
  let #(strs, st) =
    list.fold(args, #([], st), fn(acc, arg) {
      let #(done, st) = acc
      let #(s, st) = rt_val.to_string(st, arg)
      #([s, ..done], st)
    })
  let #(params, body) = case strs {
    [] -> #([], "")
    [b, ..params_rev] -> #(list.reverse(params_rev), b)
  }
  let keyword = case kind {
    DynamicNormal -> "function"
    DynamicGenerator -> "function*"
    DynamicAsync -> "async function"
    DynamicAsyncGenerator -> "async function*"
  }
  let written = fn(name) {
    "("
    <> keyword
    <> name
    <> "("
    <> string.join(params, ",")
    <> "\n) {\n"
    <> body
    <> "\n})"
  }
  // the code in it can't name the function, but its text has the name
  let shown = written(" anonymous")
  let source = written("          ")
  let #(f, st) = st.store.ops.eval_hook(st, source, DynamicFunction(shown:))
  case classify(f) {
    KHandle(h) -> {
      let #(_, st) =
        rt_obj.define_own_data(
          st,
          h,
          names.name,
          mk_string("anonymous"),
          writable: False,
          enumerable: False,
          configurable: True,
        )
      #(f, apply_new_target_prototype(st, h, kind, new_target))
    }
    _ -> #(f, st)
  }
}

fn apply_new_target_prototype(
  st: Agent,
  h: Handle,
  kind: DynamicFunctionKind,
  new_target: JsVal,
) -> Agent {
  case classify(new_target) {
    KHandle(_) -> {
      let #(proto, st) =
        rt_call.get_prototype_from_constructor(st, new_target, fn(realm) {
          case kind {
            DynamicNormal -> realm.function.prototype
            DynamicGenerator -> realm.generator_fn.prototype
            DynamicAsync -> realm.async_fn.prototype
            DynamicAsyncGenerator ->
              rt_call.async_generator_fn_prototype(st, realm)
          }
        })
      let #(_res, st) = rt_obj.set_prototype_of(st, h, Some(proto))
      st
    }
    _ -> st
  }
}

fn function_to_string(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: BytecodeFn(template:, env:, unit:, ..), ..) ->
          case function_text.find(st, template, env, unit.id) {
            Some(text) -> #(mk_string(text), st)
            None -> #(mk_string(native_text(st, h)), st)
          }
        SObject(kind: CompiledFn(..), ..) | SObject(kind: NativeFn(..), ..) -> #(
          mk_string(native_text(st, h)),
          st,
        )
        SObject(kind: BoundFn(..), ..) -> #(
          mk_string("function () { [native code] }"),
          st,
        )
        SObject(kind: ProxyObj(target:, ..), ..) ->
          case rt_val.is_callable(st, mk_object(target)) {
            True -> #(mk_string("function () { [native code] }"), st)
            False -> to_string_type_error(st)
          }
        _ -> to_string_type_error(st)
      }
    _ -> to_string_type_error(st)
  }
}

fn native_text(st: Agent, h: Handle) -> String {
  let name = case rt_obj.ordinary_own_property(st, h, names.name) {
    Some(DataProperty(value: v, ..)) ->
      case classify(v) {
        KStr(n) -> n
        _ -> ""
      }
    _ -> ""
  }
  "function " <> name <> "() { [native code] }"
}

fn to_string_type_error(st: Agent) -> a {
  rt_val.throw_type_error(
    st,
    "Function.prototype.toString requires that 'this' be a Function",
  )
}

// sloppy plain functions get undefined, matching legacy v8 and jsc behaviour
fn restricted_function_property(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let is_legacy = case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: CompiledFn(flags:, ..), ..) ->
          flags.is_constructor && !flags.is_strict
        SObject(kind: BytecodeFn(template:, ..), ..) ->
          template.is_constructor && !template.is_strict
        _ -> False
      }
    _ -> False
  }
  case is_legacy {
    True -> #(mk_undefined(), st)
    False ->
      rt_val.throw_type_error(
        st,
        "'caller', 'callee', and 'arguments' properties may not be "
          <> "accessed on strict mode functions or the arguments objects "
          <> "for calls to them",
      )
  }
}
