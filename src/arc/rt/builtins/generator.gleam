import arc/rt/async as rt_async
import arc/rt/builtins/common
import arc/rt/builtins/function as b_function
import arc/rt/builtins/helpers.{first_arg_or_undefined}
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type GeneratorNative, type Handle, type JsVal,
  AsyncFunctionCtor, AsyncGeneratorFunctionCtor, AsyncGeneratorNext,
  AsyncGeneratorReturn, AsyncGeneratorThrow, GeneratorFunctionCtor, GeneratorN,
  GeneratorNext, GeneratorReturn, GeneratorThrow, NativeFn, SObject, mk_object,
  mk_undefined, plain_object,
}
import arc/rt/val as rt_val
import gleam/option.{type Option, None, Some}

pub fn init(
  st: Agent,
  iterator_proto: Handle,
  fn_proto: Handle,
  fn_ctor: Handle,
  realm: Int,
) -> #(#(BuiltinPair, BuiltinPair), Agent) {
  let #(methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("next", GeneratorN(GeneratorNext), 1),
      #("return", GeneratorN(GeneratorReturn), 1),
      #("throw", GeneratorN(GeneratorThrow), 1),
    ])
  let #(gen_proto, st) =
    common.init_namespace(st, iterator_proto, "Generator", methods)
  let #(gen_fn, st) =
    init_function_intrinsic(
      st,
      "GeneratorFunction",
      GeneratorN(GeneratorFunctionCtor(realm:)),
      fn_proto,
      fn_ctor,
      Some(gen_proto),
    )
  #(
    #(
      types.builtin_pair(prototype: gen_proto, constructor: gen_fn.constructor),
      gen_fn,
    ),
    st,
  )
}

pub fn init_async(
  st: Agent,
  async_iterator_proto: Handle,
  fn_proto: Handle,
  fn_ctor: Handle,
  realm: Int,
) -> #(#(BuiltinPair, BuiltinPair), Agent) {
  let #(methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("next", GeneratorN(AsyncGeneratorNext), 1),
      #("return", GeneratorN(AsyncGeneratorReturn), 1),
      #("throw", GeneratorN(AsyncGeneratorThrow), 1),
    ])
  let #(agen_proto, st) =
    common.init_namespace(st, async_iterator_proto, "AsyncGenerator", methods)
  let #(agen_fn, st) =
    init_function_intrinsic(
      st,
      "AsyncGeneratorFunction",
      GeneratorN(AsyncGeneratorFunctionCtor(realm:)),
      fn_proto,
      fn_ctor,
      Some(agen_proto),
    )
  #(
    #(
      types.builtin_pair(
        prototype: agen_proto,
        constructor: agen_fn.constructor,
      ),
      agen_fn,
    ),
    st,
  )
}

pub fn init_async_function(
  st: Agent,
  fn_proto: Handle,
  fn_ctor: Handle,
  realm: Int,
) -> #(BuiltinPair, Agent) {
  init_function_intrinsic(
    st,
    "AsyncFunction",
    GeneratorN(AsyncFunctionCtor(realm:)),
    fn_proto,
    fn_ctor,
    None,
  )
}

fn init_function_intrinsic(
  st: Agent,
  name: String,
  ctor_token: types.NativeToken,
  fn_proto: Handle,
  fn_ctor: Handle,
  generator_proto: option.Option(Handle),
) -> #(BuiltinPair, Agent) {
  let #(gfn_proto, st) = common.alloc_proto(st, Some(fn_proto), prop_map.new())
  let #(len_p, st) = common.fn_length_property(st, 1)
  let #(name_p, st) = common.fn_name_property(st, name)
  let #(proto_p, st) = common.fn_prototype_property(st, gfn_proto)
  let #(ctor_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        NativeFn(
          token: ctor_token,
          name:,
          length: 1,
          constructible: True,
          birth: types.BirthSettled,
        ),
        Some(fn_ctor),
        common.named_props([
          #("length", len_p),
          #("name", name_p),
          #("prototype", proto_p),
        ]),
      ),
    )
  let st = rt_store.pin_root(st, ctor_h)
  let #(ctor_prop, st) = rt_store.frozen_property(st, mk_object(ctor_h))
  let ctor_prop = common.make_configurable(ctor_prop)
  let #(proto_props, st) = case generator_proto {
    Some(gp) -> {
      let #(gp_prop, st) = rt_store.frozen_property(st, mk_object(gp))
      #(
        [
          #("constructor", ctor_prop),
          #("prototype", common.make_configurable(gp_prop)),
        ],
        st,
      )
    }
    None -> #([#("constructor", ctor_prop)], st)
  }
  let #(#(tag_key, tag), st) = common.string_tag_property(st, name)
  let st =
    rt_store.cell_update(st, gfn_proto, fn(cell) {
      let assert SObject(..) = cell
      let props = common.named_props(proto_props)
      SObject(..cell, props: prop_map.insert(props, tag_key, tag))
    })
  let st = case generator_proto {
    Some(gp) -> {
      let #(bp, st) = rt_store.frozen_property(st, mk_object(gfn_proto))
      common.add_named_property(
        st,
        gp,
        "constructor",
        common.make_configurable(bp),
      )
    }
    None -> st
  }
  #(types.builtin_pair(prototype: gfn_proto, constructor: ctor_h), st)
}

pub fn dispatch(
  st: Agent,
  n: GeneratorNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let arg = first_arg_or_undefined(args)
  case n {
    GeneratorNext -> {
      let #(h, st) =
        rt_async.gen_next(st, rt_async.validate_generator(st, this), arg)
      #(mk_object(h), st)
    }
    GeneratorReturn -> {
      let #(h, st) =
        rt_async.gen_return(st, rt_async.validate_generator(st, this), arg)
      #(mk_object(h), st)
    }
    GeneratorThrow -> {
      let #(h, st) =
        rt_async.gen_throw(st, rt_async.validate_generator(st, this), arg)
      #(mk_object(h), st)
    }
    AsyncGeneratorNext -> {
      let #(h, st) = rt_async.asyncgen_next(st, this, arg)
      #(mk_object(h), st)
    }
    AsyncGeneratorReturn -> {
      let #(h, st) = rt_async.asyncgen_return(st, this, arg)
      #(mk_object(h), st)
    }
    AsyncGeneratorThrow -> {
      let #(h, st) = rt_async.asyncgen_throw(st, this, arg)
      #(mk_object(h), st)
    }
    GeneratorFunctionCtor(realm:)
    | AsyncFunctionCtor(realm:)
    | AsyncGeneratorFunctionCtor(realm:) -> {
      let assert Some(kind) = constructor_kind(n)
      b_function.create_dynamic_function(st, realm, args, kind, mk_undefined())
    }
  }
}

pub fn dispatch_construct(
  st: Agent,
  n: GeneratorNative,
  args: List(JsVal),
  new_target: JsVal,
) -> #(JsVal, Agent) {
  case n, constructor_kind(n) {
    GeneratorFunctionCtor(realm:), Some(kind)
    | AsyncFunctionCtor(realm:), Some(kind)
    | AsyncGeneratorFunctionCtor(realm:), Some(kind)
    -> b_function.create_dynamic_function(st, realm, args, kind, new_target)
    _, _ -> rt_val.throw_type_error(st, "not a constructor")
  }
}

fn constructor_kind(
  n: GeneratorNative,
) -> Option(b_function.DynamicFunctionKind) {
  case n {
    GeneratorFunctionCtor(_) -> Some(b_function.DynamicGenerator)
    AsyncFunctionCtor(_) -> Some(b_function.DynamicAsync)
    AsyncGeneratorFunctionCtor(_) -> Some(b_function.DynamicAsyncGenerator)
    GeneratorNext
    | GeneratorReturn
    | GeneratorThrow
    | AsyncGeneratorNext
    | AsyncGeneratorReturn
    | AsyncGeneratorThrow -> None
  }
}
