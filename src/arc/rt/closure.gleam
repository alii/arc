import arc/bytecode/names
import arc/rt/bytecode.{type EnvTuple, type FuncTemplate}
import arc/rt/call as rt_call
import arc/rt/integrity
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type Unit, BirthPending, BytecodeFn, DataProperty,
  Ordinary, SClosure, mk_object,
}
import gleam/option.{None, Some}

// does not root the result
pub fn new_bytecode_function(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit: Unit,
) -> #(Handle, Agent) {
  case template.is_generator || template.is_class_constructor {
    False ->
      rt_store.cell_new(st, SClosure(template:, env:, home_object: None, unit:))
    True -> new_with_eager_prototype(st, template, env, unit)
  }
}

fn new_with_eager_prototype(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit: Unit,
) -> #(Handle, Agent) {
  let realm = st.realm
  let #(fn_proto, proto_parent, proto_props) = case
    template.is_generator,
    template.is_async
  {
    True, True -> #(
      rt_call.async_generator_fn_prototype(st, st.realm),
      realm.async_gen.prototype,
      fn(_) { prop_map.new() },
    )
    True, False -> #(
      realm.generator_fn.prototype,
      realm.generator.prototype,
      fn(_) { prop_map.new() },
    )
    False, _ -> #(
      realm.function.prototype,
      realm.object.prototype,
      rt_obj.constructor_props,
    )
  }
  let #(h, _, st) = {
    use h, proto <- rt_store.cell_new_pair(st)
    let prototype_prop =
      DataProperty(
        value: mk_object(proto),
        writable: !template.is_class_constructor,
        enumerable: False,
        configurable: False,
        seq: rt_obj.prototype_seq,
      )
    let kind =
      BytecodeFn(
        template:,
        env:,
        home_object: Some(proto),
        fields_init: None,
        unit:,
        birth: BirthPending(None),
      )
    let props = prop_map.from_list([#(names.prototype, prototype_prop)])
    #(
      types.SObject(
        kind: kind,
        proto: Some(fn_proto),
        props: props,
        elements: types.NoElements,
        extensible: integrity.True,
      ),
      types.SObject(
        kind: Ordinary,
        proto: Some(proto_parent),
        props: proto_props(h),
        elements: types.NoElements,
        extensible: integrity.True,
      ),
    )
  }
  #(h, st)
}
