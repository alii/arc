import arc/bytecode/names
import arc/rt/bytecode.{type EnvTuple, type FuncTemplate, FuncTemplate}
import arc/rt/call as rt_call
import arc/rt/integrity
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type Handle, type Unit, BirthPending, BytecodeFn,
  DataProperty, Ordinary, SClosure, mk_object,
}
import gleam/option.{None, Some}

// does not root the result
pub fn new_bytecode_function(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit: Unit,
) -> #(Handle, Agent) {
  case template {
    FuncTemplate(is_generator: True, ..) ->
      new_generator_function(st, template, env, unit)
    FuncTemplate(is_class_constructor: True, ..) ->
      new_class_constructor(st, template, env, unit)
    _ ->
      rt_store.cell_new(st, SClosure(template:, env:, home_object: None, unit:))
  }
}

// §15.5.4 step 5: nothing leads back from the prototype
fn new_generator_function(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit: Unit,
) -> #(Handle, Agent) {
  let realm = st.realm
  let #(fn_proto, proto_parent) = case template.is_async {
    True -> #(
      rt_call.async_generator_fn_prototype(st, realm),
      realm.async_gen.prototype,
    )
    False -> #(realm.generator_fn.prototype, realm.generator.prototype)
  }
  let #(proto, st) = rt_obj.new_receiver(st, proto_parent)
  rt_store.cell_new(st, with_prototype(template, env, unit, fn_proto, proto))
}

// §15.7.14, where the prototype has the class as its constructor
fn new_class_constructor(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit: Unit,
) -> #(Handle, Agent) {
  let realm = st.realm
  let #(h, _, st) = {
    use h, proto <- rt_store.cell_new_pair(st)
    #(
      with_prototype(template, env, unit, realm.function.prototype, proto),
      types.SObject(
        kind: Ordinary,
        proto: Some(realm.object.prototype),
        props: rt_obj.constructor_props(h),
        elements: types.NoElements,
        extensible: integrity.True,
      ),
    )
  }
  #(h, st)
}

fn with_prototype(
  template: FuncTemplate,
  env: EnvTuple,
  unit: Unit,
  fn_proto: Handle,
  proto: Handle,
) -> Cell {
  let prototype_prop =
    DataProperty(
      value: mk_object(proto),
      writable: !template.is_class_constructor,
      enumerable: False,
      configurable: False,
      seq: rt_obj.prototype_seq,
    )
  types.SObject(
    kind: BytecodeFn(
      template:,
      env:,
      home_object: Some(proto),
      fields_init: None,
      unit:,
      birth: BirthPending(None),
    ),
    proto: Some(fn_proto),
    props: prop_map.from_list([#(names.prototype, prototype_prop)]),
    elements: types.NoElements,
    extensible: integrity.True,
  )
}
