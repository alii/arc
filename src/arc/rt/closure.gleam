import arc/bytecode/names
import arc/rt/bytecode.{type EnvTuple, type FnFlags, type FuncTemplate}
import arc/rt/call as rt_call
import arc/rt/integrity
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type Handle, BirthPending, BytecodeFn, DataProperty,
  Ordinary, mk_object,
}
import gleam/option.{None, Some}

// does not root the result
pub fn new_bytecode_function(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit_id: Int,
) -> #(Handle, Agent) {
  let flags = flags_of(template)
  let realm = st.realm
  case flags.is_generator, flags.is_class_constructor {
    False, False -> {
      let shared = realm.shared
      let #(proto, birth) = case flags.is_constructor, flags.is_async {
        True, _ -> #(shared.function_proto, shared.constructor_birth)
        False, True -> #(shared.async_proto, BirthPending(None))
        False, False -> #(shared.function_proto, BirthPending(None))
      }
      let kind =
        BytecodeFn(
          template:,
          env:,
          home_object: None,
          flags:,
          fields_init: None,
          realm: realm.id,
          unit_id:,
          birth:,
        )
      rt_store.cell_new(
        st,
        types.SObject(
          kind: kind,
          proto:,
          props: prop_map.new(),
          symbol_props: [],
          elements: types.NoElements,
          extensible: integrity.True,
        ),
      )
    }
    True, _ -> new_generator_function(st, template, env, unit_id, flags)
    False, True -> new_class_constructor(st, template, env, unit_id, flags)
  }
}

// called by name from arc_interp_thread_ffi
pub fn flags_of(template: FuncTemplate) -> FnFlags {
  bytecode.flags(
    is_constructor: template.is_constructor,
    is_class_constructor: template.is_class_constructor,
    is_derived_constructor: template.is_derived_constructor,
    is_arrow: template.is_arrow,
    is_generator: template.is_generator,
    is_async: template.is_async,
    is_strict: template.is_strict,
  )
}

// §15.5.4 step 5: nothing leads back from the prototype
fn new_generator_function(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit_id: Int,
  flags: FnFlags,
) -> #(Handle, Agent) {
  let realm = st.realm
  let #(fn_proto, proto_parent) = case flags.is_async {
    True -> #(
      rt_call.async_generator_fn_prototype(st, realm),
      realm.async_gen.prototype,
    )
    False -> #(realm.generator_fn.prototype, realm.generator.prototype)
  }
  let #(proto, st) = rt_obj.new_receiver(st, proto_parent)
  with_prototype(st, template, env, unit_id, flags, fn_proto, proto)
  |> rt_store.cell_new(st, _)
}

// §15.7.14, where the prototype has the class as its constructor
fn new_class_constructor(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit_id: Int,
  flags: FnFlags,
) -> #(Handle, Agent) {
  let realm = st.realm
  let #(h, _, st) = {
    use h, proto <- rt_store.cell_new_pair(st)
    let fn_proto = realm.function.prototype
    #(
      with_prototype(st, template, env, unit_id, flags, fn_proto, proto),
      types.SObject(
        kind: Ordinary,
        proto: Some(realm.object.prototype),
        props: rt_obj.constructor_props(h),
        symbol_props: [],
        elements: types.NoElements,
        extensible: integrity.True,
      ),
    )
  }
  #(h, st)
}

fn with_prototype(
  st: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit_id: Int,
  flags: FnFlags,
  fn_proto: Handle,
  proto: Handle,
) -> Cell {
  let prototype_prop =
    DataProperty(
      value: mk_object(proto),
      writable: !flags.is_class_constructor,
      enumerable: False,
      configurable: False,
      seq: rt_obj.prototype_seq,
    )
  types.SObject(
    kind: BytecodeFn(
      template:,
      env:,
      home_object: Some(proto),
      flags:,
      fields_init: None,
      realm: st.realm.id,
      unit_id:,
      birth: BirthPending(None),
    ),
    proto: Some(fn_proto),
    props: prop_map.from_list([#(names.prototype, prototype_prop)]),
    symbol_props: [],
    elements: types.NoElements,
    extensible: integrity.True,
  )
}
