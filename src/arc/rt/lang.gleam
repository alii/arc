import arc/bytecode/key.{type PropertyKey}
import arc/bytecode/names
import arc/bytecode/opcode.{type IterView, EntriesView, KeysView, ValuesView}
import arc/internal/unsafe
import arc/rt/buffer
import arc/rt/builtins/iter_protocol
import arc/rt/builtins/object as b_object
import arc/rt/call.{NormalCompletion, ThrowCompletion, call} as rt_call
import arc/rt/env as rt_env
import arc/rt/integrity
import arc/rt/iteration.{Observable, Plain}
import arc/rt/js_string
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type IteratorNative, type IteratorRecord, type JsVal,
  type TemplateSite, Agent, GeneratorN, GeneratorNext, GeneratorObj, IteratorN,
  IteratorRecord, KHandle, KNull, KUndef, NativeFn, Ordinary, SObject, classify,
  mk_bool, mk_object, mk_string, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

// a record is a bare IteratorRecord where its holder tracks done itself,
// else a null-proto object with iterator, next and done
pub type IterHint {
  Sync
  Async
}

const iterator_key = names.iterator

const next_key = names.next

const done_key = names.done

pub fn alloc_record(st: Agent, rec: IteratorRecord) -> #(JsVal, Agent) {
  let seq = st.prop_seq
  let props =
    prop_map.from_list([
      #(
        names.iterator,
        types.DataProperty(
          value: rec.iterator,
          writable: True,
          enumerable: True,
          configurable: True,
          seq: seq,
        ),
      ),
      #(
        names.next,
        types.DataProperty(
          value: rec.next_method,
          writable: True,
          enumerable: True,
          configurable: True,
          seq: seq + 1,
        ),
      ),
      #(
        names.done,
        types.DataProperty(
          value: mk_bool(False),
          writable: True,
          enumerable: True,
          configurable: True,
          seq: seq + 2,
        ),
      ),
    ])
  let st = Agent(..st, prop_seq: seq + 3)
  let #(h, st) =
    rt_store.cell_new(
      st,
      types.SObject(
        kind: Ordinary,
        proto: None,
        props: props,
        elements: types.NoElements,
        extensible: integrity.True,
      ),
    )
  #(mk_object(h), st)
}

pub fn record_parts(st: Agent, rec: JsVal) -> Option(IteratorRecord) {
  stack_record(rec)
  |> option.lazy_or(fn() { record_props(st, rec) |> option.then(parts_of) })
}

@external(erlang, "arc_rt_lang_ffi", "stack_record")
fn stack_record(rec: JsVal) -> Option(IteratorRecord)

fn as_stack_record(rec: IteratorRecord) -> JsVal {
  unsafe.coerce(rec)
}

fn record_props(st: Agent, rec: JsVal) -> Option(PropMap(types.Property)) {
  case classify(rec) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: Ordinary, props:, ..) -> Some(props)
        _ -> None
      }
    _ -> None
  }
}

fn parts_of(props: PropMap(types.Property)) -> Option(IteratorRecord) {
  use iterator <- option.then(prop_map.data_value(props, names.iterator))
  use next_method <- option.map(prop_map.data_value(props, names.next))
  IteratorRecord(iterator:, next_method:)
}

type PlainRecord {
  PlainRecord(done: Bool, record: IteratorRecord, native: NativeIter)
  RecordMiss
}

@external(erlang, "arc_rt_lang_ffi", "plain_iter_record")
fn plain_iter_record(st: Agent, rec: JsVal) -> PlainRecord

fn read_record(st: Agent, rec: JsVal) -> #(Bool, IteratorRecord, Agent) {
  use <- option.lazy_unwrap(
    stack_record(rec) |> option.map(fn(record) { #(False, record, st) }),
  )
  case record_fields(st, rec) {
    Some(#(done, record)) -> #(done, record, st)
    None -> {
      let #(done, st) = rt_obj.get_prop(st, rec, done_key)
      let #(iterator, st) = rt_obj.get_prop(st, rec, iterator_key)
      let #(next_method, st) = rt_obj.get_prop(st, rec, next_key)
      #(rt_val.to_boolean(done), IteratorRecord(iterator:, next_method:), st)
    }
  }
}

fn record_fields(st: Agent, rec: JsVal) -> Option(#(Bool, IteratorRecord)) {
  use props <- option.then(record_props(st, rec))
  use done <- option.then(prop_map.data_value(props, names.done))
  use record <- option.map(parts_of(props))
  #(rt_val.to_boolean(done), record)
}

fn mark_done(st: Agent, rec: JsVal) -> Agent {
  use <- bool.guard(option.is_some(stack_record(rec)), st)
  let #(_, st) = rt_obj.set_prop(st, rec, done_key, mk_bool(True))
  st
}

type NativeIter {
  NativeNext(next: IteratorNative, iter_h: Handle)
  NativeGenerator(generator: Handle)
  NativeMiss
}

fn native_iter(st: Agent, record: IteratorRecord) -> NativeIter {
  case classify(record.next_method), classify(record.iterator) {
    KHandle(next_h), KHandle(iter_h) ->
      case rt_store.cell_get(st, next_h) {
        SObject(kind: NativeFn(token: IteratorN(next), ..), ..) ->
          NativeNext(next, iter_h)
        SObject(kind: NativeFn(token: GeneratorN(GeneratorNext), ..), ..) ->
          case rt_store.cell_get(st, iter_h) {
            SObject(kind: GeneratorObj(..), ..) -> NativeGenerator(iter_h)
            _ -> NativeMiss
          }
        _ -> NativeMiss
      }
    _, _ -> NativeMiss
  }
}

// called by name from arc_rt_lang_ffi
pub fn generator_step(
  st: Agent,
  rec: JsVal,
  generator: Handle,
) -> #(Option(JsVal), Agent) {
  let step = iter_protocol.generator_step_value(_, generator)
  case rt_call.try_run(st, step) {
    #(NormalCompletion(v), st) -> #(v, st)
    #(ThrowCompletion(thrown), st) -> rt_store.throw(mark_done(st, rec), thrown)
  }
}

// §7.4.3 getiterator, returns the record object
pub fn get_iterator(st: Agent, obj: JsVal, hint: IterHint) -> #(JsVal, Agent) {
  let #(rec, st) = case hint {
    Sync -> iter_protocol.get_iterator_sync(st, obj)
    Async -> iter_protocol.get_iterator_async(st, obj)
  }
  alloc_record(st, rec)
}

// §7.4.8 iteratorstepvalue; a throw marks the record done first
pub fn iter_next(st: Agent, rec: JsVal) -> #(#(Bool, JsVal), Agent) {
  let #(done, record, native, st) = case plain_iter_record(st, rec) {
    PlainRecord(done:, record:, native:) -> #(done, record, native, st)
    RecordMiss -> {
      let #(done, record, st) = read_record(st, rec)
      #(done, record, native_iter(st, record), st)
    }
  }
  use <- bool.guard(done, #(#(True, mk_undefined()), st))
  let stepped = case native {
    // these run what a program wrote, which can throw
    NativeNext(types.IteratorHelperNext, _)
    | NativeNext(types.WrapForValidIteratorNext, _) -> None
    NativeNext(next, iter_h) -> iter_protocol.native_step(st, next, iter_h)
    NativeGenerator(generator) -> Some(generator_step(st, rec, generator))
    NativeMiss -> None
  }
  case stepped {
    Some(#(Some(v), st)) -> #(#(False, v), st)
    Some(#(None, st)) -> #(#(True, mk_undefined()), mark_done(st, rec))
    None -> protocol_step(st, rec, record, native)
  }
}

fn protocol_step(
  st: Agent,
  rec: JsVal,
  record: IteratorRecord,
  native: NativeIter,
) -> #(#(Bool, JsVal), Agent) {
  let native = case native {
    NativeNext(next, iter_h) -> Some(#(next, iter_h))
    NativeGenerator(..) | NativeMiss -> None
  }
  let step = iter_protocol.protocol_step(_, record, native)
  case rt_call.try_run(st, step) {
    #(NormalCompletion(Some(v)), st) -> #(#(False, v), st)
    #(NormalCompletion(None), st) -> #(
      #(True, mk_undefined()),
      mark_done(st, rec),
    )
    #(ThrowCompletion(thrown), st) -> rt_store.throw(mark_done(st, rec), thrown)
  }
}

// §7.4.11 iteratorclose; abrupt swallows what return() does
pub fn iter_close(st: Agent, rec: JsVal, abrupt abrupt: Bool) -> Agent {
  case is_array_iter(rec), abrupt {
    False, _ -> close_record(st, rec, abrupt)
    True, False -> {
      let #(rec, st) = closable_record(st, rec)
      close_record(st, rec, abrupt)
    }
    True, True ->
      case rt_call.try_run(st, closable_record(_, rec)) {
        #(NormalCompletion(rec), st) -> close_record(st, rec, abrupt)
        #(ThrowCompletion(_original_wins), st) -> st
      }
  }
}

fn close_record(st: Agent, rec: JsVal, abrupt: Bool) -> Agent {
  use <- bool.guard(rec == mk_undefined(), st)
  let #(done, record, st) = read_record(st, rec)
  case done {
    True -> st
    False -> {
      let st = mark_done(st, rec)
      case abrupt {
        True -> {
          let #(_ignored, st) = iter_protocol.call_return(st, record.iterator)
          st
        }
        False -> iter_protocol.iterator_close_normal(st, record.iterator)
      }
    }
  }
}

// §14.3.3 rest element
pub fn iter_rest(st: Agent, rec: JsVal) -> #(JsVal, Agent) {
  let #(done, record, st) = read_record(st, rec)
  case done {
    True -> rt_obj.new_array(st, [])
    False -> {
      let st = mark_done(st, rec)
      let #(values, st) = iter_protocol.iterator_to_list(st, record)
      rt_obj.new_array(st, values)
    }
  }
}

/// all that an iterator helper has yet to give, as spreading keeps it on the stack: in a
/// list with the last first. Empty when it has to be asked one by one
pub fn helper_values(st: Agent, rec: JsVal) -> #(JsVal, Agent) {
  let #(_done, record, st) = read_record(st, rec)
  case iter_protocol.helper_to_list(st, record) {
    Some(#(values, st)) -> #(unsafe.coerce(list.reverse(values)), st)
    None -> #(unsafe.coerce([]), st)
  }
}

pub fn spread_into_list(
  st: Agent,
  acc: List(JsVal),
  iterable: JsVal,
) -> #(List(JsVal), Agent) {
  let #(values, st) = case iteration.values(st, iterable) {
    Plain(values, st) -> #(values, st)
    Observable -> {
      let #(record, st) = iter_protocol.get_iterator_sync(st, iterable)
      iter_protocol.iterator_to_list(st, record)
    }
  }
  #(list.append(acc, values), st)
}

// §14.7.5.7 step 6.a, not awaited here
pub fn async_iter_next(st: Agent, rec: JsVal) -> #(JsVal, Agent) {
  let #(_done, record, st) = read_record(st, rec)
  call(st, record.next_method, record.iterator, [])
}

// §7.3.25 copydataproperties for {...source}
pub fn copy_data_props(
  st: Agent,
  target: JsVal,
  source: JsVal,
) -> #(JsVal, Agent) {
  case rt_obj.plain_copy_data_props(st, target, source) {
    rt_obj.Copied(st) -> #(target, st)
    rt_obj.CopyMiss -> {
      let assert KHandle(target_h) = classify(target)
      #(target, copy_data_properties(st, target_h, source, []))
    }
  }
}

// object rest pattern, excluded keys skipped
pub fn object_rest(
  st: Agent,
  source: JsVal,
  excluded: List(PropertyKey),
) -> #(JsVal, Agent) {
  case rt_obj.plain_rest(st, source, excluded) {
    rt_obj.Made(h, st) -> #(mk_object(h), st)
    rt_obj.NotPlain -> {
      let #(h, st) = rt_obj.new_object(st, st.realm.shared.object_proto)
      #(mk_object(h), copy_data_properties(st, h, source, excluded))
    }
  }
}

fn copy_data_properties(
  st: Agent,
  target: Handle,
  source: JsVal,
  excluded: List(PropertyKey),
) -> Agent {
  case classify(source) {
    KNull | KUndef -> st
    _ -> {
      let #(from, st) = rt_val.to_object(st, source)
      let #(keys, st) = rt_obj.own_keys(st, from)
      use st, key <- list.fold(keys, st)
      use <- bool.guard(list.contains(excluded, key), st)
      let #(prop, st) = rt_obj.get_own_property(st, from, key)
      let wanted =
        option.map(prop, types.prop_enumerable) |> option.unwrap(False)
      case wanted {
        False -> st
        True -> {
          let #(v, st) = rt_obj.get_prop(st, mk_object(from), key)
          let #(_, st) =
            rt_obj.define_own_data(
              st,
              target,
              key,
              v,
              writable: True,
              enumerable: True,
              configurable: True,
            )
          st
        }
      }
    }
  }
}

/// §13.2.8.4 GetTemplateObject, cached per realm and site
pub fn get_template_object(
  st: Agent,
  site: TemplateSite,
  cooked: List(JsVal),
  raw: List(String),
) -> #(JsVal, Agent) {
  let site = #(st.realm.id, site)
  case dict.get(st.store.meta.template_objects, site) {
    Ok(h) -> #(mk_object(h), st)
    Error(Nil) -> {
      let #(raw_v, st) = rt_obj.new_array(st, list.map(raw, mk_string))
      let assert KHandle(raw_h) = classify(raw_v)
      let st = b_object.freeze(st, raw_h)
      let #(tpl_v, st) = rt_obj.new_array(st, cooked)
      let assert KHandle(tpl_h) = classify(tpl_v)
      let #(_, st) =
        rt_obj.define_own_data(
          st,
          tpl_h,
          names.raw,
          raw_v,
          writable: False,
          enumerable: False,
          configurable: False,
        )
      let st = b_object.freeze(st, tpl_h)
      let st = rt_store.pin_root(st, tpl_h)
      let st =
        rt_store.with_meta(
          st,
          types.StoreMeta(
            ..st.store.meta,
            template_objects: dict.insert(
              st.store.meta.template_objects,
              site,
              tpl_h,
            ),
          ),
        )
      #(tpl_v, st)
    }
  }
}

// §13.5.1.2 step 5 sloppy delete on the global
pub fn global_delete(st: Agent, name: String) -> #(Bool, Agent) {
  rt_obj.delete_prop(st, st.realm.global_object, key.canonical(name))
}

// for-of over plain arrays and strings keeps this record on the operand stack
pub type ArrayIterStep {
  IterStep(done: Bool, value: JsVal, rec: JsVal)
  // a map entry that still needs its pair array
  IterPair(key: JsVal, value: JsVal, rec: JsVal)
  IterMiss
}

@external(erlang, "arc_rt_lang_ffi", "array_iter_start")
fn array_iter_start(st: Agent, iterable: JsVal) -> #(JsVal, Agent)

@external(erlang, "arc_rt_lang_ffi", "is_started")
fn is_started(rec: JsVal) -> Bool

@external(erlang, "arc_rt_lang_ffi", "array_iter_next")
pub fn array_iter_next(st: Agent, rec: JsVal) -> ArrayIterStep

@external(erlang, "arc_rt_lang_ffi", "is_array_iter")
pub fn is_array_iter(v: JsVal) -> Bool

// miss unless calling the view method and iterating its result observes nothing
@external(erlang, "arc_rt_lang_ffi", "view_iter_start")
pub fn view_iter_start(st: Agent, receiver: JsVal, view: IterView) -> JsVal

// a loop over Object.entries(o) does without the array until here
@external(erlang, "arc_rt_iteration_ffi", "over_array")
fn over_array(st: Agent, rec: JsVal) -> #(JsVal, Agent)

@external(erlang, "arc_rt_lang_ffi", "array_iter_parts")
fn array_iter_parts(rec: JsVal) -> #(JsVal, Int, JsVal, IterView)

@external(erlang, "arc_rt_lang_ffi", "array_iter_proto")
pub fn array_iter_proto(st: Agent, rec: JsVal) -> Handle

@external(erlang, "arc_rt_lang_ffi", "array_iter_record")
fn array_iter_record(
  target: JsVal,
  index: Int,
  next_fn: JsVal,
  view: IterView,
) -> JsVal

/// the record for an iterable of the engine's own, when nothing could observe the
/// iteration
pub fn quick_start(st: Agent, iterable: JsVal) -> #(Option(JsVal), Agent) {
  let #(rec, st) = array_iter_start(st, iterable)
  case is_started(rec) {
    True -> #(Some(rec), st)
    False -> #(None, st)
  }
}

// §7.4.3 for a holder that drops the record once done; nothing goes on the heap
pub fn for_of_start(st: Agent, iterable: JsVal) -> #(JsVal, Agent) {
  let #(started, st) = quick_start(st, iterable)
  case started {
    Some(rec) -> #(rec, st)
    None -> {
      let #(record, st) = iter_protocol.get_iterator_sync(st, iterable)
      #(as_stack_record(record), st)
    }
  }
}

// what for_of_start gives, when the iterable's own method returned this iterator
pub fn iterator_made(st: Agent, iterator: JsVal) -> #(JsVal, Agent) {
  let #(record, st) = iter_protocol.iterator_returned(st, iterator)
  #(as_stack_record(record), st)
}

// done, value, next record; the record is undefined once done
@external(erlang, "arc_rt_lang_ffi", "for_of_next")
pub fn for_of_next(st: Agent, rec: JsVal) -> #(#(Bool, JsVal, JsVal), Agent)

// the stack record spelled out with full get semantics; called by name from arc_rt_lang_ffi
pub fn array_iter_next_general(
  st: Agent,
  rec: JsVal,
) -> #(#(Bool, JsVal, JsVal), Agent) {
  let #(target, index, next_fn, view) = array_iter_parts(rec)
  let #(len, st) = case classify(target) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: types.ArrayObj(length:), ..) -> #(length, st)
        SObject(
          kind: types.TypedArrayObj(
            buffer: b,
            elem_kind:,
            byte_offset:,
            length:,
          ),
          ..,
        ) -> #(
          buffer.typed_array_length_or_throw(
            st,
            b,
            elem_kind,
            byte_offset,
            length,
          ),
          st,
        )
        // a property like any other once something has written to it
        SObject(kind: types.ArgumentsObj(..), ..) -> {
          let #(length, st) = rt_obj.get_prop(st, target, names.length)
          rt_val.to_length(st, length)
        }
        _ -> #(0, st)
      }
    _ -> #(0, st)
  }
  case index >= len {
    True -> #(#(True, mk_undefined(), mk_undefined()), st)
    False -> {
      let #(v, st) = case view {
        KeysView -> #(types.mk_int(index), st)
        ValuesView -> rt_obj.get_prop(st, target, key.Index(index))
        EntriesView -> {
          let #(v, st) = rt_obj.get_prop(st, target, key.Index(index))
          rt_obj.new_array(st, [types.mk_int(index), v])
        }
      }
      #(#(False, v, array_iter_record(target, index + 1, next_fn, view)), st)
    }
  }
}

// gives the record real iterator objects once something may observe them
pub fn materialize_record(st: Agent, rec: JsVal) -> #(JsVal, Agent) {
  use <- bool.guard(!is_array_iter(rec), #(rec, st))
  let #(rec, st) = over_array(st, rec)
  let #(target, index, next_fn, view) = array_iter_parts(rec)
  let kind = case classify(target) {
    KHandle(h) ->
      case rt_store.cell_get(st, h), view {
        SObject(kind: types.MapObj(_), ..), KeysView ->
          types.MapIterator(target: h, index:, kind: types.MapIterKeys)
        SObject(kind: types.MapObj(_), ..), ValuesView ->
          types.MapIterator(target: h, index:, kind: types.MapIterValues)
        SObject(kind: types.MapObj(_), ..), EntriesView ->
          types.MapIterator(target: h, index:, kind: types.MapIterEntries)
        SObject(kind: types.SetObj(_), ..), EntriesView ->
          types.SetIterator(target: h, index:, kind: types.SetIterEntries)
        SObject(kind: types.SetObj(_), ..), _ ->
          types.SetIterator(target: h, index:, kind: types.SetIterValues)
        _, KeysView ->
          types.ArrayIterator(target: h, index:, kind: types.ArrayIterKeys)
        _, ValuesView ->
          types.ArrayIterator(target: h, index:, kind: types.ArrayIterValues)
        _, EntriesView ->
          types.ArrayIterator(target: h, index:, kind: types.ArrayIterEntries)
      }
    _ -> types.StringIterator(source: js_string.wtf8(target), index:)
  }
  let #(iter, st) =
    rt_store.cell_new(
      st,
      types.SObject(
        kind:,
        proto: Some(array_iter_proto(st, rec)),
        props: prop_map.new(),
        elements: types.NoElements,
        extensible: integrity.True,
      ),
    )
  #(
    as_stack_record(IteratorRecord(
      iterator: mk_object(iter),
      next_method: next_fn,
    )),
    st,
  )
}

// §7.4.11 only needs the objects when a return method exists; undefined if not
pub fn closable_record(st: Agent, rec: JsVal) -> #(JsVal, Agent) {
  use <- bool.guard(!is_array_iter(rec), #(rec, st))
  let #(ret, st) =
    rt_obj.get_prop(st, mk_object(array_iter_proto(st, rec)), names.return)
  case classify(ret) {
    KUndef | KNull -> #(mk_undefined(), st)
    _ -> materialize_record(st, rec)
  }
}

// absent name throws referenceerror; called by name from arc_rt_obj_ffi
pub fn global_get(st: Agent, name: BitArray) -> #(JsVal, Agent) {
  let g = types.mk_object(st.realm.global_object)
  let key = binary_key(name)
  let #(has, st) = rt_obj.has_prop(st, g, key)
  case has {
    True -> rt_obj.get_prop(st, g, key)
    False ->
      case rt_env.unlisted_global(st, key) {
        #(Some(value), st) -> #(value, st)
        #(None, st) -> {
          let text = bit_array.to_string(name) |> result.unwrap("")
          rt_val.throw_reference_error(st, text <> " is not defined")
        }
      }
  }
}

pub fn global_this(st: Agent) -> JsVal {
  types.mk_object(st.realm.global_object)
}

// sloppy: failed set ignored
pub fn global_set(st: Agent, name: BitArray, v: JsVal) -> Agent {
  let g = st.realm.global_object
  let #(_, st) = rt_obj.set_prop(st, types.mk_object(g), binary_key(name), v)
  st
}

// strict: unresolvable throws referenceerror, failed set typeerror
pub fn global_set_strict(st: Agent, name: BitArray, v: JsVal) -> Agent {
  let g = types.mk_object(st.realm.global_object)
  let key = binary_key(name)
  let text = bit_array.to_string(name) |> result.unwrap("")
  let #(has, st) = rt_obj.has_prop(st, g, key)
  case has {
    False -> rt_val.throw_reference_error(st, text <> " is not defined")
    True -> {
      let #(ok, st) = rt_obj.set_prop(st, g, key, v)
      case ok {
        True -> st
        False ->
          rt_val.throw_type_error(
            st,
            "Cannot assign to read only property '" <> text <> "'",
          )
      }
    }
  }
}

// unresolvable global yields "undefined" without throwing
pub fn global_typeof(st: Agent, name: BitArray) -> #(String, Agent) {
  let g = st.realm.global_object
  let key = binary_key(name)
  let #(has, st) = rt_obj.has_prop(st, types.mk_object(g), key)
  case has {
    False -> {
      let #(value, st) = rt_env.unlisted_global(st, key)
      let value = option.unwrap(value, mk_undefined())
      #(rt_val.type_of(st, value), st)
    }
    True -> {
      let #(v, st) = rt_obj.get_prop(st, types.mk_object(g), key)
      #(rt_val.type_of(st, v), st)
    }
  }
}

fn binary_key(name: BitArray) -> PropertyKey {
  case bit_array.to_string(name) {
    Ok(s) -> key.canonical(s)
    Error(Nil) -> names.empty
  }
}
