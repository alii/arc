import arc/bytecode/error_kind.{TypeError}
import arc/bytecode/key.{Index}
import arc/bytecode/names
import arc/internal/ordered_entries
import arc/internal/unsafe
import arc/rt/abstract_ops as rt_abstract_ops
import arc/rt/async as rt_async
import arc/rt/buffer
import arc/rt/call.{NormalCompletion, ThrowCompletion, call, try_call} as rt_call
import arc/rt/elements
import arc/rt/gc as rt_gc
import arc/rt/iteration
import arc/rt/limits
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type Handle, type IteratorRecord, type JsElements,
  type JsVal, type ObjKind, type Property, ArrayObj, AsyncFromSyncIterator,
  DataProperty, Ends, HandsOn, IteratorRecord, KHandle, KNull, KStr, KUndef,
  MapIterEntries, MapIterKeys, MapIterValues, MapIterator, MapObj, SObject,
  SetIterEntries, SetIterValues, SetIterator, SetObj, StringIterator, Yields,
  classify, map_key_to_js, mk_int, mk_object, mk_string, mk_undefined,
  plain_object,
}
import arc/rt/utf8
import arc/rt/val.{is_callable} as rt_val
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}

// which result every/some style consumers look for
pub type Quantifier {
  Every
  AtLeastOne
}

// §7.4.9, next is read once and cached
pub fn get_iterator_direct(
  st: Agent,
  obj: JsVal,
  non_object_msg: String,
) -> #(IteratorRecord, Agent) {
  case rt_val.is_object(obj) {
    True -> {
      let #(next, st) = rt_obj.get_prop(st, obj, names.next)
      #(IteratorRecord(iterator: obj, next_method: next), st)
    }
    False -> rt_val.throw_type_error(st, non_object_msg)
  }
}

// §7.4.3 sync
pub fn get_iterator_sync(st: Agent, obj: JsVal) -> #(IteratorRecord, Agent) {
  let #(method, st) = rt_obj.get_prop(st, obj, names.symbol_iterator)
  case is_callable(st, method) {
    False ->
      rt_val.throw_type_error(st, rt_val.type_of(st, obj) <> " is not iterable")
    True -> get_iterator_from_method(st, obj, method)
  }
}

// §7.4.4
pub fn get_iterator_from_method(
  st: Agent,
  obj: JsVal,
  method: JsVal,
) -> #(IteratorRecord, Agent) {
  let #(iter, st) = call(st, method, obj, [])
  iterator_returned(st, iter)
}

// the rest of that, when iter is what the method returned
pub fn iterator_returned(st: Agent, iter: JsVal) -> #(IteratorRecord, Agent) {
  get_iterator_direct(
    st,
    iter,
    "Result of the Symbol.iterator method is not an object",
  )
}

// §7.4.3 async, falls back to wrapped sync iterator
pub fn get_iterator_async(st: Agent, obj: JsVal) -> #(IteratorRecord, Agent) {
  let #(method, st) = rt_obj.get_prop(st, obj, names.symbol_async_iterator)
  case classify(method) {
    KUndef | KNull -> {
      let #(sync_method, st) = rt_obj.get_prop(st, obj, names.symbol_iterator)
      case is_callable(st, sync_method) {
        False ->
          rt_val.throw_type_error(
            st,
            rt_val.type_of(st, obj) <> " is not async iterable",
          )
        True -> {
          let #(sync_rec, st) = get_iterator_from_method(st, obj, sync_method)
          create_async_from_sync(st, sync_rec)
        }
      }
    }
    _ ->
      case is_callable(st, method) {
        False ->
          rt_val.throw_type_error(
            st,
            rt_val.type_of(st, obj) <> " is not async iterable",
          )
        True -> get_iterator_from_method(st, obj, method)
      }
  }
}

const iterator_key = names.iterator

const next_key = names.next

// §27.1.6.1, proto must be %AsyncFromSyncIteratorPrototype%
pub fn create_async_from_sync(
  st: Agent,
  sync: IteratorRecord,
) -> #(IteratorRecord, Agent) {
  let #(sync_rec, st) = rt_obj.new_object(st, None)
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      sync_rec,
      iterator_key,
      sync.iterator,
      writable: True,
      enumerable: True,
      configurable: True,
    )
  let #(_, st) =
    rt_obj.define_own_data(
      st,
      sync_rec,
      next_key,
      sync.next_method,
      writable: True,
      enumerable: True,
      configurable: True,
    )
  let #(wrapper_h, st) =
    rt_store.cell_new(
      st,
      plain_object(
        AsyncFromSyncIterator(sync_rec:),
        Some(st.realm.async_from_sync_proto),
        prop_map.new(),
      ),
    )
  let wrapper = mk_object(wrapper_h)
  let #(next, st) = rt_obj.get_prop(st, wrapper, names.next)
  #(IteratorRecord(iterator: wrapper, next_method: next), st)
}

pub fn sync_iterator_record(st: Agent, sync_rec: Handle) -> IteratorRecord {
  case
    rt_obj.ordinary_own_property(st, sync_rec, iterator_key),
    rt_obj.ordinary_own_property(st, sync_rec, next_key)
  {
    Some(DataProperty(value: iterator, ..)),
      Some(DataProperty(value: next_method, ..))
    -> IteratorRecord(iterator:, next_method:)
    _, _ -> rt_val.throw_type_error(st, "not an Async-from-Sync Iterator")
  }
}

pub type PrimitiveHandling {
  IterateStrings
  RejectPrimitives
}

// §7.4.13
pub fn get_iterator_flattenable(
  st: Agent,
  obj: JsVal,
  handling: PrimitiveHandling,
  what: String,
) -> #(IteratorRecord, Agent) {
  let acceptable = case classify(obj), handling {
    KHandle(_), _ -> True
    KStr(_), IterateStrings -> True
    _, _ -> False
  }
  case acceptable {
    False -> rt_val.throw_type_error(st, what <> " is not an object")
    True -> {
      let #(method, st) = rt_obj.get_prop(st, obj, names.symbol_iterator)
      let #(iter, st) = case classify(method) {
        KUndef | KNull -> #(obj, st)
        _ ->
          case is_callable(st, method) {
            False -> rt_val.throw_type_error(st, what <> " is not iterable")
            True -> call(st, method, obj, [])
          }
      }
      get_iterator_direct(st, iter, what <> " is not iterable")
    }
  }
}

// §7.4.6 prefix. only cont reads value
pub fn iterator_step_result(
  st: Agent,
  rec: IteratorRecord,
  cont: fn(JsVal, Bool, Agent) -> #(a, Agent),
) -> #(a, Agent) {
  let #(result, st) = call(st, rec.next_method, rec.iterator, [])
  use done, st <- read_done(st, result)
  cont(result, done, st)
}

fn read_done(
  st: Agent,
  result: JsVal,
  cont: fn(Bool, Agent) -> #(a, Agent),
) -> #(a, Agent) {
  case rt_val.is_object(result) {
    True -> {
      let #(done, st) = rt_obj.get_prop(st, result, names.done)
      cont(rt_val.to_boolean(done), st)
    }
    False -> rt_val.throw_type_error(st, "Iterator result is not an object")
  }
}

// done and value of what a next method returned, for who reads value only until done
pub fn read_step(st: Agent, result: JsVal) -> #(#(Bool, JsVal), Agent) {
  use done, st <- read_done(st, result)
  case done {
    True -> #(#(True, mk_undefined()), st)
    False -> {
      let #(v, st) = rt_obj.get_prop(st, result, names.value)
      #(#(False, v), st)
    }
  }
}

pub fn generator_step_value(
  st: Agent,
  generator: Handle,
) -> #(Option(JsVal), Agent) {
  let #(step, st) = rt_async.gen_step(st, generator, mk_undefined())
  step_value(st, step)
}

// for who leaves what a generator returns alone
fn step_value(st: Agent, step: types.GenStep) -> #(Option(JsVal), Agent) {
  case step {
    Ends(_) -> #(None, st)
    Yields(v) -> #(Some(v), st)
    HandsOn(result) -> value_in(st, result)
  }
}

// §7.4.8
pub fn iterator_step_value(
  st: Agent,
  rec: IteratorRecord,
) -> #(Option(JsVal), Agent) {
  // nobody else would see the object that a result of the engine's own came in
  case iteration.iter_step(st, as_stack_record(rec)) {
    iteration.Advanced(done: False, value:, st:) -> #(Some(value), st)
    iteration.Advanced(done: True, value: _, st:) -> #(None, st)
    iteration.PairAdvanced(key:, value:, st:) -> {
      let #(pair, st) = rt_obj.new_array(st, [key, value])
      #(Some(pair), st)
    }
    iteration.ResumeGenerator(generator) -> generator_step_value(st, generator)
    iteration.StepHelper(helper_h) -> helper_step(st, helper_h)
    iteration.IterMiss -> {
      let native = intrinsic_next(st, rec)
      let step = {
        use #(next, iter_h) <- option.then(native)
        native_step(st, next, iter_h)
      }
      use <- option.lazy_unwrap(step)
      protocol_step(st, rec, native)
    }
  }
}

/// gives the next value of an iterator, or None once there is none
pub type Stepper =
  fn(Agent) -> #(Option(JsVal), Agent)

/// iterator_step_value for who takes many steps. What stays the same between them is
/// looked up once
pub fn stepper(st: Agent, rec: IteratorRecord) -> Stepper {
  let IteratorRecord(iterator:, next_method:) = rec
  case rt_call.try_prepare_closure_call(st, next_method, iterator) {
    Some(next) -> fn(st) {
      let #(result, st) = next(st, [])
      case iteration.plain_result(st, result) {
        iteration.PlainValue(v) -> #(Some(v), st)
        iteration.PlainDone -> #(None, st)
        iteration.ResultMiss -> value_in(st, result)
      }
    }
    None ->
      case
        iteration.iter_step(st, as_stack_record(rec)),
        intrinsic_next(st, rec)
      {
        iteration.ResumeGenerator(generator), _ -> generator_step_value(
          _,
          generator,
        )
        iteration.StepHelper(helper_h), _ -> helper_step(_, helper_h)
        _, Some(#(types.WrapForValidIteratorNext, iter_h)) ->
          case rt_store.cell_get(st, iter_h) {
            SObject(kind: types.WrapForValidIteratorObj(record:), ..) ->
              stepper(st, record)
            _ -> iterator_step_value(_, rec)
          }
        _, _ -> iterator_step_value(_, rec)
      }
  }
}

/// what is in a result of somebody's own. Called by name from arc_rt_lang_ffi
pub fn value_in(st: Agent, result: JsVal) -> #(Option(JsVal), Agent) {
  let #(#(done, v), st) = read_step(st, result)
  case done {
    True -> #(None, st)
    False -> #(Some(v), st)
  }
}

/// the step that native_step leaves, which can run code and throw
pub fn protocol_step(
  st: Agent,
  rec: IteratorRecord,
  native: Option(#(types.IteratorNative, Handle)),
) -> #(Option(JsVal), Agent) {
  use <- option.lazy_unwrap(array_iterator_advance(st, native))
  use result, done, st <- iterator_step_result(st, rec)
  case done {
    True -> #(None, st)
    False -> {
      let #(v, st) = rt_obj.get_prop(st, result, names.value)
      #(Some(v), st)
    }
  }
}

fn array_iterator_advance(
  st: Agent,
  native: Option(#(types.IteratorNative, Handle)),
) -> Option(#(Option(JsVal), Agent)) {
  case native {
    Some(#(types.ArrayIteratorNext, iter_h)) ->
      case rt_store.cell_get(st, iter_h) {
        SObject(kind: types.ArrayIterator(target:, index:, kind:), ..) ->
          Some(array_iterator_next(st, iter_h, target, index, kind))
        _ -> None
      }
    _ -> None
  }
}

/// §23.1.5.2.1 what an array iterator gives next, over an array or anything else
pub fn array_iterator_next(
  st: Agent,
  iter_h: Handle,
  target: Handle,
  index: Int,
  kind: types.ArrayIterKind,
) -> #(Option(JsVal), Agent) {
  use <- bool.guard(index < 0, #(None, st))
  let #(len, st) = array_source_length(st, target)
  case index >= len {
    True -> #(None, set_position(st, iter_h, target, -1, kind))
    False -> {
      let #(out, st) = case kind {
        types.ArrayIterKeys -> #(mk_int(index), st)
        types.ArrayIterValues ->
          rt_abstract_ops.get_index(st, mk_object(target), index)
        types.ArrayIterEntries -> {
          let #(elem, st) =
            rt_abstract_ops.get_index(st, mk_object(target), index)
          rt_obj.new_array(st, [mk_int(index), elem])
        }
      }
      #(Some(out), set_position(st, iter_h, target, index + 1, kind))
    }
  }
}

fn set_position(
  st: Agent,
  iter_h: Handle,
  target: Handle,
  index: Int,
  kind: types.ArrayIterKind,
) -> Agent {
  set_iter_kind(st, iter_h, types.ArrayIterator(target:, index:, kind:))
}

/// re-reads the cell so getter mutations survive
pub fn set_iter_kind(st: Agent, iter_h: Handle, kind: ObjKind) -> Agent {
  case rt_store.cell_get(st, iter_h) {
    SObject(..) as obj -> rt_store.cell_set(st, iter_h, SObject(..obj, kind:))
    _ -> st
  }
}

fn array_source_length(st: Agent, target: Handle) -> #(Int, Agent) {
  case rt_store.cell_get(st, target) {
    SObject(kind: ArrayObj(length:), ..) -> #(length, st)
    SObject(
      kind: types.TypedArrayObj(buffer: b, elem_kind:, byte_offset:, length:),
      ..,
    ) -> #(
      buffer.typed_array_length_or_throw(st, b, elem_kind, byte_offset, length),
      st,
    )
    _ -> {
      let #(len, st) =
        rt_abstract_ops.length_of_array_like(st, mk_object(target))
      case len > limits.max_iteration {
        True ->
          rt_val.throw_range_error(
            st,
            "Array-like length exceeds the maximum supported iteration",
          )
        False -> #(len, st)
      }
    }
  }
}

/// the same when that runs no code of anyone's
pub fn unseen_step(
  st: Agent,
  rec: IteratorRecord,
) -> Option(#(Option(JsVal), Agent)) {
  case iteration.iter_step(st, as_stack_record(rec)) {
    iteration.Advanced(done: False, value:, st:) -> Some(#(Some(value), st))
    iteration.Advanced(done: True, value: _, st:) -> Some(#(None, st))
    iteration.PairAdvanced(key:, value:, st:) -> {
      let #(pair, st) = rt_obj.new_array(st, [key, value])
      Some(#(Some(pair), st))
    }
    iteration.ResumeGenerator(..)
    | iteration.StepHelper(..)
    | iteration.IterMiss -> None
  }
}

// how lang keeps a record nobody else sees
fn as_stack_record(rec: IteratorRecord) -> JsVal {
  unsafe.coerce(rec)
}

/// Going through an iterable for a builtin that calls back in between, as for-of
/// does: there is no iterator for as long as nobody could tell
pub type Walk

// by name, since lang is built on the builtins
@external(erlang, "arc@rt@lang", "for_of_start")
pub fn walk(st: Agent, iterable: JsVal) -> #(Walk, Agent)

/// the same as long as nobody could tell, and else None
pub fn unseen_walk(st: Agent, iterable: JsVal) -> Option(#(Walk, Agent)) {
  let #(walk, st) = array_iter_start(st, iterable)
  case is_started(walk) {
    True -> Some(#(walk, st))
    False -> None
  }
}

@external(erlang, "arc_rt_lang_ffi", "array_iter_start")
fn array_iter_start(st: Agent, iterable: JsVal) -> #(Walk, Agent)

@external(erlang, "arc_rt_lang_ffi", "is_started")
fn is_started(walk: Walk) -> Bool

@external(erlang, "arc_rt_lang_ffi", "for_of_next")
fn walk_on(st: Agent, walk: Walk) -> #(#(Bool, JsVal, Walk), Agent)

@external(erlang, "arc@rt@lang", "iter_close")
fn leave(st: Agent, walk: Walk, abrupt abrupt: Bool) -> Agent

pub fn walk_from(rec: IteratorRecord) -> Walk {
  unsafe.coerce(rec)
}

/// the iterator that it goes through, if there is one
@external(erlang, "arc_rt_lang_ffi", "stack_record")
pub fn record_of(walk: Walk) -> Option(IteratorRecord)

/// Calls `step` with each value and how many came before it. It is also given what the
/// steps hold so far, the newest first, and answers with that and at most `adds` more.
/// A throw from it stops the walk early. Ends in what they held and the number of steps
pub fn walk_through(
  st: Agent,
  walk: Walk,
  adds adds: Int,
  step step: fn(Agent, List(JsVal), JsVal, Int) -> #(List(JsVal), Agent),
) -> #(#(List(JsVal), Int), Agent) {
  walk_on_through(st, walk, adds, [], 0, rt_gc.watch(st), step)
}

/// the rest of a walk that the caller has gone part of the way with
pub fn walk_on_through(
  st: Agent,
  walk: Walk,
  adds adds: Int,
  held held: List(JsVal),
  steps steps: Int,
  watch watch: rt_gc.Watch,
  step step: fn(Agent, List(JsVal), JsVal, Int) -> #(List(JsVal), Agent),
) -> #(#(List(JsVal), Int), Agent) {
  let next = option.map(record_of(walk), stepper(st, _))
  steps_through(st, walk, next, adds, held, steps, watch, step)
}

// next is for a walk that goes through an iterator
fn steps_through(
  st: Agent,
  walk: Walk,
  next: Option(Stepper),
  adds: Int,
  held: List(JsVal),
  steps: Int,
  watch: rt_gc.Watch,
  step: fn(Agent, List(JsVal), JsVal, Int) -> #(List(JsVal), Agent),
) -> #(#(List(JsVal), Int), Agent) {
  let #(#(done, v, walk), st) = case next {
    None -> walk_on(st, walk)
    Some(next) ->
      case next(st) {
        #(Some(v), st) -> #(#(False, v, walk), st)
        #(None, st) -> #(#(True, mk_undefined(), walk), st)
      }
  }
  case done {
    True -> #(#(held, steps), st)
    False ->
      case rt_call.try_run(st, step(_, held, v, steps)) {
        #(ThrowCompletion(thrown), st) ->
          rt_store.throw(leave(st, walk, abrupt: True), thrown)
        #(NormalCompletion(held), st) -> {
          let steps = steps + 1
          let #(watch, st) =
            rt_gc.between_calls(st, watch, held:, count: adds * steps)
          steps_through(st, walk, next, adds, held, steps, watch, step)
        }
      }
  }
}

// §7.4.6 done only, must not read value
pub fn iterator_step_done(st: Agent, rec: IteratorRecord) -> #(Bool, Agent) {
  case iteration.iter_step(st, as_stack_record(rec)) {
    iteration.ResumeGenerator(generator) ->
      case rt_async.gen_step(st, generator, mk_undefined()) {
        #(Ends(_), st) -> #(True, st)
        #(Yields(_), st) -> #(False, st)
        #(HandsOn(result), st) -> {
          use done, st <- read_done(st, result)
          #(done, st)
        }
      }
    iteration.Advanced(done:, st:, ..) -> #(done, st)
    iteration.PairAdvanced(st:, ..) -> #(False, st)
    iteration.StepHelper(helper_h) -> {
      let #(step, st) = helper_step(st, helper_h)
      #(option.is_none(step), st)
    }
    iteration.IterMiss -> {
      use _result, done, st <- iterator_step_result(st, rec)
      #(done, st)
    }
  }
}

// §7.4.14
pub fn iterator_to_list(
  st: Agent,
  rec: IteratorRecord,
) -> #(List(JsVal), Agent) {
  case array_values_iterator(st, rec) {
    Some(iter_h) -> array_values_to_list(st, rec, iter_h, [])
    None ->
      case intrinsic_next(st, rec) {
        Some(#(next, iter_h)) -> {
          let rest = iteration.values(st, rec.iterator)
          use <- iteration.when_observable(rest, fn(st, rest) { #(rest, st) })
          use <- option.lazy_unwrap(rest_of_helper(st, next, iter_h))
          native_to_list(st, rec, next, iter_h, [], 0, rt_gc.watch(st))
        }
        None -> {
          let #(all, st) = rest_of(st, gathering(st, rec))
          #(list.reverse(all.values), st)
        }
      }
  }
}

/// What an iterator gave so far, for a builtin that only keeps it: nobody can tell then
/// that a generator runs ahead. The newest value comes first, and count is how many there
/// were in all, also of those that the builtin has taken off since
pub type Gathered {
  Gathered(
    from: Source,
    values: List(JsVal),
    count: Int,
    done: Bool,
    watch: rt_gc.Watch,
  )
}

pub type Source {
  Generator(Handle)
  Steps(Stepper)
}

/// with nothing taken from the iterator yet
pub fn gathering(st: Agent, rec: IteratorRecord) -> Gathered {
  let from = case iteration.iter_step(st, as_stack_record(rec)) {
    iteration.ResumeGenerator(generator) -> Generator(generator)
    _ -> Steps(stepper(st, rec))
  }
  Gathered(from:, values: [], count: 0, done: False, watch: rt_gc.watch(st))
}

fn rest_of(st: Agent, so_far: Gathered) -> #(Gathered, Agent) {
  case gather(st, so_far, up_to: limits.max_iteration) {
    #(Gathered(done: False, ..) as so_far, st) -> rest_of(st, so_far)
    all -> all
  }
}

/// one more value at least, unless there is none, and no more than make `most`
pub fn gather(
  st: Agent,
  so_far: Gathered,
  up_to most: Int,
) -> #(Gathered, Agent) {
  let Gathered(from:, values:, count:, watch:, ..) = so_far
  let #(#(values, count, done), st) = case from {
    Generator(generator) -> {
      let until = rt_gc.next_at(watch)
      let #(types.GenTaken(values:, count:, end:), st) =
        rt_async.gen_take(st, generator, values, count, most, until)
      case end {
        None -> #(#(values, count, False), st)
        Some(step) -> {
          let #(value, st) = step_value(st, step)
          #(with_value(values, count, value), st)
        }
      }
    }
    Steps(step) -> {
      let #(value, st) = step(st)
      #(with_value(values, count, value), st)
    }
  }
  let #(watch, st) = rt_gc.between_calls(st, watch, held: values, count:)
  #(Gathered(from:, values:, count:, done:, watch:), st)
}

fn with_value(
  values: List(JsVal),
  count: Int,
  value: Option(JsVal),
) -> #(List(JsVal), Int, Bool) {
  case value {
    Some(v) -> #([v, ..values], count + 1, False)
    None -> #(values, count, True)
  }
}

/// the same when the iterator is a helper that can give all it has left at once
pub fn helper_to_list(
  st: Agent,
  rec: IteratorRecord,
) -> Option(#(List(JsVal), Agent)) {
  use #(next, iter_h) <- option.then(intrinsic_next(st, rec))
  rest_of_helper(st, next, iter_h)
}

fn rest_of_helper(
  st: Agent,
  next: types.IteratorNative,
  iter_h: Handle,
) -> Option(#(List(JsVal), Agent)) {
  case next {
    types.IteratorHelperNext -> helper_rest(st, iter_h)
    _ -> None
  }
}

fn native_to_list(
  st: Agent,
  rec: IteratorRecord,
  next: types.IteratorNative,
  iter_h: Handle,
  acc: List(JsVal),
  count: Int,
  watch: rt_gc.Watch,
) -> #(List(JsVal), Agent) {
  let #(step, st) =
    option.lazy_unwrap(native_step(st, next, iter_h), fn() {
      iterator_step_value(st, rec)
    })
  case step {
    None -> #(list.reverse(acc), st)
    Some(v) -> {
      let acc = [v, ..acc]
      let count = count + 1
      let #(watch, st) = rt_gc.between_calls(st, watch, held: acc, count:)
      native_to_list(st, rec, next, iter_h, acc, count, watch)
    }
  }
}

fn array_values_iterator(st: Agent, rec: IteratorRecord) -> Option(Handle) {
  case classify(rec.next_method), classify(rec.iterator) {
    KHandle(next_h), KHandle(iter_h) ->
      case rt_store.cell_get(st, next_h), rt_store.cell_get(st, iter_h) {
        SObject(
          kind: types.NativeFn(
            token: types.IteratorN(types.ArrayIteratorNext),
            ..,
          ),
          ..,
        ),
          SObject(
            kind: types.ArrayIterator(kind: types.ArrayIterValues, ..),
            ..,
          )
        -> Some(iter_h)
        _, _ -> None
      }
    _, _ -> None
  }
}

// collects plain array elements until a hole or own prop
fn array_values_to_list(
  st: Agent,
  rec: IteratorRecord,
  iter_h: Handle,
  acc: List(JsVal),
) -> #(List(JsVal), Agent) {
  let assert SObject(kind: types.ArrayIterator(target:, index:, kind:), ..) as iter_cell =
    rt_store.cell_get(st, iter_h)
  case index < 0 {
    True -> #(list.reverse(acc), st)
    False -> {
      let #(acc, stop) = case rt_store.cell_get(st, target) {
        SObject(kind: ArrayObj(length:), elements:, props:, ..) ->
          walk_elements(elements, props, index, length, acc)
        _ -> #(acc, index)
      }
      let st = case stop == index {
        True -> st
        False ->
          rt_store.cell_set(
            st,
            iter_h,
            SObject(
              ..iter_cell,
              kind: types.ArrayIterator(target:, index: stop, kind:),
            ),
          )
      }
      case iterator_step_value(st, rec) {
        #(None, st) -> #(list.reverse(acc), st)
        #(Some(v), st) -> array_values_to_list(st, rec, iter_h, [v, ..acc])
      }
    }
  }
}

fn walk_elements(
  els: JsElements,
  props: PropMap(Property),
  i: Int,
  length: Int,
  acc: List(JsVal),
) -> #(List(JsVal), Int) {
  case i < length {
    False -> #(acc, i)
    True ->
      case prop_map.has_key(props, Index(i)), elements.get_option(els, i) {
        False, Some(v) -> walk_elements(els, props, i + 1, length, [v, ..acc])
        _, _ -> #(acc, i)
      }
  }
}

// builtin next steps run no user code, so step in place
fn intrinsic_next(
  st: Agent,
  rec: IteratorRecord,
) -> Option(#(types.IteratorNative, Handle)) {
  case classify(rec.next_method), classify(rec.iterator) {
    KHandle(next_h), KHandle(iter_h) ->
      case rt_store.cell_get(st, next_h) {
        SObject(kind: types.NativeFn(token: types.IteratorN(next), ..), ..) ->
          Some(#(next, iter_h))
        _ -> None
      }
    _, _ -> None
  }
}

// none means caller takes the protocol step. Only a helper's can throw
pub fn native_step(
  st: Agent,
  next: types.IteratorNative,
  iter_h: Handle,
) -> Option(#(Option(JsVal), Agent)) {
  let cell = rt_store.cell_get(st, iter_h)
  case next, cell {
    types.ArrayIteratorNext, SObject(kind: types.ArrayIterator(..), ..) ->
      array_iterator_step(st, iter_h, cell)
    types.MapIteratorNext, SObject(kind: MapIterator(..), ..) ->
      Some(map_iterator_step(st, iter_h, cell))
    types.SetIteratorNext, SObject(kind: SetIterator(..), ..) ->
      Some(set_iterator_step(st, iter_h, cell))
    types.StringIteratorNext, SObject(kind: StringIterator(..), ..) ->
      Some(string_iterator_step(st, iter_h, cell))
    types.RegExpStringIteratorNext, _ -> match_all_step(st, iter_h, cell)
    types.IteratorHelperNext, SObject(kind: types.IteratorHelperObj(..), ..) ->
      Some(helper_step(st, iter_h))
    types.WrapForValidIteratorNext,
      SObject(kind: types.WrapForValidIteratorObj(record:), ..)
    -> Some(iterator_step_value(st, record))
    _, _ -> None
  }
}

// by name, since it reaches this module through what it imports
@external(erlang, "arc@rt@builtins@regexp_symbol", "unwatched_step")
fn match_all_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> Option(#(Option(JsVal), Agent))

/// what the iterator helper gives next. By name, since the helpers are built on this
@external(erlang, "arc_rt_helper_steps_ffi", "step")
pub fn helper_step(st: Agent, helper_h: Handle) -> #(Option(JsVal), Agent)

@external(erlang, "arc@rt@builtins@iterator", "helper_rest")
fn helper_rest(st: Agent, helper_h: Handle) -> Option(#(List(JsVal), Agent))

fn array_iterator_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> Option(#(Option(JsVal), Agent)) {
  case cell {
    SObject(kind: types.ArrayIterator(target:, index:, kind:), ..)
      if index >= 0
    ->
      case rt_store.cell_get(st, target) {
        SObject(kind: ArrayObj(length:), ..) if index >= length ->
          Some(#(
            None,
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: types.ArrayIterator(target:, index: -1, kind:),
              ),
            ),
          ))
        SObject(kind: ArrayObj(_), ..) -> {
          let out = case kind {
            types.ArrayIterKeys -> Some(#(mk_int(index), st))
            types.ArrayIterValues ->
              case elements.own_element(st, mk_object(target), index) {
                elements.Hit(v) -> Some(#(v, st))
                elements.Miss -> None
              }
            types.ArrayIterEntries ->
              case elements.own_element(st, mk_object(target), index) {
                elements.Hit(v) ->
                  Some(rt_obj.new_array(st, [mk_int(index), v]))
                elements.Miss -> None
              }
          }
          use #(v, st) <- option.map(out)
          let st =
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: types.ArrayIterator(target:, index: index + 1, kind:),
              ),
            )
          #(Some(v), st)
        }
        _ -> None
      }
    _ -> None
  }
}

pub fn map_iterator_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> #(Option(JsVal), Agent) {
  case cell {
    SObject(kind: MapIterator(target:, index:, kind:), ..) if index >= 0 -> {
      let step = case rt_store.cell_get(st, target) {
        SObject(kind: MapObj(entries:), ..) ->
          ordered_entries.next_from(entries, index)
        _ -> None
      }
      case step {
        None -> #(
          None,
          rt_store.cell_set(
            st,
            iter_h,
            SObject(..cell, kind: MapIterator(target:, index: -1, kind:)),
          ),
        )
        Some(#(next_cursor, mk, v)) -> {
          let #(out, st) = case kind {
            MapIterKeys -> #(map_key_to_js(mk), st)
            MapIterValues -> #(v, st)
            MapIterEntries -> rt_obj.new_array(st, [map_key_to_js(mk), v])
          }
          let st =
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: MapIterator(target:, index: next_cursor, kind:),
              ),
            )
          #(Some(out), st)
        }
      }
    }
    _ -> #(None, st)
  }
}

pub fn set_iterator_step(
  st: Agent,
  iter_h: Handle,
  cell: Cell,
) -> #(Option(JsVal), Agent) {
  case cell {
    SObject(kind: SetIterator(target:, index:, kind:), ..) if index >= 0 -> {
      let step = case rt_store.cell_get(st, target) {
        SObject(kind: SetObj(entries:), ..) ->
          ordered_entries.next_from(entries, index)
        _ -> None
      }
      case step {
        None -> #(
          None,
          rt_store.cell_set(
            st,
            iter_h,
            SObject(..cell, kind: SetIterator(target:, index: -1, kind:)),
          ),
        )
        Some(#(next_cursor, _mk, v)) -> {
          let #(out, st) = case kind {
            SetIterValues -> #(v, st)
            SetIterEntries -> rt_obj.new_array(st, [v, v])
          }
          let st =
            rt_store.cell_set(
              st,
              iter_h,
              SObject(
                ..cell,
                kind: SetIterator(target:, index: next_cursor, kind:),
              ),
            )
          #(Some(out), st)
        }
      }
    }
    _ -> #(None, st)
  }
}

pub fn string_iterator_step(
  st: Agent,
  h: Handle,
  cell: Cell,
) -> #(Option(JsVal), Agent) {
  case cell {
    SObject(kind: StringIterator(source:, index:), ..) if index >= 0 ->
      case utf8.char_at_offset(source, index) {
        None -> #(
          None,
          rt_store.cell_set(
            st,
            h,
            SObject(..cell, kind: StringIterator(source:, index: -1)),
          ),
        )
        Some(#(ch, next)) -> #(
          Some(mk_string(ch)),
          rt_store.cell_set(
            st,
            h,
            SObject(..cell, kind: StringIterator(source:, index: next)),
          ),
        )
      }
    _ -> #(None, st)
  }
}

pub type ReturnCall {
  NoReturnMethod
  Returned(JsVal)
}

// §7.4.11 steps 3-4, throws are caught not propagated
pub fn call_return(
  st: Agent,
  obj: JsVal,
) -> #(Result(ReturnCall, JsVal), Agent) {
  let #(get_c, st) =
    rt_call.try_run(st, fn(st) { rt_obj.get_prop(st, obj, names.return) })
  case get_c {
    ThrowCompletion(e) -> #(Error(e), st)
    NormalCompletion(ret_fn) ->
      case classify(ret_fn) {
        KUndef | KNull -> #(Ok(NoReturnMethod), st)
        _ ->
          case is_callable(st, ret_fn) {
            False -> {
              let #(e, st) =
                rt_val.new_error(
                  st,
                  TypeError,
                  "iterator.return is not a function",
                )
              #(Error(e), st)
            }
            True ->
              case try_call(st, ret_fn, obj, []) {
                #(NormalCompletion(v), st) -> #(Ok(Returned(v)), st)
                #(ThrowCompletion(e), st) -> #(Error(e), st)
              }
          }
      }
  }
}

// original error wins over close errors
pub fn close_and_throw(
  st: Agent,
  obj: JsVal,
  original: JsVal,
) -> #(JsVal, Agent) {
  let #(_ignored, st) = call_return(st, obj)
  #(original, st)
}

pub fn close_throw(st: Agent, obj: JsVal, original: JsVal) -> a {
  let #(thrown, st) = close_and_throw(st, obj, original)
  rt_store.throw(st, thrown)
}

pub fn close_throw_type(st: Agent, obj: JsVal, msg: String) -> a {
  let #(err, st) = rt_val.new_error(st, TypeError, msg)
  close_throw(st, obj, err)
}

// §7.4.11 normal completion
pub fn iterator_close_normal(st: Agent, obj: JsVal) -> Agent {
  case call_return(st, obj) {
    #(Ok(NoReturnMethod), st) -> st
    #(Ok(Returned(v)), st) ->
      case rt_val.is_object(v) {
        True -> st
        False ->
          rt_val.throw_type_error(st, "Iterator return result is not an object")
      }
    #(Error(thrown), st) -> rt_store.throw(st, thrown)
  }
}

// on throw, close iter then rethrow the original
pub fn or_close(
  st: Agent,
  iter: JsVal,
  body: fn(Agent) -> #(b, Agent),
  cont: fn(b, Agent) -> #(a, Agent),
) -> #(a, Agent) {
  case rt_call.try_run(st, body) {
    #(NormalCompletion(v), st) -> cont(v, st)
    #(ThrowCompletion(thrown), st) -> close_throw(st, iter, thrown)
  }
}

type EntrySink =
  fn(Agent, JsVal, JsVal) -> Agent

// §24.1.1.2
pub fn add_entries_with_sink(
  st: Agent,
  target: JsVal,
  iterable: JsVal,
  add_entry: EntrySink,
) -> #(JsVal, Agent) {
  let #(rec, st) = get_iterator_sync(st, iterable)
  let next = stepper(st, rec)
  add_entries_with_sink_loop(st, target, rec, next, add_entry, rt_gc.watch(st))
}

// throws from next, done or value skip close. throws from entry reads or the sink close first
fn add_entries_with_sink_loop(
  st: Agent,
  target: JsVal,
  rec: IteratorRecord,
  next: Stepper,
  add_entry: EntrySink,
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case next(st) {
    #(None, st) -> #(target, st)
    #(Some(entry), st) -> {
      case rt_val.is_object(entry) {
        True -> {
          use #(k, v), st <- key_and_value(st, rec.iterator, entry)
          use Nil, st <- or_close(st, rec.iterator, fn(st) {
            #(Nil, add_entry(st, k, v))
          })
          let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
          add_entries_with_sink_loop(st, target, rec, next, add_entry, watch)
        }
        False ->
          close_throw_type(
            st,
            rec.iterator,
            "Iterator value "
              <> rt_val.type_of(st, entry)
              <> " is not an entry object",
          )
      }
    }
  }
}

fn key_and_value(
  st: Agent,
  iter: JsVal,
  entry: JsVal,
  cont: fn(#(JsVal, JsVal), Agent) -> #(a, Agent),
) -> #(a, Agent) {
  case elements.own_element(st, entry, 0), elements.own_element(st, entry, 1) {
    elements.Hit(k), elements.Hit(v) -> cont(#(k, v), st)
    _, _ -> {
      use k, st <- or_close(st, iter, rt_obj.get_prop(_, entry, Index(0)))
      use v, st <- or_close(st, iter, rt_obj.get_prop(_, entry, Index(1)))
      cont(#(k, v), st)
    }
  }
}

pub fn add_entries_from_iterable(
  st: Agent,
  target: JsVal,
  iterable: JsVal,
  adder: JsVal,
) -> #(JsVal, Agent) {
  let add = rt_call.prepare_call(st, adder, target)
  use st, k, v <- add_entries_with_sink(st, target, iterable)
  let #(_, st) = add(st, [k, v])
  st
}

// drains values into a set or weakset constructor
pub fn add_values_from_iterable(
  st: Agent,
  target: JsVal,
  iterable: JsVal,
  adder: JsVal,
) -> #(JsVal, Agent) {
  let #(rec, st) = get_iterator_sync(st, iterable)
  let add = rt_call.prepare_call(st, adder, target)
  let next = stepper(st, rec)
  add_values_from_iterable_loop(st, target, rec, next, add, rt_gc.watch(st))
}

fn add_values_from_iterable_loop(
  st: Agent,
  target: JsVal,
  rec: IteratorRecord,
  next: Stepper,
  add: elements.Callback,
  watch: rt_gc.Watch,
) -> #(JsVal, Agent) {
  case next(st) {
    #(None, st) -> #(target, st)
    #(Some(v), st) -> {
      use _add_result, st <- or_close(st, rec.iterator, add(_, [v]))
      let #(watch, st) = rt_gc.between_calls(st, watch, held: [], count: 0)
      add_values_from_iterable_loop(st, target, rec, next, add, watch)
    }
  }
}

// §27.5.3.8 steps 7.a.iii-v, the value of a result that says its iterator is done.
// None is for one that yield* hands on without a look at its value
pub fn read_delegated(st: Agent, result: JsVal) -> #(Option(JsVal), Agent) {
  use done, st <- read_done(st, result)
  case done {
    True -> {
      let #(v, st) = rt_obj.get_prop(st, result, names.value)
      #(Some(v), st)
    }
    False -> #(None, st)
  }
}

// §7.4.5 + §7.4.6, always reads value
pub fn read_iter_result(st: Agent, res: JsVal) -> #(#(Bool, JsVal), Agent) {
  case rt_val.is_object(res) {
    True -> {
      let #(done, st) = rt_obj.get_prop(st, res, names.done)
      let #(val, st) = rt_obj.get_prop(st, res, names.value)
      #(#(rt_val.to_boolean(done), val), st)
    }
    False -> rt_val.throw_type_error(st, "Iterator result is not an object")
  }
}
