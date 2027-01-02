//// What `for await` goes by (§14.7.5.6, §27.1.6). A step of the engine's own iterators
//// makes no promise and no result object, since the loop is all that would see them.
//// The coroutine tells what it waits for in the place of a promise (LoopWait), and gets
//// a LoopStep for it

import arc/bytecode/names
import arc/internal/unsafe
import arc/rt/async as rt_async
import arc/rt/builtins/async_from_sync
import arc/rt/builtins/iter_protocol
import arc/rt/call.{NormalCompletion, ThrowCompletion} as rt_call
import arc/rt/iteration
import arc/rt/lang as rt_lang
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Handle, type IteratorRecord, type JsVal, type LoopStep,
  type LoopWait, AsyncGeneratorObj, IteratorRecord, KHandle, KNull, KUndef,
  LoopAsks, LoopThrew, LoopValue, SObject, classify, mk_object,
}
import arc/rt/val as rt_val
import gleam/bool
import gleam/option.{type Option, None, Some}

/// what the loop keeps, on the stack alone
pub type LoopIterator {
  /// any other iterator
  Iterator(record: IteratorRecord)
  /// an async generator, whose next is the one they are born with
  OwnGenerator(iterator: Handle, cell: Handle)
  /// a sync iterator, as the record that rt/lang steps
  FromSync(record: JsVal)
}

/// §7.4.3 getiterator async
pub fn start(st: Agent, iterable: JsVal) -> #(LoopIterator, Agent) {
  let #(method, st) = rt_obj.get_prop(st, iterable, names.symbol_async_iterator)
  case classify(method) {
    KUndef | KNull -> {
      let #(record, st) = start_sync(st, iterable)
      #(FromSync(record:), st)
    }
    _ -> {
      let #(iterator, st) = rt_call.call(st, method, iterable, [])
      let #(record, st) =
        iter_protocol.get_iterator_direct(
          st,
          iterator,
          "Result of the Symbol.asyncIterator method is not an object",
        )
      #(loop_iterator(st, record), st)
    }
  }
}

fn start_sync(st: Agent, iterable: JsVal) -> #(JsVal, Agent) {
  let #(started, st) = rt_lang.quick_start(st, iterable)
  case started {
    Some(record) -> #(record, st)
    None -> {
      let #(method, st) = rt_obj.get_prop(st, iterable, names.symbol_iterator)
      case rt_val.is_callable(st, method) {
        False -> {
          let ty = rt_val.type_of(st, iterable)
          rt_val.throw_type_error(st, ty <> " is not async iterable")
        }
        True -> {
          let #(record, st) =
            iter_protocol.get_iterator_from_method(st, iterable, method)
          #(unsafe.coerce(record), st)
        }
      }
    }
  }
}

fn loop_iterator(st: Agent, record: IteratorRecord) -> LoopIterator {
  let own = case classify(record.iterator) {
    KHandle(iterator) ->
      case rt_store.cell_get(st, iterator) {
        SObject(kind: AsyncGeneratorObj(data:), ..) ->
          case Some(record.next_method) == next_as_made(st) {
            True -> Some(OwnGenerator(iterator:, cell: data))
            False -> None
          }
        _ -> None
      }
    _ -> None
  }
  option.unwrap(own, Iterator(record))
}

// that of this realm, whose promises the loop would await without a turn in between
fn next_as_made(st: Agent) -> Option(JsVal) {
  case rt_store.cell_get(st, st.realm.async_gen.prototype) {
    SObject(props:, ..) -> {
      let next = prop_map.data_value(props, names.next)
      case option.map(next, is_engine_next(st, _)) {
        Some(True) -> next
        Some(False) | None -> None
      }
    }
    _ -> None
  }
}

fn is_engine_next(st: Agent, next: JsVal) -> Bool {
  case classify(next) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(
          kind: types.NativeFn(
            token: types.GeneratorN(types.AsyncGeneratorNext),
            ..,
          ),
          ..,
        ) -> True
        _ -> False
      }
    _ -> False
  }
}

/// has iterator make its next step. Gives what to await for it, and the iterator then
pub fn step(
  st: Agent,
  iterator: LoopIterator,
) -> #(#(JsVal, LoopIterator), Agent) {
  case iterator {
    Iterator(IteratorRecord(iterator: this, next_method:)) -> {
      let #(result, st) = rt_call.call(st, next_method, this, [])
      #(#(result, iterator), st)
    }
    OwnGenerator(iterator: _, cell:) -> #(
      #(waits(LoopAsks(cell)), iterator),
      st,
    )
    FromSync(record:) ->
      case rt_call.try_run(st, step_sync(_, record)) {
        #(NormalCompletion(#(done, value, record)), st) -> {
          let wait = LoopValue(done:, value:, iterator: record)
          #(#(waits(wait), FromSync(record:)), st)
        }
        #(ThrowCompletion(reason), st) -> #(
          #(waits(LoopThrew(reason:)), iterator),
          st,
        )
      }
  }
}

fn waits(wait: LoopWait) -> JsVal {
  unsafe.coerce(wait)
}

// unlike a sync loop, this one wants what a generator returned
fn step_sync(st: Agent, record: JsVal) -> #(#(Bool, JsVal, JsVal), Agent) {
  use <- bool.lazy_guard(rt_lang.is_array_iter(record), fn() {
    rt_lang.for_of_next(st, record)
  })
  case rt_lang.record_parts(st, record) {
    None -> rt_lang.for_of_next(st, record)
    Some(IteratorRecord(iterator:, next_method:)) ->
      case iteration.iter_step(st, record) {
        iteration.Advanced(done:, value:, st:) -> #(#(done, value, record), st)
        iteration.PairAdvanced(key:, value:, st:) -> {
          let #(pair, st) = rt_obj.new_array(st, [key, value])
          #(#(False, pair, record), st)
        }
        iteration.ResumeGenerator(..)
        | iteration.StepHelper(..)
        | iteration.IterMiss -> {
          let #(result, st) = rt_call.call(st, next_method, iterator, [])
          let #(#(done, value), st) = iter_protocol.read_iter_result(st, result)
          #(#(done, value, record), st)
        }
      }
  }
}

/// whether that was all, and the value. got is what the loop waited for came to
pub fn take(st: Agent, got: JsVal) -> #(#(Bool, JsVal), Agent) {
  case as_step(got) {
    Some(types.LoopStep(done:, value:)) -> #(#(done, value), st)
    None -> iter_protocol.read_step(st, got)
  }
}

@external(erlang, "arc_rt_async_ffi", "loop_step")
fn as_step(got: JsVal) -> Option(LoopStep)

/// the iterator as an object, which closing it takes
pub fn object(st: Agent, iterator: LoopIterator) -> #(JsVal, Agent) {
  case iterator {
    Iterator(record:) -> #(record.iterator, st)
    OwnGenerator(iterator:, cell: _) -> #(mk_object(iterator), st)
    FromSync(record:) -> {
      let #(sync, st) = sync_record(st, record)
      let #(wrapped, st) = iter_protocol.create_async_from_sync(st, sync)
      #(wrapped.iterator, st)
    }
  }
}

fn sync_record(st: Agent, record: JsVal) -> #(IteratorRecord, Agent) {
  let #(record, st) = rt_lang.materialize_record(st, record)
  let assert Some(sync) = rt_lang.record_parts(st, record)
    as "async_loop: not the record of an iterator"
  #(sync, st)
}

// §27.1.6.4 step 12, where what closing it throws is of no interest. Called by name from
// rt/async
pub fn close_sync(st: Agent, record: JsVal) -> Agent {
  rt_lang.iter_close(st, record, abrupt: True)
}

/// rt/async's loop_value once awaiting a promise of the engine's may run code. Called by
/// name from arc_rt_async_ffi
pub fn value_any(
  st: Agent,
  context: Handle,
  done: Bool,
  value: JsVal,
  iterator: JsVal,
) -> Agent {
  // nothing closes an iterator that is done, and the record is gone by then
  let #(closes, st) = case done {
    True -> #(None, st)
    False -> {
      let #(sync, st) = sync_record(st, iterator)
      let assert KHandle(h) = classify(sync.iterator)
        as "async_loop: an iterator that is not an object"
      #(Some(h), st)
    }
  }
  let #(promise, st) =
    async_from_sync.promise_of_value(st, value, done:, closes:)
  rt_async.await(st, context, mk_object(promise))
}
