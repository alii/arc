import arc/bytecode/key.{type PropertyKey}
import arc/bytecode/names
import arc/internal/tree_array
import arc/rt/async as rt_async
import arc/rt/builtins/common
import arc/rt/builtins/helpers.{first_arg_or_undefined, two_args_or_undefined}
import arc/rt/builtins/iter_protocol.{
  close_and_throw, get_iterator_sync, iterator_step_value,
}
import arc/rt/call.{
  NormalCompletion, ThrowCompletion, call, call_method, construct,
  is_constructor, try_call,
} as rt_call
import arc/rt/elements
import arc/rt/gather
import arc/rt/iteration.{Observable, Plain}
import arc/rt/obj as rt_obj
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type Handle, type IteratorRecord, type JsVal,
  type PromiseKeyedKind, type PromiseNative, ArrayObj, Dense, GatherErrors,
  GatherOutcomes, GatherValues, JInt, KHandle, KeyedFulfilled, KeyedRejected,
  KeyedValue, PromiseAllKeyedStatic, PromiseAllResolveElement,
  PromiseAllSettledElement, PromiseAllSettledKeyedStatic,
  PromiseAllSettledStatic, PromiseAllStatic, PromiseAnyRejectElement,
  PromiseAnyStatic, PromiseCapabilityExecutor, PromiseCatch, PromiseConstructor,
  PromiseFinally, PromiseFinallyFn, PromiseFinallyThrower,
  PromiseFinallyValueThunk, PromiseKeyedElement, PromiseN, PromiseRaceStatic,
  PromiseRejectStatic, PromiseResolveStatic, PromiseThen, PromiseTryStatic,
  PromiseWithResolversStatic, SObject, classify, mk_bool, mk_int, mk_object,
  mk_undefined,
}
import arc/rt/val.{is_callable} as rt_val
import gleam/int
import gleam/list
import gleam/option.{None, Some}

pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
) -> #(BuiltinPair, Agent) {
  let #(proto_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("then", PromiseN(PromiseThen), 2),
      #("catch", PromiseN(PromiseCatch), 1),
      #("finally", PromiseN(PromiseFinally), 1),
    ])
  let #(static_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("resolve", PromiseN(PromiseResolveStatic), 1),
      #("reject", PromiseN(PromiseRejectStatic), 1),
      #("all", PromiseN(PromiseAllStatic), 1),
      #("race", PromiseN(PromiseRaceStatic), 1),
      #("allSettled", PromiseN(PromiseAllSettledStatic), 1),
      #("any", PromiseN(PromiseAnyStatic), 1),
      #("try", PromiseN(PromiseTryStatic), 1),
      #("withResolvers", PromiseN(PromiseWithResolversStatic), 0),
      #("allKeyed", PromiseN(PromiseAllKeyedStatic), 1),
      #("allSettledKeyed", PromiseN(PromiseAllSettledKeyedStatic), 1),
    ])
  let #(bt, st) =
    common.init_type(
      st,
      object_proto,
      fn_proto,
      proto_methods,
      fn(_) { PromiseN(PromiseConstructor) },
      "Promise",
      1,
      static_methods,
    )
  let st = common.add_string_tag(st, bt.prototype, "Promise")
  let st = common.add_species_accessor(st, fn_proto, bt.constructor)
  #(bt, st)
}

pub fn dispatch(
  st: Agent,
  n: PromiseNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case n {
    PromiseConstructor ->
      rt_val.throw_type_error(st, "Promise constructor requires 'new'")
    PromiseThen -> then(st, this, args)
    PromiseCatch -> {
      let on_rejected = first_arg_or_undefined(args)
      use <- option.lazy_unwrap(rt_async.quick_catch(st, this, on_rejected))
      call_method(st, this, names.then, [
        mk_undefined(),
        on_rejected,
      ])
    }
    PromiseFinally -> finally(st, this, args)
    PromiseResolveStatic -> resolve_static(st, this, args)
    PromiseRejectStatic -> reject_static(st, this, args)
    PromiseAllStatic -> combinator(st, this, args, AllCombinator)
    PromiseRaceStatic -> combinator(st, this, args, RaceCombinator)
    PromiseAllSettledStatic -> combinator(st, this, args, AllSettledCombinator)
    PromiseAnyStatic -> combinator(st, this, args, AnyCombinator)
    PromiseTryStatic -> try_static(st, this, args)
    PromiseWithResolversStatic -> with_resolvers(st, this)
    PromiseAllKeyedStatic -> keyed_combinator(st, this, args, settled: False)
    PromiseAllSettledKeyedStatic ->
      keyed_combinator(st, this, args, settled: True)
    PromiseCapabilityExecutor(resolve_box:, reject_box:) ->
      capability_executor(st, resolve_box, reject_box, args)
    PromiseAllResolveElement(
      index:,
      remaining:,
      values:,
      already_called:,
      resolve:,
    ) ->
      all_element(st, args, index, remaining, values, already_called, resolve)
    PromiseAllSettledElement(
      fulfilled:,
      index:,
      remaining:,
      values:,
      already_called:,
      resolve:,
    ) ->
      all_settled_element(
        st,
        args,
        fulfilled,
        index,
        remaining,
        values,
        already_called,
        resolve,
      )
    PromiseAnyRejectElement(
      index:,
      remaining:,
      errors:,
      already_called:,
      reject:,
    ) ->
      any_reject_element(
        st,
        args,
        index,
        remaining,
        errors,
        already_called,
        reject,
      )
    PromiseKeyedElement(
      kind:,
      index:,
      remaining:,
      keys:,
      values:,
      already_called:,
      resolve:,
    ) ->
      keyed_element(
        st,
        args,
        kind,
        index,
        remaining,
        keys,
        values,
        already_called,
        resolve,
      )
    PromiseFinallyFn(rejecting:, on_finally:, constructor:) ->
      finally_wrapper(st, args, rejecting, on_finally, constructor)
    PromiseFinallyValueThunk(value:) -> #(value, st)
    PromiseFinallyThrower(reason:) -> rt_store.throw(st, reason)
  }
}

pub fn dispatch_construct(
  st: Agent,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  let executor = first_arg_or_undefined(args)
  case is_callable(st, executor) {
    False -> rt_val.throw_type_error(st, "Promise resolver is not a function")
    True -> {
      let #(proto, st) =
        rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
          r.promise.prototype
        })
      let #(promise_h, st) = rt_async.new_promise_with_proto(st, proto)
      let #(rt_async.ResolvingFunctions(resolve_h, reject_h), st) =
        rt_async.alloc_resolving_fns(st, promise_h)
      let resolve = mk_object(resolve_h)
      let reject = mk_object(reject_h)
      let #(outcome, st) =
        try_call(st, executor, mk_undefined(), [resolve, reject])
      let st = case outcome {
        NormalCompletion(_) -> st
        ThrowCompletion(e) -> {
          let #(_, st) = call(st, reject, mk_undefined(), [e])
          st
        }
      }
      #(promise_h, st)
    }
  }
}

fn then(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  use <- option.lazy_unwrap(rt_async.quick_then(st, this, args))
  let #(on_fulfilled, on_rejected) = two_args_or_undefined(args)
  let promise_h = require_promise(st, this)
  let #(c, st) = species_constructor(st, this)
  case c == mk_object(st.realm.promise.constructor) {
    True -> {
      let #(child, st) =
        rt_async.promise_then(st, promise_h, on_fulfilled, on_rejected)
      #(mk_object(child), st)
    }
    False -> {
      let #(cap, st) = new_capability_from_constructor(st, c)
      let st =
        rt_async.perform_then(
          st,
          promise_h,
          on_fulfilled,
          on_rejected,
          cap.resolve,
          cap.reject,
        )
      #(cap.promise, st)
    }
  }
}

fn finally(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let on_finally = first_arg_or_undefined(args)
  use <- option.lazy_unwrap(rt_async.quick_finally(st, this, on_finally))
  case classify(this) {
    KHandle(_) -> Nil
    _ ->
      rt_val.throw_type_error(
        st,
        "Promise.prototype.finally called on non-object",
      )
  }
  let #(c, st) = species_constructor(st, this)
  let #(then_finally, catch_finally, st) = case is_callable(st, on_finally) {
    False -> #(on_finally, on_finally, st)
    True -> {
      let #(tf, st) =
        common.alloc_native_closure(
          st,
          PromiseN(PromiseFinallyFn(
            rejecting: False,
            on_finally:,
            constructor: c,
          )),
          1,
        )
      let #(cf, st) =
        common.alloc_native_closure(
          st,
          PromiseN(PromiseFinallyFn(
            rejecting: True,
            on_finally:,
            constructor: c,
          )),
          1,
        )
      #(tf, cf, st)
    }
  }
  call_method(st, this, names.then, [
    then_finally,
    catch_finally,
  ])
}

fn finally_wrapper(
  st: Agent,
  args: List(JsVal),
  rejecting rejecting: Bool,
  on_finally on_finally: JsVal,
  constructor constructor: JsVal,
) -> #(JsVal, Agent) {
  let original = first_arg_or_undefined(args)
  let #(result, st) = call(st, on_finally, mk_undefined(), [])
  let #(p, st) = promise_resolve(st, constructor, result)
  let #(handler, st) = case rejecting {
    False ->
      common.alloc_native_closure(
        st,
        PromiseN(PromiseFinallyValueThunk(original)),
        0,
      )
    True ->
      common.alloc_native_closure(
        st,
        PromiseN(PromiseFinallyThrower(original)),
        0,
      )
  }
  call_method(st, p, names.then, [handler])
}

fn resolve_static(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let val = first_arg_or_undefined(args)
  case classify(this) {
    KHandle(_) -> promise_resolve(st, this, val)
    _ -> rt_val.throw_type_error(st, "Promise.resolve called on non-object")
  }
}

fn promise_resolve(st: Agent, c: JsVal, x: JsVal) -> #(JsVal, Agent) {
  case rt_async.as_promise(st, x) {
    Some(_) -> {
      let #(ctor, st) = rt_obj.get_prop(st, x, names.constructor)
      case ctor == c {
        True -> #(x, st)
        False -> resolve_with_constructor(st, c, x)
      }
    }
    None -> resolve_with_constructor(st, c, x)
  }
}

fn resolve_with_constructor(
  st: Agent,
  c: JsVal,
  val: JsVal,
) -> #(JsVal, Agent) {
  case c == mk_object(st.realm.promise.constructor) {
    True -> {
      let #(h, st) = rt_async.new_promise(st)
      #(mk_object(h), rt_async.promise_resolve(st, h, val))
    }
    False -> {
      let #(cap, st) = new_capability_from_constructor(st, c)
      let #(_, st) = call(st, cap.resolve, mk_undefined(), [val])
      #(cap.promise, st)
    }
  }
}

fn reject_static(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  promise_reject(st, this, first_arg_or_undefined(args))
}

fn promise_reject(st: Agent, c: JsVal, reason: JsVal) -> #(JsVal, Agent) {
  case c == mk_object(st.realm.promise.constructor) {
    True -> {
      let #(h, st) = rt_async.new_promise(st)
      #(mk_object(h), rt_async.promise_reject(st, h, reason))
    }
    False -> {
      let #(cap, st) = new_capability_from_constructor(st, c)
      let #(_, st) = call(st, cap.reject, mk_undefined(), [reason])
      #(cap.promise, st)
    }
  }
}

// §27.2.4.8
fn try_static(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(_) -> {
      let #(callback, rest) = case args {
        [callback, ..rest] -> #(callback, rest)
        [] -> #(mk_undefined(), [])
      }
      case try_call(st, callback, mk_undefined(), rest) {
        #(NormalCompletion(v), st) -> promise_resolve(st, this, v)
        #(ThrowCompletion(e), st) -> promise_reject(st, this, e)
      }
    }
    _ -> rt_val.throw_type_error(st, "Promise.try called on non-object")
  }
}

// §27.2.4.9
fn with_resolvers(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let #(cap, st) = new_capability_from_constructor(st, this)
  let #(obj_h, st) =
    common.alloc_plain_object(st, st.realm.object.prototype, [
      #("promise", cap.promise),
      #("resolve", cap.resolve),
      #("reject", cap.reject),
    ])
  #(mk_object(obj_h), st)
}

type CombinatorKind {
  AllCombinator
  RaceCombinator
  AllSettledCombinator
  AnyCombinator
}

fn combinator(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  kind: CombinatorKind,
) -> #(JsVal, Agent) {
  let iterable = first_arg_or_undefined(args)
  use <- without_functions(st, this, iterable, kind)
  let #(cap, st) = new_capability_from_constructor(st, this)
  let #(outcome, st) =
    rt_call.try_run(st, fn(st) {
      let #(promise_resolve, st) = get_promise_resolve(st, this)
      let #(rec, st) = get_iterator_sync(st, iterable)
      // tracks whether the iterator still needs closing
      let #(open_h, st) = rt_store.box_new(st, mk_bool(True))
      let #(loop_outcome, st) =
        rt_call.try_run(st, fn(st) {
          perform_combinator(st, rec, this, cap, promise_resolve, kind, open_h)
        })
      case loop_outcome {
        NormalCompletion(v) -> #(v, st)
        ThrowCompletion(e) ->
          case rt_store.box_get(st, open_h) == mk_bool(True) {
            True -> {
              let #(e, st) = close_and_throw(st, rec.iterator, e)
              rt_store.throw(st, e)
            }
            False -> rt_store.throw(st, e)
          }
      }
    })
  let st = case outcome {
    NormalCompletion(_) -> st
    ThrowCompletion(e) -> {
      let #(_, st) = call(st, cap.reject, mk_undefined(), [e])
      st
    }
  }
  #(cap.promise, st)
}

// nobody can tell when everything that would be called is the engine's own
fn without_functions(
  st: Agent,
  this: JsVal,
  iterable: JsVal,
  kind: CombinatorKind,
  otherwise: fn() -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  let constructor = st.realm.promise.constructor
  let resolve = PromiseN(PromiseResolveStatic)
  let promises = case
    this == mk_object(constructor),
    iteration.engine_method(st, constructor, names.resolve, resolve),
    rt_async.intrinsic_then(st)
  {
    True, Some(_), Some(_) -> iteration.values(st, iterable)
    _, _, _ -> Observable
  }
  case promises {
    Plain(values:, st:) ->
      case list.all(values, is_settled_by_engine(st, _)) {
        True -> {
          let #(promise, st) = rt_async.new_promise(st)
          #(mk_object(promise), combine_directly(st, kind, promise, values))
        }
        False -> otherwise()
      }
    Observable -> otherwise()
  }
}

fn combine_directly(
  st: Agent,
  kind: CombinatorKind,
  promise: Handle,
  values: List(JsVal),
) -> Agent {
  case kind {
    AllCombinator -> rt_async.gather(st, GatherValues, promise, values)
    AllSettledCombinator -> rt_async.gather(st, GatherOutcomes, promise, values)
    AnyCombinator -> rt_async.gather(st, GatherErrors, promise, values)
    RaceCombinator -> rt_async.race(st, promise, values)
  }
}

fn is_settled_by_engine(st: Agent, value: JsVal) -> Bool {
  case classify(value) {
    KHandle(h) -> rt_async.is_plain(st, h)
    _ -> True
  }
}

fn perform_combinator(
  st: Agent,
  rec: IteratorRecord,
  c: JsVal,
  cap: Capability,
  promise_resolve: JsVal,
  kind: CombinatorKind,
  open_h: Handle,
) -> #(JsVal, Agent) {
  let realm = st.realm
  case kind {
    RaceCombinator ->
      combinator_loop(
        st,
        rec,
        c,
        promise_resolve,
        open_h,
        0,
        fn(st, _i) { #(cap.resolve, cap.reject, st) },
        fn(st) { #(mk_undefined(), st) },
      )
    AllCombinator -> {
      let #(values_h, st) = alloc_empty_array(st, realm.array.prototype)
      let #(remaining_h, st) = alloc_counter(st)
      combinator_loop(
        st,
        rec,
        c,
        promise_resolve,
        open_h,
        0,
        fn(st, i) {
          let st = set_array_element(st, values_h, i, mk_undefined())
          let #(already_called, st) = rt_store.box_new(st, mk_bool(False))
          let #(resolve_fn, st) =
            common.alloc_native_closure(
              st,
              PromiseN(PromiseAllResolveElement(
                index: i,
                remaining: remaining_h,
                values: values_h,
                already_called:,
                resolve: cap.resolve,
              )),
              1,
            )
          let st = increment_counter(st, remaining_h)
          #(resolve_fn, cap.reject, st)
        },
        fn(st) { final_resolve_values(st, remaining_h, values_h, cap.resolve) },
      )
    }
    AllSettledCombinator -> {
      let #(values_h, st) = alloc_empty_array(st, realm.array.prototype)
      let #(remaining_h, st) = alloc_counter(st)
      combinator_loop(
        st,
        rec,
        c,
        promise_resolve,
        open_h,
        0,
        fn(st, i) {
          let st = set_array_element(st, values_h, i, mk_undefined())
          let #(already_called, st) = rt_store.box_new(st, mk_bool(False))
          let #(resolve_fn, st) =
            common.alloc_native_closure(
              st,
              PromiseN(PromiseAllSettledElement(
                fulfilled: True,
                index: i,
                remaining: remaining_h,
                values: values_h,
                already_called:,
                resolve: cap.resolve,
              )),
              1,
            )
          let #(reject_fn, st) =
            common.alloc_native_closure(
              st,
              PromiseN(PromiseAllSettledElement(
                fulfilled: False,
                index: i,
                remaining: remaining_h,
                values: values_h,
                already_called:,
                resolve: cap.resolve,
              )),
              1,
            )
          let st = increment_counter(st, remaining_h)
          #(resolve_fn, reject_fn, st)
        },
        fn(st) { final_resolve_values(st, remaining_h, values_h, cap.resolve) },
      )
    }
    AnyCombinator -> {
      let #(errors_h, st) = alloc_empty_array(st, realm.array.prototype)
      let #(remaining_h, st) = alloc_counter(st)
      combinator_loop(
        st,
        rec,
        c,
        promise_resolve,
        open_h,
        0,
        fn(st, i) {
          let st = set_array_element(st, errors_h, i, mk_undefined())
          let #(already_called, st) = rt_store.box_new(st, mk_bool(False))
          let #(reject_fn, st) =
            common.alloc_native_closure(
              st,
              PromiseN(PromiseAnyRejectElement(
                index: i,
                remaining: remaining_h,
                errors: errors_h,
                already_called:,
                reject: cap.reject,
              )),
              1,
            )
          let st = increment_counter(st, remaining_h)
          #(cap.resolve, reject_fn, st)
        },
        fn(st) { final_reject_aggregate(st, remaining_h, errors_h, cap.reject) },
      )
    }
  }
}

fn combinator_loop(
  st: Agent,
  rec: IteratorRecord,
  c: JsVal,
  promise_resolve: JsVal,
  open_h: Handle,
  index: Int,
  make_handlers: fn(Agent, Int) -> #(JsVal, JsVal, Agent),
  on_done: fn(Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  // §7.4.8 abrupt during step means no close
  let st = rt_store.box_set(st, open_h, mk_bool(False))
  let #(step, st) = iterator_step_value(st, rec)
  case step {
    None -> on_done(st)
    Some(v) -> {
      let st = rt_store.box_set(st, open_h, mk_bool(True))
      let #(next_promise, st) = call(st, promise_resolve, c, [v])
      let #(on_fulfilled, on_rejected, st) = make_handlers(st, index)
      let #(_, st) =
        call_method(st, next_promise, names.then, [
          on_fulfilled,
          on_rejected,
        ])
      combinator_loop(
        st,
        rec,
        c,
        promise_resolve,
        open_h,
        index + 1,
        make_handlers,
        on_done,
      )
    }
  }
}

fn final_resolve_values(
  st: Agent,
  remaining_h: Handle,
  values_h: Handle,
  resolve: JsVal,
) -> #(JsVal, Agent) {
  let #(is_zero, st) = decrement_counter(st, remaining_h)
  case is_zero {
    False -> #(mk_undefined(), st)
    True -> call(st, resolve, mk_undefined(), [mk_object(values_h)])
  }
}

fn final_reject_aggregate(
  st: Agent,
  remaining_h: Handle,
  errors_h: Handle,
  reject: JsVal,
) -> #(JsVal, Agent) {
  let #(is_zero, st) = decrement_counter(st, remaining_h)
  case is_zero {
    False -> #(mk_undefined(), st)
    True -> {
      let #(err, st) = gather.aggregate_error(st, mk_object(errors_h))
      call(st, reject, mk_undefined(), [err])
    }
  }
}

type KeyedLoop {
  KeyedLoop(
    c: JsVal,
    promises: JsVal,
    promises_h: Handle,
    cap: Capability,
    promise_resolve: JsVal,
    settled: Bool,
    keys_h: Handle,
    values_h: Handle,
    remaining_h: Handle,
  )
}

fn keyed_combinator(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  settled settled: Bool,
) -> #(JsVal, Agent) {
  let #(cap, st) = new_capability_from_constructor(st, this)
  let promises = first_arg_or_undefined(args)
  let #(outcome, st) =
    rt_call.try_run(st, fn(st) {
      perform_all_keyed(st, this, promises, cap, settled)
    })
  let st = case outcome {
    NormalCompletion(_) -> st
    ThrowCompletion(e) -> {
      let #(_, st) = call(st, cap.reject, mk_undefined(), [e])
      st
    }
  }
  #(cap.promise, st)
}

fn perform_all_keyed(
  st: Agent,
  c: JsVal,
  promises: JsVal,
  cap: Capability,
  settled settled: Bool,
) -> #(JsVal, Agent) {
  let #(promise_resolve, st) = get_promise_resolve(st, c)
  case classify(promises) {
    KHandle(promises_h) -> {
      let #(all_keys, st) = rt_obj.own_keys(st, promises_h)
      let realm = st.realm
      let #(keys_h, st) = alloc_empty_array(st, realm.array.prototype)
      let #(values_h, st) = alloc_empty_array(st, realm.array.prototype)
      let #(remaining_h, st) = alloc_counter(st)
      let loop =
        KeyedLoop(
          c:,
          promises:,
          promises_h:,
          cap:,
          promise_resolve:,
          settled:,
          keys_h:,
          values_h:,
          remaining_h:,
        )
      perform_all_keyed_loop(st, loop, all_keys, 0)
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "Promise keyed combinator argument must be an object",
      )
  }
}

fn perform_all_keyed_loop(
  st: Agent,
  loop: KeyedLoop,
  all_keys: List(PropertyKey),
  index: Int,
) -> #(JsVal, Agent) {
  case all_keys {
    [] ->
      keyed_final_resolve(
        st,
        loop.remaining_h,
        loop.keys_h,
        loop.values_h,
        loop.cap.resolve,
      )
    [key, ..rest] -> {
      let #(desc, st) = rt_obj.get_own_property(st, loop.promises_h, key)
      let enumerable =
        option.map(desc, types.prop_enumerable) |> option.unwrap(False)
      case enumerable {
        False -> perform_all_keyed_loop(st, loop, rest, index)
        True -> {
          let #(prop_value, st) = rt_obj.get_prop(st, loop.promises, key)
          let st =
            set_array_element(
              st,
              loop.keys_h,
              index,
              rt_obj.object_key_value(key),
            )
          let st = set_array_element(st, loop.values_h, index, mk_undefined())
          let #(next_promise, st) =
            call(st, loop.promise_resolve, loop.c, [prop_value])
          let #(already_called, st) = rt_store.box_new(st, mk_bool(False))
          let element = fn(st, kind) {
            common.alloc_native_closure(
              st,
              PromiseN(PromiseKeyedElement(
                kind:,
                index:,
                remaining: loop.remaining_h,
                keys: loop.keys_h,
                values: loop.values_h,
                already_called:,
                resolve: loop.cap.resolve,
              )),
              1,
            )
          }
          let fulfilled_kind = case loop.settled {
            True -> KeyedFulfilled
            False -> KeyedValue
          }
          let #(on_fulfilled, st) = element(st, fulfilled_kind)
          let #(on_rejected, st) = case loop.settled {
            False -> #(loop.cap.reject, st)
            True -> element(st, KeyedRejected)
          }
          let st = increment_counter(st, loop.remaining_h)
          let #(_, st) =
            call_method(st, next_promise, names.then, [
              on_fulfilled,
              on_rejected,
            ])
          perform_all_keyed_loop(st, loop, rest, index + 1)
        }
      }
    }
  }
}

fn keyed_final_resolve(
  st: Agent,
  remaining_h: Handle,
  keys_h: Handle,
  values_h: Handle,
  resolve: JsVal,
) -> #(JsVal, Agent) {
  let #(is_zero, st) = decrement_counter(st, remaining_h)
  case is_zero {
    False -> #(mk_undefined(), st)
    True -> {
      let #(result_h, st) = create_keyed_result(st, keys_h, values_h)
      call(st, resolve, mk_undefined(), [mk_object(result_h)])
    }
  }
}

fn create_keyed_result(
  st: Agent,
  keys_h: Handle,
  values_h: Handle,
) -> #(Handle, Agent) {
  let keys = read_array_values(st, keys_h)
  let values = read_array_values(st, values_h)
  let #(h, st) = rt_obj.new_object(st, None)
  let st =
    list.zip(keys, values)
    |> list.fold(st, fn(st, kv) {
      let #(k, v) = kv
      case key_of_value(k) {
        Some(key) -> {
          let #(_created, st) =
            rt_obj.define_own_data(
              st,
              h,
              key,
              v,
              writable: True,
              enumerable: True,
              configurable: True,
            )
          st
        }
        None -> st
      }
    })
  #(h, st)
}

fn key_of_value(v: JsVal) -> option.Option(PropertyKey) {
  case classify(v) {
    types.KStr(s) -> Some(key.canonical(s))
    types.KSym(sym) -> Some(key.symbol(sym))
    _ -> None
  }
}

fn all_element(
  st: Agent,
  args: List(JsVal),
  index: Int,
  remaining: Handle,
  values: Handle,
  already_called: Handle,
  resolve: JsVal,
) -> #(JsVal, Agent) {
  use val, st <- with_element_once(st, args, already_called)
  let st = set_array_element(st, values, index, val)
  final_resolve_values(st, remaining, values, resolve)
}

fn all_settled_element(
  st: Agent,
  args: List(JsVal),
  fulfilled fulfilled: Bool,
  index index: Int,
  remaining remaining: Handle,
  values values: Handle,
  already_called already_called: Handle,
  resolve resolve: JsVal,
) -> #(JsVal, Agent) {
  use val, st <- with_element_once(st, args, already_called)
  let #(record, st) = gather.settled_record(st, fulfilled:, value: val)
  let st = set_array_element(st, values, index, record)
  final_resolve_values(st, remaining, values, resolve)
}

fn keyed_element(
  st: Agent,
  args: List(JsVal),
  kind: PromiseKeyedKind,
  index: Int,
  remaining: Handle,
  keys: Handle,
  values: Handle,
  already_called: Handle,
  resolve: JsVal,
) -> #(JsVal, Agent) {
  use val, st <- with_element_once(st, args, already_called)
  let #(stored, st) = case kind {
    KeyedValue -> #(val, st)
    KeyedFulfilled -> gather.settled_record(st, fulfilled: True, value: val)
    KeyedRejected -> gather.settled_record(st, fulfilled: False, value: val)
  }
  let st = set_array_element(st, values, index, stored)
  keyed_final_resolve(st, remaining, keys, values, resolve)
}

fn any_reject_element(
  st: Agent,
  args: List(JsVal),
  index: Int,
  remaining: Handle,
  errors: Handle,
  already_called: Handle,
  reject: JsVal,
) -> #(JsVal, Agent) {
  use reason, st <- with_element_once(st, args, already_called)
  let st = set_array_element(st, errors, index, reason)
  final_reject_aggregate(st, remaining, errors, reject)
}

fn with_element_once(
  st: Agent,
  args: List(JsVal),
  already_called: Handle,
  body: fn(JsVal, Agent) -> #(JsVal, Agent),
) -> #(JsVal, Agent) {
  let js_true = mk_bool(True)
  case rt_store.box_get(st, already_called) == js_true {
    True -> #(mk_undefined(), st)
    False -> {
      let st = rt_store.box_set(st, already_called, js_true)
      body(first_arg_or_undefined(args), st)
    }
  }
}

type Capability {
  Capability(promise: JsVal, resolve: JsVal, reject: JsVal)
}

fn new_capability_from_constructor(
  st: Agent,
  c: JsVal,
) -> #(Capability, Agent) {
  let realm = st.realm
  case c == mk_object(realm.promise.constructor) {
    True -> {
      let #(rt_async.PromiseCapability(p, r, j), st) =
        rt_async.new_promise_capability(st)
      #(
        Capability(
          promise: mk_object(p),
          resolve: mk_object(r),
          reject: mk_object(j),
        ),
        st,
      )
    }
    False -> {
      case is_constructor(st, c) {
        False ->
          rt_val.throw_type_error(
            st,
            "Promise capability requires a constructor",
          )
        True -> {
          let #(resolve_box, st) = rt_store.box_new(st, mk_undefined())
          let #(reject_box, st) = rt_store.box_new(st, mk_undefined())
          let #(executor, st) =
            common.alloc_native_closure(
              st,
              PromiseN(PromiseCapabilityExecutor(resolve_box:, reject_box:)),
              2,
            )
          let #(promise_h, st) = construct(st, c, [executor], c)
          let resolve = rt_store.box_get(st, resolve_box)
          let reject = rt_store.box_get(st, reject_box)
          case is_callable(st, resolve) && is_callable(st, reject) {
            True -> #(
              Capability(promise: mk_object(promise_h), resolve:, reject:),
              st,
            )
            False ->
              rt_val.throw_type_error(
                st,
                "Promise resolve or reject function is not callable",
              )
          }
        }
      }
    }
  }
}

fn capability_executor(
  st: Agent,
  resolve_box: Handle,
  reject_box: Handle,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let already_set =
    rt_store.box_get(st, resolve_box) != mk_undefined()
    || rt_store.box_get(st, reject_box) != mk_undefined()
  case already_set {
    True ->
      rt_val.throw_type_error(
        st,
        "Promise executor has already been invoked with non-undefined arguments",
      )
    False -> {
      let #(resolve, reject) = two_args_or_undefined(args)
      let st = rt_store.box_set(st, resolve_box, resolve)
      let st = rt_store.box_set(st, reject_box, reject)
      #(mk_undefined(), st)
    }
  }
}

fn get_promise_resolve(st: Agent, c: JsVal) -> #(JsVal, Agent) {
  let #(resolve_fn, st) = rt_obj.get_prop(st, c, names.resolve)
  case is_callable(st, resolve_fn) {
    True -> #(resolve_fn, st)
    False -> rt_val.throw_type_error(st, "Promise resolve is not a function")
  }
}

fn species_constructor(st: Agent, o: JsVal) -> #(JsVal, Agent) {
  let default = mk_object(st.realm.promise.constructor)
  case intrinsic_species(st, o) {
    True -> #(default, st)
    False -> species_constructor_generic(st, o, default)
  }
}

fn intrinsic_species(st: Agent, o: JsVal) -> Bool {
  case classify(o) {
    KHandle(h) ->
      rt_async.is_plain(st, h) && common.species_intact(st, st.realm.promise)
    _ -> False
  }
}

fn species_constructor_generic(
  st: Agent,
  o: JsVal,
  default: JsVal,
) -> #(JsVal, Agent) {
  let #(c, st) = rt_obj.get_prop(st, o, names.constructor)
  case classify(c) {
    types.KUndef -> #(default, st)
    KHandle(_) -> {
      let #(s, st) = rt_obj.get_prop(st, c, names.symbol_species)
      case classify(s) {
        types.KUndef | types.KNull -> #(default, st)
        _ ->
          case is_constructor(st, s) {
            True -> #(s, st)
            False ->
              rt_val.throw_type_error(
                st,
                "Promise[Symbol.species] is not a constructor",
              )
          }
      }
    }
    _ -> rt_val.throw_type_error(st, ".constructor is not an object")
  }
}

fn alloc_counter(st: Agent) -> #(Handle, Agent) {
  rt_store.box_new(st, mk_int(1))
}

fn adjust_counter(st: Agent, h: Handle, delta: Int) -> #(Int, Agent) {
  case classify(rt_store.box_get(st, h)) {
    types.KNum(JInt(n)) -> {
      let n2 = n + delta
      #(n2, rt_store.box_set(st, h, mk_int(n2)))
    }
    _ -> panic as "promise combinator counter not an int"
  }
}

fn increment_counter(st: Agent, h: Handle) -> Agent {
  let #(_, st) = adjust_counter(st, h, 1)
  st
}

fn decrement_counter(st: Agent, h: Handle) -> #(Bool, Agent) {
  let #(n, st) = adjust_counter(st, h, -1)
  #(n <= 0, st)
}

fn alloc_empty_array(st: Agent, array_proto: Handle) -> #(Handle, Agent) {
  common.alloc_array(st, [], array_proto)
}

fn set_array_element(
  st: Agent,
  arr_h: Handle,
  index: Int,
  val: JsVal,
) -> Agent {
  rt_store.cell_update(st, arr_h, fn(cell) {
    case cell {
      SObject(kind: ArrayObj(length:), elements:, ..) -> {
        let ta = case elements {
          Dense(t) -> t
          _ -> tree_array.new()
        }
        SObject(
          ..cell,
          kind: ArrayObj(int.max(length, index + 1)),
          elements: Dense(tree_array.set(index, val, ta)),
        )
      }
      other -> other
    }
  })
}

fn read_array_values(st: Agent, arr_h: Handle) -> List(JsVal) {
  case rt_store.cell_get(st, arr_h) {
    SObject(kind: ArrayObj(length:), elements: els, ..) ->
      collect_elements(els, length - 1, [])
    _ -> []
  }
}

fn collect_elements(
  els: types.JsElements,
  i: Int,
  acc: List(JsVal),
) -> List(JsVal) {
  case i < 0 {
    True -> acc
    False -> collect_elements(els, i - 1, [elements.get(els, i), ..acc])
  }
}

fn require_promise(st: Agent, this: JsVal) -> Handle {
  case rt_async.as_promise(st, this) {
    Some(h) -> h
    None ->
      rt_val.throw_type_error(
        st,
        "Promise.prototype.then called on non-promise",
      )
  }
}
