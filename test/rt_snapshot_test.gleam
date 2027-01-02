import arc/bytecode/key.{named}
import arc/engine.{Returned}
import arc/rt/async as rt_async
import arc/rt/builtins/regexp as b_regexp
import arc/rt/lang as rt_lang
import arc/rt/obj as rt_obj
import arc/rt/snapshot.{
  IncompatibleSnapshot, MalformedBinary, SnapshotContainsCompiledCode,
  SnapshotContainsHostJob,
}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, HostJob, JInt, KBool, KHandle, KNum, KStr, RegExpObj, SObject,
  classify, mk_int, mk_string,
}
import gleam/bit_array
import gleam/dict
import gleam/int
import rt_helpers

fn roundtrip(st: Agent) -> Agent {
  let assert Ok(bin) = snapshot.serialize(st)
  let assert Ok(st) = snapshot.deserialize(bin, rt_helpers.quiet_hooks())
  st
}

pub fn roundtrip_keeps_globals_and_properties_test() {
  let st = rt_helpers.agent()
  let st = rt_lang.global_set(st, <<"n">>, mk_int(42))
  let st = rt_lang.global_set(st, <<"s">>, mk_string("hello"))
  let #(obj, st) = rt_obj.new_object_literal(st)
  let #(_, st) = rt_obj.set_prop(st, obj, named("a"), mk_int(1))
  let #(inner, st) = rt_obj.new_object_literal(st)
  let #(_, st) = rt_obj.set_prop(st, inner, named("c"), mk_string("deep"))
  let #(_, st) = rt_obj.set_prop(st, obj, named("b"), inner)
  let st = rt_lang.global_set(st, <<"obj">>, obj)

  let st = roundtrip(st)
  let #(n, st) = rt_helpers.global(st, "n")
  assert classify(n) == KNum(JInt(42))
  let #(s, st) = rt_helpers.global(st, "s")
  assert classify(s) == KStr("hello")
  let #(obj, st) = rt_helpers.global(st, "obj")
  let #(a, st) = rt_helpers.get(st, obj, "a")
  assert classify(a) == KNum(JInt(1))
  let #(b, st) = rt_helpers.get(st, obj, "b")
  let #(c, _st) = rt_helpers.get(st, b, "c")
  assert classify(c) == KStr("deep")
}

pub fn roundtrip_keeps_arrays_test() {
  let st = rt_helpers.agent()
  let #(arr, st) =
    rt_obj.new_array(st, [
      mk_int(10),
      mk_int(20),
      mk_int(30),
    ])
  let st = rt_lang.global_set(st, <<"arr">>, arr)

  let st = roundtrip(st)
  let #(arr, st) = rt_helpers.global(st, "arr")
  let #(len, st) = rt_helpers.get(st, arr, "length")
  assert classify(len) == KNum(JInt(3))
  let #(joined, _st) = rt_helpers.call_method(st, arr, "join", [mk_string("-")])
  assert classify(joined) == KStr("10-20-30")
}

pub fn roundtrip_keeps_object_layouts_test() {
  let assert Ok(#(_, before)) =
    engine.eval(
      engine.new(),
      "var P = class P { #x = 1; constructor() { this.q = 1; this.w = 2 } static has(o) { return #x in o } }
       var make = (n, last) => { const o = {}; for (let i = 0; i < n; i++) o['k' + i] = i; o[last] = n; return o };
       const sym = Symbol('s');
       var kept = [make(3, 'a'), make(3, 'b'), make(30, sym), Object.freeze(make(2, 'a')),
         Object.seal(make(2, 'a')), Object.preventExtensions(make(2, 'a')), new P, { get g() { return 7 }, h: 1 }];
       delete kept[1].k1;
       make(20, 'dropped');
       var seen = (o) => { try { 'use strict'; o.added = 1 } catch (e) {} ; delete o.k0;
         return [Object.getOwnPropertyNames(o).join(''), Object.values(o).join(''), Object.isFrozen(o), Object.isSealed(o), P.has(o)].join() };",
    )
  let assert Ok(image) = engine.serialize(before)
  let assert Ok(after) = engine.deserialize(image)
  let look =
    "kept.push(make(3, 'a'), make(20, 'dropped'), { ...kept[0], z: 1 }, JSON.parse(JSON.stringify(kept[2])));
     kept.map(seen).join('|')"
  let run = fn(eng) {
    let assert Ok(#(Returned(seen), eng)) = engine.eval(eng, look)
    engine.inspect(eng, seen)
  }
  assert run(after) == run(before)
}

// each step to an object of many names has most of the names of the one before
pub fn many_names_are_saved_once_test() {
  let size = fn(count) {
    let add = fn(text, i) { text <> "o.name" <> int.to_string(i) <> " = 1;" }
    let source = int.range(0, count, "const o = {};", add)
    let assert Ok(#(_, eng)) = engine.eval(engine.new(), source)
    let assert Ok(image) = engine.serialize(eng)
    bit_array.byte_size(image)
  }
  assert size(60) - size(0) < 3 * { size(30) - size(0) }
}

pub fn natives_work_after_roundtrip_test() {
  let st = roundtrip(rt_helpers.agent())
  let #(math, st) = rt_helpers.global(st, "Math")
  let #(max, st) =
    rt_helpers.call_method(st, math, "max", [
      mk_int(1),
      mk_int(5),
      mk_int(3),
    ])
  assert classify(max) == KNum(JInt(5))
  let #(array, st) = rt_helpers.global(st, "Array")
  let #(empty, st) = rt_obj.new_array(st, [])
  let #(is_array, _st) = rt_helpers.call_method(st, array, "isArray", [empty])
  assert classify(is_array) == KBool(True)
}

pub fn roundtrip_is_repeatable_test() {
  let st = rt_helpers.agent()
  let st = rt_lang.global_set(st, <<"x">>, mk_int(1))
  let st = roundtrip(st)
  let #(x, st) = rt_helpers.global(st, "x")
  let assert KNum(JInt(x)) = classify(x)
  let st = rt_lang.global_set(st, <<"x">>, mk_int(x + 10))
  let st = roundtrip(st)
  let #(x, _st) = rt_helpers.global(st, "x")
  assert classify(x) == KNum(JInt(11))
}

pub fn regexp_matcher_is_dropped_and_rebuilt_test() {
  let st = rt_helpers.agent()
  let #(re, st) = b_regexp.create_literal(st, "a+b", "")
  let assert KHandle(h) = classify(re)
  let st = rt_lang.global_set(st, <<"re">>, re)
  let matcher_cached = fn(st) {
    let assert SObject(kind: RegExpObj(compiled:, ..), ..) =
      rt_store.cell_get(st, h)
    compiled != types.NotCompiled
  }
  assert !matcher_cached(st)
  let #(hit, st) = rt_helpers.call_method(st, re, "test", [mk_string("caab")])
  assert classify(hit) == KBool(True)
  assert matcher_cached(st)

  let st = roundtrip(st)
  let #(re, st) = rt_helpers.global(st, "re")
  let assert KHandle(h2) = classify(re)
  assert h2 == h
  assert !matcher_cached(st)
  let #(hit, st) = rt_helpers.call_method(st, re, "test", [mk_string("caab")])
  assert classify(hit) == KBool(True)
  let #(miss, st) = rt_helpers.call_method(st, re, "test", [mk_string("ccc")])
  assert classify(miss) == KBool(False)
  assert matcher_cached(st)
}

pub fn deserialize_rebinds_hooks_and_drops_host_fns_test() {
  let st = rt_helpers.agent()
  let entry = types.HostFnEntry(call: fn(st, _, _, _) { #(Ok(mk_int(0)), st) })
  let st =
    rt_store.with_meta(
      st,
      types.StoreMeta(..st.store.meta, host_fns: dict.from_list([#(0, entry)])),
    )
  let st = roundtrip(st)
  assert st.store.meta.host_fns == dict.new()
  assert st.frames == []
}

pub fn same_agent_same_bytes_test() {
  let st = rt_helpers.agent()
  let assert Ok(a) = snapshot.serialize(st)
  let assert Ok(b) = snapshot.serialize(st)
  assert a == b
}

pub fn compiled_function_is_refused_test() {
  let st = rt_helpers.agent()
  let #(f, st) = rt_helpers.func(st, fn(st, _) { #(mk_int(1), st) })
  let assert KHandle(h) = classify(f)
  let st = rt_lang.global_set(st, <<"f">>, f)
  assert snapshot.serialize(st) == Error(SnapshotContainsCompiledCode(h))
}

pub fn queued_host_job_is_refused_test() {
  let st = rt_helpers.agent()
  let st = rt_async.enqueue_job(st, HostJob(run: fn(st) { st }))
  assert snapshot.serialize(st) == Error(SnapshotContainsHostJob)
}

pub fn garbage_is_malformed_test() {
  let hooks = rt_helpers.quiet_hooks()
  assert snapshot.deserialize(<<"definitely not a snapshot":utf8>>, hooks)
    == Error(MalformedBinary)
  assert snapshot.deserialize(<<1:size(3)>>, hooks) == Error(MalformedBinary)
  // term_to_binary({1, 2, 3}) with no header
  assert snapshot.deserialize(<<131, 104, 3, 97, 1, 97, 2, 97, 3>>, hooks)
    == Error(MalformedBinary)
}

pub fn corrupt_payload_behind_header_is_incompatible_test() {
  let hooks = rt_helpers.quiet_hooks()
  let assert Ok(<<header:bytes-size(26), _:bits>>) =
    snapshot.serialize(rt_helpers.agent())
  assert snapshot.deserialize(<<header:bits, 1, 2, 3>>, hooks)
    == Error(IncompatibleSnapshot)
  assert snapshot.deserialize(<<header:bits, 131, 106>>, hooks)
    == Error(IncompatibleSnapshot)
}
