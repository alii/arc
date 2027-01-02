//// iterators that a program makes and steps by hand, which a loop never shows

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const prelude =
  "
  const show = (v) => JSON.stringify(v, (_, x) => x === undefined ? 'undefined' : x);
  const steps = (it, n) => { let s = ''; for (let i = 0; i < n; i++) s += show(it.next()); return s; };
  const thrown = (f) => { try { return f(); } catch (e) { return e.name; } };
  "

pub fn each_kind_of_iterator_test() {
  assert run(
      prelude
      <> "const a = ['x', 'y']; steps(a.values(), 4) + steps(a[Symbol.iterator](), 1)",
    )
    == "'{\"value\":\"x\",\"done\":false}{\"value\":\"y\",\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":\"undefined\",\"done\":true}{\"value\":\"x\",\"done\":false}'"
  assert run(
      prelude
      <> "const a = ['x', 'y']; steps(a.keys(), 3) + steps(a.entries(), 3)",
    )
    == "'{\"value\":0,\"done\":false}{\"value\":1,\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":[0,\"x\"],\"done\":false}{\"value\":[1,\"y\"],\"done\":false}{\"value\":\"undefined\",\"done\":true}'"
  assert run(
      prelude
      <> "const m = new Map([[-0, 'z'], ['k', 2]]); steps(m.entries(), 3) + steps(m.keys(), 1) + steps(m.values(), 2) + steps(m[Symbol.iterator](), 1)",
    )
    == "'{\"value\":[0,\"z\"],\"done\":false}{\"value\":[\"k\",2],\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":0,\"done\":false}{\"value\":\"z\",\"done\":false}{\"value\":2,\"done\":false}{\"value\":[0,\"z\"],\"done\":false}'"
  assert run(
      prelude
      <> "const s = new Set([5, 'q']); steps(s.values(), 3) + steps(s.entries(), 1) + steps(s.keys(), 1)",
    )
    == "'{\"value\":5,\"done\":false}{\"value\":\"q\",\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":[5,5],\"done\":false}{\"value\":5,\"done\":false}'"
  assert run(
      prelude
      <> "steps('aé€😀'[Symbol.iterator](), 6) + steps(new String('b')[Symbol.iterator](), 2) + steps(''[Symbol.iterator](), 2)",
    )
    == "'{\"value\":\"a\",\"done\":false}{\"value\":\"é\",\"done\":false}{\"value\":\"€\",\"done\":false}{\"value\":\"😀\",\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":\"undefined\",\"done\":true}{\"value\":\"b\",\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":\"undefined\",\"done\":true}{\"value\":\"undefined\",\"done\":true}'"
}

pub fn the_source_changes_between_steps_test() {
  assert run(
      prelude
      <> "const a = [1]; const it = a.values(); let s = steps(it, 1); a.push(2); s += steps(it, 2); a.push(3); s + steps(it, 1)",
    )
    == "'{\"value\":1,\"done\":false}{\"value\":2,\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":\"undefined\",\"done\":true}'"
  assert run(
      prelude
      <> "const m = new Map([[1, 1], [2, 2], [3, 3]]); const it = m.keys(); let s = steps(it, 1); m.delete(1); m.delete(2); m.set(4, 4); s += steps(it, 3); m.set(5, 5); s + steps(it, 1)",
    )
    == "'{\"value\":1,\"done\":false}{\"value\":3,\"done\":false}{\"value\":4,\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":\"undefined\",\"done\":true}'"
  assert run(
      prelude
      <> "const s = new Set([1, 2]); const it = s.values(); let t = steps(it, 1); s.clear(); s.add(7); t + steps(it, 2)",
    )
    == "'{\"value\":1,\"done\":false}{\"value\":7,\"done\":false}{\"value\":\"undefined\",\"done\":true}'"
}

pub fn elements_that_are_not_plain_test() {
  assert run(
      prelude
      <> "const a = [, 1]; let s = steps(a.values(), 2) + steps(a.keys(), 2) + steps(a.entries(), 1); Array.prototype[0] = 'up'; s += steps(a.values(), 1); delete Array.prototype[0]; s",
    )
    == "'{\"value\":\"undefined\",\"done\":false}{\"value\":1,\"done\":false}{\"value\":0,\"done\":false}{\"value\":1,\"done\":false}{\"value\":[0,\"undefined\"],\"done\":false}{\"value\":\"up\",\"done\":false}'"
  assert run(
      prelude
      <> "const a = [1, 2]; let n = 0; Object.defineProperty(a, 0, { get() { return ++n; } }); steps(a.values(), 2) + steps(a.entries(), 1) + n",
    )
    == "'{\"value\":1,\"done\":false}{\"value\":2,\"done\":false}{\"value\":[0,2],\"done\":false}2'"
  assert run(
      prelude
      <> "const like = { length: 2, 0: 'a', 1: 'b' }; steps(Array.prototype.values.call(like), 3) + steps(Array.prototype.entries.call('hi'), 1) + steps(Array.prototype.keys.call(5), 1)",
    )
    == "'{\"value\":\"a\",\"done\":false}{\"value\":\"b\",\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":[0,\"h\"],\"done\":false}{\"value\":\"undefined\",\"done\":true}'"
  assert run(
      prelude
      <> "const log = []; const p = new Proxy([7], { get(t, k, r) { log.push(String(k)); return Reflect.get(t, k, r); } }); const it = Array.prototype.values.call(p); steps(it, 3) + log",
    )
    == "'{\"value\":7,\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":\"undefined\",\"done\":true}length,0,length'"
  assert run(
      prelude
      <> "const t = new Uint8Array([4, 5]); steps(t.values(), 3) + steps(t.entries(), 1) + steps(Array.prototype.values.call(t), 1) + (function () { return steps(Array.prototype.values.call(arguments), 2); })('g')",
    )
    == "'{\"value\":4,\"done\":false}{\"value\":5,\"done\":false}{\"value\":\"undefined\",\"done\":true}{\"value\":[0,4],\"done\":false}{\"value\":4,\"done\":false}{\"value\":\"g\",\"done\":false}{\"value\":\"undefined\",\"done\":true}'"
}

pub fn a_receiver_of_another_kind_test() {
  assert run(
      prelude
      <> "const nexts = [[].values(), new Map().keys(), new Set().values(), ''[Symbol.iterator]()]; nexts.map(a => nexts.map(b => thrown(() => a.next.call(b).done)).join()).join(' ')",
    )
    == "'true,TypeError,TypeError,TypeError TypeError,true,TypeError,TypeError TypeError,TypeError,true,TypeError TypeError,TypeError,TypeError,true'"
  assert run(
      prelude
      <> "[() => [].values().next.call({}), () => [].values().next.call(1), () => Map.prototype.keys.call(new Set()), () => Set.prototype.values.call(new Map()), () => Map.prototype.entries.call([]), () => Array.prototype.values.call(null), () => String.prototype[Symbol.iterator].call(undefined)].map(thrown).join()",
    )
    == "'TypeError,TypeError,TypeError,TypeError,TypeError,TypeError,TypeError'"
}

pub fn what_a_step_gives_is_an_ordinary_object_test() {
  assert run(
      "const r = [1].values().next(); const q = [1].values().next(); r.extra = 1; delete r.value; [Object.keys(r), r !== q, Object.keys(q), Object.getPrototypeOf(q) === Object.prototype, Object.getPrototypeOf([].values()) === Object.getPrototypeOf([].keys()), Object.prototype.toString.call(new Map().keys()), Object.prototype.toString.call(''[Symbol.iterator]())].join('|')",
    )
    == "'done,extra|true|value,done|true|true|[object Map Iterator]|[object String Iterator]'"
  assert run(
      "const it = [1, 2, 3].values(); it.next(); it.tag = 5; it.next(); [...it, it.tag].join()",
    )
    == "'3,5'"
}

pub fn a_loop_goes_on_where_the_steps_ended_test() {
  assert run(
      "const it = 'aéb'[Symbol.iterator](); it.next(); const out = []; for (const c of it) out.push(c); const m = new Map([[1, 2], [3, 4]])[Symbol.iterator](); m.next(); out.push(...m); const e = [5, 6].entries(); e.next(); out.push(Array.from(e)); out.join('|')",
    )
    == "'é|b|3,4|1,6'"
}

pub fn the_rest_all_at_once_test() {
  assert run(
      prelude
      <> "const m = new Map([[1, 'a'], [2, 'b'], [3, 'c']]); const it = m.entries(); it.next(); const all = it.toArray(); show(all) + steps(it, 1) + show([[5, , 7].keys().toArray(), [5, , 7].values().toArray(), [5, 6].entries().toArray(), 'aé'[Symbol.iterator]().toArray(), new Set([1, 2]).entries().toArray(), new Set().values().toArray(), new Uint8Array(2).values().toArray(), m.values().toArray()])",
    )
    == "'[[2,\"b\"],[3,\"c\"]]{\"value\":\"undefined\",\"done\":true}[[0,1,2],[5,\"undefined\",7],[[0,5],[1,6]],[\"a\",\"é\"],[[1,1],[2,2]],[],[0,0],[\"a\",\"b\",\"c\"]]'"
  assert run(
      prelude
      <> "const it = [1, 2, 3].values(); const proto = Object.getPrototypeOf(it); const next = proto.next; let calls = 0; proto.next = function () { calls++; return next.call(this); }; const a = it.toArray(); proto.next = next; const own = [4, 5].values(); own.next = () => ({ done: true }); show([a, calls, own.toArray(), thrown(() => proto.toArray.call({ next: 1 })), thrown(() => proto.toArray.call(1))])",
    )
    == "'[[1,2,3],4,[],\"TypeError\",\"TypeError\"]'"
}

pub fn array_from_a_collection_with_a_function_test() {
  assert run(
      prelude
      <> "const s = new Set([1, 2, 3]); show([Array.from(s, (x, i) => x * 10 + i), Array.from(new Map([[1, 2]]), ([k, v], i) => k + v + i), Array.from('aé😀', (c, i) => c + i), Array.from(s.entries(), x => x), Array.from(s.values(), function (x) { return x + this.a; }, { a: 1 })])",
    )
    == "'[[10,21,32],[3],[\"a0\",\"é1\",\"😀2\"],[[1,1],[2,2],[3,3]],[2,3,4]]'"
  assert run(
      prelude
      <> "const s = new Set([1, 2]); const a = Array.from(s, x => { if (s.size < 5) s.add(x + 10); s.delete(2); return x; }); const m = new Map([[1, 1], [2, 2]]); const b = Array.from(m, ([k]) => { m.clear(); return k; }); show([a, b, [...s]])",
    )
    == "'[[1,11,21,31,41],[1],[1,11,21,31,41]]'"
  assert run(
      prelude
      <> "let closed = 0; const s = new Set([1, 2, 3]); const proto = Object.getPrototypeOf(s.values()); const a = thrown(() => Array.from(s, x => { if (x === 2) { proto.return = () => { closed++; return {}; }; throw new RangeError('no'); } return x; })); delete proto.return; show([a, closed])",
    )
    == "'[\"RangeError\",1]'"
  assert run(
      "const s = new Set(Array.from({ length: 3000 }, (_, i) => i)); const a = Array.from(s, (x, i) => ({ x, i, junk: [x] })); a.length + ' ' + a.every((o, i) => o.x === i && o.i === i && o.junk[0] === i)",
    )
    == "'3000 true'"
}
