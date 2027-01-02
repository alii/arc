import arc/engine.{type Engine, Returned}
import arc/host
import arc/rt/gc as rt_gc
import arc/rt/types.{mk_undefined}
import gleam/option.{None, Some}

fn new_engine() -> Engine(Nil) {
  engine.new()
  |> engine.define_fn("clone", 2, fn(ctx, args, _this) {
    let assert [value, apart, ..] = args
    case host.clone_data(ctx, value, apart:) {
      Some(#(copy, ctx)) -> #(Ok(copy), ctx)
      None -> #(Ok(mk_undefined()), ctx)
    }
  })
}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(new_engine(), source)
  engine.inspect(eng, value)
}

const helpers =
  "
  const apart = new WeakMap(), sym = Symbol('s');
  const list = (n, f) => Array.from({ length: n }, (_, i) => f(i));
  const show = (v, seen = new Map()) => {
    if (v === null || typeof v !== 'object') return Object.is(v, -0) ? '-0' : typeof v === 'string' ? JSON.stringify(v) : String(v);
    if (seen.has(v)) return '#' + seen.get(v);
    seen.set(v, seen.size);
    const inside = v instanceof Map ? [...v].flat() : v instanceof Set ? [...v] : v instanceof Date ? [v.getTime()]
      : v instanceof ArrayBuffer ? [...new Uint8Array(v)] : ArrayBuffer.isView(v) ? [v.byteOffset, v.length, v.buffer] : [];
    return Object.getPrototypeOf(v).constructor.name + (Array.isArray(v) ? v.length : '') + (Object.isExtensible(v) ? '' : '!')
      + '<' + inside.map((x) => show(x, seen)) + '>{' + Reflect.ownKeys(v).map((k) => {
        const d = Object.getOwnPropertyDescriptor(v, k);
        return String(k) + (d.writable && d.configurable && d.enumerable ? '' : '?') + ':' + show(d.value, seen);
      }) + '}';
  };
"

pub fn a_clone_has_objects_of_its_own_test() {
  assert run(helpers <> "
    const leaf = { z: 1 }, round = { leaf, same: leaf, text: 'x'.repeat(100), big: 10n ** 30n, zero: -0 };
    round.self = round; round.list = [round, leaf, , 3]; round.map = new Map([[leaf, round], ['k', leaf]]); round.set = new Set([round, 'a', leaf]);
    const before = show(round), copy = clone(round, apart), out = [show(copy) === before];
    const theirs = new Set(), walk = (v) => { if (v === null || typeof v !== 'object' || theirs.has(v)) return; theirs.add(v); Object.values(v).forEach(walk); if (v instanceof Map) [...v].flat().forEach(walk); if (v instanceof Set) v.forEach(walk) };
    walk(round); const mine = [...theirs]; theirs.clear(); walk(copy);
    out.push(mine.length, theirs.size, mine.some((v) => theirs.has(v)));
    copy.leaf.z = 2; copy.list.push(4); copy.added = 1; copy.map.set('k', 0); copy.set.clear();
    out.push(show(round) === before, copy.same.z, copy.list[1].z, copy.map.get(copy.leaf) === copy);
    out.join()") == "'true,5,5,false,true,2,2,true'"
}

// the answers are node's
pub fn a_clone_drops_what_structured_clone_drops_test() {
  assert run(helpers <> "
    class K { constructor() { this.a = 1 } m() {} }
    const one = (v) => show(clone(v, apart));
    [one(new K()), one(Object.create(null)), one(Object.freeze({ a: Object.freeze([1, { b: 2 }]) })), one(Object.seal([{}, 2])),
     one({ b: 1, [sym]: 2, 3: 4 }), one(Object.defineProperty({ a: 1 }, 'hidden', { value: 2 })), one(Object.defineProperty({}, 'shown', { value: {}, enumerable: true })),
     one(Object.assign([1], { x: {} })), one(Object.defineProperty([1, 2], 'length', { writable: false })),
     one(Object.assign(new Map([[1, {}]]), { x: 1 })), one(Object.assign(new Date(5), { x: 1 })), one(Object.defineProperty({}, '__proto__', { value: { a: 1 }, enumerable: true }))].join(' ')") == "'Object<>{a:1} Object<>{} Object<>{a:Array2<>{0:1,1:Object<>{b:2},length?:2}} Array2<>{0:Object<>{},1:2,length?:2} Object<>{3:4,b:1} Object<>{a:1} Object<>{shown:Object<>{}} Array1<>{0:1,length?:1,x:Object<>{}} Array2<>{0:1,1:2,length?:2} Map<1,Object<>{}>{} Date<5>{} Object<>{__proto__:Object<>{a:1}}'"
}

// the forms that arrays, dictionaries and tables are kept in
pub fn large_things_are_cloned_whole_test() {
  assert run(helpers <> "
    const shifted = list(40, (i) => ({ i })); shifted.shift(); shifted.shift();
    const far = [{ a: 1 }]; far[5000] = { b: 2 };
    const short = list(300, (i) => ({ i })); short.length = 70; short.pop();
    const wide = (n, f) => Object.fromEntries(list(n, (i) => ['k' + i, f(i)]));
    const gone = new Map(list(50, (i) => [{ i }, i])); for (const k of [...gone.keys()]) if (k.i % 3) gone.delete(k);
    const bytes = new Uint8Array([1, 2, 3, 4, 5, 6, 7, 8]);
    const all = [list(64, (i) => ({ i })), list(65, (i) => [i]), list(5000, (i) => i % 1000 ? i : { i }), list(5000, (i) => i), shifted, far, short,
      wide(64, (i) => [i]), wide(65, (i) => [i]), wide(500, (i) => i), Object.freeze(wide(500, (i) => ({ i }))), { 1: {}, 2: 2, a: {} },
      gone, new Set(list(100, (i) => i % 7 ? i : { i })), new Map(list(100, (i) => ['k' + i, i])),
      { bytes, same: bytes.buffer, part: new Int16Array(bytes.buffer, 2, 2) }, new Float64Array(3)];
    all.map((v) => { const open = show(v).replaceAll('!', '').replaceAll('?', ''), copy = clone(v, apart); return show(copy).replaceAll('?', '') === open && copy !== v }).join()") == "'true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true'"
}

pub fn a_clone_of_bytes_can_be_written_to_test() {
  assert run(helpers <> "
    const from = new Uint8Array(5000).fill(1), copy = clone(from, apart); copy[0] = 2; from[1] = 3;
    [from[0], from[1], copy[0], copy[1], copy.length].join()") == "'1,3,2,1,5000'"
}

pub fn nothing_is_cloned_when_something_is_no_plain_data_test() {
  assert run(helpers <> "
    class P { #x = 1; y = 2 } const marked = { a: 1 }; apart.set(marked, 1);
    const odd = [() => 1, sym, new P(), new Proxy({}, {}), new Error('e'), /a/, Object(1), marked, { get a() { return 1 } }, new WeakMap(), Promise.resolve(1),
      new DataView(new ArrayBuffer(8)), new Uint8Array(new ArrayBuffer(8, { maxByteLength: 16 })), (function () { return arguments })()];
    odd.map((v) => [{ v }, [v], list(70, (i) => i < 69 ? i : v), new Map([[v, 1]]), new Set([v]), Object.fromEntries(list(70, (i) => ['k' + i, v]))]
      .filter((holder) => clone(holder, apart) !== undefined).length).join() + clone(1, apart) + clone({}, {})") == "'0,0,0,0,0,0,0,0,0,0,0,0,0,0undefinedundefined'"
}

pub fn clones_are_freed_test() {
  let eng = new_engine()
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(
      eng,
      "var apart = new WeakMap(), from = Array.from({ length: 100 }, (_, i) => ({ i })); var n = 0; for (let i = 0; i < 3000; i++) n += clone(from, apart).length; n",
    )
  assert rt_gc.stats(engine.agent(eng)).live_count < 20_000
}
