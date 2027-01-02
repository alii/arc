import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// the answers are node's
pub fn a_descriptor_is_read_the_same_wherever_its_fields_are_test() {
  assert run(
      "
  const log = [], f = () => 1, g = () => 2;
  const show = (o, k) => { const d = Object.getOwnPropertyDescriptor(o, k); return d ? Object.keys(d).map(n => n[0] + (d[n] === f ? 'f' : d[n] === g ? 'g' : d[n] === undefined ? 'u' : Number(d[n]))).join('') : 'none' };
  const on = (o, desc) => { try { return show(Object.defineProperty(o, 'k', desc), 'k') } catch (e) { return e.name } };
  const noting = d => Object.defineProperties({}, Object.fromEntries(Object.keys(d).map(k => [k, { get() { log.push(k); return d[k] } }])));
  class D { constructor() { this.value = 1; this.writable = 1 } get enumerable() { return true } }
  const big = {}; for (let i = 0; i < 70; i++) big['b' + i] = i; big.value = 5;
  const descs = () => [{}, { value: 1 }, { value: undefined }, { writable: 'x', value: 2, enumerable: 0, configurable: 1 }, { get: f }, { set: g, get: undefined },
    { get: f, set: g, enumerable: true }, { get: 1 }, { set: null }, { get: f, value: 1 }, { set: undefined, writable: undefined }, { value: 1, get: 1 },
    Object.create({ value: 3, enumerable: 1 }), Object.assign(Object.create({ get: f }), { value: 3 }), Object.create(null), new D, big, Object.freeze({ value: 4 }),
    Object.defineProperty({ value: 1 }, 'writable', { value: 1 }), Object.assign([], { value: 6 }), Object.assign(() => 1, { get: g }),
    noting({ set: g, get: f, configurable: 1, enumerable: 0 }), noting({ writable: 1, set: 1, value: 1, get: f }),
    new Proxy({ value: 7 }, { has(t, k) { log.push('has ' + k); return k in t }, get(t, k) { log.push('get ' + k); return t[k] } }), 1, null, 'value', undefined];
  const all = descs().map(d => on({}, d)).join() + '|' + descs().map(d => on({ k: 1 }, d)).join() + '|' + descs().map(d => on(Object.defineProperty({}, 'k', { value: 1 }), d)).join();
  Object.prototype.get = f; const inherited = [on({}, { enumerable: 1 }), on({}, { value: 1 }), on({}, Object.create(null))].join(); delete Object.prototype.get;
  Object.defineProperty(Object.prototype, 'writable', { get() { log.push('up'); return 1 }, configurable: true });
  const up = on({}, { value: 1 }); delete Object.prototype.writable;
  [...all.split('|'), inherited, up, log.length, log.slice(0, 31).join(' '), log[log.length - 1]].join('|').replaceAll('TypeError', 'E')",
    )
    == "'"
    <> "vuw0e0c0,v1w0e0c0,vuw0e0c0,v2w1e0c1,gfsue0c0,gusge0c0,gfsge1c0,E,E,E,E,E,v3w0e1c0,E"
    <> ",vuw0e0c0,v1w1e1c0,v5w0e0c0,v4w0e0c0,v1w1e0c0,v6w0e0c0,ggsue0c0,gfsge0c1,E,v7w0e0c0"
    <> ",E,E,E,E|"
    <> "v1w1e1c1,v1w1e1c1,vuw1e1c1,v2w1e0c1,gfsue1c1,gusge1c1,gfsge1c1,E,E,E,E,E,v3w1e1c1,E"
    <> ",v1w1e1c1,v1w1e1c1,v5w1e1c1,v4w1e1c1,v1w1e1c1,v6w1e1c1,ggsue1c1,gfsge0c1,E,v7w1e1c1"
    <> ",E,E,E,E|"
    <> "v1w0e0c0,v1w0e0c0,E,E,E,E,E,E,E,E,E,E,E,E,v1w0e0c0,E,E,E,E,E,E,E,E,E,E,E,E,E|"
    <> "gfsue1c0,E,vuw0e0c0|"
    <> "v1w1e0c0|"
    <> "46|"
    <> "enumerable configurable get set value writable get set has enumerable has configurable has value get value has writable has get has set enumerable configurable get set value writable get set has enumerable has configurable has value get value has writable has get has set enumerable|"
    <> "up"
    <> "'"
}

pub fn a_description_is_an_ordinary_object_test() {
  assert run(
      "
  const f = () => 1, show = d => Reflect.ownKeys(d).map(k => { const p = Object.getOwnPropertyDescriptor(d, k); return k + p.writable + p.enumerable + p.configurable }).join();
  const d = Object.getOwnPropertyDescriptor({ a: 1 }, 'a'), e = Reflect.getOwnPropertyDescriptor({ set a(v) {} }, 'a');
  const before = show(d) + '|' + show(e) + '|' + (Object.getPrototypeOf(d) === Object.prototype) + (e.get === undefined) + typeof e.set;
  d.value = 2; d.writable = false; d.more = 1; delete d.enumerable;
  const literal = { value: 1, writable: true, enumerable: true, configurable: true }; literal.value = 7;
  const again = Object.getOwnPropertyDescriptor({ a: 3 }, 'a');
  [before, JSON.stringify(d), JSON.stringify(again), JSON.stringify(Object.getOwnPropertyDescriptors({ x: 1, get y() { return 2 } }))].join('|')",
    )
    == "'"
    <> "valuetruetruetrue,writabletruetruetrue,enumerabletruetruetrue,configurabletruetruetrue|"
    <> "gettruetruetrue,settruetruetrue,enumerabletruetruetrue,configurabletruetruetrue|truetruefunction|"
    <> "{\"value\":2,\"writable\":false,\"configurable\":true,\"more\":1}|"
    <> "{\"value\":3,\"writable\":true,\"enumerable\":true,\"configurable\":true}|"
    <> "{\"x\":{\"value\":1,\"writable\":true,\"enumerable\":true,\"configurable\":true},\"y\":{\"enumerable\":true,\"configurable\":true}}"
    <> "'"
}
