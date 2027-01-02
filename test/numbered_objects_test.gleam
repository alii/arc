//// Objects with numbers as names, which have them in their elements like an array

import arc/engine.{Returned}

const program =
  "
const out = [];
const show = (v) => v === null ? 'null' : typeof v === 'function' ? 'fn' : typeof v !== 'object' ? String(v) : (Array.isArray(v) ? '[' : '{') + Reflect.ownKeys(v).map(k => {
  const w = Object.getOwnPropertyDescriptor(v, k);
  return String(k) + (w.enumerable ? '' : '~') + (w.configurable ? '' : '!') + (w.get || w.set ? '@' : (w.writable ? '' : '=') + ':' + show(w.value));
}).join() + (Object.isExtensible(v) ? '' : '#') + '}';
const say = (...a) => out.push(a.map(show).join(' '));
const names = (o) => { const ks = []; for (const k in o) ks.push(k); return ks.join() };

// the order, and what comes and goes
let o = { 5: 'five', a: 1, 1: 'one', b: 2, 0: 'zero' };
say(o, names(o)); o[3] = 'three'; o[1000000] = 'm'; o[2] = 'two'; say(o, names(o));
delete o[5]; delete o[9]; delete o[0]; say(o, names(o), 0 in o, 1 in o, '2' in o, 7 in o, Object.hasOwn(o, 3), Object.hasOwn(o, '4'));
say(Object.keys(o), Object.values(o), Object.entries(o));
const down = {}; for (let i = 12; i--;) down[i] = i; say(down);
const ids = {}; for (let i = 0; i < 300; i++) { ids[i] = i; if (i > 3) delete ids[i - 4] } say(ids); for (const k in ids) delete ids[k]; say(ids); ids[3] = 1; say(ids);
{ const gone = { 1: 1, 2: 2, 3: 3, a: 1 }; const seen = []; for (const k in gone) { seen.push(k); delete gone[3]; gone[10] = 1 } say(seen) }
{ const f = () => 1; f[0] = 1; f[1] = 1; f[2] = 1; const seen = []; for (const k in f) { seen.push(k); delete f['1'] } say(seen) }

// copies
say({ ...o }, { ...o, 2: 'deux', z: 1 }, { q: 1, ...o }, Object.assign({}, o), Object.assign({ x: 1, 1: 'un' }, o), Object.assign({ 7: 7 }, o, { 7: 8, 6: 6 }));
{ const { 1: one, 3: three, ...rest } = o; say(one, three, rest) }
say(Object.fromEntries(Object.entries(o)), Object.groupBy([5, 6, 1], x => x));

// JSON
const text = '{~1~:1,~a~:2,~1~:3,~0~:{~10~:1,~9~:2},~01~:4,~-1~:5,~4294967295~:6,~4294967294~:7}'.replaceAll('~', String.fromCharCode(34));
say(JSON.parse(text), JSON.parse(text, (k, v) => typeof v === 'number' ? v + 1 : k === '9' ? undefined : v));
say(JSON.stringify(o), JSON.stringify(o, ['1', 'a', 3]), JSON.stringify(o, (k, v) => k === '2' ? undefined : v));
{ const ring = { 7: {} }; ring[7][9] = ring; try { JSON.stringify(ring) } catch (e) { say(e.name) } }

// other attributes
o = { 1: 'x', 2: 'y', 3: 'z' };
Object.defineProperty(o, 2, { enumerable: false }); say(o, names(o)); Object.defineProperty(o, 2, { enumerable: true }); say(o);
Object.defineProperty(o, 3, { get() { return 'got ' + this[1] }, enumerable: true, configurable: true }); say(o, o[3]); o[3] = 'ignored'; say(o[3]);
Object.defineProperty(o, 4, { value: 'kept', enumerable: true, configurable: true }); o[4] = 'no'; say(o); Object.defineProperty(o, 4, { writable: true }); o[4] = 'yes'; say(o); delete o[3]; o[3] = 'plain'; say(o);

// locks, and writes that come from another object
for (const mk of [() => ({ 0: 5 }), () => [5], () => ({ a: 5 }), () => Object.assign(() => 1, { 0: 5 }), () => new (class { 0 = 5 })]) for (const lock of ['freeze', 'seal', 'preventExtensions']) {
  const k = 'a' in mk() ? 'a' : 0; const t = Object[lock](mk());
  say(lock, Reflect.set({}, k, 1, t), t[k], Reflect.set({ [k]: 2 }, k, 3, t), t[k], Reflect.set({}, 7, 1, t), t[7], Reflect.defineProperty(t, k, { value: 8 }), t[k], Reflect.set(Object.create(t), k, 4), Reflect.set(t, k, 6, {}), Reflect.set(t, k, 7), t[k], Reflect.defineProperty(t, k, { enumerable: false }), Reflect.deleteProperty(t, k));
}
{ const all = Object.preventExtensions({ 1: 1 }); delete all[1]; say(Object.isFrozen(all), all) }

// prototypes
const up = Object.create({ 1: 'far', get 2() { return 'getter' }, set 3(v) { this.caught = v }, 6: 'six' }); up[1] = 'own'; up[2] = 'x'; up[3] = 'y';
say(up, up[1], up[2], up[3], up[6], 6 in up, 5 in up, names(up)); Object.getPrototypeOf(up)[4] = 'late'; say(up[4], names(up));
Object.prototype[5] = 'op'; say([1, , 3][5], ({})[5], 'abc'[5], (() => 1)[5], ({ 1: 2 })[5], 5 in {}); delete Object.prototype[5]; say([1, , 3][5], ({})[5], ({ 1: 2 })[5], 5 in {});
{ const a = [1, , 3]; const p = Object.create(Array.prototype); p[1] = 'p'; Object.setPrototypeOf(a, p); say(a[1], a.map(x => x)); Object.freeze(p); a[1] = 'refused'; say(a[1], Object.keys(a)) }
{ const w = { 1: () => 'w1', go() { return this[1]() } }; const kid = Object.create(w); let r = ''; for (let i = 0; i < 5; i++) { r += kid.go() + kid[1](); if (i === 2) w[1] = () => 'w2'; if (i === 3) w[2] = 1 } say(r, w) }

// things like arrays
const like = { 0: 'a', 1: 'b', 2: 'c', length: 3 }; const A = Array.prototype;
say(Array.from(like), A.map.call(like, x => x + x), A.join.call(like, '+'), A.slice.call(like, 1), Math.max.apply(null, { 0: 1, 1: 5, length: 2 }));
A.push.call(like, 'd', 'e'); say(like, A.shift.call(like), like, A.splice.call(like, 1, 2), like); A.unshift.call(like, 'z'); say(like, A.reverse.call(like), A.pop.call(like), like);
class C { constructor() { this[1] = 'c1'; this.n = 1; this[0] = 'c0' } 2() { return 'm2' } static 3 = 's3'; 4 = 'f4' } const c = new C; say(c, c[2](), C[3], c[4]);
out.join('\\n')
"

pub fn objects_with_numbers_as_names_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), program)
  assert engine.inspect(eng, value)
    == "'"
    <> "{0:zero,1:one,5:five,a:1,b:2} 0,1,5,a,b\\n"
    <> "{0:zero,1:one,2:two,3:three,5:five,1000000:m,a:1,b:2} 0,1,2,3,5,1000000,a,b\\n"
    <> "{1:one,2:two,3:three,1000000:m,a:1,b:2} 1,2,3,1000000,a,b false true true false true false\\n"
    <> "[0:1,1:2,2:3,3:1000000,4:a,5:b,length~!:6} [0:one,1:two,2:three,3:m,4:1,5:2,length~!:6} [0:[0:1,1:one,length~!:2},1:[0:2,1:two,length~!:2},2:[0:3,1:three,length~!:2},3:[0:1000000,1:m,length~!:2},4:[0:a,1:1,length~!:2},5:[0:b,1:2,length~!:2},length~!:6}\\n"
    <> "{0:0,1:1,2:2,3:3,4:4,5:5,6:6,7:7,8:8,9:9,10:10,11:11}\\n"
    <> "{296:296,297:297,298:298,299:299}\\n"
    <> "{}\\n"
    <> "{3:1}\\n"
    <> "[0:1,1:2,2:a,length~!:3}\\n"
    <> "[0:0,1:2,length~!:2}\\n"
    <> "{1:one,2:two,3:three,1000000:m,a:1,b:2} {1:one,2:deux,3:three,1000000:m,a:1,b:2,z:1} {1:one,2:two,3:three,1000000:m,q:1,a:1,b:2} {1:one,2:two,3:three,1000000:m,a:1,b:2} {1:one,2:two,3:three,1000000:m,x:1,a:1,b:2} {1:one,2:two,3:three,6:6,7:8,1000000:m,a:1,b:2}\\n"
    <> "one three {2:two,1000000:m,a:1,b:2}\\n"
    <> "{1:one,2:two,3:three,1000000:m,a:1,b:2} {1:[0:1,length~!:1},5:[0:5,length~!:1},6:[0:6,length~!:1}}\\n"
    <> "{0:{9:2,10:1},1:3,4294967294:7,a:2,01:4,-1:5,4294967295:6} {0:{9:3,10:2},1:4,4294967294:8,a:3,01:5,-1:6,4294967295:7}\\n"
    <> "{\"1\":\"one\",\"2\":\"two\",\"3\":\"three\",\"1000000\":\"m\",\"a\":1,\"b\":2} {\"1\":\"one\",\"a\":1,\"3\":\"three\"} {\"1\":\"one\",\"3\":\"three\",\"1000000\":\"m\",\"a\":1,\"b\":2}\\n"
    <> "TypeError\\n"
    <> "{1:x,2~:y,3:z} 1,3\\n"
    <> "{1:x,2:y,3:z}\\n"
    <> "{1:x,2:y,3@} got x\\n"
    <> "got x\\n"
    <> "{1:x,2:y,3@,4=:kept}\\n"
    <> "{1:x,2:y,3@,4:yes}\\n"
    <> "{1:x,2:y,3:plain,4:yes}\\n"
    <> "freeze false 5 false 5 false undefined false 5 false false false 5 false false\\n"
    <> "seal true 1 true 3 false undefined true 8 true true true 7 false false\\n"
    <> "preventExtensions true 1 true 3 false undefined true 8 true true true 7 true true\\n"
    <> "freeze false 5 false 5 false undefined false 5 false false false 5 false false\\n"
    <> "seal true 1 true 3 false undefined true 8 true true true 7 false false\\n"
    <> "preventExtensions true 1 true 3 false undefined true 8 true true true 7 true true\\n"
    <> "freeze false 5 false 5 false undefined false 5 false false false 5 false false\\n"
    <> "seal true 1 true 3 false undefined true 8 true true true 7 false false\\n"
    <> "preventExtensions true 1 true 3 false undefined true 8 true true true 7 true true\\n"
    <> "freeze false 5 false 5 false undefined false 5 false false false 5 false false\\n"
    <> "seal true 1 true 3 false undefined true 8 true true true 7 false false\\n"
    <> "preventExtensions true 1 true 3 false undefined true 8 true true true 7 true true\\n"
    <> "freeze false 5 false 5 false undefined false 5 false false false 5 false false\\n"
    <> "seal true 1 true 3 false undefined true 8 true true true 7 false false\\n"
    <> "preventExtensions true 1 true 3 false undefined true 8 true true true 7 true true\\n"
    <> "true {#}\\n"
    <> "{1:own,caught:y} own getter undefined six true false 1,caught,2,3,6\\n"
    <> "late 1,caught,2,3,4,6\\n"
    <> "op op op op op true\\n"
    <> "undefined undefined undefined false\\n"
    <> "p [0:1,1:p,2:3,length~!:3}\\n"
    <> "p [0:0,1:2,length~!:2}\\n"
    <> "w1w1w1w1w1w1w2w2w2w2 {1:fn,2:1,go:fn}\\n"
    <> "[0:a,1:b,2:c,length~!:3} [0:aa,1:bb,2:cc,length~!:3} a+b+c [0:b,1:c,length~!:2} 5\\n"
    <> "{0:b,1:e,length:2} a {0:b,1:e,length:2} [0:c,1:d,length~!:2} {0:b,1:e,length:2}\\n"
    <> "{0:e,1:b,length:2} {0:e,1:b,length:2} z {0:e,1:b,length:2}\\n"
    <> "{0:c0,1:c1,4:f4,n:1} m2 s3 f4"
    <> "'"
}
