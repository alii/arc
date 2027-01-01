//// Names of up to seven bytes or nine letters, which an object with many names keeps only as a number

import arc/engine.{Returned}

const program =
  "
const out = [];
const show = (v) => v === null ? 'null' : typeof v === 'function' ? 'fn' : typeof v !== 'object' ? String(v) : (Array.isArray(v) ? '[' : '{') + Reflect.ownKeys(v).map(k => {
  const w = Object.getOwnPropertyDescriptor(v, k);
  return String(k).replace(/[^ -~]/g, c => '#' + c.codePointAt(0)) + (w.enumerable ? '' : '~') + (w.configurable ? '' : '!') + (w.get || w.set ? '@' : (w.writable ? '' : '=') + ':' + show(w.value));
}).join() + (Object.isExtensible(v) ? '' : '#') + '}';
const say = (...a) => out.push(a.map(show).join(' '));
const names = (o) => { const ks = []; for (const k in o) ks.push(k.replace(/[^ -~]/g, c => '#' + c.codePointAt(0))); return ks.join() };
const texts = ['', 'a', '~', '\\u00e9', '\\0', 'ab', 'abc', '01', 'n\\u00e9', '\\u65e5', 'four', '-1', 'fives', 'sixsix', 'seven77', 'writable', '__prot__', '@ABCZ_zy', 'lastIndex', 'nineninen', 'eight888', 'enumerable', 'a b', '[]`{|}'];
const filler = { padding0: 0 }; delete filler.padding0;
const made = () => { const o = { ...filler }; for (const t of texts) o[t] = t.length; return o };

let o = made(); say(o); say(names(o)); say(Object.values(o)); say(JSON.stringify(o).length, JSON.stringify(o, ['four', 'lastIndex', 'eight888', 'none']));
say(texts.every(t => t in o && Object.hasOwn(o, t) && o[t] === t.length), 'abcd' in o, o.abcd, o.fou, o.nineninem);
say({ ...o }, Object.assign({ four: 1, z: 1 }, o)); { const { four, lastIndex, eight888, ...rest } = o; say(four, lastIndex, eight888, rest) }
for (const t of texts) { o[t]++; o[t] += 1 } say(o); for (const t of texts.slice(5, 15)) delete o[t]; say(o, names(o)); o.four = 'back'; o.fives = 'again'; say(o);

// attributes of each kind, and writes to each
o = made();
for (const t of ['four', 'writable', 'eight888']) {
  Object.defineProperty(o, t, { enumerable: false }); say(t, o, names(o), { ...o }); o[t] = 'still'; say(o[t]);
  Object.defineProperty(o, t, { writable: false }); o[t] = 'no'; say(o[t], Reflect.set(o, t, 1), Reflect.set(Object.create(o), t, 1)); (() => { 'use strict'; try { o[t] = 2; say('fine') } catch (e) { say(e.name) } })();
  Object.defineProperty(o, t, { value: 'forced' }); say(o[t]); const heir = { ...filler, __proto__: o }; heir[t] = 1; say(heir, heir[t]); const { [t]: picked, ...others } = o; say(picked, others);
  Object.defineProperty(o, t, { get() { return 'got' }, set(v) { this.seen = v } }); say(o[t]); o[t] = t; say(o.seen, names(o)); delete o.seen;
  Object.defineProperty(o, t, { value: 1, writable: true, enumerable: true }); say(o); Object.defineProperty(o, t, { configurable: false }); say(delete o[t], Reflect.defineProperty(o, t, { enumerable: false }), o);
}
for (const lock of ['seal', 'freeze', 'preventExtensions']) { const l = Object[lock](made()); l.four = 'f'; l.eight888 = 'e'; l.newer = 1; say(lock, l, delete l.abc, Object.isFrozen(l), Object.isSealed(l)) }

// prototypes, classes and iterators that are no longer small and plain
class A { one() { return 1 } seven77() { return this.one() + 7 } get four() { return 4 } static make() { return new this } } delete A.prototype.nothing; A.prototype.nine = 9; delete A.prototype.nine;
class B extends A { one() { return super.one() + 1 } } say(A.prototype, B.make().seven77(), B.make().four, names(new B)); A.prototype.one = () => 10; say(B.make().seven77()); Object.defineProperty(A.prototype, 'one', { enumerable: true }); say(names(new B));
function F() { this.x = 1 } say(new F instanceof F); F.prototype = { y: 2 }; say(new F instanceof F, new F().y, Object.getOwnPropertyDescriptor(F, 'prototype').writable); Object.defineProperty(F, 'prototype', { writable: false }); F.prototype = 1; say(new F().y, F.name, F.length); delete F.name; say(F.name, 'name' in F, Object.hasOwn(F, 'name'));
const slow = (o) => { o.extra = 1; delete o.extra; return o }; const steps = (n) => slow({ next: () => slow({ done: n-- < 1, value: n }), return: () => { say('closed'); return {} }, [Symbol.iterator]() { return this } });
say([...steps(3)]); for (const v of steps(5)) { if (v < 3) break } const [p, q] = steps(4); say(p, q, new Map([slow(['k', 1])]).get('k'), Array.from(slow({ length: 2, 0: 'x' })));
say(String(slow({ toString: () => 'text' })), slow({ valueOf: () => 4 }) * 2, JSON.stringify(slow({ toJSON: () => 'json' })), (function () { slow(arguments); arguments.length = 1; return [...arguments] })(1, 2));
const list = [1, 2]; Object.defineProperty(list, 'length', { writable: false }); try { list.push(3) } catch (e) { say(e.name) } list[2] = 1; say(list); const re = /a/g; re.lastIndex = 1; say(re.exec('aab').index, re.lastIndex, re.test('aab'), re.lastIndex);
say(JSON.parse(JSON.stringify(made())), Object.fromEntries(Object.entries(made())), Object.groupBy(texts, t => t.slice(0, 2)));
Promise.resolve(slow({ then(f) { f('late') } })); say(typeof globalThis.parseInt, Object.keys(Object.getOwnPropertyDescriptors(made())).length);
out.join('\\n')
"

pub fn names_that_their_slot_spells_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), program)
  assert engine.inspect(eng, value)
    == "'"
    <> "{:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:4,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> ",a,~,#233,#0,ab,abc,01,n#233,#26085,four,-1,fives,sixsix,seven77,writable,__prot__,@ABCZ_zy,lastIndex,nineninen,eight888,enumerable,a b,[]`{|}\\n"
    <> "[0:0,1:1,2:1,3:1,4:1,5:2,6:3,7:2,8:2,9:1,10:4,11:2,12:5,13:6,14:7,15:8,16:8,17:8,18:9,19:9,20:8,21:10,22:3,23:6,length~!:24}\\n"
    <> "234 {\"four\":4,\"lastIndex\":9,\"eight888\":8}\\n"
    <> "true false undefined undefined undefined\\n"
    <> "{:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:4,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6} {four:4,z:1,:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "4 9 8 {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,nineninen:9,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "{:2,a:3,~:3,#233:3,#0:3,ab:4,abc:5,01:4,n#233:4,#26085:3,four:6,-1:4,fives:7,sixsix:8,seven77:9,writable:10,__prot__:10,@ABCZ_zy:10,lastIndex:11,nineninen:11,eight888:10,enumerable:12,a b:5,[]`{|}:8}\\n"
    <> "{:2,a:3,~:3,#233:3,#0:3,writable:10,__prot__:10,@ABCZ_zy:10,lastIndex:11,nineninen:11,eight888:10,enumerable:12,a b:5,[]`{|}:8} ,a,~,#233,#0,writable,__prot__,@ABCZ_zy,lastIndex,nineninen,eight888,enumerable,a b,[]`{|}\\n"
    <> "{:2,a:3,~:3,#233:3,#0:3,writable:10,__prot__:10,@ABCZ_zy:10,lastIndex:11,nineninen:11,eight888:10,enumerable:12,a b:5,[]`{|}:8,four:back,fives:again}\\n"
    <> "four {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four~:4,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6} ,a,~,#233,#0,ab,abc,01,n#233,#26085,-1,fives,sixsix,seven77,writable,__prot__,@ABCZ_zy,lastIndex,nineninen,eight888,enumerable,a b,[]`{|} {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "still\\n"
    <> "still false false\\n"
    <> "TypeError\\n"
    <> "forced\\n"
    <> "{} forced\\n"
    <> "forced {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "got\\n"
    <> "four ,a,~,#233,#0,ab,abc,01,n#233,#26085,-1,fives,sixsix,seven77,writable,__prot__,@ABCZ_zy,lastIndex,nineninen,eight888,enumerable,a b,[]`{|},seen\\n"
    <> "{:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:1,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "false false {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four!:1,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "writable {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four!:1,-1:2,fives:5,sixsix:6,seven77:7,writable~:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6} ,a,~,#233,#0,ab,abc,01,n#233,#26085,four,-1,fives,sixsix,seven77,__prot__,@ABCZ_zy,lastIndex,nineninen,eight888,enumerable,a b,[]`{|} {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:1,-1:2,fives:5,sixsix:6,seven77:7,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "still\\n"
    <> "still false false\\n"
    <> "TypeError\\n"
    <> "forced\\n"
    <> "{} forced\\n"
    <> "forced {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:1,-1:2,fives:5,sixsix:6,seven77:7,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "got\\n"
    <> "writable ,a,~,#233,#0,ab,abc,01,n#233,#26085,four,-1,fives,sixsix,seven77,__prot__,@ABCZ_zy,lastIndex,nineninen,eight888,enumerable,a b,[]`{|},seen\\n"
    <> "{:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four!:1,-1:2,fives:5,sixsix:6,seven77:7,writable:1,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "false false {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four!:1,-1:2,fives:5,sixsix:6,seven77:7,writable!:1,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "eight888 {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four!:1,-1:2,fives:5,sixsix:6,seven77:7,writable!:1,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888~:8,enumerable:10,a b:3,[]`{|}:6} ,a,~,#233,#0,ab,abc,01,n#233,#26085,four,-1,fives,sixsix,seven77,writable,__prot__,@ABCZ_zy,lastIndex,nineninen,enumerable,a b,[]`{|} {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:1,-1:2,fives:5,sixsix:6,seven77:7,writable:1,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "still\\n"
    <> "still false false\\n"
    <> "TypeError\\n"
    <> "forced\\n"
    <> "{} forced\\n"
    <> "forced {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:1,-1:2,fives:5,sixsix:6,seven77:7,writable:1,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "got\\n"
    <> "eight888 ,a,~,#233,#0,ab,abc,01,n#233,#26085,four,-1,fives,sixsix,seven77,writable,__prot__,@ABCZ_zy,lastIndex,nineninen,enumerable,a b,[]`{|},seen\\n"
    <> "{:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four!:1,-1:2,fives:5,sixsix:6,seven77:7,writable!:1,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:1,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "false false {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four!:1,-1:2,fives:5,sixsix:6,seven77:7,writable!:1,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888!:1,enumerable:10,a b:3,[]`{|}:6}\\n"
    <> "seal {!:0,a!:1,~!:1,#233!:1,#0!:1,ab!:2,abc!:3,01!:2,n#233!:2,#26085!:1,four!:f,-1!:2,fives!:5,sixsix!:6,seven77!:7,writable!:8,__prot__!:8,@ABCZ_zy!:8,lastIndex!:9,nineninen!:9,eight888!:e,enumerable!:10,a b!:3,[]`{|}!:6#} false false true\\n"
    <> "freeze {!=:0,a!=:1,~!=:1,#233!=:1,#0!=:1,ab!=:2,abc!=:3,01!=:2,n#233!=:2,#26085!=:1,four!=:4,-1!=:2,fives!=:5,sixsix!=:6,seven77!=:7,writable!=:8,__prot__!=:8,@ABCZ_zy!=:8,lastIndex!=:9,nineninen!=:9,eight888!=:8,enumerable!=:10,a b!=:3,[]`{|}!=:6#} false true true\\n"
    <> "preventExtensions {:0,a:1,~:1,#233:1,#0:1,ab:2,01:2,n#233:2,#26085:1,four:f,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:e,enumerable:10,a b:3,[]`{|}:6#} true false false\\n"
    <> "{constructor~:fn,one~:fn,seven77~:fn,four~@} 9 4 \\n"
    <> "18\\n"
    <> "\\n"
    <> "true\\n"
    <> "true 2 true\\n"
    <> "2 F 0\\n"
    <> " true false\\n"
    <> "[0:2,1:1,2:0,length~!:3}\\n"
    <> "closed\\n"
    <> "closed\\n"
    <> "3 2 1 [0:x,1:undefined,length~!:2}\\n"
    <> "text 8 \"json\" [0:1,length~!:1}\\n"
    <> "TypeError\\n"
    <> "[0:1,1:2,length~!=:2}\\n"
    <> "1 2 false 0\\n"
    <> "{:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:4,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6} {:0,a:1,~:1,#233:1,#0:1,ab:2,abc:3,01:2,n#233:2,#26085:1,four:4,-1:2,fives:5,sixsix:6,seven77:7,writable:8,__prot__:8,@ABCZ_zy:8,lastIndex:9,nineninen:9,eight888:8,enumerable:10,a b:3,[]`{|}:6} {:[0:,length~!:1},a:[0:a,length~!:1},~:[0:~,length~!:1},#233:[0:é,length~!:1},#0:[0: ,length~!:1},ab:[0:ab,1:abc,length~!:2},01:[0:01,length~!:1},n#233:[0:né,length~!:1},#26085:[0:日,length~!:1},fo:[0:four,length~!:1},-1:[0:-1,length~!:1},fi:[0:fives,length~!:1},si:[0:sixsix,length~!:1},se:[0:seven77,length~!:1},wr:[0:writable,length~!:1},__:[0:__prot__,length~!:1},@A:[0:@ABCZ_zy,length~!:1},la:[0:lastIndex,length~!:1},ni:[0:nineninen,length~!:1},ei:[0:eight888,length~!:1},en:[0:enumerable,length~!:1},a :[0:a b,length~!:1},[]:[0:[]`{|},length~!:1}}\\n"
    <> "function 24"
    <> "'"
}
