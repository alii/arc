// matchAll and named groups, for regexps that take the quick way through and
// ones that can't. The expectations are what Node gives

import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn match_all_test() {
  assert eval_string(
      "var show = (m) => [...m, m.index].join(':'), list = (it) => [...it].map(show).join(' ');
       var at = (r, i) => (r.lastIndex = i, r);
       [list('a1b22'.matchAll(/([a-z])(\\d)/g)), list('abc'.matchAll(/x*/g)),
        list('éaéb'.matchAll(/[a-z]|$/g)), list('aaba'.matchAll(/a/gy)),
        list('aaaa'.matchAll(at(/a/g, 2))), list('aaaa'.matchAll(at(/a/g, 9))),
        list(/a/[Symbol.matchAll]('aaa')), list(at(/a/y, 1)[Symbol.matchAll]('baa')),
        list('a.b'.matchAll('.')), Array.from('a1b2'.matchAll(/\\d/g), (m) => m[0]),
        RegExp.lastMatch, RegExp.leftContext].join('|')",
    )
    == "'a1:a:1:0 b2:b:2:2|:0 :1 :2 :3|a:1 b:3 :4|a:0 a:1|a:2 a:3||a:0|a:1|a:0 .:1 b:2|1,2|2|a1b'"
}

pub fn match_all_iterator_test() {
  assert eval_string(
      "var it = 'a1b2c3'.matchAll(/\\d/g), proto = Object.getPrototypeOf(it);
       var threw = [undefined, {}, [][Symbol.iterator]()].map((it) => {
         try { proto.next.call(it) } catch (e) { return e.name } });
       var out = [String(it), Reflect.ownKeys(it).length, Reflect.ownKeys(proto).map(String), proto.next.length,
        Object.getPrototypeOf(proto) === Iterator.prototype, threw, it.next().value[0]];
       for (var m of it) { out.push(m.index); break }
       var next = it.next.bind(it); it.next = () => ({ done: true });
       out.push([...it].length, next().value[0], next().done, next().done);
       out.join('|')",
    )
    == "'[object RegExp String Iterator]|0|next,Symbol(Symbol.toStringTag)|0|true|TypeError,TypeError,TypeError|1|3|0|3|true|true'"
}

pub fn match_all_with_a_changed_exec_test() {
  assert eval_string(
      "var exec = RegExp.prototype.exec, seen = [];
       function watch(s) { seen.push(this.lastIndex + this.flags); return exec.call(this, s) }
       var steps = (it, n) => { var out = [];
         for (var i = 0; i < 4; i++) { RegExp.prototype.exec = i < n ? exec : watch;
           var r = it.next(); out.push(r.done || r.value[0] + r.value.index) }
         RegExp.prototype.exec = exec; return out };
       class R extends RegExp { exec(s) { var m = super.exec(s); if (m) m[0] += '!'; return m } }
       var own = /a/g; own.exec = () => null;
       var late = /a/g; late.lastIndex = { valueOf() { late.compile('b', 'g'); return 0 } };
       [steps('a1é2é'.matchAll(/\\d/g), 1), steps('é'.matchAll(/$/g), 1), steps(''.matchAll(/(?:)/g), 1),
        steps('é2'.matchAll(/\\d/g), 0), seen, [...'aa'.matchAll(new R('a', 'g'))].map((m) => m[0]),
        [...'aa'.matchAll(own)].length, [...'abab'.matchAll(late)].map((m) => m.index)].join('|')",
    )
    == "'11,23,true,true|1,true,true,true|0,true,true,true|21,true,true,true|2g,4g,2g,1g,0g,2g|a!,a!|2|0,2'"
}

// whichever way the matches are gone through, it shows what the iterator's own
// methods do, called one by one. Node gives the same number too
pub fn match_all_gone_through_test() {
  assert eval_string(
      "var out = [], proto = Object.getPrototypeOf(''.matchAll(/a/g)), base = Object.getPrototypeOf(proto);
// by hand, which asks for the iterator and every step as the spec does
function byHand(it, step) {
  var i = it[Symbol.iterator](), next = i.next, got = [];
  for (;;) { var r = next.call(i); if (r.done) return got; got.push(r.value.join() + r.value.index); if (step && step(got.length)) { if (i.return) i.return(); return got; } }
}
function byLoop(it, step) {
  var got = [];
  for (var m of it) { got.push(m.join() + m.index); if (step && step(got.length)) break; }
  return got;
}
function bySpread(it) { return [...it].map((m) => m.join() + m.index); }
function byFrom(it) { return Array.from(it, (m) => m.join() + m.index); }
var calls = 0, native = { exec: RegExp.prototype.exec, next: proto.next }, usual = native.exec;
var exec = function (s) { calls++; return native.exec.call(this, s); };
var makers = [() => 'a1é2b'.matchAll(/(\\d)|é/g), () => 'ab'.matchAll(/$|/g), () => 'x'.matchAll(/y/g), () => 'aab'.matchAll(/a/gy),
  () => { var it = 'aaa'.matchAll(/a/g); it.next(); return it; }, () => { var it = 'a'.matchAll(/a/g); it.next(); it.next(); return it; },
  () => { var it = 'aaa'.matchAll(/a/g); it.next = () => ({ done: true }); return it; },
  () => { var it = 'aa'.matchAll(/a/g); it.return = () => { calls += 10; return {}; }; return it; },
  () => { var it = 'aa'.matchAll(/a/g); it[Symbol.iterator] = () => [['own']].values(); return it; },
  () => /a/[Symbol.matchAll]('aaa'), () => 'aa'.matchAll(Object.assign(/a/g, { exec })),
  () => Object.setPrototypeOf('aa'.matchAll(/a/g), { __proto__: proto, get next() { calls++; return native.next; } })];
var steps = [undefined, (n) => n == 1, (n) => { RegExp.prototype.exec = n == 1 ? exec : native.exec; },
  (n) => { proto.next = function () { calls += 100; return native.next.call(this); }; }, (n) => { base.return = () => { calls += 1000; return {}; }; return true; },
  (n) => { out.push(RegExp.lastMatch + RegExp.$1 + RegExp.leftContext); /q/.test('q'); }];
function outcome(f) { calls = 0; out = []; try { var v = f(); } catch (e) { v = e.name; } RegExp.prototype.exec = usual; proto.next = native.next; delete base.return; return [v, calls, out, RegExp.lastMatch].join(); }
var wrong = [], seen = 0;
function check(name) {
  makers.forEach((make, i) => {
    steps.forEach((step, j) => { /z/.test('z'); var a = outcome(() => byLoop(make(), step)); /z/.test('z'); var b = outcome(() => byHand(make(), step)); seen++; if (a != b) wrong.push(name + i + ':' + j + ' ' + a + ' not ' + b); });
    /z/.test('z'); var full = outcome(() => byHand(make()));
    for (let f of [bySpread, byFrom]) { /z/.test('z'); var a = outcome(() => f(make())); seen++; if (a != full) wrong.push(name + i + f.name + ' ' + a + ' not ' + full); }
  });
}
check('plain '); check('again ');
RegExp.prototype.exec = usual = exec; check('exec '); RegExp.prototype.exec = usual = native.exec;
var own = base[Symbol.iterator];
Object.defineProperty(base, Symbol.iterator, { configurable: true, writable: true, value() { calls++; return this; } });
check('iterator ');
Object.defineProperty(base, Symbol.iterator, { configurable: true, writable: true, value: own });
Object.defineProperty(proto, Symbol.iterator, { configurable: true, value() { calls++; return [['mine']].values(); } });
check('own iterator '); delete proto[Symbol.iterator];
check('back ');
wrong.concat(seen).join('|')",
    )
    == "'576'"
}

pub fn match_all_of_a_restored_engine_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "var it = 'a1é2b3'.matchAll(/\\d/g), first = it.next().value[0]",
    )
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(eng, "first + [...it].map((m) => m[0] + m.index)")
  assert engine.inspect(eng, value) == "'123,35'"
}

pub fn named_groups_test() {
  assert eval_string(
      "var r = /(?<y>\\d{4})-(?<m>\\d\\d)(?<z>x)?/, m = r.exec('on 2024-01'), g = m.groups;
       var keys = []; for (var k in g) keys.push(k);
       var before = JSON.stringify([g, Object.getOwnPropertyDescriptor(g, 'm'), { ...g }, Object.keys(g), keys]);
       g.y = 1; delete g.m; g.more = 2; Object.freeze(g);
       var odd = /(?<__proto__>x)(?<constructor>y)/.exec('xy').groups;
       var many = ''; for (var i = 0; i < 70; i++) many += `(?<n${i}>.)?`;
       var wide = RegExp(many).exec('abc').groups, times = 0;
       for (var i = 0; i < 20; i++) { var { y, m } = r.exec('2024-0' + i % 10).groups; times += +y + +m }
       [before, JSON.stringify([g, r.exec('2025-02').groups]), Object.getPrototypeOf(g) === null, 'z' in g,
        Object.getOwnPropertyNames(odd), odd.__proto__, odd.constructor, Object.keys(wide).length,
        wide.n2, wide.n69, times].join('|')",
    )
    == "'[{\"y\":\"2024\",\"m\":\"01\"},{\"value\":\"01\",\"writable\":true,\"enumerable\":true,\"configurable\":true},{\"y\":\"2024\",\"m\":\"01\"},[\"y\",\"m\",\"z\"],[\"y\",\"m\",\"z\"]]|[{\"y\":1,\"more\":2},{\"y\":\"2025\",\"m\":\"02\"}]|true|true|__proto__,constructor|x|y|70|c||40570'"
}

pub fn named_groups_elsewhere_test() {
  assert eval_string(
      "var s = '2024-01 and 2025-12', r = /(?<y>\\d{4})-(?<m>\\d\\d)(?<none>x)?/g;
       [s.replace(r, '$<m>/$<y>$<none>$<other>[$&$2]'), s.replace(/(\\d+)/g, '$<y>$1'),
        s.replace(r, (...a) => JSON.stringify(a.pop())), s.replace(/(?<y>\\d+)/, '<$<y>>'),
        JSON.stringify([...s.matchAll(/(?<y>\\d)-(?<m>\\d)/dg)].map((m) => [m.indices, m.indices.groups])),
        s.split(/(?<d>-)/)].join('|')",
    )
    == "'01/2024[2024-0101] and 12/2025[2025-1212]|$<y>2024-$<y>01 and $<y>2025-$<y>12|{\"y\":\"2024\",\"m\":\"01\"} and {\"y\":\"2025\",\"m\":\"12\"}|<2024>-01 and 2025-12|[[[[3,6],[3,4],[5,6]],{\"y\":[3,4],\"m\":[5,6]}],[[[15,18],[15,16],[17,18]],{\"y\":[15,16],\"m\":[17,18]}]]|2024,-,01 and 2025,-,12'"
}

// Node 22 doesn't know these yet
pub fn one_name_for_two_groups_test() {
  assert eval_string(
      "var r = /(?:(?<v>a)x|(?<v>b)y)(?<w>c)?/g, s = 'axc by bz';
       JSON.stringify([...s.matchAll(r)].map((m) => [m, m.groups, Object.keys(m.groups)]))
         + s.replace(r, '[$<v>$<w>]')",
    )
    == "'[[[\"axc\",\"a\",null,\"c\"],{\"v\":\"a\",\"w\":\"c\"},[\"v\",\"w\"]],[[\"by\",null,\"b\",null],{\"v\":\"b\"},[\"v\",\"w\"]]][ac] [b] bz'"
}
