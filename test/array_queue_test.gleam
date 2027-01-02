import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// an array taken from and added to at the front keeps its elements at an
// offset. Every way in and out of it is checked against one that is never
// shifted, only rebuilt by a plain loop
pub fn a_shifted_array_is_like_any_other_test() {
  assert run(
      "
  var seed = 7;
  function rnd(n) { seed = (seed * 1103515245 + 12345) % 2147483648; return seed % n; }
  function rebuilt(a, start, removed, items) {
    var out = [];
    for (var i = 0; i < start; i++) if (i in a) out[i] = a[i];
    for (var j = 0; j < items.length; j++) out[start + j] = items[j];
    for (var k = start + removed; k < a.length; k++)
      if (k in a) out[k - removed + items.length] = a[k];
    out.length = a.length - removed + items.length;
    return out;
  }
  function same(a, b) {
    if (a.length !== b.length) return false;
    for (var i = 0; i < b.length; i++) if ((i in a) !== (i in b) || a[i] !== b[i]) return false;
    return Object.keys(a).join() === Object.keys(b).join();
  }
  var wrong = [];
  for (var size of [0, 3, 64, 65, 80, 400]) {
    var a = [], b = [];
    for (var i = 0; i < size; i++) { a.push(i); b.push(i); }
    for (var step = 0; step < 150; step++) {
      var op = rnd(9), at = rnd(a.length + 1), n = rnd(a.length - at + 1), v = 'v' + step;
      if (op < 3) { if (a.shift() !== b[0]) wrong.push('shifted'); if (b.length) b = rebuilt(b, 0, 1, []); }
      else if (op === 3) { a.unshift(v, step); b = rebuilt(b, 0, 0, [v, step]); }
      else if (op === 4) { a.splice(at, n >> 2, v); b = rebuilt(b, at, n >> 2, [v]); }
      else if (op === 5) { a.splice(0, n >> 2); b = rebuilt(b, 0, n >> 2, []); }
      else if (op === 6) { a.push(v); b[b.length] = v; }
      else if (op === 7 && at < a.length) { a[at] = v; b[at] = v; }
      else if (op === 8 && at < a.length) { delete a[at]; delete b[at]; }
      if (!same(a, b)) { wrong.push(size + ' step ' + step + ' op ' + op); break; }
    }
    if (a.concat([1]).length !== b.length + 1 || [...a].join() !== b.join() || a.slice(1, 9).join() !== b.slice(1, 9).join()
      || JSON.stringify(a) !== JSON.stringify(b) || a.indexOf(b[9]) !== b.indexOf(b[9])
      || String.apply(null, a) !== String.apply(null, b)
      || a.reverse().join() !== b.reverse().join()) wrong.push('reading ' + size);
    a.length = 2; b.length = 2;
    if (a.pop() !== b.pop() || a.join() !== b.join()) wrong.push('pop ' + size);
  }
  var far = []; for (var i = 0; i < 200; i++) far.push(i);
  far.shift(); far[5000000] = 'far';
  wrong.push(far.length, far[0], far[198], far[199], far[5000000]);
  var proto = []; for (var i = 0; i < 100; i++) proto.push(i);
  proto.shift();
  var heir = [, , 3]; Object.setPrototypeOf(heir, proto);
  wrong.push(heir.shift(), heir[0]);
  wrong.join()
  ",
    )
    == "'5000001,1,199,,far,1,2'"
}

pub fn a_long_queue_test() {
  assert run(
      "
  var q = [], sum = 0;
  for (var i = 0; i < 50000; i++) q.push(i);
  for (var i = 0; i < 50000; i++) { sum += q.shift(); if (i % 2) q.push(1); }
  while (q.length) sum += q.shift();
  for (var i = 0; i < 50000; i++) q.unshift(i);
  [sum, q.length, q[0], q[49999]].join()
  ",
    )
    == "'1250000000,50000,49999,0'"
}

pub fn a_map_emptied_from_the_front_test() {
  assert run(
      "
  var m = new Map(), sum = 0;
  for (var i = 0; i < 50000; i++) m.set(i, i);
  var it = m.keys(); it.next();
  for (var i = 0; i < 49990; i++) { var k = m.keys().next().value; sum += k; m.delete(k); }
  m.delete(49995); m.set('new', 1);
  var rest = it.next().value + ':' + [...m.keys()].join(' ');
  m.clear(); m.set('again', 1);
  [sum, rest, [...m.keys()].join(), it.next().value].join()
  ",
    )
    == "'1249475055,49990:49990 49991 49992 49993 49994 49996 49997 49998 49999 new,again,again'"
}

pub fn a_regexp_going_through_a_long_string_test() {
  assert run(
      "
  var out = [];
  for (var [part, len] of [['ab,', 60000], ['é日,', 60000]]) {
    var t = part.repeat(len / 3), re = /([^,]+),/g, m, n = 0, last;
    while ((m = re.exec(t))) { n++; last = m; }
    out.push(n, last[1], last.input === t, last.input.length);
    out.push(t.replace(/,/g, (c, at, all) => all === t ? ';' : '?') === t.replaceAll(',', ';'));
  }
  out.join()
  ",
    )
    == "'20000,ab,true,60000,true,20000,é日,true,60000,true'"
}

pub fn a_long_shifted_array_is_read_and_written_in_place_test() {
  assert run(
      "
  var a = [], wrong = [];
  for (var i = 0; i < 9000; i++) a.push(i);
  a.shift(); a.shift();
  for (var i = 0; i < a.length; i++) if (a[i] !== i + 2) wrong.push(i);
  for (var i = 0; i < a.length; i += 3) a[i] = -i;
  delete a[4000];
  for (var i = 0; i < a.length; i++)
    if (a[i] !== (i === 4000 ? undefined : i % 3 ? i + 2 : -i)) wrong.push(i);
  wrong.push(a.length, a[a.length], a[-1], 4000 in a);
  wrong.join()
",
    )
    == "'8998,,,false'"
}

// one element more or less is done without a list of all the others
pub fn one_element_more_or_less_test() {
  assert run(
      "
  const upTo = n => Array.from({ length: n }, (_, i) => i), wrong = [];
  const same = (a, b) => a.length === b.length && a.every((v, i) => v === b[i]) && Object.keys(a).length === b.length;
  for (const n of [0, 1, 2, 9, 62, 63, 64, 65, 66, 130]) {
    const check = (name, got, ...want) => { if (!got.every((g, i) => Array.isArray(g) ? same(g, want[i]) : g === want[i])) wrong.push(name + n); };
    const all = upTo(n), but = i => all.filter(x => x !== i), last = n - 1;
    let a = upTo(n); check('pop', [a.pop(), a], n ? last : undefined, but(last));
    a = upTo(n); a.length = n ? n - 1 : 0; check('length', [a], but(last));
    a = upTo(n); check('push', [a.push('x'), a.push('y', 'z'), a], n + 1, n + 3, [...all, 'x', 'y', 'z']);
    a = upTo(n); a.push(...upTo(40)); check('push many', [a], [...all, ...upTo(40)]);
    a = upTo(n); check('unshift', [a.unshift('x'), a], n + 1, ['x', ...all]);
    a = upTo(n); check('concat', [a.concat('x'), a.concat(), a.concat(a), [].concat(a), a], [...all, 'x'], all, [...all, ...all], all, all);
    a = upTo(n); check('slice', [a.slice(1), a.slice(0, -1), a.slice(), a], but(0), but(last), all, all);
    const [first, ...others] = a; check('rest', [others], but(0));
    (function () { const args = Array.prototype.slice.call(arguments, 1); args.push('x'); check('arguments', [args], [...but(0), 'x']); })(...a);
    for (const at of new Set([0, 1, 7, 8, n >> 1, n - 1, n, n + 1].filter(x => x >= 0))) {
      const before = all.slice(0, at), i = Math.min(at, n);
      a = upTo(n); check('less' + at + ':', [a.splice(at, 1), a], all.filter(x => x === at), but(at));
      a = upTo(n); check('other' + at + ':', [a.splice(at, 1, 'x'), a], all.filter(x => x === at), [...before, 'x', ...all.filter(x => x > at)]);
      a = upTo(n); check('more' + at + ':', [a.splice(at, 0, 'x'), a], [], [...before, 'x', ...all.filter(x => x >= at)]);
      a = upTo(n); check('many' + at + ':', [a.splice(at, 3, 'x', 'y'), a], all.filter(x => x >= at && x < at + 3), [...before, 'x', 'y', ...all.filter(x => x >= at + 3)]);
    }
    const hole = upTo(n); if (n > 1) { delete hole[1]; hole.pop(); hole.splice(0, 1); if (n > 2 && 0 in hole || hole.length !== n - 2) wrong.push('hole' + n); }
  }
  wrong.join()
  ",
    )
    == "''"
}

/// what an object with a length gets from push, as Node has it
pub fn push_on_what_is_no_array_test() {
  assert run(
      "
const out = [], show = x => JSON.stringify(x, (k, v) => v === undefined ? 'U' : v).replaceAll('\"', '`'), push = Array.prototype.push;
const log = f => { let v; try { v = f(); } catch (e) { v = e instanceof Error ? e.constructor.name : e; } out.push(show(v)); };
log(() => { const o = { length: 0, push }; return [o.push('a'), o.push('b', 'c'), o.push(), o]; });
log(() => { class Stack { constructor() { this.length = 0; } } Stack.prototype.push = push; const s = new Stack(); for (let i = 0; i < 40; i++) s.push(i); return [s.length, s[39], Object.keys(s).length]; });
log(() => { const o = { length: 2 ** 53 - 1 }; try { push.call(o, 1); } catch (e) { return [e.name, Object.keys(o)]; } });
log(() => { const o = { length: 2 ** 53 - 2 }; return [push.call(o, 1), Object.keys(o)]; });
log(() => { const o = { length: 2 ** 32 - 1 }; return [push.call(o, 1, 2), Object.keys(o)]; });
for (const length of ['2', 1.9, -3, NaN, null, undefined, { valueOf: () => 4 }, 2n]) log(() => { const o = { length }; return [push.call(o, 'x'), o]; });
log(() => { const o = {}; return [push.call(o, 'x'), o]; });
log(() => { const seen = [], o = { get length() { return 1; }, set length(v) { seen.push(v); } }; return [push.call(o, 'x'), seen, o[1]]; });
log(() => { const seen = [], o = Object.create({ set 0(v) { seen.push(v); } }, { length: { value: 0, writable: true } }); return [push.call(o, 'x', 'y'), seen, Object.keys(o)]; });
log(() => { 'use strict'; const o = Object.freeze({ length: 0 }); return push.call(o, 'x'); });
log(() => { const o = Object.defineProperty({}, 'length', { value: 0 }); try { push.call(o, 'x'); } catch (e) { return [e.name, o[0]]; } });
log(() => { const o = Object.preventExtensions({ length: 0 }); try { push.call(o, 'x'); } catch (e) { return [e.name, o.length]; } });
log(() => { Object.defineProperty(Object.prototype, 0, { value: 'up', writable: false, configurable: true }); try { const o = { length: 0 }; push.call(o, 'x'); } catch (e) { return e.name; } finally { delete Object.prototype[0]; } });
log(() => { const o = { length: 1, 0: 'a', 1: 'b', name: 'n' }; return [push.call(o, 'c'), o]; });
log(() => push.call('ab', 1)); log(() => push.call(5)); log(() => { const f = (a, b) => 1; try { push.call(f, 1); } catch (e) { return [e.name, f[2]]; } });
out.join('\\n')
",
    )
    == "'"
    <> "[1,3,3,{`0`:`a`,`1`:`b`,`2`:`c`,`length`:3}]\\n"
    <> "[40,39,41]\\n"
    <> "[`TypeError`,[`length`]]\\n"
    <> "[9007199254740991,[`length`,`9007199254740990`]]\\n"
    <> "[4294967297,[`length`,`4294967295`,`4294967296`]]\\n"
    <> "[3,{`2`:`x`,`length`:3}]\\n"
    <> "[2,{`1`:`x`,`length`:2}]\\n"
    <> "[1,{`0`:`x`,`length`:1}]\\n"
    <> "[1,{`0`:`x`,`length`:1}]\\n"
    <> "[1,{`0`:`x`,`length`:1}]\\n"
    <> "[1,{`0`:`x`,`length`:1}]\\n"
    <> "[5,{`4`:`x`,`length`:5}]\\n"
    <> "`TypeError`\\n"
    <> "[1,{`0`:`x`,`length`:1}]\\n"
    <> "[2,[2],`x`]\\n"
    <> "[2,[`x`],[`1`]]\\n"
    <> "`TypeError`\\n"
    <> "[`TypeError`,`x`]\\n"
    <> "[`TypeError`,0]\\n"
    <> "`TypeError`\\n"
    <> "[2,{`0`:`a`,`1`:`c`,`length`:2,`name`:`n`}]\\n"
    <> "`TypeError`\\n"
    <> "0\\n"
    <> "[`TypeError`,1]"
    <> "'"
}

/// against a plain loop, around the sizes where an array is kept differently
pub fn splice_and_concat_keep_every_element_test() {
  assert run(
      "
let seed = 11; const wrong = [], rnd = n => { seed = Math.imul(seed, 1664525) + 1013904223 | 0; return ((seed ^ seed >>> 15) >>> 0) % n; };
const list = n => { const a = []; for (let i = 0; i < n; i++) a.push(i); return a; };
const plain = (a, at, count, items) => { const out = []; for (let i = 0; i < at; i++) out.push(a[i]); for (const x of items) out.push(x); for (let i = at + count; i < a.length; i++) out.push(a[i]); return out; };
const same = (a, b) => { if (a.length !== b.length) return false; for (let i = 0; i < b.length; i++) if (a[i] !== b[i]) return false; return true; };
for (const size of [63, 64, 65, 79, 80, 81, 255, 256, 257, 272, 1000, 4097])
  for (const at of [0, 1, 15, 16, 17, size >> 1, size - 17, size - 1, size])
    for (const count of [0, 1, 16, size])
      for (const more of [0, 1, 15, 16, 17, 80]) {
        if (size > 300 && rnd(4)) continue;
        const a = list(size), items = list(more).map(x => 'v' + x), gone = Math.min(count, size - at), want = plain(a, at, gone, items);
        const copy = a.toSpliced(at, count, ...items), got = a.splice(at, count, ...items);
        if (!same(a, want) || !same(copy, want) || !same(got, list(size).slice(at, at + gone))) wrong.push([size, at, count, more].join(' '));
        a.push('end'); a.unshift('begin'); if (a[0] !== 'begin' || a[a.length - 1] !== 'end' || a[1] !== want[0] && want.length) wrong.push('after ' + [size, at, count, more].join(' '));
      }
for (const size of [0, 1, 63, 64, 65, 80, 300])
  for (const more of [0, 1, 15, 16, 17, 63, 64, 65, 300]) {
    const a = list(size), b = list(more).map(x => 'v' + x), want = plain(a, size, 0, b), joined = a.concat(b); a.push(...b);
    if (!same(a, want) || !same(joined, want) || !same([...list(size), ...b], want)) wrong.push('joined ' + size + ' ' + more);
  }
wrong.join()
",
    )
    == "''"
}
