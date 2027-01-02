//// for...in over objects with many properties while those come and go, each answered as
//// Node does

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const walking =
  "
  const made = (n, f) => { const o = {}; for (let i = 0; i < n; i++) o[f(i)] = i; return o };
  // the keys of o, where acts[i] runs after the one at i
  const walk = (o, acts = []) => { const seen = []; let i = 0; for (const k in o) { seen.push(k); acts[i++]?.(o) } return seen };
  const short = n => made(n, i => 'k' + i), long = n => made(n, i => 'a_longer_name_' + i), mixed = n => made(n, i => i % 2 ? i : 'k' + i);
"

pub fn a_key_deleted_before_its_turn_is_left_out_test() {
  assert result(
      walking
      <> "[short(5), short(40), long(40), mixed(40), made(40, i => i * 2)].map(o => {
  const all = Object.keys(o), [a, b, c] = [all[1], all[3], all.at(-1)];
  const got = walk(o, [() => { delete o[a] }, () => { delete o[b] }, () => { delete o[c] }]);
  return got.length + got.slice(0, 3).join() + got.at(-1) + [a, b, c].some(k => got.includes(k));
}).join(' ')",
    )
    == "'3k0,k2,k4k4true 37k0,k2,k4k38false 37a_longer_name_0,a_longer_name_2,a_longer_name_4a_longer_name_38false 371,5,9k36false 370,4,876false'"
}

pub fn a_key_that_something_behind_the_object_has_too_is_kept_test() {
  assert result(
      walking
      <> "const o = short(40), list = made(40, i => i); Object.setPrototypeOf(o, { k5: 1 }); Object.setPrototypeOf(list, [7, 7, 7]);
const cut = (o, k) => walk(o, [() => { delete o[k] }]).includes(k);
[cut(o, 'k5'), cut(o, 'k6'), cut(list, '2'), cut(list, '3')].join()",
    )
    == "'true,false,true,false'"
}

pub fn keys_that_are_added_or_come_back_test() {
  assert result(walking <> "const o = short(40);
const got = walk(o, [() => { o.added = 1 }, () => { delete o.k7; o.k7 = 'again' }, () => { delete o.k9; Object.defineProperty(o, 'k9', { enumerable: true, get() { return 1 } }) }]);
[got.length, got.includes('added'), got.indexOf('k7'), got.indexOf('k9')].join()") == "'40,false,7,9'"
}

pub fn getters_hidden_and_private_properties_test() {
  assert result(
      walking <> "class A { #p = 1; z = 2; static has(o) { return #p in o } }
const o = new A; for (let i = 0; i < 40; i++) o['n' + i] = i;
Object.defineProperty(o, 'n3', { enumerable: false }); Object.defineProperty(o, 'got', { enumerable: true, get() { return 5 } });
Object.defineProperty(o, 7, { enumerable: true, get() { return 7 } }); Object.defineProperty(o, 8, { value: 8 }); o[2] = 2; o[Symbol('s')] = 1; o[''] = 0; o['\\u00e9'] = 1;
const got = walk(o); [got.length, got.slice(0, 5), got.slice(-3)].join(' ')",
    )
    == "'45 2,7,z,n0,n1 got,,é'"
}

pub fn objects_of_other_kinds_test() {
  assert result(
      walking
      <> "[new Map, new Date(0), function () {}, new Uint8Array(2), Object.assign([1, 2], { x: 1 })].map(o => {
  for (let i = 0; i < 40; i++) o['k' + i] = i;
  const got = walk(o, [() => { delete o.k20 }]);
  return got.length + got[0] + got.includes('k20');
}).join(' ')",
    )
    == "'39k0false 39k0false 39k0false 410false 420false'"
}
