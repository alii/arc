//// What an object says it has, in order, where no list of its keys is made for it first.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const telling =
  "
  const s = Symbol('s'), t = Symbol('t');
  const tell = o => [Object.getOwnPropertyNames(o), Object.getOwnPropertySymbols(o), Reflect.ownKeys(o)].map(ks => ks.map(String).join()).join(' | ');
  const many = (n, f) => { const o = {}; for (let i = 0; i < n; i++) o[f(i)] = i; return o };
"

pub fn of_objects_with_few_properties_test() {
  assert result(telling <> "
  [{}, { b: 1, a: 2 }, { b: 1, [s]: 2, a: 3, [t]: 4 }, { [s]: 1 }, { b: 1, 2: 2, 1: 1, [s]: 0 }, { get x() { return 1 }, y: 2 }, Object.freeze({ z: 1 })].map(tell).join(' ; ')") == "' |  |  ; b,a |  | b,a ; b,a | Symbol(s),Symbol(t) | b,a,Symbol(s),Symbol(t) ;  | Symbol(s) | Symbol(s) ; 1,2,b | Symbol(s) | 1,2,b,Symbol(s) ; x,y |  | x,y ; z |  | z'"
}

pub fn of_dictionaries_test() {
  assert result(telling <> "
  const o = many(40, i => i % 4 ? 'k' + i : i), long = many(33, i => 'a_longer_name_' + i);
  o[s] = 1; o['\\u00e9'] = 1; delete o.k5; o.k5 = 'again'; o[t] = 2;
  Object.defineProperty(o, 'hidden', { value: 1 }); Object.defineProperty(o, 'k9', { enumerable: false }); Object.defineProperty(o, 3, { get() {}, configurable: true }); Object.defineProperty(o, 'got', { get() {} });
  [o, long, many(40, i => 39 - i)].map(tell).join(' ; ')") == "'0,3,4,8,12,16,20,24,28,32,36,k1,k2,k3,k6,k7,k9,k10,k11,k13,k14,k15,k17,k18,k19,k21,k22,k23,k25,k26,k27,k29,k30,k31,k33,k34,k35,k37,k38,k39,é,k5,hidden,got | Symbol(s),Symbol(t) | 0,3,4,8,12,16,20,24,28,32,36,k1,k2,k3,k6,k7,k9,k10,k11,k13,k14,k15,k17,k18,k19,k21,k22,k23,k25,k26,k27,k29,k30,k31,k33,k34,k35,k37,k38,k39,é,k5,hidden,got,Symbol(s),Symbol(t) ; a_longer_name_0,a_longer_name_1,a_longer_name_2,a_longer_name_3,a_longer_name_4,a_longer_name_5,a_longer_name_6,a_longer_name_7,a_longer_name_8,a_longer_name_9,a_longer_name_10,a_longer_name_11,a_longer_name_12,a_longer_name_13,a_longer_name_14,a_longer_name_15,a_longer_name_16,a_longer_name_17,a_longer_name_18,a_longer_name_19,a_longer_name_20,a_longer_name_21,a_longer_name_22,a_longer_name_23,a_longer_name_24,a_longer_name_25,a_longer_name_26,a_longer_name_27,a_longer_name_28,a_longer_name_29,a_longer_name_30,a_longer_name_31,a_longer_name_32 |  | a_longer_name_0,a_longer_name_1,a_longer_name_2,a_longer_name_3,a_longer_name_4,a_longer_name_5,a_longer_name_6,a_longer_name_7,a_longer_name_8,a_longer_name_9,a_longer_name_10,a_longer_name_11,a_longer_name_12,a_longer_name_13,a_longer_name_14,a_longer_name_15,a_longer_name_16,a_longer_name_17,a_longer_name_18,a_longer_name_19,a_longer_name_20,a_longer_name_21,a_longer_name_22,a_longer_name_23,a_longer_name_24,a_longer_name_25,a_longer_name_26,a_longer_name_27,a_longer_name_28,a_longer_name_29,a_longer_name_30,a_longer_name_31,a_longer_name_32 ; 0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39 |  | 0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39'"
}

pub fn of_lists_test() {
  assert result(telling <> "
  const named = Object.assign([1, 2], { x: 1, [s]: 2 }), holes = [1, , 3], odd = [1, 2, 3];
  Object.defineProperty(odd, 1, { enumerable: false }); odd.y = 1; odd[9] = 1; const fixed = Object.assign([1, 2], { z: 1 }); Object.defineProperty(fixed, 'length', { writable: false });
  [[], [1, 2], named, holes, odd, new Array(3), /a(?<n>b)/.exec('ab'), Object.freeze([5]), fixed].map(tell).join(' ; ')") == "'length |  | length ; 0,1,length |  | 0,1,length ; 0,1,length,x | Symbol(s) | 0,1,length,x,Symbol(s) ; 0,2,length |  | 0,2,length ; 0,1,2,9,length,y |  | 0,1,2,9,length,y ; length |  | length ; 0,1,length,index,input,groups |  | 0,1,length,index,input,groups ; 0,length |  | 0,length ; 0,1,length,z |  | 0,1,length,z'"
}

pub fn of_classes_and_functions_test() {
  assert result(telling <> "
  class A { #p = 1; f = 2; static g = 3; static #q() {} a() {} #r() {} get b() { return 1 } [s]() {} static c() {} static [t]() {} }
  [A, A.prototype, new A, (() => 1), function f() { 'use strict' }, Math.max].map(tell).join(' ; ')") == "'length,name,prototype,c,g | Symbol(t) | length,name,prototype,c,g,Symbol(t) ; constructor,a,b | Symbol(s) | constructor,a,b,Symbol(s) ; f |  | f ; length,name |  | length,name ; length,name,prototype |  | length,name,prototype ; length,name |  | length,name'"
}

pub fn of_what_else_has_keys_test() {
  assert result(telling <> "
  const asked = [], p = new Proxy({ a: 1, [s]: 2 }, { ownKeys(t) { asked.push('ownKeys'); return Reflect.ownKeys(t) } });
  const args = (function () { return arguments })(1, 2);
  [new String('ab'), new Uint8Array(2), args, new Map, new Date(0), /x/g, p].map(tell).join(' ; ') + asked") == "'0,1,length |  | 0,1,length ; 0,1 |  | 0,1 ; 0,1,length,callee | Symbol(Symbol.iterator) | 0,1,length,callee,Symbol(Symbol.iterator) ;  |  |  ;  |  |  ; lastIndex |  | lastIndex ; a | Symbol(s) | a,Symbol(s)ownKeys,ownKeys,ownKeys'"
}

pub fn of_names_filed_under_one_number_test() {
  assert result(telling <> "
  const o = many(40, i => 'k' + i); o.ksjeg0Fdv = 1; o.blgsn3988 = 2;
  Object.getOwnPropertyNames(o).slice(-2).join() + Reflect.ownKeys({ ksjeg0Fdv: 1, blgsn3988: 2 })") == "'ksjeg0Fdv,blgsn3988ksjeg0Fdv,blgsn3988'"
}

pub fn a_list_of_keys_can_be_changed_test() {
  assert result(telling <> "
  const o = { a: 1, b: 2 }, one = Object.getOwnPropertyNames(o); one.push('c'); one[0] = 'z';
  const two = Reflect.ownKeys(o); two.length = 1;
  [one, two, Object.keys(o), tell(o)].join(' / ')") == "'z,b,c / a / a,b / a,b |  | a,b'"
}
