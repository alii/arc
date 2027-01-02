import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// a name inside `with` is looked for in the object, what it inherits from, and then
// around it, and can be read, called and added to
pub fn names_in_with_test() {
  assert run(
      "
  function look(o) {
    var outside = 'out', s = '';
    with (o) { s += typeof own + own + inherited + outside + (isPrototypeOf === Object.prototype.isPrototypeOf) + me(); }
    return s;
  }
  function P() { this.own = 1; }
  P.prototype.inherited = 2;
  P.prototype.me = function () { return this.own; };
  var plain = new P(), big = new P(), out = [];
  for (var i = 0; i < 99; i++) big['x' + i] = i;
  big.outside = undefined;
  for (i = 0; i < 20; i++) out.push(look(plain), look(big));
  Array.from(new Set(out)).join()
  ",
    )
    == "'number12outtrue1,number12undefinedtrue1'"
}

// @@unscopables counts wherever in the chain it is, and for names that it only
// inherits from Object.prototype too
pub fn unscopables_in_with_test() {
  assert run(
      "
  var a = 'outer', out = [];
  function look(o) { with (o) { return [a, typeof isPrototypeOf, toString === globalThis.toString].join(); } }
  var list = { a: 1, [Symbol.unscopables]: { a: true } };
  var above = Object.create(list); above.a = 2;
  var below = Object.create({ a: 3 }); below[Symbol.unscopables] = { a: 1 };
  var off = { a: 4, [Symbol.unscopables]: { a: false, __proto__: null } };
  var other = { a: 5, [Symbol.toStringTag]: 'T' };
  for (var o of [list, above, below, off, other]) { o.toString = 1; look(o); out.push(look(o)); }
  out.join(' ')
  ",
    )
    == "'outer,function,true outer,function,true outer,function,true 4,function,false 5,function,false'"
}

// what runs code when it is looked at still does, in the order the spec has
pub fn with_over_getters_and_proxies_test() {
  assert run(
      "
  var log = [], x = 'outer';
  var getter = { get x() { log.push('get'); return this.y; }, y: 7 };
  var proxy = new Proxy({ x: 8 }, {
    has(t, k) { log.push('has ' + String(k)); return k in t; },
    get(t, k) { log.push('get ' + String(k)); return t[k]; },
  });
  function look(o) { with (o) { return x; } }
  [look(getter), look(proxy), look(Object.create(proxy)), look([]), look('text'), log.join()].join('|')
  ",
    )
    == "'7|8|8|outer|outer|get,has x,get Symbol(Symbol.unscopables),has x,get x,has x,get Symbol(Symbol.unscopables),has x,get x'"
}

pub fn names_deleted_from_with_test() {
  assert run(
      "
  var n = 'outer';
  function f(o) { with (o) { var a = n; n += 1; delete o.n; return [a, n, (n = 5, n)].join(); } }
  var o = { n: 1 }, first = f(o);
  [first, f({ n: 2 }), n, 'n' in o].join(' ')
  ",
    )
    == "'1,outer,5 2,5,5 5 false'"
}
