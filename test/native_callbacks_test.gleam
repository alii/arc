//// Builtins given to other builtins as callbacks are mostly called in a shorter way,
//// so these look at values it has to leave to the general one, and at throws.

import arc/engine.{Returned}

const start =
  "
  var out = [];
  const log = (...v) => { out.push(v.join(' ')); };
  const show = (f) => { try { const r = f(); return Array.isArray(r) ? r.map((x) => typeof x + ':' + String(Object.is(x, -0) ? '-0' : x)).join('|') : String(r); } catch (e) { return e.name; } };
  const obj = { valueOf: () => 7, toString: () => 'obj' }, sym = Symbol('q');
  const bad = { valueOf() { throw new RangeError('v'); }, toString() { throw new EvalError('s'); } };
"

fn logged(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(engine.new(), start <> source <> ";out.join(', ')")
  engine.inspect(eng, value)
}

pub fn conversions_as_callbacks_test() {
  assert logged(
      "const all = [-0, 1.5, NaN, -Infinity, '', ' 0x1f ', 'é', null, undefined, true, 10n, obj, [], [3]];
  log(show(() => all.map(String))); log(show(() => all.map(Number))); log(show(() => all.map(Boolean))); log(all.filter(Boolean).length);",
    )
    == "'string:0|string:1.5|string:NaN|string:-Infinity|string:|string: 0x1f |string:é|string:null|string:undefined|string:true|string:10|string:obj|string:|string:3, number:-0|number:1.5|number:NaN|number:-Infinity|number:0|number:31|number:NaN|number:0|number:NaN|number:1|number:10|number:7|number:0|number:3, boolean:false|boolean:true|boolean:false|boolean:true|boolean:false|boolean:true|boolean:true|boolean:false|boolean:false|boolean:true|boolean:true|boolean:true|boolean:true|boolean:true, 9'"
}

pub fn throws_of_builtins_as_callbacks_test() {
  assert logged(
      "log(show(() => [sym].map(String)), show(() => [sym].map(Number)), show(() => [bad].map(String)), show(() => [bad].map(Number)), [bad].filter(Boolean).length);
  log(show(() => [1, sym].map(isNaN)), show(() => [1].map(Set.prototype.add)));
  const loop = {}; loop.toString = String.bind(null, loop); log(show(() => [loop].map(String)), show(() => String(loop)));
  let deep = 0; const down = () => { deep++; down(); }; for (let i = 0; i < 200; i++) show(() => [bad, sym].map(Number)); try { down(); } catch (e) { log(e.name, deep > 5000); }",
    )
    == "'string:Symbol(q) TypeError EvalError RangeError 1, TypeError TypeError, RangeError RangeError, RangeError true'"
}

pub fn arguments_of_builtins_as_callbacks_test() {
  assert logged(
      "log(show(() => ['10', '10', '10', '10'].map(parseInt)), show(() => ['1.5x', 'z', '-0'].map(parseFloat)));
  log(show(() => [1.5, -1.5, '2.5', 'a', -0.2, null].map(Math.round)), show(() => [1, 2].map(Math.max)), [1, 2].reduce(Math.max));
  log([new Proxy([], {})].some(Array.isArray), [{}, 1, []].map(Array.isArray), Array.from(['1', 2], Number), Array.from(new Set([1, 2]), String), [1, 2].flatMap(String));
  log('a1b22'.replace(/\\d+/g, Number), ['3', '1', '2'].sort(Number), new Uint8Array([4, 9]).map(Math.sqrt), [1, 2].forEach(String));
  log(['a', 'b'].map(Function.prototype.call, String.prototype.toUpperCase), [1, 2].filter(Set.prototype.has, new Set([2])), [1, 2, 3].values().map(String).toArray());",
    )
    == "'number:10|number:NaN|number:2|number:3 number:1.5|number:NaN|number:-0, number:2|number:-1|number:3|number:NaN|number:-0|number:0 number:NaN|number:NaN NaN, true false,false,true 1,2 1,2 1,2, a1b22 3,1,2 2,3 , A,B 2 1,2,3'"
}
