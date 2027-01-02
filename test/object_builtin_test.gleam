import arc/engine.{Returned}
import arc/rt/types.{type JsValKind, KStr}
import rt_helpers

fn eval_js(source: String) -> JsValKind {
  let assert Ok(#(Returned(value:), _)) = engine.eval(engine.new(), source)
  rt_helpers.classify(value)
}

pub fn group_by_keys_are_enumerable_test() {
  assert eval_js(
      "Object.keys(Object.groupBy([1], function (x) { return 'a'; })).join(',')",
    )
    == KStr("a")
}

pub fn group_by_first_occurrence_order_test() {
  assert eval_js(
      "Object.keys(Object.groupBy([1, 2, 3, 4], function (x) { return x % 2 ? 'odd' : 'even'; })).join('|')",
    )
    == KStr("odd|even")
}

pub fn group_by_descriptor_shape_test() {
  assert eval_js(
      "var g = Object.groupBy(['x'], function () { return 'k'; });
       var d = Object.getOwnPropertyDescriptor(g, 'k');
       '' + d.writable + ',' + d.enumerable + ',' + d.configurable + ',' + d.value.join('');",
    )
    == KStr("true,true,true,x")
}

pub fn group_by_symbol_key_test() {
  assert eval_js(
      "var s = Symbol('k');
       var g = Object.groupBy([1, 2], function (x) { return x === 1 ? s : 'other'; });
       g[s].join(',') + '|' + Object.keys(g).join(',');",
    )
    == KStr("1|other")
}

pub fn assign_to_frozen_target_throws_test() {
  assert eval_js(
      "(function () {
         try { Object.assign(Object.freeze({ x: 1 }), { x: 2 }); return 'no throw'; }
         catch (e) { return e.name; }
       })()",
    )
    == KStr("TypeError")
}

pub fn from_entries_duplicate_key_keeps_position_test() {
  assert eval_js(
      "var o = Object.fromEntries([['a', 1], ['b', 2], ['a', 3]]);
       Object.keys(o).join(',') + '|' + o.a + o.b;",
    )
    == KStr("a,b|32")
}

pub fn from_entries_ignores_object_prototype_get_pollution_test() {
  assert eval_js(
      "Object.prototype.get = 42;
       var r = JSON.stringify(Object.fromEntries([['a', 1]]));
       delete Object.prototype.get;
       r;",
    )
    == KStr("{\"a\":1}")
}

pub fn from_entries_ignores_object_prototype_set_pollution_test() {
  assert eval_js(
      "Object.prototype.set = function () {};
       var r = JSON.stringify(Object.fromEntries([['a', 1]]));
       delete Object.prototype.set;
       r;",
    )
    == KStr("{\"a\":1}")
}

pub fn group_by_ignores_object_prototype_get_pollution_test() {
  assert eval_js(
      "Object.prototype.get = function () { throw new Error('boom'); };
       var r = JSON.stringify(Object.groupBy([1, 2], function () { return 'k'; }));
       delete Object.prototype.get;
       r;",
    )
    == KStr("{\"k\":[1,2]}")
}

pub fn a_property_that_cannot_be_defined_says_why_test() {
  assert eval_js(
      "var frozen = Object.freeze({ a: 1 });
       var refusing = new Proxy({}, { defineProperty: () => false });
       [
         () => Object.defineProperty(frozen, 'a', { value: 2 }),
         () => Object.defineProperties(frozen, { b: { value: 2 } }),
         () => Object.defineProperty(refusing, 'c', { value: 2 }),
       ].map((define) => { try { define(); } catch (e) { return e.message; } }).join('|');",
    )
    == KStr(
      "Cannot redefine property: a|Cannot define property b, object is not extensible|'defineProperty' on proxy: trap returned falsish for property 'c'",
    )
}

pub fn module_syntax_in_a_script_is_named_test() {
  assert eval_js(
      "['import a from \"a\"', 'export {}', 'import.meta'].map((source) => {
         try { new Function(source); } catch (e) { return e.message; }
       }).join('|');",
    )
    == KStr(
      "Cannot use import statement outside a module|Unexpected token 'export'|Cannot use 'import.meta' outside a module",
    )
}

// what node 26 says of the same script
pub fn constructors_have_their_small_properties_test() {
  assert eval_js(
      "var out = [Map, Set].map(function (C) {
         var d = Object.getOwnPropertyDescriptor(C, Symbol.species);
         return [d.get.name, d.set, d.enumerable, C[Symbol.species] === C].join();
       });
       [EvalError, RangeError, ReferenceError, SyntaxError, TypeError, URIError, AggregateError, SuppressedError].forEach(function (E) {
         var d = Object.getOwnPropertyDescriptor(E.prototype, 'message');
         if (d.value !== '' || !d.writable || d.enumerable || !d.configurable) out.push(E.name);
       });
       class Big extends BigInt {}
       out.push(Reflect.construct(Object, [], BigInt) instanceof BigInt);
       [() => new BigInt(1), () => new Big(1)].forEach(function (make) {
         try { out.push(make()); } catch (e) { out.push(String(e)); }
       });
       out.join('|');",
    )
    == KStr(
      "get [Symbol.species],,false,true|get [Symbol.species],,false,true|true|TypeError: BigInt is not a constructor|TypeError: BigInt is not a constructor",
    )
}
