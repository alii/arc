//// a write to a property of a string, a number or another primitive, each answered as Node
//// does

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const setters =
  "
  const log = [];
  const on = (type, name, f) => Object.defineProperty(type.prototype, name, { configurable: true, set: f });
  on(String, 'you', function (x) { log.push('s' + x + typeof this) });
  on(Number, 'you', function (x) { 'use strict'; log.push('n' + x + typeof this) });
  on(Object, 'all', function (x) { 'use strict'; log.push('o' + x + typeof this) });
  const fails = f => { try { return f() } catch (e) { return e.name } };
"

pub fn an_inherited_setter_gets_the_value_and_the_primitive_test() {
  assert result(
      setters
      <> "'x'.you = 4; (5).you = 1; 'x'.all = 1; (5).all = 2; true.all = 3; Symbol.iterator.all = 4; 1n.all = 5; log.join()",
    )
    == "'s4object,n1number,o1string,o2number,o3boolean,o4symbol,o5bigint'"
}

pub fn so_does_one_named_by_a_value_test() {
  assert result(
      setters
      <> "let k = 'you', s = 'x', n = 5; s[k] = 8; n[k] = 9; s[{ toString: () => 'you' }] = 1; s.you += 1; n.you ||= 3; log.join()",
    )
    == "'s8object,n9number,s1object,sNaNobject,n3number'"
}

pub fn a_write_without_a_setter_throws_in_strict_code_only_test() {
  assert result(
      setters
      <> "const loose = f => { const s = 'abc'; s.x = 1; s[0] = 'z'; s[7] = 1; s.length = 9; (1).y = 2; return s + s.x + s.length };
const strict = [() => { 'use strict'; 'abc'.x = 1 }, () => { 'use strict'; 'abc'[0] = 'z' }, () => { 'use strict'; 'abc'[7] = 1 }, () => { 'use strict'; 'abc'.length = 9 }, () => { 'use strict'; 'abc'.you = 9 }, () => { 'use strict'; null.x = 1 }];
[fails(loose), ...strict.map(fails), log].join()",
    )
    == "'abcundefined3,TypeError,TypeError,TypeError,TypeError,,TypeError,s9object'"
}

pub fn a_key_is_turned_into_text_once_test() {
  assert result(
      setters
      <> "let asked = 0; const k = { toString() { asked++; return 'nothing' } }; 'x'[k] = 1; (5)[k] = 2; [asked, fails(() => { 'x'[{ toString() { throw new RangeError() } }] = 1 })].join()",
    )
    == "'2,RangeError'"
}
