//// A loop over names finds what somebody adds to the prototypes that all arrays
//// and objects share, though the agent remembers that these have nothing to list

import arc/engine.{Returned}
import arc/rt/types.{KStr}
import rt_helpers

fn text_of(source: String) -> String {
  let assert Ok(#(Returned(value:), _)) =
    engine.eval(engine.new(), names_of <> source)
  let assert KStr(text) = rt_helpers.classify(value)
  text
}

const names_of =
  "const out = []; const names = o => { const found = [];"
  <> "for (const k in o) found.push(k); return found.join() };"
  <> "const look = () => out.push(names([1, 2]) + ' ' + names({ x: 1 }));"
  <> "look(); look();"

pub fn a_property_that_comes_and_goes_test() {
  assert text_of(
      "Array.prototype.a = 1; look(); delete Array.prototype.a; look();"
      <> "Object.prototype.o = 1; look(); look(); delete Object.prototype.o; look();"
      <> "out.join('|')",
    )
    == "0,1 x|0,1 x|0,1,a x|0,1 x|0,1,o x,o|0,1,o x,o|0,1 x"
}

pub fn a_method_that_becomes_enumerable_test() {
  assert text_of(
      "const list = (o, k, enumerable) => Object.defineProperty(o, k, { enumerable });"
      <> "list(Array.prototype, 'map', true); look(); list(Array.prototype, 'map', false);"
      <> "list(Object.prototype, 'valueOf', true); look();"
      <> "list(Object.prototype, 'valueOf', false); look(); out.slice(2).join('|')",
    )
    == "0,1,map x|0,1,valueOf x,valueOf|0,1 x"
}

pub fn an_element_or_another_prototype_test() {
  assert text_of(
      "Array.prototype.push(7, 8, 9); look(); Array.prototype.length = 0; look();"
      <> "Object.prototype[5] = 7; look(); delete Object.prototype[5]; look();"
      <> "Object.setPrototypeOf(Array.prototype, { p: 1 }); look();"
      <> "Object.setPrototypeOf(Array.prototype, Object.prototype); look();"
      <> "out.slice(2).join('|')",
    )
    == "0,1,2 x|0,1 x|0,1,5 x,5|0,1 x|0,1,p x|0,1 x"
}
