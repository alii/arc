import arc/engine.{Returned}

fn run(body: String) -> String {
  let eng = engine.new()
  let source = "(function () { 'use strict'; " <> body <> " })()"
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// a block whose only declaration is an empty pattern has a scope all the same:
// without one the blocks after it would each take the scope of the next
pub fn a_block_that_declares_no_name_test() {
  assert run(
      "{ try { [] = 4; try { { const [] = ''; } } catch (e) { } } catch (e) { return e.constructor.name; } }",
    )
    == "'TypeError'"
  assert run(
      "{ { let {} = 1; } try { null.x; } catch (e) { return e.constructor.name; } }",
    )
    == "'TypeError'"
  assert run(
      "const all = []; { { const [] = []; } for (const a of [1, 2]) { let b = a; all.push(() => a + b); } } return all.map(f => f()).join();",
    )
    == "'2,4'"
}
