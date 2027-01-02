//// short scripts run one after the other by an engine that holds a lot

import arc/engine
import gleam/int

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(run: fn() -> a) -> Int

// the engine holds more than a test may
@external(erlang, "rt_helpers_ffi", "in_another_process")
fn in_another_process(work: fn() -> a) -> a

fn run_scripts(held: Int) -> Int {
  use <- in_another_process
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "const held = Array.from({ length: "
        <> int.to_string(held)
        <> " }, (_, i) => ({ i, next: [i] }));",
    )
  use <- reductions
  use eng, n <- int.range(from: 0, to: 400, with: eng)
  let assert Ok(#(_, eng)) =
    engine.eval(eng, "held[" <> int.to_string(n) <> "].i + 1")
  eng
}

// each had the vm copy all that the engine holds, twice over
pub fn a_script_costs_no_more_where_much_is_held_test() {
  assert run_scripts(200_000) < 10 * run_scripts(2000)
}
