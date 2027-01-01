import arc/bytecode/opcode.{type Op}
import arc/internal/tuple_array
import arc/rt/bytecode
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{Some}
import gleam/result
import gleam/set.{type Set}

// picks up to eight slots to keep out of the locals tuple, where every write
// would copy it and a read has to find its place; a use inside a loop counts
// for more
pub fn assign_regs(
  code: tuple_array.TupleArray(Op),
  pinned: Set(Int),
  // how many slots the tuple has
  size: Int,
) -> bytecode.Regs {
  let ops = tuple_array.to_list(code)
  let depths = loop_depths(ops)
  let write_cost = int.clamp(size / 4, 8, 64)
  // rewritten is what ops that only know the tuple write
  let #(scores, rewritten) =
    score_slots(
      ops,
      depths,
      1,
      cold_pcs(code),
      write_cost,
      dict.new(),
      set.new(),
    )
  let picked =
    dict.to_list(scores)
    |> list.filter(fn(e) {
      let #(slot, SlotScore(writes:, score:)) = e
      case writes {
        // has to pay for being loaded and saved around calls
        0 -> score >= worth_loading && !set.contains(rewritten, slot)
        _ -> !set.contains(pinned, slot) && !set.contains(rewritten, slot)
      }
    })
    |> list.sort(fn(a, b) {
      let #(_, SlotScore(score: score_a, ..)) = a
      let #(_, SlotScore(score: score_b, ..)) = b
      int.compare(score_b, score_a)
    })
  let none = bytecode.no_register
  case picked {
    [] -> bytecode.NoRegs
    [#(a, _)] -> bytecode.Regs(a, none, none, none, none, none, none, none)
    [#(a, _), #(b, _)] ->
      bytecode.Regs(a, b, none, none, none, none, none, none)
    [#(a, _), #(b, _), #(c, _)] ->
      bytecode.Regs(a, b, c, none, none, none, none, none)
    [#(a, _), #(b, _), #(c, _), #(d, _), ..more] -> {
      let #(e, f, g, h) = more_regs(more, ops, depths, size)
      bytecode.Regs(a, b, c, d, e, f, g, h)
    }
  }
}

// a call saves four registers, or all eight for a function that uses more than
// four, so those have to save more copying of the tuple than calls add
fn more_regs(
  more: List(#(Int, SlotScore)),
  ops: List(Op),
  depths: List(Int),
  size: Int,
) -> #(Int, Int, Int, Int) {
  let none = bytecode.no_register
  let written = list.filter(more, fn(e) { { e.1 }.writes > 0 }) |> list.take(4)
  let writes = list.fold(written, 0, fn(sum, e) { sum + { e.1 }.writes })
  let saved = writes * int.max(1, size / 8)
  use <- bool.lazy_guard(saved <= call_weight(ops, depths, 0), fn() {
    #(none, none, none, none)
  })
  case written {
    [] -> #(none, none, none, none)
    [#(e, _)] -> #(e, none, none, none)
    [#(e, _), #(f, _)] -> #(e, f, none, none)
    [#(e, _), #(f, _), #(g, _)] -> #(e, f, g, none)
    [#(e, _), #(f, _), #(g, _), #(h, _), ..] -> #(e, f, g, h)
  }
}

fn call_weight(ops: List(Op), depths: List(Int), sum: Int) -> Int {
  case ops, depths {
    [op, ..ops], [depth, ..depths] ->
      case opcode.is_call(op) {
        True -> call_weight(ops, depths, sum + weight(depth))
        False -> call_weight(ops, depths, sum)
      }
    _, _ -> sum
  }
}

fn weight(depth: Int) -> Int {
  case depth {
    0 -> 1
    1 -> 16
    2 -> 256
    _ -> 4096
  }
}

// nesting depth per pc from backward jumps
fn loop_depths(ops: List(Op)) -> List(Int) {
  let deltas =
    list.index_fold(ops, dict.new(), fn(acc, op, i) {
      let pc = i + 1
      case opcode.jump_target(op) {
        Some(t) if t <= pc ->
          acc
          |> dict.upsert(t, fn(v) { option.unwrap(v, 0) + 1 })
          |> dict.upsert(pc + 1, fn(v) { option.unwrap(v, 0) - 1 })
        _ -> acc
      }
    })
  use <- bool.lazy_guard(dict.is_empty(deltas), fn() {
    list.map(ops, fn(_) { 0 })
  })
  let #(_, rev) =
    list.index_fold(ops, #(0, []), fn(acc, _op, i) {
      let d = acc.0 + { dict.get(deltas, i + 1) |> result.unwrap(0) }
      #(d, [d, ..acc.1])
    })
  list.reverse(rev)
}

// the pcs of each UnpackArray's general arm, up to where its fast arm jumps
fn cold_pcs(code: tuple_array.TupleArray(Op)) -> Set(Int) {
  use cold, op <- list.fold(tuple_array.to_list(code), set.new())
  case op {
    opcode.UnpackArray(miss:, ..) ->
      case tuple_array.element(miss - 1, code) {
        opcode.Jump(done) if done > miss ->
          int.range(from: miss, to: done, with: cold, run: set.insert)
        _ -> cold
      }
    _ -> cold
  }
}

// one read by position in a loop
const worth_loading = 48

// these find an early slot nearly as fast as a register
fn reads_by_literal(op: Op) -> Bool {
  case op {
    opcode.GetLocal(..)
    | opcode.GetLocalField(..)
    | opcode.GetLocalFieldKeep(..)
    | opcode.GetLocalFieldCall(..) -> True
    _ -> False
  }
}

type SlotScore {
  SlotScore(score: Int, writes: Int)
}

fn score_slots(
  ops: List(Op),
  depths: List(Int),
  pc: Int,
  cold: Set(Int),
  write_cost: Int,
  scores: Dict(Int, SlotScore),
  rewritten: Set(Int),
) -> #(Dict(Int, SlotScore), Set(Int)) {
  case ops, depths {
    [op, ..ops], [d, ..depths] -> {
      let w = weight(d)
      let uses = case set.contains(cold, pc) {
        True -> []
        False -> opcode.slot_uses(op)
      }
      let scores =
        list.fold(uses, scores, fn(scores, used) {
          let #(slot, is_write) = used
          let SlotScore(score:, writes:) =
            dict.get(scores, slot)
            |> result.unwrap(SlotScore(score: 0, writes: 0))
          let score = case is_write, reads_by_literal(op) && slot <= 8 {
            True, _ ->
              SlotScore(score: score + w * write_cost, writes: writes + w)
            False, True -> SlotScore(score: score + w, writes:)
            False, False -> SlotScore(score: score + w * 3, writes:)
          }
          dict.insert(scores, slot, score)
        })
      let rewritten = list.fold(opcode.pinned_slots(op), rewritten, set.insert)
      score_slots(ops, depths, pc + 1, cold, write_cost, scores, rewritten)
    }
    _, _ -> #(scores, rewritten)
  }
}
