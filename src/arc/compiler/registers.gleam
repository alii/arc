import arc/bytecode/opcode.{type Op}
import arc/internal/tuple_array
import arc/rt/bytecode
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{Some}
import gleam/result
import gleam/set.{type Set}

// picks up to eight slots to keep out of the locals tuple, where every write
// would copy it and a read has to find its place; a use inside a loop counts
// for more
pub fn assign_regs(
  ops: List(Op),
  // slots closures keep
  captured: Set(Int),
  // how many slots the tuple has
  size: Int,
) -> bytecode.Regs {
  let depths = loop_depths(ops)
  let write_cost = int.clamp(size / 4, 8, 64)
  let picked =
    slot_uses(ops, depths, 1, cold_pcs(ops), write_cost, [])
    |> sorted
    |> scores([])
    |> list.filter(fn(score) {
      let SlotScore(slot:, writes:, score:) = score
      case writes {
        // has to pay for being loaded and saved around calls
        0 -> score >= worth_loading
        _ -> !set.contains(captured, slot)
      }
    })
    |> list.sort(fn(a, b) { int.compare(b.score, a.score) })
  let none = bytecode.no_register
  case picked {
    [] -> bytecode.NoRegs
    [a] -> bytecode.Regs(a.slot, none, none, none, none, none, none, none)
    [a, b] -> bytecode.Regs(a.slot, b.slot, none, none, none, none, none, none)
    [a, b, c] ->
      bytecode.Regs(a.slot, b.slot, c.slot, none, none, none, none, none)
    [a, b, c, d, ..more] -> {
      let #(e, f, g, h) = more_regs(more, ops, depths, size)
      bytecode.Regs(a.slot, b.slot, c.slot, d.slot, e, f, g, h)
    }
  }
}

// a call saves four registers, or all eight for a function that uses more than
// four, so those have to save more copying of the tuple than calls add
fn more_regs(
  more: List(SlotScore),
  ops: List(Op),
  depths: List(Int),
  size: Int,
) -> #(Int, Int, Int, Int) {
  let none = bytecode.no_register
  let written = list.filter(more, fn(e) { e.writes > 0 }) |> list.take(4)
  let writes = list.fold(written, 0, fn(sum, e) { sum + e.writes })
  let saved = writes * int.max(1, size / 8)
  use <- bool.lazy_guard(saved <= call_weight(ops, depths, 0), fn() {
    #(none, none, none, none)
  })
  case written {
    [] -> #(none, none, none, none)
    [e] -> #(e.slot, none, none, none)
    [e, f] -> #(e.slot, f.slot, none, none)
    [e, f, g] -> #(e.slot, f.slot, g.slot, none)
    [e, f, g, h, ..] -> #(e.slot, f.slot, g.slot, h.slot)
  }
}

fn call_weight(ops: List(Op), depths: List(Int), sum: Int) -> Int {
  case ops {
    [] -> sum
    [op, ..ops] -> {
      let #(depth, depths) = next_depth(depths)
      case opcode.is_call(op) {
        True -> call_weight(ops, depths, sum + weight(depth))
        False -> call_weight(ops, depths, sum)
      }
    }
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

// nesting depth per pc from backward jumps, or nothing when there are none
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
  use <- bool.guard(dict.is_empty(deltas), [])
  let #(_, rev) =
    list.index_fold(ops, #(0, []), fn(acc, _op, i) {
      let d = acc.0 + { dict.get(deltas, i + 1) |> result.unwrap(0) }
      #(d, [d, ..acc.1])
    })
  list.reverse(rev)
}

fn next_depth(depths: List(Int)) -> #(Int, List(Int)) {
  case depths {
    [] -> #(0, [])
    [depth, ..depths] -> #(depth, depths)
  }
}

// the pcs of each UnpackArray's general arm, up to where its fast arm jumps
fn cold_pcs(ops: List(Op)) -> Set(Int) {
  let misses = {
    use misses, op <- list.fold(ops, [])
    case op {
      opcode.UnpackArray(miss:, ..) -> [miss, ..misses]
      _ -> misses
    }
  }
  use <- bool.guard(misses == [], set.new())
  let code = tuple_array.from_list(ops)
  use cold, miss <- list.fold(misses, set.new())
  case tuple_array.element(miss - 1, code) {
    opcode.Jump(done) if done > miss ->
      int.range(from: miss, to: done, with: cold, run: set.insert)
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
  SlotScore(slot: Int, score: Int, writes: Int)
}

// one use of a slot is packed into an integer: the slot over the score it gets
// over the weight of a write, or over the one bit that says it has to stay in
// the tuple. Sorting brings the uses of each slot together, in far less memory
// than a dict that changes with each use
const slot_bits = 40

const score_bits = 16

const pinned = 0x8000

fn use_of(slot: Int, score: Int, last: Int) -> Int {
  int.bitwise_shift_left(slot, slot_bits)
  |> int.bitwise_or(int.bitwise_shift_left(score, score_bits))
  |> int.bitwise_or(last)
}

fn slot_uses(
  ops: List(Op),
  depths: List(Int),
  pc: Int,
  cold: Set(Int),
  write_cost: Int,
  uses: List(Int),
) -> List(Int) {
  case ops {
    [] -> uses
    [op, ..ops] -> {
      let #(depth, depths) = next_depth(depths)
      let w = weight(depth)
      let uses = {
        // only ops that know nothing but the tuple write these
        use uses, slot <- list.fold(opcode.pinned_slots(op), uses)
        [use_of(slot, 0, pinned), ..uses]
      }
      let uses = case set.contains(cold, pc) {
        True -> uses
        False -> {
          use uses, #(slot, is_write) <- list.fold(opcode.slot_uses(op), uses)
          case is_write, reads_by_literal(op) && slot <= 8 {
            True, _ -> [use_of(slot, w * write_cost, w), ..uses]
            False, True -> [use_of(slot, w, 0), ..uses]
            False, False -> [use_of(slot, w * 3, 0), ..uses]
          }
        }
      }
      slot_uses(ops, depths, pc + 1, cold, write_cost, uses)
    }
  }
}

// adds up sorted uses, leaving out the slots that have to stay in the tuple
fn scores(uses: List(Int), acc: List(SlotScore)) -> List(SlotScore) {
  case uses {
    [] -> list.reverse(acc)
    [use_, ..] -> {
      let slot = int.bitwise_shift_right(use_, slot_bits)
      let #(score, is_pinned, rest) =
        score_of(uses, SlotScore(slot:, score: 0, writes: 0), False)
      case is_pinned {
        True -> scores(rest, acc)
        False -> scores(rest, [score, ..acc])
      }
    }
  }
}

fn score_of(
  uses: List(Int),
  sum: SlotScore,
  is_pinned: Bool,
) -> #(SlotScore, Bool, List(Int)) {
  let SlotScore(slot:, score:, writes:) = sum
  case uses {
    [use_, ..rest] -> {
      use <- bool.guard(int.bitwise_shift_right(use_, slot_bits) != slot, #(
        sum,
        is_pinned,
        uses,
      ))
      let added = int.bitwise_shift_right(use_, score_bits)
      let score = score + int.bitwise_and(added, 0xffffff)
      case int.bitwise_and(use_, 0xffff) {
        last if last == pinned ->
          score_of(rest, SlotScore(slot:, score:, writes:), True)
        written ->
          score_of(
            rest,
            SlotScore(slot:, score:, writes: writes + written),
            is_pinned,
          )
      }
    }
    [] -> #(sum, is_pinned, [])
  }
}

@external(erlang, "lists", "sort")
fn sorted(uses: List(Int)) -> List(Int)
