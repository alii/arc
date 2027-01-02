import arc/bytecode/opcode.{type Op}
import arc/rt/bytecode
import gleam/bool
import gleam/int
import gleam/list
import gleam/set

/// Picks up to eight slots to keep out of the locals tuple, where every write
/// would copy it and a read has to find its place. A use inside a loop counts
/// for more
pub fn assign_regs(
  uses: List(Use),
  // how many slots the tuple has
  size: Int,
  // slots closures keep
  captured: List(Int),
) -> bytecode.Regs {
  let assert [SlotScore(writes: calls, ..), ..scores] =
    scores(sorted(uses), calls, 0, 0, False)
  // one that is only read has to pay for being loaded and saved around calls
  let worth =
    list.filter(scores, fn(score) {
      score.writes > 0 || score.score >= worth_loading
    })
  let none = bytecode.no_register
  use <- bool.guard(worth == [], bytecode.NoRegs)
  let captured = set.from_list(captured)
  let picked =
    worth
    |> list.filter(fn(score) {
      score.writes == 0 || !set.contains(captured, score.slot)
    })
    |> list.sort(fn(a, b) { int.compare(b.score, a.score) })
  case picked {
    [] -> bytecode.NoRegs
    [a] -> bytecode.Regs(a.slot, none, none, none, none, none, none, none)
    [a, b] -> bytecode.Regs(a.slot, b.slot, none, none, none, none, none, none)
    [a, b, c] ->
      bytecode.Regs(a.slot, b.slot, c.slot, none, none, none, none, none)
    [a, b, c, d, ..more] -> {
      let #(e, f, g, h) = more_regs(more, calls, size)
      bytecode.Regs(a.slot, b.slot, c.slot, d.slot, e, f, g, h)
    }
  }
}

// a call saves four registers, or all eight for a function that uses more than
// four, so those have to save more copying of the tuple than calls add
fn more_regs(
  more: List(SlotScore),
  calls: Int,
  size: Int,
) -> #(Int, Int, Int, Int) {
  let none = bytecode.no_register
  let written = list.filter(more, fn(e) { e.writes > 0 }) |> list.take(4)
  let writes = list.fold(written, 0, fn(sum, e) { sum + e.writes })
  let saved = writes * int.max(1, size / 8)
  case saved <= calls, written {
    True, _ | False, [] -> #(none, none, none, none)
    False, [e] -> #(e.slot, none, none, none)
    False, [e, f] -> #(e.slot, f.slot, none, none)
    False, [e, f, g] -> #(e.slot, f.slot, g.slot, none)
    False, [e, f, g, h, ..] -> #(e.slot, f.slot, g.slot, h.slot)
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

/// what a write to a slot of a tuple this big counts for
pub fn write_cost(size: Int) -> Int {
  int.clamp(size / 4, 8, 64)
}

// one read by position in a loop
const worth_loading = 48

type SlotScore {
  SlotScore(slot: Int, score: Int, writes: Int)
}

/// One use of a slot packed into an integer: the slot over the score it gets
/// over the weight of a write, or over the one bit that says it has to stay in
/// the tuple. Sorting brings the uses of each slot together, in far less memory
/// than a dict that changes with each use
pub type Use =
  Int

const slot_bits = 40

const score_bits = 16

const pinned = 0x8000

// no slot is at this place, so calls are counted as writes to it
const calls = 0

fn use_of(slot: Int, score: Int, last: Int) -> Use {
  int.bitwise_shift_left(slot, slot_bits)
  |> int.bitwise_or(int.bitwise_shift_left(score, score_bits))
  |> int.bitwise_or(last)
}

// a read by an op that finds an early slot nearly as fast as a register
fn read_by_literal(slot: Int, weight: Int) -> Use {
  case slot <= 8 {
    True -> use_of(slot, weight, 0)
    False -> read(slot, weight)
  }
}

fn read(slot: Int, weight: Int) -> Use {
  use_of(slot, weight * 3, 0)
}

fn write(slot: Int, weight: Int, cost: Int) -> Use {
  use_of(slot, weight * cost, weight)
}

// a slot of an op that knows nothing but the tuple
fn pin(slot: Int) -> Use {
  use_of(slot, 0, pinned)
}

/// Adds what an op inside this many loops does with the slots it names, which
/// opcode.slot_uses and opcode.pinned_slots list too
pub fn add_uses(
  op: Op,
  depth: Int,
  write_cost: Int,
  uses: List(Use),
) -> List(Use) {
  let w = weight(depth)
  case op {
    opcode.GetLocal(i)
    | opcode.GetLocalField(i, _)
    | opcode.GetLocalFieldKeep(i, _) -> [read_by_literal(i, w), ..uses]
    opcode.PutLocal(i) -> [write(i, w, write_cost), ..uses]
    opcode.GetBoxed(i)
    | opcode.GetBoxedOnce(i)
    | opcode.PutBoxed(i)
    | opcode.PutBoxedCheckInit(i)
    | opcode.PutLocalCheckInit(i)
    | opcode.BoxLocal(i) -> [pin(i), ..uses]
    opcode.BoxLocals(slots:, ..) ->
      list.fold(slots, uses, fn(uses, i) { [pin(i), ..uses] })
    // ops that save the registers when they enter bytecode
    opcode.Call(..)
    | opcode.CallEval(..)
    | opcode.CallMethod(..)
    | opcode.CallConstructor(..)
    | opcode.CallNew(..)
    | opcode.CallSpread(..)
    | opcode.CallMethodSpread(..)
    | opcode.CallConstructorSpread(..)
    | opcode.GetFieldCall(..) -> [use_of(calls, 0, w), ..uses]
    opcode.ApplyArguments(slot: i, ..) -> [pin(i), use_of(calls, 0, w), ..uses]
    opcode.GetFieldCall1(_, i) -> [read(i, w), use_of(calls, 0, w), ..uses]
    opcode.GetLocalFieldCall(i, _) -> [
      read_by_literal(i, w),
      use_of(calls, 0, w),
      ..uses
    ]
    opcode.JumpIfLocal(i, _, _)
    | opcode.PutLocalConstField(i, _, _)
    | opcode.DefineLocalConstField(i, _, _)
    | opcode.BinOpLocal(_, i)
    | opcode.BinOpLocalConst(_, i, _)
    | opcode.BinOpLocalField(_, i, _)
    | opcode.CmpLocalConstJump(i, _, _, _, _) -> [read(i, w), ..uses]
    opcode.IncLocal(i)
    | opcode.DecLocal(i)
    | opcode.IncLocalJump(i, _)
    | opcode.PostIncLocal(i)
    | opcode.PostDecLocal(i)
    | opcode.IncLocalCmpConstJump(i, _, _, _, _, _) -> [
      read(i, w),
      write(i, w, write_cost),
      ..uses
    ]
    opcode.IncLocalCmpLocalJump(i, _, r, _, _, _) -> [
      read(i, w),
      write(i, w, write_cost),
      read(r, w),
      ..uses
    ]
    opcode.CmpLocalLocalJump(a, b, _, _, _)
    | opcode.PutLocalLocalField(a, b, _)
    | opcode.BinOpLocalLocal(_, a, b)
    | opcode.GetElemLocals(a, b) -> [read(a, w), read(b, w), ..uses]
    opcode.GetElemPostInc(a, b) -> [
      read(a, w),
      read(b, w),
      write(b, w, write_cost),
      ..uses
    ]
    opcode.BinOpPut(_, d) | opcode.BinOpConstPut(_, _, d) -> [
      write(d, w, write_cost),
      ..uses
    ]
    opcode.BinOpLocalPut(_, i, d) -> [
      read(i, w),
      write(d, w, write_cost),
      ..uses
    ]
    opcode.BinOpLocalLocalPut(_, a, b, d) -> [
      read(a, w),
      read(b, w),
      write(d, w, write_cost),
      ..uses
    ]
    _ -> uses
  }
}

/// the same for an op that hardly ever runs. It only matters to those slots that
/// have to stay in the tuple, and for its calls
pub fn add_cold_uses(
  op: Op,
  depth: Int,
  write_cost: Int,
  uses: List(Use),
) -> List(Use) {
  add_uses(op, depth, write_cost, [])
  |> list.filter(fn(use_) {
    int.bitwise_and(use_, 0xffff) == pinned
    || int.bitwise_shift_right(use_, slot_bits) == calls
  })
  |> list.append(uses)
}

// adds up sorted uses, leaving out the slots that have to stay in the tuple
fn scores(
  uses: List(Use),
  slot: Int,
  score: Int,
  writes: Int,
  is_pinned: Bool,
) -> List(SlotScore) {
  case uses {
    [] if is_pinned -> []
    [] -> [SlotScore(slot:, score:, writes:)]
    [use_, ..rest] ->
      case int.bitwise_shift_right(use_, slot_bits) {
        same if same == slot -> {
          let added = int.bitwise_shift_right(use_, score_bits)
          let score = score + int.bitwise_and(added, 0xffffff)
          case int.bitwise_and(use_, 0xffff) {
            last if last == pinned -> scores(rest, slot, score, writes, True)
            written -> scores(rest, slot, score, writes + written, is_pinned)
          }
        }
        next if is_pinned -> scores(uses, next, 0, 0, False)
        next -> [
          SlotScore(slot:, score:, writes:),
          ..scores(uses, next, 0, 0, False)
        ]
      }
  }
}

@external(erlang, "lists", "sort")
fn sorted(uses: List(Use)) -> List(Use)
