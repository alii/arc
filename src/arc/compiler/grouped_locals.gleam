import arc/bytecode/opcode.{type IrOp, IrFinal, IrLabel}
import arc/compiler/assemble
import arc/compiler/peephole
import arc/internal/tuple_array.{type TupleArray}
import arc/rt/bytecode.{group_size as size}
import arc/rt/types.{type JsVal}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

// Every write of a local copies the tuple that holds them all, which a bundle's
// outermost function, with thousands of them, feels. So a function with many
// keeps most of them in groups at the end of the frame, each a tuple of its own,
// and a write copies one group and the short frame.
//
// Slots keep their numbers up to the end of the parameters, where the grouped
// ones start, counted on from there. The ones its loops use most move in between,
// where ops can name them and registers hold them

/// where a function's locals went
pub type Layout {
  Layout(
    // the first slot that may be grouped
    from: Int,
    // how many slots come before it, as the frame has them
    before: Int,
    // those that aren't grouped, each with its place behind them
    kept: Dict(Int, Int),
    // the length of the frame, whose last group holds the first grouped slots
    local_count: Int,
  )
}

// with fewer than this, the copies cost less than the groups
const fewest = 96

const most_kept = 16

/// groups a function's locals, if it has enough of them. Its code comes and goes
/// newest first
pub fn group(
  code: List(IrOp),
  from from: Int,
  before before: Int,
  count count: Int,
  // slots that closures take, which they know by number
  captured captured: List(Int),
) -> Option(#(List(IrOp), Layout)) {
  use <- bool.guard(count - from < fewest, None)
  use Survey(code:, uses:, by_number:, ..) <- option.map(survey(
    code,
    from,
    Survey([], dict.new(), set.from_list(captured), 0, dict.new()),
  ))
  let kept =
    dict.to_list(uses)
    |> list.filter(fn(entry) { !set.contains(by_number, entry.0) })
    |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
    |> list.take(most_kept)
    |> list.index_map(fn(entry, i) { #(entry.0, i) })
    |> dict.from_list
  let groups = { count - from + size - 1 } / size
  // a frame comes in these sizes, and the groups have to stay last in it
  let local_count = { before + dict.size(kept) + groups + 7 } / 8 * 8
  let layout = Layout(from:, before:, kept:, local_count:)
  let #(unset, code) = peephole.needed_marks(code)
  let #(grouped, near) = list.partition(unset, is_grouped(layout, _))
  let first =
    IrFinal(opcode.GroupLocals(from, first_values(grouped, from, groups)))
  let done = list.fold(near, [first], mark)
  #(rewrite(code, layout, done), layout)
}

fn is_grouped(layout: Layout, slot: Int) -> Bool {
  slot >= layout.from && !dict.has_key(layout.kept, slot)
}

/// the index a slot has in the frame, past its end for a grouped one
pub fn placed(layout: Layout, slot: Int) -> Int {
  case dict.get(layout.kept, slot) {
    Ok(nth) -> layout.before + nth
    Error(Nil) -> slot - layout.from + layout.local_count
  }
}

// finding out

type Survey {
  Survey(
    // oldest first
    code: List(IrOp),
    // how much the loops use each slot
    uses: Dict(Int, Int),
    // slots that can't move
    by_number: Set(Int),
    // how many loops are around the code that comes next
    depth: Int,
    // for each label the code has gone past or that starts a loop, how many jumps
    // behind it come back to it
    labels: Dict(Int, Int),
  )
}

// nothing for code with an op that has to find its slot in the frame
fn survey(code: List(IrOp), from: Int, seen: Survey) -> Option(Survey) {
  case code {
    [] -> Some(seen)
    [op, ..rest] -> {
      let after = [op, ..seen.code]
      case op {
        IrFinal(opcode.GetLocal(slot))
          | IrFinal(opcode.PutLocal(slot))
          if slot >= from && seen.depth > 0
        -> {
          let uses = {
            use count <- dict.upsert(seen.uses, slot)
            option.unwrap(count, 0) + weight(seen.depth)
          }
          survey(rest, from, Survey(..seen, code: after, uses:))
        }
        IrFinal(opcode.BoxLocal(slot)) -> {
          let by_number = set.insert(seen.by_number, slot)
          survey(rest, from, Survey(..seen, code: after, by_number:))
        }
        IrFinal(opcode.BoxLocals(slots:, ..)) -> {
          let by_number = list.fold(slots, seen.by_number, set.insert)
          survey(rest, from, Survey(..seen, code: after, by_number:))
        }
        IrFinal(opcode.ApplyArguments(slot:, ..))
          | IrFinal(opcode.PutLocalCheckInit(slot))
          | IrFinal(opcode.PutBoxedCheckInit(slot))
          if slot >= from
        -> None
        IrFinal(opcode.CallEval(..)) -> None
        IrFinal(_) | opcode.IrLine(_) ->
          survey(rest, from, Survey(..seen, code: after))
        IrLabel(label) -> {
          let back = dict.get(seen.labels, label.id) |> result.unwrap(0)
          let depth = seen.depth - back
          // jumps from here on go forward to it
          let labels = dict.insert(seen.labels, label.id, -1)
          survey(rest, from, Survey(..seen, code: after, depth:, labels:))
        }
        _ -> {
          let seen = list.fold(assemble.label_refs(op), seen, jump)
          survey(rest, from, Survey(..seen, code: after))
        }
      }
    }
  }
}

fn jump(seen: Survey, to: opcode.LabelId) -> Survey {
  case dict.get(seen.labels, to.id) |> result.unwrap(0) {
    -1 -> seen
    back ->
      Survey(
        ..seen,
        depth: seen.depth + 1,
        labels: dict.insert(seen.labels, to.id, back + 1),
      )
  }
}

fn weight(depth: Int) -> Int {
  case depth {
    1 -> 1
    2 -> 16
    _ -> 256
  }
}

// writing it

fn first_values(
  unset: List(Int),
  from: Int,
  groups: Int,
) -> List(TupleArray(JsVal)) {
  let empty = tuple_array.repeat(types.mk_undefined(), size)
  let by_group = list.group(unset, fn(slot) { { slot - from } / size })
  use groups, nth <- int.range(from: 0, to: groups, with: [])
  let group = case dict.get(by_group, nth) {
    Ok(slots) -> {
      use group, slot <- list.fold(slots, empty)
      tuple_array.set_element({ slot - from } % size + 1, group, types.mk_tdz())
    }
    Error(Nil) -> empty
  }
  [group, ..groups]
}

fn mark(done: List(IrOp), slot: Int) -> List(IrOp) {
  [
    IrFinal(opcode.PutLocal(slot)),
    IrFinal(opcode.PushConst(types.mk_tdz())),
    ..done
  ]
}

// takes the code oldest first. The peephole pass doesn't know the ops for groups,
// so what it does for the others' has to be done here
fn rewrite(code: List(IrOp), layout: Layout, done: List(IrOp)) -> List(IrOp) {
  case code {
    [] -> done
    [
      IrFinal(opcode.PushConst(value)) as push,
      IrFinal(opcode.PutLocal(_)) as put,
      ..rest
    ] ->
      case value == types.mk_tdz() {
        True -> {
          let #(unset, rest) = peephole.needed_marks(code)
          let done = {
            use done, slot <- list.fold(unset, done)
            [moved(IrFinal(opcode.PutLocal(slot)), layout), push, ..done]
          }
          rewrite(rest, layout, done)
        }
        False -> rewrite(rest, layout, [moved(put, layout), push, ..done])
      }
    // a statement x++
    [
      IrFinal(get),
      IrFinal(opcode.UnaryOp(opcode.ToNumeric)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.UnaryOp(_)) as step,
      IrFinal(put),
      IrFinal(opcode.Pop),
      ..rest
    ] ->
      case updates(get, put, layout) {
        True ->
          rewrite(rest, layout, [
            moved(IrFinal(put), layout),
            step,
            moved(IrFinal(get), layout),
            ..done
          ])
        False -> {
          let assert [first, ..rest] = code
          rewrite(rest, layout, [moved(first, layout), ..done])
        }
      }
    // a store whose value nothing takes
    [
      IrFinal(opcode.Dup) as dup,
      IrFinal(put),
      IrFinal(opcode.Pop) as pop,
      ..rest
    ] ->
      case written(put) {
        Some(slot) ->
          case is_grouped(layout, slot) {
            True -> rewrite(rest, layout, [moved(IrFinal(put), layout), ..done])
            False -> rewrite(rest, layout, [pop, IrFinal(put), dup, ..done])
          }
        None -> rewrite([IrFinal(put), pop, ..rest], layout, [dup, ..done])
      }
    [op, ..rest] -> rewrite(rest, layout, [moved(op, layout), ..done])
  }
}

fn written(op: opcode.Op) -> Option(Int) {
  case op {
    opcode.PutLocal(slot) | opcode.PutBoxed(slot) -> Some(slot)
    _ -> None
  }
}

fn updates(get: opcode.Op, put: opcode.Op, layout: Layout) -> Bool {
  case get, put {
    opcode.GetLocal(a), opcode.PutLocal(b)
    | opcode.GetBoxed(a), opcode.PutBoxed(b)
    -> a == b && is_grouped(layout, a)
    _, _ -> False
  }
}

fn moved(op: IrOp, layout: Layout) -> IrOp {
  case op {
    IrFinal(opcode.GetLocal(slot)) ->
      in_group(op, slot, layout, opcode.GetGrouped)
    IrFinal(opcode.PutLocal(slot)) ->
      in_group(op, slot, layout, opcode.PutGrouped)
    IrFinal(opcode.GetBoxed(slot)) | IrFinal(opcode.GetBoxedOnce(slot)) ->
      in_group(op, slot, layout, opcode.GetGroupedBoxed)
    IrFinal(opcode.PutBoxed(slot)) ->
      in_group(op, slot, layout, opcode.PutGroupedBoxed)
    IrFinal(opcode.BoxLocal(slot)) ->
      in_group(op, slot, layout, opcode.BoxGrouped)
    _ -> op
  }
}

fn in_group(
  op: IrOp,
  slot: Int,
  layout: Layout,
  grouped: fn(Int, Int) -> opcode.Op,
) -> IrOp {
  use <- bool.guard(!is_grouped(layout, slot), op)
  let nth = slot - layout.from
  IrFinal(grouped(layout.local_count - nth / size, nth % size + 1))
}
