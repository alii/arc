import arc/bytecode/key
import arc/bytecode/line_table.{type LineTable}
import arc/bytecode/opcode.{
  type IrOp, type LabelId, type Op, type Pc, IrAsyncLoopTake,
  IrAsyncYieldStarResume, IrBinOp, IrCmpConstJump, IrCmpJump,
  IrCmpLocalConstJump, IrCmpLocalLocalJump, IrDefineAccessor, IrDefineField,
  IrDefineMethod, IrDeleteField, IrFinal, IrGetField, IrGetFieldKeep, IrGosub,
  IrIncLocalCmpConstJump, IrIncLocalCmpLocalJump, IrIncLocalJump, IrIterateView,
  IrJump, IrJumpIfFalse, IrJumpIfFalseOrPop, IrJumpIfLocal, IrJumpIfNotNullish,
  IrJumpIfNotNullishOrPop, IrJumpIfNullish, IrJumpIfTrue, IrJumpIfTrueOrPop,
  IrJumpUndefinedIfNullish, IrLabel, IrLine, IrPushTry, IrPutField, IrSpread,
  IrSwitchOn, IrUnpackArray, IrWithDeleteVar, IrWithGetRefValue, IrWithGetVar,
  IrWithGetVarThis, IrWithMakeRef, IrWithPutRefValue, IrWithPutVar,
}
import arc/compiler/peephole
import arc/compiler/registers
import arc/internal/tuple_array.{type TupleArray}
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

pub type Assembled {
  Assembled(
    ops: List(Op),
    lines: LineTable,
    // what the ops do with the slots, for assign_regs
    uses: List(registers.Use),
  )
}

/// where the slots that the code names are in the frame
pub type Slots {
  Slots(
    // the first ones are captures that have a tuple of their own
    nested: Int,
    // counted from 1
    position: fn(Int) -> Int,
    // how many positions the frame has
    size: Int,
  )
}

/// turns a function's code, which comes newest first, into the ops it runs
pub fn assemble(code: List(IrOp), slots: Slots) -> Assembled {
  case with_suffixes(code, [], [], 0) {
    #(code, [], _) -> {
      let no_labels =
        Labels(places: tuple_array.from_list([]), loops: None, op_count: 0)
      assemble_ops(peephole.run(code), slots, no_labels, [])
    }
    #(code, suffixes, count) -> {
      let suffixes = tuple_array.filled(count, [], suffixes)
      let #(code, live) = thread_jumps(code, suffixes, [], [])
      let live = tuple_array.filled(count, False, live)
      let code = drop_dead_labels(code, live, []) |> peephole.run
      let #(labels, misses) = place_labels(code, count)
      let cold =
        general_arms(code, misses, labels, [])
        |> list.sort(fn(a, b) { int.compare(b.1, a.1) })
      assemble_ops(code, slots, labels, cold)
    }
  }
}

// Labels are numbered from 0 within a function, so what is known of each is in a tuple,
// at the place after its number

// the code in order, for each label what follows it, and how many labels there are
fn with_suffixes(
  code: List(IrOp),
  after: List(IrOp),
  suffixes: List(#(Int, List(IrOp))),
  count: Int,
) -> #(List(IrOp), List(#(Int, List(IrOp))), Int) {
  case code {
    [] -> #(after, suffixes, count)
    [IrLabel(opcode.LabelId(id)) as label, ..code] -> {
      let suffixes = [#(id + 1, skip_markers(after)), ..suffixes]
      with_suffixes(code, [label, ..after], suffixes, int.max(count, id + 1))
    }
    [op, ..code] -> with_suffixes(code, [op, ..after], suffixes, count)
  }
}

fn skip_markers(code: List(IrOp)) -> List(IrOp) {
  case code {
    [IrLabel(_), ..rest] | [IrLine(_), ..rest] -> skip_markers(rest)
    _ -> code
  }
}

// a jump to a jump goes where that one does, and one to a return returns.
// Gives the code newest first, and the labels it still goes to
fn thread_jumps(
  code: List(IrOp),
  suffixes: TupleArray(List(IrOp)),
  live: List(#(Int, Bool)),
  acc: List(IrOp),
) -> #(List(IrOp), List(#(Int, Bool))) {
  case code {
    [] -> #(acc, live)
    [IrFinal(_) as op, ..rest] | [IrLine(_) as op, ..rest] ->
      thread_jumps(rest, suffixes, live, [op, ..acc])
    [IrJump(l), ..rest] -> {
      let target = follow(suffixes, l, 0)
      case tuple_array.element(target.id + 1, suffixes) {
        [IrFinal(opcode.Return) as ret, ..] ->
          thread_jumps(rest, suffixes, live, [ret, ..acc])
        [IrFinal(opcode.PushConst(_)) as c, IrFinal(opcode.Return) as ret, ..] ->
          thread_jumps(rest, suffixes, live, [ret, c, ..acc])
        _ ->
          thread_jumps(rest, suffixes, [#(target.id + 1, True), ..live], [
            IrJump(target),
            ..acc
          ])
      }
    }
    [op, ..rest] -> {
      let live = case label_refs(op) {
        [] -> live
        [label] -> [#(label.id + 1, True), ..live]
        labels -> {
          use live, label <- list.fold(labels, live)
          [#(label.id + 1, True), ..live]
        }
      }
      thread_jumps(rest, suffixes, live, [op, ..acc])
    }
  }
}

fn follow(
  suffixes: TupleArray(List(IrOp)),
  label: LabelId,
  hops: Int,
) -> LabelId {
  case tuple_array.element(label.id + 1, suffixes) {
    [IrJump(next), ..] if hops < 8 -> follow(suffixes, next, hops + 1)
    _ -> label
  }
}

// takes the code newest first and gives it in order
fn drop_dead_labels(
  code: List(IrOp),
  live: TupleArray(Bool),
  after: List(IrOp),
) -> List(IrOp) {
  case code {
    [] -> after
    [IrLabel(l) as op, ..code] ->
      case tuple_array.element(l.id + 1, live) {
        True -> drop_dead_labels(code, live, [op, ..after])
        False -> drop_dead_labels(code, live, after)
      }
    [op, ..code] -> drop_dead_labels(code, live, [op, ..after])
  }
}

type Labels {
  Labels(
    // how many ops come after each, or -1 for one that the code doesn't have
    places: TupleArray(Int),
    // what each is to the loops, if there are any
    loops: Option(TupleArray(LoopHead)),
    op_count: Int,
  )
}

type LoopHead {
  NotAHead
  LoopHead(
    jumps_back: Int,
    // for a loop that may allocate
    safepoint: Bool,
  )
}

// a jump and how many ops come after it
type PlainJump {
  PlainJump(target: Int, ops_after: Int)
}

// All of this goes through the code newest first, so places count from its end.
// Gives the labels of the general arms of array patterns too
fn place_labels(code: List(IrOp), count: Int) -> #(Labels, List(Int)) {
  let Placed(labels:, jumps:, misses:, op_count:) =
    label_places(code, 0, [], [], [])
  let places = tuple_array.filled(count, -1, labels)
  let has_loops = {
    use PlainJump(target:, ops_after:) <- list.any(jumps)
    tuple_array.element(target, places) > ops_after
  }
  case has_loops {
    False -> #(Labels(places:, loops: None, op_count:), misses)
    True -> {
      let heads =
        loop_heads(code, places, 0, 0, [], [])
        |> tuple_array.filled(count, NotAHead, _)
      let #(labels, added) = {
        use #(labels, added), #(label, ops_after) <- list.fold(
          list.reverse(labels),
          #([], 0),
        )
        let added = case tuple_array.element(label, heads) {
          LoopHead(safepoint: True, ..) -> added + 1
          _ -> added
        }
        #([#(label, ops_after + added), ..labels], added)
      }
      let labels =
        Labels(
          places: tuple_array.filled(count, -1, labels),
          loops: Some(heads),
          op_count: op_count + added,
        )
      #(labels, misses)
    }
  }
}

type Placed {
  Placed(
    // oldest first
    labels: List(#(Int, Int)),
    jumps: List(PlainJump),
    misses: List(Int),
    op_count: Int,
  )
}

fn label_places(
  code: List(IrOp),
  ops_after: Int,
  labels: List(#(Int, Int)),
  jumps: List(PlainJump),
  misses: List(Int),
) -> Placed {
  case code {
    [] -> Placed(labels:, jumps:, misses:, op_count: ops_after)
    [IrFinal(_), ..code] ->
      label_places(code, ops_after + 1, labels, jumps, misses)
    [IrLine(_), ..code] -> label_places(code, ops_after, labels, jumps, misses)
    [IrLabel(opcode.LabelId(id)), ..code] -> {
      let labels = [#(id + 1, ops_after), ..labels]
      label_places(code, ops_after, labels, jumps, misses)
    }
    [IrUnpackArray(miss:, ..), ..code] ->
      label_places(code, ops_after + 1, labels, jumps, [miss.id, ..misses])
    [op, ..code] -> {
      let jumps = case plain_jump_target(op) {
        Some(label) -> [PlainJump(target: label.id + 1, ops_after:), ..jumps]
        None -> jumps
      }
      label_places(code, ops_after + 1, labels, jumps, misses)
    }
  }
}

// the labels that a plain jump goes back to. Such a one gets a safepoint unless
// nothing between the two allocates, so this counts the ops that may
fn loop_heads(
  code: List(IrOp),
  places: TupleArray(Int),
  ops_after: Int,
  heavy_after: Int,
  heavy_places: List(#(Int, Int)),
  // each with how many heavy ops come after it
  jumps: List(#(Int, Int)),
) -> List(#(Int, LoopHead)) {
  case code {
    [] -> {
      let heavy_places = dict.from_list(heavy_places)
      let heads = {
        use heads, #(label, heavy_after) <- list.fold(jumps, dict.new())
        use head <- dict.upsert(heads, label)
        let allocates = case dict.get(heavy_places, label) {
          Ok(after_label) -> after_label > heavy_after
          Error(Nil) -> False
        }
        case head {
          Some(LoopHead(jumps_back:, safepoint:)) ->
            LoopHead(jumps_back + 1, safepoint || allocates)
          _ -> LoopHead(1, allocates)
        }
      }
      dict.to_list(heads)
    }
    [IrLine(_), ..code] ->
      loop_heads(code, places, ops_after, heavy_after, heavy_places, jumps)
    [IrLabel(opcode.LabelId(id)), ..code] -> {
      let heavy_places = [#(id + 1, heavy_after), ..heavy_places]
      loop_heads(code, places, ops_after, heavy_after, heavy_places, jumps)
    }
    [op, ..code] -> {
      let jumps = case plain_jump_target(op) {
        Some(label) ->
          case tuple_array.element(label.id + 1, places) > ops_after {
            True -> [#(label.id + 1, heavy_after), ..jumps]
            False -> jumps
          }
        None -> jumps
      }
      let heavy_after = case may_allocate(op) {
        True -> heavy_after + 1
        False -> heavy_after
      }
      loop_heads(code, places, ops_after + 1, heavy_after, heavy_places, jumps)
    }
  }
}

// the pcs of the general arm of each array pattern, from the first up to the one that
// its fast arm jumps to
fn general_arms(
  code: List(IrOp),
  misses: List(Int),
  labels: Labels,
  found: List(#(Int, Int)),
) -> List(#(Int, Int)) {
  case misses, code {
    [], _ | _, [] -> found
    _, [IrLabel(label), ..code] ->
      case list.contains(misses, label.id), skip_markers(code) {
        True, [IrJump(done), ..] -> {
          let arm = #(label_pc(labels, label), label_pc(labels, done))
          general_arms(code, misses, labels, [arm, ..found])
        }
        _, _ -> general_arms(code, misses, labels, found)
      }
    _, [_, ..code] -> general_arms(code, misses, labels, found)
  }
}

// plain control flow only, not try or generator plumbing
fn plain_jump_target(op: IrOp) -> Option(LabelId) {
  case op {
    IrJump(l)
    | IrJumpIfFalse(l)
    | IrJumpIfTrue(l)
    | IrJumpIfNullish(l)
    | IrJumpIfNotNullish(l)
    | IrJumpIfFalseOrPop(l)
    | IrJumpIfTrueOrPop(l)
    | IrJumpIfNotNullishOrPop(l)
    | IrJumpUndefinedIfNullish(l)
    | IrCmpLocalLocalJump(label: l, ..)
    | IrCmpLocalConstJump(label: l, ..)
    | IrCmpJump(label: l, ..)
    | IrCmpConstJump(label: l, ..)
    | IrIncLocalJump(label: l, ..)
    | IrIncLocalCmpConstJump(label: l, ..)
    | IrIncLocalCmpLocalJump(label: l, ..)
    | IrJumpIfLocal(label: l, ..) -> Some(l)
    _ -> None
  }
}

// false for ops that never mint a cell, and for plain calls
fn may_allocate(op: IrOp) -> Bool {
  case op {
    IrFinal(op) ->
      case op {
        opcode.PushConst(_)
        | opcode.Pop
        | opcode.Dup
        | opcode.Swap
        | opcode.Rot3
        | opcode.LiftIterator(_)
        | opcode.LowerIterator(_)
        | opcode.GetLocal(_)
        | opcode.PutLocal(_)
        | opcode.GetGrouped(..)
        | opcode.PutGrouped(..)
        | opcode.PutLocalCheckInit(_)
        | opcode.GetGlobal(_)
        | opcode.PutGlobal(_)
        | opcode.GetField(_)
        | opcode.GetFieldKeep(_)
        | opcode.PutField(_)
        | opcode.GetElem
        | opcode.GetElemKeep
        | opcode.PutElem
        | opcode.DeleteField(_)
        | opcode.DeleteElem
        | opcode.Return
        | opcode.Safepoint
        | opcode.Jump(_)
        | opcode.JumpIfFalse(_)
        | opcode.JumpIfTrue(_)
        | opcode.JumpIfNullish(_)
        | opcode.JumpIfNotNullish(_)
        | opcode.UnpackArray(..)
        | opcode.IterateView(..)
        | opcode.Spread(..)
        | opcode.SpreadStart
        | opcode.SpreadPush
        | opcode.SpreadEnd
        | opcode.SpreadArguments
        | opcode.Gosub(_)
        | opcode.Ret
        | opcode.Throw
        | opcode.ThrowConstAssign(_)
        | opcode.PushTry(..)
        | opcode.PopTry
        | opcode.GetBoxed(_)
        | opcode.GetBoxedOnce(_)
        | opcode.PutBoxed(_)
        | opcode.GetGroupedBoxed(..)
        | opcode.PutGroupedBoxed(..)
        | opcode.PutBoxedCheckInit(_)
        | opcode.BinOp(_)
        | opcode.UnaryOp(_)
        | opcode.TypeOf
        | opcode.TypeofGlobal(_)
        | opcode.IncLocal(_)
        | opcode.DecLocal(_)
        | opcode.JumpIfLocal(..)
        | opcode.IncLocalJump(..)
        | opcode.IncLocalCmpConstJump(..)
        | opcode.IncLocalCmpLocalJump(..)
        | opcode.CmpLocalLocalJump(..)
        | opcode.CmpLocalConstJump(..)
        | opcode.CmpJump(..)
        | opcode.CmpConstJump(..)
        | opcode.SwitchOn(..)
        | opcode.GetLocalField(..)
        | opcode.GetLocalFieldKeep(..)
        | opcode.PutFieldPop(_)
        | opcode.PutLocalLocalField(..)
        | opcode.PutLocalConstField(..)
        | opcode.DefineLocalConstField(..)
        | opcode.BinOpConst(..)
        | opcode.BinOpLocal(..)
        | opcode.BinOpLocalLocal(..)
        | opcode.BinOpLocalConst(..)
        | opcode.PostIncLocal(_)
        | opcode.PostDecLocal(_)
        | opcode.PutElemPop
        | opcode.GetElemLocals(..)
        | opcode.GetElemPostInc(..)
        | opcode.BinOpLocalField(..)
        | opcode.BinOpPut(..)
        | opcode.BinOpConstPut(..)
        | opcode.BinOpLocalPut(..)
        | opcode.BinOpLocalLocalPut(..)
        | // a bytecode callee reaches the return safepoint itself
          opcode.Call(_)
        | opcode.CallMethod(_)
        | opcode.GetFieldCall(_)
        | opcode.GetFieldCall1(..)
        | opcode.GetLocalFieldCall(..)
        | opcode.CallSpread(_)
        | opcode.CallMethodSpread(_)
        | opcode.IteratorNext
        | opcode.AsyncLoopNext
        | opcode.ForInNext
        | opcode.Yield
        | opcode.AsyncYield -> False
        _ -> True
      }
    IrLine(_)
    | IrLabel(_)
    | IrJump(_)
    | IrJumpIfFalse(_)
    | IrJumpIfTrue(_)
    | IrJumpIfNullish(_)
    | IrJumpIfNotNullish(_)
    | IrJumpIfFalseOrPop(_)
    | IrJumpIfTrueOrPop(_)
    | IrJumpIfNotNullishOrPop(_)
    | IrJumpUndefinedIfNullish(_)
    | IrUnpackArray(..)
    | IrIterateView(..)
    | IrSpread(..)
    | IrPushTry(_, opcode.IterCloseGuard)
    | IrAsyncLoopTake(..)
    | IrGosub(_)
    | IrGetField(_)
    | IrGetFieldKeep(_)
    | IrPutField(_)
    | IrDeleteField(_)
    | IrBinOp(_)
    | IrCmpLocalLocalJump(..)
    | IrCmpLocalConstJump(..)
    | IrCmpJump(..)
    | IrCmpConstJump(..)
    | IrSwitchOn(..)
    | IrIncLocalJump(..)
    | IrJumpIfLocal(..)
    | IrIncLocalCmpConstJump(..)
    | IrIncLocalCmpLocalJump(..) -> False
    // for the error that it catches
    IrPushTry(_, opcode.CatchOnly)
    | IrPushTry(_, opcode.Finally(_))
    | IrAsyncYieldStarResume(_)
    | IrWithGetVar(..)
    | IrWithGetVarThis(..)
    | IrWithPutVar(..)
    | IrWithDeleteVar(..)
    | IrWithMakeRef(..)
    | IrWithGetRefValue(..)
    | IrWithPutRefValue(..)
    | IrDefineField(_)
    | IrDefineMethod(_)
    | IrDefineAccessor(..) -> True
  }
}

/// the labels an op goes to
pub fn label_refs(op: IrOp) -> List(LabelId) {
  case op {
    IrJump(l)
    | IrJumpIfFalse(l)
    | IrJumpIfTrue(l)
    | IrJumpIfNullish(l)
    | IrJumpIfNotNullish(l)
    | IrJumpIfFalseOrPop(l)
    | IrJumpIfTrueOrPop(l)
    | IrJumpIfNotNullishOrPop(l)
    | IrJumpUndefinedIfNullish(l)
    | IrUnpackArray(_, l)
    | IrIterateView(_, l)
    | IrSpread(done: l, ..)
    | IrGosub(l)
    | IrAsyncYieldStarResume(l)
    | IrWithGetVar(_, l)
    | IrWithGetVarThis(_, l)
    | IrWithPutVar(_, l)
    | IrWithDeleteVar(_, l)
    | IrWithMakeRef(_, l)
    | IrWithGetRefValue(_, l)
    | IrWithPutRefValue(_, l)
    | IrCmpLocalLocalJump(label: l, ..)
    | IrCmpLocalConstJump(label: l, ..)
    | IrCmpJump(label: l, ..)
    | IrCmpConstJump(label: l, ..)
    | IrIncLocalJump(label: l, ..)
    | IrIncLocalCmpConstJump(label: l, ..)
    | IrIncLocalCmpLocalJump(label: l, ..)
    | IrJumpIfLocal(label: l, ..)
    | IrPushTry(l, opcode.CatchOnly)
    | IrPushTry(l, opcode.IterCloseGuard) -> [l]
    IrPushTry(l, opcode.Finally(fin)) -> [l, fin]
    IrAsyncLoopTake(done:, catch_label:, close:) -> [done, catch_label, close]
    IrSwitchOn(cases:, otherwise:) -> [otherwise, ..dict.values(cases)]
    IrFinal(_)
    | IrLabel(_)
    | IrLine(_)
    | IrGetField(_)
    | IrGetFieldKeep(_)
    | IrPutField(_)
    | IrDeleteField(_)
    | IrDefineField(_)
    | IrDefineMethod(_)
    | IrDefineAccessor(..)
    | IrBinOp(_) -> []
  }
}

fn label_pc(labels: Labels, label: LabelId) -> Pc {
  case tuple_array.element(label.id + 1, labels.places) {
    -1 -> panic as "unbound label"
    ops_after -> labels.op_count - ops_after + 1
  }
}

fn assemble_try_kind(
  labels: Labels,
  kind: opcode.TryKind(LabelId),
) -> opcode.TryKind(Pc) {
  case kind {
    opcode.Finally(fin_label:) -> opcode.Finally(label_pc(labels, fin_label))
    opcode.CatchOnly -> opcode.CatchOnly
    opcode.IterCloseGuard -> opcode.IterCloseGuard
  }
}

// appends a sentinel return so fetch stays unchecked
fn assemble_ops(
  code: List(IrOp),
  slots: Slots,
  labels: Labels,
  cold: List(#(Pc, Pc)),
) -> Assembled {
  let pass = Pass(slots:, labels:, write_cost: registers.write_cost(slots.size))
  let ops = [opcode.Return]
  ops_in_order(code, pass, cold, labels.op_count, 0, ops, [], 1, [])
}

// what stays the same while the ops are put in order
type Pass {
  Pass(slots: Slots, labels: Labels, write_cost: Int)
}

// The line of an op is in the first marker before it, which comes after it
// here, so `waiting` counts the ops whose line is still to come. `depth` is how
// many loops are around the code that comes next, and `cold` the arms in it that
// hardly ever run, the one that ends last first
fn ops_in_order(
  code: List(IrOp),
  pass: Pass,
  cold: List(#(Pc, Pc)),
  pc: Pc,
  depth: Int,
  ops: List(Op),
  lines: List(Int),
  waiting: Int,
  uses: List(registers.Use),
) -> Assembled {
  case code {
    [] -> {
      let lines = line_table.from_list(prepend_times(lines, 0, waiting))
      Assembled(ops:, lines:, uses:)
    }
    [IrFinal(op), ..code] -> {
      let op = opcode.to_positions(op, pass.slots.nested, pass.slots.position)
      let uses = add_uses(op, pc, depth, pass, cold, uses)
      let ops = [op, ..ops]
      ops_in_order(
        code,
        pass,
        cold,
        pc - 1,
        depth,
        ops,
        lines,
        waiting + 1,
        uses,
      )
    }
    [IrLine(l), ..code] -> {
      let lines = prepend_times(lines, l, waiting)
      ops_in_order(code, pass, cold, pc, depth, ops, lines, 0, uses)
    }
    [IrLabel(opcode.LabelId(id)), ..code] -> {
      let cold = arms_before(cold, pc + 1)
      case loop_head(pass.labels, id) {
        NotAHead ->
          ops_in_order(code, pass, cold, pc, depth, ops, lines, waiting, uses)
        LoopHead(jumps_back:, safepoint: False) -> {
          let depth = depth - jumps_back
          ops_in_order(code, pass, cold, pc, depth, ops, lines, waiting, uses)
        }
        LoopHead(jumps_back:, safepoint: True) -> {
          let depth = depth - jumps_back
          let ops = [opcode.Safepoint, ..ops]
          let waiting = waiting + 1
          ops_in_order(
            code,
            pass,
            cold,
            pc - 1,
            depth,
            ops,
            lines,
            waiting,
            uses,
          )
        }
      }
    }
    [op, ..code] -> {
      let depth = case plain_jump_target(op) {
        Some(label) ->
          case label_pc(pass.labels, label) <= pc {
            True -> depth + 1
            False -> depth
          }
        None -> depth
      }
      let op =
        assemble_op(op, pass.labels, pc)
        |> opcode.to_positions(pass.slots.nested, pass.slots.position)
      let uses = add_uses(op, pc, depth, pass, cold, uses)
      let ops = [op, ..ops]
      ops_in_order(
        code,
        pass,
        cold,
        pc - 1,
        depth,
        ops,
        lines,
        waiting + 1,
        uses,
      )
    }
  }
}

fn loop_head(labels: Labels, id: Int) -> LoopHead {
  case labels.loops {
    None -> NotAHead
    Some(heads) -> tuple_array.element(id + 1, heads)
  }
}

fn add_uses(
  op: Op,
  pc: Pc,
  depth: Int,
  pass: Pass,
  cold: List(#(Pc, Pc)),
  uses: List(registers.Use),
) -> List(registers.Use) {
  case cold {
    [#(from, to), ..] if pc < to && pc >= from ->
      registers.add_cold_uses(op, depth, pass.write_cost, uses)
    _ -> registers.add_uses(op, depth, pass.write_cost, uses)
  }
}

// the arms that code before `pc` can still be in
fn arms_before(cold: List(#(Pc, Pc)), pc: Pc) -> List(#(Pc, Pc)) {
  case cold {
    [#(from, _), ..cold] if pc <= from -> arms_before(cold, pc)
    _ -> cold
  }
}

fn prepend_times(list: List(Int), value: Int, times: Int) -> List(Int) {
  case times {
    0 -> list
    _ -> prepend_times([value, ..list], value, times - 1)
  }
}

fn assemble_op(op: IrOp, labels: Labels, pc: Pc) -> Op {
  // where a test goes when it holds and when it does not
  let branch = fn(label, when, build) {
    case when {
      True -> build(label_pc(labels, label), pc + 1)
      False -> build(pc + 1, label_pc(labels, label))
    }
  }
  case op {
    IrFinal(op) -> op

    IrJump(l) -> opcode.Jump(label_pc(labels, l))
    IrJumpIfFalse(l) -> opcode.JumpIfFalse(label_pc(labels, l))
    IrJumpIfTrue(l) -> opcode.JumpIfTrue(label_pc(labels, l))
    IrJumpIfNullish(l) -> opcode.JumpIfNullish(label_pc(labels, l))
    IrJumpIfNotNullish(l) -> opcode.JumpIfNotNullish(label_pc(labels, l))
    IrJumpIfFalseOrPop(l) -> opcode.JumpIfFalseOrPop(label_pc(labels, l))
    IrJumpIfTrueOrPop(l) -> opcode.JumpIfTrueOrPop(label_pc(labels, l))
    IrJumpIfNotNullishOrPop(l) ->
      opcode.JumpIfNotNullishOrPop(label_pc(labels, l))
    IrJumpUndefinedIfNullish(l) ->
      opcode.JumpUndefinedIfNullish(label_pc(labels, l))
    IrIterateView(view, l) -> opcode.IterateView(view, label_pc(labels, l))
    IrUnpackArray(count, l) -> opcode.UnpackArray(count, label_pc(labels, l))
    IrSpread(done:, shares:) -> opcode.Spread(label_pc(labels, done), shares:)
    IrAsyncLoopTake(done:, catch_label:, close:) ->
      opcode.AsyncLoopTake(
        done: label_pc(labels, done),
        catch_target: label_pc(labels, catch_label),
        close: label_pc(labels, close),
      )
    IrPushTry(l, kind) ->
      opcode.PushTry(label_pc(labels, l), assemble_try_kind(labels, kind))
    IrGosub(l) -> opcode.Gosub(label_pc(labels, l))
    IrAsyncYieldStarResume(l) ->
      opcode.AsyncYieldStarResume(label_pc(labels, l))

    IrWithGetVar(name, l) -> opcode.WithGetVar(name, label_pc(labels, l))
    IrWithGetVarThis(name, l) ->
      opcode.WithGetVarThis(name, label_pc(labels, l))
    IrWithPutVar(name, l) -> opcode.WithPutVar(name, label_pc(labels, l))
    IrWithDeleteVar(name, l) -> opcode.WithDeleteVar(name, label_pc(labels, l))
    IrWithMakeRef(name, l) -> opcode.WithMakeRef(name, label_pc(labels, l))
    IrWithGetRefValue(name, l) ->
      opcode.WithGetRefValue(name, label_pc(labels, l))
    IrWithPutRefValue(name, l) ->
      opcode.WithPutRefValue(name, label_pc(labels, l))

    IrGetField(name) -> opcode.GetField(key.canonical(name))
    IrGetFieldKeep(name) -> opcode.GetFieldKeep(key.canonical(name))
    IrPutField(name) -> opcode.PutField(key.canonical(name))
    IrDeleteField(name) -> opcode.DeleteField(key.canonical(name))
    IrDefineField(name) -> opcode.DefineField(key.canonical(name))
    IrDefineMethod(name) -> opcode.DefineMethod(key.canonical(name))
    IrDefineAccessor(name, kind, enumerable) ->
      opcode.DefineAccessor(key.canonical(name), kind, enumerable)

    IrBinOp(kind) -> opcode.BinOp(kind)

    IrCmpLocalLocalJump(a, b, kind, l, when) -> {
      use then, otherwise <- branch(l, when)
      opcode.CmpLocalLocalJump(a, b, kind, then, otherwise)
    }
    IrCmpLocalConstJump(a, c, kind, l, when) -> {
      use then, otherwise <- branch(l, when)
      opcode.CmpLocalConstJump(a, c, kind, then, otherwise)
    }
    IrIncLocalJump(i, l) -> opcode.IncLocalJump(i, label_pc(labels, l))
    IrJumpIfLocal(i, l, when) -> {
      use then, otherwise <- branch(l, when)
      opcode.JumpIfLocal(i, then, otherwise)
    }
    IrIncLocalCmpConstJump(i, by, c, kind, l, when) -> {
      use then, otherwise <- branch(l, when)
      opcode.IncLocalCmpConstJump(i, by, c, kind, then, otherwise)
    }
    IrIncLocalCmpLocalJump(i, by, b, kind, l, when) -> {
      use then, otherwise <- branch(l, when)
      opcode.IncLocalCmpLocalJump(i, by, b, kind, then, otherwise)
    }
    IrCmpJump(kind, l, when) -> {
      use then, otherwise <- branch(l, when)
      opcode.CmpJump(kind, then, otherwise)
    }
    IrCmpConstJump(c, kind, l, when) -> {
      use then, otherwise <- branch(l, when)
      opcode.CmpConstJump(c, kind, then, otherwise)
    }
    IrSwitchOn(cases:, otherwise:) ->
      opcode.SwitchOn(
        cases: dict.map_values(cases, fn(_, l) { label_pc(labels, l) }),
        otherwise: label_pc(labels, otherwise),
      )
    IrLabel(_) | IrLine(_) -> panic as "marker occupies no pc"
  }
}
