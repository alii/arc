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
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set.{type Set}

pub type Assembled {
  Assembled(ops: List(Op), lines: LineTable)
}

/// turns a function's code, which comes newest first, into the ops it runs
pub fn assemble(code: List(IrOp)) -> Assembled {
  case with_suffixes(code, [], []) {
    #(code, []) ->
      peephole.run(code) |> assemble_ops(Labels(dict.new(), set.new(), 0))
    #(code, suffixes) -> {
      let #(code, live) = thread_jumps(code, dict.from_list(suffixes), [], [])
      let code =
        drop_dead_labels(code, dict.from_list(live), []) |> peephole.run
      assemble_ops(code, place_labels(code))
    }
  }
}

// the code in order, and for each label what follows it
fn with_suffixes(
  code: List(IrOp),
  after: List(IrOp),
  suffixes: List(#(Int, List(IrOp))),
) -> #(List(IrOp), List(#(Int, List(IrOp)))) {
  case code {
    [] -> #(after, suffixes)
    [IrLabel(opcode.LabelId(id)) as label, ..code] ->
      with_suffixes(code, [label, ..after], [
        #(id, skip_markers(after)),
        ..suffixes
      ])
    [op, ..code] -> with_suffixes(code, [op, ..after], suffixes)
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
  suffixes: Dict(Int, List(IrOp)),
  live: List(#(Int, Nil)),
  acc: List(IrOp),
) -> #(List(IrOp), List(#(Int, Nil))) {
  case code {
    [] -> #(acc, live)
    [IrJump(l), ..rest] -> {
      let target = follow(suffixes, l, 0)
      case dict.get(suffixes, target.id) {
        Ok([IrFinal(opcode.Return) as ret, ..]) ->
          thread_jumps(rest, suffixes, live, [ret, ..acc])
        Ok([
          IrFinal(opcode.PushConst(_)) as c,
          IrFinal(opcode.Return) as ret,
          ..
        ]) -> thread_jumps(rest, suffixes, live, [ret, c, ..acc])
        _ ->
          thread_jumps(rest, suffixes, [#(target.id, Nil), ..live], [
            IrJump(target),
            ..acc
          ])
      }
    }
    [IrFinal(_) as op, ..rest] | [IrLine(_) as op, ..rest] ->
      thread_jumps(rest, suffixes, live, [op, ..acc])
    [op, ..rest] -> {
      let live = {
        use live, label <- list.fold(label_refs(op), live)
        [#(label.id, Nil), ..live]
      }
      thread_jumps(rest, suffixes, live, [op, ..acc])
    }
  }
}

fn follow(
  suffixes: Dict(Int, List(IrOp)),
  label: LabelId,
  hops: Int,
) -> LabelId {
  case dict.get(suffixes, label.id) {
    Ok([IrJump(next), ..]) if hops < 8 -> follow(suffixes, next, hops + 1)
    _ -> label
  }
}

// takes the code newest first and gives it in order
fn drop_dead_labels(
  code: List(IrOp),
  live: Dict(Int, Nil),
  after: List(IrOp),
) -> List(IrOp) {
  case code {
    [] -> after
    [IrLabel(l) as op, ..code] ->
      case dict.has_key(live, l.id) {
        True -> drop_dead_labels(code, live, [op, ..after])
        False -> drop_dead_labels(code, live, after)
      }
    [op, ..code] -> drop_dead_labels(code, live, [op, ..after])
  }
}

type Labels {
  Labels(
    places: Dict(Int, LabelPlace),
    // loop heads that get a safepoint
    safepoints: Set(Int),
    op_count: Int,
  )
}

// how many ops come after a point of the code, and how many of those may
// allocate
type LabelPlace {
  LabelPlace(ops_after: Int, heavy_after: Int)
}

type PlainJump {
  PlainJump(target: Int, from: LabelPlace)
}

// all of this goes through the code newest first, so places count from its end
fn place_labels(code: List(IrOp)) -> Labels {
  let #(places, jumps, end) =
    label_places(code, set.new(), LabelPlace(0, 0), [], [])
  // a backward jump's target gets a safepoint unless nothing between allocates
  let safepoints = {
    use safepoints, PlainJump(target:, from:) <- list.fold(jumps, set.new())
    case dict.get(places, target) {
      Ok(LabelPlace(ops_after:, heavy_after:))
        if ops_after > from.ops_after && heavy_after > from.heavy_after
      -> set.insert(safepoints, target)
      _ -> safepoints
    }
  }
  case set.is_empty(safepoints) {
    True -> Labels(places:, safepoints:, op_count: end.ops_after)
    False -> {
      let #(places, _, end) =
        label_places(code, safepoints, LabelPlace(0, 0), [], [])
      Labels(places:, safepoints:, op_count: end.ops_after)
    }
  }
}

fn label_places(
  code: List(IrOp),
  safepoints: Set(Int),
  at: LabelPlace,
  places: List(#(Int, LabelPlace)),
  jumps: List(PlainJump),
) -> #(Dict(Int, LabelPlace), List(PlainJump), LabelPlace) {
  case code {
    [] -> #(dict.from_list(places), jumps, at)
    [IrLine(_), ..code] -> label_places(code, safepoints, at, places, jumps)
    [IrLabel(opcode.LabelId(id)), ..code] -> {
      let at = case set.contains(safepoints, id) {
        True -> LabelPlace(..at, ops_after: at.ops_after + 1)
        False -> at
      }
      label_places(code, safepoints, at, [#(id, at), ..places], jumps)
    }
    [op, ..code] -> {
      let LabelPlace(ops_after:, heavy_after:) = at
      let before = case may_allocate(op) {
        True -> LabelPlace(ops_after + 1, heavy_after + 1)
        False -> LabelPlace(ops_after + 1, heavy_after)
      }
      let jumps = case plain_jump_target(op) {
        Some(label) -> [PlainJump(target: label.id, from: at), ..jumps]
        None -> jumps
      }
      label_places(code, safepoints, before, places, jumps)
    }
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
  let assert Ok(place) = dict.get(labels.places, label.id) as "unbound label"
  labels.op_count - place.ops_after + 1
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
fn assemble_ops(code: List(IrOp), labels: Labels) -> Assembled {
  let #(ops, lines) =
    ops_in_order(code, labels, labels.op_count, [opcode.Return], [], 1)
  Assembled(ops:, lines: line_table.from_list(lines))
}

// the line of an op is in the first marker before it, which comes after it
// here, so `waiting` counts the ops whose line is still to come
fn ops_in_order(
  code: List(IrOp),
  labels: Labels,
  pc: Pc,
  ops: List(Op),
  lines: List(Int),
  waiting: Int,
) -> #(List(Op), List(Int)) {
  case code {
    [] -> #(ops, prepend_times(lines, 0, waiting))
    [IrLine(l), ..code] ->
      ops_in_order(code, labels, pc, ops, prepend_times(lines, l, waiting), 0)
    [IrLabel(opcode.LabelId(id)), ..code] ->
      case set.contains(labels.safepoints, id) {
        True -> {
          let ops = [opcode.Safepoint, ..ops]
          ops_in_order(code, labels, pc - 1, ops, lines, waiting + 1)
        }
        False -> ops_in_order(code, labels, pc, ops, lines, waiting)
      }
    [op, ..code] -> {
      let ops = [assemble_op(op, labels, pc), ..ops]
      ops_in_order(code, labels, pc - 1, ops, lines, waiting + 1)
    }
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
