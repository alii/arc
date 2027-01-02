import arc/bytecode/binop
import arc/bytecode/key
import arc/bytecode/opcode.{
  type IrOp, type LabelId, IrBinOp, IrCmpConstJump, IrCmpJump,
  IrCmpLocalConstJump, IrCmpLocalLocalJump, IrFinal, IrGetField, IrGetFieldKeep,
  IrIncLocalCmpConstJump, IrIncLocalCmpLocalJump, IrIncLocalJump, IrJump,
  IrJumpIfFalse, IrJumpIfLocal, IrJumpIfNotNullish, IrJumpIfNullish,
  IrJumpIfTrue, IrJumpUndefinedIfNullish, IrLabel, IrLine, IrPushTry, IrPutField,
}
import arc/rt/types
import gleam/list
import gleam/option.{type Option, None, Some}

// runs before labels become pcs so fusion can't break jumps
pub fn run(code: List(IrOp)) -> List(IrOp) {
  peephole(tidy(code, []), [])
}

// a let or const slot need not be marked uninitialised when its first value
// is stored before anything could read it or jump
fn tidy(code: List(IrOp), acc: List(IrOp)) -> List(IrOp) {
  case code {
    [] -> list.reverse(acc)
    [IrLine(_) as mark, ..rest] -> settle_mark(mark, rest, acc)
    [
      IrFinal(opcode.PushConst(c)) as push,
      IrFinal(opcode.PutLocal(slot)),
      ..rest
    ] ->
      case c == types.mk_tdz() && stored_before_use(rest, slot) {
        True -> tidy(rest, acc)
        False -> tidy(rest, [IrFinal(opcode.PutLocal(slot)), push, ..acc])
      }
    [op, ..rest] -> tidy(rest, [op, ..acc])
  }
}

// a mark between two ops keeps them from being fused, so it goes after the ones
// that what it is for may be fused with. None of those needs a place itself, or
// it has the same
fn settle_mark(mark: IrOp, code: List(IrOp), acc: List(IrOp)) -> List(IrOp) {
  case code, acc {
    // nothing came between the two
    [IrLine(_), ..rest], _ -> settle_mark(mark, rest, acc)
    [IrFinal(opcode.Dup) as op, ..rest], _
    | [IrFinal(opcode.Pop) as op, ..rest], _
    | [IrFinal(opcode.PutLocal(_)) as op, ..rest], _
    | [IrFinal(opcode.PutBoxed(_)) as op, ..rest], _
    | [IrJumpIfFalse(_) as op, ..rest], _
    | [IrJumpIfTrue(_) as op, ..rest], _
    | [IrJump(_) as op, ..rest], _
    | [IrBinOp(_) as op, ..rest],
      [IrGetField(_), IrFinal(opcode.GetLocal(_)), ..]
    | [IrFinal(opcode.GetElem) as op, ..rest], [IrFinal(opcode.PutLocal(_)), ..]
    -> settle_mark(mark, rest, [op, ..acc])
    [IrFinal(opcode.GetLocal(_)) as op, IrFinal(opcode.Return) as ret, ..rest],
      [IrFinal(opcode.Pop), ..]
    | [
        IrFinal(opcode.PushConst(_)) as op,
        IrFinal(opcode.Return) as ret,
        ..rest
      ],
      [IrFinal(opcode.Pop), ..]
    -> settle_mark(mark, rest, [ret, op, ..acc])
    [IrFinal(opcode.CallMethod(0)), ..], [IrGetFieldKeep(_), ..]
    | [IrFinal(opcode.GetLocal(_)), IrFinal(opcode.CallMethod(1)), ..],
      [IrGetFieldKeep(_), ..]
    -> tidy(code, acc)
    _, _ ->
      case needs_place(acc) {
        True -> tidy(code, [mark, ..acc])
        False -> tidy(code, acc)
      }
  }
}

// whether any op since the last mark can throw or call
fn needs_place(acc: List(IrOp)) -> Bool {
  case acc {
    [] | [IrLine(_), ..] -> False
    [IrLabel(_), ..rest]
    | [IrJump(_), ..rest]
    | [IrJumpIfFalse(_), ..rest]
    | [IrJumpIfTrue(_), ..rest]
    | [IrJumpIfNullish(_), ..rest]
    | [IrJumpIfNotNullish(_), ..rest]
    | [IrJumpUndefinedIfNullish(_), ..rest]
    | [IrPushTry(..), ..rest]
    | [IrFinal(opcode.PopTry), ..rest]
    | [IrFinal(opcode.PushConst(_)), ..rest]
    | [IrFinal(opcode.Pop), ..rest]
    | [IrFinal(opcode.Dup), ..rest]
    | [IrFinal(opcode.Swap), ..rest]
    | [IrFinal(opcode.Rot3), ..rest]
    | [IrFinal(opcode.PutLocal(_)), ..rest]
    | [IrFinal(opcode.PutBoxed(_)), ..rest]
    | [IrFinal(opcode.BoxLocal(_)), ..rest]
    | [IrFinal(opcode.Return), ..rest]
    | [IrFinal(opcode.MakeClosure(_)), ..rest]
    | [IrFinal(opcode.MakeLazyClosure(..)), ..rest]
    | [IrFinal(opcode.NewObject), ..rest]
    | [IrFinal(opcode.NewObjectWith(..)), ..rest]
    | [IrFinal(opcode.NewObjectShaped(..)), ..rest]
    | [IrFinal(opcode.ArrayFrom(_)), ..rest] -> needs_place(rest)
    _ -> True
  }
}

// looks only past ops that run straight on and leave the slot alone
fn stored_before_use(code: List(IrOp), slot: Int) -> Bool {
  case code {
    [IrFinal(opcode.PutLocal(i)), ..rest] ->
      i == slot || stored_before_use(rest, slot)
    [IrFinal(opcode.GetLocal(i)), ..rest]
    | [IrFinal(opcode.GetBoxed(i)), ..rest]
    | [IrFinal(opcode.PutBoxed(i)), ..rest]
    | [IrFinal(opcode.BoxLocal(i)), ..rest] ->
      i != slot && stored_before_use(rest, slot)
    [IrLine(_), ..rest]
    | [IrBinOp(_), ..rest]
    | [IrGetField(_), ..rest]
    | [IrGetFieldKeep(_), ..rest]
    | [IrPutField(_), ..rest]
    | [opcode.IrDefineField(_), ..rest]
    | [IrFinal(opcode.PushConst(_)), ..rest]
    | [IrFinal(opcode.GetEnv(_)), ..rest]
    | [IrFinal(opcode.Pop), ..rest]
    | [IrFinal(opcode.Dup), ..rest]
    | [IrFinal(opcode.Swap), ..rest]
    | [IrFinal(opcode.Rot3), ..rest]
    | [IrFinal(opcode.UnaryOp(_)), ..rest]
    | [IrFinal(opcode.TypeOf), ..rest]
    | [IrFinal(opcode.GetGlobal(_)), ..rest]
    | [IrFinal(opcode.GetElem), ..rest]
    | [IrFinal(opcode.GetElemKeep), ..rest]
    | [IrFinal(opcode.PutElem), ..rest]
    | [IrFinal(opcode.GetPrivateFieldDyn), ..rest]
    | [IrFinal(opcode.GetPrivateFieldDynKeep), ..rest]
    | [IrFinal(opcode.NewObject), ..rest]
    | [IrFinal(opcode.NewObjectWith(..)), ..rest]
    | [IrFinal(opcode.NewObjectShaped(..)), ..rest]
    | [IrFinal(opcode.ArrayFrom(_)), ..rest]
    | [IrFinal(opcode.ToObject), ..rest]
    | [IrFinal(opcode.ToStringVal), ..rest]
    | [IrFinal(opcode.NewRegExp(..)), ..rest]
    | [IrFinal(opcode.Call(_)), ..rest]
    | [IrFinal(opcode.CallMethod(_)), ..rest]
    | [IrFinal(opcode.CallNew(_)), ..rest]
    | [IrFinal(opcode.MakeClosure(_)), ..rest]
    | [IrFinal(opcode.MakeLazyClosure(..)), ..rest]
    | [IrFinal(opcode.Await), ..rest] -> stored_before_use(rest, slot)
    _ -> False
  }
}

fn peephole(code: List(IrOp), acc: List(IrOp)) -> List(IrOp) {
  case code {
    [] -> list.reverse(acc)

    // postfix update statement on a plain local
    [
      IrFinal(opcode.GetLocal(i)),
      IrFinal(opcode.UnaryOp(opcode.ToNumeric)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.UnaryOp(opcode.Increment)),
      IrFinal(opcode.PutLocal(j)),
      IrFinal(opcode.Pop),
      ..rest
    ]
      if i == j
    -> peephole(rest, [IrFinal(opcode.IncLocal(i)), ..acc])
    [
      IrFinal(opcode.GetLocal(i)),
      IrFinal(opcode.UnaryOp(opcode.ToNumeric)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.UnaryOp(opcode.Decrement)),
      IrFinal(opcode.PutLocal(j)),
      IrFinal(opcode.Pop),
      ..rest
    ]
      if i == j
    -> peephole(rest, [IrFinal(opcode.DecLocal(i)), ..acc])

    // prefix update on a plain local
    [
      IrFinal(opcode.GetLocal(i)) as get,
      IrFinal(opcode.UnaryOp(opcode.Increment)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.PutLocal(j)),
      ..rest
    ]
      if i == j
    -> prefix_update(get, opcode.IncLocal(i), rest, acc)
    [
      IrFinal(opcode.GetLocal(i)) as get,
      IrFinal(opcode.UnaryOp(opcode.Decrement)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.PutLocal(j)),
      ..rest
    ]
      if i == j
    -> prefix_update(get, opcode.DecLocal(i), rest, acc)

    // postfix update on a boxed local, drop dead dup/pop
    [
      IrFinal(opcode.GetBoxed(i)),
      IrFinal(opcode.UnaryOp(opcode.ToNumeric)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.UnaryOp(step)),
      IrFinal(opcode.PutBoxed(j)),
      IrFinal(opcode.Pop),
      ..rest
    ]
      if i == j
    ->
      peephole(rest, [
        IrFinal(opcode.PutBoxed(j)),
        IrFinal(opcode.UnaryOp(step)),
        IrFinal(opcode.GetBoxed(i)),
        ..acc
      ])

    // dead dup under a discarded store
    [
      IrFinal(opcode.Dup),
      IrFinal(opcode.PutLocal(i)),
      IrFinal(opcode.Pop),
      ..rest
    ] -> peephole(rest, put_local(acc, i))
    [
      IrFinal(opcode.Dup),
      IrFinal(opcode.PutBoxed(i)),
      IrFinal(opcode.Pop),
      ..rest
    ] -> peephole(rest, [IrFinal(opcode.PutBoxed(i)), ..acc])

    // seed immediately overwritten
    [
      IrFinal(opcode.PushConst(_)),
      IrFinal(opcode.PutLocal(i)),
      IrFinal(opcode.PutLocal(j)),
      ..rest
    ]
      if i == j
    -> peephole(rest, put_local(acc, i))

    // compare and branch
    [
      IrFinal(opcode.GetLocal(a)),
      IrFinal(opcode.GetLocal(b)),
      IrBinOp(kind),
      ..rest
    ] ->
      case fusable_cmp(kind), rest {
        Some(pure), [IrJumpIfFalse(l) as j, ..rest]
        | Some(pure), [IrJumpIfTrue(l) as j, ..rest]
        -> {
          let when = j == IrJumpIfTrue(l)
          case stepped_local(acc, a) {
            Some(#(by, acc)) if a != b ->
              peephole(rest, [
                IrIncLocalCmpLocalJump(a, by, b, pure, l, when),
                ..acc
              ])
            _ ->
              peephole(rest, [IrCmpLocalLocalJump(a, b, pure, l, when), ..acc])
          }
        }
        _, _ ->
          peephole(rest, [IrFinal(opcode.BinOpLocalLocal(kind, a, b)), ..acc])
      }
    [
      IrFinal(opcode.GetLocal(a)),
      IrFinal(opcode.PushConst(c)),
      IrBinOp(kind),
      ..rest
    ] ->
      case fusable_cmp(kind), rest {
        Some(pure), [IrJumpIfFalse(l) as j, ..rest]
        | Some(pure), [IrJumpIfTrue(l) as j, ..rest]
        -> {
          let when = j == IrJumpIfTrue(l)
          case stepped_local(acc, a) {
            Some(#(by, acc)) ->
              peephole(rest, [
                IrIncLocalCmpConstJump(a, by, c, pure, l, when),
                ..acc
              ])
            None ->
              peephole(rest, [IrCmpLocalConstJump(a, c, pure, l, when), ..acc])
          }
        }
        _, _ ->
          peephole(rest, [IrFinal(opcode.BinOpLocalConst(kind, a, c)), ..acc])
      }

    // postfix update in value position
    [
      IrFinal(opcode.GetLocal(i)),
      IrFinal(opcode.UnaryOp(opcode.ToNumeric)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.UnaryOp(opcode.Increment)),
      IrFinal(opcode.PutLocal(j)),
      ..rest
    ]
      if i == j
    ->
      case acc, rest {
        [IrFinal(opcode.GetLocal(obj)), ..acc],
          [IrFinal(opcode.GetElem), ..rest]
          if obj != i
        -> peephole(rest, [IrFinal(opcode.GetElemPostInc(obj, i)), ..acc])
        _, _ -> peephole(rest, [IrFinal(opcode.PostIncLocal(i)), ..acc])
      }
    [
      IrFinal(opcode.GetLocal(i)),
      IrFinal(opcode.UnaryOp(opcode.ToNumeric)),
      IrFinal(opcode.Dup),
      IrFinal(opcode.UnaryOp(opcode.Decrement)),
      IrFinal(opcode.PutLocal(j)),
      ..rest
    ]
      if i == j
    -> peephole(rest, [IrFinal(opcode.PostDecLocal(i)), ..acc])

    [IrFinal(opcode.GetLocal(i)), IrJumpIfFalse(l), ..rest] ->
      peephole(rest, [IrJumpIfLocal(i, l, when: False), ..acc])
    [IrFinal(opcode.GetLocal(i)), IrJumpIfTrue(l), ..rest] ->
      peephole(rest, [IrJumpIfLocal(i, l, when: True), ..acc])

    // binops with folded operand loads
    [IrFinal(opcode.GetLocal(i)), IrBinOp(kind), ..rest] ->
      peephole([IrFinal(opcode.BinOpLocal(kind, i)), ..rest], acc)
    [IrFinal(opcode.PushConst(c)), IrBinOp(kind), ..rest] ->
      peephole([IrFinal(opcode.BinOpConst(kind, c)), ..rest], acc)
    [IrFinal(opcode.PutLocal(i)), ..rest] -> peephole(rest, put_local(acc, i))
    [IrJump(l), ..rest] ->
      case lands_here(rest, l), acc {
        True, _ -> peephole(rest, acc)
        False, [IrFinal(opcode.IncLocal(i)), ..acc] ->
          peephole(rest, [IrIncLocalJump(i, l), ..acc])
        False, _ -> peephole(rest, [IrJump(l), ..acc])
      }
    [
      IrFinal(opcode.Pop),
      IrFinal(opcode.PushConst(_)) as value,
      IrFinal(opcode.Return) as ret,
      ..rest
    ]
    | [
        IrFinal(opcode.Pop),
        IrFinal(opcode.GetLocal(_)) as value,
        IrFinal(opcode.Return) as ret,
        ..rest
      ] -> peephole([value, ret, ..rest], acc)
    [IrBinOp(kind) as op, IrJumpIfFalse(l) as jump, ..rest]
    | [IrBinOp(kind) as op, IrJumpIfTrue(l) as jump, ..rest] ->
      case fusable_cmp(kind) {
        Some(pure) ->
          peephole(rest, [
            IrCmpJump(pure, l, when: jump == IrJumpIfTrue(l)),
            ..acc
          ])
        None -> peephole(rest, [jump, op, ..acc])
      }
    [
      IrFinal(opcode.BinOpConst(kind, c)) as op,
      IrJumpIfFalse(l) as jump,
      ..rest
    ]
    | [
        IrFinal(opcode.BinOpConst(kind, c)) as op,
        IrJumpIfTrue(l) as jump,
        ..rest
      ] ->
      case fusable_cmp(kind) {
        Some(pure) ->
          peephole(rest, [
            IrCmpConstJump(c, pure, l, when: jump == IrJumpIfTrue(l)),
            ..acc
          ])
        None -> peephole(rest, [jump, op, ..acc])
      }
    [
      IrFinal(opcode.GetLocal(obj)),
      IrFinal(opcode.GetLocal(k)),
      IrFinal(opcode.GetElem),
      ..rest
    ] -> peephole(rest, [IrFinal(opcode.GetElemLocals(obj, k)), ..acc])
    [IrFinal(opcode.PutElem), IrFinal(opcode.Pop), ..rest] ->
      peephole(rest, [IrFinal(opcode.PutElemPop), ..acc])
    [IrFinal(opcode.GetLocal(i)), IrGetField(name), IrBinOp(kind), ..rest] ->
      peephole(rest, [
        IrFinal(opcode.BinOpLocalField(kind, i, key.canonical(name))),
        ..acc
      ])

    // field access superinstructions
    [
      IrGetFieldKeep(name),
      IrFinal(opcode.GetLocal(a)),
      IrFinal(opcode.CallMethod(1)),
      ..rest
    ] ->
      case key.canonical(name) {
        key.Named(..) as k ->
          peephole(rest, [IrFinal(opcode.GetFieldCall1(k, a)), ..acc])
        k ->
          peephole(rest, [
            IrFinal(opcode.CallMethod(1)),
            IrFinal(opcode.GetLocal(a)),
            IrFinal(opcode.GetFieldKeep(k)),
            ..acc
          ])
      }
    [
      IrFinal(opcode.GetLocal(_)) as recv,
      IrGetFieldKeep(_) as get,
      IrFinal(opcode.GetLocal(_)) as arg,
      IrFinal(opcode.CallMethod(1)) as call,
      ..rest
    ] -> peephole([get, arg, call, ..rest], [recv, ..acc])
    [
      IrFinal(opcode.GetLocal(i)),
      IrGetFieldKeep(name),
      IrFinal(opcode.CallMethod(0)),
      ..rest
    ] ->
      case key.canonical(name) {
        key.Named(..) as k ->
          peephole(rest, [IrFinal(opcode.GetLocalFieldCall(i, k)), ..acc])
        k ->
          peephole(rest, [
            IrFinal(opcode.CallMethod(0)),
            IrFinal(opcode.GetLocalFieldKeep(i, k)),
            ..acc
          ])
      }
    [IrGetFieldKeep(name), IrFinal(opcode.CallMethod(0)), ..rest] ->
      case key.canonical(name) {
        key.Named(..) as k ->
          peephole(rest, [IrFinal(opcode.GetFieldCall(k)), ..acc])
        k ->
          peephole(rest, [
            IrFinal(opcode.CallMethod(0)),
            IrFinal(opcode.GetFieldKeep(k)),
            ..acc
          ])
      }
    [IrFinal(opcode.GetLocal(i)), IrGetField(name), ..rest] ->
      peephole(rest, [
        IrFinal(opcode.GetLocalField(i, key.canonical(name))),
        ..acc
      ])
    [IrFinal(opcode.GetLocal(i)), IrGetFieldKeep(name), ..rest] ->
      peephole(rest, [
        IrFinal(opcode.GetLocalFieldKeep(i, key.canonical(name))),
        ..acc
      ])
    [
      IrFinal(opcode.GetLocal(o)),
      IrFinal(opcode.GetLocal(v)),
      IrPutField(name),
      IrFinal(opcode.Pop),
      ..rest
    ] ->
      case key.canonical(name) {
        key.Named(..) as k ->
          peephole(rest, [IrFinal(opcode.PutLocalLocalField(o, v, k)), ..acc])
        k ->
          peephole(rest, [
            IrFinal(opcode.PutFieldPop(k)),
            IrFinal(opcode.GetLocal(v)),
            IrFinal(opcode.GetLocal(o)),
            ..acc
          ])
      }
    [
      IrFinal(opcode.GetLocal(o)),
      IrFinal(opcode.PushConst(c)),
      IrPutField(name),
      IrFinal(opcode.Pop),
      ..rest
    ] ->
      case key.canonical(name) {
        key.Named(..) as k ->
          peephole(rest, [IrFinal(opcode.PutLocalConstField(o, c, k)), ..acc])
        k ->
          peephole(rest, [
            IrFinal(opcode.PutFieldPop(k)),
            IrFinal(opcode.PushConst(c)),
            IrFinal(opcode.GetLocal(o)),
            ..acc
          ])
      }
    [IrPutField(name), IrFinal(opcode.Pop), ..rest] ->
      peephole(rest, [IrFinal(opcode.PutFieldPop(key.canonical(name))), ..acc])

    [op, ..rest] -> peephole(rest, [op, ..acc])
  }
}

fn prefix_update(
  get: IrOp,
  step: opcode.Op,
  rest: List(IrOp),
  acc: List(IrOp),
) -> List(IrOp) {
  case rest {
    [IrFinal(opcode.Pop), ..rest] -> peephole(rest, [IrFinal(step), ..acc])
    [IrLine(_) as mark, ..rest] ->
      peephole([get, ..rest], [mark, IrFinal(step), ..acc])
    _ -> peephole([get, ..rest], [IrFinal(step), ..acc])
  }
}

fn stepped_local(acc: List(IrOp), i: Int) -> Option(#(Int, List(IrOp))) {
  case acc {
    [IrFinal(opcode.IncLocal(j)), ..acc] if i == j -> Some(#(1, acc))
    [IrFinal(opcode.DecLocal(j)), ..acc] if i == j -> Some(#(-1, acc))
    [IrLine(_), ..acc] -> stepped_local(acc, i)
    _ -> None
  }
}

fn put_local(acc: List(IrOp), dst: Int) -> List(IrOp) {
  case acc {
    [IrBinOp(kind), ..acc] -> [IrFinal(opcode.BinOpPut(kind, dst)), ..acc]
    [IrFinal(opcode.BinOpConst(kind, c)), ..acc] -> [
      IrFinal(opcode.BinOpConstPut(kind, c, dst)),
      ..acc
    ]
    [IrFinal(opcode.BinOpLocal(kind, i)), ..acc] -> [
      IrFinal(opcode.BinOpLocalPut(kind, i, dst)),
      ..acc
    ]
    [IrFinal(opcode.BinOpLocalLocal(kind, a, b)), ..acc] -> [
      IrFinal(opcode.BinOpLocalLocalPut(kind, a, b, dst)),
      ..acc
    ]
    _ -> [IrFinal(opcode.PutLocal(dst)), ..acc]
  }
}

fn fusable_cmp(kind: binop.BinOp) -> Option(binop.BinOp) {
  case binop.is_comparison(kind) {
    True -> Some(kind)
    False -> None
  }
}

fn lands_here(rest: List(IrOp), l: LabelId) -> Bool {
  case rest {
    [IrLabel(id), ..] if id == l -> True
    [IrLabel(_), ..more] | [IrLine(_), ..more] -> lands_here(more, l)
    _ -> False
  }
}
