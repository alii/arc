import arc/bytecode/binop
import arc/bytecode/key.{type PropertyKey}
import arc/compiler/scope.{type Holder, type VisibleName, VisibleName}
import arc/internal/tree_array.{type TreeArray}
import arc/internal/tuple_array.{type TupleArray}
import arc/rt/wire.{type JsVal}
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

pub type TemplateQuasi {
  // cooked is none for an invalid escape
  TemplateQuasi(cooked: Option(String), raw: String)
}

pub type LabelId {
  LabelId(id: Int)
}

// an op's position in its function's bytecode, counted from 1
pub type Pc =
  Int

pub type TryKind(target) {
  CatchOnly
  Finally(fin_label: target)
  // return completion closes the iterator at stack_depth; sync only
  IterCloseGuard
}

/// what the code around a direct eval is to the code in it
pub type EvalPlace {
  EvalPlace(
    visible: List(VisibleName),
    // the objects that are searched there for names, innermost first
    holders: List(Holder),
    // §19.2.1.3 those that no var of the eval may have
    no_vars: List(String),
    // those of the catch parameters around it
    catch_params: List(String),
    private_names: List(String),
  )
}

pub type Op {
  PushConst(value: JsVal)
  Pop
  Dup
  Swap
  // [a, b, c] -> [c, a, b]
  Rot3

  GetLocal(index: Int)
  PutLocal(index: Int)
  // throws unless slot is uninitialized (super() result)
  PutLocalCheckInit(index: Int)
  GetGlobal(key: PropertyKey)
  PutGlobal(key: PropertyKey)
  // §9.1.1.4.7 sloppy delete identifier at global scope
  DeleteGlobalVar(name: String)
  // §19.2.1.3 a var of a sloppy direct eval, in the object that the box in the slot
  // has for what the evals of its caller declare. That is made with the first one
  DeclareEvalVar(name: String, slot: Int)
  PutEvalVar(name: String, slot: Int)

  ToObject
  // §7.2.1 throws for null and undefined, leaves the rest
  RequireObjectCoercible
  // string-hint tostring, for template substitutions
  ToStringVal
  // §13.2.8.4 cached per site and parse id
  GetTemplateObject(site: Int, quasis: List(TemplateQuasi))
  // [obj] -> [val] and jump on hit, else pop obj
  WithGetVar(name: String, target: Pc)
  // like withgetvar but keeps obj: [obj] -> [val, obj]
  WithGetVarThis(name: String, target: Pc)
  // [obj, val] -> [] and jump on hit, else pop obj
  WithPutVar(name: String, target: Pc)
  // [obj] -> [bool] and jump on hit, else pop obj
  WithDeleteVar(name: String, target: Pc)
  // keeps obj and jumps if bound, else pop obj
  WithMakeRef(name: String, target: Pc)
  // [base] -> [val] and jump if object, else pop sentinel
  WithGetRefValue(name: String, target: Pc)
  // [base, val] -> [] and jump if object, else pop sentinel
  WithPutRefValue(name: String, target: Pc)

  GetField(key: PropertyKey)
  GetFieldKeep(key: PropertyKey)
  PutField(key: PropertyKey)
  GetElem
  GetElemKeep
  PutElem
  DeleteField(key: PropertyKey)
  DeleteElem
  // mints a fresh unique private key string per class evaluation
  NewPrivateName(name: String)
  // [key, obj] -> [val], own-only
  GetPrivateFieldDyn
  // [key, obj] -> [val, obj]
  GetPrivateFieldDynKeep
  // [key, val, obj] -> [val]
  PutPrivateFieldDyn
  // [key, obj] -> [bool]
  PrivateInDyn
  // [val, key, obj] -> [obj]
  DefinePrivateField
  // [fn, key, obj] -> [obj]
  DefinePrivateMethod
  // [fn, key, obj] -> [obj]
  DefinePrivateAccessor(kind: AccessorKind)

  NewObject
  // keys stored last key first, the order values pop
  NewObjectWith(keys: List(PropertyKey), count: Int)
  // the whole literal, keys first key first; site is unique within its unit
  NewObjectShaped(keys: List(PropertyKey), count: Int)
  DefineField(key: PropertyKey)
  DefineFieldComputed
  ToPropertyKey
  DefineMethod(key: PropertyKey)
  DefineMethodComputed(enumerable: Bool)
  DefineAccessor(key: PropertyKey, kind: AccessorKind, enumerable: Bool)
  DefineAccessorComputed(kind: AccessorKind, enumerable: Bool)
  // peek [fn, obj], sets fn home object; stack-neutral
  MakeMethod
  // peek [fn, key], calls an unnamed fn after the key; stack-neutral
  NameFunction
  // annex b __proto__ literal: [val, obj] -> [obj]
  SetProto
  ObjectSpread
  // [src, key_n .. key_1] -> [rest_obj]
  ObjectRestCopy(excluded_count: Int)
  ArrayFrom(count: Int)
  // an array of constants. Each that this makes shares them until it is written to
  ArrayOfConstants(items: TreeArray(JsVal))

  // ...iterable leaves all its values as one item of the stack, which the ops
  // with a count of items below take apart. [iterable] -> [values], then on to
  // done, when no code could notice. It also takes an iterator that is under way.
  // An array made of it can share the items of the one that is spread
  Spread(done: Pc, shares: Bool)
  // [iterator] -> [iterator, values], with none so far
  SpreadStart
  // [value, iterator, values] -> [iterator, values]
  SpreadPush
  // [undefined, iterator, values] -> [values]
  SpreadEnd
  // [] -> [values], all that the running call was given
  SpreadArguments
  ArrayFromItems(items: Int)
  // holes sorted ascending, and not on the stack. Each other one is an item
  ArrayFromWithHoles(count: Int, holes: List(Int))

  Call(arity: Int)
  // direct eval if callee is intrinsic eval, else call
  CallEval(arity: Int, place: EvalPlace)
  // [arg_n .. arg_1, receiver, fn] -> [result]
  CallMethod(arity: Int)
  // [arg_n .. arg_1, new_target, ctor] -> [instance]
  CallConstructor(arity: Int)
  // [arg_n .. arg_1, ctor] -> [instance]
  CallNew(arity: Int)
  // [item_n .. item_1, callee] -> [result]
  CallSpread(items: Int)
  // [item_n .. item_1, callee, receiver] -> [result]
  CallMethodSpread(items: Int)
  // lazy f.apply(t, arguments): [t, apply_fn, f] -> [result]
  ApplyArguments(slot: Int, simple_params: Bool)
  // [item_n .. item_1, new_target, ctor] -> [instance]
  CallConstructorSpread(items: Int)
  Return

  // gc check at the head of loops that can allocate
  Safepoint
  Jump(target: Pc)
  JumpIfFalse(target: Pc)
  JumpIfTrue(target: Pc)
  JumpIfNullish(target: Pc)
  JumpIfNotNullish(target: Pc)
  // && || ??: [v] -> [v] and jump when v settles it, else [v] -> []
  JumpIfFalseOrPop(target: Pc)
  JumpIfTrueOrPop(target: Pc)
  JumpIfNotNullishOrPop(target: Pc)
  // ?.: [nullish] -> [undefined] and jump, else nothing
  JumpUndefinedIfNullish(target: Pc)
  // [receiver] -> [record] and jump, when iterating receiver.view() observes nothing
  IterateView(view: IterView, hit: Pc)
  // [array] -> [el0, .., el(count-1)] when iterating it observes nothing, else jump
  UnpackArray(count: Int, miss: Pc)
  // push pc+1 as return address, jump (finally entry)
  Gosub(target: Pc)
  Ret

  Throw
  // assignment to const, always typeerror
  ThrowConstAssign(name: String)
  ThrowReferenceError(msg: String)
  PushTry(catch_target: Pc, kind: TryKind(Pc))
  PopTry

  MakeClosure(func_index: Int)
  // makes a closure of a function not compiled yet from the template at
  // stub_index, with the function's packed record as its last capture. What it
  // captures is read from the record, which a script with thousands of
  // functions would otherwise hold twice
  MakeLazyClosure(stub_index: Int, record: BitArray)
  // is the whole body of a stub. It compiles the function its closure's record
  // names from its unit's packed syntax, then runs it
  CompileSelf
  // comes first in a script that leaves functions for later, and keeps what they
  // compile from
  KeepSyntax(packed: BitArray)
  BoxLocal(index: Int)
  // slots ascending; an uninit box holds tdz, else the slot's value
  BoxLocals(slots: List(Int), uninit: Bool)
  GetBoxed(index: Int)
  // the same for a captured box that gets its value just once
  GetBoxedOnce(index: Int)
  PutBoxed(index: Int)
  // bindthisvalue for boxed this
  PutBoxedCheckInit(index: Int)
  // the same ops on a box the closure captured, found by its place among the
  // captures the frame keeps as one tuple in slot 0
  GetEnvBoxed(index: Int)
  GetEnvBoxedOnce(index: Int)
  PutEnvBoxed(index: Int)
  PutEnvBoxedCheckInit(index: Int)
  // reads such a capture itself
  GetEnv(index: Int)
  // comes first in a function that keeps its locals from that slot on in groups,
  // see arc/compiler/grouped_locals. These are the last elements of its frame
  GroupLocals(from: Int, groups: List(TupleArray(JsVal)))
  // the ops on a local for one that is the nth of the group at that position
  GetGrouped(group: Int, nth: Int)
  PutGrouped(group: Int, nth: Int)
  BoxGrouped(group: Int, nth: Int)
  GetGroupedBoxed(group: Int, nth: Int)
  PutGroupedBoxed(group: Int, nth: Int)

  // build with bin_op, never classify at execution time
  BinOp(kind: binop.BinOp)
  UnaryOp(kind: UnaryOpKind)
  TypeOf
  TypeofGlobal(key: PropertyKey)

  // statement-position i++ on a plain local
  IncLocal(index: Int)
  DecLocal(index: Int)
  // these go to `then` when the test holds, else to `otherwise`
  JumpIfLocal(index: Int, then: Pc, otherwise: Pc)
  IncLocalJump(index: Int, target: Pc)
  // by is the step, 1 or -1
  IncLocalCmpConstJump(
    index: Int,
    by: Int,
    value: JsVal,
    kind: binop.BinOp,
    then: Pc,
    otherwise: Pc,
  )
  IncLocalCmpLocalJump(
    index: Int,
    by: Int,
    right: Int,
    kind: binop.BinOp,
    then: Pc,
    otherwise: Pc,
  )
  CmpLocalLocalJump(
    left: Int,
    right: Int,
    kind: binop.BinOp,
    then: Pc,
    otherwise: Pc,
  )
  CmpLocalConstJump(
    left: Int,
    value: JsVal,
    kind: binop.BinOp,
    then: Pc,
    otherwise: Pc,
  )
  // [right, left] -> []
  CmpJump(kind: binop.BinOp, then: Pc, otherwise: Pc)
  // [left] -> []
  CmpConstJump(value: JsVal, kind: binop.BinOp, then: Pc, otherwise: Pc)
  // a switch whose cases are all constants: [val] -> []
  SwitchOn(cases: Dict(JsVal, Pc), otherwise: Pc)
  GetLocalField(index: Int, key: PropertyKey)
  // [] -> [val, obj]
  GetLocalFieldKeep(index: Int, key: PropertyKey)
  // [obj] -> [result]
  GetFieldCall(key: PropertyKey)
  // method read before the arg tdz check
  GetFieldCall1(key: PropertyKey, arg: Int)
  GetLocalFieldCall(index: Int, key: PropertyKey)
  // [val, obj] -> []
  PutFieldPop(key: PropertyKey)
  PutLocalLocalField(obj: Int, value: Int, key: PropertyKey)
  PutLocalConstField(obj: Int, value: JsVal, key: PropertyKey)
  // DefineField of a constant on what a local holds
  DefineLocalConstField(obj: Int, value: JsVal, key: PropertyKey)
  BinOpConst(kind: binop.BinOp, value: JsVal)
  BinOpLocal(kind: binop.BinOp, index: Int)
  BinOpLocalLocal(kind: binop.BinOp, left: Int, right: Int)
  BinOpLocalConst(kind: binop.BinOp, left: Int, value: JsVal)
  // [] -> [tonumber(old)], local becomes old + 1
  PostIncLocal(index: Int)
  PostDecLocal(index: Int)
  // [val, key, obj] -> []
  PutElemPop
  GetElemLocals(obj: Int, key: Int)
  // obj[key++] with both plain locals
  GetElemPostInc(obj: Int, key: Int)
  BinOpLocalField(kind: binop.BinOp, index: Int, key: PropertyKey)
  // [right, left] -> []
  BinOpPut(kind: binop.BinOp, dst: Int)
  BinOpConstPut(kind: binop.BinOp, value: JsVal, dst: Int)
  BinOpLocalPut(kind: binop.BinOp, index: Int, dst: Int)
  BinOpLocalLocalPut(kind: binop.BinOp, left: Int, right: Int, dst: Int)

  ForInStart
  ForInNext
  GetIterator
  GetAsyncIterator
  // `for await`, whose iterator is one of rt/async_loop's: [iterable] -> [iterator]
  StartAsyncLoop
  // has it make a step and waits for that: [iterator] -> [got, iterator]
  AsyncLoopNext
  // [got, iterator] -> [value, iterator] with a try around the iterator, whose kind is
  // Finally(close), or [iterator] and jump to done
  AsyncLoopTake(done: Pc, catch_target: Pc, close: Pc)
  // [iterator] -> [the object it stands for]
  AsyncLoopObject
  // caches next method for async yield*
  IteratorRecord
  IteratorNext
  // around an IteratorNext under `over` operands, which a throw has to find undefined:
  // [..over, iter] -> [iter, ..over, undefined]
  LiftIterator(over: Int)
  // [value, iter, ..over, undefined] -> [value, ..over, iter]
  LowerIterator(over: Int)
  // §7.4.11 normal close: [iter] -> []
  IteratorClose
  // §7.4.11 throw close: [thrown, iter], rethrows thrown
  IteratorCloseThrow
  // typeerror if top is not an object, stack unchanged
  IteratorCheckObject

  // [parent, ctor] -> [ctor]
  SetupDerivedClass
  GetPrototypeOf
  // [key, base, this] -> [val]
  GetSuperValue
  // [key, base, this] -> [val, pk, base, this], key coerced once
  GetSuperValueKeep
  // [val, key, base, this] -> [val]
  PutSuperValue

  InitialYield
  Yield
  // §27.6.3.8 awaits the value first
  AsyncYield
  // [arg, iter]; loops on itself until inner is done
  YieldStar
  AsyncYieldStarNext
  // next_pc points back at the asyncyieldstarnext op
  AsyncYieldStarResume(next_pc: Pc)

  Await

  // simple_params false gives an unmapped arguments object
  CreateArguments(simple_params: Bool)

  CreateRestArray(from_index: Int)

  NewRegExp(pattern: String, flags: String)

  DynamicImport
  DynamicImportSource
  DynamicImportDefer

  // §9.1.1.4.17, deletable becomes configurable
  DeclareGlobalVar(name: String, deletable: Bool)
  // typeerror if candeclareglobalfunction rejects
  DeclareGlobalFn(name: String, deletable: Bool)
  DeclareGlobalLex(name: String, is_const: Bool)
  InitGlobalLex(name: String)

  // [resource] -> [disposer fn or undefined]
  GetDisposer(is_async: Bool)
  // [suppressed, error] -> [suppressederror]
  MakeSuppressed
}

pub type AccessorKind {
  Getter
  Setter
}

pub type UnaryOpKind {
  Neg
  Pos
  ToNumeric
  // ++ and --, by the unit of whichever numeric type the operand is
  Increment
  Decrement
  BitNot
  LogicalNot
  Void
}

// which of keys(), values(), entries() a collection is iterated through
pub type IterView {
  KeysView
  ValuesView
  EntriesView
}

// final ops wrapped in irfinal; only label/key/binop stay symbolic
pub type IrOp {
  IrFinal(op: Op)

  // no pc slot; assemble records it in functemplate.lines
  IrLine(line: Int)

  // no pc slot
  IrLabel(id: LabelId)
  IrJump(label: LabelId)
  IrJumpIfFalse(label: LabelId)
  IrJumpIfTrue(label: LabelId)
  IrJumpIfNullish(label: LabelId)
  IrJumpIfNotNullish(label: LabelId)
  IrJumpIfFalseOrPop(label: LabelId)
  IrJumpIfTrueOrPop(label: LabelId)
  IrJumpIfNotNullishOrPop(label: LabelId)
  IrJumpUndefinedIfNullish(label: LabelId)
  IrIterateView(view: IterView, hit: LabelId)
  IrUnpackArray(count: Int, miss: LabelId)
  IrSpread(done: LabelId, shares: Bool)
  IrPushTry(catch_label: LabelId, kind: TryKind(LabelId))
  IrAsyncLoopTake(done: LabelId, catch_label: LabelId, close: LabelId)
  IrGosub(label: LabelId)
  IrAsyncYieldStarResume(next_label: LabelId)

  IrWithGetVar(name: String, label: LabelId)
  IrWithGetVarThis(name: String, label: LabelId)
  IrWithPutVar(name: String, label: LabelId)
  IrWithDeleteVar(name: String, label: LabelId)
  IrWithMakeRef(name: String, label: LabelId)
  IrWithGetRefValue(name: String, label: LabelId)
  IrWithPutRefValue(name: String, label: LabelId)

  IrGetField(name: String)
  IrGetFieldKeep(name: String)
  IrPutField(name: String)
  IrDeleteField(name: String)
  IrDefineField(name: String)
  IrDefineMethod(name: String)
  IrDefineAccessor(name: String, kind: AccessorKind, enumerable: Bool)

  IrBinOp(kind: binop.BinOp)

  IrCmpLocalLocalJump(
    left: Int,
    right: Int,
    kind: binop.BinOp,
    label: LabelId,
    when: Bool,
  )
  IrCmpLocalConstJump(
    left: Int,
    value: JsVal,
    kind: binop.BinOp,
    label: LabelId,
    when: Bool,
  )
  IrCmpJump(kind: binop.BinOp, label: LabelId, when: Bool)
  IrCmpConstJump(value: JsVal, kind: binop.BinOp, label: LabelId, when: Bool)
  IrSwitchOn(cases: Dict(JsVal, LabelId), otherwise: LabelId)
  IrIncLocalJump(index: Int, label: LabelId)
  IrJumpIfLocal(index: Int, label: LabelId, when: Bool)
  IrIncLocalCmpConstJump(
    index: Int,
    by: Int,
    value: JsVal,
    kind: binop.BinOp,
    label: LabelId,
    when: Bool,
  )
  IrIncLocalCmpLocalJump(
    index: Int,
    by: Int,
    right: Int,
    kind: binop.BinOp,
    label: LabelId,
    when: Bool,
  )
}

// The next four are for what builds a function's code. registers.add_uses and
// assemble know the same of each op

// local slots an op touches, paired with whether it writes them
pub fn slot_uses(op: Op) -> List(#(Int, Bool)) {
  case op {
    GetLocal(i)
    | JumpIfLocal(i, _, _)
    | GetLocalField(i, _)
    | GetLocalFieldKeep(i, _)
    | GetFieldCall1(_, i)
    | GetLocalFieldCall(i, _)
    | PutLocalConstField(i, _, _)
    | DefineLocalConstField(i, _, _)
    | BinOpLocal(_, i)
    | BinOpLocalConst(_, i, _)
    | BinOpLocalField(_, i, _)
    | CmpLocalConstJump(i, _, _, _, _) -> [#(i, False)]
    PutLocal(i) -> [#(i, True)]
    IncLocal(i)
    | DecLocal(i)
    | IncLocalJump(i, _)
    | PostIncLocal(i)
    | PostDecLocal(i)
    | IncLocalCmpConstJump(i, _, _, _, _, _) -> [#(i, False), #(i, True)]
    IncLocalCmpLocalJump(i, _, r, _, _, _) -> [
      #(i, False),
      #(i, True),
      #(r, False),
    ]
    CmpLocalLocalJump(a, b, _, _, _)
    | PutLocalLocalField(a, b, _)
    | BinOpLocalLocal(_, a, b)
    | GetElemLocals(a, b) -> [#(a, False), #(b, False)]
    GetElemPostInc(a, b) -> [#(a, False), #(b, False), #(b, True)]
    BinOpPut(_, d) | BinOpConstPut(_, _, d) -> [#(d, True)]
    BinOpLocalPut(_, i, d) -> [#(i, False), #(d, True)]
    BinOpLocalLocalPut(_, a, b, d) -> [#(a, False), #(b, False), #(d, True)]
    _ -> []
  }
}

// ops that save the registers when they enter bytecode
pub fn is_call(op: Op) -> Bool {
  case op {
    Call(..)
    | CallEval(..)
    | CallMethod(..)
    | CallConstructor(..)
    | CallNew(..)
    | CallSpread(..)
    | CallMethodSpread(..)
    | ApplyArguments(..)
    | CallConstructorSpread(..)
    | GetFieldCall(..)
    | GetFieldCall1(..)
    | GetLocalFieldCall(..) -> True
    _ -> False
  }
}

// slots these ops name can never live outside the tuple
pub fn pinned_slots(op: Op) -> List(Int) {
  case op {
    PutLocalCheckInit(i)
    | ApplyArguments(slot: i, ..)
    | BoxLocal(i)
    | GetBoxed(i)
    | GetBoxedOnce(i)
    | PutBoxed(i)
    | PutBoxedCheckInit(i) -> [i]
    BoxLocals(slots:, ..) -> slots
    _ -> []
  }
}

// backward edges only, enough to find loops
pub fn jump_target(op: Op) -> Option(Int) {
  case op {
    Jump(t)
    | JumpIfFalse(t)
    | JumpIfTrue(t)
    | JumpIfNullish(t)
    | JumpIfNotNullish(t)
    | JumpIfFalseOrPop(t)
    | JumpIfTrueOrPop(t)
    | JumpIfNotNullishOrPop(t)
    | JumpUndefinedIfNullish(t)
    | IncLocalJump(_, t) -> Some(t)
    // one of the two is the next op, so the lower is the only backward one
    JumpIfLocal(_, a, b)
    | IncLocalCmpConstJump(_, _, _, _, a, b)
    | IncLocalCmpLocalJump(_, _, _, _, a, b)
    | CmpLocalLocalJump(_, _, _, a, b)
    | CmpLocalConstJump(_, _, _, a, b)
    | CmpJump(_, a, b)
    | CmpConstJump(_, _, a, b) -> Some(int.min(a, b))
    _ -> None
  }
}

/// Turns every slot the op names into its position in the tuple that holds
/// it, counted from 1, which is what a finished template's ops carry. The first
/// `nested` slots, which are all captures, sit in a tuple of their own
pub fn to_positions(op: Op, nested: Int, position: fn(Int) -> Int) -> Op {
  case op {
    GetLocal(i) -> GetLocal(position(i))
    PutLocal(i) -> PutLocal(position(i))
    GetEnv(i) -> GetEnv(i + 1)
    GetBoxed(i) if i < nested -> GetEnvBoxed(i + 1)
    GetBoxedOnce(i) if i < nested -> GetEnvBoxedOnce(i + 1)
    PutBoxed(i) if i < nested -> PutEnvBoxed(i + 1)
    PutBoxedCheckInit(i) if i < nested -> PutEnvBoxedCheckInit(i + 1)
    GetBoxed(i) -> GetBoxed(position(i))
    GetBoxedOnce(i) -> GetBoxedOnce(position(i))
    PutBoxed(i) -> PutBoxed(position(i))
    PutBoxedCheckInit(i) -> PutBoxedCheckInit(position(i))
    PutLocalCheckInit(i) -> PutLocalCheckInit(position(i))
    ApplyArguments(slot:, simple_params:) ->
      ApplyArguments(slot: position(slot), simple_params:)
    BoxLocal(i) -> BoxLocal(position(i))
    DeclareEvalVar(name:, slot:) -> DeclareEvalVar(name:, slot: position(slot))
    PutEvalVar(name:, slot:) -> PutEvalVar(name:, slot: position(slot))
    BoxLocals(slots:, uninit:) ->
      BoxLocals(slots: list.map(slots, position), uninit:)
    CallEval(arity:, place:) -> {
      let visible = {
        use variable <- list.map(place.visible)
        VisibleName(..variable, slot: position(variable.slot))
      }
      CallEval(arity:, place: EvalPlace(..place, visible:))
    }
    IncLocal(i) -> IncLocal(position(i))
    DecLocal(i) -> DecLocal(position(i))
    JumpIfLocal(i, t, w) -> JumpIfLocal(position(i), t, w)
    IncLocalJump(i, t) -> IncLocalJump(position(i), t)
    IncLocalCmpConstJump(i, by, c, k, t, w) ->
      IncLocalCmpConstJump(position(i), by, c, k, t, w)
    IncLocalCmpLocalJump(i, by, r, k, t, w) ->
      IncLocalCmpLocalJump(position(i), by, position(r), k, t, w)
    CmpLocalLocalJump(a, b, k, t, w) ->
      CmpLocalLocalJump(position(a), position(b), k, t, w)
    CmpLocalConstJump(a, c, k, t, w) ->
      CmpLocalConstJump(position(a), c, k, t, w)
    GetLocalField(i, k) -> GetLocalField(position(i), k)
    GetLocalFieldKeep(i, k) -> GetLocalFieldKeep(position(i), k)
    GetFieldCall1(k, i) -> GetFieldCall1(k, position(i))
    GetLocalFieldCall(i, k) -> GetLocalFieldCall(position(i), k)
    PutLocalLocalField(a, b, k) ->
      PutLocalLocalField(position(a), position(b), k)
    PutLocalConstField(a, c, k) -> PutLocalConstField(position(a), c, k)
    DefineLocalConstField(a, c, k) -> DefineLocalConstField(position(a), c, k)
    BinOpLocal(k, i) -> BinOpLocal(k, position(i))
    BinOpLocalLocal(k, a, b) -> BinOpLocalLocal(k, position(a), position(b))
    BinOpLocalConst(k, a, c) -> BinOpLocalConst(k, position(a), c)
    PostIncLocal(i) -> PostIncLocal(position(i))
    PostDecLocal(i) -> PostDecLocal(position(i))
    GetElemLocals(a, b) -> GetElemLocals(position(a), position(b))
    GetElemPostInc(a, b) -> GetElemPostInc(position(a), position(b))
    BinOpLocalField(k, i, key) -> BinOpLocalField(k, position(i), key)
    BinOpPut(k, d) -> BinOpPut(k, position(d))
    BinOpConstPut(k, c, d) -> BinOpConstPut(k, c, position(d))
    BinOpLocalPut(k, i, d) -> BinOpLocalPut(k, position(i), position(d))
    BinOpLocalLocalPut(k, a, b, d) ->
      BinOpLocalLocalPut(k, position(a), position(b), position(d))
    other -> other
  }
}
