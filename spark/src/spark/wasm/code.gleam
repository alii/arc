//// what the code of a function becomes before `spark_wasm_code_ffi` makes Erlang
//// functions of it. The stack that WebAssembly has is gone by then: what would be
//// on it is either part of a bigger expression or has a place of its own beside
//// the locals

import gleam/option.{type Option}
import spark/wasm/module.{type Defined, type HeapType, type Storage}
import spark/wasm/ops.{type Op}

/// a number or a reference, as the running code has it
pub type Value

pub type Expression {
  /// by its place in the tuple of locals, which starts at 2
  Local(at: Int)
  Const(value: Value)
  Unary(op: Op, value: Expression)
  Binary(op: Op, left: Expression, right: Expression)
  Load(op: Op, offset: Int, address: Expression)
  GlobalGet(index: Int)
  Select(condition: Expression, yes: Expression, no: Expression)
  MemorySize
  TableSize(table: Int)
  TableGet(table: Int, index: Expression)
  RefFunc(index: Int)
  StructGet(field: Int, object: Expression)
  ArrayGet(kind: Elements, array: Expression, index: Expression)
  ArrayLength(array: Expression)
  /// as a number
  IsA(wanted: Test, value: Expression)
  /// the same value, unless it isn't one of those
  Cast(wanted: Test, value: Expression)
}

/// how an array keeps its elements
pub type Elements {
  /// what can be a reference to something in the heap
  References
  Numbers
  /// several to a word
  Bytes
  Shorts
}

pub type Test {
  Test(heap: HeapType, nullable: Bool)
}

pub type Callee {
  Direct(index: Int)
  InTable(table: Int, index: Expression, type_: Defined)
  Reference(function: Expression)
}

/// one way out of a try. The values of the exception go to the places in `to`, and
/// the exception itself to `whole`
pub type Catch {
  Catch(tag: Option(Int), to: List(Int), whole: Option(Int), steps: List(Step))
  /// leaves it to the nearest try around the block that so many others are in
  /// between, this one's own included
  Delegate(depth: Int)
}

pub type Step {
  Set(at: Int, value: Expression)
  GlobalSet(index: Int, value: Expression)
  Store(op: Op, offset: Int, address: Expression, value: Expression)
  /// only for what can go wrong in it
  Evaluate(value: Expression)
  Call(callee: Callee, arguments: List(Expression), to: List(Int))
  TailCall(callee: Callee, arguments: List(Expression))
  Return(values: List(Expression))
  Unreachable
  Block(steps: List(Step))
  /// its number is its place in the function's table of loops
  Loop(number: Int, steps: List(Step))
  If(condition: Expression, yes: List(Step), no: List(Step))
  /// to the end of the block that so many others are in between, or to the start of
  /// that loop
  Branch(depth: Int)
  BranchIf(condition: Expression, depth: Int)
  /// the last of the targets is for every other number
  BranchTable(index: Expression, targets: List(List(Step)))
  /// unlike the blocks, it's nothing to branch to
  Try(steps: List(Step), catches: List(Catch))
  Throw(tag: Int, values: List(Expression))
  ThrowRef(exception: Expression)
  MemoryGrow(by: Expression, to: Int)
  MemoryFill(at: Expression, byte: Expression, size: Expression)
  MemoryCopy(to: Expression, from: Expression, size: Expression)
  MemoryInit(data: Int, to: Expression, from: Expression, size: Expression)
  DataDrop(data: Int)
  TableSet(table: Int, index: Expression, value: Expression)
  TableGrow(table: Int, by: Expression, value: Expression, to: Int)
  TableFill(table: Int, at: Expression, value: Expression, size: Expression)
  TableCopy(
    table: Int,
    from_table: Int,
    to: Expression,
    from: Expression,
    size: Expression,
  )
  TableInit(
    table: Int,
    elements: Int,
    to: Expression,
    from: Expression,
    size: Expression,
  )
  ElementsDrop(elements: Int)
  StructNew(type_: Defined, values: List(Expression), to: Int)
  StructSet(field: Int, object: Expression, value: Expression)
  ArrayNew(
    type_: Defined,
    kind: Elements,
    value: Expression,
    size: Expression,
    to: Int,
  )
  ArrayNewFixed(
    type_: Defined,
    kind: Elements,
    values: List(Expression),
    to: Int,
  )
  /// of what the data has as little-endian numbers
  ArrayNewData(
    type_: Defined,
    storage: Storage,
    data: Int,
    from: Expression,
    size: Expression,
    to: Int,
  )
  ArrayNewElements(
    type_: Defined,
    elements: Int,
    from: Expression,
    size: Expression,
    to: Int,
  )
  ArraySet(
    kind: Elements,
    array: Expression,
    index: Expression,
    value: Expression,
  )
  ArrayFill(
    kind: Elements,
    array: Expression,
    at: Expression,
    value: Expression,
    size: Expression,
  )
  ArrayCopy(
    kind: Elements,
    array: Expression,
    at: Expression,
    from_array: Expression,
    from: Expression,
    size: Expression,
  )
  ArrayInitData(
    storage: Storage,
    data: Int,
    array: Expression,
    at: Expression,
    from: Expression,
    size: Expression,
  )
  ArrayInitElements(
    elements: Int,
    array: Expression,
    at: Expression,
    from: Expression,
    size: Expression,
  )
}

pub type Function {
  Function(
    params: Int,
    results: Int,
    /// what the other locals and the places for the stack start with
    rest: List(Value),
    loops: Int,
    steps: List(Step),
  )
}
