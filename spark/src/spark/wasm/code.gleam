//// what the code of a function becomes before `spark_wasm_code_ffi` makes Erlang
//// functions of it. The stack that WebAssembly has is gone by then: what would be
//// on it is either part of a bigger expression or has a place of its own beside
//// the locals

import gleam/option.{type Option}
import spark/wasm/module.{type FuncType}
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
}

pub type Callee {
  Direct(index: Int)
  InTable(table: Int, index: Expression, type_: FuncType)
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
