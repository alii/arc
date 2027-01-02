//// checks the code of a function and turns it into `spark/wasm/code`

import arc/internal/tuple_array.{type TupleArray}
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import gleam/string
import spark/wasm/code.{
  type Callee, type Catch, type Expression, type Function, type Step, type Value,
}
import spark/wasm/decode.{type Reader, Reader, byte, fail, signed, u32}
import spark/wasm/module.{
  type Code, type Defined, type Field, type FuncType, type Limits, type Module,
  type Problem, type Signature, type Storage, type TypeDef, type ValueType,
  AnyArray, ArrayContent, F32, F64, Field, FuncType, I32, I64, Of, Packed16,
  Packed8, Problem, Ref, StructContent, TypeDef, V128, Whole, type_name,
}
import spark/wasm/ops.{type Op}
import spark/wasm/types

/// something on the stack. Its type isn't known where the code can't be reached
type Entry {
  Entry(
    type_: Option(ValueType),
    expression: Expression,
    /// the places it reads, and what else it depends on
    reads: List(Int),
    depends: Int,
    from: Place,
  )
}

/// a module has only one of the two kinds of instructions for exceptions
pub type Handling {
  NoHandling
  /// try, catch and delegate
  Legacy
  /// try_table and throw_ref
  Modern
}

/// an instruction and where it is, for messages
type Place {
  Place(code: Int, offset: Int)
}

// what an expression depends on
const nothing = 0

const on_memory = 1

const on_globals = 2

const on_tables = 4

// something can be wrong with it, so it has to come before what shows
const can_fail = 8

// what can change in structs and arrays
const on_objects = 16

type Kind {
  Plain
  Looping(number: Int)
  IfYes(condition: Expression)
  IfNo(condition: Expression, yes: List(Step))
  Trying
  /// a handler of `try`, with the steps of that and the handlers before this one
  Handling(
    tried: List(Step),
    catches: List(Catch),
    tag: Option(Int),
    whole: Int,
  )
  /// `try_table`, whose handlers only branch
  Table(catches: List(Catch))
}

type Frame {
  Frame(
    kind: Kind,
    params: List(ValueType),
    results: List(ValueType),
    /// how high the stack is below its own part, where its results go
    base: Int,
    /// how high it is when its code starts, which a handler has something below
    floor: Int,
    /// the steps before it, and the stack there without its params
    before: List(Step),
    below: List(Entry),
    was_dead: Bool,
    was_open: Bool,
    unset: Set(Int),
    start: Place,
  )
}

/// what stays the same in a function
type Scope {
  Scope(
    module: Module,
    locals: TupleArray(ValueType),
    /// the place of the lowest entry of the stack
    first: Int,
    declared: Set(Int),
    /// it's only for one value
    is_constant: Bool,
  )
}

type State {
  State(
    reader: Reader,
    stack: List(Entry),
    height: Int,
    frames: List(Frame),
    /// backwards
    steps: List(Step),
    /// whether nothing gets here
    is_dead: Bool,
    /// whether that's since the block started, and its stack has anything one asks for
    is_open: Bool,
    loops: Int,
    /// how high the stack got
    highest: Int,
    /// locals of a type without a default that have no value yet
    unset: Set(Int),
    /// the instruction that it's at
    now: Place,
    handling: Handling,
    /// the module's, for messages
    types: TupleArray(TypeDef),
  )
}

type Done(a) =
  Result(a, Problem)

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn integer(value: Int) -> Value

@external(erlang, "spark_wasm_numbers_ffi", "f32_from_bits")
fn f32_from_bits(bits: Int) -> Value

@external(erlang, "spark_wasm_numbers_ffi", "f64_from_bits")
fn f64_from_bits(bits: Int) -> Value

@external(erlang, "spark_wasm_numbers_ffi", "null")
fn null() -> Value

/// the functions that code may make a reference to, since something other than code
/// names them
pub fn declared(module: Module) -> Set(Int) {
  let from_exports =
    list.filter_map(module.exports, fn(export) {
      case export.kind {
        module.FuncKind -> Ok(export.index)
        _ -> Error(Nil)
      }
    })
  let in_items =
    list.flat_map(tuple_array.to_list(module.elements), fn(segment) {
      case segment.items {
        module.Functions(indices) -> indices
        module.Expressions(codes) -> list.flat_map(codes, decode.functions_in)
      }
    })
  let in_globals = list.flat_map(module.global_inits, decode.functions_in)
  let in_tables =
    option.values(module.table_inits) |> list.flat_map(decode.functions_in)
  list.flatten([from_exports, in_items, in_globals, in_tables])
  |> set.from_list
}

/// the code of one of the module's own functions, by its place among those
pub fn function(
  module: Module,
  declared: Set(Int),
  index: Int,
  handling: Handling,
) -> Done(#(Function, Handling)) {
  let imported =
    tuple_array.size(module.functions) - tuple_array.size(module.bodies)
  let assert Some(module.Signature(type_:, ..)) =
    tuple_array.get(imported + index, module.functions)
  let assert Some(code) = tuple_array.get(index, module.bodies)
  let reader =
    Reader(
      bytes: code.bytes,
      end: code.offset + bit_array.byte_size(code.bytes),
    )
  let params = list.length(type_.params)
  use #(own, reader) <- result.try(decode.locals(reader, module.types))
  let locals = tuple_array.from_list(list.append(type_.params, own))
  let unset =
    list.index_fold(own, set.new(), fn(unset, type_, at) {
      case module.has_default(type_) {
        True -> unset
        False -> set.insert(unset, params + at)
      }
    })
  let scope =
    Scope(
      module:,
      locals:,
      first: tuple_array.size(locals) + 2,
      declared:,
      is_constant: False,
    )
  let outermost =
    Frame(
      kind: Plain,
      params: [],
      results: type_.results,
      base: 0,
      floor: 0,
      before: [],
      below: [],
      was_dead: False,
      was_open: False,
      unset:,
      start: Place(0, 0),
    )
  let state =
    State(
      reader:,
      stack: [],
      height: 0,
      frames: [outermost],
      steps: [],
      is_dead: False,
      is_open: False,
      loops: 0,
      highest: 0,
      unset:,
      now: Place(0, 0),
      handling:,
      types: module.types,
    )
  use state <- result.try(instructions(state, scope))
  case state.reader.bytes {
    <<>> -> {
      let rest =
        list.append(
          list.map(own, default),
          list.repeat(integer(0), state.highest),
        )
      let function =
        code.Function(
          params:,
          results: list.length(type_.results),
          rest:,
          loops: state.loops,
          steps: list.reverse(state.steps),
        )
      Ok(#(function, state.handling))
    }
    _ -> fail(state.reader, "trailing code after function end")
  }
}

/// a constant expression of this type, as a function that gives its value
pub fn constant(
  module: Module,
  code: Code,
  type_: ValueType,
) -> Done(Function) {
  let reader =
    Reader(
      bytes: code.bytes,
      end: code.offset + bit_array.byte_size(code.bytes),
    )
  let scope =
    Scope(
      module:,
      locals: tuple_array.from_list([]),
      first: 2,
      // what it names is declared by that
      declared: set.new(),
      is_constant: True,
    )
  let frame =
    Frame(
      kind: Plain,
      params: [],
      results: [type_],
      base: 0,
      floor: 0,
      before: [],
      below: [],
      was_dead: False,
      was_open: False,
      unset: set.new(),
      start: Place(0, 0),
    )
  let state =
    State(
      reader:,
      stack: [],
      height: 0,
      frames: [frame],
      steps: [],
      is_dead: False,
      is_open: False,
      loops: 0,
      highest: 0,
      unset: set.new(),
      now: Place(0, 0),
      handling: NoHandling,
      types: module.types,
    )
  use state <- result.map(instructions(state, scope))
  code.Function(
    params: 0,
    results: 1,
    rest: list.repeat(integer(0), state.highest),
    loops: 0,
    steps: list.reverse(state.steps),
  )
}

fn default(type_: ValueType) -> Value {
  case type_ {
    I32 | I64 | V128 -> integer(0)
    F32 | F64 -> f64_from_bits(0)
    Ref(..) -> null()
  }
}

// --- the stack

fn place(scope: Scope, height: Int) -> Int {
  scope.first + height
}

fn push(state: State, entry: Entry) -> State {
  let height = state.height + 1
  State(..state, stack: [entry, ..state.stack], height:)
}

fn push_value(
  state: State,
  type_: ValueType,
  expression: Expression,
  reads: List(Int),
  depends: Int,
) -> State {
  push(
    state,
    Entry(type_: Some(type_), expression:, reads:, depends:, from: state.now),
  )
}

// puts a value there that has gone to its own place already
fn push_placed(state: State, scope: Scope, type_: ValueType) -> State {
  let at = place(scope, state.height)
  let state = push_value(state, type_, code.Local(at:), [at], nothing)
  State(..state, highest: int.max(state.highest, state.height))
}

fn pop_any(state: State) -> Done(#(Entry, State)) {
  let assert [frame, ..] = state.frames
  case state.stack {
    [entry, ..stack] if state.height > frame.floor ->
      Ok(#(entry, State(..state, stack:, height: state.height - 1)))
    _ if state.is_open ->
      Ok(#(Entry(None, code.Const(integer(0)), [], nothing, state.now), state))
    _ -> not_enough(state, 1, 0)
  }
}

fn not_enough(state: State, needed: Int, found: Int) -> Done(a) {
  fail_here(
    state,
    "not enough arguments on the stack for "
      <> ops.name(state.now.code)
      <> " (need "
      <> int.to_string(needed)
      <> ", got "
      <> int.to_string(found)
      <> ")",
  )
}

// with where the numbers after the instruction start
fn fail_after(state: State, message: String) -> Done(a) {
  Error(Problem(message:, offset: state.now.offset + 1))
}

// with where the instruction starts
fn fail_here(state: State, message: String) -> Done(a) {
  Error(Problem(message:, offset: state.now.offset))
}

fn pop(state: State, wanted: ValueType) -> Done(#(Entry, State)) {
  use #(entry, rest) <- result.try(pop_any(state))
  use Nil <- result.map(is_right(state, entry, wanted, 0))
  #(entry, rest)
}

fn is_right(
  state: State,
  entry: Entry,
  wanted: ValueType,
  index: Int,
) -> Done(Nil) {
  case fits(entry, wanted) {
    True -> Ok(Nil)
    False -> {
      let Place(code:, offset:) = entry.from
      let message =
        ops.name(state.now.code)
        <> "["
        <> int.to_string(index)
        <> "] expected type "
        <> type_name(state.types, Some(wanted))
        <> ", found "
        <> ops.name(code)
        <> " of type "
        <> type_name(state.types, entry.type_)
      Error(Problem(message:, offset:))
    }
  }
}

fn fits(entry: Entry, wanted: ValueType) -> Bool {
  case entry.type_ {
    None -> True
    Some(type_) -> type_ == wanted || module.is_subtype(type_, of: wanted)
  }
}

// in the order they were put there
fn pop_all(
  state: State,
  types: List(ValueType),
) -> Done(#(List(Entry), State)) {
  use #(entries, state) <- result.try(arguments(state, list.length(types)))
  use Nil <- result.map(all_right(state, entries, types, 0))
  #(entries, state)
}

// so many of any type
fn arguments(state: State, count: Int) -> Done(#(List(Entry), State)) {
  let assert [frame, ..] = state.frames
  let found = state.height - frame.floor
  use <- bool.lazy_guard(found < count && !state.is_open, fn() {
    not_enough(state, count, found)
  })
  taken(state, count, [])
}

fn taken(
  state: State,
  count: Int,
  entries: List(Entry),
) -> Done(#(List(Entry), State)) {
  use <- bool.guard(count == 0, Ok(#(entries, state)))
  use #(entry, state) <- result.try(pop_any(state))
  taken(state, count - 1, [entry, ..entries])
}

fn all_right(
  state: State,
  entries: List(Entry),
  types: List(ValueType),
  index: Int,
) -> Done(Nil) {
  case entries, types {
    [entry, ..entries], [type_, ..types] -> {
      use Nil <- result.try(is_right(state, entry, type_, index))
      all_right(state, entries, types, index + 1)
    }
    _, _ -> Ok(Nil)
  }
}

// the values for the end of a block or for a branch
fn pop_for(
  state: State,
  types: List(ValueType),
  what: String,
  is_end is_end: Bool,
) -> Done(#(List(Entry), State)) {
  let assert [frame, ..] = state.frames
  let count = list.length(types)
  let found = state.height - frame.floor
  let is_wrong =
    { found < count && !state.is_open } || { found > count && is_end }
  use <- bool.lazy_guard(is_wrong, fn() {
    fail_here(
      state,
      "expected "
        <> int.to_string(count)
        <> " elements on the stack for "
        <> what
        <> ", found "
        <> int.to_string(found),
    )
  })
  use #(entries, rest) <- result.try(taken(state, count, []))
  use Nil <- result.map(case state.is_open {
    True -> last_right(state, entries, types)
    False -> merged(state, entries, types, what, 0)
  })
  #(entries, rest)
}

fn merged(
  state: State,
  entries: List(Entry),
  types: List(ValueType),
  what: String,
  index: Int,
) -> Done(Nil) {
  case entries, types {
    [entry, ..entries], [type_, ..types] ->
      case fits(entry, type_) {
        True -> merged(state, entries, types, what, index + 1)
        False -> {
          let message =
            "type error in "
            <> what
            <> "["
            <> int.to_string(index)
            <> "] (expected "
            <> type_name(state.types, Some(type_))
            <> ", got "
            <> type_name(state.types, entry.type_)
            <> ")"
          // V8 has a short way for these, which says another place
          case what, entry.from {
            "constant expression", Place(code:, offset:)
              if code == 0x41 || code == 0xd0 || code == 0xd2
            -> Error(Problem(message:, offset: offset + 1))
            _, _ -> fail_here(state, message)
          }
        }
      }
    _, _ -> Ok(Nil)
  }
}

// the same where the code can't be reached, from the last one on
fn last_right(
  state: State,
  entries: List(Entry),
  types: List(ValueType),
) -> Done(Nil) {
  list.zip(entries, types)
  |> list.index_map(fn(pair, index) { #(pair.0, pair.1, index) })
  |> list.reverse
  |> list.try_each(fn(one) { is_right(state, one.0, one.1, one.2) })
}

fn emit(state: State, step: Step) -> State {
  case state.is_dead {
    True -> state
    False -> State(..state, steps: [step, ..state.steps])
  }
}

// works out the entries for which that holds, and puts them in their own places.
// An entry only ever reads the place it would have or higher ones, so going up from
// the bottom never writes over what another still needs, as long as those below that
// read a place go first
fn settle(state: State, scope: Scope, which: fn(Entry, Int) -> Bool) -> State {
  let #(stack, sets, _) =
    settled(state.stack, state.height - 1, scope.first, which, [])
  case sets {
    [] -> state
    _ -> {
      let state = State(..state, stack:)
      let state = list.fold(sets, state, emit)
      State(..state, highest: int.max(state.highest, state.height))
    }
  }
}

fn settled(
  stack: List(Entry),
  height: Int,
  first: Int,
  which: fn(Entry, Int) -> Bool,
  written: List(Int),
) -> #(List(Entry), List(Step), List(Int)) {
  case stack {
    [] -> #([], [], written)
    [entry, ..below] -> {
      let at = first + height
      let is_placed = entry.expression == code.Local(at)
      let goes =
        !is_placed && { which(entry, height) || reads_any(entry, written) }
      case goes {
        False -> {
          let #(below, sets, written) =
            settled(below, height - 1, first, which, written)
          #([entry, ..below], sets, written)
        }
        True -> {
          let #(below, sets, written) =
            settled(below, height - 1, first, which, [at, ..written])
          let set = code.Set(at:, value: entry.expression)
          let entry =
            Entry(
              ..entry,
              expression: code.Local(at),
              reads: [at],
              depends: nothing,
            )
          #([entry, ..below], list.append(sets, [set]), written)
        }
      }
    }
  }
}

fn reads_any(entry: Entry, places: List(Int)) -> Bool {
  case places {
    [] -> False
    [at] -> list.contains(entry.reads, at)
    _ -> list.any(entry.reads, list.contains(places, _))
  }
}

// before a step that changes what those depend on
fn settle_dependents(state: State, scope: Scope, on: Int) -> State {
  settle(state, scope, fn(entry, _) { int.bitwise_and(entry.depends, on) != 0 })
}

fn is_simple(expression: Expression) -> Bool {
  case expression {
    code.Const(_) | code.Local(_) -> True
    _ -> False
  }
}

fn is_constant(expression: Expression) -> Bool {
  case expression {
    code.Const(_) -> True
    _ -> False
  }
}

// before a block: nothing on the stack may depend on what happens in it, and its
// params have to be in their places
fn settle_for_block(state: State, scope: Scope, params: Int) -> State {
  let own = state.height - params
  use entry, height <- settle(state, scope)
  height >= own || !is_constant(entry.expression)
}

fn expressions(entries: List(Entry)) -> List(Expression) {
  list.map(entries, fn(entry) { entry.expression })
}

// --- blocks

fn block_type(state: State, scope: Scope) -> Done(#(FuncType, State)) {
  let types = scope.module.types
  case state.reader.bytes {
    <<0x40, bytes:bytes>> ->
      Ok(#(
        FuncType(params: [], results: []),
        State(..state, reader: Reader(..state.reader, bytes:)),
      ))
    <<1:1, _:7, _:bits>> | <<0:2, _:6, _:bits>> -> {
      use #(index, reader) <- result.try(signed(
        state.reader,
        33,
        "block type index",
      ))
      case types.function(types, index) {
        Some(signature) -> Ok(#(signature.type_, State(..state, reader:)))
        None ->
          fail(
            state.reader,
            "block type index "
              <> int.to_string(index)
              <> " is not a signature definition",
          )
      }
    }
    _ -> {
      use #(type_, reader) <- result.map(decode.value_type(
        state.reader,
        decode.names_of(types),
      ))
      #(FuncType(params: [], results: [type_]), State(..state, reader:))
    }
  }
}

fn start_block(
  state: State,
  scope: Scope,
  kind: Kind,
  type_: FuncType,
) -> Done(State) {
  let count = list.length(type_.params)
  let state = settle_for_block(state, scope, count)
  use #(entries, state) <- result.map(pop_all(state, type_.params))
  let frame =
    Frame(
      kind:,
      params: type_.params,
      results: type_.results,
      base: state.height,
      floor: state.height,
      before: state.steps,
      below: state.stack,
      was_dead: state.is_dead,
      was_open: state.is_open,
      unset: state.unset,
      start: state.now,
    )
  let state =
    State(..state, steps: [], is_open: False, frames: [frame, ..state.frames])
  list.zip(type_.params, entries)
  |> list.fold(state, fn(state, param) {
    State(..state, now: { param.1 }.from) |> push_placed(scope, param.0)
  })
}

// moves values to where a label wants them. Each goes to a place at or below the one
// it has, so the lowest goes first
fn moves(scope: Scope, entries: List(Entry), base: Int) -> List(Step) {
  entries
  |> list.index_map(fn(entry, at) {
    #(place(scope, base + at), entry.expression)
  })
  |> list.filter(fn(move) { move.1 != code.Local(move.0) })
  |> list.map(fn(move) { code.Set(at: move.0, value: move.1) })
}

// the values at the end of a block, and its steps with them in place
fn finish_arm(state: State, scope: Scope, frame: Frame) -> Done(State) {
  let what = case scope.is_constant {
    True -> "constant expression"
    False -> "fallthru"
  }
  use #(entries, state) <- result.map(pop_for(
    state,
    frame.results,
    what,
    is_end: True,
  ))
  // what one of them reads can be where a lower one goes, but not the other way
  let highest = frame.base + list.length(frame.results)
  let state = State(..state, highest: int.max(state.highest, highest))
  case state.frames {
    // the function itself
    [_] -> emit(state, code.Return(expressions(entries)))
    _ -> list.fold(moves(scope, entries, frame.base), state, emit)
  }
}

fn leave(
  state: State,
  scope: Scope,
  frame: Frame,
  step: Option(Step),
) -> State {
  let assert [_, ..frames] = state.frames
  let state =
    State(
      ..state,
      frames:,
      stack: frame.below,
      height: frame.base,
      steps: frame.before,
      is_dead: frame.was_dead,
      is_open: frame.was_open,
      unset: frame.unset,
      now: frame.start,
    )
  let state = case step {
    Some(step) -> emit(state, step)
    None -> state
  }
  list.fold(frame.results, state, fn(state, type_) {
    push_placed(state, scope, type_)
  })
}

// starts the next arm of an if or a try
fn next_arm(state: State, frame: Frame, kind: Kind) -> State {
  let assert [_, ..frames] = state.frames
  State(
    ..state,
    frames: [Frame(..frame, kind:), ..frames],
    stack: frame.below,
    height: frame.base,
    steps: [],
    is_dead: frame.was_dead,
    is_open: False,
    unset: frame.unset,
  )
}

fn end_block(state: State, scope: Scope) -> Done(State) {
  let assert [frame, ..outer] = state.frames
  use Nil <- result.try(case frame.kind {
    IfYes(..) -> without_else(state, frame)
    _ -> Ok(Nil)
  })
  let before = state.stack
  use state <- result.try(finish_arm(state, scope, frame))
  let steps = list.reverse(state.steps)
  let done = fn(step) { Ok(leave(state, scope, frame, Some(step))) }
  case frame.kind {
    Plain if outer == [] -> Ok(State(..state, frames: []))
    Plain -> done(code.Block(steps:))
    Looping(number:) -> {
      use state <- result.map(done(code.Loop(number:, steps:)))
      // its results are told by what made them, not by the loop
      let count = list.length(frame.results)
      State(..state, stack: made_by(state.stack, before, count))
    }
    IfYes(condition:) -> done(code.If(condition:, yes: steps, no: []))
    IfNo(condition:, yes:) -> done(code.If(condition:, yes:, no: steps))
    Trying -> done(code.Block(steps:))
    Handling(tried:, catches:, tag:, whole:) ->
      done(
        code.Block([
          code.Try(
            steps: tried,
            catches: list.reverse([
              handler(scope, frame, tag, whole, steps),
              ..catches
            ]),
          ),
        ]),
      )
    Table(catches:) -> done(code.Try(steps: [code.Block(steps:)], catches:))
  }
}

fn made_by(stack: List(Entry), before: List(Entry), count: Int) -> List(Entry) {
  case stack, before {
    [entry, ..stack], [Entry(from:, ..), ..before] if count > 0 -> [
      Entry(..entry, from:),
      ..made_by(stack, before, count - 1)
    ]
    _, _ -> stack
  }
}

// what goes into an `if` also has to do as what comes out
fn without_else(state: State, frame: Frame) -> Done(Nil) {
  let offset = frame.start.offset
  use <- bool.lazy_guard(
    list.length(frame.params) != list.length(frame.results),
    fn() {
      let message = "start-arity and end-arity of one-armed if must match"
      Error(Problem(message:, offset:))
    },
  )
  list.zip(frame.params, frame.results)
  |> list.index_map(fn(pair, index) { #(pair.0, pair.1, index) })
  |> list.try_each(fn(one) {
    let #(has, wanted, index) = one
    use <- bool.guard(
      has == wanted || module.is_subtype(has, of: wanted),
      Ok(Nil),
    )
    let message =
      "type error in merge["
      <> int.to_string(index)
      <> "] (expected "
      <> type_name(state.types, Some(wanted))
      <> ", got "
      <> type_name(state.types, Some(has))
      <> ")"
    Error(Problem(message:, offset:))
  })
}

fn handler(
  scope: Scope,
  frame: Frame,
  tag: Option(Int),
  whole: Int,
  steps: List(Step),
) -> Catch {
  let count =
    option.then(tag, tuple_array.get(_, scope.module.tags))
    |> option.map(fn(tag) { list.length(tag.type_.params) })
    |> option.unwrap(0)
  code.Catch(
    tag:,
    to: places(scope, frame.floor, count),
    whole: Some(whole),
    steps:,
  )
}

fn places(scope: Scope, from: Int, count: Int) -> List(Int) {
  list.index_map(list.repeat(Nil, count), fn(_nil, at) {
    place(scope, from + at)
  })
}

fn dead(state: State) -> State {
  let assert [frame, ..] = state.frames
  let drop = state.height - frame.floor
  State(
    ..state,
    stack: list.drop(state.stack, drop),
    height: frame.floor,
    is_dead: True,
    is_open: True,
  )
}

fn label(state: State, depth: Int) -> Done(#(Frame, List(ValueType))) {
  case list.drop(state.frames, depth) {
    [frame, ..] -> {
      let types = case frame.kind {
        Looping(..) -> frame.params
        _ -> frame.results
      }
      Ok(#(frame, types))
    }
    [] -> fail_after(state, "invalid branch depth: " <> int.to_string(depth))
  }
}

// the steps that take these values to a label
fn to_label(
  state: State,
  scope: Scope,
  entries: List(Entry),
  depth: Int,
  frame: Frame,
) -> List(Step) {
  case depth == list.length(state.frames) - 1 {
    True -> [code.Return(expressions(entries))]
    False ->
      list.append(moves(scope, entries, frame.base), [code.Branch(depth:)])
  }
}

// a label's values have to be in places that it knows of
fn with_room(state: State, frame: Frame, types: List(ValueType)) -> State {
  let highest = frame.base + list.length(types)
  State(..state, highest: int.max(state.highest, highest))
}

fn branch(state: State, scope: Scope, depth: Int) -> Done(State) {
  use #(frame, types) <- result.try(label(state, depth))
  let what = case state.now.code {
    0x0f -> "return"
    _ -> "branch"
  }
  use #(entries, state) <- result.map(pop_for(state, types, what, is_end: False))
  let state = settle_dependents(state, scope, can_fail)
  to_label(state, scope, entries, depth, frame)
  |> list.fold(with_room(state, frame, types), emit)
  |> dead
}

fn branch_if(
  state: State,
  scope: Scope,
  depth: Int,
  condition: Expression,
) -> Done(State) {
  use #(frame, types) <- result.try(label(state, depth))
  let count = list.length(types)
  let values = state.height - count
  // these are read again if it goes on
  let state =
    settle(state, scope, fn(entry, height) {
      int.bitwise_and(entry.depends, can_fail) != 0
      || { height >= values && !is_simple(entry.expression) }
    })
  use #(entries, state) <- result.map(pop_for(
    state,
    types,
    "branch",
    is_end: False,
  ))
  let steps = to_label(state, scope, entries, depth, frame)
  let state = with_room(state, frame, types)
  let state = case steps {
    [code.Branch(depth:)] -> emit(state, code.BranchIf(condition:, depth:))
    _ -> {
      // the `if` is a block too
      let yes =
        list.map(steps, fn(step) {
          case step {
            code.Branch(depth:) -> code.Branch(depth: depth + 1)
            _ -> step
          }
        })
      emit(state, code.If(condition:, yes:, no: []))
    }
  }
  list.fold(list.zip(entries, types), state, fn(state, pair) {
    push(state, Entry(..pair.0, type_: Some(pair.1)))
  })
}

fn branch_table(state: State, scope: Scope, index: Expression) -> Done(State) {
  use #(count, reader) <- result.try(u32(state.reader, "table count"))
  use <- bool.lazy_guard(count > bit_array.byte_size(reader.bytes), fn() {
    fail(state.reader, "br_table entry count too large")
  })
  use #(depths, reader) <- result.try(depths(state, reader, count + 1, []))
  let state = State(..state, reader:)
  let assert [last, ..] = list.reverse(depths)
  use #(_, types) <- result.try(label(state, last))
  let count = list.length(types)
  let values = state.height - count
  let state =
    settle(state, scope, fn(entry, height) {
      int.bitwise_and(entry.depends, can_fail) != 0
      || { height >= values && !is_simple(entry.expression) }
    })
  use #(targets, highest) <- result.map(
    list.try_fold(depths, #([], state.highest), fn(done, depth) {
      let #(targets, highest) = done
      use #(frame, types) <- result.try(label(state, depth))
      use <- bool.lazy_guard(list.length(types) != count, fn() {
        fail_after(
          state,
          "br_table: label arity inconsistent with previous arity "
            <> int.to_string(count),
        )
      })
      use #(entries, _) <- result.map(pop_for(
        state,
        types,
        "branch",
        is_end: False,
      ))
      let steps = to_label(state, scope, entries, depth, frame)
      #([steps, ..targets], int.max(highest, frame.base + count))
    }),
  )
  State(..state, highest:)
  |> emit(code.BranchTable(index:, targets: list.reverse(targets)))
  |> dead
}

fn depths(
  state: State,
  reader: Reader,
  count: Int,
  done: List(Int),
) -> Done(#(List(Int), Reader)) {
  use <- bool.guard(count == 0, Ok(#(list.reverse(done), reader)))
  use #(depth, rest) <- result.try(u32(reader, "branch depth"))
  use #(_frame, _types) <- result.try(label(State(..state, reader:), depth))
  depths(state, rest, count - 1, [depth, ..done])
}

// --- calls

fn call(
  state: State,
  scope: Scope,
  callee: Callee,
  signature: Signature,
) -> Done(State) {
  let type_ = signature.type_
  use #(arguments, state) <- result.map(pop_all(state, type_.params))
  let to = places(scope, state.height, list.length(type_.results))
  let state =
    settle(state, scope, fn(entry, _) {
      entry.depends != 0 || reads_any(entry, to)
    })
  let state =
    emit(state, code.Call(callee:, arguments: expressions(arguments), to:))
  list.fold(type_.results, state, fn(state, type_) {
    push_placed(state, scope, type_)
  })
}

fn tail_call(
  state: State,
  scope: Scope,
  callee: Callee,
  signature: Signature,
) -> Done(State) {
  let type_ = signature.type_
  let assert Ok(outermost) = list.last(state.frames)
  let fits =
    list.length(type_.results) == list.length(outermost.results)
    && list.all(list.zip(type_.results, outermost.results), fn(pair) {
      module.is_subtype(pair.0, of: pair.1)
    })
  use <- bool.lazy_guard(!fits, fn() {
    fail_here(state, "return_call: tail call type error")
  })
  use #(arguments, state) <- result.map(pop_all(state, type_.params))
  settle_dependents(state, scope, can_fail)
  |> emit(code.TailCall(callee:, arguments: expressions(arguments)))
  |> dead
}

fn with_index(
  state: State,
  items: TupleArray(a),
  what: String,
  then: fn(State, Int, a) -> Done(State),
) -> Done(State) {
  use #(index, reader) <- result.try(u32(state.reader, what <> " index"))
  case tuple_array.get(index, items) {
    Some(item) -> then(State(..state, reader:), index, item)
    None -> {
      let index = int.to_string(index)
      let size = int.to_string(tuple_array.size(items))
      fail(state.reader, case what {
        "function" -> "function index #" <> index <> " is out of bounds"
        "table" ->
          "table index "
          <> index
          <> " exceeds number of tables ("
          <> size
          <> ")"
        "global" -> "Invalid global index: " <> index
        "tag" -> "Invalid tag index: " <> index
        _ -> "invalid " <> what <> " index: " <> index
      })
    }
  }
}

fn with_signature(
  state: State,
  then: fn(State, Signature) -> Done(State),
) -> Done(State) {
  use #(index, reader) <- result.try(u32(state.reader, "signature index"))
  case types.function(state.types, index) {
    Some(signature) -> then(State(..state, reader:), signature)
    None ->
      fail(state.reader, "invalid signature index: " <> int.to_string(index))
  }
}

// --- instructions

fn instructions(state: State, scope: Scope) -> Done(State) {
  use #(code, reader) <- result.try(case state.reader.bytes {
    <<>> if scope.is_constant ->
      fail(state.reader, "constant expression is missing 'end'")
    <<>> -> fail(state.reader, "function body must end with \"end\" opcode")
    _ -> byte(state.reader)
  })
  let now = Place(code:, offset: decode.position(state.reader))
  let state = State(..state, reader:, now:)
  let is_out = scope.is_constant && !decode.is_constant(code)
  use <- bool.lazy_guard(is_out, fn() {
    case ops.name(code) {
      "unknown" -> unknown(state, code)
      name ->
        fail_here(
          state,
          "opcode " <> name <> " is not allowed in constant expressions",
        )
    }
  })
  use state <- result.try(instruction(state, scope, code))
  case state.frames {
    [] -> Ok(state)
    _ -> instructions(state, scope)
  }
}

fn instruction(state: State, scope: Scope, code: Int) -> Done(State) {
  case code {
    0x20 -> {
      use state, index, type_ <- with_index(state, scope.locals, "local")
      case set.contains(state.unset, index) {
        True ->
          fail(
            state.reader,
            "uninitialized non-defaultable local: " <> int.to_string(index),
          )
        False -> {
          let at = index + 2
          Ok(push_value(state, type_, code.Local(at:), [at], nothing))
        }
      }
    }
    0x21 | 0x22 -> {
      use state, index, type_ <- with_index(state, scope.locals, "local")
      use #(entry, state) <- result.map(pop(state, type_))
      let at = index + 2
      let state = set_local(state, scope, at, entry)
      let state = case set.contains(state.unset, index) {
        True -> State(..state, unset: set.delete(state.unset, index))
        False -> state
      }
      case code {
        0x21 -> state
        _ -> push_value(state, type_, code.Local(at:), [at], nothing)
      }
    }
    0x41 -> {
      use #(value, reader) <- result.map(signed(state.reader, 32, "i32.const"))
      let value = integer(int.bitwise_and(value, 0xffffffff))
      push_value(State(..state, reader:), I32, code.Const(value:), [], nothing)
    }
    0x42 -> {
      use #(value, reader) <- result.map(signed(state.reader, 64, "i64.const"))
      State(..state, reader:)
      |> push_value(I64, code.Const(integer(value)), [], nothing)
    }
    0x43 ->
      case state.reader.bytes {
        <<bits:32-little, bytes:bytes>> ->
          State(..state, reader: Reader(..state.reader, bytes:))
          |> push_value(F32, code.Const(f32_from_bits(bits)), [], nothing)
          |> Ok
        _ -> fail(state.reader, "expected 4 bytes, fell off end")
      }
    0x44 ->
      case state.reader.bytes {
        <<bits:64-little, bytes:bytes>> ->
          State(..state, reader: Reader(..state.reader, bytes:))
          |> push_value(F64, code.Const(f64_from_bits(bits)), [], nothing)
          |> Ok
        _ -> fail(state.reader, "expected 8 bytes, fell off end")
      }
    _ if code >= 0x28 && code <= 0x3e -> memory_access(state, scope, code)
    _ if code >= 0x45 && code <= 0xc4 ->
      case ops.numeric(code) {
        Some(shape) -> numeric(state, shape)
        None -> unknown(state, code)
      }
    _ -> other_instruction(state, scope, code)
  }
}

fn unknown(state: State, code: Int) -> Done(a) {
  fail_here(state, "Invalid opcode 0x" <> string.lowercase(int.to_base16(code)))
}

fn numeric(state: State, shape: ops.Shape) -> Done(State) {
  case shape {
    ops.Unary(op:, from:, to:) -> {
      use #(value, state) <- result.map(pop(state, from))
      let depends = int.bitwise_or(value.depends, failing(op))
      push_value(
        state,
        to,
        code.Unary(op:, value: value.expression),
        value.reads,
        depends,
      )
    }
    ops.Binary(op:, from:, to:) -> {
      use #(entries, state) <- result.map(pop_all(state, [from, from]))
      let assert [left, right] = entries
      let depends =
        int.bitwise_or(left.depends, right.depends)
        |> int.bitwise_or(failing(op))
      push_value(
        state,
        to,
        code.Binary(op:, left: left.expression, right: right.expression),
        both(left.reads, right.reads),
        depends,
      )
    }
  }
}

fn failing(op: Op) -> Int {
  case ops.can_fail(op) {
    True -> can_fail
    False -> nothing
  }
}

fn both(reads: List(Int), others: List(Int)) -> List(Int) {
  case reads, others {
    [], _ -> others
    _, [] -> reads
    [one], [other] if one == other -> reads
    _, _ -> list.append(reads, others)
  }
}

// a step that only just put a value in its place on the stack can put it in the local
// at once
fn set_local(state: State, scope: Scope, at: Int, entry: Entry) -> State {
  let can_fail = int.bitwise_and(entry.depends, can_fail)
  let settled =
    settle(state, scope, fn(below, _) {
      reads_any(below, [at]) || int.bitwise_and(below.depends, can_fail) != 0
    })
  let own = place(scope, state.height)
  let is_untouched = settled.steps == state.steps
  let plain = fn() { emit(settled, code.Set(at:, value: entry.expression)) }
  case entry.expression, state.steps {
    code.Local(from), [step, ..before]
      if from == own && is_untouched && !state.is_dead
    ->
      case step {
        code.Set(at: to, value:) if to == own ->
          State(..settled, steps: [code.Set(at:, value:), ..before])
        _ ->
          case redirected(step, own, at) {
            Some(step) -> State(..settled, steps: [step, ..before])
            None -> plain()
          }
      }
    _, _ -> plain()
  }
}

// the same with what it makes in another place
fn redirected(step: Step, own: Int, at: Int) -> Option(Step) {
  case step {
    code.Call(callee:, arguments:, to: [to]) if to == own ->
      Some(code.Call(callee:, arguments:, to: [at]))
    code.StructNew(to:, ..) if to == own -> Some(code.StructNew(..step, to: at))
    code.ArrayNew(to:, ..) if to == own -> Some(code.ArrayNew(..step, to: at))
    code.ArrayNewFixed(to:, ..) if to == own ->
      Some(code.ArrayNewFixed(..step, to: at))
    code.ArrayNewData(to:, ..) if to == own ->
      Some(code.ArrayNewData(..step, to: at))
    code.ArrayNewElements(to:, ..) if to == own ->
      Some(code.ArrayNewElements(..step, to: at))
    _ -> None
  }
}

fn address(limits: Limits, expression: Expression) -> Expression {
  case limits.is_64, expression {
    True, _ -> code.Unary(op: ops.Address64, value: expression)
    False, _ -> expression
  }
}

fn memory(state: State, scope: Scope, index: Int) -> Done(Limits) {
  case tuple_array.get(index, scope.module.memories) {
    Some(limits) if index == 0 -> Ok(limits)
    Some(_) -> fail(state.reader, "more than one memory isn't supported")
    None ->
      fail(
        state.reader,
        "memory index "
          <> int.to_string(index)
          <> " exceeds number of declared memories ("
          <> int.to_string(tuple_array.size(scope.module.memories))
          <> ")",
      )
  }
}

fn memory_access(state: State, scope: Scope, code: Int) -> Done(State) {
  let assert Some(#(op, type_, size)) = ops.memory(code)
  use #(flags, reader) <- result.try(u32(state.reader, "alignment"))
  use <- bool.lazy_guard(int.bitwise_and(flags, 32) != 0, fn() {
    fail(
      state.reader,
      "invalid memory ordering: acquire-release requires --experimental-wasm-acquire-release flag",
    )
  })
  let align = int.bitwise_and(flags, 31)
  use <- bool.lazy_guard(align > size || flags >= 128, fn() {
    fail(
      state.reader,
      "invalid alignment; expected maximum alignment is "
        <> int.to_string(size)
        <> ", actual alignment is "
        <> int.to_string(align),
    )
  })
  use #(index, reader) <- result.try(case flags >= 64 {
    True -> u32(reader, "memory index")
    False -> Ok(#(0, reader))
  })
  use limits <- result.try(memory(state, scope, index))
  use #(offset, reader) <- result.try(case limits.is_64 {
    True -> decode.u64(reader, "offset")
    False -> u32(reader, "offset")
  })
  let state = State(..state, reader:)
  let at = module.address_type(limits)
  case code < 0x36 {
    True -> {
      use #(from, state) <- result.map(pop(state, at))
      let loaded =
        code.Load(op:, offset:, address: address(limits, from.expression))
      push_value(
        state,
        type_,
        case op, type_ {
          // those give a number that may be negative
          ops.Load8S, I32 | ops.Load16S, I32 ->
            code.Unary(op: ops.I32WrapI64, value: loaded)
          _, _ -> loaded
        },
        from.reads,
        int.bitwise_or(from.depends, on_memory + can_fail),
      )
    }
    False -> {
      use #(entries, state) <- result.map(pop_all(state, [at, type_]))
      let assert [to, value] = entries
      let value = case op, type_ {
        // memory has words without a sign
        ops.Store32, I64 ->
          code.Unary(op: ops.I32WrapI64, value: value.expression)
        _, _ -> value.expression
      }
      settle_dependents(state, scope, on_memory + can_fail)
      |> emit(code.Store(
        op:,
        offset:,
        address: address(limits, to.expression),
        value:,
      ))
    }
  }
}

fn other_instruction(state: State, scope: Scope, code: Int) -> Done(State) {
  let module = scope.module
  case code {
    0x00 ->
      settle_dependents(state, scope, can_fail)
      |> emit(code.Unreachable)
      |> dead
      |> Ok
    0x01 -> Ok(state)
    0x02 -> {
      use #(type_, state) <- result.try(block_type(state, scope))
      start_block(state, scope, Plain, type_)
    }
    0x03 -> {
      use #(type_, state) <- result.try(block_type(state, scope))
      let number = state.loops + 1
      State(..state, loops: number)
      |> start_block(scope, Looping(number:), type_)
    }
    0x04 -> {
      use #(type_, state) <- result.try(block_type(state, scope))
      use #(condition, state) <- result.try(pop(state, I32))
      start_block(state, scope, IfYes(condition.expression), type_)
    }
    0x05 -> {
      let assert [frame, ..] = state.frames
      case frame.kind {
        IfYes(condition:) -> {
          use state <- result.map(finish_arm(state, scope, frame))
          let yes = list.reverse(state.steps)
          let state = next_arm(state, frame, IfNo(condition:, yes:))
          list.fold(frame.params, state, fn(state, type_) {
            push_placed(state, scope, type_)
          })
        }
        _ -> fail_here(state, "else does not match an if")
      }
    }
    0x06 -> {
      use state <- result.try(handled(state, Legacy))
      use #(type_, state) <- result.try(block_type(state, scope))
      start_block(state, scope, Trying, type_)
    }
    0x07 | 0x19 -> catch_arm(state, scope, code)
    0x18 -> hand_on(state, scope)
    0x08 -> {
      use state, tag, type_ <- with_index(state, module.tags, "tag")
      use #(values, state) <- result.map(pop_all(state, type_.type_.params))
      settle_dependents(state, scope, can_fail)
      |> emit(code.Throw(tag:, values: expressions(values)))
      |> dead
    }
    0x09 -> {
      use #(depth, reader) <- result.try(u32(state.reader, "branch depth"))
      let state = State(..state, reader:)
      use #(frame, _) <- result.try(label(state, depth))
      case frame.kind {
        Handling(whole:, ..) ->
          settle_dependents(state, scope, can_fail)
          |> emit(code.ThrowRef(code.Local(at: whole)))
          |> dead
          |> Ok
        _ -> fail_here(state, "rethrow not targeting catch or catch-all")
      }
    }
    0x0a -> {
      use state <- result.try(handled(state, Modern))
      use #(exception, state) <- result.map(pop(state, module.exn_ref))
      settle_dependents(state, scope, can_fail)
      |> emit(code.ThrowRef(exception.expression))
      |> dead
    }
    0x0b -> end_block(state, scope)
    0x0c -> {
      use #(depth, reader) <- result.try(u32(state.reader, "branch depth"))
      branch(State(..state, reader:), scope, depth)
    }
    0x0d -> {
      use #(depth, reader) <- result.try(u32(state.reader, "branch depth"))
      use #(condition, state) <- result.try(pop(State(..state, reader:), I32))
      branch_if(state, scope, depth, condition.expression)
    }
    0x0e -> {
      use #(index, state) <- result.try(pop(state, I32))
      branch_table(state, scope, index.expression)
    }
    0x0f -> branch(state, scope, list.length(state.frames) - 1)
    0x10 | 0x12 -> {
      use state, index, type_ <- with_index(state, module.functions, "function")
      case code {
        0x10 -> call(state, scope, code.Direct(index:), type_)
        _ -> tail_call(state, scope, code.Direct(index:), type_)
      }
    }
    0x11 | 0x13 -> {
      use state, type_ <- with_signature(state)
      use state, table, table_type <- with_index(state, module.tables, "table")
      use <- bool.lazy_guard(
        !module.is_subtype(table_type.element, of: module.func_ref),
        fn() {
          fail(
            state.reader,
            "call_indirect: immediate table is not of function type",
          )
        },
      )
      let wanted = module.address_type(table_type.limits)
      use #(index, state) <- result.try(pop(state, wanted))
      let index = address(table_type.limits, index.expression)
      let callee = code.InTable(table:, index:, type_: type_.defined)
      case code {
        0x11 -> call(state, scope, callee, type_)
        _ -> tail_call(state, scope, callee, type_)
      }
    }
    0x14 | 0x15 -> {
      use state, type_ <- with_signature(state)
      let wanted = Ref(nullable: True, heap: Of(type_.defined))
      use #(function, state) <- result.try(pop(state, wanted))
      let callee = code.Reference(function: function.expression)
      case code {
        0x14 -> call(state, scope, callee, type_)
        _ -> tail_call(state, scope, callee, type_)
      }
    }
    0x1a -> {
      use #(entry, state) <- result.map(pop_any(state))
      case int.bitwise_and(entry.depends, can_fail) {
        0 -> state
        _ ->
          settle_dependents(state, scope, can_fail)
          |> emit(code.Evaluate(entry.expression))
      }
    }
    0x1b -> select(state, scope, None)
    0x1c -> {
      use #(count, reader) <- result.try(u32(
        state.reader,
        "number of select types",
      ))
      use <- bool.lazy_guard(count != 1, fn() {
        fail(
          state.reader,
          "Invalid number of types. Select accepts exactly one type",
        )
      })
      use #(type_, reader) <- result.try(decode.value_type(
        reader,
        decode.names_of(module.types),
      ))
      select(State(..state, reader:), scope, Some(type_))
    }
    0x1f -> {
      use state <- result.try(handled(state, Modern))
      try_table(state, scope)
    }
    0x23 -> {
      use state, index, type_ <- with_index(state, module.globals, "global")
      use <- bool.lazy_guard(scope.is_constant && type_.is_mutable, fn() {
        fail_after(
          state,
          "mutable globals cannot be used in constant expressions",
        )
      })
      let depends = case type_.is_mutable {
        True -> on_globals
        False -> nothing
      }
      Ok(push_value(state, type_.value, code.GlobalGet(index:), [], depends))
    }
    0x24 -> {
      use state, index, type_ <- with_index(state, module.globals, "global")
      use <- bool.lazy_guard(!type_.is_mutable, fn() {
        fail(
          state.reader,
          "immutable global #" <> int.to_string(index) <> " cannot be assigned",
        )
      })
      use #(value, state) <- result.map(pop(state, type_.value))
      settle_dependents(state, scope, on_globals + can_fail)
      |> emit(code.GlobalSet(index:, value: value.expression))
    }
    0x25 -> {
      use state, table, type_ <- with_index(state, module.tables, "table")
      use #(index, state) <- result.map(pop(
        state,
        module.address_type(type_.limits),
      ))
      push_value(
        state,
        type_.element,
        code.TableGet(table:, index: address(type_.limits, index.expression)),
        index.reads,
        int.bitwise_or(index.depends, on_tables + can_fail),
      )
    }
    0x26 -> {
      use state, table, type_ <- with_index(state, module.tables, "table")
      let types = [module.address_type(type_.limits), type_.element]
      use #(entries, state) <- result.map(pop_all(state, types))
      let assert [index, value] = entries
      settle_dependents(state, scope, on_tables + can_fail)
      |> emit(code.TableSet(
        table:,
        index: address(type_.limits, index.expression),
        value: value.expression,
      ))
    }
    0x3f | 0x40 -> {
      use #(index, reader) <- result.try(u32(state.reader, "memory index"))
      use limits <- result.try(memory(state, scope, index))
      let type_ = module.address_type(limits)
      let state = State(..state, reader:)
      use <- bool.lazy_guard(code == 0x3f, fn() {
        Ok(push_value(state, type_, code.MemorySize, [], on_memory))
      })
      use #(by, state) <- result.map(pop(state, type_))
      let at = place(scope, state.height)
      settle(state, scope, fn(entry, _) {
        int.bitwise_and(entry.depends, on_memory + can_fail) != 0
        || reads_any(entry, [at])
      })
      |> emit(code.MemoryGrow(by: address(limits, by.expression), to: at))
      |> push_placed(scope, type_)
    }
    0xd0 -> {
      use #(heap, reader) <- result.map(decode.heap_type(
        state.reader,
        decode.names_of(module.types),
      ))
      let type_ = Ref(nullable: True, heap:)
      State(..state, reader:)
      |> push_value(type_, code.Const(null()), [], nothing)
    }
    0xd1 -> {
      use #(entry, state) <- result.try(pop_any(state))
      case entry.type_ {
        Some(I32) | Some(I64) | Some(F32) | Some(F64) | Some(V128) ->
          fail(state.reader, "ref.is_null[0] expected reference type")
        _ -> {
          let value = code.Unary(op: ops.RefIsNull, value: entry.expression)
          Ok(push_value(state, I32, value, entry.reads, entry.depends))
        }
      }
    }
    0xd2 -> {
      use state, index, type_ <- with_index(state, module.functions, "function")
      let is_declared = scope.is_constant || set.contains(scope.declared, index)
      use <- bool.lazy_guard(!is_declared, fn() {
        fail_after(
          state,
          "undeclared reference to function #" <> int.to_string(index),
        )
      })
      let type_ = Ref(nullable: False, heap: Of(type_.defined))
      Ok(push_value(state, type_, code.RefFunc(index:), [], nothing))
    }
    0xd3 -> {
      use #(other, state) <- result.try(pop_any(state))
      use #(one, state) <- result.try(pop_any(state))
      use Nil <- result.try(check_equal(state, one, 0))
      use Nil <- result.map(check_equal(state, other, 1))
      // they are integers or null
      push_value(
        state,
        I32,
        code.Binary(
          op: ops.I64Eq,
          left: one.expression,
          right: other.expression,
        ),
        both(one.reads, other.reads),
        int.bitwise_or(one.depends, other.depends),
      )
    }
    0xd4 -> {
      use #(entry, state) <- result.try(pop_any(state))
      case entry.type_ {
        Some(Ref(heap:, ..)) -> {
          let value = code.Unary(op: ops.RefAsNonNull, value: entry.expression)
          let type_ = Ref(nullable: False, heap:)
          let depends = int.bitwise_or(entry.depends, can_fail)
          Ok(push_value(state, type_, value, entry.reads, depends))
        }
        None -> Ok(push(state, entry))
        _ -> fail(state.reader, "ref.as_non_null[0] expected reference type")
      }
    }
    0xd5 | 0xd6 -> branch_on_null(state, scope, code == 0xd5)
    0xfc -> {
      use #(code, reader) <- result.try(u32(
        state.reader,
        "prefixed opcode index",
      ))
      let now = Place(code: 0xfc00 + code, offset: state.now.offset)
      let state = State(..state, reader:, now:)
      case ops.saturating(code) {
        Some(shape) -> numeric(state, shape)
        None -> bulk(state, scope, code)
      }
    }
    0xfd -> fail(state.reader, "Wasm SIMD unsupported")
    0xfe -> fail(state.reader, "atomic operations aren't supported")
    0xfb -> {
      use #(code, reader) <- result.try(u32(
        state.reader,
        "prefixed opcode index",
      ))
      let now = Place(code: 0xfb00 + code, offset: state.now.offset)
      let state = State(..state, reader:, now:)
      let is_allowed = !scope.is_constant || is_constant_gc(code)
      use <- bool.lazy_guard(!is_allowed, fn() {
        fail_here(
          state,
          "opcode "
            <> ops.name(now.code)
            <> " is not allowed in constant expressions",
        )
      })
      gc_instruction(state, scope, code)
    }
    _ -> unknown(state, code)
  }
}

fn select(state: State, scope: Scope, type_: Option(ValueType)) -> Done(State) {
  use #(entries, _) <- result.try(arguments(state, 3))
  let assert [yes, no, condition] = entries
  let found = type_ |> option.or(yes.type_) |> option.or(no.type_)
  use Nil <- result.try(case type_, found {
    None, Some(Ref(..)) ->
      fail_here(
        state,
        "select without type is restricted to number and simd types",
      )
    _, Some(type_) -> all_right(state, entries, [type_, type_, I32], 0)
    _, None -> is_right(state, condition, I32, 2)
  })
  // both are worked out, whichever it is
  use #(condition, state) <- result.try(pop_any(state))
  let state = settle_dependents(state, scope, can_fail)
  use #(no, state) <- result.try(pop_any(state))
  use #(yes, state) <- result.map(pop_any(state))
  push(
    state,
    Entry(
      type_: found,
      expression: code.Select(
        condition: condition.expression,
        yes: yes.expression,
        no: no.expression,
      ),
      reads: list.flatten([condition.reads, yes.reads, no.reads]),
      depends: int.bitwise_or(condition.depends, yes.depends)
        |> int.bitwise_or(no.depends),
      from: state.now,
    ),
  )
}

fn branch_on_null(state: State, scope: Scope, is_null: Bool) -> Done(State) {
  use #(depth, reader) <- result.try(u32(state.reader, "branch depth"))
  use #(_frame, _types) <- result.try(label(state, depth))
  use #(entry, state) <- result.try(pop_any(State(..state, reader:)))
  use heap <- result.try(case entry.type_ {
    Some(Ref(heap:, ..)) -> Ok(Some(heap))
    None -> Ok(None)
    _ -> fail(state.reader, "expected a reference type")
  })
  let type_ = option.map(heap, fn(heap) { Ref(nullable: False, heap:) })
  // it's read more than once
  let state =
    push(state, Entry(..entry, type_:))
    |> settle(scope, fn(_, height) { height == state.height })
  use #(entry, below) <- result.try(pop_any(state))
  let condition = code.Unary(op: ops.RefIsNull, value: entry.expression)
  case is_null {
    True -> {
      use state <- result.map(branch_if(below, scope, depth, condition))
      push(state, entry)
    }
    False -> {
      let condition = code.Unary(op: ops.I32Eqz, value: condition)
      use state <- result.try(branch_if(state, scope, depth, condition))
      use #(_, state) <- result.map(pop_any(state))
      state
    }
  }
}

// --- structs and arrays

fn is_constant_gc(code: Int) -> Bool {
  case code {
    0 | 1 | 6 | 7 | 8 | 26 | 27 | 28 -> True
    _ -> False
  }
}

fn gc_instruction(state: State, scope: Scope, code: Int) -> Done(State) {
  case code {
    0 | 1 -> {
      use state, index, type_, fields <- with_struct(state)
      let fields = tuple_array.to_list(fields)
      use #(values, state) <- result.map(case code {
        0 -> {
          let types =
            list.map(fields, fn(field) { module.unpacked(field.storage) })
          pop_all(state, types)
        }
        _ -> {
          use Nil <- result.map(all_default(state, index, fields, 0))
          #(list.map(fields, default_entry(state, _)), state)
        }
      })
      let packed =
        list.map2(fields, values, fn(field, value) {
          packed(field.storage, value.expression)
        })
      let can_trap = list.any(values, can_go_wrong)
      use to <- make(state, scope, type_, can_trap)
      code.StructNew(type_:, values: packed, to:)
    }
    2 | 3 | 4 -> {
      use state, index, type_, fields <- with_struct(state)
      use state, at, field <- with_field(state, fields)
      let Field(storage:, is_mutable:) = field
      let what = fn() {
        "Field " <> int.to_string(at) <> " of type " <> int.to_string(index)
      }
      use Nil <- result.try(is_read_right(state, storage, code - 2, what))
      let type_ = Ref(nullable: True, heap: Of(type_))
      use #(object, state) <- result.map(pop(state, type_))
      let read = code.StructGet(field: at, object: object.expression)
      let depends = case is_mutable {
        True -> on_objects
        False -> nothing
      }
      let depends =
        depends
        |> int.bitwise_or(object.depends)
        |> int.bitwise_or(of_null(object))
      push_value(
        state,
        module.unpacked(storage),
        extended(storage, code == 3, read),
        object.reads,
        depends,
      )
    }
    5 -> {
      use state, index, type_, fields <- with_struct(state)
      use state, at, field <- with_field(state, fields)
      use <- bool.lazy_guard(!field.is_mutable, fn() {
        fail_here(
          state,
          "struct.set: Field "
            <> int.to_string(at)
            <> " of type "
            <> int.to_string(index)
            <> " is immutable.",
        )
      })
      let types = [
        Ref(nullable: True, heap: Of(type_)),
        module.unpacked(field.storage),
      ]
      use #(entries, state) <- result.map(pop_all(state, types))
      let assert [object, value] = entries
      change(
        state,
        scope,
        code.StructSet(
          field: at,
          object: object.expression,
          value: packed(field.storage, value.expression),
        ),
      )
    }
    6 | 7 -> {
      use state, index, type_, field <- with_array(state)
      let storage = field.storage
      use #(value, size, state) <- result.map(case code {
        6 -> {
          let types = [module.unpacked(storage), I32]
          use #(entries, state) <- result.map(pop_all(state, types))
          let assert [value, size] = entries
          #(value, size, state)
        }
        _ -> {
          use <- bool.lazy_guard(!has_default(field), fn() {
            fail_here(
              state,
              "array.new_default: array type "
                <> int.to_string(index)
                <> " has non-defaultable element type "
                <> storage_name(state, storage),
            )
          })
          use #(size, state) <- result.map(pop(state, I32))
          #(default_entry(state, field), size, state)
        }
      })
      use to <- make(state, scope, type_, True)
      code.ArrayNew(
        type_:,
        kind: kind_of(storage),
        value: packed(storage, value.expression),
        size: size.expression,
        to:,
      )
    }
    8 -> {
      use state, _, type_, field <- with_array(state)
      use #(count, reader) <- result.try(u32(
        state.reader,
        "length for array.new_fixed",
      ))
      let state = State(..state, reader:)
      use <- bool.lazy_guard(count > most_fixed, fn() {
        fail_here(
          state,
          "Requested length "
            <> int.to_string(count)
            <> " for array.new_fixed too large, maximum is "
            <> int.to_string(most_fixed),
        )
      })
      let storage = field.storage
      let types = list.repeat(module.unpacked(storage), count)
      use #(values, state) <- result.map(pop_all(state, types))
      let packed =
        list.map(values, fn(value) { packed(storage, value.expression) })
      use to <- make(state, scope, type_, list.any(values, can_go_wrong))
      code.ArrayNewFixed(type_:, kind: kind_of(storage), values: packed, to:)
    }
    9 -> {
      use state, index, type_, field <- with_array(state)
      use #(data, state) <- result.try(data_index(state, scope.module))
      use Nil <- result.try(is_numeric(state, index, field))
      use #(entries, state) <- result.map(pop_all(state, [I32, I32]))
      let assert [from, size] = entries
      use to <- make(state, scope, type_, True)
      code.ArrayNewData(
        type_:,
        storage: field.storage,
        data:,
        from: from.expression,
        size: size.expression,
        to:,
      )
    }
    10 -> {
      use state, index, type_, field <- with_array(state)
      use state, elements <- with_elements(state, scope, index, field)
      use #(entries, state) <- result.map(pop_all(state, [I32, I32]))
      let assert [from, size] = entries
      use to <- make(state, scope, type_, True)
      code.ArrayNewElements(
        type_:,
        elements:,
        from: from.expression,
        size: size.expression,
        to:,
      )
    }
    11 | 12 | 13 -> {
      use state, index, type_, field <- with_array(state)
      let Field(storage:, is_mutable:) = field
      let what = fn() { "Array type " <> int.to_string(index) }
      use Nil <- result.try(is_read_right(state, storage, code - 11, what))
      let types = [Ref(nullable: True, heap: Of(type_)), I32]
      use #(entries, state) <- result.map(pop_all(state, types))
      let assert [array, at] = entries
      let read =
        code.ArrayGet(
          kind: kind_of(storage),
          array: array.expression,
          index: at.expression,
        )
      let depends = case is_mutable {
        True -> on_objects + can_fail
        False -> can_fail
      }
      push_value(
        state,
        module.unpacked(storage),
        extended(storage, code == 12, read),
        both(array.reads, at.reads),
        depends
          |> int.bitwise_or(array.depends)
          |> int.bitwise_or(at.depends),
      )
    }
    14 -> {
      use state, index, type_, field <- with_array(state)
      use Nil <- result.try(
        is_mutable(state, field, fn() {
          "array.set: Array type " <> int.to_string(index) <> " is immutable"
        }),
      )
      let storage = field.storage
      let array = Ref(nullable: True, heap: Of(type_))
      let types = [array, I32, module.unpacked(storage)]
      use #(entries, state) <- result.map(pop_all(state, types))
      let assert [array, at, value] = entries
      change(
        state,
        scope,
        code.ArraySet(
          kind: kind_of(storage),
          array: array.expression,
          index: at.expression,
          value: packed(storage, value.expression),
        ),
      )
    }
    15 -> {
      let wanted = Ref(nullable: True, heap: AnyArray)
      use #(array, state) <- result.map(pop(state, wanted))
      let length = code.ArrayLength(array: array.expression)
      let depends = int.bitwise_or(array.depends, of_null(array))
      push_value(state, I32, length, array.reads, depends)
    }
    16 -> {
      use state, index, type_, field <- with_array(state)
      use Nil <- result.try(
        is_mutable(state, field, fn() {
          "array.init: Array type #" <> int.to_string(index) <> " is immutable"
        }),
      )
      let storage = field.storage
      let array = Ref(nullable: True, heap: Of(type_))
      let types = [array, I32, module.unpacked(storage), I32]
      use #(entries, state) <- result.map(pop_all(state, types))
      let assert [array, at, value, size] = entries
      change(
        state,
        scope,
        code.ArrayFill(
          kind: kind_of(storage),
          array: array.expression,
          at: at.expression,
          value: packed(storage, value.expression),
          size: size.expression,
        ),
      )
    }
    17 -> array_copy(state, scope)
    18 -> {
      use state, index, type_, field <- with_array(state)
      use #(data, state) <- result.try(data_index(state, scope.module))
      use Nil <- result.try(
        is_mutable(state, field, fn() {
          "array.init_data can only be used with mutable arrays, found array type #"
          <> int.to_string(index)
          <> " instead"
        }),
      )
      use Nil <- result.try(is_numeric(state, index, field))
      use array, at, from, size <- initialised(state, scope, type_)
      let storage = field.storage
      code.ArrayInitData(storage:, data:, array:, at:, from:, size:)
    }
    19 -> {
      use state, index, type_, field <- with_array(state)
      use state, elements <- with_elements(state, scope, index, field)
      use Nil <- result.try(
        is_mutable(state, field, fn() {
          "array.init_elem can only be used with mutable arrays, found array type #"
          <> int.to_string(index)
          <> " instead"
        }),
      )
      use array, at, from, size <- initialised(state, scope, type_)
      code.ArrayInitElements(elements:, array:, at:, from:, size:)
    }
    20 | 21 | 22 | 23 -> cast(state, code)
    24 | 25 -> branch_on_cast(state, scope, code == 24)
    26 | 27 -> {
      let #(from, to) = case code {
        26 -> #(module.AnyExtern, module.Any)
        _ -> #(module.Any, module.AnyExtern)
      }
      use #(entry, state) <- result.map(pop(
        state,
        Ref(nullable: True, heap: from),
      ))
      let type_ = Ref(nullable: is_nullable(entry), heap: to)
      let value = case code {
        26 -> code.Unary(op: ops.AnyConvertExtern, value: entry.expression)
        _ -> entry.expression
      }
      push_value(state, type_, value, entry.reads, entry.depends)
    }
    28 -> {
      use #(entry, state) <- result.map(pop(state, I32))
      let value = code.Unary(op: ops.RefI31, value: entry.expression)
      let type_ = Ref(nullable: False, heap: module.I31)
      push_value(state, type_, value, entry.reads, entry.depends)
    }
    29 | 30 -> {
      let wanted = Ref(nullable: True, heap: module.I31)
      use #(entry, state) <- result.map(pop(state, wanted))
      let op = case code {
        29 -> ops.I31GetS
        _ -> ops.I31GetU
      }
      let value = code.Unary(op:, value: entry.expression)
      let depends = int.bitwise_or(entry.depends, of_null(entry))
      push_value(state, I32, value, entry.reads, depends)
    }
    _ -> unknown(state, state.now.code)
  }
}

const most_fixed = 10_000

fn with_struct(
  state: State,
  then: fn(State, Int, Defined, TupleArray(Field)) -> Done(State),
) -> Done(State) {
  use #(index, reader) <- result.try(u32(state.reader, "struct index"))
  case tuple_array.get(index, state.types) {
    Some(TypeDef(defined:, content: StructContent(fields:), ..)) ->
      then(State(..state, reader:), index, defined, fields)
    _ -> fail(state.reader, "invalid struct index: " <> int.to_string(index))
  }
}

fn with_field(
  state: State,
  fields: TupleArray(Field),
  then: fn(State, Int, Field) -> Done(State),
) -> Done(State) {
  use #(index, reader) <- result.try(u32(state.reader, "field index"))
  case tuple_array.get(index, fields) {
    Some(field) -> then(State(..state, reader:), index, field)
    None -> fail(state.reader, "invalid field index: " <> int.to_string(index))
  }
}

fn with_array(
  state: State,
  then: fn(State, Int, Defined, Field) -> Done(State),
) -> Done(State) {
  use #(index, reader) <- result.try(u32(state.reader, "array index"))
  case tuple_array.get(index, state.types) {
    Some(TypeDef(defined:, content: ArrayContent(field), ..)) ->
      then(State(..state, reader:), index, defined, field)
    _ -> fail(state.reader, "invalid array index: " <> int.to_string(index))
  }
}

// elements that can go into such an array
fn with_elements(
  state: State,
  scope: Scope,
  index: Int,
  field: Field,
  then: fn(State, Int) -> Done(State),
) -> Done(State) {
  use state, elements, segment <- with_index(
    state,
    scope.module.elements,
    "element segment",
  )
  let name = ops.name(state.now.code)
  case field.storage {
    Whole(Ref(..) as wanted) -> {
      let fits = module.is_subtype(segment.type_, of: wanted)
      use <- bool.lazy_guard(!fits, fn() {
        fail_here(
          state,
          name
            <> ": segment type "
            <> type_name(state.types, Some(segment.type_))
            <> " is not a subtype of array element type "
            <> type_name(state.types, Some(wanted)),
        )
      })
      then(state, elements)
    }
    _ ->
      fail_here(
        state,
        name
          <> " can only be used with reference-type arrays, found array type #"
          <> int.to_string(index)
          <> " instead",
      )
  }
}

fn is_numeric(state: State, index: Int, field: Field) -> Done(Nil) {
  case field.storage {
    Whole(Ref(..)) ->
      fail_here(
        state,
        ops.name(state.now.code)
          <> " can only be used with numeric-type arrays, found array type #"
          <> int.to_string(index)
          <> " instead",
      )
    _ -> Ok(Nil)
  }
}

fn is_mutable(
  state: State,
  field: Field,
  message: fn() -> String,
) -> Done(Nil) {
  case field.is_mutable {
    True -> Ok(Nil)
    False -> fail_here(state, message())
  }
}

// `way` is 0 for the instruction that reads something whole
fn is_read_right(
  state: State,
  storage: Storage,
  way: Int,
  what: fn() -> String,
) -> Done(Nil) {
  let plain = case state.now.code {
    code if code < 0xfb05 -> "struct.get"
    _ -> "array.get"
  }
  let problem = case storage, way {
    Whole(_), 0 -> None
    Whole(_), _ -> Some(#("non-packed", "Use " <> plain <> " instead."))
    Packed8, 0 | Packed16, 0 -> {
      let instead = "Use " <> plain <> "_s or " <> plain <> "_u instead."
      Some(#("packed", instead))
    }
    Packed8, _ | Packed16, _ -> None
  }
  case problem {
    None -> Ok(Nil)
    Some(#(kind, instead)) ->
      fail_here(
        state,
        ops.name(state.now.code)
          <> ": "
          <> what()
          <> " has "
          <> kind
          <> " type "
          <> storage_name(state, storage)
          <> ". "
          <> instead,
      )
  }
}

fn storage_name(state: State, storage: Storage) -> String {
  case storage {
    Packed8 -> "i8"
    Packed16 -> "i16"
    Whole(type_) -> type_name(state.types, Some(type_))
  }
}

fn kind_of(storage: Storage) -> code.Elements {
  case storage {
    Packed8 -> code.Bytes
    Packed16 -> code.Shorts
    Whole(Ref(..)) -> code.References
    Whole(_) -> code.Numbers
  }
}

// what a field keeps of a value
fn packed(storage: Storage, value: Expression) -> Expression {
  let masked = fn(mask) {
    case value {
      code.Const(number) ->
        code.Const(integer(int.bitwise_and(as_integer(number), mask)))
      _ ->
        code.Binary(
          op: ops.I32And,
          left: value,
          right: code.Const(integer(mask)),
        )
    }
  }
  case storage {
    Whole(_) -> value
    Packed8 -> masked(0xff)
    Packed16 -> masked(0xffff)
  }
}

@external(erlang, "spark_wasm_numbers_ffi", "integer")
fn as_integer(value: Value) -> Int

fn extended(
  storage: Storage,
  is_signed: Bool,
  value: Expression,
) -> Expression {
  case storage, is_signed {
    Packed8, True -> code.Unary(op: ops.I32Extend8S, value:)
    Packed16, True -> code.Unary(op: ops.I32Extend16S, value:)
    _, _ -> value
  }
}

fn has_default(field: Field) -> Bool {
  module.has_default(module.unpacked(field.storage))
}

fn all_default(
  state: State,
  index: Int,
  fields: List(Field),
  at: Int,
) -> Done(Nil) {
  case fields {
    [] -> Ok(Nil)
    [field, ..fields] ->
      case has_default(field) {
        True -> all_default(state, index, fields, at + 1)
        False ->
          fail_here(
            state,
            "struct.new_default: struct type "
              <> int.to_string(index)
              <> " has field "
              <> int.to_string(at)
              <> " of non-defaultable type "
              <> storage_name(state, field.storage),
          )
      }
  }
}

fn default_entry(state: State, field: Field) -> Entry {
  let type_ = module.unpacked(field.storage)
  let expression = code.Const(default(type_))
  Entry(Some(type_), expression, [], nothing, state.now)
}

fn can_go_wrong(entry: Entry) -> Bool {
  int.bitwise_and(entry.depends, can_fail) != 0
}

fn is_nullable(entry: Entry) -> Bool {
  case entry.type_ {
    Some(Ref(nullable:, ..)) -> nullable
    _ -> False
  }
}

// reading from null is what can be wrong
fn of_null(entry: Entry) -> Int {
  case is_nullable(entry) {
    True -> can_fail
    False -> nothing
  }
}

// a new object goes to a place at once, where what collects garbage finds it
fn make(
  state: State,
  scope: Scope,
  type_: Defined,
  can_trap: Bool,
  step: fn(Int) -> Step,
) -> State {
  let at = place(scope, state.height)
  settle(state, scope, fn(entry, _) {
    { can_trap && can_go_wrong(entry) } || reads_any(entry, [at])
  })
  |> emit(step(at))
  |> push_placed(scope, Ref(nullable: False, heap: Of(type_)))
}

fn change(state: State, scope: Scope, step: Step) -> State {
  settle_dependents(state, scope, on_objects + can_fail) |> emit(step)
}

fn initialised(
  state: State,
  scope: Scope,
  type_: Defined,
  step: fn(Expression, Expression, Expression, Expression) -> Step,
) -> Done(State) {
  let types = [Ref(nullable: True, heap: Of(type_)), I32, I32, I32]
  use #(entries, state) <- result.map(pop_all(state, types))
  let assert [array, at, from, size] = expressions(entries)
  change(state, scope, step(array, at, from, size))
}

fn array_copy(state: State, scope: Scope) -> Done(State) {
  use state, index, type_, field <- with_array(state)
  use state, from_index, from_type, from_field <- with_array(state)
  let name = int.to_string
  use Nil <- result.try(
    is_mutable(state, field, fn() {
      "array.copy: immediate destination array type #"
      <> name(index)
      <> " is immutable"
    }),
  )
  let fits = case from_field.storage, field.storage {
    Whole(from), Whole(to) -> module.is_subtype(from, of: to)
    from, to -> from == to
  }
  use <- bool.lazy_guard(!fits, fn() {
    fail_here(
      state,
      "array.copy: source array's #"
        <> name(from_index)
        <> " element type is not a subtype of destination array's #"
        <> name(index)
        <> " element type",
    )
  })
  let array = Ref(nullable: True, heap: Of(type_))
  let from = Ref(nullable: True, heap: Of(from_type))
  use #(entries, state) <- result.map(
    pop_all(state, [array, I32, from, I32, I32]),
  )
  let assert [array, at, from_array, from, size] = expressions(entries)
  let kind = kind_of(field.storage)
  change(
    state,
    scope,
    code.ArrayCopy(kind:, array:, at:, from_array:, from:, size:),
  )
}

// whether it is something that ref.eq takes
fn check_equal(state: State, entry: Entry, index: Int) -> Done(Nil) {
  use <- bool.guard(fits(entry, Ref(nullable: True, heap: module.Eq)), Ok(Nil))
  fail_here(
    state,
    "ref.eq["
      <> int.to_string(index)
      <> "] expected either eqref or (ref null shared eq), found "
      <> ops.name(entry.from.code)
      <> " of type "
      <> type_name(state.types, entry.type_),
  )
}

// --- casts

fn cast(state: State, code: Int) -> Done(State) {
  let names = decode.names_of(state.types)
  use #(heap, reader) <- result.try(decode.heap_type(state.reader, names))
  let state = State(..state, reader:)
  let to = Ref(nullable: code == 21 || code == 23, heap:)
  use #(entry, state) <- result.try(pop_any(state))
  let is_related = case entry.type_ {
    Some(Ref(heap: from, ..)) -> module.top(from) == module.top(heap)
    Some(_) -> False
    None -> True
  }
  use <- bool.lazy_guard(!is_related, fn() {
    let message =
      "Invalid types for "
      <> ops.name(state.now.code)
      <> ": "
      <> ops.name(entry.from.code)
      <> " of type "
      <> type_name(state.types, entry.type_)
      <> " has to be in the same reference type hierarchy as "
      <> type_name(state.types, Some(to))
    Error(Problem(message:, offset: entry.from.offset))
  })
  let wanted = test_for(entry, to)
  let value = entry.expression
  Ok(case code >= 22, fits(entry, to) {
    // nothing to find out
    True, True -> push_value(state, to, value, entry.reads, entry.depends)
    True, False -> {
      let depends = int.bitwise_or(entry.depends, can_fail)
      push_value(state, to, code.Cast(wanted:, value:), entry.reads, depends)
    }
    False, _ ->
      push_value(
        state,
        I32,
        code.IsA(wanted:, value:),
        entry.reads,
        entry.depends,
      )
  })
}

// what there is to find out about a value of a type that is known
fn test_for(entry: Entry, to: ValueType) -> code.Test {
  let assert Ref(nullable:, heap:) = to
  let is_known =
    fits(Entry(..entry, type_: option.map(entry.type_, non_null)), to)
  let heap = case is_known {
    True -> module.top(heap)
    False -> heap
  }
  code.Test(heap:, nullable:)
}

fn non_null(type_: ValueType) -> ValueType {
  case type_ {
    Ref(heap:, ..) -> Ref(nullable: False, heap:)
    _ -> type_
  }
}

fn branch_on_cast(state: State, scope: Scope, on_success: Bool) -> Done(State) {
  use #(flags, reader) <- result.try(byte(state.reader))
  use <- bool.lazy_guard(flags > 3, fn() {
    fail(state.reader, "invalid br_on_cast flags " <> int.to_string(flags))
  })
  use #(depth, reader) <- result.try(u32(reader, "branch depth"))
  let depth_at =
    State(
      ..state,
      reader: Reader(..state.reader, bytes: {
        let assert <<_, bytes:bytes>> = state.reader.bytes
        bytes
      }),
    )
  use #(_frame, types) <- result.try(label_at(depth_at, depth))
  let names = decode.names_of(state.types)
  use #(from, reader) <- result.try(decode.heap_type(reader, names))
  use #(to, reader) <- result.try(decode.heap_type(reader, names))
  let state = State(..state, reader:)
  let from = Ref(nullable: int.bitwise_and(flags, 1) != 0, heap: from)
  let to = Ref(nullable: int.bitwise_and(flags, 2) != 0, heap: to)
  let name = ops.name(state.now.code)
  use <- bool.lazy_guard(!module.is_subtype(to, of: from), fn() {
    fail_here(
      state,
      "invalid types for "
        <> name
        <> ": "
        <> type_name(state.types, Some(to))
        <> " is not a subtype of "
        <> type_name(state.types, Some(from)),
    )
  })
  use <- bool.lazy_guard(types == [], fn() {
    fail_here(state, name <> " must target a branch of arity at least 1")
  })
  use #(entry, state) <- result.try(pop(state, from))
  // null goes where the type it's cast to has it
  let other = case to, from {
    Ref(nullable: True, ..), Ref(heap:, ..) -> Ref(nullable: False, heap:)
    _, _ -> from
  }
  let #(there, here) = case on_success {
    True -> #(to, other)
    False -> #(other, to)
  }
  // it's read more than once
  let state =
    push(state, Entry(..entry, type_: Some(there)))
    |> settle(scope, fn(below, height) {
      height == state.height || can_go_wrong(below)
    })
  use #(placed, _) <- result.try(pop_any(state))
  let wanted = test_for(entry, to)
  let condition = code.IsA(wanted:, value: placed.expression)
  let condition = case on_success {
    True -> condition
    False -> code.Unary(op: ops.I32Eqz, value: condition)
  }
  use state <- result.try(branch_if(state, scope, depth, condition))
  use #(_, state) <- result.map(pop_any(state))
  push(state, Entry(..placed, type_: Some(here)))
}

// with where the reader is, if there's no such label
fn label_at(state: State, depth: Int) -> Done(#(Frame, List(ValueType))) {
  label(state, depth)
  |> result.map_error(fn(problem) {
    Problem(..problem, offset: decode.position(state.reader))
  })
}

fn bulk(state: State, scope: Scope, code: Int) -> Done(State) {
  let module = scope.module
  let of_three = fn(state, first, second, third, on, step) {
    use #(entries, state) <- result.map(pop_all(state, [first, second, third]))
    let assert [to, from, size] = entries
    settle_dependents(state, scope, on + can_fail)
    |> emit(step(to.expression, from.expression, size.expression))
  }
  case code {
    8 -> {
      use <- bool.lazy_guard(module.data_count == None, fn() {
        fail(state.reader, "data count section required")
      })
      use #(data, state) <- result.try(data_index(state, module))
      use #(index, reader) <- result.try(u32(state.reader, "memory index"))
      use limits <- result.try(memory(state, scope, index))
      let state = State(..state, reader:)
      use to, from, size <- of_three(
        state,
        module.address_type(limits),
        I32,
        I32,
        on_memory,
      )
      code.MemoryInit(data:, to: address(limits, to), from:, size:)
    }
    9 -> {
      use #(data, state) <- result.map(data_index(state, module))
      emit(state, code.DataDrop(data:))
    }
    10 -> {
      use #(index, reader) <- result.try(u32(state.reader, "memory index"))
      use limits <- result.try(memory(state, scope, index))
      use #(index, reader) <- result.try(u32(reader, "memory index"))
      use _limits <- result.try(memory(state, scope, index))
      let state = State(..state, reader:)
      let type_ = module.address_type(limits)
      use to, from, size <- of_three(state, type_, type_, type_, on_memory)
      code.MemoryCopy(
        to: address(limits, to),
        from: address(limits, from),
        size: address(limits, size),
      )
    }
    11 -> {
      use #(index, reader) <- result.try(u32(state.reader, "memory index"))
      use limits <- result.try(memory(state, scope, index))
      let state = State(..state, reader:)
      let type_ = module.address_type(limits)
      use to, byte, size <- of_three(state, type_, I32, type_, on_memory)
      code.MemoryFill(
        at: address(limits, to),
        byte:,
        size: address(limits, size),
      )
    }
    12 -> {
      use state, elements, segment <- with_index(
        state,
        module.elements,
        "element segment",
      )
      use state, table, type_ <- with_index(state, module.tables, "table")
      use <- bool.lazy_guard(
        !module.is_subtype(segment.type_, of: type_.element),
        fn() { fail(state.reader, "table.init: type mismatch") },
      )
      use to, from, size <- of_three(
        state,
        module.address_type(type_.limits),
        I32,
        I32,
        on_tables,
      )
      let to = address(type_.limits, to)
      code.TableInit(table:, elements:, to:, from:, size:)
    }
    13 -> {
      use state, elements, _ <- with_index(
        state,
        module.elements,
        "element segment",
      )
      Ok(emit(state, code.ElementsDrop(elements:)))
    }
    14 -> {
      use state, table, type_ <- with_index(state, module.tables, "table")
      use state, from_table, from_type <- with_index(
        state,
        module.tables,
        "table",
      )
      use <- bool.lazy_guard(
        !module.is_subtype(from_type.element, of: type_.element),
        fn() { fail(state.reader, "table.copy: type mismatch") },
      )
      let to_size = module.address_type(type_.limits)
      let from_size = module.address_type(from_type.limits)
      let both = case to_size == I64 && from_size == I64 {
        True -> I64
        False -> I32
      }
      use to, from, size <- of_three(state, to_size, from_size, both, on_tables)
      code.TableCopy(
        table:,
        from_table:,
        to: address(type_.limits, to),
        from: address(from_type.limits, from),
        size:,
      )
    }
    15 -> {
      use state, table, type_ <- with_index(state, module.tables, "table")
      let count = module.address_type(type_.limits)
      use #(entries, state) <- result.map(
        pop_all(state, [type_.element, count]),
      )
      let assert [value, by] = entries
      let at = place(scope, state.height)
      settle(state, scope, fn(entry, _) {
        int.bitwise_and(entry.depends, on_tables + can_fail) != 0
        || reads_any(entry, [at])
      })
      |> emit(code.TableGrow(
        table:,
        by: address(type_.limits, by.expression),
        value: value.expression,
        to: at,
      ))
      |> push_placed(scope, count)
    }
    16 -> {
      use state, table, type_ <- with_index(state, module.tables, "table")
      let count = module.address_type(type_.limits)
      Ok(push_value(state, count, code.TableSize(table:), [], on_tables))
    }
    17 -> {
      use state, table, type_ <- with_index(state, module.tables, "table")
      let count = module.address_type(type_.limits)
      use at, value, size <- of_three(
        state,
        count,
        type_.element,
        count,
        on_tables,
      )
      code.TableFill(
        table:,
        at: address(type_.limits, at),
        value:,
        size: address(type_.limits, size),
      )
    }
    _ ->
      fail_here(
        state,
        "invalid numeric opcode: 0xfc" <> string.lowercase(int.to_base16(code)),
      )
  }
}

// the data comes after the code, so how much there is was said before
fn data_index(state: State, module: Module) -> Done(#(Int, State)) {
  use #(index, reader) <- result.try(u32(state.reader, "data segment index"))
  let count = option.unwrap(module.data_count, 0)
  case index < count {
    True -> Ok(#(index, State(..state, reader:)))
    False ->
      fail(state.reader, "invalid data segment index: " <> int.to_string(index))
  }
}

// --- exceptions

fn handled(state: State, handling: Handling) -> Done(State) {
  use <- bool.lazy_guard(
    state.handling != NoHandling && state.handling != handling,
    fn() {
      fail_here(
        state,
        "module uses a mix of legacy and new exception handling instructions",
      )
    },
  )
  Ok(State(..state, handling:))
}

fn catch_arm(state: State, scope: Scope, code: Int) -> Done(State) {
  let assert [frame, ..] = state.frames
  use #(tag, types, state) <- result.try(case code {
    0x07 -> {
      use #(tag, reader) <- result.try(u32(state.reader, "tag index"))
      case tuple_array.get(tag, scope.module.tags) {
        Some(signature) ->
          Ok(#(Some(tag), signature.type_.params, State(..state, reader:)))
        None -> fail(state.reader, "Invalid tag index: " <> int.to_string(tag))
      }
    }
    _ -> Ok(#(None, [], state))
  })
  use #(tried, catches) <- result.try(case frame.kind {
    Trying -> Ok(#(None, []))
    Handling(tried:, catches:, tag: Some(tag), whole:) -> {
      use state <- result.map(finish_arm(state, scope, frame))
      let steps = list.reverse(state.steps)
      let catches = [handler(scope, frame, Some(tag), whole, steps), ..catches]
      #(Some(tried), catches)
    }
    Handling(..) -> fail_here(state, "catch-all already present for try")
    _ if code == 0x19 -> fail_here(state, "catch-all does not match a try")
    _ -> fail_here(state, "catch does not match a try")
  })
  use state <- result.map(finish_arm(state, scope, frame))
  let tried = option.lazy_unwrap(tried, fn() { list.reverse(state.steps) })
  // the exception itself is between the results and the stack of the handler
  let count = list.length(frame.results)
  let floor = frame.base + count + 1
  let whole = place(scope, frame.base + count)
  let frame = Frame(..frame, floor:)
  let state = next_arm(state, frame, Handling(tried:, catches:, tag:, whole:))
  let state = State(..state, highest: int.max(state.highest, floor))
  let fillers =
    list.map(places(scope, frame.base, count + 1), fn(at) {
      Entry(None, code.Local(at:), [at], nothing, state.now)
    })
  let state = list.fold(fillers, state, push)
  list.fold(types, state, fn(state, type_) { push_placed(state, scope, type_) })
}

// a try whose handlers are those of a block around it
fn hand_on(state: State, scope: Scope) -> Done(State) {
  let assert [frame, ..] = state.frames
  use #(depth, reader) <- result.try(u32(state.reader, "branch depth"))
  use <- bool.lazy_guard(depth >= list.length(state.frames) - 1, fn() {
    fail(state.reader, "invalid branch depth: " <> int.to_string(depth))
  })
  use <- bool.lazy_guard(frame.kind != Trying, fn() {
    fail_here(state, "delegate does not match a try")
  })
  use state <- result.map(finish_arm(State(..state, reader:), scope, frame))
  let steps = list.reverse(state.steps)
  let step =
    code.Block([
      code.Try(steps:, catches: [code.Delegate(depth: depth + 1)]),
    ])
  leave(state, scope, frame, Some(step))
}

fn try_table(state: State, scope: Scope) -> Done(State) {
  use #(type_, state) <- result.try(block_type(state, scope))
  use #(count, reader) <- result.try(u32(state.reader, "catch handler count"))
  let state = State(..state, reader:)
  // these are read outside of the block, with its params gone
  use #(_, outside) <- result.try(pop_all(state, type_.params))
  use #(catches, outside) <- result.try(clauses(outside, scope, count, []))
  State(..state, reader: outside.reader, highest: outside.highest)
  |> start_block(scope, Table(catches:), type_)
}

fn clauses(
  state: State,
  scope: Scope,
  count: Int,
  done: List(Catch),
) -> Done(#(List(Catch), State)) {
  use <- bool.guard(count == 0, Ok(#(list.reverse(done), state)))
  use #(kind, reader) <- result.try(byte(state.reader))
  use <- bool.lazy_guard(kind > 3, fn() {
    fail(state.reader, "invalid catch kind in try table")
  })
  use #(tag, params, reader) <- result.try(case kind < 2 {
    False -> Ok(#(None, [], reader))
    True -> {
      use #(tag, after) <- result.try(u32(reader, "tag index"))
      case tuple_array.get(tag, scope.module.tags) {
        Some(signature) -> Ok(#(Some(tag), signature.type_.params, after))
        None -> fail(reader, "Invalid tag index: " <> int.to_string(tag))
      }
    }
  })
  use #(depth, reader) <- result.try(u32(reader, "branch depth"))
  let state = State(..state, reader:)
  use #(frame, types) <- result.try(label(state, depth))
  let has_whole = kind == 1 || kind == 3
  let found = case has_whole {
    True -> list.append(params, [Ref(nullable: False, heap: module.AnyExn)])
    False -> params
  }
  let fits =
    list.length(found) == list.length(types)
    && list.all(list.zip(found, types), fn(pair) {
      module.is_subtype(pair.0, of: pair.1)
    })
  use <- bool.lazy_guard(!fits, fn() {
    fail(state.reader, "catch: type mismatch with its label")
  })
  // one that leaves the function takes its values along, and any other finds them
  // in its label's places. This is inside the try, which has no label of its own yet
  let is_return = depth == list.length(state.frames) - 1
  let base = case is_return {
    True -> state.height
    False -> frame.base
  }
  let state = with_room(state, Frame(..frame, base:), types)
  let to = places(scope, base, list.length(params))
  let whole = case has_whole {
    True -> Some(place(scope, base + list.length(params)))
    False -> None
  }
  let steps = case is_return {
    True -> {
      let values = list.map(places(scope, base, list.length(types)), code.Local)
      [code.Return(values)]
    }
    False -> [code.Branch(depth:)]
  }
  clauses(state, scope, count - 1, [
    code.Catch(tag:, to:, whole:, steps:),
    ..done
  ])
}
