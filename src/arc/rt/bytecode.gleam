import arc/bytecode/lazy
import arc/bytecode/lexical.{
  type CodeKind, type LexicalSlots, TrimmedLexicalSlots,
}
import arc/bytecode/line_table.{type LineTable}
import arc/bytecode/opcode.{type Op, type Pc, type TryKind}
import arc/internal/tuple_array.{type TupleArray}
import arc/rt/wire.{type JsVal}
import gleam/int
import gleam/list
import gleam/option.{type Option}

/// where a sloppy direct eval puts its vars
pub type VarEnvKind {
  GlobalVarEnv
  FrameVarEnv
}

pub type FnFlags {
  FnFlags(
    is_constructor: Bool,
    is_class_constructor: Bool,
    is_derived_constructor: Bool,
    is_arrow: Bool,
    is_generator: Bool,
    is_async: Bool,
    is_strict: Bool,
  )
}

pub const function_sloppy =
  FnFlags(
    is_constructor: True,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: False,
    is_strict: False,
  )

pub const function_strict =
  FnFlags(
    is_constructor: True,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: False,
    is_strict: True,
  )

pub const method_sloppy =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: False,
    is_strict: False,
  )

pub const method_strict =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: False,
    is_strict: True,
  )

pub const arrow_sloppy =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: True,
    is_generator: False,
    is_async: False,
    is_strict: False,
  )

pub const arrow_strict =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: True,
    is_generator: False,
    is_async: False,
    is_strict: True,
  )

pub const async_arrow_sloppy =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: True,
    is_generator: False,
    is_async: True,
    is_strict: False,
  )

pub const async_arrow_strict =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: True,
    is_generator: False,
    is_async: True,
    is_strict: True,
  )

pub const async_function_sloppy =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: True,
    is_strict: False,
  )

pub const async_function_strict =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: True,
    is_strict: True,
  )

pub const generator_sloppy =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: True,
    is_async: False,
    is_strict: False,
  )

pub const generator_strict =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: True,
    is_async: False,
    is_strict: True,
  )

pub const async_generator_sloppy =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: True,
    is_async: True,
    is_strict: False,
  )

pub const async_generator_strict =
  FnFlags(
    is_constructor: False,
    is_class_constructor: False,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: True,
    is_async: True,
    is_strict: True,
  )

pub const class_constructor =
  FnFlags(
    is_constructor: True,
    is_class_constructor: True,
    is_derived_constructor: False,
    is_arrow: False,
    is_generator: False,
    is_async: False,
    is_strict: True,
  )

pub const derived_class_constructor =
  FnFlags(
    is_constructor: True,
    is_class_constructor: True,
    is_derived_constructor: True,
    is_arrow: False,
    is_generator: False,
    is_async: False,
    is_strict: True,
  )

// the shared constant for these flags
pub fn flags(
  is_constructor is_constructor: Bool,
  is_class_constructor is_class_constructor: Bool,
  is_derived_constructor is_derived_constructor: Bool,
  is_arrow is_arrow: Bool,
  is_generator is_generator: Bool,
  is_async is_async: Bool,
  is_strict is_strict: Bool,
) -> FnFlags {
  case
    is_constructor,
    is_class_constructor,
    is_derived_constructor,
    is_arrow,
    is_generator,
    is_async,
    is_strict
  {
    True, False, False, False, False, False, False -> function_sloppy
    True, False, False, False, False, False, True -> function_strict
    False, False, False, False, False, False, False -> method_sloppy
    False, False, False, False, False, False, True -> method_strict
    False, False, False, True, False, False, False -> arrow_sloppy
    False, False, False, True, False, False, True -> arrow_strict
    False, False, False, True, False, True, False -> async_arrow_sloppy
    False, False, False, True, False, True, True -> async_arrow_strict
    False, False, False, False, False, True, False -> async_function_sloppy
    False, False, False, False, False, True, True -> async_function_strict
    False, False, False, False, True, False, False -> generator_sloppy
    False, False, False, False, True, False, True -> generator_strict
    False, False, False, False, True, True, False -> async_generator_sloppy
    False, False, False, False, True, True, True -> async_generator_strict
    True, True, False, False, False, False, True -> class_constructor
    True, True, True, False, False, False, True -> derived_class_constructor
    _, _, _, _, _, _, _ ->
      FnFlags(
        is_constructor:,
        is_class_constructor:,
        is_derived_constructor:,
        is_arrow:,
        is_generator:,
        is_async:,
        is_strict:,
      )
  }
}

pub fn line_at(template: FuncTemplate, pc: Int) -> Int {
  line_table.at(pc, template.lines)
}

pub type FuncTemplate {
  FuncTemplate(
    name: Option(String),
    arity: Int,
    // §15.1.5 the length property value
    length: Int,
    local_count: Int,
    bytecode: TupleArray(Op),
    // source line per pc, for error.stack
    lines: LineTable,
    functions: TupleArray(FuncTemplate),
    // for each captured value, in env order, the local it has in the parent
    env_descriptors: List(Int),
    is_strict: Bool,
    is_arrow: Bool,
    is_derived_constructor: Bool,
    is_generator: Bool,
    is_async: Bool,
    is_constructor: Bool,
    is_class_constructor: Bool,
    // only for functions containing direct eval
    eval_var_env: Option(VarEnvKind),
    lexical: LexicalSlots,
    code_kind: CodeKind,
    regs: Regs,
    // how many of the first captures sit together in a tuple of their own,
    // which is then the first thing captured; 0 when none do
    nested_captures: Int,
    // the ops as closures; empty until the function first runs
    code: TupleArray(Code),
    // what the function's threaded form is remembered under; 0 for nothing
    id: Int,
  )
}

/// the same template in less memory, for the process that will keep it
@external(erlang, "arc_rt_bytecode_ffi", "shared")
pub fn shared(template: FuncTemplate) -> FuncTemplate

// one op and all that follows it, see arc_interp_thread_ffi
pub type Code

pub fn is_threaded(template: FuncTemplate) -> Bool {
  tuple_array.size(template.code) > 0
}

/// whether this stands in for a function that compiles on its first call
pub fn is_stub(template: FuncTemplate) -> Bool {
  case tuple_array.element(1, template.bytecode) {
    opcode.CompileSelf -> True
    _ -> False
  }
}

/// what a function can tell about a call to it
pub type CallView {
  // `arguments` is how many of them, counted from the first
  CallView(this: Bool, arguments: Int)
}

pub const full_view = CallView(this: True, arguments: 65_536)

pub fn call_view(template: FuncTemplate) -> CallView {
  let this = case template.lexical {
    TrimmedLexicalSlots(keeps_this: False, ..) -> False
    _ -> !template.is_arrow
  }
  let reaches_all =
    is_stub(template)
    || template.is_generator
    || template.is_async
    || option.is_some(template.eval_var_env)
    || list.any(tuple_array.to_list(template.bytecode), takes_all_arguments)
  case reaches_all {
    True -> CallView(..full_view, this:)
    False -> CallView(this:, arguments: template.arity)
  }
}

fn takes_all_arguments(op: Op) -> Bool {
  case op {
    opcode.CreateArguments(..)
    | opcode.ApplyArguments(..)
    | opcode.CreateRestArray(..)
    | opcode.ListOfArguments -> True
    _ -> False
  }
}

/// the template as plain data again
pub fn unthreaded(template: FuncTemplate) -> FuncTemplate {
  FuncTemplate(..template, code: tuple_array.from_list([]))
}

// an erlang tuple of captured values, starting with a run of callee locals
pub type EnvTuple

@external(erlang, "erlang", "list_to_tuple")
pub fn env_from_list(values: List(JsVal)) -> EnvTuple

/// what a closure of `template` holds, given every value it captures in order
pub fn env_for(template: FuncTemplate, values: List(JsVal)) -> EnvTuple {
  nest_env(values, template.nested_captures)
}

@external(erlang, "arc_rt_env_ffi", "nest")
fn nest_env(values: List(JsVal), nested: Int) -> EnvTuple

/// how many locals a group of them holds
pub const group_size = 32

/// the slots a child captures from `parent`, which it names as they were
/// before the parent's frame was trimmed
pub fn capture_slots(parent: FuncTemplate, slots: List(Int)) -> List(Int) {
  case tuple_array.element(1, parent.bytecode) {
    opcode.GroupLocals(from:, ..) -> {
      // past the end of the frame, where captures find the grouped ones
      let nested = int.max(parent.nested_captures - 1, 0)
      use slot <- list.flat_map(slots)
      case slot < from {
        True -> trimmed_slots(parent, [slot])
        False -> [slot - from + parent.local_count + nested]
      }
    }
    _ -> trimmed_slots(parent, slots)
  }
}

fn trimmed_slots(parent: FuncTemplate, slots: List(Int)) -> List(Int) {
  case parent.lexical {
    lexical.TrimmedLexicalSlots(..) -> {
      let flat =
        lexical.map_slots(parent.lexical, fn(base) {
          base + int.max(parent.nested_captures - 1, 0)
        })
      list.map(slots, lexical.trimmed_slot(flat, _))
    }
    _ -> slots
  }
}

pub type TryFrame {
  TryFrame(catch_target: Int, stack_depth: Int, kind: TryKind(Pc))
}

pub type ParkedAt {
  // first sent value is not delivered
  ParkedStart
  ParkedOp
  // §27.5.3.8 step 7.c.v
  ParkedDelegateReturn
  // §27.5.3.8 step 7.c.iii.2
  ParkedReturnValue
  // §27.5.3.8 step 7.b.iii
  ParkedDelegateClose
}

pub type SuspendedFrame {
  SuspendedFrame(
    template: FuncTemplate,
    pc: Int,
    locals: TupleArray(JsVal),
    stack: List(JsVal),
    try_stack: List(TryFrame),
    eval_env: Option(JsVal),
    parked: ParkedAt,
    call_args: List(JsVal),
    realm: Int,
    unit_id: Int,
  )
}

// positions of the hot locals threaded code passes along as arguments
pub type Regs {
  NoRegs
  Regs(a: Int, b: Int, c: Int, d: Int, e: Int, f: Int, g: Int, h: Int)
}

// in Regs, past the slots that were picked
pub const no_register = 0

// a negative retpc makes Ret return the value under it
pub const return_retpc = -1

@external(erlang, "erlang", "tuple_size")
fn env_size(env: EnvTuple) -> Int

@external(erlang, "erlang", "element")
fn env_record(index: Int, env: EnvTuple) -> BitArray

/// the name and length a function object is born with. A closure of a
/// function not yet compiled has them in the record it captures last, since
/// its template is one many functions share
pub fn birth_name_and_length(
  template: FuncTemplate,
  env: EnvTuple,
) -> #(String, Int) {
  let recorded = case is_stub(template) {
    True -> lazy.unpack(env_record(env_size(env), env)) |> option.from_result
    False -> option.None
  }
  case template.name, recorded {
    // named since, at run time
    option.Some(name), option.Some(function) -> #(name, function.length)
    option.None, option.Some(function) -> #(
      option.unwrap(function.name, ""),
      function.length,
    )
    name, option.None -> #(option.unwrap(name, ""), template.length)
  }
}
