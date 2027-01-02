import arc/bytecode/lexical
import arc/bytecode/line_table
import arc/bytecode/opcode.{type IrOp}
import arc/bytecode/packed_ops
import arc/compiler/assemble
import arc/compiler/grouped_locals
import arc/compiler/registers
import arc/compiler/scope.{type ScopeId}
import arc/internal/tuple_array
import arc/parser/ast
import arc/rt/bytecode.{type FuncTemplate, FuncTemplate}
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

/// the code of a function or of a whole unit, and what its frame has to hold
pub type FunctionCode {
  FunctionCode(
    scope_id: ScopeId,
    name: Option(String),
    arity: Int,
    length: Int,
    // newest first
    code: List(IrOp),
    // the functions in it, first to last
    children: List(FuncTemplate),
    // with the scratch slots
    local_count: Int,
    // how many captures sit together in a tuple instead of in slots
    nested_captures: Int,
    // which of its own lexical slots the code reads
    lexical_read: lexical.LexicalRefs,
    // for each closure of a waiting function, the slots it captures
    lent: List(List(Int)),
    is_strict: Bool,
    is_arrow: Bool,
    is_derived_constructor: Bool,
    is_generator: Bool,
    is_async: Bool,
    is_constructor: Bool,
    is_class_constructor: Bool,
    references_arguments: Bool,
    code_kind: lexical.CodeKind,
  )
}

pub type Stub {
  Stub(
    // the captured values and the function's record
    env_size: Int,
    is_strict: Bool,
    is_arrow: Bool,
    is_generator: Bool,
    is_async: Bool,
    is_constructor: Bool,
    code_kind: lexical.CodeKind,
  )
}

pub fn of_unit(
  top: FunctionCode,
  tree: scope.ScopeTree,
  // whether the direct evals in it run as such
  evals_see_it evals_see_it: Bool,
  use_registers use_registers: Bool,
) -> FuncTemplate {
  let info = scope.function_info(tree, scope.root_scope_id)
  let has_direct_eval = evals_see_it && info.contains_direct_eval
  template_of(
    top,
    info,
    [],
    has_direct_eval:,
    use_registers: use_registers && !has_direct_eval,
    trims: False,
  )
}

fn template_of(
  function: FunctionCode,
  info: scope.FunctionInfo,
  env_descriptors: List(Int),
  has_direct_eval has_direct_eval: Bool,
  use_registers use_registers: Bool,
  // whether calls are all that lay the frame out and look into it
  trims trims: Bool,
) -> FuncTemplate {
  let functions = function.children
  let nested_captures = function.nested_captures
  // where a slot went, if it is still a slot
  let moved = fn(slot) {
    case nested_captures {
      0 -> slot
      nested if slot < nested -> panic as "nested capture taken for a slot"
      nested -> slot - nested + 1
    }
  }
  let captured =
    list.map(functions, fn(child) { child.env_descriptors })
    |> list.append(function.lent)
    |> list.flatten
    |> list.filter(fn(slot) { slot >= nested_captures })
  let lexical = lexical.map_slots(info.lexical, moved)
  let lexical = case trims {
    True -> trimmed(lexical, function.lexical_read, list.map(captured, moved))
    False -> lexical
  }
  let index = fn(slot) { lexical.trimmed_slot(lexical, moved(slot)) }
  let grouped = {
    use <- bool.guard(!trims || !use_registers, None)
    let from =
      list.length(env_descriptors)
      + lexical.owned_slot_count(info.lexical)
      + function.arity
    grouped_locals.group(
      function.code,
      from:,
      before: index(from),
      count: function.local_count,
      captured:,
    )
  }
  let #(code, local_count, index) = case grouped {
    None -> #(function.code, index(function.local_count), index)
    Some(#(code, layout)) -> #(code, layout.local_count, fn(slot) {
      case slot < layout.from {
        True -> index(slot)
        False -> grouped_locals.placed(layout, slot)
      }
    })
  }
  let position = fn(slot) { index(slot) + 1 }
  let slots =
    assemble.Slots(
      nested: nested_captures,
      position: case grouped {
        None -> positions(lexical, nested_captures)
        Some(_) -> position
      },
      size: local_count,
    )
  let assemble.Assembled(ops:, lines:, uses:) = assemble.assemble(code, slots)
  let regs = case use_registers {
    True ->
      registers.assign_regs(uses, local_count, list.map(captured, position))
    False -> bytecode.NoRegs
  }
  FuncTemplate(
    name: function.name,
    arity: function.arity,
    length: function.length,
    local_count:,
    bytecode: packed_ops.from_list(ops),
    lines:,
    functions: tuple_array.from_list(functions),
    env_descriptors:,
    is_strict: function.is_strict,
    is_arrow: function.is_arrow,
    is_derived_constructor: function.is_derived_constructor,
    is_generator: function.is_generator,
    is_async: function.is_async,
    is_constructor: function.is_constructor,
    is_class_constructor: function.is_class_constructor,
    has_direct_eval:,
    lexical:,
    code_kind: function.code_kind,
    regs:,
    nested_captures:,
    code: tuple_array.from_list([]),
    id: 0,
    text: info.text,
  )
}

// where the frame has the slots behind the nested captures, counted from 1
fn positions(lexical: lexical.LexicalSlots, nested: Int) -> fn(Int) -> Int {
  let skipped = int.max(nested - 1, 0)
  let moved = fn(slot) {
    case slot < nested {
      True -> panic as "nested capture taken for a slot"
      False -> slot - skipped + 1
    }
  }
  case lexical {
    lexical.TrimmedLexicalSlots(base:, keeps_this:) -> {
      let last = base + 1
      let gone = case keeps_this {
        True -> lexical.owned_lexical_slot_count - 1
        False -> lexical.owned_lexical_slot_count
      }
      fn(slot) {
        case moved(slot) {
          at if at > last -> at - gone
          at -> at
        }
      }
    }
    _ -> moved
  }
}

// every call fills the lexical slots in, and most code never reads them
fn trimmed(
  slots: lexical.LexicalSlots,
  read: lexical.LexicalRefs,
  captured: List(Int),
) -> lexical.LexicalSlots {
  case slots {
    lexical.OwnedLexicalSlots(base:) -> {
      let needs = fn(ref) {
        lexical.refs_get(read, ref)
        || list.contains(captured, base + lexical.ref_offset(ref))
      }
      case
        needs(lexical.ActiveFuncRef)
        || needs(lexical.HomeObjectRef)
        || needs(lexical.NewTargetRef)
      {
        True -> slots
        False ->
          lexical.TrimmedLexicalSlots(base:, keeps_this: needs(lexical.ThisRef))
      }
    }
    _ -> slots
  }
}

pub fn of_function(
  function: FunctionCode,
  tree: scope.ScopeTree,
  parent: scope.FunctionInfo,
) -> FuncTemplate {
  let info = scope.function_info(tree, function.scope_id)
  let env_descriptors =
    list.map(info.captures, fn(c) { c.parent_slot })
    |> list.append(scope.lexical_capture_parent_slots(info, parent))
  template_of(
    function,
    info,
    env_descriptors,
    has_direct_eval: info.contains_direct_eval,
    use_registers: !info.eval_in_subtree,
    trims: !info.eval_in_subtree && !function.is_derived_constructor,
  )
}

/// closures of a lazy function of one kind start with this template, whose
/// body only compiles itself. Each holds env_size captures, the last being the
/// function's record, then the four lexical slots, so the first call finds the
/// function object there whatever the real layout is
pub fn of_stub(stub: Stub) -> FuncTemplate {
  let Stub(
    env_size:,
    is_strict:,
    is_arrow:,
    is_generator:,
    is_async:,
    is_constructor:,
    code_kind:,
  ) = stub
  FuncTemplate(
    name: None,
    arity: 0,
    length: 0,
    local_count: env_size + lexical.owned_lexical_slot_count,
    bytecode: packed_ops.from_list([
      opcode.CompileSelf,
      opcode.Return,
    ]),
    lines: line_table.from_list([0, 0]),
    functions: tuple_array.from_list([]),
    env_descriptors: [],
    is_strict:,
    is_arrow:,
    is_derived_constructor: False,
    is_generator:,
    is_async:,
    is_constructor:,
    is_class_constructor: False,
    has_direct_eval: False,
    lexical: lexical.OwnedLexicalSlots(base: env_size),
    code_kind:,
    regs: bytecode.NoRegs,
    nested_captures: 0,
    code: tuple_array.from_list([]),
    id: 0,
    // it is with the syntax that its closure's record names
    text: ast.no_span,
  )
}
