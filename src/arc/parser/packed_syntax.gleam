//// The syntax of functions left for their first calls, packed in one binary for
//// each script or module. The parser packs a function when it gets to its end,
//// and its first call compiles it from that, so no text is parsed twice.

import arc/bytecode/lexical
import arc/compiler/scope.{type BindingKind, type FnSource, type ScopeId}
import arc/compiler/scope_analysis.{type Inside}
import arc/compiler/scope_builder.{
  type RawFunctionInfo, type RawScope, type ScopeBuilder, AssignRef, NameRef,
  RawBinding, RawFunctionInfo, RawScope, ScopeBuilder,
}
import arc/parser/ast
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set

/// the functions packed so far
pub opaque type Packer {
  Packer(functions: List(BitArray), size: Int, names: Names)
}

// the number of every name and string that came up
type Names

/// a function read back, with its scopes under an empty root
pub type Unpacked {
  Unpacked(
    form: scope.FnForm,
    // whether the code around it is strict
    strict: Bool,
    function: ast.FunctionLiteral,
    // every outer name that it or a function inside it uses, in order
    free: List(String),
    scopes: ScopeBuilder,
  )
}

// arc_packed_syntax_ffi packs these and the nodes in a function, all of which it
// has in its tables. One that is new or changed has to be changed there too

type PackedFunction {
  PackedFunction(
    outline: Outline,
    function: ast.FunctionLiteral,
    facts: List(Fact),
    inside: List(ScopeNode),
  )
}

// all that the code around a function has to know of it
type Outline {
  Outline(
    // its form, flags and lexical refs in one number
    info: Int,
    free: List(String),
  )
}

// A scope's id was given out after that of the one around it, and `by` is how
// far it is from that
type ScopeNode {
  ScopeNode(
    // `by` above the flags
    by_and_flags: Int,
    kind: scope.ScopeKind,
    facts: List(Fact),
    inside: List(ScopeNode),
  )
  // the scope of a function packed at `at`
  WaitingScope(by: Int, at: Int)
}

// what the parser noted about a scope
type Fact {
  DeclaredVar(name: String)
  DeclaredParam(name: String)
  DeclaredLet(name: String)
  DeclaredConst(name: String)
  DeclaredFnName(name: String)
  // ahead of any use of it
  EarlyLet(name: String)
  EarlyConst(name: String)
  Shims(count: Int)
  Reads(name: String)
  Written(name: String, order_stamp: ScopeId)
  // these are about the function that the scope is
  Lexical(refs: Int)
  // where its text is, counted from the start of the packed function's
  TextAt(from: Int, size: Int)
  Hoisted(block: ScopeId, name: String)
}

// the flags of a scope
const strict_flag = 1

const var_boundary_flag = 2

const simple_catch_flag = 4

const declaration_flag = 8

const arrow_flag = 16

const derived_flag = 32

const above_flags = 64

// where the parts of an outline's info are, above its form
const strict_around = 4

const first_flag = 8

const first_lexical = 512

pub fn new() -> Packer {
  // the first four bytes will say where the table of names is
  Packer(functions: [], size: 4, names: no_names())
}

/// Packs the function `fn_id`, whose parse has just ended, and says where in the
/// binary it is. `scopes` still has all that is inside it.
pub fn add(
  packer: Packer,
  source: FnSource,
  text: ast.Span,
  function: ast.FunctionLiteral,
  scopes: ScopeBuilder,
  fn_id: ScopeId,
  inside: Inside,
) -> #(Packer, Int) {
  let text_start = ast.span_start(text)
  let within =
    Within(
      scopes:,
      inside:,
      top: fn_id,
      text_start:,
      reads_arguments: False,
      writes: dict.new(),
    )
  let raw = scope_builder.scope_at(scopes, fn_id)
  let info = scope_builder.fn_info_at(scopes, fn_id)
  let outline =
    Outline(
      info: form_number(source.form)
        + flag(source.strict, strict_around)
        + { scope_flags(raw) + function_flags(info) }
        * first_flag
        + lexical_number(scope_analysis.lexical_refs(inside))
        * first_lexical,
      free: scope_analysis.outer_names(inside),
    )
  let within = within_function(within, fn_id)
  let facts = scope_facts(within, raw, hoisted(within, info))
  let inside = nodes_inside(within, fn_id)
  let #(packed, names) =
    PackedFunction(outline:, function:, facts:, inside:)
    |> pack(text_start, ast.span_end(text) - text_start, packer.names)
  let at = packer.size
  #(
    Packer(
      functions: [packed, ..packer.functions],
      size: at + bit_array.byte_size(packed),
      names:,
    ),
    at,
  )
}

/// all of them in one binary, or None when there are none
pub fn finish(packer: Packer) -> Option(BitArray) {
  case packer.functions {
    [] -> None
    functions -> Some(joined(functions, packer.size, packer.names))
  }
}

/// reads back the function at `at`
pub fn unpack(packed: BitArray, at: Int) -> Unpacked {
  let PackedFunction(outline:, function:, facts:, inside:) =
    unpack_function(packed, at)
  let Outline(info:, free:) = outline
  let root = scope.root_scope_id
  let #(raw, scopes) =
    scope_builder.init(scope.Script)
    |> open_waiting(outline, root + 1, outer: root)
  let scopes =
    close_scope(packed, raw, scopes, facts, inside)
    |> set_children(root, [root + 1])
    |> move_texts(text(packed, at), of: root + 1)
  Unpacked(
    form: numbered_form(int.bitwise_and(info, strict_around - 1)),
    strict: int.bitwise_and(info, strict_around) != 0,
    function:,
    free:,
    scopes:,
  )
}

// gives the function `top`, which was packed, its text, and those inside it
// theirs, which are counted from where that starts
fn move_texts(read: ScopeBuilder, text: ast.Span, of top: ScopeId) {
  let start = ast.span_start(text)
  let functions = {
    use id, info <- dict.map_values(read.functions)
    let text = case info.text == ast.no_span {
      _ if id == top -> text
      True -> ast.no_span
      False -> ast.move_span(info.text, by: start)
    }
    RawFunctionInfo(..info, text:)
  }
  ScopeBuilder(..read, functions:)
}

/// where the text of the function at `at` is
@external(erlang, "arc_packed_syntax_ffi", "text")
pub fn text(packed: BitArray, at: Int) -> ast.Span

/// how many bytes the function at `at` takes
@external(erlang, "arc_packed_syntax_ffi", "size")
pub fn size(packed: BitArray, at: Int) -> Int

@external(erlang, "arc_packed_syntax_ffi", "no_names")
fn no_names() -> Names

@external(erlang, "arc_packed_syntax_ffi", "pack")
fn pack(
  function: PackedFunction,
  text_start: Int,
  text_size: Int,
  names: Names,
) -> #(BitArray, Names)

@external(erlang, "arc_packed_syntax_ffi", "joined")
fn joined(functions: List(BitArray), size: Int, names: Names) -> BitArray

@external(erlang, "arc_packed_syntax_ffi", "outline")
fn outline_at(packed: BitArray, at: Int) -> Outline

@external(erlang, "arc_packed_syntax_ffi", "unpack")
fn unpack_function(packed: BitArray, at: Int) -> PackedFunction

// the function being packed, and what is known of the one around a scope
type Within {
  Within(
    scopes: ScopeBuilder,
    inside: Inside,
    top: ScopeId,
    // where the text of the function being packed starts
    text_start: Int,
    reads_arguments: Bool,
    // the latest write to each name that a function in it captures
    writes: Dict(scope_analysis.Declared, ScopeId),
  )
}

fn within_function(within: Within, id: ScopeId) -> Within {
  Within(
    ..within,
    reads_arguments: scope_analysis.reads_arguments(within.inside, id),
    writes: scope_analysis.captured_writes(within.inside, id),
  )
}

fn nodes_inside(within: Within, id: ScopeId) -> List(ScopeNode) {
  use inner <- list.map(scope_builder.children_newest_first(within.scopes, id))
  let raw = scope_builder.scope_at(within.scopes, inner)
  let node = fn(within, flags, facts) {
    ScopeNode(
      by_and_flags: { inner - id } * above_flags + scope_flags(raw) + flags,
      kind: raw.kind,
      facts: scope_facts(within, raw, facts),
      inside: nodes_inside(within, inner),
    )
  }
  use <- bool.lazy_guard(!scope.is_function_kind(raw.kind), fn() {
    node(within, 0, [])
  })
  let info = scope_builder.fn_info_at(within.scopes, inner)
  case info.packed_at {
    Some(at) -> WaitingScope(by: inner - id, at:)
    None ->
      node(
        within_function(within, inner),
        function_flags(info),
        function_facts(within, info, inner),
      )
  }
}

fn scope_flags(raw: RawScope) -> Int {
  flag(raw.is_strict, strict_flag)
  + flag(raw.is_var_boundary, var_boundary_flag)
  + flag(raw.catch_param_simple, simple_catch_flag)
  + flag(raw.source_tag == scope_builder.FnDeclSource, declaration_flag)
}

fn function_flags(info: RawFunctionInfo) -> Int {
  flag(info.is_arrow, arrow_flag)
  + flag(info.is_derived_constructor, derived_flag)
}

fn flag(on: Bool, flag: Int) -> Int {
  case on {
    True -> flag
    False -> 0
  }
}

// puts what is noted about the scope itself ahead of `facts`
fn scope_facts(within: Within, raw: RawScope, facts: List(Fact)) -> List(Fact) {
  use <- bool.guard(dict.is_empty(raw.bindings), facts)
  let facts = case
    within.reads_arguments && dict.has_key(raw.bindings, "arguments")
  {
    True -> [Reads("arguments"), ..facts]
    False -> facts
  }
  let declared =
    dict.to_list(raw.bindings)
    |> list.sort(fn(a, b) { int.compare(a.1.decl_order, b.1.decl_order) })
    // the shims come first, and how many there are says what they are
    |> list.drop(raw.non_simple_shim_count)
  let facts = case dict.is_empty(within.writes) {
    True -> facts
    False -> {
      use facts, #(name, _) <- list.fold(declared, facts)
      case dict.get(within.writes, #(raw.id, name)) {
        Ok(stamp) -> [Written(name, moved(stamp, within.top)), ..facts]
        Error(Nil) -> facts
      }
    }
  }
  let facts = {
    use facts, #(name, binding) <- list.fold_right(declared, facts)
    let early = set.contains(raw.declared_before_use, name)
    [declared_fact(name, binding.kind, early), ..facts]
  }
  case raw.non_simple_shim_count {
    0 -> facts
    count -> [Shims(count), ..facts]
  }
}

fn declared_fact(name: String, kind: BindingKind, early: Bool) -> Fact {
  case kind {
    scope.LetBinding if early -> EarlyLet(name)
    scope.ConstBinding if early -> EarlyConst(name)
    scope.VarBinding -> DeclaredVar(name)
    scope.ParamBinding -> DeclaredParam(name)
    scope.LetBinding -> DeclaredLet(name)
    scope.ConstBinding -> DeclaredConst(name)
    scope.FnNameBinding -> DeclaredFnName(name)
    scope.CaptureBinding ->
      panic as "packed_syntax: the parser declares no captures"
  }
}

fn function_facts(
  within: Within,
  info: RawFunctionInfo,
  id: ScopeId,
) -> List(Fact) {
  let facts = case dict.get(within.scopes.own_lexical_refs, id) {
    Error(Nil) -> hoisted(within, info)
    Ok(refs) -> [Lexical(lexical_number(refs)), ..hoisted(within, info)]
  }
  let facts = case info.text == ast.no_span {
    True -> facts
    False -> {
      let start = ast.span_start(info.text)
      let size = ast.span_end(info.text) - start
      [TextAt(from: start - within.text_start, size:), ..facts]
    }
  }
  use facts, name <- list.fold(
    scope_analysis.own_free_names(within.inside, id),
    facts,
  )
  [Reads(name), ..facts]
}

fn hoisted(within: Within, info: RawFunctionInfo) -> List(Fact) {
  use #(block, name) <- list.map(info.annexb_candidates)
  Hoisted(moved(block, within.top), name)
}

// an order stamp for a tree whose function at `top` has id 1. Stamp 0 is ahead
// of every scope, whatever their ids
fn moved(stamp: ScopeId, top: ScopeId) -> ScopeId {
  case stamp {
    0 -> 0
    _ -> stamp - top + 1
  }
}

fn lexical_number(refs: lexical.LexicalRefs) -> Int {
  flag(refs.this, 1)
  + flag(refs.active_func, 2)
  + flag(refs.home_object, 4)
  + flag(refs.new_target, 8)
}

fn numbered_lexical(number: Int) -> lexical.LexicalRefs {
  let on = fn(bit: Int) { int.bitwise_and(number, bit) != 0 }
  lexical.LexicalRefs(
    this: on(1),
    active_func: on(2),
    home_object: on(4),
    new_target: on(8),
  )
}

fn form_number(form: scope.FnForm) -> Int {
  case form {
    scope.FnDeclaration -> 0
    scope.FnExpression -> 1
    scope.FnArrow -> 2
    scope.FnMethod -> 3
  }
}

fn numbered_form(number: Int) -> scope.FnForm {
  case number {
    0 -> scope.FnDeclaration
    1 -> scope.FnExpression
    2 -> scope.FnArrow
    _ -> scope.FnMethod
  }
}

fn add_node(
  packed: BitArray,
  read: ScopeBuilder,
  node: ScopeNode,
  outer outer: ScopeId,
  in function: ScopeId,
) -> ScopeBuilder {
  case node {
    WaitingScope(by:, at:) -> {
      let id = outer + by
      let #(raw, read) = open_waiting(read, outline_at(packed, at), id, outer:)
      close_scope(packed, raw, read, [], [])
      |> scope_builder.set_fn_packed(id, at)
    }
    ScopeNode(by_and_flags:, kind:, facts:, inside:) -> {
      let id = outer + by_and_flags / above_flags
      let flags = by_and_flags % above_flags
      let #(raw, read) = case scope.is_function_kind(kind) {
        True -> open_function(read, id, outer:, flags:)
        False -> #(new_scope(id, outer, function, kind, flags), read)
      }
      close_scope(packed, raw, read, facts, inside)
    }
  }
}

fn open_waiting(
  read: ScopeBuilder,
  outline: Outline,
  id: ScopeId,
  outer outer: ScopeId,
) -> #(RawScope, ScopeBuilder) {
  let Outline(info:, free:) = outline
  let flags = info / first_flag % above_flags
  let #(raw, read) = open_function(read, id, outer:, flags:)
  // the function reads each of them, or one inside it does
  let raw_refs =
    list.fold(free, read.raw_refs, fn(refs, name) {
      [NameRef(scope: id, name:), ..refs]
    })
  let read = ScopeBuilder(..read, raw_refs:)
  case info / first_lexical {
    0 -> #(raw, read)
    refs -> add_fact(#(raw, read), Lexical(refs))
  }
}

fn open_function(
  read: ScopeBuilder,
  id: ScopeId,
  outer outer: ScopeId,
  flags flags: Int,
) -> #(RawScope, ScopeBuilder) {
  let info =
    RawFunctionInfo(
      ..scope_builder.blank_raw_fn_info,
      is_arrow: int.bitwise_and(flags, arrow_flag) != 0,
      is_derived_constructor: int.bitwise_and(flags, derived_flag) != 0,
    )
  let functions = dict.insert(read.functions, id, info)
  #(
    new_scope(id, outer, id, scope.Function, flags),
    ScopeBuilder(..read, functions:),
  )
}

fn new_scope(
  id: ScopeId,
  outer: ScopeId,
  function: ScopeId,
  kind: scope.ScopeKind,
  flags: Int,
) -> RawScope {
  let on = fn(flag: Int) { int.bitwise_and(flags, flag) != 0 }
  RawScope(
    ..scope_builder.new_raw_scope(
      id,
      Some(outer),
      function,
      kind,
      is_strict: on(strict_flag),
      opened_at_ref: 0,
    ),
    catch_param_simple: on(simple_catch_flag),
    source_tag: case on(declaration_flag) {
      True -> scope_builder.FnDeclSource
      False -> scope_builder.OtherSource
    },
    is_var_boundary: on(var_boundary_flag),
  )
}

// adds the scope with what was noted about it, and the ones inside it
fn close_scope(
  packed: BitArray,
  raw: RawScope,
  read: ScopeBuilder,
  facts: List(Fact),
  inside: List(ScopeNode),
) -> ScopeBuilder {
  let #(raw, read) = list.fold(facts, #(raw, read), add_fact)
  let id = raw.id
  let children = {
    use node <- list.map(inside)
    case node {
      WaitingScope(by:, ..) -> id + by
      ScopeNode(by_and_flags:, ..) -> id + by_and_flags / above_flags
    }
  }
  let read =
    ScopeBuilder(
      ..set_children(read, id, children),
      scopes: dict.insert(read.scopes, id, raw),
      next_id: int.max(read.next_id, id + 1),
    )
  use read, node <- list.fold(inside, read)
  add_node(packed, read, node, outer: id, in: raw.function_scope)
}

fn set_children(
  read: ScopeBuilder,
  id: ScopeId,
  children: List(ScopeId),
) -> ScopeBuilder {
  ScopeBuilder(..read, children_at: dict.insert(read.children_at, id, children))
}

fn add_fact(
  to: #(RawScope, ScopeBuilder),
  fact: Fact,
) -> #(RawScope, ScopeBuilder) {
  let #(raw, read) = to
  let RawScope(id:, function_scope: function, ..) = raw
  case fact {
    DeclaredVar(name:) -> #(declare(raw, name, scope.VarBinding), read)
    DeclaredParam(name:) -> #(declare(raw, name, scope.ParamBinding), read)
    DeclaredLet(name:) -> #(declare(raw, name, scope.LetBinding), read)
    DeclaredConst(name:) -> #(declare(raw, name, scope.ConstBinding), read)
    DeclaredFnName(name:) -> #(declare(raw, name, scope.FnNameBinding), read)
    EarlyLet(name:) -> #(declare_early(raw, name, scope.LetBinding), read)
    EarlyConst(name:) -> #(declare_early(raw, name, scope.ConstBinding), read)
    Shims(count:) -> #(
      RawScope(
        ..raw,
        bindings: dict.from_list(scope_builder.param_shims(count)),
        next_decl_order: count,
        non_simple_shim_count: count,
      ),
      read,
    )
    Reads(name:) -> {
      let raw_refs = [NameRef(scope: id, name:), ..read.raw_refs]
      #(raw, ScopeBuilder(..read, raw_refs:))
    }
    Written(name:, order_stamp:) -> {
      let write = AssignRef(scope: id, name:, order_stamp:, region: 0)
      #(raw, ScopeBuilder(..read, assign_refs: [write, ..read.assign_refs]))
    }
    Lexical(refs:) -> {
      let own_lexical_refs =
        dict.insert(read.own_lexical_refs, function, numbered_lexical(refs))
      #(raw, ScopeBuilder(..read, own_lexical_refs:))
    }
    TextAt(from:, size:) -> {
      let text = ast.new_span(from, from + size)
      #(raw, scope_builder.set_fn_text(read, function, text))
    }
    Hoisted(block:, name:) -> {
      let info = scope_builder.fn_info_at(read, function)
      let annexb_candidates =
        list.append(info.annexb_candidates, [#(block, name)])
      let info = RawFunctionInfo(..info, annexb_candidates:)
      let functions = dict.insert(read.functions, function, info)
      #(raw, ScopeBuilder(..read, functions:))
    }
  }
}

fn declare(raw: RawScope, name: String, kind: BindingKind) -> RawScope {
  let decl_order = raw.next_decl_order
  let binding = RawBinding(kind:, synthetic: False, decl_order:)
  RawScope(
    ..raw,
    bindings: dict.insert(raw.bindings, name, binding),
    next_decl_order: decl_order + 1,
  )
}

fn declare_early(raw: RawScope, name: String, kind: BindingKind) -> RawScope {
  let declared_before_use = set.insert(raw.declared_before_use, name)
  RawScope(..declare(raw, name, kind), declared_before_use:)
}
