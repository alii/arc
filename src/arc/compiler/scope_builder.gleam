//// Takes down, while the parser runs, what each scope declares and what the
//// code in it reads and writes. Nothing is looked up here. A scope that has
//// closed becomes a node in a tree, which scope_analysis goes through once.

import arc/bytecode/lexical.{
  type LexicalRef, type LexicalRefs, ActiveFuncRef, HomeObjectRef, NewTargetRef,
  ThisRef,
}
import arc/compiler/name_id.{type NameId}
import arc/compiler/scope.{
  type BindingKind, type FnSource, type ScopeId, type ScopeKind, Block,
  CaptureBinding, Catch, ClassBody, ClassStaticBlock, ConstBinding,
  FnNameBinding, Function, LetBinding, Module, ParamBinding, Script, VarBinding,
  With, is_function_kind, param_shim, root_scope_id, with_object_name,
}
import arc/internal/quick_dict
import arc/parser/ast.{type Span, no_span}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

pub type RawBinding {
  RawBinding(
    kind: BindingKind,
    // says which scope declares it and in what order (see declaration)
    declaration: Int,
    origin: Origin,
    // for a let or const, where the parse was when its declaration had ended
    // (see declaration_done)
    ready: Option(Ready),
  )
}

pub type Ready {
  Ready(
    // how many names its scope had read, not counting the scopes inside it
    reads: Int,
    // scopes opened since have this id or a higher one
    next_id: ScopeId,
  )
}

/// how a binding came to be
pub type Origin {
  Written
  // a var statement or a hoisted function names it
  ByVar
  Synthetic
}

const declarations_in_a_scope = 16_777_216

/// the number of the declaration of a scope that comes `order`th. It tells it
/// from all others, and the later ones of a scope have higher ones
fn declaration(scope_id: ScopeId, order: Int) -> Int {
  scope_id * declarations_in_a_scope + order
}

/// the scope a binding is declared in
pub fn declared_in(binding: RawBinding) -> ScopeId {
  binding.declaration / declarations_in_a_scope
}

pub type SourceTag {
  FnDeclSource
  SwitchTestSource
  // the two functions that run a class's initializers
  ClassShellSource
  OtherSource
}

pub type RawScope {
  RawScope(
    id: ScopeId,
    kind: ScopeKind,
    is_strict: Bool,
    bindings: Dict(NameId, RawBinding),
    // the names in bindings, newest first
    declared: List(NameId),
    contains_direct_eval: Bool,
    catch_param_simple: Bool,
    source_tag: SourceTag,
    // for a list of parameters that aren't all names, the name that each is, if
    // it is no pattern. Each has a <paramN> shim
    shimmed: Option(List(Option(NameId))),
    // §10.2.11 step 28 var sink body block for non-simple params
    is_var_boundary: Bool,
    // a switch: a case can be entered past the declarations of earlier ones
    entered_midway: Bool,
    // how many withs it is in, itself included
    with_depth: Int,
  )
}

pub type RawFunctionInfo {
  RawFunctionInfo(
    is_arrow: Bool,
    is_derived_constructor: Bool,
    // newest first, with the block each is in
    annexb_candidates: List(#(ScopeId, NameId)),
    // the lexical refs it makes itself
    lexical_refs: LexicalRefs,
    source: Option(FnSource),
    block_vars: Option(BlockVars),
    // see scope.FunctionInfo
    text: Span,
  )
}

/// The vars declared so far in the blocks that are open. They go to the scope
/// that takes vars once we are back in it
pub type BlockVars {
  BlockVars(
    newest_first: List(NameId),
    count: Int,
    // which one was the last with this name, counted from 1
    latest: Dict(NameId, Int),
  )
}

const blank_raw_fn_info =
  RawFunctionInfo(
    is_arrow: False,
    is_derived_constructor: False,
    annexb_candidates: [],
    lexical_refs: lexical.no_lexical_refs,
    source: None,
    block_vars: None,
    text: no_span,
  )

fn new_raw_scope(
  id: ScopeId,
  kind: ScopeKind,
  is_strict is_strict: Bool,
  with_depth with_depth: Int,
) -> RawScope {
  RawScope(
    id:,
    kind:,
    is_strict:,
    bindings: dict.new(),
    declared: [],
    contains_direct_eval: False,
    catch_param_simple: True,
    source_tag: OtherSource,
    shimmed: None,
    is_var_boundary: False,
    entered_midway: False,
    with_depth:,
  )
}

pub type Write {
  Write(
    name: NameId,
    // next_id at the write, so later scopes compare greater
    order_stamp: ScopeId,
    // the innermost region the write is in, 0 for none
    region: Int,
    // the scope of the innermost try statement that guards it. Only a function
    // that can suspend needs to know
    guard: ScopeId,
  )
}

pub const no_guard: ScopeId = -1

/// Code that may run again, or in another order than it is written in: a loop
/// or a class body. A write in it may run after anything else in it.
pub type Region {
  // scopes opened in it have an id from opens until closes
  Region(outer: Int, opens: ScopeId, closes: ScopeId)
}

/// a scope that has closed
pub type Node {
  Node(
    scope: RawScope,
    // Some when it is the top of a function
    function: Option(RawFunctionInfo),
    // the first read_count of these are the names it reads, and the same goes
    // for what it writes. What comes after them belongs to scopes around it.
    // Blocks inside it that declare nothing count as part of it
    reads: List(NameId),
    read_count: Int,
    writes: List(Write),
    write_count: Int,
    // in the order emit takes them
    children: List(Node),
    // no write inside it has an earlier stamp than this, or a lesser guard
    stamps_from: ScopeId,
    guards_from: ScopeId,
  )
  /// A function left for its first call. The code around it reads each of
  /// `free` and writes each of `writes` through it, and that is all we keep
  Left(
    id: ScopeId,
    is_strict: Bool,
    source_tag: SourceTag,
    is_arrow: Bool,
    lexical_refs: LexicalRefs,
    free: List(NameId),
    writes: List(Write),
    // where its syntax is packed (see packed_syntax)
    packed_at: Int,
    stamps_from: ScopeId,
    guards_from: ScopeId,
  )
}

/// Everything the parser has met so far. A value of this is small and is
/// built anew at each name, so what changes less often sits in `here` and
/// `unit`. Keep an earlier value to come back to where it was.
pub type ScopeBuilder {
  ScopeBuilder(
    // newest first. A block starts from what the scope around it holds, so one
    // that declares nothing has nothing to hand over when it closes
    reads: List(NameId),
    read_count: Int,
    writes: List(Write),
    write_count: Int,
    children: List(Node),
    child_count: Int,
    // the innermost open scope, and the function it is in
    here: RawScope,
    function: RawFunctionInfo,
    // how it was when `here` opened; None at the root
    around: Option(ScopeBuilder),
    unit: Unit,
  )
}

pub type Unit {
  Unit(
    next_id: ScopeId,
    // numbered from 1
    regions: Dict(Int, Region),
    region_count: Int,
    // the innermost open one, 0 for none
    region: Int,
    // the scopes of the try statements we are in, innermost first
    try_scopes: List(ScopeId),
    // how many direct evals have been seen
    eval_marks: Int,
    // the syntax of the functions left for their first calls, once the parse
    // is over
    packed: Option(BitArray),
    // and all that was parsed, for `String(f)`
    text: Option(BitArray),
    // the initializer functions of the classes we are in
    shells: List(Node),
  )
}

pub fn init(root_kind: ScopeKind) -> ScopeBuilder {
  ScopeBuilder(
    reads: [],
    read_count: 0,
    writes: [],
    write_count: 0,
    children: [],
    child_count: 0,
    here: new_raw_scope(
      root_scope_id,
      root_kind,
      is_strict: root_kind == Module,
      with_depth: 0,
    ),
    function: blank_raw_fn_info,
    around: None,
    unit: Unit(
      next_id: 1,
      regions: dict.new(),
      region_count: 0,
      region: 0,
      try_scopes: [],
      eval_marks: 0,
      packed: None,
      text: None,
      shells: [],
    ),
  )
}

// ---------------------------------------------------------------------------
// opening and closing

pub fn push(sb: ScopeBuilder, kind: ScopeKind) -> #(ScopeBuilder, ScopeId) {
  let id = sb.unit.next_id
  let is_strict = case kind {
    Module | ClassBody | ClassStaticBlock -> True
    Script | Function | Block | Catch | With(_) -> sb.here.is_strict
  }
  let with_depth = case kind {
    With(_) -> sb.here.with_depth + 1
    _ -> sb.here.with_depth
  }
  let here = new_raw_scope(id, kind, is_strict:, with_depth:)
  let unit = Unit(..sb.unit, next_id: id + 1)
  let inner = case is_function_kind(kind) {
    True ->
      ScopeBuilder(
        reads: [],
        read_count: 0,
        writes: [],
        write_count: 0,
        children: [],
        child_count: 0,
        here:,
        function: blank_raw_fn_info,
        around: Some(sb),
        unit:,
      )
    False -> ScopeBuilder(..sb, here:, around: Some(sb), unit:)
  }
  #(inner, id)
}

// §14.11 the only way to build a with scope; declares its holder
pub fn push_with(sb: ScopeBuilder) -> #(ScopeBuilder, ScopeId) {
  let holder = with_object_name(with_depth(sb), sb.unit.next_id)
  let #(sb, id) = push(sb, With(holder:))
  #(declare(sb, holder, LetBinding, synthetic: True), id)
}

// §10.2.11 step 28 body scope for a non-simple parameter list
pub fn push_var_boundary(sb: ScopeBuilder) -> #(ScopeBuilder, ScopeId) {
  let #(sb, id) = push(sb, Block)
  #(ScopeBuilder(..sb, here: RawScope(..sb.here, is_var_boundary: True)), id)
}

/// makes one of the two functions that run a class's initializers. It is out
/// of the way, and no child of the class, until enter or set_children names it
pub fn add_class_shell(sb: ScopeBuilder) -> #(ScopeBuilder, ScopeId) {
  let #(shell, id) = push(sb, Function)
  let shell =
    ScopeBuilder(
      ..shell,
      here: RawScope(..shell.here, source_tag: ClassShellSource),
    )
  #(close(shell, sb), id)
}

/// Goes to the scope `id`. That closes the scopes we are in up to it. Or it is
/// one inside `here` that had closed, which opens again.
pub fn enter(sb: ScopeBuilder, id: ScopeId) -> ScopeBuilder {
  use <- bool.guard(sb.here.id == id, sb)
  case is_open(sb, id), sb.around {
    True, Some(around) -> enter(close(sb, around), id)
    _, _ -> reopen(sb, id)
  }
}

fn is_open(sb: ScopeBuilder, id: ScopeId) -> Bool {
  case sb.around {
    _ if sb.here.id == id -> True
    // a scope opens after the ones around it
    Some(around) if sb.here.id > id -> is_open(around, id)
    Some(_) | None -> False
  }
}

// `around` is how it was when here opened
fn close(sb: ScopeBuilder, around: ScopeBuilder) -> ScopeBuilder {
  let here = sb.here
  case is_function_kind(here.kind) {
    True -> {
      let node =
        Node(
          scope: here,
          function: Some(sb.function),
          reads: sb.reads,
          read_count: sb.read_count,
          writes: sb.writes,
          write_count: sb.write_count,
          children: sb.children,
          stamps_from: 0,
          guards_from: no_guard,
        )
      case here.source_tag {
        ClassShellSource ->
          ScopeBuilder(
            ..around,
            unit: Unit(..sb.unit, shells: [node, ..sb.unit.shells]),
          )
        FnDeclSource | SwitchTestSource | OtherSource ->
          ScopeBuilder(
            ..around,
            children: [node, ..around.children],
            child_count: around.child_count + 1,
            unit: sb.unit,
          )
      }
    }
    False -> {
      let node =
        Node(
          scope: here,
          function: None,
          reads: sb.reads,
          read_count: sb.read_count - around.read_count,
          writes: sb.writes,
          write_count: sb.write_count - around.write_count,
          children: list.take(sb.children, sb.child_count - around.child_count),
          stamps_from: 0,
          guards_from: no_guard,
        )
      ScopeBuilder(
        ..around,
        children: [node, ..around.children],
        child_count: around.child_count + 1,
        function: sb.function,
        unit: sb.unit,
      )
      |> take_block_vars
    }
  }
}

// opens again a scope inside here that had closed
fn reopen(sb: ScopeBuilder, id: ScopeId) -> ScopeBuilder {
  let is_it = fn(node) { node_id(node) == id }
  let #(node, sb) = case list.split_while(sb.unit.shells, fn(n) { !is_it(n) }) {
    #(before, [shell, ..after]) -> {
      let unit = Unit(..sb.unit, shells: list.append(before, after))
      #(shell, ScopeBuilder(..sb, unit:))
    }
    #(_, []) -> {
      let assert #(before, [node, ..after]) =
        list.split_while(sb.children, fn(n) { !is_it(n) })
        as "scope_builder.enter: no such scope in here"
      #(
        node,
        ScopeBuilder(
          ..sb,
          children: list.append(before, after),
          child_count: sb.child_count - 1,
        ),
      )
    }
  }
  let assert Node(
    scope:,
    function: Some(function),
    reads:,
    read_count:,
    writes:,
    write_count:,
    children:,
    ..,
  ) = node
    as "scope_builder.enter: only a whole function opens again"
  ScopeBuilder(
    reads:,
    read_count:,
    writes:,
    write_count:,
    children:,
    child_count: list.length(children),
    here: scope,
    function:,
    around: Some(sb),
    unit: sb.unit,
  )
}

pub fn node_id(node: Node) -> ScopeId {
  case node {
    Node(scope:, ..) -> scope.id
    Left(id:, ..) -> id
  }
}

/// drops one of a class's initializer functions
pub fn discard(sb: ScopeBuilder, shell_id: ScopeId) -> ScopeBuilder {
  let shells = list.filter(sb.unit.shells, fn(n) { node_id(n) != shell_id })
  ScopeBuilder(..sb, unit: Unit(..sb.unit, shells:))
}

/// Closes a block. One with no declarations leaves nothing behind, and what is in
/// it is then in the scope around it.
pub fn close_block(
  sb: ScopeBuilder,
  block_id: ScopeId,
  declares declares: Bool,
) -> ScopeBuilder {
  let here = sb.here
  case !declares && here.id == block_id, sb.around {
    True, Some(around) -> {
      // keep the eval flag or eval() silently goes indirect
      let outer = case here.contains_direct_eval {
        True -> RawScope(..around.here, contains_direct_eval: True)
        False -> around.here
      }
      ScopeBuilder(..sb, here: outer, around: around.around)
      |> take_block_vars
    }
    _, _ -> reorder_block_children(sb, block_id)
  }
}

/// everything taken down, once the parse is over
pub fn finished(sb: ScopeBuilder) -> Node {
  case sb.around {
    Some(around) -> finished(close(sb, around))
    None ->
      Node(
        scope: sb.here,
        function: Some(sb.function),
        reads: sb.reads,
        read_count: sb.read_count,
        writes: sb.writes,
        write_count: sb.write_count,
        children: sb.children,
        stamps_from: 0,
        guards_from: no_guard,
      )
  }
}

// ---------------------------------------------------------------------------
// declaring

// first declaration wins
pub fn declare(
  sb: ScopeBuilder,
  name: String,
  kind: BindingKind,
  synthetic synthetic: Bool,
) -> ScopeBuilder {
  let origin = case synthetic {
    True -> Synthetic
    False -> Written
  }
  ScopeBuilder(..sb, here: bind(sb.here, name_id.of(name), kind, origin))
}

/// the same in the scope `scope_id`, which is here or the newest one inside it
pub fn declare_in(
  sb: ScopeBuilder,
  scope_id: ScopeId,
  name: String,
  kind: BindingKind,
  synthetic synthetic: Bool,
) -> ScopeBuilder {
  use <- bool.lazy_guard(sb.here.id == scope_id, fn() {
    declare(sb, name, kind, synthetic:)
  })
  enter(sb, scope_id)
  |> declare(name, kind, synthetic:)
  |> enter(sb.here.id)
}

fn bind(
  scope: RawScope,
  name: NameId,
  kind: BindingKind,
  origin: Origin,
) -> RawScope {
  let bindings = scope.bindings
  case quick_dict.get(bindings, name) {
    Error(Nil) -> {
      let declaration = declaration(scope.id, dict.size(bindings))
      let binding = RawBinding(kind:, declaration:, origin:, ready: None)
      RawScope(
        ..scope,
        bindings: dict.insert(bindings, name, binding),
        declared: [name, ..scope.declared],
      )
    }
    // a var that names the implicit arguments makes it the code's own
    Ok(RawBinding(kind: VarBinding, origin: Synthetic, ..) as binding)
      if origin == ByVar
    -> {
      let binding = RawBinding(..binding, origin: ByVar)
      RawScope(..scope, bindings: dict.insert(bindings, name, binding))
    }
    Ok(_) -> scope
  }
}

// §14.2.1 duplicate lexical declaration check; the implicit arguments
// placeholder is exempt. Error when the name is taken
pub fn declare_lexical(
  sb: ScopeBuilder,
  name: String,
  kind: BindingKind,
) -> Result(ScopeBuilder, Nil) {
  let id = name_id.of(name)
  let here = sb.here
  case quick_dict.get(here.bindings, id) {
    Ok(RawBinding(kind: VarBinding, origin: Synthetic, ..))
      if name == "arguments"
    -> Ok(sb)
    Ok(_) -> Error(Nil)
    Error(Nil) -> {
      let taken = is_block_var(sb, id) || boundary_param_conflict(sb, id)
      use <- bool.guard(taken, Error(Nil))
      Ok(ScopeBuilder(..sb, here: bind(here, id, kind, Written)))
    }
  }
}

// §15.2.1 / §14.15.1 body lexical names vs param or catch names
fn boundary_param_conflict(sb: ScopeBuilder, name: NameId) -> Bool {
  case sb.here.kind, sb.around {
    Block, Some(ScopeBuilder(here: parent, ..)) -> {
      use <- bool.guard(!sb.here.is_var_boundary && parent.kind != Catch, False)
      case raw_binding_kind(parent, name) {
        Some(ParamBinding) -> True
        Some(_) | None -> False
      }
    }
    _, _ -> False
  }
}

/// Error when `unique` is asked for and a parameter here has the name
pub fn declare_param(
  sb: ScopeBuilder,
  name: String,
  unique unique: Bool,
) -> Result(ScopeBuilder, Nil) {
  let id = name_id.of(name)
  case unique && raw_binding_kind(sb.here, id) == Some(ParamBinding) {
    True -> Error(Nil)
    False ->
      Ok(ScopeBuilder(..sb, here: bind(sb.here, id, ParamBinding, Written)))
  }
}

/// Error when the name is taken by a let, a const, or a module's function
pub fn declare_var(
  sb: ScopeBuilder,
  name: String,
) -> Result(ScopeBuilder, Nil) {
  let id = name_id.of(name)
  use <- bool.guard(
    var_conflicts_lexical(sb, id) || var_conflicts_module_fn(sb, id),
    Error(Nil),
  )
  Ok(case takes_vars(sb.here) {
    True -> ScopeBuilder(..sb, here: bind(sb.here, id, VarBinding, ByVar))
    False -> ScopeBuilder(..sb, function: add_block_var(sb.function, id))
  })
}

fn takes_vars(scope: RawScope) -> Bool {
  is_function_kind(scope.kind) || scope.is_var_boundary
}

fn add_block_var(function: RawFunctionInfo, name: NameId) -> RawFunctionInfo {
  let BlockVars(newest_first:, count:, latest:) =
    option.lazy_unwrap(function.block_vars, fn() {
      BlockVars(newest_first: [], count: 0, latest: dict.new())
    })
  let count = count + 1
  let block_vars =
    BlockVars(
      newest_first: [name, ..newest_first],
      count:,
      latest: dict.insert(latest, name, count),
    )
  RawFunctionInfo(..function, block_vars: Some(block_vars))
}

fn take_block_vars(sb: ScopeBuilder) -> ScopeBuilder {
  case sb.function.block_vars {
    Some(BlockVars(newest_first:, ..)) ->
      case takes_vars(sb.here) {
        True -> {
          let here = {
            use here, name <- list.fold_right(newest_first, sb.here)
            bind(here, name, VarBinding, ByVar)
          }
          let function = RawFunctionInfo(..sb.function, block_vars: None)
          ScopeBuilder(..sb, here:, function:)
        }
        False -> sb
      }
    None -> sb
  }
}

// whether a var of this name was declared in the block we are in, or in one
// inside it
fn is_block_var(sb: ScopeBuilder, name: NameId) -> Bool {
  case sb.function.block_vars, sb.around {
    Some(now), Some(around) -> {
      let when_opened = case around.function.block_vars {
        Some(then) -> then.count
        None -> 0
      }
      quick_dict.get(now.latest, name)
      |> result.map(fn(latest) { latest > when_opened })
      |> result.unwrap(False)
    }
    _, _ -> False
  }
}

fn var_conflicts_lexical(sb: ScopeBuilder, name: NameId) -> Bool {
  case quick_dict.get(sb.here.bindings, name) {
    Ok(RawBinding(kind: LetBinding, ..))
    | Ok(RawBinding(kind: ConstBinding, ..)) -> True
    // nfe self name excluded, a var of that name is legal
    Ok(_) | Error(Nil) ->
      case is_function_kind(sb.here.kind), sb.around {
        False, Some(around) -> var_conflicts_lexical(around, name)
        _, _ -> False
      }
  }
}

// §16.2.1.1 module top fn decls are lexical, so var conflicts
fn var_conflicts_module_fn(sb: ScopeBuilder, name: NameId) -> Bool {
  case sb.here.kind, sb.around {
    Module, _ ->
      case quick_dict.get(sb.here.bindings, name) {
        Ok(RawBinding(origin:, ..)) -> origin != ByVar
        Error(Nil) -> False
      }
    kind, Some(around) ->
      !is_function_kind(kind) && var_conflicts_module_fn(around, name)
    _, None -> False
  }
}

/// the binding of a var that the function at whose top `scope` is gets only
/// once its whole body is known, the `index`th of those
pub fn later_var(scope: RawScope, index: Int) -> RawBinding {
  RawBinding(
    kind: VarBinding,
    declaration: declaration(scope.id, dict.size(scope.bindings) + index),
    origin: ByVar,
    ready: None,
  )
}

/// puts a hidden name for each of the parameters ahead of everything the
/// current scope declares. `names` has the name of each that is no pattern
pub fn insert_param_shims(
  sb: ScopeBuilder,
  names: List(Option(String)),
) -> ScopeBuilder {
  let #(here, shims) = {
    use #(scope, shims), _, i <- list.index_fold(names, #(sb.here, []))
    let name = name_id.of(param_shim(i))
    #(bind(scope, name, ParamBinding, Synthetic), [name, ..shims])
  }
  let declared = list.append(sb.here.declared, shims)
  let shimmed = Some(list.map(names, option.map(_, name_id.of)))
  ScopeBuilder(..sb, here: RawScope(..here, declared:, shimmed:))
}

/// Call this when a let or const statement of the current scope, or one of its
/// parameters, has been parsed to its end. What its scope reads from here on runs after it.
pub fn declaration_done(sb: ScopeBuilder, names: List(String)) -> ScopeBuilder {
  use <- bool.guard(sb.here.entered_midway, sb)
  let ready =
    Some(Ready(reads: sb.read_count - first_read(sb), next_id: sb.unit.next_id))
  let bindings = {
    use bindings, name <- list.fold(names, sb.here.bindings)
    let id = name_id.of(name)
    case quick_dict.get(bindings, id) {
      Ok(binding) -> dict.insert(bindings, id, RawBinding(..binding, ready:))
      Error(Nil) -> bindings
    }
  }
  ScopeBuilder(..sb, here: RawScope(..sb.here, bindings:))
}

// ---------------------------------------------------------------------------
// reading and writing

pub fn ref(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  ScopeBuilder(
    ..sb,
    reads: [name_id.of(name), ..sb.reads],
    read_count: sb.read_count + 1,
  )
}

pub fn assign_ref(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  write_at(sb, name, sb.unit.next_id)
}

/// a function declaration is written when its scope is entered
pub fn hoisted_ref(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  write_at(sb, name, 0)
}

/// the current scope gives the name its value before anything inside it runs
pub fn set_on_entry(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  write_at(sb, name, sb.here.id)
}

fn write_at(
  sb: ScopeBuilder,
  name: String,
  order_stamp: ScopeId,
) -> ScopeBuilder {
  let guard = case sb.unit.try_scopes {
    [try_scope, ..] -> try_scope
    [] -> no_guard
  }
  let write =
    Write(name: name_id.of(name), order_stamp:, region: sb.unit.region, guard:)
  ScopeBuilder(
    ..sb,
    writes: [write, ..sb.writes],
    write_count: sb.write_count + 1,
  )
}

pub fn lexical_ref(sb: ScopeBuilder, ref: LexicalRef) -> ScopeBuilder {
  let refs = sb.function.lexical_refs
  use <- bool.guard(lexical.refs_get(refs, ref), sb)
  let lexical_refs = case ref {
    ThisRef -> lexical.LexicalRefs(..refs, this: True)
    ActiveFuncRef -> lexical.LexicalRefs(..refs, active_func: True)
    HomeObjectRef -> lexical.LexicalRefs(..refs, home_object: True)
    NewTargetRef -> lexical.LexicalRefs(..refs, new_target: True)
  }
  ScopeBuilder(..sb, function: RawFunctionInfo(..sb.function, lexical_refs:))
}

pub fn mark_eval(sb: ScopeBuilder) -> ScopeBuilder {
  ScopeBuilder(
    ..sb,
    here: RawScope(..sb.here, contains_direct_eval: True),
    unit: Unit(..sb.unit, eval_marks: sb.unit.eval_marks + 1),
  )
}

pub fn enter_region(sb: ScopeBuilder) -> ScopeBuilder {
  let unit = sb.unit
  let region = unit.region_count + 1
  let opened =
    Region(outer: unit.region, opens: unit.next_id, closes: unit.next_id)
  let regions = dict.insert(unit.regions, region, opened)
  ScopeBuilder(
    ..sb,
    unit: Unit(..unit, regions:, region_count: region, region:),
  )
}

pub fn leave_region(sb: ScopeBuilder) -> ScopeBuilder {
  let unit = sb.unit
  let assert Ok(region) = quick_dict.get(unit.regions, unit.region)
    as "scope_builder.leave_region: no region is open"
  let regions =
    dict.insert(
      unit.regions,
      unit.region,
      Region(..region, closes: unit.next_id),
    )
  ScopeBuilder(..sb, unit: Unit(..unit, regions:, region: region.outer))
}

/// leaves a region that turned out to run once and in order
pub fn drop_region(sb: ScopeBuilder) -> ScopeBuilder {
  let unit = sb.unit
  let assert Ok(region) = quick_dict.get(unit.regions, unit.region)
    as "scope_builder.drop_region: no region is open"
  ScopeBuilder(..sb, unit: Unit(..unit, region: region.outer))
}

/// The order stamp of a write to a name that the scope `declared_in` declares.
/// A region that the name comes from outside of is over only where it closes.
/// One that the name is declared inside makes a new binding each time round.
pub fn settled_stamp(
  regions: Dict(Int, Region),
  region: Int,
  declared_in: ScopeId,
  stamp: ScopeId,
) -> ScopeId {
  case region {
    0 -> stamp
    _ ->
      case quick_dict.get(regions, region) {
        Ok(Region(outer:, opens:, closes:)) if declared_in < opens ->
          settled_stamp(regions, outer, declared_in, int.max(stamp, closes))
        Ok(_) | Error(Nil) -> stamp
      }
  }
}

/// Whether a write in `region` to a name that the scope `declared_in` declares
/// may be made more than once to the same binding
pub fn may_repeat(
  regions: Dict(Int, Region),
  region: Int,
  declared_in: ScopeId,
) -> Bool {
  // the regions around this one opened before it
  case quick_dict.get(regions, region) {
    Ok(Region(opens:, ..)) -> declared_in < opens
    Error(Nil) -> False
  }
}

pub fn enter_try(sb: ScopeBuilder) -> ScopeBuilder {
  with_try_scopes(sb, [sb.here.id, ..sb.unit.try_scopes])
}

pub fn leave_try(sb: ScopeBuilder) -> ScopeBuilder {
  with_try_scopes(sb, list.drop(sb.unit.try_scopes, 1))
}

fn with_try_scopes(
  sb: ScopeBuilder,
  try_scopes: List(ScopeId),
) -> ScopeBuilder {
  ScopeBuilder(..sb, unit: Unit(..sb.unit, try_scopes:))
}

// a finally guards its catch clause too, so this goes for the writes made since
// before_catch as well
pub fn reenter_try(
  sb: ScopeBuilder,
  try_scope: ScopeId,
  before_catch: ScopeBuilder,
) -> ScopeBuilder {
  let writes =
    map_first(sb.writes, sb.write_count - before_catch.write_count, fn(write) {
      Write(..write, guard: int.max(write.guard, try_scope))
    })
  let children =
    map_first(sb.children, sb.child_count - before_catch.child_count, fn(node) {
      case node {
        Node(guards_from:, ..) ->
          Node(..node, guards_from: int.max(guards_from, try_scope))
        Left(guards_from:, ..) ->
          Left(..node, guards_from: int.max(guards_from, try_scope))
      }
    })
  ScopeBuilder(..sb, writes:, children:)
  |> with_try_scopes([try_scope, ..sb.unit.try_scopes])
}

fn map_first(items: List(a), count: Int, with f: fn(a) -> a) -> List(a) {
  case items {
    [item, ..rest] if count > 0 -> [f(item), ..map_first(rest, count - 1, f)]
    _ -> items
  }
}

// ---------------------------------------------------------------------------
// the order of the scopes inside a scope

/// how many scopes `scope_id`, which is here, has inside it by now
pub fn children_so_far(sb: ScopeBuilder, scope_id: ScopeId) -> Int {
  let assert True = sb.here.id == scope_id
    as "scope_builder.children_so_far: not the current scope"
  sb.child_count
}

// children opened under parent_id since an earlier children_so_far, newest first
pub fn children_since(
  sb: ScopeBuilder,
  parent_id: ScopeId,
  before: Int,
) -> List(ScopeId) {
  let count = children_so_far(sb, parent_id) - before
  list.take(sb.children, count) |> list.map(node_id)
}

/// Moves the children a scope opened after `mid` ahead of the ones it opened
/// between `before` and `mid`, for a construct whose later part runs first.
/// All three are readings at the same scope
pub fn later_children_first(
  sb: ScopeBuilder,
  before before: ScopeBuilder,
  mid mid: ScopeBuilder,
) -> ScopeBuilder {
  let late = sb.child_count - mid.child_count
  let early = mid.child_count - before.child_count
  use <- bool.guard(late == 0 || early == 0, sb)
  let #(late, rest) = list.split(sb.children, late)
  let #(early, rest) = list.split(rest, early)
  ScopeBuilder(..sb, children: list.flatten([early, late, rest]))
}

/// Moves the writes made between two earlier readings of this builder, at the
/// same scope, to where it is now. That suits code that runs after what is
/// written behind it. Call it before later_children_first, which breaks the
/// order that it counts on.
pub fn delay_writes(
  sb: ScopeBuilder,
  from from: ScopeBuilder,
  to to: ScopeBuilder,
) -> ScopeBuilder {
  let now = sb.unit.next_id
  let writes =
    map_between(
      sb.writes,
      sb.write_count - to.write_count,
      to.write_count - from.write_count,
      fn(write) { Write(..write, order_stamp: now) },
    )
  let children =
    map_between(
      sb.children,
      sb.child_count - to.child_count,
      to.child_count - from.child_count,
      fn(node) {
        case node {
          Node(..) -> Node(..node, stamps_from: now)
          Left(..) -> Left(..node, stamps_from: now)
        }
      },
    )
  ScopeBuilder(..sb, writes:, children:)
}

// maps `count` items from the `skip`th on
fn map_between(
  items: List(a),
  skip: Int,
  count: Int,
  f: fn(a) -> a,
) -> List(a) {
  use <- bool.guard(count == 0, items)
  let #(before, rest) = list.split(items, skip)
  list.append(before, map_first(rest, count, f))
}

pub fn set_source_tag(
  sb: ScopeBuilder,
  id: ScopeId,
  tag: SourceTag,
) -> ScopeBuilder {
  let assert True = sb.here.id == id
    as "scope_builder.set_source_tag: not the current scope"
  ScopeBuilder(..sb, here: RawScope(..sb.here, source_tag: tag))
}

pub fn tag_children_since(
  sb: ScopeBuilder,
  parent_id: ScopeId,
  before: Int,
  tag: SourceTag,
) -> ScopeBuilder {
  let count = children_so_far(sb, parent_id) - before
  use <- bool.guard(count == 0, sb)
  let children = {
    use node <- map_first(sb.children, count)
    case node {
      Node(scope:, ..) ->
        Node(..node, scope: RawScope(..scope, source_tag: tag))
      Left(..) -> Left(..node, source_tag: tag)
    }
  }
  ScopeBuilder(..sb, children:)
}

fn tag_of(node: Node) -> SourceTag {
  case node {
    Node(scope:, ..) -> scope.source_tag
    Left(source_tag:, ..) -> source_tag
  }
}

/// puts the children of the current scope in the order emit takes them, when
/// no more will come
pub fn reorder_block_children(
  sb: ScopeBuilder,
  scope_id: ScopeId,
) -> ScopeBuilder {
  reorder_body_children(sb, scope_id, first_child(sb))
}

// what child_count was when the current scope opened
fn first_child(sb: ScopeBuilder) -> Int {
  case is_function_kind(sb.here.kind), sb.around {
    False, Some(around) -> around.child_count
    _, _ -> 0
  }
}

// and read_count
fn first_read(sb: ScopeBuilder) -> Int {
  case is_function_kind(sb.here.kind), sb.around {
    False, Some(around) -> around.read_count
    _, _ -> 0
  }
}

// scopes opened before the body keep their place ahead of it
pub fn reorder_body_children(
  sb: ScopeBuilder,
  scope_id: ScopeId,
  before: Int,
) -> ScopeBuilder {
  use own <- reorder(sb, scope_id)
  let #(body, heads) = list.split(own, sb.child_count - before)
  let #(fn_decls, rest) =
    list.partition(list.reverse(body), fn(n) { tag_of(n) == FnDeclSource })
  list.flatten([list.reverse(heads), fn_decls, rest])
}

// order: case-body fn decls, case-test scopes, other case-body scopes
pub fn reorder_switch_children(
  sb: ScopeBuilder,
  switch_id: ScopeId,
) -> ScopeBuilder {
  use own <- reorder(sb, switch_id)
  let #(fn_decls, non_decl) =
    list.partition(list.reverse(own), fn(n) { tag_of(n) == FnDeclSource })
  let #(tests, rest) =
    list.partition(non_decl, fn(n) { tag_of(n) == SwitchTestSource })
  list.flatten([fn_decls, tests, rest])
}

/// gives the current scope the children `ordered` names, in that order. They
/// are its own or class shells
pub fn set_children(
  sb: ScopeBuilder,
  parent_id: ScopeId,
  ordered: List(ScopeId),
) -> ScopeBuilder {
  let #(shells, others) =
    list.partition(sb.unit.shells, fn(shell) {
      list.contains(ordered, node_id(shell))
    })
  let sb = ScopeBuilder(..sb, unit: Unit(..sb.unit, shells: others))
  use own <- reorder(sb, parent_id)
  let by_id =
    list.append(shells, own)
    |> list.map(fn(node) { #(node_id(node), node) })
    |> dict.from_list
  use id <- list.map(ordered)
  let assert Ok(node) = quick_dict.get(by_id, id)
    as "scope_builder.set_children: not a child of the current scope"
  node
}

fn reorder(
  sb: ScopeBuilder,
  scope_id: ScopeId,
  arrange: fn(List(Node)) -> List(Node),
) -> ScopeBuilder {
  let assert True = sb.here.id == scope_id
    as "scope_builder.reorder: not the current scope"
  let #(own, outer) = list.split(sb.children, sb.child_count - first_child(sb))
  let arranged = arrange(own)
  ScopeBuilder(
    ..sb,
    children: list.append(arranged, outer),
    child_count: first_child(sb) + list.length(arranged),
  )
}

// ---------------------------------------------------------------------------
// the current scope and function

pub fn mark_entered_midway(sb: ScopeBuilder) -> ScopeBuilder {
  update_current(sb, fn(s) { RawScope(..s, entered_midway: True) })
}

// a use strict directive makes the current scope strict, and the scopes
// inside it inherit that
pub fn mark_strict(sb: ScopeBuilder) -> ScopeBuilder {
  update_current(sb, fn(s) { RawScope(..s, is_strict: True) })
}

pub fn update_current(
  sb: ScopeBuilder,
  f: fn(RawScope) -> RawScope,
) -> ScopeBuilder {
  ScopeBuilder(..sb, here: f(sb.here))
}

pub fn update_current_fn(
  sb: ScopeBuilder,
  f: fn(RawFunctionInfo) -> RawFunctionInfo,
) -> ScopeBuilder {
  ScopeBuilder(..sb, function: f(sb.function))
}

pub fn annexb_candidate(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  use function <- update_current_fn(sb)
  RawFunctionInfo(..function, annexb_candidates: [
    #(sb.here.id, name_id.of(name)),
    ..function.annexb_candidates
  ])
}

pub fn set_fn_source(sb: ScopeBuilder, source: FnSource) -> ScopeBuilder {
  use function <- update_current_fn(sb)
  RawFunctionInfo(..function, source: Some(source))
}

/// what was noted with set_fn_source of the function that has just closed
pub fn closed_source(sb: ScopeBuilder) -> Option(FnSource) {
  case sb.children {
    [Node(function: Some(RawFunctionInfo(source:, ..)), ..), ..] -> source
    _ -> None
  }
}

/// notes where the text of the function that has just closed is
pub fn set_closed_text(sb: ScopeBuilder, text: Span) -> ScopeBuilder {
  case sb.children {
    [Node(function: Some(function), ..) as closed, ..rest] -> {
      let function = Some(RawFunctionInfo(..function, text:))
      ScopeBuilder(..sb, children: [Node(..closed, function:), ..rest])
    }
    _ -> panic as "scope_builder.set_closed_text: no function has just closed"
  }
}

/// has `String(f)` show none of the functions' text, which then isn't kept.
/// This is for once the parse is over
pub fn without_text(sb: ScopeBuilder) -> ScopeBuilder {
  ScopeBuilder(
    ..sb,
    children: list.map(sb.children, node_without_text),
    unit: Unit(..sb.unit, text: None),
  )
}

fn node_without_text(node: Node) -> Node {
  case node {
    Node(function:, children:, ..) ->
      Node(
        ..node,
        function: option.map(function, fn(function) {
          RawFunctionInfo(..function, text: no_span)
        }),
        children: list.map(children, node_without_text),
      )
    Left(..) -> node
  }
}

/// whether there is a function in what was parsed, once the parse is over
pub fn has_functions(sb: ScopeBuilder) -> Bool {
  list.any(sb.children, node_has_function)
}

fn node_has_function(node: Node) -> Bool {
  case node {
    Node(function: None, children:, ..) -> list.any(children, node_has_function)
    Node(function: Some(_), ..) | Left(..) -> True
  }
}

/// Forgets what is inside the function that has just closed, whose parse began
/// at the reading `before`, and leaves it for its first call. `free` and
/// `writes` are what the code around it can see of it.
pub fn leave_for_later(
  sb: ScopeBuilder,
  before before: ScopeBuilder,
  free free: List(NameId),
  writes writes: List(Write),
  lexical_refs lexical_refs: LexicalRefs,
  packed_at packed_at: Int,
) -> ScopeBuilder {
  let assert [
    Node(scope:, function: Some(function), children: inside, ..),
    ..rest
  ] = sb.children
    as "scope_builder.leave_for_later: no function has just closed"
  // a body block that takes the vars of a function with non-simple
  // parameters is where its use strict directive lands
  let is_strict =
    scope.is_strict
    || list.any(inside, fn(child) {
      case child {
        Node(scope:, ..) -> scope.is_var_boundary && scope.is_strict
        Left(..) -> False
      }
    })
  let left =
    Left(
      id: scope.id,
      is_strict:,
      source_tag: scope.source_tag,
      is_arrow: function.is_arrow,
      lexical_refs:,
      free:,
      writes:,
      packed_at:,
      stamps_from: 0,
      guards_from: no_guard,
    )
  ScopeBuilder(
    ..sb,
    children: [left, ..rest],
    unit: Unit(
      ..sb.unit,
      regions: before.unit.regions,
      region_count: before.unit.region_count,
    ),
  )
}

// ---------------------------------------------------------------------------
// questions the parser asks

pub fn raw_binding_kind(scope: RawScope, name: NameId) -> Option(BindingKind) {
  case quick_dict.get(scope.bindings, name) {
    Ok(rb) -> Some(rb.kind)
    Error(Nil) -> None
  }
}

/// whether the root declares the name, once the parse is over
pub fn root_has(sb: ScopeBuilder, name: String) -> Bool {
  quick_dict.has_key(sb.here.bindings, name_id.of(name))
}

pub fn nearest_catch_params(sb: ScopeBuilder) -> List(String) {
  case sb.here.kind, sb.around {
    Catch, _ -> {
      use #(name, rb) <- list.filter_map(dict.to_list(sb.here.bindings))
      case rb.kind {
        ParamBinding -> Ok(name_id.text(name))
        VarBinding
        | LetBinding
        | ConstBinding
        | CaptureBinding
        | FnNameBinding -> Error(Nil)
      }
    }
    kind, Some(around) ->
      case is_function_kind(kind) {
        True -> []
        False -> nearest_catch_params(around)
      }
    _, None -> []
  }
}

pub fn with_depth(sb: ScopeBuilder) -> Int {
  sb.here.with_depth
}

/// whether anything in the whole program refers to a name
pub fn mentions(sb: ScopeBuilder, name: String) -> Bool {
  node_mentions(finished(sb), name_id.of(name))
}

fn node_mentions(node: Node, name: NameId) -> Bool {
  case node {
    Left(free:, ..) -> list.contains(free, name)
    Node(reads:, read_count:, children:, ..) ->
      list.contains(list.take(reads, read_count), name)
      || list.any(children, node_mentions(_, name))
  }
}
