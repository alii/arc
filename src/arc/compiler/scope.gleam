import arc/bytecode/lexical.{
  type LexicalRef, type LexicalRefs, type LexicalSlots,
}
import arc/compiler/name_id.{type NameId}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type GlobalFallthrough {
  ToGlobal
  ToEvalEnv
}

pub type BindingKind {
  VarBinding
  LetBinding
  ConstBinding
  ParamBinding
  CaptureBinding
  // §13.2.5.5 nfe self name; sloppy writes are silently dropped
  FnNameBinding
}

pub type ScopeId =
  Int

pub const root_scope_id: ScopeId = 0

pub type ScopeKind {
  Module
  Script
  Function
  Block
  Catch
  With(holder: String)
  ClassBody
  ClassStaticBlock
}

pub fn is_with_kind(kind: ScopeKind) -> Bool {
  case kind {
    With(_) -> True
    _ -> False
  }
}

pub fn is_function_kind(kind: ScopeKind) -> Bool {
  case kind {
    Module | Script | Function | ClassStaticBlock -> True
    Block | Catch | With(_) | ClassBody -> False
  }
}

pub type TopLevelLex {
  GlobalLexical
  LocalLexical
}

// declared_kind survives capture so a captured const stays const
pub type Binding {
  Binding(slot: Int, kind: BindingKind, boxed: Bool, declared_kind: BindingKind)
}

/// a name that a scope declares itself
pub type Declaration {
  Declaration(
    name: NameId,
    binding: Binding,
    // a let or const that no code can reach before its declaration has run,
    // unless a closure made earlier does
    declared_before_use: Bool,
  )
}

pub type Scope {
  Scope(
    id: ScopeId,
    parent: Option(ScopeId),
    function_scope: ScopeId,
    kind: ScopeKind,
    // in the order of their slots
    declares: List(Declaration),
    // every name that code in here finds without leaving the function. At the
    // top of a function that is what it declares and what it captures
    visible: Dict(NameId, Binding),
    // the scopes right inside it that are no functions, in the order emit
    // enters them
    blocks: List(ScopeId),
    // some with statement is around it
    in_with: Bool,
    annexb_blocked: List(NameId),
    is_strict: Bool,
    // §10.2.11 step 28 body block of a non-simple-params function
    is_var_boundary: Bool,
  )
}

pub type NameCapture {
  NameCapture(name: NameId, parent_slot: Int)
}

pub type FnForm {
  FnDeclaration
  FnExpression
  FnArrow(inherits: ArrowInherits)
  /// a method of an object literal or a class, with its text starting at the
  /// parameters. A class constructor is never one
  FnMethod(params: MethodParams, is_generator: Bool, is_async: Bool)
}

/// what a method's parameter list must be
pub type MethodParams {
  AnyParams
  // a getter takes none
  GetterParams
  // a setter takes exactly one
  SetterParams
}

/// the grammar an arrow takes from the code it is written in
pub type ArrowInherits {
  ArrowInherits(
    allow_new_target: Bool,
    allow_super_property: Bool,
    allow_super_call: Bool,
    // a concise body may not hold a bare `in` inside a for head
    allow_in: Bool,
    // whether yield and await are keywords in its parameters
    in_generator: Bool,
    in_async: Bool,
  )
}

/// where a function's text starts and what its parse took from the code
/// around it. That is all we need to parse it again on its own
pub type FnSource {
  FnSource(
    start: Int,
    // where its text ends; 0 until its parse has got there
    end: Int,
    line: Int,
    form: FnForm,
    strict: Bool,
    // written inside a class body, whose #names it may use
    in_class: Bool,
  )
}

/// how the code around a function compiled alone hands it one captured name
pub type CaptureSeed {
  CaptureSeed(boxed: Bool, declared_kind: BindingKind)
}

/// a variable that a direct eval can use, with where its caller has it
pub type VisibleName {
  VisibleName(name: String, slot: Int, declared_kind: BindingKind)
}

pub type FunctionInfo {
  FunctionInfo(
    local_count: Int,
    lexical: LexicalSlots,
    lexical_boxed: LexicalRefs,
    captures: List(NameCapture),
    lexical_captures: Dict(LexicalRef, Int),
    fallthrough: GlobalFallthrough,
    contains_direct_eval: Bool,
    eval_in_subtree: Bool,
    annexb_candidates: List(String),
    is_strict: Bool,
    // the functions right inside it, in the order emit takes them
    functions: List(ScopeId),
    // Some when the parser left it for its first call to compile. It has no
    // Scope then
    waiting: Option(Waiting),
  )
}

pub type Waiting {
  Waiting(
    source: FnSource,
    // for each outer name it or a function inside it uses, in the order of the
    // text, how the code around it supplies that name, if it does
    free: List(Option(CaptureSeed)),
  )
}

pub type ScopeTree {
  ScopeTree(
    scopes: Dict(ScopeId, Scope),
    functions: Dict(ScopeId, FunctionInfo),
    top_lex: TopLevelLex,
    linker_seeded_exports: Set(String),
    // direct eval caller's with holders as root slots, innermost first
    inherited_with_stack: List(Int),
  )
}

pub type BindingTarget {
  Local(slot: Int, boxed: Bool, kind: BindingKind, declared_kind: BindingKind)
  Global(name: String)
  EvalEnv(name: String)
}

pub type SlotRef {
  SlotRef(slot: Int, boxed: Bool)
}

pub type Resolution {
  Plain(target: BindingTarget)
  WithChain(crossed_slots: List(SlotRef), fallback: BindingTarget)
}

pub type AnalyzeOpts {
  AnalyzeOpts(
    top_lex: TopLevelLex,
    fallthrough: GlobalFallthrough,
    strict: Bool,
    parent_names: Dict(String, Int),
    // a parent name not listed here is boxed, as a direct eval's caller's are
    parent_seeds: Dict(String, CaptureSeed),
    lexical_captures: Dict(LexicalRef, Int),
    // which of lexical_captures the parent holds in boxes
    lexical_captures_boxed: LexicalRefs,
    // false when the root stands in for code that is not there to own them
    root_may_own_lexical: Bool,
    linker_seeded_exports: Set(String),
    // sloppy script root vars get real slots; measured slower, off by default
    module_slot_globals: Bool,
    // box bindings declared outside a try and written inside it
    box_try_writes: Bool,
    // slot indices into parent_names, innermost first
    with_stack: List(Int),
    // blocks that are never live together use the same slots
    share_sibling_slots: Bool,
  )
}

pub fn default_analyze_opts() -> AnalyzeOpts {
  AnalyzeOpts(
    top_lex: LocalLexical,
    fallthrough: ToGlobal,
    strict: False,
    parent_names: dict.new(),
    parent_seeds: dict.new(),
    lexical_captures: dict.new(),
    lexical_captures_boxed: lexical.every_lexical_ref,
    root_may_own_lexical: True,
    linker_seeded_exports: set.new(),
    module_slot_globals: False,
    box_try_writes: False,
    with_stack: [],
    share_sibling_slots: True,
  )
}

pub fn with_object_name(depth: Int, with_id: ScopeId) -> String {
  "<with" <> int.to_string(depth) <> "_" <> int.to_string(with_id) <> ">"
}

pub fn param_shim(idx: Int) -> String {
  "<param" <> int.to_string(idx) <> ">"
}

/// what a name means to code in the scope `from`
pub fn lookup(tree: ScopeTree, from: Scope, name: String) -> Resolution {
  let found = dict.get(from.visible, name_id.of(name))
  let target = case found {
    Ok(Binding(slot:, kind:, boxed:, declared_kind:)) ->
      Local(slot:, boxed:, kind:, declared_kind:)
    Error(Nil) ->
      case function_info(tree, from.function_scope).fallthrough {
        ToGlobal -> Global(name)
        ToEvalEnv -> EvalEnv(name)
      }
  }
  use <- bool.guard(!from.in_with, Plain(target))
  let is_outer = case found {
    Ok(Binding(kind:, ..)) -> kind == CaptureBinding
    Error(Nil) -> True
  }
  let own = own_withs(tree, from, name_id.of(name), [])
  let crossed = case is_outer {
    // §9.1.2.1 inherited withs are probed before the closure env
    True -> list.append(own, inherited_withs(tree, from.function_scope))
    False -> own
  }
  case crossed {
    [] -> Plain(target)
    _ -> WithChain(crossed_slots: crossed, fallback: target)
  }
}

// the objects of the withs of its function that a search for name goes past
// before it finds it, innermost first
fn own_withs(
  tree: ScopeTree,
  scope: Scope,
  name: NameId,
  crossed: List(SlotRef),
) -> List(SlotRef) {
  let crossed_it = case scope.kind {
    With(holder:) -> {
      let assert Some(b) = find(scope, holder)
        as "scope: With(holder) whose holder binding is not in its own scope"
      [binding_ref(b), ..crossed]
    }
    _ -> crossed
  }
  case declares(scope, name), is_function_kind(scope.kind), scope.parent {
    False, False, Some(parent_id) ->
      own_withs(tree, get(tree, parent_id), name, crossed_it)
    True, _, _ -> list.reverse(crossed)
    False, _, _ -> list.reverse(crossed_it)
  }
}

fn declares(scope: Scope, name: NameId) -> Bool {
  list.any(scope.declares, fn(declaration) { declaration.name == name })
}

/// what a name is in this very scope, which at the top of a function may be
/// something captured
pub fn find(scope: Scope, name: String) -> Option(Binding) {
  let id = name_id.of(name)
  case is_function_kind(scope.kind) {
    True -> dict.get(scope.visible, id) |> option.from_result
    False ->
      list.find(scope.declares, fn(declaration) { declaration.name == id })
      |> option.from_result
      |> option.map(fn(declaration) { declaration.binding })
  }
}

/// every name that code right in this scope finds without leaving its function,
/// for a direct eval there
pub fn visible_names(scope: Scope) -> List(VisibleName) {
  use names, name, binding <- dict.fold(scope.visible, [])
  let declared_kind = captured_kind(binding.declared_kind)
  [
    VisibleName(name: name_id.text(name), slot: binding.slot, declared_kind:),
    ..names
  ]
}

/// a captured const stays const, and a let stays in its dead zone
pub fn captured_kind(declared_kind: BindingKind) -> BindingKind {
  case declared_kind {
    ConstBinding | FnNameBinding | LetBinding -> declared_kind
    VarBinding | ParamBinding | CaptureBinding -> CaptureBinding
  }
}

pub fn binding_ref(b: Binding) -> SlotRef {
  SlotRef(slot: b.slot, boxed: b.boxed)
}

// owned slot first, else the capture slot; None at a script or module root
pub fn lexical_slot_in(info: FunctionInfo, ref: LexicalRef) -> Option(Int) {
  case lexical.slot_of(info.lexical, ref) {
    Some(slot) -> Some(slot)
    None -> dict.get(info.lexical_captures, ref) |> option.from_result
  }
}

// parent slots for the child's lexical captures, in interp/call.setup_frame order
pub fn lexical_capture_parent_slots(
  child: FunctionInfo,
  parent: FunctionInfo,
) -> List(Int) {
  use ref <- list.filter_map(lexical.all_lexical_refs)
  use <- bool.guard(!dict.has_key(child.lexical_captures, ref), Error(Nil))
  case lexical.slot_of(parent.lexical, ref) {
    Some(parent_slot) -> Ok(parent_slot)
    None ->
      panic as "scope analyzer recorded a lexical capture the parent has no slot for"
  }
}

// the objects of the withs around a function, innermost first
fn inherited_withs(tree: ScopeTree, fn_id: ScopeId) -> List(SlotRef) {
  let fn_root = get(tree, fn_id)
  case fn_root.parent {
    None -> list.map(tree.inherited_with_stack, SlotRef(slot: _, boxed: True))
    Some(parent) -> {
      use holder <- list.filter_map(enclosing_withs(tree, Some(parent), []))
      use b <- result.map(dict.get(fn_root.visible, name_id.of(holder)))
      SlotRef(slot: b.slot, boxed: True)
    }
  }
}

fn enclosing_withs(
  tree: ScopeTree,
  scope_id: Option(ScopeId),
  outside_in: List(String),
) -> List(String) {
  case scope_id {
    None -> list.reverse(outside_in)
    Some(id) -> {
      let scope = get(tree, id)
      enclosing_withs(tree, scope.parent, case scope.kind {
        With(holder:) -> [holder, ..outside_in]
        _ -> outside_in
      })
    }
  }
}

pub fn function_info(tree: ScopeTree, scope_id: ScopeId) -> FunctionInfo {
  let assert Ok(info) = dict.get(tree.functions, scope_id)
    as "scope.function_info: not a function scope"
  info
}

pub fn get(tree: ScopeTree, scope_id: ScopeId) -> Scope {
  let assert Ok(scope) = dict.get(tree.scopes, scope_id)
    as "scope.get: unknown ScopeId"
  scope
}
