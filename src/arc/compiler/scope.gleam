import arc/bytecode/lexical.{
  type LexicalRef, type LexicalRefs, type LexicalSlots,
}
import arc/compiler/name_id.{type NameId}
import arc/internal/quick_dict
import arc/parser/ast.{type Span}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set.{type Set}

/// where the vars of a unit's own code go when it has no slots for them
pub type VarsGoTo {
  ToGlobal
  // those of a sloppy direct eval in a function
  ToHolder(Holder)
}

/// An object that code looks for names in while it runs: that of a with
/// statement, or what the direct evals of a sloppy function declare in it
pub type Holder {
  // the variable that has the object. One for evals has undefined until the
  // first of them declares something
  Holder(variable: NameId, of_with: Bool)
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

// declared_kind survives capture so a captured const stays const. once is set for
// a boxed name that just one place writes, and no more than once, so that a value
// found in the box stays there
pub type Binding {
  Binding(
    slot: Int,
    kind: BindingKind,
    boxed: Bool,
    once: Bool,
    declared_kind: BindingKind,
    // how many holders are around its declaration
    within: Int,
  )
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
    // those around code in here, innermost first
    holders: List(Holder),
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
  FnArrow
  /// a method of an object literal or a class, never a class constructor
  FnMethod
}

/// a function that can be left for its first call
pub type FnSource {
  FnSource(
    form: FnForm,
    // whether the code around it is strict
    strict: Bool,
  )
}

/// how the code around a function compiled alone hands it one captured name
pub type CaptureSeed {
  CaptureSeed(boxed: Bool, once: Bool, declared_kind: BindingKind, within: Int)
}

/// a variable that a direct eval can use, with where its caller has it
pub type VisibleName {
  VisibleName(name: String, slot: Int, declared_kind: BindingKind, within: Int)
}

pub type FunctionInfo {
  FunctionInfo(
    local_count: Int,
    lexical: LexicalSlots,
    lexical_boxed: LexicalRefs,
    captures: List(NameCapture),
    lexical_captures: Dict(LexicalRef, Int),
    vars_go_to: VarsGoTo,
    contains_direct_eval: Bool,
    eval_in_subtree: Bool,
    // it or an arrow in it may read a property of super
    reads_home_object: Bool,
    annexb_candidates: List(String),
    is_strict: Bool,
    // the functions right inside it, in the order emit takes them
    functions: List(ScopeId),
    // Some when the parser left it for its first call to compile. It has no
    // Scope then
    waiting: Option(Waiting),
    // where its text is, or no_span if `String(f)` can't show it
    text: Span,
  )
}

pub type Waiting {
  Waiting(
    // where its syntax is packed (see packed_syntax)
    at: Int,
    // for each outer name it or a function inside it uses, in the order of the
    // text, how the code around it supplies that name, if it does
    free: List(Option(CaptureSeed)),
    // how many holders are around it. They come after the names it captures
    holders: Int,
  )
}

pub type ScopeTree {
  ScopeTree(
    scopes: Dict(ScopeId, Scope),
    functions: Dict(ScopeId, FunctionInfo),
    top_lex: TopLevelLex,
    linker_seeded_exports: Set(String),
  )
}

pub type BindingTarget {
  Local(
    slot: Int,
    boxed: Bool,
    once: Bool,
    kind: BindingKind,
    declared_kind: BindingKind,
  )
  Global(name: String)
}

pub type SlotRef {
  SlotRef(slot: Int, boxed: Bool)
}

/// a holder that a search for a name goes past, where the code has it
pub type Crossed {
  Crossed(object: SlotRef, of_with: Bool)
}

pub type Resolution {
  Plain(target: BindingTarget)
  // the holders to ask first, innermost first
  WithChain(crossed: List(Crossed), fallback: BindingTarget)
}

pub type AnalyzeOpts {
  AnalyzeOpts(
    top_lex: TopLevelLex,
    vars_go_to: VarsGoTo,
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
    // those around the unit, innermost first. Their variables are among
    // parent_names
    holders: List(Holder),
    // blocks that are never live together use the same slots
    share_sibling_slots: Bool,
  )
}

pub fn default_analyze_opts() -> AnalyzeOpts {
  AnalyzeOpts(
    top_lex: LocalLexical,
    vars_go_to: ToGlobal,
    strict: False,
    parent_names: dict.new(),
    parent_seeds: dict.new(),
    lexical_captures: dict.new(),
    lexical_captures_boxed: lexical.every_lexical_ref,
    root_may_own_lexical: True,
    linker_seeded_exports: set.new(),
    module_slot_globals: False,
    box_try_writes: False,
    holders: [],
    share_sibling_slots: True,
  )
}

pub fn with_object_name(depth: Int, with_id: ScopeId) -> String {
  "<with" <> int.to_string(depth) <> "_" <> int.to_string(with_id) <> ">"
}

pub fn param_shim(idx: Int) -> String {
  "<param" <> int.to_string(idx) <> ">"
}

/// the variable that holds what direct evals declare in the function, or the
/// body block of one, whose scope is `id`
pub fn eval_vars_name(id: ScopeId) -> String {
  "<vars" <> int.to_string(id) <> ">"
}

/// what a name means to code in the scope `from`
pub fn lookup(from: Scope, name: String) -> Resolution {
  let #(target, within) = case quick_dict.get(from.visible, name_id.of(name)) {
    Ok(Binding(slot:, kind:, boxed:, once:, declared_kind:, within:)) -> #(
      Local(slot:, boxed:, once:, kind:, declared_kind:),
      within,
    )
    Error(Nil) -> #(Global(name), 0)
  }
  case from.holders {
    [] -> Plain(target)
    holders ->
      case list.take(holders, list.length(holders) - within) {
        [] -> Plain(target)
        crossed ->
          WithChain(
            crossed: list.map(crossed, crossed_in(from, _)),
            fallback: target,
          )
      }
  }
}

fn crossed_in(scope: Scope, holder: Holder) -> Crossed {
  Crossed(object: holder_ref(scope, holder), of_with: holder.of_with)
}

/// where code in the scope has one of its holders
pub fn holder_ref(scope: Scope, holder: Holder) -> SlotRef {
  let assert Ok(binding) = quick_dict.get(scope.visible, holder.variable)
    as "scope: a holder that the code around it doesn't see"
  binding_ref(binding)
}

/// what a name is in this very scope, which at the top of a function may be
/// something captured
pub fn find(scope: Scope, name: String) -> Option(Binding) {
  let id = name_id.of(name)
  case is_function_kind(scope.kind) {
    True -> quick_dict.get(scope.visible, id) |> option.from_result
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
  [visible_name(name_id.text(name), binding), ..names]
}

pub fn visible_name(name: String, binding: Binding) -> VisibleName {
  let Binding(slot:, declared_kind:, within:, ..) = binding
  VisibleName(
    name:,
    slot:,
    declared_kind: captured_kind(declared_kind),
    within:,
  )
}

/// what a direct eval in a catch calls the variable that the catch parameter of
/// this name hides
pub fn past_catch(name: String) -> String {
  "^" <> name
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
    None -> quick_dict.get(info.lexical_captures, ref) |> option.from_result
  }
}

// parent slots for the child's lexical captures, in interp/call.setup_frame order
pub fn lexical_capture_parent_slots(
  child: FunctionInfo,
  parent: FunctionInfo,
) -> List(Int) {
  use ref <- list.filter_map(lexical.all_lexical_refs)
  use <- bool.guard(
    !quick_dict.has_key(child.lexical_captures, ref),
    Error(Nil),
  )
  case lexical.slot_of(parent.lexical, ref) {
    Some(parent_slot) -> Ok(parent_slot)
    None ->
      panic as "scope analyzer recorded a lexical capture the parent has no slot for"
  }
}

pub fn function_info(tree: ScopeTree, scope_id: ScopeId) -> FunctionInfo {
  let assert Ok(info) = quick_dict.get(tree.functions, scope_id)
    as "scope.function_info: not a function scope"
  info
}

pub fn get(tree: ScopeTree, scope_id: ScopeId) -> Scope {
  let assert Ok(scope) = quick_dict.get(tree.scopes, scope_id)
    as "scope.get: unknown ScopeId"
  scope
}
