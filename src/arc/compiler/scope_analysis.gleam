import arc/bytecode/lexical.{
  type LexicalRef, type LexicalRefs, type LexicalSlots, ActiveFuncRef,
  HomeObjectRef, NewTargetRef, ThisRef,
}
import arc/compiler/scope.{
  type AnalyzeOpts, type Binding, type BindingKind, type FunctionInfo,
  type GlobalFallthrough, type NameCapture, type Scope, type ScopeId,
  type ScopeKind, type ScopeTree, Binding, Block, CaptureBinding, Catch,
  ClassBody, ClassStaticBlock, ConstBinding, FnNameBinding, Function,
  FunctionInfo, LetBinding, LocalLexical, Module, NameCapture, ParamBinding,
  Scope, ScopeTree, Script, ToEvalEnv, ToGlobal, VarBinding, With,
  child_function_scopes, function_info, get, is_function_kind, root_scope_id,
}
import arc/compiler/scope_builder.{
  type RawFunctionInfo, type RawScope, type ScopeBuilder, FnDeclSource,
  OtherSource, RawScope, SwitchTestSource,
}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import gleam/string

type FinalizeState {
  FinalizeState(
    scopes: Dict(ScopeId, Scope),
    functions: Dict(ScopeId, FunctionInfo),
  )
}

fn blank_function_info(
  raw: RawFunctionInfo,
  fallthrough: GlobalFallthrough,
) -> FunctionInfo {
  FunctionInfo(
    local_count: 0,
    lexical: lexical.NoLexicalSlots,
    lexical_boxed: lexical.no_lexical_refs,
    captures: [],
    lexical_captures: dict.new(),
    slot_by_name: dict.new(),
    fallthrough:,
    contains_direct_eval: False,
    eval_in_subtree: False,
    reads_home_object: True,
    annexb_candidates: [],
    is_arrow: raw.is_arrow,
    is_derived_constructor: raw.is_derived_constructor,
    packed_at: raw.packed_at,
    free: set.new(),
  )
}

/// what is known of a function and the functions inside it before the code
/// around it is
pub opaque type Inside {
  Inside(
    top: ScopeId,
    tree: ScopeTree,
    reads: OwnReads,
    // the top's own and those of the arrows in it
    lexical_refs: LexicalRefs,
    subtree_by_fn: Dict(ScopeId, SubtreeFacts),
    writes: WriteFacts,
  )
}

/// the outer names it uses, in the order its captures are laid out
pub fn outer_names(inside: Inside) -> List(String) {
  subtree_facts(inside.subtree_by_fn, inside.top).transitive_free
  |> set.to_list
  |> list.sort(string.compare)
}

/// whether it uses this, new.target and the like of the code around it, or has
/// them used by the arrows in it
pub fn lexical_refs(inside: Inside) -> LexicalRefs {
  inside.lexical_refs
}

/// the names that one of its functions reads itself and does not declare
pub fn own_free_names(inside: Inside, fn_id: ScopeId) -> List(String) {
  dict.get(inside.reads.free, fn_id) |> result.unwrap(set.new()) |> set.to_list
}

/// whether that function reads an `arguments` it declares itself
pub fn reads_arguments(inside: Inside, fn_id: ScopeId) -> Bool {
  set.contains(inside.reads.arguments, fn_id)
}

/// how each name is written that the function declares and one inside it captures
pub fn captured_writes(
  inside: Inside,
  fn_id: ScopeId,
) -> Dict(Declared, Written) {
  case dict.get(inside.writes.assigned, fn_id) {
    Error(Nil) -> dict.new()
    Ok(assigned) -> {
      let captured = {
        use captured, child_id <- list.fold(
          child_function_scopes(inside.tree, fn_id),
          set.new(),
        )
        subtree_facts(inside.subtree_by_fn, child_id).transitive_free
        |> set.union(captured)
      }
      use declared, _written <- dict.filter(assigned)
      set.contains(captured, declared.1)
    }
  }
}

/// Forgets everything inside the function `fn_id`, whose parse began at the
/// reading `before` of the builder and has just ended. It keeps only what the
/// code around it can see: the outer names it reads and writes, and its use of
/// this, new.target and the like. The code around it then analyses the same
/// as it would with the function whole. Don't use it on a function that holds
/// a direct eval. Returns what it forgot too.
pub fn forget_inside(
  builder: ScopeBuilder,
  fn_id: ScopeId,
  before before: ScopeBuilder,
) -> #(ScopeBuilder, Inside) {
  let opts = scope.default_analyze_opts()
  let acc =
    finalize_scope(
      builder,
      opts,
      FinalizeState(scopes: dict.new(), functions: dict.new()),
      fn_id,
      dict.new(),
      inherited_strict: False,
      top: 0,
      // only names come out of this
      fixed_slots: NoSlots,
    )
  let acc = hoist_annexb_block_functions(builder, acc, opts)
  // nothing outside the function is in this tree, so it is the top of it
  let assert Ok(top) = dict.get(acc.scopes, fn_id)
    as "scope_analysis.forget_inside: the function was not finalized"
  let tree =
    ScopeTree(
      scopes: dict.insert(acc.scopes, fn_id, Scope(..top, parent: None)),
      functions: acc.functions,
      children_at: builder.children_at,
      top_lex: opts.top_lex,
      linker_seeded_exports: opts.linker_seeded_exports,
      inherited_with_stack: opts.with_stack,
    )
  let #(refs, writes, try_writes) =
    scope_builder.recorded_since(builder, before)
  let reads = resolve_own_reads(tree, builder, refs)
  let own_by_fn =
    collect_own_facts(
      tree,
      reads.free,
      builder.own_lexical_refs,
      fn_id,
      dict.new(),
    )
  let subtree_by_fn =
    collect_subtree_facts(
      tree,
      own_by_fn,
      scopes_by_function(tree),
      fn_id,
      dict.new(),
    )
  let facts =
    collect_write_facts(
      tree,
      builder,
      subtree_by_fn,
      reads.arguments,
      writes_by_function(tree, builder, writes, fn(ref) { ref.scope }),
      writes_by_function(tree, builder, try_writes, fn(ref) { ref.scope }),
      fn_id,
      WriteFacts(
        assigned: dict.new(),
        try_assigned: dict.new(),
        refs_arguments: set.new(),
        outward: dict.new(),
      ),
    )
  let outward =
    dict.get(facts.outward, fn_id)
    |> result.unwrap(Outward(writes: dict.new(), try_writes: []))
  let lexical_refs = own_facts(own_by_fn, fn_id).lexical_refs
  let forgotten =
    scope_builder.forget_inside(
      builder,
      fn_id,
      before:,
      free: set.to_list(subtree_facts(subtree_by_fn, fn_id).transitive_free),
      writes: dict.to_list(outward.writes),
      try_writes: list.map(outward.try_writes, fn(write) {
        case write.1 {
          TryAbove(try_scope) -> #(write.0, Some(try_scope))
          TryHere(_) | TryBelow -> #(write.0, None)
        }
      }),
      lexical_refs:,
    )
  let inside =
    Inside(
      top: fn_id,
      tree:,
      reads:,
      lexical_refs:,
      subtree_by_fn:,
      writes: facts,
    )
  #(forgotten, inside)
}

pub fn finalize(builder: ScopeBuilder, opts: AnalyzeOpts) -> ScopeTree {
  let root_raw = scope_builder.scope_at(builder, root_scope_id)
  let parent_declared_kind = case root_raw.kind {
    Module -> ConstBinding
    Script
    | Function
    | Block
    | Catch
    | With(_)
    | ClassBody
    | ClassStaticBlock -> CaptureBinding
  }
  let parent_bindings =
    dict.map_values(opts.parent_names, fn(name, slot) {
      let scope.CaptureSeed(boxed:, once:, declared_kind:) =
        dict.get(opts.parent_seeds, name)
        |> result.unwrap(scope.CaptureSeed(True, False, parent_declared_kind))
      Binding(slot:, kind: CaptureBinding, boxed:, once:, declared_kind:)
    })
  // with_stack indexes parent_names so it adds no slots
  let root_base =
    dict.size(opts.parent_names) + dict.size(opts.lexical_captures)
  // owner iff root_base == 0, not merely empty lexical_captures
  let script_root_owns_lexical =
    opts.root_may_own_lexical && root_raw.kind == Script && root_base == 0
  let #(root_local_count, root_lexical) = case script_root_owns_lexical {
    True -> #(
      root_base + lexical.owned_lexical_slot_count,
      lexical.OwnedLexicalSlots(base: root_base),
    )
    False -> #(root_base, lexical.NoLexicalSlots)
  }
  let root_fn =
    FunctionInfo(
      ..blank_function_info(
        scope_builder.fn_info_at(builder, root_scope_id),
        opts.fallthrough,
      ),
      local_count: root_local_count,
      lexical: root_lexical,
      lexical_captures: opts.lexical_captures,
      slot_by_name: opts.parent_names,
    )
  let acc =
    FinalizeState(
      scopes: dict.new(),
      functions: dict.from_list([#(root_scope_id, root_fn)]),
    )
  let acc =
    finalize_scope(
      builder,
      opts,
      acc,
      root_scope_id,
      parent_bindings,
      inherited_strict: opts.strict,
      top: root_local_count,
      fixed_slots: functions_with_own_eval(builder, opts),
    )
  let acc = hoist_annexb_block_functions(builder, acc, opts)
  let tree =
    ScopeTree(
      scopes: acc.scopes,
      functions: acc.functions,
      children_at: builder.children_at,
      top_lex: opts.top_lex,
      linker_seeded_exports: opts.linker_seeded_exports,
      inherited_with_stack: opts.with_stack,
    )
  analyze_captures(
    tree,
    builder,
    box_try_writes: opts.box_try_writes,
    parent_lexical_boxed: opts.lexical_captures_boxed,
  )
}

fn finalize_scope(
  builder: ScopeBuilder,
  opts: AnalyzeOpts,
  acc: FinalizeState,
  scope_id: ScopeId,
  seed_bindings: Dict(String, Binding),
  inherited_strict inherited_strict: Bool,
  top top: Int,
  fixed_slots fixed_slots: FixedSlots,
) -> FinalizeState {
  let raw = scope_builder.scope_at(builder, scope_id)
  let is_strict = raw.is_strict || inherited_strict
  let fn_id = raw.function_scope
  let info = case dict.get(acc.functions, fn_id), is_function_kind(raw.kind) {
    Ok(info), _ -> info
    Error(Nil), True ->
      blank_function_info(
        scope_builder.fn_info_at(builder, scope_id),
        opts.fallthrough,
      )
    Error(Nil), False ->
      panic as "scope_analysis.finalize_scope: function_scope FunctionInfo missing (pre-order invariant violated)"
  }
  // the first free slot here: past the enclosing scopes' when blocks share,
  // past every slot the function has handed out when they do not
  let top = case is_function_kind(raw.kind) || keeps_slots(fixed_slots, fn_id) {
    True -> info.local_count
    False -> top
  }
  let #(bindings, info, top) = case fixed_slots {
    NoSlots -> #(names_without_slots(raw), info, top)
    EveryFunction | Functions(_) ->
      hand_out_slots(opts, raw, seed_bindings, info, top)
  }
  let scope =
    Scope(
      id: raw.id,
      parent: raw.parent,
      function_scope: raw.function_scope,
      kind: raw.kind,
      bindings:,
      contains_direct_eval: raw.contains_direct_eval,
      annexb_blocked: set.new(),
      is_strict:,
      is_var_boundary: raw.is_var_boundary,
      declared_before_use: raw.declared_before_use,
    )
  let acc =
    FinalizeState(
      scopes: dict.insert(acc.scopes, scope_id, scope),
      functions: dict.insert(acc.functions, fn_id, info),
    )
  use acc, child_id <- list.fold(
    scope_builder.children_newest_first(builder, scope_id),
    acc,
  )
  finalize_scope(
    builder,
    opts,
    acc,
    child_id,
    dict.new(),
    inherited_strict: is_strict,
    top:,
    fixed_slots:,
  )
}

fn names_without_slots(raw: RawScope) -> Dict(String, Binding) {
  use _name, rb <- dict.map_values(raw.bindings)
  Binding(
    slot: 0,
    kind: rb.kind,
    boxed: False,
    once: False,
    declared_kind: rb.kind,
  )
}

fn hand_out_slots(
  opts: AnalyzeOpts,
  raw: RawScope,
  seed_bindings: Dict(String, Binding),
  info: FunctionInfo,
  top: Int,
) -> #(Dict(String, Binding), FunctionInfo, Int) {
  let in_decl_order =
    raw.bindings
    |> dict.to_list
    |> list.filter(fn(entry) {
      root_binding_is_local(raw.kind, raw.id, opts, entry.1.kind)
    })
    |> list.sort(fn(a, b) { int.compare(a.1.decl_order, b.1.decl_order) })
  // seeds win, except names a strict direct eval declares itself
  let strict_eval_root = opts.strict && raw.kind == Script
  use #(bindings, info, top) as folded, #(name, rb) <- list.fold(
    in_decl_order,
    #(seed_bindings, info, top),
  )
  let keep_seeded =
    dict.has_key(bindings, name)
    && !{ strict_eval_root && dict.has_key(seed_bindings, name) }
  use <- bool.guard(keep_seeded, folded)
  // §10.2.11 step 28: user formals past the shims become let (tdz)
  let past_shims =
    raw.non_simple_shim_count > 0 && rb.decl_order >= raw.non_simple_shim_count
  let kind = case rb.kind, past_shims {
    ParamBinding, True -> LetBinding
    kind, _ -> kind
  }
  let #(binding, info) = name_slot(info, top, name, kind)
  #(dict.insert(bindings, name, binding), info, top + 1)
}

type FixedSlots {
  // every binding says slot 0
  NoSlots
  EveryFunction
  Functions(Set(ScopeId))
}

fn keeps_slots(fixed: FixedSlots, fn_id: ScopeId) -> Bool {
  case fixed {
    NoSlots | EveryFunction -> True
    Functions(ids) -> set.contains(ids, fn_id)
  }
}

// a direct eval finds its caller's variables by name, one slot to a name
fn functions_with_own_eval(
  builder: ScopeBuilder,
  opts: AnalyzeOpts,
) -> FixedSlots {
  case opts.share_sibling_slots, builder.eval_marks {
    False, _ -> EveryFunction
    True, 0 -> Functions(set.new())
    True, _ ->
      Functions({
        use ids, _id, raw <- dict.fold(builder.scopes, set.new())
        case raw.contains_direct_eval {
          True -> set.insert(ids, raw.function_scope)
          False -> ids
        }
      })
  }
}

fn push_named_slot(
  info: FunctionInfo,
  name: String,
  kind: BindingKind,
) -> #(Binding, FunctionInfo) {
  name_slot(info, info.local_count, name, kind)
}

fn name_slot(
  info: FunctionInfo,
  slot: Int,
  name: String,
  kind: BindingKind,
) -> #(Binding, FunctionInfo) {
  let slot_by_name = case dict.has_key(info.slot_by_name, name) {
    True -> info.slot_by_name
    False -> dict.insert(info.slot_by_name, name, slot)
  }
  #(
    Binding(slot:, kind:, boxed: False, once: False, declared_kind: kind),
    FunctionInfo(
      ..info,
      local_count: int.max(info.local_count, slot + 1),
      slot_by_name:,
    ),
  )
}

// sloppy script root vars and repl lexicals get no local slot
fn root_binding_is_local(
  scope_kind: ScopeKind,
  scope_id: ScopeId,
  opts: AnalyzeOpts,
  kind: BindingKind,
) -> Bool {
  use <- bool.guard(scope_id != root_scope_id, True)
  case scope_kind {
    Script ->
      case kind {
        VarBinding -> opts.strict || opts.module_slot_globals
        LetBinding | ConstBinding -> opts.top_lex == LocalLexical
        ParamBinding | CaptureBinding | FnNameBinding -> True
      }
    Module
    | Function
    | Block
    | Catch
    | With(_)
    | ClassBody
    | ClassStaticBlock -> True
  }
}

// §B.3.2-6 annex b var twins, decided once the whole body is known
fn hoist_annexb_block_functions(
  builder: ScopeBuilder,
  acc: FinalizeState,
  opts: AnalyzeOpts,
) -> FinalizeState {
  use acc, fn_id <- list.fold(dict.keys(acc.functions), acc)
  let raw_fi = scope_builder.fn_info_at(builder, fn_id)
  use <- bool.guard(raw_fi.annexb_candidates == [], acc)
  let var_is_local =
    root_binding_is_local(
      scope_builder.scope_at(builder, fn_id).kind,
      fn_id,
      opts,
      VarBinding,
    )
  use acc, #(block_id, name) <- list.fold(raw_fi.annexb_candidates, acc)
  case annexb_walk_blocked(builder, block_id, fn_id, name) {
    True -> mark_annexb_blocked(acc, block_id, name)
    False -> hoist_annexb_twin(acc, fn_id, name, declare: var_is_local)
  }
}

fn mark_annexb_blocked(
  acc: FinalizeState,
  block_id: ScopeId,
  name: String,
) -> FinalizeState {
  let assert Ok(block) = dict.get(acc.scopes, block_id)
    as "scope_analysis: Annex-B block absent from finalized scopes"
  let block =
    Scope(..block, annexb_blocked: set.insert(block.annexb_blocked, name))
  FinalizeState(..acc, scopes: dict.insert(acc.scopes, block_id, block))
}

fn hoist_annexb_twin(
  acc: FinalizeState,
  fn_id: ScopeId,
  name: String,
  declare declare: Bool,
) -> FinalizeState {
  let assert Ok(info) = dict.get(acc.functions, fn_id)
    as "scope_analysis.hoist_annexb_block_functions: FunctionInfo missing"
  let assert Ok(fn_scope) = dict.get(acc.scopes, fn_id)
    as "scope_analysis.hoist_annexb_block_functions: fn-root Scope missing"
  let #(fn_scope, info) = case
    declare && !dict.has_key(fn_scope.bindings, name)
  {
    False -> #(fn_scope, info)
    True -> {
      let #(binding, info) = push_named_slot(info, name, VarBinding)
      let bindings = dict.insert(fn_scope.bindings, name, binding)
      #(Scope(..fn_scope, bindings:), info)
    }
  }
  let info =
    FunctionInfo(..info, annexb_candidates: [name, ..info.annexb_candidates])
  FinalizeState(
    scopes: dict.insert(acc.scopes, fn_id, fn_scope),
    functions: dict.insert(acc.functions, fn_id, info),
  )
}

// would var name be an early error between the block and fn_id
fn annexb_walk_blocked(
  builder: ScopeBuilder,
  from_block: ScopeId,
  fn_id: ScopeId,
  name: String,
) -> Bool {
  case scope_builder.scope_at(builder, from_block).parent {
    None -> False
    Some(parent_id) -> annexb_check_chain(builder, parent_id, fn_id, name)
  }
}

fn annexb_check_chain(
  builder: ScopeBuilder,
  scope_id: ScopeId,
  fn_id: ScopeId,
  name: String,
) -> Bool {
  let raw = scope_builder.scope_at(builder, scope_id)
  use <- bool.guard(annexb_blocked_by(raw, name), True)
  use <- bool.guard(scope_id == fn_id, False)
  case raw.parent {
    None -> False
    Some(parent_id) -> annexb_check_chain(builder, parent_id, fn_id, name)
  }
}

fn annexb_blocked_by(raw: RawScope, name: String) -> Bool {
  case scope_builder.raw_binding_kind(raw, name), raw.kind {
    None, _ -> False
    // §B.3.4 only a simple catch param is var-transparent
    Some(_), Catch -> !raw.catch_param_simple
    Some(LetBinding), _ | Some(ConstBinding), _ | Some(FnNameBinding), _ -> True
    // §B.3.2.1 a same-named formal suppresses the twin
    Some(ParamBinding), _ -> True
    Some(VarBinding), _ | Some(CaptureBinding), _ -> False
  }
}

fn nearest_finalized(
  tree: ScopeTree,
  builder: ScopeBuilder,
  scope_id: ScopeId,
) -> Option(ScopeId) {
  case dict.has_key(tree.scopes, scope_id) {
    True -> Some(scope_id)
    False ->
      case dict.get(builder.scopes, scope_id) {
        Ok(RawScope(parent: Some(parent_id), ..)) ->
          nearest_finalized(tree, builder, parent_id)
        Ok(RawScope(parent: None, ..)) | Error(Nil) -> None
      }
  }
}

// the scope of fn_id that declares name, looking outward from scope_id and
// never past the function's own root
fn declared_within(
  tree: ScopeTree,
  scope_id: ScopeId,
  name: String,
  fn_id: ScopeId,
) -> Option(Scope) {
  declared_from(tree, get(tree, scope_id), name, fn_id)
}

fn declared_from(
  tree: ScopeTree,
  scope: Scope,
  name: String,
  fn_id: ScopeId,
) -> Option(Scope) {
  case dict.get(scope.bindings, name), scope.parent {
    _, _ if scope.function_scope != fn_id -> None
    Ok(_), _ -> Some(scope)
    Error(Nil), Some(parent) -> declared_within(tree, parent, name, fn_id)
    Error(Nil), None -> None
  }
}

// whether a scope further out in the same function declares it too
fn declared_above(
  tree: ScopeTree,
  scope_id: ScopeId,
  name: String,
  fn_id: ScopeId,
) -> Option(Scope) {
  use parent <- option.then(get(tree, scope_id).parent)
  declared_within(tree, parent, name, fn_id)
}

type OwnReads {
  OwnReads(
    // per function, the names it reads itself and does not declare
    free: Dict(ScopeId, Set(String)),
    // functions that read an `arguments` they declare themselves
    arguments: Set(ScopeId),
  )
}

// each read is settled inside the function it is written in: either that
// function declares the name or it is free there
fn resolve_own_reads(
  tree: ScopeTree,
  builder: ScopeBuilder,
  refs: List(scope_builder.NameRef),
) -> OwnReads {
  use reads, ref <- list.fold(
    refs,
    OwnReads(free: dict.new(), arguments: set.new()),
  )
  // ref.scope may be a pruned tombstone; start from a live ancestor
  let #(ref_fn, declared) = case dict.get(tree.scopes, ref.scope) {
    Ok(scope) -> #(
      scope.function_scope,
      declared_from(tree, scope, ref.name, scope.function_scope),
    )
    Error(Nil) -> {
      let ref_fn = scope_builder.scope_at(builder, ref.scope).function_scope
      let declared =
        nearest_finalized(tree, builder, ref.scope)
        |> option.then(declared_within(tree, _, ref.name, ref_fn))
      #(ref_fn, declared)
    }
  }
  case declared, ref.name {
    Some(_), "arguments" ->
      OwnReads(..reads, arguments: set.insert(reads.arguments, ref_fn))
    Some(_), _ -> reads
    None, name -> {
      let free = case dict.get(reads.free, ref_fn) {
        Ok(names) -> set.insert(names, name)
        Error(Nil) -> set.from_list([name])
      }
      OwnReads(..reads, free: dict.insert(reads.free, ref_fn, free))
    }
  }
}

// where the try block of a guarded write is, seen from one function
type TrySide {
  TryHere(ScopeId)
  // in a function further out
  TryAbove(ScopeId)
  // in a function further in, so the write and its try look outward alike
  TryBelow
}

// what a function, with everything inside it, writes that it does not declare
type Outward {
  Outward(
    // the latest order stamp of each name
    writes: Dict(String, ScopeId),
    try_writes: List(#(String, TrySide)),
  )
}

/// a name, and the scope that declares it
pub type Declared =
  #(ScopeId, String)

pub type Written {
  Written(
    // when the latest write has been made, as an order stamp
    latest: ScopeId,
    // whether there is one write, which can't be made again
    once: Bool,
  )
}

type WriteFacts {
  WriteFacts(
    // per function, how each of its names is written
    assigned: Dict(ScopeId, Dict(Declared, Written)),
    try_assigned: Dict(ScopeId, Set(String)),
    refs_arguments: Set(ScopeId),
    outward: Dict(ScopeId, Outward),
  )
}

// a write, and the live scope the search for its name starts from
type OwnWrite(ref) {
  OwnWrite(start: ScopeId, ref: ref)
}

// writes filed under the function they are written in
fn writes_by_function(
  tree: ScopeTree,
  builder: ScopeBuilder,
  refs: List(ref),
  scope_of: fn(ref) -> ScopeId,
) -> Dict(ScopeId, List(OwnWrite(ref))) {
  use by_fn, ref <- list.fold(refs, dict.new())
  case nearest_finalized(tree, builder, scope_of(ref)) {
    None -> by_fn
    Some(start) -> {
      use prev <- dict.upsert(by_fn, get(tree, start).function_scope)
      [OwnWrite(start:, ref:), ..option.unwrap(prev, [])]
    }
  }
}

// children first: a function settles the writes to names it declares and
// passes the rest outward, treating its children's writes like its own
fn collect_write_facts(
  tree: ScopeTree,
  builder: ScopeBuilder,
  subtree_by_fn: Dict(ScopeId, SubtreeFacts),
  own_arguments: Set(ScopeId),
  writes_by_fn: Dict(ScopeId, List(OwnWrite(scope_builder.AssignRef))),
  try_writes_by_fn: Dict(ScopeId, List(OwnWrite(scope_builder.TryAssignRef))),
  fn_id: ScopeId,
  acc: WriteFacts,
) -> WriteFacts {
  let children = child_function_scopes(tree, fn_id)
  let acc =
    list.fold(children, acc, fn(acc, child_id) {
      collect_write_facts(
        tree,
        builder,
        subtree_by_fn,
        own_arguments,
        writes_by_fn,
        try_writes_by_fn,
        child_id,
        acc,
      )
    })
  let outward_of = fn(child_id) {
    dict.get(acc.outward, child_id)
    |> result.unwrap(Outward(writes: dict.new(), try_writes: []))
  }

  // names this function declares, and names it passes outward
  let writes = {
    use #(here, out) as filed, OwnWrite(start:, ref:) <- list.fold(
      dict.get(writes_by_fn, fn_id) |> result.unwrap([]),
      #(dict.new(), dict.new()),
    )
    case declared_within(tree, start, ref.name, fn_id), children {
      None, _ -> #(here, file_write(out, ref.name, ref.order_stamp))
      // nothing inside could capture it
      Some(_), [] -> filed
      Some(scope), _ -> {
        let written =
          Written(
            latest: scope_builder.settled_stamp(builder, ref, scope.id),
            once: !scope_builder.may_repeat(builder, ref, scope.id),
          )
        #(file_own_write(here, #(scope.id, ref.name), written), out)
      }
    }
  }
  let #(assigned_here, writes_out) = {
    use filed, child_id <- list.fold(children, writes)
    case get(tree, child_id).parent {
      None -> filed
      Some(site) -> {
        use #(here, out), name, stamp <- dict.fold(
          outward_of(child_id).writes,
          filed,
        )
        case declared_within(tree, site, name, fn_id) {
          None -> #(here, file_write(out, name, stamp))
          // the function may be called again and again
          Some(scope) -> {
            let written = Written(latest: stamp, once: False)
            #(file_own_write(here, #(scope.id, name), written), out)
          }
        }
      }
    }
  }

  let try_side = fn(try_scope) {
    case dict.get(builder.scopes, try_scope) {
      Ok(raw) if raw.function_scope == fn_id -> TryHere(try_scope)
      Ok(_) | Error(Nil) -> TryAbove(try_scope)
    }
  }
  let try_writes = {
    use filed, OwnWrite(start:, ref:) <- list.fold(
      dict.get(try_writes_by_fn, fn_id) |> result.unwrap([]),
      #(set.new(), []),
    )
    let side = try_side(ref.try_scope)
    file_try_write(tree, builder, fn_id, start, ref.name, side, filed)
  }
  let #(try_assigned_here, try_writes_out) = {
    use filed, child_id <- list.fold(children, try_writes)
    case get(tree, child_id).parent {
      None -> filed
      Some(site) -> {
        use filed, #(name, side) <- list.fold(
          outward_of(child_id).try_writes,
          filed,
        )
        let side = case side {
          TryAbove(try_scope) -> try_side(try_scope)
          TryHere(_) | TryBelow -> TryBelow
        }
        file_try_write(tree, builder, fn_id, site, name, side, filed)
      }
    }
  }

  let reads_arguments =
    set.contains(own_arguments, fn_id)
    || list.any(children, fn(child_id) {
      let free = subtree_facts(subtree_by_fn, child_id).transitive_free
      case set.contains(free, "arguments"), get(tree, child_id).parent {
        True, Some(site) ->
          option.is_some(declared_within(tree, site, "arguments", fn_id))
        _, _ -> False
      }
    })

  WriteFacts(
    assigned: case dict.is_empty(assigned_here) {
      True -> acc.assigned
      False -> dict.insert(acc.assigned, fn_id, assigned_here)
    },
    try_assigned: case set.is_empty(try_assigned_here) {
      True -> acc.try_assigned
      False -> dict.insert(acc.try_assigned, fn_id, try_assigned_here)
    },
    refs_arguments: case reads_arguments {
      True -> set.insert(acc.refs_arguments, fn_id)
      False -> acc.refs_arguments
    },
    outward: dict.insert(
      acc.outward,
      fn_id,
      Outward(writes: writes_out, try_writes: try_writes_out),
    ),
  )
}

fn file_own_write(
  filed: Dict(Declared, Written),
  name: Declared,
  written: Written,
) -> Dict(Declared, Written) {
  use prev <- dict.upsert(filed, name)
  case prev {
    Some(Written(latest:, ..)) ->
      Written(latest: int.max(latest, written.latest), once: False)
    None -> written
  }
}

// keeps the latest order stamp
fn file_write(
  filed: Dict(name, ScopeId),
  name: name,
  stamp: ScopeId,
) -> Dict(name, ScopeId) {
  use prev <- dict.upsert(filed, name)
  int.max(stamp, option.unwrap(prev, 0))
}

// a guarded write counts when the name's declaration is outside the try: the
// same scope answers for the write and for the try block
fn file_try_write(
  tree: ScopeTree,
  builder: ScopeBuilder,
  fn_id: ScopeId,
  start: ScopeId,
  name: String,
  side: TrySide,
  filed: #(Set(String), List(#(String, TrySide))),
) -> #(Set(String), List(#(String, TrySide))) {
  let #(here, out) = filed
  case declared_within(tree, start, name, fn_id), side {
    Some(_), TryBelow -> #(set.insert(here, name), out)
    Some(decl), TryHere(try_scope) -> {
      let outer =
        nearest_finalized(tree, builder, try_scope)
        |> option.then(declared_within(tree, _, name, fn_id))
      case outer {
        Some(outer) if outer.id == decl.id -> #(set.insert(here, name), out)
        Some(_) | None -> filed
      }
    }
    Some(_), TryAbove(_) -> filed
    None, TryAbove(_) -> #(here, [#(name, side), ..out])
    None, TryHere(_) | None, TryBelow -> #(here, [#(name, TryBelow), ..out])
  }
}

type OwnFacts {
  OwnFacts(
    is_arrow: Bool,
    is_strict: Bool,
    // own refs plus those of nested arrows, which this function serves
    lexical_refs: LexicalRefs,
    free_own: Set(String),
  )
}

type SubtreeFacts {
  SubtreeFacts(
    own_eval: Bool,
    eval_in_subtree: Bool,
    transitive_free: Set(String),
  )
}

type ParentView {
  ParentView(
    // bindings of the parent's scopes open at the creation site, innermost first
    visible: List(Dict(String, Binding)),
    capture_slots: Dict(String, Int),
    inherited: NameCaptures,
    lexical_available: LexicalRefs,
    lexical_boxed: LexicalRefs,
  )
}

type CaptureAnalysis {
  CaptureAnalysis(
    own_by_fn: Dict(ScopeId, OwnFacts),
    subtree_by_fn: Dict(ScopeId, SubtreeFacts),
    scopes_by_fn: Dict(ScopeId, List(ScopeId)),
    // see WriteFacts
    assigned: Dict(ScopeId, Dict(Declared, Written)),
    try_assigned: Dict(ScopeId, Set(String)),
    refs_arguments: Set(ScopeId),
    fn_decls: Set(ScopeId),
  )
}

// names captured from the parent; the index in ordered is the capture slot
type NameCaptures {
  NameCaptures(
    ordered: List(NameCapture),
    consts: Set(String),
    fn_names: Set(String),
    lets: Set(String),
  )
}

type LexicalLayout {
  LexicalLayout(
    lexical: LexicalSlots,
    lexical_captures: Dict(LexicalRef, Int),
    lexical_boxed: LexicalRefs,
    // name captures, lexical captures and owned lexical slots, in that order
    capture_slot_count: Int,
    available: LexicalRefs,
    script_root_owns: Bool,
  )
}

type CapturePlan {
  CapturePlan(
    name_captures: NameCaptures,
    layout: LexicalLayout,
    vars_to_box: Set(Declared),
    fallthrough: GlobalFallthrough,
  )
}

fn analyze_captures(
  tree: ScopeTree,
  builder: ScopeBuilder,
  box_try_writes box_try_writes: Bool,
  parent_lexical_boxed parent_lexical_boxed: lexical.LexicalRefs,
) -> ScopeTree {
  let reads = resolve_own_reads(tree, builder, builder.raw_refs)
  let own_by_fn =
    collect_own_facts(
      tree,
      reads.free,
      builder.own_lexical_refs,
      root_scope_id,
      dict.new(),
    )
  let scopes_by_fn = scopes_by_function(tree)
  let subtree_by_fn =
    collect_subtree_facts(
      tree,
      own_by_fn,
      scopes_by_fn,
      root_scope_id,
      dict.new(),
    )
  let writes =
    collect_write_facts(
      tree,
      builder,
      subtree_by_fn,
      reads.arguments,
      writes_by_function(tree, builder, builder.assign_refs, fn(ref) {
        ref.scope
      }),
      case box_try_writes {
        True ->
          writes_by_function(tree, builder, builder.try_assign_refs, fn(ref) {
            ref.scope
          })
        False -> dict.new()
      },
      root_scope_id,
      WriteFacts(
        assigned: dict.new(),
        try_assigned: dict.new(),
        refs_arguments: set.new(),
        outward: dict.new(),
      ),
    )
  let analysis =
    CaptureAnalysis(
      own_by_fn:,
      subtree_by_fn:,
      scopes_by_fn:,
      assigned: writes.assigned,
      try_assigned: writes.try_assigned,
      refs_arguments: writes.refs_arguments,
      fn_decls: fn_decl_scopes(builder),
    )
  let root_parent =
    ParentView(
      visible: [],
      capture_slots: dict.new(),
      inherited: NameCaptures(
        ordered: [],
        consts: set.new(),
        fn_names: set.new(),
        lets: set.new(),
      ),
      lexical_available: lexical.no_lexical_refs,
      lexical_boxed: parent_lexical_boxed,
    )
  assign_captures(tree, analysis, root_scope_id, root_parent)
}

fn fn_decl_scopes(builder: ScopeBuilder) -> Set(ScopeId) {
  use acc, id, raw <- dict.fold(builder.scopes, set.new())
  case raw.source_tag {
    FnDeclSource -> set.insert(acc, id)
    SwitchTestSource | OtherSource -> acc
  }
}

fn scopes_by_function(tree: ScopeTree) -> Dict(ScopeId, List(ScopeId)) {
  use d, id, scope <- dict.fold(tree.scopes, dict.new())
  use prev <- dict.upsert(d, scope.function_scope)
  [id, ..option.unwrap(prev, [])]
}

fn fn_member_scopes(
  scopes_by_fn: Dict(ScopeId, List(ScopeId)),
  fn_id: ScopeId,
) -> List(ScopeId) {
  dict.get(scopes_by_fn, fn_id) |> result.unwrap([])
}

fn collect_own_facts(
  tree: ScopeTree,
  free_by_fn: Dict(ScopeId, Set(String)),
  own_lexical_refs: Dict(ScopeId, LexicalRefs),
  fn_id: ScopeId,
  acc: Dict(ScopeId, OwnFacts),
) -> Dict(ScopeId, OwnFacts) {
  let children = child_function_scopes(tree, fn_id)
  let acc =
    list.fold(children, acc, fn(acc, child_id) {
      collect_own_facts(tree, free_by_fn, own_lexical_refs, child_id, acc)
    })
  let own_refs =
    dict.get(own_lexical_refs, fn_id)
    |> result.unwrap(lexical.no_lexical_refs)
  let lexical_refs =
    list.fold(children, own_refs, fn(refs, child_id) {
      let child_own = own_facts(acc, child_id)
      case child_own.is_arrow {
        True -> lexical.refs_or(refs, child_own.lexical_refs)
        False -> refs
      }
    })
  dict.insert(
    acc,
    fn_id,
    OwnFacts(
      is_arrow: function_info(tree, fn_id).is_arrow,
      is_strict: get(tree, fn_id).is_strict,
      lexical_refs:,
      free_own: dict.get(free_by_fn, fn_id) |> result.unwrap(set.new()),
    ),
  )
}

fn collect_subtree_facts(
  tree: ScopeTree,
  own_by_fn: Dict(ScopeId, OwnFacts),
  scopes_by_fn: Dict(ScopeId, List(ScopeId)),
  fn_id: ScopeId,
  acc: Dict(ScopeId, SubtreeFacts),
) -> Dict(ScopeId, SubtreeFacts) {
  let children = child_function_scopes(tree, fn_id)
  let acc =
    list.fold(children, acc, fn(acc, child_id) {
      collect_subtree_facts(tree, own_by_fn, scopes_by_fn, child_id, acc)
    })
  let own_scopes =
    fn_member_scopes(scopes_by_fn, fn_id) |> list.map(get(tree, _))
  let own_eval = list.any(own_scopes, fn(s) { s.contains_direct_eval })
  let eval_in_subtree =
    own_eval
    || list.any(children, fn(cid) { subtree_facts(acc, cid).eval_in_subtree })
  // a child's free name declared where the child opens is not free here
  let free_in_children = {
    use free, child_id, visible <- fold_child_functions(
      tree,
      children,
      init: set.new(),
      per_site: fn(_free, child_id) { visible_at_creation(tree, child_id) },
    )
    subtree_facts(acc, child_id).transitive_free
    |> set.filter(fn(name) { option.is_none(visible_binding(visible, name)) })
    |> set.union(free, _)
  }
  let transitive_free =
    own_facts(own_by_fn, fn_id).free_own
    |> set.union(free_in_children)
    |> set.union(fn_with_stack_free(tree, fn_id, own_scopes))
  dict.insert(
    acc,
    fn_id,
    SubtreeFacts(own_eval:, eval_in_subtree:, transitive_free:),
  )
}

// per_site runs once per creation scope and is shared by siblings opened there
fn fold_child_functions(
  tree: ScopeTree,
  children: List(ScopeId),
  init acc: a,
  per_site per_site: fn(a, ScopeId) -> v,
  with step: fn(a, ScopeId, v) -> a,
) -> a {
  let #(acc, _memo) = {
    use #(acc, memo), child_id <- list.fold(children, #(acc, dict.new()))
    let site = get(tree, child_id).parent
    let #(value, memo) = case dict.get(memo, site) {
      Ok(value) -> #(value, memo)
      Error(Nil) -> {
        let value = per_site(acc, child_id)
        #(value, dict.insert(memo, site, value))
      }
    }
    #(step(acc, child_id, value), memo)
  }
  acc
}

fn assign_captures(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  parent: ParentView,
) -> ScopeTree {
  let plan = plan_captures(tree, analysis, fn_id, parent)
  let tree = write_captures(tree, analysis, fn_id, parent, plan)
  let children = child_function_scopes(tree, fn_id)
  use <- bool.guard(children == [], tree)
  let capture_slots =
    list.index_map(plan.name_captures.ordered, fn(c, i) { #(c.name, i) })
    |> dict.from_list
  use tree, child_id, view <- fold_child_functions(
    tree,
    children,
    init: tree,
    per_site: fn(tree, child_id) {
      ParentView(
        visible: visible_at_creation(tree, child_id),
        capture_slots:,
        inherited: plan.name_captures,
        lexical_available: plan.layout.available,
        lexical_boxed: plan.layout.lexical_boxed,
      )
    },
  )
  assign_captures(tree, analysis, child_id, view)
}

fn plan_captures(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  parent: ParentView,
) -> CapturePlan {
  let own = own_facts(analysis.own_by_fn, fn_id)
  let subtree = subtree_facts(analysis.subtree_by_fn, fn_id)
  let name_captures = derive_name_captures(subtree, parent)
  let layout =
    derive_lexical_layout(
      tree,
      analysis,
      fn_id,
      parent,
      list.length(name_captures.ordered),
    )
  let vars_to_box = derive_vars_to_box(tree, analysis, fn_id)
  let fallthrough =
    derive_fallthrough(
      fn_id == root_scope_id,
      function_info(tree, fn_id).fallthrough,
      subtree,
      own,
    )
  CapturePlan(name_captures:, layout:, vars_to_box:, fallthrough:)
}

fn write_captures(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  parent: ParentView,
  plan: CapturePlan,
) -> ScopeTree {
  let CapturePlan(name_captures:, layout:, vars_to_box:, fallthrough:) = plan
  let subtree = subtree_facts(analysis.subtree_by_fn, fn_id)
  let own_scope_ids = fn_member_scopes(analysis.scopes_by_fn, fn_id)
  let tree = case fn_id == root_scope_id || layout.capture_slot_count == 0 {
    True -> tree
    False ->
      insert_captures(
        tree,
        fn_id,
        own_scope_ids,
        layout.capture_slot_count,
        name_captures,
        parent,
      )
  }
  let tree =
    apply_boxing(tree, own_scope_ids, vars_to_box, writes_once(
      tree,
      analysis,
      fn_id,
      _,
    ))
  use info <- update_function_info(tree, fn_id)
  // an owning script root keeps the lexical finalize seeded
  let lexical = case layout.script_root_owns {
    True -> info.lexical
    False -> layout.lexical
  }
  FunctionInfo(
    ..info,
    captures: name_captures.ordered,
    lexical:,
    lexical_captures: layout.lexical_captures,
    lexical_boxed: layout.lexical_boxed,
    fallthrough:,
    contains_direct_eval: subtree.own_eval,
    eval_in_subtree: subtree.eval_in_subtree,
    reads_home_object: subtree.eval_in_subtree
      || own_facts(analysis.own_by_fn, fn_id).lexical_refs.home_object,
    free: subtree.transitive_free,
  )
}

fn derive_name_captures(
  subtree: SubtreeFacts,
  parent: ParentView,
) -> NameCaptures {
  let slots = case subtree.eval_in_subtree {
    True -> {
      use name <- list.map(set.to_list(parent_names(parent)))
      let assert Some(slot) = parent_slot(parent, name)
        as "scope_analysis.captures: captured name absent from parent view"
      #(name, slot)
    }
    False -> {
      use slots, name <- set.fold(subtree.transitive_free, [])
      case parent_slot(parent, name) {
        Some(slot) -> [#(name, slot), ..slots]
        None -> slots
      }
    }
  }
  let ordered =
    list.sort(slots, fn(a, b) { string.compare(a.0, b.0) })
    |> list.map(fn(slot) { NameCapture(name: slot.0, parent_slot: slot.1) })
  // by declared kind, not kind, so a captured const stays const
  let none = set.new()
  let #(consts, fn_names, lets) = {
    use #(consts, fn_names, lets) as kinds, #(name, _slot) <- list.fold(
      slots,
      #(none, none, none),
    )
    case parent_declared_kind(parent, name) {
      ConstBinding -> #(set.insert(consts, name), fn_names, lets)
      FnNameBinding -> #(consts, set.insert(fn_names, name), lets)
      LetBinding -> #(consts, fn_names, set.insert(lets, name))
      VarBinding | ParamBinding | CaptureBinding -> kinds
    }
  }
  NameCaptures(ordered:, consts:, fn_names:, lets:)
}

fn visible_binding(
  visible: List(Dict(String, Binding)),
  name: String,
) -> Option(Binding) {
  case visible {
    [] -> None
    [bindings, ..outer] ->
      case dict.get(bindings, name) {
        Ok(b) -> Some(b)
        Error(Nil) -> visible_binding(outer, name)
      }
  }
}

fn parent_slot(parent: ParentView, name: String) -> Option(Int) {
  case visible_binding(parent.visible, name) {
    Some(b) -> Some(b.slot)
    None -> dict.get(parent.capture_slots, name) |> option.from_result
  }
}

fn parent_declared_kind(parent: ParentView, name: String) -> BindingKind {
  case visible_binding(parent.visible, name) {
    Some(b) -> b.declared_kind
    None -> captured_declared_kind(parent.inherited, name)
  }
}

fn parent_boxes(parent: ParentView, name: String) -> Bool {
  visible_binding(parent.visible, name)
  |> option.map(fn(b) { b.boxed })
  |> option.unwrap(False)
}

fn parent_writes_once(parent: ParentView, name: String) -> Bool {
  visible_binding(parent.visible, name)
  |> option.map(fn(b) { b.once })
  |> option.unwrap(False)
}

fn parent_names(parent: ParentView) -> Set(String) {
  use names, bindings <- list.fold(
    parent.visible,
    set.from_list(dict.keys(parent.capture_slots)),
  )
  dict.fold(bindings, names, fn(names, name, _b) { set.insert(names, name) })
}

fn derive_lexical_layout(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  parent: ParentView,
  name_capture_count: Int,
) -> LexicalLayout {
  let own = own_facts(analysis.own_by_fn, fn_id)
  let subtree = subtree_facts(analysis.subtree_by_fn, fn_id)
  let is_root = fn_id == root_scope_id
  let kind = get(tree, fn_id).kind
  let seeded = function_info(tree, fn_id)
  let seeded_root_owns_lexical = case seeded.lexical {
    lexical.OwnedLexicalSlots(_) -> True
    lexical.TrimmedLexicalSlots(..)
    | lexical.CapturedLexicalSlots(..)
    | lexical.NoLexicalSlots -> False
  }
  let script_root_owns = is_root && kind == Script && seeded_root_owns_lexical
  let #(lexical_captures, available) = case is_root, own.is_arrow {
    True, _ -> {
      let seeded_captures = seeded.lexical_captures
      let available = case script_root_owns {
        True -> lexical.every_lexical_ref
        False -> lexical.refs_present(seeded_captures)
      }
      #(seeded_captures, available)
    }
    False, False -> #(dict.new(), lexical.every_lexical_ref)
    False, True -> {
      // one slot per lexical ref this arrow needs and the parent can serve
      let slot_by_ref = {
        use ref <- lexical.number_refs(from: name_capture_count)
        let needed =
          subtree.eval_in_subtree || lexical.refs_get(own.lexical_refs, ref)
        needed && lexical.refs_get(parent.lexical_available, ref)
      }
      #(slot_by_ref, lexical.refs_present(slot_by_ref))
    }
  }

  // non-arrow functions and a plain script root own all four slots
  let lexical_base = name_capture_count + dict.size(lexical_captures)
  let owns_lexical = case kind {
    Function -> !own.is_arrow
    ClassStaticBlock -> True
    Script -> script_root_owns
    Module | Block | Catch | With(_) | ClassBody -> False
  }
  let #(slots, own_lexical_count) = case owns_lexical {
    False -> {
      let captured = fn(ref) {
        dict.get(lexical_captures, ref) |> option.from_result
      }
      #(
        lexical.captured_slots(
          this: captured(ThisRef),
          active_func: captured(ActiveFuncRef),
          home_object: captured(HomeObjectRef),
          new_target: captured(NewTargetRef),
        ),
        0,
      )
    }
    True -> #(
      lexical.OwnedLexicalSlots(base: lexical_base),
      lexical.owned_lexical_slot_count,
    )
  }

  // eval boxes all; derived ctor this boxed if an arrow reads it
  let lexical_boxed = case owns_lexical, subtree.eval_in_subtree {
    _, True -> lexical.every_lexical_ref
    True, False -> {
      let this_captured =
        seeded.is_derived_constructor
        && list.any(child_function_scopes(tree, fn_id), fn(child_id) {
          let child_own = own_facts(analysis.own_by_fn, child_id)
          child_own.is_arrow && child_own.lexical_refs.this
        })
      lexical.LexicalRefs(..lexical.no_lexical_refs, this: this_captured)
    }
    False, False ->
      lexical.refs_and(
        lexical.refs_present(lexical_captures),
        parent.lexical_boxed,
      )
  }

  LexicalLayout(
    lexical: slots,
    lexical_captures:,
    lexical_boxed:,
    capture_slot_count: lexical_base + own_lexical_count,
    available:,
    script_root_owns:,
  )
}

fn derive_vars_to_box(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
) -> Set(Declared) {
  let subtree = subtree_facts(analysis.subtree_by_fn, fn_id)
  let children = child_function_scopes(tree, fn_id)
  let declared = fn(keep: fn(String) -> Bool) {
    use found, scope_id <- list.fold(
      fn_member_scopes(analysis.scopes_by_fn, fn_id),
      set.new(),
    )
    use found, name, _ <- dict.fold(get(tree, scope_id).bindings, found)
    use <- bool.guard(!keep(name), found)
    set.insert(found, #(scope_id, name))
  }
  use <- bool.lazy_guard(subtree.eval_in_subtree, fn() {
    declared(fn(_) { True })
  })
  let forced =
    case fn_id == root_scope_id {
      True -> tree.linker_seeded_exports
      False -> set.new()
    }
    |> set.union(
      dict.get(analysis.try_assigned, fn_id) |> result.unwrap(set.new()),
    )
  let forced = case set.is_empty(forced) {
    True -> set.new()
    False -> declared(set.contains(forced, _))
  }
  use boxed, at, capture <- dict.fold(
    captured_names(tree, analysis, fn_id, children),
    forced,
  )
  case capture_can_copy(tree, analysis, fn_id, at, capture) {
    True -> boxed
    False -> set.insert(boxed, at)
  }
}

// how the functions inside a function capture one of its names
type Capture {
  Capture(
    // the first of them in the order of the text
    first: ScopeId,
    // one of them is a declaration, made when its scope is entered
    hoisted: Bool,
  )
}

fn captured_names(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  children: List(ScopeId),
) -> Dict(Declared, Capture) {
  use found, child_id <- list.fold(children, dict.new())
  let free = subtree_facts(analysis.subtree_by_fn, child_id).transitive_free
  let hoisted = set.contains(analysis.fn_decls, child_id)
  case get(tree, child_id).parent {
    None -> found
    Some(site) -> {
      use found, name <- set.fold(free, found)
      case declared_within(tree, site, name, fn_id) {
        None -> found
        Some(scope) -> {
          use prev <- dict.upsert(found, #(scope.id, name))
          case prev {
            None -> Capture(first: child_id, hoisted:)
            Some(Capture(first:, hoisted: before)) ->
              Capture(
                first: int.min(first, child_id),
                hoisted: before || hoisted,
              )
          }
        }
      }
    }
  }
}

// A closure may hold the value of a name, and not the variable, when nothing
// writes the name once the closure exists. What this can't tell is boxed.
fn capture_can_copy(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  at: Declared,
  capture: Capture,
) -> Bool {
  let #(scope_id, name) = at
  let last_write =
    written(analysis, fn_id, at) |> option.map(fn(written) { written.latest })
  // a name with no write on record may have one that the parser didn't see
  let settled = case last_write {
    Some(last_write) -> !capture.hoisted && capture.first >= last_write
    None -> False
  }
  case dict.get(get(tree, scope_id).bindings, name) {
    Ok(Binding(kind: ParamBinding, ..)) -> {
      // sloppy code that uses arguments can write a parameter through it
      let is_strict = own_facts(analysis.own_by_fn, fn_id).is_strict
      { is_strict || !set.contains(analysis.refs_arguments, fn_id) }
      && { last_write == None || settled }
    }
    Ok(Binding(kind: FnNameBinding, ..)) -> last_write == None
    Ok(Binding(kind: ConstBinding, ..)) | Ok(Binding(kind: LetBinding, ..)) ->
      settled
    // annex B §B.3.2: a function in a block is copied out to its var
    Ok(Binding(kind: VarBinding, ..)) ->
      settled
      && !list.contains(function_info(tree, fn_id).annexb_candidates, name)
    Ok(Binding(kind: CaptureBinding, ..)) | Error(Nil) -> False
  }
}

fn written(
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  at: Declared,
) -> Option(Written) {
  dict.get(analysis.assigned, fn_id)
  |> result.try(dict.get(_, at))
  |> option.from_result
}

// Whether what a box holds once it is no longer undefined or in its tdz stays.
// Code that a direct eval brings may write any name it sees
fn writes_once(
  tree: ScopeTree,
  analysis: CaptureAnalysis,
  fn_id: ScopeId,
  at: Declared,
) -> Bool {
  let #(scope_id, name) = at
  let is_once =
    written(analysis, fn_id, at)
    |> option.map(fn(written) { written.once })
    |> option.unwrap(False)
  is_once
  && !subtree_facts(analysis.subtree_by_fn, fn_id).eval_in_subtree
  && case dict.get(get(tree, scope_id).bindings, name) {
    Ok(Binding(kind: LetBinding, ..)) | Ok(Binding(kind: ConstBinding, ..)) ->
      True
    // one named as a parameter or arguments starts with a value, and so do these
    Ok(Binding(kind: VarBinding, ..)) ->
      name != "arguments"
      && !list.contains(function_info(tree, fn_id).annexb_candidates, name)
      && option.is_none(declared_above(tree, scope_id, name, fn_id))
    Ok(Binding(kind: ParamBinding, ..))
    | Ok(Binding(kind: FnNameBinding, ..))
    | Ok(Binding(kind: CaptureBinding, ..))
    | Error(Nil) -> False
  }
}

fn derive_fallthrough(
  is_root: Bool,
  seeded: GlobalFallthrough,
  subtree: SubtreeFacts,
  own: OwnFacts,
) -> GlobalFallthrough {
  use <- bool.guard(is_root, seeded)
  case subtree.eval_in_subtree && !own.is_strict {
    True -> ToEvalEnv
    False -> ToGlobal
  }
}

fn insert_captures(
  tree: ScopeTree,
  fn_id: ScopeId,
  own_scope_ids: List(ScopeId),
  capture_slot_count: Int,
  name_captures: NameCaptures,
  parent: ParentView,
) -> ScopeTree {
  let scopes =
    list.fold(own_scope_ids, tree.scopes, fn(scopes, sid) {
      let scope = scopes_get_or_panic(scopes, sid)
      let bindings =
        dict.map_values(scope.bindings, fn(_name, b) {
          Binding(..b, slot: b.slot + capture_slot_count)
        })
      dict.insert(scopes, sid, Scope(..scope, bindings:))
    })
  // an own binding shadows a capture; counts the var-boundary body block too
  let scope_bindings = fn(sid) { scopes_get_or_panic(scopes, sid).bindings }
  let root_bindings = scope_bindings(fn_id)
  let root_shadowed = fn(name) { dict.has_key(root_bindings, name) }
  let var_boundary_bindings =
    own_scope_ids
    |> list.filter(fn(sid) { scopes_get_or_panic(scopes, sid).is_var_boundary })
    |> list.map(scope_bindings)
  let names_shadowed = fn(name) {
    root_shadowed(name)
    || list.any(var_boundary_bindings, dict.has_key(_, name))
  }
  let root = scopes_get_or_panic(scopes, fn_id)
  let scopes = {
    let bindings = {
      use bs, NameCapture(name:, ..), i <- list.index_fold(
        name_captures.ordered,
        root.bindings,
      )
      use <- bool.guard(root_shadowed(name), bs)
      dict.insert(
        bs,
        name,
        Binding(
          slot: i,
          kind: CaptureBinding,
          boxed: parent_boxes(parent, name),
          once: parent_writes_once(parent, name),
          declared_kind: captured_declared_kind(name_captures, name),
        ),
      )
    }
    dict.insert(scopes, fn_id, Scope(..root, bindings:))
  }
  let info = function_info(tree, fn_id)
  let slot_by_name = {
    let shifted =
      dict.map_values(info.slot_by_name, fn(_n, slot) {
        slot + capture_slot_count
      })
    use d, NameCapture(name:, ..), i <- list.index_fold(
      name_captures.ordered,
      shifted,
    )
    use <- bool.guard(names_shadowed(name), d)
    dict.insert(d, name, i)
  }
  let functions =
    dict.insert(
      tree.functions,
      fn_id,
      FunctionInfo(
        ..info,
        local_count: info.local_count + capture_slot_count,
        slot_by_name:,
      ),
    )
  ScopeTree(..tree, scopes:, functions:)
}

fn captured_declared_kind(
  name_captures: NameCaptures,
  name: String,
) -> BindingKind {
  use <- bool.guard(set.contains(name_captures.consts, name), ConstBinding)
  use <- bool.guard(set.contains(name_captures.fn_names, name), FnNameBinding)
  case set.contains(name_captures.lets, name) {
    True -> LetBinding
    False -> CaptureBinding
  }
}

fn apply_boxing(
  tree: ScopeTree,
  own_scope_ids: List(ScopeId),
  vars_to_box: Set(Declared),
  writes_once: fn(Declared) -> Bool,
) -> ScopeTree {
  use <- bool.guard(set.is_empty(vars_to_box), tree)
  let scopes =
    list.fold(own_scope_ids, tree.scopes, fn(scopes, sid) {
      let scope = scopes_get_or_panic(scopes, sid)
      let bindings =
        dict.map_values(scope.bindings, fn(name, b) {
          // a captured name stays held the way it arrived
          case
            b.kind != CaptureBinding && set.contains(vars_to_box, #(sid, name))
          {
            True -> Binding(..b, boxed: True, once: writes_once(#(sid, name)))
            False -> b
          }
        })
      dict.insert(scopes, sid, Scope(..scope, bindings:))
    })
  ScopeTree(..tree, scopes:)
}

fn scopes_get_or_panic(scopes: Dict(ScopeId, Scope), sid: ScopeId) -> Scope {
  let assert Ok(scope) = dict.get(scopes, sid)
    as "scope_analysis.scopes_get_or_panic: unknown ScopeId"
  scope
}

fn update_function_info(
  tree: ScopeTree,
  fn_id: ScopeId,
  f: fn(FunctionInfo) -> FunctionInfo,
) -> ScopeTree {
  let info = function_info(tree, fn_id)
  ScopeTree(..tree, functions: dict.insert(tree.functions, fn_id, f(info)))
}

fn own_facts(own_by_fn: Dict(ScopeId, OwnFacts), fn_id: ScopeId) -> OwnFacts {
  let assert Ok(own) = dict.get(own_by_fn, fn_id)
    as "scope_analysis.analyze_captures: no OwnFacts for function scope"
  own
}

fn subtree_facts(
  subtree_by_fn: Dict(ScopeId, SubtreeFacts),
  fn_id: ScopeId,
) -> SubtreeFacts {
  let assert Ok(facts) = dict.get(subtree_by_fn, fn_id)
    as "scope_analysis.analyze_captures: no SubtreeFacts for function scope"
  facts
}

fn declared_in(scopes: List(Scope)) -> Set(String) {
  use s, scope <- list.fold(scopes, set.new())
  dict.fold(scope.bindings, s, fn(s, name, _b) { set.insert(s, name) })
}

fn fn_with_stack_free(
  tree: ScopeTree,
  fn_id: ScopeId,
  own_scopes: List(Scope),
) -> Set(String) {
  let withs =
    scope.fold_enclosing_withs(
      tree,
      get(tree, fn_id).parent,
      set.new(),
      set.insert,
    )
  use <- bool.guard(set.is_empty(withs), withs)
  set.difference(withs, declared_in(own_scopes))
}

fn visible_at_creation(
  tree: ScopeTree,
  child_fn_id: ScopeId,
) -> List(Dict(String, Binding)) {
  case get(tree, child_fn_id).parent {
    None -> []
    Some(parent_id) ->
      collect_visible(tree, parent_id, get(tree, parent_id).function_scope)
  }
}

fn collect_visible(
  tree: ScopeTree,
  scope_id: ScopeId,
  stop_at_fn: ScopeId,
) -> List(Dict(String, Binding)) {
  let scope = get(tree, scope_id)
  let outer = case scope_id == stop_at_fn, scope.parent {
    True, _ | False, None -> []
    False, Some(p) ->
      case get(tree, p).function_scope == stop_at_fn {
        True -> collect_visible(tree, p, stop_at_fn)
        False -> []
      }
  }
  [scope.bindings, ..outer]
}
