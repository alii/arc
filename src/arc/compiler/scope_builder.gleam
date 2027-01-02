import arc/bytecode/lexical.{
  type LexicalRef, type LexicalRefs, ActiveFuncRef, HomeObjectRef, NewTargetRef,
  ThisRef,
}
import arc/compiler/scope.{
  type BindingKind, type FnSource, type ScopeId, type ScopeKind, Block,
  CaptureBinding, Catch, ClassBody, ClassStaticBlock, ConstBinding,
  FnNameBinding, Function, LetBinding, Module, ParamBinding, Script, VarBinding,
  With, is_function_kind, param_shim, root_scope_id, with_object_name,
}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type RawBinding {
  RawBinding(kind: BindingKind, synthetic: Bool, decl_order: Int)
}

pub type SourceTag {
  FnDeclSource
  SwitchTestSource
  OtherSource
}

pub type RawScope {
  RawScope(
    id: ScopeId,
    parent: Option(ScopeId),
    function_scope: ScopeId,
    kind: ScopeKind,
    bindings: Dict(String, RawBinding),
    next_decl_order: Int,
    contains_direct_eval: Bool,
    is_strict: Bool,
    catch_param_simple: Bool,
    source_tag: SourceTag,
    // vars hoisting through here; early errors only, not bindings
    hoisted_vars: Set(String),
    // <paramN> shim count for a non-simple parameter list
    non_simple_shim_count: Int,
    // §10.2.11 step 28 var sink body block for non-simple params
    is_var_boundary: Bool,
    // ref_count when it was opened
    opened_at_ref: Int,
    // a switch: a case can be entered past the declarations of earlier ones
    entered_midway: Bool,
    // see Scope.declared_before_use
    declared_before_use: Set(String),
  )
}

pub type RawFunctionInfo {
  RawFunctionInfo(
    is_arrow: Bool,
    is_derived_constructor: Bool,
    annexb_candidates: List(#(ScopeId, String)),
    source: Option(FnSource),
    // left for its first call to compile
    waits: Bool,
  )
}

const blank_raw_fn_info =
  RawFunctionInfo(
    is_arrow: False,
    is_derived_constructor: False,
    annexb_candidates: [],
    source: None,
    waits: False,
  )

fn new_raw_scope(
  id: ScopeId,
  parent: Option(ScopeId),
  function_scope: ScopeId,
  kind: ScopeKind,
  is_strict is_strict: Bool,
  opened_at_ref opened_at_ref: Int,
) -> RawScope {
  RawScope(
    id:,
    parent:,
    function_scope:,
    kind:,
    bindings: dict.new(),
    next_decl_order: 0,
    contains_direct_eval: False,
    is_strict:,
    catch_param_simple: True,
    source_tag: OtherSource,
    hoisted_vars: set.new(),
    non_simple_shim_count: 0,
    is_var_boundary: False,
    opened_at_ref:,
    entered_midway: False,
    declared_before_use: set.new(),
  )
}

pub type NameRef {
  NameRef(scope: ScopeId, name: String)
}

// order_stamp is next_id at the write, so later scopes compare greater
pub type AssignRef {
  AssignRef(
    scope: ScopeId,
    name: String,
    order_stamp: ScopeId,
    // the innermost region the write is in, 0 for none
    region: Int,
  )
}

/// Code that may run again, or in another order than it is written in: a loop
/// or a class body. A write in it may run after anything else in it.
pub type Region {
  // scopes opened in it have an id from opens until closes
  Region(outer: Int, opens: ScopeId, closes: ScopeId)
}

pub type Regions {
  Regions(
    // numbered from 1
    all: Dict(Int, Region),
    // the innermost open one, 0 for none
    current: Int,
  )
}

pub type TryAssignRef {
  TryAssignRef(scope: ScopeId, name: String, try_scope: ScopeId)
}

pub type ScopeBuilder {
  ScopeBuilder(
    scopes: Dict(ScopeId, RawScope),
    functions: Dict(ScopeId, RawFunctionInfo),
    // newest first while open, then emit's consumption order, not source order
    children_at: Dict(ScopeId, List(ScopeId)),
    next_id: Int,
    current: ScopeId,
    current_fn: ScopeId,
    raw_refs: List(NameRef),
    // the length of raw_refs
    ref_count: Int,
    assign_refs: List(AssignRef),
    // the length of assign_refs
    assign_count: Int,
    regions: Regions,
    try_scopes: List(ScopeId),
    try_assign_refs: List(TryAssignRef),
    // the length of try_assign_refs
    try_assign_count: Int,
    own_lexical_refs: Dict(ScopeId, LexicalRefs),
    // the text every offset in here points into
    source: BitArray,
    // how many direct evals have been seen
    eval_marks: Int,
    // some function was left for its first call
    any_waits: Bool,
  )
}

pub fn init(root_kind: ScopeKind, source: BitArray) -> ScopeBuilder {
  let root =
    new_raw_scope(
      root_scope_id,
      None,
      root_scope_id,
      root_kind,
      root_kind == Module,
      opened_at_ref: 0,
    )
  ScopeBuilder(
    scopes: dict.from_list([#(root_scope_id, root)]),
    functions: dict.from_list([#(root_scope_id, blank_raw_fn_info)]),
    children_at: dict.from_list([#(root_scope_id, [])]),
    next_id: 1,
    current: root_scope_id,
    current_fn: root_scope_id,
    raw_refs: [],
    ref_count: 0,
    assign_refs: [],
    assign_count: 0,
    regions: Regions(all: dict.new(), current: 0),
    try_scopes: [],
    try_assign_refs: [],
    try_assign_count: 0,
    own_lexical_refs: dict.new(),
    source:,
    eval_marks: 0,
    any_waits: False,
  )
}

pub fn set_fn_source(
  sb: ScopeBuilder,
  fn_id: ScopeId,
  source: FnSource,
) -> ScopeBuilder {
  let info = fn_info_at(sb, fn_id)
  ScopeBuilder(
    ..sb,
    functions: dict.insert(
      sb.functions,
      fn_id,
      RawFunctionInfo(..info, source: Some(source)),
    ),
  )
}

pub fn scope_at(sb: ScopeBuilder, id: ScopeId) -> RawScope {
  let assert Ok(s) = dict.get(sb.scopes, id)
    as "scope_builder.scope_at: unknown ScopeId"
  s
}

pub fn fn_info_at(sb: ScopeBuilder, fn_id: ScopeId) -> RawFunctionInfo {
  let assert Ok(info) = dict.get(sb.functions, fn_id)
    as "scope_builder.fn_info_at: unknown function scope"
  info
}

pub fn push(sb: ScopeBuilder, kind: ScopeKind) -> #(ScopeBuilder, ScopeId) {
  let id = sb.next_id
  let parent = scope_at(sb, sb.current)
  let is_fn = is_function_kind(kind)
  let function_scope = case is_fn {
    True -> id
    False -> parent.function_scope
  }
  let is_strict = case kind {
    Module | ClassBody | ClassStaticBlock -> True
    Script | Function | Block | Catch | With(_) -> parent.is_strict
  }
  let node =
    new_raw_scope(
      id,
      Some(sb.current),
      function_scope,
      kind,
      is_strict,
      opened_at_ref: sb.ref_count,
    )
  let functions = case is_fn {
    False -> sb.functions
    True -> dict.insert(sb.functions, id, blank_raw_fn_info)
  }
  let children_at =
    dict.upsert(sb.children_at, sb.current, fn(prev) {
      [id, ..option.unwrap(prev, [])]
    })
    |> dict.insert(id, [])
  #(
    ScopeBuilder(
      ..sb,
      scopes: dict.insert(sb.scopes, id, node),
      functions:,
      children_at:,
      next_id: id + 1,
      current: id,
      current_fn: function_scope,
    ),
    id,
  )
}

// §14.11 the only way to build a with scope; declares its holder
pub fn push_with(sb: ScopeBuilder) -> #(ScopeBuilder, ScopeId) {
  let holder = with_object_name(with_depth(sb), sb.next_id)
  let #(sb, id) = push(sb, With(holder:))
  #(declare(sb, holder, LetBinding, synthetic: True), id)
}

// §10.2.11 step 28 body scope for a non-simple parameter list
pub fn push_var_boundary(sb: ScopeBuilder) -> #(ScopeBuilder, ScopeId) {
  let #(sb, id) = push(sb, Block)
  let scope = scope_at(sb, id)
  #(
    ScopeBuilder(
      ..sb,
      scopes: dict.insert(
        sb.scopes,
        id,
        RawScope(..scope, is_var_boundary: True),
      ),
    ),
    id,
  )
}

// first declaration wins
pub fn declare(
  sb: ScopeBuilder,
  name: String,
  kind: BindingKind,
  synthetic synthetic: Bool,
) -> ScopeBuilder {
  let target_id = case kind {
    VarBinding -> var_target(sb)
    LetBinding | ConstBinding | ParamBinding | CaptureBinding | FnNameBinding ->
      sb.current
  }
  declare_in(sb, target_id, name, kind, synthetic:)
}

fn var_target(sb: ScopeBuilder) -> ScopeId {
  use id, scope, acc <- fold_up(
    sb,
    from: sb.current,
    stop_at_fn: True,
    init: sb.current_fn,
  )
  case is_function_kind(scope.kind) || scope.is_var_boundary {
    True -> list.Stop(id)
    False -> list.Continue(acc)
  }
}

pub fn declare_var(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  let sb = mark_hoisted_var(sb, sb.current, name)
  declare(sb, name, VarBinding, synthetic: False)
}

fn fold_up(
  sb: ScopeBuilder,
  from at: ScopeId,
  stop_at_fn stop_at_fn: Bool,
  init acc: a,
  step step: fn(ScopeId, RawScope, a) -> list.ContinueOrStop(a),
) -> a {
  let scope = scope_at(sb, at)
  case step(at, scope, acc) {
    list.Stop(acc) -> acc
    list.Continue(acc) ->
      case stop_at_fn && at == sb.current_fn, scope.parent {
        False, Some(pid) -> fold_up(sb, pid, stop_at_fn, acc, step)
        _, _ -> acc
      }
  }
}

fn mark_hoisted_var(
  sb: ScopeBuilder,
  at: ScopeId,
  name: String,
) -> ScopeBuilder {
  use id, scope, sb <- fold_up(sb, from: at, stop_at_fn: True, init: sb)
  let updated =
    ScopeBuilder(
      ..sb,
      scopes: dict.insert(
        sb.scopes,
        id,
        RawScope(..scope, hoisted_vars: set.insert(scope.hoisted_vars, name)),
      ),
    )
  case is_function_kind(scope.kind) || scope.is_var_boundary {
    True -> list.Stop(updated)
    False -> list.Continue(updated)
  }
}

pub fn ref(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  ScopeBuilder(
    ..sb,
    raw_refs: [NameRef(sb.current, name), ..sb.raw_refs],
    ref_count: sb.ref_count + 1,
  )
}

pub fn enter_region(sb: ScopeBuilder) -> ScopeBuilder {
  let Regions(all:, current: outer) = sb.regions
  let current = dict.size(all) + 1
  let region = Region(outer:, opens: sb.next_id, closes: sb.next_id)
  let all = dict.insert(all, current, region)
  ScopeBuilder(..sb, regions: Regions(all:, current:))
}

pub fn leave_region(sb: ScopeBuilder) -> ScopeBuilder {
  let Regions(all:, current:) = sb.regions
  let assert Ok(region) = dict.get(all, current)
    as "scope_builder.leave_region: no region is open"
  let all = dict.insert(all, current, Region(..region, closes: sb.next_id))
  ScopeBuilder(..sb, regions: Regions(all:, current: region.outer))
}

/// leaves a region that turned out to run once and in order
pub fn drop_region(sb: ScopeBuilder) -> ScopeBuilder {
  let Regions(all:, current:) = sb.regions
  let assert Ok(region) = dict.get(all, current)
    as "scope_builder.drop_region: no region is open"
  ScopeBuilder(..sb, regions: Regions(all:, current: region.outer))
}

/// The order stamp of a write to a name that the scope `declared_in` declares.
/// A region that the name comes from outside of is over only where it closes.
/// One that the name is declared inside makes a new binding each time round.
pub fn settled_stamp(
  sb: ScopeBuilder,
  write: AssignRef,
  declared_in: ScopeId,
) -> ScopeId {
  settle(sb.regions.all, write.region, declared_in, write.order_stamp)
}

fn settle(
  regions: Dict(Int, Region),
  region: Int,
  declared_in: ScopeId,
  stamp: ScopeId,
) -> ScopeId {
  case dict.get(regions, region) {
    Ok(Region(outer:, opens:, closes:)) if declared_in < opens ->
      settle(regions, outer, declared_in, int.max(stamp, closes))
    Ok(_) | Error(Nil) -> stamp
  }
}

/// Whether a write to a name that the scope `declared_in` declares may be made
/// more than once to the same binding
pub fn may_repeat(
  sb: ScopeBuilder,
  write: AssignRef,
  declared_in: ScopeId,
) -> Bool {
  // the regions around this one opened before it
  case dict.get(sb.regions.all, write.region) {
    Ok(Region(opens:, ..)) -> declared_in < opens
    Error(Nil) -> False
  }
}

/// Moves the writes recorded between two earlier readings of this builder to
/// where it is now. That suits code that runs after what is written behind it.
pub fn delay_writes(
  sb: ScopeBuilder,
  from from: ScopeBuilder,
  to to: ScopeBuilder,
) -> ScopeBuilder {
  use <- bool.guard(to.assign_count == from.assign_count, sb)
  let #(later, rest) =
    list.split(sb.assign_refs, sb.assign_count - to.assign_count)
  let #(delayed, earlier) =
    list.split(rest, to.assign_count - from.assign_count)
  let delayed =
    list.map(delayed, fn(write) { AssignRef(..write, order_stamp: sb.next_id) })
  ScopeBuilder(..sb, assign_refs: list.flatten([later, delayed, earlier]))
}

/// whether anything in the whole program refers to a name
pub fn mentions(sb: ScopeBuilder, name: String) -> Bool {
  list.any(sb.raw_refs, fn(reference) { reference.name == name })
}

pub fn assign_ref(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  assign_ref_at(sb, name, sb.next_id)
}

/// a function declaration is written when its scope is entered
pub fn hoisted_ref(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  assign_ref_at(sb, name, 0)
}

/// the current scope gives the name its value before anything inside it runs
pub fn set_on_entry(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  assign_ref_at(sb, name, sb.current)
}

fn assign_ref_at(
  sb: ScopeBuilder,
  name: String,
  order_stamp: ScopeId,
) -> ScopeBuilder {
  let #(try_assign_refs, try_assign_count) = case sb.try_scopes {
    [try_scope, ..] -> #(
      [TryAssignRef(scope: sb.current, name:, try_scope:), ..sb.try_assign_refs],
      sb.try_assign_count + 1,
    )
    [] -> #(sb.try_assign_refs, sb.try_assign_count)
  }
  let assign_ref =
    AssignRef(
      scope: sb.current,
      name:,
      order_stamp:,
      region: sb.regions.current,
    )
  ScopeBuilder(
    ..sb,
    assign_refs: [assign_ref, ..sb.assign_refs],
    assign_count: sb.assign_count + 1,
    try_assign_refs:,
    try_assign_count:,
  )
}

pub fn enter_try(sb: ScopeBuilder) -> ScopeBuilder {
  ScopeBuilder(..sb, try_scopes: [sb.current, ..sb.try_scopes])
}

pub fn leave_try(sb: ScopeBuilder) -> ScopeBuilder {
  ScopeBuilder(..sb, try_scopes: list.drop(sb.try_scopes, 1))
}

// a finally guards its catch clause too: count the writes made since before_catch
pub fn reenter_try(
  sb: ScopeBuilder,
  try_scope: ScopeId,
  before_catch: ScopeBuilder,
) -> ScopeBuilder {
  let in_catch =
    list.take(sb.assign_refs, sb.assign_count - before_catch.assign_count)
  let try_assign_refs =
    list.fold(in_catch, sb.try_assign_refs, fn(refs, write) {
      [TryAssignRef(scope: write.scope, name: write.name, try_scope:), ..refs]
    })
  ScopeBuilder(
    ..sb,
    try_scopes: [try_scope, ..sb.try_scopes],
    try_assign_refs:,
    try_assign_count: sb.try_assign_count + list.length(in_catch),
  )
}

pub fn lexical_ref(sb: ScopeBuilder, ref: LexicalRef) -> ScopeBuilder {
  let own_lexical_refs =
    dict.upsert(sb.own_lexical_refs, sb.current_fn, fn(prev) {
      let prev = option.unwrap(prev, lexical.no_lexical_refs)
      case ref {
        ThisRef -> lexical.LexicalRefs(..prev, this: True)
        ActiveFuncRef -> lexical.LexicalRefs(..prev, active_func: True)
        HomeObjectRef -> lexical.LexicalRefs(..prev, home_object: True)
        NewTargetRef -> lexical.LexicalRefs(..prev, new_target: True)
      }
    })
  ScopeBuilder(..sb, own_lexical_refs:)
}

pub fn mark_eval(sb: ScopeBuilder) -> ScopeBuilder {
  update_current(ScopeBuilder(..sb, eval_marks: sb.eval_marks + 1), fn(s) {
    RawScope(..s, contains_direct_eval: True)
  })
}

pub fn set_children(
  sb: ScopeBuilder,
  parent_id: ScopeId,
  ordered: List(ScopeId),
) -> ScopeBuilder {
  ScopeBuilder(
    ..sb,
    children_at: dict.insert(sb.children_at, parent_id, ordered),
  )
}

pub fn enter(sb: ScopeBuilder, id: ScopeId) -> ScopeBuilder {
  let scope = scope_at(sb, id)
  ScopeBuilder(..sb, current: id, current_fn: scope.function_scope)
}

pub fn children_newest_first(sb: ScopeBuilder, id: ScopeId) -> List(ScopeId) {
  dict.get(sb.children_at, id) |> result.unwrap([])
}

pub fn declare_in(
  sb: ScopeBuilder,
  scope_id: ScopeId,
  name: String,
  kind: BindingKind,
  synthetic synthetic: Bool,
) -> ScopeBuilder {
  let scope = scope_at(sb, scope_id)
  case dict.has_key(scope.bindings, name) {
    True -> sb
    False -> {
      let decl_order = scope.next_decl_order
      let updated =
        RawScope(
          ..scope,
          bindings: dict.insert(
            scope.bindings,
            name,
            RawBinding(kind:, synthetic:, decl_order:),
          ),
          next_decl_order: decl_order + 1,
        )
      ScopeBuilder(..sb, scopes: dict.insert(sb.scopes, scope_id, updated))
    }
  }
}

pub fn insert_param_shims(sb: ScopeBuilder, count: Int) -> ScopeBuilder {
  use <- bool.guard(count <= 0, sb)
  let fn_id = sb.current_fn
  let scope = scope_at(sb, fn_id)
  // stays param kind here, finalize_scope rekinds to let
  let shifted =
    dict.map_values(scope.bindings, fn(_name, rb) {
      RawBinding(..rb, decl_order: rb.decl_order + count)
    })
  let with_shims = insert_param_shims_loop(shifted, 0, count)
  let scope =
    RawScope(
      ..scope,
      bindings: with_shims,
      next_decl_order: scope.next_decl_order + count,
      non_simple_shim_count: count,
    )
  ScopeBuilder(..sb, scopes: dict.insert(sb.scopes, fn_id, scope))
}

fn insert_param_shims_loop(
  bindings: Dict(String, RawBinding),
  i: Int,
  count: Int,
) -> Dict(String, RawBinding) {
  case i >= count {
    True -> bindings
    False ->
      insert_param_shims_loop(
        dict.insert(
          bindings,
          param_shim(i),
          RawBinding(kind: ParamBinding, synthetic: True, decl_order: i),
        ),
        i + 1,
        count,
      )
  }
}

pub fn discard(sb: ScopeBuilder, id: ScopeId) -> ScopeBuilder {
  let scope = scope_at(sb, id)
  let children_at = case scope.parent {
    Some(pid) -> {
      let siblings = children_newest_first(sb, pid)
      dict.insert(sb.children_at, pid, list.filter(siblings, fn(c) { c != id }))
    }
    None -> sb.children_at
  }
  ScopeBuilder(
    ..sb,
    functions: dict.delete(sb.functions, id),
    children_at: dict.delete(children_at, id),
    own_lexical_refs: dict.delete(sb.own_lexical_refs, id),
  )
}

// v8 finalize_block_scope: splice out a block with no declarations
fn prune_block(sb: ScopeBuilder, id: ScopeId) -> ScopeBuilder {
  let scope = scope_at(sb, id)
  case scope.parent {
    Some(parent_id) -> {
      // keep the eval flag or eval() silently goes indirect
      let sb = case scope.contains_direct_eval {
        False -> sb
        True -> {
          let parent = scope_at(sb, parent_id)
          ScopeBuilder(
            ..sb,
            scopes: dict.insert(
              sb.scopes,
              parent_id,
              RawScope(..parent, contains_direct_eval: True),
            ),
          )
        }
      }
      let own_children = children_newest_first(sb, id)
      let spliced = case children_newest_first(sb, parent_id) {
        [head, ..rest] if head == id -> list.append(own_children, rest)
        parent_children ->
          list.flat_map(parent_children, fn(c) {
            case c == id {
              True -> own_children
              False -> [c]
            }
          })
      }
      // perf: tombstone stays in sb.scopes, never remap raw_refs (quadratic)
      let scopes =
        list.fold(own_children, sb.scopes, fn(acc, child_id) {
          let child = scope_at(sb, child_id)
          dict.insert(acc, child_id, RawScope(..child, parent: Some(parent_id)))
        })
      ScopeBuilder(
        ..sb,
        scopes:,
        children_at: sb.children_at
          |> dict.insert(parent_id, spliced)
          |> dict.delete(id),
      )
    }
    None -> sb
  }
}

pub fn set_source_tag(
  sb: ScopeBuilder,
  id: ScopeId,
  tag: SourceTag,
) -> ScopeBuilder {
  let scope = scope_at(sb, id)
  ScopeBuilder(
    ..sb,
    scopes: dict.insert(sb.scopes, id, RawScope(..scope, source_tag: tag)),
  )
}

// children opened under parent_id after the before snapshot, newest first
pub fn children_since(
  sb: ScopeBuilder,
  parent_id: ScopeId,
  before: List(ScopeId),
) -> List(ScopeId) {
  let now = children_newest_first(sb, parent_id)
  list.take(now, list.length(now) - list.length(before))
}

// moves the children a scope opened after `mid` ahead of the ones it opened
// between `before` and `mid`, for a construct whose later part runs first.
// `before` and `mid` are earlier readings of children_newest_first
pub fn later_children_first(
  sb: ScopeBuilder,
  scope_id: ScopeId,
  before before: List(ScopeId),
  mid mid: List(ScopeId),
) -> ScopeBuilder {
  let opened_until = fn(children: List(ScopeId), reading: List(ScopeId)) {
    case reading {
      [] -> children
      [newest, ..] -> list.take_while(children, fn(id) { id != newest })
    }
  }
  let late = opened_until(children_newest_first(sb, scope_id), mid)
  let early = opened_until(mid, before)
  use <- bool.guard(late == [] || early == [], sb)
  set_children_newest_first(sb, scope_id, list.flatten([early, late, before]))
}

fn set_children_newest_first(
  sb: ScopeBuilder,
  scope_id: ScopeId,
  children: List(ScopeId),
) -> ScopeBuilder {
  ScopeBuilder(
    ..sb,
    children_at: dict.insert(sb.children_at, scope_id, children),
  )
}

pub fn tag_children_since(
  sb: ScopeBuilder,
  parent_id: ScopeId,
  before: List(ScopeId),
  tag: SourceTag,
) -> ScopeBuilder {
  use sb, id <- list.fold(children_since(sb, parent_id, before), sb)
  set_source_tag(sb, id, tag)
}

fn tag_of(sb: ScopeBuilder, id: ScopeId) -> SourceTag {
  scope_at(sb, id).source_tag
}

pub fn reorder_block_children(
  sb: ScopeBuilder,
  scope_id: ScopeId,
) -> ScopeBuilder {
  reorder_body_children(sb, scope_id, [])
}

// scopes opened before the body keep their place ahead of it
pub fn reorder_body_children(
  sb: ScopeBuilder,
  scope_id: ScopeId,
  before: List(ScopeId),
) -> ScopeBuilder {
  use <- bool.guard(children_newest_first(sb, scope_id) == [], sb)
  let body_src = children_since(sb, scope_id, before) |> list.reverse
  let #(fn_decls, rest) =
    list.partition(body_src, fn(id) { tag_of(sb, id) == FnDeclSource })
  set_children(
    sb,
    scope_id,
    list.flatten([list.reverse(before), fn_decls, rest]),
  )
}

// order: case-body fn decls, case-test scopes, other case-body scopes
pub fn reorder_switch_children(
  sb: ScopeBuilder,
  switch_id: ScopeId,
) -> ScopeBuilder {
  let rev = children_newest_first(sb, switch_id)
  use <- bool.guard(rev == [], sb)
  let src_order = list.reverse(rev)
  let #(fn_decls, non_decl) =
    list.partition(src_order, fn(id) { tag_of(sb, id) == FnDeclSource })
  let #(tests, rest) =
    list.partition(non_decl, fn(id) { tag_of(sb, id) == SwitchTestSource })
  set_children(sb, switch_id, list.flatten([fn_decls, tests, rest]))
}

pub fn close_block(
  sb: ScopeBuilder,
  block_id: ScopeId,
  declares declares: Bool,
) -> ScopeBuilder {
  case declares {
    True -> reorder_block_children(sb, block_id)
    False -> prune_block(sb, block_id)
  }
}

pub fn set_fn_end(sb: ScopeBuilder, fn_id: ScopeId, end: Int) -> ScopeBuilder {
  let info = fn_info_at(sb, fn_id)
  case info.source {
    None -> sb
    Some(source) ->
      ScopeBuilder(
        ..sb,
        functions: dict.insert(
          sb.functions,
          fn_id,
          RawFunctionInfo(..info, source: Some(scope.FnSource(..source, end:))),
        ),
      )
  }
}

pub fn set_fn_waits(sb: ScopeBuilder, fn_id: ScopeId) -> ScopeBuilder {
  let info = fn_info_at(sb, fn_id)
  ScopeBuilder(
    ..sb,
    functions: dict.insert(
      sb.functions,
      fn_id,
      RawFunctionInfo(..info, waits: True),
    ),
    any_waits: True,
  )
}

pub fn mark_entered_midway(sb: ScopeBuilder) -> ScopeBuilder {
  update_current(sb, fn(s) { RawScope(..s, entered_midway: True) })
}

// how far back declaration_done looks before it gives up
const furthest_look_back = 128

/// Call this when a let or const statement of the current scope has been
/// parsed to its end. It notes which of its names nothing in the scope has
/// mentioned yet, counting the statement's own initializers.
pub fn declaration_done(sb: ScopeBuilder, names: List(String)) -> ScopeBuilder {
  let scope = scope_at(sb, sb.current)
  let since_opened = sb.ref_count - scope.opened_at_ref
  use <- bool.guard(
    scope.entered_midway || since_opened > furthest_look_back,
    sb,
  )
  let recent = list.take(sb.raw_refs, since_opened)
  let unmentioned = {
    use name <- list.filter(names)
    !list.any(recent, fn(ref) { ref.name == name })
  }
  use <- bool.guard(unmentioned == [], sb)
  use s <- update_current(sb)
  RawScope(
    ..s,
    declared_before_use: list.fold(
      unmentioned,
      s.declared_before_use,
      set.insert,
    ),
  )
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
  let scope = scope_at(sb, sb.current)
  ScopeBuilder(..sb, scopes: dict.insert(sb.scopes, sb.current, f(scope)))
}

pub fn update_current_fn(
  sb: ScopeBuilder,
  f: fn(RawFunctionInfo) -> RawFunctionInfo,
) -> ScopeBuilder {
  ScopeBuilder(
    ..sb,
    functions: dict.insert(
      sb.functions,
      sb.current_fn,
      f(fn_info_at(sb, sb.current_fn)),
    ),
  )
}

pub fn annexb_candidate(sb: ScopeBuilder, name: String) -> ScopeBuilder {
  update_current_fn(sb, fn(fi) {
    RawFunctionInfo(..fi, annexb_candidates: [
      #(sb.current, name),
      ..fi.annexb_candidates
    ])
  })
}

// nfe self name excluded, a var of that name is legal
fn is_lexical_kind(kind: BindingKind) -> Bool {
  case kind {
    LetBinding | ConstBinding -> True
    VarBinding | ParamBinding | CaptureBinding | FnNameBinding -> False
  }
}

pub fn raw_binding_kind(scope: RawScope, name: String) -> Option(BindingKind) {
  case dict.get(scope.bindings, name) {
    Ok(rb) -> Some(rb.kind)
    Error(Nil) -> None
  }
}

// §14.2.1 duplicate lexical declaration check
pub fn lexical_conflict(sb: ScopeBuilder, name: String) -> Bool {
  let scope = scope_at(sb, sb.current)
  dict.has_key(scope.bindings, name)
  || set.contains(scope.hoisted_vars, name)
  || boundary_param_conflict(sb, scope, name)
}

// §15.2.1 / §14.15.1 body lexical names vs param or catch names
fn boundary_param_conflict(
  sb: ScopeBuilder,
  scope: RawScope,
  name: String,
) -> Bool {
  case scope.kind, scope.parent {
    Block, Some(parent_id) -> {
      let parent = scope_at(sb, parent_id)
      use <- bool.guard(!scope.is_var_boundary && parent.kind != Catch, False)
      case raw_binding_kind(parent, name) {
        Some(ParamBinding) -> True
        Some(_) | None -> False
      }
    }
    _, _ -> False
  }
}

// only the implicit arguments placeholder blocks a let arguments
pub fn only_implicit_arguments(sb: ScopeBuilder, name: String) -> Bool {
  use <- bool.guard(name != "arguments", False)
  let scope = scope_at(sb, sb.current)
  use <- bool.guard(set.contains(scope.hoisted_vars, name), False)
  case dict.get(scope.bindings, name) {
    Ok(RawBinding(kind: VarBinding, synthetic: True, ..)) -> True
    Ok(_) | Error(Nil) -> False
  }
}

pub fn current_has_kind(
  sb: ScopeBuilder,
  name: String,
  kind: BindingKind,
) -> Bool {
  raw_binding_kind(scope_at(sb, sb.current), name) == Some(kind)
}

pub fn var_conflicts_lexical(sb: ScopeBuilder, name: String) -> Bool {
  use _id, scope, _acc <- fold_up(
    sb,
    from: sb.current,
    stop_at_fn: True,
    init: False,
  )
  case raw_binding_kind(scope, name) |> option.map(is_lexical_kind) {
    Some(True) -> list.Stop(True)
    Some(False) | None -> list.Continue(False)
  }
}

// §16.2.1.1 module top fn decls are lexical, so var conflicts
pub fn var_conflicts_module_fn(sb: ScopeBuilder, name: String) -> Bool {
  use <- bool.guard(sb.current_fn != root_scope_id, False)
  let root = scope_at(sb, root_scope_id)
  use <- bool.guard(root.kind != Module, False)
  dict.has_key(root.bindings, name) && !set.contains(root.hoisted_vars, name)
}

pub fn root_has(sb: ScopeBuilder, name: String) -> Bool {
  dict.has_key(scope_at(sb, root_scope_id).bindings, name)
}

pub fn nearest_catch_params(sb: ScopeBuilder) -> List(String) {
  use _id, scope, _acc <- fold_up(
    sb,
    from: sb.current,
    stop_at_fn: True,
    init: [],
  )
  case scope.kind {
    Catch ->
      list.Stop({
        use #(name, rb) <- list.filter_map(dict.to_list(scope.bindings))
        case rb.kind {
          ParamBinding -> Ok(name)
          _ -> Error(Nil)
        }
      })
    _ -> list.Continue([])
  }
}

pub fn with_depth(sb: ScopeBuilder) -> Int {
  use _id, scope, acc <- fold_up(
    sb,
    from: sb.current,
    stop_at_fn: False,
    init: 0,
  )
  list.Continue(case scope.kind {
    With(_) -> acc + 1
    _ -> acc
  })
}

/// the reads, writes and guarded writes recorded since `before`, which is an
/// earlier reading of this builder
pub fn recorded_since(
  sb: ScopeBuilder,
  before: ScopeBuilder,
) -> #(List(NameRef), List(AssignRef), List(TryAssignRef)) {
  #(
    list.take(sb.raw_refs, sb.ref_count - before.ref_count),
    list.take(sb.assign_refs, sb.assign_count - before.assign_count),
    list.take(sb.try_assign_refs, sb.try_assign_count - before.try_assign_count),
  )
}

/// Forgets everything inside the function `fn_id`, whose parse began at the
/// reading `before` and has just ended. In its place it leaves only what the
/// code around it can see. The function has no names of its own, reads each
/// of `free` and uses `lexical_refs`. It writes each of `writes` (with its
/// latest order stamp) and each of `try_writes` (under the try block given,
/// or one of its own when None).
pub fn forget_inside(
  sb: ScopeBuilder,
  fn_id: ScopeId,
  before before: ScopeBuilder,
  free free: List(String),
  writes writes: List(#(String, Int)),
  try_writes try_writes: List(#(String, Option(ScopeId))),
  lexical_refs lexical_refs: LexicalRefs,
) -> ScopeBuilder {
  let own = scope_at(sb, fn_id)
  // a body block that takes the vars of a function with non-simple
  // parameters is where its use strict directive lands
  let is_strict =
    own.is_strict
    || list.any(children_newest_first(sb, fn_id), fn(id) {
      let child = scope_at(sb, id)
      child.is_var_boundary && child.is_strict
    })
  let inside = inside_ids(fn_id + 1, sb.next_id, [])
  let scopes =
    list.fold(inside, sb.scopes, dict.delete)
    |> dict.insert(
      fn_id,
      RawScope(
        ..new_raw_scope(
          fn_id,
          own.parent,
          fn_id,
          own.kind,
          is_strict:,
          opened_at_ref: own.opened_at_ref,
        ),
        source_tag: own.source_tag,
      ),
    )
  let info = fn_info_at(sb, fn_id)
  ScopeBuilder(
    ..sb,
    scopes:,
    functions: list.fold(inside, sb.functions, dict.delete)
      |> dict.insert(fn_id, RawFunctionInfo(..info, annexb_candidates: [])),
    children_at: list.fold(inside, sb.children_at, dict.delete)
      |> dict.insert(fn_id, []),
    raw_refs: list.fold(free, before.raw_refs, fn(refs, name) {
      [NameRef(fn_id, name), ..refs]
    }),
    ref_count: before.ref_count + list.length(free),
    assign_refs: list.fold(writes, before.assign_refs, fn(refs, write) {
      [
        AssignRef(scope: fn_id, name: write.0, order_stamp: write.1, region: 0),
        ..refs
      ]
    }),
    assign_count: before.assign_count + list.length(writes),
    regions: before.regions,
    try_assign_refs: list.fold(
      try_writes,
      before.try_assign_refs,
      fn(refs, write) {
        let try_scope = option.unwrap(write.1, fn_id)
        [TryAssignRef(scope: fn_id, name: write.0, try_scope:), ..refs]
      },
    ),
    try_assign_count: before.try_assign_count + list.length(try_writes),
    own_lexical_refs: list.fold(inside, sb.own_lexical_refs, dict.delete)
      |> dict.insert(fn_id, lexical_refs),
  )
}

fn inside_ids(from: Int, until: Int, ids: List(Int)) -> List(Int) {
  case from >= until {
    True -> ids
    False -> inside_ids(from + 1, until, [from, ..ids])
  }
}
