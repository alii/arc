//// Works out where each name lives, in two passes over what the parser took
//// down. `settle` goes from the inside out and finds which function declares
//// each name that is read or written, and which functions capture it. Then
//// `lay_out` goes from the outside in and hands out the slots.

import arc/bytecode/lexical.{
  type LexicalRef, type LexicalRefs, type LexicalSlots, ActiveFuncRef,
  HomeObjectRef, NewTargetRef, ThisRef,
}
import arc/compiler/name_id.{type NameId}
import arc/compiler/scope.{
  type AnalyzeOpts, type Binding, type BindingKind, type Declaration,
  type FunctionInfo, type Scope, type ScopeId, type ScopeTree, Binding,
  CaptureBinding, CaptureSeed, Catch, ConstBinding, Declaration, FnNameBinding,
  FunctionInfo, LetBinding, LocalLexical, Module, NameCapture, ParamBinding,
  Scope, ScopeTree, Script, ToEvalEnv, ToGlobal, VarBinding, Waiting, With,
  root_scope_id,
}
import arc/compiler/scope_builder.{
  type Node, type RawBinding, type RawScope, type Region, type ScopeBuilder,
  type Write, FnDeclSource, Left, Node, RawFunctionInfo, Ready, Write,
}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

// ---------------------------------------------------------------------------
// what each function does with names

/// a whole unit with what its functions do with names
pub opaque type Settled {
  Settled(root: Node, facts: Dict(ScopeId, Facts))
}

// one function, seen together with the functions inside it
type Facts {
  Facts(
    // the outer names it uses, each once
    free: List(NameId),
    // its writes to outer names
    writes: List(Write),
    // its own names that functions inside it use, by declaration
    captured: Dict(Int, Capture),
    // its own names that are written in a try statement they are declared
    // outside of
    guarded: List(NameId),
    // its lets and consts that it reads ahead of their declarations, or may
    early: Set(Int),
    // it holds a direct eval itself
    own_eval: Bool,
    eval_inside: Bool,
    // it uses an `arguments` that it declares
    uses_arguments: Bool,
    // a function expression that itself uses the name it has inside
    uses_own_name: Bool,
    // its own, and those of the arrows inside it, which it serves
    lexical_refs: LexicalRefs,
    // one of the arrows right inside it uses this
    lends_this: Bool,
    annexb: AnnexB,
  )
}

// how the functions inside a function capture one of its names
type Capture {
  Capture(
    // the first of them in the order of the text
    first: ScopeId,
    // one of them is a declaration, made when its scope is entered
    hoisted: Bool,
    // when the last write on record to the name has been made, as an order
    // stamp
    last_write: Option(ScopeId),
  )
}

// §B.3.2-6 what becomes of the plain functions in a function's blocks
type AnnexB {
  AnnexB(
    // those that get a var of their name too, newest first
    hoisted: List(NameId),
    hoisted_names: Set(NameId),
    // the vars that nothing else declares
    declared: List(#(NameId, RawBinding)),
    // those that get none, by their block
    blocked: Dict(ScopeId, List(NameId)),
  )
}

// what has been gathered so far about the function being gone through
type Gathered {
  Gathered(
    // may hold a name many times
    free: List(NameId),
    writes: List(Write),
    captured: Dict(Int, Capture),
    // the declaration and the order stamp of each write to a name of its own
    own_writes: List(#(Int, ScopeId)),
    guarded: List(NameId),
    early: List(Int),
    own_eval: Bool,
    eval_inside: Bool,
    uses_arguments: Bool,
    uses_own_name: Bool,
    lexical_refs: LexicalRefs,
    lends_this: Bool,
    // of every function inside it
    facts: List(#(ScopeId, Facts)),
  )
}

// what holds for everything inside a scope
type Around {
  Around(
    regions: Dict(Int, Region),
    // the objects of the with statements around it
    withs: List(NameId),
    // no write in it has an earlier stamp, or a lesser guard
    stamps_from: ScopeId,
    guards_from: ScopeId,
  )
}

fn around(regions: Dict(Int, Region)) -> Around {
  Around(
    regions:,
    withs: [],
    stamps_from: 0,
    guards_from: scope_builder.no_guard,
  )
}

pub fn settle(builder: ScopeBuilder) -> Settled {
  let root = scope_builder.finished(builder)
  let #(facts, inside) = settle_function(root, around(builder.unit.regions))
  Settled(root:, facts: dict.from_list([#(root_scope_id, facts), ..inside]))
}

/// the outer names that the one function under this root uses, in the order
/// its captures are laid out. Use it on a function parsed alone, before we
/// know which of them the code around it supplies
pub fn lone_free_names(settled: Settled) -> List(String) {
  let assert Node(children: [lone], ..) = settled.root
    as "scope_analysis.lone_free_names: not one function alone"
  facts_of(settled.facts, scope_builder.node_id(lone)).free
  |> name_id.sorted
  |> list.map(name_id.text)
}

/// Forgets everything inside the function that has just closed, whose parse
/// began at the reading `before`, and leaves it for its first call. It keeps
/// only what the code around it can see: the outer names it reads and writes,
/// and its use of this, new.target and the like. The code around it then
/// analyses the same as it would with the function whole. Don't use it on a
/// function that holds a direct eval.
pub fn forget_inside(
  builder: ScopeBuilder,
  before before: ScopeBuilder,
) -> ScopeBuilder {
  let assert [closed, ..] = builder.children
    as "scope_analysis.forget_inside: no function has just closed"
  let #(facts, _inside) = settle_function(closed, around(builder.unit.regions))
  scope_builder.leave_for_later(
    builder,
    before:,
    free: name_id.sorted(facts.free),
    writes: facts.writes,
    lexical_refs: facts.lexical_refs,
  )
}

fn facts_of(facts: Dict(ScopeId, Facts), fn_id: ScopeId) -> Facts {
  let assert Ok(facts) = dict.get(facts, fn_id)
    as "scope_analysis: a function was never settled"
  facts
}

// gives its facts, and those of every function inside it
fn settle_function(
  node: Node,
  around: Around,
) -> #(Facts, List(#(ScopeId, Facts))) {
  let assert Node(scope:, function: Some(function), ..) = node
    as "scope_analysis.settle_function: not a whole function"
  let annexb = settle_annexb(node, scope, function.annexb_candidates)
  let declared =
    list.fold(annexb.declared, scope.bindings, fn(declared, var) {
      dict.insert(declared, var.0, var.1)
    })
  let gathered =
    gather(
      node,
      declared,
      around,
      Gathered(
        // every function in a with statement looks into its object
        free: around.withs,
        writes: [],
        captured: dict.new(),
        own_writes: [],
        guarded: [],
        early: [],
        own_eval: False,
        eval_inside: False,
        uses_arguments: False,
        uses_own_name: False,
        lexical_refs: function.lexical_refs,
        lends_this: False,
        facts: [],
      ),
    )
  let captured = {
    use captured, #(declaration, stamp) <- list.fold(
      gathered.own_writes,
      gathered.captured,
    )
    case dict.get(captured, declaration) {
      // nothing inside captures it, so its writes don't matter
      Error(Nil) -> captured
      Ok(Capture(last_write:, ..) as capture) -> {
        let last_write = Some(int.max(stamp, option.unwrap(last_write, 0)))
        dict.insert(captured, declaration, Capture(..capture, last_write:))
      }
    }
  }
  let facts =
    Facts(
      free: name_id.distinct(gathered.free),
      writes: last_writes(gathered.writes),
      captured:,
      guarded: gathered.guarded,
      early: set.from_list(gathered.early),
      own_eval: gathered.own_eval,
      eval_inside: gathered.own_eval || gathered.eval_inside,
      uses_arguments: gathered.uses_arguments,
      uses_own_name: gathered.uses_own_name,
      lexical_refs: gathered.lexical_refs,
      lends_this: gathered.lends_this,
      annexb:,
    )
  #(facts, gathered.facts)
}

// Goes through a scope and the blocks inside it. `declared` holds every name
// of its function that it can see
fn gather(
  node: Node,
  declared: Dict(NameId, RawBinding),
  around: Around,
  gathered: Gathered,
) -> Gathered {
  let assert Node(
    scope:,
    reads:,
    read_count:,
    writes:,
    write_count:,
    children:,
    stamps_from:,
    guards_from:,
    ..,
  ) = node
  let around =
    Around(
      ..around,
      stamps_from: int.max(around.stamps_from, stamps_from),
      guards_from: int.max(around.guards_from, guards_from),
    )
  let #(free, early, uses_arguments, uses_own_name) =
    gather_reads(
      reads,
      read_count,
      scope.id,
      declared,
      gathered.free,
      gathered.early,
      gathered.uses_arguments,
      gathered.uses_own_name,
    )
  let gathered =
    Gathered(
      ..gathered,
      free:,
      early:,
      uses_arguments:,
      uses_own_name:,
      own_eval: gathered.own_eval || scope.contains_direct_eval,
    )
    |> gather_writes(writes, write_count, declared, around, _)
  use gathered, child <- list.fold(children, gathered)
  case child {
    Node(scope: block, function: None, ..) -> {
      let declared = case dict.is_empty(block.bindings) {
        True -> declared
        False -> dict.merge(declared, block.bindings)
      }
      let around = case block.kind {
        With(holder:) ->
          Around(..around, withs: [name_id.of(holder), ..around.withs])
        _ -> around
      }
      gather(child, declared, around, gathered)
    }
    Node(scope: top, function: Some(function), ..) -> {
      let #(facts, inside) = settle_function(child, around)
      Gathered(..gathered, facts: [
        #(top.id, facts),
        ..list.append(inside, gathered.facts)
      ])
      |> gather_function(
        declared,
        around,
        id: top.id,
        hoisted: top.source_tag == FnDeclSource,
        is_arrow: function.is_arrow,
        lexical_refs: facts.lexical_refs,
        eval_inside: facts.eval_inside,
        free: facts.free,
        writes: facts.writes,
      )
    }
    Left(
      id:,
      source_tag:,
      function:,
      free:,
      writes:,
      stamps_from:,
      guards_from:,
      ..,
    ) ->
      gather_function(
        gathered,
        declared,
        Around(
          ..around,
          stamps_from: int.max(around.stamps_from, stamps_from),
          guards_from: int.max(around.guards_from, guards_from),
        ),
        id:,
        hoisted: source_tag == FnDeclSource,
        is_arrow: function.is_arrow,
        lexical_refs: function.lexical_refs,
        eval_inside: False,
        free:,
        writes:,
      )
  }
}

// goes through the first `left` of these reads in the scope `scope_id`, the
// last one first
fn gather_reads(
  reads: List(NameId),
  left: Int,
  scope_id: ScopeId,
  declared: Dict(NameId, RawBinding),
  free: List(NameId),
  early: List(Int),
  uses_arguments: Bool,
  uses_own_name: Bool,
) -> #(List(NameId), List(Int), Bool, Bool) {
  case reads {
    [name, ..reads] if left > 0 ->
      case dict.get(declared, name) {
        Error(Nil) -> {
          let free = [name, ..free]
          gather_reads(
            reads,
            left - 1,
            scope_id,
            declared,
            free,
            early,
            uses_arguments,
            uses_own_name,
          )
        }
        Ok(binding) -> {
          let early = case is_early(binding, scope_id, left) {
            True -> [binding.declaration, ..early]
            False -> early
          }
          let uses_arguments = uses_arguments || name_id.is_arguments(name)
          let uses_own_name = uses_own_name || binding.kind == FnNameBinding
          gather_reads(
            reads,
            left - 1,
            scope_id,
            declared,
            free,
            early,
            uses_arguments,
            uses_own_name,
          )
        }
      }
    _ -> #(free, early, uses_arguments, uses_own_name)
  }
}

// Whether the `nth` read of a scope comes ahead of a declaration in that scope
// or one around it. A function inside that reads the name doesn't matter here:
// one made ahead of the declaration has the name boxed
fn is_early(binding: RawBinding, scope_id: ScopeId, nth: Int) -> Bool {
  case binding.ready {
    None -> False
    Some(Ready(reads:, next_id:)) ->
      case scope_builder.declared_in(binding) == scope_id {
        True -> nth <= reads
        False -> scope_id < next_id
      }
  }
}

fn gather_writes(
  writes: List(Write),
  count: Int,
  declared: Dict(NameId, RawBinding),
  around: Around,
  gathered: Gathered,
) -> Gathered {
  case writes {
    [Write(name:, order_stamp:, region:, guard:) as write, ..writes]
      if count > 0
    -> {
      let order_stamp = int.max(order_stamp, around.stamps_from)
      let guard = int.max(guard, around.guards_from)
      let gathered = case dict.get(declared, name) {
        Error(Nil) -> {
          let write = Write(..write, order_stamp:, guard:)
          Gathered(..gathered, writes: [write, ..gathered.writes])
        }
        Ok(binding) -> {
          let declared_in = scope_builder.declared_in(binding)
          let stamp =
            scope_builder.settled_stamp(
              around.regions,
              region,
              declared_in,
              order_stamp,
            )
          Gathered(
            ..gathered,
            own_writes: [#(binding.declaration, stamp), ..gathered.own_writes],
            uses_own_name: gathered.uses_own_name
              || binding.kind == FnNameBinding,
            guarded: case declared_in <= guard {
              True -> [name, ..gathered.guarded]
              False -> gathered.guarded
            },
          )
        }
      }
      gather_writes(writes, count - 1, declared, around, gathered)
    }
    _ -> gathered
  }
}

// counts what a function right inside does with names as done here
fn gather_function(
  gathered: Gathered,
  declared: Dict(NameId, RawBinding),
  around: Around,
  id id: ScopeId,
  hoisted hoisted: Bool,
  is_arrow is_arrow: Bool,
  lexical_refs lexical_refs: LexicalRefs,
  eval_inside eval_inside: Bool,
  free free: List(NameId),
  writes writes: List(Write),
) -> Gathered {
  let #(free, captured, uses_arguments) = {
    use #(free, captured, uses_arguments), name <- list.fold(free, #(
      gathered.free,
      gathered.captured,
      gathered.uses_arguments,
    ))
    case dict.get(declared, name) {
      Error(Nil) -> #([name, ..free], captured, uses_arguments)
      Ok(binding) -> {
        let capture = case dict.get(captured, binding.declaration) {
          Error(Nil) -> Capture(first: id, hoisted:, last_write: None)
          Ok(Capture(first:, hoisted: before, last_write:)) ->
            Capture(
              first: int.min(first, id),
              hoisted: before || hoisted,
              last_write:,
            )
        }
        #(
          free,
          dict.insert(captured, binding.declaration, capture),
          uses_arguments || name_id.is_arguments(name),
        )
      }
    }
  }
  Gathered(
    ..gathered,
    free:,
    captured:,
    uses_arguments:,
    eval_inside: gathered.eval_inside || eval_inside,
    lexical_refs: case is_arrow {
      True -> lexical.refs_or(gathered.lexical_refs, lexical_refs)
      False -> gathered.lexical_refs
    },
    lends_this: gathered.lends_this || is_arrow && lexical_refs.this,
  )
  |> gather_writes(writes, list.length(writes), declared, around, _)
}

// Keeps one write of each name. Whoever declares the name is outside of this
// function, which captures it before it writes it, so no region matters
fn last_writes(writes: List(Write)) -> List(Write) {
  use <- bool.guard(writes == [], [])
  dict.values({
    use last, write <- list.fold(writes, dict.new())
    use earlier <- dict.upsert(last, write.name)
    case earlier {
      None -> Write(..write, region: 0)
      Some(Write(order_stamp:, guard:, ..)) ->
        Write(
          ..write,
          order_stamp: int.max(order_stamp, write.order_stamp),
          region: 0,
          guard: int.max(guard, write.guard),
        )
    }
  })
}

fn settle_annexb(
  node: Node,
  scope: RawScope,
  candidates: List(#(ScopeId, NameId)),
) -> AnnexB {
  let annexb =
    AnnexB(
      hoisted: [],
      hoisted_names: set.new(),
      declared: [],
      blocked: dict.new(),
    )
  use <- bool.guard(candidates == [], annexb)
  let blocks = scopes_around_blocks(node, [], dict.new())
  use annexb, #(block_id, name) <- list.fold(candidates, annexb)
  let assert Ok(outside) = dict.get(blocks, block_id)
    as "scope_analysis: the block of an Annex B function is not there"
  case list.any(outside, annexb_blocked_by(_, name)) {
    True -> {
      let blocked =
        dict.upsert(annexb.blocked, block_id, fn(names) {
          [name, ..option.unwrap(names, [])]
        })
      AnnexB(..annexb, blocked:)
    }
    False -> {
      let is_declared =
        dict.has_key(scope.bindings, name)
        || set.contains(annexb.hoisted_names, name)
      let declared = case is_declared {
        True -> annexb.declared
        False -> {
          let index = set.size(annexb.hoisted_names)
          [#(name, scope_builder.later_var(scope, index)), ..annexb.declared]
        }
      }
      AnnexB(
        ..annexb,
        hoisted: [name, ..annexb.hoisted],
        hoisted_names: set.insert(annexb.hoisted_names, name),
        declared:,
      )
    }
  }
}

// for each block of a function, the scopes around it up to the function's top
fn scopes_around_blocks(
  node: Node,
  outside: List(RawScope),
  blocks: Dict(ScopeId, List(RawScope)),
) -> Dict(ScopeId, List(RawScope)) {
  case node {
    Left(..) -> blocks
    Node(scope:, children:, ..) -> {
      let blocks = dict.insert(blocks, scope.id, outside)
      use blocks, child <- list.fold(children, blocks)
      case child {
        Node(function: None, ..) ->
          scopes_around_blocks(child, [scope, ..outside], blocks)
        Node(function: Some(_), ..) | Left(..) -> blocks
      }
    }
  }
}

// would var name be an early error in this scope
fn annexb_blocked_by(raw: RawScope, name: NameId) -> Bool {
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

// ---------------------------------------------------------------------------
// where each name lives

pub fn finalize(builder: ScopeBuilder, opts: AnalyzeOpts) -> ScopeTree {
  lay_out(settle(builder), opts)
}

// what the scopes inside a function need to know of it
type Frame {
  Frame(
    fn_id: ScopeId,
    facts: Facts,
    is_strict: Bool,
    // names that are boxed whatever uses them
    forced: Set(NameId),
    // each name has a slot for itself, so that a direct eval finds it
    fixed_slots: Bool,
    lexical: LexicalFrame,
  )
}

type LexicalFrame {
  LexicalFrame(
    slots: LexicalSlots,
    captures: Dict(LexicalRef, Int),
    boxed: LexicalRefs,
    // what it can hand to the arrows inside it
    available: LexicalRefs,
  )
}

// what a scope hands to the scopes inside it
type View {
  View(
    parent: Option(ScopeId),
    visible: Dict(NameId, Binding),
    is_strict: Bool,
    in_with: Bool,
    // the first slot that is free, when blocks share slots
    top: Int,
  )
}

type Laid {
  Laid(
    opts: AnalyzeOpts,
    facts: Dict(ScopeId, Facts),
    // about the function we are in: how many slots it has, the functions right
    // inside it, newest first, and the names it declares, newest first
    local_count: Int,
    inside: List(ScopeId),
    declares: List(#(NameId, Int)),
    // what is finished
    scopes: List(#(ScopeId, Scope)),
    functions: List(#(ScopeId, FunctionInfo)),
  )
}

pub fn lay_out(settled: Settled, opts: AnalyzeOpts) -> ScopeTree {
  let Settled(root:, facts:) = settled
  let assert Node(scope: raw, ..) = root
  let root_facts = facts_of(facts, root_scope_id)
  let parent_declared_kind = case raw.kind {
    Module -> ConstBinding
    _ -> CaptureBinding
  }
  let seeds = {
    use seeds, name, slot <- dict.fold(opts.parent_names, dict.new())
    let CaptureSeed(boxed:, declared_kind:) =
      dict.get(opts.parent_seeds, name)
      |> result.unwrap(CaptureSeed(True, parent_declared_kind))
    dict.insert(
      seeds,
      name_id.of(name),
      Binding(slot:, kind: CaptureBinding, boxed:, declared_kind:),
    )
  }
  // with_stack indexes parent_names so it adds no slots
  let base = dict.size(opts.parent_names) + dict.size(opts.lexical_captures)
  // owner iff base == 0, not merely empty lexical_captures
  let owns_lexical =
    opts.root_may_own_lexical && raw.kind == Script && base == 0
  let lexical = case owns_lexical {
    True -> own_lexical(base, root_facts, is_derived_constructor: False)
    False ->
      captured_lexical(
        opts.lexical_captures,
        root_facts.eval_inside,
        opts.lexical_captures_boxed,
      )
  }
  let frame =
    Frame(
      fn_id: root_scope_id,
      facts: root_facts,
      is_strict: raw.is_strict || opts.strict,
      forced: set.fold(
        opts.linker_seeded_exports,
        forced_names(opts, root_facts),
        fn(forced, name) { set.insert(forced, name_id.of(name)) },
      ),
      fixed_slots: !opts.share_sibling_slots || root_facts.own_eval,
      lexical:,
    )
  // seeds win, except names a strict direct eval declares itself
  let strict_eval = opts.strict && raw.kind == Script
  let is_local = fn(name, kind) {
    root_binding_is_local(raw.kind, opts, kind)
    && { strict_eval || !dict.has_key(seeds, name) }
  }
  let laid =
    Laid(
      opts:,
      facts:,
      local_count: base
        + case owns_lexical {
        True -> lexical.owned_lexical_slot_count
        False -> 0
      },
      inside: [],
      declares: [],
      scopes: [],
      functions: [],
    )
  let twins =
    list.filter(root_facts.annexb.declared, fn(twin) {
      root_binding_is_local(raw.kind, opts, VarBinding)
      && !dict.has_key(seeds, twin.0)
    })
  let laid =
    lay_out_top(
      laid,
      frame,
      root,
      seeds,
      twins,
      is_local,
      parent: None,
      in_with: { opts.with_stack != [] },
    )
  let info =
    FunctionInfo(
      local_count: laid.local_count,
      lexical: lexical.slots,
      lexical_boxed: lexical.boxed,
      captures: [],
      lexical_captures: lexical.captures,
      slot_by_name: {
        use by_name, name, slot <- dict.fold(
          opts.parent_names,
          slots_by_name(laid),
        )
        dict.insert(by_name, name, slot)
      },
      fallthrough: opts.fallthrough,
      contains_direct_eval: root_facts.own_eval,
      eval_in_subtree: root_facts.eval_inside,
      annexb_candidates: list.map(root_facts.annexb.hoisted, name_id.text),
      is_strict: frame.is_strict,
      functions: list.reverse(laid.inside),
      waiting: None,
    )
  ScopeTree(
    scopes: dict.from_list(laid.scopes),
    functions: dict.from_list([#(root_scope_id, info), ..laid.functions]),
    top_lex: opts.top_lex,
    linker_seeded_exports: opts.linker_seeded_exports,
    inherited_with_stack: opts.with_stack,
  )
}

// sloppy script root vars and repl lexicals get no local slot
fn root_binding_is_local(
  scope_kind: scope.ScopeKind,
  opts: AnalyzeOpts,
  kind: BindingKind,
) -> Bool {
  case scope_kind, kind {
    Script, VarBinding -> opts.strict || opts.module_slot_globals
    Script, LetBinding | Script, ConstBinding -> opts.top_lex == LocalLexical
    _, _ -> True
  }
}

fn forced_names(opts: AnalyzeOpts, facts: Facts) -> Set(NameId) {
  case opts.box_try_writes {
    True -> set.from_list(facts.guarded)
    False -> set.new()
  }
}

// a name that two of its scopes declare goes to the first
fn slots_by_name(laid: Laid) -> Dict(String, Int) {
  use by_name, #(name, slot) <- list.fold(laid.declares, dict.new())
  dict.insert(by_name, name_id.text(name), slot)
}

// non-arrow functions and a plain script root own all four slots
fn own_lexical(
  base: Int,
  facts: Facts,
  is_derived_constructor is_derived_constructor: Bool,
) -> LexicalFrame {
  LexicalFrame(
    slots: lexical.OwnedLexicalSlots(base:),
    captures: dict.new(),
    // eval boxes all; derived ctor this boxed if an arrow reads it
    boxed: case facts.eval_inside {
      True -> lexical.every_lexical_ref
      False ->
        lexical.LexicalRefs(
          ..lexical.no_lexical_refs,
          this: is_derived_constructor && facts.lends_this,
        )
    },
    available: lexical.every_lexical_ref,
  )
}

fn captured_lexical(
  captures: Dict(LexicalRef, Int),
  eval_inside: Bool,
  parent_boxed: LexicalRefs,
) -> LexicalFrame {
  let captured = fn(ref) { dict.get(captures, ref) |> option.from_result }
  let available = lexical.refs_present(captures)
  LexicalFrame(
    slots: lexical.captured_slots(
      this: captured(ThisRef),
      active_func: captured(ActiveFuncRef),
      home_object: captured(HomeObjectRef),
      new_target: captured(NewTargetRef),
    ),
    captures:,
    boxed: case eval_inside {
      True -> lexical.every_lexical_ref
      False -> lexical.refs_and(available, parent_boxed)
    },
    available:,
  )
}

// one slot for each lexical ref that an arrow needs and its parent can serve
fn arrow_lexical(
  base: Int,
  refs: LexicalRefs,
  eval_inside: Bool,
  parent: LexicalFrame,
) -> LexicalFrame {
  let captures = {
    use ref <- lexical.number_refs(from: base)
    { eval_inside || lexical.refs_get(refs, ref) }
    && lexical.refs_get(parent.available, ref)
  }
  captured_lexical(captures, eval_inside, parent.boxed)
}

fn lay_out_function(
  laid: Laid,
  node: Node,
  view: View,
  parent: LexicalFrame,
) -> Laid {
  case node {
    Node(scope:, function: Some(function), ..) ->
      lay_out_whole(laid, node, scope, function, view, parent)
    Left(
      id:,
      is_strict:,
      function: RawFunctionInfo(
        is_arrow:,
        lexical_refs:,
        source: Some(source),
        ..,
      ),
      free:,
      ..,
    ) -> {
      let seeds = {
        use name <- list.map(free)
        dict.get(view.visible, name) |> option.from_result
      }
      let captures =
        list.zip(free, seeds)
        |> list.filter_map(fn(used) {
          use held <- result.map(option.to_result(used.1, Nil))
          NameCapture(name: used.0, parent_slot: held.slot)
        })
      let base = list.length(captures)
      let lexical = case is_arrow {
        True -> arrow_lexical(base, lexical_refs, False, parent)
        False ->
          LexicalFrame(
            slots: lexical.OwnedLexicalSlots(base:),
            captures: dict.new(),
            boxed: lexical.no_lexical_refs,
            available: lexical.every_lexical_ref,
          )
      }
      let info =
        FunctionInfo(
          local_count: 0,
          lexical: lexical.slots,
          lexical_boxed: lexical.boxed,
          captures:,
          lexical_captures: lexical.captures,
          slot_by_name: dict.new(),
          fallthrough: ToGlobal,
          contains_direct_eval: False,
          eval_in_subtree: False,
          annexb_candidates: [],
          is_strict: is_strict || view.is_strict,
          functions: [],
          waiting: Some(Waiting(
            source:,
            free: list.map(seeds, option.map(_, seed_of)),
          )),
        )
      Laid(..laid, inside: [id, ..laid.inside], functions: [
        #(id, info),
        ..laid.functions
      ])
    }
    _ -> panic as "scope_analysis.lay_out_function: not a function"
  }
}

fn seed_of(held: Binding) -> scope.CaptureSeed {
  CaptureSeed(
    boxed: held.boxed,
    declared_kind: captured_kind(held.declared_kind),
  )
}

// a captured const stays const, and a let stays in its dead zone
fn captured_kind(declared_kind: BindingKind) -> BindingKind {
  case declared_kind {
    ConstBinding | FnNameBinding | LetBinding -> declared_kind
    VarBinding | ParamBinding | CaptureBinding -> CaptureBinding
  }
}

fn lay_out_whole(
  laid: Laid,
  node: Node,
  raw: RawScope,
  function: scope_builder.RawFunctionInfo,
  view: View,
  parent: LexicalFrame,
) -> Laid {
  let facts = facts_of(laid.facts, raw.id)
  let names = case facts.eval_inside {
    True -> dict.keys(view.visible)
    False -> list.filter(facts.free, dict.has_key(view.visible, _))
  }
  let captured = {
    use name, slot <- list.index_map(name_id.sorted(names))
    let assert Ok(held) = dict.get(view.visible, name)
    let CaptureSeed(boxed:, declared_kind:) = seed_of(held)
    #(
      NameCapture(name:, parent_slot: held.slot),
      Binding(slot:, kind: CaptureBinding, boxed:, declared_kind:),
    )
  }
  let base = list.length(captured)
  let is_strict = raw.is_strict || view.is_strict
  let owns_lexical = !function.is_arrow
  let lexical = case owns_lexical {
    True ->
      own_lexical(
        base,
        facts,
        is_derived_constructor: function.is_derived_constructor,
      )
    False -> arrow_lexical(base, facts.lexical_refs, facts.eval_inside, parent)
  }
  let frame =
    Frame(
      fn_id: raw.id,
      facts:,
      is_strict:,
      forced: forced_names(laid.opts, facts),
      fixed_slots: !laid.opts.share_sibling_slots || facts.own_eval,
      lexical:,
    )
  let inner =
    lay_out_top(
      Laid(
        ..laid,
        local_count: base
          + case owns_lexical {
            True -> lexical.owned_lexical_slot_count
            False -> dict.size(lexical.captures)
          },
        inside: [],
        declares: [],
      ),
      frame,
      node,
      list.map(captured, fn(capture) { #({ capture.0 }.name, capture.1) })
        |> dict.from_list,
      facts.annexb.declared,
      // a name that only its stack traces show needs no slot
      fn(name, kind) {
        kind != FnNameBinding
        || facts.eval_inside
        || facts.uses_own_name
        || is_captured(facts, raw, name)
      },
      parent: view.parent,
      in_with: view.in_with,
    )
  let info =
    FunctionInfo(
      local_count: inner.local_count,
      lexical: lexical.slots,
      lexical_boxed: lexical.boxed,
      captures: list.map(captured, fn(capture) { capture.0 }),
      lexical_captures: lexical.captures,
      slot_by_name: case facts.eval_inside {
        False -> dict.new()
        True -> {
          // an own name shadows a capture, and the body of a function with
          // non-simple parameters counts as the top of it
          let shadowed = own_names(node, facts.annexb.declared)
          use by_name, #(NameCapture(name:, ..), binding) <- list.fold(
            captured,
            slots_by_name(inner),
          )
          case set.contains(shadowed, name) {
            True -> by_name
            False -> dict.insert(by_name, name_id.text(name), binding.slot)
          }
        }
      },
      fallthrough: case facts.eval_inside && !is_strict {
        True -> ToEvalEnv
        False -> ToGlobal
      },
      contains_direct_eval: facts.own_eval,
      eval_in_subtree: facts.eval_inside,
      annexb_candidates: list.map(facts.annexb.hoisted, name_id.text),
      is_strict:,
      functions: list.reverse(inner.inside),
      waiting: None,
    )
  Laid(
    ..inner,
    local_count: laid.local_count,
    inside: [raw.id, ..laid.inside],
    declares: laid.declares,
    functions: [#(raw.id, info), ..inner.functions],
  )
}

fn is_captured(facts: Facts, raw: RawScope, name: NameId) -> Bool {
  dict.get(raw.bindings, name)
  |> result.map(fn(raw) { dict.has_key(facts.captured, raw.declaration) })
  |> result.unwrap(False)
}

// what a function declares at its top, its Annex B vars included, and at the
// top of its body when that is a scope of its own
fn own_names(top: Node, twins: List(#(NameId, RawBinding))) -> Set(NameId) {
  let assert Node(scope:, children:, ..) = top
  let names =
    list.fold(twins, set.from_list(scope.declared), fn(names, twin) {
      set.insert(names, twin.0)
    })
  use names, child <- list.fold(children, names)
  case child {
    Node(scope:, function: None, ..) if scope.is_var_boundary ->
      list.fold(scope.declared, names, set.insert)
    _ -> names
  }
}

// lays out the scope at the top of a function and everything inside it
fn lay_out_top(
  laid: Laid,
  frame: Frame,
  top: Node,
  // what its code finds that it does not declare itself
  outer: Dict(NameId, Binding),
  twins: List(#(NameId, RawBinding)),
  is_local: fn(NameId, BindingKind) -> Bool,
  parent parent: Option(ScopeId),
  in_with in_with: Bool,
) -> Laid {
  let assert Node(scope: raw, children:, ..) = top
  let #(declares, after) =
    place(
      frame,
      raw,
      laid.local_count,
      [],
      list.reverse(raw.declared),
      is_local,
    )
  // the Annex B vars come last, past the slots of every block
  let used = case twins {
    [] -> after
    _ ->
      list.fold(children, after, fn(used, child) {
        slots_used(child, after, used, frame.fixed_slots)
      })
  }
  let twins =
    list.index_map(list.reverse(twins), fn(twin, i) {
      declaration(frame, twin.0, twin.1, VarBinding, used + i)
    })
  let laid = Laid(..note_declares(laid, frame, declares), local_count: after)
  let declares = list.append(declares, twins)
  let laid =
    lay_out_scope(
      laid,
      frame,
      raw,
      children,
      declares,
      View(
        parent:,
        visible: see(outer, declares),
        is_strict: frame.is_strict,
        in_with:,
        top: after,
      ),
    )
    |> note_declares(frame, twins)
  Laid(..laid, local_count: laid.local_count + list.length(twins))
}

// only a direct eval and a module's linker find variables by name
fn note_declares(
  laid: Laid,
  frame: Frame,
  declares: List(Declaration),
) -> Laid {
  use <- bool.guard(
    !frame.facts.eval_inside && frame.fn_id != root_scope_id,
    laid,
  )
  let declares =
    list.fold(declares, laid.declares, fn(noted, declaration) {
      [#(declaration.name, declaration.binding.slot), ..noted]
    })
  Laid(..laid, declares:)
}

fn see(
  outer: Dict(NameId, Binding),
  declares: List(Declaration),
) -> Dict(NameId, Binding) {
  use visible, Declaration(name:, binding:, ..) <- list.fold(declares, outer)
  dict.insert(visible, name, binding)
}

// how many slots a function has used once it has been through this child
fn slots_used(node: Node, top: Int, used: Int, fixed_slots: Bool) -> Int {
  case node {
    Node(scope:, function: None, children:, ..) -> {
      let from = case fixed_slots {
        True -> used
        False -> top
      }
      let top = from + list.length(scope.declared)
      use used, child <- list.fold(children, int.max(used, top))
      slots_used(child, top, used, fixed_slots)
    }
    Node(function: Some(_), ..) | Left(..) -> used
  }
}

// gives the names a scope declares slots from `slot` on
fn place(
  frame: Frame,
  raw: RawScope,
  slot: Int,
  placed: List(Declaration),
  names: List(NameId),
  is_local: fn(NameId, BindingKind) -> Bool,
) -> #(List(Declaration), Int) {
  case names {
    [] -> #(list.reverse(placed), slot)
    [name, ..names] -> {
      let assert Ok(binding) = dict.get(raw.bindings, name)
      case is_local(name, binding.kind) {
        False -> place(frame, raw, slot, placed, names, is_local)
        True -> {
          // §10.2.11 step 28: parameters behind shims are lets
          let kind = case binding.kind, binding.origin {
            ParamBinding, scope_builder.Written
              if raw.non_simple_shim_count > 0
            -> LetBinding
            kind, _ -> kind
          }
          let placed = [declaration(frame, name, binding, kind, slot), ..placed]
          place(frame, raw, slot + 1, placed, names, is_local)
        }
      }
    }
  }
}

fn declaration(
  frame: Frame,
  name: NameId,
  raw: RawBinding,
  kind: BindingKind,
  slot: Int,
) -> Declaration {
  let boxed =
    frame.facts.eval_inside
    || set.contains(frame.forced, name)
    || case dict.get(frame.facts.captured, raw.declaration) {
      Ok(capture) -> !can_copy(frame, name, kind, capture)
      Error(Nil) -> False
    }
  Declaration(
    name:,
    binding: Binding(slot:, kind:, boxed:, declared_kind: kind),
    declared_before_use: option.is_some(raw.ready)
      && !set.contains(frame.facts.early, raw.declaration),
  )
}

// A closure may hold the value of a name, and not the variable, when nothing
// writes the name once the closure exists. What this can't tell is boxed.
fn can_copy(
  frame: Frame,
  name: NameId,
  kind: BindingKind,
  capture: Capture,
) -> Bool {
  let Capture(first:, hoisted:, last_write:) = capture
  // a name with no write on record may have one that the parser didn't see
  let settled = case last_write {
    Some(last_write) -> !hoisted && first >= last_write
    None -> False
  }
  case kind {
    // sloppy code that uses arguments can write a parameter through it
    ParamBinding ->
      { frame.is_strict || !frame.facts.uses_arguments }
      && { last_write == None || settled }
    FnNameBinding -> last_write == None
    ConstBinding | LetBinding -> settled
    // annex B §B.3.2: a function in a block is copied out to its var
    VarBinding ->
      settled && !set.contains(frame.facts.annexb.hoisted_names, name)
    CaptureBinding -> False
  }
}

// records a scope whose names have their slots, and goes into it. The view is
// what its own code sees, with the scope around it as the parent
fn lay_out_scope(
  laid: Laid,
  frame: Frame,
  raw: RawScope,
  children: List(Node),
  declares: List(Declaration),
  view: View,
) -> Laid {
  let annexb_blocked =
    dict.get(frame.facts.annexb.blocked, raw.id) |> result.unwrap([])
  let scope =
    Scope(
      id: raw.id,
      parent: view.parent,
      function_scope: frame.fn_id,
      kind: raw.kind,
      declares:,
      visible: view.visible,
      blocks: list.filter_map(children, fn(child) {
        case child {
          Node(scope:, function: None, ..) -> Ok(scope.id)
          Node(function: Some(_), ..) | Left(..) -> Error(Nil)
        }
      }),
      in_with: view.in_with,
      annexb_blocked:,
      is_strict: view.is_strict,
      is_var_boundary: raw.is_var_boundary,
    )
  let laid = Laid(..laid, scopes: [#(raw.id, scope), ..laid.scopes])
  let inner = View(..view, parent: Some(raw.id))
  use laid, child <- list.fold(children, laid)
  case child {
    Node(scope: block, function: None, children:, ..) -> {
      let from = case frame.fixed_slots {
        True -> laid.local_count
        False -> view.top
      }
      let #(declares, top) =
        place(frame, block, from, [], list.reverse(block.declared), fn(_, _) {
          True
        })
      let laid = note_declares(laid, frame, declares)
      lay_out_scope(
        Laid(..laid, local_count: int.max(laid.local_count, top)),
        frame,
        block,
        children,
        declares,
        View(
          parent: inner.parent,
          visible: see(view.visible, declares),
          is_strict: view.is_strict || block.is_strict,
          in_with: view.in_with || scope.is_with_kind(block.kind),
          top:,
        ),
      )
    }
    Node(function: Some(_), ..) | Left(..) ->
      lay_out_function(laid, child, inner, frame.lexical)
  }
}
