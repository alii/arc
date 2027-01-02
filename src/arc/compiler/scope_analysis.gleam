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
  type FunctionInfo, type Holder, type Scope, type ScopeId, type ScopeKind,
  type ScopeTree, Binding, CaptureBinding, CaptureSeed, Catch, ConstBinding,
  Declaration, FnNameBinding, Function, FunctionInfo, Holder, LetBinding,
  LocalLexical, Module, NameCapture, ParamBinding, Scope, ScopeTree, Script,
  ToGlobal, VarBinding, Waiting, With, root_scope_id,
}
import arc/compiler/scope_builder.{
  type Node, type RawBinding, type RawScope, type Region, type ScopeBuilder,
  type Write, FnDeclSource, Left, Node, Ready, Write,
}
import arc/internal/quick_dict
import arc/parser/ast.{type Span, no_span}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

// ---------------------------------------------------------------------------
// what each function does with names

/// a scope that knows all about each name it declares except its slot
pub type Settled {
  Settled(
    id: ScopeId,
    is_strict: Bool,
    kind: ScopeKind,
    is_var_boundary: Bool,
    // in the order it declares them
    declares: List(Held),
    // §B.3.2 the plain functions in this block that get no var
    annexb_blocked: List(NameId),
    // Some at the top of a function
    function: Option(Facts),
    // in the order emit takes them
    inside: List(Settled),
  )
  /// a function left for its first call
  SettledLeft(
    id: ScopeId,
    is_strict: Bool,
    is_arrow: Bool,
    lexical_refs: LexicalRefs,
    // every outer name it or a function inside it uses, in order
    free: List(NameId),
    packed_at: Int,
  )
}

pub type Held {
  Held(
    name: NameId,
    kind: BindingKind,
    // a function inside uses it, and a copy of its value won't do
    boxed: Bool,
    // see scope.Binding
    once: Bool,
    // see scope.Declaration
    declared_before_use: Bool,
  )
}

/// one function, seen together with the functions inside it
pub type Facts {
  Facts(
    is_arrow: Bool,
    is_derived_constructor: Bool,
    // the outer names it uses, each once and in order
    free: List(NameId),
    // its own names that are written in a try statement they are declared
    // outside of
    guarded: List(NameId),
    // it holds a direct eval itself
    own_eval: Bool,
    eval_inside: Bool,
    // a function expression whose code uses the name it has inside
    uses_own_name: Bool,
    // its own, and those of the arrows inside it, which it serves
    lexical_refs: LexicalRefs,
    // one of the arrows right inside it uses this
    lends_this: Bool,
    // §B.3.2 the plain functions in its blocks that get a var too, newest
    // first, and the vars among those that nothing else declares
    hoisted: List(NameId),
    twins: List(Held),
    // see scope.FunctionInfo
    text: Span,
  )
}

pub const no_facts =
  Facts(
    is_arrow: False,
    is_derived_constructor: False,
    free: [],
    guarded: [],
    own_eval: False,
    eval_inside: False,
    uses_own_name: False,
    lexical_refs: lexical.no_lexical_refs,
    lends_this: False,
    hoisted: [],
    twins: [],
    text: no_span,
  )

/// a function that has just been parsed to its end
pub type Closed {
  Closed(
    settled: Settled,
    // its writes to outer names
    writes: List(Write),
  )
}

// how the functions inside a function capture one of its names
type Capture {
  Capture(
    // the first of them in the order of the text
    first: ScopeId,
    // one of them is a declaration, made when its scope is entered
    hoisted: Bool,
    // the writes on record to the name
    written: Option(Written),
  )
}

type Written {
  Written(
    // when the last one has been made, as an order stamp
    last: ScopeId,
    // whether there is one, which can't be made again
    once: Bool,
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
    // each write to a name of its own, with the name's declaration
    own_writes: List(#(Int, Written)),
    guarded: List(NameId),
    // the lets and consts that it reads ahead of their declarations, or may
    early: List(Int),
    own_eval: Bool,
    eval_inside: Bool,
    // it uses an `arguments` that it declares
    uses_arguments: Bool,
    uses_own_name: Bool,
    lexical_refs: LexicalRefs,
    lends_this: Bool,
    // the functions right inside it, newest first
    functions: List(Settled),
  )
}

// what holds for everything inside a scope
type Around {
  Around(
    regions: Dict(Int, Region),
    // no write in it has an earlier stamp, or a lesser guard
    stamps_from: ScopeId,
    guards_from: ScopeId,
  )
}

fn around(regions: Dict(Int, Region)) -> Around {
  Around(regions:, stamps_from: 0, guards_from: scope_builder.no_guard)
}

/// a whole unit
pub fn settle(builder: ScopeBuilder) -> Settled {
  let root = scope_builder.finished(builder)
  settle_function(root, around(builder.unit.regions)).settled
}

/// the function that has just closed. Don't use it on one that holds a direct
/// eval, which sees more of the code around it than this does
pub fn settle_closed(builder: ScopeBuilder) -> Closed {
  let assert [closed, ..] = builder.children
    as "scope_analysis.settle_closed: no function has just closed"
  settle_function(closed, around(builder.unit.regions))
}

/// Forgets everything inside the function that has just closed, whose parse
/// began at the reading `before`, and leaves it for its first call, which
/// compiles it from what is packed at `packed_at`. We keep only what the code
/// around it can see: the outer names it reads and writes, and its use of
/// this, new.target and the like. The code around it then analyses the same as
/// it would with the function whole.
pub fn forget_inside(
  builder: ScopeBuilder,
  closed: Closed,
  before before: ScopeBuilder,
  packed_at packed_at: Int,
) -> ScopeBuilder {
  let facts = facts_of(closed.settled)
  scope_builder.leave_for_later(
    builder,
    before:,
    free: facts.free,
    writes: closed.writes,
    lexical_refs: facts.lexical_refs,
    packed_at:,
  )
}

fn facts_of(settled: Settled) -> Facts {
  let assert Settled(function: Some(facts), ..) = settled
    as "scope_analysis: not a whole function"
  facts
}

fn settle_function(node: Node, around: Around) -> Closed {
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
        free: [],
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
        functions: [],
      ),
    )
  let captured = {
    use captured, #(declaration, write) <- list.fold(
      gathered.own_writes,
      gathered.captured,
    )
    case quick_dict.get(captured, declaration) {
      // nothing inside captures it, so its writes don't matter
      Error(Nil) -> captured
      Ok(Capture(written:, ..) as capture) -> {
        let written = case written {
          None -> write
          Some(Written(last:, ..)) ->
            Written(last: int.max(last, write.last), once: False)
        }
        let capture = Capture(..capture, written: Some(written))
        dict.insert(captured, declaration, capture)
      }
    }
  }
  let eval_inside = gathered.own_eval || gathered.eval_inside
  let uses =
    Uses(
      captured:,
      early: set.from_list(gathered.early),
      annexb:,
      // sloppy code that uses arguments can write a parameter through it
      writes_params: gathered.uses_arguments && !scope.is_strict,
      eval_inside:,
      at_top: scope.bindings,
    )
  let facts =
    Facts(
      is_arrow: function.is_arrow,
      is_derived_constructor: function.is_derived_constructor,
      free: name_id.distinct(gathered.free),
      guarded: gathered.guarded,
      own_eval: gathered.own_eval,
      eval_inside:,
      uses_own_name: gathered.uses_own_name,
      lexical_refs: gathered.lexical_refs,
      lends_this: gathered.lends_this,
      hoisted: annexb.hoisted,
      twins: list.map(annexb.declared, fn(twin) {
        held(uses, twin.0, twin.1, scope)
      }),
      text: function.text,
    )
  let #(settled, _) =
    settle_scope(
      scope,
      node.children,
      Some(facts),
      uses,
      list.reverse(gathered.functions),
    )
  Closed(settled:, writes: last_writes(gathered.writes))
}

// what a function does with the names it declares
type Uses {
  Uses(
    captured: Dict(Int, Capture),
    early: Set(Int),
    annexb: AnnexB,
    writes_params: Bool,
    eval_inside: Bool,
    // what the scope at its top declares
    at_top: Dict(NameId, RawBinding),
  )
}

// Goes through the blocks of a function again, now that it is known what
// becomes of its names. Takes the functions in them off `functions`, which has
// them in the order we come to them
fn settle_scope(
  scope: RawScope,
  children: List(Node),
  function: Option(Facts),
  uses: Uses,
  functions: List(Settled),
) -> #(Settled, List(Settled)) {
  let #(functions, inside) = {
    use functions, child <- list.map_fold(children, functions)
    case child, functions {
      Node(scope:, function: None, children:, ..), _ -> {
        let #(block, functions) =
          settle_scope(scope, children, None, uses, functions)
        #(functions, block)
      }
      _, [function, ..functions] -> #(functions, function)
      _, [] -> panic as "scope_analysis.settle_scope: a function went missing"
    }
  }
  let declares = {
    use declares, name <- list.fold(scope.declared, [])
    let assert Ok(binding) = quick_dict.get(scope.bindings, name)
    [held(uses, name, binding, scope), ..declares]
  }
  let declares = case scope.shimmed {
    None -> declares
    Some(names) -> without_shims(declares, names, uses)
  }
  #(
    Settled(
      id: scope.id,
      kind: scope.kind,
      is_strict: scope.is_strict,
      is_var_boundary: scope.is_var_boundary,
      declares:,
      annexb_blocked: quick_dict.get(uses.annexb.blocked, scope.id)
        |> result.unwrap([]),
      function:,
      inside:,
    ),
    functions,
  )
}

// A parameter that is a name needs no shim when nothing reads the name before
// it has its value: then the name itself is what the call fills in
fn without_shims(
  declares: List(Held),
  names: List(Option(NameId)),
  uses: Uses,
) -> List(Held) {
  let in_place = {
    use found, held <- list.fold(declares, dict.new())
    let fits =
      held.kind == LetBinding
      && held.declared_before_use
      && !held.boxed
      && !uses.eval_inside
      && list.contains(names, Some(held.name))
    case fits {
      True -> dict.insert(found, held.name, Held(..held, kind: ParamBinding))
      False -> found
    }
  }
  let #(shims, own) = list.split(declares, list.length(names))
  let params = {
    use shim, name <- list.map2(shims, names)
    option.then(name, fn(name) {
      quick_dict.get(in_place, name) |> option.from_result
    })
    |> option.unwrap(shim)
  }
  list.append(
    params,
    list.filter(own, fn(held) { !quick_dict.has_key(in_place, held.name) }),
  )
}

fn held(
  uses: Uses,
  name: NameId,
  binding: RawBinding,
  scope: RawScope,
) -> Held {
  let kind = case binding.kind, binding.origin {
    // §10.2.11 step 28: parameters behind shims are lets
    ParamBinding, scope_builder.Written if scope.shimmed != None -> LetBinding
    kind, _ -> kind
  }
  let #(boxed, once) = case quick_dict.get(uses.captured, binding.declaration) {
    Ok(capture) ->
      case can_copy(uses, name, kind, capture) {
        True -> #(False, False)
        False -> #(True, stays(uses, name, kind, capture, scope))
      }
    Error(Nil) -> #(False, False)
  }
  Held(
    name:,
    kind:,
    boxed:,
    once:,
    declared_before_use: option.is_some(binding.ready)
      && !set.contains(uses.early, binding.declaration),
  )
}

// A closure may hold the value of a name, and not the variable, when nothing
// writes the name once the closure exists. What this can't tell is boxed.
fn can_copy(
  uses: Uses,
  name: NameId,
  kind: BindingKind,
  capture: Capture,
) -> Bool {
  let Capture(first:, hoisted:, written:) = capture
  // a name with no write on record may have one that the parser didn't see
  let settled = case written {
    Some(Written(last:, ..)) -> !hoisted && first >= last
    None -> False
  }
  case kind {
    ParamBinding -> !uses.writes_params && { written == None || settled }
    FnNameBinding -> written == None
    ConstBinding | LetBinding -> settled
    // annex B §B.3.2: a function in a block is copied out to its var
    VarBinding -> settled && !set.contains(uses.annexb.hoisted_names, name)
    CaptureBinding -> False
  }
}

// Whether what the name's box holds once it is no longer undefined or in its tdz
// stays. Code that a direct eval brings may write any name it sees
fn stays(
  uses: Uses,
  name: NameId,
  kind: BindingKind,
  capture: Capture,
  scope: RawScope,
) -> Bool {
  let once = case capture.written {
    Some(Written(once:, ..)) -> once
    None -> False
  }
  once
  && !uses.eval_inside
  && case kind {
    LetBinding | ConstBinding -> True
    // one named as a parameter or arguments starts with a value, and so do these
    VarBinding ->
      !name_id.is_arguments(name)
      && !set.contains(uses.annexb.hoisted_names, name)
      && !{ scope.is_var_boundary && quick_dict.has_key(uses.at_top, name) }
    ParamBinding | FnNameBinding | CaptureBinding -> False
  }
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
    |> gather_writes(writes, write_count, declared, around, _, in_order: True)
  use gathered, child <- list.fold(children, gathered)
  case child {
    Node(scope: block, function: None, ..) -> {
      let declared = case dict.is_empty(block.bindings) {
        True -> declared
        False -> dict.merge(declared, block.bindings)
      }
      gather(child, declared, around, gathered)
    }
    Node(scope: top, ..) -> {
      let Closed(settled:, writes:) = settle_function(child, around)
      let facts = facts_of(settled)
      Gathered(..gathered, functions: [settled, ..gathered.functions])
      |> gather_function(
        declared,
        around,
        id: top.id,
        hoisted: top.source_tag == FnDeclSource,
        is_arrow: facts.is_arrow,
        lexical_refs: facts.lexical_refs,
        eval_inside: facts.eval_inside,
        free: facts.free,
        writes:,
      )
    }
    Left(
      id:,
      is_strict:,
      source_tag:,
      is_arrow:,
      lexical_refs:,
      free:,
      writes:,
      packed_at:,
      stamps_from:,
      guards_from:,
    ) -> {
      let settled =
        SettledLeft(
          id:,
          is_strict:,
          is_arrow:,
          lexical_refs:,
          free:,
          packed_at:,
        )
      Gathered(..gathered, functions: [settled, ..gathered.functions])
      |> gather_function(
        declared,
        Around(
          ..around,
          stamps_from: int.max(around.stamps_from, stamps_from),
          guards_from: int.max(around.guards_from, guards_from),
        ),
        id:,
        hoisted: source_tag == FnDeclSource,
        is_arrow:,
        lexical_refs:,
        eval_inside: False,
        free:,
        writes:,
      )
    }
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
      case quick_dict.get(declared, name) {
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
  // false for those of a function inside, which may be called again and again
  in_order in_order: Bool,
) -> Gathered {
  case writes {
    [Write(name:, order_stamp:, region:, guard:) as write, ..writes]
      if count > 0
    -> {
      let order_stamp = int.max(order_stamp, around.stamps_from)
      let guard = int.max(guard, around.guards_from)
      let gathered = case quick_dict.get(declared, name) {
        Error(Nil) -> {
          let write = Write(..write, order_stamp:, guard:)
          Gathered(..gathered, writes: [write, ..gathered.writes])
        }
        Ok(binding) -> {
          let declared_in = scope_builder.declared_in(binding)
          let written =
            Written(
              last: scope_builder.settled_stamp(
                around.regions,
                region,
                declared_in,
                order_stamp,
              ),
              once: in_order
                && !scope_builder.may_repeat(
                around.regions,
                region,
                declared_in,
              ),
            )
          Gathered(
            ..gathered,
            own_writes: [#(binding.declaration, written), ..gathered.own_writes],
            uses_own_name: gathered.uses_own_name
              || binding.kind == FnNameBinding,
            guarded: case declared_in <= guard {
              True -> [name, ..gathered.guarded]
              False -> gathered.guarded
            },
          )
        }
      }
      gather_writes(writes, count - 1, declared, around, gathered, in_order:)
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
  let #(free, captured, uses_arguments, uses_own_name) = {
    use #(free, captured, uses_arguments, uses_own_name), name <- list.fold(
      free,
      #(
        gathered.free,
        gathered.captured,
        gathered.uses_arguments,
        gathered.uses_own_name,
      ),
    )
    case quick_dict.get(declared, name) {
      Error(Nil) -> #([name, ..free], captured, uses_arguments, uses_own_name)
      Ok(binding) -> {
        let capture = case quick_dict.get(captured, binding.declaration) {
          Error(Nil) -> Capture(first: id, hoisted:, written: None)
          Ok(Capture(first:, hoisted: before, written:)) ->
            Capture(
              first: int.min(first, id),
              hoisted: before || hoisted,
              written:,
            )
        }
        #(
          free,
          dict.insert(captured, binding.declaration, capture),
          uses_arguments || name_id.is_arguments(name),
          uses_own_name || binding.kind == FnNameBinding,
        )
      }
    }
  }
  Gathered(
    ..gathered,
    free:,
    captured:,
    uses_arguments:,
    uses_own_name:,
    eval_inside: gathered.eval_inside || eval_inside,
    lexical_refs: case is_arrow {
      True -> lexical.refs_or(gathered.lexical_refs, lexical_refs)
      False -> gathered.lexical_refs
    },
    lends_this: gathered.lends_this || is_arrow && lexical_refs.this,
  )
  |> gather_writes(
    writes,
    list.length(writes),
    declared,
    around,
    _,
    in_order: False,
  )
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
  let assert Ok(outside) = quick_dict.get(blocks, block_id)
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
        quick_dict.has_key(scope.bindings, name)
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
    // no two blocks share a slot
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
    holders: List(Holder),
    // the first slot that is free, when blocks share slots
    top: Int,
  )
}

type Laid {
  Laid(
    opts: AnalyzeOpts,
    // about the function we are in: how many slots it has, the functions right
    // inside it, newest first
    local_count: Int,
    inside: List(ScopeId),
    // what is finished
    scopes: List(#(ScopeId, Scope)),
    functions: List(#(ScopeId, FunctionInfo)),
  )
}

pub fn lay_out(root: Settled, opts: AnalyzeOpts) -> ScopeTree {
  let root_facts = facts_of(root)
  let assert Settled(kind: root_kind, is_strict:, ..) = root
  let is_strict = is_strict || opts.strict
  let parent_declared_kind = case root_kind {
    Module -> ConstBinding
    _ -> CaptureBinding
  }
  let seeds = {
    use seeds, name, slot <- dict.fold(opts.parent_names, dict.new())
    let CaptureSeed(boxed:, once:, declared_kind:, within:) =
      quick_dict.get(opts.parent_seeds, name)
      |> result.unwrap(CaptureSeed(True, False, parent_declared_kind, within: 0))
    dict.insert(
      seeds,
      name_id.of(name),
      Binding(
        slot:,
        kind: CaptureBinding,
        boxed:,
        once:,
        declared_kind:,
        within:,
      ),
    )
  }
  let base = dict.size(opts.parent_names) + dict.size(opts.lexical_captures)
  // owner iff base == 0, not merely empty lexical_captures
  let owns_lexical =
    opts.root_may_own_lexical && root_kind == Script && base == 0
  let lexical = case owns_lexical {
    True -> own_lexical(base, root_facts)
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
      is_strict:,
      forced: set.fold(
        opts.linker_seeded_exports,
        forced_names(opts, root_facts),
        fn(forced, name) { set.insert(forced, name_id.of(name)) },
      ),
      fixed_slots: !opts.share_sibling_slots,
      lexical:,
    )
  // the vars of a sloppy direct eval are those of its caller, when it has them
  let shares_vars = root_kind != Script || !opts.strict
  let is_local = fn(name, kind) {
    root_binding_is_local(root_kind, opts, kind)
    && case root_kind, kind {
      Script, LetBinding | Script, ConstBinding -> True
      _, _ -> !shares_vars || !quick_dict.has_key(seeds, name)
    }
  }
  let laid =
    Laid(
      opts:,
      local_count: base
        + case owns_lexical {
        True -> lexical.owned_lexical_slot_count
        False -> 0
      },
      inside: [],
      scopes: [],
      functions: [],
    )
  let twins =
    list.filter(root_facts.twins, fn(twin) {
      root_binding_is_local(root_kind, opts, VarBinding)
      && !quick_dict.has_key(seeds, twin.name)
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
      holders: opts.holders,
    )
  let info =
    FunctionInfo(
      local_count: laid.local_count,
      lexical: lexical.slots,
      lexical_boxed: lexical.boxed,
      captures: [],
      lexical_captures: lexical.captures,
      vars_go_to: opts.vars_go_to,
      contains_direct_eval: root_facts.own_eval,
      eval_in_subtree: root_facts.eval_inside,
      reads_home_object: reads_home_object(root_facts),
      annexb_candidates: list.map(root_facts.hoisted, name_id.text),
      is_strict: frame.is_strict,
      functions: list.reverse(laid.inside),
      waiting: None,
      text: no_span,
    )
  ScopeTree(
    scopes: dict.from_list(laid.scopes),
    functions: dict.from_list([#(root_scope_id, info), ..laid.functions]),
    top_lex: opts.top_lex,
    linker_seeded_exports: opts.linker_seeded_exports,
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

// non-arrow functions and a plain script root own all four slots
fn own_lexical(base: Int, facts: Facts) -> LexicalFrame {
  LexicalFrame(
    slots: lexical.OwnedLexicalSlots(base:),
    captures: dict.new(),
    // eval boxes all; derived ctor this boxed if an arrow reads it
    boxed: case facts.eval_inside {
      True -> lexical.every_lexical_ref
      False ->
        lexical.LexicalRefs(
          ..lexical.no_lexical_refs,
          this: facts.is_derived_constructor && facts.lends_this,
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
  let captured = fn(ref) { quick_dict.get(captures, ref) |> option.from_result }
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
  function: Settled,
  view: View,
  parent: LexicalFrame,
) -> Laid {
  case function {
    Settled(id:, is_strict:, ..) ->
      lay_out_whole(
        laid,
        function,
        id,
        is_strict || view.is_strict,
        view,
        parent,
      )
    SettledLeft(id:, is_strict:, is_arrow:, lexical_refs:, free:, packed_at:) -> {
      let seeds = {
        use name <- list.map(free)
        quick_dict.get(view.visible, name) |> option.from_result
      }
      let captures =
        list.zip(free, seeds)
        |> list.filter_map(fn(used) {
          use held <- result.map(option.to_result(used.1, Nil))
          NameCapture(name: used.0, parent_slot: held.slot)
        })
        |> list.append({
          use holder <- list.map(view.holders)
          let held = see_holder(view, holder)
          NameCapture(name: holder.variable, parent_slot: held.slot)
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
          vars_go_to: ToGlobal,
          contains_direct_eval: False,
          eval_in_subtree: False,
          reads_home_object: lexical_refs.home_object,
          annexb_candidates: [],
          is_strict: is_strict || view.is_strict,
          functions: [],
          waiting: Some(Waiting(
            at: packed_at,
            free: list.map(seeds, option.map(_, seed_of)),
            holders: list.length(view.holders),
          )),
          // the packed syntax says where
          text: no_span,
        )
      Laid(..laid, inside: [id, ..laid.inside], functions: [
        #(id, info),
        ..laid.functions
      ])
    }
  }
}

fn reads_home_object(facts: Facts) -> Bool {
  facts.eval_inside || facts.lexical_refs.home_object
}

fn seed_of(held: Binding) -> scope.CaptureSeed {
  CaptureSeed(
    boxed: held.boxed,
    once: held.once,
    declared_kind: scope.captured_kind(held.declared_kind),
    within: held.within,
  )
}

fn see_holder(view: View, holder: Holder) -> Binding {
  let assert Ok(held) = quick_dict.get(view.visible, holder.variable)
    as "scope_analysis: a holder that the code in it doesn't see"
  held
}

fn lay_out_whole(
  laid: Laid,
  function: Settled,
  id: ScopeId,
  is_strict: Bool,
  view: View,
  parent: LexicalFrame,
) -> Laid {
  let facts = facts_of(function)
  // what it uses is known without the holders around it, which come last
  let names = case facts.eval_inside {
    True -> dict.keys(view.visible) |> name_id.sorted
    False ->
      list.filter(facts.free, quick_dict.has_key(view.visible, _))
      |> list.append(list.map(view.holders, fn(holder) { holder.variable }))
  }
  let captured = {
    use name, slot <- list.index_map(names)
    let assert Ok(held) = quick_dict.get(view.visible, name)
    let CaptureSeed(boxed:, once:, declared_kind:, within:) = seed_of(held)
    #(
      NameCapture(name:, parent_slot: held.slot),
      Binding(
        slot:,
        kind: CaptureBinding,
        boxed:,
        once:,
        declared_kind:,
        within:,
      ),
    )
  }
  let base = list.length(captured)
  let lexical = case facts.is_arrow {
    False -> own_lexical(base, facts)
    True -> arrow_lexical(base, facts.lexical_refs, facts.eval_inside, parent)
  }
  let frame =
    Frame(
      fn_id: id,
      facts:,
      is_strict:,
      forced: forced_names(laid.opts, facts),
      fixed_slots: !laid.opts.share_sibling_slots,
      lexical:,
    )
  let inner =
    lay_out_top(
      Laid(
        ..laid,
        local_count: base
          + case facts.is_arrow {
            False -> lexical.owned_lexical_slot_count
            True -> dict.size(lexical.captures)
          },
        inside: [],
      ),
      frame,
      function,
      list.map(captured, fn(capture) { #({ capture.0 }.name, capture.1) })
        |> dict.from_list,
      facts.twins,
      // a name that only its stack traces show needs no slot
      fn(_name, kind) {
        kind != FnNameBinding || facts.eval_inside || facts.uses_own_name
      },
      parent: view.parent,
      holders: view.holders,
    )
  let info =
    FunctionInfo(
      local_count: inner.local_count,
      lexical: lexical.slots,
      lexical_boxed: lexical.boxed,
      captures: list.map(captured, fn(capture) { capture.0 }),
      lexical_captures: lexical.captures,
      vars_go_to: ToGlobal,
      contains_direct_eval: facts.own_eval,
      eval_in_subtree: facts.eval_inside,
      reads_home_object: reads_home_object(facts),
      annexb_candidates: list.map(facts.hoisted, name_id.text),
      is_strict:,
      functions: list.reverse(inner.inside),
      waiting: None,
      text: facts.text,
    )
  Laid(
    ..inner,
    local_count: laid.local_count,
    inside: [id, ..laid.inside],
    functions: [#(id, info), ..inner.functions],
  )
}

// lays out the scope at the top of a function and everything inside it
fn lay_out_top(
  laid: Laid,
  frame: Frame,
  top: Settled,
  // what its code finds that it does not declare itself
  outer: Dict(NameId, Binding),
  twins: List(Held),
  is_local: fn(NameId, BindingKind) -> Bool,
  parent parent: Option(ScopeId),
  // those around it
  holders holders: List(Holder),
) -> Laid {
  let assert Settled(inside:, ..) = top
  let holders = holders_in(frame, top, holders)
  let within = list.length(holders)
  let #(declares, after) =
    declared(frame, top)
    |> place(frame, laid.local_count, [], _, within, is_local)
  // the Annex B vars come last, past the slots of every block
  let used = case twins {
    [] -> after
    _ ->
      list.fold(inside, after, fn(used, child) {
        slots_used(frame, child, after, used)
      })
  }
  let twins =
    list.index_map(list.reverse(twins), fn(twin, i) {
      declaration(frame, twin, used + i, within)
    })
  let laid = Laid(..laid, local_count: after)
  let declares = list.append(declares, twins)
  let laid =
    lay_out_scope(
      laid,
      frame,
      top,
      declares,
      View(
        parent:,
        visible: see(outer, declares),
        is_strict: frame.is_strict,
        holders:,
        top: after,
      ),
    )
  Laid(..laid, local_count: laid.local_count + list.length(twins))
}

fn see(
  outer: Dict(NameId, Binding),
  declares: List(Declaration),
) -> Dict(NameId, Binding) {
  use visible, Declaration(name:, binding:, ..) <- list.fold(declares, outer)
  dict.insert(visible, name, binding)
}

// how many slots a function has used once it has been through this child
fn slots_used(frame: Frame, child: Settled, top: Int, used: Int) -> Int {
  case child {
    Settled(function: None, inside:, ..) -> {
      let from = case frame.fixed_slots {
        True -> used
        False -> top
      }
      let top = from + list.length(declared(frame, child))
      use used, child <- list.fold(inside, int.max(used, top))
      slots_used(frame, child, top, used)
    }
    Settled(function: Some(_), ..) | SettledLeft(..) -> used
  }
}

// §19.2.1.3 what a sloppy direct eval declares goes around what the function
// declares itself. Evals in parameters have a place of their own (§10.2.11)
fn holds_eval_vars(frame: Frame, settled: Settled) -> Bool {
  case settled {
    Settled(kind:, is_var_boundary:, ..) ->
      frame.facts.own_eval
      && !frame.is_strict
      && { kind == Function || is_var_boundary }
    SettledLeft(..) -> False
  }
}

fn eval_vars(id: ScopeId) -> NameId {
  name_id.of(scope.eval_vars_name(id))
}

// the holders that code right in the scope has around it
fn holders_in(
  frame: Frame,
  settled: Settled,
  around: List(Holder),
) -> List(Holder) {
  case settled, holds_eval_vars(frame, settled) {
    _, True -> [
      Holder(variable: eval_vars(settled.id), of_with: False),
      ..around
    ]
    Settled(kind: With(holder:), ..), False -> [
      Holder(variable: name_id.of(holder), of_with: True),
      ..around
    ]
    _, False -> around
  }
}

// what a scope declares, along with what it needs for evals
fn declared(frame: Frame, settled: Settled) -> List(Held) {
  let assert Settled(id:, declares:, ..) = settled
    as "scope_analysis: a waiting function declares nothing here"
  case holds_eval_vars(frame, settled) {
    True ->
      list.append(declares, [
        Held(
          name: eval_vars(id),
          kind: VarBinding,
          boxed: True,
          once: False,
          declared_before_use: False,
        ),
      ])
    False -> declares
  }
}

// gives the names a scope declares slots from `slot` on
fn place(
  frame: Frame,
  slot: Int,
  placed: List(Declaration),
  declares: List(Held),
  within: Int,
  is_local: fn(NameId, BindingKind) -> Bool,
) -> #(List(Declaration), Int) {
  case declares {
    [] -> #(list.reverse(placed), slot)
    [held, ..declares] ->
      case is_local(held.name, held.kind) {
        False -> place(frame, slot, placed, declares, within, is_local)
        True -> {
          let placed = [declaration(frame, held, slot, within), ..placed]
          place(frame, slot + 1, placed, declares, within, is_local)
        }
      }
  }
}

fn declaration(
  frame: Frame,
  held: Held,
  slot: Int,
  within: Int,
) -> Declaration {
  let Held(name:, kind:, boxed:, once:, declared_before_use:) = held
  let boxed =
    boxed || frame.facts.eval_inside || set.contains(frame.forced, name)
  Declaration(
    name:,
    binding: Binding(
      slot:,
      kind:,
      boxed:,
      once:,
      declared_kind: kind,
      within: case kind {
        // the name a function expression has inside is around its evals' vars
        FnNameBinding if frame.facts.own_eval && !frame.is_strict -> within - 1
        _ -> within
      },
    ),
    declared_before_use:,
  )
}

// records a scope whose names have their slots, and goes into it. The view is
// what its own code sees, with the scope around it as the parent
fn lay_out_scope(
  laid: Laid,
  frame: Frame,
  settled: Settled,
  declares: List(Declaration),
  view: View,
) -> Laid {
  let assert Settled(id:, kind:, is_var_boundary:, annexb_blocked:, inside:, ..) =
    settled
  let scope =
    Scope(
      id:,
      parent: view.parent,
      function_scope: frame.fn_id,
      kind:,
      declares:,
      visible: view.visible,
      blocks: list.filter_map(inside, fn(child) {
        case child {
          Settled(id:, function: None, ..) -> Ok(id)
          Settled(function: Some(_), ..) | SettledLeft(..) -> Error(Nil)
        }
      }),
      holders: view.holders,
      annexb_blocked:,
      is_strict: view.is_strict,
      is_var_boundary:,
    )
  let laid = Laid(..laid, scopes: [#(id, scope), ..laid.scopes])
  let inner = View(..view, parent: Some(id))
  use laid, child <- list.fold(inside, laid)
  case child {
    Settled(is_strict:, function: None, ..) -> {
      let from = case frame.fixed_slots {
        True -> laid.local_count
        False -> view.top
      }
      let holders = holders_in(frame, child, view.holders)
      let #(declares, top) =
        declared(frame, child)
        |> place(frame, from, [], _, list.length(holders), fn(_, _) { True })
      lay_out_scope(
        Laid(..laid, local_count: int.max(laid.local_count, top)),
        frame,
        child,
        declares,
        View(
          parent: inner.parent,
          visible: see(view.visible, declares),
          is_strict: view.is_strict || is_strict,
          holders:,
          top:,
        ),
      )
    }
    Settled(function: Some(_), ..) | SettledLeft(..) ->
      lay_out_function(laid, child, inner, frame.lexical)
  }
}
