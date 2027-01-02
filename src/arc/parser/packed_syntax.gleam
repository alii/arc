//// The syntax of functions left for their first calls, packed in one binary for
//// each script or module. The parser packs a function when it gets to its end,
//// and its first call compiles it from that, so no text is parsed twice.

import arc/bytecode/lexical
import arc/compiler/name_id.{type NameId}
import arc/compiler/scope.{type FnSource, type ScopeId}
import arc/compiler/scope_analysis.{
  type Held, type Settled, Facts, Held, Settled, SettledLeft,
}
import arc/parser/ast
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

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
    scopes: Settled,
  )
}

// arc_packed_syntax_ffi packs these and the nodes in a function, all of which it
// has in its tables. One that is new or changed has to be changed there too

type PackedFunction(name) {
  PackedFunction(
    outline: Outline(name),
    function: ast.FunctionLiteral,
    top: ScopeNode,
  )
}

// all that the code around a function has to know of it
type Outline(name) {
  Outline(
    // its form, and what scope_number gives
    info: Int,
    free: List(name),
  )
}

type ScopeNode {
  ScopeNode(
    number: Int,
    kind: scope.ScopeKind,
    notes: List(Note),
    inside: List(ScopeNode),
  )
  // the scope of a function packed at `at`
  WaitingScope(at: Int)
}

// what is known of a scope
type Note {
  DeclaredVar(name: NameId)
  DeclaredParam(name: NameId)
  DeclaredLet(name: NameId)
  DeclaredConst(name: NameId)
  DeclaredFnName(name: NameId)
  // ahead of any use of it
  EarlyLet(name: NameId)
  EarlyConst(name: NameId)
  // the name it comes right after is boxed
  Boxed
  // and keeps the one value it gets
  BoxedOnce
  Blocked(name: NameId)
  // these are about the function that the scope is the top of
  Uses(name: NameId)
  Hoisted(name: NameId)
  // one of the hoisted that nothing else declares
  Twin(name: NameId)
  // where its text is, counted from the start of the packed function's
  TextAt(from: Int, size: Int)
}

// the flags of a scope
const strict_flag = 1

const var_boundary_flag = 2

const function_flag = 4

const arrow_flag = 8

const derived_flag = 16

const own_name_flag = 32

const lends_this_flag = 64

// its lexical refs come above them
const first_lexical = 128

// where the parts of an outline's info are, above its form
const strict_around = 4

const first_number = 8

pub fn new() -> Packer {
  // the first four bytes will say where the table of names is
  Packer(functions: [], size: 4, names: no_names())
}

/// Packs a function whose parse has just ended, with its scopes, and says where
/// in the binary it is.
pub fn add(
  packer: Packer,
  source: FnSource,
  text: ast.Span,
  function: ast.FunctionLiteral,
  scopes: Settled,
) -> #(Packer, Int) {
  let assert Settled(function: Some(facts), ..) = scopes
    as "packed_syntax.add: not a whole function"
  let outline =
    Outline(
      info: form_number(source.form)
        + flag(source.strict, strict_around)
        + scope_number(scopes)
        * first_number,
      free: facts.free,
    )
  let start = ast.span_start(text)
  let #(packed, names) =
    PackedFunction(outline:, function:, top: {
      scope_node(scopes, uses: [], text_start: start)
    })
    |> pack(start, ast.span_end(text) - start, packer.names)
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
  let PackedFunction(outline:, function:, top:) = unpack_function(packed, at)
  let Outline(info:, free:) = outline
  let root = scope.root_scope_id
  let text = text(packed, at)
  let #(_, top) =
    read_scope(
      packed,
      root + 1,
      top,
      free: list.map(free, name_id.of),
      text:,
      text_start: ast.span_start(text),
    )
  let scopes =
    Settled(
      id: root,
      kind: scope.Script,
      is_strict: False,
      is_var_boundary: False,
      declares: [],
      annexb_blocked: [],
      function: Some(scope_analysis.no_facts),
      inside: [top],
    )
  Unpacked(
    form: numbered_form(int.bitwise_and(info, strict_around - 1)),
    strict: int.bitwise_and(info, strict_around) != 0,
    function:,
    free:,
    scopes:,
  )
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
  function: PackedFunction(NameId),
  text_start: Int,
  text_size: Int,
  names: Names,
) -> #(BitArray, Names)

@external(erlang, "arc_packed_syntax_ffi", "joined")
fn joined(functions: List(BitArray), size: Int, names: Names) -> BitArray

@external(erlang, "arc_packed_syntax_ffi", "outline")
fn outline_at(packed: BitArray, at: Int) -> Outline(NameId)

@external(erlang, "arc_packed_syntax_ffi", "unpack")
fn unpack_function(packed: BitArray, at: Int) -> PackedFunction(String)

fn scope_node(
  scope: Settled,
  uses uses: List(Note),
  // where the text of the function that is packed starts
  text_start text_start: Int,
) -> ScopeNode {
  case scope {
    SettledLeft(packed_at:, ..) -> WaitingScope(at: packed_at)
    Settled(kind:, declares:, annexb_blocked:, function:, inside:, ..) -> {
      let notes = case function {
        None -> uses
        Some(Facts(hoisted:, twins:, ..)) ->
          list.fold_right(twins, uses, fn(notes, twin) {
            [Twin(twin.name), ..boxed(twin, notes)]
          })
          |> noted(hoisted, Hoisted)
      }
      let notes =
        noted(notes, annexb_blocked, Blocked)
        |> list.fold_right(declares, _, fn(notes, held) {
          [declared(held), ..boxed(held, notes)]
        })
      ScopeNode(number: scope_number(scope), kind:, notes:, inside: {
        use inner <- list.map(inside)
        case inner {
          Settled(function: Some(facts), ..) -> {
            let uses = noted([], facts.free, Uses)
            let notes = case facts.text == ast.no_span {
              True -> uses
              False -> {
                let start = ast.span_start(facts.text)
                let size = ast.span_end(facts.text) - start
                [TextAt(from: start - text_start, size:), ..uses]
              }
            }
            scope_node(inner, uses: notes, text_start:)
          }
          _ -> scope_node(inner, uses: [], text_start:)
        }
      })
    }
  }
}

// puts one for each name ahead of `notes`
fn noted(
  notes: List(Note),
  names: List(NameId),
  note: fn(NameId) -> Note,
) -> List(Note) {
  use notes, name <- list.fold_right(names, notes)
  [note(name), ..notes]
}

fn boxed(held: Held, notes: List(Note)) -> List(Note) {
  case held.boxed {
    True if held.once -> [BoxedOnce, ..notes]
    True -> [Boxed, ..notes]
    False -> notes
  }
}

fn declared(held: Held) -> Note {
  let name = held.name
  case held.kind {
    scope.LetBinding if held.declared_before_use -> EarlyLet(name)
    scope.ConstBinding if held.declared_before_use -> EarlyConst(name)
    scope.VarBinding -> DeclaredVar(name)
    scope.ParamBinding -> DeclaredParam(name)
    scope.LetBinding -> DeclaredLet(name)
    scope.ConstBinding -> DeclaredConst(name)
    scope.FnNameBinding -> DeclaredFnName(name)
    scope.CaptureBinding ->
      panic as "packed_syntax: the parser declares no captures"
  }
}

// its flags and lexical refs
fn scope_number(scope: Settled) -> Int {
  let flags =
    flag(scope.is_strict, strict_flag)
    + case scope {
      Settled(is_var_boundary: True, ..) -> var_boundary_flag
      _ -> 0
    }
  case scope {
    Settled(function: Some(facts), ..) -> {
      let refs = facts.lexical_refs
      flags
      + function_flag
      + flag(facts.is_arrow, arrow_flag)
      + flag(facts.is_derived_constructor, derived_flag)
      + flag(facts.uses_own_name, own_name_flag)
      + flag(facts.lends_this, lends_this_flag)
      + {
        flag(refs.this, 1)
        + flag(refs.active_func, 2)
        + flag(refs.home_object, 4)
        + flag(refs.new_target, 8)
      }
      * first_lexical
    }
    _ -> flags
  }
}

fn flag(on: Bool, flag: Int) -> Int {
  case on {
    True -> flag
    False -> 0
  }
}

fn has(number: Int, flag: Int) -> Bool {
  int.bitwise_and(number, flag) != 0
}

fn numbered_lexical(number: Int) -> lexical.LexicalRefs {
  let refs = number / first_lexical
  lexical.LexicalRefs(
    this: has(refs, 1),
    active_func: has(refs, 2),
    home_object: has(refs, 4),
    new_target: has(refs, 8),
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

// Gives the scope the id `id`, and the ones inside it those after it. Says
// which id comes next
fn read_scope(
  packed: BitArray,
  id: ScopeId,
  node: ScopeNode,
  free free: List(NameId),
  // where its text is, for a function that has no note of it
  text text: ast.Span,
  // where the text of the function that was packed starts
  text_start text_start: Int,
) -> #(ScopeId, Settled) {
  case node {
    WaitingScope(at:) -> {
      let Outline(info:, free:) = outline_at(packed, at)
      let number = info / first_number
      let settled =
        SettledLeft(
          id:,
          is_strict: has(number, strict_flag),
          is_arrow: has(number, arrow_flag),
          lexical_refs: numbered_lexical(number),
          free:,
          packed_at: at,
        )
      #(id + 1, settled)
    }
    ScopeNode(number:, kind:, notes:, inside:) -> {
      let read =
        read_notes(
          list.reverse(notes),
          NotBoxed,
          Read(
            declares: [],
            blocked: [],
            free:,
            hoisted: [],
            twins: [],
            text: ast.no_span,
          ),
        )
      let #(next_id, inside) =
        list.map_fold(inside, id + 1, fn(next_id, inner) {
          read_scope(
            packed,
            next_id,
            inner,
            free: [],
            text: ast.no_span,
            text_start:,
          )
        })
      let function = case has(number, function_flag) {
        False -> None
        True ->
          Some(
            Facts(
              ..scope_analysis.no_facts,
              is_arrow: has(number, arrow_flag),
              is_derived_constructor: has(number, derived_flag),
              free: read.free,
              uses_own_name: has(number, own_name_flag),
              lexical_refs: numbered_lexical(number),
              lends_this: has(number, lends_this_flag),
              hoisted: read.hoisted,
              twins: read.twins,
              text: case read.text == ast.no_span {
                True -> text
                False -> ast.move_span(read.text, by: text_start)
              },
            ),
          )
      }
      let settled =
        Settled(
          id:,
          kind:,
          is_strict: has(number, strict_flag),
          is_var_boundary: has(number, var_boundary_flag),
          declares: read.declares,
          annexb_blocked: read.blocked,
          function:,
          inside:,
        )
      #(next_id, settled)
    }
  }
}

type Read {
  Read(
    declares: List(Held),
    blocked: List(NameId),
    free: List(NameId),
    hoisted: List(NameId),
    twins: List(Held),
    text: ast.Span,
  )
}

type InBox {
  NotBoxed
  InBox
  InBoxOnce
}

// takes the last note first
fn read_notes(notes: List(Note), boxed: InBox, read: Read) -> Read {
  case notes {
    [] -> read
    [Boxed, ..notes] -> read_notes(notes, InBox, read)
    [BoxedOnce, ..notes] -> read_notes(notes, InBoxOnce, read)
    [note, ..notes] ->
      read_notes(notes, NotBoxed, case note {
        DeclaredVar(name:) -> holds(read, name, scope.VarBinding, boxed, False)
        DeclaredParam(name:) ->
          holds(read, name, scope.ParamBinding, boxed, False)
        DeclaredLet(name:) -> holds(read, name, scope.LetBinding, boxed, False)
        DeclaredConst(name:) ->
          holds(read, name, scope.ConstBinding, boxed, False)
        DeclaredFnName(name:) ->
          holds(read, name, scope.FnNameBinding, boxed, False)
        EarlyLet(name:) -> holds(read, name, scope.LetBinding, boxed, True)
        EarlyConst(name:) -> holds(read, name, scope.ConstBinding, boxed, True)
        Blocked(name:) -> Read(..read, blocked: [name, ..read.blocked])
        Uses(name:) -> Read(..read, free: [name, ..read.free])
        Hoisted(name:) -> Read(..read, hoisted: [name, ..read.hoisted])
        Twin(name:) -> {
          let twin =
            Held(
              name:,
              kind: scope.VarBinding,
              boxed: boxed != NotBoxed,
              once: boxed == InBoxOnce,
              declared_before_use: False,
            )
          Read(..read, twins: [twin, ..read.twins])
        }
        TextAt(from:, size:) ->
          Read(..read, text: ast.new_span(from, from + size))
        Boxed | BoxedOnce -> read
      })
  }
}

fn holds(
  read: Read,
  name: NameId,
  kind: scope.BindingKind,
  boxed: InBox,
  declared_before_use: Bool,
) -> Read {
  let held =
    Held(
      name:,
      kind:,
      boxed: boxed != NotBoxed,
      once: boxed == InBoxOnce,
      declared_before_use:,
    )
  Read(..read, declares: [held, ..read.declares])
}
