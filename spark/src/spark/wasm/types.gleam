//// Which of the types that modules define are the same.
////
//// Types are defined in groups, in which they can name each other. Two groups are
//// the same if they look the same with the types outside of them being the same, and
//// then so are the types that have the same place in them. So each group is looked up
//// by its content, and a type is just a number from there on

import arc/internal/tuple_array.{type TupleArray}
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/wasm/module.{
  type Content, type Defined, type Field, type FuncType, type HeapType,
  type Signature, type TypeDef, ArrayContent, ArrayForm, Defined, Field,
  FuncContent, FuncForm, InGroup, Of, Packed16, PackedForm, Signature,
  StructContent, StructForm, TypeDef, Whole,
}

/// every group there was, by a hash of it, with the number of its first type
pub opaque type Known {
  Known(groups: Dict(BitArray, Int), next: Int)
}

/// a type as its group has it
pub type Draft {
  Draft(content: Content, is_final: Bool, parent: Option(HeapType))
}

/// the type (array (mut i16)) is always the first one
pub fn new() -> Known {
  let none = Known(groups: dict.new(), next: 0)
  let chars = ArrayContent(Field(storage: Packed16, is_mutable: True))
  let #(_, known) =
    define(none, [Draft(content: chars, is_final: True, parent: None)])
  known
}

/// whether js can get the text of arrays of this type
pub fn is_chars(defined: Defined) -> Bool {
  defined.id == 0
}

@external(erlang, "erlang", "term_to_binary")
fn to_bytes(group: List(Draft)) -> BitArray

@external(erlang, "crypto", "hash")
fn hash(algorithm: Algorithm, bytes: BitArray) -> BitArray

type Algorithm {
  Sha256
}

/// the types of a group
pub fn define(known: Known, group: List(Draft)) -> #(List(TypeDef), Known) {
  let key = hash(Sha256, to_bytes(group))
  let #(first, known) = case dict.get(known.groups, key) {
    Ok(first) -> #(first, known)
    Error(Nil) -> {
      let Known(groups:, next:) = known
      let groups = dict.insert(groups, key, next)
      #(next, Known(groups:, next: next + list.length(group)))
    }
  }
  let defined = all_defined(group, first, 0, dict.new())
  let resolved = fn(heap) {
    case heap {
      InGroup(at) ->
        dict.get(defined, at) |> result.map(Of) |> result.unwrap(heap)
      _ -> heap
    }
  }
  let types =
    list.index_map(group, fn(draft, at) {
      let assert Ok(defined) = dict.get(defined, at)
      let content = module.map_heap(draft.content, resolved)
      TypeDef(defined:, content:, is_final: draft.is_final)
    })
  #(types, known)
}

fn all_defined(
  group: List(Draft),
  first: Int,
  at: Int,
  done: Dict(Int, Defined),
) -> Dict(Int, Defined) {
  case group {
    [] -> done
    [draft, ..group] -> {
      let id = first + at
      let parent = case draft.parent {
        Some(Of(parent)) -> Some(parent)
        // it comes before this one
        Some(InGroup(parent)) -> dict.get(done, parent) |> option.from_result
        _ -> None
      }
      let above =
        option.map(parent, fn(parent) { tuple_array.to_list(parent.line) })
        |> option.unwrap([])
      // no module with a deeper one gets through
      let above = list.take(above, most_above + 1)
      let line = tuple_array.from_list(list.append(above, [id]))
      let defined = Defined(form: form_of(draft.content), id:, line:)
      all_defined(group, first, at + 1, dict.insert(done, at, defined))
    }
  }
}

fn form_of(content: Content) -> module.Form {
  case content {
    FuncContent(_) -> FuncForm
    StructContent(..) -> StructForm
    ArrayContent(Field(storage: Whole(_), ..)) -> ArrayForm
    ArrayContent(_) -> PackedForm
  }
}

/// how many types one can have above it
const most_above = 63

/// what's wrong with one that names the type above it, by the numbers that the module
/// has for them
pub fn problem(
  type_: TypeDef,
  index: Int,
  parent: TypeDef,
  parent_index: Int,
) -> Option(String) {
  let at = "type " <> int.to_string(index)
  let above = int.to_string(parent_index)
  let depth = tuple_array.size(type_.defined.line) - 1
  let fits = is_narrower(type_.content, than: parent.content)
  case depth > most_above, parent.is_final, fits {
    True, _, _ -> Some(at <> ": subtyping depth is greater than allowed")
    _, True, _ -> Some(at <> " extends final type " <> above)
    _, _, False -> Some(at <> " has invalid explicit supertype " <> above)
    _, _, _ -> None
  }
}

fn is_narrower(content: Content, than other: Content) -> Bool {
  case content, other {
    FuncContent(one), FuncContent(other) ->
      all_fit(other.params, one.params) && all_fit(one.results, other.results)
    StructContent(fields:), StructContent(fields: others) ->
      tuple_array.size(fields) >= tuple_array.size(others)
      && list.all(
        list.zip(tuple_array.to_list(fields), tuple_array.to_list(others)),
        fn(pair) { field_fits(pair.0, pair.1) },
      )
    ArrayContent(field), ArrayContent(other) -> field_fits(field, other)
    _, _ -> False
  }
}

fn all_fit(
  types: List(module.ValueType),
  others: List(module.ValueType),
) -> Bool {
  list.length(types) == list.length(others)
  && list.all(list.zip(types, others), fn(pair) {
    module.is_subtype(pair.0, of: pair.1)
  })
}

// one that can change has to be the very same
fn field_fits(field: Field, other: Field) -> Bool {
  case field, other {
    Field(Whole(type_), False), Field(Whole(other), False) ->
      module.is_subtype(type_, of: other)
    _, _ -> field == other
  }
}

/// the type of a function that js describes
pub fn signature(known: Known, type_: FuncType) -> #(Signature, Known) {
  let draft = Draft(content: FuncContent(type_), is_final: True, parent: None)
  let assert #([TypeDef(defined:, ..)], known) = define(known, [draft])
  #(Signature(defined:, type_:), known)
}

/// what a module's function type with this number is
pub fn function(types: TupleArray(TypeDef), index: Int) -> Option(Signature) {
  case tuple_array.get(index, types) {
    Some(TypeDef(content: FuncContent(type_), defined:, ..)) ->
      Some(Signature(defined:, type_:))
    _ -> None
  }
}
