//// what is in the engine's memory, as the .heapsnapshot files that V8 writes
//// and Chrome's developer tools read: a list of nodes, a list of the edges
//// between them in the order of the nodes, and the strings that both use

import arc/bytecode/key
import arc/internal/ordered_entries
import arc/internal/tree_array
import arc/rt/arena.{type Arena}
import arc/rt/gc
import arc/rt/obj
import arc/rt/prop_map
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type ObjKind, type Property,
  type SymbolId, AccessorProperty, DataProperty, Handle, SObject, SShapedObject,
  classify,
}
import arc/rt/val
import gleam/bit_array
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import gleam/string_tree.{type StringTree}

const meta =
  "{\"node_fields\":[\"type\",\"name\",\"id\",\"self_size\",\"edge_count\",\"detachedness\"],\"node_types\":[[\"hidden\",\"array\",\"string\",\"object\",\"code\",\"closure\",\"regexp\",\"number\",\"native\",\"synthetic\",\"concatenated string\",\"sliced string\",\"symbol\",\"bigint\",\"object shape\"],\"string\",\"number\",\"number\",\"number\",\"number\"],\"edge_fields\":[\"type\",\"name_or_index\",\"to_node\"],\"edge_types\":[[\"context\",\"element\",\"property\",\"internal\",\"hidden\",\"shortcut\",\"weak\"],\"string_or_number\",\"node\"],\"trace_function_info_fields\":[\"function_id\",\"name\",\"script_name\",\"script_id\",\"line\",\"column\"],\"trace_node_fields\":[\"id\",\"function_info_index\",\"count\",\"size\",\"children\"],\"sample_fields\":[\"timestamp_us\",\"last_assigned_id\"],\"location_fields\":[\"object_index\",\"script_id\",\"line\",\"column\"]}"

/// how many numbers a node takes, which are `node_fields`
const node_fields = 6

/// V8 cuts strings off here too
const longest_text = 1024

const word = 8

type NodeType {
  TString
  TObject
  TClosure
  TRegexp
  TNumber
  TSynthetic
  TSymbol
  TBigint
}

fn node_type(type_: NodeType) -> Int {
  case type_ {
    TString -> 2
    TObject -> 3
    TClosure -> 5
    TRegexp -> 6
    TNumber -> 7
    TSynthetic -> 9
    TSymbol -> 12
    TBigint -> 13
  }
}

type Edge {
  // a variable that a function holds on to
  Context(name: String, to: Target)
  Element(index: Int, to: Target)
  Property(name: String, to: Target)
  Internal(name: String, to: Target)
  Weak(name: String, to: Target)
}

type Target {
  Cell(id: Int)
  Primitive(Primitive)
}

/// what objects share with each other when it is equal
type Primitive {
  Text(String)
  Number(types.JsNum)
  Bigint(Int)
  Symbol(SymbolId)
}

type Writer {
  Writer(
    numbers: Bool,
    places: Dict(Int, Int),
    // the nodes of the primitives come after those of the cells
    primitives: Dict(Primitive, Int),
    primitives_reversed: List(Primitive),
    next_place: Int,
    strings: Dict(String, Int),
    strings_reversed: List(String),
    nodes: BitArray,
    edges: BitArray,
    edge_count: Int,
  )
}

/// `numbers` says whether the values of numbers are to be seen
pub fn take(agent: Agent, numbers numbers: Bool) -> String {
  let cells = agent.cells
  let #(roots, order, places) =
    reach(gc.agent_roots(agent), cells, [], [], dict.new())
  // what a running function holds is on Erlang's stack, where it can't be seen.
  // So running code keeps these, or nothing does and they can be collected
  let others = {
    use id, _, others <- arena.fold(_, [], cells)
    case dict.has_key(places, id) {
      True -> others
      False -> [id, ..others]
    }
  }
  let #(held, order, places) = reach(others, cells, [], order, places)
  let out =
    Writer(
      numbers:,
      places:,
      primitives: dict.new(),
      primitives_reversed: [],
      next_place: first_cell + dict.size(places),
      strings: dict.new(),
      strings_reversed: [],
      nodes: <<>>,
      edges: <<>>,
      edge_count: 0,
    )
    |> write_root(agent.realm.global_object)
    |> write_synthetic("(GC roots)", 3, roots)
    |> write_synthetic("(Running code, or not collected yet)", 5, held)
  let names =
    Names(cells:, global: agent.realm.global_object.id, known: dict.new())
  let #(out, _names) = {
    use #(out, names), id <- list.fold(list.reverse(order), #(out, names))
    case arena.get_option(id, cells) {
      Some(cell) -> {
        let #(name, names) = name_of(id, cell, names)
        let edges = edges_of(cell, out.numbers)
        #(
          write_node(
            out,
            type_of(cell),
            name,
            node_id(Handle(id)),
            size_of(cell),
            edges,
          ),
          names,
        )
      }
      None -> #(out, names)
    }
  }
  let out = write_primitives(out)
  let strings =
    list.reverse(out.strings_reversed)
    |> list.map(json_text)
    |> string.join(",\n")
  string.concat([
    "{\"snapshot\":{\"meta\":",
    meta,
    ",\"node_count\":",
    int.to_string(out.next_place),
    ",\"edge_count\":",
    int.to_string(out.edge_count),
    ",\"trace_function_count\":0,\"extra_native_bytes\":0},\n\"nodes\":[",
    without_comma(out.nodes),
    "],\n\"edges\":[",
    without_comma(out.edges),
    "],\n\"trace_function_infos\":[],\n\"trace_tree\":[],\n\"samples\":[],\n\"locations\":[],\n\"strings\":[",
    strings,
    "]}",
  ])
}

/// what a cell is called in every snapshot: an odd number above those of the
/// root and the two nodes under it
pub fn node_id(cell: Handle) -> Int {
  cell.id * 2 + 7
}

pub fn with_node_id(agent: Agent, id: Int) -> Option(Handle) {
  let cell = { id - 7 } / 2
  case int.is_odd(id) && cell >= 0, arena.get_option(cell, agent.cells) {
    True, Some(SObject(..)) | True, Some(SShapedObject(..)) ->
      Some(Handle(cell))
    _, _ -> None
  }
}

// the root, what the collector starts from, and what neither of them leads to
const first_cell = 3

/// gives each cell that the ids lead to the next place, and says which of them
/// weren't found by way of another
fn reach(
  ids: List(Int),
  cells: Arena(types.Cell),
  starts: List(Int),
  order: List(Int),
  places: Dict(Int, Int),
) -> #(List(Int), List(Int), Dict(Int, Int)) {
  case ids {
    [] -> #(list.reverse(starts), order, places)
    [id, ..rest] ->
      case dict.has_key(places, id) {
        True -> reach(rest, cells, starts, order, places)
        False ->
          case walk([id], cells, order, places) {
            #(order, places) ->
              reach(rest, cells, [id, ..starts], order, places)
          }
      }
  }
}

fn walk(
  ids: List(Int),
  cells: Arena(types.Cell),
  order: List(Int),
  places: Dict(Int, Int),
) -> #(List(Int), Dict(Int, Int)) {
  case ids {
    [] -> #(order, places)
    [id, ..rest] ->
      case dict.has_key(places, id), arena.get_option(id, cells) {
        False, Some(cell) -> {
          let places = dict.insert(places, id, first_cell + dict.size(places))
          walk(gc.push_cell_refs(cell, rest), cells, [id, ..order], places)
        }
        _, _ -> walk(rest, cells, order, places)
      }
  }
}

fn write_root(out: Writer, global: Handle) -> Writer {
  let out = add_node(out, TSynthetic, "", 1, 0, 3)
  let out = add_edge(out, 1, 1, 1)
  let #(name, out) = intern(out, "global")
  let out = case dict.get(out.places, global.id) {
    Ok(place) -> add_edge(out, 5, name, place)
    Error(Nil) -> add_edge(out, 5, name, 1)
  }
  add_edge(out, 1, 3, 2)
}

fn write_synthetic(
  out: Writer,
  name: String,
  id: Int,
  holds: List(Int),
) -> Writer {
  let edges = list.index_map(holds, fn(id, at) { Element(at + 1, Cell(id)) })
  write_node(out, TSynthetic, name, id, 0, edges)
}

fn write_node(
  out: Writer,
  type_: NodeType,
  name: String,
  id: Int,
  size: Int,
  edges: List(Edge),
) -> Writer {
  // a weak reference can be to a cell that is gone
  let edges = {
    use edge <- list.filter(edges)
    case edge.to {
      Cell(id) -> dict.has_key(out.places, id)
      Primitive(_) -> True
    }
  }
  let out = add_node(out, type_, name, id, size, list.length(edges))
  use out, edge <- list.fold(edges, out)
  let #(to, out) = place_of(out, edge.to)
  case edge {
    Element(index:, ..) -> add_edge(out, 1, index, to)
    Context(name:, ..) -> add_named_edge(out, 0, name, to)
    Property(name:, ..) -> add_named_edge(out, 2, name, to)
    Internal(name:, ..) -> add_named_edge(out, 3, name, to)
    Weak(name:, ..) -> add_named_edge(out, 6, name, to)
  }
}

fn add_named_edge(out: Writer, type_: Int, name: String, to: Int) -> Writer {
  let #(name, out) = intern(out, name)
  add_edge(out, type_, name, to)
}

fn add_edge(out: Writer, type_: Int, name: Int, to: Int) -> Writer {
  let edges = <<
    out.edges:bits,
    int.to_string(type_):utf8,
    ",",
    int.to_string(name):utf8,
    ",",
    int.to_string(to * node_fields):utf8,
    ",\n",
  >>
  Writer(..out, edges:, edge_count: out.edge_count + 1)
}

fn add_node(
  out: Writer,
  type_: NodeType,
  name: String,
  id: Int,
  size: Int,
  edges: Int,
) -> Writer {
  let #(name, out) = intern(out, name)
  let nodes = <<
    out.nodes:bits,
    int.to_string(node_type(type_)):utf8,
    ",",
    int.to_string(name):utf8,
    ",",
    int.to_string(id):utf8,
    ",",
    int.to_string(size):utf8,
    ",",
    int.to_string(edges):utf8,
    ",0,\n",
  >>
  Writer(..out, nodes:)
}

/// what the edges so far lead to that isn't a cell, and then what those lead to
fn write_primitives(out: Writer) -> Writer {
  case list.reverse(out.primitives_reversed) {
    [] -> out
    values ->
      list.fold(values, Writer(..out, primitives_reversed: []), write_primitive)
      |> write_primitives
  }
}

fn write_primitive(out: Writer, value: Primitive) -> Writer {
  // an even number, which no cell has, and the same one in the next snapshot
  let id = 2 * { hash(value, 4_294_967_296) + 1 }
  let with = fn(type_, name, size, edge, text) {
    let edges = [Internal(edge, Primitive(Text(text)))]
    write_node(out, type_, name, id, size, edges)
  }
  case value {
    Text(text) ->
      write_node(out, TString, cut(text), id, string.byte_size(text) + 24, [])
    Number(number) -> {
      let name = case number {
        types.JInt(_) -> "smi number"
        _ -> "heap number"
      }
      let text = val.jsnum_to_string(number)
      with(TNumber, name, 2 * word, "value", text)
    }
    Bigint(value) -> {
      let size = flat_words(value) * word
      case out.numbers {
        True -> with(TBigint, "bigint", size, "value", int.to_string(value))
        False -> write_node(out, TBigint, "bigint", id, size, [])
      }
    }
    Symbol(symbol) -> {
      let name = option.unwrap(types.symbol_description(symbol), "")
      with(TSymbol, "symbol", flat_words(symbol) * word, "name", name)
    }
  }
}

fn place_of(out: Writer, to: Target) -> #(Int, Writer) {
  case to {
    Cell(id) -> #(result.unwrap(dict.get(out.places, id), 0), out)
    Primitive(value) ->
      case dict.get(out.primitives, value) {
        Ok(place) -> #(place, out)
        Error(Nil) -> {
          let place = out.next_place
          #(
            place,
            Writer(
              ..out,
              next_place: place + 1,
              primitives: dict.insert(out.primitives, value, place),
              primitives_reversed: [value, ..out.primitives_reversed],
            ),
          )
        }
      }
  }
}

fn intern(out: Writer, text: String) -> #(Int, Writer) {
  case dict.get(out.strings, text) {
    Ok(place) -> #(place, out)
    Error(Nil) -> {
      let place = dict.size(out.strings)
      #(
        place,
        Writer(
          ..out,
          strings: dict.insert(out.strings, text, place),
          strings_reversed: [text, ..out.strings_reversed],
        ),
      )
    }
  }
}

fn type_of(cell: types.Cell) -> NodeType {
  case cell {
    SObject(kind: types.RegExpObj(..), ..) -> TRegexp
    SObject(kind:, ..) ->
      case function_name(kind) {
        Some(_) -> TClosure
        None -> TObject
      }
    _ -> TObject
  }
}

/// what an object is called, which is what its constructor is called
type Names {
  Names(
    cells: Arena(types.Cell),
    global: Int,
    // for each prototype, what the objects under it are called
    known: Dict(Int, String),
  )
}

fn name_of(id: Int, cell: types.Cell, names: Names) -> #(String, Names) {
  case cell {
    SObject(..) if id == names.global -> #("global", names)
    SObject(kind: types.RegExpObj(source:, ..), ..) -> #(cut(source), names)
    SObject(kind: types.ModuleNamespace(..), ..) -> #("Module", names)
    SObject(kind:, proto:, ..) ->
      case function_name(kind) {
        Some(name) -> #(name, names)
        None -> under(proto, names)
      }
    SShapedObject(proto:, ..) -> under(proto, names)
    types.SBox(..) -> #("system / Variable", names)
    types.SGenerator(..) | types.SAsyncGen(..) -> #("system / Generator", names)
    types.SAsyncContext(..) -> #("system / AsyncFunction", names)
    types.SDisposeCapability(..) -> #("system / DisposeCapability", names)
    types.SGather(..) -> #("system / PromiseGather", names)
  }
}

fn under(proto: Option(Handle), names: Names) -> #(String, Names) {
  case proto {
    None -> #("Object", names)
    Some(Handle(id)) ->
      case dict.get(names.known, id) {
        Ok(name) -> #(name, names)
        Error(Nil) -> {
          let cell = arena.get_option(id, names.cells)
          let #(name, names) = case option.then(cell, constructor(_, names)) {
            Some(name) -> #(name, names)
            None -> under(option.then(cell, prototype), names)
          }
          #(name, Names(..names, known: dict.insert(names.known, id, name)))
        }
      }
  }
}

fn prototype(cell: types.Cell) -> Option(Handle) {
  case cell {
    SObject(proto:, ..) | SShapedObject(proto:, ..) -> proto
    _ -> None
  }
}

fn constructor(cell: types.Cell, names: Names) -> Option(String) {
  let value = case cell {
    SObject(props:, ..) ->
      case prop_map.get(props, key.named("constructor")) {
        Ok(DataProperty(value:, ..)) -> Some(value)
        Ok(AccessorProperty(..)) | Error(Nil) -> None
      }
    SShapedObject(slots:, offsets:, ..) ->
      list.find(dict.values(offsets), fn(one) {
        one.0 == key.named("constructor")
      })
      |> option.from_result
      |> option.map(fn(one) { obj.shape_slots_get(slots, one.1) })
    _ -> None
  }
  use value <- option.then(value)
  case classify(value) {
    types.KHandle(Handle(id)) ->
      case arena.get_option(id, names.cells) {
        Some(SObject(kind:, ..)) ->
          case function_name(kind) {
            Some("") | None -> None
            name -> name
          }
        _ -> None
      }
    _ -> None
  }
}

/// None for what can't be called
fn function_name(kind: ObjKind) -> Option(String) {
  case kind {
    types.CompiledFn(name:, ..) | types.NativeFn(name:, ..) -> Some(name)
    types.BytecodeFn(template:, ..) -> Some(option.unwrap(template.name, ""))
    types.BoundFn(target_name:, ..) -> Some("bound " <> target_name)
    _ -> None
  }
}

fn edges_of(cell: types.Cell, numbers: Bool) -> List(Edge) {
  case cell {
    SShapedObject(proto:, slots:, offsets:, ..) -> {
      use edges, _, #(key, at) <- dict.fold(offsets, proto_edge(proto))
      to_value(edges, named(key), obj.shape_slots_get(slots, at), numbers)
    }
    SObject(kind:, proto:, props:, symbol_props:, elements:, ..) -> {
      let edges = kind_edges(kind, proto_edge(proto), numbers)
      let edges = {
        use edges, key, property <- prop_map.fold(props, edges)
        property_edges(edges, named(key), property, numbers)
      }
      let edges = {
        use edges, #(symbol, property) <- list.fold(symbol_props, edges)
        let name =
          "<symbol "
          <> option.unwrap(types.symbol_description(symbol), "")
          <> ">"
        property_edges(edges, Property(name, _), property, numbers)
      }
      case elements {
        types.NoElements -> edges
        types.Dense(slots) -> {
          use index, value, edges <- tree_array.sparse_fold(_, edges, slots)
          to_value(edges, Element(index, _), value, numbers)
        }
        types.Shifted(offset:, slots:) -> {
          use index, value, edges <- tree_array.sparse_fold(_, edges, slots)
          to_value(edges, Element(index - offset, _), value, numbers)
        }
        types.Sparse(slots) -> {
          use edges, index, value <- dict.fold(slots, edges)
          to_value(edges, Element(index, _), value, numbers)
        }
      }
    }
    types.SBox(value:) ->
      case is_private_name(value) {
        True -> []
        False -> to_value([], Internal("value", _), value, numbers)
      }
    _ -> numbered(gc.push_cell_refs(cell, []), Internal)
  }
}

fn named(key: key.PropertyKey) -> fn(Target) -> Edge {
  case key {
    key.Index(n) -> Element(n, _)
    key.Named(name:, ..) -> Property(name, _)
    key.Private(text:, ..) -> Property(text, _)
  }
}

fn proto_edge(proto: Option(Handle)) -> List(Edge) {
  case proto {
    Some(Handle(id)) -> [Property("__proto__", Cell(id))]
    None -> []
  }
}

fn property_edges(
  edges: List(Edge),
  edge: fn(Target) -> Edge,
  property: Property,
  numbers: Bool,
) -> List(Edge) {
  case property {
    DataProperty(value:, ..) -> to_value(edges, edge, value, numbers)
    AccessorProperty(get:, set:, ..) -> {
      let add = fn(edges, prefix, function) {
        case option.map(function, classify), edge(Cell(0)) {
          Some(types.KHandle(Handle(id))), Property(name:, ..) -> [
            Property(prefix <> name, Cell(id)),
            ..edges
          ]
          Some(types.KHandle(Handle(id))), _ -> [edge(Cell(id)), ..edges]
          _, _ -> edges
        }
      }
      add(edges, "get ", get) |> add("set ", set)
    }
  }
}

fn to_value(
  edges: List(Edge),
  edge: fn(Target) -> Edge,
  value: JsVal,
  numbers: Bool,
) -> List(Edge) {
  case classify(value) {
    types.KHandle(Handle(id)) -> [edge(Cell(id)), ..edges]
    types.KStr(text) -> [edge(Primitive(Text(text))), ..edges]
    types.KBig(value) -> [edge(Primitive(Bigint(value))), ..edges]
    types.KSym(symbol) -> [edge(Primitive(Symbol(symbol))), ..edges]
    types.KNum(number) if numbers -> [edge(Primitive(Number(number))), ..edges]
    types.KNum(_) | types.KBool(_) | types.KUndef | types.KNull | types.KTdz ->
      edges
  }
}

/// what an object holds besides its properties
fn kind_edges(kind: ObjKind, edges: List(Edge), numbers: Bool) -> List(Edge) {
  case kind {
    types.MapObj(entries:) -> {
      use edges, map_key, value <- ordered_entries.fold(entries, edges)
      let map_key = types.map_key_to_js(map_key)
      to_value(edges, Internal("key", _), map_key, numbers)
      |> to_value(Internal("value", _), value, numbers)
    }
    types.SetObj(entries:) -> {
      use edges, value, _ <- ordered_entries.fold(entries, edges)
      to_value(edges, Internal("value", _), types.map_key_to_js(value), numbers)
    }
    types.PromiseObj(state: types.PromiseFulfilled(value), ..) ->
      to_value(edges, Internal("result", _), value, numbers)
    types.PromiseObj(state: types.PromiseRejected(reason), ..) ->
      to_value(edges, Internal("reason", _), reason, numbers)
    types.StringObj(value:) -> [
      Internal("value", Primitive(Text(value))),
      ..edges
    ]
    types.WeakRefObj(target: Some(target)) ->
      to_value(edges, Weak("target", _), target, numbers)
    types.ProxyObj(target:, handler:, ..) -> [
      Internal("target", Cell(target.id)),
      Internal("handler", Cell(handler.id)),
      ..edges
    ]
    types.TypedArrayObj(buffer:, ..) | types.DataViewObj(buffer:, ..) -> [
      Internal("buffer", Cell(buffer.id)),
      ..edges
    ]
    types.BytecodeFn(env:, home_object:, fields_init:, ..) ->
      numbered(gc.push_refs(env, []), Context)
      |> list.append(optional("home_object", home_object))
      |> list.append(optional("fields", fields_init))
      |> list.append(edges)
    types.CompiledFn(..) ->
      list.append(numbered(kind_refs(kind), Context), edges)
    _ -> list.append(numbered(kind_refs(kind), Internal), edges)
  }
}

fn optional(name: String, object: Option(Handle)) -> List(Edge) {
  case object {
    Some(Handle(id)) -> [Internal(name, Cell(id))]
    None -> []
  }
}

fn kind_refs(kind: ObjKind) -> List(Int) {
  gc.push_cell_refs(types.plain_object(kind, None, prop_map.new()), [])
}

fn numbered(ids: List(Int), edge: fn(String, Target) -> Edge) -> List(Edge) {
  use id, at <- list.index_map(list.unique(ids))
  edge(int.to_string(at + 1), Cell(id))
}

/// the bytes that a cell takes by itself. Code, and what host functions hold,
/// is shared and isn't counted
fn size_of(cell: types.Cell) -> Int {
  case cell {
    SShapedObject(slots:, ..) -> { 5 + flat_words(slots) } * word
    SObject(kind:, ..) ->
      flat_words(SObject(..cell, kind: types.Ordinary)) * word + kind_size(kind)
    types.SBox(..) -> 2 * word
    _ -> 16 * word
  }
}

fn kind_size(kind: ObjKind) -> Int {
  case kind {
    types.Ordinary | types.GlobalObj | types.WatchedObj -> 0
    types.ArrayBufferObj(storage:) ->
      case storage {
        types.Bytes(bytes:, ..) | types.Immutable(bytes:) ->
          bit_array.byte_size(bytes)
        types.Chunked(byte_length:, ..) -> byte_length
        // the bytes are everyone's who shares them
        types.Shared(..) | types.Detached(..) -> 0
      }
      + 4
      * word
    types.BytecodeFn(env:, ..) -> { 9 + flat_words(env) } * word
    types.MapObj(entries:) | types.SetObj(entries:) ->
      flat_words(entries) * word
    types.WeakMapObj(entries:) -> flat_words(entries) * word
    types.WeakSetObj(entries:) -> flat_words(entries) * word
    types.PromiseObj(state:, ..) -> { 3 + flat_words(state) } * word
    types.BoundFn(..) | types.ErrorObj(..) -> flat_words(kind) * word
    _ -> 8 * word
  }
}

fn cut(text: String) -> String {
  case string.byte_size(text) > longest_text {
    True -> string.slice(text, 0, longest_text)
    False -> text
  }
}

fn without_comma(numbers: BitArray) -> String {
  bit_array.slice(numbers, 0, bit_array.byte_size(numbers) - 2)
  |> result.try(bit_array.to_string)
  |> result.unwrap("")
}

@external(erlang, "erts_debug", "flat_size")
fn flat_words(term: a) -> Int

@external(erlang, "erlang", "phash2")
fn hash(value: a, below: Int) -> Int

fn json_text(text: String) -> String {
  string_tree.to_string(json_encode(text))
}

@external(erlang, "json", "encode_binary")
fn json_encode(text: String) -> StringTree

@external(erlang, "spark_heap_snapshot_ffi", "is_private_name")
fn is_private_name(value: JsVal) -> Bool
