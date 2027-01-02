//// reads the sections of a WebAssembly module. What's in its functions is left
//// to `spark/wasm/lower`

import arc/internal/tuple_array.{type TupleArray}
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/wasm/module.{
  type Code, type Content, type Data, type Elements, type Export, type Extern,
  type Field, type GlobalType, type HeapType, type Import, type Kind,
  type Limits, type Module, type Problem, type Signature, type TableType,
  type TypeDef, type ValueType, Active, Any, AnyArray, AnyExn, AnyExtern,
  AnyFunc, AnyStruct, ArrayContent, Code, Data, Declared, Elements, Eq, Export,
  Expressions, F32, F64, Field, FuncContent, FuncExtern, FuncKind, FuncType,
  Functions, GlobalExtern, GlobalKind, GlobalType, I31, I32, I64, Import,
  InGroup, Limits, MemoryExtern, MemoryKind, Module, NoAny, NoExn, NoExtern,
  NoFunc, Of, Packed16, Packed8, Passive, Problem, Ref, StructContent,
  TableExtern, TableKind, TableType, TagExtern, TagKind, V128, Whole,
}
import spark/wasm/ops
import spark/wasm/types.{type Draft, type Known, Draft}

/// what is left to read, and where that ends in the file
pub type Reader {
  Reader(bytes: BitArray, end: Int)
}

type Read(a) =
  Result(#(a, Reader), Problem)

pub fn position(reader: Reader) -> Int {
  reader.end - bit_array.byte_size(reader.bytes)
}

pub fn fail(reader: Reader, message: String) -> Result(a, Problem) {
  Error(Problem(message:, offset: position(reader)))
}

// most things are read first and found wrong after that
fn wrong(at: Reader, is_wrong: Bool, message: fn() -> String) {
  case is_wrong {
    True -> fail(at, message())
    False -> Ok(Nil)
  }
}

pub fn byte(reader: Reader) -> Read(Int) {
  case reader.bytes {
    <<byte, bytes:bytes>> -> Ok(#(byte, Reader(..reader, bytes:)))
    _ -> fail(reader, "expected 1 bytes, fell off end")
  }
}

/// `what` is what it is the number of, for the message when it isn't one
pub fn u32(reader: Reader, what: String) -> Read(Int) {
  case reader.bytes {
    <<0:1, value:7, bytes:bytes>> -> Ok(#(value, Reader(..reader, bytes:)))
    <<1:1, low:7, 0:1, high:7, bytes:bytes>> ->
      Ok(#(high * 128 + low, Reader(..reader, bytes:)))
    _ -> unsigned(reader, what, 32, 0, 0)
  }
}

pub fn u64(reader: Reader, what: String) -> Read(Int) {
  unsigned(reader, what, 64, 0, 0)
}

fn unsigned(
  reader: Reader,
  what: String,
  bits: Int,
  shift: Int,
  sum: Int,
) -> Read(Int) {
  let room = bits - shift
  case reader.bytes {
    <<1:1, _:bits>> if room < 7 ->
      fail(reader, "length overflow while decoding " <> what)
    <<more:1, value:7, bytes:bytes>> -> {
      use <- bool.lazy_guard(
        room < 7 && value >= int.bitwise_shift_left(1, room),
        fn() { fail(reader, "extra bits in varint") },
      )
      let sum = sum + int.bitwise_shift_left(value, shift)
      let rest = Reader(..reader, bytes:)
      case more {
        0 -> Ok(#(sum, rest))
        _ -> unsigned(rest, what, bits, shift + 7, sum)
      }
    }
    _ -> fail(reader, "reached end while decoding " <> what)
  }
}

pub fn signed(reader: Reader, bits: Int, what: String) -> Read(Int) {
  case reader.bytes {
    <<0:1, value:7-signed, bytes:bytes>> ->
      Ok(#(value, Reader(..reader, bytes:)))
    _ -> signed_from(reader, what, bits, 0, 0)
  }
}

fn signed_from(
  reader: Reader,
  what: String,
  bits: Int,
  shift: Int,
  sum: Int,
) -> Read(Int) {
  let room = bits - shift
  case reader.bytes {
    <<1:1, value:7, bytes:bytes>> if room > 7 ->
      signed_from(
        Reader(..reader, bytes:),
        what,
        bits,
        shift + 7,
        sum + int.bitwise_shift_left(value, shift),
      )
    <<0:1, value:7-signed, bytes:bytes>> -> {
      let limit = int.bitwise_shift_left(1, int.min(room, 7) - 1)
      case value >= 0 - limit && value < limit {
        True ->
          Ok(#(
            sum + int.bitwise_shift_left(value, shift),
            Reader(..reader, bytes:),
          ))
        False -> fail(reader, "extra bits in varint")
      }
    }
    <<1:1, _:bits>> -> fail(reader, "length overflow while decoding " <> what)
    _ -> fail(reader, "reached end while decoding " <> what)
  }
}

pub fn take(reader: Reader, size: Int) -> Read(BitArray) {
  case reader.bytes {
    <<part:bytes-size(size), bytes:bytes>> ->
      Ok(#(part, Reader(..reader, bytes:)))
    _ ->
      fail(reader, "expected " <> int.to_string(size) <> " bytes, fell off end")
  }
}

fn name(reader: Reader, what: String) -> Read(String) {
  use #(size, reader) <- result.try(u32(reader, "length"))
  use #(bytes, rest) <- result.try(take(reader, size))
  case bit_array.to_string(bytes) {
    Ok(name) -> Ok(#(name, rest))
    Error(Nil) -> fail(reader, what <> ": no valid UTF-8 string")
  }
}

// `most` is how many V8 takes
fn vector(
  reader: Reader,
  what: String,
  most: Int,
  item: fn(Reader) -> Read(a),
) -> Read(List(a)) {
  use #(count, rest) <- result.try(count(reader, what, most))
  times(rest, count, item, [])
}

fn count(reader: Reader, what: String, most: Int) -> Read(Int) {
  use #(count, rest) <- result.try(u32(reader, what))
  use Nil <- result.map(
    wrong(reader, count > most, fn() {
      what
      <> " of "
      <> int.to_string(count)
      <> " exceeds internal limit of "
      <> int.to_string(most)
    }),
  )
  #(count, rest)
}

fn times(
  reader: Reader,
  count: Int,
  item: fn(Reader) -> Read(a),
  done: List(a),
) -> Read(List(a)) {
  use <- bool.guard(count == 0, Ok(#(list.reverse(done), reader)))
  use #(one, reader) <- result.try(item(reader))
  times(reader, count - 1, item, [one, ..done])
}

/// the types that can be named where something is read
pub type Names =
  fn(Int) -> Option(HeapType)

pub fn names_of(types: TupleArray(TypeDef)) -> Names {
  fn(index) {
    use type_ <- option.map(tuple_array.get(index, types))
    Of(type_.defined)
  }
}

pub fn value_type(reader: Reader, names: Names) -> Read(ValueType) {
  use #(code, rest) <- result.try(case reader.bytes {
    <<>> -> fail(reader, "value type opcode")
    _ -> byte(reader)
  })
  case code {
    0x7f -> Ok(#(I32, rest))
    0x7e -> Ok(#(I64, rest))
    0x7d -> Ok(#(F32, rest))
    0x7c -> Ok(#(F64, rest))
    0x7b -> Ok(#(V128, rest))
    0x64 | 0x63 -> {
      use #(heap, rest) <- result.map(heap_type(rest, names))
      #(Ref(nullable: code == 0x63, heap:), rest)
    }
    _ ->
      case abstract_type(code - 0x80) {
        Some(heap) -> Ok(#(Ref(nullable: True, heap:), rest))
        None ->
          fail(
            reader,
            "invalid value type 0x" <> string.lowercase(int.to_base16(code)),
          )
      }
  }
}

fn abstract_type(code: Int) -> Option(HeapType) {
  case code {
    -12 -> Some(NoExn)
    -13 -> Some(NoFunc)
    -14 -> Some(NoExtern)
    -15 -> Some(NoAny)
    -16 -> Some(AnyFunc)
    -17 -> Some(AnyExtern)
    -18 -> Some(Any)
    -19 -> Some(Eq)
    -20 -> Some(I31)
    -21 -> Some(AnyStruct)
    -22 -> Some(AnyArray)
    -23 -> Some(AnyExn)
    _ -> None
  }
}

pub fn heap_type(reader: Reader, names: Names) -> Read(HeapType) {
  use #(code, rest) <- result.try(signed(reader, 33, "heap type"))
  let #(heap, problem) = case code < 0 {
    True -> #(abstract_type(code), "Unknown heap type " <> int.to_string(code))
    False -> #(
      names(code),
      "Type index " <> int.to_string(code) <> " is out of bounds",
    )
  }
  case heap {
    Some(heap) -> Ok(#(heap, rest))
    None -> fail(reader, problem)
  }
}

fn reference_type(
  reader: Reader,
  names: Names,
  message: fn(ValueType) -> String,
) -> Read(ValueType) {
  use #(type_, rest) <- result.try(value_type(reader, names))
  case type_ {
    Ref(..) -> Ok(#(type_, rest))
    I32 | I64 | F32 | F64 | V128 -> fail(reader, message(type_))
  }
}

/// the types that there are so far
type Types {
  Types(
    known: Known,
    size: Int,
    by_index: Dict(Int, TypeDef),
    /// those that name the type above them, with its number
    parents: List(#(Int, Int)),
  )
}

fn type_section(
  reader: Reader,
  known: Known,
) -> Read(#(TupleArray(TypeDef), Known)) {
  use #(count, reader) <- result.try(count(reader, "types count", most_items))
  let types = Types(known:, size: 0, by_index: dict.new(), parents: [])
  use #(types, reader) <- result.try(type_groups(reader, count, types))
  let find = fn(index) {
    let assert Ok(type_) = dict.get(types.by_index, index)
    type_
  }
  use Nil <- result.map(
    list.try_each(list.reverse(types.parents), fn(pair) {
      let #(index, parent) = pair
      case types.problem(find(index), index, find(parent), parent) {
        Some(message) -> fail(reader, message)
        None -> Ok(Nil)
      }
    }),
  )
  let all =
    int.range(0, types.size, [], fn(all, index) { [find(index), ..all] })
  #(#(tuple_array.from_list(list.reverse(all)), types.known), reader)
}

fn type_groups(reader: Reader, count: Int, types: Types) -> Read(Types) {
  use <- bool.guard(count == 0, Ok(#(types, reader)))
  use #(size, reader) <- result.try(group_size(reader))
  let names = fn(index) {
    case index - types.size {
      at if at >= size -> None
      at if at >= 0 -> Some(InGroup(at))
      _ ->
        dict.get(types.by_index, index)
        |> option.from_result
        |> option.map(fn(type_) { Of(type_.defined) })
    }
  }
  use #(drafts, reader) <- result.try(
    drafts(reader, names, types.size, size, []),
  )
  type_groups(reader, count - 1, with_group(types, drafts))
}

fn group_size(reader: Reader) -> Read(Int) {
  case reader.bytes {
    <<0x4e, bytes:bytes>> ->
      count(Reader(..reader, bytes:), "recursive group size", most_items)
    _ -> Ok(#(1, reader))
  }
}

// with the number of the type above each
fn with_group(types: Types, drafts: List(#(Draft, Option(Int)))) -> Types {
  let Types(known:, size:, by_index:, parents:) = types
  let #(group, known) =
    types.define(known, list.map(drafts, fn(draft) { draft.0 }))
  let by_index =
    list.index_fold(group, by_index, fn(by_index, type_, at) {
      dict.insert(by_index, size + at, type_)
    })
  let parents =
    list.index_fold(drafts, parents, fn(parents, draft, at) {
      case draft.1 {
        Some(parent) -> [#(size + at, parent), ..parents]
        None -> parents
      }
    })
  Types(known:, size: size + list.length(group), by_index:, parents:)
}

fn drafts(
  reader: Reader,
  names: Names,
  index: Int,
  count: Int,
  done: List(#(Draft, Option(Int))),
) -> Read(List(#(Draft, Option(Int)))) {
  use <- bool.guard(count == 0, Ok(#(list.reverse(done), reader)))
  use #(form, rest) <- result.try(type_form(reader))
  use #(draft, rest) <- result.try(case form {
    0x4f | 0x50 -> {
      use #(parent, rest) <- result.try(parent(rest, index))
      use #(content, rest) <- result.map(type_content(rest, names))
      let above = option.then(parent, names)
      let draft = Draft(content:, is_final: form == 0x4f, parent: above)
      #(#(draft, parent), rest)
    }
    _ -> {
      use #(content, rest) <- result.map(type_content(reader, names))
      #(#(Draft(content:, is_final: True, parent: None), None), rest)
    }
  })
  drafts(rest, names, index + 1, count - 1, [draft, ..done])
}

fn type_form(reader: Reader) -> Read(Int) {
  case reader.bytes {
    <<>> -> fail(reader, "type kind")
    _ -> byte(reader)
  }
}

fn parent(reader: Reader, index: Int) -> Read(Option(Int)) {
  use #(count, rest) <- result.try(count(reader, "supertype count", 1))
  use <- bool.guard(count == 0, Ok(#(None, rest)))
  use #(parent, rest) <- result.try(u32(rest, "supertype"))
  use Nil <- result.map(
    wrong(rest, parent >= index, fn() {
      "type "
      <> int.to_string(index)
      <> ": invalid supertype "
      <> int.to_string(parent)
    }),
  )
  #(Some(parent), rest)
}

fn type_content(reader: Reader, names: Names) -> Read(Content) {
  use #(form, rest) <- result.try(type_form(reader))
  case form {
    0x60 -> {
      let one = value_type(_, names)
      use #(params, rest) <- result.try(vector(rest, "param count", 1000, one))
      use #(results, rest) <- result.map(vector(rest, "return count", 1000, one))
      #(FuncContent(FuncType(params:, results:)), rest)
    }
    0x5f -> {
      // V8 has that comma
      use #(fields, rest) <- result.map(
        vector(rest, ", field count", 10_000, field(_, names)),
      )
      #(StructContent(fields: tuple_array.from_list(fields)), rest)
    }
    0x5e -> as_(field(rest, names), ArrayContent)
    _ -> fail(reader, "unknown type form: " <> int.to_string(form))
  }
}

fn field(reader: Reader, names: Names) -> Read(Field) {
  use #(storage, rest) <- result.try(case reader.bytes {
    <<0x78, bytes:bytes>> -> Ok(#(Packed8, Reader(..reader, bytes:)))
    <<0x77, bytes:bytes>> -> Ok(#(Packed16, Reader(..reader, bytes:)))
    _ -> as_(value_type(reader, names), Whole)
  })
  use #(flag, after) <- result.try(byte(rest))
  use Nil <- result.map(wrong(rest, flag > 1, fn() { "invalid mutability" }))
  #(Field(storage:, is_mutable: flag == 1), after)
}

const most_items = 1_000_000

fn signature(
  reader: Reader,
  types: TupleArray(TypeDef),
) -> Read(#(Int, Signature)) {
  use #(index, rest) <- result.try(u32(reader, "signature index"))
  case types.function(types, index) {
    Some(type_) -> Ok(#(#(index, type_), rest))
    None ->
      fail(
        reader,
        "no signature at index "
          <> int.to_string(index)
          <> " ("
          <> int.to_string(tuple_array.size(types))
          <> " types)",
      )
  }
}

fn counted(items: TupleArray(a), one: String, more: String) -> String {
  case tuple_array.size(items) {
    1 -> "1 " <> one
    size -> int.to_string(size) <> " " <> more
  }
}

fn index(
  reader: Reader,
  items: TupleArray(a),
  what: String,
) -> Read(#(Int, a)) {
  use #(index, rest) <- result.try(u32(reader, "index"))
  case tuple_array.get(index, items) {
    Some(item) -> Ok(#(#(index, item), rest))
    None ->
      fail(
        reader,
        what
          <> " index "
          <> int.to_string(index)
          <> " out of bounds ("
          <> counted(items, "entry", "entries")
          <> ")",
      )
  }
}

fn limits(reader: Reader, most: Int, is_memory: Bool) -> Read(Limits) {
  use #(flags, rest) <- result.try(byte(reader))
  let #(what, unit, is_known) = case is_memory {
    True -> #("memory", " pages", flags < 8)
    False -> #("table", " elements", flags < 8)
  }
  use Nil <- result.try(
    wrong(reader, !is_known, fn() {
      "invalid "
      <> what
      <> " limits flags 0x"
      <> string.lowercase(int.to_base16(flags))
    }),
  )
  let is_shared = int.bitwise_and(flags, 2) != 0
  let is_64 = int.bitwise_and(flags, 4) != 0
  use Nil <- result.try(
    wrong(reader, is_shared && !is_memory, fn() {
      "invalid table limits flags 0x" <> string.lowercase(int.to_base16(flags))
    }),
  )
  let number = case is_64 {
    True -> u64
    False -> u32
  }
  let most = case is_64 && is_memory {
    True -> 281_474_976_710_656
    False -> most
  }
  let sized = fn(size) { "(" <> int.to_string(size) <> unit <> ")" }
  use #(min, after) <- result.try(number(rest, "initial size"))
  use Nil <- result.try(
    wrong(rest, min > most, fn() {
      "initial "
      <> what
      <> " size "
      <> sized(min)
      <> " is larger than implementation limit "
      <> sized(most)
    }),
  )
  use <- bool.lazy_guard(int.bitwise_and(flags, 1) == 0, fn() {
    use Nil <- result.map(
      wrong(reader, is_shared, fn() {
        "shared memory must have a maximum defined"
      }),
    )
    #(Limits(min:, max: None, is_shared:, is_64:), after)
  })
  use #(max, last) <- result.try(number(after, "maximum size"))
  use Nil <- result.try(
    wrong(after, is_memory && max > most, fn() {
      "maximum memory size "
      <> sized(max)
      <> " is larger than implementation limit "
      <> sized(most)
    }),
  )
  use Nil <- result.map(
    wrong(after, max < min, fn() {
      "maximum "
      <> what
      <> " size "
      <> sized(max)
      <> " is less than initial "
      <> sized(min)
    }),
  )
  #(Limits(min:, max: Some(max), is_shared:, is_64:), last)
}

const most_pages = 65_536

pub const most_elements = 10_000_000

fn memory_type(reader: Reader) -> Read(Limits) {
  limits(reader, most_pages, True)
}

fn table_type(
  reader: Reader,
  names: Names,
  message: fn(ValueType) -> String,
) -> Read(TableType) {
  use #(element, reader) <- result.try(reference_type(reader, names, message))
  use #(limits, reader) <- result.map(limits(reader, most_elements, False))
  #(TableType(element:, limits:), reader)
}

fn global_type(reader: Reader, names: Names) -> Read(GlobalType) {
  use #(value, reader) <- result.try(value_type(reader, names))
  use #(flag, rest) <- result.try(byte(reader))
  case flag {
    0 | 1 -> Ok(#(GlobalType(value:, is_mutable: flag == 1), rest))
    _ ->
      fail(
        reader,
        "invalid global flags 0x" <> string.lowercase(int.to_base16(flag)),
      )
  }
}

fn tag_type(reader: Reader, types: TupleArray(TypeDef)) -> Read(Signature) {
  use #(attribute, rest) <- result.try(u32(reader, "exception attribute"))
  use Nil <- result.try(
    wrong(reader, attribute != 0, fn() {
      "exception attribute " <> int.to_string(attribute) <> " not supported"
    }),
  )
  use #(#(index, type_), after) <- result.try(signature(rest, types))
  use Nil <- result.map(
    wrong(rest, type_.type_.results != [], fn() {
      "tag signature " <> int.to_string(index) <> " has non-void return"
    }),
  )
  #(type_, after)
}

fn import_entry(reader: Reader, types: TupleArray(TypeDef)) -> Read(Import) {
  let names = names_of(types)
  let offset = position(reader)
  use #(module, reader) <- result.try(name(reader, "module name"))
  use #(name, reader) <- result.try(name(reader, "field name"))
  use #(kind, rest) <- result.try(byte(reader))
  use #(type_, reader) <- result.map(case kind {
    0 -> {
      use #(#(_, type_), rest) <- result.map(signature(rest, types))
      #(FuncExtern(type_:), rest)
    }
    1 -> {
      let message = fn(type_) {
        "Invalid table type " <> module.type_name(types, Some(type_))
      }
      as_(table_type(rest, names, message), TableExtern)
    }
    2 -> as_(memory_type(rest), MemoryExtern)
    3 -> as_(global_type(rest, names), GlobalExtern)
    4 -> as_(tag_type(rest, types), TagExtern)
    _ -> Error(Problem(message: "unknown import kind " <> hex(kind), offset:))
  })
  #(Import(module:, name:, type_:, offset:), reader)
}

fn hex(code: Int) -> String {
  "0x"
  <> string.lowercase(int.to_base16(code))
  |> string.pad_start(to: 2, with: "0")
}

fn as_(read: Read(a), wrap: fn(a) -> b) -> Read(b) {
  use #(item, rest) <- result.map(read)
  #(wrap(item), rest)
}

fn export_entry(reader: Reader, module: Module) -> Read(#(Export, Reader)) {
  let start = reader
  use #(name, reader) <- result.try(name(reader, "field name"))
  use #(kind, rest) <- result.try(byte(reader))
  use #(#(kind, index), rest) <- result.map(case kind {
    0 -> exported(rest, module.functions, "function", FuncKind)
    1 -> exported(rest, module.tables, "table", TableKind)
    2 -> {
      use #(index, after) <- result.try(u32(rest, "memory index"))
      use Nil <- result.map(
        wrong(rest, index >= tuple_array.size(module.memories), fn() {
          "invalid exported memory index "
          <> int.to_string(index)
          <> " (having "
          <> counted(module.memories, "memory", "memories")
          <> ")"
        }),
      )
      #(#(MemoryKind, index), after)
    }
    3 -> exported(rest, module.globals, "global", GlobalKind)
    4 -> exported(rest, module.tags, "tag", TagKind)
    _ -> fail(reader, "invalid export kind " <> hex(kind))
  })
  #(#(Export(name:, kind:, index:), start), rest)
}

fn exported(
  reader: Reader,
  items: TupleArray(a),
  what: String,
  kind: Kind,
) -> Read(#(Kind, Int)) {
  use #(#(index, _), rest) <- result.map(index(reader, items, what))
  #(#(kind, index), rest)
}

fn global_entries(
  reader: Reader,
  module: Module,
  check: Check,
  count: Int,
  done: List(#(GlobalType, Code)),
) -> Read(List(#(GlobalType, Code))) {
  use <- bool.lazy_guard(count == 0, fn() { Ok(#(list.reverse(done), reader)) })
  use #(type_, rest) <- result.try(global_type(reader, names_of(module.types)))
  // it can use those before it
  let checked = fn(module: Module, code: Code, type_) {
    let before = list.map(done, fn(global) { global.0 })
    let globals = case list.contains(byte_list(code.bytes, []), 0x23) {
      True -> and_then(module.globals, list.reverse(before))
      False -> module.globals
    }
    check(Module(..module, globals:), code, type_)
  }
  use #(init, rest) <- result.try(constant(rest, module, type_.value, checked))
  global_entries(rest, module, check, count - 1, [#(type_, init), ..done])
}

fn byte_list(bytes: BitArray, done: List(Int)) -> List(Int) {
  case bytes {
    <<byte, rest:bytes>> -> byte_list(rest, [byte, ..done])
    _ -> done
  }
}

/// the code of a constant expression. Nothing in one holds a block, so it goes up
/// to the first `end` that isn't a part of a number
fn constant(
  reader: Reader,
  module: Module,
  type_: ValueType,
  check: Check,
) -> Read(Code) {
  let skipped = skip_constant(reader, [])
  let left = case skipped {
    Ok(#(_, rest)) -> bit_array.byte_size(rest.bytes)
    Error(_problem) -> 0
  }
  let size = bit_array.byte_size(reader.bytes) - left
  use #(bytes, _) <- result.try(take(reader, size))
  let code = Code(bytes:, offset: position(reader))
  // what stands first is what's reported, and the check goes through it again
  use Nil <- result.try(check(module, code, type_))
  use #(_, rest) <- result.map(skipped)
  #(code, rest)
}

/// the functions that a constant expression makes references to
pub fn functions_in(code: Code) -> List(Int) {
  skip_constant(Reader(bytes: code.bytes, end: 0), [])
  |> result.map(fn(read) { read.0 })
  |> result.unwrap([])
}

// with the functions that it names
fn skip_constant(reader: Reader, functions: List(Int)) -> Read(List(Int)) {
  use <- bool.lazy_guard(reader.bytes == <<>>, fn() {
    fail(reader, "constant expression is missing 'end'")
  })
  use #(code, rest) <- result.try(byte(reader))
  let number = fn(read: Read(a)) {
    use #(_, rest) <- result.try(read)
    skip_constant(rest, functions)
  }
  let not_allowed = fn(code) {
    fail(
      reader,
      "opcode " <> ops.name(code) <> " is not allowed in constant expressions",
    )
  }
  case code {
    0x0b -> Ok(#(functions, rest))
    0x41 -> number(signed(rest, 32, "i32.const"))
    0x42 -> number(signed(rest, 64, "i64.const"))
    0x23 -> number(u32(rest, "global index"))
    0xd2 -> {
      use #(function, rest) <- result.try(u32(rest, "function index"))
      skip_constant(rest, [function, ..functions])
    }
    0xd0 -> number(signed(rest, 33, "heap type"))
    0x43 -> number(take(rest, 4))
    0x44 -> number(take(rest, 8))
    0x6a | 0x6b | 0x6c | 0x7c | 0x7d | 0x7e -> skip_constant(rest, functions)
    0xfb -> {
      use #(code, rest) <- result.try(u32(rest, "prefixed opcode index"))
      case code {
        0 | 1 | 6 | 7 -> number(u32(rest, "type index"))
        8 -> {
          use #(_, rest) <- result.try(u32(rest, "array index"))
          number(u32(rest, "length for array.new_fixed"))
        }
        26 | 27 | 28 -> skip_constant(rest, functions)
        _ -> not_allowed(0xfb00 + code)
      }
    }
    _ -> not_allowed(code)
  }
}

/// what can be in one
pub fn is_constant(code: Int) -> Bool {
  list.contains(
    [
      0x0b,
      0x23,
      0x41,
      0x42,
      0x43,
      0x44,
      0x6a,
      0x6b,
      0x6c,
      0x7c,
      0x7d,
      0x7e,
      0xd0,
      0xd2,
      0xfb,
      0xfd,
    ],
    code,
  )
}

const most_code = 7_654_321

// V8 has two spaces there
const number_of_elements = " number of elements"

fn element_segment(
  reader: Reader,
  module: Module,
  check: Check,
) -> Read(Elements) {
  use #(flags, rest) <- result.try(u32(reader, "flag"))
  use Nil <- result.try(
    wrong(reader, flags > 7, fn() {
      "illegal flag value " <> int.to_string(flags)
    }),
  )
  let has = fn(bit) { int.bitwise_and(flags, bit) != 0 }
  use #(placement, rest) <- result.try(case has(1), has(2) {
    True, False -> Ok(#(Passive, rest))
    True, True -> Ok(#(Declared, rest))
    False, has_index -> {
      use #(table, rest) <- result.try(case has_index {
        True -> u32(rest, "table index")
        False -> Ok(#(0, rest))
      })
      use Nil <- result.try(
        wrong(reader, table >= tuple_array.size(module.tables), fn() {
          case has_index {
            True -> "out of bounds table index "
            False -> "out of bounds implicit table index "
          }
          <> int.to_string(table)
        }),
      )
      let limits = tuple_array.get_unchecked(table, module.tables).limits
      let type_ = module.address_type(limits)
      use #(offset, rest) <- result.map(constant(rest, module, type_, check))
      #(Active(index: table, offset:), rest)
    }
  })
  let has_kind = has(1) || has(2)
  use #(type_, rest) <- result.try(case has_kind, has(4) {
    False, True -> Ok(#(module.func_ref, rest))
    False, False -> Ok(#(Ref(nullable: False, heap: AnyFunc), rest))
    True, True ->
      reference_type(rest, names_of(module.types), fn(_type) {
        "expected a reference type"
      })
    True, False -> {
      use #(kind, after) <- result.try(byte(rest))
      case kind {
        0 -> Ok(#(Ref(nullable: False, heap: AnyFunc), after))
        _ ->
          fail(
            reader,
            "illegal element kind 0x"
              <> string.lowercase(int.to_base16(kind))
              <> ". Must be 0x0",
          )
      }
    }
  })
  use Nil <- result.try(case placement {
    Active(index:, ..) -> {
      let table = tuple_array.get_unchecked(index, module.tables).element
      wrong(reader, !module.is_subtype(type_, of: table), fn() {
        "Element segment of type "
        <> module.type_name(module.types, Some(type_))
        <> " is not a subtype of referenced table "
        <> int.to_string(index)
        <> " (of type "
        <> module.type_name(module.types, Some(table))
        <> ")"
      })
    }
    Passive | Declared -> Ok(Nil)
  })
  use #(items, rest) <- result.map(case has(4) {
    True ->
      as_(
        vector(rest, number_of_elements, most_elements, constant(
          _,
          module,
          type_,
          check,
        )),
        Expressions,
      )
    False ->
      as_(
        vector(rest, number_of_elements, most_elements, fn(reader) {
          use #(#(index, _), rest) <- result.map(index(
            reader,
            module.functions,
            "function",
          ))
          #(index, rest)
        }),
        Functions,
      )
  })
  #(Elements(type_:, items:, placement:), rest)
}

fn data_segment(reader: Reader, module: Module, check: Check) -> Read(Data) {
  use #(flags, rest) <- result.try(u32(reader, "flag"))
  use #(placement, rest) <- result.try(case flags {
    0 | 2 -> {
      use #(memory, rest) <- result.try(case flags {
        2 -> u32(rest, "memory index")
        _ -> Ok(#(0, rest))
      })
      use Nil <- result.try(
        wrong(reader, memory >= tuple_array.size(module.memories), fn() {
          "invalid memory index "
          <> int.to_string(memory)
          <> " for data section (having "
          <> counted(module.memories, "memory", "memories")
          <> ")"
        }),
      )
      let limits = tuple_array.get_unchecked(memory, module.memories)
      let type_ = module.address_type(limits)
      use #(offset, rest) <- result.map(constant(rest, module, type_, check))
      #(Active(index: memory, offset:), rest)
    }
    1 -> Ok(#(Passive, rest))
    _ -> fail(reader, "illegal flag value " <> int.to_string(flags))
  })
  use #(size, rest) <- result.try(u32(rest, "source size"))
  use #(bytes, rest) <- result.map(take(rest, size))
  #(Data(bytes:, placement:), rest)
}

const most_locals = 50_000

fn function_body(reader: Reader) -> Read(Code) {
  let start = reader
  use #(size, reader) <- result.try(u32(reader, "body size"))
  use Nil <- result.try(
    wrong(start, size > most_code, fn() {
      "size "
      <> int.to_string(size)
      <> " > maximum function size "
      <> int.to_string(most_code)
    }),
  )
  use #(bytes, rest) <- result.map(take(reader, size))
  #(Code(bytes:, offset: position(reader)), rest)
}

/// what a function's code starts with
pub fn locals(
  reader: Reader,
  types: TupleArray(TypeDef),
) -> Read(List(ValueType)) {
  use #(count, rest) <- result.try(u32(reader, "local decls count"))
  use Nil <- result.try(
    wrong(reader, count > bit_array.byte_size(rest.bytes), fn() {
      "local decls count bigger than remaining function size"
    }),
  )
  local_groups(rest, names_of(types), count, most_locals, [])
}

fn local_groups(
  reader: Reader,
  names: Names,
  count: Int,
  room: Int,
  groups: List(List(ValueType)),
) -> Read(List(ValueType)) {
  use <- bool.lazy_guard(count == 0, fn() {
    Ok(#(list.flatten(list.reverse(groups)), reader))
  })
  use #(size, rest) <- result.try(u32(reader, "local count"))
  use Nil <- result.try(
    wrong(reader, size > room, fn() { "local count too large" }),
  )
  use #(type_, rest) <- result.try(value_type(rest, names))
  let groups = [list.repeat(type_, size), ..groups]
  local_groups(rest, names, count - 1, room - size, groups)
}

type Section {
  Section(
    module: Module,
    seen: Int,
    func_types: List(Signature),
    check: Check,
    known: Known,
  )
}

// where each section has its place, by its number
fn order(id: Int) -> Int {
  case id {
    // tags go between the memories and the globals, and the count of the data
    // before the code
    13 -> 55
    12 -> 95
    _ -> id * 10
  }
}

fn section_name(id: Int) -> String {
  case id {
    1 -> "Type"
    2 -> "Import"
    3 -> "Function"
    4 -> "Table"
    5 -> "Memory"
    6 -> "Global"
    7 -> "Export"
    8 -> "Start"
    9 -> "Element"
    10 -> "Code"
    11 -> "Data"
    12 -> "DataCount"
    13 -> "Tag"
    _ -> "Unknown"
  }
}

/// says whether a constant expression is right
pub type Check =
  fn(Module, Code, ValueType) -> Result(Nil, Problem)

/// what starts a module starts with its constant expressions checked, and the
/// functions are left
pub fn decode(
  bytes: BitArray,
  known: Known,
  check: Check,
) -> Result(#(Module, Known), Problem) {
  let reader = Reader(bytes:, end: bit_array.byte_size(bytes))
  use reader <- result.try(word(
    reader,
    <<0, "asm":utf8>>,
    "magic word 00 61 73 6d",
  ))
  use reader <- result.try(word(reader, <<1, 0, 0, 0>>, "version 01 00 00 00"))
  let none = tuple_array.from_list([])
  let module =
    Module(
      types: none,
      imports: [],
      exports: [],
      functions: tuple_array.from_list([]),
      tables: tuple_array.from_list([]),
      memories: tuple_array.from_list([]),
      globals: tuple_array.from_list([]),
      tags: tuple_array.from_list([]),
      bodies: tuple_array.from_list([]),
      table_inits: [],
      global_inits: [],
      start: None,
      elements: tuple_array.from_list([]),
      data: tuple_array.from_list([]),
      data_count: None,
      customs: [],
    )
  use done <- result.try(sections(
    reader,
    Section(module:, seen: 0, func_types: [], check:, known:),
  ))
  let module = done.module
  let missing = list.length(done.func_types) - tuple_array.size(module.bodies)
  let end = Reader(bytes: <<>>, end: reader.end)
  use Nil <- result.try(
    wrong(end, missing != 0, fn() {
      "function count is "
      <> int.to_string(list.length(done.func_types))
      <> ", but code section is absent"
    }),
  )
  use Nil <- result.map(case tuple_array.size(module.data) {
    0 -> data_count(end, module, 0)
    _ -> Ok(Nil)
  })
  #(Module(..module, customs: list.reverse(module.customs)), done.known)
}

// how much data there is can be said before
fn data_count(
  reader: Reader,
  module: Module,
  has: Int,
) -> Result(Nil, Problem) {
  let wanted = option.unwrap(module.data_count, has)
  use <- wrong(reader, wanted != has)
  "data segments count "
  <> int.to_string(has)
  <> " mismatch ("
  <> int.to_string(wanted)
  <> " expected)"
}

/// what the module's own section of names calls a function
pub fn function_name(module: Module, index: Int) -> Option(String) {
  list.key_find(module.customs, "name")
  |> option.from_result
  |> option.then(fn(bytes) { names(Reader(bytes:, end: 0)) })
  |> option.then(fn(names) { list.key_find(names, index) |> option.from_result })
}

fn names(reader: Reader) -> Option(List(#(Int, String))) {
  use #(#(kind, bytes), rest) <- option.then(
    option.from_result({
      use #(kind, rest) <- result.try(byte(reader))
      use #(size, rest) <- result.try(u32(rest, "size"))
      use #(bytes, rest) <- result.map(take(rest, size))
      #(#(kind, bytes), rest)
    }),
  )
  case kind {
    1 ->
      vector(Reader(bytes:, end: 0), "names", most_items, fn(reader) {
        use #(index, rest) <- result.try(u32(reader, "index"))
        use #(name, rest) <- result.map(name(rest, "name"))
        #(#(index, name), rest)
      })
      |> result.map(fn(read) { read.0 })
      |> option.from_result
    _ -> names(rest)
  }
}

fn word(
  reader: Reader,
  wanted: BitArray,
  what: String,
) -> Result(Reader, Problem) {
  case reader.bytes {
    <<found:bytes-size(4), bytes:bytes>> if found == wanted ->
      Ok(Reader(..reader, bytes:))
    <<found:bytes-size(4), _:bytes>> ->
      fail(
        reader,
        "expected "
          <> what
          <> ", found "
          <> string.lowercase(spaced(bit_array.base16_encode(found))),
      )
    _ -> fail(reader, "expected 4 bytes, fell off end")
  }
}

fn spaced(digits: String) -> String {
  digits
  |> string.to_graphemes
  |> list.sized_chunk(2)
  |> list.map(string.concat)
  |> string.join(" ")
}

fn sections(reader: Reader, state: Section) -> Result(Section, Problem) {
  use <- bool.guard(reader.bytes == <<>>, Ok(state))
  use #(id, rest) <- result.try(byte(reader))
  use #(size, rest) <- result.try(u32(rest, "section length"))
  use Nil <- result.try(
    wrong(reader, size > bit_array.byte_size(rest.bytes), fn() {
      "section (code "
      <> int.to_string(id)
      <> ", \""
      <> section_name(id)
      <> "\") extends past end of the module (length "
      <> int.to_string(size)
      <> ", remaining bytes "
      <> int.to_string(bit_array.byte_size(rest.bytes))
      <> ")"
    }),
  )
  use #(bytes, rest) <- result.try(take(rest, size))
  let inner = Reader(bytes:, end: position(rest))
  use <- bool.lazy_guard(id == 0, fn() {
    use #(name, inner) <- result.try(name(inner, "section name"))
    let customs = [#(name, inner.bytes), ..state.module.customs]
    sections(rest, Section(..state, module: Module(..state.module, customs:)))
  })
  use Nil <- result.try(
    wrong(inner, id > 13, fn() { "unknown section code #" <> hex(id) }),
  )
  use Nil <- result.try(
    wrong(inner, order(id) <= state.seen, fn() {
      "unexpected section <" <> section_name(id) <> ">"
    }),
  )
  use #(state, left) <- result.try(section(id, inner, state))
  use Nil <- result.try(
    wrong(left, left.bytes != <<>>, fn() {
      "section was shorter than expected size ("
      <> int.to_string(size)
      <> " bytes expected, "
      <> int.to_string(size - bit_array.byte_size(left.bytes))
      <> " decoded)"
    }),
  )
  sections(rest, Section(..state, seen: order(id)))
}

fn section(id: Int, reader: Reader, state: Section) -> Read(Section) {
  let module = state.module
  let types = module.types
  case id {
    1 -> {
      use #(#(types, known), rest) <- result.map(type_section(
        reader,
        state.known,
      ))
      #(Section(..state, module: Module(..module, types:), known:), rest)
    }
    2 -> {
      let read =
        vector(reader, "imports count", most_items, import_entry(_, types))
      use imports <- with(state, read)
      Module(
        ..module,
        imports:,
        functions: imported(imports, fn(type_) {
          case type_ {
            FuncExtern(type_:) -> Ok(type_)
            _ -> Error(Nil)
          }
        }),
        tables: imported(imports, fn(type_) {
          case type_ {
            TableExtern(type_:) -> Ok(type_)
            _ -> Error(Nil)
          }
        }),
        memories: imported(imports, fn(type_) {
          case type_ {
            MemoryExtern(limits:) -> Ok(limits)
            _ -> Error(Nil)
          }
        }),
        globals: imported(imports, fn(type_) {
          case type_ {
            GlobalExtern(type_:) -> Ok(type_)
            _ -> Error(Nil)
          }
        }),
        tags: imported(imports, fn(type_) {
          case type_ {
            TagExtern(type_:) -> Ok(type_)
            _ -> Error(Nil)
          }
        }),
      )
    }
    3 -> {
      use #(func_types, rest) <- result.map(
        vector(reader, "functions count", most_items, fn(reader) {
          as_(signature(reader, types), fn(found) { found.1 })
        }),
      )
      let functions = and_then(module.functions, func_types)
      let module = Module(..module, functions:)
      #(Section(..state, module:, func_types:), rest)
    }
    4 -> {
      use tables <- with(
        state,
        vector(reader, "table count", 100_000, table_entry(
          _,
          module,
          state.check,
        )),
      )
      Module(
        ..module,
        tables: and_then(module.tables, list.map(tables, fn(table) { table.0 })),
        table_inits: list.map(tables, fn(table) { table.1 }),
      )
    }
    5 -> {
      use memories <- with(
        state,
        vector(reader, "memory count", 100_000, memory_type),
      )
      Module(..module, memories: and_then(module.memories, memories))
    }
    6 -> {
      use #(count, rest) <- result.try(count(
        reader,
        "globals count",
        most_items,
      ))
      use #(globals, rest) <- result.map(
        global_entries(rest, module, state.check, count, []),
      )
      let #(types, global_inits) = list.unzip(globals)
      let globals = and_then(module.globals, types)
      let module = Module(..module, globals:, global_inits:)
      #(Section(..state, module:), rest)
    }
    7 -> {
      use #(exports, rest) <- result.try(
        vector(reader, "exports count", most_items, export_entry(_, module)),
      )
      use Nil <- result.map(distinct(exports, dict.new()))
      let exports = list.map(exports, fn(export) { export.0 })
      #(Section(..state, module: Module(..module, exports:)), rest)
    }
    8 -> {
      use #(#(start, type_), rest) <- result.try(index(
        reader,
        module.functions,
        "function",
      ))
      use Nil <- result.map(
        wrong(reader, type_.type_ != FuncType(params: [], results: []), fn() {
          "invalid start function: non-zero parameter or return count"
        }),
      )
      #(Section(..state, module: Module(..module, start: Some(start))), rest)
    }
    9 -> {
      use elements <- with(
        state,
        vector(reader, "segment count", most_elements, element_segment(
          _,
          module,
          state.check,
        )),
      )
      Module(..module, elements: tuple_array.from_list(elements))
    }
    10 -> {
      use #(count, rest) <- result.try(u32(reader, "functions count"))
      let wanted = list.length(state.func_types)
      use Nil <- result.try(
        wrong(reader, count != wanted, fn() {
          "function body count "
          <> int.to_string(count)
          <> " mismatch ("
          <> int.to_string(wanted)
          <> " expected)"
        }),
      )
      use #(bodies, rest) <- result.map(times(rest, count, function_body, []))
      let bodies = tuple_array.from_list(bodies)
      #(Section(..state, module: Module(..module, bodies:)), rest)
    }
    11 -> {
      use #(count, rest) <- result.try(count(
        reader,
        "data segments count",
        100_000,
      ))
      use Nil <- result.try(data_count(rest, module, count))
      use data <- with(
        state,
        vector(reader, "data segments count", 100_000, data_segment(
          _,
          module,
          state.check,
        )),
      )
      Module(..module, data: tuple_array.from_list(data))
    }
    12 -> {
      use count <- with(state, count(reader, "data segments count", 100_000))
      Module(..module, data_count: Some(count))
    }
    _ -> {
      use tags <- with(
        state,
        vector(reader, "tag count", most_items, tag_type(_, types)),
      )
      Module(..module, tags: and_then(module.tags, tags))
    }
  }
}

fn with(
  state: Section,
  read: Read(a),
  change: fn(a) -> Module,
) -> Read(Section) {
  use #(items, rest) <- result.map(read)
  #(Section(..state, module: change(items)), rest)
}

fn imported(
  imports: List(Import),
  pick: fn(Extern) -> Result(a, Nil),
) -> TupleArray(a) {
  list.filter_map(imports, fn(one) { pick(one.type_) })
  |> tuple_array.from_list
}

fn and_then(items: TupleArray(a), more: List(a)) -> TupleArray(a) {
  tuple_array.from_list(list.append(tuple_array.to_list(items), more))
}

fn table_entry(
  reader: Reader,
  module: Module,
  check: Check,
) -> Read(#(TableType, Option(Code))) {
  let types = module.types
  let names = names_of(types)
  let message = fn(_type) { "Only reference types can be used as table types" }
  case reader.bytes {
    <<>> -> fail(reader, "table-with-initializer byte")
    <<0x40, bytes:bytes>> -> {
      let rest = Reader(..reader, bytes:)
      use #(reserved, after) <- result.try(byte(rest))
      use Nil <- result.try(
        wrong(rest, reserved != 0, fn() { "Reserved byte must be 0x00" }),
      )
      use #(type_, rest) <- result.try(table_type(after, names, message))
      use #(init, rest) <- result.map(constant(
        rest,
        module,
        type_.element,
        check,
      ))
      #(#(type_, Some(init)), rest)
    }
    _ -> {
      use #(type_, rest) <- result.try(table_type(reader, names, message))
      use Nil <- result.map(
        wrong(reader, !module.has_default(type_.element), fn() {
          "Table of non-defaultable table "
          <> module.type_name(types, Some(type_.element))
          <> " needs initial value"
        }),
      )
      #(#(type_, None), rest)
    }
  }
}

fn distinct(
  exports: List(#(Export, Reader)),
  seen: Dict(String, Export),
) -> Result(Nil, Problem) {
  case exports {
    [] -> Ok(Nil)
    [#(export, start), ..rest] ->
      case dict.get(seen, export.name) {
        Ok(first) -> {
          // after the length of its name
          let size = case string.byte_size(export.name) < 128 {
            True -> 1
            False -> 2
          }
          let message =
            "Duplicate export name '"
            <> export.name
            <> "' for "
            <> exported_item(first)
            <> " and "
            <> exported_item(export)
          Error(Problem(message:, offset: position(start) + size))
        }
        Error(Nil) -> distinct(rest, dict.insert(seen, export.name, export))
      }
  }
}

fn exported_item(export: Export) -> String {
  case export.kind {
    FuncKind -> "function "
    TableKind -> "table "
    MemoryKind -> "memory "
    GlobalKind -> "global "
    TagKind -> "tag "
  }
  <> int.to_string(export.index)
}
