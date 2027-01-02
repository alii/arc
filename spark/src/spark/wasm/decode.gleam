//// reads the sections of a WebAssembly module. What's in its functions is left
//// to `spark/wasm/lower`

import arc/internal/tuple_array.{type TupleArray}
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
import gleam/string
import spark/wasm/module.{
  type Body, type Code, type Data, type Elements, type Export, type Extern,
  type FuncType, type GlobalType, type HeapType, type Import, type Kind,
  type Limits, type Module, type Problem, type TableType, type ValueType, Active,
  AnyExn, AnyExtern, AnyFunc, Body, Code, Data, Declared, Elements, Export,
  Expressions, F32, F64, FuncExtern, FuncKind, FuncOf, FuncType, Functions,
  GlobalExtern, GlobalKind, GlobalType, I32, I64, Import, Limits, MemoryExtern,
  MemoryKind, Module, NoExn, NoExtern, NoFunc, Passive, Problem, Ref,
  TableExtern, TableKind, TableType, TagExtern, TagKind,
}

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
    _ -> fail(reader, "expected 1 byte")
  }
}

pub fn u32(reader: Reader) -> Read(Int) {
  case reader.bytes {
    <<0:1, value:7, bytes:bytes>> -> Ok(#(value, Reader(..reader, bytes:)))
    <<1:1, low:7, 0:1, high:7, bytes:bytes>> ->
      Ok(#(high * 128 + low, Reader(..reader, bytes:)))
    _ -> unsigned(reader, reader, 32, 0, 0)
  }
}

pub fn u64(reader: Reader) -> Read(Int) {
  unsigned(reader, reader, 64, 0, 0)
}

fn unsigned(
  reader: Reader,
  from: Reader,
  bits: Int,
  shift: Int,
  sum: Int,
) -> Read(Int) {
  case reader.bytes {
    <<more:1, value:7, bytes:bytes>> -> {
      let sum = sum + int.bitwise_shift_left(value, shift)
      let room = bits - shift
      let is_too_long =
        room < 7 && { more == 1 || value >= int.bitwise_shift_left(1, room) }
      use <- bool.lazy_guard(is_too_long, fn() {
        fail(reader, "extra bits in varint")
      })
      let rest = Reader(..reader, bytes:)
      case more {
        0 -> Ok(#(sum, rest))
        _ -> unsigned(rest, from, bits, shift + 7, sum)
      }
    }
    _ -> fail(from, "expected more bytes of a LEB128 number")
  }
}

pub fn signed(reader: Reader, bits: Int) -> Read(Int) {
  case reader.bytes {
    <<0:1, value:7-signed, bytes:bytes>> ->
      Ok(#(value, Reader(..reader, bytes:)))
    _ -> signed_from(reader, bits, 0, 0)
  }
}

fn signed_from(reader: Reader, bits: Int, shift: Int, sum: Int) -> Read(Int) {
  let room = bits - shift
  case reader.bytes {
    <<1:1, value:7, bytes:bytes>> if room > 7 ->
      signed_from(
        Reader(..reader, bytes:),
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
    <<1:1, _:bits>> -> fail(reader, "length overflow while decoding leb128")
    _ -> fail(reader, "expected more bytes of a LEB128 number")
  }
}

pub fn take(reader: Reader, size: Int) -> Read(BitArray) {
  case reader.bytes {
    <<part:bytes-size(size), bytes:bytes>> ->
      Ok(#(part, Reader(..reader, bytes:)))
    _ -> {
      let left = bit_array.byte_size(reader.bytes)
      fail(
        reader,
        "expected "
          <> int.to_string(size)
          <> " bytes, fell off end, with "
          <> int.to_string(left)
          <> " left",
      )
    }
  }
}

fn name(reader: Reader) -> Read(String) {
  use #(size, reader) <- result.try(u32(reader))
  use #(bytes, rest) <- result.try(take(reader, size))
  case bit_array.to_string(bytes) {
    Ok(name) -> Ok(#(name, rest))
    Error(Nil) -> fail(reader, "invalid UTF-8 string")
  }
}

fn vector(reader: Reader, item: fn(Reader) -> Read(a)) -> Read(List(a)) {
  use #(count, rest) <- result.try(u32(reader))
  use Nil <- result.try(
    wrong(reader, count > bit_array.byte_size(rest.bytes), fn() {
      "a count of " <> int.to_string(count) <> " is more than there are bytes"
    }),
  )
  times(rest, count, item, [])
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

pub fn value_type(
  reader: Reader,
  types: TupleArray(FuncType),
) -> Read(ValueType) {
  use #(code, rest) <- result.try(byte(reader))
  case code {
    0x7f -> Ok(#(I32, rest))
    0x7e -> Ok(#(I64, rest))
    0x7d -> Ok(#(F32, rest))
    0x7c -> Ok(#(F64, rest))
    0x7b -> fail(reader, "Wasm SIMD unsupported")
    0x64 | 0x63 -> {
      use #(heap, rest) <- result.map(heap_type(rest, types))
      #(Ref(nullable: code == 0x63, heap:), rest)
    }
    _ ->
      case heap_type(reader, types) {
        Ok(#(FuncOf(_), _)) | Error(_) ->
          fail(
            reader,
            "invalid value type 0x" <> string.lowercase(int.to_base16(code)),
          )
        Ok(#(heap, rest)) -> Ok(#(Ref(nullable: True, heap:), rest))
      }
  }
}

pub fn heap_type(
  reader: Reader,
  types: TupleArray(FuncType),
) -> Read(HeapType) {
  use #(code, rest) <- result.try(signed(reader, 33))
  case code {
    -16 -> Ok(#(AnyFunc, rest))
    -17 -> Ok(#(AnyExtern, rest))
    -23 -> Ok(#(AnyExn, rest))
    -13 -> Ok(#(NoFunc, rest))
    -14 -> Ok(#(NoExtern, rest))
    -12 -> Ok(#(NoExn, rest))
    _ ->
      case tuple_array.get(code, types) {
        Some(type_) if code >= 0 -> Ok(#(FuncOf(type_), rest))
        _ -> fail(reader, "Unknown heap type " <> int.to_string(code))
      }
  }
}

fn reference_type(
  reader: Reader,
  types: TupleArray(FuncType),
) -> Read(ValueType) {
  use #(type_, rest) <- result.try(value_type(reader, types))
  case type_ {
    Ref(..) -> Ok(#(type_, rest))
    I32 | I64 | F32 | F64 -> fail(reader, "expected a reference type")
  }
}

// each type can use the ones before it
fn type_section(reader: Reader) -> Read(TupleArray(FuncType)) {
  use #(count, reader) <- result.try(u32(reader))
  function_types(reader, count, tuple_array.from_list([]), [])
}

fn function_types(
  reader: Reader,
  count: Int,
  known: TupleArray(FuncType),
  types: List(FuncType),
) -> Read(TupleArray(FuncType)) {
  use <- bool.lazy_guard(count == 0, fn() {
    Ok(#(tuple_array.from_list(list.reverse(types)), reader))
  })
  use #(form, rest) <- result.try(byte(reader))
  case form {
    0x60 -> {
      let one = value_type(_, known)
      use #(params, rest) <- result.try(vector(rest, one))
      use #(results, rest) <- result.try(vector(rest, one))
      let types = [FuncType(params:, results:), ..types]
      let known = tuple_array.from_list(list.reverse(types))
      function_types(rest, count - 1, known, types)
    }
    0x4e | 0x4f | 0x50 | 0x5e | 0x5f ->
      fail(reader, "garbage-collected types aren't supported")
    _ ->
      fail(
        reader,
        "unknown type form: " <> int.to_string(form) <> ", expected 0x60",
      )
  }
}

fn index(
  reader: Reader,
  items: TupleArray(a),
  what: String,
) -> Result(#(#(Int, a), Reader), Problem) {
  use #(index, rest) <- result.try(u32(reader))
  case tuple_array.get(index, items) {
    Some(item) -> Ok(#(#(index, item), rest))
    None ->
      fail(
        reader,
        what
          <> " index "
          <> int.to_string(index)
          <> " out of bounds ("
          <> int.to_string(tuple_array.size(items))
          <> " entries)",
      )
  }
}

fn limits(reader: Reader, most: Int, is_memory: Bool) -> Read(Limits) {
  use #(flags, rest) <- result.try(byte(reader))
  let is_known = case is_memory {
    True -> flags < 8
    False -> flags == 0 || flags == 1 || flags == 4 || flags == 5
  }
  use Nil <- result.try(
    wrong(reader, !is_known, fn() {
      "invalid limits flags 0x" <> string.lowercase(int.to_base16(flags))
    }),
  )
  let is_shared = int.bitwise_and(flags, 2) != 0
  let is_64 = int.bitwise_and(flags, 4) != 0
  let number = case is_64 {
    True -> u64
    False -> u32
  }
  let most = case is_64 && is_memory {
    True -> 281_474_976_710_656
    False -> most
  }
  use #(min, after) <- result.try(number(rest))
  use Nil <- result.try(
    wrong(rest, min > most, fn() {
      "initial size ("
      <> int.to_string(min)
      <> ") is larger than implementation limit ("
      <> int.to_string(most)
      <> ")"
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
  use #(max, last) <- result.try(number(after))
  use Nil <- result.try(
    wrong(after, max < min, fn() {
      "maximum size ("
      <> int.to_string(max)
      <> ") is lower than the initial ("
      <> int.to_string(min)
      <> ")"
    }),
  )
  use Nil <- result.map(
    wrong(after, is_memory && max > most, fn() {
      "maximum memory size ("
      <> int.to_string(max)
      <> " pages) is larger than implementation limit ("
      <> int.to_string(most)
      <> " pages)"
    }),
  )
  #(Limits(min:, max: Some(max), is_shared:, is_64:), last)
}

const most_pages = 65_536

pub const most_elements = 10_000_000

fn memory_type(reader: Reader) -> Read(Limits) {
  limits(reader, most_pages, True)
}

fn table_type(reader: Reader, types: TupleArray(FuncType)) -> Read(TableType) {
  use #(element, reader) <- result.try(reference_type(reader, types))
  use #(limits, reader) <- result.map(limits(reader, most_elements, False))
  #(TableType(element:, limits:), reader)
}

fn global_type(
  reader: Reader,
  types: TupleArray(FuncType),
) -> Read(GlobalType) {
  use #(value, reader) <- result.try(value_type(reader, types))
  use #(flag, rest) <- result.try(byte(reader))
  case flag {
    0 | 1 -> Ok(#(GlobalType(value:, is_mutable: flag == 1), rest))
    _ ->
      fail(reader, "invalid mutability bit bitmap: 0x" <> int.to_base16(flag))
  }
}

fn tag_type(reader: Reader, types: TupleArray(FuncType)) -> Read(FuncType) {
  use #(attribute, rest) <- result.try(byte(reader))
  use Nil <- result.try(
    wrong(reader, attribute != 0, fn() {
      "exception attribute " <> int.to_string(attribute) <> " not supported"
    }),
  )
  use #(#(_, type_), rest) <- result.try(index(rest, types, "type"))
  use Nil <- result.map(
    wrong(reader, type_.results != [], fn() {
      "tag signature can't have results"
    }),
  )
  #(type_, rest)
}

fn import_entry(reader: Reader, types: TupleArray(FuncType)) -> Read(Import) {
  let offset = position(reader)
  use #(module, reader) <- result.try(name(reader))
  use #(name, reader) <- result.try(name(reader))
  use #(kind, rest) <- result.try(byte(reader))
  use #(type_, reader) <- result.map(case kind {
    0 -> {
      use #(#(_, type_), rest) <- result.map(index(rest, types, "type"))
      #(FuncExtern(type_:), rest)
    }
    1 -> as_(table_type(rest, types), TableExtern)
    2 -> as_(memory_type(rest), MemoryExtern)
    3 -> as_(global_type(rest, types), GlobalExtern)
    4 -> as_(tag_type(rest, types), TagExtern)
    _ -> fail(reader, "unknown import desc 0x0" <> int.to_base16(kind))
  })
  #(Import(module:, name:, type_:, offset:), reader)
}

fn as_(read: Read(a), wrap: fn(a) -> b) -> Read(b) {
  use #(item, rest) <- result.map(read)
  #(wrap(item), rest)
}

fn export_entry(reader: Reader, module: Module) -> Read(Export) {
  use #(name, reader) <- result.try(name(reader))
  use #(kind, rest) <- result.try(byte(reader))
  use #(#(kind, index), rest) <- result.map(case kind {
    0 -> exported(rest, module.functions, "function", FuncKind)
    1 -> exported(rest, module.tables, "table", TableKind)
    2 -> exported(rest, module.memories, "memory", MemoryKind)
    3 -> exported(rest, module.globals, "global", GlobalKind)
    4 -> exported(rest, module.tags, "tag", TagKind)
    _ -> fail(reader, "invalid export kind 0x0" <> int.to_base16(kind))
  })
  #(Export(name:, kind:, index:), rest)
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

/// the code of a constant expression. Nothing in one holds a block, so it goes up
/// to the first `end` that isn't a part of a number
fn constant(reader: Reader) -> Read(Code) {
  use rest <- result.try(skip_constant(reader))
  let size = bit_array.byte_size(reader.bytes) - bit_array.byte_size(rest.bytes)
  use #(bytes, rest) <- result.map(take(reader, size))
  #(Code(bytes:, offset: position(reader)), rest)
}

fn skip_constant(reader: Reader) -> Result(Reader, Problem) {
  use #(code, rest) <- result.try(byte(reader))
  case code {
    0x0b -> Ok(rest)
    0x41 -> skip_number(signed(rest, 32))
    0x42 -> skip_number(signed(rest, 64))
    0x23 | 0xd2 -> skip_number(u32(rest))
    0xd0 -> skip_number(signed(rest, 33))
    0x43 -> skip_number(take(rest, 4))
    0x44 -> skip_number(take(rest, 8))
    0x6a | 0x6b | 0x6c | 0x7c | 0x7d | 0x7e -> skip_constant(rest)
    _ ->
      fail(
        reader,
        "opcode 0x"
          <> string.lowercase(int.to_base16(code))
          <> " is not allowed in constant expressions",
      )
  }
}

fn skip_number(read: Read(a)) -> Result(Reader, Problem) {
  use #(_, rest) <- result.try(read)
  skip_constant(rest)
}

fn element_segment(reader: Reader, module: Module) -> Read(Elements) {
  use #(flags, rest) <- result.try(u32(reader))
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
        True -> u32(rest)
        False -> Ok(#(0, rest))
      })
      use Nil <- result.try(
        wrong(reader, table >= tuple_array.size(module.tables), fn() {
          "out of bounds table index " <> int.to_string(table)
        }),
      )
      use #(offset, rest) <- result.map(constant(rest))
      #(Active(index: table, offset:), rest)
    }
  })
  let has_kind = has(1) || has(2)
  use #(type_, rest) <- result.try(case has_kind, has(4) {
    False, _ -> Ok(#(module.func_ref, rest))
    True, True -> reference_type(rest, module.types)
    True, False -> {
      use #(kind, after) <- result.try(byte(rest))
      case kind {
        0 -> Ok(#(Ref(nullable: False, heap: AnyFunc), after))
        _ -> fail(rest, "illegal element kind 0x" <> int.to_base16(kind))
      }
    }
  })
  use #(items, rest) <- result.map(case has(4) {
    True -> as_(vector(rest, constant), Expressions)
    False ->
      as_(
        vector(rest, fn(reader) {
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

fn data_segment(reader: Reader, module: Module) -> Read(Data) {
  use #(flags, rest) <- result.try(u32(reader))
  use #(placement, rest) <- result.try(case flags {
    0 | 2 -> {
      use #(memory, rest) <- result.try(case flags {
        2 -> u32(rest)
        _ -> Ok(#(0, rest))
      })
      use Nil <- result.try(
        wrong(reader, memory >= tuple_array.size(module.memories), fn() {
          "invalid memory index: " <> int.to_string(memory)
        }),
      )
      use #(offset, rest) <- result.map(constant(rest))
      #(Active(index: memory, offset:), rest)
    }
    1 -> Ok(#(Passive, rest))
    _ -> fail(reader, "illegal flag value " <> int.to_string(flags))
  })
  use #(size, rest) <- result.try(u32(rest))
  use #(bytes, rest) <- result.map(take(rest, size))
  #(Data(bytes:, placement:), rest)
}

const most_locals = 50_000

fn function_body(reader: Reader, types: TupleArray(FuncType)) -> Read(Body) {
  use #(size, reader) <- result.try(u32(reader))
  use #(bytes, rest) <- result.try(take(reader, size))
  let inner = Reader(bytes:, end: position(rest))
  use #(locals, code) <- result.map(
    vector(inner, fn(reader) {
      use #(count, rest) <- result.try(u32(reader))
      use Nil <- result.try(
        wrong(reader, count > most_locals, fn() { "local count too large" }),
      )
      use #(type_, rest) <- result.map(value_type(rest, types))
      #(list.repeat(type_, count), rest)
    }),
  )
  let code = Code(bytes: code.bytes, offset: position(code))
  #(Body(locals: list.flatten(locals), code:), rest)
}

type Section {
  Section(module: Module, seen: Int, func_types: List(FuncType))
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

pub fn decode(bytes: BitArray) -> Result(Module, Problem) {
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
    Section(module:, seen: 0, func_types: []),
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
  let has = tuple_array.size(module.data)
  use Nil <- result.map(
    wrong(end, option.unwrap(module.data_count, has) != has, fn() {
      "data segments count "
      <> int.to_string(has)
      <> " mismatch ("
      <> int.to_string(option.unwrap(module.data_count, 0))
      <> " expected)"
    }),
  )
  Module(..module, customs: list.reverse(module.customs))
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
  use #(size, rest) <- result.try(u32(rest))
  use Nil <- result.try(
    wrong(rest, size > bit_array.byte_size(rest.bytes), fn() {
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
    use #(name, inner) <- result.try(name(inner))
    let customs = [#(name, inner.bytes), ..state.module.customs]
    sections(rest, Section(..state, module: Module(..state.module, customs:)))
  })
  use Nil <- result.try(
    wrong(reader, id > 13, fn() {
      "unknown section code #0x" <> string.lowercase(int.to_base16(id))
    }),
  )
  use Nil <- result.try(
    wrong(reader, order(id) <= state.seen, fn() {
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
    1 ->
      with(state, type_section(reader), fn(types) { Module(..module, types:) })
    2 -> {
      let read = vector(reader, import_entry(_, types))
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
        vector(reader, fn(reader) {
          as_(index(reader, types, "type"), fn(found) { found.1 })
        }),
      )
      let functions = and_then(module.functions, func_types)
      let module = Module(..module, functions:)
      #(Section(..state, module:, func_types:), rest)
    }
    4 -> {
      use tables <- with(state, vector(reader, table_entry(_, types)))
      Module(
        ..module,
        tables: and_then(module.tables, list.map(tables, fn(table) { table.0 })),
        table_inits: list.map(tables, fn(table) { table.1 }),
      )
    }
    5 -> {
      use memories <- with(state, vector(reader, memory_type))
      Module(..module, memories: and_then(module.memories, memories))
    }
    6 -> {
      let read =
        vector(reader, fn(reader) {
          use #(type_, rest) <- result.try(global_type(reader, types))
          use #(init, rest) <- result.map(constant(rest))
          #(#(type_, init), rest)
        })
      use globals <- with(state, read)
      Module(
        ..module,
        globals: and_then(
          module.globals,
          list.map(globals, fn(global) { global.0 }),
        ),
        global_inits: list.map(globals, fn(global) { global.1 }),
      )
    }
    7 -> {
      use #(exports, rest) <- result.try(
        vector(reader, export_entry(_, module)),
      )
      use Nil <- result.map(distinct(reader, exports, set.new()))
      #(Section(..state, module: Module(..module, exports:)), rest)
    }
    8 -> {
      use #(#(start, type_), rest) <- result.try(index(
        reader,
        module.functions,
        "function",
      ))
      use Nil <- result.map(
        wrong(reader, type_ != FuncType(params: [], results: []), fn() {
          "invalid start function: non-zero parameter or return count"
        }),
      )
      #(Section(..state, module: Module(..module, start: Some(start))), rest)
    }
    9 -> {
      use elements <- with(state, vector(reader, element_segment(_, module)))
      Module(..module, elements: tuple_array.from_list(elements))
    }
    10 -> {
      use #(bodies, rest) <- result.try(vector(reader, function_body(_, types)))
      let wanted = list.length(state.func_types)
      use Nil <- result.map(
        wrong(reader, list.length(bodies) != wanted, fn() {
          "function body count "
          <> int.to_string(list.length(bodies))
          <> " mismatch ("
          <> int.to_string(wanted)
          <> " expected)"
        }),
      )
      let bodies = tuple_array.from_list(bodies)
      #(Section(..state, module: Module(..module, bodies:)), rest)
    }
    11 -> {
      use data <- with(state, vector(reader, data_segment(_, module)))
      Module(..module, data: tuple_array.from_list(data))
    }
    12 -> {
      use count <- with(state, u32(reader))
      Module(..module, data_count: Some(count))
    }
    _ -> {
      use tags <- with(state, vector(reader, tag_type(_, types)))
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
  types: TupleArray(FuncType),
) -> Read(#(TableType, Option(Code))) {
  case reader.bytes {
    <<0x40, 0, bytes:bytes>> -> {
      use #(type_, rest) <- result.try(table_type(
        Reader(..reader, bytes:),
        types,
      ))
      use #(init, rest) <- result.map(constant(rest))
      #(#(type_, Some(init)), rest)
    }
    _ -> {
      use #(type_, rest) <- result.try(table_type(reader, types))
      use Nil <- result.map(
        wrong(reader, !module.has_default(type_.element), fn() {
          "table of non-defaultable type needs initial value"
        }),
      )
      #(#(type_, None), rest)
    }
  }
}

fn distinct(
  reader: Reader,
  exports: List(Export),
  seen: Set(String),
) -> Result(Nil, Problem) {
  case exports {
    [] -> Ok(Nil)
    [export, ..rest] ->
      case set.contains(seen, export.name) {
        True -> fail(reader, "Duplicate export name '" <> export.name <> "'")
        False -> distinct(reader, rest, set.insert(seen, export.name))
      }
  }
}
