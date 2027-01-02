//// WebAssembly modules, as `spark/wasm/decode` reads them

import arc/internal/tuple_array.{type TupleArray}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

pub type ValueType {
  I32
  I64
  F32
  F64
  /// fields can have this type without any code that computes with it
  V128
  Ref(nullable: Bool, heap: HeapType)
}

pub type HeapType {
  AnyFunc
  AnyExtern
  AnyExn
  NoFunc
  NoExtern
  NoExn
  /// whatever can be in a struct or an array, which is every js value too
  Any
  /// what can be compared, and so nothing of js but small integers
  Eq
  I31
  AnyStruct
  AnyArray
  /// no value but null has this one
  NoAny
  /// a type that a module defines
  Of(Defined)
  /// a type of the recursive group that is being read, by its place in that. None is
  /// left once the group is done
  InGroup(Int)
}

/// Which type it is that a module defines. Those that look the same are the same,
/// also in different modules
pub type Defined {
  Defined(
    form: Form,
    id: Int,
    /// the ids of the types above it, from the top one down to its own
    line: TupleArray(Int),
  )
}

pub type Form {
  FuncForm
  StructForm
  ArrayForm
  /// an array that keeps several elements to a word
  PackedForm
}

pub type TypeDef {
  TypeDef(defined: Defined, content: Content, is_final: Bool)
}

pub type Content {
  FuncContent(FuncType)
  StructContent(fields: TupleArray(Field))
  ArrayContent(Field)
}

pub type Field {
  Field(storage: Storage, is_mutable: Bool)
}

pub type Storage {
  Whole(ValueType)
  /// only so many bits of an i32
  Packed8
  Packed16
}

pub type FuncType {
  FuncType(params: List(ValueType), results: List(ValueType))
}

/// what functions and tags have
pub type Signature {
  Signature(defined: Defined, type_: FuncType)
}

pub type Limits {
  Limits(min: Int, max: Option(Int), is_shared: Bool, is_64: Bool)
}

pub type TableType {
  TableType(element: ValueType, limits: Limits)
}

pub type GlobalType {
  GlobalType(value: ValueType, is_mutable: Bool)
}

pub type Extern {
  FuncExtern(type_: Signature)
  TableExtern(type_: TableType)
  MemoryExtern(limits: Limits)
  GlobalExtern(type_: GlobalType)
  TagExtern(type_: Signature)
}

pub type Import {
  /// the offset is where in the file it starts
  Import(module: String, name: String, type_: Extern, offset: Int)
}

pub type Kind {
  FuncKind
  TableKind
  MemoryKind
  GlobalKind
  TagKind
}

pub type Export {
  Export(name: String, kind: Kind, index: Int)
}

/// where a segment goes when the module starts
pub type Placement {
  Passive
  Declared
  Active(index: Int, offset: Code)
}

/// code that isn't read yet, and where in the file it is
pub type Code {
  Code(bytes: BitArray, offset: Int)
}

pub type Elements {
  Elements(type_: ValueType, items: Items, placement: Placement)
}

pub type Items {
  /// by their function's number
  Functions(List(Int))
  Expressions(List(Code))
}

pub type Data {
  Data(bytes: BitArray, placement: Placement)
}

pub type Module {
  Module(
    types: TupleArray(TypeDef),
    imports: List(Import),
    exports: List(Export),
    /// these start with the imported ones
    functions: TupleArray(Signature),
    tables: TupleArray(TableType),
    memories: TupleArray(Limits),
    globals: TupleArray(GlobalType),
    tags: TupleArray(Signature),
    /// and these leave them out
    bodies: TupleArray(Code),
    table_inits: List(Option(Code)),
    global_inits: List(Code),
    start: Option(Int),
    elements: TupleArray(Elements),
    data: TupleArray(Data),
    /// what the section for it says, which code that uses data needs
    data_count: Option(Int),
    customs: List(#(String, BitArray)),
  )
}

pub type Problem {
  Problem(message: String, offset: Int)
}

pub const func_ref = Ref(nullable: True, heap: AnyFunc)

pub const extern_ref = Ref(nullable: True, heap: AnyExtern)

pub const exn_ref = Ref(nullable: True, heap: AnyExn)

/// whether a value of the first type can go where the second is asked for
pub fn is_subtype(type_: ValueType, of other: ValueType) -> Bool {
  case type_, other {
    Ref(nullable: True, ..), Ref(nullable: False, ..) -> False
    Ref(heap:, ..), Ref(heap: wanted, ..) -> is_heap_subtype(heap, of: wanted)
    _, _ -> type_ == other
  }
}

pub fn is_heap_subtype(heap: HeapType, of wanted: HeapType) -> Bool {
  case heap, wanted {
    Of(defined), Of(other) -> descends(defined, from: other)
    Of(defined), _ ->
      wanted == all_of(defined.form)
      || { defined.form != FuncForm && { wanted == Eq || wanted == Any } }
    NoFunc, Of(Defined(form: FuncForm, ..)) -> True
    NoFunc, AnyFunc | NoExtern, AnyExtern | NoExn, AnyExn -> True
    NoAny, Of(Defined(form:, ..)) -> form != FuncForm
    NoAny, AnyStruct | NoAny, AnyArray | NoAny, I31 | NoAny, Eq -> True
    AnyStruct, Eq | AnyArray, Eq | I31, Eq -> True
    AnyStruct, Any | AnyArray, Any | I31, Any | Eq, Any | NoAny, Any -> True
    _, _ -> heap == wanted
  }
}

fn all_of(form: Form) -> HeapType {
  case form {
    FuncForm -> AnyFunc
    StructForm -> AnyStruct
    ArrayForm | PackedForm -> AnyArray
  }
}

/// whether that is the same type or one below the other
pub fn descends(defined: Defined, from other: Defined) -> Bool {
  tuple_array.get(tuple_array.size(other.line) - 1, defined.line)
  == Some(other.id)
}

/// the type that all those are of which a reference can be cast to or from this one
pub fn top(heap: HeapType) -> HeapType {
  case heap {
    AnyFunc | NoFunc | Of(Defined(form: FuncForm, ..)) -> AnyFunc
    AnyExtern | NoExtern -> AnyExtern
    AnyExn | NoExn -> AnyExn
    Any | Eq | I31 | AnyStruct | AnyArray | NoAny | Of(_) | InGroup(_) -> Any
  }
}

/// the same with its heap types changed
pub fn map_heap(content: Content, change: fn(HeapType) -> HeapType) -> Content {
  let value = fn(type_) {
    case type_ {
      Ref(nullable:, heap:) -> Ref(nullable:, heap: change(heap))
      I32 | I64 | F32 | F64 | V128 -> type_
    }
  }
  let field = fn(field) {
    case field {
      Field(storage: Whole(type_), is_mutable:) ->
        Field(storage: Whole(value(type_)), is_mutable:)
      Field(..) -> field
    }
  }
  case content {
    FuncContent(FuncType(params:, results:)) ->
      FuncContent(FuncType(
        params: list.map(params, value),
        results: list.map(results, value),
      ))
    StructContent(fields:) ->
      tuple_array.to_list(fields)
      |> list.map(field)
      |> tuple_array.from_list
      |> StructContent
    ArrayContent(element) -> ArrayContent(field(element))
  }
}

/// what code has on its stack for what's in a field
pub fn unpacked(storage: Storage) -> ValueType {
  case storage {
    Whole(type_) -> type_
    Packed8 | Packed16 -> I32
  }
}

pub fn has_default(type_: ValueType) -> Bool {
  case type_ {
    Ref(nullable:, ..) -> nullable
    I32 | I64 | F32 | F64 | V128 -> True
  }
}

pub fn address_type(limits: Limits) -> ValueType {
  case limits.is_64 {
    True -> I64
    False -> I32
  }
}

/// as V8 writes it. Nothing is for what code that can't be reached leaves
pub fn type_name(
  types: TupleArray(TypeDef),
  type_: Option(ValueType),
) -> String {
  case type_ {
    None -> "<bot>"
    Some(I32) -> "i32"
    Some(I64) -> "i64"
    Some(F32) -> "f32"
    Some(F64) -> "f64"
    Some(V128) -> "v128"
    Some(Ref(nullable: True, heap:)) ->
      case heap {
        AnyFunc -> "funcref"
        AnyExtern -> "externref"
        AnyExn -> "exnref"
        NoFunc -> "nullfuncref"
        NoExtern -> "nullexternref"
        NoExn -> "nullexnref"
        Any -> "anyref"
        Eq -> "eqref"
        I31 -> "i31ref"
        AnyStruct -> "structref"
        AnyArray -> "arrayref"
        NoAny -> "nullref"
        Of(_) | InGroup(_) -> "(ref null " <> heap_name(types, heap) <> ")"
      }
    Some(Ref(nullable: False, heap:)) ->
      "(ref " <> heap_name(types, heap) <> ")"
  }
}

pub fn heap_name(types: TupleArray(TypeDef), heap: HeapType) -> String {
  case heap {
    AnyFunc -> "func"
    AnyExtern -> "extern"
    AnyExn -> "exn"
    NoFunc -> "nofunc"
    NoExtern -> "noextern"
    NoExn -> "noexn"
    Any -> "any"
    Eq -> "eq"
    I31 -> "i31"
    AnyStruct -> "struct"
    AnyArray -> "array"
    NoAny -> "none"
    Of(defined) -> int.to_string(number_of(types, defined, 0))
    InGroup(at) -> int.to_string(tuple_array.size(types) + at)
  }
}

// the first of the module's types that is this one
fn number_of(types: TupleArray(TypeDef), defined: Defined, from: Int) -> Int {
  case tuple_array.get(from, types) {
    Some(type_) if type_.defined.id != defined.id ->
      number_of(types, defined, from + 1)
    _ -> from
  }
}
