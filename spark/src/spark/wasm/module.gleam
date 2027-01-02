//// WebAssembly modules, as `spark/wasm/decode` reads them

import arc/internal/tuple_array.{type TupleArray}
import gleam/option.{type Option, None, Some}

pub type ValueType {
  I32
  I64
  F32
  F64
  Ref(nullable: Bool, heap: HeapType)
}

pub type HeapType {
  AnyFunc
  AnyExtern
  AnyExn
  NoFunc
  NoExtern
  NoExn
  /// a function of one type. Types that look the same are the same, so this
  /// holds the type itself
  FuncOf(FuncType)
}

pub type FuncType {
  FuncType(params: List(ValueType), results: List(ValueType))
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
  FuncExtern(type_: FuncType)
  TableExtern(type_: TableType)
  MemoryExtern(limits: Limits)
  GlobalExtern(type_: GlobalType)
  TagExtern(type_: FuncType)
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
    types: TupleArray(FuncType),
    imports: List(Import),
    exports: List(Export),
    /// these start with the imported ones
    functions: TupleArray(FuncType),
    tables: TupleArray(TableType),
    memories: TupleArray(Limits),
    globals: TupleArray(GlobalType),
    tags: TupleArray(FuncType),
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
    Ref(heap:, ..), Ref(heap: wanted, ..) ->
      heap == wanted
      || case heap, wanted {
        NoFunc, AnyFunc | NoFunc, FuncOf(_) | FuncOf(_), AnyFunc -> True
        NoExtern, AnyExtern | NoExn, AnyExn -> True
        _, _ -> False
      }
    _, _ -> type_ == other
  }
}

pub fn has_default(type_: ValueType) -> Bool {
  case type_ {
    Ref(nullable:, ..) -> nullable
    I32 | I64 | F32 | F64 -> True
  }
}

pub fn address_type(limits: Limits) -> ValueType {
  case limits.is_64 {
    True -> I64
    False -> I32
  }
}

/// as V8 writes it. Nothing is for what code that can't be reached leaves
pub fn type_name(type_: Option(ValueType)) -> String {
  case type_ {
    None -> "<bot>"
    Some(I32) -> "i32"
    Some(I64) -> "i64"
    Some(F32) -> "f32"
    Some(F64) -> "f64"
    Some(Ref(nullable:, heap:)) ->
      case nullable, heap {
        True, AnyFunc -> "funcref"
        True, AnyExtern -> "externref"
        True, AnyExn -> "exnref"
        True, NoFunc -> "nullfuncref"
        True, NoExtern -> "nullexternref"
        True, NoExn -> "nullexnref"
        True, FuncOf(_) -> "(ref null func)"
        False, AnyFunc | False, FuncOf(_) -> "(ref func)"
        False, AnyExtern -> "(ref extern)"
        False, AnyExn -> "(ref exn)"
        False, NoFunc -> "(ref nofunc)"
        False, NoExtern -> "(ref noextern)"
        False, NoExn -> "(ref noexn)"
      }
  }
}
