import arc/bytecode/symbol.{type SymbolId}
import gleam/bit_array
import gleam/float
import gleam/int
import gleam/option.{type Option, None, Some}

// §6.1.7 max array index is 2^32 - 2
pub const max_array_index = 4_294_967_294

pub const max_array_length = 4_294_967_295

/// What an object files a property under: §6.1.7's property keys, and the
/// private names of classes. `id` is a number worked out from the rest, the
/// same for the same key everywhere. Build these with `named`, `private_name`,
/// `private` and `symbol`, never by hand. Two texts of eight bytes or more can
/// share an id, so equal ids alone do not mean equal keys.
///
/// The two low bits of an id say what it is: the first is set for a private
/// name, the second when no other key can have it. A symbol's id is below
/// every index's slot
pub type PropertyKey {
  Index(n: Int)
  Named(id: Int, name: String)
  Private(id: Int, text: String)
  /// how a shape lists a private name that stands for a method, so that
  /// whoever finds it there knows not to write to it. Everywhere else the
  /// name is a `Private` with the same id
  PrivateMethod(id: Int, text: String)
  Symbol(id: Int, symbol: SymbolId)
}

/// the number a property map files the key under. That's its id, or for an
/// index a small negative number, which no id ever is
pub fn id(key: PropertyKey) -> Int {
  case key {
    Named(id:, ..)
    | Private(id:, ..)
    | PrivateMethod(id:, ..)
    | Symbol(id:, ..) -> id
    Index(n) -> -1 - n
  }
}

pub fn named(name: String) -> PropertyKey {
  Named(hash(name) * 2, name)
}

/// a key only the engine can spell, for what it keeps on its own objects
pub fn private(text: String) -> PropertyKey {
  Private(hash(text) / 2 * 4 + 1, text)
}

/// one evaluation of a class's own `#name`; `uid` tells it from every other
pub fn private_name(name: String, uid: Int) -> PropertyKey {
  Private(uid * 4 + 3, name)
}

@external(erlang, "arc_bytecode_key_ffi", "symbol")
pub fn symbol(symbol: SymbolId) -> PropertyKey

@external(erlang, "arc_bytecode_key_ffi", "hash")
fn hash(text: String) -> Int

// §7.1.21 canonical numeric index string plus range check
pub fn canonical(s: String) -> PropertyKey {
  // digit guard: int.parse raises and catches on non-numeric keys
  case bit_array.from_string(s) {
    <<c, _:bytes>> if c >= 48 && c <= 57 ->
      case int.parse(s) {
        Ok(n) if n >= 0 && n <= max_array_index ->
          case int.to_string(n) == s {
            True -> Index(n)
            False -> named(s)
          }
        _ -> named(s)
      }
    _ -> named(s)
  }
}

pub fn index(n: Int) -> PropertyKey {
  case n >= 0 && n <= max_array_index {
    True -> Index(n)
    False -> named(int.to_string(n))
  }
}

pub fn array_index_of_float(f: Float) -> Option(Int) {
  // normalizes -0.0 to 0.0
  let n = f +. 0.0
  let i = float.truncate(n)
  case int.to_float(i) == n && i >= 0 && i <= max_array_index {
    True -> Some(i)
    False -> None
  }
}

/// how messages show the key. For an index or a name it's also the string the
/// key stands for
pub fn to_text(key: PropertyKey) -> String {
  case key {
    Index(n) -> int.to_string(n)
    Named(name:, ..) -> name
    Private(text:, ..) | PrivateMethod(text:, ..) -> text
    Symbol(symbol:, ..) -> symbol.descriptive_string(symbol)
  }
}

pub fn is_symbol(key: PropertyKey) -> Bool {
  case key {
    Symbol(..) -> True
    Index(_) | Named(..) | Private(..) | PrivateMethod(..) -> False
  }
}

pub fn is_private(key: PropertyKey) -> Bool {
  case key {
    Private(..) | PrivateMethod(..) -> True
    Index(_) | Named(..) | Symbol(..) -> False
  }
}
