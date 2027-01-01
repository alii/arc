import arc/bytecode/lexical.{
  type CodeKind, type LexicalRef, DerivedCtorCode, FieldInitCode, FunctionCode,
  MethodCode, ScriptCode,
}
import arc/compiler/scope.{
  type BindingKind, type CaptureSeed, type FnSource, AnyParams, ArrowInherits,
  CaptureBinding, CaptureSeed, ConstBinding, FnArrow, FnDeclaration,
  FnExpression, FnMethod, FnNameBinding, FnSource, GetterParams, LetBinding,
  ParamBinding, SetterParams, VarBinding,
}
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

/// what an uncompiled function needs, besides its unit's text, to compile
/// itself later. It says where the function starts and what the code around it
/// hands it. Each of its closures carries it packed (see pack)
pub type LazyFunction {
  LazyFunction(
    source: FnSource,
    // for each captured value, in env order, the local it has in the parent
    parent_slots: List(Int),
    // the name the code around it gave it
    name: Option(String),
    arity: Int,
    // §15.1.5 the length property value
    length: Int,
    // how the parent hands over each outer name it uses, in order (see pack_free)
    free: BitArray,
    // the lexical refs it captures, like an arrow's this (see pack_lexical)
    lexical: Int,
    // an arrow takes the kind of the code it is written in
    code_kind: CodeKind,
  )
}

/// packs the record each closure of a lazy function carries. What making a
/// closure reads goes first
pub fn pack(function: LazyFunction) -> BitArray {
  let LazyFunction(
    source: FnSource(start:, end:, line:, form:, strict:, in_class:),
    parent_slots:,
    name:,
    arity:,
    length:,
    free:,
    lexical:,
    code_kind:,
  ) = function
  let flag = fn(on: Bool, bit: Int) {
    case on {
      True -> bit
      False -> 0
    }
  }
  let form_bits = case form {
    FnDeclaration -> 0
    FnExpression -> 2
    FnArrow(ArrowInherits(
      allow_new_target:,
      allow_super_property:,
      allow_super_call:,
      allow_in:,
      in_generator:,
      in_async:,
    )) ->
      4
      + flag(allow_new_target, 8)
      + flag(allow_super_property, 16)
      + flag(allow_super_call, 32)
      + flag(allow_in, 64)
      + flag(in_generator, 128)
      + flag(in_async, 256)
    FnMethod(params:, is_generator:, is_async:) ->
      1024
      + flag(is_generator, 2048)
      + flag(is_async, 4096)
      + case params {
        AnyParams -> 0
        GetterParams -> 8192
        SetterParams -> 16_384
      }
  }
  let numbers = [
    list.length(parent_slots),
    ..list.append(parent_slots, [
      end - start,
      line,
      flag(strict, 1) + flag(in_class, 512) + form_bits,
      code_kind_number(code_kind),
      lexical,
      arity,
      length,
      // none is 0
      option.map(name, string.byte_size)
        |> option.map(int.add(_, 1))
        |> option.unwrap(0),
    ])
  ]
  let record = list.fold(numbers, <<start:32>>, put)
  let name = option.unwrap(name, "")
  <<record:bits, name:utf8, free:bits>>
}

/// reads where a packed function's text starts, which tells it from the other
/// functions of its unit
pub fn start(record: BitArray) -> Result(Int, Nil) {
  case record {
    <<start:32, _:bits>> -> Ok(start)
    _ -> Error(Nil)
  }
}

/// also reads the parent's slots for what a closure captures
pub fn creation(record: BitArray) -> #(Int, List(Int)) {
  let assert <<start:32, packed:bits>> = record
    as "lazy: a function's record does not read back"
  #(start, counted_slots(packed, 0, 1))
}

// like take, which also gives what comes after
fn counted_slots(packed: BitArray, low: Int, unit: Int) -> List(Int) {
  case packed {
    <<byte, rest:bits>> if byte < 128 -> slots(rest, low + byte * unit, 0, 1)
    <<byte, rest:bits>> ->
      counted_slots(rest, low + { byte - 128 } * unit, unit * 128)
    _ -> panic as "lazy: a record ends before its slots"
  }
}

fn slots(packed: BitArray, count: Int, low: Int, unit: Int) -> List(Int) {
  case packed {
    // matching on packed first keeps it one match all the way
    <<_:bits>> if count == 0 -> []
    <<byte, rest:bits>> if byte < 128 -> [
      low + byte * unit,
      ..slots(rest, count - 1, 0, 1)
    ]
    <<byte, rest:bits>> ->
      slots(rest, count, low + { byte - 128 } * unit, unit * 128)
    _ -> panic as "lazy: a record ends before its slots"
  }
}

pub fn unpack(record: BitArray) -> Result(LazyFunction, Nil) {
  use #(start, rest) <- result.try(case record {
    <<start:32, rest:bits>> -> Ok(#(start, rest))
    _ -> Error(Nil)
  })
  use #(slot_counts, rest) <- result.try(take(rest, 1, 0, 1, []))
  let slot_count = int.sum(slot_counts)
  use #(parent_slots, rest) <- result.try(take(rest, slot_count, 0, 1, []))
  use #(numbers, rest) <- result.try(take(rest, 8, 0, 1, []))
  let assert [size, line, flags, code_kind, lexical, arity, length, name_size] =
    numbers
  use #(name, free) <- result.map(case name_size, rest {
    0, _ -> Ok(#(None, rest))
    _, _ -> {
      let size = name_size - 1
      case rest {
        <<bytes:bytes-size(size), free:bits>> ->
          bit_array.to_string(bytes)
          |> result.map(fn(name) { #(Some(name), free) })
        _ -> Error(Nil)
      }
    }
  })
  let on = fn(bit: Int) { int.bitwise_and(flags, bit) != 0 }
  let form = case on(1024), on(4), on(2) {
    True, _, _ ->
      FnMethod(
        params: case on(8192), on(16_384) {
          True, _ -> GetterParams
          False, True -> SetterParams
          False, False -> AnyParams
        },
        is_generator: on(2048),
        is_async: on(4096),
      )
    False, True, _ ->
      FnArrow(ArrowInherits(
        allow_new_target: on(8),
        allow_super_property: on(16),
        allow_super_call: on(32),
        allow_in: on(64),
        in_generator: on(128),
        in_async: on(256),
      ))
    False, False, True -> FnExpression
    False, False, False -> FnDeclaration
  }
  LazyFunction(
    source: FnSource(
      start:,
      end: start + size,
      line:,
      form:,
      strict: on(1),
      in_class: on(512),
    ),
    parent_slots:,
    name:,
    arity:,
    length:,
    free:,
    lexical:,
    code_kind: numbered_code_kind(code_kind),
  )
}

// writes a whole number seven bits to a byte, low bits first, with the top bit
// set on every byte but the last
fn put(packed: BitArray, number: Int) -> BitArray {
  case number < 128 {
    True -> <<packed:bits, number>>
    False -> put(<<packed:bits, { number % 128 + 128 }>>, number / 128)
  }
}

// reads `count` numbers that `put` wrote. `low` is what the bytes of the next one
// read so far add up to, and `unit` what its next byte counts in
fn take(
  packed: BitArray,
  count: Int,
  low: Int,
  unit: Int,
  taken: List(Int),
) -> Result(#(List(Int), BitArray), Nil) {
  case packed {
    <<rest:bits>> if count == 0 -> Ok(#(list.reverse(taken), rest))
    <<byte, rest:bits>> if byte < 128 ->
      take(rest, count - 1, 0, 1, [low + byte * unit, ..taken])
    <<byte, rest:bits>> ->
      take(rest, count, low + { byte - 128 } * unit, unit * 128, taken)
    _ -> Error(Nil)
  }
}

fn code_kind_number(kind: CodeKind) -> Int {
  case kind {
    ScriptCode -> 0
    FunctionCode -> 1
    MethodCode -> 2
    DerivedCtorCode -> 3
    FieldInitCode -> 4
  }
}

fn numbered_code_kind(number: Int) -> CodeKind {
  case number {
    0 -> ScriptCode
    1 -> FunctionCode
    2 -> MethodCode
    3 -> DerivedCtorCode
    _ -> FieldInitCode
  }
}

/// packs one byte per outer name. A global the parent doesn't supply is 255,
/// and anything else is its declared kind doubled, plus one when it is boxed
pub fn pack_free(names: List(Option(CaptureSeed))) -> BitArray {
  use packed, name <- list.fold(names, <<>>)
  case name {
    None -> <<packed:bits, 255>>
    Some(CaptureSeed(boxed:, declared_kind:)) -> {
      let boxed = case boxed {
        True -> 1
        False -> 0
      }
      <<packed:bits, { kind_number(declared_kind) * 2 + boxed }>>
    }
  }
}

pub fn unpack_free(packed: BitArray) -> List(Option(CaptureSeed)) {
  case packed {
    <<255, rest:bits>> -> [None, ..unpack_free(rest)]
    <<byte, rest:bits>> -> [
      Some(CaptureSeed(
        boxed: byte % 2 == 1,
        declared_kind: numbered_kind(byte / 2),
      )),
      ..unpack_free(rest)
    ]
    _ -> []
  }
}

fn kind_number(kind: BindingKind) -> Int {
  case kind {
    VarBinding -> 0
    LetBinding -> 1
    ConstBinding -> 2
    ParamBinding -> 3
    CaptureBinding -> 4
    FnNameBinding -> 5
  }
}

fn numbered_kind(number: Int) -> BindingKind {
  case number {
    0 -> VarBinding
    1 -> LetBinding
    2 -> ConstBinding
    3 -> ParamBinding
    4 -> CaptureBinding
    _ -> FnNameBinding
  }
}

/// packs which lexical refs are captured and which the parent holds in a box.
/// Bit n is set for the nth of lexical.all_lexical_refs, and bit n + 4 if boxed
pub fn pack_lexical(captured: fn(LexicalRef) -> Option(Bool)) -> Int {
  use packed, ref, n <- list.index_fold(lexical.all_lexical_refs, 0)
  case captured(ref) {
    None -> packed
    Some(False) -> int.bitwise_or(packed, int.bitwise_shift_left(1, n))
    Some(True) -> int.bitwise_or(packed, int.bitwise_shift_left(17, n))
  }
}

/// the captured refs in env order, each with whether it is boxed
pub fn unpack_lexical(packed: Int) -> List(#(LexicalRef, Bool)) {
  list.index_map(lexical.all_lexical_refs, fn(ref, n) {
    let bit = fn(at) {
      int.bitwise_and(int.bitwise_shift_right(packed, at), 1) == 1
    }
    #(ref, bit(n), bit(n + 4))
  })
  |> list.filter_map(fn(entry) {
    case entry.1 {
      True -> Ok(#(entry.0, entry.2))
      False -> Error(Nil)
    }
  })
}
