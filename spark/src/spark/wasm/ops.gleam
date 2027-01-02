//// the instructions of WebAssembly that work on numbers, and what goes in and out
//// of them

import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/wasm/module.{type ValueType, F32, F64, I32, I64}

/// named as in the standard. `spark_wasm_numbers_ffi` and `spark_wasm_code_ffi`
/// say what they do
pub type Op {
  I32Eqz
  I32Eq
  I32Ne
  I32LtS
  I32LtU
  I32GtS
  I32GtU
  I32LeS
  I32LeU
  I32GeS
  I32GeU
  I64Eqz
  I64Eq
  I64Ne
  I64LtS
  I64LtU
  I64GtS
  I64GtU
  I64LeS
  I64LeU
  I64GeS
  I64GeU
  FEq
  FNe
  FLt
  FGt
  FLe
  FGe
  I32Clz
  I32Ctz
  I32Popcnt
  I32Add
  I32Sub
  I32Mul
  I32DivS
  I32DivU
  I32RemS
  I32RemU
  I32And
  I32Or
  I32Xor
  I32Shl
  I32ShrS
  I32ShrU
  I32Rotl
  I32Rotr
  I64Clz
  I64Ctz
  I64Popcnt
  I64Add
  I64Sub
  I64Mul
  I64DivS
  I64DivU
  I64RemS
  I64RemU
  I64And
  I64Or
  I64Xor
  I64Shl
  I64ShrS
  I64ShrU
  I64Rotl
  I64Rotr
  F32Abs
  F32Neg
  FCeil
  FFloor
  FTrunc
  FNearest
  F32Sqrt
  F32Add
  F32Sub
  F32Mul
  F32Div
  FMin
  FMax
  F32Copysign
  F64Abs
  F64Neg
  F64Sqrt
  F64Add
  F64Sub
  F64Mul
  F64Div
  F64Copysign
  I32WrapI64
  I32TruncS
  I32TruncU
  I64ExtendI32S
  I64ExtendI32U
  I64TruncS
  I64TruncU
  F32ConvertI32S
  F32ConvertI32U
  F32ConvertI64S
  F32ConvertI64U
  F32DemoteF64
  F64ConvertI32S
  F64ConvertI32U
  F64ConvertI64S
  F64ConvertI64U
  F64PromoteF32
  I32ReinterpretF32
  I64ReinterpretF64
  F32ReinterpretI32
  F64ReinterpretI64
  I32Extend8S
  I32Extend16S
  I64Extend8S
  I64Extend16S
  I64Extend32S
  I32TruncSatS
  I32TruncSatU
  I64TruncSatS
  I64TruncSatU
  RefIsNull
  RefAsNonNull
  /// a small integer that is a reference, as js numbers are
  RefI31
  I31GetS
  I31GetU
  /// what js has, of which only some numbers are others to code than to js
  AnyConvertExtern
  /// the address in a memory of 64 bits, which has no sign
  Address64
  Load32
  Load64
  LoadF32
  LoadF64
  Load8S
  Load8U
  Load16S
  Load16U
  Load32S
  Store8
  Store16
  Store32
  Store64
  StoreF32
  StoreF64
}

pub type Shape {
  Unary(op: Op, from: ValueType, to: ValueType)
  Binary(op: Op, from: ValueType, to: ValueType)
}

/// whether something can be wrong with what an instruction gets
pub fn can_fail(op: Op) -> Bool {
  case op {
    I32DivS | I32DivU | I32RemS | I32RemU -> True
    I64DivS | I64DivU | I64RemS | I64RemU -> True
    I32TruncS | I32TruncU | I64TruncS | I64TruncU -> True
    RefAsNonNull | I31GetS | I31GetU -> True
    _ -> False
  }
}

/// the loads and stores, with the size of what they touch as a power of two
pub fn memory(code: Int) -> Option(#(Op, ValueType, Int)) {
  case code {
    0x28 -> Some(#(Load32, I32, 2))
    0x29 -> Some(#(Load64, I64, 3))
    0x2a -> Some(#(LoadF32, F32, 2))
    0x2b -> Some(#(LoadF64, F64, 3))
    0x2c -> Some(#(Load8S, I32, 0))
    0x2d -> Some(#(Load8U, I32, 0))
    0x2e -> Some(#(Load16S, I32, 1))
    0x2f -> Some(#(Load16U, I32, 1))
    0x30 -> Some(#(Load8S, I64, 0))
    0x31 -> Some(#(Load8U, I64, 0))
    0x32 -> Some(#(Load16S, I64, 1))
    0x33 -> Some(#(Load16U, I64, 1))
    0x34 -> Some(#(Load32S, I64, 2))
    0x35 -> Some(#(Load32, I64, 2))
    0x36 -> Some(#(Store32, I32, 2))
    0x37 -> Some(#(Store64, I64, 3))
    0x38 -> Some(#(StoreF32, F32, 2))
    0x39 -> Some(#(StoreF64, F64, 3))
    0x3a -> Some(#(Store8, I32, 0))
    0x3b -> Some(#(Store16, I32, 1))
    0x3c -> Some(#(Store8, I64, 0))
    0x3d -> Some(#(Store16, I64, 1))
    0x3e -> Some(#(Store32, I64, 2))
    _ -> None
  }
}

pub fn numeric(code: Int) -> Option(Shape) {
  case code {
    0x45 -> Some(Unary(I32Eqz, I32, I32))
    0x46 -> Some(Binary(I32Eq, I32, I32))
    0x47 -> Some(Binary(I32Ne, I32, I32))
    0x48 -> Some(Binary(I32LtS, I32, I32))
    0x49 -> Some(Binary(I32LtU, I32, I32))
    0x4a -> Some(Binary(I32GtS, I32, I32))
    0x4b -> Some(Binary(I32GtU, I32, I32))
    0x4c -> Some(Binary(I32LeS, I32, I32))
    0x4d -> Some(Binary(I32LeU, I32, I32))
    0x4e -> Some(Binary(I32GeS, I32, I32))
    0x4f -> Some(Binary(I32GeU, I32, I32))
    0x50 -> Some(Unary(I64Eqz, I64, I32))
    0x51 -> Some(Binary(I64Eq, I64, I32))
    0x52 -> Some(Binary(I64Ne, I64, I32))
    0x53 -> Some(Binary(I64LtS, I64, I32))
    0x54 -> Some(Binary(I64LtU, I64, I32))
    0x55 -> Some(Binary(I64GtS, I64, I32))
    0x56 -> Some(Binary(I64GtU, I64, I32))
    0x57 -> Some(Binary(I64LeS, I64, I32))
    0x58 -> Some(Binary(I64LeU, I64, I32))
    0x59 -> Some(Binary(I64GeS, I64, I32))
    0x5a -> Some(Binary(I64GeU, I64, I32))
    0x5b -> Some(Binary(FEq, F32, I32))
    0x5c -> Some(Binary(FNe, F32, I32))
    0x5d -> Some(Binary(FLt, F32, I32))
    0x5e -> Some(Binary(FGt, F32, I32))
    0x5f -> Some(Binary(FLe, F32, I32))
    0x60 -> Some(Binary(FGe, F32, I32))
    0x61 -> Some(Binary(FEq, F64, I32))
    0x62 -> Some(Binary(FNe, F64, I32))
    0x63 -> Some(Binary(FLt, F64, I32))
    0x64 -> Some(Binary(FGt, F64, I32))
    0x65 -> Some(Binary(FLe, F64, I32))
    0x66 -> Some(Binary(FGe, F64, I32))
    0x67 -> Some(Unary(I32Clz, I32, I32))
    0x68 -> Some(Unary(I32Ctz, I32, I32))
    0x69 -> Some(Unary(I32Popcnt, I32, I32))
    0x6a -> Some(Binary(I32Add, I32, I32))
    0x6b -> Some(Binary(I32Sub, I32, I32))
    0x6c -> Some(Binary(I32Mul, I32, I32))
    0x6d -> Some(Binary(I32DivS, I32, I32))
    0x6e -> Some(Binary(I32DivU, I32, I32))
    0x6f -> Some(Binary(I32RemS, I32, I32))
    0x70 -> Some(Binary(I32RemU, I32, I32))
    0x71 -> Some(Binary(I32And, I32, I32))
    0x72 -> Some(Binary(I32Or, I32, I32))
    0x73 -> Some(Binary(I32Xor, I32, I32))
    0x74 -> Some(Binary(I32Shl, I32, I32))
    0x75 -> Some(Binary(I32ShrS, I32, I32))
    0x76 -> Some(Binary(I32ShrU, I32, I32))
    0x77 -> Some(Binary(I32Rotl, I32, I32))
    0x78 -> Some(Binary(I32Rotr, I32, I32))
    0x79 -> Some(Unary(I64Clz, I64, I64))
    0x7a -> Some(Unary(I64Ctz, I64, I64))
    0x7b -> Some(Unary(I64Popcnt, I64, I64))
    0x7c -> Some(Binary(I64Add, I64, I64))
    0x7d -> Some(Binary(I64Sub, I64, I64))
    0x7e -> Some(Binary(I64Mul, I64, I64))
    0x7f -> Some(Binary(I64DivS, I64, I64))
    0x80 -> Some(Binary(I64DivU, I64, I64))
    0x81 -> Some(Binary(I64RemS, I64, I64))
    0x82 -> Some(Binary(I64RemU, I64, I64))
    0x83 -> Some(Binary(I64And, I64, I64))
    0x84 -> Some(Binary(I64Or, I64, I64))
    0x85 -> Some(Binary(I64Xor, I64, I64))
    0x86 -> Some(Binary(I64Shl, I64, I64))
    0x87 -> Some(Binary(I64ShrS, I64, I64))
    0x88 -> Some(Binary(I64ShrU, I64, I64))
    0x89 -> Some(Binary(I64Rotl, I64, I64))
    0x8a -> Some(Binary(I64Rotr, I64, I64))
    0x8b -> Some(Unary(F32Abs, F32, F32))
    0x8c -> Some(Unary(F32Neg, F32, F32))
    0x8d -> Some(Unary(FCeil, F32, F32))
    0x8e -> Some(Unary(FFloor, F32, F32))
    0x8f -> Some(Unary(FTrunc, F32, F32))
    0x90 -> Some(Unary(FNearest, F32, F32))
    0x91 -> Some(Unary(F32Sqrt, F32, F32))
    0x92 -> Some(Binary(F32Add, F32, F32))
    0x93 -> Some(Binary(F32Sub, F32, F32))
    0x94 -> Some(Binary(F32Mul, F32, F32))
    0x95 -> Some(Binary(F32Div, F32, F32))
    0x96 -> Some(Binary(FMin, F32, F32))
    0x97 -> Some(Binary(FMax, F32, F32))
    0x98 -> Some(Binary(F32Copysign, F32, F32))
    0x99 -> Some(Unary(F64Abs, F64, F64))
    0x9a -> Some(Unary(F64Neg, F64, F64))
    0x9b -> Some(Unary(FCeil, F64, F64))
    0x9c -> Some(Unary(FFloor, F64, F64))
    0x9d -> Some(Unary(FTrunc, F64, F64))
    0x9e -> Some(Unary(FNearest, F64, F64))
    0x9f -> Some(Unary(F64Sqrt, F64, F64))
    0xa0 -> Some(Binary(F64Add, F64, F64))
    0xa1 -> Some(Binary(F64Sub, F64, F64))
    0xa2 -> Some(Binary(F64Mul, F64, F64))
    0xa3 -> Some(Binary(F64Div, F64, F64))
    0xa4 -> Some(Binary(FMin, F64, F64))
    0xa5 -> Some(Binary(FMax, F64, F64))
    0xa6 -> Some(Binary(F64Copysign, F64, F64))
    0xa7 -> Some(Unary(I32WrapI64, I64, I32))
    0xa8 -> Some(Unary(I32TruncS, F32, I32))
    0xa9 -> Some(Unary(I32TruncU, F32, I32))
    0xaa -> Some(Unary(I32TruncS, F64, I32))
    0xab -> Some(Unary(I32TruncU, F64, I32))
    0xac -> Some(Unary(I64ExtendI32S, I32, I64))
    0xad -> Some(Unary(I64ExtendI32U, I32, I64))
    0xae -> Some(Unary(I64TruncS, F32, I64))
    0xaf -> Some(Unary(I64TruncU, F32, I64))
    0xb0 -> Some(Unary(I64TruncS, F64, I64))
    0xb1 -> Some(Unary(I64TruncU, F64, I64))
    0xb2 -> Some(Unary(F32ConvertI32S, I32, F32))
    0xb3 -> Some(Unary(F32ConvertI32U, I32, F32))
    0xb4 -> Some(Unary(F32ConvertI64S, I64, F32))
    0xb5 -> Some(Unary(F32ConvertI64U, I64, F32))
    0xb6 -> Some(Unary(F32DemoteF64, F64, F32))
    0xb7 -> Some(Unary(F64ConvertI32S, I32, F64))
    0xb8 -> Some(Unary(F64ConvertI32U, I32, F64))
    0xb9 -> Some(Unary(F64ConvertI64S, I64, F64))
    0xba -> Some(Unary(F64ConvertI64U, I64, F64))
    0xbb -> Some(Unary(F64PromoteF32, F32, F64))
    0xbc -> Some(Unary(I32ReinterpretF32, F32, I32))
    0xbd -> Some(Unary(I64ReinterpretF64, F64, I64))
    0xbe -> Some(Unary(F32ReinterpretI32, I32, F32))
    0xbf -> Some(Unary(F64ReinterpretI64, I64, F64))
    0xc0 -> Some(Unary(I32Extend8S, I32, I32))
    0xc1 -> Some(Unary(I32Extend16S, I32, I32))
    0xc2 -> Some(Unary(I64Extend8S, I64, I64))
    0xc3 -> Some(Unary(I64Extend16S, I64, I64))
    0xc4 -> Some(Unary(I64Extend32S, I64, I64))
    _ -> None
  }
}

/// those with a second number after 0xfc
pub fn saturating(code: Int) -> Option(Shape) {
  case code {
    0 -> Some(Unary(I32TruncSatS, F32, I32))
    1 -> Some(Unary(I32TruncSatU, F32, I32))
    2 -> Some(Unary(I32TruncSatS, F64, I32))
    3 -> Some(Unary(I32TruncSatU, F64, I32))
    4 -> Some(Unary(I64TruncSatS, F32, I64))
    5 -> Some(Unary(I64TruncSatU, F32, I64))
    6 -> Some(Unary(I64TruncSatS, F64, I64))
    7 -> Some(Unary(I64TruncSatU, F64, I64))
    _ -> None
  }
}

// the names of the instructions that are a byte
const names =
  "unreachable nop block loop if else try catch throw rethrow throw_ref end "
  <> "br br_if br_table return call call_indirect return_call "
  <> "return_call_indirect call_ref return_call_ref nop_for_testing unknown "
  <> "delegate catch_all drop select select unknown unknown try_table "
  <> "local.get local.set local.tee global.get global.set table.get table.set "
  <> "unknown i32.load i64.load f32.load f64.load i32.load8_s i32.load8_u "
  <> "i32.load16_s i32.load16_u i64.load8_s i64.load8_u i64.load16_s "
  <> "i64.load16_u i64.load32_s i64.load32_u i32.store i64.store f32.store "
  <> "f64.store i32.store8 i32.store16 i64.store8 i64.store16 i64.store32 "
  <> "memory.size memory.grow i32.const i64.const f32.const f64.const i32.eqz "
  <> "i32.eq i32.ne i32.lt_s i32.lt_u i32.gt_s i32.gt_u i32.le_s i32.le_u "
  <> "i32.ge_s i32.ge_u i64.eqz i64.eq i64.ne i64.lt_s i64.lt_u i64.gt_s "
  <> "i64.gt_u i64.le_s i64.le_u i64.ge_s i64.ge_u f32.eq f32.ne f32.lt f32.gt "
  <> "f32.le f32.ge f64.eq f64.ne f64.lt f64.gt f64.le f64.ge i32.clz i32.ctz "
  <> "i32.popcnt i32.add i32.sub i32.mul i32.div_s i32.div_u i32.rem_s "
  <> "i32.rem_u i32.and i32.or i32.xor i32.shl i32.shr_s i32.shr_u i32.rotl "
  <> "i32.rotr i64.clz i64.ctz i64.popcnt i64.add i64.sub i64.mul i64.div_s "
  <> "i64.div_u i64.rem_s i64.rem_u i64.and i64.or i64.xor i64.shl i64.shr_s "
  <> "i64.shr_u i64.rotl i64.rotr f32.abs f32.neg f32.ceil f32.floor f32.trunc "
  <> "f32.nearest f32.sqrt f32.add f32.sub f32.mul f32.div f32.min f32.max "
  <> "f32.copysign f64.abs f64.neg f64.ceil f64.floor f64.trunc f64.nearest "
  <> "f64.sqrt f64.add f64.sub f64.mul f64.div f64.min f64.max f64.copysign "
  <> "i32.wrap_i64 i32.trunc_f32_s i32.trunc_f32_u i32.trunc_f64_s "
  <> "i32.trunc_f64_u i64.extend_i32_s i64.extend_i32_u i64.trunc_f32_s "
  <> "i64.trunc_f32_u i64.trunc_f64_s i64.trunc_f64_u f32.convert_i32_s "
  <> "f32.convert_i32_u f32.convert_i64_s f32.convert_i64_u f32.demote_f64 "
  <> "f64.convert_i32_s f64.convert_i32_u f64.convert_i64_s f64.convert_i64_u "
  <> "f64.promote_f32 i32.reinterpret_f32 i64.reinterpret_f64 "
  <> "f32.reinterpret_i32 f64.reinterpret_i64 i32.extend8_s i32.extend16_s "
  <> "i64.extend8_s i64.extend16_s i64.extend32_s unknown unknown unknown "
  <> "unknown unknown unknown unknown unknown unknown unknown unknown ref.null "
  <> "ref.is_null ref.func ref.eq ref.as_non_null br_on_null br_on_non_null"

// and of those after 0xfc
const more_names =
  "i32.trunc_sat_f32_s i32.trunc_sat_f32_u i32.trunc_sat_f64_s "
  <> "i32.trunc_sat_f64_u i64.trunc_sat_f32_s i64.trunc_sat_f32_u "
  <> "i64.trunc_sat_f64_s i64.trunc_sat_f64_u memory.init data.drop "
  <> "memory.copy memory.fill table.init elem.drop table.copy table.grow "
  <> "table.size table.fill"

// and of those after 0xfb
const gc_names =
  "struct.new struct.new_default struct.get struct.get_s struct.get_u "
  <> "struct.set array.new array.new_default array.new_fixed array.new_data "
  <> "array.new_elem array.get array.get_s array.get_u array.set array.len "
  <> "array.fill array.copy array.init_data array.init_elem ref.test ref.test "
  <> "ref.cast ref.cast br_on_cast br_on_cast_fail any.convert_extern "
  <> "extern.convert_any ref.i31 i31.get_s i31.get_u"

/// for messages. What has two bytes is 0xfb00 and up
pub fn name(code: Int) -> String {
  let #(names, at) = case code {
    _ if code >= 0xfc00 -> #(more_names, code - 0xfc00)
    _ if code >= 0xfb00 -> #(gc_names, code - 0xfb00)
    _ -> #(names, code)
  }
  string.split(names, " ")
  |> list.drop(at)
  |> list.first
  |> result.unwrap("unknown")
}
