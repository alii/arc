//// all the elements of a typed array at once, as the bytes they are

import arc/rt/types.{type JsElements, type JsVal, type TypedArrayKind}
import gleam/option.{type Option}

@external(erlang, "arc_rt_typed_elements_ffi", "values")
pub fn values(kind: TypedArrayKind, bytes: BitArray) -> List(JsVal)

/// none when a value needs more than a conversion that nobody can observe
@external(erlang, "arc_rt_typed_elements_ffi", "encode")
pub fn encode(kind: TypedArrayKind, values: List(JsVal)) -> Option(BitArray)

/// the same for the first `length` elements of an array, none if one is missing
@external(erlang, "arc_rt_typed_elements_ffi", "encode_elements")
pub fn encode_elements(
  kind: TypedArrayKind,
  elements: JsElements,
  length: Int,
) -> Option(BitArray)

/// with one more value of that kind
@external(erlang, "arc_rt_typed_elements_ffi", "append")
pub fn append(kind: TypedArrayKind, bytes: BitArray, value: JsVal) -> BitArray

/// both kinds hold numbers, or both bigints
@external(erlang, "arc_rt_typed_elements_ffi", "converted")
pub fn converted(
  from: TypedArrayKind,
  to: TypedArrayKind,
  bytes: BitArray,
) -> BitArray

@external(erlang, "arc_rt_typed_elements_ffi", "reversed")
pub fn reversed(elem_size: Int, bytes: BitArray) -> BitArray

/// §23.2.4.7 without a comparator
@external(erlang, "arc_rt_number_sort_ffi", "sort")
pub fn sorted(kind: TypedArrayKind, bytes: BitArray) -> BitArray

pub type Join {
  Joined(JsVal)
  TooLong
}

/// with `missing` empty strings after the elements
@external(erlang, "arc_rt_typed_elements_ffi", "join")
pub fn join(
  kind: TypedArrayKind,
  bytes: BitArray,
  missing: Int,
  separator: JsVal,
  max_bytes: Int,
) -> Join
