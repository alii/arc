//// The questions that the compiler asks small dicts all the time, without the
//// call into the VM that `gleam/dict` makes for each. A program reads the same
//// with either.

import gleam/dict.{type Dict}

@external(erlang, "arc_quick_dict_ffi", "get")
pub fn get(from: Dict(key, value), get: key) -> Result(value, Nil)

@external(erlang, "arc_quick_dict_ffi", "has_key")
pub fn has_key(dict: Dict(key, value), key: key) -> Bool
