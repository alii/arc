//// Scope code looks a name up in many small maps, and comparing two texts is
//// slow next to comparing two numbers. So it files names under ids, which for
//// a short name is a number.

/// stands for one name and no other
pub type NameId

@external(erlang, "arc_compiler_name_ffi", "of_text")
pub fn of(name: String) -> NameId

@external(erlang, "arc_compiler_name_ffi", "to_text")
pub fn text(id: NameId) -> String

/// in the one order that lists of names are kept in
@external(erlang, "arc_compiler_name_ffi", "sorted")
pub fn sorted(ids: List(NameId)) -> List(NameId)

/// each once, and sorted
@external(erlang, "arc_compiler_name_ffi", "distinct")
pub fn distinct(ids: List(NameId)) -> List(NameId)

@external(erlang, "arc_compiler_name_ffi", "is_arguments")
pub fn is_arguments(id: NameId) -> Bool

/// every name that is read is asked this
@external(erlang, "arc_compiler_name_ffi", "is_arguments")
pub fn text_is_arguments(name: String) -> Bool
