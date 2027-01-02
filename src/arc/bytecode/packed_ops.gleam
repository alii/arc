import arc/bytecode/opcode.{type Op}

/// the ops of a function in a fifth of the memory that a tuple of them takes
pub type PackedOps

@external(erlang, "arc_bytecode_ops_ffi", "pack")
pub fn from_list(ops: List(Op)) -> PackedOps

@external(erlang, "arc_bytecode_ops_ffi", "to_list")
pub fn to_list(ops: PackedOps) -> List(Op)

/// 1-based, like a pc. Crashes for a pc the function doesn't have
@external(erlang, "arc_bytecode_ops_ffi", "at")
pub fn at(pc: Int, ops: PackedOps) -> Op

/// whether all there is of the function is the op that compiles it
@external(erlang, "arc_bytecode_ops_ffi", "compiles_itself")
pub fn compiles_itself(ops: PackedOps) -> Bool
