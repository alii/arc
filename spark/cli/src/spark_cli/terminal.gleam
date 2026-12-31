//// the erlang vm's own standard streams, and the terminal behind them

import spark/io.{type Answer, type Failure}

/// what one of the first three file descriptors is open on, by the names that
/// spark's KindOf answers with
@external(erlang, "spark_cli_terminal_ffi", "kind")
pub fn kind(fd: Int) -> String

@external(erlang, "spark_cli_terminal_ffi", "size")
pub fn size(fd: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_terminal_ffi", "set_raw")
pub fn set_raw(fd: Int, raw: Bool) -> Result(Answer, Failure)

/// puts the terminal back as it was before `set_raw`
@external(erlang, "spark_cli_terminal_ffi", "restore")
pub fn restore() -> Nil
