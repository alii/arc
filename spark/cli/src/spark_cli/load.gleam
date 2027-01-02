//// how busy the machine is, and which programs go first on it

import spark/facts.{type Facts}
import spark/io.{type Answer, type Failure}

@external(erlang, "spark_cli_load_ffi", "now")
pub fn now() -> Facts

@external(erlang, "spark_cli_load_ffi", "priority")
pub fn priority(pid: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_load_ffi", "set_priority")
pub fn set_priority(pid: Int, priority: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_load_ffi", "memory_limits")
pub fn memory_limits() -> Result(Answer, Failure)
