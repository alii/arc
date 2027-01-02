//// looking out for changes to files. Erlang has no way to be told of them, so
//// this looks again and again

import spark/io.{type Answer, type Failure}
import spark_cli/handles.{type Handles}

@external(erlang, "spark_cli_watch_ffi", "start")
pub fn start(handles: Handles, path: String) -> Result(Answer, Failure)

@external(erlang, "spark_cli_watch_ffi", "next")
pub fn next(handles: Handles, fd: Int) -> Result(Answer, Failure)
