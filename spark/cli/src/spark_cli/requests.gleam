//// the http requests that a program's fetch has on the way

import spark/io.{type Answer, type Failure}

/// they end when the process that called `start` does
pub type Requests

@external(erlang, "spark_cli_requests_ffi", "start")
pub fn start() -> Requests

@external(erlang, "spark_cli_requests_ffi", "fetch")
pub fn fetch(
  requests: Requests,
  id: Int,
  method: String,
  url: String,
  headers: List(#(String, String)),
  body: BitArray,
) -> Result(Answer, Failure)

@external(erlang, "spark_cli_requests_ffi", "read_body")
pub fn read_body(requests: Requests, id: Int) -> Result(Answer, Failure)

@external(erlang, "spark_cli_requests_ffi", "drop_body")
pub fn drop_body(requests: Requests, id: Int) -> Result(Answer, Failure)
