//// PEM, which wraps DER in text

import gleam/bit_array
import gleam/list
import gleam/result
import gleam/string

pub type Block {
  /// `label` is what it says after BEGIN. `text` is the block as it was, for a
  /// key that needs a password
  Block(label: String, der: BitArray, encrypted: Bool, text: String)
}

/// every block there is, leaving out what isn't one
pub fn blocks(text: String) -> List(Block) {
  string.replace(text, "\r", "") |> blocks_loop([])
}

fn blocks_loop(text: String, done: List(Block)) -> List(Block) {
  let found = {
    use #(_, after) <- result.try(string.split_once(text, "-----BEGIN "))
    use #(label, after) <- result.try(string.split_once(after, "-----"))
    use #(body, rest) <- result.map(string.split_once(
      after,
      "-----END " <> label <> "-----",
    ))
    #(block(label, body), rest)
  }
  case found {
    Ok(#(Ok(block), rest)) -> blocks_loop(rest, [block, ..done])
    Ok(#(Error(Nil), rest)) -> blocks_loop(rest, done)
    Error(Nil) -> list.reverse(done)
  }
}

fn block(label: String, body: String) -> Result(Block, Nil) {
  let #(headers, data) = case string.split_once(body, "\n\n") {
    Ok(#(headers, data)) ->
      case string.contains(headers, ":") {
        True -> #(headers, data)
        False -> #("", body)
      }
    Error(Nil) -> #("", body)
  }
  use der <- result.map(
    data
    |> string.replace("\n", "")
    |> string.replace(" ", "")
    |> bit_array.base64_decode,
  )
  Block(
    label:,
    der:,
    encrypted: string.contains(headers, "ENCRYPTED")
      || label == "ENCRYPTED PRIVATE KEY",
    text: "-----BEGIN "
      <> label
      <> "-----"
      <> body
      <> "-----END "
      <> label
      <> "-----\n",
  )
}

/// what one of a block's headers says
pub fn header(block: Block, name: String) -> Result(String, Nil) {
  string.split(block.text, "\n")
  |> list.find_map(fn(line) {
    case string.split_once(line, ":") {
      Ok(#(key, value)) if key == name -> Ok(string.trim(value))
      _ -> Error(Nil)
    }
  })
}

/// what it says after BEGIN for each way to write this down
pub fn is_certificate(block: Block) -> Bool {
  block.label == "CERTIFICATE"
  || block.label == "X509 CERTIFICATE"
  || block.label == "TRUSTED CERTIFICATE"
}

pub fn write(label: String, der: BitArray) -> String {
  write_with(label, "", der)
}

/// the same with headers, which end in an empty line
pub fn write_with(label: String, headers: String, der: BitArray) -> String {
  "-----BEGIN "
  <> label
  <> "-----\n"
  <> headers
  <> lines(bit_array.base64_encode(der, True), "")
  <> "-----END "
  <> label
  <> "-----\n"
}

fn lines(text: String, done: String) -> String {
  case text {
    "" -> done
    _ ->
      lines(
        string.drop_start(text, 64),
        done <> string.slice(text, 0, 64) <> "\n",
      )
  }
}
