// the characters whose case and normal form are known without otp's tables

import arc/rt/js_string
import arc/rt/types
import arc/rt/utf8
import gleam/int
import gleam/list
import gleam/result
import gleam/string

// around every place where what is known starts or ends
const edges = [
  0x7F, 0xB5, 0xC0, 0xDF, 0xFF, 0x300, 0x370, 0x387, 0x400, 0x410, 0x420, 0x430,
  0x440, 0x450, 0x460, 0x480, 0x1100, 0x1E00, 0x2000, 0x2040, 0x2080, 0x20C0,
  0x2126, 0x2180, 0x2329, 0x24B6, 0x2500, 0x2800, 0x2C00, 0x3000, 0x302A, 0x3040,
  0x3099, 0x3100, 0x9FFF, 0xA640, 0xAB70, 0xAC00, 0xD7A3, 0xE000, 0xF900, 0xFB00,
  0xFE0F, 0xFE20, 0xFF00, 0xFF21, 0xFF41, 0xFFBE, 0x10400, 0x1D15E, 0x1F000,
  0x1F600, 0x20000, 0x2F800,
]

fn near_edges() -> List(String) {
  use edge <- list.flat_map(edges)
  use offset <- list.filter_map(int.range(-40, 40, [], list.prepend))
  use codepoint <- result.map(string.utf_codepoint(edge + offset))
  string.from_utf_codepoints([codepoint])
}

@external(erlang, "string", "lowercase")
fn otp_lowercase(text: String) -> String

@external(erlang, "string", "uppercase")
fn otp_uppercase(text: String) -> String

@external(erlang, "unicode", "characters_to_nfc_binary")
fn otp_nfc(text: String) -> String

pub fn case_test() {
  use char <- list.each(near_edges())
  let text = "Long enough to go by the word " <> char <> "aZ"
  assert utf8.lowercase(text) == otp_lowercase(text)
  assert utf8.uppercase(text) == otp_uppercase(text)
}

pub fn normal_form_test() {
  use char <- list.each(near_edges())
  use before <- list.each(["e", "가", "か", "И", "words that are long é"])
  let text = before <> char
  assert js_string.text(js_string.normalize(types.mk_string(text), "NFC"))
    == otp_nfc(text)
}
