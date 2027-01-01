import arc/engine.{Returned}
import arc/rt/types.{type JsValKind, KBool, KStr}
import rt_helpers

fn eval_outcome(source: String) -> JsValKind {
  let eng: engine.Engine(Nil) = engine.new()
  let assert Ok(#(Returned(value:), _)) = engine.eval(eng, source)
  rt_helpers.classify(value)
}

pub fn decode_uri_component_decodes_reserved_and_multibyte_test() {
  assert eval_outcome("decodeURIComponent('%E4%B8%AD%26%2F')") == KStr("中&/")
}

pub fn decode_uri_preserves_reserved_escapes_test() {
  assert eval_outcome("decodeURI('a%26b%2fc%41')") == KStr("a%26b%2fcA")
}

pub fn decode_uri_truncated_escape_throws_uri_error_test() {
  assert eval_outcome(
      "(function () {
         try { decodeURIComponent('%'); } catch (e) {
           return e instanceof URIError && e.name === 'URIError';
         }
         return false;
       })()",
    )
    == KBool(True)
}

pub fn decode_uri_invalid_utf8_throws_uri_error_test() {
  assert eval_outcome(
      "['%C0%80', '%ED%A0%80', '%E4%B8', '%80', '%zz'].every(function (s) {
         try { decodeURI(s); } catch (e) { return e instanceof URIError; }
         return false;
       })",
    )
    == KBool(True)
}

pub fn encode_uri_component_encodes_reserved_test() {
  assert eval_outcome("encodeURIComponent('a b&c/d')") == KStr("a%20b%26c%2Fd")
}

pub fn encode_uri_preserves_reserved_test() {
  assert eval_outcome("encodeURI('a b&c/d')") == KStr("a%20b&c/d")
}

pub fn escape_unescape_roundtrip_test() {
  assert eval_outcome("unescape(escape('a b\\u00e9\\u4e2d'))") == KStr("a bé中")
}

pub fn escape_astral_emits_surrogate_pair_test() {
  assert eval_outcome("escape('\u{1F600}')") == KStr("%uD83D%uDE00")
}

pub fn unescape_astral_roundtrip_test() {
  assert eval_outcome("unescape(escape('\u{1F600}')) === '\u{1F600}'")
    == KBool(True)
}

pub fn unescape_rejects_signed_hex_test() {
  assert eval_outcome("unescape('%+41') + unescape('%u+0061')")
    == KStr("%+41%u+0061")
}

// what stays as it is between two escapes, and after the last
const pieces =
  "const pieces = [0, 1, 7, 8, 9, 10, 40].flatMap(n =>
  ['a'.repeat(n), 'é'.repeat(n && 1) + 'b'.repeat(n)]);
  const texts = pieces.flatMap(a => pieces.flatMap(b => [a + ' ' + b, a + '😀' + b + '&', a + '中/' + b]));"

pub fn long_runs_between_escapes_test() {
  assert eval_outcome(pieces <> "
      texts.filter(t => decodeURIComponent(encodeURIComponent(t)) !== t
        || decodeURI(encodeURI(t)) !== t || unescape(escape(t)) !== t
        || encodeURIComponent(t) !== [...t].map(encodeURIComponent).join('')
        || escape(t) !== [...t].map(escape).join('')).length + ' of ' + texts.length") == KStr(
      "0 of 588",
    )
}

pub fn malformed_after_a_long_run_test() {
  assert eval_outcome(
      "['%', '%4', '%4g', '%C3', '%C3a', '%C3%', '%C3%41', '%F0%9F%98', '%F8%80%80%80',
        '%ED%A0%80', '%C1%81', '%E0%9F%BF', '%F0%8F%BF%BF', '%F4%90%80%80', '%BF'].filter(bad =>
         ['', 'a', 'a'.repeat(40), '%41'].some(before => ['', 'b', '%41'].some(after => {
           try { return bad + after !== '%41' && bad + after !== '%4b' && decodeURIComponent(before + bad + after) }
           catch (e) { return !(e instanceof URIError) }
         }))).join()",
    )
    == KStr("")
}
