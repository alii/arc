// the value of string literals and template text, whatever escapes they have

import arc/engine.{Returned}

fn eval(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn string_escapes_test() {
  assert eval(
      "var codes = (s) => [...s].map((c) => c.codePointAt(0).toString(16)).join();
       [codes('\\b\\t\\n\\v\\f\\r\\\\\\'\\\"'), codes('a\\x41\\xe9b\\u0041\\u{1F600}z'),
        codes('\\ud83d\\ude00\\u{d83d}\\u{de00}'), codes('\\0a\\7\\12\\377\\400\\8'),
        codes('a\\\nb\\\r\nc\\\u{2028}d'), codes('\\é\\q\\`')].join(' ')",
    )
    == "'8,9,a,b,c,d,5c,27,22 61,41,e9,62,41,1f600,7a 1f600,1f600 0,61,7,a,ff,20,30,38 61,62,63,64 e9,71,60'"
}

pub fn template_escapes_test() {
  assert eval(
      "var show = (t) => t.raw.map((raw, i) => raw.length + ':' + t[i]).join('|');
       [`a\\n${1}\\u{61}\\\n`, show`\\x41${1}\\xg${2}\\01${3}\\0`].join(' ')
         .replace('\\n', 'N').replace('\\0', 'Z')",
    )
    == "'aN1a 4:A|3:undefined|3:undefined|2:Z'"
}
