// what one match gives back, on the paths for plain regexps and the general ones

import arc/engine.{Returned}
import gleam/list

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

// each takes the general path for its own reason
const kinds = [
  "r => r",
  "r => { r.extra = 1; return r }",
  "r => { r.exec = RegExp.prototype.exec; return r }",
  "r => new (class extends RegExp {})(r)",
  "r => new (class extends RegExp { exec(s) { return super.exec(s) } })(r)",
  "r => Object.defineProperty(r, Symbol.match, { value: r[Symbol.match] })",
]

fn assert_for_all_kinds(source: String, expected: String) -> Nil {
  use kind <- list.each(kinds)
  assert eval_string("var kind = " <> kind <> ";" <> source) == expected
}

pub fn positions_count_characters_test() {
  assert_for_all_kinds(
    "var r = kind(/b(c)?/g), out = [], s = 'éébcあb', m;
     while ((m = r.exec(s))) out.push(m.index, r.lastIndex, m[1]);
     s.replace(kind(/b/g), (_, at) => { out.push(at) });
     out.push(s.search(kind(/あ/)), 'éa'.match(kind(/a/)).index);
     for (m of s.matchAll(kind(/b/g))) out.push(m.index);
     r.lastIndex = 3; out.push(r.test(s), r.lastIndex); out.join()",
    "'2,4,c,5,6,,2,5,4,1,2,5,true,6'",
  )
}

pub fn sticky_starts_at_a_character_test() {
  assert_for_all_kinds(
    "var r = kind(/é/y), out = [];
     for (var i = 0; i < 4; i++) { out.push(r.test('ééa'), r.lastIndex) }
     r.lastIndex = 9; out.push(r.test('ééa'), r.lastIndex); out.join()",
    "'true,1,true,2,false,0,true,1,false,0'",
  )
}

pub fn split_and_replace_test() {
  assert_for_all_kinds(
    "JSON.stringify([
       'a1é22b'.split(kind(/\\d/)), 'a1b2'.split(kind(/(\\d)/)),
       'abc'.split(kind(/(?:)/)), 'éa'.split(kind(/(?:)/), 1),
       ''.split(kind(/x/)), ''.split(kind(/(?:)/)), 'a,b,c'.split(kind(/,/), 2),
       'a,b,'.split(kind(/,|$/)),
       'a1b22'.replace(kind(/(\\d)(\\d)?/g), '<$1$2$$>'),
       'aéb'.replace(kind(/é/), \"[$`$&$']\"), 'aaa'.replace(kind(/a/y), 'b'),
       'éé'.replace(kind(/(?:)/g), '-'),
       'x=1'.replace(kind(/(?<k>.)=(?<v>.)/), '$<v>=$<k>')])",
    "'[[\"a\",\"é\",\"\",\"b\"],[\"a\",\"1\",\"b\",\"2\",\"\"],[\"a\",\"b\",\"c\"],[\"é\"],[\"\"],[],[\"a\",\"b\"],[\"a\",\"b\",\"\"],\"a<1$>b<22$>\",\"a[aéb]b\",\"baa\",\"-é-é-\",\"1=x\"]'",
  )
}

pub fn word_edges_test() {
  assert_for_all_kinds(
    "['é', 'a', 'aé', 'ſ', '1_ ', ''].map(s =>
       [kind(/\\b/).test(s), kind(/^.\\b/).test(s), kind(/\\B/).test(s),
        kind(/\\b/u).test(s), kind(/\\b/iu).test(s)].map(Number).join('')).join()",
    "'00100,11011,11111,00101,10111,00100'",
  )
}

pub fn statics_belong_to_the_last_match_test() {
  assert_for_all_kinds(
    "var read = () => [RegExp.$1, RegExp.lastMatch, RegExp.leftContext, RegExp.rightContext].join('|');
     var out = [];
     kind(/(b)c/).exec('abcd'); out.push(read());
     kind(/x/).exec('abcd'); out.push(read());
     'a1b2'.replace(kind(/(\\d)/g), ''); out.push(read());
     'a-b-c'.split(kind(/(-)/)); out.push(read());
     'zq'.search(kind(/(q)/)); out.push(read()); out.join()",
    "'b|bc|a|d,b|bc|a|d,2|2|a1b|,-|-|a-b|c,q|q|z|'",
  )
}

pub fn statics_survive_a_snapshot_test() {
  let assert Ok(#(Returned(_), eng)) =
    engine.eval(engine.new(), "/(b)c/.exec('abcd'); var kept = /(a)/")
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(eng, "RegExp.$1 + RegExp.rightContext + kept.exec('ba').index")
  assert engine.inspect(eng, value) == "'bd1'"
}

// lastIndex, the limit and the splitter can all run code that changes the regexp
pub fn a_regexp_changed_on_the_way_test() {
  assert eval_string(
      "var out = [], r = /a/;
       r.lastIndex = { valueOf() { r.compile('b'); return 0 } };
       out.push(r[Symbol.match]('ab')[0]);
       r = /a/g; r.lastIndex = 1; out.push('aa'.match(r).length, r.lastIndex);
       r = /a/; Object.defineProperty(r, Symbol.match, { get() { r.compile('b') } });
       out.push(r[Symbol.split]('abba').length);
       r = Object.freeze(/a/g);
       try { 'b'.match(r); out.push('no throw') } catch (e) { out.push(e.name) }
       out.push('abba'.split(/a/, { valueOf() { RegExp.prototype.exec = () => null; return 9 } }).length);
       out.join()",
    )
    == "'b,2,0,3,TypeError,1'"
}

pub fn empty_classes_test() {
  assert_for_all_kinds(
    "JSON.stringify([
       'a\\nb'.match(kind(/a[^]b/)), 'x]y'.match(kind(/([^]*)(y)/)),
       'ab'.match(kind(/[]/)), 'ab'.match(kind(/a[]*b/)),
       '[]]'.match(kind(/[^][\\]]/)), 'é'.replace(kind(/[^]/gu), '-')])",
    "'[[\"a\\\\nb\"],[\"x]y\",\"x]\",\"y\"],null,[\"ab\"],[\"[]\"],\"-\"]'",
  )
}

// the second regexp with a pattern takes what the first was compiled to
pub fn a_pattern_that_ran_before_still_has_its_flags_checked_test() {
  assert eval_string(
      "const made = (...args) => { try { return new RegExp(...args) } catch (e) { return e.name } };
       const out = [];
       for (let i = 0; i < 2; i++) {
         const r = made('a(b)?', 'mg');
         out.push(r.test('xab'), r.lastIndex, r.flags, made('a(b)?', 'gg'), made('a(b)?', 'q'),
           made('a(b)?', 'y').test('xab'), made('a(b', 'g'), made(r, 'i').exec('xAB')[1],
           made('').source, r.compile('b').exec('xab').index, r.flags);
       }
       out.join()",
    )
    == "'true,3,gm,SyntaxError,SyntaxError,false,SyntaxError,B,(?:),2,,true,3,gm,SyntaxError,SyntaxError,false,SyntaxError,B,(?:),2,'"
}

pub fn source_escapes_what_a_literal_cannot_hold_test() {
  assert eval_string(
      "['a/b', 'a\\\\/b', '[/]/', '\\\\[/', '[\\\\]/]/', '\\n', '\\\\\\n', '[\\r]', '\\u2028\\u2029é', '\\\\\\\\/']
         .map(p => new RegExp(p).source).join(' ')",
    )
    == "'a\\\\/b a\\\\/b [/]\\\\/ \\\\[\\\\/ [\\\\]/]\\\\/ \\\\n \\\\n [\\\\r] \\\\u2028\\\\u2029é \\\\\\\\\\\\/'"
}
