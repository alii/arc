// a switch whose cases are all constants finds its case in a table, and has to pick
// the same one as testing them in order would

import arc/engine.{Returned}
import arc/rt/types.{KStr}
import rt_helpers

fn text_of(source: String) -> String {
  let assert Ok(#(Returned(value:), _)) = engine.eval(engine.new(), source)
  let assert KStr(text) = rt_helpers.classify(value)
  text
}

// what `pick` gives for each of the values
fn picked(pick: String, values: String) -> String {
  text_of(
    "const pick = v => { " <> pick <> " }; [" <> values <> "].map(pick).join()",
  )
}

pub fn numbers_test() {
  assert picked(
      "switch (v) { case 0: return 'zero'; case 1: return 'one'; case -1: return 'less';
         case 1.5: return 'half'; case 2147483648: return 'big'; case 1e21: return 'huge';
         case 1: return 'again'; default: return '-' }",
      "0, -0, 1, 0.5 + 0.5, -1, 1.5, 3 / 2, 2 ** 31, 1e21, 10 ** 21, 2, NaN, Infinity, '1',
         true, null, 1n, [1], new Number(1), undefined, Symbol(), {}",
    )
    == "zero,zero,one,one,less,half,half,big,huge,huge,-,-,-,-,-,-,-,-,-,-,-,-"
  assert picked(
      "switch (v) { case -0: return 1; case 0: return 2; case -1e999: return 3; case 1.0: return 4 }",
      "0, -0, -Infinity, 1, '0'",
    )
    == "1,1,3,4,"
}

pub fn texts_test() {
  assert picked(
      "switch (v) { case 'a': return 1; case 'b': return 2; case 'ab': return 3; case '': return 4;
         case 'é': return 5; case 'e\\u0301': return 6; case '😀': return 7; case '1': return 8;
         case 'ünïcödé text with more than thirty-two characters': return 9 }",
      "'a', 'b', 'a' + 'b', '', String.fromCharCode(233), 'e' + '\\u0301', '😀', 'ba', 1,
         'ünïcödé text with more ' + 'than thirty-two characters', new String('a'), ['a'], 'x'.repeat(5000)",
    )
    == "1,2,3,4,5,6,7,,,9,,,"
}

pub fn words_and_mixed_kinds_test() {
  assert picked(
      "switch (v) { case null: return 1; case undefined: return 2; case true: return 3;
         case false: return 4; case 'null': return 5; case 0: return 6; case void 0: return 7;
         case (7): return 8; case !0: return 9; case ~5: return 10; case +'x': return 11 }",
      "null, undefined, true, false, 'null', 0, '', 7, -6, NaN",
    )
    == "1,2,3,4,5,6,,8,10,"
  assert picked(
      "switch (v) { case 1n: return 1; case 2: return 2; case 2n: return 3 }",
      "1, 1n, 2, 2n, 3n",
    )
    == ",1,2,3,"
}

pub fn falling_through_test() {
  assert picked(
      "let s = ''; switch (v) { case 1: s += 'a'; case 2: case 3: s += 'b'; break;
         default: s += 'd'; case 4: s += 'e'; case 5: { s += 'f'; break } case 6: s += 'g' } return s",
      "1, 2, 3, 4, 5, 6, 7",
    )
    == "ab,b,b,ef,f,g,def"
}

pub fn in_loops_and_tries_test() {
  assert text_of(
      "let s = ''; outer: for (let i = 0; i < 12; i++) { switch (i % 6) {
         case 0: continue; case 1: s += 'a'; break; case 2: switch (i) { case 2: s += 'b'; break;
           case 8: s += 'B' } break; case 3: try { continue } finally { s += 'c' }
         case 4: if (i > 6) break outer; default: s += 'd' } s += '.' } s",
    )
    == "a.b.cd.d.a.B.c"
  assert text_of(
      "function* g(v) { switch (v) { case 1: yield 'a'; case 2: yield 'b'; break; default: yield 'c' } }
       [...g(1), ...g(2), ...g(3)].join()",
    )
    == "a,b,b,c"
}

pub fn declarations_test() {
  assert text_of(
      "const f = v => { switch (v) { case 1: let x = 'x'; return (() => x)(); case 2:
         try { return x } catch (e) { return e.name } case 3: x = 'z'; return x } };
       [1, 2].map(f).join()",
    )
    == "x,ReferenceError"
  assert text_of(
      "const r = []; const f = v => { switch (v) { case 1: case 2: function h() { return v } }
         return typeof h }; r.push(f(1), f(3)); r.push(eval('7; switch (2) { case 1: 1; case 2: 2; case 3: }'));
       r.join()",
    )
    == "function,undefined,2"
}

pub fn many_cases_test() {
  assert text_of(
      "let cases = '', wide = ''; for (let i = 0; i < 300; i++) { cases += `case ${i * 3}: return ${i};`;
         wide += `case 'name${i}': return ${i};` }
       const f = new Function('v', `switch (v) { ${cases} default: return -1 }`),
         g = new Function('v', `switch (v) { ${wide} default: return -1 }`);
       let wrong = 0; for (let i = 0; i < 900; i++) { if (f(i) !== (i % 3 ? -1 : i / 3)) wrong++;
         if (f(i + 0.5) !== -1) wrong++; if (g('name' + i) !== (i < 300 ? i : -1)) wrong++ }
       String(wrong)",
    )
    == "0"
}
