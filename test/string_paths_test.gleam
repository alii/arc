// string built-ins that have a short path for ascii or for plain arrays, on
// both sides of it. The expectations are what Node prints

import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn characters_test() {
  assert eval_string(
      "JSON.stringify(['', 'abcdefg', 'aé', 'éab한c'].map(s =>
         [[...s], Array.from(s), s.split(''), s.split('', 2), s.split('', 0)]
           .map(l => l.join('|')).join()))",
    )
    == "'[\",,,,\",\"a|b|c|d|e|f|g,a|b|c|d|e|f|g,a|b|c|d|e|f|g,a|b,\",\"a|é,a|é,a|é,a|é,\",\"é|a|b|한|c,é|a|b|한|c,é|a|b|한|c,é|a,\"]'"
}

pub fn spread_runs_a_replaced_iterator_test() {
  assert eval_string(
      "var next = Object.getPrototypeOf(''[Symbol.iterator]());
       var was = next.next, seen = 0;
       next.next = function () { seen++; return was.call(this) };
       var a = [...'ab'], b = Array.from('é'); next.next = was;
       String.prototype[Symbol.iterator] = function* () { yield 'x' };
       [a, b, seen, [...'ab'], Array.from('é')].join(';')",
    )
    == "'a,b;é;5;x;x'"
}

pub fn for_of_test() {
  assert eval_string(
      "var out = [], texts = ['', 'a', 'abc', 'é', 'aéb', '한b', '😀a'];
       for (let text of texts) { let seen = []; for (const c of text) seen.push(c, '.'); out.push(seen.join('')) }
       for (let text of ['abcdef', 'éaéaéa']) {
         let seen = '';
         for (let c of text) { if (c === 'b') continue; if (seen.length > 3) break; for (let d of text.slice(0, 2)) seen += d; seen += c; text = 'zz' }
         out.push(seen);
       }
       function* pairs(text) { for (const c of text) yield c + (yield* 'xé') }
       out.push([...pairs('bé')].join(''));
       var next = Object.getPrototypeOf(''[Symbol.iterator]()), was = next.next, calls = 0;
       next.next = function () { calls++; return was.call(this) };
       for (const c of 'abé') out.push(c); next.next = was;
       for (const c of 'ab') { next.next = null; out.push(c) } next.next = was;
       var iterator = 'abc'[Symbol.iterator](); iterator.next(); for (const c of iterator) out.push(c);
       var it = String.prototype[Symbol.iterator];
       String.prototype[Symbol.iterator] = function* () { 'use strict'; yield typeof this }; for (const c of 'ab') out.push(c);
       String.prototype[Symbol.iterator] = it;
       out.push(calls); out.join()",
    )
    == "',a.,a.b.c.,é.,a.é.b.,한.b.,😀.a.,abazzc,éaézza,xébundefinedxééundefined,a,b,é,a,b,b,c,string,4'"
}

pub fn split_test() {
  assert eval_string(
      "JSON.stringify(['a,b,,c'.split(','), 'a,b,,c'.split(',', 2),
         'a,b'.split(',', -1), 'é,한'.split(','), 'aéb'.split('é'),
         ''.split(','), ''.split(''), 'ab'.split(), 'ab'.split(undefined, 0),
         'aaa'.split('aa'), 'a1b'.split(1), 'anullb'.split(null)])",
    )
    == "'[[\"a\",\"b\",\"\",\"c\"],[\"a\",\"b\"],[\"a\",\"b\"],[\"é\",\"한\"],[\"a\",\"b\"],[\"\"],[],[\"ab\"],[],[\"\",\"a\"],[\"a\",\"b\"],[\"a\",\"b\"]]'"
}

pub fn join_test() {
  assert eval_string(
      "JSON.stringify([[1, -0, 1.5, 1e21, NaN, 'é', true, null, undefined, 'x'].join(),
         [1, 2].join('é'), [].join('x'), [null].join('x'), [1, , 2].join('-'),
         [1, [2, [3]], { toString() { return 'o' } }, 10n].join('+'),
         [1, 2].join(undefined), [1, 2].join(null), String([1, 'b'])])",
    )
    == "'[\"1,0,1.5,1e+21,NaN,é,true,,,x\",\"1é2\",\"\",\"\",\"1--2\",\"1+2,3+o+10\",\"1,2\",\"1null2\",\"1,b\"]'"
}

pub fn join_sees_what_its_elements_do_test() {
  assert eval_string(
      "var a = [1, { toString() { a[2] = 'new'; return 'o' } }, 3];
       var b = [1, 2, 3], out = [a.join()];
       out.push(b.join({ toString() { b[1] = 'new'; return '-' } }));
       try { [1, Symbol()].join() } catch (e) { out.push(e.name) }
       Array.prototype[1] = 'p'; out.push([1, , 3].join());
       out.join(';')",
    )
    == "'1,o,new;1-new-3;TypeError;1,p,3'"
}

pub fn join_too_long_test() {
  assert eval_string(
      "var s = 'x'.repeat(1 << 20), a = Array(2000).fill(s);
       try { a.join().length } catch (e) { e.name }",
    )
    == "'RangeError'"
}

pub fn positions_and_padding_test() {
  assert eval_string(
      "JSON.stringify(['abcab', 'éбcéb'].map(s => [
         s.at(0), s.at(-1), s.at(5), s.at(-6), s.at(1.5), s.at('2'), s.at(),
         s.lastIndexOf('b'), s.lastIndexOf('z'), s.lastIndexOf(''),
         s.lastIndexOf('b', 2), s.concat('é'), s.concat('x', 1, null),
         s.repeat(0), s.repeat(2), s.padStart(8), s.padStart(8, 'xy'),
         s.padStart(8, 'é'), s.padStart(8, ''), s.padStart(2, 'x'),
         s.padEnd(6), s.padEnd(9, 'xyz'), s.padEnd('7', 1), s.padEnd(-1)].join('|')))",
    )
    == "'[\"a|b|||b|c|a|4|-1|5|1|abcabé|abcabx1null||abcababcab|   abcab|xyxabcab|éééabcab|abcab|abcab|abcab |abcabxyzx|abcab11|abcab\",\"é|b|||б|c|é|4|-1|5|-1|éбcébé|éбcébx1null||éбcébéбcéb|   éбcéb|xyxéбcéb|ééééбcéb|éбcéb|éбcéb|éбcéb |éбcébxyzx|éбcéb11|éбcéb\"]'"
}

pub fn too_long_a_string_is_refused_test() {
  assert eval_string(
      "[() => 'a'.repeat(-1), () => 'a'.repeat(2 ** 40), () => 'a'.padEnd(2 ** 40)]
         .map(f => { try { return f().length } catch (e) { return e.name } }).join()",
    )
    == "'RangeError,RangeError,RangeError'"
}

pub fn normalize_test() {
  assert eval_string(
      "['abc', 'é', 'e\\u0301', 'ﬁ', '한', '\\u0344', 'ſ\\u0307'].map(s =>
         [undefined, 'NFC', 'NFD', 'NFKC', 'NFKD'].map(f =>
           [...s.normalize(f)].map(c => c.codePointAt().toString(16)).join('.'))
           .join()).join(';')",
    )
    == "'61.62.63,61.62.63,61.62.63,61.62.63,61.62.63;e9,e9,65.301,e9,65.301;e9,e9,65.301,e9,65.301;fb01,fb01,fb01,66.69,66.69;d55c,d55c,1112.1161.11ab,d55c,1112.1161.11ab;308.301,308.301,308.301,308.301,308.301;1e9b,1e9b,17f.307,1e61,73.307'"
}

pub fn locale_compare_test() {
  assert eval_string(
      "[['a', 'b'], ['a', 'B'], ['a', 'A'], ['Ab', 'aB'], ['a', 'a'], ['ab', 'a'],
        ['', 'a'], ['é', 'e\\u0301'], ['e', 'é'], ['é', 'f'], ['z', 'é'],
        ['1', 'a'], ['item10', 'item9'],
        ['é', 'É'], ['Zoé', 'zoe'], ['ño10', 'ño9']].map(([a, b]) => [
          a.localeCompare(b), b.localeCompare(a),
          a.localeCompare(b, 'en', { sensitivity: 'base' }),
          a.localeCompare(b, 'en', { numeric: true }),
          a.localeCompare(b, 'en', { caseFirst: 'upper' })].join()).join(';')",
    )
    == "'-1,1,-1,-1,-1;-1,1,-1,-1,-1;-1,1,0,-1,1;1,-1,0,1,-1;0,0,0,0,0;1,-1,1,1,1;-1,1,-1,-1,-1;0,0,0,0,0;-1,1,0,-1,-1;-1,1,-1,-1,-1;1,-1,1,1,1;-1,1,-1,-1,-1;-1,1,-1,1,-1;-1,1,0,-1,1;1,-1,0,1,1;-1,1,-1,1,-1'"
}

// the same pair after a prefix, in the same case or not, and with more after it
pub fn locale_compare_goes_by_letters_then_accents_then_case_test() {
  assert eval_string(
      "var words = ['', 'a', 'A', 'b', 'B', 'é', 'É', 'e', 'E', 'e\\u0301', 'E\\u0301', '_', '1', '한', 'ß', 'ss'], wrong = [], seen = 0;
       var general = new Intl.Collator('en', { numeric: true }).compare;
       var sign = (a, b) => [a.localeCompare(b), b.localeCompare(a), a.localeCompare(b, 'en'), Reflect.apply(''.localeCompare, a, [b])].join();
       for (let [p, q] of [['', ''], ['abcdefgh', 'abcdefgh'], ['abcdefgh', 'aBcdefgH'], ['né', 'né'], ['Né', 'né'], ['한국어 글', '한국어 글']])
         for (let x of words) for (let y of words) for (let z of ['', 'z', '\\u0301', 'Word é']) {
           let a = p + x + z, b = q + y + z, want = general(a, b); seen++;
           if (sign(a, b) !== [want, -want || 0, want, want].join()) wrong.push(a, b, sign(a, b), want);
         }
       wrong.concat(seen).join()",
    )
    == "'6144'"
}

// what is the same is passed in steps of more than one length
pub fn locale_compare_after_a_long_start_test() {
  assert eval_string(
      "var s = 'aB é'.repeat(900), wrong = [];
       for (let n of [0, 1, 255, 256, 257, 511, 512, 767, 768, 769, 1023, 1024, 1791, 1792, 1793, 2047, 2048, 2049, 3500])
         for (let [x, y, want] of [['', '', 0], ['a', 'b', -1], ['a', 'A', -1], ['aé', 'af', -1], ['', 'a', -1], ['ab', 'Aa', 1]])
           for (let after of ['', 'word', s]) {
             let a = s.slice(0, n) + x + after, b = s.slice(0, n) + y + after;
             if (x === '' && y === 'a' && after) continue;
             if (a.localeCompare(b) !== want || b.localeCompare(a) !== (-want || 0)) wrong.push(n, x, y, after.length);
           }
       wrong.join()",
    )
    == "''"
}

pub fn change_case_test() {
  assert eval_string(
      "['Straße', 'ÀÉ×Þ àé÷þ', 'ÿŸ µ', 'aÉ日Ωb', 'ΑΣ Σ', 'İ']
         .map(s => s.toLowerCase() + '|' + s.toUpperCase()).join()",
    )
    == "'straße|STRASSE,àé×þ àé÷þ|ÀÉ×Þ ÀÉ÷Þ,ÿÿ µ|ŸŸ Μ,aé日ωb|AÉ日ΩB,ας σ|ΑΣ Σ,i̇|İ'"
}

pub fn positions_in_text_of_every_width_test() {
  assert eval_string(
      "var s = 'aé한'.repeat(40) + 'x' + 'é'.repeat(50) + 'yz', out = [], n = 0;
       for (var i = 0; i < s.length; i++) n = (n * 31 + s.charCodeAt(i)) % 1000003;
       [s.length, n, s.indexOf('x'), s.indexOf('y'), s.slice(118, 123), s.at(-2),
        s.substring(60, 64), s.codePointAt(95)].join()",
    )
    == "'173,903534,120,171,é한xéé,y,aé한a,54620'"
}

pub fn from_char_code_test() {
  assert eval_string(
      "JSON.stringify([String.fromCharCode(), String.fromCharCode(97),
         String.fromCharCode(97, 98, 99), String.fromCharCode(233, 97),
         String.fromCharCode('65', 66.7, 65536 + 67), String.fromCharCode(0)])",
    )
    == "'[\"\",\"a\",\"abc\",\"éa\",\"ABC\",\"\\\\u0000\"]'"
}

pub fn encode_uri_test() {
  assert eval_string(
      "var s = \"aZ09-_.!~*'();/?:@&=+$,# %\\\"<é한😀\";
       [encodeURI(s), encodeURIComponent(s), encodeURI(''),
        decodeURIComponent(encodeURIComponent(s)) === s].join(' ')
         .replaceAll(\"'\", '´')",
    )
    == "'aZ09-_.!~*´();/?:@&=+$,#%20%25%22%3C%C3%A9%ED%95%9C%F0%9F%98%80 aZ09-_.!~*´()%3B%2F%3F%3A%40%26%3D%2B%24%2C%23%20%25%22%3C%C3%A9%ED%95%9C%F0%9F%98%80  true'"
}

pub fn decode_uri_test() {
  assert eval_string(
      "['%3b%2F%23%41%c3%A9é', '%', '%4', '%4g', 'a%', '%80', '%C3', '%C3x',
        '%C3%41', '%C0%80', '%ED%A0%80', '%F4%90%80%80', '%F8%80%80%80%80',
        '%é1', '%F0%9F%98%80!'].map(s => [decodeURI, decodeURIComponent].map(f => {
          try { return f(s) } catch (e) { return e.name } }).join()).join(' ')",
    )
    == "'%3b%2F%23Aéé,;/#Aéé URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError URIError,URIError 😀!,😀!'"
}

pub fn replace_test() {
  assert eval_string(
      "var out = [], see = (...a) => { out.push(a.slice(0, 2).join('@'), a[2].length); return '<' + a[0] + '>' };
       var s = 'aéb한b', t = 'xy'.repeat(40) + 'é';
       [s.replaceAll('b', see), s.replaceAll('', see), s.replace('한', see), s.replace('q', see),
        t.replaceAll('é', see), ''.replaceAll('', see), 'aaa'.replaceAll('aa', see),
        'ab'.replaceAll('b', () => undefined), 'ab'.replace('b', () => '$&'),
        s.replaceAll('b', \"[$&|$`|$'|$$|$1]\"), s.replaceAll('', '-'), s.replace('', '$`-'),
        s.replaceAll('b', '$&$&'), s.replace('b', '한'), 'ab'.replaceAll('b', 'é').length,
        out.join()].join(' ; ')",
    )
    == "'aé<b>한<b> ; <>a<>é<>b<>한<>b<> ; aéb<한>b ; aéb한b ; xyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxyxy<é> ; <> ; <aa>a ; aundefined ; a$& ; aé[b|aé|한b|$|$1]한[b|aéb한||$|$1] ; -a-é-b-한-b- ; -aéb한b ; aébb한bb ; aé한한b ; 2 ; b@2,5,b@4,5,@0,5,@1,5,@2,5,@3,5,@4,5,@5,5,한@3,5,é@80,81,@0,0,aa@0,3'"
}

pub fn replace_function_that_throws_test() {
  assert eval_string(
      "var n = 0; try { 'aaa'.replaceAll('a', () => { if (n++) throw 1; return '' }) } catch (e) { n + ' ' + e }",
    )
    == "'2 1'"
}

pub fn a_long_text_is_split_like_a_short_one_test() {
  // a text this long is split a window of 64 KB at a time
  assert eval_string(
      "const walk = (s, sep, lim) => {
         const out = [];
         for (let from = 0; out.length < lim;) {
           const at = s.indexOf(sep, from);
           if (at < 0) { out.push(s.slice(from)); break }
           out.push(s.slice(from, at));
           from = at + sep.length;
         }
         return out;
       };
       const same = (a, b) => a.length === b.length && b.every((piece, i) => piece === a[i]);
       const x = 'x'.repeat(65500), few = ',,aaaa-aaaaa,bab,', bad = [];
       for (const end of ['', 'é'])
         for (let shift = 0; shift < 40; shift += 3) {
           const s = '-'.repeat(shift) + x + few + few + x + few + few + end;
           for (const sep of [',', 'aa', 'aaa', ',,', 'bab', 'z', 'é', x + ',', x])
             for (const lim of [17, 2 ** 32 - 1])
               if (!same(s.split(sep, lim), walk(s, sep, lim))) bad.push([end, shift, sep.slice(-5), lim]);
         }
       for (const text of ['abc,', 'é한,b']) {
         const s = text.repeat(25e3), chars = s.split('');
         if (!same(chars, [...s]) || !same(s.split('', 7e4), chars.slice(0, 7e4))) bad.push(text);
         if (!same(s.split(','), Array(25e3).fill(text.slice(0, 3)).concat('')) && text[0] === 'a') bad.push(text, ',');
       }
       JSON.stringify(bad)",
    )
    == "'[]'"
}

pub fn split_with_a_limit_test() {
  assert eval_string(
      "var s = 'é,b,'.repeat(30);
       JSON.stringify([s.split(',', 3), s.split(',', 16).length, s.split(',', 17).length,
         s.split(',', 60).length, s.split(',', 61).length, s.split(',', 62).length,
         s.split(',', 2 ** 32), s.split(',', 2 ** 32 + 2), s.split('', 3), s.split('', 500).length,
         'ab'.split('', 9), 'ab'.split('b', 1), 'ab'.split('b', 2), 'ab'.split('b', 3)])",
    )
    == "'[[\"é\",\"b\",\"é\"],16,17,60,61,61,[],[\"é\",\"b\"],[\"é\",\",\",\"b\"],120,[\"a\",\"b\"],[\"a\"],[\"a\",\"\"],[\"a\",\"\"]]'"
}

pub fn escape_test() {
  assert eval_string(
      "[escape('aZ09@*_+-./ ~%\\n\\0é한😀'), escape(''), escape('é'),
        unescape(escape('aZ09@*_+-./ ~%\\né한😀'))].join('|')",
    )
    == "'aZ09@*_+-./%20%7E%25%0A%00%E9%uD55C%uD83D%uDE00||%E9|aZ09@*_+-./ ~%\\né한😀'"
}

pub fn unescape_test() {
  assert eval_string(
      "['%41%e9%E9', '%u0041%uD55c', '%uD83D%uDE00!', '%ud83d%ude00', '%', '%u', '%4', '%4g', '%%41',
        '%u12', '%u004', '%uG123', '%+1', '%u+123', '%u00%41', 'é%C3%A9', '%25%34%31', ''].map(unescape).join('|')",
    )
    == "'Aéé|A한|😀!|😀|%|%u|%4|%4g|%A|%u12|%u004|%uG123|%+1|%u+123|%u00A|éÃ©|%41|'"
}

// an accent is a character of its own, also after the letter it belongs to
pub fn accents_are_characters_test() {
  assert eval_string("'i\\u0307'.toLocaleUpperCase('tr').length") == "2"
}

pub fn constant_text_goes_after_what_a_variable_holds_test() {
  assert eval_string(
      "function built(n) { let s = ''; for (let i = 0; i < n; i++) { s += 'x'; s += 'é, ' } return s }
       function after(v) { let s = v; s += '!'; const t = v + 'ab'; s += 'cd'; return s + t }
       function early() { try { s += 'x'; let s = 1 } catch (e) { return e.name } }
       function captured(v) { let s = v; const now = () => s; s += 'x'; return now() }
       const seen = new Set();
       for (let round = 0; round < 12; round++) {
         const long = [1, 15, 16, 17, 31, 32, 33, 1023, 1024, 1025, 5000]
           .every((n) => built(n) === 'xé, '.repeat(n));
         const values = [5, 1.5, null, undefined, [1, 2], { toString() { return 'T' } }, { valueOf() { return 7 } }];
         let thrown;
         try { after(Symbol()) } catch (e) { thrown = e.name }
         seen.add([long, ...values.map(after), early(), captured('a'), thrown].join());
       }
       [...seen].join('|')",
    )
    == "'true,5!cd5ab,1.5!cd1.5ab,null!cdnullab,undefined!cdundefinedab,1,2!cd1,2ab,T!cdTab,7!cd7ab,ReferenceError,ax,TypeError'"
}
