// strings are counted in utf-16 units, and half a surrogate pair can stand alone.
// every expected value here is what node gives too

import arc/engine.{Returned}

// says which checks gave something else, with the units of both strings
fn wrong(checks: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(eng, helpers <> checks <> "\n    wrong.join('; ')")
  engine.inspect(eng, value)
}

const helpers =
  "
    const high = '\\ud83c', low = '\\udf10', globe = '🌐', text = 'aé🌐b';
    const units = s => s.split('').map(c => c.charCodeAt(0).toString(16)).join(' ');
    const name = f => { try { return f() } catch (e) { return e.name } };
    const wrong = [];
    const is = (value, expected) => {
      if (!Object.is(value, expected))
        wrong.push(`${typeof value === 'string' ? units(value) : value}, not ${typeof expected === 'string' ? units(expected) : expected}`);
    };
"

pub fn positions_test() {
  assert wrong(
      "
    is(globe.length, 2); is(text.length, 5); is('é漢'.length, 2); is(high.length, 1);
    is(globe[0], high); is(globe[1], low); is(globe[2], undefined); is(text[4], 'b');
    is(text.charAt(3), low); is(text.at(-2), low); is(text.charCodeAt(2), 0xd83c);
    is(text.codePointAt(2), 0x1f310); is(text.codePointAt(3), 0xdf10); is(high.codePointAt(0), 0xd83c);
    is(text.indexOf('b'), 4); is(text.indexOf(low), 3); is(text.lastIndexOf(high), 2); is(text.indexOf('', 3), 3);
    is(text.includes(low + 'b'), true); is(globe.startsWith(high), true); is(globe.endsWith(low), true);
    is(text.startsWith(low, 3), true); is(text.endsWith(high, 3), true);
    is(text.slice(0, 3), 'aé' + high); is(text.substring(3), low + 'b'); is(text.substr(3, 1), low);
    is(text.split('').length, 5); is(text.split(high).length, 2); is(text.split(high)[1], low + 'b'); is(text.split(globe)[1], 'b');
    is([...text].length, 4); is([...(low + high)].length, 2); is([...(globe + high)].map(c => c.length).join(), '2,1');
    is(Object.keys(globe).join(), '0,1'); is(Object.hasOwn(globe, '1'), true); is(new String(globe).length, 2);
    is('x'.padStart(4, globe), globe + high + 'x'); is(globe.padEnd(4, '-'), globe + '--');
    is(text.split('').reverse().join(''), 'b' + low + high + 'éa');",
    )
    == "''"
}

pub fn halves_that_meet_test() {
  assert wrong(
      "
    is(high + low, globe); is(`${high}${low}`, globe); is(high.concat(low), globe); is([high, low].join(''), globe);
    is(String.fromCharCode(0xd83c, 0xdf10), globe); is(String.fromCodePoint(0xd83c) + String.fromCodePoint(0xdf10), globe);
    is(String.raw({ raw: [high, low] }), globe); is('XY'.replace('X', high).replace('Y', low), globe);
    is((low + high).repeat(2), low + globe + high); is(('a' + high + 'b').slice(1, 2) + text.slice(3), globe + 'b');
    is(String.fromCodePoint(0x1d800, 0x1dc00).length, 4); is(high === low, false); is(high === '\\ufffd', false); is((high + low).length, 2);
    let grown = ''; for (let i = 0; i < 300; i++) grown += i % 2 ? low : high;
    is(grown, globe.repeat(150)); is(grown.length, 300); is(grown[151], low);
    let front = ''; for (let i = 0; i < 300; i++) front = (i % 2 ? high : low) + front;
    is(front, globe.repeat(150));",
    )
    == "''"
}

pub fn whole_strings_test() {
  assert wrong(
      "
    is(high.isWellFormed(), false); is(globe.isWellFormed(), true); is((low + high).isWellFormed(), false);
    is(('a' + high + globe).toWellFormed(), 'a\\ufffd' + globe);
    is(('a' + high).toUpperCase(), 'A' + high); is((low + 'ÉΑΣ').toLowerCase(), low + 'éας');
    is(('i' + high).toLocaleUpperCase('tr'), 'İ' + high); is((high + 'e\\u0301').normalize(), high + 'é');
    is(` ${high} `.trim(), high); is(Number(high), NaN); is(parseInt('12' + low), 12); is(name(() => BigInt(high)), 'SyntaxError');
    is('\\uff61' < globe, false); is('\\uffff' < high, false); is(high < low, true);
    is(['\\uff61', globe, high, 'a'].sort().map(units).join(), '61,d83c,d83c df10,ff61');
    is(high.localeCompare(high), 0); is(high.localeCompare(low) === 0, false); is(high.localeCompare('\\ufffd') === 0, false);
    is([...new Intl.Segmenter().segment(high + 'e\\u0301' + globe)].map(s => s.index).join(), '0,1,3');",
    )
    == "''"
}

pub fn json_and_uris_test() {
  assert wrong(
      "
    is(JSON.stringify(high), '\"\\\\ud83c\"'); is(JSON.stringify(globe), '\"🌐\"'); is(JSON.stringify([low + high]), '[\"\\\\udf10\\\\ud83c\"]');
    is(JSON.stringify({ [high]: low }), '{\"\\\\ud83c\":\"\\\\udf10\"}'); is(JSON.parse('\"\\\\ud83c\"'), high); is(JSON.parse('\"\\\\ud83c\\\\udf10\"'), globe);
    is(JSON.parse(`\"${high}\"`), high); is(JSON.parse(`{\"${high}\":1}`)[high], 1); is(JSON.parse('{\"\\\\ud83c\":1}')[high], 1);
    is(name(() => encodeURIComponent(high)), 'URIError'); is(name(() => encodeURI('a' + low)), 'URIError');
    is(encodeURIComponent(globe), '%F0%9F%8C%90'); is(decodeURIComponent('%F0%9F%8C%90'), globe); is(name(() => decodeURIComponent('%ED%A0%BC')), 'URIError');
    is(escape(globe), '%uD83C%uDF10'); is(unescape('%uD83C'), high); is(unescape('%uD83C%uDF10'), globe);",
    )
    == "''"
}

pub fn keys_and_names_test() {
  assert wrong(
      "
    const o = { [high]: 1, [low]: 2, '\\ufffd': 3 };
    is(o[high], 1); is(o[low], 2); is(Object.keys(o).length, 3); is(Object.keys(o)[0], high); is(high in o, true);
    is({ [globe]: 5 }[high + low], 5); is({ '\\ud83c': 6 }[high], 6); is(({ '\\u{1f310}': 7 })[globe], 7);
    is(new Map([[high, 1], [low, 2]]).get(high), 1); is(new Set([high, low, globe, high + low]).size, 3);
    is(Symbol(high).description, high); is(Symbol.for(high) === Symbol.for(low), false);
    is(new Error(high).message, high); is(Object.groupBy([high, low], x => x)[low][0], low);
    class C { static [high]() {} static '\\udf10'() {} }
    is(C[high].name, high); is(C[low].name, low); is(C[high].bind().name, 'bound ' + high);
    is((() => { switch (high) { case low: return 1; case '\\ufffd': return 2; case '\\ud83c': return 3 } })(), 3);",
    )
    == "''"
}

pub fn literals_test() {
  assert wrong(
      "
    is('\\ud83c', high); is('\\u{d83c}', high); is('\\ud83c\\udf10', globe); is('\\u{d83c}\\u{df10}', globe); is(`\\ud83c`, high);
    is(eval(`\"${high}\"`), high); is(eval(`\"${high}\\\\udf10\"`), globe); is(eval(`\\`${high}\\``), high); is(eval(`/* ${high} */ 3 // ${low}`), 3);
    is(Function(`return \"${low}\"`)(), low); is(name(() => eval(high)), 'SyntaxError'); is(name(() => eval(`var a${high}`)), 'SyntaxError');
    is(String.raw`\\ud83c`, '\\\\ud83c'); is((t => t.raw[0].length)`🌐`, 2); is(eval(`(t => t[0])\\`${high}\\``), high);",
    )
    == "''"
}

pub fn regexes_test() {
  assert wrong(
      "
    is(/^.$/.test(globe), false); is(/^..$/.test(globe), true); is(/^.$/u.test(globe), true); is(/^[^a]$/.test(globe), false);
    is(/[\\ud800-\\udbff]/.test(globe), true); is(/\\ud83c/.exec(text).index, 2); is(/\\udf10/.exec(text).index, 3); is(/\\udf10/.exec(text)[0], low);
    is(text.replace(/[\\ud800-\\udbff][\\udc00-\\udfff]/g, '**'), 'aé**b'); is(text.replace(/[🌐]/g, 'x'), 'aéxxb'); is(text.replace(/[🌐]/gu, 'x'), 'aéxb');
    is(/\\ud83c/u.test(globe), false); is(/\\udf10/u.test(globe), false); is(/^\\ud83c$/u.test(high), true); is(/\\ud83c\\udf10/u.test(globe), true);
    is(/^\\p{Cs}$/u.test(high), true); is(/\\p{Cs}/u.test(globe), false); is(/^\\P{L}$/u.test(low), true); is(/^\\W\\S$/.test(globe), true);
    is(/🌐{2}/.test('🌐🌐'), false); is(/🌐{2}/u.test('🌐🌐'), true); is(/^(?:🌐|é)+$/.test('é🌐é'), true); is(/\\u{1f310}/u.test(globe), true);
    is(/b/.exec(text).index, 4); is(/b/d.exec(text).indices[0].join(), '4,5'); is(text.search(/b/u), 4); is(/(?<=\\ud83c)./.exec(text)[0], low);
    is(text.replace(/b/, (m, at, whole) => at + whole), 'aé🌐4aé🌐b'); is(text.replace(/\\ud83c/, '$`'), 'aéaé' + low + 'b'); is(text.replace(/\\udf10/, \"$'\"), 'aé' + high + 'bb');
    is(globe.replace(/(?:)/g, '-'), `-${high}-${low}-`); is(globe.replace(/(?:)/gu, '-'), `-${globe}-`);
    is(text.split(/(?:)/).length, 5); is(text.split(/(?:)/u).length, 4); is(text.match(/./g).length, 5); is(text.match(/./gu).length, 4);
    const sticky = /\\udf10/y; sticky.lastIndex = 3; is(sticky.test(text), true); is(sticky.lastIndex, 4);
    const all = /./gu; all.lastIndex = 3; is(all.exec(text)[0], globe); is(all.lastIndex, 4);
    is(new RegExp(high).test(globe), true); is(new RegExp(high).source, high); is(new RegExp(`[${globe}]`, 'u').test(high), false);
    is(/(.)\\1/.test(high + high), true); is(/^(.)(.)$/s.exec(globe)[2], low); is(/\\b/.exec(globe + 'a').index, 2);
    is(/^[\\ud83c]$/v.test(high), true); is(/^[^\\ud83c]$/v.test(high), false); is(/^[\\q{🌐|ab}]$/v.test(globe), true);",
    )
    == "''"
}

/// A loop like these takes in both halves, so it can read the text as it is. The ones
/// after them can't: they can stop halfway
pub fn regexes_that_loop_over_pairs_test() {
  assert wrong(
      "
    const words = `a${globe} ${globe}b ${high} ${globe}${globe}`, from = (r, at, s = words) => { r.lastIndex = at; const m = r.exec(s); return m && [m.index, r.lastIndex, ...m].join() };
    is(words.match(/[^ ]+/g).join(), `a${globe},${globe}b,${high},${globe}${globe}`); is(words.replace(/\\S+/g, m => m.length), '3 3 1 4'); is(words.search(/\\W+$/), 7);
    is(from(/[^ ]+/g, 2), `2,3,${low}`); is(from(/[^ ]+/y, 5), `5,7,${low}b`); is(from(/[^ ]+/g, 3), `4,7,${globe}b`); is(from(/([^ ]+) ([^ ]+)/g, 2), `2,7,${low} ${globe}b,${low},${globe}b`);
    is(from(/(?<=a)[^ ]+/g, 1), `1,3,${globe}`); is(from(/(?<=\\ud83c)[^ ]+/g, 1), `2,3,${low}`); is(from(/\\b.+/g, 2), `6,14,${words.slice(6)}`);
    is(globe.match(/[^ ]+?/g).length, 2); is(globe.match(/.+?$/g).length, 1); is(globe.match(/[^ ]/g).length, 2); is(globe.match(/[^ ]*/g).join('-'), `${globe}-`);
    is(/[^ ]+(?!.)/.exec(globe)[0], globe); is(/[^ ]+(?=.)/.exec(globe)[0], high); is(/(.+)(.+)/.exec(globe)[2], low); is(/(.+)\\1/.exec(globe + high), null);
    is(/.{3}/.exec(globe + globe)[0], globe + high); is(/(?:.+){3}/.test(globe), false); is(/^(?:.+,)+$/.test(`${globe},${low},`), true);
    const long = `${globe}, \"${globe}\" ${low} `.repeat(300);
    is(long.match(/[^ ]+/g).length, 900); is(long.match(/\"[^\"]+\"/g)[299].length, 4); is(long.replace(/[^ ]+/g, '').length, 900); is(long.split(/[^ ]+/).length, 901);
    is(from(/[^ ]+/g, 1, long), `1,3,${low},`); is(from(/[^ ]+/g, 6, long), `6,8,${low}\"`); is([...long.matchAll(/[^ ]+/g)][899].index, long.length - 2); is(long.match(/./g).length, long.length);",
    )
    == "''"
}

// an array of constants that is taken apart at once is never made
pub fn halves_among_constants_test() {
  assert wrong(
      "
    const [one, two] = ['\\ud83c', '\\udf10'];
    is(one, high); is(two, low); is(one + two, globe);
    let a, b;
    [a, b] = ['x\\ud83c', '\\udf10y'];
    is(a + b, 'x🌐y'); is(a.length, 2);
    const fn = ([p, q] = ['\\ud83c', '\\udf10']) => p + q;
    is(fn(), globe);",
    )
    == "''"
}
