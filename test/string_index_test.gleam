// strings that aren't all ascii, read by position however they were made

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// makes strings next to lists of their utf-16 units, and says where the two differ.
// splitting an emoji gives its two halves, so there are halves without their other one too
const compare =
  "
  let seed = 7;
  const pick = n => (seed = seed * 48271 % 2147483647) % n;
  const kinds = ['abcdefgh', 'abcdefgé', 'é€한😀', 'aé€😀'];
  const piece = () => {
    const from = kinds[pick(4)].split(''), size = [0, 1, 5, 40, 300][pick(5)];
    return Array.from({ length: pick(size + 1) }, () => from[pick(from.length)]);
  };
  const wrong = [];
  const check = (made, text, chars) => {
    if (text.length !== chars.length || text !== chars.join('')) return wrong.push(made);
    const step = chars.length > 100 ? 7 : 1;
    for (let i = 0; i < chars.length; i += step) {
      const char = chars[i], at = chars.indexOf(char);
      if (text[i] !== char || text.charAt(i) !== char || text.charCodeAt(i) !== char.charCodeAt(0)
          || text.indexOf(char) !== at || text.lastIndexOf(char, at) !== at
          || text.indexOf(char, i) !== i || text.lastIndexOf(char, i) !== i
          || !text.startsWith(char, i) || !text.endsWith(char, i + 1)
          || text.slice(i, i + 40) !== chars.slice(i, i + 40).join(''))
        return wrong.push(made + ' at ' + i + ' of ' + chars.length);
    }
    if (text[chars.length] !== undefined || !Number.isNaN(text.charCodeAt(chars.length)))
      wrong.push(made + ' past the end');
  };
"

pub fn joined_and_sliced_strings_test() {
  assert run(compare <> "
    for (let round = 0; round < 150; round++) {
      let chars = piece(), text = chars.join('');
      for (let step = 0; step < 6; step++) {
        const more = piece(), other = more.join('');
        const from = pick(chars.length + 1), to = from + pick(chars.length - from + 1);
        const made = ['after', 'before', 'slice', 'around', 'number', 'joined'][pick(6)];
        if (made === 'after') { text += other; chars = chars.concat(more); }
        else if (made === 'before') { text = other + text; chars = more.concat(chars); }
        else if (made === 'slice') { text = text.slice(from, to); chars = chars.slice(from, to); }
        else if (made === 'number') { text += to; chars = chars.concat([...String(to)]); text = text + from; chars.push(...String(from)); }
        else if (made === 'joined') { const was = text; text = was + other; chars = chars.concat(more); check('kept', was, chars.slice(0, was.length)); }
        else { text = `<${text}>`; chars = ['<', ...chars, '>']; }
        check(made, text, chars);
      }
    }
    wrong.join('; ')") == "''"
}

pub fn trimmed_and_padded_strings_test() {
  assert run(compare <> "
    const spaces = [' ', '\\t', '\\u00a0', '\\u3000', '\\ufeff'];
    for (let round = 0; round < 200; round++) {
      const inside = ['x', ...piece(), 'é'], before = [], after = [], width = pick(400);
      for (let i = pick(4); i > 0; i--) before.push(spaces[pick(5)]);
      for (let i = pick(4); i > 0; i--) after.push(spaces[pick(5)]);
      const text = [...before, ...inside, ...after].join('');
      check('trim', text.trim(), inside);
      check('trimStart', text.trimStart(), [...inside, ...after]);
      check('trimEnd', text.trimEnd(), [...before, ...inside]);
      const filler = piece(), fill = [], short = inside.join('');
      while (filler.length && inside.length + fill.length < width) fill.push(filler[fill.length % filler.length]);
      check('padStart', short.padStart(width, filler.join('')), [...fill, ...inside]);
      check('padEnd', short.padEnd(width, filler.join('')), [...inside, ...fill]);
      check('concat', short.concat(text, 1, filler.join('')), [...inside, ...text.split(''), '1', ...filler]);
      const part = text.match(/[^é]*$/u)[0], from = text.length - part.length;
      check('match', part, text.split('').slice(from));
      const object = new String(text), at = pick(text.length);
      if (object.length !== text.length || object[at] !== text[at] || Object.keys(object).length !== text.length
          || object.slice(at) !== text.slice(at) || object[text.length] !== undefined) wrong.push('object');
    }
    wrong.join('; ')") == "''"
}

pub fn matches_in_what_is_left_of_a_text_test() {
  assert run(
      "let text = ('naïve café 한국어, ' + 'plain words only '.repeat(3)).repeat(9), whole = text, out = '', n = 0;
       const token = /^(?:[a-z]+|[^a-z]+?(?=[a-z]|$))/u, late = /é[^é]*$/u;
       while (text) {
         const match = token.exec(text);
         if (match.index !== 0 || match.input !== text) out += '!';
         const last = late.exec(text);
         if (last && last.index !== text.lastIndexOf('é')) out += '?';
         out += match[0]; text = text.slice(match[0].length); n++;
       }
       [out === whole, n].join()",
    )
    == "'true,216'"
}
