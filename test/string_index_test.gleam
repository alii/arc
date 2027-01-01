// strings that aren't all ascii, read by position however they were made

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// makes strings next to lists of their characters, and says where the two differ
const compare =
  "
  let seed = 7;
  const pick = n => (seed = seed * 48271 % 2147483647) % n;
  const kinds = ['abcdefgh', 'abcdefgé', 'é€한😀', 'aé€😀'];
  const piece = () => {
    const from = [...kinds[pick(4)]], size = [0, 1, 5, 40, 300][pick(5)];
    return Array.from({ length: pick(size + 1) }, () => from[pick(from.length)]);
  };
  const wrong = [];
  const check = (made, text, chars) => {
    if (text.length !== chars.length || text !== chars.join('')) return wrong.push(made);
    const step = chars.length > 100 ? 7 : 1;
    for (let i = 0; i < chars.length; i += step) {
      const char = chars[i], at = chars.indexOf(char);
      if (text[i] !== char || text.charAt(i) !== char || text.codePointAt(i) !== char.codePointAt(0)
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
        const made = ['after', 'before', 'slice', 'around'][pick(4)];
        if (made === 'after') { text += other; chars = chars.concat(more); }
        else if (made === 'before') { text = other + text; chars = more.concat(chars); }
        else if (made === 'slice') { text = text.slice(from, to); chars = chars.slice(from, to); }
        else { text = `<${text}>`; chars = ['<', ...chars, '>']; }
        check(made, text, chars);
      }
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
