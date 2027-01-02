// texts with more matches than replace, match and split go through at a time

import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn replace_with_a_text_test() {
  assert eval_string(
      "const long = 'ab-'.repeat(9000)
       const same = [
         long.replace(/a/g, 'xy') === 'xyb-'.repeat(9000),
         long.replace(/(a)(b)/g, '$2$1') === 'ba-'.repeat(9000),
         long.replace(/-?ab/gy, '') === '-',
         long.replaceAll('b-', '+') === 'a+'.repeat(9000),
         long.replaceAll('b-', '[$&]') === 'a[b-]'.repeat(9000),
         long.replaceAll('ba', '') === long,
         ('é' + long).replaceAll('-', '') === 'é' + 'ab'.repeat(9000),
         ('é' + long).replace(/-/g, '') === 'é' + 'ab'.repeat(9000),
       ]
       same.join()",
    )
    == "'true,true,true,true,true,true,true,true'"
}

pub fn a_match_goes_over_the_end_of_a_part_test() {
  assert eval_string(
      "let wrong = 0
       for (const size of [3, 7, 11, 8191, 8192, 8193, 20000]) {
         const word = 'x'.repeat(size - 1) + 'y'
         for (let before = 0; before < 3; before++) {
           const text = 'x'.repeat(before) + word.repeat(5)
           const wanted = 'x'.repeat(before) + '|'.repeat(5)
           if (text.replaceAll(word, '|') !== wanted) wrong++
           if (text.replaceAll(word, () => '|') !== wanted) wrong++
         }
       }
       // the first possible one counts where they overlap
       for (let n = 8180; n < 8200; n++) {
         const text = 'x'.repeat(n)
         const wanted = 'y'.repeat(n >> 1) + 'x'.repeat(n & 1)
         if (text.replaceAll('xx', 'y') !== wanted) wrong++
         if (text.replaceAll('xx', '$$').length !== wanted.length) wrong++
       }
       wrong",
    )
    == "0"
}

pub fn a_function_sees_each_match_and_the_very_last_in_the_statics_test() {
  assert eval_string(
      "const long = 'ab-'.repeat(9000) + 'c'
       let n = 0, wrong = 0, inside
       const answer = long.replace(/(a)b|(c)/g, (all, a, c, at, text) => {
         if (n === 0) inside = RegExp.$2 + RegExp.lastMatch
         const last = n === 9000
         if (at !== n * 3 || text !== long || all !== (last ? 'c' : 'ab')) wrong++
         if (a !== (last ? undefined : 'a') || c !== (last ? 'c' : undefined)) wrong++
         n++
         return n % 2 ? 'x' : ''
       })
       const wanted = 'x--'.repeat(4500) + 'x'
       let found = 0
       const plain = long.replaceAll('ab', (all, at, text) => {
         if (at !== found * 3 || text !== long || all !== 'ab') wrong++
         found++
         return '_'
       })
       const same = plain === '_-'.repeat(9000) + 'c'
       ;[n, found, wrong, inside, answer === wanted, same].join()",
    )
    == "'9001,9000,0,cc,true,true'"
}

pub fn match_and_split_test() {
  assert eval_string(
      "const long = 'a1b2'.repeat(5000)
       const all = long.match(/\\d/g), last = RegExp.leftContext.length
       const parts = long.split(/\\d/), few = long.split(/\\d/, 7000)
       const kept = long.split(/(\\d)/)
       const chars = long.split(/(?:)/)
       ;[all.length, all.join('') === '12'.repeat(5000), last,
         parts.length, parts.join('') === 'ab'.repeat(5000), parts.at(-1) === '',
         few.length, few.at(-1), kept.length, kept.join('') === long,
         chars.length, chars.join('') === long].join()",
    )
    == "'10000,true,19999,10001,true,true,7000,b,20001,true,20000,true'"
}

pub fn halves_of_surrogate_pairs_test() {
  assert eval_string(
      "const long = '\\ud83d\\ude00a\\ud83d'.repeat(6000)
       const [high, low] = ['\\ud83d', '\\ude00']
       ;[long.replace(/\\ude00/g, '') === (high + 'a' + high).repeat(6000),
         long.replace(/\\ud83d/gu, '').length, long.match(/\\ud83d/g).length,
         long.split(/\\ude00a/).length, long.replaceAll(low, '').length,
         long.replace(/a/g, (a, at) => at % 4) === (high + low + 2 + high).repeat(6000)
       ].join()",
    )
    == "'true,18000,12000,6001,18000,true'"
}

pub fn too_long_for_a_string_test() {
  assert eval_string(
      "const long = 'ab'.repeat(5000), much = 'x'.repeat(100000)
       const tries = [
         () => long.replace(/a/g, much),
         () => long.replace(/(a)/g, '$1' + much),
         () => long.replace(/a/g, () => much),
         () => long.replaceAll('a', much),
         () => long.replaceAll('a', () => much),
       ]
       tries.map(run => {
         /q/.exec('q')
         try { return run().length } catch (error) {
           return error.message + RegExp.lastMatch
         }
       }).join()",
    )
    == "'Invalid string lengtha,Invalid string lengtha,Invalid string lengtha,Invalid string lengthq,Invalid string lengthq'"
}

pub fn the_last_match_ends_a_batch_test() {
  assert eval_string(
      "let wrong = 0
       for (const n of [3999, 4000, 4001, 8000]) {
         const text = 'x'.repeat(n)
         const same = (answer, wanted) => { if (answer !== wanted) wrong++ }
         for (const x of [/x/g, /(x)/g, /x(?<!y)/g, /x/gy]) {
           same(text.match(x).length, n)
           same(text.replace(x, 'y'), 'y'.repeat(n))
           same(text.replace(x, '$&y'), 'xy'.repeat(n))
           same(text.replace(x, () => 'y'), 'y'.repeat(n))
           const all = [...text.matchAll(x)]
           same(all.length + '/' + all.at(-1).index, n + '/' + (n - 1))
         }
         same(text.split(/x/).length, n + 1)
         same(text.split(/x/, n).length, n)
         same(text.split(/(?:)/).length, n)
         same(text.replace(/(?:)/g, '-').length, 2 * n + 1)
         same([...text.matchAll(/(?:)/g)].at(-1).index, n)
       }
       wrong",
    )
    == "0"
}
