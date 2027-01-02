import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn an_array_of_nothing_repeats_the_separator_test() {
  assert run(
      "[new Array(4).join('ab'), Array(3).join(), new Array(1).join('x'), [].join('x'), new Array(3).join('\\u{1F600}'), new Array(3).join(null),
        new Array(2000).join('xy').length, String(new Array(3))].join(' | ')",
    )
    == "'ababab | ,, |  |  | 😀😀 | nullnull | 3998 | ,,'"
  assert run("try { new Array(2 ** 32 - 1).join('ab') } catch (e) { e.name }")
    == "'RangeError'"
}

pub fn what_the_prototypes_have_shows_through_test() {
  assert run(
      "var seen = [];
       Array.prototype[1] = 'p'; seen.push(new Array(4).join('-')); delete Array.prototype[1];
       Object.prototype[2] = 'o'; seen.push(new Array(4).join('-')); delete Object.prototype[2];
       var own = new Array(3); Object.defineProperty(own, 1, { get() { return 'g' } }); seen.push(own.join('-'));
       var proxied = new Array(3); Object.setPrototypeOf(proxied, new Proxy([], { get(t, k) { return k === 'join' ? [].join : 'P' + k } }));
       seen.push(proxied.join('-'), new Array(4).join('-')); seen.join(' ')",
    )
    == "'-p-- --o- -g- P0-P1-P2 ---'"
}
