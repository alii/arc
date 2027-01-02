//// objects whose builtin methods make text or a number of them, which takes no call
//// of those methods as long as they are the ones that would be found

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn dates_as_numbers_and_text_test() {
  assert run(
      "
  const a = new Date(1000), b = new Date(4000), bad = new Date(NaN);
  let c; c = b - a;
  let n = 0; while (a < b && n < 2) n++;
  [b - a, c, +a, a < b, a >= b, b / a, a - 1, 5000 - b, bad - a, a < bad, n, `${a}` === a.toString(),
    a + 1 === a.toString() + '1', String(bad), Object.prototype.toString.call(a)].join()
  ",
    )
    == "'3000,3000,1000,true,false,4,999,1000,NaN,false,2,true,true,Invalid Date,[object Date]'"
}

pub fn objects_and_errors_as_text_test() {
  assert run(
      "
  class Named extends Error { constructor(m) { super(m); this.name = 'Named'; } }
  const tagged = { [Symbol.toStringTag]: 'Tag' };
  [`${{}}`, { a: 1 } + '', String(tagged), `${new TypeError('é')}`, String(new Named('m')), new Error() + '',
    String(Object.assign(new Error('only'), { name: '' })), String(JSON), String(function* () {}()),
    [undefined, null, 1, 'a', true, [], new Date, /x/, () => 1].map((v) => Object.prototype.toString.call(v)).join(' ')].join()
  ",
    )
    == "'[object Object],[object Object],[object Tag],TypeError: é,Named: m,Error,only,[object JSON],[object Generator],[object Undefined] [object Null] [object Number] [object String] [object Boolean] [object Array] [object Date] [object RegExp] [object Function]'"
}

pub fn replaced_methods_are_called_test() {
  assert run(
      "
  const d = new Date(7), e = new Error('m'), o = {}, log = [];
  d.valueOf = () => 50; log.push(d - 1, `${d}` === new Date(7).toString());
  d.toString = () => 'mine'; log.push(d + '!', `${d}`);
  Object.defineProperty(d, Symbol.toPrimitive, { value: (hint) => hint }); log.push(`${d}`, d + '', d * 1);
  const valueOf = Date.prototype.valueOf;
  Date.prototype.valueOf = function () { return 1 + valueOf.call(this); }; log.push(new Date(7) - 0);
  Date.prototype.valueOf = () => ({}); log.push(new Date(7) - 0);
  Date.prototype.valueOf = valueOf;
  Object.defineProperty(e, 'message', { get() { return 'got'; } }); log.push(`${e}`);
  e.name = { toString: () => 'N' }; log.push(`${e}`);
  Object.prototype.toString = () => 'replaced'; log.push(`${o}`);
  Object.prototype[Symbol.toPrimitive] = (hint) => 'by ' + hint; log.push(`${o}`, o + '', String(e));
  log.join()
  ",
    )
    == "'49,true,mine!,mine,string,default,NaN,8,NaN,Error: got,N: got,replaced,by string,by default,by string'"
}

pub fn no_primitive_to_be_had_test() {
  assert run(
      "
  const log = [];
  const t = (f) => { try { log.push(f()); } catch (e) { log.push(e.name); } };
  t(() => `${Object.create(null)}`);
  t(() => ({ toString: 1, valueOf: null }) + '');
  t(() => ({ toString: () => ({}) }) + '');
  t(() => ({ toString: () => ({}) }) - 1);
  t(() => +Object.create(Date.prototype));
  t(() => `${Date.prototype}`);
  t(() => +{ valueOf: () => 4n });
  t(() => new Date(1) - 1n);
  t(() => ({ [Symbol.toPrimitive]: 5 }) + '');
  t(() => Object.create(new Date(3)) - 1);
  log.join()
  ",
    )
    == "'TypeError,TypeError,TypeError,TypeError,TypeError,TypeError,TypeError,TypeError,TypeError,TypeError'"
}

pub fn date_methods_agree_with_the_full_call_test() {
  assert run(
      "
  const names = Object.getOwnPropertyNames(Date.prototype).filter((n) => /^(get|to|value)/.test(n));
  const receivers = [new Date(0), new Date(-1), new Date(1e15 + 1), new Date(NaN), {}, 5, Object.create(new Date(3))];
  const wrong = [];
  function fully(f, self, args) { return Reflect.apply(f, self, { length: args.length, ...args }); }
  const outcome = (f) => { try { return f(); } catch (e) { return e.name + e.message; } };
  for (const r of receivers) for (const name of names) {
    const method = Date.prototype[name], holder = { method };
    const direct = outcome(() => method.call(r)), full = outcome(() => fully(method, r, []));
    if (!Object.is(direct, full)) wrong.push(name);
  }
  names.length + ':' + wrong
  ",
    )
    == "'30:'"
}

pub fn json_parsed_in_a_loop_is_collected_test() {
  assert run(
      "
  let n = 0;
  for (let i = 0; i < 20000; i++) n += JSON.parse('{\"a\":[1,{\"b\":2}]}').a[1].b;
  let message;
  try { JSON.parse('{\"a\":1,}'); } catch (e) { message = e.name; }
  [n, message, JSON.parse('\"é\"'), JSON.parse(' 1 ')].join()
  ",
    )
    == "'40000,SyntaxError,é,1'"
}
