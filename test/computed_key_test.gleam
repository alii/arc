import arc/engine

fn value_of(source: String) -> String {
  let assert Ok(#(engine.Returned(value:), engine)) =
    engine.eval(engine.new(), source)
  engine.inspect(engine, value)
}

/// a number and the text that it is written as name the same property
pub fn numbers_are_the_names_they_are_written_as_test() {
  assert value_of(
      "const numbers = [0, -0, 1, -1, 1.5, -1.5, 1e21, 1e-7, NaN, Infinity, -Infinity,
         4294967294, 4294967295, 4294967296, -4294967296, 2 ** 53, 123456789012345680000];
       const wrong = [];
       for (const make of [() => ({}), () => ({ a: 1 }), () => [], () => Object.create(null),
                           () => (function () { return arguments })(), () => function () {}])
         for (const n of numbers) {
           const o = make(), p = make();
           o[n] = 'v';
           p[String(n)] = 'v';
           if (o[String(n)] !== 'v' || p[n] !== 'v' || !(n in o) || !(String(n) in o)
               || Object.keys(o).join() !== Object.keys(p).join() || o.length !== p.length)
             wrong.push(make + ' ' + n);
           delete o[n];
           if (o[n] !== undefined || n in o) wrong.push('delete ' + make + ' ' + n);
         }
       wrong.join()",
    )
    == "''"
}

pub fn texts_that_only_look_like_an_index_are_names_test() {
  assert value_of(
      "const texts = ['0', '00', '01', '1e3', '-0', '-1', '1.0', '1_0', '+1', ' 1', '1 ', '',
         '0x1', '9', '9a', '1234567', '12345678', '0123456789', '4294967294', '4294967295',
         '9999999999', '99999999999', '1é', 'é', '123456\\0', '\\u0031'];
       const o = {}, a = [];
       for (const t of texts) { o[t] = t; a[t] = t }
       const same = (x) => texts.every((t) => x[t] === t && Object.hasOwn(x, t));
       [same(o), same(a), a.length, Object.keys(o).slice(0, 7)].join('|')",
    )
    == "'true|true|4294967295|0,1,9,1234567,12345678,4294967294,00'"
}

pub fn what_is_missing_is_looked_for_in_the_prototypes_test() {
  assert value_of(
      "const o = { a: 1 }, out = [o[3], o[-1], o[1.5]];
       Object.prototype[3] = 'three';
       Object.prototype[-1] = 'minus';
       out.push(o[3], o[-1], [][3], [][-1]);
       delete Object.prototype[3];
       delete Object.prototype[-1];
       Object.defineProperty(Object.prototype, 1.5, { get() { return this.a }, configurable: true });
       out.push(o[1.5]);
       delete Object.prototype[1.5];
       const p = Object.create(new Proxy({}, { get: (t, k) => typeof k + k }));
       p.x = 1;
       out.push(p[2], p[-2], Object.create(new String('abc'))[1], Object.create([7, 8])[1]);
       out.join('|')",
    )
    == "'|||three|minus|three|minus|1|string2|string-2|b|8'"
}
