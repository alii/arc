//// Setting the fields of dates, and dates and other objects as numbers and text.

import arc/engine.{Returned}
import arc/rt/types.{type Agent, type JsVal}
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const log = [];
  const show = v => v instanceof Date ? isNaN(v) ? 'invalid' : v.toISOString().replace('.000Z', '') : typeof v === 'number' ? Number.isNaN(v) ? 'NaN' : new Date(v).toISOString().slice(0, -1) : String(v);
  const attempt = f => { try { return show(f()); } catch (e) { return e.name; } };
  const at = (...f) => new Date(Date.UTC(...f));
"

pub fn each_setter_test() {
  assert result(made <> "
  const starts = [at(2020, 1, 29, 23, 59, 58, 7), at(1969, 11, 31, 1, 2, 3, 4), new Date(NaN)];
  const args = { FullYear: [[2021], [2021, 13], [2019, 1, 29], [99], [1e9]], Month: [[0], [-1], [25, 31]], Date: [[0], [31], [-400], [NaN]], Hours: [[24], [0, 0, 0, 0], [-1, 61, 61, 1001], [5, 6], []],
    Minutes: [[60], [1, 2], [1, 2, 3, 4]], Seconds: [[-1], [30.9, 5]], Milliseconds: [[1000], [-1], [undefined]] };
  const out = [];
  for (const name in args) for (const list of args[name]) for (const start of starts) {
    const d = new Date(start), v = d['setUTC' + name](...list);
    out.push(Object.is(v, d.getTime()) ? show(d) : 'differs');
  }
  out.join(' ')
") == "'2021-03-01T23:59:58.007Z 2021-12-31T01:02:03.004Z 2021-01-01T00:00:00 2022-03-01T23:59:58.007Z 2022-03-03T01:02:03.004Z 2022-02-01T00:00:00 2019-03-01T23:59:58.007Z 2019-03-01T01:02:03.004Z 2019-03-01T00:00:00 0099-03-01T23:59:58.007Z 0099-12-31T01:02:03.004Z 0099-01-01T00:00:00 invalid invalid invalid 2020-01-29T23:59:58.007Z 1969-01-31T01:02:03.004Z invalid 2019-12-29T23:59:58.007Z 1968-12-31T01:02:03.004Z invalid 2022-03-03T23:59:58.007Z 1971-03-03T01:02:03.004Z invalid 2020-01-31T23:59:58.007Z 1969-11-30T01:02:03.004Z invalid 2020-03-02T23:59:58.007Z 1969-12-31T01:02:03.004Z invalid 2018-12-27T23:59:58.007Z 1968-10-26T01:02:03.004Z invalid invalid invalid invalid 2020-03-01T00:59:58.007Z 1970-01-01T00:02:03.004Z invalid 2020-02-29T00:00:00 1969-12-31T00:00:00 invalid 2020-02-29T00:02:02.001Z 1969-12-31T00:02:02.001Z invalid 2020-02-29T05:06:58.007Z 1969-12-31T05:06:03.004Z invalid invalid invalid invalid 2020-03-01T00:00:58.007Z 1969-12-31T02:00:03.004Z invalid 2020-02-29T23:01:02.007Z 1969-12-31T01:01:02.004Z invalid 2020-02-29T23:01:02.003Z 1969-12-31T01:01:02.003Z invalid 2020-02-29T23:58:59.007Z 1969-12-31T01:01:59.004Z invalid 2020-02-29T23:59:30.005Z 1969-12-31T01:02:30.005Z invalid 2020-02-29T23:59:59 1969-12-31T01:02:04 invalid 2020-02-29T23:59:57.999Z 1969-12-31T01:02:02.999Z invalid invalid invalid invalid'"
}

pub fn years_and_limits_test() {
  assert result(made <> "
  const d = at(2000, 1, 29), out = [];
  for (const y of [99, 100, 1999, NaN, 96]) { d.setYear(y); out.push(show(d)); }
  const end = new Date(8.64e15);
  out.push(show(end.setMilliseconds(1)), show(end), show(new Date(-8.64e15).setHours(-1)), show(Date.UTC(275760, 8, 13)), show(Date.UTC(275760, 8, 13, 0, 0, 0, 1)),
    show(Date.UTC(99, 0)), show(Date.UTC(2020)), show(Date.UTC(1970, 0, 1, 1e9)), show(Date.UTC()), show(Date.UTC(2020, 5, 1, 1, 1, 1, 1, NaN)), show(Date.UTC(2020, NaN)));
  out.join(' ')
") == "'1999-03-01T00:00:00 0100-03-01T00:00:00 1999-03-01T00:00:00 invalid 1996-01-01T00:00:00 NaN invalid NaN +275760-09-13T00:00:00.000 NaN 1999-01-01T00:00:00.000 2020-01-01T00:00:00.000 +116049-06-16T16:00:00.000 NaN 2020-06-01T01:01:01.001 NaN'"
}

pub fn as_numbers_and_text_test() {
  assert result(made <> "
  const a = at(2020, 0, 2), b = at(2020, 0, 1), own = Object.assign(at(2020, 0, 1), { valueOf() { log.push('own'); return 3; } });
  class Hint extends Date { [Symbol.toPrimitive](hint) { log.push(hint); return 4; } }
  [a - b, a > b, a <= b, a / 2 === a.getTime() / 2, +a === a.getTime(), a * 1 - b, (a + b).slice(0, 15), `${a}` === a.toString(), a + 1 === a + '1', own - 1, own < 4, +new Hint(0), new Hint(0) + 1, `${new Hint(0)}`,
    new Date(NaN) - 1, attempt(() => Object.create(a) - 1), {} + '', [1, 2] + 1, new TypeError('m') + '', { toString() { return 'x' } } + 'y', { valueOf() { return 2 } } * 3, log].join(' ')
") == "'86400000 true false true true 86400000 Thu Jan 02 2020 true true 2 true 4 5 4 NaN TypeError [object Object] 1,21 TypeError: m xy 6 own,own,number,default,string'"
}

pub fn a_replaced_method_test() {
  assert result(made <> "
  const a = at(2020, 0, 2), out = [], value = Date.prototype.valueOf, text = Date.prototype.toString, prim = Object.getOwnPropertyDescriptor(Date.prototype, Symbol.toPrimitive);
  const sub = () => a - 0;
  out.push(sub() === a.getTime());
  Date.prototype.valueOf = () => 7; out.push(sub()); Date.prototype.valueOf = undefined; out.push(sub()); Date.prototype.valueOf = value;
  Date.prototype.toString = () => 'day'; out.push(a + '', `${a}`, String(a)); Date.prototype.toString = text;
  delete Date.prototype[Symbol.toPrimitive]; out.push(typeof (a + 1)); Object.defineProperty(Date.prototype, Symbol.toPrimitive, prim);
  out.push(typeof (a + 1), sub() === a.getTime()); out.join(' ')
") == "'true 7 NaN day day day number string true'"
}

// Node converts the arguments first, where the spec reads the time before that
pub fn an_argument_that_sets_the_date_test() {
  assert result(
      "const out = [], noon = Date.UTC(2020, 0, 1, 12);
      for (const start of [0, NaN]) for (const name of ['setUTCFullYear', 'setUTCDate', 'setUTCMinutes']) for (const value of [5, NaN]) {
        const d = new Date(start), v = d[name]({ valueOf() { d.setTime(noon); return value } });
        out.push(isNaN(d) ? v + ' invalid' : isNaN(v) + d.toISOString())
      }
      out.join(' ')",
    )
    == "'false0005-01-01T00:00:00.000Z NaN invalid false1970-01-05T00:00:00.000Z NaN invalid false1970-01-01T00:05:00.000Z NaN invalid false0005-01-01T00:00:00.000Z NaN invalid true2020-01-01T12:00:00.000Z true2020-01-01T12:00:00.000Z true2020-01-01T12:00:00.000Z true2020-01-01T12:00:00.000Z'"
}

@external(erlang, "arc_rt_to_primitive_ffi", "date_number")
fn date_number(st: Agent, value: JsVal) -> Dynamic

// it answers miss when it doesn't know the builtins, and then all is right but slow
pub fn dates_are_numbers_without_a_call_test() {
  let assert Ok(#(Returned(date), eng)) =
    engine.eval(engine.new(), "new Date(5)")
  assert decode.run(date_number(engine.agent(eng), date), decode.int) == Ok(5)
}
