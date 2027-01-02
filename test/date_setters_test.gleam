//// A date's setters, with whole numbers and with all else.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const setters =
  "
  const at = Date.UTC(2024, 1, 29, 13, 14, 15, 16);
  const set = (name, ...args) => {
    const d = new Date(at);
    const r = d['setUTC' + name](...args);
    return Object.is(r, d.getTime()) ? isNaN(r) ? 'invalid' : d.toISOString().slice(0, -1) : 'unlike';
  };
"

pub fn setters_take_whole_numbers_test() {
  assert result(
      setters
      <> "[set('FullYear', 2023), set('FullYear', 2023, 1, 29), set('Month', 14), set('Month', 0, 31),
      set('Date', 0), set('Date', 366), set('Hours', 0, 0, 0, 0), set('Hours', -1), set('Hours', 25, 61),
      set('Minutes', 5, 6, 7), set('Seconds', 90), set('Milliseconds', -1)].join('; ')",
    )
    == "'2023-03-01T13:14:15.016; 2023-03-01T13:14:15.016; 2025-03-29T13:14:15.016; 2024-01-31T13:14:15.016; 2024-01-31T13:14:15.016; 2025-01-31T13:14:15.016; 2024-02-29T00:00:00.000; 2024-02-28T23:14:15.016; 2024-03-01T02:01:15.016; 2024-02-29T13:05:06.007; 2024-02-29T13:15:30.016; 2024-02-29T13:14:14.999'"
}

pub fn setters_ignore_arguments_past_their_own_test() {
  assert result(setters <> "let asked = 0;
      const ask = { valueOf() { asked++; return 1; } };
      [set('Date', 1, 9, 9), set('Hours', 1, 2, 3, 4, 5, 6), set('Milliseconds', 1, 2),
        set('FullYear', 2020, 0, 1, 9), set('Seconds', 1, 2, 3), set('Date', 1, ask), asked].join('; ')") == "'2024-02-01T13:14:15.016; 2024-02-29T01:02:03.004; 2024-02-29T13:14:15.001; 2020-01-01T13:14:15.016; 2024-02-29T13:14:01.002; 2024-02-01T13:14:15.016; 0'"
}

pub fn setters_take_all_else_test() {
  assert result(
      setters
      <> "[set('Date'), set('Date', NaN), set('Hours', 1, undefined), set('Hours', '2', 3.9), set('Date', true),
      set('FullYear', 300000), set('Date', 2 ** 53 - 1), set('Hours', 1e300), set('Month', null)].join('; ')",
    )
    == "'invalid; invalid; invalid; 2024-02-29T02:03:15.016; 2024-02-01T13:14:15.016; invalid; invalid; invalid; 2024-01-29T13:14:15.016'"
}

pub fn a_time_is_set_on_any_date_test() {
  assert result(
      "const d = Object.freeze(new Date(NaN));
      const invalid = [d.setHours(1), d.setDate(1), d.setTime(NaN)].join();
      const back = [d.setTime(5), d.getTime(), d.setTime(8.64e15), d.setTime(8.64e15 + 1), d.getTime()].join();
      class Day extends Date {}
      const own = new Day(0);
      own.setUTCHours(1);
      const year = new Date(NaN).setUTCFullYear(1970, 0, 2);
      let error;
      try { Date.prototype.setHours.call({}, 1); } catch (e) { error = e.name; }
      [invalid, back, own.getTime(), year, error].join('; ')",
    )
    == "'NaN,NaN,NaN; 5,5,8640000000000000,NaN,NaN; 3600000; 86400000; TypeError'"
}
