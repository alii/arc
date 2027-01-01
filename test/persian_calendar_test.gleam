// persian leap days that the 33-year rule puts a year too early. the dates are
// the ones Node prints

import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const show =
  "
  const show = day => {
    const d = Temporal.PlainDate.from(day).withCalendar('persian');
    const back = Temporal.PlainDate.from({ calendar: 'persian', year: d.year, month: d.month, day: d.day });
    return [d.year, d.month, d.day, d.daysInMonth, d.daysInYear, d.inLeapYear, back.equals(d)].join();
  };
"

pub fn first_late_leap_day_test() {
  assert eval_string(
      show
      <> "['2124-03-19', '2124-03-20', '2124-03-21', '2125-03-20', '2125-03-21'].map(show).join(' ')",
    )
    == "'1502,12,29,29,365,false,true 1503,1,1,31,366,true,true 1503,1,2,31,366,true,true 1503,12,30,30,366,true,true 1504,1,1,31,365,false,true'"
}

pub fn later_late_leap_day_test() {
  assert eval_string(
      show
      <> "['2652-03-19', '2652-03-20', '2653-03-20', '2653-03-21'].map(show).join(' ')",
    )
    == "'2030,12,29,29,365,false,true 2031,1,1,31,366,true,true 2031,12,30,30,366,true,true 2032,1,1,31,365,false,true'"
}

pub fn leap_day_by_the_rule_test() {
  assert eval_string(
      show
      <> "['2029-03-19', '2029-03-20', '2030-03-20', '2030-03-21'].map(show).join(' ')",
    )
    == "'1407,12,29,29,365,false,true 1408,1,1,31,366,true,true 1408,12,30,30,366,true,true 1409,1,1,31,365,false,true'"
}
