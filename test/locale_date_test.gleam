// dates and times written for a locale

import arc/engine.{type Engine, Returned}
import arc/host_hooks.{HostHooks}
import arc/time_zone
import arc/zoneinfo
import gleam/list
import gleam/option.{Some}

fn eval_in(eng: Engine(host), source: String) -> #(String, Engine(host)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn eval(source: String) -> String {
  eval_in(engine.new(), source).0
}

// `d` is a Wednesday afternoon in utc, and `f` writes it
fn format(source: String) -> String {
  eval("var d = new Date(Date.UTC(2026, 2, 4, 15, 5, 9));
     var f = (locale, options, date = d) => new Intl.DateTimeFormat(locale, { timeZone: 'UTC', ...options }).format(date);
     var attempt = (run) => { try { return run() } catch (e) { return e.name } };
     [" <> source <> "].join(' | ')")
}

pub fn locales_test() {
  assert format(
      "...['de', 'ja', 'fr', 'pt-BR', 'en-GB', 'en-US', 'hi'].map(l => d.toLocaleString(l, { timeZone: 'UTC' }))",
    )
    == "'4.3.2026, 15:05:09 | 2026/3/4 15:05:09 | 04/03/2026 15:05:09 | 04/03/2026, 15:05:09 | 04/03/2026, 15:05:09 | 3/4/2026, 3:05:09 PM | 4/3/2026, 3:05:09 pm'"
  assert format(
      "...['de', 'sv', 'en-US'].flatMap(l => [d.toLocaleDateString(l, { timeZone: 'UTC' }), d.toLocaleTimeString(l, { timeZone: 'UTC' })])",
    )
    == "'4.3.2026 | 15:05:09 | 2026-03-04 | 15:05:09 | 3/4/2026 | 3:05:09 PM'"
}

pub fn digits_test() {
  // Persian has its own digits and calendar
  assert format(
      "f('fa'), f('en-u-nu-thai'), f('en', { numberingSystem: 'deva' }), f('fa-u-nu-latn-ca-gregory')",
    )
    == "'۱۴۰۴/۱۲/۱۳ | ๓/๔/๒๐๒๖ | ३/४/२०२६ | 2026/3/4'"
}

pub fn styles_test() {
  assert format(
      "...['full', 'long', 'medium', 'short'].map(dateStyle => f('en', { dateStyle }))",
    )
    == "'Wednesday, March 4, 2026 | March 4, 2026 | Mar 4, 2026 | 3/4/26'"
  assert format(
      "...['full', 'long', 'medium', 'short'].map(timeStyle => f('en', { timeStyle }))",
    )
    == "'3:05:09 PM Coordinated Universal Time | 3:05:09 PM UTC | 3:05:09 PM | 3:05 PM'"
  assert format(
      "f('en', { dateStyle: 'long', timeStyle: 'short' }), f('de', { dateStyle: 'full', timeStyle: 'short' }), f('ja', { dateStyle: 'full' })",
    )
    == "'March 4, 2026 at 3:05 PM | Mittwoch, 4. März 2026 um 15:05 | 2026年3月4日水曜日'"
}

pub fn components_test() {
  assert format(
      "f('fr', { weekday: 'long', day: 'numeric', month: 'long' }), f('es', { month: 'long', year: 'numeric' }),
       f('en', { hour: 'numeric', minute: '2-digit', second: '2-digit', fractionalSecondDigits: 3 }), f('en', { era: 'short' })",
    )
    == "'mercredi 4 mars | marzo de 2026 | 3:05:09.000 PM | 3/4/2026 AD'"
  assert eval(
      "new Intl.DateTimeFormat('de', { timeZone: 'UTC', day: 'numeric', month: 'short' }).formatToParts(0).map(p => p.type + '=' + p.value).join()",
    )
    == "'day=1,literal=. ,month=Jan.'"
}

pub fn calendars_test() {
  assert format(
      "...['japanese', 'hebrew', 'buddhist', 'islamic-umalqura', 'persian', 'roc', 'iso8601'].map(calendar => f('en', { calendar, year: 'numeric', month: 'long', day: 'numeric' }))",
    )
    == "'March 4, 8 Reiwa | 15 Adar 5786 | March 4, 2569 BE | Ramadan 15, 1447 AH | Esfand 13, 1404 AP | March 4, 115 Minguo | 2026 March 4'"
  assert format(
      "f('ja-u-ca-japanese', { dateStyle: 'long' }), f('th'), new Intl.DateTimeFormat('th').resolvedOptions().calendar",
    )
    == "'令和8年3月4日 | 4/3/2569 | buddhist'"
  assert eval(
      "new Intl.DateTimeFormat('zh-u-ca-chinese', { timeZone: 'UTC', dateStyle: 'long' }).formatToParts(0).map(p => p.type).join()",
    )
    == "'relatedYear,yearName,literal,month,day'"
}

pub fn hour_cycles_test() {
  assert format(
      "...['ja', 'ja-JP', 'de', 'en'].map(l => new Intl.DateTimeFormat(l, { hour: 'numeric', hour12: true }).resolvedOptions().hourCycle),
       f('ja', { hour: 'numeric', hour12: true }, Date.UTC(2026, 0, 1, 12)), f('en', { hour: 'numeric', hour12: true }, Date.UTC(2026, 0, 1, 12)),
       f('en', { hour: 'numeric', minute: 'numeric', hour12: false }, Date.UTC(2026, 0, 1, 0, 5)),
       f('en', { timeStyle: 'short', hourCycle: 'h23' }), f('de-u-hc-h12', { timeStyle: 'short' })",
    )
    == "'h11 | h11 | h12 | h12 | 午後0時 | 12 PM | 00:05 | 15:05 | 03:05 PM'"
  assert eval(
      "['en', 'de', 'ja'].map(l => new Intl.DateTimeFormat(l, { hour: 'numeric' }).resolvedOptions().hourCycle).join() + new Intl.DateTimeFormat('en').resolvedOptions().hourCycle",
    )
    == "'h12,h23,h23undefined'"
}

pub fn zone_names_test() {
  let names =
    "...['short', 'long', 'shortOffset', 'longOffset', 'shortGeneric', 'longGeneric'].map(timeZoneName =>
       new Intl.DateTimeFormat('en', { timeZone, timeZoneName }).formatToParts(d).at(-1).value)"
  assert eval(
      "var d = Date.UTC(2026, 6, 4), timeZone = 'America/New_York'; ["
      <> names
      <> "].join(' | ')",
    )
    == "'EDT | Eastern Daylight Time | GMT-4 | GMT-04:00 | ET | Eastern Time'"
  assert eval(
      "var d = Date.UTC(2026, 6, 4), timeZone = '+05:30'; ["
      <> names
      <> "].join(' | ')",
    )
    == "'GMT+5:30 | GMT+05:30 | GMT+5:30 | GMT+05:30 | GMT+5:30 | GMT+05:30'"
  assert format(
      "f('de', { timeZone: 'Europe/Berlin', timeStyle: 'full' }), f('en', { timeZone: 'Etc/GMT+5', timeStyle: 'long' })",
    )
    == "'16:05:09 Mitteleuropäische Normalzeit | 10:05:09 AM GMT-5'"
}

pub fn host_zone_test() {
  let assert Some(time_zone) = zoneinfo.time_zone_named("America/New_York")
  let in_zone = fn(time_zone) {
    engine.new_with_hooks(HostHooks(..host_hooks.default(), time_zone:))
  }
  let source =
    "new Date(Date.UTC(2026, 6, 4, 2)).toLocaleString('en', { dateStyle: 'short', timeStyle: 'long' }) + ' ' + new Intl.DateTimeFormat().resolvedOptions().timeZone"
  assert eval_in(in_zone(time_zone), source).0
    == "'7/3/26, 10:00:00 PM EDT America/New_York'"
  assert eval_in(in_zone(time_zone.utc_time_zone()), source).0
    == "'7/4/26, 2:00:00 AM UTC UTC'"
}

// zones kept local time to the second before they had a standard time
pub fn local_mean_time_test() {
  assert eval(
      "var d = new Date(Date.UTC(1800, 0, 1)), timeZone = 'America/New_York';
       [d.toLocaleString('en', { timeZone }), new Intl.DateTimeFormat('en', { timeZone, timeStyle: 'long' }).format(d)].join(' | ')",
    )
    == "'12/31/1799, 7:03:58 PM | 7:03:58 PM GMT-4:56:02'"
}

pub fn temporal_to_locale_string_test() {
  assert format(
      "Temporal.PlainDate.from('2026-03-04').toLocaleString('de'), Temporal.PlainTime.from('15:05:09').toLocaleString('en'),
       Temporal.PlainDateTime.from('2026-03-04T15:05:09').toLocaleString('en'),
       Temporal.PlainYearMonth.from('2026-03-01[u-ca=gregory]').toLocaleString('en', { month: 'long', year: 'numeric' }),
       Temporal.PlainMonthDay.from('2024-03-04[u-ca=gregory]').toLocaleString('ja', { dateStyle: 'long' }),
       Temporal.Instant.from('2026-03-04T15:05:09Z').toLocaleString('en', { timeZone: 'Asia/Tokyo' }),
       Temporal.ZonedDateTime.from('2026-03-04T15:05:09[America/New_York]').toLocaleString('en')",
    )
    == "'4.3.2026 | 3:05:09 PM | 3/4/2026, 3:05:09 PM | March 2026 | 3月4日 | 3/5/2026, 12:05:09 AM | 3/4/2026, 3:05:09 PM EST'"
}

pub fn temporal_shows_what_it_has_test() {
  assert format(
      // no zone, as it has none
      "Temporal.PlainTime.from('15:05:09').toLocaleString('en', { timeStyle: 'full' }),
       f('en', {}, Temporal.PlainTime.from('15:05:09')), f('en', {}, Temporal.Instant.from('2026-03-04T15:05:09Z')),
       f('en', { dateStyle: 'full', timeStyle: 'short' }, Temporal.PlainDate.from('2026-03-04')),
       f('en', { month: 'long', hour: 'numeric' }, Temporal.PlainDate.from('2026-03-04')),
       Temporal.ZonedDateTime.from('2026-03-04T15:05:09+05:30[+05:30]').toLocaleString('en', { timeStyle: 'long' }),
       Temporal.PlainDate.from('2026-03-04[u-ca=hebrew]').toLocaleString('en-u-ca-hebrew')",
    )
    == "'3:05:09 PM | 3:05:09 PM | 3/4/2026, 3:05:09 PM | Wednesday, March 4, 2026 | March | 3:05:09 PM GMT+5:30 | 15 Adar 5786'"
}

pub fn temporal_errors_test() {
  assert format(
      "...[
         () => Temporal.ZonedDateTime.from('2026-03-04[UTC]').toLocaleString('en', { timeZone: 'UTC' }),
         () => f('en', {}, Temporal.ZonedDateTime.from('2026-03-04[UTC]')),
         () => Temporal.PlainDate.from('2026-03-04').toLocaleString('en', { hour: 'numeric' }),
         () => Temporal.PlainDate.from('2026-03-04').toLocaleString('en', { timeStyle: 'short' }),
         () => Temporal.PlainTime.from('15:05').toLocaleString('en', { dateStyle: 'short' }),
         () => Temporal.PlainDate.from('2026-03-04[u-ca=hebrew]').toLocaleString('en'),
         () => Temporal.PlainYearMonth.from('2026-03').toLocaleString('en'),
         () => Temporal.ZonedDateTime.from('2026-03-04[UTC][u-ca=hebrew]').toLocaleString('en'),
         () => f('en', {}, NaN),
         () => new Date(NaN).toLocaleString('de')].map(attempt)",
    )
    == "'TypeError | TypeError | TypeError | TypeError | TypeError | RangeError | RangeError | RangeError | RangeError | Invalid Date'"
}

pub fn ranges_test() {
  let range = fn(locale, style) { "
     [[2026, 2, 4], [2026, 2, 9], [2026, 4, 9], [2027, 4, 9]].map(to =>
       new Intl.DateTimeFormat('" <> locale <> "', { timeZone: 'UTC', dateStyle: '" <> style <> "' })
         .formatRange(Date.UTC(2026, 2, 4), Date.UTC(...to))).join(' | ')" }
  assert eval(range("en", "medium"))
    == "'Mar 4, 2026 | Mar 4 – 9, 2026 | Mar 4 – May 9, 2026 | Mar 4, 2026 – May 9, 2027'"
  assert eval(range("en", "short"))
    == "'3/4/26 | 3/4/26 – 3/9/26 | 3/4/26 – 5/9/26 | 3/4/26 – 5/9/27'"
  assert eval(range("de", "long"))
    == "'4. März 2026 | 4. März 2026 – 9. März 2026 | 4. März 2026 – 9. Mai 2026 | 4. März 2026 – 9. Mai 2027'"
  assert eval(
      "new Intl.DateTimeFormat('en', { dateStyle: 'medium' }).formatRangeToParts(Temporal.PlainDate.from('2026-03-04'), Temporal.PlainDate.from('2026-03-07'))
         .map(p => p.source + ' ' + p.value).join('/')",
    )
    == "'shared Mar/shared  /startRange 4/shared  – /endRange 7/shared , /shared 2026'"
  assert format(
      "attempt(() => new Intl.DateTimeFormat('en').formatRange(d, Temporal.PlainDate.from('2026-03-07')))",
    )
    == "'TypeError'"
}

fn kept_formatters(eng: Engine(host)) -> Int {
  list.length(engine.agent(eng).store.meta.formatters.dates)
}

pub fn formatters_are_reused_test() {
  let #(_, eng) =
    eval_in(engine.new(), "var d = new Date(0); d.toLocaleDateString('de')")
  assert kept_formatters(eng) == 1
  let #(_, eng) =
    eval_in(
      eng,
      "for (let i = 0; i < 5; i++) d.toLocaleDateString('de'); new Intl.DateTimeFormat('de').format(d)",
    )
  assert kept_formatters(eng) == 1
  let #(text, eng) =
    eval_in(
      eng,
      "for (const l of ['en', 'fr', 'ja', 'ko', 'it', 'nl', 'pl', 'sv', 'fi', 'da']) d.toLocaleDateString(l); d.toLocaleDateString('de', { timeZone: 'UTC' })",
    )
  assert text == "'1.1.1970'"
  assert kept_formatters(eng) == 8
}

pub fn formats_after_a_snapshot_test() {
  let source = "q.format(Date.UTC(2026, 2, 4, 15))"
  let #(before, eng) =
    eval_in(
      engine.new(),
      "var q = new Intl.DateTimeFormat('de', { timeZone: 'Europe/Berlin', calendar: 'hebrew', dateStyle: 'long', timeStyle: 'long' }); "
        <> source,
    )
  assert kept_formatters(eng) == 1
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  assert kept_formatters(eng) == 0
  assert eval_in(eng, source).0 == before
}
