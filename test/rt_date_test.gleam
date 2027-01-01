import arc/engine.{Returned}
import arc/host_hooks.{HostHooks}
import arc/rt/builtins as rt_builtins
import arc/rt/call as rt_call
import arc/rt/types.{
  type Agent, type JsVal, JInt, JNan, KNum, KStr, classify, mk_int, mk_number,
  mk_object, mk_string,
}
import arc/time_zone
import arc/zoneinfo
import gleam/list
import gleam/option.{type Option, Some}
import rt_helpers

fn agent_in(zone: time_zone.TimeZone) -> Agent {
  rt_builtins.new_agent(HostHooks(..rt_helpers.quiet_hooks(), time_zone: zone))
}

fn new_york() -> Agent {
  let assert Some(zone) = zoneinfo.time_zone_named("America/New_York")
  agent_in(zone)
}

fn utc() -> Agent {
  agent_in(time_zone.utc_time_zone())
}

fn ints(ns: List(Int)) -> List(JsVal) {
  list.map(ns, fn(n) { mk_int(n) })
}

fn date_utc(st: Agent, fields: List(Int)) -> Int {
  let #(date, st) = rt_helpers.global(st, "Date")
  let #(v, _) = rt_helpers.call_method(st, date, "UTC", ints(fields))
  let assert KNum(JInt(ms)) = classify(v)
  ms
}

fn new_date(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(date, st) = rt_helpers.global(st, "Date")
  let #(h, st) = rt_call.construct(st, date, args, date)
  #(mk_object(h), st)
}

fn num(st: Agent, d: JsVal, method: String, args: List(JsVal)) -> Int {
  let #(v, _) = rt_helpers.call_method(st, d, method, args)
  let assert KNum(JInt(n)) = classify(v)
  n
}

fn str(st: Agent, d: JsVal, method: String) -> String {
  let #(v, _) = rt_helpers.call_method(st, d, method, [])
  let assert KStr(s) = classify(v)
  s
}

fn parse(st: Agent, s: String) -> types.JsNum {
  let #(date, st) = rt_helpers.global(st, "Date")
  let #(v, _) = rt_helpers.call_method(st, date, "parse", [mk_string(s)])
  let assert KNum(n) = classify(v)
  n
}

pub fn local_getters_follow_zone_test() {
  let st = new_york()
  let winter = date_utc(st, [2021, 0, 15, 17, 0, 0])
  let #(d, st) = new_date(st, ints([winter]))
  assert num(st, d, "getHours", []) == 12
  assert num(st, d, "getUTCHours", []) == 17
  assert num(st, d, "getTimezoneOffset", []) == 300
  assert str(st, d, "toString") == "Fri Jan 15 2021 12:00:00 GMT-0500"
  assert str(st, d, "toISOString") == "2021-01-15T17:00:00.000Z"
  let summer = date_utc(st, [2021, 6, 15, 16, 0, 0])
  let #(d, st) = new_date(st, ints([summer]))
  assert num(st, d, "getHours", []) == 12
  assert num(st, d, "getTimezoneOffset", []) == 240
  assert str(st, d, "toTimeString") == "12:00:00 GMT-0400"
}

pub fn local_setters_follow_zone_test() {
  let st = new_york()
  let winter = date_utc(st, [2021, 0, 15, 17, 0, 0])
  let #(d, st) = new_date(st, ints([winter]))
  assert num(st, d, "setHours", ints([0]))
    == date_utc(st, [2021, 0, 15, 5, 0, 0])
  assert num(st, d, "getDate", []) == 15
  let #(d, st) = new_date(st, ints([2021, 0, 15, 12]))
  assert num(st, d, "getTime", []) == winter
}

pub fn dst_boundary_uses_offset_before_transition_test() {
  let st = new_york()
  // spring forward: 02:30 does not exist, read as est
  let #(d, st) = new_date(st, ints([2021, 2, 14, 2, 30]))
  assert num(st, d, "getHours", []) == 3
  assert num(st, d, "getTime", []) == date_utc(st, [2021, 2, 14, 7, 30])
  // fall back: 01:30 happens twice, first (edt) wins
  let #(d, st) = new_date(st, ints([2021, 10, 7, 1, 30]))
  assert num(st, d, "getTimezoneOffset", []) == 240
  let #(d, st) = new_date(st, ints([2021, 10, 7, 2, 30]))
  assert num(st, d, "getTimezoneOffset", []) == 300
}

pub fn utc_zone_test() {
  let st = utc()
  let t = date_utc(st, [2021, 0, 15, 17, 0, 0])
  let #(d, st) = new_date(st, ints([t]))
  assert num(st, d, "getHours", []) == 17
  assert num(st, d, "getTimezoneOffset", []) == 0
  assert str(st, d, "toString") == "Fri Jan 15 2021 17:00:00 GMT+0000"
  assert str(st, d, "toUTCString") == "Fri, 15 Jan 2021 17:00:00 GMT"
}

pub fn parse_formats_test() {
  let st = new_york()
  assert parse(st, "2021-01-15") == JInt(date_utc(st, [2021, 0, 15]))
  assert parse(st, "2021-01") == JInt(date_utc(st, [2021, 0, 1]))
  assert parse(st, "2021-01-15T12:00")
    == JInt(date_utc(st, [2021, 0, 15, 17, 0]))
  assert parse(st, "2021-01-15T12:00:00.500Z")
    == JInt(date_utc(st, [2021, 0, 15, 12, 0, 0, 500]))
  assert parse(st, "2021-01-15T12:00+02:00")
    == JInt(date_utc(st, [2021, 0, 15, 10, 0]))
  assert parse(st, "+002021-01-15T00:00:00.000Z")
    == JInt(date_utc(st, [2021, 0, 15]))
  assert parse(st, "-000001-01-01T00:00:00Z") == JInt(-62_198_755_200_000)
  assert parse(st, "2021-01-15T24:00:00Z") == JInt(date_utc(st, [2021, 0, 16]))
  assert parse(st, "2021-13-01") == JNan
  assert parse(st, "2021-01-15T25:00Z") == JNan
  assert parse(st, "-000000-01-01T00:00:00Z") == JNan
  assert parse(st, "nonsense") == JNan
}

pub fn parse_own_output_test() {
  let st = new_york()
  let t = date_utc(st, [2021, 0, 15, 17, 5, 9])
  let #(d, st) = new_date(st, ints([t]))
  assert parse(st, str(st, d, "toString")) == JInt(t)
  assert parse(st, str(st, d, "toUTCString")) == JInt(t)
  assert parse(st, str(st, d, "toISOString")) == JInt(t)
}

pub fn parse_other_formats_test() {
  let st = new_york()
  let noon = JInt(date_utc(st, [2021, 0, 15, 17, 0]))
  assert parse(st, "Jan 15 2021 12:00:00") == noon
  assert parse(st, "15 January 2021 12:00 pm") == noon
  assert parse(st, "1/15/2021 12:00") == noon
  assert parse(st, "2021/01/15 12:00") == noon
  assert parse(st, "2021-01-15 12:00:00") == noon
  assert parse(st, "Fri, 15 Jan 2021 17:00:00 GMT") == noon
  assert parse(st, "Fri Jan 15 2021 09:00:00 GMT-0800 (Pacific Standard Time)")
    == noon
  assert parse(st, "2021-01-15 12:00 EST") == noon
  assert parse(st, "2021-01-15T17:00:00.000123Z") == noon
  assert parse(st, "0") == JInt(date_utc(st, [2000, 0, 1, 5]))
  assert parse(st, "2021-02-30") == JInt(date_utc(st, [2021, 2, 2]))
  assert parse(st, "12:00") == JNan
  assert parse(st, "Jan 15 2021 12:00pm") == JNan
  assert parse(st, "Jan 32 2021") == JNan
}

pub fn parse_standard_format_test() {
  let st = utc()
  let day = date_utc(st, [2024, 0, 15])
  let at = fn(ms) { JInt(day + ms) }
  assert parse(st, "2024") == JInt(date_utc(st, [2024, 0, 1]))
  assert parse(st, "2024-01-15T10:20:30.5Z") == at(37_230_500)
  assert parse(st, "2024-01-15T10:20:30.1239999Z") == at(37_230_123)
  assert parse(st, "2024-01-15t10:20z") == at(37_200_000)
  assert parse(st, "2024-01-15T10:20-0130") == at(42_600_000)
  assert parse(st, "2024-01-15T24:00:00.000Z") == at(86_400_000)
  assert parse(st, "+275760-09-13T00:00:00.000Z") == JInt(8_640_000_000_000_000)
  // in range once the offset is off
  assert parse(st, "+275760-09-13T01:00:00+01:00")
    == JInt(8_640_000_000_000_000)
  assert parse(st, "-271821-04-19T23:00:00-01:00")
    == JInt(-8_640_000_000_000_000)
  use text <- list.each([
    "+275760-09-13T00:00:00.001Z", "+999999-01-01", "-000000", "2024-00-15",
    "2024-01-32", "2024-01-15T", "2024-01-15T1:20", "2024-01-15T10",
    "2024-01-15T10:60", "2024-01-15T10:20:60", "2024-01-15T10:20:30.",
    "2024-01-15T24:00:01", "2024-01-15T24:00:00.0001", "2024-01-15T10:20+24:00",
    "2024-01-15T10:20+01:60", "2024-01-15T10:20+1", "2024-01-15T10:20Zulu",
    "2024-01-15T10:20 ", "",
  ])
  assert parse(st, text) == JNan
}

pub fn parse_loose_words_test() {
  let st = utc()
  let day = date_utc(st, [2024, 0, 15])
  let at = fn(ms) { JInt(day + ms) }
  assert parse(st, "15-Jan-2024") == at(0)
  assert parse(st, "Monday (the (first)) JANUARY 15, 24") == at(0)
  assert parse(st, "Jan\u{00A0}15\u{2003}2024") == at(0)
  assert parse(st, "Jan 15 2024 10:20:30.25 PM") == at(80_430_250)
  assert parse(st, "Jan 15 2024 10:: GMT-1:30") == at(41_400_000)
  assert parse(st, "Jan 15 2024 UTC+2") == at(-7_200_000)
  assert parse(st, "2024-01-15 10:20 PDT") == at(62_400_000)
  assert parse(st, "Jan 15 2024\u{0000} and then") == at(0)
  assert parse(st, "73-2") == JInt(date_utc(st, [1973, 1, 1]))
  use text <- list.each([
    "Jan 15 2024 noon", "Jan 15 2024 13:00 PM", "Jan 15 2024 10:20:30:40:50:60",
    "Jan 15 2024)", "Jan 15 2024 -1", "Jan15 2024 x", "x1", "1 2 3 4",
    "Jan 15 2024 10:20,", "Jan 15 2024 10:20 +12345",
  ])
  assert parse(st, text) == JNan
}

pub fn years_of_other_lengths_test() {
  let st = utc()
  let texts = fn(ms) {
    let #(d, st) = new_date(st, [mk_number(JInt(ms))])
    assert parse(st, str(st, d, "toISOString")) == JInt(ms)
    #(str(st, d, "toISOString"), str(st, d, "toUTCString"))
  }
  assert texts(-62_198_755_200_000)
    == #("-000001-01-01T00:00:00.000Z", "Fri, 01 Jan -0001 00:00:00 GMT")
  assert texts(-62_135_596_800_001)
    == #("0000-12-31T23:59:59.999Z", "Sun, 31 Dec 0000 23:59:59 GMT")
  assert texts(253_402_300_800_000)
    == #("+010000-01-01T00:00:00.000Z", "Sat, 01 Jan 10000 00:00:00 GMT")
  assert texts(8_640_000_000_000_000)
    == #("+275760-09-13T00:00:00.000Z", "Sat, 13 Sep 275760 00:00:00 GMT")
  assert texts(-8_640_000_000_000_000)
    == #("-271821-04-20T00:00:00.000Z", "Tue, 20 Apr -271821 00:00:00 GMT")
}

@external(erlang, "arc_time_zone_ffi", "posix_zone")
fn posix_zone(rule: String) -> Option(time_zone.TimeZone)

fn assert_offsets(rule: String, offsets: List(#(List(Int), Int))) -> Nil {
  let assert Some(zone) = posix_zone(rule)
  let st = utc()
  use #(fields, offset) <- list.each(offsets)
  let t = date_utc(st, fields)
  assert time_zone.zone_offset_at_utc_ms(zone, t) == offset
  assert time_zone.zone_offset_at_local_ms(zone, t + offset * 60_000) == offset
}

// what a zone uses after the last change its file lists
pub fn zone_rule_test() {
  assert_offsets("EST5EDT,M3.2.0,M11.1.0", [
    #([2024, 0, 1], -300),
    #([2024, 2, 10, 6, 59], -300),
    #([2024, 2, 10, 7], -240),
    #([2024, 10, 3, 4], -240),
    #([2024, 10, 3, 7], -300),
    #([2024, 11, 31, 23], -300),
  ])
  // summer runs over the new year, and the last sunday can be the fourth
  assert_offsets("NZST-12NZDT,M9.5.0,M4.1.0/3", [
    #([2024, 0, 1], 780),
    #([2024, 3, 7], 720),
    #([2023, 8, 23, 13, 59], 720),
    #([2023, 8, 23, 14], 780),
    #([2023, 11, 31, 12], 780),
  ])
  // days of the year, with and without the leap day
  assert_offsets("AAA0BBB,J60/0,300/0", [
    #([2024, 1, 29, 23], 0),
    #([2024, 2, 1], 60),
    #([2024, 9, 26, 22], 60),
    #([2024, 9, 27], 0),
  ])
}

pub fn setters_take_the_later_fields_test() {
  let st = utc()
  let set = fn(method, args) {
    let #(d, st) = new_date(st, ints([2024, 0, 15, 10, 20, 30, 40]))
    num(st, d, method, ints(args))
  }
  assert set("setMonth", [1, 2, 99])
    == date_utc(st, [2024, 1, 2, 10, 20, 30, 40])
  assert set("setHours", [1, 2, 3, 4, 99])
    == date_utc(st, [2024, 0, 15, 1, 2, 3, 4])
  assert set("setSeconds", [70]) == date_utc(st, [2024, 0, 15, 10, 21, 10, 40])
  assert set("setMonth", [-1]) == date_utc(st, [2023, 11, 15, 10, 20, 30, 40])
  assert set("setYear", [99]) == date_utc(st, [1999, 0, 15, 10, 20, 30, 40])
}

pub fn to_json_calls_changed_methods_test() {
  let assert Ok(#(Returned(value:), _)) =
    engine.eval(
      engine.new(),
      "const log = [];
      const d = new Date(0), show = () => log.push(d.toJSON(), JSON.stringify(d));
      show();
      d.toISOString = function () { log.push('own'); return 1 };
      show();
      delete d.toISOString;
      const iso = Date.prototype.toISOString;
      Date.prototype.toISOString = () => { log.push('iso'); return 'x' };
      Date.prototype.valueOf = () => { log.push('value'); return 1 };
      show();
      Date.prototype.toISOString = iso;
      Date.prototype.valueOf = () => NaN;
      show();
      log.join()",
    )
  assert classify(value)
    == KStr(
      "1970-01-01T00:00:00.000Z,\"1970-01-01T00:00:00.000Z\","
      <> "own,own,1,1,value,iso,value,iso,x,\"x\",,null",
    )
}

pub fn to_locale_fallbacks_test() {
  let st = new_york()
  let t = date_utc(st, [2021, 0, 15, 17, 5, 9])
  let #(d, st) = new_date(st, ints([t]))
  assert str(st, d, "toLocaleString") == "1/15/2021, 12:05:09 PM"
  assert str(st, d, "toLocaleDateString") == "1/15/2021"
  assert str(st, d, "toLocaleTimeString") == "12:05:09 PM"
}

pub fn invalid_date_test() {
  let st = utc()
  let #(d, st) = new_date(st, [mk_number(JNan)])
  assert str(st, d, "toString") == "Invalid Date"
  let #(v, _) = rt_helpers.call_method(st, d, "getHours", [])
  assert classify(v) == KNum(JNan)
}
