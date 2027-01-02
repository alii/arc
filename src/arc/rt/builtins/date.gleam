import arc/bytecode/key
import arc/bytecode/names
import arc/internal/gregorian.{
  type CivilDate, CivilDate, civil_from_days, days_from_civil, weekday_from_days,
}
import arc/internal/int_math.{floor_div, floor_mod}
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/builtins/realm_ops
import arc/rt/call as rt_call
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type DateNative, type Handle, type JsNum,
  type JsVal, DateConstructor, DateN, DateNow, DateObj, DateParse,
  DatePrototypeGetDate, DatePrototypeGetDay, DatePrototypeGetFullYear,
  DatePrototypeGetHours, DatePrototypeGetMilliseconds, DatePrototypeGetMinutes,
  DatePrototypeGetMonth, DatePrototypeGetSeconds, DatePrototypeGetTime,
  DatePrototypeGetTimezoneOffset, DatePrototypeGetUTCDate,
  DatePrototypeGetUTCDay, DatePrototypeGetUTCFullYear, DatePrototypeGetUTCHours,
  DatePrototypeGetUTCMilliseconds, DatePrototypeGetUTCMinutes,
  DatePrototypeGetUTCMonth, DatePrototypeGetUTCSeconds, DatePrototypeGetYear,
  DatePrototypeSetDate, DatePrototypeSetFullYear, DatePrototypeSetHours,
  DatePrototypeSetMilliseconds, DatePrototypeSetMinutes, DatePrototypeSetMonth,
  DatePrototypeSetSeconds, DatePrototypeSetTime, DatePrototypeSetUTCDate,
  DatePrototypeSetUTCFullYear, DatePrototypeSetUTCHours,
  DatePrototypeSetUTCMilliseconds, DatePrototypeSetUTCMinutes,
  DatePrototypeSetUTCMonth, DatePrototypeSetUTCSeconds, DatePrototypeSetYear,
  DatePrototypeSymbolToPrimitive, DatePrototypeToDateString,
  DatePrototypeToISOString, DatePrototypeToJSON, DatePrototypeToLocaleDateString,
  DatePrototypeToLocaleString, DatePrototypeToLocaleTimeString,
  DatePrototypeToString, DatePrototypeToTimeString, DatePrototypeToUTCString,
  DatePrototypeValueOf, DateUTC, HintDefault, HintNumber, HintString, JFloat,
  JInt, JNan, JNegInf, JPosInf, KHandle, KNull, KNum, KStr, KUndef, classify,
  mk_int, mk_null, mk_number, mk_object, mk_string,
}
import arc/rt/val as rt_val
import arc/time_zone.{
  type TimeZone, utc_time_zone, zone_offset_at_local_ms, zone_offset_at_utc_ms,
}
import gleam/int
import gleam/option.{type Option, None, Some}

pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
) -> #(BuiltinPair, Agent) {
  let #(statics, st) =
    common.alloc_methods(st, fn_proto, [
      #("now", DateN(DateNow), 0),
      #("parse", DateN(DateParse), 1),
      #("UTC", DateN(DateUTC), 7),
    ])

  let #(proto_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("valueOf", DateN(DatePrototypeValueOf), 0),
      #("getTime", DateN(DatePrototypeGetTime), 0),
      #("getTimezoneOffset", DateN(DatePrototypeGetTimezoneOffset), 0),
      #("getFullYear", DateN(DatePrototypeGetFullYear), 0),
      #("getUTCFullYear", DateN(DatePrototypeGetUTCFullYear), 0),
      #("getMonth", DateN(DatePrototypeGetMonth), 0),
      #("getUTCMonth", DateN(DatePrototypeGetUTCMonth), 0),
      #("getDate", DateN(DatePrototypeGetDate), 0),
      #("getUTCDate", DateN(DatePrototypeGetUTCDate), 0),
      #("getDay", DateN(DatePrototypeGetDay), 0),
      #("getUTCDay", DateN(DatePrototypeGetUTCDay), 0),
      #("getHours", DateN(DatePrototypeGetHours), 0),
      #("getUTCHours", DateN(DatePrototypeGetUTCHours), 0),
      #("getMinutes", DateN(DatePrototypeGetMinutes), 0),
      #("getUTCMinutes", DateN(DatePrototypeGetUTCMinutes), 0),
      #("getSeconds", DateN(DatePrototypeGetSeconds), 0),
      #("getUTCSeconds", DateN(DatePrototypeGetUTCSeconds), 0),
      #("getMilliseconds", DateN(DatePrototypeGetMilliseconds), 0),
      #("getUTCMilliseconds", DateN(DatePrototypeGetUTCMilliseconds), 0),
      #("setTime", DateN(DatePrototypeSetTime), 1),
      #("setMilliseconds", DateN(DatePrototypeSetMilliseconds), 1),
      #("setUTCMilliseconds", DateN(DatePrototypeSetUTCMilliseconds), 1),
      #("setSeconds", DateN(DatePrototypeSetSeconds), 2),
      #("setUTCSeconds", DateN(DatePrototypeSetUTCSeconds), 2),
      #("setMinutes", DateN(DatePrototypeSetMinutes), 3),
      #("setUTCMinutes", DateN(DatePrototypeSetUTCMinutes), 3),
      #("setHours", DateN(DatePrototypeSetHours), 4),
      #("setUTCHours", DateN(DatePrototypeSetUTCHours), 4),
      #("setDate", DateN(DatePrototypeSetDate), 1),
      #("setUTCDate", DateN(DatePrototypeSetUTCDate), 1),
      #("setMonth", DateN(DatePrototypeSetMonth), 2),
      #("setUTCMonth", DateN(DatePrototypeSetUTCMonth), 2),
      #("setFullYear", DateN(DatePrototypeSetFullYear), 3),
      #("setUTCFullYear", DateN(DatePrototypeSetUTCFullYear), 3),
      #("getYear", DateN(DatePrototypeGetYear), 0),
      #("setYear", DateN(DatePrototypeSetYear), 1),
      #("toString", DateN(DatePrototypeToString), 0),
      #("toDateString", DateN(DatePrototypeToDateString), 0),
      #("toTimeString", DateN(DatePrototypeToTimeString), 0),
      #("toISOString", DateN(DatePrototypeToISOString), 0),
      #("toUTCString", DateN(DatePrototypeToUTCString), 0),
      #("toGMTString", DateN(DatePrototypeToUTCString), 0),
      #("toLocaleString", DateN(DatePrototypeToLocaleString), 0),
      #("toLocaleDateString", DateN(DatePrototypeToLocaleDateString), 0),
      #("toLocaleTimeString", DateN(DatePrototypeToLocaleTimeString), 0),
      #("toJSON", DateN(DatePrototypeToJSON), 1),
    ])

  let #(bt, st) =
    common.init_type(
      st,
      object_proto,
      fn_proto,
      proto_methods,
      fn(_) { DateN(DateConstructor) },
      "Date",
      7,
      statics,
    )

  let #(to_prim_h, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      DateN(DatePrototypeSymbolToPrimitive),
      "[Symbol.toPrimitive]",
      1,
    )
  let #(prop, st) = rt_store.frozen_property(st, mk_object(to_prim_h))
  let st =
    common.add_symbol_property(
      st,
      bt.prototype,
      names.symbol_to_primitive,
      common.make_configurable(prop),
    )

  #(bt, st)
}

pub fn dispatch(
  st: Agent,
  native: DateNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let zone = st.store.meta.hooks.time_zone
  case native {
    DateConstructor -> #(mk_string(text_in(zone, now_ms(st), local_text)), st)
    DateNow -> #(mk_int(now_ms(st)), st)
    DateParse -> date_parse(st, args, zone)
    DateUTC -> date_utc(st, args)
    DatePrototypeSetTime -> date_set_time(st, this, native, args)
    DatePrototypeSetYear -> date_set_year(st, this, native, args, zone)
    DatePrototypeToJSON -> date_to_json(st, this)
    DatePrototypeSymbolToPrimitive -> date_to_primitive(st, this, args)
    _ ->
      case setter(native), plain_answer(st, native, this) {
        Some(setter), _ -> set_fields(st, this, native, args, setter)
        None, Some(answer) -> #(answer, st)
        None, None -> #(answer_of_invalid(st, native, this), st)
      }
  }
}

// a setter's first field, counting from the year, and whether it goes by utc
type Setter {
  Setter(from: Int, utc: Bool)
}

fn setter(native: DateNative) -> Option(Setter) {
  case native {
    DatePrototypeSetFullYear -> Some(Setter(from: 0, utc: False))
    DatePrototypeSetUTCFullYear -> Some(Setter(from: 0, utc: True))
    DatePrototypeSetMonth -> Some(Setter(from: 1, utc: False))
    DatePrototypeSetUTCMonth -> Some(Setter(from: 1, utc: True))
    DatePrototypeSetDate -> Some(Setter(from: 2, utc: False))
    DatePrototypeSetUTCDate -> Some(Setter(from: 2, utc: True))
    DatePrototypeSetHours -> Some(Setter(from: 3, utc: False))
    DatePrototypeSetUTCHours -> Some(Setter(from: 3, utc: True))
    DatePrototypeSetMinutes -> Some(Setter(from: 4, utc: False))
    DatePrototypeSetUTCMinutes -> Some(Setter(from: 4, utc: True))
    DatePrototypeSetSeconds -> Some(Setter(from: 5, utc: False))
    DatePrototypeSetUTCSeconds -> Some(Setter(from: 5, utc: True))
    DatePrototypeSetMilliseconds -> Some(Setter(from: 6, utc: False))
    DatePrototypeSetUTCMilliseconds -> Some(Setter(from: 6, utc: True))
    _ -> None
  }
}

fn zone_of(st: Agent, setter: Setter) -> TimeZone {
  case setter.utc {
    True -> utc_time_zone()
    False -> st.store.meta.hooks.time_zone
  }
}

/// the time a setter changes this one to, when its arguments are all whole numbers.
/// called by name from arc_rt_date_set_ffi
pub fn with_ints(
  st: Agent,
  native: DateNative,
  t: Int,
  args: List(Int),
) -> Option(JsNum) {
  case native, args {
    DatePrototypeSetTime, [t, ..] -> Some(clip(t))
    _, [_, ..] -> {
      use setter <- option.map(setter(native))
      with_fields(t, setter.from, args, zone_of(st, setter))
    }
    _, [] -> None
  }
}

/// what a method that reads a valid date gives, or None
pub fn plain_answer(
  st: Agent,
  native: DateNative,
  this: JsVal,
) -> Option(JsVal) {
  case this_time_value(st, this) {
    Some(#(_, JInt(t))) ->
      read_by(native, t, st.store.meta.hooks.time_zone, utc_time_zone())
    _ -> None
  }
}

fn read_by(
  native: DateNative,
  t: Int,
  zone: TimeZone,
  utc: TimeZone,
) -> Option(JsVal) {
  case native {
    DatePrototypeValueOf | DatePrototypeGetTime -> Some(mk_int(t))
    DatePrototypeGetTimezoneOffset ->
      Some(mk_int(0 - zone_offset_at_utc_ms(zone, t)))
    DatePrototypeGetFullYear -> field(t, zone, year)
    DatePrototypeGetUTCFullYear -> field(t, utc, year)
    DatePrototypeGetMonth -> field(t, zone, month)
    DatePrototypeGetUTCMonth -> field(t, utc, month)
    DatePrototypeGetDate -> field(t, zone, day)
    DatePrototypeGetUTCDate -> field(t, utc, day)
    DatePrototypeGetDay -> field(t, zone, weekday)
    DatePrototypeGetUTCDay -> field(t, utc, weekday)
    DatePrototypeGetHours -> field(t, zone, hours)
    DatePrototypeGetUTCHours -> field(t, utc, hours)
    DatePrototypeGetMinutes -> field(t, zone, minutes)
    DatePrototypeGetUTCMinutes -> field(t, utc, minutes)
    DatePrototypeGetSeconds -> field(t, zone, seconds)
    DatePrototypeGetUTCSeconds -> field(t, utc, seconds)
    DatePrototypeGetMilliseconds -> field(t, zone, ms)
    DatePrototypeGetUTCMilliseconds -> field(t, utc, ms)
    DatePrototypeGetYear -> field(t, zone, years_since_1900)
    DatePrototypeToString -> text(t, zone, local_text)
    DatePrototypeToDateString -> text(t, zone, date_text)
    DatePrototypeToTimeString -> text(t, zone, clock_text)
    DatePrototypeToISOString -> Some(mk_string(iso_text(t)))
    DatePrototypeToUTCString -> text(t, utc, utc_text)
    DatePrototypeToLocaleString -> text(t, zone, locale_text)
    DatePrototypeToLocaleDateString -> text(t, zone, locale_date_text)
    DatePrototypeToLocaleTimeString -> text(t, zone, locale_clock_text)
    _ -> None
  }
}

fn field(t: Int, zone: TimeZone, of: fn(Int) -> Int) -> Option(JsVal) {
  Some(mk_int(of(local_time(t, zone))))
}

fn text(t: Int, zone: TimeZone, format: Format) -> Option(JsVal) {
  Some(mk_string(text_in(zone, t, format)))
}

// what those methods give for an invalid date. throws if `this` is no date
fn answer_of_invalid(st: Agent, native: DateNative, this: JsVal) -> JsVal {
  let #(_, _) = time_value(st, this, native)
  case native {
    DatePrototypeToISOString ->
      rt_val.throw_range_error(st, "Invalid time value")
    DatePrototypeToString
    | DatePrototypeToDateString
    | DatePrototypeToTimeString
    | DatePrototypeToUTCString
    | DatePrototypeToLocaleString
    | DatePrototypeToLocaleDateString
    | DatePrototypeToLocaleTimeString -> mk_string("Invalid Date")
    _ -> mk_number(JNan)
  }
}

pub fn dispatch_construct(
  st: Agent,
  native: DateNative,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case native {
    DateConstructor -> date_constructor(st, args, new_target)
    _ -> rt_val.throw_type_error(st, "not a constructor")
  }
}

fn method_name(native: DateNative) -> String {
  case native {
    DateConstructor -> "constructor"
    DateNow -> "now"
    DateParse -> "parse"
    DateUTC -> "UTC"
    DatePrototypeValueOf -> "valueOf"
    DatePrototypeGetTime -> "getTime"
    DatePrototypeGetTimezoneOffset -> "getTimezoneOffset"
    DatePrototypeGetFullYear -> "getFullYear"
    DatePrototypeGetUTCFullYear -> "getUTCFullYear"
    DatePrototypeGetMonth -> "getMonth"
    DatePrototypeGetUTCMonth -> "getUTCMonth"
    DatePrototypeGetDate -> "getDate"
    DatePrototypeGetUTCDate -> "getUTCDate"
    DatePrototypeGetDay -> "getDay"
    DatePrototypeGetUTCDay -> "getUTCDay"
    DatePrototypeGetHours -> "getHours"
    DatePrototypeGetUTCHours -> "getUTCHours"
    DatePrototypeGetMinutes -> "getMinutes"
    DatePrototypeGetUTCMinutes -> "getUTCMinutes"
    DatePrototypeGetSeconds -> "getSeconds"
    DatePrototypeGetUTCSeconds -> "getUTCSeconds"
    DatePrototypeGetMilliseconds -> "getMilliseconds"
    DatePrototypeGetUTCMilliseconds -> "getUTCMilliseconds"
    DatePrototypeSetTime -> "setTime"
    DatePrototypeSetMilliseconds -> "setMilliseconds"
    DatePrototypeSetUTCMilliseconds -> "setUTCMilliseconds"
    DatePrototypeSetSeconds -> "setSeconds"
    DatePrototypeSetUTCSeconds -> "setUTCSeconds"
    DatePrototypeSetMinutes -> "setMinutes"
    DatePrototypeSetUTCMinutes -> "setUTCMinutes"
    DatePrototypeSetHours -> "setHours"
    DatePrototypeSetUTCHours -> "setUTCHours"
    DatePrototypeSetDate -> "setDate"
    DatePrototypeSetUTCDate -> "setUTCDate"
    DatePrototypeSetMonth -> "setMonth"
    DatePrototypeSetUTCMonth -> "setUTCMonth"
    DatePrototypeSetFullYear -> "setFullYear"
    DatePrototypeSetUTCFullYear -> "setUTCFullYear"
    DatePrototypeGetYear -> "getYear"
    DatePrototypeSetYear -> "setYear"
    DatePrototypeToString -> "toString"
    DatePrototypeToDateString -> "toDateString"
    DatePrototypeToTimeString -> "toTimeString"
    DatePrototypeToISOString -> "toISOString"
    DatePrototypeToUTCString -> "toUTCString"
    DatePrototypeToLocaleString -> "toLocaleString"
    DatePrototypeToLocaleDateString -> "toLocaleDateString"
    DatePrototypeToLocaleTimeString -> "toLocaleTimeString"
    DatePrototypeToJSON -> "toJSON"
    DatePrototypeSymbolToPrimitive -> "[Symbol.toPrimitive]"
  }
}

const ms_per_minute = 60_000

const ms_per_day = 86_400_000

const max_time_value = 8_640_000_000_000_000

const min_time_value = -8_640_000_000_000_000

fn finite_int(n: JsNum) -> Option(Int) {
  case n {
    JInt(i) -> Some(i)
    JFloat(f) -> Some(rt_val.float_to_int(f))
    JNan | JPosInf | JNegInf -> None
  }
}

// §21.4.1.31 timeclip
fn time_clip(n: JsNum) -> JsNum {
  case n {
    JInt(t) if t >= min_time_value && t <= max_time_value -> n
    // the playground's integers end at 256 bits, so look at the size first
    JFloat(f) if f >=. -8.64e15 && f <=. 8.64e15 -> JInt(rt_val.float_to_int(f))
    JInt(_) | JFloat(_) | JNan | JPosInf | JNegInf -> JNan
  }
}

fn clip(t: Int) -> JsNum {
  case t >= min_time_value && t <= max_time_value {
    True -> JInt(t)
    False -> JNan
  }
}

// §21.4.1.25 localtime
fn local_time(t: Int, zone: TimeZone) -> Int {
  t + zone_offset_at_utc_ms(zone, t) * ms_per_minute
}

// §21.4.1.26 utc, clipped. No zone is a whole day off, so a local time past
// that is out of range without asking
fn from_local_time(local: Int, zone: TimeZone) -> JsNum {
  case int.absolute_value(local) > max_time_value + ms_per_day {
    True -> JNan
    False -> clip(local - zone_offset_at_local_ms(zone, local) * ms_per_minute)
  }
}

// the fields of a time value, already in the zone they are for

fn civil_date(t: Int) -> CivilDate {
  civil_from_days(floor_div(t, ms_per_day))
}

fn year(t: Int) -> Int {
  civil_date(t).year
}

fn years_since_1900(t: Int) -> Int {
  civil_date(t).year - 1900
}

fn month(t: Int) -> Int {
  civil_date(t).month - 1
}

fn day(t: Int) -> Int {
  civil_date(t).day
}

fn weekday(t: Int) -> Int {
  weekday_from_days(floor_div(t, ms_per_day))
}

fn hours(t: Int) -> Int {
  floor_mod(t, ms_per_day) / 3_600_000
}

fn minutes(t: Int) -> Int {
  floor_mod(t, 3_600_000) / ms_per_minute
}

fn seconds(t: Int) -> Int {
  floor_mod(t, ms_per_minute) / 1000
}

fn ms(t: Int) -> Int {
  floor_mod(t, 1000)
}

// §21.4.1.28-29 makeday and makedate in int math, of a month from 0 and the ms in
// the day
fn make_date(
  year: Int,
  month: Int,
  day: Int,
  time: Int,
  zone: TimeZone,
) -> JsNum {
  let year = year + floor_div(month, 12)
  // years outside this can never be in range
  case year < -285_426 || year > 285_426 {
    True -> JNan
    False -> {
      let days = days_from_civil(year, floor_mod(month, 12) + 1, 1) + day - 1
      from_local_time(days * ms_per_day + time, zone)
    }
  }
}

// the fields a setter starts from are counted from 0: year, month, day, hours,
// minutes, seconds and ms

// a local time with its year, month or day and those that follow set
fn with_date(
  local: Int,
  from index: Int,
  set given: List(Int),
  zone zone: TimeZone,
) -> JsNum {
  let days = floor_div(local, ms_per_day)
  let time = local - days * ms_per_day
  let CivilDate(year:, month:, day:) = civil_from_days(days)
  case index, given {
    0, [year] -> make_date(year, month - 1, day, time, zone)
    0, [year, month] -> make_date(year, month, day, time, zone)
    0, [year, month, day, ..] -> make_date(year, month, day, time, zone)
    1, [month] -> make_date(year, month, day, time, zone)
    1, [month, day, ..] -> make_date(year, month, day, time, zone)
    _, [new, ..] -> from_local_time(local + { new - day } * ms_per_day, zone)
    _, [] -> from_local_time(local, zone)
  }
}

// a local time with its hours, minutes, seconds or ms and those that follow set
fn with_clock(local: Int, from index: Int, set given: List(Int)) -> Int {
  let changing = floor_mod(local, unit_ms(index - 1))
  local - changing + clock(changing, index, given)
}

// §21.4.1.27 maketime, where `left` is the ms since the field before the index
fn clock(left: Int, index: Int, given: List(Int)) -> Int {
  case given {
    [hours, minutes, seconds, ms, ..] if index == 3 ->
      { { hours * 60 + minutes } * 60 + seconds } * 1000 + ms
    [new, ..given] if index < 7 -> {
      let unit = unit_ms(index)
      new * unit + clock(left % unit, index + 1, given)
    }
    _ -> left
  }
}

fn unit_ms(index: Int) -> Int {
  case index {
    2 -> ms_per_day
    3 -> 3_600_000
    4 -> ms_per_minute
    5 -> 1000
    _ -> 1
  }
}

// every argument is converted, even after one that is not finite. None if any
// isn't
fn args_to_ints(
  st: Agent,
  args: List(JsVal),
  at_most: Int,
) -> #(Option(List(Int)), Agent) {
  case args {
    [arg, ..rest] if at_most > 0 -> {
      let #(n, st) = rt_val.to_number(st, arg)
      let #(ints, st) = args_to_ints(st, rest, at_most - 1)
      case finite_int(n), ints {
        Some(n), Some(ints) -> #(Some([n, ..ints]), st)
        _, _ -> #(None, st)
      }
    }
    _ -> #(Some([]), st)
  }
}

fn full_year(year: Int) -> Int {
  case year >= 0 && year <= 99 {
    True -> 1900 + year
    False -> year
  }
}

fn args_to_time_value(
  st: Agent,
  args: List(JsVal),
  zone: TimeZone,
) -> #(JsNum, Agent) {
  let #(given, st) = args_to_ints(st, args, 7)
  case given {
    Some([year]) -> #(make_date(full_year(year), 0, 1, 0, zone), st)
    Some([year, month]) -> #(make_date(full_year(year), month, 1, 0, zone), st)
    Some([year, month, day, ..given]) -> {
      let time = clock(0, 3, given)
      #(make_date(full_year(year), month, day, time, zone), st)
    }
    Some([]) | None -> #(JNan, st)
  }
}

fn this_time_value(st: Agent, this: JsVal) -> Option(#(Handle, JsNum)) {
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        types.SObject(kind: DateObj(ms:), ..) -> Some(#(h, ms))
        _ -> None
      }
    _ -> None
  }
}

fn time_value(st: Agent, this: JsVal, method: DateNative) -> #(Handle, JsNum) {
  case this_time_value(st, this) {
    Some(found) -> found
    None ->
      rt_val.throw_type_error(
        st,
        "Date.prototype."
          <> method_name(method)
          <> " called on incompatible receiver",
      )
  }
}

fn set_time_value(st: Agent, h: Handle, tv: JsNum) -> #(JsVal, Agent) {
  let st = {
    use cell <- rt_store.cell_update(st, h)
    let assert types.SObject(kind: DateObj(_), ..) as obj = cell
      as "date: cell is not a Date object"
    types.SObject(..obj, kind: DateObj(ms: tv))
  }
  #(mk_number(tv), st)
}

fn date_constructor(
  st: Agent,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  let zone = st.store.meta.hooks.time_zone
  let #(tv, st) = case args {
    [] -> #(JInt(now_ms(st)), st)
    [single] -> single_arg_time_value(st, single, zone)
    many -> args_to_time_value(st, many, zone)
  }
  let #(proto, st) =
    rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
      r.date.prototype
    })
  realm_ops.alloc_object(st, DateObj(ms: tv), proto)
}

fn single_arg_time_value(
  st: Agent,
  arg: JsVal,
  zone: TimeZone,
) -> #(JsNum, Agent) {
  case classify(arg) {
    KNum(n) -> #(time_clip(n), st)
    KStr(s) -> #(parse_text(s, zone), st)
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        types.SObject(kind: DateObj(ms:), ..) -> #(ms, st)
        _ -> {
          // a primitive now, so this won't come back here
          let #(prim, st) = rt_val.to_primitive(st, arg, HintDefault)
          single_arg_time_value(st, prim, zone)
        }
      }
    _ -> {
      let #(n, st) = rt_val.to_number(st, arg)
      #(time_clip(n), st)
    }
  }
}

type Parsed {
  Instant(ms: Int)
  // local time, as the text named no zone
  WallClock(ms: Int)
  NotADate
}

@external(erlang, "arc_rt_date_ffi", "parse")
fn parse(text: String) -> Parsed

fn parse_text(text: String, zone: TimeZone) -> JsNum {
  case parse(text) {
    Instant(ms:) -> clip(ms)
    WallClock(ms:) -> from_local_time(ms, zone)
    NotADate -> JNan
  }
}

fn date_parse(st: Agent, args: List(JsVal), zone: TimeZone) -> #(JsVal, Agent) {
  let arg = helpers.first_arg_or_undefined(args)
  let #(s, st) = rt_val.to_string(st, arg)
  #(mk_number(parse_text(s, zone)), st)
}

fn date_utc(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(tv, st) = args_to_time_value(st, args, utc_time_zone())
  #(mk_number(tv), st)
}

fn date_set_time(
  st: Agent,
  this: JsVal,
  method: DateNative,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let #(h, _) = time_value(st, this, method)
  let #(n, st) = rt_val.to_number(st, helpers.first_arg_or_undefined(args))
  set_time_value(st, h, time_clip(n))
}

fn with_fields(t: Int, from: Int, given: List(Int), zone: TimeZone) -> JsNum {
  let local = local_time(t, zone)
  case from < 3 {
    True -> with_date(local, from:, set: given, zone:)
    False -> from_local_time(with_clock(local, from:, set: given), zone)
  }
}

// sets the fields from an index on, as far as the day or the ms
fn set_fields(
  st: Agent,
  this: JsVal,
  method: DateNative,
  args: List(JsVal),
  setter: Setter,
) -> #(JsVal, Agent) {
  let #(h, tv) = time_value(st, this, method)
  let zone = zone_of(st, setter)
  let Setter(from:, ..) = setter
  let at_most = case from < 3 {
    True -> 3 - from
    False -> 7 - from
  }
  let #(given, st) = args_to_ints(st, args, at_most)
  case tv, given {
    JInt(t), Some([_, ..] as given) ->
      set_time_value(st, h, with_fields(t, from, given, zone))
    JInt(_), _ -> set_time_value(st, h, JNan)
    // §21.4.4.21 step 5: only a year makes an invalid date valid
    _, Some([_, ..] as given) if from == 0 ->
      set_time_value(st, h, with_date(0, from: 0, set: given, zone:))
    _, _ if from == 0 -> set_time_value(st, h, JNan)
    _, _ -> #(mk_number(JNan), st)
  }
}

fn date_set_year(
  st: Agent,
  this: JsVal,
  method: DateNative,
  args: List(JsVal),
  zone: TimeZone,
) -> #(JsVal, Agent) {
  let #(h, tv) = time_value(st, this, method)
  let #(n, st) = rt_val.to_number(st, helpers.first_arg_or_undefined(args))
  case finite_int(n) {
    Some(year) -> {
      let local = case tv {
        JInt(t) -> local_time(t, zone)
        _ -> 0
      }
      let tv = with_date(local, from: 0, set: [full_year(year)], zone:)
      set_time_value(st, h, tv)
    }
    None -> set_time_value(st, h, JNan)
  }
}

@external(erlang, "arc_rt_date_ffi", "iso_text")
fn write_iso(date: CivilDate, ms_in_day: Int) -> String

@external(erlang, "arc_rt_date_ffi", "utc_text")
fn write_utc(weekday: Int, date: CivilDate, ms_in_day: Int) -> String

@external(erlang, "arc_rt_date_ffi", "date_text")
fn write_date(weekday: Int, date: CivilDate) -> String

@external(erlang, "arc_rt_date_ffi", "clock_text")
fn write_clock(ms_in_day: Int, offset_minutes: Int) -> String

@external(erlang, "arc_rt_date_ffi", "local_text")
fn write_local(
  weekday: Int,
  date: CivilDate,
  ms_in_day: Int,
  offset_minutes: Int,
) -> String

@external(erlang, "arc_rt_date_ffi", "locale_date_text")
fn write_locale_date(date: CivilDate) -> String

@external(erlang, "arc_rt_date_ffi", "locale_clock_text")
fn write_locale_clock(ms_in_day: Int) -> String

@external(erlang, "arc_rt_date_ffi", "locale_text")
fn write_locale(date: CivilDate, ms_in_day: Int) -> String

// what a format writes: days since the epoch, the ms in the day and the minutes
// from utc
type Format =
  fn(Int, Int, Int) -> String

fn text_in(zone: TimeZone, t: Int, format: Format) -> String {
  let offset = zone_offset_at_utc_ms(zone, t)
  let local = t + offset * ms_per_minute
  let days = floor_div(local, ms_per_day)
  format(days, local - days * ms_per_day, offset)
}

// called by name from arc_rt_json_ffi
pub fn iso_text(t: Int) -> String {
  let days = floor_div(t, ms_per_day)
  write_iso(civil_from_days(days), t - days * ms_per_day)
}

fn utc_text(days: Int, time: Int, _offset: Int) -> String {
  write_utc(weekday_from_days(days), civil_from_days(days), time)
}

fn date_text(days: Int, _time: Int, _offset: Int) -> String {
  write_date(weekday_from_days(days), civil_from_days(days))
}

fn clock_text(_days: Int, time: Int, offset: Int) -> String {
  write_clock(time, offset)
}

fn local_text(days: Int, time: Int, offset: Int) -> String {
  write_local(weekday_from_days(days), civil_from_days(days), time, offset)
}

// called by name from arc_rt_to_primitive_ffi
pub fn usual_text(st: Agent, ms: JsNum) -> String {
  case ms {
    JInt(t) -> text_in(st.store.meta.hooks.time_zone, t, local_text)
    _ -> "Invalid Date"
  }
}

// the locale formats are for a realm without Intl

fn locale_date_text(days: Int, _time: Int, _offset: Int) -> String {
  write_locale_date(civil_from_days(days))
}

fn locale_clock_text(_days: Int, time: Int, _offset: Int) -> String {
  write_locale_clock(time)
}

fn locale_text(days: Int, time: Int, _offset: Int) -> String {
  write_locale(civil_from_days(days), time)
}

// whether JSON writes a date with no properties of its own as its iso_text,
// since toJSON and all that it calls are still the builtins. called by name
// from arc_rt_json_ffi
pub fn json_is_iso_text(st: Agent) -> Bool {
  case rt_store.cell_get(st, st.realm.date.prototype) {
    types.SObject(props:, ..) ->
      is_date_native(
        st,
        prop_map.get(props, names.to_iso_string),
        DatePrototypeToISOString,
      )
      && is_date_native(
        st,
        prop_map.get(props, names.to_json),
        DatePrototypeToJSON,
      )
      && is_date_native(
        st,
        prop_map.get(props, key.named("valueOf")),
        DatePrototypeValueOf,
      )
      && is_date_native(
        st,
        prop_map.get(props, names.symbol_to_primitive),
        DatePrototypeSymbolToPrimitive,
      )
    _ -> False
  }
}

fn is_date_native(
  st: Agent,
  found: Result(types.Property, Nil),
  native: DateNative,
) -> Bool {
  case found {
    Ok(types.DataProperty(value:, ..)) ->
      case classify(value) {
        KHandle(h) ->
          case rt_store.cell_get(st, h) {
            types.SObject(kind: types.NativeFn(token: DateN(own), ..), ..) ->
              own == native
            _ -> False
          }
        _ -> False
      }
    _ -> False
  }
}

fn date_to_primitive(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(_) -> {
      let hint_arg = helpers.first_arg_or_undefined(args)
      case classify(hint_arg) {
        KStr("string") | KStr("default") ->
          rt_val.ordinary_to_primitive(st, this, HintString)
        KStr("number") -> rt_val.ordinary_to_primitive(st, this, HintNumber)
        _ -> rt_val.throw_type_error(st, "Invalid hint")
      }
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "Date.prototype[Symbol.toPrimitive] called on non-object",
      )
  }
}

// §21.4.4.37
fn date_to_json(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) ->
      case plain_time_value(st, h) {
        Some(JInt(t)) -> #(mk_string(iso_text(t)), st)
        Some(_) -> #(mk_null(), st)
        None -> object_to_json(st, this)
      }
    KUndef | KNull ->
      rt_val.throw_type_error(
        st,
        "Date.prototype.toJSON called on null or undefined",
      )
    _ -> {
      let #(h, st) = rt_val.to_object(st, this)
      object_to_json(st, mk_object(h))
    }
  }
}

// of a date whose JSON is its iso_text
fn plain_time_value(st: Agent, h: Handle) -> Option(JsNum) {
  let date = st.realm.date.prototype
  case rt_store.cell_get(st, h) {
    types.SObject(kind: DateObj(ms:), proto: Some(proto), props:, ..)
      if proto == date
    ->
      case prop_map.is_empty(props) && json_is_iso_text(st) {
        True -> Some(ms)
        False -> None
      }
    _ -> None
  }
}

fn object_to_json(st: Agent, obj: JsVal) -> #(JsVal, Agent) {
  let #(prim, st) = rt_val.to_primitive(st, obj, HintNumber)
  case classify(prim) {
    KNum(JNan) | KNum(JPosInf) | KNum(JNegInf) -> #(mk_null(), st)
    _ -> invoke_to_iso_string(st, obj)
  }
}

fn invoke_to_iso_string(st: Agent, obj: JsVal) -> #(JsVal, Agent) {
  let #(method, st) = rt_obj.get_prop(st, obj, names.to_iso_string)
  case rt_val.is_callable(st, method) {
    True -> rt_call.call(st, method, obj, [])
    False -> rt_val.throw_type_error(st, "toISOString is not a function")
  }
}

fn now_ms(st: Agent) -> Int {
  st.store.meta.hooks.wall_clock_ms()
}
