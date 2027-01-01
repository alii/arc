// dates and times as text, by glintl. The host says what the clocks show, and
// glintl only writes it down and names the zone. The playground has a copy of
// this module that asks the browser, in website/atomvm_shims

import arc/internal/int_math.{floor_div}
import arc/rt/builtins/intl_format.{
  type Part, Part, PartDay, PartDayPeriod, PartEra, PartFractionalSecond,
  PartHour, PartLiteral, PartMinute, PartMonth, PartRelatedYear, PartSecond,
  PartTimeZoneName, PartUnknown, PartWeekday, PartYear, PartYearName,
}
import arc/rt/intl_data.{
  type DateStyle, type DateTimeComponents, type DateTimePattern, type HourCycle,
  type NameWidth, type NumericWidth, type TimeStyle, type TimeZoneNameWidth,
  DateFull, DateLong, DateMedium, DateShort, DateTimeComponents, DateTimePattern,
  H11, H12, H23, H24, MonthName, MonthNum, Numeric, ShownComponents, ShownStyles,
  TimeFull, TimeLong, TimeMedium, TimeShort, TwoDigit, WidthLong, WidthNarrow,
  WidthShort, ZoneLong, ZoneLongGeneric, ZoneLongOffset, ZoneShort,
  ZoneShortGeneric, ZoneShortOffset,
}
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/time/timestamp.{type Timestamp}
import glintl.{type Locale}
import glintl/date_time.{type Fields}
import glintl/locale/en
import glintl/locales
import glintl/time_zone.{type TimeZone}

pub type Formatter =
  date_time.Formatter

pub type LocaleDefaults {
  LocaleDefaults(
    calendar: String,
    numbering_system: String,
    hour_cycle: HourCycle,
  )
}

pub fn locale_defaults(tag: String) -> LocaleDefaults {
  case tag {
    // the usual ones, without loading the list of locales
    "en-US" | "en" -> LocaleDefaults("gregory", "latn", H12)
    _ -> defaults_of(find_locale(tag))
  }
}

fn defaults_of(locale: Locale) -> LocaleDefaults {
  LocaleDefaults(
    calendar: glintl.calendar_name(glintl.locale_calendar(locale)),
    numbering_system: default_numbering_system(locale),
    hour_cycle: case glintl.locale_hour_cycle(locale) {
      glintl.H11 -> H11
      glintl.H12 -> H12
      glintl.H23 -> H23
      glintl.H24 -> H24
    },
  )
}

// glintl has every locale of intl_locale's
fn find_locale(tag: String) -> Locale {
  locales.from_tag(tag) |> result.lazy_unwrap(en.locale)
}

fn default_numbering_system(locale: Locale) -> String {
  glintl.numbering_system_name(glintl.locale_numbering_system(locale))
}

pub fn formatter(pattern: DateTimePattern) -> Formatter {
  let DateTimePattern(
    locale: tag,
    calendar:,
    numbering_system:,
    hour_cycle:,
    shown:,
  ) = pattern
  let locale = find_locale(tag)
  let locale = case glintl.calendar_from_name(calendar) {
    Ok(calendar) -> glintl.with_calendar(locale, calendar)
    Error(Nil) -> locale
  }
  let locale = case hour_cycle {
    Some(H11) -> glintl.with_hour_cycle(locale, glintl.H11)
    Some(H12) -> glintl.with_hour_cycle(locale, glintl.H12)
    Some(H23) -> glintl.with_hour_cycle(locale, glintl.H23)
    Some(H24) -> glintl.with_hour_cycle(locale, glintl.H24)
    None -> locale
  }
  let locale = case numbering_system == default_numbering_system(locale) {
    True -> locale
    False ->
      glintl.numbering_system(numbering_system)
      |> result.map(glintl.with_numbering_system(locale, _))
      |> result.unwrap(locale)
  }
  case shown {
    ShownStyles(date: Some(date), time: Some(time)) ->
      date_time.date_time_formatter(
        locale,
        date: date_style(date),
        time: time_style(time),
      )
    ShownStyles(date: Some(date), time: None) ->
      date_time.date_formatter(locale, date_style(date))
    ShownStyles(date: None, time: Some(time)) ->
      date_time.time_formatter(locale, time_style(time))
    ShownStyles(date: None, time: None) ->
      date_time.fields_formatter(locale, date_time.new())
    ShownComponents(components) ->
      date_time.fields_formatter(locale, fields(components))
  }
}

fn date_style(style: DateStyle) -> date_time.Style {
  case style {
    DateFull -> date_time.Full
    DateLong -> date_time.Long
    DateMedium -> date_time.Medium
    DateShort -> date_time.Short
  }
}

fn time_style(style: TimeStyle) -> date_time.Style {
  case style {
    TimeFull -> date_time.Full
    TimeLong -> date_time.Long
    TimeMedium -> date_time.Medium
    TimeShort -> date_time.Short
  }
}

fn fields(components: DateTimeComponents) -> Fields {
  let DateTimeComponents(
    weekday:,
    era:,
    year:,
    month:,
    day:,
    day_period:,
    hour:,
    minute:,
    second:,
    fractional_second_digits:,
    time_zone_name:,
  ) = components
  date_time.new()
  |> set(weekday, fn(f, w) { date_time.weekday(f, width(w)) })
  |> set(era, fn(f, w) { date_time.era(f, width(w)) })
  |> set(year, fn(f, w) { date_time.year(f, digits(w)) })
  |> set(month, fn(f, w) {
    case w {
      MonthNum(w) -> date_time.month(f, digits(w))
      MonthName(w) -> date_time.month_name(f, width(w))
    }
  })
  |> set(day, fn(f, w) { date_time.day(f, digits(w)) })
  |> set(day_period, fn(f, w) { date_time.day_period(f, width(w)) })
  |> set(hour, fn(f, w) { date_time.hour(f, digits(w)) })
  |> set(minute, fn(f, w) { date_time.minute(f, digits(w)) })
  |> set(second, fn(f, w) { date_time.second(f, digits(w)) })
  |> set(fractional_second_digits, fn(f, n) {
    date_time.fractional_second(f, case n {
      1 -> date_time.Tenths
      2 -> date_time.Hundredths
      _ -> date_time.Thousandths
    })
  })
  |> set(time_zone_name, fn(f, w) {
    date_time.time_zone_name(f, zone_name_style(w))
  })
}

fn set(fields: Fields, value: Option(a), with: fn(Fields, a) -> Fields) {
  case value {
    Some(value) -> with(fields, value)
    None -> fields
  }
}

fn width(width: NameWidth) -> glintl.Width {
  case width {
    WidthNarrow -> glintl.Narrow
    WidthShort -> glintl.Short
    WidthLong -> glintl.Long
  }
}

fn digits(width: NumericWidth) -> glintl.Digits {
  case width {
    Numeric -> glintl.Numeric
    TwoDigit -> glintl.TwoDigit
  }
}

fn zone_name_style(width: TimeZoneNameWidth) -> date_time.TimeZoneStyle {
  case width {
    ZoneShort -> date_time.ShortName
    ZoneLong -> date_time.LongName
    ZoneShortOffset -> date_time.ShortOffset
    ZoneLongOffset -> date_time.LongOffset
    ZoneShortGeneric -> date_time.ShortGeneric
    ZoneLongGeneric -> date_time.LongGeneric
  }
}

// `clock_ms` is what a clock on the wall shows, as if it were in utc
pub fn to_text(formatter: Formatter, clock_ms: Int) -> String {
  date_time.format(formatter, from_ms(clock_ms), zone: time_zone.utc)
}

pub fn to_parts(formatter: Formatter, clock_ms: Int) -> List(Part) {
  parts(date_time.format_to_parts(
    formatter,
    from_ms(clock_ms),
    zone: time_zone.utc,
  ))
}

fn parts(shown: List(date_time.Part)) -> List(Part) {
  case shown {
    [] -> []
    [part, ..rest] -> [to_part(part), ..parts(rest)]
  }
}

fn to_part(part: date_time.Part) -> Part {
  case part {
    date_time.Era(text) -> Part(PartEra, text)
    date_time.Year(text) -> Part(PartYear, text)
    date_time.RelatedYear(text) -> Part(PartRelatedYear, text)
    date_time.YearName(text) -> Part(PartYearName, text)
    date_time.Month(text) -> Part(PartMonth, text)
    date_time.Day(text) -> Part(PartDay, text)
    date_time.Weekday(text) -> Part(PartWeekday, text)
    date_time.DayPeriod(text) -> Part(PartDayPeriod, text)
    date_time.Hour(text) -> Part(PartHour, text)
    date_time.Minute(text) -> Part(PartMinute, text)
    date_time.Second(text) -> Part(PartSecond, text)
    date_time.FractionalSecond(text) -> Part(PartFractionalSecond, text)
    date_time.TimeZoneName(text) -> Part(PartTimeZoneName, text)
    date_time.Literal(text) -> Part(PartLiteral, text)
    date_time.Unknown(text) -> Part(PartUnknown, text)
  }
}

// what a formatter that shows zones calls one at an instant. One with no name,
// or that glintl doesn't know, goes by its offset
pub fn zone_name(
  formatter: Formatter,
  instant_ms: Int,
  id: Option(String),
  offset_seconds: Int,
) -> String {
  let zone =
    option.to_result(id, Nil)
    |> result.try(time_zone.from_name)
    |> result.lazy_unwrap(fn() { fixed_zone(offset_seconds / 60) })
  date_time.format_to_parts(formatter, from_ms(instant_ms), zone:)
  |> find_zone_name
}

fn find_zone_name(shown: List(date_time.Part)) -> String {
  case shown {
    [] -> ""
    [date_time.TimeZoneName(text), ..] -> text
    [_, ..rest] -> find_zone_name(rest)
  }
}

fn fixed_zone(minutes: Int) -> TimeZone {
  time_zone.offset(hours: minutes / 60, minutes: minutes % 60)
  |> result.unwrap(time_zone.utc)
}

fn from_ms(ms: Int) -> Timestamp {
  let seconds = floor_div(ms, 1000)
  timestamp.from_unix_seconds_and_nanoseconds(
    seconds,
    { ms - seconds * 1000 } * 1_000_000,
  )
}
