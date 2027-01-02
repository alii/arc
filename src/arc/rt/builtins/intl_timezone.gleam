import arc/internal/digits
import arc/rt/builtins/temporal_time_zone
import arc/rt/intl_data.{type FormatTimeZone, FixedZone, HostZone, NamedZone}
import arc/rt/temporal_data.{type TemporalZone, IanaZone, OffsetZone, UtcZone}
import arc/rt/types.{type Agent}
import arc/rt/utf8
import arc/time_zone
import gleam/int
import gleam/option.{type Option, None, Some}
import gleam/string

pub fn lookup(st: Agent, s: String) -> #(Option(FormatTimeZone), Agent) {
  case parse_utc_offset_minutes(s) {
    Some(minutes) -> #(Some(FixedZone(offset_zone_name(minutes), minutes)), st)
    None ->
      case etc_gmt_zone(utf8.lowercase(s)) {
        Some(zone) -> #(Some(zone), st)
        None -> named_zone(st, s)
      }
  }
}

// a zone the host has no data for is not offered
fn named_zone(st: Agent, s: String) -> #(Option(FormatTimeZone), Agent) {
  case time_zone.known_identifier(s) {
    None -> #(None, st)
    Some(identifier) ->
      case time_zone.primary_identifier(identifier) {
        "UTC" -> #(Some(FixedZone(identifier, 0)), st)
        _ ->
          case temporal_time_zone.lookup_zone(st, identifier) {
            #(Ok(zone), st) -> #(Some(NamedZone(zone:)), st)
            #(Error(_host_lacks_data), st) -> #(None, st)
          }
      }
  }
}

pub fn of_temporal(zone: TemporalZone) -> FormatTimeZone {
  case zone {
    UtcZone -> FixedZone("UTC", 0)
    OffsetZone(ns:) -> {
      let minutes = ns / 60_000_000_000
      FixedZone(offset_zone_name(minutes), minutes)
    }
    IanaZone(zone:) -> NamedZone(zone:)
  }
}

// in seconds, as zones from before standard time need
pub fn offset_at(tz: FormatTimeZone, instant_ms: Int) -> Int {
  case tz {
    HostZone(zone:) -> time_zone.zone_offset_at_utc_ms(zone, instant_ms) * 60
    FixedZone(offset_minutes:, ..) -> offset_minutes * 60
    NamedZone(zone:) ->
      time_zone.offset_ns_at(zone, instant_ms * 1_000_000) / 1_000_000_000
  }
}

// etc/gmt+n is utc-n and etc/gmt-n is utc+n
fn etc_gmt_zone(lower: String) -> Option(FormatTimeZone) {
  case lower {
    "etc/gmt+" <> digits ->
      etc_gmt_fixed("Etc/GMT+", digits, sign: -1, max_hours: 12)
    "etc/gmt-" <> digits ->
      etc_gmt_fixed("Etc/GMT-", digits, sign: 1, max_hours: 14)
    _ -> None
  }
}

fn etc_gmt_fixed(
  prefix: String,
  digits: String,
  sign sign: Int,
  max_hours max_hours: Int,
) -> Option(FormatTimeZone) {
  case int.parse(digits) {
    Ok(hours) if hours >= 1 && hours <= max_hours ->
      Some(FixedZone(prefix <> int.to_string(hours), sign * hours * 60))
    _ -> None
  }
}

fn parse_utc_offset_minutes(s: String) -> Option(Int) {
  use #(sign, rest) <- option.then(case s {
    "+" <> rest -> Some(#(1, rest))
    "-" <> rest -> Some(#(-1, rest))
    _ -> None
  })
  let minutes = case utf8.pieces(rest, ":") {
    [hh, mm] ->
      case
        string.byte_size(hh),
        int.parse(hh),
        string.byte_size(mm),
        int.parse(mm)
      {
        2, Ok(h), 2, Ok(m) if h >= 0 && h <= 23 && m >= 0 && m <= 59 ->
          Some(h * 60 + m)
        _, _, _, _ -> None
      }
    [hhmm] ->
      case string.byte_size(hhmm), int.parse(hhmm) {
        2, Ok(h) if h >= 0 && h <= 23 -> Some(h * 60)
        4, Ok(v) -> {
          let h = v / 100
          let m = v % 100
          case h <= 23 && m <= 59 {
            True -> Some(h * 60 + m)
            False -> None
          }
        }
        _, _ -> None
      }
    _ -> None
  }
  option.map(minutes, fn(m) { sign * m })
}

fn offset_sign(minutes: Int) -> String {
  case minutes < 0 {
    True -> "-"
    False -> "+"
  }
}

fn offset_zone_name(minutes: Int) -> String {
  let m = int.absolute_value(minutes)
  offset_sign(minutes) <> digits.pad2(m / 60) <> ":" <> digits.pad2(m % 60)
}
