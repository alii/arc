import arc/internal/clock
import arc/time_zone.{type Rules, type TimeZone, type TzError}
import arc/zoneinfo
import gleam/float
import gleam/io

pub type ConsoleLevel {
  LogLevel
  InfoLevel
  WarnLevel
  ErrorLevel
  DebugLevel
}

/// host capabilities supplied once at engine construction
pub type HostHooks {
  HostHooks(
    // §9.7 [[CanBlock]]: whether a sync Atomics.wait may park this process
    can_block: Bool,
    monotonic_now: fn() -> Int,
    sleep_ms: fn(Int) -> Nil,
    // whether the process is collected after a run if it seems to wait for its
    // next message then. How often that's worth it goes by the machine's clock
    collect_when_idle: Bool,
    report_uncaught: fn(String) -> Nil,
    wall_clock_ms: fn() -> Int,
    // local time for Date
    time_zone: TimeZone,
    // loads tz database rules for a canonical iana id, once per zone
    load_time_zone: fn(String) -> Result(Rules, TzError),
    // canonical ids the host has rules for
    time_zone_ids: fn() -> List(String),
    // gives Math.random a number in [0, 1)
    random: fn() -> Float,
    print: fn(ConsoleLevel, String) -> Nil,
  )
}

fn default_print(level: ConsoleLevel, line: String) -> Nil {
  case level {
    LogLevel | InfoLevel | DebugLevel -> io.println(line)
    WarnLevel | ErrorLevel -> io.println_error(line)
  }
}

/// a host with nothing to offer: its clocks stand still, it's in utc and what
/// is printed goes nowhere
pub fn none() -> HostHooks {
  HostHooks(
    can_block: False,
    monotonic_now: fn() { 0 },
    sleep_ms: fn(_ms) { Nil },
    collect_when_idle: False,
    report_uncaught: fn(_report) { Nil },
    wall_clock_ms: fn() { 0 },
    time_zone: time_zone.utc_time_zone(),
    load_time_zone: fn(_id) { Error(time_zone.NoZoneinfo) },
    time_zone_ids: fn() { [] },
    random: fn() { 0.0 },
    print: fn(_level, _line) { Nil },
  )
}

/// the machine's own clocks, time zones, randomness and output
pub fn default() -> HostHooks {
  HostHooks(
    can_block: False,
    monotonic_now: clock.monotonic_now,
    sleep_ms: clock.sleep_ms,
    collect_when_idle: True,
    report_uncaught: io.println_error,
    wall_clock_ms: clock.now_ms,
    time_zone: zoneinfo.system_time_zone(),
    load_time_zone: zoneinfo.load,
    time_zone_ids: zoneinfo.available_ids,
    random: float.random,
    print: default_print,
  )
}
