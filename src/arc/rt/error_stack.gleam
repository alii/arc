//// The `stack` of an error. Making an error only notes which functions were
//// running, and the text is written when something reads it.

import arc/bytecode/line_table
import arc/bytecode/names
import arc/parser/places
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type ErrorStack, type FrameInfo, type JsVal, DataProperty,
  FrameInfo, JFloat, JInt, JNan, JNegInf, JPosInf, KNum, KStr, NoStack, SObject,
  Stack, Unlisted, classify,
}
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/string

const default_limit = 10

/// the calls running now, under an error with this name and message
pub fn capture(st: Agent, name: String, message: JsVal) -> ErrorStack {
  Stack(name:, message:, frames: innermost(st.frames, limit(st)))
}

fn innermost(frames: List(FrameInfo), limit: Int) -> List(FrameInfo) {
  case frames {
    _ if limit <= 0 -> []
    [] -> []
    [FrameInfo(..) as frame, ..rest] -> [frame, ..innermost(rest, limit - 1)]
    [Unlisted(innermost: running, pc:, behind:), ..rest] ->
      innermost(listed(rest, running, pc, behind, limit), limit)
  }
}

// at least the wanted number of frames, or all there are
@external(erlang, "arc@interp@frames", "listed")
fn listed(
  below: List(FrameInfo),
  innermost: types.RunningFrame,
  pc: Int,
  behind: Int,
  wanted: Int,
) -> List(FrameInfo)

/// Error.stackTraceLimit
fn limit(st: Agent) -> Int {
  let ctor = rt_store.cell_get(st, st.realm.error.constructor)
  case rt_obj.as_sobject(ctor) {
    SObject(props:, ..) ->
      case prop_map.get(props, names.stack_trace_limit) {
        Ok(DataProperty(value: v, ..)) ->
          case classify(v) {
            KNum(JInt(n)) -> int.max(0, n)
            KNum(JFloat(f)) -> int.max(0, float.truncate(f))
            // effectively unbounded
            KNum(JPosInf) -> 1_000_000
            KNum(JNegInf) | KNum(JNan) -> 0
            _ -> default_limit
          }
        _ -> default_limit
      }
    _ -> default_limit
  }
}

/// what reading `stack` gives, or nothing for an error made without one
pub fn text(st: Agent, stack: ErrorStack) -> option.Option(String) {
  case stack {
    NoStack -> None
    Stack(name:, message:, frames:) -> {
      let header = case classify(message) {
        KStr("") -> name
        KStr(message) -> name <> ": " <> message
        _ -> name
      }
      Some(string.join([header, ..list.map(frames, frame_line(st, _))], "\n"))
    }
  }
}

fn frame_line(st: Agent, frame: FrameInfo) -> String {
  case frame {
    FrameInfo(name:, unit_id:, pc:, lines:) -> {
      let place = line_table.at(pc, lines)
      let origin = rt_store.unit_origin(st, unit_id)
      let #(unit, first_line) =
        option.map(origin, fn(origin) { #(origin.name, origin.first_line) })
        |> option.unwrap(#("script", 1))
      let location = case places.line(place), places.column(place) {
        0, _ -> unit
        line, 0 -> unit <> ":" <> int.to_string(first_line + line - 1)
        line, column ->
          unit
          <> ":"
          <> int.to_string(first_line + line - 1)
          <> ":"
          <> int.to_string(column)
      }
      case name {
        "" -> "    at " <> location
        _ -> "    at " <> name <> " (" <> location <> ")"
      }
    }
    Unlisted(..) -> panic as "error_stack: a frame was not listed"
  }
}
