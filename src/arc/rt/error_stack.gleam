//// The `stack` of an error. Making an error only notes which functions were
//// running, and the text is written when something reads it.

import arc/bytecode/names
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type ErrorStack, type FrameInfo, type JsVal, DataProperty,
  FrameInfo, JFloat, JInt, JNan, JNegInf, JPosInf, KNum, KStr, NoStack, SObject,
  Stack, Unlisted, Written, classify, mk_int, mk_string,
}
import gleam/float
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/string

const default_limit = 10

// more than there can be
const every_frame = 1_000_000

/// the calls running now, under an error with this name and message
pub fn capture(st: Agent, name: String, message: JsVal) -> ErrorStack {
  Stack(name:, message:, frames: innermost(st.frames, limit(st)))
}

/// the innermost calls running now, as `places` gives them
pub fn running(st: Agent, count: Int) -> List(JsVal) {
  places(st, innermost(st.frames, count))
}

/// the same without the innermost call of a function and what it called. It's all
/// of them where no such call is found, which a tail call may be the reason for,
/// and where nothing is below it, as in an async function that went on after an await
pub fn capture_below(
  st: Agent,
  name: String,
  message: JsVal,
  function: #(String, Int),
) -> ErrorStack {
  let limit = limit(st)
  let is_other = fn(frame) {
    case frame {
      FrameInfo(name:, unit_id:, ..) -> #(name, unit_id) != function
      Unlisted(..) -> True
    }
  }
  let below = fn(frames) {
    list.drop_while(frames, is_other) |> list.drop(1) |> list.take(limit)
  }
  // the call is among the innermost few, as a rule
  let few = limit + 4
  let near = innermost(st.frames, few)
  let frames = below(near)
  let frames = case list.length(frames) < limit && list.length(near) == few {
    True -> below(innermost(st.frames, every_frame))
    False -> frames
  }
  case frames {
    [] -> capture(st, name, message)
    _ -> Stack(name:, message:, frames:)
  }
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
            KNum(JPosInf) -> every_frame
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
    Written(value:) ->
      case classify(value) {
        KStr(text) -> Some(text)
        _ -> None
      }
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
  let #(name, place, line) = placed(st, frame)
  let location = case line {
    0 -> place
    _ -> place <> ":" <> int.to_string(line)
  }
  case name {
    "" -> "    at " <> location
    _ -> "    at " <> name <> " (" <> location <> ")"
  }
}

/// the name, the place and the line of each call, one after the other
pub fn places(st: Agent, frames: List(FrameInfo)) -> List(JsVal) {
  use frame <- list.flat_map(frames)
  let #(name, place, line) = placed(st, frame)
  [mk_string(name), mk_string(place), mk_int(line)]
}

// the line is 0 where it isn't known
fn placed(st: Agent, frame: FrameInfo) -> #(String, String, Int) {
  case frame {
    FrameInfo(name:, unit_id:, line:) -> {
      let #(place, first_line) =
        rt_store.unit_origin(st, unit_id)
        |> option.map(fn(origin) { #(origin.name, origin.first_line) })
        |> option.unwrap(#("script", 1))
      case line {
        0 -> #(name, place, 0)
        _ -> #(name, place, first_line + line - 1)
      }
    }
    Unlisted(..) -> panic as "error_stack: a frame was not listed"
  }
}
