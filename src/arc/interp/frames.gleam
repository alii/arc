import arc/bytecode/line_table
import arc/interp/state.{
  type Frame, Direct, Outermost, SavedAllRegs, SavedCont, SavedFrame, SavedRegs,
  SavedThread,
}
import arc/rt/bytecode.{type FuncTemplate, type SuspendedFrame}
import arc/rt/types.{type Agent, type FrameInfo, Agent, FrameInfo, Unlisted}
import gleam/int
import gleam/option

const no_unit = -1

// more than can be pending
const all_frames = 1_000_000

pub fn frame_info_at(
  template: FuncTemplate,
  unit_id: Int,
  line: Int,
) -> FrameInfo {
  FrameInfo(name: option.unwrap(template.name, ""), unit_id:, line:)
}

// doesn't bump the depth because the caller already counted it
pub fn push_frame_info(
  agent: Agent,
  template: FuncTemplate,
  unit_id: Int,
) -> Agent {
  Agent(..agent, frames: [frame_info_at(template, unit_id, 0), ..agent.frames])
}

pub fn pop_frame_info(agent: Agent) -> Agent {
  case agent.frames {
    [_, ..rest] -> Agent(..agent, frames: rest)
    [] -> agent
  }
}

/// the innermost call, listed already, turns out to be of `template`
pub fn name_top(agent: Agent, template: FuncTemplate) -> Agent {
  case agent.frames {
    [FrameInfo(unit_id:, line:, ..), ..rest] ->
      Agent(..agent, frames: [frame_info_at(template, unit_id, line), ..rest])
    [Unlisted(..), ..] | [] -> agent
  }
}

/// the line of the await or yield that a frame waits at
pub fn suspended_line(frame: SuspendedFrame) -> Int {
  line_table.at(frame.pc - 1, frame.template.lines)
}

// catch frames and call_depth up with the calls threaded code made
pub fn sync(frame: Frame, agent: Agent, pc: Int) -> Agent {
  let depth = frame.depth
  let line = line_table.at(pc, frame.func.lines)
  case depth - agent.call_depth {
    0 ->
      case agent.frames {
        [FrameInfo(line: l, ..), ..] if l == line -> agent
        frames -> Agent(..agent, frames: set_top_line(frames, line))
      }
    behind if behind < 0 ->
      Agent(
        ..agent,
        call_depth: depth,
        frames: set_top_line(agent.frames, line),
      )
    behind ->
      Agent(
        ..agent,
        call_depth: depth,
        frames: pending_frames(agent.frames, frame, line, behind, all_frames),
      )
  }
}

pub fn set_top_line(frames: List(FrameInfo), line: Int) -> List(FrameInfo) {
  case frames {
    [FrameInfo(line: l, ..), ..] if l == line -> frames
    [FrameInfo(..) as top, ..rest] -> [FrameInfo(..top, line:), ..rest]
    [Unlisted(innermost:, pc:, behind:), ..rest] ->
      listed(rest, running(innermost), pc, behind, all_frames)
      |> set_top_line(line)
    [] -> [FrameInfo(name: "", unit_id: no_unit, line:)]
  }
}

/// the unit of the innermost call running now
pub fn innermost_unit(agent: Agent) -> Int {
  case agent.frames {
    [FrameInfo(unit_id:, ..), ..] -> unit_id
    [Unlisted(innermost:, ..), ..] -> running(innermost).unit_id
    [] -> no_unit
  }
}

@external(erlang, "gleam_stdlib", "identity")
fn running(frame: types.RunningFrame) -> Frame

// called by name from rt/error_stack
pub fn listed(
  below: List(FrameInfo),
  innermost: Frame,
  pc: Int,
  behind: Int,
  wanted: Int,
) -> List(FrameInfo) {
  let line = line_table.at(pc, innermost.func.lines)
  pending_frames(below, innermost, line, behind, wanted)
}

fn pending_frames(
  frames: List(FrameInfo),
  frame: Frame,
  line: Int,
  behind: Int,
  wanted: Int,
) -> List(FrameInfo) {
  case behind, frame.return_to {
    _, _ if wanted <= 0 -> []
    _, _ if behind <= 0 -> set_top_line(frames, line)
    _, Outermost | _, Direct -> [
      frame_info_at(frame.func, frame.unit_id, line),
      ..frames
    ]
    _, SavedFrame(caller:, pc:, ..)
    | _, SavedThread(caller:, pc:, ..)
    | _, SavedRegs(caller:, pc:, ..)
    | _, SavedAllRegs(caller:, pc:, ..)
    | _, SavedCont(caller:, pc:, ..)
    -> [
      frame_info_at(frame.func, frame.unit_id, line),
      ..pending_frames(
        frames,
        caller,
        line_table.at(pc - 1, caller.func.lines),
        behind - 1,
        wanted - 1,
      )
    ]
  }
}

pub type EntryMark {
  EntryMark(frames: List(FrameInfo), call_depth: Int, gc_at: Int)
}

pub fn mark(agent: Agent) -> EntryMark {
  EntryMark(
    frames: agent.frames,
    call_depth: agent.call_depth,
    gc_at: agent.gc_at,
  )
}

// restore entry frames and depth
pub fn settle(agent: Agent, m: EntryMark) -> Agent {
  resettle(agent, m.frames, m.call_depth, m.gc_at)
}

// a callee that never synced left frames and depth untouched. After one that
// collected, what waited for it is due to: the callee had to leave cells from
// before it alone, and each time it put off the next collection
pub fn resettle(
  agent: Agent,
  frames: List(FrameInfo),
  depth: Int,
  gc_at: Int,
) -> Agent {
  case
    agent.call_depth == depth && agent.gc_at <= gc_at && agent.frames == frames
  {
    True -> agent
    False -> {
      // due, but not by how much, as is_due_in_run would take that for the next run's
      let gc_at = int.min(agent.gc_at, int.max(gc_at, agent.next_id))
      Agent(..agent, frames:, call_depth: depth, gc_at:)
    }
  }
}
