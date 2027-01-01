import arc/bytecode/line_table
import arc/interp/frames
import arc/interp/state.{type State, Frame, Outermost, State}
import arc/rt/bytecode.{type ParkedAt}
import arc/rt/gc as rt_gc
import arc/rt/types.{type Agent, type Resume, Agent, FrameInfo, SuspendedFrame}

pub fn park(state: State, parked: ParkedAt) -> Resume {
  SuspendedFrame(
    template: state.frame.func,
    pc: state.pc,
    locals: state.locals,
    stack: state.stack,
    try_stack: state.frame.try_stack,
    eval_env: state.frame.eval_env,
    parked:,
    call_args: state.frame.call_args,
    unit: state.frame.unit,
  )
}

pub fn unpark(agent: Agent, resume: Resume) -> State {
  let assert SuspendedFrame(
    template:,
    pc:,
    locals:,
    stack:,
    try_stack:,
    eval_env:,
    parked: _,
    call_args:,
    unit:,
  ) = resume
    as "unpark: not a frame of bytecode"
  let line = line_table.at(pc, template.lines)
  // callers push this frame first
  let agent = case agent.frames {
    [FrameInfo(line: l, ..), ..] if l == line -> agent
    [_, ..] -> Agent(..agent, frames: frames.set_top_line(agent.frames, line))
    [] -> agent
  }
  State(
    agent:,
    pc:,
    stack:,
    locals:,
    frame: Frame(
      func: template,
      unit:,
      return_to: Outermost,
      began: rt_gc.began(agent),
      depth: agent.call_depth,
      try_stack:,
      call_args:,
      eval_env:,
    ),
  )
}
