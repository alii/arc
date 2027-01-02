import arc/interp/state.{type State, State}
import arc/rt/async as rt_async
import arc/rt/gc as rt_gc
import arc/rt/resting_code
import arc/rt/types.{type Agent}

// the frames go back to where the run began, and what waits for it holds only
// older cells
pub fn maybe_collect_at_return(state: State) -> State {
  let began = state.frame.began
  case rt_gc.is_due_in_run(state.agent, began) {
    True -> {
      let roots = state.frame_roots(state)
      let agent =
        rt_gc.collect_in_run(state.agent, roots, began)
        |> resting_code.let_go
      // only the outermost run can see every frame there is
      let agent = case began < 0 {
        True -> rt_gc.forget_dead_units(agent, state.running_units(state))
        False -> agent
      }
      State(..state, agent:)
    }
    False -> state
  }
}

// every object in held stays rooted while drain collects between jobs
pub fn finish_turn(agent: Agent, held: a, drain: rt_async.Drain) -> Agent {
  let #(ids, agent) = rt_gc.hold_roots(agent, held)
  let agent = rt_gc.maybe_collect(agent)
  let agent = rt_gc.collect_at_rest(drain(agent))
  rt_gc.release_roots(agent, ids)
}
