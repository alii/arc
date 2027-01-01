//// the threads of one program, and the ports that they talk through
////
//// one process looks after both, and ends with the program. What was posted
//// waits there, so a port can change hands and a thread can end without any of
//// it getting lost

import arc/host.{type SharedMemory}
import gleam/dict.{type Dict}
import gleam/erlang/process.{type Down, type Pid, type Subject, ProcessDown}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/facts.{type Thread, Thread}
import spark/io.{
  type Answer, type Failure, type Parcel, Done, Failure, Number, Numbers, Parcel,
  Posted,
}
import spark_cli/handles.{type Handles}

pub opaque type Threads {
  /// `handed` has the sockets that are on their way from one thread to another
  Threads(inbox: Subject(Message), handed: Handles)
}

type Answered =
  Result(Answer, Failure)

type Reply =
  Subject(Answered)

type Message {
  Start(parent: Int, name: String, body: fn(Thread) -> Nil, reply: Reply)
  WaitFor(thread: Int, reply: Reply)
  Stop(thread: Int, reply: Reply)
  ProcessOf(thread: Int, reply: Subject(Option(Pid)))
  Ending(thread: Int, code: Int, reply: Reply)
  MakePair(owner: Int, reply: Reply)
  Join(owner: Int, name: String, reply: Reply)
  Post(port: Int, parcel: Parcel, reply: Reply)
  Await(port: Int, reply: Reply)
  Take(port: Int, by: Int, reply: Reply)
  Close(port: Int, reply: Reply)
  Release(memory: List(SharedMemory))
  Died(Down)
}

type State {
  State(
    /// the next thread's id, and the next port's number
    next_thread: Int,
    next_port: Int,
    threads: Dict(Int, Running),
    ports: Dict(Int, Port),
  )
}

type Running {
  Running(parent: Int, status: Status, waiting: List(Reply))
}

type Status {
  /// it starts once something is posted to this port
  Ready(body: fn(Thread) -> Nil, thread: Thread)
  Alive(pid: Pid)
  /// it said what to end with, or was told to end
  Leaving(pid: Pid, code: Int)
  Ended(answer: Answer)
}

type Port {
  Port(
    /// the thread that has it, or None on its way from one to another
    owner: Option(Int),
    ends: Ends,
    /// newest first, then oldest first
    posted: List(Parcel),
    parcels: List(Parcel),
    waiting: Option(Reply),
  )
}

type Ends {
  /// what the port at the other end posts comes here
  Pair(other: Int)
  /// and here what all others with the name do
  Group(name: String)
  /// nothing more will come
  Cut
}

/// the program is the process that calls this, and its first thread is 0
pub fn start() -> Threads {
  let program = process.self()
  let ready = process.new_subject()
  process.spawn_unlinked(fn() {
    let inbox = process.new_subject()
    let _monitor = process.monitor(program)
    process.send(ready, Threads(inbox:, handed: handles.start()))
    let selector =
      process.new_selector()
      |> process.select(inbox)
      |> process.select_monitors(Died)
    State(
      next_thread: 1,
      next_port: 1,
      threads: dict.from_list([
        #(0, Running(parent: 0, status: Alive(program), waiting: [])),
      ]),
      ports: dict.new(),
    )
    |> serve(selector)
  })
  process.receive_forever(ready)
}

/// ends the process that asks if the program has ended, since there is nobody
/// left to answer, or to tell
fn ask(threads: Threads, message: fn(Subject(answer)) -> Message) -> answer {
  let reply = process.new_subject()
  let answer = {
    use hub <- result.try(process.subject_owner(threads.inbox))
    let monitor = process.monitor(hub)
    process.send(threads.inbox, message(reply))
    let answer =
      process.new_selector()
      |> process.select_map(reply, Ok)
      |> process.select_specific_monitor(monitor, fn(_down) { Error(Nil) })
      |> process.selector_receive_forever
    process.demonitor_process(monitor)
    answer
  }
  case answer {
    Ok(answer) -> answer
    Error(Nil) -> end_process()
  }
}

@external(erlang, "spark_cli_ffi", "end_process")
fn end_process() -> answer

/// `body` runs the thread, in a process of its own. It mustn't hold anything
/// large, since that process gets a copy
pub fn run(
  threads: Threads,
  parent: Int,
  name: String,
  body: fn(Thread) -> Nil,
) -> Answered {
  ask(threads, Start(parent, name, body, _))
}

pub fn wait_for(threads: Threads, thread: Int) -> Answered {
  ask(threads, WaitFor(thread, _))
}

pub fn stop(threads: Threads, thread: Int) -> Answered {
  ask(threads, Stop(thread, _))
}

/// the process that a thread runs in, if it runs
pub fn process_of(threads: Threads, thread: Int) -> Option(Pid) {
  ask(threads, ProcessOf(thread, _))
}

/// for a thread that is about to end, to say with what code
pub fn ending(threads: Threads, thread: Int, code: Int) -> Answered {
  ask(threads, Ending(thread, code, _))
}

/// takes a socket out of a thread's handles
pub fn hand_over(threads: Threads, from: Handles, fd: Int) -> Answered {
  handles.move(from, fd, threads.handed)
}

/// and puts it into another's
pub fn take_over(threads: Threads, to: Handles, handed: Int) -> Answered {
  handles.move(threads.handed, handed, to)
}

pub fn make_ports(threads: Threads, owner: Int) -> Answered {
  ask(threads, MakePair(owner, _))
}

pub fn join_ports(threads: Threads, owner: Int, name: String) -> Answered {
  ask(threads, Join(owner, name, _))
}

pub fn post(threads: Threads, port: Int, parcel: Parcel) -> Answered {
  ask(threads, Post(port, parcel, _))
}

pub fn await_parcel(threads: Threads, port: Int) -> Answered {
  ask(threads, Await(port, _))
}

pub fn take_parcel(threads: Threads, port: Int, by: Int) -> Answered {
  let taken = ask(threads, Take(port, by, _))
  case taken {
    Ok(Posted(Parcel(memory: [_, ..] as memory, ..))) -> {
      // somebody has to hold it at every moment
      list.each(memory, host.hold_memory)
      process.send(threads.inbox, Release(memory:))
    }
    _ -> Nil
  }
  taken
}

pub fn close_port(threads: Threads, port: Int) -> Answered {
  ask(threads, Close(port, _))
}

fn serve(state: State, selector: process.Selector(Message)) -> Nil {
  case process.selector_receive_forever(selector) {
    Died(ProcessDown(pid:, reason:, ..)) ->
      case found(state, pid) {
        Some(0) -> end_all(state)
        Some(thread) -> serve(ended(state, thread, reason), selector)
        None -> serve(state, selector)
      }
    Died(_) -> serve(state, selector)
    message -> serve(handle(state, message), selector)
  }
}

fn handle(state: State, message: Message) -> State {
  case message {
    Start(parent:, name:, body:, reply:) -> {
      let id = state.next_thread
      let #(ours, theirs, state) = make_pair(state, parent, id)
      let status = Ready(body:, thread: Thread(id:, name:, port: theirs))
      process.send(reply, Ok(Numbers([id, ours])))
      let running = Running(parent:, status:, waiting: [])
      State(..with_thread(state, id, running), next_thread: id + 1)
    }
    WaitFor(thread:, reply:) ->
      case dict.get(state.threads, thread) {
        Ok(Running(status: Ended(answer:), ..)) -> {
          process.send(reply, Ok(answer))
          State(..state, threads: dict.delete(state.threads, thread))
        }
        Ok(running) ->
          Running(..running, waiting: [reply, ..running.waiting])
          |> with_thread(state, thread, _)
        Error(Nil) -> {
          process.send(reply, Error(Failure("ESRCH")))
          state
        }
      }
    Stop(thread:, reply:) -> {
      let state = end_thread(state, thread, 1)
      process.send(reply, Ok(Done))
      state
    }
    ProcessOf(thread:, reply:) -> {
      process.send(reply, case dict.get(state.threads, thread) {
        Ok(Running(status: Alive(pid:), ..)) -> Some(pid)
        Ok(_) | Error(Nil) -> None
      })
      state
    }
    Ending(thread:, code:, reply:) -> {
      let state = case dict.get(state.threads, thread) {
        Ok(Running(status: Alive(pid:), ..) as running) ->
          Running(..running, status: Leaving(pid:, code:))
          |> with_thread(state, thread, _)
        Ok(_) | Error(Nil) -> state
      }
      process.send(reply, Ok(Done))
      state
    }
    MakePair(owner:, reply:) -> {
      let #(one, other, state) = make_pair(state, owner, owner)
      process.send(reply, Ok(Numbers([one, other])))
      state
    }
    Join(owner:, name:, reply:) -> {
      let #(port, state) = add_port(state, owner, Group(name:))
      process.send(reply, Ok(Number(port)))
      state
    }
    Post(port:, parcel:, reply:) -> {
      let state = post_parcel(state, port, parcel)
      process.send(reply, Ok(Done))
      state
    }
    Await(port:, reply:) ->
      case dict.get(state.ports, port) {
        Error(Nil) | Ok(Port(ends: Cut, posted: [], parcels: [], ..)) -> {
          process.send(reply, Ok(Number(0)))
          state
        }
        Ok(found) ->
          Port(..left_waiting(found), waiting: Some(reply))
          |> tell
          |> with_port(state, port, _)
      }
    Take(port:, by:, reply:) -> take(state, port, by, reply)
    Close(port:, reply:) -> {
      let state = close(state, port)
      process.send(reply, Ok(Done))
      state
    }
    Release(memory:) -> {
      list.each(memory, host.release_memory)
      state
    }
    Died(_) -> state
  }
}

fn found(state: State, process: Pid) -> Option(Int) {
  let threads =
    dict.filter(state.threads, fn(_id, running) {
      case running.status {
        Alive(pid:) | Leaving(pid:, ..) -> pid == process
        Ready(..) | Ended(..) -> False
      }
    })
  case dict.keys(threads) {
    [id, ..] -> Some(id)
    [] -> None
  }
}

fn end_all(state: State) -> Nil {
  use _id, running <- dict.each(state.threads)
  case running.status {
    Alive(pid:) | Leaving(pid:, ..) -> process.kill(pid)
    Ready(..) | Ended(..) -> Nil
  }
}

fn end_thread(state: State, id: Int, code: Int) -> State {
  case dict.get(state.threads, id) {
    Ok(Running(status: Ready(..), ..) as running) ->
      gone(state, id, running, Numbers([code, 0]))
    Ok(Running(status: Alive(pid:), ..) as running)
    | Ok(Running(status: Leaving(pid:, ..), ..) as running) -> {
      process.kill(pid)
      Running(..running, status: Leaving(pid:, code:))
      |> with_thread(state, id, _)
    }
    Ok(Running(status: Ended(..), ..)) | Error(Nil) -> state
  }
}

fn ended(state: State, id: Int, reason: process.ExitReason) -> State {
  case dict.get(state.threads, id) {
    Ok(running) ->
      gone(state, id, running, case running.status, reason {
        Leaving(code:, ..), _ -> Numbers([code, 0])
        // the only other thing that kills one is the limit on its heap
        _, process.Killed -> Numbers([1, 1])
        _, process.Normal -> Numbers([0, 0])
        _, process.Abnormal(_) -> Numbers([1, 0])
      })
    Error(Nil) -> state
  }
}

// the threads it started end with it, and the other ends of its ports hear
fn gone(state: State, id: Int, running: Running, answer: Answer) -> State {
  list.each(running.waiting, process.send(_, Ok(answer)))
  let state = case
    running.waiting,
    dict.has_key(state.threads, running.parent)
  {
    [], True ->
      Running(..running, status: Ended(answer:)) |> with_thread(state, id, _)
    _, _ -> State(..state, threads: dict.delete(state.threads, id))
  }
  let theirs = dict.filter(state.ports, fn(_, port) { port.owner == Some(id) })
  let state = list.fold(dict.keys(theirs), state, close)
  let started = dict.filter(state.threads, fn(_, other) { other.parent == id })
  list.fold(dict.keys(started), state, fn(state, id) {
    end_thread(state, id, 1)
  })
}

fn with_thread(state: State, id: Int, running: Running) -> State {
  State(..state, threads: dict.insert(state.threads, id, running))
}

fn with_port(state: State, number: Int, port: Port) -> State {
  State(..state, ports: dict.insert(state.ports, number, port))
}

fn add_port(state: State, owner: Int, ends: Ends) -> #(Int, State) {
  let number = state.next_port
  let port =
    Port(owner: Some(owner), ends:, posted: [], parcels: [], waiting: None)
  #(number, State(..with_port(state, number, port), next_port: number + 1))
}

fn make_pair(state: State, one: Int, other: Int) -> #(Int, Int, State) {
  let #(first, state) = add_port(state, one, Pair(state.next_port + 1))
  let #(second, state) = add_port(state, other, Pair(first))
  #(first, second, state)
}

// answers whoever waits for something to take
fn tell(port: Port) -> Port {
  let count = list.length(port.posted) + list.length(port.parcels)
  case port.waiting, count, port.ends {
    None, _, _ | Some(_), 0, Pair(_) | Some(_), 0, Group(_) -> port
    Some(reply), _, _ -> {
      process.send(reply, Ok(Number(count)))
      Port(..port, waiting: None)
    }
  }
}

// whoever waited is told to stop, since somebody else has the port now
fn left_waiting(port: Port) -> Port {
  option.map(port.waiting, process.send(_, Error(Failure("ECANCELED"))))
  Port(..port, waiting: None)
}

fn post_parcel(state: State, from: Int, parcel: Parcel) -> State {
  let state =
    list.fold(parcel.ports, state, fn(state, moved) {
      case dict.get(state.ports, moved) {
        Ok(port) ->
          with_port(state, moved, Port(..left_waiting(port), owner: None))
        Error(Nil) -> state
      }
    })
  let targets = case dict.get(state.ports, from) {
    Ok(Port(ends: Pair(other:), ..)) -> [other]
    Ok(Port(ends: Group(name:), ..)) ->
      dict.keys(
        dict.filter(state.ports, fn(number, port) {
          number != from && port.ends == Group(name)
        }),
      )
    Ok(Port(ends: Cut, ..)) | Error(Nil) -> []
  }
  case targets {
    [] -> lost(state, parcel)
    [to] ->
      case list.contains(parcel.ports, to) {
        // there'd be nowhere left to take it
        True -> lost(close(state, from), parcel)
        False -> deliver(state, to, parcel)
      }
    _ -> list.fold(targets, state, fn(state, to) { deliver(state, to, parcel) })
  }
}

fn deliver(state: State, to: Int, parcel: Parcel) -> State {
  case dict.get(state.ports, to) {
    Error(Nil) -> lost(state, parcel)
    Ok(port) -> {
      list.each(parcel.memory, host.hold_memory)
      Port(..port, posted: [parcel, ..port.posted])
      |> tell
      |> with_port(state, to, _)
      |> wake(port.owner)
    }
  }
}

fn wake(state: State, thread: Option(Int)) -> State {
  let found = option.map(thread, dict.get(state.threads, _))
  case thread, found {
    Some(id), Some(Ok(Running(status: Ready(body:, thread:), ..) as running)) -> {
      let pid = process.spawn_unlinked(fn() { body(thread) })
      let _monitor = process.monitor(pid)
      with_thread(state, id, Running(..running, status: Alive(pid:)))
    }
    _, _ -> state
  }
}

fn take(state: State, number: Int, by: Int, reply: Reply) -> State {
  case dict.get(state.ports, number) {
    Error(Nil) -> {
      process.send(reply, Error(Failure("EPIPE")))
      state
    }
    Ok(Port(parcels: [parcel, ..parcels], ..) as port) -> {
      process.send(reply, Ok(Posted(parcel)))
      list.fold(parcel.ports, state, fn(state, moved) {
        case dict.get(state.ports, moved) {
          Ok(port) -> with_port(state, moved, Port(..port, owner: Some(by)))
          Error(Nil) -> state
        }
      })
      |> with_port(number, Port(..port, parcels:))
    }
    Ok(Port(posted: [_, ..] as posted, parcels: [], ..) as port) ->
      Port(..port, posted: [], parcels: list.reverse(posted))
      |> with_port(state, number, _)
      |> take(number, by, reply)
    Ok(Port(posted: [], parcels: [], ends: Cut, ..)) -> {
      process.send(reply, Error(Failure("EPIPE")))
      State(..state, ports: dict.delete(state.ports, number))
    }
    Ok(_) -> {
      process.send(reply, Error(Failure("EAGAIN")))
      state
    }
  }
}

fn close(state: State, number: Int) -> State {
  case dict.get(state.ports, number) {
    Error(Nil) -> state
    Ok(port) -> {
      let state = State(..state, ports: dict.delete(state.ports, number))
      option.map(port.waiting, process.send(_, Ok(Number(0))))
      let state = case port.ends {
        Pair(other:) ->
          case dict.get(state.ports, other) {
            Ok(port) -> with_port(state, other, tell(Port(..port, ends: Cut)))
            Error(Nil) -> state
          }
        Group(_) | Cut -> state
      }
      list.fold(port.posted, state, dropped)
      |> list.fold(port.parcels, _, dropped)
    }
  }
}

fn dropped(state: State, parcel: Parcel) -> State {
  list.each(parcel.memory, host.release_memory)
  lost(state, parcel)
}

// nobody will take it, nor the ports that came with it
fn lost(state: State, parcel: Parcel) -> State {
  list.fold(parcel.ports, state, close)
}
