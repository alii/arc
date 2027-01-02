//// scripts that a host compiles once and runs as often as it likes, in any
//// realm

import arc/bytecode/packed_ops

import arc/bytecode/error_kind.{SyntaxError}
import arc/bytecode/key
import arc/bytecode/opcode.{DeclareGlobalFn, DeclareGlobalLex, DeclareGlobalVar}
import arc/interp/entry
import arc/interp/eval
import arc/rt/async as rt_async
import arc/rt/builtins
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/call.{NormalCompletion, ThrowCompletion}
import arc/rt/obj as rt_obj
import arc/rt/prop_map
import arc/rt/types.{
  type Agent, type Handle, type JsVal, type UnitOrigin, AccessorProperty, Agent,
  DataProperty, Store,
}
import arc/rt/val as rt_val
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

pub opaque type Script {
  Script(
    template: FuncTemplate,
    origin: UnitOrigin,
    // the names that it declares at its top level
    lexical: List(String),
    vars: List(String),
  )
}

/// Error is a syntax error of the realm it's compiled in
pub fn compile(
  st: Agent,
  source: String,
  origin: UnitOrigin,
) -> #(Result(Script, JsVal), Agent) {
  case eval.compile_script(source) {
    Ok(template) -> {
      let ops = packed_ops.to_list(template.bytecode)
      let lexical = {
        use op <- list.filter_map(ops)
        case op {
          DeclareGlobalLex(name:, ..) -> Ok(name)
          _ -> Error(Nil)
        }
      }
      let vars = {
        use op <- list.filter_map(ops)
        case op {
          DeclareGlobalVar(name:, ..) | DeclareGlobalFn(name:, ..) -> Ok(name)
          _ -> Error(Nil)
        }
      }
      #(Ok(Script(template:, origin:, lexical:, vars:)), st)
    }
    Error(message) -> {
      let #(error, st) = rt_val.new_error(st, SyntaxError, message)
      #(Error(error), st)
    }
  }
}

/// gives the value of its last expression, or Error of what it threw. The
/// promise jobs it leaves are the caller's to run
pub fn run(st: Agent, script: Script) -> #(Result(JsVal, JsVal), Agent) {
  let Script(template:, origin:, ..) = script
  use st <- inside_a_call(st)
  case clash(st, script) {
    #(Some(name), st) -> {
      let message = "Identifier '" <> name <> "' has already been declared"
      let #(error, st) = rt_val.new_error(st, SyntaxError, message)
      #(Error(error), st)
    }
    #(None, st) ->
      case entry.run_script_from(st, template, Some(origin)) {
        #(NormalCompletion(value), st) -> #(Ok(value), st)
        #(ThrowCompletion(thrown), st) -> #(Error(thrown), st)
      }
  }
}

// §16.1.7 steps 3 and 4: the first name that the realm has already, in a way
// that this script can't declare it again
fn clash(st: Agent, script: Script) -> #(Option(String), Agent) {
  let taken = fn(name) {
    prop_map.has_key(st.realm.lexical_globals, key.named(name))
  }
  case list.find(list.append(script.lexical, script.vars), taken) {
    Ok(name) -> #(Some(name), st)
    Error(Nil) -> {
      use #(found, st), name <- list.fold(script.lexical, #(None, st))
      let key = key.canonical(name)
      let #(own, st) = rt_obj.get_own_property(st, st.realm.global_object, key)
      case own {
        Some(DataProperty(configurable: False, ..))
        | Some(AccessorProperty(configurable: False, ..)) -> #(Some(name), st)
        Some(_) | None -> #(found, st)
      }
    }
  }
}

/// runs the promise jobs that `body` leaves right after it, and no others
pub fn with_own_jobs(st: Agent, body: fn(Agent) -> #(a, Agent)) -> #(a, Agent) {
  use st <- inside_a_call(st)
  let waiting = st.store.microtasks
  let with_jobs = fn(st: Agent, microtasks) {
    Agent(..st, store: Store(..st.store, microtasks:))
  }
  let #(result, st) = body(with_jobs(st, types.job_queue_new()))
  #(result, with_jobs(rt_async.drain_only(st, rt_async.report_thrown), waiting))
}

// what a host holds when it calls this is no gc root at depth 0
fn inside_a_call(st: Agent, body: fn(Agent) -> #(a, Agent)) -> #(a, Agent) {
  let depth = st.call_depth
  let #(result, st) = body(Agent(..st, call_depth: int.max(depth, 1)))
  #(result, Agent(..st, call_depth: depth))
}

/// a realm with builtins and globals of its own, and its global object. Scripts
/// run in it through `rt/realm.with_realm`. It goes once nothing in
/// the heap names it any more, which an object made of its id does
pub fn new_realm(st: Agent) -> #(Handle, Handle, Agent) {
  let #(realm, st) = builtins.create_realm(st)
  #(realm.id, realm.global_object, st)
}
