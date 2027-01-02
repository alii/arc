// Most of what a library has runs while it loads, or never again after a first
// use. A function that waited for its first call to be compiled can wait again:
// when it hasn't been called for a few full gcs its code goes, and a call makes it
// anew from what the unit keeps. That happens once, and then the code stays

import arc/rt/arena
import arc/rt/bytecode.{type EnvTuple, type FuncTemplate, FuncTemplate}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Callees, type Handle, type LazyCode, type StoreMeta, Agent,
  BytecodeFn, ForAll, LetGo, RanBy, SClosure, SObject, Store, StoreMeta,
  handle_id,
}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/option.{type Option, None, Some}

/// how many full gcs in a row a function may sit out and keep its code
const most_rests = 2

/// how many full gcs in a row it takes to drop code that was built twice, when
/// nothing asks for it
pub const gcs_unused = 9

type Codes =
  Dict(#(Int, Int), LazyCode)

/// Lets go of the code of each function that only one function object ran, when
/// that object is gone or hasn't been called for long. Does nothing unless a gc
/// that walked everything just ended
pub fn let_go(st: Agent) -> Agent {
  let meta = st.store.meta
  use <- bool.guard(!walked_all(meta) || dict.is_empty(meta.lazy_code), st)
  let #(st, lazy_code, bare) = {
    use acc, key, code <- dict.fold(meta.lazy_code, #(st, meta.lazy_code, []))
    case code {
      LetGo | ForAll(..) -> acc
      RanBy(template:, ..) ->
        visit(acc, key, code, asked_for(meta, template.id))
    }
  }
  let callees = unfilled(bare, st.store.callees)
  let meta = StoreMeta(..st.store.meta, lazy_code:)
  Agent(..st, store: Store(..st.store, callees:, meta:))
}

// whether anything ran the function between the last two full gcs
fn asked_for(meta: StoreMeta, id: Int) -> Bool {
  dict.has_key(meta.threaded_before, id)
  && case dict.get(meta.ran_before, id) {
    // none for what was dropped after its first run
    Ok(left) -> left == 0 || left == gcs_unused
    Error(Nil) -> True
  }
}

fn forget_built(st: Agent, id: Int) -> Agent {
  let meta = st.store.meta
  let threaded_before = dict.delete(meta.threaded_before, id)
  Agent(
    ..st,
    store: Store(..st.store, meta: StoreMeta(..meta, threaded_before:)),
  )
}

fn walked_all(meta: StoreMeta) -> Bool {
  meta.minors_since_major == 0
  || meta.minors_since_major == meta.run_major_minors
}

// bare has the functions that lost the code they kept, which others that call
// them may know too
fn visit(
  acc: #(Agent, Codes, List(Handle)),
  key: #(Int, Int),
  code: LazyCode,
  called: Bool,
) -> #(Agent, Codes, List(Handle)) {
  let #(st, codes, bare) = acc
  let assert RanBy(function:, template:, stub:, record:, rests:) = code
  case template_at(st, function) {
    Some(now) if now.id == template.id && !called && rests == most_rests -> #(
      with_template(st, function, stub, of_stub(
        _,
        template.nested_captures,
        record,
      ))
        |> forget_built(template.id),
      dict.insert(codes, key, LetGo),
      [function, ..bare],
    )
    Some(now) if now.id == template.id -> {
      let codes = case called {
        True if rests == 0 -> codes
        True -> dict.insert(codes, key, RanBy(..code, rests: 0))
        False -> dict.insert(codes, key, RanBy(..code, rests: rests + 1))
      }
      // the next call gets it the code again, from the table of what was built
      // lately, and that tells the next gc of the call
      case bytecode.is_threaded(now) {
        False -> #(st, codes, bare)
        True -> {
          let template = FuncTemplate(..template, name: now.name)
          let st = with_template(st, function, template, fn(env) { env })
          #(st, codes, [function, ..bare])
        }
      }
    }
    _ -> #(st, dict.insert(codes, key, LetGo), bare)
  }
}

fn template_at(st: Agent, function: Handle) -> Option(FuncTemplate) {
  case arena.get_option(handle_id(function), st.cells) {
    Some(SClosure(template:, ..))
    | Some(SObject(kind: BytecodeFn(template:, ..), ..)) -> Some(template)
    _ -> None
  }
}

fn with_template(
  st: Agent,
  function: Handle,
  template: FuncTemplate,
  env_from: fn(EnvTuple) -> EnvTuple,
) -> Agent {
  use cell <- rt_store.cell_update(st, function)
  case cell {
    SObject(kind: BytecodeFn(env:, ..) as kind, ..) ->
      SObject(..cell, kind: BytecodeFn(..kind, template:, env: env_from(env)))
    _ -> cell
  }
}

@external(erlang, "arc_rt_env_ffi", "of_stub")
fn of_stub(env: EnvTuple, nested: Int, record: BitArray) -> EnvTuple

@external(erlang, "arc_rt_callees_ffi", "unfilled")
fn unfilled(functions: List(Handle), callees: Callees) -> Callees
