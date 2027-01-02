// §19.2.1.1 performeval, direct eval aliases caller box cells

import arc/bytecode/error_kind.{SyntaxError, TypeError}
import arc/bytecode/lexical
import arc/bytecode/opcode.{type EvalPlace}
import arc/compiler
import arc/compiler/compile_task
import arc/compiler/scope.{type VisibleName}
import arc/compiler/scope_builder
import arc/internal/tuple_array.{type TupleArray}
import arc/interp/frames
import arc/interp/state.{type State, Frame, Outermost, State}
import arc/parser
import arc/parser/ast
import arc/rt/async as rt_async
import arc/rt/bytecode.{type FuncTemplate, FuncTemplate}
import arc/rt/gc as rt_gc
import arc/rt/limits
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type EvalKind, type JsVal, type UnitOrigin, Agent, BytecodeFn,
  DynamicFunction, FunctionBody, IndirectEval, KHandle, KStr, OriginEval,
  SObject, ScriptEval, UnitOrigin, classify, mk_object, mk_undefined,
}
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set
import gleam/string

// entry.run, passed in to break the import cycle
type Run =
  fn(State) -> #(Result(JsVal, JsVal), Agent)

type Parse =
  fn(String) ->
    Result(
      #(List(ast.StmtWithLine), scope_builder.ScopeBuilder),
      parser.ParseError,
    )

type Compile =
  fn(List(ast.StmtWithLine), scope_builder.ScopeBuilder) ->
    Result(FuncTemplate, compiler.CompileError)

// code that sees only globals
fn compile_global(
  agent: Agent,
  source: String,
  kind: EvalKind,
  compile: Compile,
) -> Result(FuncTemplate, #(JsVal, Agent)) {
  let few_bytes = case kind {
    FunctionBody(..) -> compile_task.few_bytes_of_file
    IndirectEval | DynamicFunction(_) | ScriptEval | OriginEval(_) ->
      compile_task.few_bytes
  }
  let lazy = string.byte_size(source) >= few_bytes
  let parse = case kind, lazy {
    FunctionBody(parameters:, ..), _ -> parser.parse_function_body_alone(
      _,
      parameters:,
      lazy:,
    )
    _, True -> parser.parse_script_lazily(_, compile_now: set.new())
    _, False -> parser.parse_script
  }
  let compile = case kind {
    DynamicFunction(shown:) -> fn(body, scopes: scope_builder.ScopeBuilder) {
      let text = Some(bit_array.from_string(shown))
      let unit = scope_builder.Unit(..scopes.unit, text:)
      compile(body, scope_builder.ScopeBuilder(..scopes, unit:))
    }
    IndirectEval | ScriptEval | OriginEval(_) | FunctionBody(..) -> compile
  }
  compile_source(agent, source, parse, compile, lazy:)
}

/// a script whose top-level let and const the realm's later scripts see too
pub fn compile_script(source: String) -> Result(FuncTemplate, String) {
  compiled(source, parser.parse_script, compiler.compile_repl, lazy: False)
}

fn compile_source(
  agent: Agent,
  source: String,
  parse: Parse,
  compile: Compile,
  lazy lazy: Bool,
) -> Result(FuncTemplate, #(JsVal, Agent)) {
  compiled(source, parse, compile, lazy:)
  |> result.map_error(rt_val.new_error(agent, SyntaxError, _))
}

fn compiled(
  source: String,
  parse: Parse,
  compile: Compile,
  lazy lazy: Bool,
) -> Result(FuncTemplate, String) {
  let compiled = {
    use <- compile_task.run(string.byte_size(source), lazy:)
    use #(body, scopes) <- result.try(
      parse(source) |> result.map_error(parser.error_to_string),
    )
    compile(body, scopes) |> result.map_error(compiler.error_message)
  }
  case string.byte_size(source) < compile_task.few_bytes {
    True -> compiled
    False -> result.map(compiled, bytecode.shared)
  }
}

fn top_level_locals(template: FuncTemplate, this: JsVal) -> TupleArray(JsVal) {
  let locals = tuple_array.repeat(mk_undefined(), template.local_count)
  case lexical.slot_of(template.lexical, lexical.ThisRef) {
    Some(idx) -> tuple_array.set_unchecked(idx, this, locals)
    None -> locals
  }
}

fn top_level_activation(
  agent: Agent,
  template: FuncTemplate,
  locals: TupleArray(JsVal),
  origin: Option(UnitOrigin),
) -> State {
  let #(unit, agent) = rt_store.next_unit(agent)
  let agent =
    option.map(origin, rt_store.set_unit_origin(agent, unit.id, _))
    |> option.unwrap(agent)
  State(
    agent:,
    pc: 1,
    stack: [],
    locals:,
    frame: Frame(
      func: template,
      unit:,
      return_to: Outermost,
      began: rt_gc.began(agent),
      depth: agent.call_depth,
      try_stack: [],
      call_args: [],
    ),
  )
}

// text an eval was given has no name of its own, and asks for modules as the
// code that called it
fn inherited_origin(agent: Agent, unit_id: Int) -> Option(UnitOrigin) {
  use UnitOrigin(referrer:, ..) <- option.map(rt_store.unit_origin(
    agent,
    unit_id,
  ))
  UnitOrigin(name: types.eval_unit_name, first_line: 1, referrer:)
}

pub fn script_activation(
  agent: Agent,
  template: FuncTemplate,
  origin: Option(UnitOrigin),
) -> State {
  let global = mk_object(agent.realm.global_object)
  let locals = top_level_locals(template, global)
  top_level_activation(agent, template, locals, origin)
}

// holds one call_depth unit, caller frame is not a gc root
fn run_bracketed(
  agent: Agent,
  make: fn(Agent) -> State,
  run: Run,
) -> #(Result(JsVal, JsVal), Agent) {
  let depth = agent.call_depth
  case depth >= limits.max_call_depth {
    True -> {
      let #(err, agent) = state.stack_overflow_error(agent)
      #(Error(err), agent)
    }
    False -> {
      let frames = agent.frames
      let entered = Agent(..agent, call_depth: depth + 1)
      let #(res, after) = run(make(entered))
      #(res, Agent(..after, frames:, call_depth: depth))
    }
  }
}

pub fn hook(
  agent: Agent,
  source: String,
  kind: EvalKind,
  run: Run,
) -> #(JsVal, Agent) {
  let origin = case kind {
    OriginEval(origin:) | FunctionBody(origin:, ..) -> Some(origin)
    IndirectEval | DynamicFunction(_) | ScriptEval ->
      inherited_origin(agent, frames.innermost_unit(agent))
  }
  let compile = case kind {
    IndirectEval | DynamicFunction(_) | OriginEval(_) | FunctionBody(..) ->
      compiler.compile_eval
    ScriptEval -> compiler.compile_script
  }
  let outcome = {
    use template <- result.try(compile_global(agent, source, kind, compile))
    // compiled code calls builtins at no depth, and its values are no gc roots
    let depth = agent.call_depth
    let agent = Agent(..agent, call_depth: int.max(depth, 1))
    let #(res, agent) = run(script_activation(agent, template, origin))
    let agent = case kind {
      ScriptEval -> rt_async.drain(agent)
      IndirectEval | DynamicFunction(_) | OriginEval(_) | FunctionBody(..) ->
        agent
    }
    let agent = Agent(..agent, call_depth: depth)
    case res {
      Ok(v) -> Ok(#(v, agent))
      Error(thrown) -> Error(#(thrown, agent))
    }
  }
  case outcome, kind {
    Ok(#(f, agent)), DynamicFunction(_) -> #(f, name_anonymous(agent, f))
    Ok(#(v, agent)), _ -> #(v, agent)
    Error(#(thrown, agent)), _ -> rt_store.throw(agent, thrown)
  }
}

fn name_anonymous(agent: Agent, f: JsVal) -> Agent {
  case classify(f) {
    KHandle(h) ->
      rt_store.cell_update(agent, h, fn(cell) {
        case cell {
          SObject(kind: BytecodeFn(template:, ..) as kind, ..) ->
            SObject(
              ..cell,
              kind: BytecodeFn(
                ..kind,
                template: bytecode.FuncTemplate(
                  ..template,
                  name: Some("anonymous"),
                ),
              ),
            )
          other -> other
        }
      })
    _ -> agent
  }
}

pub fn direct(
  caller: State,
  args: List(JsVal),
  place: EvalPlace,
  run: Run,
) -> #(Result(JsVal, JsVal), State) {
  let source = case args {
    [x, ..] -> x
    [] -> mk_undefined()
  }
  case classify(source), caller.frame.func.has_direct_eval {
    KStr(source), True -> run_direct_eval(caller, source, place, run)
    KStr(source), False -> {
      let outcome = {
        use template <- result.map(compile_global(
          caller.agent,
          source,
          IndirectEval,
          compiler.compile_eval,
        ))
        run_bracketed(
          caller.agent,
          script_activation(_, template, origin(caller)),
          run,
        )
      }
      return_to_caller(caller, outcome)
    }
    _, _ -> #(Ok(source), caller)
  }
}

fn origin(caller: State) -> Option(UnitOrigin) {
  inherited_origin(caller.agent, caller.frame.unit.id)
}

fn run_direct_eval(
  caller: State,
  source: String,
  place: EvalPlace,
  run: Run,
) -> #(Result(JsVal, JsVal), State) {
  // parse and compile may be sent to another process, so they hold no more
  // of the caller's code than they need
  let FuncTemplate(code_kind:, lexical:, is_strict:, ..) = caller.frame.func
  let private_names = place.private_names
  let eval_caller =
    compiler.DirectEvalCaller(place:, lexical:, code_kind:, is_strict:)
  let parse = parser.parse_direct_eval(
    _,
    strict: is_strict,
    allow_new_target: lexical.new_target_allowed(code_kind),
    allow_super_property: lexical.super_prop_allowed(code_kind),
    allow_super_call: lexical.super_call_allowed(code_kind),
    allow_arguments: lexical.arguments_allowed(code_kind),
    outer_private_names: private_names,
  )
  let compile = fn(body, scopes) {
    compiler.compile_eval_direct(body, scopes, eval_caller)
  }
  let outcome = {
    use template <- result.try(compile_source(
      caller.agent,
      source,
      parse,
      compile,
      lazy: False,
    ))
    use boxes <- result.try(caller_boxes(caller, place.visible))
    let padding = template.local_count - list.length(boxes)
    let locals =
      list.append(boxes, list.repeat(mk_undefined(), padding))
      |> tuple_array.from_list
    Ok(run_bracketed(
      caller.agent,
      top_level_activation(_, template, locals, origin(caller)),
      run,
    ))
  }
  return_to_caller(caller, outcome)
}

fn return_to_caller(
  caller: State,
  outcome: Result(#(Result(JsVal, JsVal), Agent), #(JsVal, Agent)),
) -> #(Result(JsVal, JsVal), State) {
  let #(res, agent) = case outcome {
    Ok(ran) -> ran
    Error(#(thrown, agent)) -> #(Error(thrown), agent)
  }
  #(res, State(..caller, agent:))
}

fn caller_boxes(
  caller: State,
  visible: List(VisibleName),
) -> Result(List(JsVal), #(JsVal, Agent)) {
  let read = fn(idx) {
    tuple_array.get(idx, caller.locals) |> option.to_result(idx)
  }
  let boxes = {
    use named <- result.try(
      // the slots in an op count from 1
      list.try_map(visible, fn(variable) { read(variable.slot - 1) }),
    )
    use lex <- result.map(
      lexical.all_lexical_refs
      |> list.filter_map(fn(ref) {
        lexical.slot_of(caller.frame.func.lexical, ref) |> option.to_result(Nil)
      })
      |> list.try_map(read),
    )
    list.append(named, lex)
  }
  result.map_error(boxes, fn(idx) {
    rt_val.new_error(
      caller.agent,
      TypeError,
      "direct eval: local slot " <> int.to_string(idx) <> " missing",
    )
  })
}
