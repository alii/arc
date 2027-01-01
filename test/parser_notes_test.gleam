import arc/bytecode/lazy.{type LazyFunction, LazyFunction}
import arc/bytecode/opcode
import arc/compiler
import arc/compiler/scope
import arc/engine.{Returned}
import arc/internal/tuple_array
import arc/parser
import arc/rt/bytecode.{type FuncTemplate, FuncTemplate}
import gleam/bit_array
import gleam/dict
import gleam/list
import gleam/option.{Some}
import gleam/set
import gleam/string

// what makes a function long enough to wait for its first call
const long =
  "/* long enough to be worth leaving for a later call, if there is one */"

fn compile(source: String) -> #(FuncTemplate, BitArray) {
  let assert Ok(#(body, scopes)) =
    parser.parse_script_lazily(source, compile_now: set.new())
  let assert Some(notes) = scopes.waiting
  let assert Ok(template) = compiler.compile_script(body, scopes)
  #(template, notes)
}

fn waiting(template: FuncTemplate) -> List(LazyFunction) {
  let inside = tuple_array.to_list(template.functions) |> list.flat_map(waiting)
  list.filter_map(tuple_array.to_list(template.bytecode), fn(op) {
    case op {
      opcode.MakeLazyClosure(record:, ..) -> lazy.unpack(record)
      _ -> Error(Nil)
    }
  })
  |> list.append(inside)
}

fn alone(
  source: String,
  notes: BitArray,
  function: LazyFunction,
) -> FuncTemplate {
  let assert Ok(template) =
    compiler.compile_function_alone(
      bit_array.from_string(source),
      notes:,
      is_module: False,
      function:,
      lazy: True,
    )
  template
}

fn without_note(function: LazyFunction) -> LazyFunction {
  LazyFunction(..function, source: scope.FnSource(..function.source, note: 0))
}

// where the notes are is all that may differ
fn without_notes(template: FuncTemplate) -> FuncTemplate {
  FuncTemplate(
    ..template,
    bytecode: tuple_array.to_list(template.bytecode)
      |> list.map(fn(op) {
        case op {
          opcode.MakeLazyClosure(stub_index:, record:) -> {
            let assert Ok(function) = lazy.unpack(record)
            opcode.MakeLazyClosure(
              stub_index:,
              record: lazy.pack(without_note(function)),
            )
          }
          _ -> op
        }
      })
      |> tuple_array.from_list,
    functions: tuple_array.to_list(template.functions)
      |> list.map(without_notes)
      |> tuple_array.from_list,
  )
}

// Compiles every function that waits, at every depth, by the notes and again
// by going through all its text. Gives how many there were
fn same_by_notes(source: String) -> Int {
  let #(script, notes) = compile(source)
  all_same(source, notes, script)
}

fn all_same(source: String, notes: BitArray, template: FuncTemplate) -> Int {
  use total, function <- list.fold(waiting(template), 0)
  assert function.source.note > 0
  let by_notes = alone(source, notes, function)
  assert without_notes(by_notes) == alone(source, <<>>, without_note(function))
  total + 1 + all_same(source, notes, by_notes)
}

pub fn every_form_of_function_compiles_the_same_by_its_notes_test() {
  let source =
    string.replace(
      "var top = 1, other;
function outer(a, b = top, ...rest) { LONG
  var count = 0;
  function declared(x, y) { LONG count++; return x + y + a; }
  async function later(x) { LONG await x; other = b; }
  function* each() { LONG yield* rest; }
  const named = function self(n) { LONG return n ? self(n - 1) : top; };
  const arrow = (x, { y } = {}, z = 1) => { LONG return this.p + x + y + arguments.length; };
  const short = x => y => [x, y, LONG count, new.target];
  const quick = async x => LONG (await x) + count;
  const text = (x) => LONG `a
    ${x}
    b`
  const quoted = () => LONG 'one \\
    line'
  const pattern = () => LONG /[)}]/
  const strict = function () { 'use strict'; LONG return () => { LONG return this; }; };
  const object = {
    method(x) { LONG return super.method(x) + count; },
    get value() { LONG return count; },
    set value(v) { LONG count = v; },
    async *['com' + 'puted'](x) { LONG yield x; },
    nested: () => ({ a() { LONG return arguments; } }),
  };
  if (a) { function hoisted() { LONG return hoisted; } }
  try {
    (() => { LONG count = 1; })();
    declared(() => { LONG try { count = 2; top = 3; } catch { other = 4; } });
    declared(() => { LONG count += 2; });
  } catch (e) { declared(() => { LONG e = count; }); } finally { declared(function () { LONG other = 5; }); }
  for (const i of rest) { declared(() => { LONG return i + count++; }); }
  return `${declared(function (x) { LONG return x; })}${() => { LONG return count; }}`;
}
outer(1)",
      "LONG",
      long,
    )
  assert same_by_notes(source) == 28
}

pub fn classes_compile_the_same_by_their_notes_test() {
  let source =
    string.replace(
      "function make(Base) { LONG
  class Counter extends Base {
    #count = 0; static #made = 0;
    field = () => { LONG return this.#count; };
    constructor(x) { super(() => { LONG return x; }); Counter.#made++; }
    bump(by = 1) { LONG this.#count += by; return () => { LONG return this.#count; }; }
    get #secret() { LONG return this.#count; }
    set #secret(v) { LONG this.#count = v; }
    #hidden() { LONG return this.#secret++; }
    has(other) { LONG return #count in other && this.#hidden(); }
    static { this.now = () => { LONG return Counter.#made; }; }
    static make() { LONG return super.make(new Counter()); }
    inner() { LONG return class { #count = 1; read(o) { LONG return o.#count + o.#made; } }; }
  }
  return Counter;
}",
      "LONG",
      long,
    )
  assert same_by_notes(source) == 10
}

pub fn a_name_the_text_does_not_say_just_so_is_in_the_notes_test() {
  let source =
    string.replace(
      "function outer(\\u0061b, ünï, $_1) { LONG
  function one() { LONG return \\u0061b + a\\u0062 + ünï; }
  function two() { LONG return ünï + $_1 + a\\u{62}; }
  function three() { LONG return () => { LONG return \\u{61}b++ + undefined + 'ab'; }; }
  return [one, two, three];
}",
      "LONG",
      long,
    )
  assert same_by_notes(source) == 5
}

pub fn what_comes_after_a_function_reads_the_same_by_its_notes_test() {
  let source =
    string.replace(
      "function outer(x) { LONG
  function a() { LONG
    return 1;
  }
  --> a comment of old
  var b = function () { LONG }
  var c = () => { LONG }
  /x/.test(x)
  var d = () => LONG `
`
  , e = [() => { LONG }, function () { LONG } / 2, x]
  label: { var f = () => { LONG }; break label }
  return () => { LONG }
}",
      "LONG",
      long,
    )
  assert same_by_notes(source) == 9
}

pub fn the_text_inside_a_noted_function_is_not_read_again_test() {
  let inside = "inner(x) { " <> long <> " return x + y; }"
  let source =
    "function outer(y) { " <> long <> " return { " <> inside <> " }; }"
  let #(script, notes) = compile(source)
  let assert [outer] = waiting(script)
  // as long as it, but not a function
  let spoilt =
    string.replace(
      source,
      long <> " return x + y; }",
      string.repeat("(", string.length(long)) <> " return x + y; )",
    )
  assert alone(source, notes, outer) == alone(spoilt, notes, outer)
}

pub fn a_saved_engine_keeps_its_notes_test() {
  let source =
    "/*"
    <> string.repeat("much more of a library ", 3000)
    <> "*/ function outer(a) { "
    <> long
    <> " return function inner(b) { "
    <> long
    <> " return a + b; }; }"
  let assert Ok(#(Returned(_), eng)) = engine.eval(engine.new(), source)
  let assert Ok(saved) = engine.serialize(eng)
  let assert Ok(restored) = engine.deserialize(saved)
  let texts = fn(eng) { dict.values(engine.agent(eng).store.meta.unit_texts) }
  let assert [text] = texts(restored)
  assert text.notes != <<>>
  assert [text] == texts(eng)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(restored, "outer(20)(22)")
  assert engine.inspect(eng, value) == "42"
}
