import arc/bytecode/lazy.{type LazyFunction}
import arc/bytecode/opcode
import arc/bytecode/packed_ops
import arc/compiler
import arc/compiler/name_id
import arc/compiler/scope
import arc/compiler/scope_builder
import arc/host_hooks
import arc/internal/tuple_array
import arc/interp/entry
import arc/parser
import arc/parser/ast
import arc/parser/packed_syntax
import arc/rt/builtins as rt_builtins
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/call.{NormalCompletion, ThrowCompletion}
import arc/rt/types.{type JsValKind, JFloat, KNum, KStr}
import gleam/int
import gleam/list
import gleam/option.{Some}
import gleam/set
import gleam/string
import rt_helpers

fn compile(source: String) -> FuncTemplate {
  compile_except(source, [])
}

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(run: fn() -> a) -> Int

// compiles lazily, except functions starting with these words compile now
fn compile_except(source: String, compile_now: List(String)) -> FuncTemplate {
  let starts =
    list.map(compile_now, fn(words) {
      let assert Ok(#(before, _)) = string.split_once(source, words)
        as "the source has no such words"
      string.byte_size(before)
    })
  let assert Ok(#(body, scopes)) =
    parser.parse_script_lazily(source, compile_now: set.from_list(starts))
  let assert Ok(template) = compiler.compile_script(body, scopes)
  template
}

// runs the script for its value, compiling each plain function on its first call
fn run(source: String) -> Result(JsValKind, JsValKind) {
  run_template(compile(source))
}

fn run_template(template: FuncTemplate) -> Result(JsValKind, JsValKind) {
  let agent = rt_builtins.new_agent(host_hooks.default()) |> entry.link
  let #(completion, agent) = entry.run_script(agent, template)
  let value = case completion {
    NormalCompletion(value) -> value
    ThrowCompletion(value) -> value
  }
  let _ = rt_helpers.end_turn(agent, [value])
  case completion {
    NormalCompletion(value) -> Ok(rt_helpers.classify(value))
    ThrowCompletion(value) -> Error(rt_helpers.classify(value))
  }
}

// unpacks the record of each function the template makes a lazy closure of
fn lazy_functions(template: FuncTemplate) -> List(LazyFunction) {
  use op <- list.filter_map(packed_ops.to_list(template.bytecode))
  case op {
    opcode.MakeLazyClosure(record:, ..) -> lazy.unpack(record)
    _ -> Error(Nil)
  }
}

fn is_stub(template: FuncTemplate) -> Bool {
  case packed_ops.to_list(template.bytecode) {
    [opcode.CompileSelf, ..] -> True
    _ -> False
  }
}

pub fn a_plain_function_is_left_for_its_first_call_test() {
  let script =
    compile(
      "function add(a, b) { /* long enough to be worth leaving for later */ return a + b; }
       function also(a, b, c) { /* long enough to be worth leaving for later */ return a; }
       function tiny(a) { return a; }
       add(1, 2)",
    )
  let assert [add, also] = lazy_functions(script)
  assert add.name == Some("add")
  assert add.arity == 2
  assert also.name == Some("also")
  assert also.length == 3
  // the two share one stub; what a short function compiles to is smaller
  // than a record, so tiny is compiled at once
  let assert [stub, tiny] = tuple_array.to_list(script.functions)
  assert is_stub(stub)
  assert !is_stub(tiny)
}

pub fn a_function_named_to_compile_now_is_not_left_for_later_test() {
  let source =
    "function add(a, b) { /* long enough to be worth leaving for later */ return a + b; }
     function also(a, b, c) { /* long enough to be worth leaving for later */ return a; }
     var arrow = (a) => { /* long enough to be worth leaving for later */ return a; };
     add(1, 2)"
  let script = compile_except(source, ["function also", "(a) =>"])
  let assert [add] = lazy_functions(script)
  assert add.name == Some("add")
  let assert [stub, also, arrow] = tuple_array.to_list(script.functions)
  assert is_stub(stub)
  assert !is_stub(also)
  assert !is_stub(arrow)
  assert also.name == Some("also")
}

pub fn calls_recursion_and_captures_test() {
  assert run(
      "(function () {
         var kept = 'k', count = 0;
         function fib(n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }
         function bump(by) { count += by; return kept + count; }
         var self = function me(n) { return n === 0 ? 'done' : me(n - 1); };
         return [fib(10), bump(2), bump(3), self(3), bump.name, fib.length].join(',');
       })()",
    )
    == Ok(KStr("55,k2,k5,done,bump,1"))
}

pub fn every_closure_of_one_function_works_test() {
  assert run(
      "(function () {
         var made = [];
         for (var i = 0; i < 4; i++) made.push((function (n) { return function () { return n * 2; }; })(i));
         return made.map(function (f) { return f() + f(); }).join(',');
       })()",
    )
    == Ok(KStr("0,4,8,12"))
}

pub fn constructors_this_and_arguments_test() {
  assert run(
      "(function () {
         function Point(x, y) { this.x = x; this.y = y; }
         Point.prototype.sum = function () { return this.x + this.y; };
         function sloppy() { return typeof this; }
         function strict() { 'use strict'; return typeof this; }
         function count() { return arguments.length + ':' + arguments[1]; }
         function rest(a, b = 5, ...more) { return a + b + more.length; }
         var p = new Point(3, 4);
         return [p.sum(), p instanceof Point, sloppy(), strict(), count(1, 2, 3), rest(1), rest(1, 2, 3, 4)].join(',');
       })()",
    )
    == Ok(KStr("7,true,object,undefined,3:2,6,5"))
}

pub fn generators_and_nested_lazy_functions_test() {
  assert run(
      "(function () {
         function* upTo(n) { for (var i = 0; i < n; i++) yield (function (v) { return v * v; })(i); }
         function outer(a) { function inner(b) { function innermost(c) { return a + b + c; } return innermost; } return inner; }
         return [Array.from(upTo(4)).join(''), outer(1)(2)(3)].join(',');
       })()",
    )
    == Ok(KStr("0149,6"))
}

pub fn a_throw_from_a_lazy_function_is_caught_test() {
  assert run(
      "(function () {
         function fail(what) { throw new RangeError(what); }
         try { fail('late'); } catch (e) { return e.name + ':' + e.message; }
       })()",
    )
    == Ok(KStr("RangeError:late"))
}

// leaving a function called where it is written would only parse it twice
pub fn a_function_called_where_it_is_written_is_compiled_at_once_test() {
  let script =
    compile(
      "(function () { function inner() { /* long enough to be left for its first call */ return 1; } return inner(); })();
       !function () { /* long enough to be left for its first call, if it were */ return 2; }.call(this);
       var wrapped = (function () { /* long enough to be left for its first call, if it were */ return 3; });
       var later = function () { /* long enough to be left for its first call */ return 4; };
       var arrow = () => { /* long enough to be left for its first call too */ return 5; };
       var called_arrow = (() => { /* long enough to be left for its first call, if it were */ return 6; })();",
    )
  assert list.map(lazy_functions(script), fn(function) { function.name })
    == [Some("later"), Some("arrow")]
  // three compiled at once, a stub each for later and arrow, then called_arrow
  // compiled at once
  let assert [called, called_with_this, wrapped, later, arrow, called_arrow] =
    tuple_array.to_list(script.functions)
  assert !is_stub(called)
  assert !is_stub(called_with_this)
  assert !is_stub(wrapped)
  assert is_stub(later)
  assert is_stub(arrow)
  assert !is_stub(called_arrow)
  let assert [inner] = lazy_functions(called)
  assert inner.name == Some("inner")
}

pub fn arrows_take_this_and_arguments_from_around_them_test() {
  assert run(
      "(function () {
         function Counter(start) {
           this.n = start;
           this.bump = (by = 1) => { this.n += by; return this.n; };
           this.args = () => arguments.length;
           this.target = () => new.target === Counter;
         }
         var c = new Counter(5, 'x');
         var twice = [1, 2, 3].map(v => v * 2).join('');
         var nested = (a) => (b) => (c2) => a + b + c2;
         var later = async (v) => (await v) + 1;
         var seen = [];
         later(Promise.resolve(41)).then(v => seen.push(v));
         return [c.bump(), c.bump(3), c.args(), c.target(), twice, nested(1)(2)(3)].join(',');
       })()",
    )
    == Ok(KStr("6,9,2,true,246,6"))
}

pub fn an_arrow_in_a_method_reaches_super_test() {
  assert run(
      "(function () {
         var base = { greet() { return 'base'; } };
         var derived = { __proto__: base, greet() { var up = () => super.greet(); return up() + '+derived'; } };
         return derived.greet();
       })()",
    )
    == Ok(KStr("base+derived"))
}

pub fn an_arrow_in_a_waiting_arrow_takes_this_from_around_both_test() {
  // the short arrows are no functions of their own to leave for later
  assert run(
      "(function () {
         var base = { name() { return 'base'; } };
         var derived = { __proto__: base, n: 2, method(a) {
           /* long enough to be left for its first call, like the arrow in it */
           var inner = (list) => list.map(v => { /* this one */ return v * this.n + arguments.length; }).join('') + [0].map(_ => super.name());
           return inner([1, 2, 3]);
         } };
         function Made() {
           /* long enough to be left for its first call, like the arrow in it */
           var made = (list) => list.map(v => /* the one it is called on */ new.target === Made).join('');
           this.made = made([1, 2]);
         }
         return [derived.method(0), new Made().made].join(',');
       })()",
    )
    == Ok(KStr("357base,truetrue"))
}

pub fn a_waiting_function_s_insides_are_forgotten_at_once_test() {
  let source =
    "var outer = 1;
     function waits(a) {
       /* long enough to be worth leaving for later */
       var inner = a;
       { let block = inner; if (block) { let deeper = block; outer = deeper; } }
       return function nested() { return inner + outer; };
     }
     function tiny(a) { return a; }"
  let assert Ok(#(body, scopes)) =
    parser.parse_script_lazily(source, compile_now: set.new())
  // its body is gone from the tree
  let assert [_, ast.StmtWithLine(statement: waits, ..), ..] = body
  let assert ast.FunctionDeclaration(body: [], ..) = waits
  // and so is every scope inside it. What's kept is what it does to the names
  // around it
  let assert scope_builder.Node(
    scope: root,
    reads: [],
    writes:,
    children: [waits, tiny],
    ..,
  ) = scope_builder.finished(scopes)
  let names = list.map(_, name_id.text)
  assert list.reverse(names(root.declared)) == ["outer", "waits", "tiny"]
  let assert scope_builder.Left(id: 1, free:, writes: [inside], ..) = waits
  assert names(free) == ["outer"]
  assert name_id.text(inside.name) == "outer"
  let assert scope_builder.Node(reads:, children: [], ..) = tiny
  assert names(reads) == ["a"]
  // the script writes the name of each function it declares
  assert list.map(writes, fn(write) { name_id.text(write.name) })
    == ["tiny", "waits", "outer"]
}

pub fn what_a_waiting_function_does_outside_itself_still_counts_test() {
  assert run(
      "(function () {
         var count = 0, kept = 1, guarded = 0;
         function bump() { /* long enough to be worth leaving for later */ count++; return count; }
         function read() { /* long enough to be worth leaving for later */ return kept; }
         function risky() {
           /* long enough to be worth leaving for later */
           try { guarded = 1; throw 0; } catch (e) { guarded = 2; }
           return guarded;
         }
         var arrow = () => { /* long enough to be worth leaving for later */ return this.tag + arguments.length; };
         var deep = function () {
           /* long enough to be worth leaving for later */
           return [1].map(() => { /* long enough to be worth leaving for later */ return kept + count; })[0];
         };
         bump(); bump();
         return [count, read(), risky(), guarded, arrow.call({ tag: 'no' }), deep()].join(',');
       }).call({ tag: 'yes' }, 1, 2)",
    )
    == Ok(KStr("2,1,2,2,yes2,3"))
}

pub fn methods_and_class_members_wait_too_test() {
  let source =
    "var o = {
       method(a) { /* long enough to be worth leaving for later */ return a; },
       get value() { /* long enough to be worth leaving for later */ return 1; },
       *each() { /* long enough to be worth leaving for a later call */ yield 1; },
     };
     class C {
       constructor() { /* long enough, but a constructor goes with its class */ this.x = 1; }
       member(a) { /* long enough to be worth leaving for later */ return a; }
       static made() { /* long enough to be worth leaving for later */ return new C(); }
     }"
  let assert Ok(#(
    _,
    scope_builder.ScopeBuilder(
      unit: scope_builder.Unit(packed: Some(packed), ..),
      ..,
    ),
  )) = parser.parse_script_lazily(source, compile_now: set.new())
  let waiting =
    list.map(lazy_functions(compile(source)), fn(function) {
      let packed_syntax.Unpacked(form:, strict:, function:, ..) =
        packed_syntax.unpack(packed, function.at)
      #(form, function.is_generator, strict)
    })
  // the two written in the class are strict
  assert waiting
    == [
      #(scope.FnMethod, False, False),
      #(scope.FnMethod, False, False),
      #(scope.FnMethod, True, False),
      #(scope.FnMethod, False, True),
      #(scope.FnMethod, False, True),
    ]
}

pub fn a_waiting_method_keeps_its_class_test() {
  assert run(
      "(function () {
         class Base {
           greet() { /* long enough to be worth leaving for later */ return 'base'; }
         }
         class Counter extends Base {
           #count = 0;
           static #made = 0;
           constructor() { super(); Counter.#made++; }
           bump(by = 1) { /* long enough to be worth leaving for later */ this.#count += by; return this; }
           get count() { /* long enough to be worth leaving for later */ return this.#count; }
           greet() { /* long enough to be worth leaving for later */ return super.greet() + '+counter'; }
           has(other) { /* long enough to be worth leaving for later */ return #count in other; }
           later() { /* long enough to be worth leaving for later */ return () => this.#count + Counter.#made; }
           static made() { /* long enough to be worth leaving for later */ return Counter.#made; }
           *[Symbol.iterator]() { /* long enough to be worth leaving for later */ yield this.#count; }
         }
         var c = new Counter();
         new Counter();
         var o = {
           __proto__: { name() { /* long enough to be worth leaving for later */ return 'proto'; } },
           name() { /* long enough to be worth leaving for later */ return super.name() + '+own'; },
           get twice() { /* long enough to be worth leaving for later */ return this.name() + this.name(); },
           set value(v) { /* long enough to be worth leaving for later */ this.kept = v * 2; },
         };
         o.value = 21;
         return [c.bump().bump(3).count, c.greet(), c.has(c), c.has({}), c.later()(), Counter.made(),
                 [...c].join(''), o.name(), o.twice, o.kept, c.bump.name, Counter.made.name, c.bump.length].join(',');
       })()",
    )
    == Ok(KStr(
      "4,base+counter,true,false,6,2,4,proto+own,proto+ownproto+own,42,bump,made,0",
    ))
}

// by its first call the code that calls it has settled, and others like it have run
pub fn a_function_first_called_late_costs_the_same_after_that_test() {
  let source = fn(calls) { "(function () {
       function early(n) { /* long enough to be worth leaving for later */ return n; }
       function late(n) { /* long enough to be worth leaving for later */ return n & 1; }
       class A {
         early(n) { /* long enough to be worth leaving for later */ return n; }
         odd(n) { /* long enough to be worth leaving for later */ return n & 1; }
       }
       const a = new A(), wait = early(99) + a.early(1);
       function caller(n) { return n < wait ? 0 : late(n) + a.odd(n); }
       let sum = 0;
       for (let n = 0; n < wait + " <> int.to_string(calls) <> "; n++) sum += caller(n);
       return sum;
     })()" }
  let cost = fn(calls, compile_now) {
    let template = compile_except(source(calls), compile_now)
    use <- reductions
    assert run_template(template) == Ok(KNum(JFloat(int.to_float(calls))))
  }
  let each = fn(compile_now) {
    cost(20_000, compile_now) - cost(10_000, compile_now)
  }
  let compiled = each(["function late", "odd(n) {"])
  let waiting = each([])
  assert waiting < compiled + compiled / 10
}

// what a function of many statements reads back as, with the line of each
pub fn a_function_of_hundreds_of_statements_waits_too_test() {
  let statements =
    string.join(
      {
        use n <- list.map(
          list.repeat(Nil, 300) |> list.index_map(fn(_, n) { n }),
        )
        let n = int.to_string(n)
        "if (at === "
        <> n
        <> ") throw new Error(["
        <> n
        <> ", total, list.length]);
total += list["
        <> n
        <> "];"
      },
      "\n",
    )
  let list = string.repeat("1, 2, 3,", 100)
  let source =
    "(function () { function big(at) { let total = 0; const list = ["
    <> list
    <> "];
"
    <> statements
    <> "
         }
         return [0, 31, 32, 64, 255, 299].map((at) => {
           try { big(at) } catch (e) {
             return e.message + ':' + e.stack.match(/big \\(script:(\\d+)/)[1];
           }
         }).join(' ');
       })()"
  assert run(source)
    == Ok(KStr(
      "0,0,300:2 31,61,300:64 32,63,300:66 64,127,300:130 255,510,300:512 299,597,300:600",
    ))
}
