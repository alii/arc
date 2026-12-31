import arc/bytecode/key
import arc/compiler
import arc/dis
import gleam/list
import gleam/string

fn dis_js(source: String) -> String {
  let assert Ok(template) =
    compiler.compile_source(compiler.ScriptSource, source)
  dis.disassemble(template)
}

pub fn disassemble_shape_test() {
  let text = dis_js("function add(a, b) { return a + b } add(1, 2)")
  assert string.contains(text, "function <main> ")
  assert string.contains(text, "MakeClosure(0)")
  assert string.contains(text, "; add")
  assert string.contains(text, "function [0] add (arity 2,")
  assert string.contains(text, "BinOpLocalLocal(Add, 1, 2)")
  assert string.contains(text, "; 2")
}

pub fn disassemble_string_constant_test() {
  let text = dis_js("let greeting = \"hi\"")
  assert string.contains(text, "; \"hi\"")
}

pub fn disassemble_fused_ops_test() {
  let text =
    dis_js(
      "function f(o) { if (o === 1) return; while (o != null) o = o.next; this.count = o.size; o.run(1) }",
    )
  assert string.contains(text, "[regs 2]")
  assert string.contains(text, "CmpLocalConstJump(2, 1, StrictEq")
  assert string.contains(text, "GetLocalField(2, " <> named("next") <> ")")
  assert string.contains(text, "GetLocalField(2, " <> named("size") <> ")")
  assert string.contains(text, "PutFieldPop(" <> named("count") <> ")")
  assert string.contains(text, "GetLocalFieldKeep(2, " <> named("run") <> ")")
}

pub fn calls_limit_the_locals_in_registers_test() {
  let looping = fn(body) {
    dis_js(
      "function f() { let a, b, c, d, e; for (let i = 0; i < 9; i++) { a = b = c = d = e = i; "
      <> body
      <> " } }",
    )
  }
  let registers = fn(text) {
    let assert Ok(#(_, rest)) = string.split_once(text, "[regs ")
    let assert Ok(#(slots, _)) = string.split_once(rest, "]")
    string.split(slots, " ") |> list.length
  }
  assert registers(looping("")) == 6
  assert registers(looping("g()")) == 6
  assert registers(looping("g(); g(); g()")) == 4
}

fn named(name: String) -> String {
  string.inspect(key.named(name))
}
