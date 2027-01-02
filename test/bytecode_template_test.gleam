import arc/bytecode/opcode
import arc/bytecode/packed_ops.{type PackedOps}
import arc/compiler
import arc/internal/tuple_array
import arc/parser
import arc/rt/bytecode.{type FuncTemplate}
import arc/rt/types.{
  type JsValKind, JFloat, JInt, KHandle, KNum, KStr, KSym, KTdz, KUndef,
  classify,
}
import gleam/int
import gleam/list
import gleam/option.{Some}
import gleam/string

fn compile(source: String) -> FuncTemplate {
  let assert Ok(#(body, scopes)) = parser.parse_script(source)
  let assert Ok(template) = compiler.compile_script(body, scopes)
  template
}

fn constant_kinds(t: FuncTemplate) -> List(JsValKind) {
  use op <- list.filter_map(packed_ops.to_list(t.bytecode))
  case op {
    opcode.PushConst(value:)
    | opcode.IncLocalCmpConstJump(value:, ..)
    | opcode.CmpLocalConstJump(value:, ..)
    | opcode.CmpConstJump(value:, ..)
    | opcode.PutLocalConstField(value:, ..)
    | opcode.DefineLocalConstField(value:, ..)
    | opcode.BinOpConst(value:, ..)
    | opcode.BinOpLocalConst(value:, ..)
    | opcode.BinOpConstPut(value:, ..) -> Ok(classify(value))
    _ -> Error(Nil)
  }
}

fn all_constant_kinds(t: FuncTemplate) -> List(JsValKind) {
  list.flatten([
    constant_kinds(t),
    ..list.map(tuple_array.to_list(t.functions), all_constant_kinds)
  ])
}

fn child(t: FuncTemplate, index: Int) -> FuncTemplate {
  let assert Some(c) = tuple_array.get(index, t.functions)
  c
}

pub fn string_and_number_constants_classify_test() {
  let kinds =
    constant_kinds(compile("var s = 'hello'; var n = 42; var f = 1.5;"))
  assert list.contains(kinds, KStr("hello"))
  assert list.contains(kinds, KNum(JInt(42)))
  assert list.contains(kinds, KNum(JFloat(1.5)))
}

pub fn integral_literal_outside_i32_is_float_row_test() {
  let kinds = constant_kinds(compile("var big = 4294967296; var neg = -7;"))
  assert list.contains(kinds, KNum(JFloat(4_294_967_296.0)))
  assert !list.contains(kinds, KNum(JInt(4_294_967_296)))
  assert list.contains(kinds, KNum(JInt(-7)))
}

pub fn nested_function_template_constants_classify_test() {
  let t =
    compile(
      "function outer() { function inner() { return 'deep'; } return 3; }",
    )
  let outer = child(t, 0)
  assert outer.name == Some("outer")
  assert list.contains(constant_kinds(outer), KNum(JInt(3)))
  let inner = child(outer, 0)
  assert inner.name == Some("inner")
  assert list.contains(constant_kinds(inner), KStr("deep"))
}

pub fn binding_seeds_classify_as_undefined_and_tdz_test() {
  let kinds =
    all_constant_kinds(compile("function f() { var v; l; let l = 1; }"))
  assert list.contains(kinds, KUndef)
  assert list.contains(kinds, KTdz)
  assert list.contains(kinds, KNum(JInt(1)))
}

pub fn constants_never_hold_heap_references_test() {
  let kinds =
    all_constant_kinds(compile(
      "var o = {a: [1, 2.5, 'x']}; class C { m() { return `t${o}`; } }",
    ))
  assert kinds != []
  assert list.all(kinds, fn(k) {
    case k {
      KHandle(_) | KSym(_) -> False
      _ -> True
    }
  })
}

// the runtime shares equal constants, which 0 and -0 are not
pub fn sharing_keeps_numbers_as_they_are_test() {
  let template =
    compile("var xs = [0.5, -0, 0.5, 0, 1e21, -0, -0.5]; f(-0, 0, x * 0.5)")
  assert bytecode.shared(template) == template
}

// a slice of more than 64 bytes would keep all of the text it was cut from, and
// count as that much whenever the vm decides if it should collect
pub fn sharing_cuts_long_names_from_the_source_test() {
  let name = string.repeat("long", 40)
  let template =
    compile("x." <> name <> " = '" <> name <> "'; // and a good deal more")
  use share <- list.each([bytecode.shared, bytecode.shared_alone])
  assert longest_text_behind(share(template).bytecode) == 160
}

/// the most bytes that one text in `literals` keeps
@external(erlang, "arc_test_ffi", "longest_text_behind")
fn longest_text_behind(literals: PackedOps) -> Int

fn all_template_sites(t: FuncTemplate) -> List(Int) {
  let own =
    packed_ops.to_list(t.bytecode)
    |> list.filter_map(fn(op) {
      case op {
        opcode.GetTemplateObject(site:, ..) -> Ok(site)
        _ -> Error(Nil)
      }
    })
  list.flatten([
    own,
    ..list.map(tuple_array.to_list(t.functions), all_template_sites)
  ])
}

const tagged_source =
  "
  function id(s) { return s }
  var a = id`top`;
  function f(x) { return [id`f0${x}`, () => id`arrow`] }
  class C { m() { return id`m` } static s = id`static`; #p = id`field` }
  var g = function* () { yield id`gen` }
  var h = async () => id`async${await 0}done`
"

pub fn compiling_twice_gives_equal_templates_test() {
  assert compile(tagged_source) == compile(tagged_source)
  assert compile("eval('1'); new Function('return id`x`')")
    == compile("eval('1'); new Function('return id`x`')")
}

// a site is the offset its template ends at, so one function compiled alone
// numbers its sites the same as the whole unit does
pub fn template_sites_are_distinct_source_offsets_test() {
  let sites = all_template_sites(compile(tagged_source))
  assert list.sort(sites, int.compare) == [48, 86, 103, 137, 161, 177, 218, 266]
}
