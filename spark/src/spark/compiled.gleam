import arc/bytecode/opcode.{KeepUnitText}
import arc/compiler
import arc/compiler/compile_task
import arc/internal/tuple_array
import arc/module.{type CompiledModule, CompiledModule}
import arc/module/specifier
import arc/module/summary.{type ModuleRequest}
import arc/parser
import arc/rt/bytecode.{type FuncTemplate, FuncTemplate}
import arc/rt/types.{type UnitOrigin, UnitOrigin}
import gleam/bit_array
import gleam/result
import gleam/string

/// what arc compiled, in the form that node's compile cache keeps in a file
type Saved {
  SavedFunction(template: FuncTemplate)
  SavedModule(compiled: CompiledModule, requests: List(ModuleRequest))
}

/// compiles a script that gives a function with these parameters, whose body is
/// the source. Functions inside it compile when they're first called
pub fn function(
  source: String,
  parameters: List(String),
) -> Result(FuncTemplate, String) {
  let size = string.byte_size(source)
  let lazy = size >= compile_task.few_bytes
  let compiled = {
    use <- compile_task.run(size, lazy:)
    use #(body, scopes) <- result.try(
      parser.parse_function_body_alone(source, parameters:, lazy:)
      |> result.map_error(parser.error_to_string),
    )
    compiler.compile_eval(body, scopes)
    |> result.map_error(compiler.error_message)
  }
  case lazy {
    True -> result.map(compiled, bytecode.shared)
    False -> compiled
  }
}

/// that as bytes, without the text it was compiled from
pub fn save_function(template: FuncTemplate) -> BitArray {
  pack(SavedFunction(with_text(template, <<>>)))
}

/// what `save_function` made the bytes of, if this build of arc made
/// them. Whoever can write them can have any code run, as with node's own
pub fn load_function(
  bytes: BitArray,
  source: String,
) -> Result(FuncTemplate, Nil) {
  let saved = {
    use <- compile_task.run(string.byte_size(source), lazy: True)
    unpack(bytes)
  }
  case saved {
    Ok(SavedFunction(template:)) ->
      Ok(with_text(bytecode.shared(template), bit_array.from_string(source)))
    Ok(SavedModule(..)) | Error(Nil) -> Error(Nil)
  }
}

/// the same for a module
pub fn save_module(
  compiled: CompiledModule,
  requests: List(ModuleRequest),
) -> BitArray {
  let origin = UnitOrigin(name: "", first_line: 1, referrer: "")
  CompiledModule(..compiled, specifier: specifier.resolved(""), origin:)
  |> SavedModule(requests)
  |> pack
}

pub fn load_module(
  bytes: BitArray,
  specifier: specifier.Resolved,
  origin: UnitOrigin,
) -> Result(#(CompiledModule, List(ModuleRequest)), Nil) {
  case unpack(bytes) {
    Ok(SavedModule(compiled:, requests:)) -> {
      let template = bytecode.shared(compiled.template)
      Ok(#(CompiledModule(..compiled, specifier:, origin:, template:), requests))
    }
    Ok(SavedFunction(..)) | Error(Nil) -> Error(Nil)
  }
}

// what later compiles the functions inside has the whole text in an op
fn with_text(template: FuncTemplate, text: BitArray) -> FuncTemplate {
  case tuple_array.element(1, template.bytecode) {
    KeepUnitText(is_module:, ..) -> {
      let op = KeepUnitText(bytes: text, is_module:)
      let bytecode = tuple_array.set_element(1, template.bytecode, op)
      FuncTemplate(..template, bytecode:)
    }
    _ -> template
  }
}

/// eight hex digits that differ between builds that compile differently
@external(erlang, "spark_compiled_ffi", "tag")
pub fn tag() -> String

@external(erlang, "spark_compiled_ffi", "pack")
fn pack(saved: Saved) -> BitArray

@external(erlang, "spark_compiled_ffi", "unpack")
fn unpack(bytes: BitArray) -> Result(Saved, Nil)
