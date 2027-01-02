//// makes modules of bytes and instances of modules

import arc/host.{type Context, Untraced}
import arc/internal/tree_array
import arc/internal/tuple_array
import arc/rt/types.{type JsVal, KBig, KHandle, KNum, classify, mk_string}
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/wasm/code.{type Value}
import spark/wasm/decode
import spark/wasm/instance.{
  type Compiled, type Function, type Hooks, type Item, type Outcome, type State,
  Compiled, GlobalItem, Imported, Instance, InstanceItem, JsFunction, MemoryItem,
  NotMade, Own, TableItem, TagItem, WasmFunction,
}
import spark/wasm/lower
import spark/wasm/module.{
  type Extern, type Limits, type Module, type Problem,
  type ValueType, Active, Declared, FuncExtern, FuncKind, GlobalExtern,
  GlobalKind, MemoryExtern, MemoryKind, Passive, Problem, TableExtern, TableKind,
  TagExtern, TagKind,
}

/// the module, or what's wrong with it
pub fn compile(bytes: BitArray) -> Result(Compiled, String) {
  use <- bool.guard(bytes == <<>>, Error("BufferSource argument is empty"))
  {
    use module <- result.try(decode.decode(bytes))
    let declared = lower.declared(module)
    use declared <- result.try(declared)
    use Nil <- result.try(constants(module))
    let imported =
      tuple_array.size(module.functions) - tuple_array.size(module.bodies)
    use Nil <- result.map(functions(module, declared, imported, 0))
    Compiled(module:, bytes:, declared:)
  }
  |> result.map_error(fn(problem) {
    problem.message <> " @+" <> int.to_string(problem.offset)
  })
}

fn functions(
  module: Module,
  declared,
  imported: Int,
  index: Int,
) -> Result(Nil, Problem) {
  use <- bool.guard(index >= tuple_array.size(module.bodies), Ok(Nil))
  case lower.function(module, declared, index) {
    Ok(_) -> functions(module, declared, imported, index + 1)
    Error(Problem(message:, offset:)) -> {
      let at = imported + index
      let name = case
        list.find(module.exports, fn(export) {
          export.kind == FuncKind && export.index == at
        })
      {
        Ok(export) -> ":\"" <> export.name <> "\""
        Error(Nil) -> ""
      }
      let function = "#" <> int.to_string(at) <> name
      let message = "Compiling function " <> function <> " failed: " <> message
      Error(Problem(message:, offset:))
    }
  }
}

fn constants(module: Module) -> Result(Nil, Problem) {
  let globals = tuple_array.size(module.globals)
  let imported = globals - list.length(module.global_inits)
  let check = fn(code, type_, visible) {
    lower.constant(module, code, type_, visible) |> result.replace(Nil)
  }
  let first_table =
    tuple_array.size(module.tables) - list.length(module.table_inits)
  let table_inits =
    list.index_map(module.table_inits, fn(init, index) { #(init, index) })
  use Nil <- result.try({
    use #(init, index) <- list.try_each(table_inits)
    case init {
      Some(code) -> {
        let table =
          tuple_array.get_unchecked(first_table + index, module.tables)
        check(code, table.element, imported)
      }
      None -> Ok(Nil)
    }
  })
  let inits =
    list.index_map(module.global_inits, fn(init, index) { #(init, index) })
  use Nil <- result.try({
    use #(init, index) <- list.try_each(inits)
    let at = imported + index
    check(init, tuple_array.get_unchecked(at, module.globals).value, at)
  })
  use Nil <- result.try({
    use segment <- list.try_each(tuple_array.to_list(module.elements))
    use Nil <- result.try(case segment.placement {
      Active(index:, offset:) -> {
        let table = tuple_array.get_unchecked(index, module.tables)
        use <- bool.lazy_guard(
          !module.is_subtype(segment.type_, of: table.element),
          fn() {
            let message =
              "Element segment of type "
              <> lower.type_name(Some(segment.type_))
              <> " is not a subtype of referenced table "
              <> int.to_string(index)
              <> " (type "
              <> lower.type_name(Some(table.element))
              <> ")"
            Error(Problem(message:, offset: offset.offset))
          },
        )
        check(offset, address_type(table.limits), globals)
      }
      Passive | Declared -> Ok(Nil)
    })
    case segment.items {
      module.Functions(_) -> Ok(Nil)
      module.Expressions(codes) ->
        list.try_each(codes, check(_, segment.type_, globals))
    }
  })
  use segment <- list.try_each(tuple_array.to_list(module.data))
  case segment.placement {
    Active(index:, offset:) -> {
      let limits = tuple_array.get_unchecked(index, module.memories)
      check(offset, address_type(limits), globals)
    }
    Passive | Declared -> Ok(Nil)
  }
}

fn address_type(limits: Limits) -> ValueType {
  case limits.is_64 {
    True -> module.I64
    False -> module.I32
  }
}

// --- instances

/// what js gives for an import: a function, an item or a number
pub type Given {
  Given(value: JsVal, is_suspending: Bool)
}

type Imports {
  Imports(
    functions: List(Function),
    memory: Option(JsVal),
    tables: List(JsVal),
    globals: List(Variable),
    tags: List(JsVal),
  )
}

type Variable {
  /// others can see it
  InItem(JsVal)
  Fixed(Value)
}

/// what's wrong with an import, and with which
pub type LinkProblem {
  LinkProblem(import_: Option(Int), message: String)
}

fn imports(
  ctx: Context(Item),
  hooks: Hooks,
  module: Module,
  given: List(Given),
) -> #(Result(Imports, LinkProblem), Context(Item)) {
  let none =
    Imports(functions: [], memory: None, tables: [], globals: [], tags: [])
  let pairs = list.zip(module.imports, given)
  let #(ctx, result) =
    list.index_fold(pairs, #(ctx, Ok(none)), fn(acc, pair, index) {
      case acc {
        #(ctx, Ok(so_far)) -> {
          let #(import_, given) = pair
          let #(result, ctx) =
            import_one(ctx, hooks, so_far, import_.type_, given, index)
          #(ctx, result)
        }
        #(_, Error(_)) -> acc
      }
    })
  let reversed = {
    use Imports(functions:, memory:, tables:, globals:, tags:) <- result.map(
      result,
    )
    Imports(
      functions: list.reverse(functions),
      memory:,
      tables: list.reverse(tables),
      globals: list.reverse(globals),
      tags: list.reverse(tags),
    )
  }
  #(reversed, ctx)
}

// whatever js hasn't looked at yet, which is most types
fn import_one(
  ctx: Context(Item),
  hooks: Hooks,
  so_far: Imports,
  type_: Extern,
  given: Given,
  index: Int,
) -> #(Result(Imports, LinkProblem), Context(Item)) {
  let mismatch = fn(message) {
    Error(LinkProblem(import_: Some(index), message:))
  }
  let item = host.read_host(ctx, given.value)
  case type_, item {
    FuncExtern(type_:), Some(instance.FunctionItem(reference)) ->
      case reference.type_ == type_ {
        True -> {
          let functions = [WasmFunction(reference), ..so_far.functions]
          #(Ok(Imports(..so_far, functions:)), ctx)
        }
        False -> #(
          mismatch("imported function does not match the expected type"),
          ctx,
        )
      }
    FuncExtern(type_:), _ -> {
      let Given(value:, is_suspending:) = given
      let function = JsFunction(function: value, type_:, is_suspending:)
      let functions = [function, ..so_far.functions]
      #(Ok(Imports(..so_far, functions:)), ctx)
    }
    MemoryExtern(limits: wanted), Some(MemoryItem(limits:, ..)) -> {
      let pages = instance.memory_size(ctx, given.value) / instance.page
      let result = case memory_problem(pages, limits, wanted) {
        Some(message) -> mismatch(message)
        None -> Ok(Imports(..so_far, memory: Some(given.value)))
      }
      #(result, ctx)
    }
    TableExtern(type_: wanted), Some(TableItem(type_:, entries:)) -> {
      let at = int.to_string(index)
      let size = tree_array.size(entries)
      let result = case type_.element == wanted.element {
        False -> mismatch("imported table does not match the expected type")
        True ->
          case table_problem(size, type_.limits, wanted.limits) {
            Some(message) ->
              Error(LinkProblem(
                import_: None,
                message: "table import " <> at <> message,
              ))
            None ->
              Ok(Imports(..so_far, tables: [given.value, ..so_far.tables]))
          }
      }
      #(result, ctx)
    }
    GlobalExtern(type_: wanted), Some(GlobalItem(type_:, ..)) -> {
      let fits = case wanted.is_mutable {
        True -> type_.value == wanted.value
        False -> module.is_subtype(type_.value, of: wanted.value)
      }
      let result = case type_.is_mutable == wanted.is_mutable, fits {
        False, _ ->
          mismatch("imported global does not match the expected mutability")
        True, False ->
          mismatch("imported global does not match the expected type")
        True, True -> {
          let globals = [InItem(given.value), ..so_far.globals]
          Ok(Imports(..so_far, globals:))
        }
      }
      #(result, ctx)
    }
    GlobalExtern(type_: wanted), _ -> {
      use <- bool.guard(!fits_global(wanted.value, given.value), #(
        mismatch(
          "global import must be a number, valid Wasm reference, or WebAssembly.Global object",
        ),
        ctx,
      ))
      let #(value, ctx) =
        instance.to_wasm(ctx, hooks, wanted.value, given.value)
      case value {
        Ok(value) -> {
          let globals = [Fixed(value), ..so_far.globals]
          #(Ok(Imports(..so_far, globals:)), ctx)
        }
        Error(_) -> #(
          mismatch("imported global does not match the expected type"),
          ctx,
        )
      }
    }
    TagExtern(type_: wanted), Some(TagItem(type_:)) if type_ == wanted -> #(
      Ok(Imports(..so_far, tags: [given.value, ..so_far.tags])),
      ctx,
    )
    TagExtern(..), _ -> #(
      mismatch("imported tag does not match the expected type"),
      ctx,
    )
    MemoryExtern(..), _ | TableExtern(..), _ ->
      panic as "js passes only items for memories and tables"
  }
}

fn fits_global(type_: ValueType, value: JsVal) -> Bool {
  case type_, classify(value) {
    module.I32, KNum(_) | module.F32, KNum(_) | module.F64, KNum(_) -> True
    module.I64, KBig(_) -> True
    module.Ref(heap: module.AnyExtern, ..), _ -> True
    module.Ref(..), KHandle(_) -> True
    module.Ref(..), types.KNull -> True
    _, _ -> False
  }
}

fn memory_problem(pages: Int, has: Limits, wanted: Limits) -> Option(String) {
  let n = int.to_string
  case has.max, wanted.max {
    _, _ if has.is_64 != wanted.is_64 ->
      Some(
        "cannot import "
        <> address_name(has)
        <> " memory as "
        <> address_name(wanted),
      )
    _, _ if pages < wanted.min ->
      Some(
        "memory import has "
        <> n(pages)
        <> " pages which is smaller than the declared initial of "
        <> n(wanted.min),
      )
    None, Some(_) ->
      Some("memory import has no maximum limit, expected at most 4294967295")
    Some(max), Some(most) if max > most ->
      Some(
        "memory import has a larger maximum size "
        <> n(max)
        <> " than the module's declared maximum "
        <> n(most),
      )
    _, _ if has.is_shared != wanted.is_shared ->
      Some(
        "mismatch in shared state of memory, declared = "
        <> flag(wanted.is_shared)
        <> ", imported = "
        <> flag(has.is_shared),
      )
    _, _ -> None
  }
}

fn flag(is_set: Bool) -> String {
  case is_set {
    True -> "1"
    False -> "0"
  }
}

fn address_name(limits: Limits) -> String {
  case limits.is_64 {
    True -> "memory64"
    False -> "memory32"
  }
}

fn table_problem(size: Int, has: Limits, wanted: Limits) -> Option(String) {
  let n = int.to_string
  case has.max, wanted.max {
    _, _ if size < wanted.min ->
      Some(" is smaller than initial " <> n(wanted.min) <> ", got " <> n(size))
    None, Some(most) -> Some(" has no maximum length; required: " <> n(most))
    Some(max), Some(most) if max > most ->
      Some(
        " has a larger maximum size "
        <> n(max)
        <> " than the module's declared maximum "
        <> n(most),
      )
    _, _ -> None
  }
}

type Start {
  SetGlobal(index: Int, value: code.Expression)
  FillNewTable(table: Int, value: code.Expression)
  PlaceElements(index: Int, table: Int, offset: code.Expression)
  PlaceData(index: Int, offset: code.Expression)
  DropElements(index: Int)
}

@external(erlang, "spark_wasm_ffi", "initialised")
fn initialised(steps: List(Start), state: State) -> Outcome

pub type Failure {
  NotLinked(LinkProblem)
  /// what it throws to js
  Threw(JsVal)
}

pub fn instantiate(
  ctx: Context(Item),
  hooks: Hooks,
  compiled: Compiled,
  given: List(Given),
) -> #(Result(JsVal, Failure), Context(Item)) {
  let module = compiled.module
  case imports(ctx, hooks, module, given) {
    #(Error(problem), ctx) -> #(Error(NotLinked(problem)), ctx)
    #(Ok(imports), ctx) -> {
      let #(at, ctx) = new_instance(ctx, hooks, compiled, imports)
      let outcome =
        instance.enter(ctx, at, can_suspend: False)
        |> initialised(steps(module), _)
      let #(result, ctx) = finished(hooks, outcome)
      case result, module.start {
        Ok(Nil), Some(start) -> {
          let instance = instance.instance(ctx, at)
          let reference = instance.reference_in(instance, at, start)
          let #(result, ctx) =
            instance.enter(ctx, at, can_suspend: False)
            |> instance.run_reference(reference, [], _)
            |> finished(hooks, _)
          #(result.replace(result, at), ctx)
        }
        _, _ -> #(result.replace(result, at), ctx)
      }
    }
  }
}

fn finished(
  hooks: Hooks,
  outcome: Outcome,
) -> #(Result(Nil, Failure), Context(Item)) {
  let no_results = module.FuncType(params: [], results: [])
  case instance.outcome(outcome, hooks, no_results) {
    #(Ok(_), ctx) -> #(Ok(Nil), ctx)
    #(Error(thrown), ctx) -> #(Error(Threw(thrown)), ctx)
  }
}

fn steps(module: Module) -> List(Start) {
  let constant = fn(code, type_) { instance.constant(module, code, type_) }
  let first_table =
    tuple_array.size(module.tables) - list.length(module.table_inits)
  let tables =
    list.index_map(module.table_inits, fn(init, index) {
      let at = first_table + index
      let type_ = tuple_array.get_unchecked(at, module.tables).element
      use code <- option.map(init)
      FillNewTable(at, constant(code, type_))
    })
    |> option.values
  let first_global =
    tuple_array.size(module.globals) - list.length(module.global_inits)
  let globals =
    list.index_map(module.global_inits, fn(code, index) {
      let at = first_global + index
      let type_ = tuple_array.get_unchecked(at, module.globals).value
      SetGlobal(at, constant(code, type_))
    })
  let elements =
    list.index_map(tuple_array.to_list(module.elements), fn(segment, index) {
      case segment.placement {
        Active(index: table, offset:) -> {
          let limits = tuple_array.get_unchecked(table, module.tables).limits
          let offset = constant(offset, address_type(limits))
          Some(PlaceElements(index:, table:, offset:))
        }
        Declared -> Some(DropElements(index:))
        Passive -> None
      }
    })
    |> option.values
  let data =
    list.index_map(tuple_array.to_list(module.data), fn(segment, index) {
      case segment.placement {
        Active(index: memory, offset:) -> {
          let limits = tuple_array.get_unchecked(memory, module.memories)
          let offset = constant(offset, address_type(limits))
          Some(PlaceData(index:, offset:))
        }
        Passive | Declared -> None
      }
    })
    |> option.values
  list.flatten([globals, tables, elements, data])
}

fn new_instance(
  ctx: Context(Item),
  hooks: Hooks,
  compiled: Compiled,
  imports: Imports,
) -> #(JsVal, Context(Item)) {
  let module = compiled.module
  let Imports(functions:, memory:, tables:, globals:, tags:) = imports
  let #(memory, ctx) = case memory, tuple_array.to_list(module.memories) {
    None, [limits, ..] -> {
      let #(memory, ctx) = instance.new_memory(ctx, limits)
      #(Some(memory), ctx)
    }
    _, _ -> #(memory, ctx)
  }
  let #(ctx, tables) =
    list.drop(tuple_array.to_list(module.tables), list.length(tables))
    |> list.map_fold(ctx, fn(ctx, type_: module.TableType) {
      let value = instance.default(type_.element)
      swap(instance.new_table(ctx, type_, type_.limits.min, value))
    })
    |> with_first(tables)
  let #(ctx, tags) =
    list.drop(tuple_array.to_list(module.tags), list.length(tags))
    |> list.map_fold(ctx, fn(ctx, type_) {
      swap(host.alloc_host_object(ctx, TagItem(type_:), None))
    })
    |> with_first(tags)
  let exported =
    list.filter_map(module.exports, fn(export) {
      case export.kind {
        GlobalKind -> Ok(export.index)
        _ -> Error(Nil)
      }
    })
  let types = tuple_array.to_list(module.globals)
  let #(#(ctx, shared), globals) =
    pad(list.map(globals, Some), list.length(types))
    |> list.zip(types, _)
    |> list.index_map(fn(global, index) { #(global, index) })
    |> list.map_fold(#(ctx, []), fn(acc, global) {
      let #(ctx, shared) = acc
      let #(#(type_, given), index) = global
      let value = case given {
        Some(Fixed(value)) -> value
        Some(InItem(_)) | None -> instance.default(type_.value)
      }
      case given, list.contains(exported, index) {
        Some(InItem(item)), _ -> #(#(ctx, [#(index, item), ..shared]), value)
        _, True -> {
          let #(item, ctx) =
            host.alloc_host_object(ctx, GlobalItem(type_:, value:), None)
          #(#(ctx, [#(index, item), ..shared]), value)
        }
        _, False -> #(acc, value)
      }
    })
  let codes =
    list.append(
      list.map(functions, fn(_) { Imported }),
      list.repeat(NotMade, tuple_array.size(module.bodies)),
    )
  Instance(
    compiled: Untraced(compiled),
    hooks:,
    functions: tuple_array.from_list(functions),
    memory:,
    tables:,
    shared:,
    tags: tuple_array.from_list(tags),
    made: dict.new(),
    own: Own(
      codes: Untraced(tuple_array.from_list(codes)),
      globals: tuple_array.from_list(globals),
      dropped: [],
    ),
  )
  |> InstanceItem
  |> host.alloc_host_object(ctx, _, None)
}

fn swap(pair: #(a, b)) -> #(b, a) {
  #(pair.1, pair.0)
}

fn with_first(made: #(ctx, List(a)), first: List(a)) -> #(ctx, List(a)) {
  #(made.0, list.append(first, made.1))
}

fn pad(items: List(Option(a)), size: Int) -> List(Option(a)) {
  list.append(items, list.repeat(None, size - list.length(items)))
}

/// for each export its name, its kind, and its function or item
pub fn exports(
  ctx: Context(Item),
  hooks: Hooks,
  at: JsVal,
) -> #(List(JsVal), Context(Item)) {
  let instance = instance.instance(ctx, at)
  let module = instance.compiled.value.module
  let #(ctx, exports) =
    list.map_fold(module.exports, ctx, fn(ctx, export) {
      let #(value, ctx) = case export.kind {
        FuncKind ->
          instance.reference_in(instance, at, export.index)
          |> instance.js_function(ctx, hooks, _)
        TableKind -> #(nth(instance.tables, export.index), ctx)
        MemoryKind -> {
          let assert Some(memory) = instance.memory
          #(memory, ctx)
        }
        GlobalKind -> {
          let assert Ok(item) = list.key_find(instance.shared, export.index)
          #(item, ctx)
        }
        TagKind -> #(
          tuple_array.get_unchecked(export.index, instance.tags),
          ctx,
        )
      }
      #(ctx, [mk_string(export.name), mk_string(kind_name(export.kind)), value])
    })
  #(list.flatten(exports), ctx)
}

fn nth(items: List(a), index: Int) -> a {
  let assert Ok(item) = list.first(list.drop(items, index))
  item
}

pub fn kind_name(kind: module.Kind) -> String {
  case kind {
    FuncKind -> "function"
    TableKind -> "table"
    MemoryKind -> "memory"
    GlobalKind -> "global"
    TagKind -> "tag"
  }
}

pub fn extern_kind(type_: Extern) -> module.Kind {
  case type_ {
    FuncExtern(..) -> FuncKind
    TableExtern(..) -> TableKind
    MemoryExtern(..) -> MemoryKind
    GlobalExtern(..) -> GlobalKind
    TagExtern(..) -> TagKind
  }
}
