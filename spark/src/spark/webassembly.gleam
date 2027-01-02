import arc/host.{type Context, type HostMethod, Context, HostMethod, Untraced}
import arc/internal/tree_array
import arc/internal/tuple_array
import arc/rt/types.{type JsVal, mk_bool, mk_int, mk_string, mk_undefined} as _
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/builtin.{type Builtin, Builtin}
import spark/js
import spark/natives
import spark/wasm/code.{type Value}
import spark/wasm/instance.{
  type Hooks, type Item, Exception, ExceptionItem, FunctionItem, GlobalItem,
  Hooks, HooksItem, KnownItem, MemoryItem, ModuleItem, TableItem, TagItem,
}
import spark/wasm/link.{Given, LinkProblem, NotLinked, Threw}
import spark/wasm/module.{type ValueType, GlobalType, Limits, TableType}
import spark/wasm/types.{type Known}

/// the `WebAssembly` global. Its code runs as Erlang functions that are made of each
/// WebAssembly function when it's first called. Structs and arrays are objects in arc's
/// heap, and go when nothing has them any more. Types can have v128 in them, but there
/// are no SIMD instructions, threads or modules with more than one memory
pub fn builtin() -> Builtin(host) {
  Builtin(
    specifier: "spark:webassembly",
    source: js.webassembly,
    natives: fn(_io) { natives(host.new_brand()) },
    dependencies: ["spark:internal"],
    optional: ["spark:fetch"],
    exports: ["WebAssembly"],
    globals: ["WebAssembly"],
  )
}

type Answer =
  #(Result(JsVal, JsVal), Context(Item))

fn natives(brand: host.Brand(Item)) -> List(HostMethod(host)) {
  let native = fn(name, arity, body: fn(Context(Item), List(JsVal)) -> Answer) {
    HostMethod(name, arity, fn(ctx: Context(host), args, _this) {
      // so that nothing holds on to the heap as it was
      let Context(agent:, new_target:, brand: outside) = ctx
      let #(result, inside) = body(host.from_agent(agent, brand), args)
      #(result, Context(agent: inside.agent, new_target:, brand: outside))
    })
  }
  // those that make or look at values that js has an object for need the hooks
  let hooked = fn(name, arity, body) {
    use ctx, args <- native(name, arity)
    let assert [hooks, ..args] = args
    let assert HooksItem(hooks) = instance.read(ctx, hooks)
    body(ctx, hooks, args)
  }
  [
    // function, itemOf, exception, exceptionOf, error. Gives the hooks and the
    // item of WebAssembly.JSTag
    native("start", 5, fn(ctx, args) {
      let assert [function, item_of, exception, exception_of, error] = args
      let #(type_, known) =
        types.signature(types.new(), tag_type([module.extern_ref]))
      let #(js_tag, ctx) = alloc(ctx, TagItem(type_:))
      let #(known, ctx) = alloc(ctx, KnownItem(Untraced(known)))
      let #(hooks, ctx) =
        Hooks(
          function:,
          item_of:,
          exception:,
          exception_of:,
          error:,
          js_tag:,
          known:,
        )
        |> HooksItem
        |> alloc(ctx, _)
      array(ctx, [hooks, js_tag])
    }),
    // the module's item, or what's wrong with the bytes
    hooked("compile", 2, fn(ctx, hooks, args) {
      use bytes, ctx <- natives.bytes(ctx, args, 0)
      case link.compile(bytes, known(ctx, hooks)) {
        Ok(#(compiled, known)) -> {
          let ctx = with_known(ctx, hooks, known)
          given(alloc(ctx, ModuleItem(Untraced(compiled))))
        }
        Error(message) -> #(Ok(mk_string(message)), ctx)
      }
    }),
    hooked("isValid", 2, fn(ctx, hooks, args) {
      use bytes, ctx <- natives.bytes(ctx, args, 0)
      let compiled = link.compile(bytes, known(ctx, hooks))
      #(Ok(mk_bool(result.is_ok(compiled))), ctx)
    }),
    // module, name and kind of each, its type if it's a function or a global,
    // whether it's a global that can change, and where in the bytes it is
    native("imports", 1, fn(ctx, args) {
      let assert ModuleItem(Untraced(compiled)) = item(ctx, args, 0)
      let #(ctx, imports) =
        list.map_fold(compiled.module.imports, ctx, fn(ctx, import_) {
          let kind = link.extern_kind(import_.type_)
          let #(type_, is_mutable) = case import_.type_ {
            module.GlobalExtern(GlobalType(value:, is_mutable:)) -> #(
              type_name(value),
              is_mutable,
            )
            module.FuncExtern(type_:) -> #(signature(type_.type_), False)
            _ -> #("", False)
          }
          let #(import_, ctx) =
            [
              mk_string(import_.module),
              mk_string(import_.name),
              mk_string(link.kind_name(kind)),
              mk_string(type_),
              mk_bool(is_mutable),
              mk_int(import_.offset),
            ]
            |> host.array(ctx, _)
          #(ctx, import_)
        })
      array(ctx, imports)
    }),
    // name and kind of each
    native("exports", 1, fn(ctx, args) {
      let assert ModuleItem(Untraced(compiled)) = item(ctx, args, 0)
      list.flat_map(compiled.module.exports, fn(export) {
        [mk_string(export.name), mk_string(link.kind_name(export.kind))]
      })
      |> array(ctx, _)
    }),
    native("customs", 2, fn(ctx, args) {
      let assert ModuleItem(Untraced(compiled)) = item(ctx, args, 0)
      use name, ctx <- natives.text(ctx, args, 1)
      let #(ctx, found) =
        list.filter(compiled.module.customs, fn(custom) { custom.0 == name })
        |> list.map_fold(ctx, fn(ctx, custom) {
          let #(buffer, ctx) = host.array_buffer(ctx, custom.1)
          #(ctx, buffer)
        })
      array(ctx, found)
    }),
    // the module, then for each import its value and whether it can suspend the
    // code. Gives the instance's item, or a message if an import doesn't fit, which
    // has the import's number in front if it is about one
    hooked("instantiate", 2, fn(ctx, hooks, args) {
      let assert ModuleItem(Untraced(compiled)) = item(ctx, args, 0)
      let given =
        list.sized_chunk(list.drop(args, 1), 2)
        |> list.map(fn(pair) {
          let assert [value, is_suspending] = pair
          Given(value:, is_suspending: is_suspending == mk_bool(True))
        })
      case link.instantiate(ctx, hooks, compiled, given) {
        #(Ok(instance), ctx) -> #(Ok(instance), ctx)
        #(Error(Threw(thrown)), ctx) -> #(Error(thrown), ctx)
        #(Error(NotLinked(LinkProblem(import_:, message:))), ctx) ->
          array(ctx, [
            option.map(import_, mk_int) |> option.unwrap(mk_undefined()),
            mk_string(message),
          ])
      }
    }),
    hooked("exported", 2, fn(ctx, hooks, args) {
      let #(exports, ctx) = link.exports(ctx, hooks, host.first_arg(args))
      array(ctx, exports)
    }),
    hooked("call", 2, fn(ctx, hooks, args) {
      let assert FunctionItem(reference) = item(ctx, args, 0)
      let args = list.drop(args, 1)
      case instance.call(ctx, hooks, reference, args, can_suspend: False) {
        #(Ok(instance.Returned(value)), ctx) -> #(Ok(value), ctx)
        #(Ok(instance.WaitsFor(..)), _) -> panic as "it can't suspend"
        #(Error(thrown), ctx) -> #(Error(thrown), ctx)
      }
    }),
    // gives [result], or [promise, stack] if it waits for that promise. `resume`
    // does the same
    hooked("callPromising", 2, fn(ctx, hooks, args) {
      let assert FunctionItem(reference) = item(ctx, args, 0)
      instance.call(
        ctx,
        hooks,
        reference,
        list.drop(args, 1),
        can_suspend: True,
      )
      |> waiting
    }),
    // a stack, and the promise's value, or true and what it was rejected with
    hooked("resume", 4, fn(ctx, hooks, args) {
      let value = host.arg_at(args, 1)
      let result = case host.arg_at(args, 2) == mk_bool(True) {
        True -> Error(value)
        False -> Ok(value)
      }
      instance.resume(ctx, hooks, host.first_arg(args), result)
      |> waiting
    }),
    // initial and maximum pages, whether it's shared and whether addresses have 64
    // bits
    native("newMemory", 4, fn(ctx, args) {
      use limits, ctx <- limits(ctx, args, 0)
      given(instance.new_memory(ctx, limits))
    }),
    native("memoryBuffer", 1, fn(ctx, args) {
      let assert MemoryItem(buffer:, ..) = item(ctx, args, 0)
      #(Ok(buffer), ctx)
    }),
    native("memoryLimits", 1, fn(ctx, args) {
      let assert MemoryItem(limits:, ..) = item(ctx, args, 0)
      array(ctx, [maybe(limits.max), mk_bool(limits.is_64)])
    }),
    // how many pages there were, or nothing if there can't be so many
    native("growMemory", 2, fn(ctx, args) {
      use by, ctx <- natives.whole(ctx, args, 1)
      let #(before, ctx) = instance.grow_memory(ctx, host.first_arg(args), by)
      #(Ok(maybe(before)), ctx)
    }),
    // a new buffer for it, that can be resized or not
    native("bufferAgain", 2, fn(ctx, args) {
      let is_resizable = host.arg_at(args, 1) == mk_bool(True)
      let memory = host.first_arg(args)
      let ctx = instance.with_resizable(ctx, memory, is_resizable)
      #(Ok(mk_undefined()), ctx)
    }),
    // the element's type, initial and maximum size, false, whether its indices have
    // 64 bits, and a value. Like the others that get a value here, it gives a message
    // if that doesn't fit
    hooked("newTable", 6, fn(ctx, hooks, args) {
      use name, ctx <- natives.text(ctx, args, 0)
      use limits, ctx <- limits(ctx, args, 1)
      let element = type_of(name)
      use value, ctx <- value(ctx, hooks, element, args, 5)
      let type_ = TableType(element:, limits:)
      given(instance.new_table(ctx, type_, tuple_array.from_list([]), value))
    }),
    native("tableSize", 1, fn(ctx, args) {
      let assert TableItem(entries:, ..) = item(ctx, args, 0)
      #(Ok(mk_int(tree_array.size(entries))), ctx)
    }),
    // the element's type, whether indices have 64 bits, and whether there has to be
    // a value for each entry
    native("tableType", 1, fn(ctx, args) {
      let assert TableItem(type_:, name:, ..) = item(ctx, args, 0)
      array(ctx, [
        mk_string(name),
        mk_bool(type_.limits.is_64),
        mk_bool(!module.has_default(type_.element)),
      ])
    }),
    hooked("tableGet", 3, fn(ctx, hooks, args) {
      let assert TableItem(type_:, entries:, ..) = item(ctx, args, 0)
      use at, ctx <- natives.whole(ctx, args, 1)
      let assert Some(value) = tree_array.get(at, entries)
      given(instance.to_js(ctx, hooks, type_.element, value))
    }),
    hooked("tableSet", 4, fn(ctx, hooks, args) {
      let assert TableItem(type_:, entries:, ..) = item(ctx, args, 0)
      use at, ctx <- natives.whole(ctx, args, 1)
      use value, ctx <- value(ctx, hooks, type_.element, args, 2)
      let entries = tree_array.set(at, value, entries)
      let ctx = instance.with_entries(ctx, host.first_arg(args), entries)
      #(Ok(mk_undefined()), ctx)
    }),
    // gives whether there was room
    hooked("tableGrow", 4, fn(ctx, hooks, args) {
      let assert TableItem(type_:, entries:, ..) = item(ctx, args, 0)
      use by, ctx <- natives.whole(ctx, args, 1)
      use value, ctx <- value(ctx, hooks, type_.element, args, 2)
      let most = option.unwrap(type_.limits.max, 0xffffffff)
      case instance.grown(entries, by, value, most) {
        Ok(entries) -> {
          let ctx = instance.with_entries(ctx, host.first_arg(args), entries)
          #(Ok(mk_bool(True)), ctx)
        }
        Error(Nil) -> #(Ok(mk_bool(False)), ctx)
      }
    }),
    // its type, whether it can change, and a value
    hooked("newGlobal", 4, fn(ctx, hooks, args) {
      use name, ctx <- natives.text(ctx, args, 0)
      let type_ = type_of(name)
      let is_mutable = host.arg_at(args, 1) == mk_bool(True)
      use value, ctx <- value(ctx, hooks, type_, args, 2)
      let type_ = GlobalType(value: type_, is_mutable:)
      given(alloc(ctx, GlobalItem(type_:, value:)))
    }),
    native("globalType", 1, fn(ctx, args) {
      let assert GlobalItem(type_:, ..) = item(ctx, args, 0)
      let name = type_name(type_.value)
      array(ctx, [mk_string(name), mk_bool(type_.is_mutable)])
    }),
    hooked("globalGet", 2, fn(ctx, hooks, args) {
      let assert GlobalItem(type_:, value:) = item(ctx, args, 0)
      given(instance.to_js(ctx, hooks, type_.value, value))
    }),
    hooked("globalSet", 3, fn(ctx, hooks, args) {
      let assert GlobalItem(type_:, ..) = item(ctx, args, 0)
      use value, ctx <- value(ctx, hooks, type_.value, args, 1)
      let item = GlobalItem(type_:, value:)
      let ctx = host.write_host(ctx, host.first_arg(args), item)
      #(Ok(mk_undefined()), ctx)
    }),
    // the types of its parameters
    hooked("newTag", 2, fn(ctx, hooks, args) {
      use names, ctx <- natives.texts(ctx, args, 0)
      let type_ = tag_type(list.map(names, type_of))
      let #(type_, known) = types.signature(known(ctx, hooks), type_)
      given(alloc(with_known(ctx, hooks, known), TagItem(type_:)))
    }),
    native("tagSize", 1, fn(ctx, args) {
      let assert TagItem(type_:) = item(ctx, args, 0)
      #(Ok(mk_int(list.length(type_.type_.params))), ctx)
    }),
    // a tag and its values
    hooked("newException", 3, fn(ctx, hooks, args) {
      let assert TagItem(type_: module.Signature(type_:, ..)) =
        item(ctx, args, 0)
      let #(ctx, values) =
        list.zip(type_.params, list.drop(args, 1))
        |> list.map_fold(ctx, fn(ctx, value) {
          let #(value, ctx) = converted(ctx, hooks, value.0, value.1)
          #(ctx, value)
        })
      case result.all(values) {
        Ok(values) -> {
          let tag = host.first_arg(args)
          Exception(tag:, type_:, values:, thrown: None)
          |> ExceptionItem
          |> alloc(ctx, _)
          |> given
        }
        Error(answer) -> #(answer, ctx)
      }
    }),
    native("isOfTag", 2, fn(ctx, args) {
      let assert ExceptionItem(Exception(tag:, ..)) = item(ctx, args, 0)
      #(Ok(mk_bool(tag == host.arg_at(args, 1))), ctx)
    }),
    hooked("exceptionValue", 3, fn(ctx, hooks, args) {
      let assert ExceptionItem(Exception(type_:, values:, ..)) =
        item(ctx, args, 0)
      use at, ctx <- natives.whole(ctx, args, 1)
      let assert [#(type_, value), ..] =
        list.drop(list.zip(type_.params, values), at)
      given(instance.to_js(ctx, hooks, type_, value))
    }),
    // an array of i16, and from where to where the text is in it
    hooked("arrayText", 4, fn(ctx, hooks, args) {
      use from, ctx <- natives.whole(ctx, args, 1)
      use to, ctx <- natives.whole(ctx, args, 2)
      case instance.text(ctx, host.first_arg(args), from, to) {
        Ok(text) -> #(Ok(mk_string(text)), ctx)
        Error(trap) -> trapped(ctx, hooks, trap)
      }
    }),
    // such an array, where in it to put a text, and that. Gives its length
    hooked("textToArray", 4, fn(ctx, hooks, args) {
      use at, ctx <- natives.whole(ctx, args, 1)
      use text, ctx <- natives.text(ctx, args, 2)
      case instance.with_text(ctx, host.first_arg(args), at, text) {
        Ok(#(length, ctx)) -> #(Ok(mk_int(length)), ctx)
        Error(trap) -> trapped(ctx, hooks, trap)
      }
    }),
  ]
}

fn trapped(ctx: Context(Item), hooks: Hooks, name: String) -> Answer {
  let #(thrown, ctx) = instance.error(ctx, hooks, name)
  #(Error(thrown), ctx)
}

fn known(ctx: Context(Item), hooks: Hooks) -> Known {
  let assert KnownItem(Untraced(known)) = instance.read(ctx, hooks.known)
  known
}

fn with_known(ctx: Context(Item), hooks: Hooks, known: Known) -> Context(Item) {
  host.write_host(ctx, hooks.known, KnownItem(Untraced(known)))
}

fn tag_type(params: List(ValueType)) -> module.FuncType {
  module.FuncType(params:, results: [])
}

fn alloc(ctx: Context(Item), item: Item) -> #(JsVal, Context(Item)) {
  host.alloc_host_object(ctx, item, None)
}

fn given(made: #(JsVal, Context(Item))) -> Answer {
  #(Ok(made.0), made.1)
}

fn array(ctx: Context(Item), values: List(JsVal)) -> Answer {
  given(host.array(ctx, values))
}

fn item(ctx: Context(Item), args: List(JsVal), at: Int) -> Item {
  instance.read(ctx, host.arg_at(args, at))
}

fn maybe(number: Option(Int)) -> JsVal {
  option.map(number, mk_int) |> option.unwrap(mk_undefined())
}

fn waiting(called: #(Result(instance.Called, JsVal), Context(Item))) -> Answer {
  case called {
    #(Ok(instance.Returned(value)), ctx) -> array(ctx, [value])
    #(Ok(instance.WaitsFor(promise:, item:)), ctx) ->
      array(ctx, [promise, item])
    #(Error(thrown), ctx) -> #(Error(thrown), ctx)
  }
}

// four of the arguments
fn limits(ctx: Context(Item), args, at: Int, next) -> Answer {
  use min, ctx <- natives.whole(ctx, args, at)
  let max = natives.number(host.arg_at(args, at + 1))
  let is_shared = host.arg_at(args, at + 2) == mk_bool(True)
  let is_64 = host.arg_at(args, at + 3) == mk_bool(True)
  next(Limits(min:, max:, is_shared:, is_64:), ctx)
}

fn value(
  ctx: Context(Item),
  hooks: Hooks,
  type_: ValueType,
  args: List(JsVal),
  at: Int,
  next,
) -> Answer {
  case converted(ctx, hooks, type_, host.arg_at(args, at)) {
    #(Ok(value), ctx) -> next(value, ctx)
    #(Error(answer), ctx) -> #(answer, ctx)
  }
}

// or what to answer: why a reference can't be one of that type, or what js throws
fn converted(
  ctx: Context(Item),
  hooks: Hooks,
  type_: ValueType,
  value: JsVal,
) -> #(Result(Value, Result(JsVal, JsVal)), Context(Item)) {
  case type_ {
    module.Ref(nullable:, heap:) -> {
      let #(result, ctx) = instance.referred(ctx, hooks, nullable, heap, value)
      #(result.map_error(result, fn(why) { Ok(mk_string(why)) }), ctx)
    }
    _ -> {
      let #(result, ctx) = instance.to_wasm(ctx, hooks, type_, value)
      #(result.map_error(result, Error), ctx)
    }
  }
}

// js has looked at the names
fn type_of(name: String) -> ValueType {
  case name {
    "i32" -> module.I32
    "i64" -> module.I64
    "f32" -> module.F32
    "f64" -> module.F64
    "externref" -> module.extern_ref
    "exnref" -> module.exn_ref
    "anyref" -> module.Ref(nullable: True, heap: module.Any)
    "eqref" -> module.Ref(nullable: True, heap: module.Eq)
    "i31ref" -> module.Ref(nullable: True, heap: module.I31)
    "structref" -> module.Ref(nullable: True, heap: module.AnyStruct)
    "arrayref" -> module.Ref(nullable: True, heap: module.AnyArray)
    _ -> module.func_ref
  }
}

/// as `strings` in webassembly.js has it
fn signature(type_: module.FuncType) -> String {
  let names = fn(types) {
    list.map(types, fn(type_) {
      case type_ {
        module.Ref(nullable: False, heap: module.AnyExtern) -> "(ref extern)"
        module.Ref(nullable: True, heap: module.Of(defined)) ->
          case types.is_chars(defined) {
            True -> "(ref null chars)"
            False -> "other"
          }
        _ -> type_name(type_)
      }
    })
    |> string.join(",")
  }
  names(type_.params) <> "->" <> names(type_.results)
}

/// what js has to know of it
fn type_name(type_: ValueType) -> String {
  case type_ {
    module.I32 -> "i32"
    module.I64 -> "i64"
    module.F32 -> "f32"
    module.F64 -> "f64"
    module.V128 -> "v128"
    module.Ref(heap: module.AnyExtern, ..)
    | module.Ref(heap: module.NoExtern, ..) -> "externref"
    module.Ref(heap: module.AnyExn, ..) | module.Ref(heap: module.NoExn, ..) ->
      "exnref"
    module.Ref(..) -> "other"
  }
}
