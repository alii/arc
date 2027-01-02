//// the last few formatters made from a locale and options. Reading the options
//// takes much more work than using what comes out, and programs tend to give
//// the same ones at every call

import arc/bytecode/key.{type PropertyKey, Named}
import arc/rt/elements
import arc/rt/intl_data.{type IntlData, LocaleService}
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type Cell, type FormatterRequest, type FormatterUse, type JsVal,
  type ShapeSlots, ArrayObj, ForService, FormatterRequest, Formatters, KHandle,
  KStr, KUndef, SObject, SShapedObject, StoreMeta, classify,
}
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

const max_made = 8

const max_locales = 4

const max_text_bytes = 64

/// what `make` gives for these locales and options, which is run only when the
/// agent doesn't have it. `make` must depend on nothing else
pub fn formatter(
  st: Agent,
  use_: FormatterUse,
  locales: JsVal,
  options: JsVal,
  make: fn(Agent) -> #(IntlData, Agent),
) -> #(IntlData, Agent) {
  case request(st, use_, locales, options) {
    None -> make(st)
    Some(request) ->
      case list.key_find(st.store.meta.formatters.made, request) {
        Ok(data) -> #(data, st)
        Error(Nil) -> {
          let #(data, st) = make(st)
          case lasting(request) {
            Some(request) -> #(data, remember(st, request, data))
            None -> #(data, st)
          }
        }
      }
  }
}

fn remember(st: Agent, request: FormatterRequest, data: IntlData) -> Agent {
  let formatters = st.store.meta.formatters
  let made = [#(request, data), ..list.take(formatters.made, max_made - 1)]
  rt_store.with_meta(
    st,
    StoreMeta(..st.store.meta, formatters: Formatters(..formatters, made:)),
  )
}

fn request(
  st: Agent,
  use_: FormatterUse,
  locales: JsVal,
  options: JsVal,
) -> Option(FormatterRequest) {
  // Intl.Locale takes an array for its text, which can run code
  use <- bool.guard(use_ == ForService(LocaleService), None)
  use locales <- option.then(locale_texts(st, locales))
  let time_zone = st.store.meta.hooks.time_zone
  case classify(options) {
    KUndef ->
      Some(FormatterRequest(
        use_:,
        locales:,
        options: None,
        inherited: None,
        time_zone:,
      ))
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SShapedObject(proto: Some(proto), ..) as cell ->
          Some(FormatterRequest(
            use_:,
            locales:,
            options: Some(cell),
            inherited: Some(rt_store.cell_get(st, proto)),
            time_zone:,
          ))
        _ -> None
      }
    _ -> None
  }
}

// the locales when they are text, or an array that holds only text
fn locale_texts(st: Agent, locales: JsVal) -> Option(List(String)) {
  case classify(locales) {
    KUndef -> Some([])
    KStr(text) -> Some([text])
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: ArrayObj(length:), elements:, ..)
          if length <= max_locales
        ->
          elements.dense_list(elements, length)
          |> option.then(fn(items) { option.all(list.map(items, text)) })
        _ -> None
      }
    _ -> None
  }
}

fn text(v: JsVal) -> Option(String) {
  case classify(v) {
    KStr(text) -> Some(text)
    _ -> None
  }
}

// the request in a form to keep, if reading it again would run no code and give
// the same
fn lasting(request: FormatterRequest) -> Option(FormatterRequest) {
  let short =
    list.all(request.locales, fn(text) {
      string.byte_size(text) <= max_text_bytes
    })
  let locales = list.map(request.locales, own_text)
  case short, request.options, request.inherited {
    True, None, _ -> Some(FormatterRequest(..request, locales:))
    True, Some(SShapedObject(slots:, ..) as cell), Some(inherited) ->
      case names_no_option(inherited), plain_slots(slots, max_text_bytes) {
        True, Some(slots) ->
          Some(
            FormatterRequest(
              ..request,
              locales:,
              options: Some(SShapedObject(..cell, slots:)),
            ),
          )
        _, _ -> None
      }
    _, _, _ -> None
  }
}

// Object.prototype as it starts out. A program can give it an option's name,
// even one that runs code
fn names_no_option(inherited: Cell) -> Bool {
  case inherited {
    SObject(proto: None, props:, ..) ->
      list.all(prop_map.keys(props), is_object_prototype_name)
    _ -> False
  }
}

fn is_object_prototype_name(key: PropertyKey) -> Bool {
  case key {
    Named(name:, ..) ->
      case name {
        "constructor"
        | "toString"
        | "toLocaleString"
        | "valueOf"
        | "hasOwnProperty"
        | "isPrototypeOf"
        | "propertyIsEnumerable"
        | "__proto__"
        | "__defineGetter__"
        | "__defineSetter__"
        | "__lookupGetter__"
        | "__lookupSetter__" -> True
        _ -> False
      }
    _ -> False
  }
}

// the slots without a hold on any longer text, or none when one has an object
// or a long text
@external(erlang, "arc_rt_intl_memo_ffi", "plain_slots")
fn plain_slots(slots: ShapeSlots, max_text_bytes: Int) -> Option(ShapeSlots)

@external(erlang, "binary", "copy")
fn own_text(text: String) -> String
