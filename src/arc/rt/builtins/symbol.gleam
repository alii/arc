import arc/bytecode/names
import arc/bytecode/symbol.{
  type SymbolId, type WellKnown, RegisteredSymbol, SymAsyncDispose,
  SymAsyncIterator, SymDispose, SymHasInstance, SymIsConcatSpreadable,
  SymIterator, SymMatch, SymMatchAll, SymReplace, SymSearch, SymSpecies,
  SymSplit, SymToPrimitive, SymToStringTag, SymUnscopables, UserSymbol,
  WellKnownSymbol,
}
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/prop_map
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type Handle, type JsVal, type SymbolNative,
  BuiltinPair, KHandle, KSym, KUndef, NativeFn, Ordinary, SObject,
  SymbolConstructor, SymbolDescriptionGetter, SymbolFor, SymbolKeyFor, SymbolN,
  SymbolObj, SymbolToPrimitive, SymbolToString, SymbolValueOf, classify,
  mk_built_string, mk_object, mk_string, mk_symbol, mk_undefined, plain_object,
}
import arc/rt/val as rt_val
import gleam/option.{type Option, None, Some}

pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
) -> #(BuiltinPair, Agent) {
  let #(prototype, st) =
    common.alloc_proto(st, Some(object_proto), prop_map.new())
  let #(for_h, st) =
    common.alloc_rooted_native_fn(st, fn_proto, SymbolN(SymbolFor), "for", 1)
  let #(key_for_h, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      SymbolN(SymbolKeyFor),
      "keyFor",
      1,
    )
  let #(len_p, st) = common.fn_length_property(st, 0)
  let #(name_p, st) = common.fn_name_property(st, "Symbol")
  let #(proto_p, st) = common.fn_prototype_property(st, prototype)
  let #(for_p, st) = rt_store.builtin_property(st, mk_object(for_h))
  let #(key_for_p, st) = rt_store.builtin_property(st, mk_object(key_for_h))
  let #(wk_props, st) =
    well_known_properties(st, [
      #("toStringTag", SymToStringTag),
      #("iterator", SymIterator),
      #("hasInstance", SymHasInstance),
      #("isConcatSpreadable", SymIsConcatSpreadable),
      #("toPrimitive", SymToPrimitive),
      #("species", SymSpecies),
      #("asyncIterator", SymAsyncIterator),
      #("match", SymMatch),
      #("matchAll", SymMatchAll),
      #("replace", SymReplace),
      #("search", SymSearch),
      #("split", SymSplit),
      #("unscopables", SymUnscopables),
      #("dispose", SymDispose),
      #("asyncDispose", SymAsyncDispose),
    ])
  let ctor_props =
    common.named_props([
      #("length", len_p),
      #("name", name_p),
      #("prototype", proto_p),
      #("for", for_p),
      #("keyFor", key_for_p),
      ..wk_props
    ])
  let #(constructor, st) =
    rt_store.cell_new(
      st,
      plain_object(
        NativeFn(
          token: SymbolN(SymbolConstructor),
          name: "Symbol",
          length: 0,
          constructible: True,
          birth: types.BirthSettled,
        ),
        Some(fn_proto),
        ctor_props,
      ),
    )
  let st = rt_store.pin_root(st, constructor)
  let #(to_string_h, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      SymbolN(SymbolToString),
      "toString",
      0,
    )
  let #(value_of_h, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      SymbolN(SymbolValueOf),
      "valueOf",
      0,
    )
  let #(to_primitive_h, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      SymbolN(SymbolToPrimitive),
      "[Symbol.toPrimitive]",
      1,
    )
  let #(description_get_h, st) =
    common.alloc_rooted_native_fn(
      st,
      fn_proto,
      SymbolN(SymbolDescriptionGetter),
      "get description",
      0,
    )
  let #(ctor_p, st) = rt_store.builtin_property(st, mk_object(constructor))
  let #(ts_p, st) = rt_store.builtin_property(st, mk_object(to_string_h))
  let #(vo_p, st) = rt_store.builtin_property(st, mk_object(value_of_h))
  let #(desc_p, st) =
    common.accessor_property(st, get: mk_object(description_get_h), set: None)
  let #(#(tag_key, tag), st) = common.string_tag_property(st, "Symbol")
  let #(to_prim_p, st) = rt_store.frozen_property(st, mk_object(to_primitive_h))
  let st =
    rt_store.cell_update(st, prototype, fn(cell) {
      let assert SObject(..) = cell
      SObject(
        ..cell,
        kind: Ordinary,
        props: common.named_props([
            #("constructor", ctor_p),
            #("toString", ts_p),
            #("valueOf", vo_p),
            #("description", desc_p),
          ])
          |> prop_map.insert(tag_key, tag)
          |> prop_map.insert(
            names.symbol_to_primitive,
            common.make_configurable(to_prim_p),
          ),
      )
    })
  #(BuiltinPair(constructor:, prototype:), st)
}

fn well_known_properties(
  st: Agent,
  specs: List(#(String, WellKnown)),
) -> #(List(#(String, types.Property)), Agent) {
  case specs {
    [] -> #([], st)
    [#(name, which), ..rest] -> {
      let #(prop, st) =
        rt_store.frozen_property(st, mk_symbol(WellKnownSymbol(which)))
      let #(tail, st) = well_known_properties(st, rest)
      #([#(name, prop), ..tail], st)
    }
  }
}

fn new(st: Agent, description: Option(String)) -> #(SymbolId, Agent) {
  let #(uid, st) = rt_store.next_symbol_id(st)
  #(UserSymbol(uid:, description:), st)
}

pub fn dispatch(
  st: Agent,
  native: SymbolNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    SymbolConstructor -> call_as_function(st, args)
    SymbolFor -> symbol_for(st, args)
    SymbolKeyFor -> symbol_key_for(st, args)
    SymbolToString -> to_string(st, this)
    SymbolValueOf -> this_symbol_result(st, this, "valueOf")
    SymbolToPrimitive -> this_symbol_result(st, this, "[Symbol.toPrimitive]")
    SymbolDescriptionGetter -> description_getter(st, this)
  }
}

// §20.4.1.1 symbol call
fn call_as_function(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  case classify(helpers.first_arg_or_undefined(args)) {
    KUndef -> {
      let #(id, st) = new(st, None)
      #(mk_symbol(id), st)
    }
    _ -> {
      let #(s, st) = rt_val.to_string(st, helpers.first_arg_or_undefined(args))
      let #(id, st) = new(st, Some(s))
      #(mk_symbol(id), st)
    }
  }
}

// §20.4.2.2 registered symbols are equal by key, so we don't need a registry
fn symbol_for(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(key, st) = rt_val.to_string(st, helpers.first_arg_or_undefined(args))
  #(mk_symbol(RegisteredSymbol(key:)), st)
}

// §20.4.2.6
fn symbol_key_for(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  case classify(helpers.first_arg_or_undefined(args)) {
    KSym(RegisteredSymbol(key:)) -> #(mk_string(key), st)
    KSym(_) -> #(mk_undefined(), st)
    _ -> rt_val.throw_type_error(st, "Symbol.keyFor requires a Symbol argument")
  }
}

fn to_string(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let id = this_symbol_value(st, this, "toString")
  #(mk_built_string(symbol.descriptive_string(id)), st)
}

fn description_getter(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  let id = this_symbol_value(st, this, "description")
  case symbol.description(id) {
    Some(s) -> #(mk_string(s), st)
    None -> #(mk_undefined(), st)
  }
}

fn this_symbol_result(
  st: Agent,
  this: JsVal,
  method: String,
) -> #(JsVal, Agent) {
  #(mk_symbol(this_symbol_value(st, this, method)), st)
}

// §20.4.3 thissymbolvalue
fn this_symbol_value(st: Agent, this: JsVal, method: String) -> SymbolId {
  case classify(this) {
    KSym(id) -> id
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: SymbolObj(value: id), ..) -> id
        _ -> not_a_symbol(st, method)
      }
    _ -> not_a_symbol(st, method)
  }
}

fn not_a_symbol(st: Agent, method: String) -> a {
  rt_val.throw_type_error(
    st,
    "Symbol.prototype." <> method <> " requires that 'this' be a Symbol",
  )
}
