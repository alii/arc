import arc/bytecode/key.{type PropertyKey, named}
import arc/bytecode/names
import arc/internal/bytes
import arc/internal/digits
import arc/internal/utf16
import arc/parser/regex
import arc/parser/regex_error
import arc/rt/builtins/common
import arc/rt/builtins/helpers
import arc/rt/call as rt_call
import arc/rt/elements
import arc/rt/integrity
import arc/rt/js_string
import arc/rt/obj as rt_obj
import arc/rt/prop_map.{type PropMap}
import arc/rt/store as rt_store
import arc/rt/types.{
  type Agent, type BuiltinPair, type Cell, type CompiledRegExp, type GroupNames,
  type Handle, type JsVal, type LegacyStatic, type LegacyStatics, type Property,
  type RegExpFlag, type RegExpMemo, type RegExpNative, type UntouchedProto,
  Agent, ArrayObj, CompiledRegExp, DataProperty, DotAllFlag, GlobalFlag,
  GroupNames, HasIndicesFlag, IgnoreCaseFlag, KHandle, KNull, KStr, KUndef,
  LegacyInput, LegacyLastMatch, LegacyLastParen, LegacyLeftContext, LegacyParen1,
  LegacyParen2, LegacyParen3, LegacyParen4, LegacyParen5, LegacyParen6,
  LegacyParen7, LegacyParen8, LegacyParen9, LegacyRightContext, LegacyStatics,
  MultilineFlag, NativeFn, NoGroupNames, NotCompiled, Ordinary,
  RegExpConstructor, RegExpEscape, RegExpGetFlag, RegExpGetFlags,
  RegExpGetSource, RegExpLegacyGetter, RegExpLegacyInputSetter, RegExpMemo,
  RegExpN, RegExpObj, RegExpPrototypeCompile, RegExpPrototypeExec,
  RegExpPrototypeTest, RegExpPrototypeToString, RegExpSymbolMatch,
  RegExpSymbolMatchAll, RegExpSymbolReplace, RegExpSymbolSearch,
  RegExpSymbolSplit, SObject, StickyFlag, Store, UnicodeFlag, UnicodeSetsFlag,
  UntouchedProto, classify, mk_bool, mk_built_string, mk_int, mk_null, mk_object,
  mk_string, mk_undefined, plain_object,
}
import arc/rt/utf8
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

pub fn init(
  st: Agent,
  object_proto: Handle,
  fn_proto: Handle,
) -> #(BuiltinPair, Agent) {
  let #(proto_methods, st) =
    common.alloc_methods(st, fn_proto, [
      #("exec", RegExpN(RegExpPrototypeExec), 1),
      #("test", RegExpN(RegExpPrototypeTest), 1),
      #("toString", RegExpN(RegExpPrototypeToString), 0),
      #("compile", RegExpN(RegExpPrototypeCompile), 2),
    ])
  let flag_getters =
    list.map(all_flags, fn(f) { #(flag_property(f), RegExpN(RegExpGetFlag(f))) })
  let #(getters, st) =
    common.alloc_getters(
      st,
      fn_proto,
      list.append(
        [
          #("source", RegExpN(RegExpGetSource)),
          #("flags", RegExpN(RegExpGetFlags)),
        ],
        flag_getters,
      ),
    )
  let proto_props = list.append(proto_methods, getters)
  let #(static_methods, st) =
    common.alloc_methods(st, fn_proto, [#("escape", RegExpN(RegExpEscape), 1)])
  let #(bt, st) =
    common.init_type(
      st,
      object_proto,
      fn_proto,
      proto_props,
      fn(_) { RegExpN(RegExpConstructor(types.new_regexp_memo())) },
      "RegExp",
      2,
      static_methods,
    )
  let st = install_legacy_accessors(st, fn_proto, bt.constructor)
  let st =
    list.fold(symbol_methods, st, fn(st, spec) {
      let #(sym, tok, name, arity) = spec
      let #(fn_h, st) =
        common.alloc_rooted_native_fn(st, fn_proto, RegExpN(tok), name, arity)
      let #(prop, st) = rt_store.builtin_property(st, mk_object(fn_h))
      common.add_symbol_property(st, bt.prototype, sym, prop)
    })
  let st = common.add_species_accessor(st, fn_proto, bt.constructor)
  #(bt, st)
}

const symbol_methods = [
  #(types.symbol_match, RegExpSymbolMatch, "[Symbol.match]", 1),
  #(types.symbol_match_all, RegExpSymbolMatchAll, "[Symbol.matchAll]", 1),
  #(types.symbol_replace, RegExpSymbolReplace, "[Symbol.replace]", 2),
  #(types.symbol_search, RegExpSymbolSearch, "[Symbol.search]", 1),
  #(types.symbol_split, RegExpSymbolSplit, "[Symbol.split]", 2),
]

fn install_legacy_accessors(
  st: Agent,
  fn_proto: Handle,
  ctor: Handle,
) -> Agent {
  let getter_only = [
    #("lastMatch", LegacyLastMatch),
    #("$&", LegacyLastMatch),
    #("lastParen", LegacyLastParen),
    #("$+", LegacyLastParen),
    #("leftContext", LegacyLeftContext),
    #("$`", LegacyLeftContext),
    #("rightContext", LegacyRightContext),
    #("$'", LegacyRightContext),
    #("$1", LegacyParen1),
    #("$2", LegacyParen2),
    #("$3", LegacyParen3),
    #("$4", LegacyParen4),
    #("$5", LegacyParen5),
    #("$6", LegacyParen6),
    #("$7", LegacyParen7),
    #("$8", LegacyParen8),
    #("$9", LegacyParen9),
  ]
  let st =
    list.fold(["input", "$_"], st, fn(st, name) {
      let #(prop, st) =
        common.alloc_get_set_accessor(
          st,
          fn_proto,
          RegExpN(RegExpLegacyGetter(ctor, LegacyInput)),
          RegExpN(RegExpLegacyInputSetter(ctor)),
          name,
        )
      common.add_named_property(st, ctor, name, prop)
    })
  list.fold(getter_only, st, fn(st, spec) {
    let #(name, which) = spec
    let #(get_h, st) =
      common.alloc_rooted_native_fn(
        st,
        fn_proto,
        RegExpN(RegExpLegacyGetter(ctor, which)),
        "get " <> name,
        0,
      )
    let #(prop, st) =
      common.accessor_property(st, get: mk_object(get_h), set: None)
    common.add_named_property(st, ctor, name, prop)
  })
}

pub fn dispatch(
  st: Agent,
  native: RegExpNative,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  case native {
    RegExpSymbolMatch
    | RegExpSymbolMatchAll
    | RegExpSymbolReplace
    | RegExpSymbolSearch
    | RegExpSymbolSplit -> panic as "routed by builtins.dispatch_native"
    RegExpConstructor(..) -> regexp_call(st, args)
    RegExpLegacyGetter(ctor:, which:) ->
      legacy_static_get(st, this, ctor, which)
    RegExpLegacyInputSetter(ctor:) ->
      legacy_static_set_input(st, this, args, ctor)
    RegExpEscape -> regexp_escape(st, args)
    RegExpGetSource -> get_source(st, this)
    RegExpGetFlags -> get_flags(st, this)
    RegExpGetFlag(f) -> get_flag(st, this, f)
    RegExpPrototypeToString -> to_string(st, this)
    RegExpPrototypeExec -> regexp_exec(st, this, args)
    RegExpPrototypeTest -> regexp_test(st, this, args)
    RegExpPrototypeCompile -> prototype_compile(st, this, args)
  }
}

pub fn dispatch_construct(
  st: Agent,
  native: RegExpNative,
  args: List(JsVal),
  new_target: JsVal,
) -> #(Handle, Agent) {
  case native {
    RegExpConstructor(..) -> {
      let #(pattern, flags) = helpers.two_args_or_undefined(args)
      let #(pattern_is_regexp, st) = is_regexp(st, pattern)
      construct_regexp(st, pattern, pattern_is_regexp, flags, new_target)
    }
    _ -> rt_val.throw_type_error(st, "not a constructor")
  }
}

fn regexp_call(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let #(pattern, flags) = helpers.two_args_or_undefined(args)
  let #(pattern_is_regexp, st) = is_regexp(st, pattern)
  let new_target = mk_object(st.realm.regexp.constructor)
  let construct = fn(st) {
    let #(h, st) =
      construct_regexp(st, pattern, pattern_is_regexp, flags, new_target)
    #(mk_object(h), st)
  }
  case pattern_is_regexp, classify(flags) {
    True, KUndef -> {
      let #(ctor, st) = rt_val.get_named(st, pattern, names.constructor, None)
      case rt_val.same_value(ctor, new_target) {
        True -> #(pattern, st)
        False -> construct(st)
      }
    }
    _, _ -> construct(st)
  }
}

fn construct_regexp(
  st: Agent,
  pattern: JsVal,
  pattern_is_regexp pattern_is_regexp: Bool,
  flags flags: JsVal,
  new_target new_target: JsVal,
) -> #(Handle, Agent) {
  let #(p, f, st) = case regexp_source_flags(st, pattern) {
    Some(#(source, orig_flags)) ->
      case classify(flags) {
        KUndef -> #(mk_string(source), mk_string(orig_flags), st)
        _ -> #(mk_string(source), flags, st)
      }
    None ->
      case pattern_is_regexp {
        True -> {
          let #(p, st) = rt_val.get_named(st, pattern, names.source, None)
          case classify(flags) {
            KUndef -> {
              let #(f, st) = rt_val.get_named(st, pattern, names.flags, None)
              #(p, f, st)
            }
            _ -> #(p, flags, st)
          }
        }
        False -> #(pattern, flags, st)
      }
  }
  let #(proto, st) =
    rt_call.get_prototype_from_constructor(st, new_target, fn(r) {
      r.regexp.prototype
    })
  let #(source, flags, st) = pattern_and_flags_from_strings(st, p, f)
  let #(cell, st) = regexp_cell(st, source, flags)
  let assert SObject(..) as cell = cell
  rt_store.cell_new(st, SObject(..cell, proto: Some(proto)))
}

pub fn create(st: Agent, p: JsVal, f: JsVal) -> #(JsVal, Agent) {
  let #(source, flags, st) = pattern_and_flags_from_strings(st, p, f)
  let #(cell, st) = regexp_cell(st, source, flags)
  let #(h, st) = rt_store.cell_new(st, cell)
  #(mk_object(h), st)
}

pub fn is_regexp(st: Agent, val: JsVal) -> #(Bool, Agent) {
  let #(usual, st) = has_usual_methods(st, val)
  case classify(val) {
    KHandle(_) if usual -> #(True, st)
    KHandle(_) -> {
      let #(matcher, st) = rt_val.get_symbol(st, val, types.symbol_match)
      case classify(matcher) {
        KUndef -> #(is_regexp_object(st, val), st)
        _ -> #(rt_val.to_boolean(matcher), st)
      }
    }
    _ -> #(False, st)
  }
}

fn regexp_source_flags(st: Agent, v: JsVal) -> Option(#(String, String)) {
  case classify(v) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: RegExpObj(source:, flags:, ..), ..) ->
          Some(#(source, flags))
        _ -> None
      }
    _ -> None
  }
}

const legacy_receiver_error =
  "RegExp legacy static properties may only be accessed on the RegExp constructor"

fn legacy_static_get(
  st: Agent,
  this: JsVal,
  ctor: Handle,
  which: LegacyStatic,
) -> #(JsVal, Agent) {
  case is_handle(this, ctor) {
    False -> rt_val.throw_type_error(st, legacy_receiver_error)
    True -> #(
      mk_string(legacy_static_value(legacy_statics(st, ctor), which)),
      st,
    )
  }
}

fn legacy_static_set_input(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
  ctor: Handle,
) -> #(JsVal, Agent) {
  case is_handle(this, ctor) {
    False -> rt_val.throw_type_error(st, legacy_receiver_error)
    True -> {
      let #(s, st) = rt_val.to_string(st, helpers.first_arg_or_undefined(args))
      let statics = LegacyStatics(..legacy_statics(st, ctor), input: s)
      #(mk_undefined(), set_legacy_statics(st, ctor, statics))
    }
  }
}

pub fn is_handle(v: JsVal, h: Handle) -> Bool {
  case classify(v) {
    KHandle(vh) -> vh == h
    _ -> False
  }
}

fn legacy_statics(st: Agent, ctor: Handle) -> LegacyStatics {
  dict.get(st.store.regexp_statics, ctor.id)
  |> result.lazy_unwrap(types.empty_legacy_statics)
}

fn set_legacy_statics(
  st: Agent,
  ctor: Handle,
  statics: LegacyStatics,
) -> Agent {
  let store = st.store
  let regexp_statics = dict.insert(store.regexp_statics, ctor.id, statics)
  Agent(..st, store: Store(..store, regexp_statics:))
}

fn memo(st: Agent) -> RegExpMemo {
  case rt_store.cell_get(st, st.realm.regexp.constructor) {
    SObject(kind: NativeFn(token: RegExpN(RegExpConstructor(memo:)), ..), ..) ->
      memo
    _ -> types.new_regexp_memo()
  }
}

fn remember(st: Agent, memo: RegExpMemo) -> Agent {
  use cell <- rt_store.cell_update(st, st.realm.regexp.constructor)
  case cell {
    SObject(kind: NativeFn(..) as kind, ..) ->
      SObject(
        ..cell,
        kind: NativeFn(..kind, token: RegExpN(RegExpConstructor(memo:))),
      )
    other -> other
  }
}

pub fn proto_pristine(st: Agent) -> #(Bool, Agent) {
  let cell = rt_store.cell_get(st, st.realm.regexp.prototype)
  case memo(st) {
    RegExpMemo(untouched: Some(UntouchedProto(cell: seen, ..)), ..)
      if seen == cell
    -> #(True, st)
    _ -> {
      let #(untouched, st) = untouched_proto(st)
      #(untouched != None, st)
    }
  }
}

// usually takes one compare against the prototype as we last saw it
fn untouched_proto(st: Agent) -> #(Option(UntouchedProto), Agent) {
  let cell = rt_store.cell_get(st, st.realm.regexp.prototype)
  case memo(st) {
    RegExpMemo(untouched: Some(UntouchedProto(cell: seen, ..)) as known, ..)
      if seen == cell
    -> #(known, st)
    memo ->
      case verify_untouched(st, cell) {
        None -> #(None, st)
        untouched -> #(untouched, remember(st, RegExpMemo(..memo, untouched:)))
      }
  }
}

fn verify_untouched(st: Agent, cell: Cell) -> Option(UntouchedProto) {
  case cell {
    SObject(props:, symbol_props:, ..) -> {
      let untouched =
        is_intrinsic(st, prop_map.get(props, names.exec), RegExpPrototypeExec)
        && intrinsic_getter(st, props, "flags", RegExpGetFlags)
        && list.all(all_flags, fn(f) {
          intrinsic_getter(st, props, flag_property(f), RegExpGetFlag(f))
        })
      use <- bool.guard(!untouched, None)
      let symbols =
        list.all(symbol_methods, fn(method) {
          let #(symbol, native, _, _) = method
          is_intrinsic(st, list.key_find(symbol_props, symbol), native)
        })
      Some(UntouchedProto(cell:, symbols:))
    }
    _ -> None
  }
}

/// whether looking up Symbol.match, matchAll, replace, search or split on a
/// value runs no code and finds what a regexp comes with
pub fn has_usual_methods(st: Agent, v: JsVal) -> #(Bool, Agent) {
  case classify(v) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: RegExpObj(..), proto: Some(proto), symbol_props: [], ..)
          if proto == st.realm.regexp.prototype
        -> usual_symbols(st)
        _ -> #(False, st)
      }
    _ -> #(False, st)
  }
}

pub fn usual_symbols(st: Agent) -> #(Bool, Agent) {
  case untouched_proto(st) {
    #(Some(UntouchedProto(symbols:, ..)), st) -> #(symbols, st)
    #(None, st) -> #(False, st)
  }
}

/// always, like v8, because leaving one out would leave stale statics
pub fn update_legacy_statics(st: Agent, s: String, found: Match) -> Agent {
  case found {
    NoMatch -> st
    Match(whole:, groups:) ->
      set_legacy_statics(
        st,
        st.realm.regexp.constructor,
        LegacyStatics(input: s, subject: s, whole:, groups:),
      )
  }
}

fn legacy_static_value(statics: LegacyStatics, which: LegacyStatic) -> String {
  let LegacyStatics(input:, subject: s, whole: #(start, len), groups:) = statics
  let paren = fn(n) {
    helpers.list_at(groups, n - 1)
    |> option.map(capture_to_legacy_string(s, _))
    |> option.unwrap("")
  }
  case which {
    types.LegacyInput -> input
    types.LegacyLastMatch -> bytes.unsafe_slice(s, start, len)
    types.LegacyLastParen ->
      list.last(groups)
      |> result.map(capture_to_legacy_string(s, _))
      |> result.unwrap("")
    types.LegacyLeftContext -> bytes.unsafe_slice(s, 0, start)
    types.LegacyRightContext -> bytes.drop_start(s, start + len)
    types.LegacyParen1 -> paren(1)
    types.LegacyParen2 -> paren(2)
    types.LegacyParen3 -> paren(3)
    types.LegacyParen4 -> paren(4)
    types.LegacyParen5 -> paren(5)
    types.LegacyParen6 -> paren(6)
    types.LegacyParen7 -> paren(7)
    types.LegacyParen8 -> paren(8)
    types.LegacyParen9 -> paren(9)
  }
}

fn capture_to_legacy_string(s: String, cap: #(Int, Int)) -> String {
  case cap {
    #(start, len) if start >= 0 -> bytes.unsafe_slice(s, start, len)
    _ -> ""
  }
}

fn get_source(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case require_regexp_or_proto(st, this, "source") {
    ReadRegExp(s, _) -> #(mk_string(source_string(s)), st)
    ReadRegExpProto -> #(mk_string("(?:)"), st)
  }
}

fn source_string(pattern: String) -> String {
  case pattern {
    "" -> "(?:)"
    p -> {
      let bytes = bit_array.from_string(p)
      case needs_escape(bytes, False) {
        True -> escape_pattern(bytes, False, "")
        False -> p
      }
    }
  }
}

// whether a literal couldn't hold the pattern as it is, for a line terminator or for
// a slash that has no backslash and is in no class
fn needs_escape(chars: BitArray, in_class: Bool) -> Bool {
  case chars {
    <<"\\\\":utf8, rest:bits>>
    | <<"\\/":utf8, rest:bits>>
    | <<"\\[":utf8, rest:bits>>
    | <<"\\]":utf8, rest:bits>> -> needs_escape(rest, in_class)
    <<"/":utf8, _:bits>> if !in_class -> True
    <<"\n":utf8, _:bits>>
    | <<"\r":utf8, _:bits>>
    | <<"\u{2028}":utf8, _:bits>>
    | <<"\u{2029}":utf8, _:bits>> -> True
    <<"[":utf8, rest:bits>> -> needs_escape(rest, True)
    <<"]":utf8, rest:bits>> -> needs_escape(rest, False)
    <<_, rest:bits>> -> needs_escape(rest, in_class)
    _ -> False
  }
}

fn escape_pattern(chars: BitArray, in_class: Bool, acc: String) -> String {
  case chars {
    <<"\\":utf8, next:utf8_codepoint, rest:bits>> ->
      escape_pattern(rest, in_class, acc <> "\\" <> escape_terminator(next))
    <<"/":utf8, rest:bits>> if !in_class ->
      escape_pattern(rest, in_class, acc <> "\\/")
    <<"[":utf8, rest:bits>> -> escape_pattern(rest, True, acc <> "[")
    <<"]":utf8, rest:bits>> -> escape_pattern(rest, False, acc <> "]")
    <<"\n":utf8, rest:bits>> -> escape_pattern(rest, in_class, acc <> "\\n")
    <<"\r":utf8, rest:bits>> -> escape_pattern(rest, in_class, acc <> "\\r")
    <<"\u{2028}":utf8, rest:bits>> ->
      escape_pattern(rest, in_class, acc <> "\\u2028")
    <<"\u{2029}":utf8, rest:bits>> ->
      escape_pattern(rest, in_class, acc <> "\\u2029")
    <<ch:utf8_codepoint, rest:bits>> ->
      escape_pattern(rest, in_class, acc <> string.from_utf_codepoints([ch]))
    _ -> acc
  }
}

fn escape_terminator(cp: UtfCodepoint) -> String {
  case string.utf_codepoint_to_int(cp) {
    0x0A -> "n"
    0x0D -> "r"
    0x2028 -> "u2028"
    0x2029 -> "u2029"
    _ -> string.from_utf_codepoints([cp])
  }
}

// §22.2.5.1
fn regexp_escape(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  case classify(helpers.first_arg_or_undefined(args)) {
    KStr(s) -> #(mk_string(escape_string(bit_array.from_string(s))), st)
    _ -> rt_val.throw_type_error(st, "RegExp.escape requires a string")
  }
}

fn escape_string(chars: BitArray) -> String {
  case chars {
    <<c:utf8_codepoint, rest:bits>> -> {
      let n = string.utf_codepoint_to_int(c)
      case digits.is_ascii_alnum_code(n) {
        True -> escape_chars(rest, "\\x" <> lower_hex(n, 2))
        False -> escape_chars(chars, "")
      }
    }
    _ -> ""
  }
}

// §22.2.5.1.1
fn escape_chars(chars: BitArray, acc: String) -> String {
  case chars {
    <<"/":utf8, rest:bits>> -> escape_chars(rest, acc <> "\\/")
    <<"\t":utf8, rest:bits>> -> escape_chars(rest, acc <> "\\t")
    <<"\n":utf8, rest:bits>> -> escape_chars(rest, acc <> "\\n")
    <<"\u{000B}":utf8, rest:bits>> -> escape_chars(rest, acc <> "\\v")
    <<"\f":utf8, rest:bits>> -> escape_chars(rest, acc <> "\\f")
    <<"\r":utf8, rest:bits>> -> escape_chars(rest, acc <> "\\r")
    <<c:utf8_codepoint, rest:bits>> -> escape_chars(rest, acc <> escape_char(c))
    _ -> acc
  }
}

fn escape_char(c: UtfCodepoint) -> String {
  let n = string.utf_codepoint_to_int(c)
  let text = string.from_utf_codepoints([c])
  use <- bool.lazy_guard(regex.is_syntax_char(text), fn() { "\\" <> text })
  let hex =
    is_other_punctuator(text)
    || is_white_space(n)
    || is_line_terminator(n)
    || utf16.is_high(n)
    || utf16.is_low(n)
  case hex, n <= 0xFF {
    False, _ -> text
    True, True -> "\\x" <> lower_hex(n, 2)
    True, False -> "\\u" <> lower_hex(n, 4)
  }
}

fn is_other_punctuator(ch: String) -> Bool {
  case ch {
    "," | "-" | "=" | "<" | ">" | "#" | "&" | "!" | "%" -> True
    ":" | ";" | "@" | "~" | "'" | "`" | "\"" -> True
    _ -> False
  }
}

// §12.2
fn is_white_space(c: Int) -> Bool {
  case c {
    0x09 | 0x0B | 0x0C | 0xFEFF -> True
    0x20 | 0xA0 | 0x1680 | 0x202F | 0x205F | 0x3000 -> True
    _ -> c >= 0x2000 && c <= 0x200A
  }
}

// §12.3
fn is_line_terminator(c: Int) -> Bool {
  case c {
    0x0A | 0x0D | 0x2028 | 0x2029 -> True
    _ -> False
  }
}

fn lower_hex(n: Int, width: Int) -> String {
  int.to_base16(n) |> string.lowercase |> digits.pad_zeros(width)
}

fn get_flags(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(h) -> {
      let cell = rt_store.cell_get(st, h)
      let #(last_index, st) = plain_last_index(st, cell)
      case cell {
        SObject(kind: RegExpObj(flags:, ..), ..) if last_index >= 0 -> #(
          mk_string(flags),
          st,
        )
        _ -> build_flags(st, this, all_flags, "")
      }
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "RegExp.prototype.flags getter called on non-object",
      )
  }
}

fn build_flags(
  st: Agent,
  this: JsVal,
  remaining: List(RegExpFlag),
  acc: String,
) -> #(JsVal, Agent) {
  case remaining {
    [] -> #(mk_built_string(acc), st)
    [flag, ..rest] -> {
      let #(v, st) =
        rt_val.get_named(st, this, named(flag_property(flag)), None)
      let acc = case rt_val.to_boolean(v) {
        True -> acc <> flag_char(flag)
        False -> acc
      }
      build_flags(st, this, rest, acc)
    }
  }
}

fn get_flag(st: Agent, this: JsVal, flag: RegExpFlag) -> #(JsVal, Agent) {
  case require_regexp_or_proto(st, this, flag_property(flag)) {
    ReadRegExp(_, flags) -> #(mk_bool(has_flag(flags, flag_char(flag))), st)
    ReadRegExpProto -> #(mk_undefined(), st)
  }
}

fn to_string(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case classify(this) {
    KHandle(_) -> Nil
    _ ->
      rt_val.throw_type_error(
        st,
        "RegExp.prototype.toString called on non-object",
      )
  }
  let #(src_v, st) = rt_val.get_named(st, this, names.source, None)
  let #(src, st) = rt_val.to_string(st, src_v)
  let #(flags, st) = read_flags(st, this)
  #(mk_built_string("/" <> src <> "/" <> flags), st)
}

fn pattern_and_flags_from_strings(
  st: Agent,
  pattern_v: JsVal,
  flags_v: JsVal,
) -> #(String, String, Agent) {
  let #(source, st) = case classify(pattern_v) {
    types.KUndef -> #("", st)
    _ -> rt_val.to_string(st, pattern_v)
  }
  let #(flags, st) = case classify(flags_v) {
    types.KUndef -> #("", st)
    _ -> rt_val.to_string(st, flags_v)
  }
  #(source, flags, st)
}

/// the regexp of a pattern known to be valid, with its flags in order
pub fn create_literal(
  st: Agent,
  source: String,
  flags: String,
) -> #(JsVal, Agent) {
  let #(cell, st) = case dict.get(memo(st).made, #(source, flags)) {
    Ok(cell) -> #(cell, st)
    Error(Nil) -> new_regexp(st, source, flags, NotCompiled)
  }
  let #(h, st) = rt_store.cell_new(st, cell)
  #(mk_object(h), st)
}

/// the cell for a regexp of any pattern and flags, or a SyntaxError. The ones
/// that `made` has are known to be fine
fn regexp_cell(st: Agent, source: String, flags: String) -> #(Cell, Agent) {
  case dict.get(memo(st).made, #(source, flags)) {
    Ok(cell) -> #(cell, st)
    Error(Nil) -> {
      let parsed = or_syntax_error(st, regex.validate_flags(flags))
      let ordered = regex.ordered_flags(flags)
      case ordered == flags, source {
        False, _ -> regexp_cell(st, source, ordered)
        True, "" -> regexp_cell(st, "(?:)", flags)
        True, _ -> {
          let bytes = <<source:utf8>>
          let Nil =
            regex.validate_pattern(bytes, 0, bit_array.byte_size(bytes), parsed)
            |> or_syntax_error(st, _)
          new_regexp(st, source, flags, NotCompiled)
        }
      }
    }
  }
}

fn new_regexp(
  st: Agent,
  source: String,
  flags: String,
  compiled: CompiledRegExp,
) -> #(Cell, Agent) {
  let #(seq, st) = rt_store.next_prop_seq(st)
  let last_index =
    DataProperty(
      value: mk_int(0),
      writable: True,
      enumerable: False,
      configurable: False,
      seq:,
    )
  let cell =
    plain_object(
      RegExpObj(source:, flags:, compiled:),
      Some(st.realm.regexp.prototype),
      prop_map.from_list([#(names.last_index, last_index)]),
    )
  #(cell, st)
}

/// what `new RegExp(it, it.flags)` gives for a regexp with the usual prototype
pub fn copy(st: Agent, h: Handle) -> #(Handle, Agent) {
  let assert SObject(kind: RegExpObj(source:, flags:, ..), ..) =
    rt_store.cell_get(st, h)
  let #(cell, st) = made(st, source, flags)
  rt_store.cell_new(st, cell)
}

fn or_syntax_error(
  st: Agent,
  checked: Result(a, regex_error.PatternError),
) -> a {
  case checked {
    Ok(value) -> value
    Error(err) ->
      rt_val.throw_syntax_error(st, regex_error.pattern_error_message(err))
  }
}

type RegExpRead {
  ReadRegExp(source: String, flags: String)
  ReadRegExpProto
}

fn require_regexp_or_proto(st: Agent, v: JsVal, op: String) -> RegExpRead {
  case classify(v) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: RegExpObj(source:, flags:, ..), ..) ->
          ReadRegExp(source, flags)
        _ ->
          case h == st.realm.regexp.prototype {
            True -> ReadRegExpProto
            False -> throw_receiver(st, op)
          }
      }
    _ -> throw_receiver(st, op)
  }
}

fn is_regexp_object(st: Agent, v: JsVal) -> Bool {
  case classify(v) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: RegExpObj(..), ..) -> True
        _ -> False
      }
    _ -> False
  }
}

fn throw_receiver(st: Agent, op: String) -> a {
  rt_val.throw_type_error(
    st,
    "Method RegExp.prototype." <> op <> " called on incompatible receiver",
  )
}

/// where one run matched, in bytes; a group that took no part starts at -1
pub type Match {
  Match(whole: #(Int, Int), groups: List(#(Int, Int)))
  NoMatch
}

@external(erlang, "arc_regexp_ffi", "has_flag")
pub fn has_flag(flags: String, flag: String) -> Bool

@external(erlang, "arc_regexp_ffi", "compile")
fn compile(
  pattern: String,
  flags: String,
) -> #(types.RegExpProgram, Int, List(#(String, Int)))

// find, once run_short has given up
@external(erlang, "arc_regexp_ffi", "run")
fn run_long(
  program: types.RegExpProgram,
  group_count: Int,
  s: String,
  from: Int,
  sticky: Bool,
  well_formed: Bool,
) -> Match

@external(erlang, "arc_regexp_ffi", "find")
fn run_program(
  program: types.RegExpProgram,
  group_count: Int,
  s: String,
  from: Int,
  sticky: Bool,
  well_formed: Bool,
) -> Match

@external(erlang, "arc_regexp_ffi", "find_all")
fn run_all(
  program: types.RegExpProgram,
  group_count: Int,
  s: String,
  sticky: Bool,
  well_formed: Bool,
  at_most: Int,
) -> List(Match)

// only if it takes no more than a look at the text
@external(erlang, "arc_regexp_ffi", "find_short")
fn run_short(
  program: types.RegExpProgram,
  group_count: Int,
  s: String,
  from: Int,
  sticky: Bool,
) -> Result(Match, Nil)

@external(erlang, "arc_regexp_ffi", "is_well_formed")
fn is_well_formed(s: String) -> Bool

@external(erlang, "arc_rt_regexp_ffi", "only_last_index")
fn only_last_index(props: PropMap(Property)) -> Int

@external(erlang, "arc_rt_regexp_ffi", "exec_result")
fn exec_result(
  st: Agent,
  values: List(JsVal),
  index: Int,
  subject: JsVal,
  groups_value: JsVal,
) -> types.Cell

@external(erlang, "arc_rt_regexp_ffi", "by_name")
fn by_name(
  names: List(#(PropertyKey, List(Int))),
  values: List(JsVal),
) -> List(JsVal)

@external(erlang, "erlang", "list_to_tuple")
fn shape_slots(values: List(JsVal)) -> types.ShapeSlots

/// the substrings some groups took
@external(erlang, "arc_rt_regexp_ffi", "captures")
pub fn captures(subject: JsVal, groups: List(#(Int, Int))) -> List(JsVal)

/// a string ready for any number of runs on it
pub type Subject {
  Subject(value: JsVal, text: String, well_formed: Bool)
}

// the matcher has to look through a string before it runs on it, unless it is
// known to be fine. Below this that is as quick as finding out if it has been done
const long_subject = 96

/// goes through a long string once, and remembers it, so a loop over the matches
/// in one doesn't do so at every match. Nor does one that cuts off what it matched
pub fn subject(st: Agent, value: JsVal) -> #(Subject, Agent) {
  let text = js_string.text(value)
  let well_formed = js_string.is_ascii(value)
  case well_formed || string.byte_size(text) < long_subject {
    True -> #(Subject(value:, text:, well_formed:), st)
    False -> long_subject_of(st, value, text)
  }
}

fn long_subject_of(st: Agent, value: JsVal, text: String) -> #(Subject, Agent) {
  let meta = st.store.meta
  let checked = js_string.text(meta.checked_subject)
  let known = text == checked
  let cut = string.byte_size(checked) - string.byte_size(text)
  case known || utf8.is_at(checked, text, cut) || is_well_formed(text) {
    False -> #(Subject(value:, text:, well_formed: False), st)
    True if known -> #(Subject(value:, text:, well_formed: True), st)
    True -> #(
      Subject(value:, text:, well_formed: True),
      rt_store.with_meta(st, types.StoreMeta(..meta, checked_subject: value)),
    )
  }
}

/// the first match at or after a byte offset, or right at it if sticky
pub fn find(
  compiled: CompiledRegExp,
  subject: Subject,
  from from: Int,
  sticky sticky: Bool,
) -> Match {
  case compiled {
    CompiledRegExp(program:, group_count:, ..) ->
      run_program(
        program,
        group_count,
        subject.text,
        from,
        sticky,
        subject.well_formed,
      )
    NotCompiled -> NoMatch
  }
}

/// the first `at_most` matches, or the first from the start on that follow on from
/// each other if sticky. The last comes first
pub fn find_all(
  compiled: CompiledRegExp,
  subject: Subject,
  sticky sticky: Bool,
  at_most at_most: Int,
) -> List(Match) {
  case compiled {
    CompiledRegExp(program:, group_count:, ..) ->
      run_all(
        program,
        group_count,
        subject.text,
        sticky,
        subject.well_formed,
        at_most,
      )
    NotCompiled -> []
  }
}

pub fn set_last_index(st: Agent, h: Handle, v: JsVal) -> Agent {
  rt_obj.set_named(st, mk_object(h), names.last_index, v, strict: True)
}

pub fn require_object(st: Agent, v: JsVal, op: String) -> Handle {
  case classify(v) {
    KHandle(h) -> h
    _ ->
      rt_val.throw_type_error(
        st,
        "RegExp.prototype" <> op <> " called on non-object",
      )
  }
}

// §22.2.7.1 regexpexec
pub fn exec_abstract(st: Agent, rx: JsVal, s: JsVal) -> #(JsVal, Agent) {
  let h = require_object(st, rx, ".exec")
  let #(exec_fn, st) = rt_val.get_named(st, rx, names.exec, None)
  let is_regexp = is_regexp_object(st, rx)
  use <- bool.lazy_guard(
    is_regexp && is_native(st, exec_fn, RegExpPrototypeExec),
    fn() { builtin_exec(st, h, s) },
  )
  case rt_val.is_callable(st, exec_fn) {
    True -> {
      let store = st.store
      let #(result, st) = store.ops.call(st, exec_fn, rx, [s])
      case classify(result) {
        KHandle(_) | KNull -> #(result, st)
        _ ->
          rt_val.throw_type_error(
            st,
            "exec method returned something other than an Object or null",
          )
      }
    }
    False if is_regexp -> builtin_exec(st, h, s)
    False ->
      rt_val.throw_type_error(
        st,
        "Method called on incompatible receiver: not a RegExp",
      )
  }
}

fn is_intrinsic(
  st: Agent,
  found: Result(Property, Nil),
  expected: RegExpNative,
) -> Bool {
  case found {
    Ok(DataProperty(value:, ..)) -> is_native(st, value, expected)
    Ok(types.AccessorProperty(..)) | Error(Nil) -> False
  }
}

fn is_native(st: Agent, f: JsVal, expected: RegExpNative) -> Bool {
  case classify(f) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: NativeFn(token: RegExpN(native), ..), ..) ->
          native == expected
        _ -> False
      }
    _ -> False
  }
}

fn builtin_exec(st: Agent, h: Handle, s: JsVal) -> #(JsVal, Agent) {
  let #(compiled, last_index, st) = ready_to_run(st, h)
  exec_ready(st, h, compiled, last_index, s)
}

/// §22.2.7.2 regexpbuiltinexec on a regexp whose lastIndex has been read
pub fn exec_ready(
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  last_index: Int,
  s: JsVal,
) -> #(JsVal, Agent) {
  let #(found, s, st) = run_ready(st, h, compiled, last_index, s)
  case found {
    NoMatch -> #(mk_null(), st)
    Match(whole:, groups:) -> build_exec_result(st, compiled, s, whole, groups)
  }
}

/// the matcher and lastIndex of a regexp. Reading lastIndex can run anything,
/// even something that gives the regexp another pattern
pub fn ready_to_run(st: Agent, h: Handle) -> #(CompiledRegExp, Int, Agent) {
  case rt_store.cell_get(st, h) {
    SObject(
      kind: RegExpObj(compiled: CompiledRegExp(..) as compiled, ..),
      props:,
      ..,
    ) ->
      case only_last_index(props) {
        -1 -> read_ready_to_run(st, h)
        last_index -> #(compiled, last_index, st)
      }
    _ -> read_ready_to_run(st, h)
  }
}

fn read_ready_to_run(st: Agent, h: Handle) -> #(CompiledRegExp, Int, Agent) {
  let #(li_v, st) = rt_val.get_named(st, mk_object(h), names.last_index, None)
  let #(last_index, st) = rt_val.to_length(st, li_v)
  let #(compiled, st) = matcher(st, h)
  #(compiled, last_index, st)
}

/// `exec_ready` up to the result array, with RegExp's statics left to set. The
/// string comes back, as the value to read the match from
pub fn run_ready(
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  last_index: Int,
  s: JsVal,
) -> #(Match, JsVal, Agent) {
  case compiled {
    CompiledRegExp(global: False, sticky: False, ..) -> {
      run_once(st, compiled, s, 0, False)
    }
    CompiledRegExp(sticky:, ..) -> {
      let #(found, s, st) = case last_index > js_string.length(s) {
        True -> #(NoMatch, s, st)
        False ->
          run_once(
            st,
            compiled,
            s,
            js_string.byte_offset(s, last_index),
            sticky,
          )
      }
      case found {
        NoMatch -> #(NoMatch, s, set_last_index(st, h, mk_int(0)))
        Match(whole: #(start, size), ..) -> {
          let end = js_string.index_at(s, start + size)
          #(found, s, set_last_index(st, h, mk_int(end)))
        }
      }
    }
    NotCompiled -> #(NoMatch, s, st)
  }
}

/// one run from a byte offset. A long string is only gone through if that takes
/// more than a look at it
pub fn run_once(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  from: Int,
  sticky: Bool,
) -> #(Match, JsVal, Agent) {
  case compiled {
    CompiledRegExp(program:, group_count:, ..) ->
      case run_short(program, group_count, js_string.text(s), from, sticky) {
        Ok(found) -> #(found, s, st)
        Error(Nil) -> {
          let #(Subject(value:, text:, well_formed:), st) = subject(st, s)
          let found =
            run_long(program, group_count, text, from, sticky, well_formed)
          #(found, value, st)
        }
      }
    NotCompiled -> #(NoMatch, s, st)
  }
}

pub fn matcher(st: Agent, h: Handle) -> #(CompiledRegExp, Agent) {
  case rt_store.cell_get(st, h) {
    SObject(kind: RegExpObj(compiled: CompiledRegExp(..) as compiled, ..), ..) -> #(
      compiled,
      st,
    )
    SObject(kind: RegExpObj(source:, flags:, ..), ..) as cell -> {
      let #(made, st) = made(st, source, flags)
      let assert SObject(kind: RegExpObj(compiled:, ..) as kind, ..) = made
      #(compiled, rt_store.cell_set(st, h, SObject(..cell, kind:)))
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "RegExp.prototype.exec requires that 'this' be a RegExp",
      )
  }
}

/// what `create_literal` makes another of, which is a regexp that hasn't been
/// touched and has its matcher
fn made(st: Agent, source: String, flags: String) -> #(Cell, Agent) {
  case dict.get(memo(st).made, #(source, flags)) {
    Ok(cell) -> #(cell, st)
    Error(Nil) -> {
      // a pattern out of a longer text would keep all of it alive
      let source = copy_text(source)
      let #(program, group_count, named) = compile(source, flags)
      let #(names, st) = group_names(st, named)
      let compiled =
        CompiledRegExp(
          program:,
          group_count:,
          names:,
          global: has_flag(flags, "g"),
          sticky: has_flag(flags, "y"),
          has_indices: has_flag(flags, "d"),
        )
      let #(cell, st) = new_regexp(st, source, flags, compiled)
      let memo = memo(st)
      let made = case dict.size(memo.made) < 256 {
        True -> memo.made
        False -> dict.new()
      }
      let made = dict.insert(made, #(source, flags), cell)
      #(cell, remember(st, RegExpMemo(..memo, made:)))
    }
  }
}

fn group_names(st: Agent, named: List(#(String, Int))) -> #(GroupNames, Agent) {
  use <- bool.guard(named == [], #(NoGroupNames, st))
  let numbers = list.group(named, fn(group) { group.0 })
  let names = {
    use name <- list.map(list.unique(list.map(named, fn(group) { group.0 })))
    let groups =
      dict.get(numbers, name)
      |> result.unwrap([])
      |> list.map(fn(group) { group.1 })
    // a name out of the pattern would keep all of it alive
    #(key.named(copy_text(name)), list.reverse(groups))
  }
  let #(shape, st) =
    rt_obj.shape_for_data(st, list.map(names, fn(name) { name.0 }))
  #(GroupNames(names:, shape:), st)
}

@external(erlang, "binary", "copy")
fn copy_text(text: String) -> String

/// the array for a match, which is also what RegExp's statics are then about
pub fn build_exec_result(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  whole: #(Int, Int),
  groups: List(#(Int, Int)),
) -> #(JsVal, Agent) {
  let index = js_string.index_at(s, whole.0)
  let #(start, size) = whole
  let matched = js_string.byte_slice(s, start, size)
  let captured = captures(s, groups)
  let values = [matched, ..captured]
  let #(groups_value, st) = groups_object(st, compiled, captured)
  let #(h, st) = case compiled {
    CompiledRegExp(has_indices: True, names:, ..) -> {
      let #(indices, st) = make_indices(st, s, whole, groups, names)
      let st =
        update_legacy_statics(st, js_string.text(s), Match(whole:, groups:))
      alloc_array_with_props(st, values, [
        #(names.index, mk_int(index)),
        #(names.input, s),
        #(names.groups, groups_value),
        #(named("indices"), indices),
      ])
    }
    _ -> {
      let cell = exec_result(st, values, index, s, groups_value)
      let text = js_string.text(s)
      let statics = LegacyStatics(input: text, subject: text, whole:, groups:)
      let regexp_statics =
        dict.insert(
          st.store.regexp_statics,
          st.realm.regexp.constructor.id,
          statics,
        )
      let store = Store(..st.store, regexp_statics:)
      rt_store.cell_new_storing(st, store, cell)
    }
  }
  #(mk_object(h), st)
}

/// the `groups` of a match, undefined when the pattern names none
pub fn groups_object(
  st: Agent,
  compiled: CompiledRegExp,
  captures: List(JsVal),
) -> #(JsVal, Agent) {
  case compiled {
    CompiledRegExp(names: GroupNames(names:, shape:), ..) ->
      named_values_object(st, names, shape, captures)
    CompiledRegExp(names: NoGroupNames, ..) | NotCompiled -> #(
      mk_undefined(),
      st,
    )
  }
}

fn named_values_object(
  st: Agent,
  names: List(#(PropertyKey, List(Int))),
  shape: Option(#(Int, types.ShapeOffsets)),
  values: List(JsVal),
) -> #(JsVal, Agent) {
  case shape {
    Some(#(shape_id, offsets)) -> {
      let slots = shape_slots(by_name(names, values))
      let #(h, st) =
        rt_store.cell_new(
          st,
          types.SShapedObject(shape_id:, proto: None, slots:, offsets:),
        )
      #(mk_object(h), st)
    }
    None -> {
      let #(h, st) = {
        use seq <- rt_store.cell_new_with(st, list.length(names))
        let props = {
          use #(#(name, _), value), i <- list.index_map(list.zip(
            names,
            by_name(names, values),
          ))
          #(name, types.plain_property(value, seq + i))
        }
        plain_object(Ordinary, None, prop_map.from_list(props))
      }
      #(mk_object(h), st)
    }
  }
}

fn make_indices(
  st: Agent,
  s: JsVal,
  whole: #(Int, Int),
  groups: List(#(Int, Int)),
  names: GroupNames,
) -> #(JsVal, Agent) {
  let realm = st.realm
  let #(rev_pairs, st) =
    list.fold([whole, ..groups], #([], st), fn(acc, cap) {
      let #(vals, st) = acc
      let #(start, len) = cap
      case start >= 0 {
        True -> {
          let #(pair_h, st) =
            common.alloc_array(
              st,
              [
                mk_int(js_string.index_at(s, start)),
                mk_int(js_string.index_at(s, start + len)),
              ],
              realm.array.prototype,
            )
          #([mk_object(pair_h), ..vals], st)
        }
        False -> #([mk_undefined(), ..vals], st)
      }
    })
  let pairs = list.reverse(rev_pairs)
  let #(groups_val, st) = case names {
    NoGroupNames -> #(mk_undefined(), st)
    GroupNames(names:, shape:) ->
      named_values_object(st, names, shape, list.drop(pairs, 1))
  }
  let #(arr_h, st) =
    alloc_array_with_props(st, pairs, [#(names.groups, groups_val)])
  #(mk_object(arr_h), st)
}

fn alloc_array_with_props(
  st: Agent,
  values: List(JsVal),
  entries: List(#(key.PropertyKey, JsVal)),
) -> #(Handle, Agent) {
  let array_proto = st.realm.shared.array_proto
  use seq <- rt_store.cell_new_with(st, list.length(entries))
  let props =
    list.index_map(entries, fn(entry, i) {
      let #(name, value) = entry
      #(name, types.plain_property(value, seq + i))
    })
  SObject(
    kind: ArrayObj(list.length(values)),
    proto: array_proto,
    props: prop_map.from_list(props),
    symbol_props: [],
    elements: elements.from_list(values),
    extensible: integrity.True,
  )
}

fn regexp_exec(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  case is_regexp_object(st, this), classify(this) {
    True, KHandle(h) -> {
      let #(s, st) =
        rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
      builtin_exec(st, h, s)
    }
    _, _ -> not_regexp(st, "exec")
  }
}

fn regexp_test(st: Agent, this: JsVal, args: List(JsVal)) -> #(JsVal, Agent) {
  let h = require_object(st, this, ".test")
  let #(s, st) = rt_val.to_js_string(st, helpers.first_arg_or_undefined(args))
  let #(plain, st) = plain(st, h)
  case plain {
    Plain(compiled:, last_index:) -> {
      let #(found, s, st) = run_ready(st, h, compiled, last_index, s)
      let st = update_legacy_statics(st, js_string.text(s), found)
      #(mk_bool(found != NoMatch), st)
    }
    NotPlain -> {
      let #(result, st) = exec_abstract(st, this, s)
      #(mk_bool(classify(result) != KNull), st)
    }
  }
}

fn prototype_compile(
  st: Agent,
  this: JsVal,
  args: List(JsVal),
) -> #(JsVal, Agent) {
  let realm_proto = st.realm.regexp.prototype
  let h = case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: RegExpObj(..), proto: Some(proto), ..)
          if proto == realm_proto
        -> h
        _ -> not_regexp(st, "compile")
      }
    _ -> not_regexp(st, "compile")
  }
  let #(pattern_v, flags_v) = helpers.two_args_or_undefined(args)
  let #(source, flags, st) = case classify(pattern_v) {
    KHandle(ph) ->
      case rt_store.cell_get(st, ph) {
        SObject(kind: RegExpObj(source: p, flags: f, ..), ..) ->
          case classify(flags_v) {
            KUndef -> #(p, f, st)
            _ ->
              rt_val.throw_type_error(
                st,
                "Cannot supply flags when constructing one RegExp from another",
              )
          }
        _ -> pattern_and_flags_from_strings(st, pattern_v, flags_v)
      }
    _ -> pattern_and_flags_from_strings(st, pattern_v, flags_v)
  }
  let #(fresh, st) = regexp_cell(st, source, flags)
  let assert SObject(kind:, ..) = fresh
  let st =
    rt_store.cell_update(st, h, fn(cell) {
      case cell {
        SObject(kind: RegExpObj(..), ..) -> SObject(..cell, kind:)
        _ -> cell
      }
    })
  let st = set_last_index(st, h, mk_int(0))
  #(this, st)
}

fn not_regexp(st: Agent, method: String) -> a {
  rt_val.throw_type_error(
    st,
    "RegExp.prototype." <> method <> " requires that 'this' be a RegExp",
  )
}

/// a regexp that has only its lastIndex, an index that can be written, with
/// nothing changed on the prototype, so that nobody can tell what is read of it
/// or called on it
pub type Plain {
  Plain(compiled: CompiledRegExp, last_index: Int)
  NotPlain
}

pub fn plain(st: Agent, h: Handle) -> #(Plain, Agent) {
  let cell = rt_store.cell_get(st, h)
  let #(last_index, st) = plain_last_index(st, cell)
  case cell {
    _ if last_index < 0 -> #(NotPlain, st)
    SObject(kind: RegExpObj(compiled: CompiledRegExp(..) as compiled, ..), ..) -> #(
      Plain(compiled:, last_index:),
      st,
    )
    _ -> {
      let #(compiled, st) = matcher(st, h)
      #(Plain(compiled:, last_index:), st)
    }
  }
}

/// the lastIndex of the cell of a regexp that is plain, else -1
fn plain_last_index(st: Agent, cell: Cell) -> #(Int, Agent) {
  let prototype = st.realm.regexp.prototype
  case cell {
    SObject(
      kind: RegExpObj(..),
      proto: Some(proto),
      props:,
      symbol_props: [],
      ..,
    )
      if proto == prototype
    ->
      case proto_pristine(st) {
        #(True, st) -> #(only_last_index(props), st)
        #(False, st) -> #(-1, st)
      }
    _ -> #(-1, st)
  }
}

fn intrinsic_getter(
  st: Agent,
  props: PropMap(types.Property),
  name: String,
  expected: RegExpNative,
) -> Bool {
  case prop_map.get(props, named(name)) {
    Ok(types.AccessorProperty(get: Some(g), ..)) -> is_native(st, g, expected)
    _ -> False
  }
}

pub fn read_flags(st: Agent, rx: JsVal) -> #(String, Agent) {
  let #(flags_v, st) = rt_val.get_named(st, rx, names.flags, None)
  rt_val.to_string(st, flags_v)
}

pub fn species_constructor(
  st: Agent,
  o: JsVal,
  default_ctor: Handle,
) -> #(JsVal, Agent) {
  let #(c, st) = rt_val.get_named(st, o, names.constructor, None)
  case classify(c) {
    KUndef -> #(mk_object(default_ctor), st)
    KHandle(_) -> {
      let #(s, st) = rt_val.get_symbol(st, c, types.symbol_species)
      case classify(s) {
        KUndef | KNull -> #(mk_object(default_ctor), st)
        KHandle(_) -> #(s, st)
        _ ->
          rt_val.throw_type_error(
            st,
            "constructor[Symbol.species] is not a constructor",
          )
      }
    }
    _ -> rt_val.throw_type_error(st, "object.constructor is not an Object")
  }
}

const all_flags = [
  HasIndicesFlag,
  GlobalFlag,
  IgnoreCaseFlag,
  MultilineFlag,
  DotAllFlag,
  UnicodeFlag,
  UnicodeSetsFlag,
  StickyFlag,
]

fn flag_property(f: RegExpFlag) -> String {
  case f {
    HasIndicesFlag -> "hasIndices"
    GlobalFlag -> "global"
    IgnoreCaseFlag -> "ignoreCase"
    MultilineFlag -> "multiline"
    DotAllFlag -> "dotAll"
    UnicodeFlag -> "unicode"
    UnicodeSetsFlag -> "unicodeSets"
    StickyFlag -> "sticky"
  }
}

fn flag_char(f: RegExpFlag) -> String {
  case f {
    HasIndicesFlag -> "d"
    GlobalFlag -> "g"
    IgnoreCaseFlag -> "i"
    MultilineFlag -> "m"
    DotAllFlag -> "s"
    UnicodeFlag -> "u"
    UnicodeSetsFlag -> "v"
    StickyFlag -> "y"
  }
}
