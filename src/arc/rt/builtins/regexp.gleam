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
  type Agent, type BuiltinPair, type CompiledRegExp, type GroupNames,
  type Handle, type JsVal, type LegacyStatic, type LegacyStatics, type Property,
  type RegExpFlag, type RegExpNative, Agent, ArrayObj, CompiledRegExp,
  DataProperty, DotAllFlag, GlobalFlag, GroupNames, HasIndicesFlag,
  IgnoreCaseFlag, KHandle, KNull, KStr, KUndef, LegacyInput, LegacyLastMatch,
  LegacyLastParen, LegacyLeftContext, LegacyParen1, LegacyParen2, LegacyParen3,
  LegacyParen4, LegacyParen5, LegacyParen6, LegacyParen7, LegacyParen8,
  LegacyParen9, LegacyRightContext, LegacyStatics, MultilineFlag, NativeFn,
  NoGroupNames, NotCompiled, Ordinary, RegExpConstructor, RegExpEscape,
  RegExpGetFlag, RegExpGetFlags, RegExpGetSource, RegExpLegacyGetter,
  RegExpLegacyInputSetter, RegExpN, RegExpObj, RegExpPrototypeCompile,
  RegExpPrototypeExec, RegExpPrototypeTest, RegExpPrototypeToString,
  RegExpSymbolMatch, RegExpSymbolMatchAll, RegExpSymbolReplace,
  RegExpSymbolSearch, RegExpSymbolSplit, SObject, StickyFlag, Store, UnicodeFlag,
  UnicodeSetsFlag, classify, mk_bool, mk_built_string, mk_int, mk_null,
  mk_object, mk_string, mk_undefined, plain_object,
}
import arc/rt/utf8
import arc/rt/val as rt_val
import gleam/bit_array
import gleam/bool
import gleam/dict.{type Dict}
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
      fn(_) {
        RegExpN(RegExpConstructor(proto_props: None, compiled: dict.new()))
      },
      "RegExp",
      2,
      static_methods,
    )
  let st = install_legacy_accessors(st, fn_proto, bt.constructor)
  let st =
    list.fold(
      [
        #(types.symbol_match, RegExpSymbolMatch, "[Symbol.match]", 1),
        #(types.symbol_match_all, RegExpSymbolMatchAll, "[Symbol.matchAll]", 1),
        #(types.symbol_replace, RegExpSymbolReplace, "[Symbol.replace]", 2),
        #(types.symbol_search, RegExpSymbolSearch, "[Symbol.search]", 1),
        #(types.symbol_split, RegExpSymbolSplit, "[Symbol.split]", 2),
      ],
      st,
      fn(st, spec) {
        let #(sym, tok, name, arity) = spec
        let #(fn_h, st) =
          common.alloc_rooted_native_fn(st, fn_proto, RegExpN(tok), name, arity)
        let #(prop, st) = rt_store.builtin_property(st, mk_object(fn_h))
        common.add_symbol_property(st, bt.prototype, sym, prop)
      },
    )
  let st = common.add_species_accessor(st, fn_proto, bt.constructor)
  #(bt, st)
}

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
  alloc_regexp(st, checked(st, source, flags), Some(proto))
}

pub fn create(st: Agent, p: JsVal, f: JsVal) -> #(JsVal, Agent) {
  let #(source, flags, st) = pattern_and_flags_from_strings(st, p, f)
  let #(h, st) =
    alloc_regexp(
      st,
      checked(st, source, flags),
      Some(st.realm.regexp.prototype),
    )
  #(mk_object(h), st)
}

pub fn is_regexp(st: Agent, val: JsVal) -> #(Bool, Agent) {
  case classify(val) {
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

type CtorState {
  CtorState(
    proto_props: Option(PropMap(Property)),
    compiled: Dict(String, CompiledRegExp),
  )
}

fn ctor_state(st: Agent) -> Option(CtorState) {
  case rt_store.cell_get(st, st.realm.regexp.constructor) {
    SObject(
      kind: NativeFn(
        token: RegExpN(RegExpConstructor(proto_props:, compiled:)),
        ..,
      ),
      ..,
    ) -> Some(CtorState(proto_props:, compiled:))
    _ -> None
  }
}

fn update_constructor(
  st: Agent,
  ctor: Handle,
  update: fn(CtorState) -> CtorState,
) -> Agent {
  use cell <- rt_store.cell_update(st, ctor)
  case cell {
    SObject(
      kind: NativeFn(
        token: RegExpN(RegExpConstructor(proto_props:, compiled:)),
        name:,
        length:,
        constructible:,
      ),
      ..,
    ) -> {
      let CtorState(proto_props:, compiled:) =
        update(CtorState(proto_props:, compiled:))
      SObject(
        ..cell,
        kind: NativeFn(
          token: RegExpN(RegExpConstructor(proto_props:, compiled:)),
          name:,
          length:,
          constructible:,
        ),
      )
    }
    other -> other
  }
}

// usually takes one compare against the last props map we saw pristine
pub fn proto_pristine(st: Agent) -> #(Bool, Agent) {
  case rt_store.cell_get(st, st.realm.regexp.prototype), ctor_state(st) {
    SObject(props:, ..), Some(CtorState(proto_props:, ..)) ->
      case proto_props {
        Some(seen) ->
          case seen == props {
            True -> #(True, st)
            False -> verify_pristine(st, props)
          }
        None -> verify_pristine(st, props)
      }
    _, _ -> #(False, st)
  }
}

fn verify_pristine(st: Agent, props: PropMap(Property)) -> #(Bool, Agent) {
  let exec = case prop_map.get(props, names.exec) {
    Ok(DataProperty(value:, ..)) -> is_intrinsic_exec(st, value)
    _ -> False
  }
  let pristine =
    exec
    && intrinsic_getter(st, props, "flags", RegExpGetFlags)
    && list.all(all_flags, fn(f) {
      intrinsic_getter(st, props, flag_property(f), RegExpGetFlag(f))
    })
  case pristine {
    False -> #(False, st)
    True -> {
      let st = {
        use state <- update_constructor(st, st.realm.regexp.constructor)
        CtorState(..state, proto_props: Some(props))
      }
      #(True, st)
    }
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
    KHandle(h) ->
      case plain_flags(st, h) {
        #(Some(flags), st) -> #(mk_string(flags), st)
        #(None, st) -> build_flags(st, this, all_flags, "")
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

pub fn create_literal(
  st: Agent,
  source: String,
  flags: String,
) -> #(JsVal, Agent) {
  let source = stored_source(source)
  let flags = canonical_flags(flags)
  let compiled = known(st, source, flags) |> option.unwrap(NotCompiled)
  let #(h, st) =
    alloc_regexp(
      st,
      RegExpObj(source:, flags:, compiled:),
      Some(st.realm.regexp.prototype),
    )
  #(types.mk_object(h), st)
}

fn stored_source(source: String) -> String {
  case source {
    "" -> "(?:)"
    _ -> source
  }
}

fn alloc_regexp(
  st: Agent,
  kind: types.ObjKind,
  proto: Option(Handle),
) -> #(Handle, Agent) {
  let #(seq, st) = rt_store.next_prop_seq(st)
  let li_prop =
    types.DataProperty(
      value: mk_int(0),
      writable: True,
      enumerable: False,
      configurable: False,
      seq:,
    )
  rt_store.cell_new(
    st,
    plain_object(
      kind,
      proto,
      prop_map.from_list([#(names.last_index, li_prop)]),
    ),
  )
}

/// what `new RegExp(it, it.flags)` gives for a regexp with the usual prototype
pub fn copy(st: Agent, h: Handle) -> #(Handle, Agent) {
  let #(compiled, st) = matcher(st, h)
  let assert SObject(kind: RegExpObj(source:, flags:, ..), proto:, ..) =
    rt_store.cell_get(st, h)
  alloc_regexp(st, RegExpObj(source:, flags:, compiled:), proto)
}

// §22.2.3.3 regexpinitialize, or its syntax error. One that has run before needs no
// second look at its pattern
fn checked(st: Agent, pattern: String, flags: String) -> types.ObjKind {
  let parsed = or_syntax_error(st, regex.validate_flags(flags))
  let source = stored_source(pattern)
  let flags = canonical_flags(flags)
  case known(st, source, flags) {
    Some(compiled) -> RegExpObj(source:, flags:, compiled:)
    None -> {
      let bytes = <<pattern:utf8>>
      let Nil =
        regex.validate_pattern(bytes, 0, bit_array.byte_size(bytes), parsed)
        |> or_syntax_error(st, _)
      RegExpObj(source:, flags:, compiled: NotCompiled)
    }
  }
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

@external(erlang, "arc_rt_regexp_ffi", "last_index")
fn plain_last_index(props: PropMap(Property)) -> Int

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

/// sets lastIndex to 0, writing nothing if that is what it is
pub fn reset_last_index(st: Agent, h: Handle) -> Agent {
  case rt_store.cell_get(st, h) {
    SObject(props:, ..) ->
      case prop_map.get(props, names.last_index) {
        Ok(DataProperty(value:, writable: True, ..)) ->
          case value == mk_int(0) {
            True -> st
            False -> set_last_index(st, h, mk_int(0))
          }
        _ -> set_last_index(st, h, mk_int(0))
      }
    _ -> set_last_index(st, h, mk_int(0))
  }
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
  use <- bool.lazy_guard(is_regexp && is_intrinsic_exec(st, exec_fn), fn() {
    builtin_exec(st, h, s)
  })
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

fn is_intrinsic_exec(st: Agent, f: JsVal) -> Bool {
  case classify(f) {
    KHandle(fh) ->
      case rt_store.cell_get(st, fh) {
        SObject(kind: NativeFn(token: RegExpN(RegExpPrototypeExec), ..), ..) ->
          True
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
      case plain_last_index(props) {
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
      let #(compiled, st) = compile_cached(st, source, flags)
      let kind = RegExpObj(source:, flags:, compiled:)
      #(compiled, rt_store.cell_set(st, h, SObject(..cell, kind:)))
    }
    _ ->
      rt_val.throw_type_error(
        st,
        "RegExp.prototype.exec requires that 'this' be a RegExp",
      )
  }
}

fn compiled_key(source: String, flags: String) -> String {
  flags <> "/" <> source
}

/// what one with the same pattern and flags was compiled to lately
fn known(st: Agent, source: String, flags: String) -> Option(CompiledRegExp) {
  use CtorState(compiled:, ..) <- option.then(ctor_state(st))
  dict.get(compiled, compiled_key(source, flags)) |> option.from_result
}

fn compile_cached(
  st: Agent,
  source: String,
  flags: String,
) -> #(CompiledRegExp, Agent) {
  case known(st, source, flags) {
    Some(compiled) -> #(compiled, st)
    None -> {
      let key = compiled_key(source, flags)
      let #(program, group_count, named) = compile(source, flags)
      let #(names, st) = group_names(st, named)
      let fresh =
        CompiledRegExp(
          program:,
          group_count:,
          names:,
          global: has_flag(flags, "g"),
          sticky: has_flag(flags, "y"),
          has_indices: has_flag(flags, "d"),
        )
      let st = {
        use state <- update_constructor(st, st.realm.regexp.constructor)
        let cache = case dict.size(state.compiled) < 256 {
          True -> state.compiled
          False -> dict.new()
        }
        CtorState(..state, compiled: dict.insert(cache, key, fresh))
      }
      #(fresh, st)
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
  let #(pristine, st) = pristine_exec(st, h)
  case pristine {
    True -> {
      let #(compiled, last_index, st) = ready_to_run(st, h)
      let #(found, s, st) = run_ready(st, h, compiled, last_index, s)
      let st = update_legacy_statics(st, js_string.text(s), found)
      #(mk_bool(found != NoMatch), st)
    }
    False -> {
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
  let kind = checked(st, source, flags)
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

/// the matcher of a regexp that has only its lastIndex, a writable one, with
/// nothing changed on the prototype, so that nobody can tell what is read of it
/// or called on it
pub fn plain_matcher(st: Agent, h: Handle) -> #(Option(CompiledRegExp), Agent) {
  case plain_flags(st, h) {
    #(Some(_), st) -> {
      let #(compiled, st) = matcher(st, h)
      #(Some(compiled), st)
    }
    #(None, st) -> #(None, st)
  }
}

/// whether asking if a regexp is one, as `new RegExp(it)` does, runs no code.
/// proto_pristine doesn't see a prototype's symbols
pub fn inherits_plain_match(st: Agent) -> Bool {
  case rt_store.cell_get(st, st.realm.regexp.prototype) {
    SObject(symbol_props:, ..) ->
      case list.key_find(symbol_props, types.symbol_match) {
        Ok(DataProperty(..)) -> True
        Ok(types.AccessorProperty(..)) | Error(Nil) -> False
      }
    _ -> False
  }
}

/// the flags of a regexp that is plain in the way plain_matcher says
fn plain_flags(st: Agent, h: Handle) -> #(Option(String), Agent) {
  let proto = st.realm.regexp.prototype
  case rt_store.cell_get(st, h) {
    SObject(
      kind: RegExpObj(flags:, ..),
      proto: Some(p),
      props:,
      symbol_props: [],
      ..,
    )
      if p == proto
    ->
      case prop_map.size(props), prop_map.get(props, names.last_index) {
        1, Ok(DataProperty(writable: True, ..)) ->
          case proto_pristine(st) {
            #(True, st) -> #(Some(flags), st)
            #(False, st) -> #(None, st)
          }
        _, _ -> #(None, st)
      }
    _ -> #(None, st)
  }
}

// flags that came out of validation have no double, and the spec's order for them is
// that of the alphabet
fn canonical_flags(flags: String) -> String {
  case are_in_order(<<flags:utf8>>) {
    True -> flags
    False -> {
      use acc, f <- list.fold(all_flags, "")
      case has_flag(flags, flag_char(f)) {
        True -> acc <> flag_char(f)
        False -> acc
      }
    }
  }
}

fn are_in_order(flags: BitArray) -> Bool {
  case flags {
    <<a, b, _:bits>> if a > b -> False
    <<_, rest:bits>> -> are_in_order(rest)
    _ -> True
  }
}

fn intrinsic_getter(
  st: Agent,
  props: PropMap(types.Property),
  name: String,
  expected: RegExpNative,
) -> Bool {
  case prop_map.get(props, named(name)) {
    Ok(types.AccessorProperty(get: Some(g), ..)) ->
      case classify(g) {
        KHandle(gh) ->
          case rt_store.cell_get(st, gh) {
            SObject(kind: NativeFn(token: RegExpN(native), ..), ..) ->
              native == expected
            _ -> False
          }
        _ -> False
      }
    _ -> False
  }
}

pub fn read_flags(st: Agent, rx: JsVal) -> #(String, Agent) {
  let #(flags_v, st) = rt_val.get_named(st, rx, names.flags, None)
  rt_val.to_string(st, flags_v)
}

// true when rx has no own exec and the proto's exec is the untouched intrinsic
fn pristine_exec(st: Agent, h: Handle) -> #(Bool, Agent) {
  let proto = st.realm.regexp.prototype
  case rt_store.cell_get(st, h) {
    SObject(kind: RegExpObj(..), proto: Some(p), props:, ..) if p == proto ->
      case prop_map.has_key(props, names.exec) {
        True -> #(False, st)
        False -> proto_pristine(st)
      }
    _ -> #(False, st)
  }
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
