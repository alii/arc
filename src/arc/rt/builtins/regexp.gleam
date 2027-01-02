import arc/bytecode/key.{type PropertyKey, named}
import arc/bytecode/names
import arc/internal/bytes
import arc/internal/digits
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
  type Handle, type JsVal, type LegacyStatic, type LegacyStatics, type Match,
  type Property, type Reading, type RegExpFlag, type RegExpMemo,
  type RegExpNative, type UntouchedProto, Agent, ArrayObj, AsItIs,
  CompiledRegExp, DataProperty, DotAllFlag, GlobalFlag, GroupNames, Halves,
  HasIndicesFlag, IgnoreCaseFlag, KHandle, KNull, KUndef, LegacyInput,
  LegacyLastMatch, LegacyLastParen, LegacyLeftContext, LegacyParen1,
  LegacyParen2, LegacyParen3, LegacyParen4, LegacyParen5, LegacyParen6,
  LegacyParen7, LegacyParen8, LegacyParen9, LegacyRightContext, LegacyStatics,
  Match, MultilineFlag, NativeFn, NoGroupNames, NoMatch, NotCompiled, Ordinary,
  RegExpConstructor, RegExpEscape, RegExpGetFlag, RegExpGetFlags,
  RegExpGetSource, RegExpLegacyGetter, RegExpLegacyInputSetter, RegExpMemo,
  RegExpN, RegExpObj, RegExpPrototypeCompile, RegExpPrototypeExec,
  RegExpPrototypeTest, RegExpPrototypeToString, RegExpSymbolMatch,
  RegExpSymbolMatchAll, RegExpSymbolReplace, RegExpSymbolSearch,
  RegExpSymbolSplit, SObject, SeenSubject, StickyFlag, UnicodeFlag,
  UnicodeSetsFlag, Units, UntouchedProto, classify, handle_id, mk_bool,
  mk_built_string, mk_int, mk_null, mk_object, mk_string, mk_undefined,
  plain_object,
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
  #(names.symbol_match, RegExpSymbolMatch, "[Symbol.match]", 1),
  #(names.symbol_match_all, RegExpSymbolMatchAll, "[Symbol.matchAll]", 1),
  #(names.symbol_replace, RegExpSymbolReplace, "[Symbol.replace]", 2),
  #(names.symbol_search, RegExpSymbolSearch, "[Symbol.search]", 1),
  #(names.symbol_split, RegExpSymbolSplit, "[Symbol.split]", 2),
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
  let #(proto, st) = rt_call.instance_proto(st, new_target, fn(r) { r.regexp })
  let #(source, flags, st) = pattern_and_flags_from_strings(st, p, f)
  let #(cell, st) = regexp_cell(st, source, flags)
  let assert SObject(..) as cell = cell
  rt_store.cell_new(st, SObject(..cell, proto:))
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
      let #(matcher, st) = rt_val.get_symbol(st, val, names.symbol_match)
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
      let #(s, st) = rt_val.to_wtf8(st, helpers.first_arg_or_undefined(args))
      let LegacyStatics(subject:, found:, ..) = legacy_statics(st, ctor)
      let regexp_statics = legacy_statics_with(st, ctor, s, subject, found)
      #(mk_undefined(), Agent(..st, regexp_statics:))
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
  let last = st.regexp_statics
  use <- bool.guard(last.constructor == handle_id(ctor), last)
  dict.get(last.others, handle_id(ctor))
  |> result.lazy_unwrap(fn() { types.no_legacy_statics(handle_id(ctor)) })
}

fn legacy_statics_with(
  st: Agent,
  ctor: Handle,
  input: String,
  subject: String,
  found: Match,
) -> LegacyStatics {
  let last = st.regexp_statics
  let others = case last.constructor == handle_id(ctor) {
    True -> last.others
    False ->
      last.others
      |> dict.delete(handle_id(ctor))
      |> dict.insert(
        last.constructor,
        LegacyStatics(..last, others: dict.new()),
      )
  }
  LegacyStatics(constructor: handle_id(ctor), input:, subject:, found:, others:)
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

/// whether the prototype still has the exec and the flags it came with
pub fn proto_pristine(st: Agent) -> #(Bool, Agent) {
  let #(untouched, st) = untouched_proto(st)
  #(untouched != None, st)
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
    SObject(props:, ..) -> {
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
          is_intrinsic(st, prop_map.get(props, symbol), native)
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
        SObject(kind: RegExpObj(..), proto: Some(proto), props:, ..)
          if proto == st.realm.regexp.prototype
        ->
          // its own symbols would be among the properties
          case prop_map.size(props) {
            1 -> usual_symbols(st)
            _ -> #(False, st)
          }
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
    Match(..) -> Agent(..st, regexp_statics: legacy_statics_after(st, s, found))
  }
}

// called by name from arc_rt_regexp_ffi
pub fn legacy_statics_after(
  st: Agent,
  s: String,
  found: Match,
) -> LegacyStatics {
  legacy_statics_with(st, st.realm.regexp.constructor, s, s, found)
}

fn legacy_static_value(statics: LegacyStatics, which: LegacyStatic) -> String {
  let LegacyStatics(input:, subject: s, found:, ..) = statics
  let #(#(start, len), groups) = case found {
    Match(whole:, groups:) -> #(whole, groups)
    NoMatch -> #(#(0, 0), [])
  }
  let paren = fn(n) {
    helpers.list_at(groups, n - 1)
    |> option.map(capture_to_legacy_string(s, _))
    |> option.unwrap("")
  }
  case which {
    types.LegacyInput -> input
    types.LegacyLastMatch -> part(s, start, start + len)
    types.LegacyLastParen ->
      list.last(groups)
      |> result.map(capture_to_legacy_string(s, _))
      |> result.unwrap("")
    types.LegacyLeftContext -> part(s, 0, start)
    types.LegacyRightContext -> part(s, start + len, string.byte_size(s))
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
    #(start, len) if start >= 0 -> part(s, start, start + len)
    _ -> ""
  }
}

/// from one byte to another of a text, which can both be halfway a codepoint
@external(erlang, "arc_rt_wtf8_ffi", "part")
fn part(text: String, from: Int, until: Int) -> String

fn get_source(st: Agent, this: JsVal) -> #(JsVal, Agent) {
  case require_regexp_or_proto(st, this, "source") {
    ReadRegExp(s, _) -> #(mk_string(escaped_source(s)), st)
    ReadRegExpProto -> #(mk_string("(?:)"), st)
  }
}

@external(erlang, "arc_rt_regexp_ffi", "escaped_source")
fn escaped_source(pattern: String) -> String

// §22.2.5.1
fn regexp_escape(st: Agent, args: List(JsVal)) -> #(JsVal, Agent) {
  let s = helpers.first_arg_or_undefined(args)
  case js_string.is_str(s) {
    True -> {
      let text = bit_array.from_string(js_string.wtf8(s))
      #(mk_string(escape_string(text)), st)
    }
    False -> rt_val.throw_type_error(st, "RegExp.escape requires a string")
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
    _ -> escape_chars(chars, "")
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
    // half of a surrogate pair
    <<0xED, 2:2, high:6, 2:2, low:6, rest:bits>> ->
      escape_chars(rest, acc <> "\\u" <> lower_hex(0xD000 + high * 64 + low, 4))
    _ -> acc
  }
}

fn escape_char(c: UtfCodepoint) -> String {
  let n = string.utf_codepoint_to_int(c)
  let text = string.from_utf_codepoints([c])
  use <- bool.lazy_guard(regex.is_syntax_char(text), fn() { "\\" <> text })
  let hex =
    is_other_punctuator(text) || is_white_space(n) || is_line_terminator(n)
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
  let prototype = st.realm.regexp.prototype
  case classify(this) {
    KHandle(h) ->
      case rt_store.cell_get(st, h) {
        SObject(kind: RegExpObj(flags:, ..), proto: Some(proto), props:, ..)
          if proto == prototype
        -> {
          let #(pristine, st) = proto_pristine(st)
          // the one is its lastIndex
          case pristine && prop_map.size(props) == 1 {
            True -> #(mk_string(flags), st)
            False -> build_flags(st, this, all_flags, "")
          }
        }
        _ -> build_flags(st, this, all_flags, "")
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
  let #(src, st) = rt_val.to_wtf8(st, src_v)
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
    _ -> rt_val.to_wtf8(st, pattern_v)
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
    Error(Nil) -> #(new_regexp(st, source, flags, NotCompiled), st)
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
          #(new_regexp(st, source, flags, NotCompiled), st)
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
) -> Cell {
  plain_object(
    RegExpObj(source:, flags:, compiled:),
    st.realm.regexp.as_proto,
    st.realm.shared.regexp_props,
  )
}

/// what every regexp begins with. They share it, as `lastIndex` comes before anything
/// that is added to one
pub fn instance_properties(st: Agent) -> #(PropMap(Property), Agent) {
  let #(seq, st) = rt_store.next_prop_seq(st)
  let last_index =
    types.DataProperty(
      value: mk_int(0),
      writable: True,
      enumerable: False,
      configurable: False,
      seq:,
    )
  #(prop_map.from_list([#(names.last_index, last_index)]), st)
}

/// what `new RegExp(it, it.flags)` gives for a regexp with the usual prototype,
/// not yet in the heap
pub fn copy(st: Agent, h: Handle) -> #(Cell, Agent) {
  let assert SObject(kind: RegExpObj(source:, flags:, ..), ..) =
    rt_store.cell_get(st, h)
  made(st, source, flags)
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

@external(erlang, "arc_regexp_ffi", "has_flag")
pub fn has_flag(flags: String, flag: String) -> Bool

@external(erlang, "arc_regexp_ffi", "compile")
fn compile(
  pattern: String,
  flags: String,
) -> #(types.RegExpProgram, Int, List(#(String, Int)))

@external(erlang, "arc_regexp_ffi", "run")
fn run_on_text(
  program: types.RegExpProgram,
  group_count: Int,
  text: String,
  from: Int,
  sticky: Bool,
  well_formed: Bool,
) -> Match

@external(erlang, "arc_regexp_ffi", "find_all")
fn run_all_on_text(
  program: types.RegExpProgram,
  group_count: Int,
  text: String,
  from: Int,
  sticky: Bool,
  well_formed: Bool,
  batch: Int,
) -> Hits

@external(erlang, "arc_regexp_ffi", "is_well_formed")
fn is_well_formed(s: String) -> Bool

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

/// the substrings some groups took
@external(erlang, "arc_rt_regexp_ffi", "captures")
pub fn captures(subject: JsVal, groups: List(#(Int, Int))) -> List(JsVal)

/// what the matcher reads for a string that isn't all ascii
type Subject {
  Subject(text: String, well_formed: Bool, places: Places)
}

/// where the matcher finds in `text` what is in a string's own text
type Places {
  InPlace
  /// `map` tells for a longer string, which this one is without its first `cut`
  /// bytes. Those are the first `cut_there` of what the matcher reads for that
  Moved(reading: Reading, map: BitArray, cut: Int, cut_there: Int)
}

// the matcher has to look through a string before it runs on it, unless it is
// known to be fine. Below this that is as quick as finding out if it has been done
const long_subject = 96

/// goes through a long string once, and remembers it, so a loop over the matches
/// in one doesn't do so at every match. Nor does one that cuts off what it matched
fn subject(
  st: Agent,
  program: types.RegExpProgram,
  value: JsVal,
) -> #(Subject, Agent) {
  let text = js_string.wtf8(value)
  case reading(program, value) {
    AsItIs ->
      case string.byte_size(text) < long_subject {
        True -> #(Subject(text:, well_formed: False, places: InPlace), st)
        False -> long_subject_of(st, value, text)
      }
    reading -> subject_with_stand_ins(st, reading, value, text)
  }
}

fn long_subject_of(st: Agent, value: JsVal, text: String) -> #(Subject, Agent) {
  let SeenSubject(reading:, text: seen, ..) = st.store.meta.seen_subject
  let known = reading == AsItIs && text == seen
  let cut = string.byte_size(seen) - string.byte_size(text)
  let well_formed =
    known
    || { reading == AsItIs && utf8.is_at(seen, text, cut) }
    || is_well_formed(text)
  let st = case well_formed && !known {
    True ->
      remember_subject(
        st,
        SeenSubject(value:, reading: AsItIs, text:, places: <<>>),
      )
    False -> st
  }
  #(Subject(text:, well_formed:, places: InPlace), st)
}

fn subject_with_stand_ins(
  st: Agent,
  reading: Reading,
  value: JsVal,
  text: String,
) -> #(Subject, Agent) {
  let seen = st.store.meta.seen_subject
  let seen_text = js_string.wtf8(seen.value)
  let cut = string.byte_size(seen_text) - string.byte_size(text)
  case seen.reading == reading && utf8.is_at(seen_text, text, cut) {
    True -> {
      let cut_there = there(seen.places, cut)
      let text = bytes.drop_start(seen.text, cut_there)
      let places = Moved(reading:, map: seen.places, cut:, cut_there:)
      #(Subject(text:, well_formed: True, places:), st)
    }
    False -> {
      let #(text_there, map) = stand_ins(text, reading)
      let st = case string.byte_size(text) < long_subject {
        True -> st
        False ->
          remember_subject(
            st,
            SeenSubject(value:, reading:, text: text_there, places: map),
          )
      }
      let places = Moved(reading:, map:, cut: 0, cut_there: 0)
      #(Subject(text: text_there, well_formed: True, places:), st)
    }
  }
}

fn remember_subject(st: Agent, seen_subject: types.SeenSubject) -> Agent {
  rt_store.with_meta(st, types.StoreMeta(..st.store.meta, seen_subject:))
}

@external(erlang, "arc_rt_regexp_ffi", "reading")
fn reading(program: types.RegExpProgram, s: JsVal) -> Reading

@external(erlang, "arc_rt_wtf8_ffi", "stand_ins")
fn stand_ins(text: String, reading: Reading) -> #(String, BitArray)

@external(erlang, "arc_rt_wtf8_ffi", "there")
fn there(map: BitArray, at: Int) -> Int

/// the byte offset of an index, or one past the end
@external(erlang, "arc_rt_regexp_ffi", "offset")
fn offset(s: JsVal, index: Int) -> Int

/// the first match at or after a byte offset, or right there if the regexp is
/// sticky
@external(erlang, "arc_rt_regexp_ffi", "find")
pub fn find(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  from: Int,
) -> #(Match, Agent)

// called by name from arc_rt_regexp_ffi
/// `find`, for what takes more than a look at the text
pub fn find_long(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  from: Int,
) -> #(Match, Agent) {
  case compiled, js_string.is_ascii(s) {
    NotCompiled, _ -> #(NoMatch, st)
    CompiledRegExp(program:, group_count:, sticky:, ..), True -> {
      let text = js_string.wtf8(s)
      #(run_on_text(program, group_count, text, from, sticky, True), st)
    }
    CompiledRegExp(program:, group_count:, sticky:, ..), False -> {
      let program = program_from(program, s, from)
      let #(Subject(text:, well_formed:, places:), st) = subject(st, program, s)
      let found = case places {
        InPlace ->
          run_on_text(program, group_count, text, from, sticky, well_formed)
        Moved(reading:, map:, cut:, cut_there:) -> {
          let from = there(map, cut + from) - cut_there
          program_for(program, reading)
          |> run_on_text(group_count, text, from, sticky, True)
          |> in_original(map, cut, cut_there)
        }
      }
      #(found, st)
    }
  }
}

/// Matches, the last first
pub type Hits {
  Done(hits: List(Match))
  /// A text can have millions, so they come some at a time. `next` finds those after
  /// these
  Part(hits: List(Match), next: fn() -> Hits)
}

/// how many matches there are at a time
pub const batch = 4000

/// Every match from a byte offset on, or those that follow on from each other right
/// there if sticky. They come `batch` at a time
pub fn find_all(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  from from: Int,
  sticky sticky: Bool,
  batch batch: Int,
) -> #(Hits, Agent) {
  case compiled, js_string.is_ascii(s) {
    NotCompiled, _ -> #(Done([]), st)
    CompiledRegExp(program:, group_count:, ..), True -> {
      let text = js_string.wtf8(s)
      let found =
        run_all_on_text(program, group_count, text, from, sticky, True, batch)
      #(found, st)
    }
    CompiledRegExp(program:, group_count:, ..), False -> {
      let program = program_from(program, s, from)
      let #(Subject(text:, well_formed:, places:), st) = subject(st, program, s)
      let found = case places {
        InPlace ->
          run_all_on_text(
            program,
            group_count,
            text,
            from,
            sticky,
            well_formed,
            batch,
          )
        Moved(reading:, map:, cut:, cut_there:) -> {
          let from = there(map, cut + from) - cut_there
          program_for(program, reading)
          |> run_all_on_text(group_count, text, from, sticky, True, batch)
          |> hits_in_original(map, cut, cut_there)
        }
      }
      #(found, st)
    }
  }
}

fn hits_in_original(
  found: Hits,
  map: BitArray,
  cut: Int,
  cut_there: Int,
) -> Hits {
  let hits = all_in_original(found.hits, map, cut, cut_there)
  case found {
    Done(..) -> Done(hits)
    Part(next:, ..) ->
      Part(hits, fn() { hits_in_original(next(), map, cut, cut_there) })
  }
}

fn program_for(
  program: types.RegExpProgram,
  reading: Reading,
) -> types.RegExpProgram {
  case reading {
    Halves -> for_halves(program)
    AsItIs | Units -> program
  }
}

// called by name from arc_rt_regexp_ffi
/// every match from a byte offset on, the last first
pub fn find_rest(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  from: Int,
) -> #(Hits, Agent) {
  find_all(st, compiled, s, from:, sticky: is_sticky(compiled), batch:)
}

@external(erlang, "arc_rt_regexp_ffi", "program_from")
fn program_from(
  program: types.RegExpProgram,
  s: JsVal,
  from: Int,
) -> types.RegExpProgram

@external(erlang, "arc_rt_regexp_ffi", "for_halves")
fn for_halves(program: types.RegExpProgram) -> types.RegExpProgram

@external(erlang, "arc_rt_regexp_ffi", "in_original")
fn in_original(found: Match, map: BitArray, cut: Int, cut_there: Int) -> Match

@external(erlang, "arc_rt_regexp_ffi", "all_in_original")
fn all_in_original(
  found: List(Match),
  map: BitArray,
  cut: Int,
  cut_there: Int,
) -> List(Match)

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

// §22.2.7.2 regexpbuiltinexec
fn builtin_exec(st: Agent, h: Handle, s: JsVal) -> #(JsVal, Agent) {
  let #(plain, st) = plain(st, h, Itself)
  case plain {
    Plain(compiled:, last_index:) -> run(Exec, st, h, compiled, last_index, s)
    NotPlain -> {
      let #(last_index, st) =
        rt_val.get_named(st, mk_object(h), names.last_index, None)
      let #(last_index, st) = rt_val.to_length(st, last_index)
      // reading it can have run anything, even what gave the regexp another
      // pattern
      let #(compiled, st) = matcher(st, h)
      let moves = is_global(compiled) || is_sticky(compiled)
      let from = case moves {
        True -> offset(s, last_index)
        False -> 0
      }
      let #(found, st) = find(st, compiled, s, from)
      let st = case found {
        _ if !moves -> st
        NoMatch -> set_last_index(st, h, mk_int(0))
        Match(whole: #(start, size), ..) ->
          set_last_index(st, h, mk_int(js_string.index_at(s, start + size)))
      }
      case found {
        NoMatch -> #(mk_null(), st)
        Match(..) -> exec_answer(st, compiled, s, found)
      }
    }
  }
}

pub fn is_global(compiled: CompiledRegExp) -> Bool {
  case compiled {
    CompiledRegExp(global:, ..) -> global
    NotCompiled -> False
  }
}

pub fn is_sticky(compiled: CompiledRegExp) -> Bool {
  case compiled {
    CompiledRegExp(sticky:, ..) -> sticky
    NotCompiled -> False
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
      let cell = new_regexp(st, source, flags, compiled)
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
@external(erlang, "arc_rt_regexp_ffi", "exec_answer")
fn exec_answer(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  found: Match,
) -> #(JsVal, Agent)

// called by name from arc_rt_regexp_ffi
/// `exec_answer` when the array tells of names or indices
pub fn exec_with_names(
  st: Agent,
  compiled: CompiledRegExp,
  s: JsVal,
  whole: #(Int, Int),
  groups: List(#(Int, Int)),
) -> #(JsVal, Agent) {
  let #(start, size) = whole
  let index = js_string.index_at(s, start)
  let captured = captures(s, groups)
  let values = [js_string.byte_slice(s, start, size), ..captured]
  let #(groups_value, st) = groups_object(st, compiled, captured)
  let #(h, st) = case compiled {
    CompiledRegExp(has_indices: True, names:, ..) -> {
      let #(indices, st) = make_indices(st, s, whole, groups, names)
      alloc_array_with_props(st, values, [
        #(names.index, mk_int(index)),
        #(names.input, s),
        #(names.groups, groups_value),
        #(named("indices"), indices),
      ])
    }
    _ -> rt_store.cell_new(st, exec_result(st, values, index, s, groups_value))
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
  shape: Option(types.HeldShape),
  values: List(JsVal),
) -> #(JsVal, Agent) {
  case shape {
    Some(shape) -> {
      let slots = rt_obj.shape_slots_from(by_name(names, values))
      let #(h, st) =
        rt_store.cell_new(st, types.SShapedObject(shape:, proto: None, slots:))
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
  let #(plain, st) = plain(st, h, ItselfAndPrototype)
  case plain {
    Plain(compiled:, last_index:) -> run(Test, st, h, compiled, last_index, s)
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

/// a regexp with its matcher, and its lastIndex if that is an index that can be
/// written. Nobody can tell what is read of it or called on it
pub type Plain {
  Plain(compiled: CompiledRegExp, last_index: Int)
  NotPlain
}

/// what is read of a regexp: its lastIndex, or also exec and the flags, which its
/// prototype has, or also what that has under symbols
pub type Read {
  Itself
  ItselfAndPrototype
  ItselfAndSymbols
}

@external(erlang, "arc_rt_regexp_ffi", "plain")
pub fn plain(st: Agent, h: Handle, read: Read) -> #(Plain, Agent)

// called by name from arc_rt_regexp_ffi
/// with what `plain` needs to know about a regexp, unless somebody has changed the
/// prototype
pub fn looked_into(st: Agent, h: Handle) -> Agent {
  case untouched_proto(st) {
    #(None, st) -> st
    #(Some(_), st) -> matcher(st, h).1
  }
}

pub type Want {
  Test
  Exec
  Search
}

/// what a method of a plain regexp gives for a string
@external(erlang, "arc_rt_regexp_ffi", "run")
pub fn run(
  want: Want,
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  last_index: Int,
  s: JsVal,
) -> #(JsVal, Agent)

/// `run`, up to the match that exec would describe
@external(erlang, "arc_rt_regexp_ffi", "find_plain")
pub fn find_plain(
  st: Agent,
  h: Handle,
  compiled: CompiledRegExp,
  last_index: Int,
  s: JsVal,
) -> #(Match, Agent)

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
      let #(s, st) = rt_val.get_symbol(st, c, names.symbol_species)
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
