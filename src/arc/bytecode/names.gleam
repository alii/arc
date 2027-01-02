//// Ready-made keys for the property names the engine itself uses, so reading
//// `length` doesn't work out its number again every time. The numbers are
//// what `key.named` gives; names_test checks every one.

import arc/bytecode/key.{type PropertyKey, Named, Symbol}
import arc/bytecode/symbol.{
  SymAsyncDispose, SymAsyncIterator, SymDispose, SymHasInstance,
  SymIsConcatSpreadable, SymIterator, SymMatch, SymMatchAll, SymReplace,
  SymSearch, SymSpecies, SymSplit, SymToPrimitive, SymToStringTag,
  SymUnscopables, WellKnownSymbol,
}

pub const add = Named(92_639_634, "add")

pub const apply = Named(6_072_039_485_926, "apply")

pub const calendar = Named(2_876_788_806_590_922, "calendar")

pub const callee = Named(1_562_980_234_925_462, "callee")

pub const cause = Named(6_105_393_909_142, "cause")

pub const configurable = Named(235_373_970_354_751_756, "configurable")

pub const construct = Named(112_303_790_491_526_098, "construct")

pub const constructor = Named(194_569_011_983_933_316, "constructor")

pub const define_property = Named(83_510_746_034_852_200, "defineProperty")

pub const delete_property = Named(52_596_263_003_064_676, "deleteProperty")

pub const done = Named(23_919_966_614, "done")

pub const empty = Named(6, "")

pub const enumerable = Named(175_309_964_748_154_260, "enumerable")

pub const era = Named(93_702_534, "era")

pub const exec = Named(23_989_425_550, "exec")

pub const flags = Named(6_157_666_459_086, "flags")

pub const get = Named(94_213_586, "get")

pub const get_own_property_descriptor =
  Named(471_225_987_528_501_664, "getOwnPropertyDescriptor")

pub const get_prototype_of = Named(203_285_045_288_459_324, "getPrototypeOf")

pub const groups = Named(1_580_864_682_443_214, "groups")

pub const has = Named(94_471_630, "has")

pub const index = Named(6_209_341_068_770, "index")

pub const infinity = Named(2_422_939_880_944_870, "Infinity")

pub const input = Named(6_209_344_230_866, "input")

pub const is_extensible = Named(425_328_180_562_247_308, "isExtensible")

pub const iterator = Named(2_987_535_397_367_754, "iterator")

pub const join = Named(24_322_614_714, "join")

pub const keys = Named(24_387_118_542, "keys")

pub const last_index = Named(122_191_974_842_836_450, "lastIndex")

pub const length = Named(1_602_631_505_924_514, "length")

pub const max_byte_length = Named(149_900_561_086_551_804, "maxByteLength")

pub const message = Named(411_399_652_123_188_630, "message")

pub const mode = Named(24_523_936_150, "mode")

pub const month_code = Named(123_562_793_000_232_086, "monthCode")

pub const name = Named(24_587_384_214, "name")

pub const nan = Named(87_655_738, "NaN")

pub const neg_infinity = Named(556_265_332_329_168_100, "-Infinity")

pub const next = Named(24_588_444_114, "next")

pub const offset = Named(1_615_842_291_586_514, "offset")

pub const own_keys = Named(413_730_528_191_440_334, "ownKeys")

pub const padding = Named(414_759_500_955_105_694, "padding")

pub const plain_time = Named(126_884_095_925_579_158, "plainTime")

pub const prevent_extensions = Named(21_778_483_328_397_052, "preventExtensions")

pub const proto = Named(107_519_261_014_744_958, "__proto__")

pub const prototype = Named(126_993_544_678_109_334, "prototype")

pub const raw = Named(97_093_086, "raw")

pub const raw_json = Named(417_011_625_435_675_962, "rawJSON")

pub const relative_to = Named(232_496_172_428_696_940, "relativeTo")

pub const resolve = Named(417_029_151_391_865_238, "resolve")

pub const return = Named(1_629_020_191_312_314, "return")

pub const set = Named(97_359_314, "set")

pub const set_prototype_of = Named(172_274_340_107_510_156, "setPrototypeOf")

pub const size = Named(24_925_038_998, "size")

pub const source = Named(1_633_590_102_822_294, "source")

pub const stack = Named(6_381_541_625_262, "stack")

pub const stack_trace_limit = Named(221_300_613_036_969_160, "stackTraceLimit")

pub const then = Named(24_991_864_250, "then")

pub const throw = Named(6_397_920_656_862, "throw")

pub const time_zone = Named(3_178_059_266_780_822, "timeZone")

pub const to_iso_string = Named(224_288_002_643_020_276, "toISOString")

pub const to_json = Named(1_637_985_255_505_210, "toJSON")

pub const to_locale_string = Named(493_285_335_970_630_320, "toLocaleString")

pub const to_string = Named(3_179_597_896_773_278, "toString")

pub const value = Named(6_431_809_066_390, "value")

pub const value_of = Named(421_515_038_974_885_274, "valueOf")

pub const with = Named(25_193_468_322, "with")

pub const writable = Named(3_233_293_559_966_870, "writable")

pub const all: List(PropertyKey) = [
  add,
  apply,
  calendar,
  callee,
  cause,
  configurable,
  construct,
  constructor,
  define_property,
  delete_property,
  done,
  empty,
  enumerable,
  era,
  exec,
  flags,
  get,
  get_own_property_descriptor,
  get_prototype_of,
  groups,
  has,
  index,
  infinity,
  input,
  is_extensible,
  iterator,
  join,
  keys,
  last_index,
  length,
  max_byte_length,
  message,
  mode,
  month_code,
  name,
  nan,
  neg_infinity,
  next,
  offset,
  own_keys,
  padding,
  plain_time,
  prevent_extensions,
  proto,
  prototype,
  raw,
  raw_json,
  relative_to,
  resolve,
  return,
  set,
  set_prototype_of,
  size,
  source,
  stack,
  stack_trace_limit,
  then,
  throw,
  time_zone,
  to_iso_string,
  to_json,
  to_locale_string,
  to_string,
  value,
  value_of,
  with,
  writable,
]

pub const symbol_to_string_tag =
  Symbol(-8_589_934_594, WellKnownSymbol(SymToStringTag))

pub const symbol_iterator = Symbol(-8_589_934_598, WellKnownSymbol(SymIterator))

pub const symbol_has_instance =
  Symbol(-8_589_934_602, WellKnownSymbol(SymHasInstance))

pub const symbol_is_concat_spreadable =
  Symbol(-8_589_934_606, WellKnownSymbol(SymIsConcatSpreadable))

pub const symbol_to_primitive =
  Symbol(-8_589_934_610, WellKnownSymbol(SymToPrimitive))

pub const symbol_species = Symbol(-8_589_934_614, WellKnownSymbol(SymSpecies))

pub const symbol_async_iterator =
  Symbol(-8_589_934_618, WellKnownSymbol(SymAsyncIterator))

pub const symbol_match = Symbol(-8_589_934_622, WellKnownSymbol(SymMatch))

pub const symbol_match_all = Symbol(-8_589_934_626, WellKnownSymbol(SymMatchAll))

pub const symbol_replace = Symbol(-8_589_934_630, WellKnownSymbol(SymReplace))

pub const symbol_search = Symbol(-8_589_934_634, WellKnownSymbol(SymSearch))

pub const symbol_split = Symbol(-8_589_934_638, WellKnownSymbol(SymSplit))

pub const symbol_unscopables =
  Symbol(-8_589_934_642, WellKnownSymbol(SymUnscopables))

pub const symbol_dispose = Symbol(-8_589_934_646, WellKnownSymbol(SymDispose))

pub const symbol_async_dispose =
  Symbol(-8_589_934_650, WellKnownSymbol(SymAsyncDispose))

pub const symbols: List(PropertyKey) = [
  symbol_to_string_tag,
  symbol_iterator,
  symbol_has_instance,
  symbol_is_concat_spreadable,
  symbol_to_primitive,
  symbol_species,
  symbol_async_iterator,
  symbol_match,
  symbol_match_all,
  symbol_replace,
  symbol_search,
  symbol_split,
  symbol_unscopables,
  symbol_dispose,
  symbol_async_dispose,
]
