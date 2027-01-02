import arc/bytecode/key.{Index, Named, Private, Symbol}
import arc/bytecode/names
import arc/bytecode/symbol.{RegisteredSymbol, UserSymbol}
import gleam/list
import gleam/option.{None}

pub fn every_ready_made_key_has_the_number_its_name_gives_test() {
  list.each(names.all, fn(k) {
    assert key.named(key.to_text(k)) == k
  })
}

pub fn the_number_depends_on_the_text_alone_test() {
  assert key.named("alpha") == key.named("al" <> "pha")
  let assert Named(id: a, ..) = key.named("alpha")
  let assert Named(id: b, ..) = key.named("alphb")
  let assert Named(id: c, ..) = key.named("")
  let assert Named(id: d, ..) = key.named("\u{0}")
  assert a != b && c != d
}

pub fn every_ready_made_symbol_is_the_key_its_symbol_gives_test() {
  list.each(names.symbols, fn(k) {
    let assert Symbol(symbol: s, ..) = k
    assert key.symbol(s) == k
  })
  let ids = list.map(names.symbols, key.id)
  assert list.unique(ids) == ids
}

// keeping the kinds apart lets one map hold them all
pub fn keys_of_different_kinds_never_share_a_number_test() {
  let plain = [key.named("x"), key.named("aVeryLongPropertyName")]
  assert list.all(plain, fn(k) { key.id(k) >= 0 && key.id(k) % 2 == 0 })
  let private = [
    key.private("x"),
    key.private("aVeryLongPropertyName"),
    key.private_name("#x", 0),
    key.private_name("#x", 1),
  ]
  assert list.all(private, fn(k) { key.id(k) >= 0 && key.id(k) % 2 == 1 })
  let lowest_index = key.id(Index(key.max_array_index))
  let symbols = [
    key.symbol(RegisteredSymbol("")),
    key.symbol(RegisteredSymbol("x")),
    key.symbol(RegisteredSymbol("aVeryLongPropertyName")),
    key.symbol(UserSymbol(0, None)),
    key.symbol(UserSymbol(1, None)),
    ..names.symbols
  ]
  assert list.all(symbols, fn(k) { key.id(k) < lowest_index })
  let ids = list.map(symbols, key.id)
  assert list.unique(ids) == ids
}

// 59 bits keeps an id a small integer on a 64-bit vm, so it's quick to look up
pub fn numbers_fit_in_59_bits_test() {
  list.each(
    ["", "a", "length", "aVeryLongPropertyNameIndeed_0123456789"],
    fn(s) {
      let assert Private(id:, ..) = key.private(s)
      assert id >= 0 && id < 576_460_752_303_423_488
    },
  )
}
