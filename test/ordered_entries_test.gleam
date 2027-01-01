import arc/internal/ordered_entries.{type OrderedEntries} as entries
import gleam/int
import gleam/list
import gleam/option.{None, Some}

/// what a table should behave like: its entries with the seq each was added at
type Model {
  Model(entries: List(#(Int, Int, Int)), next_seq: Int)
}

fn insert(model: Model, key: Int, val: Int) -> Model {
  case list.any(model.entries, fn(entry) { entry.1 == key }) {
    True -> {
      let entries = {
        use entry <- list.map(model.entries)
        case entry {
          #(seq, k, _) if k == key -> #(seq, k, val)
          _ -> entry
        }
      }
      Model(..model, entries:)
    }
    False ->
      Model(
        entries: list.append(model.entries, [#(model.next_seq, key, val)]),
        next_seq: model.next_seq + 1,
      )
  }
}

fn delete(model: Model, key: Int) -> Model {
  Model(
    ..model,
    entries: list.filter(model.entries, fn(entry) { entry.1 != key }),
  )
}

fn from(model: Model, cursor: Int) -> List(#(Int, Int)) {
  use #(seq, key, val) <- list.filter_map(model.entries)
  case seq >= cursor {
    True -> Ok(#(key, val))
    False -> Error(Nil)
  }
}

fn walk(table: OrderedEntries(Int, Int), cursor: Int) -> List(#(Int, Int)) {
  case entries.next_from(table, cursor) {
    Some(#(cursor, key, val)) -> [#(key, val), ..walk(table, cursor)]
    None -> []
  }
}

fn check(table: OrderedEntries(Int, Int), model: Model, seed: Int) -> Nil {
  let all = from(model, 0)
  let cursor = seed % { model.next_seq + 2 }
  assert entries.to_list(table, 0) == all
  assert entries.to_list(table, cursor) == from(model, cursor)
  assert walk(table, cursor) == from(model, cursor)
  assert entries.size(table) == list.length(all)
  assert entries.live_values(table) == list.map(all, fn(entry) { entry.1 })
  assert entries.fold(table, 0, fn(sum, key, val) { sum + key * val })
    == list.fold(all, 0, fn(sum, entry) { sum + entry.0 * entry.1 })
  let key = seed % 50
  assert entries.has(table, key) == list.any(all, fn(entry) { entry.0 == key })
  assert entries.get(table, key) == option.from_result(list.key_find(all, key))
}

fn next(seed: Int) -> Int {
  { seed * 1_103_515_245 + 12_345 } % 2_147_483_648
}

type Mix {
  Mix(keys: Int, deletes: Int, oldest: Int, clears: Int)
}

fn steps(
  table: OrderedEntries(Int, Int),
  model: Model,
  mix: Mix,
  seed: Int,
  left: Int,
) -> Nil {
  let seed = next(seed)
  let pick = seed / 65_536 % 1000
  let seed = next(seed)
  let key = seed / 65_536 % mix.keys
  let #(table, model) = case model.entries {
    _ if pick < mix.clears -> #(
      entries.clear(table),
      Model(..model, entries: []),
    )
    [#(_, oldest, _), ..] if pick < mix.oldest -> #(
      entries.delete(table, oldest).1,
      delete(model, oldest),
    )
    _ if pick < mix.deletes -> {
      let #(was_there, left) = entries.delete(table, key)
      assert was_there == entries.has(table, key)
      #(left, delete(model, key))
    }
    _ -> #(entries.insert(table, key, seed), insert(model, key, seed))
  }
  check(table, model, seed / 65_536)
  case left {
    0 -> Nil
    _ -> steps(table, model, mix, seed, left - 1)
  }
}

pub fn tables_behave_as_a_list_of_entries_would_test() {
  let empty = Model(entries: [], next_seq: 0)
  use mix <- list.each([
    // added to only, then a queue, then a cache
    Mix(keys: 400, deletes: 0, oldest: 0, clears: 0),
    Mix(keys: 1000, deletes: 0, oldest: 480, clears: 0),
    Mix(keys: 60, deletes: 300, oldest: 150, clears: 0),
    Mix(keys: 12, deletes: 600, oldest: 100, clears: 20),
    Mix(keys: 300, deletes: 100, oldest: 95, clears: 3),
  ])
  use seed <- list.each([1, 2, 3])
  steps(entries.new(), empty, mix, seed * 7919, 400)
}

pub fn a_table_that_keeps_an_old_entry_behaves_too_test() {
  let old = insert(Model(entries: [], next_seq: 0), 1000, 1)
  let mix = Mix(keys: 6, deletes: 500, oldest: 0, clears: 0)
  use seed <- list.each([1, 2, 3])
  steps(entries.insert(entries.new(), 1000, 1), old, mix, seed * 7919, 600)
}

pub fn a_list_of_entries_makes_the_table_that_adding_them_would_test() {
  use size <- list.each([0, 1, 5, 40, 300])
  use keys <- list.each([10_000, 30])
  let added =
    list.repeat(Nil, size)
    |> list.index_map(fn(_, i) { #(i * 7919 % keys, i) })
  let table = entries.from_list(added)
  let model = {
    use model, #(key, val) <- list.fold(added, Model([], 0))
    insert(model, key, val)
  }
  check(table, model, size)
  let key = int.max(size - 2, 0) * 7919 % keys
  check(entries.delete(table, key).1, delete(model, key), size)
  check(entries.insert(table, 77, 7), insert(model, 77, 7), size)
}
