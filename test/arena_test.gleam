import arc/engine
import arc/rt/arena
import arc/rt/store as rt_store
import arc/rt/types.{type Cell, Agent, SBox, handle_at, mk_int}
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{None, Some}

const first = arena.first_id

fn check(a: arena.Arena(Int), model: dict.Dict(Int, Int), upto: Int) -> Nil {
  int.range(from: -1, to: upto, with: Nil, run: fn(nil, id) {
    let want = case dict.get(model, id) {
      Ok(v) -> Some(v)
      Error(Nil) -> None
    }
    assert arena.get_option(first + id, a) == want
    nil
  })
}

pub fn set_get_across_levels_test() {
  let ids = [0, 15, 16, 17, 255, 256, 4095, 4096, 70_000, 3, 4097]
  let #(a, model) =
    list.fold(ids, #(arena.new(), dict.new()), fn(acc, id) {
      let #(a, m) = acc
      #(arena.set(first + id, id * 7, a), dict.insert(m, id, id * 7))
    })
  check(a, model, 70_100)
  list.each(ids, fn(id) {
    assert arena.get(first + id, a) == id * 7
  })
  assert arena.count(a) == list.length(ids)
}

pub fn overwrite_and_free_test() {
  let a =
    int.range(from: 0, to: 300, with: arena.new(), run: fn(a, id) {
      arena.set(first + id, id, a)
    })
  let a = arena.set(first + 5, -5, a)
  let a = arena.set(first + 299, -299, a)
  let a = arena.free(first + 6, a)
  let a = arena.free(first + 298, a)
  let a = arena.free(first + 10_000, a)
  assert arena.get(first + 5, a) == -5
  assert arena.get(first + 299, a) == -299
  assert arena.get_option(first + 6, a) == None
  assert arena.get_option(first + 298, a) == None
  assert arena.get(first + 7, a) == 7
  assert arena.count(a) == 298
}

@external(erlang, "arc_rt_arena_ffi", "add")
fn add(first: Int, cells: List(a), cells_of: arena.Arena(a)) -> arena.Arena(a)

fn ids(from: Int, count: Int) -> List(Int) {
  int.range(from:, to: from + count, with: [], run: list.prepend)
  |> list.reverse
}

// around the end of a leaf, of the low leaves, and of a trie of each height
pub fn add_is_a_set_for_each_test() {
  use at <- list.each([
    0,
    1,
    13,
    16,
    30,
    2040,
    2047,
    2048,
    4095,
    16_380,
    524_280,
  ])
  use count <- list.each([0, 1, 3, 4, 5, 15, 16, 17, 20, 33, 600])
  let first = first + at
  let before =
    ids(int.max(first - 40, arena.first_id), int.min(at, 40))
    |> list.fold(arena.new(), fn(a, id) { arena.set(id, -id, a) })
  let new = ids(first, count)
  let one_by_one = list.fold(new, before, fn(a, id) { arena.set(id, id, a) })
  let added = add(first, new, before)
  let all = arena.fold(fn(id, v, seen) { [#(id, v), ..seen] }, [], _)
  assert all(added) == all(one_by_one)
  // and what follows finds the arena in order
  let next = first + count
  let later = fn(a) {
    arena.set(next, 7, a)
    |> arena.set(int.max(first - 20, arena.first_id), 8, _)
  }
  assert all(later(added)) == all(later(one_by_one))
  list.each(new, fn(id) {
    assert arena.get_option(id, added) == Some(id)
  })
}

@external(erlang, "arc_rt_gc_ffi", "mark")
fn mark(
  cells: arena.Arena(Cell),
  roots: List(Int),
  watermark: Int,
  weak: List(Int),
) -> #(arena.Marks, Int, List(Int), Int)

pub fn keep_marked_test() {
  let live =
    [2, 3, 40, 41, 42, 1000, 1001, 5000, 20_001] |> list.map(int.add(first, _))
  let cell = fn(id) { SBox(mk_int(id - first)) }
  let a =
    int.range(from: 0, to: 600_000, with: arena.new(), run: fn(a, id) {
      arena.set(first + id, cell(first + id), a)
    })
  use watermark <- list.each([0, 41, 2047, 2048, 4099])
  let watermark = first + watermark
  let #(marks, count, weak, past) = mark(a, live, watermark, [])
  let young = list.filter(live, fn(id) { id >= watermark })
  assert count == list.length(young)
  assert weak == []
  assert past == first + 20_002
  let b = arena.keep_marked(watermark, first + 600_000, marks, past, a)
  let kept = arena.fold(fn(id, _, acc) { [id, ..acc] }, [], b)
  let old = int.range(from: first, to: watermark, with: [], run: list.prepend)
  assert kept == list.append(list.reverse(young), old)
  assert arena.diff_below(watermark, a, b) == []
  let b =
    arena.set(
      first + 20_002,
      cell(first + 9),
      arena.set(first + 700_000, cell(first + 8), b),
    )
  assert arena.get(first + 20_002, b) == cell(first + 9)
  assert arena.get(first + 700_000, b) == cell(first + 8)
  assert arena.get(first + 5000, b) == cell(first + 5000)
}

// an arena grows a level where the other has none
pub fn diff_of_unlike_depths_test() {
  let of = fn(ids) {
    list.fold(ids, arena.new(), fn(a, id) { arena.set(first + id, id, a) })
  }
  let diff = fn(old, new) {
    arena.diff_below(first + 600_000, old, new)
    |> list.map(int.subtract(_, first))
    |> list.sort(int.compare)
  }
  let low = [3, 2100, 9000]
  let high = [17_000, 40_000, 530_000]
  assert diff(of(low), of(list.append(low, high))) == high
  assert diff(arena.new(), of(list.append(low, high))) == list.append(low, high)
  assert diff(of([5, 17_000]), of([5, 17_000, 530_000, 700_000])) == [530_000]
}

pub fn ascending_fold_order_test() {
  let a =
    [900, 1, 300, 16, 0]
    |> list.fold(arena.new(), fn(a, id) { arena.set(first + id, id, a) })
  let seen = arena.fold(fn(id, _, acc) { [id - first, ..acc] }, [], a)
  assert seen == [900, 300, 16, 1, 0]
  assert int.sum(seen) == 1217
}

// five and six levels deep, where whole branches are still missing
pub fn sparse_deep_arena_test() {
  let ids = [
    0, 17, 4096, 65_535, 65_536, 65_553, 70_000, 1_000_000, 1_048_575, 1_048_576,
    1_048_593, 1_114_112, 3_000_000, 16_777_215, 5, 65_537, 1_048_577,
  ]
  let near = fn(id) {
    [
      id - 4096,
      id - 256,
      id - 16,
      id - 1,
      id,
      id + 1,
      id + 16,
      id + 256,
      id + 4096,
    ]
  }
  list.fold(ids, #(arena.new(), dict.new()), fn(acc, id) {
    let #(a, m) = acc
    let a = arena.set(first + id, id * 3, a)
    let m = dict.insert(m, id, id * 3)
    list.each(list.flat_map(ids, near), fn(probe) {
      assert arena.get_option(first + probe, a)
        == option.from_result(dict.get(m, probe))
    })
    #(a, m)
  })
  Nil
}

// reading is inlined elsewhere, with code of its own for each height
pub fn read_at_every_height_test() {
  let st = engine.agent(engine.new())
  let ids = [
    0, 31, 2047, 2048, 20_000, 600_000, 17_000_000, 550_000_000, 18_000_000_000,
    600_000_000_000, 17_000_000_000_000,
  ]
  let box = fn(id) { SBox(mk_int(id)) }
  list.fold(ids, arena.new(), fn(cells, id) {
    let cells = arena.set(first + id, box(id), cells)
    let st = Agent(..st, cells:)
    list.each(ids, fn(at) {
      assert at > id || rt_store.cell_get(st, handle_at(first + at)) == box(at)
    })
    cells
  })
  Nil
}
