import arc/bytecode/line_table.{type Mark, After, Line, Offset}
import arc/parser/places.{type Place}
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/string

fn kept(source: String, runs: List(#(Int, Mark))) -> List(Place) {
  let table =
    line_table.from_runs(runs, places.whole(bit_array.from_string(source)))
  let count = list.fold(runs, 0, fn(sum, run) { sum + run.0 })
  list.repeat(0, count)
  |> list.index_map(fn(_, i) { line_table.at(i + 1, table) })
}

fn wanted(runs: List(#(Int, Place))) -> List(Place) {
  list.flat_map(runs, fn(run) { list.repeat(run.1, run.0) })
}

fn place(line: Int, column: Int) -> Place {
  places.on_line(line) + column
}

pub fn each_op_keeps_its_line_and_column_test() {
  let source = "ab\n  cd /* é\n */ + e\r\nf"
  let runs = [
    #(1, Offset(0)),
    #(3, Offset(1)),
    #(0, Offset(5)),
    #(2, Offset(5)),
    #(1, After(7)),
    #(1, Offset(20)),
    #(20, Offset(23)),
    #(1, Offset(0)),
    #(2, Line(900)),
    #(1, Line(2_000_000)),
  ]
  assert kept(source, runs)
    == wanted([
      #(1, place(1, 1)),
      #(3, place(1, 2)),
      #(2, place(2, 3)),
      #(1, place(3, 5)),
      #(1, place(3, 7)),
      #(20, place(4, 1)),
      #(1, place(1, 1)),
      #(2, places.on_line(900)),
      #(1, places.on_line(2_000_000)),
    ])
}

pub fn a_column_counts_utf_16_units_test() {
  let source = "'é', '漢', '🌐', x"
  let assert Ok(#(before, _)) = string.split_once(source, "x")
  assert places.whole(bit_array.from_string(source))
    |> places.at(string.byte_size(before))
    == place(1, 17)
}

pub fn a_far_column_and_many_blocks_test() {
  let source = string.repeat("x", 30_000) <> "\n" <> string.repeat("y\n", 300)
  list.repeat(0, 300)
  |> list.index_map(fn(_, size) {
    let runs =
      list.repeat(0, size)
      |> list.index_map(fn(_, i) {
        #(1 + i % 5, case i % 3 {
          0 -> #(i * 97, place(1, i * 97 + 1))
          1 -> #(30_001 + i * 2, place(i + 2, 1))
          _ -> #(
            int.bitwise_exclusive_or(i, 21),
            place(1, int.bitwise_exclusive_or(i, 21) + 1),
          )
        })
      })
    assert kept(source, list.map(runs, fn(run) { #(run.0, Offset(run.1.0)) }))
      == wanted(list.map(runs, fn(run) { #(run.0, run.1.1) }))
  })
}
