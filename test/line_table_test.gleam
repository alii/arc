import arc/bytecode/line_table
import gleam/int
import gleam/list

fn kept(lines: List(Int)) -> List(Int) {
  let table = line_table.from_list(lines)
  list.index_map(lines, fn(_, i) { line_table.at(i + 1, table) })
}

pub fn a_table_gives_each_pc_its_line_test() {
  [
    [],
    [0, 0],
    [7, 7, 8, 9, 22, 7, 7, 8, 30],
    // further apart than four bits tell, in both directions
    [1, 17, 1, 2, 3, 4, 5, 6, 400, 1, 1, 1, 1, 1, 1, 1, 9_999_999],
    // no longer fits beside the offsets
    [134_217_727, 134_217_728, 134_217_729],
    [134_217_727, 134_217_730, 3, 3, 3, 3, 3, 3, 3, 134_217_728],
  ]
  |> list.each(fn(lines) {
    assert kept(lines) == lines
  })
}

pub fn a_table_of_lines_that_move_about_test() {
  list.repeat(0, 300)
  |> list.index_map(fn(_, size) { lines_that_move_about(size) })
  |> list.each(fn(lines) {
    assert kept(lines) == lines
  })
}

fn lines_that_move_about(count: Int) -> List(Int) {
  list.repeat(1000, count)
  |> list.index_map(fn(line, i) {
    line + i * 37 % 41 + int.bitwise_and(i, 1) * count
  })
}
