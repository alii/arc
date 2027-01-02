import arc/compiler/name_id
import gleam/list
import gleam/set

const names = [
  "", "a", "$", "_", "é", "a1", "if", "arguments", "argumentS", "argument",
  "argument$", "argument1", "children", "childrem", "children_", "_hildren",
  "Children", "1234567", "12345678", "123456789", "abcdefg", "abcdefgh",
  "abcdefghi", "abcdefghij", "ééééa", "éééé", "@@@@@@@@", "@@@@@@@@@", "@", "@@",
  "\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}\u{7f}", "a longer one",
]

pub fn an_id_stands_for_one_name_test() {
  let ids = list.map(names, name_id.of)
  assert list.map(ids, name_id.text) == names
  assert set.size(set.from_list(ids)) == list.length(names)
  assert list.length(name_id.distinct(list.append(ids, ids)))
    == list.length(names)
}

pub fn only_arguments_is_arguments_test() {
  assert list.filter(names, name_id.text_is_arguments) == ["arguments"]
  assert list.map(names, name_id.of)
    |> list.filter(name_id.is_arguments)
    |> list.map(name_id.text)
    == ["arguments"]
}
