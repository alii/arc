// each program of fixtures/quick_ways prints what Node prints for it, interpreted and
// compiled ahead of time
import aot_harness
import simplifile

fn same_as_node(name: String) -> Nil {
  let path = "test/fixtures/quick_ways/" <> name
  let assert Ok(source) = simplifile.read(path <> ".js")
  let assert Ok(wanted) = simplifile.read_bits(path <> ".txt")
  assert aot_harness.run_interpreted(source).stdout == wanted
  assert aot_harness.run_compiled(source).stdout == wanted
}

pub fn accessors_test() {
  same_as_node("accessors")
}

pub fn callbacks_test() {
  same_as_node("callbacks")
}

pub fn calling_test() {
  same_as_node("calling")
}

pub fn classes_test() {
  same_as_node("classes")
}

pub fn closing_test() {
  same_as_node("closing")
}

pub fn comparing_test() {
  same_as_node("comparing")
}

pub fn constructing_test() {
  same_as_node("constructing")
}

pub fn copying_test() {
  same_as_node("copying")
}

pub fn endless_test() {
  same_as_node("endless")
}

// on its own, as each of these takes much memory
pub fn endless_callbacks_test() {
  same_as_node("endless_callbacks")
}

pub fn generators_test() {
  same_as_node("generators")
}

pub fn iterating_test() {
  same_as_node("iterating")
}

pub fn json_test() {
  same_as_node("json")
}

pub fn listing_test() {
  same_as_node("listing")
}

pub fn matching_test() {
  same_as_node("matching")
}

pub fn privates_test() {
  same_as_node("privates")
}

pub fn removing_test() {
  same_as_node("removing")
}

pub fn sorting_test() {
  same_as_node("sorting")
}

pub fn texts_test() {
  same_as_node("texts")
}

pub fn unready_test() {
  same_as_node("unready")
}

pub fn values_test() {
  same_as_node("values")
}

pub fn writing_test() {
  same_as_node("writing")
}
