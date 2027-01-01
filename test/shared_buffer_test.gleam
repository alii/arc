import arc/engine

fn result(source: String) -> String {
  let assert Ok(#(engine.Returned(value), eng)) =
    engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn every_write_to_a_shared_buffer_is_kept_test() {
  assert result(
      "
const shared = new Uint16Array(new SharedArrayBuffer(20000));
const plain = new Uint16Array(10000);
for (const a of [shared, plain]) {
  for (let i = 0; i < a.length; i++) a[i] = i * 7919;
  a.set([1, 2, 3], 5000);
  a.copyWithin(100, 4990, 5010);
  a.fill(9, 7000, 7003);
}
let same = 0;
for (let i = 0; i < plain.length; i++) same += shared[i] === plain[i];
same + ' ' + shared.sort().join() === '10000 ' + plain.sort().join()",
    )
    == "true"
}

pub fn a_written_shared_buffer_can_grow_and_be_cut_test() {
  assert result(
      "
const buffer = new SharedArrayBuffer(5000, { maxByteLength: 9000 });
const view = new Uint8Array(buffer);
view[4999] = 5;
buffer.grow(9000);
view[8999] = 6;
const part = new Uint8Array(buffer.slice(4998, 5001));
[view.length, view[4999], view[5000], view[8999], part.join(), buffer.byteLength].join(' ')",
    )
    == "'9000 5 0 6 0,5,0 9000'"
}

pub fn atomics_see_what_was_written_to_a_shared_buffer_before_test() {
  assert result(
      "
const view = new Int32Array(new SharedArrayBuffer(8000));
for (let i = 0; i < view.length; i++) view[i] = i;
const before = Atomics.add(view, 1500, 10);
view[3] = Atomics.load(view, 1500);
[before, view[3], view[1499], view[1999], Atomics.exchange(view, 1999, 0), view[1999]].join()",
    )
    == "'1500,1510,1499,1999,1999,0'"
}
