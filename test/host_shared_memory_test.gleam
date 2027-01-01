import arc/engine.{type Engine, Returned}
import arc/host.{type SharedMemory}
import arc/rt/types.{mk_int, mk_string}
import gleam/option.{None, Some}

// answers once the process has ended
@external(erlang, "arc_host_test_ffi", "in_another_process")
fn in_another_process(run: fn() -> a) -> a

// an engine where taken() is a SharedArrayBuffer over this memory
fn engine_with(memory: SharedMemory) -> Engine(Nil) {
  use ctx, _args, _this <- engine.define_fn(engine.new(), "taken", 0)
  let #(buffer, ctx) = host.shared_array_buffer(ctx, memory)
  #(Ok(buffer), ctx)
}

fn eval(eng: Engine(Nil), source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

fn run(source: String, memory: SharedMemory) -> String {
  eval(engine_with(memory), source)
}

fn memory_of(source: String) -> SharedMemory {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  let assert #(Some(memory), _eng) =
    engine.with_context(eng, host.shared_memory(_, value))
  memory
}

pub fn engines_see_each_other_s_writes_test() {
  let memory = memory_of("new SharedArrayBuffer(8)")
  let write = "Atomics.add(new Int32Array(taken()), 1, 41); 'written'"
  assert in_another_process(fn() { run(write, memory) }) == "'written'"
  assert run("new Int32Array(taken()).join()", memory) == "'0,41'"
}

pub fn memory_can_grow_in_another_engine_test() {
  let memory = memory_of("new SharedArrayBuffer(4, { maxByteLength: 16 })")
  let grow = "taken().grow(12); 'grown'"
  assert in_another_process(fn() { run(grow, memory) }) == "'grown'"
  assert run("var b = taken(); [b.byteLength, b.maxByteLength].join()", memory)
    == "'12,16'"
}

pub fn a_wait_ends_when_another_engine_notifies_test() {
  let memory = memory_of("new SharedArrayBuffer(4)")
  let source =
    "
    const wait = Atomics.waitAsync(new Int32Array(taken()), 0, 0, 5000);
    wait.value.then((how) => { globalThis.woken = [told, how].join(); });
    const told = tellAnother();
    "
  let eng = {
    use ctx, _args, _this <- engine.define_fn(
      engine_with(memory),
      "tellAnother",
      0,
    )
    let notify = "Atomics.notify(new Int32Array(taken()), 0)"
    let told = in_another_process(fn() { run(notify, memory) })
    #(Ok(mk_string(told)), ctx)
  }
  let assert Ok(#(Returned(_), eng)) = engine.eval(eng, source)
  assert eval(eng, "woken") == "'1,ok'"
}

pub fn other_values_have_no_shared_memory_test() {
  let #(memory, _eng) =
    engine.with_context(engine.new(), host.shared_memory(_, mk_int(5)))
  assert memory == None
}
