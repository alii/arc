import arc/engine.{type Engine, Returned}
import arc/host
import arc/host_bytes
import arc/rt/types.{mk_bool, mk_string, mk_undefined}
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/string

fn new_engine() -> Engine(Nil) {
  engine.new()
  |> engine.define_fn("fromBytes", 0, fn(ctx, _args, _this) {
    let #(buffer, ctx) = host.array_buffer(ctx, <<1, 2, 250>>)
    #(Ok(buffer), ctx)
  })
  |> engine.define_fn("hex", 1, fn(ctx, args, _this) {
    let text = case host.bytes(ctx, host.first_arg(args)) {
      Some(bytes) -> bit_array.base16_encode(bytes)
      None -> "none"
    }
    #(Ok(mk_string(text)), ctx)
  })
}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(new_engine(), source)
  engine.inspect(eng, value)
}

pub fn array_buffer_holds_the_given_bytes_test() {
  assert eval_string(
      "var b = fromBytes(); [b instanceof ArrayBuffer, b.byteLength, Array.from(new Uint8Array(b))].join()",
    )
    == "'true,3,1,2,250'"
}

pub fn bytes_reads_buffers_and_views_test() {
  assert eval_string(
      "
      var bytes = new Uint8Array([0, 17, 34, 51, 68, 85]);
      [
        hex(bytes.buffer),
        hex(bytes),
        hex(bytes.subarray(1, 3)),
        hex(new Uint16Array(bytes.buffer, 2, 2)),
        hex(new DataView(bytes.buffer, 4)),
        hex(new DataView(bytes.buffer, 1, 2)),
        hex(new Uint8Array(0)),
      ].join()
      ",
    )
    == "'001122334455,001122334455,1122,22334455,4455,1122,'"
}

pub fn bytes_is_none_for_other_values_test() {
  assert eval_string("[hex('text'), hex({}), hex([1, 2]), hex(5)].join()")
    == "'none,none,none,none'"
}

pub fn bytes_is_none_for_an_out_of_bounds_view_test() {
  assert eval_string(
      "
      var buffer = new ArrayBuffer(8, { maxByteLength: 16 });
      var view = new Uint8Array(buffer, 4, 4);
      buffer.resize(6);
      hex(view)
      ",
    )
    == "'none'"
}

// size, whether it is a plain Uint8Array of the prototype given, and its bytes
fn described(ctx: host.Context(Nil), args: List(types.JsVal)) -> String {
  case host_bytes.window(ctx, host.first_arg(args)) {
    None -> "none"
    Some(window) -> {
      let assert Some(bytes) = host_bytes.read_all(window)
      string.join(
        [
          int.to_string(host_bytes.size(window)),
          string.inspect(host_bytes.is_plain(window, host.arg_at(args, 1))),
          string.inspect(
            option.is_some(host_bytes.uint8_window(ctx, host.first_arg(args))),
          ),
          bit_array.base16_encode(bytes),
        ],
        " ",
      )
    }
  }
}

fn window_engine() -> Engine(Nil) {
  new_engine()
  |> engine.define_fn("describe", 2, fn(ctx, args, _this) {
    #(Ok(mk_string(described(ctx, args))), ctx)
  })
  // (typed array, where) writes 7, 8 and 9 there and says whether it did
  |> engine.define_fn("write", 2, fn(ctx, args, _this) {
    let assert Some(window) = host_bytes.window(ctx, host.first_arg(args))
    let assert types.KNum(types.JInt(at)) = types.classify(host.arg_at(args, 1))
    case host_bytes.write(ctx, window, at, <<7, 8, 9>>) {
      Some(ctx) -> #(Ok(mk_bool(True)), ctx)
      None -> #(Ok(mk_bool(False)), ctx)
    }
  })
  |> engine.define_fn("make", 1, fn(ctx, args, _this) {
    let #(array, ctx) =
      host_bytes.uint8_array(ctx, <<1, 2, 3>>, host.first_arg(args))
    #(Ok(array), ctx)
  })
  |> engine.define_fn("part", 3, fn(ctx, args, _this) {
    let assert Some(window) = host_bytes.window(ctx, host.first_arg(args))
    let assert types.KNum(types.JInt(at)) = types.classify(host.arg_at(args, 1))
    let #(array, ctx) =
      host_bytes.uint8_part(ctx, window, at, 2, host.arg_at(args, 2))
    #(Ok(array), ctx)
  })
  |> engine.define_fn("count", 1, fn(ctx, args, _this) {
    case host_bytes.elements(ctx, host.first_arg(args)) {
      Some(items) -> #(Ok(mk_string(int.to_string(list.length(items)))), ctx)
      None -> #(Ok(mk_undefined()), ctx)
    }
  })
}

fn eval_windows(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(window_engine(), source)
  engine.inspect(eng, value)
}

pub fn a_window_sees_what_the_array_covers_now_test() {
  assert eval_windows(
      "
      var proto = Uint8Array.prototype;
      class Own extends Uint8Array {}
      var named = Object.assign(new Uint8Array([1]), { x: 1 });
      var room = new ArrayBuffer(4, { maxByteLength: 8 });
      var tracking = new Uint8Array(room), fixed = new Uint8Array(room, 2, 2);
      var gone = new Uint8Array([1, 2]);
      gone.buffer.transfer();
      var before = [describe(tracking, proto), describe(fixed, proto)];
      room.resize(3);
      [
        ...before, describe(tracking, proto), describe(fixed, proto),
        describe(gone, proto), describe(new Own([5]), proto), describe(named, proto),
        describe(new Uint16Array([258]), proto), describe({}, proto), describe([1], proto),
        describe(room, proto), describe(new DataView(room), proto), describe(1, proto),
      ].join()
      ",
    )
    == "'4 True True 00000000,2 True True 0000,3 True True 000000,none,none,1 False True 05,1 False True 01,2 False False 0201,none,none,none,none,none'"
}

pub fn writing_through_a_window_test() {
  assert eval_windows(
      "
      var bytes = new Uint8Array(6), part = bytes.subarray(1, 5);
      var answers = [write(part, 1), write(part, 2), write(part, -1), write(bytes, 3)];
      var locked = new Uint8Array(new ArrayBuffer(4).transferToImmutable?.() ?? 0);
      answers.concat(write(locked, 0), bytes.join(' '), locked.join(' ')).join()
      ",
    )
    |> string.starts_with("'true,false,false,true,false,0 0 7 7 8 9,")
}

pub fn arrays_over_bytes_test() {
  assert eval_windows(
      "
      class Own extends Uint8Array {}
      var made = make(Own.prototype), rest = part(made, 1, Uint8Array.prototype);
      rest[0] = 200;
      made[2] = 100;
      [
        made instanceof Own, made.join(' '), rest instanceof Own, rest.join(' '),
        rest.byteOffset, rest.buffer === made.buffer, part(made, 2, Own.prototype).length,
        part(made, 9, Own.prototype).length,
      ].join()
      ",
    )
    == "'true,1 200 100,false,200 100,1,true,1,0'"
}

pub fn elements_of_plain_arrays_only_test() {
  assert eval_windows(
      "
      var getter = Object.defineProperty([1, 2], 0, { get() { return 5; } });
      [
        count([1, 'a', {}]), count([]), count([1, , 3]), count(Object.assign([1], { x: 1 })),
        count(getter), count('abc'), count({ length: 1, 0: 1 }), count(new Uint8Array(2)),
      ].map(String).join()
      ",
    )
    == "'3,0,undefined,undefined,undefined,undefined,undefined,undefined'"
}
