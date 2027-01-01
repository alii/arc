//// The interpreter keeps the last two objects looked at at hand. These change
//// one by some other way between two looks at it.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

/// `look` reads `p.a`, runs `change(p, q)`, and reads it again, with other
/// objects looked at in between or not. By the last round it has settled.
fn changed_by(change: String) -> String {
  result("
    class Point { constructor(a, b) { this.a = a; this.b = b; } }
    const change = (p, q) => { " <> change <> " };
    function look(p, q) {
      const before = p.a; change(p, q);
      return before + '>' + p.a;
    }
    function lookAtBoth(p, q) {
      const before = p.a + q.a; change(p, q);
      return before + '>' + (p.a + q.a) + '>' + (p.a + p.b);
    }
    let seen;
    for (let i = 0; i < 30; i++)
      seen = look(new Point(1, 2), new Point(10, 20)) + ' '
        + lookAtBoth(new Point(1, 2), new Point(10, 20));
    seen
  ")
}

pub fn a_write_in_a_callee_is_seen_test() {
  assert changed_by("p.a = 5") == "'1>5 11>15>7'"
  assert changed_by("q.a = 5") == "'1>1 11>6>3'"
  assert changed_by("p.b = p.a = 5") == "'1>5 11>15>10'"
  assert changed_by("const r = new Point(7, 8); r.a = 9; p.a = r.a")
    == "'1>9 11>19>11'"
}

pub fn a_write_by_a_builtin_is_seen_test() {
  assert changed_by("Object.assign(p, { a: 5, b: 6 })") == "'1>5 11>15>11'"
  assert changed_by("Object.defineProperty(p, 'a', { value: 5 })")
    == "'1>5 11>15>7'"
  assert changed_by("Reflect.set(p, 'a', 5)") == "'1>5 11>15>7'"
  assert changed_by("[p.a, q.a] = [q.a, p.a]") == "'1>10 11>11>12'"
  assert changed_by("[5].forEach(function (x) { this.a = x }, p)")
    == "'1>5 11>15>7'"
}

pub fn a_change_of_shape_is_seen_test() {
  assert changed_by("delete p.a") == "'1>undefined 11>NaN>NaN'"
  assert changed_by("delete p.a; p.a = 5") == "'1>5 11>15>7'"
  assert changed_by("p.z = 1; p.a++") == "'1>2 11>12>4'"
  assert changed_by(
      "Object.defineProperty(p, 'a', { get() { return this.b++ } })",
    )
    == "'1>2 11>12>7'"
  assert changed_by("Object.setPrototypeOf(p, { a: 5 }); delete p.a")
    == "'1>5 11>15>7'"
}

pub fn a_write_while_an_operand_is_converted_is_seen_test() {
  assert result(
      "
    const o = { a: 1, b: 2 };
    const writer = { valueOf() { o.a += 10; return 0; } };
    function f(o) { return [o.a + writer + o.a, o.a, (o.b = writer * 1, o.b), o.a]; }
    let r;
    for (let i = 0; i < 20; i++) { o.a = 1; r = f(o); }
    r.join()
  ",
    )
    == "'12,11,0,21'"
}

pub fn a_write_in_a_generator_or_after_a_throw_is_seen_test() {
  assert result(
      "
    const o = { a: 1 }, other = { a: 100 };
    function* g(x) { x.a++; yield x.a; x.a++; throw x.a; }
    function f() {
      let r = '';
      try { r += o.a; for (const y of g(o)) r += o.a + other.a; }
      catch (e) { r += '!' + e + o.a + other.a; }
      return r;
    }
    let r;
    for (let i = 0; i < 20; i++) { o.a = 1; r = f(); }
    r
  ",
    )
    == "'1102!33100'"
}

pub fn array_elements_changed_by_a_method_are_seen_test() {
  assert result(
      "
    function f(xs, ys) {
      const r = [xs[0] + ys[0]];
      xs.reverse(); r.push(xs[0] + ys[0]);
      ys.unshift(50); r.push(xs[0] + ys[0]);
      xs.sort(); xs[1] = 7; r.push(xs[0] + xs[1]);
      xs.length = 1; r.push(xs[1]);
      return r.join();
    }
    let r;
    for (let i = 0; i < 20; i++) r = f([1, 2, 3], [10, 20]);
    r
  ",
    )
    == "'11,13,53,8,'"
}

pub fn two_views_of_one_buffer_agree_test() {
  assert result(
      "
    const bytes = new Uint8Array(8), words = new Uint32Array(bytes.buffer);
    function f(i) {
      words[0] = i; const low = bytes[0];
      bytes[1] = 1; const word = words[0];
      new DataView(bytes.buffer).setUint8(0, 9);
      return [low, word, words[0], bytes[0]].join();
    }
    let r;
    for (let i = 0; i < 20; i++) r = f(i);
    r
  ",
    )
    == "'19,275,265,9'"
}

pub fn many_new_objects_do_not_hide_an_old_one_test() {
  assert result(
      "
    const o = { a: 0, next: null };
    function f(n) {
      let last = o;
      for (let i = 0; i < n; i++) {
        last = { a: i, next: last };
        o.a += last.a + last.next.a % 2;
      }
      return o.a + last.a;
    }
    f(3); f(100000)
  ",
    )
    == "5000100002"
}

pub fn an_array_changed_while_a_loop_steps_over_it_is_seen_test() {
  assert result(
      "
    function f(xs, change) {
      const seen = [];
      for (const x of xs) {
        seen.push(x === undefined ? 'u' : x);
        if (seen.length === 2) change(xs);
      }
      return seen.join('');
    }
    const changes = [
      xs => { xs.push(8); },
      xs => { xs.length = 2; },
      xs => { xs[2] = 9; },
      xs => { delete xs[2]; },
      xs => { xs.shift(); },
      xs => { xs.reverse(); },
      xs => { xs[5] = 6; },
      xs => { Object.defineProperty(xs, 2, { get() { return this.length; } }); },
    ];
    let r;
    for (let i = 0; i < 20; i++) {
      r = changes.map(change => f([1, 2, 3, 4], change) + '-' + f([1, , 3], change));
    }
    Array.prototype[1] = 'p';
    r.push(f([1, , 3], () => {}));
    r.join()
  ",
    )
    == "'12348-1u38,12-1u,1294-1u9,12u4-1uu,124-1u,1221-1u1,1234u6-1u3uu6,1244-1u3,1p3'"
}
