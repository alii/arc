//// Code that has run a few times reads a property of an object that nobody writes to, such
//// as an enum or a class with constants, without going to the object. These change the
//// object in every way after the code has settled on what it had

import arc/engine.{Returned}
import arc/rt/types.{KStr}
import gleam/list
import rt_helpers

fn text_of(source: String) -> String {
  let assert Ok(#(Returned(value:), _)) = engine.eval(engine.new(), source)
  let assert KStr(text) = rt_helpers.classify(value)
  text
}

const enumeration =
  "
  var S = {}; (function (S) {
    S[S['InAttributeName'] = 0] = 'InAttributeName'; S[S['Text'] = 1] = 'Text'; S[S['End'] = 2] = 'End';
  })(S);
  var K = S;
"

const constants =
  "
  class K { static of() { return K.diffValueMask_ } }
  K.InAttributeName = 0; K.Text = 1; K.End = 2; K.diffValueMask_ = 4;
"

// reads in a loop, in a comparison, through a parameter and by way of another object
const readers =
  "
  var In = { deep: K, 1: 1 };
  function one() { return String(K.InAttributeName) }
  function two(k) { var n = 0; for (var i = 0; i < 20; i++) if (i === K.Text) n += 1; else if (k.End === i) n += 10; return n }
  function three() { return String(In.deep.Text) }
  function all() { return one() + two(K) + three() }
  for (var i = 0; i < 30; i++) all();
  var before = all();
"

fn after(made: String, change: String) -> String {
  text_of(made <> readers <> change <> "; before + ' ' + all()")
}

fn both(change: String, expected: String) -> Nil {
  use made <- list.each([enumeration, constants])
  assert after(made, change) == "0111 " <> expected
}

pub fn written_test() {
  both("K.InAttributeName = 7", "7111")
  both("K.Text = 5", "0115")
  both("K['End'] = 30", "011")
  both("K.InAttributeName++", "1111")
  both("Object.assign(K, { Text: 6 })", "0116")
  both("Reflect.set(K, 'Text', 6)", "0116")
  both("[K.Text] = [6]", "0116")
}

pub fn written_elsewhere_test() {
  both("K.more = 1; K.Text = 6", "0116")
  both("K.more = 1; for (var i = 0; i < 30; i++) all(); K.Text = 6", "0116")
}

pub fn removed_test() {
  both("delete K.InAttributeName", "undefined111")
  both("delete K.Text; Object.setPrototypeOf(K, { Text: 3 })", "0113")
  both(
    "delete K.Text; Object.prototype.Text = 2; var r = all(); delete Object.prototype.Text; r += all(); all = () => r",
    "012010undefined",
  )
}

pub fn redefined_test() {
  both("Object.defineProperty(K, 'Text', { value: 9 })", "0119")
  both(
    "var n = 40; Object.defineProperty(K, 'InAttributeName', { get() { return n++ }, configurable: true }); all()",
    "41111",
  )
}

pub fn locked_test() {
  both("Object.freeze(K); K.Text = 5", "0111")
  both("Object.freeze(K); for (var i = 0; i < 30; i++) all()", "0111")
}

// the same code with another object, and the first again
pub fn another_object_test() {
  both(
    "var T = K; K = { InAttributeName: 8, Text: 1, End: 2, 5: 5 }; var r = all(); K = T; r += all(); all = () => r",
    "81110111",
  )
}

// one that is written to all the time is read anew each time
pub fn counter_test() {
  assert text_of(
      "var C = { 1: 1 }; C.longNameOfACounter = 0; C.other = 3;
       function up() { C.longNameOfACounter = C.longNameOfACounter + 1; return C.longNameOfACounter + C.other }
       var r = 0; for (var i = 0; i < 50; i++) r += up(); r + ' ' + C.longNameOfACounter",
    )
    == "1425 50"
}

// a class whose own code is built, and let go of by collections, in between
pub fn class_in_use_test() {
  assert text_of(
      "class K { constructor(n) { this.n = n & K.diffValueMask_ } } K.diffValueMask_ = 4;
       function make(n) { return new K(n).n + K.diffValueMask_ }
       function fill() { var a = []; for (var i = 0; i < 5000; i++) a.push({ i }); return a.length }
       var r = 0; for (var i = 0; i < 40; i++) { r += make(i); if (i % 9 === 0) fill() }
       K.diffValueMask_ = 1; for (var i = 0; i < 40; i++) { r += make(i); if (i % 9 === 0) fill() } r + ''",
    )
    == "300"
}

// what one object leaves behind isn't taken for what the next one has
pub fn collected_test() {
  assert text_of(
      "var read = [], out = '';
       for (var n = 0; n < 12; n++) {
         let E = { 1: 1 }; E['longNameOfAConstant'] = n; E.zz = 1;
         let f = function () { return E.longNameOfAConstant };
         for (var i = 0; i < 20; i++) f();
         out += f() + ',';
         for (var i = 0; i < 4000; i++) read.push({ i }); read = [];
       } out",
    )
    == "0,1,2,3,4,5,6,7,8,9,10,11,"
}

// written to at each of the runs around the one that builds the code, which waits to
// see that, while collections come in between
pub fn written_while_waiting_test() {
  assert text_of(
      "var program = `
         var E; (function (E) { E[E['A'] = 1] = 'A'; E[E['B'] = 2] = 'B' })(E || (E = {}));
         function fill(n) { var made = []; for (var i = 0; i < n; i++) made.push({ i }) }
         function read() { return E.A + E.B }
         var got = '';
         for (var k = 1; k <= 16; k++) { if (k === at) E.A = 5; fill(k % often ? 2 : 3000); got += read() }
         return got`;
       var wrong = [];
       for (var often of [1, 4, 50]) for (var at = 6; at < 16; at++) {
         var got = new Function('at', 'often', program)(at, often);
         if (got !== '3'.repeat(at - 1) + '7'.repeat(17 - at)) wrong.push(often + ':' + at + ':' + got);
       }
       wrong.join()",
    )
    == ""
}

// collected while the code that took it to keep what it has still waits. The same
// function then reads another one made in the same place
pub fn collected_while_waiting_test() {
  assert text_of(
      "var program = `
         function maker(n) { class E { static A = n; static B = 2 } return () => E.A + E.B }
         function fill(n) { var made = []; for (var i = 0; i < n; i++) made.push({ i }) }
         fill(before);
         var got = '', read = maker(1);
         for (var k = 1; k <= 20; k++) { if (k === at) { read = null; fill(fills); read = maker(3) } got += read() }
         return got`;
       var wrong = [];
       for (var fills of [500, 1500, 2500]) for (var before of [1, 1000, 20000]) for (var at = 7; at < 16; at++) {
         var got = new Function('at', 'before', 'fills', program)(at, before, fills);
         if (got !== '3'.repeat(at - 1) + '5'.repeat(21 - at)) wrong.push([fills, before, at, got].join(':'));
       }
       wrong.join()",
    )
    == ""
}

pub fn fills_test() {
  assert text_of(
      "function f(A, n, v, a, b) { var t = new A(n).fill(v, a, b); return t.length + ':' + t[0] + ':' + t[n - 1] + ':' + t.reduce((x, y) => x + Number(y), 0) }
       [f(Uint32Array, 16384, 7), f(Uint8Array, 5000, 300), f(Float64Array, 2049, .5), f(Int16Array, 1025, -1, 1),
        f(Uint16Array, 3000, 2, 10, -10), f(BigInt64Array, 2048, 3n), f(Uint8Array, 1, 1), f(Uint8ClampedArray, 1024, 999)].join()",
    )
    == "16384:7:7:114688,5000:44:44:220000,2049:0.5:0.5:1024.5,1025:0:-1:-1024,3000:0:0:5960,2048:3:3:6144,1:1:1:1,1024:255:255:261120"
}
