//// The methods of an array that call a function for each element, or that make a new
//// array, when nothing that they look up first has been changed, and when it has. The
//// expected answers are Node's.

import arc/engine.{Returned}

const callbacks =
  "
var out = [];
function t(f) { try { return String(f()) } catch (e) { return 'threw ' + e.name } }
var arrays = [() => [1, 2, 3], () => [], () => [1, , 3], () => Array.from({ length: 40 }, (_, i) => i), () => Object.freeze([3, 2, 1])];
var callbacks = [
  function (x) { return x > 1 },
  function (x, i, a) { if (a.length < 50) a.push(1); return x },
  function (x, i, a) { a.pop(); return x },
  function (x, i, a) { a[i + 1] = 7; return 1 },
  function (x, i, a) { delete a[i + 1]; return 1 },
  function (x) { if (x === 3) throw new RangeError('r'); return x },
  function () { return arguments.length },
  function () { 'use strict'; return typeof this },
  function (...all) { return all.length > 2 && all[1] },
  async function (x) { return x },
];
for (var m of ['map', 'filter', 'forEach', 'reduce', 'some', 'every', 'find', 'findIndex']) {
  for (var make of arrays) {
    var line = [];
    for (var f of callbacks) {
      var a = make();
      line.push(t(() => a[m](f, 3)).slice(0, 24), a.length);
    }
    out.push(m + ' ' + line.join(' '));
  }
}
function depth(n) { return n ? [n].map(() => depth(n - 1))[0] : 'end' }
out.push(t(() => depth(300)));
var big = [];
for (var i = 0; i < 2000; i++) big.push(i);
out.push(big.map((x) => ({ x: [x] })).filter((o) => o.x[0] % 7 === 0).map((o) => o.x[0]).reduce((a, b) => a + b));
out.join('\\n')
"

pub fn callbacks_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), callbacks)
  assert engine.inspect(eng, value)
    == "'"
    <> "map false,true,true 3 1,2,3 6 1,2, 1 1,1,1 4 1,,1 3 threw RangeError 3 3,3,3 3 number,number,number 3 0,1,2 3 [object Promise],[object 3\\n"
    <> "map  0  0  0  0  0  0  0  0  0  0\\n"
    <> "map false,,true 3 1,,3 5 1,, 2 1,1,1 4 1,,1 3 threw RangeError 3 3,,3 3 number,,number 3 0,,2 3 [object Promise],,[objec 3\\n"
    <> "map false,false,true,true,tr 40 0,1,2,3,4,5,6,7,8,9,10,1 50 0,1,2,3,4,5,6,7,8,9,10,1 20 1,1,1,1,1,1,1,1,1,1,1,1, 41 1,,1,,1,,1,,1,,1,,1,,1,, 40 threw RangeError 40 3,3,3,3,3,3,3,3,3,3,3,3, 40 number,number,number,num 40 0,1,2,3,4,5,6,7,8,9,10,1 40 [object Promise],[object 40\\n"
    <> "map true,true,false 3 threw TypeError 3 threw TypeError 3 1,1,1 3 1,1,1 3 threw RangeError 3 3,3,3 3 number,number,number 3 0,1,2 3 [object Promise],[object 3\\n"
    <> "filter 2,3 3 1,2,3 6 1,2 1 1,7,7 4 1,3 3 threw RangeError 3 1,2,3 3 1,2,3 3 2,3 3 1,2,3 3\\n"
    <> "filter  0  0  0  0  0  0  0  0  0  0\\n"
    <> "filter 3 3 1,3 5 1 2 1,7,7 4 1,3 3 threw RangeError 3 1,3 3 1,3 3 3 3 1,3 3\\n"
    <> "filter 2,3,4,5,6,7,8,9,10,11,12 40 1,2,3,4,5,6,7,8,9,10,11, 50 1,2,3,4,5,6,7,8,9,10,11, 20 0,7,7,7,7,7,7,7,7,7,7,7, 41 0,2,4,6,8,10,12,14,16,18 40 threw RangeError 40 0,1,2,3,4,5,6,7,8,9,10,1 40 0,1,2,3,4,5,6,7,8,9,10,1 40 1,2,3,4,5,6,7,8,9,10,11, 40 0,1,2,3,4,5,6,7,8,9,10,1 40\\n"
    <> "filter 3,2 3 threw TypeError 3 threw TypeError 3 3,2,1 3 3,2,1 3 threw RangeError 3 3,2,1 3 3,2,1 3 2,1 3 3,2,1 3\\n"
    <> "forEach undefined 3 undefined 6 undefined 1 undefined 4 undefined 3 threw RangeError 3 undefined 3 undefined 3 undefined 3 undefined 3\\n"
    <> "forEach undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0\\n"
    <> "forEach undefined 3 undefined 5 undefined 2 undefined 4 undefined 3 threw RangeError 3 undefined 3 undefined 3 undefined 3 undefined 3\\n"
    <> "forEach undefined 40 undefined 50 undefined 20 undefined 41 undefined 40 threw RangeError 40 undefined 40 undefined 40 undefined 40 undefined 40\\n"
    <> "forEach undefined 3 threw TypeError 3 threw TypeError 3 undefined 3 undefined 3 threw RangeError 3 undefined 3 undefined 3 undefined 3 undefined 3\\n"
    <> "reduce false 3 3 3 threw TypeError 3 1 3 1 3 threw RangeError 3 4 3 undefined 3 3 3 [object Promise] 3\\n"
    <> "reduce 3 0 3 0 3 0 3 0 3 0 3 0 3 0 3 0 3 0 3 0\\n"
    <> "reduce false 3 3 3 threw TypeError 3 1 3 1 3 threw RangeError 3 4 3 undefined 3 3 3 [object Promise] 3\\n"
    <> "reduce false 40 3 40 threw TypeError 40 1 40 1 40 threw RangeError 40 4 40 undefined 40 39 40 [object Promise] 40\\n"
    <> "reduce false 3 3 3 threw TypeError 3 1 3 1 3 threw RangeError 3 4 3 undefined 3 1 3 [object Promise] 3\\n"
    <> "some true 3 true 4 true 2 true 3 true 3 true 3 true 3 true 3 true 3 true 3\\n"
    <> "some false 0 false 0 false 0 false 0 false 0 false 0 false 0 false 0 false 0 false 0\\n"
    <> "some true 3 true 4 true 2 true 3 true 3 true 3 true 3 true 3 true 3 true 3\\n"
    <> "some true 40 true 42 true 38 true 40 true 40 true 40 true 40 true 40 true 40 true 40\\n"
    <> "some true 3 threw TypeError 3 threw TypeError 3 true 3 true 3 threw RangeError 3 true 3 true 3 true 3 true 3\\n"
    <> "every false 3 true 6 true 1 true 4 true 3 threw RangeError 3 true 3 true 3 false 3 true 3\\n"
    <> "every true 0 true 0 true 0 true 0 true 0 true 0 true 0 true 0 true 0 true 0\\n"
    <> "every false 3 true 5 true 2 true 4 true 3 threw RangeError 3 true 3 true 3 false 3 true 3\\n"
    <> "every false 40 false 41 false 39 true 41 true 40 false 40 true 40 true 40 false 40 true 40\\n"
    <> "every false 3 threw TypeError 3 threw TypeError 3 true 3 true 3 threw RangeError 3 true 3 true 3 false 3 true 3\\n"
    <> "find 2 3 1 4 1 2 1 3 1 3 1 3 1 3 1 3 2 3 1 3\\n"
    <> "find undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0 undefined 0\\n"
    <> "find 3 3 1 4 1 2 1 3 1 3 1 3 1 3 1 3 undefined 3 1 3\\n"
    <> "find 2 40 1 42 1 38 0 40 0 40 1 40 0 40 0 40 1 40 0 40\\n"
    <> "find 3 3 threw TypeError 3 threw TypeError 3 3 3 3 3 threw RangeError 3 3 3 3 3 2 3 3 3\\n"
    <> "findIndex 1 3 0 4 0 2 0 3 0 3 0 3 0 3 0 3 1 3 0 3\\n"
    <> "findIndex -1 0 -1 0 -1 0 -1 0 -1 0 -1 0 -1 0 -1 0 -1 0 -1 0\\n"
    <> "findIndex 2 3 0 4 0 2 0 3 0 3 0 3 0 3 0 3 1 3 0 3\\n"
    <> "findIndex 2 40 1 42 1 38 0 40 0 40 1 40 0 40 0 40 1 40 0 40\\n"
    <> "findIndex 0 3 threw TypeError 3 threw TypeError 3 0 3 0 3 threw RangeError 3 0 3 0 3 1 3 0 3\\n"
    <> "end\\n"
    <> "285285"
    <> "'"
}

const species =
  "
var out = [];
function t(f) { try { return JSON.stringify(f()) } catch (e) { return 'threw ' + e.name } }
function all(tag) {
  for (var n = 0; n < 2; n++) out.push([tag, t(() => [1, 2, 3].map(x => x * 2)), t(() => [1, 2, 3].filter(x => x > 1)), t(() => [1, 2].slice(1)), t(() => [1, 2].concat([3])), t(() => { var a = [1, 2, 3]; var b = a.splice(1, 1); return [a, b, b instanceof Array] })].join(' ').replace(/\"/g, '`'));
}
function Odd(n) { this.n = n }
var species = Object.getOwnPropertyDescriptor(Array, Symbol.species);
all('at first');
Object.defineProperty(Array, Symbol.species, { value: Odd, configurable: true });
all('species');
Object.defineProperty(Array, Symbol.species, species);
all('back');
Array.prototype.constructor = Odd;
all('constructor');
Array.prototype.constructor = Array;
all('back');
delete Array[Symbol.species];
all('without');
Object.defineProperty(Array, Symbol.species, species);
out.push(t(() => [1, 2].map(x => { Array.prototype.constructor = Odd; return x })), t(() => [1].map(x => x)).replace(/\"/g, '`'));
Array.prototype.constructor = Array;
for (var at = -3; at < 4; at++) for (var gone = 0; gone < 3; gone++) {
  var a = [1, 2, 3], b = [1, 2, 3];
  out.push(JSON.stringify([a.splice(at, gone), a, b.splice(at, gone, 8, 9), b]));
}
out.join('\\n')
"

pub fn species_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), species)
  assert engine.inspect(eng, value)
    == "'"
    <> "at first [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "at first [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "species {`0`:2,`1`:4,`2`:6,`n`:3} {`0`:2,`1`:3,`n`:0} {`0`:2,`n`:1,`length`:1} {`0`:1,`1`:2,`2`:3,`n`:0,`length`:3} [[1,3],{`0`:2,`n`:1,`length`:1},false]\\n"
    <> "species {`0`:2,`1`:4,`2`:6,`n`:3} {`0`:2,`1`:3,`n`:0} {`0`:2,`n`:1,`length`:1} {`0`:1,`1`:2,`2`:3,`n`:0,`length`:3} [[1,3],{`0`:2,`n`:1,`length`:1},false]\\n"
    <> "back [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "back [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "constructor [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "constructor [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "back [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "back [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "without [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "without [2,4,6] [2,3] [2] [1,2,3] [[1,3],[2],true]\\n"
    <> "[1,2]\\n"
    <> "[1]\\n"
    <> "[[],[1,2,3],[],[8,9,1,2,3]]\\n"
    <> "[[1],[2,3],[1],[8,9,2,3]]\\n"
    <> "[[1,2],[3],[1,2],[8,9,3]]\\n"
    <> "[[],[1,2,3],[],[1,8,9,2,3]]\\n"
    <> "[[2],[1,3],[2],[1,8,9,3]]\\n"
    <> "[[2,3],[1],[2,3],[1,8,9]]\\n"
    <> "[[],[1,2,3],[],[1,2,8,9,3]]\\n"
    <> "[[3],[1,2],[3],[1,2,8,9]]\\n"
    <> "[[3],[1,2],[3],[1,2,8,9]]\\n"
    <> "[[],[1,2,3],[],[8,9,1,2,3]]\\n"
    <> "[[1],[2,3],[1],[8,9,2,3]]\\n"
    <> "[[1,2],[3],[1,2],[8,9,3]]\\n"
    <> "[[],[1,2,3],[],[1,8,9,2,3]]\\n"
    <> "[[2],[1,3],[2],[1,8,9,3]]\\n"
    <> "[[2,3],[1],[2,3],[1,8,9]]\\n"
    <> "[[],[1,2,3],[],[1,2,8,9,3]]\\n"
    <> "[[3],[1,2],[3],[1,2,8,9]]\\n"
    <> "[[3],[1,2],[3],[1,2,8,9]]\\n"
    <> "[[],[1,2,3],[],[1,2,3,8,9]]\\n"
    <> "[[],[1,2,3],[],[1,2,3,8,9]]\\n"
    <> "[[],[1,2,3],[],[1,2,3,8,9]]"
    <> "'"
}
