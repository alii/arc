function fails(f) { try { return f(); } catch (e) { return e.name; } }
function filled(n, step) { var a = new Array(n); for (var i = 0; i < n; i += step) a[i] = i * 2; return a; }
console.log(filled(5, 1).join(), filled(7, 2).join(), filled(100, 9).join(), Object.keys(filled(40, 13)).join());
var a = [1, , 3]; a[1] = 2; a[3] = 4; a[6] = 7; console.log(a.length, JSON.stringify(a), 4 in a);
var frozen = Object.freeze([1, , 3]), sealed = Object.seal([1, , 3]), closed = Object.preventExtensions([1, , 3]);
[frozen, sealed, closed].forEach(function (o) { o[1] = 5; o[0] = 9; o[3] = 1; console.log(JSON.stringify(o), 1 in o); });
console.log([frozen, sealed, closed].map(function (o) { return fails(function () { 'use strict'; o[1] = 5; return 'wrote'; }) + fails(function () { 'use strict'; o[0] = 7; return 'wrote'; }); }).join());
var short = [1]; Object.defineProperty(short, 'length', { writable: false }); short[1] = 2; console.log(short.length, fails(function () { 'use strict'; short[1] = 2; }));
var args = (function () { arguments[1] = 'x'; arguments[4] = 'y'; return arguments; })(1, 2); console.log(args.length, args[1], args[4]);
var o = {}; o[3] = 'c'; o[1] = 'a'; o[-1] = 'm'; o[1.5] = 'h'; o['2'] = 'b'; console.log(JSON.stringify(o));
var bytes = new Uint8Array(3); bytes[0] = 300; bytes[5] = 1; console.log(bytes.join(), 5 in bytes);
var text = new String('ab'); text[0] = 'z'; text[4] = 'q'; console.log(text[0], text[4], fails(function () { 'use strict'; text[1] = 'z'; }));
fails(function () { 'use strict'; 'ab'[0] = 'z'; }); console.log(fails(function () { 'use strict'; 'ab'[0] = 'z'; }), fails(function () { null[0] = 1; }));
var told = '', heard = [], p = new Proxy([], { set: function (t, k, v) { heard.push(k); t[k] = v; return true; } }); p[0] = 1; p[2] = 3; console.log(heard.join(), p.length);
Object.defineProperty(Array.prototype, 2, { set: function (v) { told += 'set ' + v; }, get: function () { return 'got'; }, configurable: true });
var b = new Array(4); b[1] = 1; b[2] = 2; b[3] = 3; console.log(told, b[2], Object.keys(b).join());
delete Array.prototype[2]; b[2] = 2; console.log(Object.keys(b).join());
Object.defineProperty(Object.prototype, 1, { value: 'fixed', configurable: true });
var c = new Array(3); c[0] = 0; c[1] = 1; c[2] = 2; console.log(Object.keys(c).join(), c[1], fails(function () { 'use strict'; new Array(3)[1] = 1; }));
delete Object.prototype[1]; c[1] = 1; console.log(c.join());
var m = new Map([['a', 1], ['b', 2]]), seen = [];
m.forEach(function (v, k, all) { seen.push(k + v + (this === m) + (all === m)); if (k === 'a') m.set('c', 3); }, m);
new Set([1, 'x']).forEach(function (v, k) { 'use strict'; seen.push(v === k, this); }, 5);
new Map([[1, 2]]).forEach(function () { seen.push(typeof this); }, 5);
new Map([[1, 2]]).forEach(String, 5);
console.log(seen.join(), fails(function () { m.forEach({}); }), fails(function () { m.forEach(class {}); }), fails(function () { m.forEach(function () { throw new RangeError(); }); }), m.size);
