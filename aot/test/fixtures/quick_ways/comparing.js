function all(a, b) { return [a < b, a <= b, a > b, a >= b].map(Number).join(''); }
var values = [0, -0, 1, -1.5, NaN, Infinity, -Infinity, '', '1', '10', '9', 'a', 'b', 'aé', 'é', 'Z', true, false, null, undefined, 5n, -5n, 2n ** 70n, [], [3], ['a'], {}, new Date(5), new Date(NaN), new String('b'), { valueOf() { return 4; } }, { toString() { return 'aa'; } }];
for (var i = 0; i < values.length; i++) console.log(i + ' ' + values.map(function (v) { return all(values[i], v); }).join(' '));
function fails(f) { try { return f(); } catch (e) { return e.name; } }
console.log(fails(function () { return Symbol() < 1; }), fails(function () { return 1 >= Symbol(); }), fails(function () { return { valueOf() { throw new RangeError(); } } > 1; }));
var order = [], one = { valueOf() { order.push('one'); return 1; } }, two = { valueOf() { order.push('two'); return 2; } };
console.log(one < two, one > two, one <= two, one >= two, order.join());
var words = ['pear', 'Apple', 'fig', 'apple', 'é', 'e', 'z', '', 'Fig', 'a b', 'ab', '10', '9'];
console.log(words.slice().sort(function (a, b) { return a < b ? -1 : a > b ? 1 : 0; }).join());
console.log(words.slice().sort(function (a, b) { return a <= b ? a >= b ? 0 : 1 : -1; }).join());
console.log(words.slice().sort(function (a, b) { return a.localeCompare(b); }).join());
console.log('a'.localeCompare('b'), 'a'.localeCompare(), 'a'.localeCompare('a', 'en'), '10'.localeCompare('9', undefined, { numeric: true }), 'a'.localeCompare({ toString() { return 'A'; } }), String.prototype.localeCompare.call(5, '5'));
console.log(fails(function () { return String.prototype.localeCompare.call(null, 'a'); }), fails(function () { return 'a'.localeCompare(Symbol()); }));
String.prototype.localeCompare = function () { return 'own'; };
console.log('a'.localeCompare('b'));
