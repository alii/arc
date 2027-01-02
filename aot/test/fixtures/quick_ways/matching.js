function tries(name, f) { try { console.log(name + ' ' + JSON.stringify(f())); } catch (e) { console.log(name + ' ' + e.name); } }
var text = 'a1 b22 c333 d4444 e55555 f6 g77 h888 i9999 j1 k22 l333';
tries('spread', function () { return [...text.matchAll(/[a-z]\d+/g)].map(function (m) { return [m[0], m.index, m.input.length]; }); });
tries('groups', function () { return [...text.matchAll(/([a-z])(\d)?(x)?/g)].map(function (m) { return m.concat(m.index); }); });
tries('named', function () { return [...text.matchAll(/(?<l>[a-z])(?<n>\d+)/g)].map(function (m) { return m.groups.l + m.groups.n.length; }); });
tries('empty', function () { return [...'a\u00e9b'.matchAll(/(?:)/gu)].map(function (m) { return m.index; }); });
tries('sticky', function () { return [...'aab aa'.matchAll(/a/gy)].length; });
tries('not global', function () { return 'aab'.matchAll(/a/); });
tries('lastIndex', function () { var r = /\w\d+/g; r.lastIndex = 9; var found = [...text.matchAll(r)].map(String); return [found, r.lastIndex]; });
tries('part', function () {
  var all = text.matchAll(/[a-z]\d+/g), first = [];
  for (var m of all) { first.push(m[0]); if (first.length === 1) break; }
  first.push(all.next().value[0]);
  return [first, [...all].map(String), all.next()];
});
tries('two', function () {
  var a = text.matchAll(/[a-z]/g), b = text.matchAll(/\d+/g), out = [];
  for (var m of a) { out.push(m[0] + b.next().value[0]); }
  return out;
});
tries('inside', function () {
  var out = [];
  for (var m of 'ab,cd,ef'.matchAll(/\w+/g)) for (var k of m[0].matchAll(/./g)) out.push(m.index + k.index + k[0]);
  return out;
});
tries('statics', function () {
  var seen = [];
  for (var m of text.matchAll(/([a-z])(\d+)/g)) { seen.push(RegExp.$1 + RegExp.lastMatch); if (seen.length === 3) break; }
  return seen;
});
tries('many', function () {
  var s = 'word and more, '.repeat(3000), t = 0, kept = [];
  for (var m of s.matchAll(/(\w)(\w+)/g)) { t += m[2].length + m.index % 7; if (m.index % 1500 === 0) kept.push({ m: m, more: [m.index] }); }
  return [t, kept.length, kept[7].m[0], kept[7].more];
});
tries('all at once', function () { var found = [...'x1y2'.repeat(5000).matchAll(/[a-z](\d)/g)]; return [found.length, found[9999][1], found[9999].index]; });
tries('not ascii', function () { return [...'é1 ü22 \u20ac3 é4'.matchAll(/[^\d ]+(\d+)/g)].map(function (m) { return [m[0], m[1], m.index]; }); });
tries('exec on the way', function () {
  var exec = RegExp.prototype.exec, calls = 0, out = [];
  try {
    for (var m of text.matchAll(/[a-z]\d/g)) {
      out.push(m[0]);
      if (out.length === 2) RegExp.prototype.exec = function (s) { calls++; return calls > 2 ? null : ['own' + calls]; };
    }
  } finally { RegExp.prototype.exec = exec; }
  return [out, calls];
});
tries('next on the way', function () {
  var proto = Object.getPrototypeOf(''.matchAll(/a/g)), next = proto.next, out = [], all = text.matchAll(/[a-z]\d/g);
  out.push(all.next().value[0]);
  proto.next = function () { return out.length > 3 ? { done: true } : { done: false, value: 'own' }; };
  try { for (var m of all) out.push(m); } finally { proto.next = next; }
  return [out, [...all].length];
});
