const out = [], note = (name, x) => out.push(name + '=' + String(x));
const fails = (name, f) => { try { note(name, f()); } catch (e) { note(name, e.name); } };
class Box {
  #v = 1; #w; static #made = 0;
  #twice() { return this.#v * 2; }
  get #half() { return this.#v / 2; } set #half(x) { this.#v = x * 2; }
  get #read() { return 'read'; }
  constructor(v) { if (v !== undefined) this.#v = v; Box.#made++; }
  static of(o) { return o.#v; } static put(o, v) { o.#v = v; return o.#v; } static has(o) { return #v in o; }
  static made() { return Box.#made; }
  steps() { this.#v++; this.#v += 3; this.#w ??= 'w'; return [this.#v, this.#w, this.#twice(), this.#half, (this.#half = 8), this.#v, typeof this.#twice]; }
  bad() { this.#twice = 1; } worse() { this.#read = 1; }
}
const b = new Box(4), plain = {};
note('steps', b.steps()); note('of', [Box.of(b), Box.put(b, 'z'), Box.made()]);
note('has', [Box.has(b), Box.has(plain)]);
fails('in text', () => Box.has('x')); fails('missing', () => Box.of(plain)); fails('missing write', () => Box.put(plain, 1));
fails('nothing', () => Box.of(undefined)); fails('number', () => Box.of(5)); fails('method', () => b.bad()); fails('getter', () => b.worse());
// fields on objects that another constructor returns
class Gives { constructor(o) { return o; } }
class Adds extends Gives { #x = 'added'; static x(o) { return o.#x; } static set(o, v) { o.#x = v; } }
const big = {}; for (let i = 0; i < 60; i++) big['k' + i] = i; delete big.k3;
const kinds = { big, list: [1, 2], fn: function () {}, map: new Map(), date: new Date(0), bytes: new Uint8Array(2), frozenless: Object.create(null), proxy: new Proxy({}, {}) };
for (const k in kinds) { new Adds(kinds[k]); const before = Adds.x(kinds[k]); Adds.set(kinds[k], k); note(k, [before, Adds.x(kinds[k]), Object.keys(kinds[k]).length]); }
fails('twice', () => new Adds(big));
fails('proxy', () => Box.of(new Proxy(b, {})));
class Under extends Box { #v = 'under'; both() { return [this.#v, Box.of(this)]; } }
note('both', new Under(3).both());
console.log(out.join('\n'));
