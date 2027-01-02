function tries(name, f) { try { console.log(name + ' ' + f()); } catch (e) { console.log(name + ' ' + e.name); } }
tries('getter', function () { var o = { get x() { return this.x + 1; } }; return o.x; });
tries('setter', function () { var o = { set x(v) { this.x = v + 1; } }; o.x = 1; });
tries('private getter', function () { class A { get #x() { return this.#x + 1; } t() { return this.#x; } } return new A().t(); });
tries('private setter', function () { class A { set #x(v) { this.#x = v + 1; } t() { this.#x = 1; } } new A().t(); });
tries('forEach', function () { function f() { [1].forEach(f); return 1; } return f(); });
tries('map', function () { function f() { return [1].map(f); } return f(); });
tries('sort', function () { function f() { return [1, 2].sort(f); } return f(); });
tries('call', function () { function f() { return f.call(1) + 1; } return f(); });
tries('apply', function () { function f() { return f.apply(1, [2]) + 1; } return f(); });
tries('bound', function () { var g; function f() { return g() + 1; } g = f.bind(1); return g(); });
tries('fields', function () { class A { x = new A(); } return new A(); });
tries('derived', function () { class A { constructor() { new B(); } } class B extends A {} return new B(); });
tries('generator', function () { function* f() { yield [...f()]; } return f().next(); });
var deep = 0, o = { get x() { if (deep++ < 5) throw 'end'; return deep; } }; for (var i = 0; i < 3; i++) tries('thrown', function () { return o.x; });
for (var i = 0; i < 20000; i++) { deep = 0; try { o.x; } catch (e) {} } deep = 10; tries('after many', function () { return o.x; });
