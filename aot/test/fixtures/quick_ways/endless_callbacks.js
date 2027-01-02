function tries(name, f) { try { console.log(name + ' ' + f()); } catch (e) { console.log(name + ' ' + e.name); } }
tries('forEach', function () { function f() { [1].forEach(f); return 1; } return f(); });
tries('map', function () { function f() { return [1].map(f); } return f(); });
tries('sort', function () { function f() { return [1, 2].sort(f); } return f(); });
tries('map forEach', function () { function f() { new Map([[1, 1]]).forEach(f); return 1; } return f(); });
tries('set forEach', function () { function f() { new Set([1]).forEach(f); return 1; } return f(); });
