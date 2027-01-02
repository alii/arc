//// What callbacks see and can do while map, filter, take and drop go on, one step at a
//// time and all at once.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const log = [];
  const show = v => Array.isArray(v) ? '[' + v.map(show).join() + ']' : v && typeof v === 'object' ? 'done' in v ? '{' + show(v.value) + (v.done ? ' end}' : '}') : v.name : String(v);
  const attempt = f => { try { return show(f()); } catch (e) { return show(e); } };
  function own(n, odd) {
    let i = 0;
    return { __proto__: Iterator.prototype,
      next() { log.push('n'); if (odd === 'next' && i === 2) throw 'broken'; return { value: i++, done: i > n }; },
      return() { log.push('r'); if (odd === 'return') throw 'return broken'; return {}; } };
  }
"

pub fn all_at_once_or_step_by_step_test() {
  assert result(made <> "
  const kinds = [() => [5, 6, 7, 8].values(), () => new Set([5, 6, 7, 8]).values(), () => own(4),
    () => (function* () { yield* [5, 6, 7, 8]; })(), () => new Map([[5, 1], [6, 2], [7, 3]]).entries()];
  const chains = [it => it.map((v, i) => v + '/' + i), it => it.filter((v, i) => i % 2), it => it.take(2), it => it.take(0),
    it => it.drop(3), it => it.drop(9), it => it.drop(1).map((v, i) => i).filter(i => i !== 1).take(5)];
  const uses = [it => it.toArray(), it => [...it], it => Array.from(it), it => { const a = []; for (const v of it) a.push(v); return a; },
    it => { const a = []; let s; while (!(s = it.next()).done) a.push(s.value); return a; }, it => [...new Set(it)]];
  const same = chains.map(c => kinds.map(k => new Set(uses.map(u => show(u(c(k()))))).size).join('')).join();
  same + ' ' + show(chains.map(c => c(kinds[0]()).toArray()))") == "'11111,11111,11111,11111,11111,11111,11111 [[5/0,6/1,7/2,8/3],[6,8],[5,6],[],[8],[],[0,2]]'"
}

pub fn a_callback_that_uses_the_same_iterators_test() {
  assert result(made <> "
  let it, source;
  const next = (v, i) => { if (i === 1) log.push(attempt(() => it.next()), attempt(() => it.return()), attempt(() => source.next())); return v; };
  const out = [];
  for (const use of [it => it.toArray(), it => show([it.next(), it.next(), it.next(), it.next()])]) {
    source = [1, 2, 3, 4].values(); it = source.map(next); out.push(use(it));
    source = [1, 2, 3, 4].values(); it = source.filter(next); out.push(use(it));
    source = [1, 2, 3, 4].values(); it = source.map(next).take(3).drop(1); out.push(use(it));
  }
  show(out) + ' ' + log.join()") == "'[[1,2,4],[1,2,4],[2,4],[{1},{2},{4},{undefined end}],[{1},{2},{4},{undefined end}],[{2},{4},{undefined end},{undefined end}]] TypeError,TypeError,{3},TypeError,TypeError,{3},TypeError,TypeError,{3},TypeError,TypeError,{3},TypeError,TypeError,{3},TypeError,TypeError,{3}'"
}

pub fn a_callback_that_ends_what_it_reads_from_test() {
  assert result(made <> "
  let source, inner;
  const out = [];
  for (const use of [it => it.toArray(), it => { const a = []; for (const v of it) a.push(v); return a; }]) {
    source = (function* () { try { yield 1; yield 2; yield 3; } finally { log.push('f'); } })();
    out.push(use(source.map((v, i) => { if (i === 1) log.push(show(source.return(9))); return v; })));
    inner = [1, 2, 3].values().map(v => v * 2);
    out.push(use(inner.map((v, i) => { if (i === 1) log.push(show(inner.return())); return v; })), inner.next());
  }
  show(out) + ' ' + log.join()") == "'[[1,2],[2,4],{undefined end},[1,2],[2,4],{undefined end}] f,{9 end},{undefined end},f,{9 end},{undefined end}'"
}

pub fn throws_close_what_is_below_test() {
  assert result(made <> "
  const out = [];
  for (const use of [it => it.toArray(), it => { for (const v of it); }, it => it.forEach(() => {})]) {
    for (const odd of ['', 'next', 'return']) {
      const fail = (v, i) => { if (i === 1) throw 'mine'; return v; };
      for (const chain of [it => it.map(fail), it => it.filter(fail), it => it.take(2), it => it.drop(1).take(1)]) {
        const it = chain(own(4, odd));
        log.push(attempt(() => use(it)), show(it.next()));
      }
    }
  }
  log.join('')") == "'nnrmine{undefined end}nnrmine{undefined end}nnr[0,1]{undefined end}nnr[1]{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnr[0,1]{undefined end}nnr[1]{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnrreturn broken{undefined end}nnrreturn broken{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnrundefined{undefined end}nnrundefined{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnrundefined{undefined end}nnrundefined{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnrreturn broken{undefined end}nnrreturn broken{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnrundefined{undefined end}nnrundefined{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnrundefined{undefined end}nnrundefined{undefined end}nnrmine{undefined end}nnrmine{undefined end}nnrreturn broken{undefined end}nnrreturn broken{undefined end}'"
}

pub fn consumers_stop_early_or_throw_test() {
  assert result(made <> "
  const out = [], it = own(5);
  out.push(own(5).some(v => v === 2), own(3).every(v => v < 9), own(5).find(v => v === 1), own(2).find(() => false),
    own(3).reduce((a, v, i) => a + v + i, 'x'), own(3).reduce((a, v, i) => a + '-' + v + i), attempt(() => own(0).reduce((a, v) => a)));
  log.push(' ');
  out.push(attempt(() => it.forEach((v, i) => { if (i === 2) throw 'mine'; })), it.next());
  for (const name of ['some', 'every', 'find', 'reduce']) out.push(attempt(() => own(5)[name](() => { throw name; })));
  out.push(attempt(() => own(5, 'next').forEach(() => {})), attempt(() => own(5, 'return').some(() => true)));
  show(out) + ' ' + log.join('')") == "'[true,true,1,undefined,x001122,0-11-22,TypeError,mine,{3},some,every,find,reduce,broken,return broken] nnnrnnnnnnrnnnnnnnnnnnn nnnrnnrnrnrnnrnnnnr'"
}

pub fn a_next_method_of_its_own_test() {
  assert result(made <> "
  const array = [1, 2, 3].values(), out = [];
  array.next = function () { log.push('own'); return Object.getPrototypeOf(this).next.call(this); };
  out.push(array.map(v => v + 1).toArray());
  const proto = Object.getPrototypeOf([].values()), helper = Object.getPrototypeOf(out.values().map(v => v));
  for (const p of [proto, helper]) {
    const was = p.next;
    const early = [1, 2].values().map(v => v);
    p.next = function () { log.push(p === helper ? 'h' : 'a'); return was.call(this); };
    out.push(early.toArray(), [...[1, 2].values().map(v => v).filter(v => v > 1)]);
    p.next = was;
  }
  const getter = { __proto__: Iterator.prototype, i: 0, get next() { log.push('get'); return function () { return { value: [this.i], done: this.i++ > 300 }; }; } };
  let n = 0;
  getter.map(v => [v, {}]).forEach(v => { n += v[0][0]; });
  show(out) + ' ' + n + ' ' + log.join()") == "'[[2,3,4],[1,2],[2],[1,2],[2]] 45150 own,own,own,own,a,a,a,h,h,h,h,h,h,h,h,get'"
}

pub fn values_are_kept_over_many_calls_test() {
  assert result(made <> "
  const big = Array.from({ length: 20000 }, (_, i) => i);
  const made = big.values().map(i => ({ i, more: [i, { i }] })).filter(o => o.more[1].i % 2).toArray();
  const last = big.values().reduce((a, i) => ({ i, sum: (a.sum || 0) + i, was: a.i }), {});
  const found = big.values().map(i => [i]).find(v => v[0] === 19990);
  const list = []; big.values().map(i => [i]).forEach((v, i) => { if (i % 100 === 0) list.push(v); });
  [made.length, made.every((o, n) => o.i === 2 * n + 1 && o.more[0] === o.i), last.sum, last.was, found, list.length, list[150]].join()") == "'10000,true,199990000,19998,19990,200,15000'"
}

pub fn a_helper_below_a_helper_test() {
  assert result(made <> "
  const runs = [];
  for (const at of ['none', 'inner', 'outer', 'source']) {
    log.length = 0;
    let inner, outer;
    const look = who => log.push(who + attempt(() => inner.next()), who + attempt(() => outer.next()));
    inner = own(5, at === 'source' ? 'next' : '').map((v, i) => { if (v === 1) look('i'); if (v === 3 && at === 'inner') throw 'inner'; return v * 2; });
    outer = inner.filter((v, i) => { if (i === 0) look('o'); if (v === 6 && at === 'outer') throw 'outer'; return v !== 4; }).take(4);
    const seen = [];
    log.push(attempt(() => { for (const v of outer) seen.push(v); return seen; }));
    runs.push(log.join(' ') + ' ' + show([outer.next(), inner.next(), seen]));
  }
  runs.join('; ')") == "'n n iTypeError iTypeError o{2} oTypeError n n n n [0,6,8] [{undefined end},{undefined end},[0,6,8]]; n n iTypeError iTypeError o{2} oTypeError n n r inner [{undefined end},{undefined end},[0]]; n n iTypeError iTypeError o{2} oTypeError n n r outer [{undefined end},{undefined end},[0]]; n n iTypeError iTypeError o{2} oTypeError n broken [{undefined end},{undefined end},[0]]'"
}

pub fn a_loop_over_a_helper_that_ends_early_test() {
  assert result(made <> "
  const out = [];
  for (const v of own(5).map(v => v + 1).filter(v => v % 2)) { out.push(v); if (v === 3) break; }
  const [a, , b = 7] = own(3).drop(1).map(v => v * 3);
  const it = own(9).take(3).map(v => [v, v]), m = new Map(it);
  out.push(a, b, m.size, it.next(), attempt(() => { for (const v of own(3, 'return').map(x => x)) break; }));
  show(out) + log.join('')") == "'[1,3,3,7,3,{undefined end},return broken]nnnrnnnnnnnrnr'"
}
