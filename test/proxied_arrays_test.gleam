//// array methods through proxies, as Vue's reactive arrays use them

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const kinds =
  "const traps = ['get', 'set', 'has', 'deleteProperty', 'defineProperty', 'getOwnPropertyDescriptor'];
      const logged = (target, names = traps) => {
        const log = [], handler = {};
        for (const n of names) handler[n] = (...a) => { log.push(n + ' ' + String(a[1])); return Reflect[n](...a); };
        return [new Proxy(target, handler), log];
      };
      const tell = f => { try { return JSON.stringify(f()) ?? 'undefined' } catch (e) { return e.name } };
      const gap = () => { const a = [1, 2, 3, 4]; delete a[1]; return a };
      const far = () => { const a = [1, 2, 3]; a[5000] = 9; return a };
      const named = () => Object.assign([1, 2, 3, 4], { x: 1 });
      const fixed = () => { const a = [1, 2, 3, 4]; Object.defineProperty(a, 1, { value: 2, writable: false, configurable: false }); return a };
      const still = () => Object.defineProperty([1, 2, 3], 'length', { writable: false });
      const targets = [() => [1, 2, 3, 4], () => [], gap, far, named, fixed, still, () => Object.freeze([1, 2]), () => Object.seal([1, 2]), () => ({ length: 2, 0: 'a', 1: 'b' })];
      const size = a => a.length + (a.length < 9 ? JSON.stringify(Array.from(a)) + Object.keys(a) : '');
      "

pub fn taking_elements_off_the_end_test() {
  assert run(
      kinds
      <> "targets.map(make => [new Proxy(make(), {}), logged(make(), ['get', 'set'])[0], logged(make())[0], make()].map(p => {
        const said = tell(() => Array.prototype.pop.call(p));
        return said + size(p);
      })).map(([plain, two, all, bare]) => plain === bare && two === bare && all === bare ? 'same ' + bare : [plain, two, all, bare].join(' / ')).join(' | ')",
    )
    == "'same 43[1,2,3]0,1,2 | same undefined0[] | same 43[1,null,3]0,2 | same 95000 | same 43[1,2,3]0,1,2,x | same 43[1,2,3]0,1,2 | same TypeError3[1,2,null]0,1 | same TypeError2[1,2]0,1 | same TypeError2[1,2]0,1 | same \"b\"1[\"a\"]0,length'"
}

pub fn setting_the_length_test() {
  assert run(
      kinds
      <> "targets.map(make => [3, 2, 0, 1.5, -1, '1', 2 ** 32].map(len => {
        const [p, log] = logged(make(), ['set', 'defineProperty']), bare = make();
        const said = tell(() => Reflect.set(p, 'length', len)) + size(p);
        const want = tell(() => Reflect.set(bare, 'length', len)) + size(bare);
        return said === want ? log.length : said + ' not ' + want;
      }).join()).join(' | ')",
    )
    == "'2,2,2,2,2,2,2 | 2,2,2,2,2,2,2 | 2,2,2,2,2,2,2 | 2,2,2,2,2,2,2 | 2,2,2,2,2,2,2 | 2,2,2,2,2,2,2 | 1,1,1,1,1,1,1 | 1,1,1,1,1,1,1 | 2,2,2,2,2,2,2 | 2,2,2,2,2,2,2'"
}

pub fn asking_what_is_there_test() {
  assert run(
      kinds <> "const above = Object.create([7, , 8], { y: { value: 1 } });
      const revoked = Proxy.revocable([1], {});
      revoked.revoke();
      const [inner, innerLog] = logged([1, , 3], ['has']);
      const ask = o => ['0' in o, 1 in o, 2 in o, 'length' in o, 'x' in o, 'map' in o, Symbol.iterator in o].map(Number).join('');
      [
        ask(new Proxy([1, , 3], {})),
        ask(new Proxy(new Proxy([1, , 3], {}), {})),
        ask(new Proxy(above, {})), 'y' in new Proxy(above, {}),
        ask(Object.create(new Proxy([1, , 3], {}))),
        ask(new Proxy(inner, {})), innerLog.length,
        ask(new Proxy([], { has: undefined })), ask(new Proxy([], { has: null })),
        tell(() => 0 in new Proxy([], { has: 1 })),
        tell(() => 0 in revoked.proxy), tell(() => 0 in new Proxy(revoked.proxy, {})),
        ask(new Proxy([], Object.create({ has: () => true }))),
        ask(new Proxy([], { get has() { innerLog.push('asked'); return undefined } })), innerLog.length,
      ].join(' ')",
    )
    == "'1011011 1011011 1011011 true 1011011 1011011 7 0001011 0001011 TypeError TypeError TypeError 1111111 0001011 14'"
}

pub fn traps_that_other_methods_reach_test() {
  assert run(
      kinds
      <> "[a => a.pop(), a => a.shift(), a => a.unshift(0), a => a.splice(1, 1), a => a.reverse(), a => a.indexOf(3), a => a.length = 1].map(f => {
        const [p, log] = logged([1, 2, 3]);
        return [tell(() => f(p)), JSON.stringify(p), log.slice(0, log.findLastIndex(x => !x.startsWith('get ')) + 1)].join(' ');
      }).join(' | ')",
    )
    == "'3 [1,2] get pop,get length,get 2,deleteProperty 2,set length,getOwnPropertyDescriptor length,defineProperty length | 1 [2,3] get shift,get length,get 0,has 1,get 1,set 0,getOwnPropertyDescriptor 0,defineProperty 0,has 2,get 2,set 1,getOwnPropertyDescriptor 1,defineProperty 1,deleteProperty 2,set length,getOwnPropertyDescriptor length,defineProperty length | 4 [0,1,2,3] get unshift,get length,has 2,get 2,set 3,getOwnPropertyDescriptor 3,defineProperty 3,has 1,get 1,set 2,getOwnPropertyDescriptor 2,defineProperty 2,has 0,get 0,set 1,getOwnPropertyDescriptor 1,defineProperty 1,set 0,getOwnPropertyDescriptor 0,defineProperty 0,set length,getOwnPropertyDescriptor length,defineProperty length | [2] [1,3] get splice,get length,get constructor,has 1,get 1,has 2,get 2,set 1,getOwnPropertyDescriptor 1,defineProperty 1,deleteProperty 2,set length,getOwnPropertyDescriptor length,defineProperty length | [3,2,1] [3,2,1] get reverse,get length,has 0,get 0,has 2,get 2,set 0,getOwnPropertyDescriptor 0,defineProperty 0,set 2,getOwnPropertyDescriptor 2,defineProperty 2 | 2 [1,2,3] get indexOf,get length,has 0,get 0,has 1,get 1,has 2 | 1 [1] set length,getOwnPropertyDescriptor length,defineProperty length'"
}
