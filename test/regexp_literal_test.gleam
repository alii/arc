// a literal is made from the last one like it, and the string methods go past the
// symbols of a regexp that nobody changed. Neither may show

import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value:), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn every_literal_is_its_own_test() {
  assert eval_string(
      "var make = () => /a(b)?/g, one = make(), two = make();
       one.lastIndex = 2; one.extra = 1; Object.freeze(one);
       [one === two, two.lastIndex, 'extra' in make(), Object.isFrozen(make()), make().test('ab'),
        make().lastIndex, make().flags, make().source, String(new RegExp('a(b)?', 'g')),
        /x/dgimsuy.flags, /x/yusmigd.flags].join()",
    )
    == "'false,0,false,false,true,0,g,a(b)?,/a(b)?/g,dgimsuy,dgimsuy'"
}

pub fn a_changed_prototype_is_seen_test() {
  assert eval_string(
      "var run = () => ['aXbX'.replace(/X/g, '-'), 'aXb'.split(/X/).length, 'aXb'.search(/X/),
         'aXb'.match(/X/)?.index, /X/.test('aXb')].join();
       var P = RegExp.prototype, out = [run()], exec = P.exec;
       P.exec = function (s) { out.push('exec'); return null }; out.push(run()); P.exec = exec;
       for (var k of ['replace', 'split', 'search', 'match']) {
         var was = P[Symbol[k]]; P[Symbol[k]] = () => k; out.push(run()); P[Symbol[k]] = was }
       Object.defineProperty(P, 'flags', { get: () => '' }); out.push('aXbX'.replace(/X/g, '-'));
       out.push(run()); out.join(' ')",
    )
    == "'a-b-,2,1,1,true exec exec exec exec exec exec exec aXbX,1,-1,,false replace,2,1,1,true a-b-,5,1,1,true a-b-,2,search,1,true a-b-,2,1,,true a-bX a-bX,2,1,1,true'"
}

pub fn a_changed_regexp_is_seen_test() {
  assert eval_string(
      "var own = /X/g; own.exec = () => null;
       var sub = new (class extends RegExp { exec(s) { return super.exec('X') } })('X');
       var none = /X/; none[Symbol.replace] = undefined;
       var odd = /X/y; odd.lastIndex = { valueOf: () => 1 };
       var stuck = Object.freeze(/X/g);
       var t = f => { try { return f() } catch (e) { return e.name } };
       [t(() => 'aXb'.replace(own, '-')), t(() => 'aXb'.replace(sub, '-')),
        t(() => 'a/X/b'.replace(none, '-')), t(() => 'aXb'.replace(odd, '-')), odd.lastIndex,
        t(() => 'aXb'.replace(stuck, '-')), t(() => 'ab'.search(stuck))].join()",
    )
    == "'aXb,-Xb,a-b,a-b,2,TypeError,TypeError'"
}

pub fn literals_after_a_snapshot_test() {
  let source = "var find = s => s.replace(/b+/g, '-'); find('abbb')"
  let assert Ok(#(Returned(..), eng)) = engine.eval(engine.new(), source)
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value:), eng)) =
    engine.eval(eng, "find('abbb') + find('bcb')")
  assert engine.inspect(eng, value) == "'a--c-'"
}
