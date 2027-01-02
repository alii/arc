// replace and replaceAll with a regexp and a function, which have a way of their own
// when the regexp is a plain one

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn what_the_function_is_given_test() {
  assert run(
      "var out = []
       'foo-bar'.replace(/(\\w)(x)?-(?<next>\\w)/, function (...a) {
         out.push(this === globalThis, a.length, ...a.slice(0, 6), a[6].next)
       })
       'éab'.replace(/a|b/g, (...a) => { out.push(...a) })
       out.join()",
    )
    == "'true,7,o-b,o,,b,2,foo-bar,b,a,1,éab,b,2,éab'"
}

pub fn what_it_gives_back_becomes_text_test() {
  assert run(
      "var given = [undefined, null, 1.5, '$&$1', { toString: () => 'T' }, [1, 2]]
       given.map(v => 'abcb'.replace(/b/g, () => v)).join() + ';' +
         'abcb'.replaceAll(/b/g, x => x + x) + ';' + 'abcb'.replace(/b/, x => x + x)",
    )
    == "'aundefinedcundefined,anullcnull,a1.5c1.5,a$&$1c$&$1,aTcT,a1,2c1,2;abbcbb;abbcb'"
}

pub fn a_function_that_changes_the_regexp_test() {
  assert run(
      "var r = /b/g, seen = []
       r.lastIndex = 2
       var one = 'abcb'.replace(r, (m, at) => {
         seen.push(at, r.lastIndex); r.lastIndex = 7; r.compile('c'); return '-' })
       var s = /b/y
       var two = ['bba', 'bba', 'bba'].map(t => t.replace(s, () => s.lastIndex))
       one + ';' + seen + ';' + r + ';' + two + ';' + s.lastIndex",
    )
    == "'a-c-;1,0,3,0;/c/;1ba,b2a,bba;0'"
}

pub fn a_function_that_throws_test() {
  assert run(
      "var calls = 0, caught = []
       for (var i = 0; i < 3; i++) {
         try { 'bbb'.replace(/b/g, () => { if (++calls % 2 === 0) throw calls; return 1 }) }
         catch (e) { caught.push(e) }
       }
       caught.push('bbb'.replace(/b/g, () => 2))
       caught.join()",
    )
    == "'2,4,6,222'"
}

pub fn what_is_not_a_function_or_not_plain_test() {
  assert run(
      "var out = []
       out.push('abc'.replace(/b/, { toString: () => '[$&]' }), 'abc'.replace(/b/g, ['x', 'y']))
       try { 'abc'.replaceAll(/b/, () => 1) } catch (e) { out.push(e.name) }
       class Up extends RegExp { exec(s) { var m = super.exec(s); if (m) m[0] = 'bc'; return m } }
       out.push('abcd'.replace(new Up('b'), m => m.toUpperCase()))
       var own = /b/g
       own[Symbol.replace] = (s, f) => 'own ' + s + f('!')
       out.push('abc'.replace(own, x => x + x), 'abc'.replaceAll(own, x => x))
       RegExp.prototype[Symbol.replace] = () => 'changed'
       out.push('abc'.replace(/b/g, () => 1))
       out.join()",
    )
    == "'a[b]c,ax,yc,TypeError,aBCd,own abc!!,own abc!,changed'"
}

// the pieces made so far have to outlive the collections that the calls bring on
pub fn functions_that_make_much_garbage_test() {
  assert run(
      "var made = 0
       var text = 'ab'.repeat(300).replace(/b/g, (m, at) => {
         var all = []
         for (var i = 0; i < 60; i++) all.push({ i, at: [at] })
         made += all.length
         return { toString: () => all[59].at[0] === at ? '.' : '?' }
       })
       made + ',' + text.length + ',' + text.includes('?')",
    )
    == "'18000,600,false'"
}

pub fn functions_of_every_kind_test() {
  assert run(
      "class C { static s(x) { return x + 1 } }
       var fs = [String, Number, C.s, function (x) { return x + this.y }.bind({ y: 2 }),
         new Proxy(x => x + 3, {}), ''.concat.bind('<'), () => [] ]
       var out = fs.map(f => 'a1b'.replace(/\\d/g, f))
       try { 'a1b'.replace(/\\d/, C) } catch (e) { out.push(e.name) }
       out.push('a1b'.replace(/x/, C))
       var deep = 0
       function down(x) { deep++; return 'a'.replace(/a/, down) }
       try { down() } catch (e) { out.push(e.name, deep > 50) }
       out.join()",
    )
    == "'a1b,a1b,a11b,a12b,a13b,a<11a1bb,ab,TypeError,a1b,RangeError,true'"
}
