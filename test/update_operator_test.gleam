import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, prelude <> source)
  engine.inspect(eng, value)
}

const prelude =
  "
  var out = [];
  function show(v) { return typeof v === 'bigint' ? v + 'n' : Object.is(v, -0) ? '-0' : typeof v === 'string' ? JSON.stringify(v) : String(v); }
  function attempt(f) { try { out.push(f().map(show).join(' ')); } catch (e) { out.push(e.constructor.name); } }
"

// each way to write an update, run often enough to be rebuilt with what it found
const every_form =
  "
  var global;
  class Base { }
  class Holder extends Base {
    #p; static #s;
    constructor(v) { super(); this.#p = v; }
    priv() { return [this.#p++, this.#p, ++this.#p, this.#p--, --this.#p]; }
    sup(v) { Base.prototype.v = v; return [super.v++, this.v]; }
  }
  var forms = [
    v => { let x = v; const a = x++; const b = ++x; const c = x--; const d = --x; return [a, b, c, d, x]; },
    v => { let x = v; x++; ++x; const up = x; x--; --x; return [up, x]; },
    v => { let x = v; const get = () => x; const a = x++; const b = ++x; x--; return [a, b, get()]; },
    v => { const o = { k: v }; const a = o.k++; const b = ++o.k; o.k--; return [a, b, o.k, --o.k]; },
    v => { const o = [v], i = 0; const a = o[i]++; const b = ++o[i]; o[i]--; return [a, b, o[0], --o[i]]; },
    v => { global = v; const a = global++; const b = ++global; global--; return [a, b, global, --global]; },
    v => new Holder(v).priv(),
    v => new Holder(v).sup(v),
    v => new Function('o', 'with (o) { const a = k++; return [a, ++k, k--, o.k] }')({ k: v }),
    v => { let x = v; eval('x++'); return [x, eval('--x')]; },
  ];
  function every(make) {
    for (const f of forms) {
      for (let i = 0; i < 12; i++) attempt(() => f(make()));
      const last = out.splice(-12);
      out.push(last.every(s => s === last[0]) ? last[0] : 'differs: ' + last);
    }
    return out.join();
  }
"

pub fn a_bigint_steps_by_one_of_its_own_kind_test() {
  assert run(every_form <> "every(() => 9007199254740992n)")
    == "'9007199254740992n 9007199254740994n 9007199254740994n 9007199254740992n 9007199254740992n,9007199254740994n 9007199254740992n,9007199254740992n 9007199254740994n 9007199254740993n,9007199254740992n 9007199254740994n 9007199254740993n 9007199254740992n,9007199254740992n 9007199254740994n 9007199254740993n 9007199254740992n,9007199254740992n 9007199254740994n 9007199254740993n 9007199254740992n,9007199254740992n 9007199254740993n 9007199254740994n 9007199254740994n 9007199254740992n,9007199254740992n 9007199254740993n,9007199254740992n 9007199254740994n 9007199254740994n 9007199254740993n,9007199254740993n 9007199254740992n'"
}

pub fn what_turns_into_a_bigint_steps_as_one_test() {
  assert run(every_form <> "every(() => ({ valueOf() { return -1n; } }))")
    == "'-1n 1n 1n -1n -1n,1n -1n,-1n 1n 0n,-1n 1n 0n -1n,-1n 1n 0n -1n,-1n 1n 0n -1n,-1n 0n 1n 1n -1n,-1n 0n,-1n 1n 1n 0n,0n -1n'"
}

pub fn other_values_step_as_numbers_test() {
  let first_four = "forms.length = 4; every(() => "
  assert run(every_form <> first_four <> "'5')")
    == "'5 7 7 5 5,7 5,5 7 6,5 7 6 5'"
  assert run(every_form <> first_four <> "-0)")
    == "'-0 2 2 0 0,2 0,-0 2 1,-0 2 1 0'"
  assert run(every_form <> first_four <> "undefined)")
    == "'NaN NaN NaN NaN NaN,NaN NaN,NaN NaN NaN,NaN NaN NaN NaN'"
  assert run(every_form <> first_four <> "true)")
    == "'1 3 3 1 1,3 1,1 3 2,1 3 2 1'"
  assert run(every_form <> first_four <> "0.5)")
    == "'0.5 2.5 2.5 0.5 0.5,2.5 0.5,0.5 2.5 1.5,0.5 2.5 1.5 0.5'"
  assert run(every_form <> first_four <> "Infinity)")
    == "'Infinity Infinity Infinity Infinity Infinity,Infinity Infinity,Infinity Infinity Infinity,Infinity Infinity Infinity Infinity'"
  assert run(every_form <> first_four <> "Symbol())")
    == "'TypeError,TypeError,TypeError,TypeError'"
}

pub fn a_loop_can_count_in_bigints_test() {
  assert run(
      "
  function sum(to) { let s = 0n; for (let i = 0n; i < to; i++) s += i; return s; }
  function down(from) { let n = 0; for (let i = from; i >= 1n; --i) n++; return n; }
  function pick(list) { let i = 0n, s = ''; while (i < 3n) s += list[i++]; return s; }
  attempt(() => [sum(100n), down(50n), pick('abc'), pick([1, 2, 3])]);
  out.join()
  ",
    )
    == "'4950n 50 \"abc\" \"123\"'"
}

pub fn an_operand_is_read_and_converted_once_test() {
  assert run(
      "
  const log = [];
  const o = { get k() { log.push('get'); return { valueOf() { log.push('valueOf'); return 1n; } }; }, set k(v) { log.push('set ' + v); } };
  attempt(() => [o.k++, --o.k]);
  out.concat(log).join()
  ",
    )
    == "'1n 0n,get,valueOf,set 2,get,valueOf,set 0'"
}
