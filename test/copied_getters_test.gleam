import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

const helpers =
  "
  var log = [], other;
  function get(name, act) { return { enumerable: true, configurable: true, get() { log.push(name); act && act(this); return name + '!'; } }; }
  function shown(o) { return Reflect.ownKeys(o).map(k => String(k) + '=' + o[k]).join(); }
  function told(what) { var r = log.join('') + ':' + what; log = []; return r; }
"

pub fn copies_of_objects_with_getters_test() {
  assert run(helpers <> "
  var s = Symbol('s'), t = Symbol('t');
  function make() { return Object.defineProperties({ x: 1, [s]: 's' }, { b: get('b'), h: { get() { log.push('h'); } }, 3: get('3'), a: get('a'), y: { value: 2, enumerable: true }, z: { value: 3 }, w: { set(v) {}, enumerable: true } }); }
  var out = [], o = make();
  out.push(told(shown({ ...o })), told(shown({ b: 0, ...o, x: 9 })), told(shown({ get a() { return 1; }, ...o })));
  var { a, 3: three, ...rest } = o; out.push(told(shown(rest)));
  var { [s]: gone, x, ...others } = o; out.push(told(shown(others)));
  out.push(told(shown(Object.assign({}, o))), told(shown(Object.assign([7, 8, 9, 10], o))), told(Object.values(o).join()), told(Object.entries(o).join(';')));
  for (var from of [new Map(), () => 1, new Error('e'), new Date(0), [5], Object.create({ up: 1 })]) {
    Object.defineProperty(from, 'n', get('n')); from.m = 1; from[t] = 't'; delete from.stack;
    out.push(told(shown({ ...from }) + ' ' + Object.values(from)));
  }
  var d = Object.getOwnPropertyDescriptor({ ...o }, 'y'); out.push(d.writable + ',' + d.configurable);
  out.join('\\n').split('\\n').join('~')
  ") == "'3ba:3=3!,x=1,b=b!,a=a!,y=2,w=undefined,Symbol(s)=s~3ba:3=3!,b=b!,x=9,a=a!,y=2,w=undefined,Symbol(s)=s~3ba:3=3!,a=a!,x=1,b=b!,y=2,w=undefined,Symbol(s)=s~a3b:x=1,b=b!,y=2,w=undefined,Symbol(s)=s~3ba:3=3!,b=b!,a=a!,y=2,w=undefined~3ba:3=3!,x=1,b=b!,a=a!,y=2,w=undefined,Symbol(s)=s~3ba:0=7,1=8,2=9,3=3!,length=4,x=1,b=b!,a=a!,y=2,w=undefined,Symbol(s)=s~3ba:3!,1,b!,a!,2,~3ba:3,3!;x,1;b,b!;a,a!;y,2;w,~nn:n=n!,m=1,Symbol(t)=t n!,1~nn:n=n!,m=1,Symbol(t)=t n!,1~nn:n=n!,m=1,Symbol(t)=t n!,1~nn:n=n!,m=1,Symbol(t)=t n!,1~nn:0=5,n=n!,m=1,Symbol(t)=t 5,n!,1~nn:n=n!,m=1,Symbol(t)=t n!,1~true,true'"
}

// what a getter or a setter changes counts for the properties whose turn is still to come
pub fn getters_that_change_what_is_copied_test() {
  assert run(helpers <> "
  function make(act) { return Object.defineProperties({ a: 1 }, { g: get('g', act), b: { value: 2, enumerable: true, configurable: true, writable: true }, h: { value: 3, configurable: true }, c: get('c') }); }
  var acts = {
    gone: o => { delete o.b; }, more: o => { o.d = 4; }, hidden: o => { Object.defineProperty(o, 'b', { enumerable: false }); }, seen: o => { Object.defineProperty(o, 'h', { enumerable: true }); },
    set: o => { o.a = 5; o.b = 6; }, got: o => { Object.defineProperty(o, 'b', get('b', o => { delete o.c; })); }, stop: o => { throw new RangeError('no'); },
  };
  var uses = { spread: o => shown({ ...o }), rest: o => { var { a, ...r } = o; return shown(r); }, assign: o => shown(Object.assign({}, o)), values: o => Object.values(o).join(), entries: o => Object.entries(o).join(';') };
  var out = [];
  for (var act in acts) { var line = [act]; for (var use in uses) { try { line.push(told(uses[use](make(acts[act])))); } catch (e) { line.push(told(e.name)); } } out.push(line.join(' ')); }
  var to = { set a(v) { log.push('A' + v); delete from.b; }, set c(v) { log.push('C' + v); } }, from = make(); Object.assign(to, from); out.push(told(Object.keys(to)));
  from = { a: 1, set b(v) { log.push('B' + v); delete this.c; }, get b() { return 2; }, c: 3, d: 4 }; out.push(told(shown(Object.assign(from, from, { e: 5 }))));
  try { Object.assign(Object.freeze({ g: 1 }), make()); } catch (e) { out.push(told(e.name)); }
  function f(x, y) {} Object.defineProperty(f, 0, get('0', o => { Object.defineProperty(o, 'length', { enumerable: true }); })); out.push(told(shown({ ...f })));
  out.join('~')
  ") == "'gone gc:a=1,g=g!,c=c! gc:g=g!,c=c! gc:a=1,g=g!,c=c! gc:1,g!,c! gc:a,1;g,g!;c,c!~more gc:a=1,g=g!,b=2,c=c! gc:g=g!,b=2,c=c! gc:a=1,g=g!,b=2,c=c! gc:1,g!,2,c! gc:a,1;g,g!;b,2;c,c!~hidden gc:a=1,g=g!,c=c! gc:g=g!,c=c! gc:a=1,g=g!,c=c! gc:1,g!,c! gc:a,1;g,g!;c,c!~seen gc:a=1,g=g!,b=2,h=3,c=c! gc:g=g!,b=2,h=3,c=c! gc:a=1,g=g!,b=2,h=3,c=c! gc:1,g!,2,3,c! gc:a,1;g,g!;b,2;h,3;c,c!~set gc:a=1,g=g!,b=6,c=c! gc:g=g!,b=6,c=c! gc:a=1,g=g!,b=6,c=c! gc:1,g!,6,c! gc:a,1;g,g!;b,6;c,c!~got gb:a=1,g=g!,b=b! gb:g=g!,b=b! gb:a=1,g=g!,b=b! gb:1,g!,b! gb:a,1;g,g!;b,b!~stop g:RangeError g:RangeError g:RangeError g:RangeError g:RangeError~A1gcCc!:a,c,g~B2:a=1,b=2,d=4,e=5~:TypeError~0:0=0!,length=2'"
}

// only a proxy lists its keys in an order like this
pub fn spread_of_a_proxy_that_lists_a_number_last_test() {
  assert run(
      "
  var t = Symbol('t'), log = [];
  var p = new Proxy({}, {
    ownKeys: () => [t, 'n', '1', 'm', '0'],
    getOwnPropertyDescriptor: (_, k) => { log.push(String(k)); return { value: 0, enumerable: k !== 'm', configurable: true }; },
    get: (_, k) => String(k) + log.length,
  });
  var told = (o) => JSON.stringify(o) + o[t];
  var { n, ...rest } = p;
  [told({ ...p }), told({ x: 1, n: 2, ...p }), told({ [t]: 1, n: 2, [1]: 3, ...p }), told(rest), log.length].join('~')
  ",
    )
    == "'{\"0\":\"09\",\"1\":\"17\",\"n\":\"n6\"}Symbol(t)5~{\"0\":\"014\",\"1\":\"112\",\"x\":1,\"n\":\"n11\"}Symbol(t)10~{\"0\":\"019\",\"1\":\"117\",\"n\":\"n16\"}Symbol(t)15~{\"0\":\"04\",\"1\":\"12\"}Symbol(t)1~19'"
}
