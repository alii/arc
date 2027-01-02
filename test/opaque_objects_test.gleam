import arc/engine.{type Engine, Returned}
import arc/host.{type Opaque, Untraced}
import arc/internal/tree_array.{type TreeArray}
import arc/internal/unsafe
import arc/rt/store as rt_store
import arc/rt/types.{type JsVal, mk_int, mk_object}
import gleam/int
import gleam/list
import gleam/option.{type Option, None}
import gleam/string

// an opaque object as an embedder makes it, under a global name
fn with_opaque(eng: Engine(Nil), name: String, cell: cell) -> Engine(Nil) {
  use ctx <- change(eng)
  let #(made, agent) = rt_store.cell_new(ctx.agent, unsafe.coerce(cell))
  host.define_global(host.Context(..ctx, agent:), name, mk_object(made))
}

fn change(
  eng: Engine(Nil),
  by: fn(host.Context(Nil)) -> host.Context(Nil),
) -> Engine(Nil) {
  let #(Nil, eng) = engine.with_context(eng, fn(ctx) { #(Nil, by(ctx)) })
  eng
}

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn point() -> #(Opaque(String), Option(Nil), Int, Int) {
  #(host.opaque_head("point"), None, 1, 2)
}

// what node 26.15.1 does with the objects of wasm
pub fn nothing_changes_an_opaque_object_test() {
  let eng = with_opaque(engine.new(), "p", point())
  let #(seen, eng) =
    run(
      eng,
      "
      'use strict';
      const key = 'x';
      const tries = {
        set: () => { p.x = 1; },
        computed: () => { p[key] = 1; },
        index: () => { p[0] = 1; },
        symbol: () => { p[Symbol.iterator] = 1; },
        add: () => { p.x += 1; },
        prototypeKey: () => { ({ __proto__: p }).x = 1; return 'fine'; },
        delete: () => delete p.x,
        deleteComputed: () => delete p[key],
        define: () => Object.defineProperty(p, 'x', { value: 1 }),
        reflectDefine: () => Reflect.defineProperty(p, 'x', { value: 1 }),
        reflectSet: () => Reflect.set(p, 'x', 1),
        reflectDelete: () => Reflect.deleteProperty(p, 'x'),
        assign: () => Object.assign(p, { x: 1 }),
        prototype: () => Object.setPrototypeOf(p, {}),
        reflectPrototype: () => Reflect.setPrototypeOf(p, {}),
        freeze: () => Object.freeze(p),
        seal: () => Object.seal(p),
        prevent: () => Object.preventExtensions(p),
        reflectPrevent: () => Reflect.preventExtensions(p),
        proxy: () => { new Proxy(p, {}).x = 1; },
        private: () => { class C extends function () { return p; } { #a = 1; } return new C(); },
      };
      const left = [];
      for (const name in tries) {
        let answer;
        try { answer = String(tries[name]()); } catch (error) { answer = error.name + ': ' + error.message; }
        if (answer !== 'TypeError: WebAssembly objects are opaque') left.push(name + ' ' + answer);
      }
      left.join()
      ",
    )
  assert seen == "'prototypeKey fine,reflectPrototype false'"
  let #(seen, _) =
    run(
      eng,
      "[
        typeof p, Object.getPrototypeOf(p), p.x, p[0], p?.toString, 'x' in p, Object.hasOwn(p, 'x'),
        Object.keys(p).length, Reflect.ownKeys(p).length, Object.isFrozen(p), Object.isExtensible(p),
        JSON.stringify(p), JSON.stringify([p, { p, a: 1 }]), JSON.stringify({ ...p }),
        Object.prototype.toString.call(p), new Map([[p, 'found']]).get(p), new WeakSet([p]).has(p), p === p,
      ].map(String).join(' ')",
    )
  assert seen
    == "'object null undefined undefined undefined false false 0 0 true false undefined [null,{\"a\":1}] {} [object Object] found true true'"
}

// makes an object that js itself knows only through a WeakRef
fn weak(eng: Engine(Nil), name: String) -> #(JsVal, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "
      globalThis.refs ??= {};
      (() => { const made = { name: '" <> name <> "' }; refs[made.name] = new WeakRef(made); return made; })()
    ")
  #(value, eng)
}

const litter = "for (let i = 0; i < 20000; i++) ({ i: { i } });"

fn left(eng: Engine(Nil)) -> #(String, Engine(Nil)) {
  // a full collection does nothing unless there was a small one since the last
  let #(_, eng) = run(eng, litter)
  run(
    engine.collect_garbage(eng),
    "Object.keys(refs).filter((name) => refs[name].deref()?.name === name).join()",
  )
}

pub fn an_opaque_object_keeps_what_it_holds_test() {
  let #(held, eng) = weak(engine.new(), "held")
  let #(listed, eng) = weak(eng, "listed")
  let #(loose, eng) = weak(eng, "loose")
  let many =
    tree_array.from_list(list.append(list.repeat(mk_int(0), 999), [listed]))
  let head = host.opaque_head(1)
  let eng =
    with_opaque(eng, "one", #(head, None, held, Untraced(loose)))
    |> with_opaque("other", #(head, None, 5, many))
  let #(seen, eng) = left(eng)
  assert seen == "'held,listed'"
  // a small collection finds what a new one holds too
  let #(newer, eng) = weak(eng, "newer")
  let eng =
    with_opaque(eng, "third", #(head, None, tree_array.set(3, newer, many)))
  let #(seen, eng) =
    run(eng, "other = 0;" <> litter <> "refs.newer.deref().name")
  assert seen == "'newer'"
  let #(seen, eng) = left(eng)
  assert seen == "'held,listed,newer'"
  let #(_, eng) = run(eng, "third = 0")
  let #(seen, eng) = left(eng)
  assert seen == "'held'"
  let #(_, eng) = run(eng, "one = 0")
  assert left(eng).0 == "''"
}

@external(erlang, "arc_tree_array_ffi", "set_list")
fn set_list(at: Int, values: List(Int), array: TreeArray(Int)) -> TreeArray(Int)

pub fn a_list_is_set_in_a_tree_array_as_one_by_one_test() {
  use size <- list.each([1, 15, 16, 17, 33, 300, 5000])
  let array =
    tree_array.from_list(list.index_map(list.repeat(1, size), int.add))
  use #(at, count) <- list.each([
    #(0, size),
    #(0, 1),
    #(size - 1, 1),
    #(size / 3, size / 2),
    #(int.min(15, size - 1), int.min(18, size - int.min(15, size - 1))),
  ])
  let values = list.index_map(list.repeat(0, count), fn(_, i) { -i - 1 })
  let one_by_one =
    list.index_fold(values, array, fn(array, value, i) {
      tree_array.set(at + i, value, array)
    })
  let at_once = set_list(at, values, array)
  assert tree_array.to_list(at_once) == tree_array.to_list(one_by_one)
    as string.inspect(#(size, at, count))
}
