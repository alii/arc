// What typed arrays and buffers do with a run of their elements: slice, subarray, set,
// fill and copyWithin. What each program gives is what Node gives

import arc/engine.{Returned}

fn run(body: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(eng, "(() => {" <> body <> "})()")
  engine.inspect(eng, value)
}

pub fn a_run_of_elements_copied_test() {
  assert run(
      "const u8 = Uint8Array.from({ length: 10 }, (_, i) => i), f64 = new Float64Array([1.5, 2.5, 3.5]);
       const show = a => a.constructor.name + a.byteOffset + '/' + a.buffer.byteLength + ':' + a.join('');
       return [u8.slice(), u8.slice(3, 6), u8.slice(-3), u8.slice(5, 2), u8.slice('1', null), u8.slice(-Infinity, 2.9), u8.slice({}, 2), u8.subarray(4, 7), u8.subarray(-2), u8.subarray(99), u8.subarray([], [3]), f64.slice(1), f64.subarray(1, 2), u8.subarray(3).subarray(1).slice(1, 3)].map(show).join(' ');",
    )
    == "'Uint8Array0/10:0123456789 Uint8Array0/3:345 Uint8Array0/3:789 Uint8Array0/0: Uint8Array0/0: Uint8Array0/2:01 Uint8Array0/2:01 Uint8Array4/10:456 Uint8Array8/10:89 Uint8Array10/10: Uint8Array0/10:012 Float64Array0/16:2.53.5 Float64Array8/24:2.5 Uint8Array0/2:56'"
}

pub fn elements_set_from_another_array_test() {
  assert run(
      "const set = (kind, ...args) => { const a = new kind(5); try { a.set(...args); return a.join(); } catch (e) { return e.name; } };
       const same = new Uint8Array([1, 2, 3, 4, 5]); same.set(same.subarray(0, 4), 1);
       return [set(Uint8Array, [300, 2.9, -1], 1), set(Uint8ClampedArray, new Int16Array([300, -5]), 3), set(Int8Array, new Float64Array([1.5, NaN, 200])), set(Uint8Array, [, '7', null, true]), set(Uint8Array, [], 5), set(Uint8Array, [], 6), set(Uint8Array, [1, 2], 4), set(Uint8Array, [1], -1), set(Uint8Array, [1n]), set(Uint8Array, new BigInt64Array(1)), set(Uint8Array, [1, 2], {}), set(BigInt64Array, [3n], 1), set(BigInt64Array, new BigInt64Array([4n, 5n]), 3), set(Uint8Array, { length: 2, 0: 8, 1: 9 }), same.join()].join(' ');",
    )
    == "'0,44,2,255,0 0,0,0,255,0 1,0,-56,0,0 0,7,0,1,0 0,0,0,0,0 RangeError RangeError RangeError TypeError TypeError 1,2,0,0,0 0,3,0,0,0 0,0,0,4,5 8,9,0,0,0 1,1,2,3,4'"
}

pub fn elements_filled_and_moved_test() {
  assert run(
      "const of = () => Int16Array.from({ length: 6 }, (_, i) => i);
       return [of().fill(70000), of().fill(-1, 2), of().fill(NaN, -3, -1), of().fill('8', '4'), of().fill(7, {}, 2), of().copyWithin(0, 3), of().copyWithin(2, 0), of().copyWithin(-2, 1, 4), of().copyWithin(9), of().copyWithin({}, 4), new Uint8Array(new ArrayBuffer(8), 2, 3).fill(5)].map(a => a.join('')).join(' ') + [...new Uint8Array(new Uint8Array(6).subarray(2, 4).fill(3).buffer)].join('');",
    )
    == "'446444644464446444644464 01-1-1-1-1 012005 012388 772345 345345 010123 012312 012345 452345 555003300'"
}

pub fn a_changed_class_makes_the_copy_test() {
  assert run(
      "class Own extends Uint8Array {}
       const names = a => [a.slice(1), a.subarray(1)].map(r => r.constructor === undefined ? 'none' : r.constructor.name + r.length + (r instanceof Own)).join();
       const own = new Uint8Array(3); own.constructor = Float32Array;
       const out = [names(new Own(3)), (() => { try { return own.slice(1).constructor.name; } catch (e) { return e.name; } })()];
       const TypedArray = Object.getPrototypeOf(Uint8Array), species = Object.getOwnPropertyDescriptor(TypedArray, Symbol.species);
       Object.defineProperty(TypedArray, Symbol.species, { get() { return Own; }, configurable: true });
       out.push(names(new Uint8Array(3))); Object.defineProperty(TypedArray, Symbol.species, species);
       Object.defineProperty(Uint8Array, Symbol.species, { value: Own, configurable: true }); out.push(names(new Uint8Array(3))); delete Uint8Array[Symbol.species];
       Uint8Array.prototype.constructor = Own; out.push(names(new Uint8Array(3))); Uint8Array.prototype.constructor = Uint8Array;
       out.push(names(new Uint8Array(3)));
       class Buf extends ArrayBuffer {}
       ArrayBuffer.prototype.constructor = Buf; out.push(new ArrayBuffer(4).slice(1) instanceof Buf); ArrayBuffer.prototype.constructor = ArrayBuffer;
       out.push(new ArrayBuffer(4).slice(1) instanceof Buf, new Buf(4).slice(1) instanceof Buf);
       return out.join(' ');",
    )
    == "'Own2true,Own2true Float32Array Own2true,Own2true Own2true,Own2true Own2true,Own2true Uint8Array2false,Uint8Array2false true false true'"
}

pub fn a_buffer_sliced_test() {
  assert run(
      "const b = new Uint8Array([1, 2, 3, 4, 5]).buffer, all = x => [...new Uint8Array(x)].join('');
       const grown = new ArrayBuffer(4, { maxByteLength: 8 }); new Uint8Array(grown).fill(6);
       return [b.slice(), b.slice(1, 3), b.slice(-2), b.slice(4, 1), b.slice('2', {}), b.slice([3]), grown.slice(1)].map(all).join(' ') + [grown.slice(1).resizable, b.slice(1) === b];",
    )
    == "'12345 23 45   45 666false,false'"
}

pub fn views_of_a_buffer_that_shrinks_test() {
  assert run(
      "const b = new ArrayBuffer(8, { maxByteLength: 16 }), fixed = new Uint8Array(b, 2, 4), tracking = new Uint8Array(b, 2);
       fixed.set([1, 2, 3, 4]); const out = [fixed.slice(1).join(''), tracking.slice(1).join(''), tracking.subarray(1).join('')];
       const tries = [a => a.slice(1).join(''), a => a.subarray(0).join(''), a => a.fill(9).join(''), a => a.copyWithin(0, 1).join(''), a => a.set([7]) + a.join('')];
       b.resize(4);
       for (const a of [fixed, tracking]) out.push(tries.map(f => { try { return f(a); } catch (e) { return e.name; } }).join());
       return out.join(' ');",
    )
    == "'234 23400 23400 TypeError,,TypeError,TypeError,TypeError 2,12,99,99,undefined79'"
}
