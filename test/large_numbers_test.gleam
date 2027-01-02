//// The playground's VM has no integers for these, so each of them ended the program there

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn numbers_larger_than_integers_can_be_test() {
  assert run(
      "var x = 1e300, list = [1, 2, 3], bytes = new Uint8Array(2), view = new DataView(new ArrayBuffer(4));
       bytes[0] = x; bytes[1] = -Number.MAX_VALUE; view.setInt32(0, x); list[x] = 'far';
       [x | 0, ~x, -x >>> 1, x & x, (2 ** 83 + 2 ** 31) >>> 0, 2 ** 84 | 0, (-2) ** x, (-2) ** -x, (-0) ** -x, (-2) ** 0.5,
        'abc'.slice(0, x), 'abc'.charAt(x) + '.', 'abc'.at(-x), 'abc'.charAt(2 ** 40), 'abc'.indexOf('c', x), list.slice(-x), list.at(x),
        Object.keys(list).pop(), list[x], Number.isInteger(x), Number.isSafeInteger(x), x > 10n, 10n < -x, 10n == x,
        +new Date(x), String.fromCharCode(x).length, bytes, view.getInt32(0), String(BigInt(x)).length].join()",
    )
    == "'0,-1,0,0,2147483648,0,Infinity,0,Infinity,NaN,abc,.,,,-1,1,2,3,,1e+300,far,true,false,true,false,false,NaN,1,0,0,0,301'"
}
