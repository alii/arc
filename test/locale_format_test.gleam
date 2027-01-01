// numbers and dates written for a locale. The expectations are what Node prints

import arc/engine.{Returned}

fn eval_string(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn numbers_test() {
  assert eval_string(
      "[0, -0, 1, -1, 12, 999, 1000, -1234.5678, 1234567.891, 0.0004, 0.0005, 1e21, 5e-324, NaN, -Infinity,
        12345678901234567890n, -100n, 0n].map(v => v.toLocaleString()).join(' ')",
    )
    == "'0 -0 1 -1 12 999 1,000 -1,234.568 1,234,567.891 0 0.001 1,000,000,000,000,000,000,000 0 NaN -∞ 12,345,678,901,234,567,890 -100 0'"
}

pub fn rounding_test() {
  assert eval_string(
      "['ceil', 'floor', 'expand', 'trunc', 'halfCeil', 'halfFloor', 'halfExpand', 'halfTrunc', 'halfEven'].map(roundingMode =>
         [2.5, 3.5, -2.5, 2.51, 0.5, 0.05, 9.5, 10].map(v =>
           v.toLocaleString('en-US', { roundingMode, maximumFractionDigits: 0 })).join()).join(' ')",
    )
    == "'3,4,-2,3,1,1,10,10 2,3,-3,2,0,0,9,10 3,4,-3,3,1,1,10,10 2,3,-2,2,0,0,9,10 3,4,-2,3,1,0,10,10 2,3,-3,3,0,0,9,10 3,4,-3,3,1,0,10,10 2,3,-2,3,0,0,9,10 2,4,-2,3,0,0,10,10'"
}

pub fn digits_test() {
  assert eval_string(
      "var f = (v, o) => new Intl.NumberFormat('en-US', o).format(v);
       [f(5, { minimumIntegerDigits: 4 }), f(5, { minimumFractionDigits: 2 }), f(5.10, { minimumFractionDigits: 1 }),
        f(123456, { maximumSignificantDigits: 2 }), f(0.00123, { minimumSignificantDigits: 5 }),
        f(5, { minimumFractionDigits: 2, trailingZeroDisplay: 'stripIfInteger' }),
        f(1.23, { minimumFractionDigits: 2, maximumFractionDigits: 2, roundingIncrement: 5 }),
        f(0, { signDisplay: 'exceptZero' }), f(-0.0001, { signDisplay: 'negative' }),
        f(1234.5, { style: 'currency', currency: 'USD' }), f(-0.256, { style: 'percent' }),
        f(1234567, { notation: 'compact' }), f(1234567, { notation: 'scientific' }),
        f(12345, { useGrouping: false }), f('123456789012345678901.5'), f(1234567.5, { useGrouping: 'min2' })].join(' ')",
    )
    == "'0,005 5.00 5.1 120,000 0.0012300 5 1.25 0 0 $1,234.50 -26% 1.2M 1.235E6 12345 123,456,789,012,345,678,901.5 1,234,567.5'"
}

pub fn locales_test() {
  assert eval_string(
      "var v = 1234567.891, d = new Date(Date.UTC(2024, 0, 15, 12));
       [v.toLocaleString('de'), v.toLocaleString('en-IN'), v.toLocaleString('en-us'), v.toLocaleString(['xx', 'nl']),
        v.toLocaleString('en-u-nu-thai'), Intl.getCanonicalLocales(['EN-us', 'iw', 'zh-hant-tw']).join(),
        d.toLocaleDateString(), d.toLocaleDateString('en-US', { month: 'short', day: 'numeric' }),
        new Intl.NumberFormat('de-AT').resolvedOptions().locale].join(' ')",
    )
    == "'1.234.567,891 12,34,567.891 1,234,567.891 1.234.567,891 ๑,๒๓๔,๕๖๗.๘๙๑ en-US,he,zh-Hant-TW 1/15/2024 Jan 15 de-AT'"
}
