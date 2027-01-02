// formatters made from a locale and options are kept, as long as reading the
// options again would give the same

import arc/engine.{type Engine, Returned}
import arc/host_hooks.{HostHooks}
import arc/time_zone
import arc/zoneinfo
import gleam/list
import gleam/option.{Some}

fn eval_in(eng: Engine(host), source: String) -> #(String, Engine(host)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn eval(source: String) -> String {
  eval_in(engine.new(), source).0
}

// what the source gives, and how many formatters it leaves behind
fn kept_after(source: String) -> #(String, Int) {
  let #(text, eng) = eval_in(engine.new(), source)
  #(text, list.length(engine.agent(eng).store.meta.formatters.made))
}

pub fn same_options_make_one_formatter_test() {
  assert kept_after(
      "var n = 1234.5, o = { style: 'currency', currency: 'USD' }, out = [];
       for (let i = 0; i < 3; i++) out.push(n.toLocaleString('en-US', o), n.toLocaleString(['en-US'], { style: 'currency', currency: 'USD' }));
       out.push(new Intl.NumberFormat('en-US', o).format(n)); [...new Set(out)].join()",
    )
    == #("'$1,234.50'", 1)
}

pub fn each_use_has_its_own_test() {
  assert kept_after(
      "var d = new Date(0), o = {}; [d.toLocaleDateString('de', o), d.toLocaleTimeString('de', o), d.toLocaleString('de', o), new Intl.DateTimeFormat('de', o).format(d), (5).toLocaleString('de', o)].join(' | ')",
    )
    == #("'1.1.1970 | 00:00:00 | 1.1.1970, 00:00:00 | 1.1.1970 | 5'", 5)
}

pub fn changed_options_are_read_again_test() {
  assert eval(
      "var o = { minimumFractionDigits: 1 }, out = [(5).toLocaleString('en', o)];
       o.minimumFractionDigits = 2; out.push((5).toLocaleString('en', o));
       o.style = 'percent'; out.push((5).toLocaleString('en', o)); out.push((5).toLocaleString('de', o)); out.join(' | ')",
    )
    == "'5.0 | 5.00 | 500.00% | 500,00%'"
}

pub fn options_that_run_code_run_it_each_time_test() {
  assert kept_after(
      "var ran = 0;
       var getter = { get style() { ran++; return 'percent' } };
       var text = { style: { toString() { ran++; return 'percent' } } };
       var proxy = new Proxy({ style: 'percent' }, { get(t, k) { if (k === 'style') ran++; return t[k] } });
       var locales = { length: 1, get 0() { ran++; return 'en' } };
       for (const o of [getter, text, proxy]) for (let i = 0; i < 2; i++) (5).toLocaleString('en', o);
       for (let i = 0; i < 2; i++) (5).toLocaleString(locales);
       ran",
    )
    == #("8", 0)
}

pub fn inherited_options_test() {
  assert eval(
      "var out = [(5).toLocaleString('en', {})], ran = 0;
       Object.prototype.style = 'percent'; out.push((5).toLocaleString('en', {}));
       Object.defineProperty(Object.prototype, 'style', { get() { ran++; return 'decimal' }, configurable: true });
       out.push((5).toLocaleString('en', {}), (5).toLocaleString('en', {}));
       delete Object.prototype.style; out.push((5).toLocaleString('en', {}), ran);
       class Options { get style() { ran++; return 'percent' } }
       out.push((5).toLocaleString('en', new Options), (5).toLocaleString('en', new Options), ran); out.join(' | ')",
    )
    == "'5 | 500% | 5 | 5 | 5 | 2 | 500% | 500% | 4'"
}

pub fn wrong_options_throw_each_time_test() {
  assert kept_after(
      "var out = [];
       for (let i = 0; i < 2; i++) for (const [l, o] of [['en', { style: 'no' }], ['e', undefined], ['en', null], [null, {}]])
         try { out.push((5).toLocaleString(l, o)) } catch (e) { out.push(e.name) }
       out.join()",
    )
    == #(
      "'RangeError,RangeError,TypeError,TypeError,RangeError,RangeError,TypeError,TypeError'",
      0,
    )
}

pub fn only_a_few_are_kept_test() {
  assert kept_after(
      "for (let i = 0; i < 20; i++) (5).toLocaleString('en', { minimumFractionDigits: i }); (5).toLocaleString('en', { minimumFractionDigits: 1 })",
    )
    == #("'5.0'", 8)
  assert kept_after(
      "var long = 'en-u-nu-' + 'latn-'.repeat(20) + 'latn'; try { (5).toLocaleString(long) } catch (e) { } 1",
    )
    == #("1", 0)
}

pub fn zone_of_the_host_test() {
  let assert Some(new_york) = zoneinfo.time_zone_named("America/New_York")
  let source = "new Date(0).toLocaleString('de', { hour: 'numeric' })"
  let in_zone = fn(eng, time_zone) {
    engine.with_host_hooks(eng, HostHooks(..engine.host_hooks(eng), time_zone:))
    |> eval_in(source)
  }
  let #(text, eng) = in_zone(engine.new(), new_york)
  assert text == "'19 Uhr'"
  let #(text, _) = in_zone(eng, time_zone.utc_time_zone())
  assert text == "'00 Uhr'"
}

pub fn digits_and_groups_test() {
  assert eval(
      "[0, -0, 7, 1000, 12345, -1234567, 1e21, 2 ** 53, 0.5, 1234.5678, 1e-7, 99999.9996].map(n => n.toLocaleString()).join(' | ')",
    )
    == "'0 | -0 | 7 | 1,000 | 12,345 | -1,234,567 | 1,000,000,000,000,000,000,000 | 9,007,199,254,740,992 | 0.5 | 1,234.568 | 0 | 100,000'"
  assert eval(
      "[1000, 12345, 123456789.5].map(n => n.toLocaleString('en-IN')).concat((12345678901234567890n).toLocaleString('de'), (-1n).toLocaleString(), 1234.5.toLocaleString('en', { minimumIntegerDigits: 6, minimumFractionDigits: 4 })).join(' | ')",
    )
    == "'1,000 | 12,345 | 12,34,56,789.5 | 12.345.678.901.234.567.890 | -1 | 001,234.5000'"
}
