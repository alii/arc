//// maps and sets with all kinds of keys, short text above all. What is expected is
//// what Node prints

import arc/engine.{Returned}

const program =
  "
const out = [];
function t(f) { try { out.push(JSON.stringify(f(), (k, v) => v === undefined ? 'U' : v !== v ? 'N' : Object.is(v, -0) ? '-0' : typeof v == 'symbol' ? String(v) : v)) } catch (e) { out.push(e.name) } }
const texts = ['', '0', 'a', '\\0', '\\x7f', '\\xff', '00', 'ab', '\\0a', 'a\\0', 'abc', 'abcd', 'abcde', 'abcdef', 'abcdefg', '\\x7f\\x7f\\x7f\\x7f\\x7f\\x7f\\x7f', '\\0\\0\\0\\0\\0\\0\\0', 'abcdefgh', 'abcdefghi', 'abcdefghij', '\\u00e9t\\u00e9', '1', '12', '-1', '1.5', 'NaN', 'null', 'true'];
const others = [0, -0, 1, -1, 12, 1.5, -9007199254740991, 9007199254740991, -9007199254740993, -1e18, -576460752303423000, -5e17, 1e300, NaN, Infinity, -Infinity, null, undefined, true, false, -1n, 97n, -576460752303423231n, Symbol.iterator];
const made = s => s.split('').join('').concat('');
const keys = [...texts, ...others];
const m = new Map(keys.map((k, i) => [k, i]));
t(() => m.size); t(() => keys.map(k => m.get(k))); t(() => texts.map(k => m.get(made(k)))); t(() => keys.map(k => m.has(k)));
const named = k => typeof k == 'bigint' ? k + 'n' : typeof k == 'string' ? '<' + k.replace(/[^ -~]/g, c => '#' + c.codePointAt(0)) + '>' : Object.is(k, -0) ? '-0' : String(k);
t(() => [...m.keys()].map(named)); t(() => [...m].map(([k, v]) => named(k) + v)); t(() => { const l = []; m.forEach((v, k) => l.push(named(k) + v)); return l });
t(() => { const l = []; for (const k of m.keys()) l.push(typeof k, k.length); return l }); t(() => { const i = m.entries(); i.next(); return i.next().value });
const s = new Set(keys);
t(() => s.size); t(() => [...s].map(named)); t(() => keys.map(k => s.has(k))); t(() => { const l = []; s.forEach((v, k) => l.push(named(k), v === k || v !== v)); return l }); t(() => [...s.entries()].map(([a, b]) => named(a) + named(b)));
t(() => { const c = new Set(s); for (const k of texts) c.delete(made(k)); return [...c].map(named) });
t(() => { const c = new Map(m); for (const k of texts) if (k.length % 2) c.delete(k); c.set('a', 'again'); c.set('zz', 1); return [...c].map(([k, v]) => named(k) + v) });
t(() => [...s.union(new Set(['zz', 'ab', 7]))].map(named)); t(() => [...s.intersection(new Set(['zz', 'ab', 'abcdefgh', 1]))]); t(() => [...s.difference(new Set(texts))].map(named)); t(() => [...new Set(['ab', 'zz']).symmetricDifference(new Set(['ab', 'y']))]); t(() => [new Set(['ab']).isSubsetOf(s), s.isSupersetOf(new Set(['ab', 'nope'])), s.isDisjointFrom(new Set(['q']))]);
t(() => [...Map.groupBy(['apple', 'avocado', 'bean'], w => w[0]).entries()]); t(() => Object.fromEntries(new Map([['a', 1], ['bcd', 2], ['5', 3]]))); t(() => Array.from(new Map([['a', 1]])));
t(() => { const c = new Map(); for (let i = 0; i < 300; i++) c.set('k' + i % 120, (c.get('k' + i % 120) ?? 0) + i); let n = 0; for (const [k, v] of c) n += k.length * v; for (let i = 0; i < 100; i++) c.delete('k' + i); return [c.size, n, [...c.keys()].join()] });
t(() => { const [a, b] = new Set(['x', 'yz']); const [[k, v]] = new Map([['key', 'value']]); return [a, b, k, v, Math.max(...new Set(['3', '12']))] });
out.join('\\n')
"

pub fn keys_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), program)
  assert engine.inspect(eng, value)
    == "'"
    <> "51\\n"
    <> "[0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,29,29,30,31,32,33,34,35,36,37,38,39,40,41,42,43,44,45,46,47,48,49,50,51]\\n"
    <> "[0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27]\\n"
    <> "[true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true]\\n"
    <> "[\"<>\",\"<0>\",\"<a>\",\"<#0>\",\"<#127>\",\"<#255>\",\"<00>\",\"<ab>\",\"<#0a>\",\"<a#0>\",\"<abc>\",\"<abcd>\",\"<abcde>\",\"<abcdef>\",\"<abcdefg>\",\"<#127#127#127#127#127#127#127>\",\"<#0#0#0#0#0#0#0>\",\"<abcdefgh>\",\"<abcdefghi>\",\"<abcdefghij>\",\"<#233t#233>\",\"<1>\",\"<12>\",\"<-1>\",\"<1.5>\",\"<NaN>\",\"<null>\",\"<true>\",\"0\",\"1\",\"-1\",\"12\",\"1.5\",\"-9007199254740991\",\"9007199254740991\",\"-9007199254740992\",\"-1000000000000000000\",\"-576460752303423000\",\"-500000000000000000\",\"1e+300\",\"NaN\",\"Infinity\",\"-Infinity\",\"null\",\"undefined\",\"true\",\"false\",\"-1n\",\"97n\",\"-576460752303423231n\",\"Symbol(Symbol.iterator)\"]\\n"
    <> "[\"<>0\",\"<0>1\",\"<a>2\",\"<#0>3\",\"<#127>4\",\"<#255>5\",\"<00>6\",\"<ab>7\",\"<#0a>8\",\"<a#0>9\",\"<abc>10\",\"<abcd>11\",\"<abcde>12\",\"<abcdef>13\",\"<abcdefg>14\",\"<#127#127#127#127#127#127#127>15\",\"<#0#0#0#0#0#0#0>16\",\"<abcdefgh>17\",\"<abcdefghi>18\",\"<abcdefghij>19\",\"<#233t#233>20\",\"<1>21\",\"<12>22\",\"<-1>23\",\"<1.5>24\",\"<NaN>25\",\"<null>26\",\"<true>27\",\"029\",\"130\",\"-131\",\"1232\",\"1.533\",\"-900719925474099134\",\"900719925474099135\",\"-900719925474099236\",\"-100000000000000000037\",\"-57646075230342300038\",\"-50000000000000000039\",\"1e+30040\",\"NaN41\",\"Infinity42\",\"-Infinity43\",\"null44\",\"undefined45\",\"true46\",\"false47\",\"-1n48\",\"97n49\",\"-576460752303423231n50\",\"Symbol(Symbol.iterator)51\"]\\n"
    <> "[\"<>0\",\"<0>1\",\"<a>2\",\"<#0>3\",\"<#127>4\",\"<#255>5\",\"<00>6\",\"<ab>7\",\"<#0a>8\",\"<a#0>9\",\"<abc>10\",\"<abcd>11\",\"<abcde>12\",\"<abcdef>13\",\"<abcdefg>14\",\"<#127#127#127#127#127#127#127>15\",\"<#0#0#0#0#0#0#0>16\",\"<abcdefgh>17\",\"<abcdefghi>18\",\"<abcdefghij>19\",\"<#233t#233>20\",\"<1>21\",\"<12>22\",\"<-1>23\",\"<1.5>24\",\"<NaN>25\",\"<null>26\",\"<true>27\",\"029\",\"130\",\"-131\",\"1232\",\"1.533\",\"-900719925474099134\",\"900719925474099135\",\"-900719925474099236\",\"-100000000000000000037\",\"-57646075230342300038\",\"-50000000000000000039\",\"1e+30040\",\"NaN41\",\"Infinity42\",\"-Infinity43\",\"null44\",\"undefined45\",\"true46\",\"false47\",\"-1n48\",\"97n49\",\"-576460752303423231n50\",\"Symbol(Symbol.iterator)51\"]\\n"
    <> "TypeError\\n"
    <> "[\"0\",1]\\n"
    <> "51\\n"
    <> "[\"<>\",\"<0>\",\"<a>\",\"<#0>\",\"<#127>\",\"<#255>\",\"<00>\",\"<ab>\",\"<#0a>\",\"<a#0>\",\"<abc>\",\"<abcd>\",\"<abcde>\",\"<abcdef>\",\"<abcdefg>\",\"<#127#127#127#127#127#127#127>\",\"<#0#0#0#0#0#0#0>\",\"<abcdefgh>\",\"<abcdefghi>\",\"<abcdefghij>\",\"<#233t#233>\",\"<1>\",\"<12>\",\"<-1>\",\"<1.5>\",\"<NaN>\",\"<null>\",\"<true>\",\"0\",\"1\",\"-1\",\"12\",\"1.5\",\"-9007199254740991\",\"9007199254740991\",\"-9007199254740992\",\"-1000000000000000000\",\"-576460752303423000\",\"-500000000000000000\",\"1e+300\",\"NaN\",\"Infinity\",\"-Infinity\",\"null\",\"undefined\",\"true\",\"false\",\"-1n\",\"97n\",\"-576460752303423231n\",\"Symbol(Symbol.iterator)\"]\\n"
    <> "[true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true]\\n"
    <> "[\"<>\",true,\"<0>\",true,\"<a>\",true,\"<#0>\",true,\"<#127>\",true,\"<#255>\",true,\"<00>\",true,\"<ab>\",true,\"<#0a>\",true,\"<a#0>\",true,\"<abc>\",true,\"<abcd>\",true,\"<abcde>\",true,\"<abcdef>\",true,\"<abcdefg>\",true,\"<#127#127#127#127#127#127#127>\",true,\"<#0#0#0#0#0#0#0>\",true,\"<abcdefgh>\",true,\"<abcdefghi>\",true,\"<abcdefghij>\",true,\"<#233t#233>\",true,\"<1>\",true,\"<12>\",true,\"<-1>\",true,\"<1.5>\",true,\"<NaN>\",true,\"<null>\",true,\"<true>\",true,\"0\",true,\"1\",true,\"-1\",true,\"12\",true,\"1.5\",true,\"-9007199254740991\",true,\"9007199254740991\",true,\"-9007199254740992\",true,\"-1000000000000000000\",true,\"-576460752303423000\",true,\"-500000000000000000\",true,\"1e+300\",true,\"NaN\",true,\"Infinity\",true,\"-Infinity\",true,\"null\",true,\"undefined\",true,\"true\",true,\"false\",true,\"-1n\",true,\"97n\",true,\"-576460752303423231n\",true,\"Symbol(Symbol.iterator)\",true]\\n"
    <> "[\"<><>\",\"<0><0>\",\"<a><a>\",\"<#0><#0>\",\"<#127><#127>\",\"<#255><#255>\",\"<00><00>\",\"<ab><ab>\",\"<#0a><#0a>\",\"<a#0><a#0>\",\"<abc><abc>\",\"<abcd><abcd>\",\"<abcde><abcde>\",\"<abcdef><abcdef>\",\"<abcdefg><abcdefg>\",\"<#127#127#127#127#127#127#127><#127#127#127#127#127#127#127>\",\"<#0#0#0#0#0#0#0><#0#0#0#0#0#0#0>\",\"<abcdefgh><abcdefgh>\",\"<abcdefghi><abcdefghi>\",\"<abcdefghij><abcdefghij>\",\"<#233t#233><#233t#233>\",\"<1><1>\",\"<12><12>\",\"<-1><-1>\",\"<1.5><1.5>\",\"<NaN><NaN>\",\"<null><null>\",\"<true><true>\",\"00\",\"11\",\"-1-1\",\"1212\",\"1.51.5\",\"-9007199254740991-9007199254740991\",\"90071992547409919007199254740991\",\"-9007199254740992-9007199254740992\",\"-1000000000000000000-1000000000000000000\",\"-576460752303423000-576460752303423000\",\"-500000000000000000-500000000000000000\",\"1e+3001e+300\",\"NaNNaN\",\"InfinityInfinity\",\"-Infinity-Infinity\",\"nullnull\",\"undefinedundefined\",\"truetrue\",\"falsefalse\",\"-1n-1n\",\"97n97n\",\"-576460752303423231n-576460752303423231n\",\"Symbol(Symbol.iterator)Symbol(Symbol.iterator)\"]\\n"
    <> "[\"0\",\"1\",\"-1\",\"12\",\"1.5\",\"-9007199254740991\",\"9007199254740991\",\"-9007199254740992\",\"-1000000000000000000\",\"-576460752303423000\",\"-500000000000000000\",\"1e+300\",\"NaN\",\"Infinity\",\"-Infinity\",\"null\",\"undefined\",\"true\",\"false\",\"-1n\",\"97n\",\"-576460752303423231n\",\"Symbol(Symbol.iterator)\"]\\n"
    <> "[\"<>0\",\"<00>6\",\"<ab>7\",\"<#0a>8\",\"<a#0>9\",\"<abcd>11\",\"<abcdef>13\",\"<abcdefgh>17\",\"<abcdefghij>19\",\"<12>22\",\"<-1>23\",\"<null>26\",\"<true>27\",\"029\",\"130\",\"-131\",\"1232\",\"1.533\",\"-900719925474099134\",\"900719925474099135\",\"-900719925474099236\",\"-100000000000000000037\",\"-57646075230342300038\",\"-50000000000000000039\",\"1e+30040\",\"NaN41\",\"Infinity42\",\"-Infinity43\",\"null44\",\"undefined45\",\"true46\",\"false47\",\"-1n48\",\"97n49\",\"-576460752303423231n50\",\"Symbol(Symbol.iterator)51\",\"<a>again\",\"<zz>1\"]\\n"
    <> "[\"<>\",\"<0>\",\"<a>\",\"<#0>\",\"<#127>\",\"<#255>\",\"<00>\",\"<ab>\",\"<#0a>\",\"<a#0>\",\"<abc>\",\"<abcd>\",\"<abcde>\",\"<abcdef>\",\"<abcdefg>\",\"<#127#127#127#127#127#127#127>\",\"<#0#0#0#0#0#0#0>\",\"<abcdefgh>\",\"<abcdefghi>\",\"<abcdefghij>\",\"<#233t#233>\",\"<1>\",\"<12>\",\"<-1>\",\"<1.5>\",\"<NaN>\",\"<null>\",\"<true>\",\"0\",\"1\",\"-1\",\"12\",\"1.5\",\"-9007199254740991\",\"9007199254740991\",\"-9007199254740992\",\"-1000000000000000000\",\"-576460752303423000\",\"-500000000000000000\",\"1e+300\",\"NaN\",\"Infinity\",\"-Infinity\",\"null\",\"undefined\",\"true\",\"false\",\"-1n\",\"97n\",\"-576460752303423231n\",\"Symbol(Symbol.iterator)\",\"<zz>\",\"7\"]\\n"
    <> "[\"ab\",\"abcdefgh\",1]\\n"
    <> "[\"0\",\"1\",\"-1\",\"12\",\"1.5\",\"-9007199254740991\",\"9007199254740991\",\"-9007199254740992\",\"-1000000000000000000\",\"-576460752303423000\",\"-500000000000000000\",\"1e+300\",\"NaN\",\"Infinity\",\"-Infinity\",\"null\",\"undefined\",\"true\",\"false\",\"-1n\",\"97n\",\"-576460752303423231n\",\"Symbol(Symbol.iterator)\"]\\n"
    <> "[\"zz\",\"y\"]\\n"
    <> "[true,false,true]\\n"
    <> "[[\"a\",[\"apple\",\"avocado\"]],[\"b\",[\"bean\"]]]\\n"
    <> "{\"5\":3,\"a\":1,\"bcd\":2}\\n"
    <> "[[\"a\",1]]\\n"
    <> "[20,137595,\"k100,k101,k102,k103,k104,k105,k106,k107,k108,k109,k110,k111,k112,k113,k114,k115,k116,k117,k118,k119\"]\\n"
    <> "[\"x\",\"yz\",\"key\",\"value\",12]"
    <> "'"
}
