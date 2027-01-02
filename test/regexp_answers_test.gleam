// regexes that pcre, which most of them run on, reads otherwise than javascript. The
// answers are the ones that the spec gives, and node

import arc/engine.{Returned}
import gleam/string

fn answers(regexes: List(String)) -> String {
  let source =
    "["
    <> string.join(regexes, ", ")
    <> "].map(x => JSON.stringify(x)).join(' ')"
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn a_group_that_an_iteration_goes_past_has_no_capture_test() {
  assert answers([
      "/(?:(a)|b)*/.exec(\"ab\")",
      "/(?:(a)|(b))+/.exec(\"ab\")",
      "/(z)((a+)?(b+)?(c))*/.exec(\"zaacbbbcac\")",
      "/(?:(\\w)=|\\w)+/.exec(\"k=v\")",
      "/(?:(a)|(b)|(c))*?$/.exec(\"abc\")",
      "/<(\\w+)(?:\\s+(\\w+)(?:=\"([^\"]*)\")?)*>/.exec(\"<a b=\\\"c\\\" d>\")",
      "/(?:(a)|b){2}c/.exec(\"abc\")",
      "/(?:(?=(a))|b)+a/.exec(\"bba\")",
    ])
    == "'[\"ab\",null] [\"ab\",null,\"b\"] [\"zaacbbbcac\",\"z\",\"ac\",\"a\",null,\"c\"] [\"k=v\",null] [\"abc\",null,null,\"c\"] [\"<a b=\\\\\"c\\\\\" d>\",\"a\",\"d\",null] [\"abc\",null] [\"bba\",null]'"
}

pub fn an_iteration_that_takes_nothing_does_not_count_test() {
  assert answers([
      "/(a*)*/.exec(\"b\")",
      "/(a*)*/.exec(\"aaa\")",
      "/(a*)?/.exec(\"b\")",
      "/(|a)*/.exec(\"aaa\")",
      "/(|a)+/.exec(\"aaa\")",
      "/(a|)+/.exec(\"aaa\")",
      "/(?:|a)*/.exec(\"aaa\")",
      "/(?:(?=(a)))?a/.exec(\"ab\")",
      "/(?:a*?)*?$/.exec(\"aab\")",
      "/(a*?)+?b/.exec(\"aab\")",
      "/(?:(x*)*){2,3}y/.exec(\"xxy\")",
      "/(?:\\s*|\\/\\/.*\\n)*x/.exec(\"// a\\nx\")",
      "/(?:a?){3}(b*){1,2}/.exec(\"aabb\")",
    ])
    == "'[\"\",null] [\"aaa\",\"aaa\"] [\"\",null] [\"aaa\",\"a\"] [\"aaa\",\"a\"] [\"aaa\",\"a\"] [\"aaa\"] [\"a\",null] [\"\"] [\"aab\",\"a\"] [\"xxy\",null] [\"// a\\\\nx\"] [\"aabb\",\"bb\"]'"
}

pub fn a_backreference_without_a_capture_matches_nothing_test() {
  assert answers([
      "/^([\"'])?(.*?)\\1$/.exec(\"abc\")",
      "/^([\"'])?(.*?)\\1$/.exec(\"\\\"abc\\\"\")",
      "/\\1(a)/.exec(\"aa\")",
      "/(a\\1)+/.exec(\"aaa\")",
      "/(a){0}b\\1/.exec(\"ab\")",
      "/(?!(a))\\1b/.exec(\"ab\")",
      "/(.*?)a(?!(a+)b\\2c)\\2(.*)/.exec(\"baaabaac\")",
      "/(?:(x)|(y)|z)+\\1/.exec(\"xzx\")",
      "/(?:(a)b)*\\1/.exec(\"abab\")",
      "/(a*)+\\1/.exec(\"aaaa\")",
      "/^(?:(\\d+)x)?\\s*(\\w+)\\1$/.exec(\"abc\")",
      "/\\k<n>(?<n>a)/.exec(\"a\")",
      "/(é)?ß\\1/i.exec(\"\\u00c9\\u00df\\u00e9\")",
    ])
    == "'[\"abc\",null,\"abc\"] [\"\\\\\"abc\\\\\"\",\"\\\\\"\",\"abc\"] [\"a\",\"a\"] [\"aaa\",\"a\"] [\"b\",null] [\"b\",null] [\"baaabaac\",\"ba\",null,\"abaac\"] [\"xz\",null,null] [\"aba\",\"a\"] [\"aaaa\",\"a\"] [\"abc\",null,\"abc\"] [\"a\",\"a\"] [\"Éßé\",\"É\"]'"
}

pub fn a_lookbehind_goes_from_right_to_left_test() {
  assert answers([
      "/(?<=(\\d+)(\\d+))$/.exec(\"1053\")",
      "/(?<=\\1(.))x/.exec(\"aax\")",
      "/(?<=(.)\\1)b/i.exec(\"AaBb\")",
      "/(?<=([ab]+)([bc]+))$/.exec(\"abc\")",
      "/(?<=(\\w){3})f/.exec(\"abcdef\")",
      "/(?<=a(?=([^a]{2})d)\\w{3})\\w/.exec(\"abcdcdbacdef\")",
      "/(?<!(^|[ab]))\\w{2}/.exec(\"abcdef\")",
      "/(?<=(?:(a)|b)+)c/.exec(\"xabac\")",
    ])
    == "'[\"\",\"1\",\"053\"] [\"x\",\"a\"] [\"B\",\"a\"] [\"\",\"a\",\"bc\"] [\"f\",\"c\"] [\"c\",\"bc\"] [\"de\",null] [\"c\",\"a\"]'"
}

pub fn a_lookbehind_can_be_of_any_length_test() {
  assert answers([
      "/(?<=a|bc+)d/.exec(\"bcccd\")",
      "/(?<=\\$\\s*)\\d+/.exec(\"a $  42\")",
      "/(?<!\\\\(?:\\\\\\\\)*)\"/.exec(\"\\\\\\\"a\\\"\")",
      "/(?<!abc*)d/.exec(\"abd\")",
      "/(?<=é+)x/.exec(\"\\u00e9\\u00e9x\")",
      "/(?<=😀+)x/u.exec(\"\\ud83d\\ude00\\ud83d\\ude00x\")",
    ])
    == "'[\"d\"] [\"42\"] [\"\\\\\"\"] null [\"x\"] [\"x\"]'"
}

pub fn a_loop_can_go_round_more_often_than_pcre_lets_it_test() {
  assert answers([
      "/a{0,70000}b/.exec(\"aab\")",
      "/(?:ab){1,70000}?c/.exec(\"ababc\")",
    ])
    == "'[\"aab\"] [\"ababc\"]'"
}

pub fn letters_that_mean_nothing_after_a_backslash_test() {
  assert answers([
      "/\\Q.\\E/.exec(\"Q.E\")",
      "/[\\E]/.exec(\"E\")",
      "/\\p{L}/.exec(\"p{L}\")",
      "/\\k<n>/.exec(\"k<n>\")",
      "/\\x4/.exec(\"x4\")",
      "/\\xg/.exec(\"xg\")",
      "/\\i\\y\\T/.exec(\"iyT\")",
      "/[\\B]/.exec(\"B\")",
      "/[+-\\E]+/.exec(\".0E\")",
      "/\\u{2}/.exec(\"uu\")",
    ])
    == "'[\"Q.E\"] [\"E\"] [\"p{L}\"] [\"k<n>\"] [\"x4\"] [\"xg\"] [\"iyT\"] [\"B\"] [\".0E\"] [\"uu\"]'"
}

pub fn a_control_letter_or_a_backslash_test() {
  assert answers([
      "/\\ca/.exec(\"\\u0001\")",
      "/\\c1/.exec(\"\\\\c1\")",
      "/[\\c1]/.exec(\"\\u0011\")",
      "/[\\c*]+/.exec(\"*c\\\\\")",
      "/\\c/.exec(\"\\\\c\")",
    ])
    == "'[\"\\\\u0001\"] [\"\\\\\\\\c1\"] [\"\\\\u0011\"] [\"*c\\\\\\\\\"] [\"\\\\\\\\c\"]'"
}

pub fn octal_escapes_test() {
  assert answers([
      "/\\1/.exec(\"\\u0001\")",
      "/\\12(a)/.exec(\"\\na\")",
      "/(a)\\2/.exec(\"a\\u0002\")",
      "/\\8(a)\\9/.exec(\"8a9\")",
      "/\\0001/.exec(\"\\u00001\")",
      "/\\400/.exec(\" 0\")",
      "/[\\8\\101]+/.exec(\"A8\")",
    ])
    == "'[\"\\\\u0001\"] [\"\\\\na\",\"a\"] [\"a\\\\u0002\",\"a\"] [\"8a9\",\"a\"] [\"\\\\u00001\"] [\" 0\"] [\"A8\"]'"
}

pub fn braces_that_are_not_a_loop_test() {
  assert answers([
      "/a{,2}/.exec(\"a{,2}\")",
      "/a{ 1}/.exec(\"a{ 1}\")",
      "/a{1, 2}/.exec(\"a{1, 2}\")",
      "/a{/.exec(\"a{\")",
      "/a{2/.exec(\"a{2\")",
    ])
    == "'[\"a{,2}\"] [\"a{ 1}\"] [\"a{1, 2}\"] [\"a{\"] [\"a{2\"]'"
}

pub fn a_bracket_in_a_class_test() {
  assert answers([
      "/[[:alpha:]]/.exec(\"1a]\")",
      "/[[.a.]]/.exec(\".]\")",
      "/[a[=b=]+c]/.exec(\"=cc]\")",
      "/[!-[:]+/.exec(\"A:[\")",
    ])
    == "'[\"a]\"] [\".]\"] null [\"A:[\"]'"
}

pub fn case_past_ascii_without_u_test() {
  assert answers([
      "/k/i.exec(\"\\u212a\")",
      "/[a-z]/i.exec(\"\\u017f\")",
      "/[^k]/i.exec(\"\\u212a\")",
      "/k/iu.exec(\"\\u212a\")",
      "/(s)\\1/i.exec(\"s\\u017f\")",
      "/é/i.exec(\"\\u00c9\")",
    ])
    == "'null null [\"K\"] [\"K\"] null [\"É\"]'"
}

pub fn what_is_a_syntax_error_in_a_class_with_v_test() {
  assert answers([
      "['[a&&bc]','[ab&&c]','[a&&b--c]','[a&&&b]','[!!]','[a-\\\\d]','[z-a]','[\\\\1]','[\\\\i]','[^\\\\q{ab}]','[^[\\\\q{ab|c}]]','[a--]','[(]','\\\\P{RGI_Emoji}'].map(s => { try { return RegExp(s, 'v') + '' } catch (e) { return e.name } }).filter(x => x !== 'SyntaxError')",
      "['[a&&b&&c]','[a--b--c]','[\\\\&\\\\-\\\\!]','[[a-c]&&[b]]','[^\\\\q{a|c}]','[^\\\\q{ab}&&a]','[\\\\q{ab}]','[\\\\d\\\\p{L}]'].map(s => { try { RegExp(s, 'v'); return 1 } catch (e) { return e.message } })",
    ])
    == "'[] [1,1,1,1,1,1,1,1]'"
}

// lists this long are grouped by how the words begin
pub fn the_first_of_many_words_that_fits_is_taken_test() {
  assert answers([
      "(\"in|int|integer|interface|new|null|instanceof|throw|throws|true|try|typeof|this|i|if|implements|import|t|n\").replace(/(.*)/s, w => [
  [`(${w})(\\\\w*)`, 'g'], [`\\\\b(?:${w})\\\\b`, 'g'], [`(?:${w})(?=f)|(x)`, 'gi'],
  [`(${w.replace(/\\|/g, '(?!s)|')}|)e?`, 'g'], [`\\\\b${w.replace(/\\|/g, '\\\\b|\\\\b')}\\\\b`, 'g'],
  [`(?:${w.replace('new', '(new)').replace('this', '(t)his|[st]h|')}|o(?:f|n)|${w}).`, 'g'],
  [`[a-z](?:${w.replace(/n/g, '\\\\x6e').replace(/i/g, '\\\\u{69}')})`, 'gu'],
].map(r => \"in integers thrown interfaces if instance tnt this off IFf\".replace(new RegExp(...r), (m, a) => '<' + m + (typeof a == 'string' ? ',' + a : '') + '>')).join('|'))",
    ])
    == "'\"<in,in> <integers,in> <thrown,throw> <interfaces,in> <if,i> <instance,in> <tnt,t> <this,this> off IFf|<in> integers thrown interfaces <if> instance tnt <this> off IFf|in integers thrown interfaces <i>f instance tnt this off <I>Ff|<in,in><,> <in,in><te,t><,>g<e,><,>r<,>s<,> <throw,throw><n,n><,> <in,in><te,t><,>r<,>f<,>a<,>c<e,><,>s<,> <i,i><,>f<,> <i,i><n,n><,>s<t,t><,>a<n,n><,>c<e,><,> <t,t><n,n><t,t><,> <this,this><,> <,>o<,>f<,>f<,> <,>I<,>F<,>f<,>|<in> integers thrown interfaces <if> instance tnt <this> off IFf|<in ><int><e><g><e><r><s>< ><thrown>< ><int><e><r><f><a><c><e><s>< ><i><f>< ><ins><t><a><n><c><e>< ><t><n><t>< ><this ><o><f><f>< ><I><F><f>|<in> <in>tegers thro<wn> <in>terfaces if <in><st><an>ce <tn>t t<hi>s off IFf\"'"
}
