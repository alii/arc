import arc/internal/digits
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

pub type LocaleId {
  LocaleId(
    language: String,
    script: Option(String),
    region: Option(String),
    variants: List(String),
    extensions: List(Extension),
    private_use: List(String),
  )
}

pub type Extension {
  UnicodeExtension(attributes: List(String), keywords: List(#(String, String)))
  TransformExtension(tlang: Option(LocaleId), fields: List(#(String, String)))
  OtherExtension(singleton: String, subtags: List(String))
}

fn all_codepoints(s: String, pred: fn(Int) -> Bool) -> Bool {
  string.to_utf_codepoints(s)
  |> list.all(fn(cp) { pred(string.utf_codepoint_to_int(cp)) })
}

pub fn is_alpha(s: String) -> Bool {
  s != "" && all_codepoints(s, digits.is_ascii_alpha_code)
}

fn is_digits(s: String) -> Bool {
  s != "" && all_codepoints(s, digits.is_decimal_code)
}

fn is_alnum(s: String) -> Bool {
  s != "" && all_codepoints(s, digits.is_ascii_alnum_code)
}

pub fn is_language(s: String) -> Bool {
  let n = string.length(s)
  is_alpha(s) && { n == 2 || n == 3 || { n >= 5 && n <= 8 } }
}

pub fn is_script(s: String) -> Bool {
  is_alpha(s) && string.length(s) == 4
}

pub fn is_region(s: String) -> Bool {
  { is_alpha(s) && string.length(s) == 2 }
  || { is_digits(s) && string.length(s) == 3 }
}

pub fn is_variant(s: String) -> Bool {
  let n = string.length(s)
  case is_alnum(s) {
    False -> False
    True ->
      { n >= 5 && n <= 8 }
      || {
        n == 4
        && case string.first(s) {
          Ok(c) -> is_digits(c)
          Error(Nil) -> False
        }
      }
  }
}

fn is_ukey(s: String) -> Bool {
  string.length(s) == 2
  && case string.to_utf_codepoints(s) {
    [a, b] ->
      digits.is_ascii_alnum_code(string.utf_codepoint_to_int(a))
      && digits.is_ascii_alpha_code(string.utf_codepoint_to_int(b))
    _ -> False
  }
}

fn is_tkey(s: String) -> Bool {
  string.length(s) == 2
  && case string.to_utf_codepoints(s) {
    [a, b] ->
      digits.is_ascii_alpha_code(string.utf_codepoint_to_int(a))
      && digits.is_decimal_code(string.utf_codepoint_to_int(b))
    _ -> False
  }
}

fn is_type_subtag(s: String) -> Bool {
  let n = string.length(s)
  is_alnum(s) && n >= 3 && n <= 8
}

// (3*8alphanum) ("-" (3*8alphanum))*
pub fn is_type_sequence(s: String) -> Bool {
  let parts = string.split(s, "-")
  parts != [] && list.all(parts, is_type_subtag)
}

fn is_singleton(s: String) -> Bool {
  string.length(s) == 1 && is_alnum(s)
}

pub fn parse(tag: String) -> Result(LocaleId, Nil) {
  let lowered = string.lowercase(tag)
  case is_tag_charset(tag) {
    False -> Error(Nil)
    True -> {
      let parts = string.split(lowered, "-")
      case list.any(parts, fn(p) { p == "" }) {
        True -> Error(Nil)
        False -> parse_language(parts)
      }
    }
  }
}

fn is_tag_charset(s: String) -> Bool {
  all_codepoints(s, fn(c) { digits.is_ascii_alnum_code(c) || c == 0x2d })
}

fn parse_language(parts: List(String)) -> Result(LocaleId, Nil) {
  case parts {
    [lang, ..rest] ->
      case is_language(lang) {
        False -> Error(Nil)
        True -> {
          let #(script, rest) = parse_script(rest)
          let #(region, rest) = parse_region(rest)
          use #(variants, rest) <- result.try(parse_variants(rest, []))
          use #(extensions, private_use) <- result.try(
            parse_extensions(rest, [], []),
          )
          Ok(LocaleId(
            language: lang,
            script:,
            region:,
            variants:,
            extensions:,
            private_use:,
          ))
        }
      }
    [] -> Error(Nil)
  }
}

fn parse_script(parts: List(String)) -> #(Option(String), List(String)) {
  case parts {
    [p, ..rest] ->
      case is_script(p) {
        True -> #(Some(p), rest)
        False -> #(None, parts)
      }
    [] -> #(None, [])
  }
}

fn parse_region(parts: List(String)) -> #(Option(String), List(String)) {
  case parts {
    [p, ..rest] ->
      case is_region(p) {
        True -> #(Some(p), rest)
        False -> #(None, parts)
      }
    [] -> #(None, [])
  }
}

fn parse_variants(
  parts: List(String),
  acc: List(String),
) -> Result(#(List(String), List(String)), Nil) {
  case parts {
    [p, ..rest] ->
      case is_variant(p) {
        True ->
          case list.contains(acc, p) {
            True -> Error(Nil)
            False -> parse_variants(rest, [p, ..acc])
          }
        False -> Ok(#(list.reverse(acc), parts))
      }
    [] -> Ok(#(list.reverse(acc), []))
  }
}

fn parse_extensions(
  parts: List(String),
  exts: List(Extension),
  seen: List(String),
) -> Result(#(List(Extension), List(String)), Nil) {
  case parts {
    [] -> Ok(#(list.reverse(exts), []))
    ["x", ..rest] ->
      case
        rest != []
        && list.all(rest, fn(s) { is_alnum(s) && string.length(s) <= 8 })
      {
        True -> Ok(#(list.reverse(exts), rest))
        False -> Error(Nil)
      }
    [s, ..rest] ->
      case is_singleton(s) {
        False -> Error(Nil)
        True ->
          case list.contains(seen, s) {
            True -> Error(Nil)
            False -> {
              let #(body, after) = take_until_singleton(rest, [])
              use ext <- result.try(case s {
                "u" -> parse_u_ext(body)
                "t" -> parse_t_ext(body)
                _ ->
                  case
                    body != []
                    && list.all(body, fn(p) {
                      let n = string.length(p)
                      is_alnum(p) && n >= 2 && n <= 8
                    })
                  {
                    True -> Ok(OtherExtension(singleton: s, subtags: body))
                    False -> Error(Nil)
                  }
              })
              parse_extensions(after, [ext, ..exts], [s, ..seen])
            }
          }
      }
  }
}

fn take_until_singleton(
  parts: List(String),
  acc: List(String),
) -> #(List(String), List(String)) {
  case parts {
    [] -> #(list.reverse(acc), [])
    [p, ..rest] ->
      case string.length(p) == 1 {
        True -> #(list.reverse(acc), parts)
        False -> take_until_singleton(rest, [p, ..acc])
      }
  }
}

fn parse_u_ext(body: List(String)) -> Result(Extension, Nil) {
  case body {
    [] -> Error(Nil)
    _ -> {
      let #(attributes, rest) =
        list.split_while(body, fn(p) { is_type_subtag(p) })
      use keywords <- result.try(parse_u_keywords(rest, []))
      Ok(UnicodeExtension(attributes:, keywords:))
    }
  }
}

fn parse_u_keywords(
  parts: List(String),
  acc: List(#(String, String)),
) -> Result(List(#(String, String)), Nil) {
  case parts {
    [] -> Ok(list.reverse(acc))
    [key, ..rest] ->
      case is_ukey(key) {
        False -> Error(Nil)
        True -> {
          let #(type_parts, after) =
            list.split_while(rest, fn(p) { is_type_subtag(p) })
          // duplicate keys are valid, first wins
          case list.any(acc, fn(kv) { kv.0 == key }) {
            True -> parse_u_keywords(after, acc)
            False ->
              parse_u_keywords(after, [
                #(key, string.join(type_parts, "-")),
                ..acc
              ])
          }
        }
      }
  }
}

fn parse_t_ext(body: List(String)) -> Result(Extension, Nil) {
  case body {
    [] -> Error(Nil)
    [first, ..] ->
      case is_tkey(first) {
        True -> {
          use fields <- result.try(parse_t_fields(body, []))
          Ok(TransformExtension(tlang: None, fields:))
        }
        False -> {
          let #(lang_parts, field_parts) =
            list.split_while(body, fn(p) { !is_tkey(p) })
          use tlang <- result.try(parse_tlang(lang_parts))
          use fields <- result.try(parse_t_fields(field_parts, []))
          Ok(TransformExtension(tlang: Some(tlang), fields:))
        }
      }
  }
}

fn parse_tlang(parts: List(String)) -> Result(LocaleId, Nil) {
  use lid <- result.try(parse_language(parts))
  case lid.extensions, lid.private_use {
    [], [] -> Ok(lid)
    _, _ -> Error(Nil)
  }
}

fn parse_t_fields(
  parts: List(String),
  acc: List(#(String, String)),
) -> Result(List(#(String, String)), Nil) {
  case parts {
    [] -> Ok(list.reverse(acc))
    [key, ..rest] ->
      case is_tkey(key) {
        False -> Error(Nil)
        True ->
          case list.any(acc, fn(kv) { kv.0 == key }) {
            True -> Error(Nil)
            False -> {
              let #(value_parts, after) =
                list.split_while(rest, fn(p) { is_type_subtag(p) })
              case value_parts {
                [] -> Error(Nil)
                _ ->
                  parse_t_fields(after, [
                    #(key, string.join(value_parts, "-")),
                    ..acc
                  ])
              }
            }
          }
      }
  }
}

// keys are lowercase lang-script-region-variant and match the tag as built
fn language_alias(key: String) -> Option(String) {
  case key {
    "art-lojban" -> Some("jbo")
    "cel-gaulish" -> Some("xtg")
    "zh-guoyu" -> Some("zh")
    "zh-hakka" -> Some("hak")
    "zh-xiang" -> Some("hsn")
    "ja-latn-hepburn-heploc" -> Some("ja-latn-alalc97")
    "hy-arevela" -> Some("hy")
    "hy-arevmda" -> Some("hyw")
    "sgn-gr" -> Some("gss")
    "sgn-de" -> Some("gsg")
    "sgn-nl" -> Some("dse")
    "in" -> Some("id")
    "iw" -> Some("he")
    "ji" -> Some("yi")
    "jw" -> Some("jv")
    "mo" -> Some("ro")
    "tl" -> Some("fil")
    "twi" -> Some("ak")
    "tw" -> Some("ak")
    "aar" -> Some("aa")
    "abk" -> Some("ab")
    "afr" -> Some("af")
    "amh" -> Some("am")
    "ara" -> Some("ar")
    "asm" -> Some("as")
    "aze" -> Some("az")
    "bel" -> Some("be")
    "ben" -> Some("bn")
    "bod" -> Some("bo")
    "bos" -> Some("bs")
    "bul" -> Some("bg")
    "cat" -> Some("ca")
    "ces" -> Some("cs")
    "cmn" -> Some("zh")
    "cym" -> Some("cy")
    "dan" -> Some("da")
    "deu" -> Some("de")
    "ell" -> Some("el")
    "eng" -> Some("en")
    "est" -> Some("et")
    "eus" -> Some("eu")
    "fas" -> Some("fa")
    "fin" -> Some("fi")
    "fra" -> Some("fr")
    "gle" -> Some("ga")
    "glg" -> Some("gl")
    "guj" -> Some("gu")
    "heb" -> Some("he")
    "hin" -> Some("hi")
    "hrv" -> Some("hr")
    "hun" -> Some("hu")
    "hye" -> Some("hy")
    "ind" -> Some("id")
    "isl" -> Some("is")
    "ita" -> Some("it")
    "jpn" -> Some("ja")
    "kat" -> Some("ka")
    "kaz" -> Some("kk")
    "khm" -> Some("km")
    "kan" -> Some("kn")
    "kor" -> Some("ko")
    "lao" -> Some("lo")
    "lit" -> Some("lt")
    "lav" -> Some("lv")
    "mkd" -> Some("mk")
    "mal" -> Some("ml")
    "mon" -> Some("mn")
    "mar" -> Some("mr")
    "msa" -> Some("ms")
    "mya" -> Some("my")
    "nld" -> Some("nl")
    "nor" -> Some("no")
    "pan" -> Some("pa")
    "pol" -> Some("pl")
    "por" -> Some("pt")
    "ron" -> Some("ro")
    "rus" -> Some("ru")
    "slk" -> Some("sk")
    "slv" -> Some("sl")
    "spa" -> Some("es")
    "sqi" -> Some("sq")
    "srp" -> Some("sr")
    "swe" -> Some("sv")
    "tam" -> Some("ta")
    "tel" -> Some("te")
    "tha" -> Some("th")
    "tur" -> Some("tr")
    "ukr" -> Some("uk")
    "urd" -> Some("ur")
    "uzb" -> Some("uz")
    "vie" -> Some("vi")
    "zho" -> Some("zh")
    "sh" -> Some("sr-latn")
    "cnr" -> Some("sr-me")
    _ -> None
  }
}

fn region_alias(region: String) -> Option(String) {
  case region {
    "dd" -> Some("DE")
    "bu" -> Some("MM")
    "yd" -> Some("YE")
    "zr" -> Some("CD")
    "fx" -> Some("FR")
    "tp" -> Some("TL")
    "uk" -> Some("GB")
    "an" -> Some("CW")
    "020" -> Some("AD")
    "024" -> Some("AO")
    "028" -> Some("AG")
    "031" -> Some("AZ")
    "032" -> Some("AR")
    "044" -> Some("BS")
    "048" -> Some("BH")
    "050" -> Some("BD")
    "051" -> Some("AM")
    "052" -> Some("BB")
    "060" -> Some("BM")
    "064" -> Some("BT")
    "068" -> Some("BO")
    "070" -> Some("BA")
    "072" -> Some("BW")
    "084" -> Some("BZ")
    "090" -> Some("SB")
    "092" -> Some("VG")
    "096" -> Some("BN")
    "100" -> Some("BG")
    "104" -> Some("MM")
    "108" -> Some("BI")
    "112" -> Some("BY")
    "116" -> Some("KH")
    "120" -> Some("CM")
    "132" -> Some("CV")
    "136" -> Some("KY")
    "140" -> Some("CF")
    "144" -> Some("LK")
    "148" -> Some("TD")
    "152" -> Some("CL")
    "158" -> Some("TW")
    "170" -> Some("CO")
    "174" -> Some("KM")
    "178" -> Some("CG")
    "180" -> Some("CD")
    "184" -> Some("CK")
    "188" -> Some("CR")
    "191" -> Some("HR")
    "192" -> Some("CU")
    "196" -> Some("CY")
    "203" -> Some("CZ")
    "204" -> Some("BJ")
    "208" -> Some("DK")
    "212" -> Some("DM")
    "214" -> Some("DO")
    "218" -> Some("EC")
    "222" -> Some("SV")
    "226" -> Some("GQ")
    "231" -> Some("ET")
    "232" -> Some("ER")
    "233" -> Some("EE")
    "242" -> Some("FJ")
    "246" -> Some("FI")
    "262" -> Some("DJ")
    "266" -> Some("GA")
    "268" -> Some("GE")
    "270" -> Some("GM")
    "288" -> Some("GH")
    "300" -> Some("GR")
    "304" -> Some("GL")
    "308" -> Some("GD")
    "320" -> Some("GT")
    "324" -> Some("GN")
    "328" -> Some("GY")
    "332" -> Some("HT")
    "340" -> Some("HN")
    "344" -> Some("HK")
    "348" -> Some("HU")
    "352" -> Some("IS")
    "360" -> Some("ID")
    "364" -> Some("IR")
    "368" -> Some("IQ")
    "372" -> Some("IE")
    "376" -> Some("IL")
    "384" -> Some("CI")
    "388" -> Some("JM")
    "398" -> Some("KZ")
    "400" -> Some("JO")
    "404" -> Some("KE")
    "408" -> Some("KP")
    "410" -> Some("KR")
    "414" -> Some("KW")
    "417" -> Some("KG")
    "418" -> Some("LA")
    "422" -> Some("LB")
    "426" -> Some("LS")
    "428" -> Some("LV")
    "430" -> Some("LR")
    "434" -> Some("LY")
    "438" -> Some("LI")
    "440" -> Some("LT")
    "442" -> Some("LU")
    "446" -> Some("MO")
    "450" -> Some("MG")
    "454" -> Some("MW")
    "458" -> Some("MY")
    "462" -> Some("MV")
    "466" -> Some("ML")
    "470" -> Some("MT")
    "478" -> Some("MR")
    "480" -> Some("MU")
    "492" -> Some("MC")
    "496" -> Some("MN")
    "498" -> Some("MD")
    "499" -> Some("ME")
    "504" -> Some("MA")
    "508" -> Some("MZ")
    "512" -> Some("OM")
    "516" -> Some("NA")
    "520" -> Some("NR")
    "524" -> Some("NP")
    "540" -> Some("NC")
    "548" -> Some("VU")
    "554" -> Some("NZ")
    "558" -> Some("NI")
    "562" -> Some("NE")
    "566" -> Some("NG")
    "583" -> Some("FM")
    "584" -> Some("MH")
    "585" -> Some("PW")
    "586" -> Some("PK")
    "591" -> Some("PA")
    "598" -> Some("PG")
    "600" -> Some("PY")
    "604" -> Some("PE")
    "608" -> Some("PH")
    "620" -> Some("PT")
    "624" -> Some("GW")
    "626" -> Some("TL")
    "634" -> Some("QA")
    "642" -> Some("RO")
    "646" -> Some("RW")
    "682" -> Some("SA")
    "686" -> Some("SN")
    "688" -> Some("RS")
    "690" -> Some("SC")
    "694" -> Some("SL")
    "702" -> Some("SG")
    "703" -> Some("SK")
    "704" -> Some("VN")
    "705" -> Some("SI")
    "706" -> Some("SO")
    "710" -> Some("ZA")
    "716" -> Some("ZW")
    "728" -> Some("SS")
    "729" -> Some("SD")
    "740" -> Some("SR")
    "748" -> Some("SZ")
    "760" -> Some("SY")
    "762" -> Some("TJ")
    "764" -> Some("TH")
    "768" -> Some("TG")
    "776" -> Some("TO")
    "780" -> Some("TT")
    "784" -> Some("AE")
    "788" -> Some("TN")
    "792" -> Some("TR")
    "795" -> Some("TM")
    "798" -> Some("TV")
    "800" -> Some("UG")
    "804" -> Some("UA")
    "807" -> Some("MK")
    "818" -> Some("EG")
    "834" -> Some("TZ")
    "858" -> Some("UY")
    "860" -> Some("UZ")
    "862" -> Some("VE")
    "882" -> Some("WS")
    "887" -> Some("YE")
    "894" -> Some("ZM")
    "004" -> Some("AF")
    "008" -> Some("AL")
    "012" -> Some("DZ")
    "036" -> Some("AU")
    "040" -> Some("AT")
    "056" -> Some("BE")
    "076" -> Some("BR")
    "124" -> Some("CA")
    "156" -> Some("CN")
    "250" -> Some("FR")
    "276" -> Some("DE")
    "356" -> Some("IN")
    "380" -> Some("IT")
    "392" -> Some("JP")
    "484" -> Some("MX")
    "528" -> Some("NL")
    "578" -> Some("NO")
    "616" -> Some("PL")
    "643" -> Some("RU")
    "724" -> Some("ES")
    "752" -> Some("SE")
    "756" -> Some("CH")
    "826" -> Some("GB")
    "840" -> Some("US")
    _ -> None
  }
}

const soviet_successors = [
  "RU", "AM", "AZ", "BY", "EE", "GE", "KZ", "KG", "LV", "LT", "MD", "TJ", "TM",
  "UA", "UZ",
]

fn region_multi_alias(region: String) -> Option(List(String)) {
  case region {
    "su" | "810" -> Some(soviet_successors)
    "cs" -> Some(["RS", "ME"])
    "200" -> Some(["CZ", "SK"])
    "nt" -> Some(["SA", "IQ"])
    "yu" -> Some(["RS", "ME"])
    "890" -> Some(["RS", "ME", "SI", "HR", "MK", "BA"])
    _ -> None
  }
}

fn variant_alias(variant: String) -> Option(String) {
  case variant {
    "heploc" -> Some("alalc97")
    "polytoni" -> Some("polyton")
    _ -> None
  }
}

fn likely_region(language: String, script: Option(String)) -> Option(String) {
  option.map(script, string.lowercase)
  |> option.then(likely_region_of_script)
  |> option.lazy_or(fn() { likely_region_of_language(language) })
}

fn likely_region_of_language(language: String) -> Option(String) {
  case language {
    "ru" -> Some("RU")
    "en" -> Some("US")
    "hy" -> Some("AM")
    "az" -> Some("AZ")
    "sr" -> Some("RS")
    "be" -> Some("BY")
    "et" -> Some("EE")
    "ka" -> Some("GE")
    "kk" -> Some("KZ")
    "ky" -> Some("KG")
    "lv" -> Some("LV")
    "lt" -> Some("LT")
    "ro" -> Some("RO")
    "tg" -> Some("TJ")
    "tk" -> Some("TM")
    "uk" -> Some("UA")
    "uz" -> Some("UZ")
    "cs" -> Some("CZ")
    "sk" -> Some("SK")
    "sl" -> Some("SI")
    "hr" -> Some("HR")
    "mk" -> Some("MK")
    "bs" -> Some("BA")
    "und" -> Some("US")
    _ -> None
  }
}

fn likely_region_of_script(script: String) -> Option(String) {
  case script {
    "armn" -> Some("AM")
    "cyrl" -> Some("RU")
    "geor" -> Some("GE")
    "glag" -> Some("BG")
    _ -> None
  }
}

pub fn canonical_keyword_value(key: String, value: String) -> String {
  case key, value {
    "ca", "islamicc" -> "islamic-civil"
    "ca", "ethiopic-amete-alem" -> "ethioaa"
    "ks", "primary" -> "level1"
    "ks", "secondary" -> "level2"
    "ks", "tertiary" -> "level3"
    "ks", "quarternary" | "ks", "quaternary" -> "level4"
    "ks", "identical" -> "identic"
    "ms", "imperial" -> "uksystem"
    "kb", "yes" | "kc", "yes" | "kh", "yes" | "kk", "yes" | "kn", "yes" ->
      "true"
    "rg", v | "sd", v -> subdivision_alias(v)
    "tz", "cnckg" -> "cnsha"
    "tz", "eire" -> "iedub"
    "tz", "est" -> "papty"
    "tz", "gmt0" -> "gmt"
    "tz", "uct" -> "utc"
    "tz", "zulu" -> "utc"
    _, _ -> value
  }
}

fn transform_value_alias(key: String, v: String) -> String {
  case key, v {
    "m0", "names" -> "prprname"
    _, _ -> v
  }
}

fn subdivision_alias(v: String) -> String {
  case v {
    "no23" -> "no50"
    "cn11" -> "cnbj"
    "cz10a" -> "cz110"
    "fra" -> "frges"
    "frg" -> "frges"
    "lud" -> "lucl"
    _ -> v
  }
}

pub fn canonicalize(lid: LocaleId) -> LocaleId {
  let lid = apply_aliases(lid)
  let lid = LocaleId(..lid, variants: list.sort(lid.variants, string.compare))
  let exts =
    lid.extensions
    |> list.map(canonicalize_extension)
    |> list.sort(fn(a, b) {
      string.compare(extension_singleton(a), extension_singleton(b))
    })
  LocaleId(..lid, extensions: exts)
}

fn extension_singleton(ext: Extension) -> String {
  case ext {
    UnicodeExtension(..) -> "u"
    TransformExtension(..) -> "t"
    OtherExtension(singleton:, ..) -> singleton
  }
}

fn canonicalize_extension(ext: Extension) -> Extension {
  case ext {
    UnicodeExtension(attributes:, keywords:) -> {
      let attributes = list.sort(list.unique(attributes), string.compare)
      let keywords =
        keywords
        |> list.map(fn(kv) {
          let #(k, v) = kv
          let v = canonical_keyword_value(k, v)
          // uts 35: "true" values are dropped
          let v = case v {
            "true" -> ""
            _ -> v
          }
          #(k, v)
        })
        |> list.sort(fn(a, b) { string.compare(a.0, b.0) })
      UnicodeExtension(attributes:, keywords:)
    }
    TransformExtension(tlang:, fields:) -> {
      let tlang = option.map(tlang, fn(tl) { canonicalize(apply_aliases(tl)) })
      let fields =
        fields
        |> list.map(fn(kv) {
          let #(k, v) = kv
          #(k, transform_value_alias(k, v))
        })
        |> list.sort(fn(a, b) { string.compare(a.0, b.0) })
      TransformExtension(tlang:, fields:)
    }
    OtherExtension(..) -> ext
  }
}

fn apply_aliases(lid: LocaleId) -> LocaleId {
  let lid = apply_language_alias(lid)
  let lid = apply_region_alias(lid)
  apply_variant_alias(lid)
}

type AliasCandidate {
  AliasCandidate(
    key: String,
    consumes_script: Bool,
    consumes_region: Bool,
    consumes_variants: Bool,
  )
}

fn apply_language_alias(lid: LocaleId) -> LocaleId {
  let sorted = list.sort(lid.variants, string.compare)
  find_language_alias(lid, [
    candidate(lid, sorted, script: True, region: True, variants: True),
    candidate(lid, sorted, script: True, region: False, variants: True),
    candidate(lid, sorted, script: False, region: True, variants: True),
    candidate(lid, sorted, script: False, region: False, variants: True),
    candidate(lid, sorted, script: True, region: True, variants: False),
    candidate(lid, sorted, script: False, region: True, variants: False),
    candidate(lid, sorted, script: True, region: False, variants: False),
    candidate(lid, sorted, script: False, region: False, variants: False),
  ])
}

fn candidate(
  lid: LocaleId,
  sorted_variants: List(String),
  script script: Bool,
  region region: Bool,
  variants variants: Bool,
) -> AliasCandidate {
  let key =
    alias_lookup_key(
      lid.language,
      case script {
        True -> lid.script
        False -> None
      },
      case region {
        True -> lid.region
        False -> None
      },
      case variants {
        True -> sorted_variants
        False -> []
      },
    )
  AliasCandidate(
    key:,
    consumes_script: script,
    consumes_region: region,
    consumes_variants: variants,
  )
}

fn alias_lookup_key(
  language: String,
  script: Option(String),
  region: Option(String),
  variants: List(String),
) -> String {
  [[language], option.values([script, region]), variants]
  |> list.flatten
  |> string.join("-")
}

fn find_language_alias(
  lid: LocaleId,
  candidates: List(AliasCandidate),
) -> LocaleId {
  case candidates {
    [] -> lid
    [candidate, ..rest] ->
      case
        language_alias(candidate.key)
        |> option.to_result(Nil)
        |> result.try(parse)
      {
        Error(Nil) -> find_language_alias(lid, rest)
        Ok(rep) -> {
          let script = case candidate.consumes_script {
            True -> rep.script
            False -> option.or(lid.script, rep.script)
          }
          let region = case candidate.consumes_region {
            True -> rep.region
            False -> option.or(lid.region, rep.region)
          }
          let variants = case candidate.consumes_variants {
            True -> rep.variants
            False -> list.append(lid.variants, rep.variants)
          }
          LocaleId(..lid, language: rep.language, script:, region:, variants:)
        }
      }
  }
}

fn apply_region_alias(lid: LocaleId) -> LocaleId {
  case option.then(lid.region, region_replacement(lid, _)) {
    Some(replacement) ->
      LocaleId(..lid, region: Some(string.lowercase(replacement)))
    None -> lid
  }
}

fn region_replacement(lid: LocaleId, region: String) -> Option(String) {
  let region = string.lowercase(region)
  use <- option.lazy_or(region_alias(region))
  use successors <- option.then(region_multi_alias(region))
  use first <- option.map(option.from_result(list.first(successors)))
  likely_region(lid.language, lid.script)
  |> option.then(fn(likely) {
    list.find(successors, fn(r) { r == likely }) |> option.from_result
  })
  |> option.unwrap(first)
}

fn apply_variant_alias(lid: LocaleId) -> LocaleId {
  let variants =
    list.map(lid.variants, fn(v) { variant_alias(v) |> option.unwrap(v) })
  LocaleId(..lid, variants:)
}

pub fn to_string(lid: LocaleId) -> String {
  base_name(lid) <> extensions_suffix(lid)
}

pub fn base_name(lid: LocaleId) -> String {
  let parts =
    list.flatten([
      [string.lowercase(lid.language)],
      case lid.script {
        Some(s) -> [titlecase(s)]
        None -> []
      },
      case lid.region {
        Some(r) -> [string.uppercase(r)]
        None -> []
      },
      list.map(lid.variants, string.lowercase),
    ])
  string.join(parts, "-")
}

fn extensions_suffix(lid: LocaleId) -> String {
  let ext_parts = list.map(lid.extensions, extension_to_string)
  let px = case lid.private_use {
    [] -> []
    subtags -> ["x-" <> string.join(list.map(subtags, string.lowercase), "-")]
  }
  case list.append(ext_parts, px) {
    [] -> ""
    parts -> "-" <> string.join(parts, "-")
  }
}

fn extension_to_string(ext: Extension) -> String {
  case ext {
    UnicodeExtension(attributes:, keywords:) -> {
      let kw_parts =
        list.map(keywords, fn(kv) {
          case kv {
            #(k, "") -> k
            #(k, v) -> k <> "-" <> v
          }
        })
      string.join(["u", ..list.append(attributes, kw_parts)], "-")
    }
    TransformExtension(tlang:, fields:) -> {
      let lang_part = case tlang {
        Some(tl) -> [string.lowercase(to_string(tl))]
        None -> []
      }
      let field_parts = list.map(fields, fn(kv) { kv.0 <> "-" <> kv.1 })
      string.join(["t", ..list.append(lang_part, field_parts)], "-")
    }
    OtherExtension(singleton:, subtags:) ->
      string.join([singleton, ..subtags], "-")
  }
}

pub fn titlecase(s: String) -> String {
  case string.pop_grapheme(s) {
    Ok(#(first, rest)) -> string.uppercase(first) <> string.lowercase(rest)
    Error(Nil) -> s
  }
}

pub fn canonicalize_tag(tag: String) -> Result(String, Nil) {
  use <- bool.guard(is_available(tag), Ok(tag))
  use lid <- result.map(parse(tag))
  to_string(canonicalize(lid))
}

// each is how it would be written after canonicalize
fn is_available(tag: String) -> Bool {
  case tag {
    "ar"
    | "bg"
    | "cs"
    | "da"
    | "de"
    | "de-AT"
    | "de-CH"
    | "el"
    | "en"
    | "en-AU"
    | "en-CA"
    | "en-GB"
    | "en-IN"
    | "en-NZ"
    | "en-US"
    | "es"
    | "es-419"
    | "es-ES"
    | "es-MX"
    | "fa"
    | "fi"
    | "fil"
    | "fr"
    | "fr-CA"
    | "he"
    | "hi"
    | "hr"
    | "hu"
    | "id"
    | "it"
    | "ja"
    | "ko"
    | "lt"
    | "lv"
    | "ms"
    | "nb"
    | "nl"
    | "pl"
    | "pt"
    | "pt-BR"
    | "pt-PT"
    | "ro"
    | "ru"
    | "sk"
    | "sl"
    | "sr"
    | "sv"
    | "th"
    | "tr"
    | "uk"
    | "vi"
    | "zh"
    | "zh-CN"
    | "zh-Hans"
    | "zh-Hant"
    | "zh-TW" -> True
    _ -> False
  }
}

pub fn default_locale() -> String {
  "en-US"
}

pub fn best_available_locale(candidate: String) -> Option(String) {
  case is_available(candidate) {
    True -> Some(candidate)
    False -> {
      let parts = string.split(candidate, "-")
      case list.length(parts) <= 1 {
        True -> None
        False -> {
          let shorter =
            parts |> list.take(list.length(parts) - 1) |> string.join("-")
          best_available_locale(shorter)
        }
      }
    }
  }
}

pub fn strip_extensions(tag: String) -> String {
  use <- bool.guard(is_available(tag), tag)
  case parse(tag) {
    Ok(lid) -> base_name(lid)
    Error(Nil) -> tag
  }
}

pub fn language_of(tag: String) -> String {
  case is_available(tag), string.split_once(tag, "-") {
    True, Ok(#(language, _)) -> language
    True, Error(Nil) -> tag
    False, _ ->
      parse(tag)
      |> result.map(fn(lid) { lid.language })
      |> result.unwrap("en")
  }
}

fn likely_subtags(language: String) -> Option(#(String, String)) {
  case language {
    "en" -> Some(#("latn", "us"))
    "de" -> Some(#("latn", "de"))
    "fr" -> Some(#("latn", "fr"))
    "es" -> Some(#("latn", "es"))
    "it" -> Some(#("latn", "it"))
    "pt" -> Some(#("latn", "br"))
    "nl" -> Some(#("latn", "nl"))
    "sv" -> Some(#("latn", "se"))
    "da" -> Some(#("latn", "dk"))
    "nb" | "no" -> Some(#("latn", "no"))
    "nn" -> Some(#("latn", "no"))
    "fi" -> Some(#("latn", "fi"))
    "is" -> Some(#("latn", "is"))
    "pl" -> Some(#("latn", "pl"))
    "cs" -> Some(#("latn", "cz"))
    "sk" -> Some(#("latn", "sk"))
    "hu" -> Some(#("latn", "hu"))
    "ro" -> Some(#("latn", "ro"))
    "bg" -> Some(#("cyrl", "bg"))
    "ru" -> Some(#("cyrl", "ru"))
    "uk" -> Some(#("cyrl", "ua"))
    "sr" -> Some(#("cyrl", "rs"))
    "hr" -> Some(#("latn", "hr"))
    "sl" -> Some(#("latn", "si"))
    "el" -> Some(#("grek", "gr"))
    "tr" -> Some(#("latn", "tr"))
    "ar" -> Some(#("arab", "eg"))
    "he" -> Some(#("hebr", "il"))
    "fa" -> Some(#("arab", "ir"))
    "ur" -> Some(#("arab", "pk"))
    "hi" -> Some(#("deva", "in"))
    "bn" -> Some(#("beng", "bd"))
    "ta" -> Some(#("taml", "in"))
    "te" -> Some(#("telu", "in"))
    "th" -> Some(#("thai", "th"))
    "lo" -> Some(#("laoo", "la"))
    "km" -> Some(#("khmr", "kh"))
    "my" -> Some(#("mymr", "mm"))
    "ka" -> Some(#("geor", "ge"))
    "hy" -> Some(#("armn", "am"))
    "az" -> Some(#("latn", "az"))
    "kk" -> Some(#("cyrl", "kz"))
    "uz" -> Some(#("latn", "uz"))
    "vi" -> Some(#("latn", "vn"))
    "id" -> Some(#("latn", "id"))
    "ms" -> Some(#("latn", "my"))
    "ja" -> Some(#("jpan", "jp"))
    "ko" -> Some(#("kore", "kr"))
    "zh" -> Some(#("hans", "cn"))
    "und" -> Some(#("latn", "us"))
    "jbo" -> Some(#("latn", "001"))
    "aae" -> Some(#("latn", "it"))
    "eo" -> Some(#("latn", "001"))
    "ia" -> Some(#("latn", "001"))
    _ -> None
  }
}

pub fn maximize(lid: LocaleId) -> LocaleId {
  let lid = canonicalize(lid)
  let special = case lid.language, lid.script, lid.region {
    "zh", None, Some("tw") -> Some(#("hant", "tw"))
    "zh", None, Some("hk") -> Some(#("hant", "hk"))
    "zh", None, Some("mo") -> Some(#("hant", "mo"))
    "zh", Some("hant"), None -> Some(#("hant", "tw"))
    "en", Some("shaw"), None -> Some(#("shaw", "gb"))
    "en", Some("dsrt"), None -> Some(#("dsrt", "us"))
    "und", Some(s), _ -> und_script_likely(s, lid.region)
    _, _, _ -> None
  }
  case special {
    Some(#(script, region)) ->
      LocaleId(
        ..lid,
        language: case lid.language {
          "und" -> und_script_language(script)
          l -> l
        },
        script: Some(script),
        region: Some(region),
      )
    None ->
      case likely_subtags(lid.language) {
        Some(#(script, region)) ->
          LocaleId(
            ..lid,
            language: case lid.language {
              "und" -> "en"
              l -> l
            },
            script: option.or(lid.script, Some(script)),
            region: option.or(lid.region, Some(region)),
          )
        None ->
          LocaleId(
            ..lid,
            script: option.or(lid.script, Some("latn")),
            region: option.or(lid.region, Some("us")),
          )
      }
  }
}

fn und_script_likely(
  script: String,
  region: Option(String),
) -> Option(#(String, String)) {
  case script {
    "latn" -> Some(#("latn", option.unwrap(region, "us")))
    "cyrl" -> Some(#("cyrl", option.unwrap(region, "ru")))
    "arab" -> Some(#("arab", option.unwrap(region, "eg")))
    "armn" -> Some(#("armn", option.unwrap(region, "am")))
    "hans" -> Some(#("hans", option.unwrap(region, "cn")))
    "hant" -> Some(#("hant", option.unwrap(region, "tw")))
    "jpan" -> Some(#("jpan", option.unwrap(region, "jp")))
    "kore" -> Some(#("kore", option.unwrap(region, "kr")))
    _ -> None
  }
}

fn und_script_language(script: String) -> String {
  case script {
    "latn" -> "en"
    "cyrl" -> "ru"
    "arab" -> "ar"
    "armn" -> "hy"
    "hans" | "hant" -> "zh"
    "jpan" -> "ja"
    "kore" -> "ko"
    _ -> "en"
  }
}

pub fn minimize(lid: LocaleId) -> LocaleId {
  let max = maximize(lid)
  let base = LocaleId(..max, script: None, region: None)
  let try_lang = maximize(base)
  case same_base(try_lang, max) {
    True -> strip_to(max, None, None)
    False -> {
      let try_region = maximize(LocaleId(..max, script: None))
      case same_base(try_region, max) {
        True -> strip_to(max, None, max.region)
        False -> {
          let try_script = maximize(LocaleId(..max, region: None))
          case same_base(try_script, max) {
            True -> strip_to(max, max.script, None)
            False -> max
          }
        }
      }
    }
  }
}

fn strip_to(
  lid: LocaleId,
  script: Option(String),
  region: Option(String),
) -> LocaleId {
  LocaleId(..lid, script:, region:)
}

fn same_base(a: LocaleId, b: LocaleId) -> Bool {
  a.language == b.language && a.script == b.script && a.region == b.region
}
