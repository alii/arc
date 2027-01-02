import arc/internal/digits
import arc/rt/intl_data.{
  type Granularity, type Segment, GraphemeGranularity, Segment,
  SentenceGranularity, WordGranularity,
}
import arc/rt/js_string
import arc/rt/types
import gleam/bit_array
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/string

/// approximates the root rules. Halves of surrogate pairs by themselves stay, see
/// `js_string.wtf8`
pub fn segment_string(s: String, granularity: Granularity) -> List(Segment) {
  case granularity {
    WordGranularity -> segment_words(s)
    SentenceGranularity -> segment_sentences(s)
    GraphemeGranularity -> segment_graphemes(s)
  }
}

fn segment_graphemes(s: String) -> List(Segment) {
  let #(segments, _) =
    list.fold(graphemes(s), #([], 0), fn(acc, g) {
      let #(segments, idx) = acc
      let segment = Segment(text: g, index: idx, word_like: False)
      #([segment, ..segments], idx + length(g))
    })
  list.reverse(segments)
}

@external(erlang, "arc_rt_wtf8_ffi", "graphemes")
fn graphemes(s: String) -> List(String)

/// the length in UTF-16 units
pub fn length(s: String) -> Int {
  js_string.length(types.mk_string(s))
}

fn is_word_char(g: String) -> Bool {
  case bit_array.from_string(g) {
    <<c:utf8_codepoint, _:bytes>> -> {
      let c = string.utf_codepoint_to_int(c)
      digits.is_ascii_alnum_code(c) || c == 0x27 || c > 0x7f
    }
    _ -> False
  }
}

fn segment_words(s: String) -> List(Segment) {
  segment_words_loop(graphemes(s), 0, [], "", 0, None)
}

fn segment_words_loop(
  rest: List(String),
  idx: Int,
  acc: List(Segment),
  current: String,
  current_start: Int,
  current_kind: Option(Bool),
) -> List(Segment) {
  case rest {
    [] ->
      case current {
        "" -> list.reverse(acc)
        _ ->
          list.reverse([
            Segment(
              text: current,
              index: current_start,
              word_like: option.unwrap(current_kind, False),
            ),
            ..acc
          ])
      }
    [g, ..gs] -> {
      let kind = is_word_char(g)
      case current_kind {
        Some(k) if k == kind ->
          segment_words_loop(
            gs,
            idx + length(g),
            acc,
            current <> g,
            current_start,
            current_kind,
          )
        Some(k) ->
          segment_words_loop(
            gs,
            idx + length(g),
            [Segment(text: current, index: current_start, word_like: k), ..acc],
            g,
            idx,
            Some(kind),
          )
        None -> segment_words_loop(gs, idx + length(g), acc, g, idx, Some(kind))
      }
    }
  }
}

fn segment_sentences(s: String) -> List(Segment) {
  case s {
    "" -> []
    _ ->
      segment_sentences_loop(
        graphemes(s),
        0,
        [],
        "",
        0,
        after_terminator: False,
      )
  }
}

fn segment_sentences_loop(
  rest: List(String),
  idx: Int,
  acc: List(Segment),
  current: String,
  current_start: Int,
  after_terminator after_terminator: Bool,
) -> List(Segment) {
  case rest {
    [] ->
      case current {
        "" -> list.reverse(acc)
        _ ->
          list.reverse([
            Segment(text: current, index: current_start, word_like: False),
            ..acc
          ])
      }
    [g, ..gs] -> {
      let next_idx = idx + length(g)
      let is_term = g == "." || g == "!" || g == "?"
      case after_terminator && !is_term && g != " " && g != "\n" {
        True ->
          segment_sentences_loop(
            gs,
            next_idx,
            [
              Segment(text: current, index: current_start, word_like: False),
              ..acc
            ],
            g,
            idx,
            after_terminator: False,
          )
        False ->
          segment_sentences_loop(
            gs,
            next_idx,
            acc,
            current <> g,
            current_start,
            after_terminator || is_term,
          )
      }
    }
  }
}
