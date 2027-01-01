//// What `String(f)` shows for a function that was compiled from text.

import arc/bytecode/lazy
import arc/bytecode/lexical
import arc/bytecode/source_text
import arc/parser/ast.{type Span}
import arc/parser/packed_syntax
import arc/rt/bytecode.{type EnvTuple, type FuncTemplate}
import arc/rt/types.{type Agent}
import gleam/bool
import gleam/dict
import gleam/option.{type Option, None, Some}

@external(erlang, "erlang", "element")
fn last_capture(count: Int, env: EnvTuple) -> BitArray

/// the text of a closure of `template`, or None if its unit kept none
pub fn find(
  agent: Agent,
  template: FuncTemplate,
  env: EnvTuple,
  unit_id: Int,
) -> Option(String) {
  use source <- option.then(
    option.from_result(dict.get(agent.store.meta.unit_sources, unit_id)),
  )
  use text <- option.then(source.text)
  let span = case template.lexical, source.packed {
    lexical.OwnedLexicalSlots(base: env_size), Some(packed) -> {
      // one that waits for its first call
      use <- bool.guard(!bytecode.is_stub(template), template.text)
      waiting_span(packed, last_capture(env_size, env))
    }
    _, _ -> template.text
  }
  use <- bool.guard(span == ast.no_span, None)
  Some(source_text.slice(text, span))
}

fn waiting_span(packed: BitArray, record: BitArray) -> Span {
  let assert Ok(#(at, _slots)) = lazy.creation(record)
    as "a lazy function's record does not read back"
  packed_syntax.text(packed, at)
}
