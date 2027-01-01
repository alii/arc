//// What the parser keeps of each function that it leaves for its first call.
////
//// When such a function is first called it is parsed again, but the functions
//// inside it wait in their turn and nothing of them is wanted but what the code
//// around them can see. So the first parse notes that down, and the later ones
//// go from a function's start straight to its end.
////
//// A unit's notes are one binary. A note holds the notes on the functions inside
//// its function, one after the other in the order of the text, and the unit holds
//// the outermost ones in the same way. In front of each is how far its function
//// starts from where the one before it ends, or else from where the function
//// around it starts. A name is given by its place in the function's text.

import arc/bytecode/lexical.{type LexicalRefs, LexicalRefs}
import arc/compiler/scope_builder.{type OuterWrite, type Seen, OuterWrite, Seen}
import arc/internal/bytes
import arc/internal/varint
import arc/parser/lexer
import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/result
import gleam/string

pub type Note {
  Note(
    // the byte offset where its text ends
    end: Int,
    // how many lines below its first token its last one starts
    lines: Int,
    // how many more the last one spans, when it's a template or a string
    last_spans: Int,
    // only said of an arrow. The other forms tell by how they start
    is_async: Bool,
    arity: Int,
    // §15.1.5 the length property value
    length: Int,
    seen: Seen,
  )
}

/// notes as they are written
pub opaque type Written {
  // newest first, each without how far it is from the one before it
  Written(notes: List(Packed), size: Int)
}

type Packed {
  Packed(start: Int, end: Int, bits: BitArray)
}

pub const nothing_written = Written(notes: [], size: 0)

const strict = 1

const arrow = 2

const async = 4

const writes_outside = 8

const has_length = 16

const last_token_spans = 32

const has_inside = 64

/// Adds a note on the function that starts at `start` to those from before it,
/// and moves those of `now` that are about functions inside it into the note.
/// Also gives where the note is among the unit's, which is only so if no
/// function around it waits.
///
/// Nothing comes of it if the note can't say all there is to say
pub fn add(
  before: Written,
  now now: Written,
  text text: BitArray,
  start start: Int,
  note note: Note,
) -> Result(#(Written, Int), Nil) {
  let Note(end:, seen:, ..) = note
  let names = list.map(seen.free, fn(read) { read.0 })
  use writes <- result.map(
    list.try_map(seen.writes, fn(write) {
      use index <- result.map(index_of(names, write.name, 0))
      index * 4 + flag(write.in_own_try, 1) + flag(write.in_outer_try, 2)
    }),
  )
  let inside =
    list.take_while(now.notes, fn(packed) { packed.start > start })
    |> join(from: start)
  let after_names =
    case inside {
      <<>> -> []
      _ -> varint.prepend([], bit_array.byte_size(inside))
    }
    |> prepend_if(note.last_spans > 0, [note.last_spans])
    |> prepend_if(note.length != note.arity, [note.length])
    |> prepend_if(writes != [], [list.length(writes), ..writes])
  let in_front =
    list.fold_right(seen.free, after_names, fn(packed, read) {
      prepend_name(packed, text, start, read.0, read.1)
    })
    |> varint.prepend(list.length(names))
    |> varint.prepend(case seen.is_arrow {
      True -> note.arity * 16 + pack_refs(seen.lexical_refs)
      False -> note.arity
    })
    |> varint.prepend(note.lines)
    |> varint.prepend(end - start)
  let flags =
    flag(seen.is_strict, strict)
    + flag(seen.is_arrow, arrow)
    + flag(note.is_async, async)
    + flag(writes != [], writes_outside)
    + flag(note.length != note.arity, has_length)
    + flag(note.last_spans > 0, last_token_spans)
    + flag(inside != <<>>, has_inside)
  let bits = <<list_to_binary([flags, ..in_front]):bits, inside:bits>>
  let last_end = case before.notes {
    [last, ..] -> last.end
    [] -> 0
  }
  let at = before.size + varint.width(start - last_end)
  #(
    Written(
      notes: [Packed(start:, end:, bits:), ..before.notes],
      size: at + bit_array.byte_size(bits),
    ),
    at,
  )
}

/// the notes of a whole unit
pub fn pack(written: Written) -> BitArray {
  join(written.notes, from: 0)
}

fn join(newest_first: List(Packed), from from: Int) -> BitArray {
  let #(joined, _end) = {
    use #(joined, last_end), Packed(start:, end:, bits:) <- list.fold(
      list.reverse(newest_first),
      #([], from),
    )
    let gap = list_to_binary(varint.prepend([], start - last_end))
    #([bits, gap, ..joined], end)
  }
  bit_array.concat(list.reverse(joined))
}

@external(erlang, "erlang", "list_to_binary")
fn list_to_binary(bytes: List(Int)) -> BitArray

fn flag(on: Bool, bit: Int) -> Int {
  case on {
    True -> bit
    False -> 0
  }
}

fn prepend_if(packed: List(Int), on: Bool, numbers: List(Int)) -> List(Int) {
  case on {
    True -> list.fold_right(numbers, packed, varint.prepend)
    False -> packed
  }
}

// a name that the text doesn't say just so, such as one with an escape in it
// or one the compiler made up, is written out after a zero
fn prepend_name(
  packed: List(Int),
  text: BitArray,
  start: Int,
  name: String,
  at: Int,
) -> List(Int) {
  case at > start && lexer.name_at(text, at) == name {
    True -> varint.prepend(packed, at - start)
    False -> {
      let spelled = bit_array.from_string(name)
      [
        0,
        ..binary_to_list(spelled)
        |> list.append(packed)
        |> varint.prepend(bit_array.byte_size(spelled))
      ]
    }
  }
}

@external(erlang, "erlang", "binary_to_list")
fn binary_to_list(bits: BitArray) -> List(Int)

fn index_of(names: List(String), name: String, index: Int) -> Result(Int, Nil) {
  case names {
    [] -> Error(Nil)
    [first, ..] if first == name -> Ok(index)
    [_, ..rest] -> index_of(rest, name, index + 1)
  }
}

fn pack_refs(refs: LexicalRefs) -> Int {
  flag(refs.this, 1)
  + flag(refs.active_func, 2)
  + flag(refs.home_object, 4)
  + flag(refs.new_target, 8)
}

fn unpack_refs(packed: Int) -> LexicalRefs {
  LexicalRefs(
    this: on(packed, 1),
    active_func: on(packed, 2),
    home_object: on(packed, 4),
    new_target: on(packed, 8),
  )
}

fn on(flags: Int, bit: Int) -> Bool {
  int.bitwise_and(flags, bit) != 0
}

/// where a parse has got to in the notes on the functions it may come to
pub opaque type Reading {
  Reading(
    notes: BitArray,
    // where the next note is, and where the last one of this function ends
    at: Int,
    until: Int,
    // where the next note's function starts, or -1 if there is no other note
    next_start: Int,
  )
}

/// reads the note at `at` on the function that starts at `start`, and the notes
/// on the functions inside it
pub fn read(
  notes: BitArray,
  text text: BitArray,
  at at: Int,
  start start: Int,
) -> Result(#(Note, Reading), Nil) {
  use #(note, inside, end) <- result.map(read_note(notes, text, at, start))
  #(note, next(notes, inside, end, start))
}

/// The note on the function that starts at `start`, if there is one, and where
/// it is. A parse asks in the order of the text. An arrow is told from another
/// function that starts like one
pub fn take(
  reading: Reading,
  text: BitArray,
  start: Int,
  is_arrow is_arrow: Bool,
) -> Result(#(Note, Int, Reading), Nil) {
  let Reading(notes:, at:, until:, next_start:) = reading
  use <- bool.guard(next_start < 0 || next_start > start, Error(Nil))
  use #(note, _inside, end) <- result.try(read_note(notes, text, at, next_start))
  let after = next(notes, end, until, note.end)
  case next_start == start {
    False -> take(after, text, start, is_arrow:)
    True if note.seen.is_arrow == is_arrow -> Ok(#(note, at, after))
    True -> Error(Nil)
  }
}

fn next(notes: BitArray, at: Int, until: Int, last_end: Int) -> Reading {
  let gap = case at < until {
    True -> varint.take(bytes.drop_start(notes, at))
    False -> Error(Nil)
  }
  case gap {
    Ok(#(gap, _rest)) ->
      Reading(
        notes:,
        at: at + varint.width(gap),
        until:,
        next_start: last_end + gap,
      )
    Error(Nil) -> Reading(notes:, at:, until:, next_start: -1)
  }
}

// the note, where those on the functions inside it start, and where it ends
fn read_note(
  notes: BitArray,
  text: BitArray,
  at: Int,
  start: Int,
) -> Result(#(Note, Int, Int), Nil) {
  case bytes.drop_start(notes, at) {
    <<flags, rest:bits>> -> {
      use #(size, rest) <- result.try(varint.take(rest))
      use #(lines, rest) <- result.try(varint.take(rest))
      use #(arity, rest) <- result.try(varint.take(rest))
      use #(count, rest) <- result.try(varint.take(rest))
      use #(free, rest) <- result.try(read_names(rest, text, start, count, []))
      let optional = fn(rest, bit, otherwise) {
        use <- bool.guard(!on(flags, bit), Ok(#(otherwise, rest)))
        varint.take(rest)
      }
      let is_arrow = on(flags, arrow)
      let #(arity, lexical_refs) = case is_arrow {
        True -> #(arity / 16, unpack_refs(arity % 16))
        False -> #(arity, lexical.no_lexical_refs)
      }
      use #(written, rest) <- result.try(optional(rest, writes_outside, 0))
      use #(writes, rest) <- result.try(read_writes(rest, free, written, []))
      use #(length, rest) <- result.try(optional(rest, has_length, arity))
      use #(last_spans, rest) <- result.try(optional(rest, last_token_spans, 0))
      use #(inside_size, rest) <- result.map(optional(rest, has_inside, 0))
      let inside = bit_array.byte_size(notes) - bit_array.byte_size(rest)
      #(
        Note(
          end: start + size,
          lines:,
          last_spans:,
          is_async: on(flags, async),
          arity:,
          length:,
          seen: Seen(
            is_arrow:,
            is_strict: on(flags, strict),
            free:,
            writes:,
            lexical_refs:,
          ),
        ),
        inside,
        inside + inside_size,
      )
    }
    _ -> Error(Nil)
  }
}

fn read_names(
  packed: BitArray,
  text: BitArray,
  start: Int,
  count: Int,
  taken: List(#(String, Int)),
) -> Result(#(List(#(String, Int)), BitArray), Nil) {
  use <- bool.guard(count == 0, Ok(#(list.reverse(taken), packed)))
  use #(place, rest) <- result.try(varint.take(packed))
  case place {
    0 -> {
      use #(size, rest) <- result.try(varint.take(rest))
      let name = bytes.unsafe_slice(rest, 0, size)
      let rest = bytes.drop_start(rest, size)
      read_names(rest, text, start, count - 1, [#(name, -1), ..taken])
    }
    _ -> {
      let at = start + place
      let name = lexer.name_at(text, at)
      read_names(rest, text, start, count - 1, [#(name, at), ..taken])
    }
  }
}

fn read_writes(
  packed: BitArray,
  free: List(#(String, Int)),
  count: Int,
  taken: List(OuterWrite),
) -> Result(#(List(OuterWrite), BitArray), Nil) {
  use <- bool.guard(count == 0, Ok(#(list.reverse(taken), packed)))
  use #(write, rest) <- result.try(varint.take(packed))
  use #(name, _at) <- result.try(list.first(list.drop(free, write / 4)))
  let write =
    OuterWrite(name:, in_own_try: on(write, 1), in_outer_try: on(write, 2))
  read_writes(rest, free, count - 1, [write, ..taken])
}

/// the outer names a note's function uses, in the order of its captures
pub fn free_names(note: Note) -> List(String) {
  list.map(note.seen.free, fn(read) { read.0 })
  |> list.sort(string.compare)
}
