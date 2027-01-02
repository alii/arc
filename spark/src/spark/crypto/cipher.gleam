//// openssl's ciphers, made of what the vm can do with one block or many.
//// Nothing here changes in place. What a cipher needs between two pieces of a
//// message is a State

import arc/rt/utf8
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

pub type Family {
  Aes
  Sm4
  /// three keys, or two with the first one used again
  Des
  Chacha
}

pub type Mode {
  Ecb
  Cbc
  Cts
  Ctr
  Cfb
  Cfb1
  Cfb8
  Ofb
  Stream
  Xts
  /// rfc 3394, or 5649 if it pads. An inverse one decrypts to wrap
  Wrap(pads: Bool, inverse: Bool)
  /// rfc 3217
  DesWrap
  Gcm
  Ccm
  Ocb
  Poly1305
  Siv
  GcmSiv
}

pub type Cipher {
  Cipher(
    /// openssl's name for it in small letters, and its number or 0
    name: String,
    number: Int,
    family: Family,
    mode: Mode,
    key_size: Int,
    block_size: Int,
    iv_size: Int,
  )
}

// ---- which ones there are ----

/// by any of the names that openssl knows a cipher by, in any case, or by its
/// object identifier
pub fn by_name(name: String) -> Result(Cipher, Nil) {
  let name = utf8.lowercase(name)
  use #(_, cipher) <- result.map(
    list.find(ciphers(), fn(entry) {
      list.contains(entry.0, name) || identifier(entry.1) == Ok(name)
    }),
  )
  cipher
}

pub fn identifier(cipher: Cipher) -> Result(String, Nil) {
  let sm4 = fn(number) { Ok("1.2.156.10197.1.104." <> int.to_string(number)) }
  let aes = fn(number) {
    let number = { cipher.key_size - 16 } / 8 * 20 + number
    Ok("2.16.840.1.101.3.4.1." <> int.to_string(number))
  }
  case cipher.family, cipher.mode {
    Aes, Ecb -> aes(1)
    Aes, Cbc -> aes(2)
    Aes, Ofb -> aes(3)
    Aes, Cfb -> aes(4)
    Aes, Wrap(pads: False, inverse: False) -> aes(5)
    Aes, Gcm -> aes(6)
    Aes, Ccm -> aes(7)
    Aes, Wrap(pads: True, inverse: False) -> aes(8)
    Aes, Xts if cipher.key_size == 32 -> Ok("1.3.111.2.1619.0.1.1")
    Aes, Xts -> Ok("1.3.111.2.1619.0.1.2")
    Sm4, Ecb -> sm4(1)
    Sm4, Cbc -> sm4(2)
    Sm4, Ofb -> sm4(3)
    Sm4, Cfb -> sm4(4)
    Sm4, Ctr -> sm4(7)
    Des, Ecb if cipher.key_size == 16 -> Ok("1.3.14.3.2.17")
    Des, Cbc if cipher.key_size == 24 -> Ok("1.2.840.113549.3.7")
    Des, DesWrap -> Ok("1.2.840.113549.1.9.16.3.6")
    _, _ -> Error(Nil)
  }
}

pub fn by_number(number: Int) -> Result(Cipher, Nil) {
  use #(_, cipher) <- result.map(
    list.find(ciphers(), fn(entry) { { entry.1 }.number == number }),
  )
  cipher
}

/// every name, sorted
pub fn names() -> List(String) {
  list.flat_map(ciphers(), fn(entry) { entry.0 }) |> list.sort(string.compare)
}

pub fn mode_label(cipher: Cipher) -> String {
  case cipher.mode {
    Ecb -> "ecb"
    Cbc | Cts -> "cbc"
    Ctr -> "ctr"
    Cfb | Cfb1 | Cfb8 -> "cfb"
    Ofb -> "ofb"
    Stream | Poly1305 -> "stream"
    Xts -> "xts"
    Wrap(..) | DesWrap -> "wrap"
    Gcm -> "gcm"
    Ccm -> "ccm"
    Ocb -> "ocb"
    Siv -> "siv"
    GcmSiv -> "gcm-siv"
  }
}

fn ciphers() -> List(#(List(String), Cipher)) {
  list.flatten([
    aes(16, 418, 650, 653, 895, 904, 958, 788),
    aes(24, 422, 651, 654, 898, 905, 959, 789),
    aes(32, 426, 652, 655, 901, 906, 960, 790),
    [
      entry([], "aes-128-xts", 913, Aes, Xts, 32, 1, 16),
      entry([], "aes-256-xts", 914, Aes, Xts, 64, 1, 16),
      entry([], "chacha20", 1019, Chacha, Stream, 32, 1, 16),
      entry([], "chacha20-poly1305", 1018, Chacha, Poly1305, 32, 1, 12),
      entry(["des-ede-ecb"], "des-ede", 32, Des, Ecb, 16, 8, 0),
      entry([], "des-ede-cbc", 43, Des, Cbc, 16, 8, 8),
      entry([], "des-ede-cfb", 60, Des, Cfb, 16, 1, 8),
      entry([], "des-ede-ofb", 62, Des, Ofb, 16, 1, 8),
      entry(["des-ede3-ecb"], "des-ede3", 33, Des, Ecb, 24, 8, 0),
      entry(["des3"], "des-ede3-cbc", 44, Des, Cbc, 24, 8, 8),
      entry([], "des-ede3-cfb", 61, Des, Cfb, 24, 1, 8),
      entry([], "des-ede3-cfb1", 658, Des, Cfb1, 24, 1, 8),
      entry([], "des-ede3-cfb8", 659, Des, Cfb8, 24, 1, 8),
      entry([], "des-ede3-ofb", 63, Des, Ofb, 24, 1, 8),
      entry(
        ["des3-wrap"],
        "id-smime-alg-cms3deswrap",
        246,
        Des,
        DesWrap,
        24,
        8,
        0,
      ),
      entry(["sm4"], "sm4-cbc", 1134, Sm4, Cbc, 16, 16, 16),
      entry([], "sm4-ccm", 0, Sm4, Ccm, 16, 1, 12),
      entry(["sm4-cfb128"], "sm4-cfb", 1137, Sm4, Cfb, 16, 1, 16),
      entry([], "sm4-ctr", 1139, Sm4, Ctr, 16, 1, 16),
      entry([], "sm4-ecb", 1133, Sm4, Ecb, 16, 16, 0),
      entry([], "sm4-gcm", 0, Sm4, Gcm, 16, 1, 12),
      entry(["sm4-ofb128"], "sm4-ofb", 1135, Sm4, Ofb, 16, 1, 16),
      entry([], "sm4-xts", 0, Sm4, Xts, 32, 1, 16),
    ],
  ])
}

fn aes(size, ecb, cfb1, cfb8, gcm, ctr, ocb, wrap) {
  let bits = int.to_string(size * 8)
  let own = fn(rest) { "aes-" <> bits <> "-" <> rest }
  let short = fn(rest) { "aes" <> bits <> rest }
  let plain = fn(mode, number, rest, block, iv) {
    entry([], own(rest), number, Aes, mode, size, block, iv)
  }
  let wrap_pad = case size {
    16 -> 897
    24 -> 900
    _ -> 903
  }
  let wrapping = fn(rest, number, pads, iv) {
    [
      entry(
        [own(rest), short("-" <> rest)],
        "id-" <> short("-" <> rest),
        number,
        Aes,
        Wrap(pads:, inverse: False),
        size,
        8,
        iv,
      ),
      entry(
        [short("-" <> rest <> "-inv")],
        own(rest <> "-inv"),
        0,
        Aes,
        Wrap(pads:, inverse: True),
        size,
        8,
        iv,
      ),
    ]
  }
  list.flatten([
    [
      plain(Ecb, ecb, "ecb", 16, 0),
      entry([short("")], own("cbc"), ecb + 1, Aes, Cbc, size, 16, 16),
      plain(Cts, 0, "cbc-cts", 16, 16),
      plain(Ofb, ecb + 2, "ofb", 1, 16),
      plain(Cfb, ecb + 3, "cfb", 1, 16),
      plain(Cfb1, cfb1, "cfb1", 1, 16),
      plain(Cfb8, cfb8, "cfb8", 1, 16),
      plain(Ctr, ctr, "ctr", 1, 16),
      plain(Ocb, ocb, "ocb", 16, 12),
      plain(GcmSiv, 0, "gcm-siv", 1, 12),
      entry([], own("siv"), 0, Aes, Siv, size * 2, 1, 0),
      entry([own("gcm")], "id-" <> short("-gcm"), gcm, Aes, Gcm, size, 1, 12),
      entry(
        [own("ccm")],
        "id-" <> short("-ccm"),
        gcm + 1,
        Aes,
        Ccm,
        size,
        1,
        12,
      ),
    ],
    wrapping("wrap", wrap, False, 8),
    wrapping("wrap-pad", wrap_pad, True, 4),
  ])
}

fn entry(others, name, number, family, mode, key_size, block_size, iv_size) {
  #(
    [name, ..others],
    Cipher(name:, number:, family:, mode:, key_size:, block_size:, iv_size:),
  )
}

/// whether it takes its message in one piece, so it goes through `whole`
pub fn is_whole(cipher: Cipher) -> Bool {
  case cipher.mode {
    Cts | Xts | Wrap(..) | DesWrap | Ccm | Siv | GcmSiv -> True
    _ -> False
  }
}

// ---- a message in pieces ----

pub opaque type State {
  State(
    family: Family,
    key: BitArray,
    encrypts: Bool,
    block_size: Int,
    steps: Steps,
    /// what has come in since the last whole block
    kept: BitArray,
    check: Check,
  )
}

type Steps {
  /// whole blocks, and the last one is padded
  Blocks(chained: Option(BitArray), pads: Bool)
  /// a key stream that counts up. Gcm's only counts in its last four bytes
  Counted(counter: BitArray, wraps_early: Bool)
  ChachaStream(counter: BitArray)
  /// the block before this one, which makes the next part of the key stream
  Fed(last: BitArray, output: Bool)
  Small(iv: BitArray, bits: Int)
  Offsets(offset: Int, number: Int, l: Int, l_star: Int)
}

/// what makes the tag
type Check {
  NoCheck
  GcmCheck(h: Int, mask: Int, sum: Int, aad: Absorbed, data: Absorbed)
  PolyCheck(r: Int, s: Int, sum: Int, aad: Absorbed, data: Absorbed)
  /// the sums of the plain blocks and of what goes along with them, the offset
  /// that comes next for the latter, and its number
  OcbCheck(sum: Int, aad_sum: Int, offset: Int, number: Int, kept: BitArray)
}

/// how many bytes have gone into a checksum, and the ones after the last block
type Absorbed {
  Absorbed(size: Int, kept: BitArray)
}

const nothing = Absorbed(0, <<>>)

/// the state of a cipher that takes its message in pieces. The rest go through
/// `whole`. The sizes of the key and the iv have to be right. `tag_size` only
/// matters for ocb
pub fn start(
  cipher: Cipher,
  key: BitArray,
  iv: BitArray,
  encrypts: Bool,
  tag_size: Int,
) -> Result(State, Nil) {
  let key = des_key(cipher.family, key)
  let Cipher(family:, block_size:, ..) = cipher
  let state = fn(steps, check) {
    Ok(State(family:, key:, encrypts:, block_size:, steps:, kept: <<>>, check:))
  }
  case cipher.mode {
    Ecb -> state(Blocks(chained: None, pads: True), NoCheck)
    Cbc -> state(Blocks(chained: Some(iv), pads: True), NoCheck)
    Ctr -> state(Counted(iv, False), NoCheck)
    Stream -> state(ChachaStream(iv), NoCheck)
    Cfb -> state(Fed(iv, output: False), NoCheck)
    Ofb -> state(Fed(iv, output: True), NoCheck)
    Cfb1 -> state(Small(iv, 1), NoCheck)
    Cfb8 -> state(Small(iv, 8), NoCheck)
    Gcm -> {
      let h = encrypted_number(family, key, <<0:128>>)
      let first = case iv {
        <<_:96>> -> <<iv:bits, 1:32>>
        _ -> {
          let blocks = <<filled(iv):bits, { bit_array.bit_size(iv) }:128>>
          <<ghash(family, key, h, 0, blocks):128>>
        }
      }
      let mask = encrypted_number(family, key, first)
      let check = GcmCheck(h:, mask:, sum: 0, aad: nothing, data: nothing)
      state(Counted(counted_32(first, 1), True), check)
    }
    Poly1305 ->
      case chacha(key, <<0:32, iv:bits>>, <<0:256>>) {
        <<r:little-128, s:little-128>> -> {
          let r = int.bitwise_and(r, 0x0ffffffc0ffffffc0ffffffc0fffffff)
          let check = PolyCheck(r:, s:, sum: 0, aad: nothing, data: nothing)
          state(ChachaStream(<<1:little-32, iv:bits>>), check)
        }
        _ -> Error(Nil)
      }
    Ocb -> {
      let l_star = encrypted_number(family, key, <<0:128>>)
      let l = doubled(doubled(l_star))
      let offset = first_offset(family, key, iv, tag_size)
      let check = OcbCheck(0, 0, 0, 0, <<>>)
      state(Offsets(offset:, number: 0, l:, l_star:), check)
    }
    Cts | Xts | Wrap(..) | DesWrap | Ccm | Siv | GcmSiv -> Error(Nil)
  }
}

/// without padding, a message has to end with a whole block
pub fn set_padding(state: State, pads: Bool) -> State {
  case state.steps {
    Blocks(chained:, ..) -> State(..state, steps: Blocks(chained:, pads:))
    _ -> state
  }
}

/// what goes into the tag but not into the output. An error once there's been
/// some of the message, if the mode minds that
pub fn add_aad(state: State, aad: BitArray) -> Result(State, Nil) {
  case state.check, state.steps {
    OcbCheck(aad_sum:, offset:, number:, kept:, ..) as check, Offsets(l:, ..) -> {
      let #(blocks, kept) = split(<<kept:bits, aad:bits>>, 16)
      let count = bit_array.byte_size(blocks) / 16
      let #(masks, offset) = offsets_after(offset, number, count, l)
      let coded = ecb(state.family, state.key, xor(blocks, masks), True)
      let aad_sum = sum_blocks(coded, aad_sum)
      let number = number + count
      let check = OcbCheck(..check, aad_sum:, offset:, number:, kept:)
      Ok(State(..state, check:))
    }
    GcmCheck(data: Absorbed(size: 0, ..), aad: absorbed, ..) as check, _ -> {
      let #(sum, aad) = absorb(state, check, absorbed, aad)
      Ok(State(..state, check: GcmCheck(..check, sum:, aad:)))
    }
    PolyCheck(data: Absorbed(size: 0, ..), aad: absorbed, ..) as check, _ -> {
      let #(sum, aad) = absorb(state, check, absorbed, aad)
      Ok(State(..state, check: PolyCheck(..check, sum:, aad:)))
    }
    _, _ -> Error(Nil)
  }
}

/// the next piece of the message, and what it comes out as so far
pub fn update(state: State, data: BitArray) -> #(State, BitArray) {
  let State(family:, key:, encrypts:, kept:, ..) = state
  case state.steps {
    Blocks(chained:, pads:) -> {
      let given = <<kept:bits, data:bits>>
      let #(blocks, kept) = case pads && !encrypts {
        // the last block may be padding, so it waits
        True -> split_before_last(given, state.block_size)
        False -> split(given, state.block_size)
      }
      let #(out, chained) = case chained {
        None -> #(ecb(family, key, blocks, encrypts), None)
        Some(iv) -> {
          let out = cbc(family, key, iv, blocks, encrypts)
          let coded = coded_half(encrypts, blocks, out)
          #(out, Some(last_block(coded, state.block_size, iv)))
        }
      }
      #(State(..state, steps: Blocks(chained:, pads:), kept:), out)
    }
    Counted(counter:, wraps_early:) -> {
      let skip = bit_array.byte_size(kept)
      let given = <<kept:bits, data:bits>>
      let count = bit_array.byte_size(given) / 16
      let out = case wraps_early {
        True -> ctr_32(family, key, counter, given)
        False -> ctr(family, key, counter, given)
      }
      let counter = case wraps_early {
        True -> counted_32(counter, count)
        False -> counted(counter, count)
      }
      let #(_, kept) = split(given, 16)
      State(..state, steps: Counted(counter:, wraps_early:), kept:)
      |> checked(data, drop(out, skip))
    }
    ChachaStream(counter:) -> {
      let skip = bit_array.byte_size(kept)
      let given = <<kept:bits, data:bits>>
      let out = chacha(key, counter, given)
      let #(_, kept) = split(given, 64)
      let counter = case counter {
        <<count:little-32, rest:bits>> -> <<
          { count + bit_array.byte_size(given) / 64 }:little-32,
          rest:bits,
        >>
        _ -> counter
      }
      State(..state, steps: ChachaStream(counter:), kept:)
      |> checked(data, drop(out, skip))
    }
    Fed(last:, output:) -> {
      let size = bit_array.byte_size(last)
      let skip = bit_array.byte_size(kept)
      let given = <<kept:bits, data:bits>>
      let #(out, last) = case output {
        True -> {
          // ofb's key stream is what cbc makes of zeros
          let length = { bit_array.byte_size(given) + size - 1 } / size * size
          let stream = cbc(family, key, last, zeros(length), True)
          let used = bit_array.byte_size(given) / size * size
          #(
            xor(given, take(stream, bit_array.byte_size(given))),
            last_block(take(stream, used), size, last),
          )
        }
        False -> {
          let out = cfb(family, key, last, given, encrypts)
          let #(coded, _) = split(coded_half(encrypts, given, out), size)
          #(out, last_block(coded, size, last))
        }
      }
      let #(_, kept) = split(given, size)
      let state = State(..state, steps: Fed(last:, output:), kept:)
      #(state, drop(out, skip))
    }
    Small(iv:, bits:) -> {
      let #(out, iv) = cfb_small(family, key, iv, data, encrypts, bits)
      #(State(..state, steps: Small(iv:, bits:)), out)
    }
    Offsets(offset:, number:, l:, l_star:) -> {
      let #(blocks, kept) = split(<<kept:bits, data:bits>>, 16)
      let count = bit_array.byte_size(blocks) / 16
      let #(masks, offset) = offsets_after(offset, number, count, l)
      let out = xor(ecb(family, key, xor(blocks, masks), encrypts), masks)
      let check = case state.check {
        OcbCheck(sum:, ..) as check -> {
          let plain = coded_half(encrypts, out, blocks)
          OcbCheck(..check, sum: sum_blocks(plain, sum))
        }
        check -> check
      }
      let number = number + count
      let steps = Offsets(offset:, number:, l:, l_star:)
      #(State(..state, steps:, kept:, check:), out)
    }
  }
}

// puts the encrypted bytes into the tag
fn checked(state: State, given: BitArray, out: BitArray) {
  let coded = coded_half(state.encrypts, given, out)
  let check = case state.check {
    GcmCheck(aad:, data:, ..) as check -> {
      let sum = absorb_rest(state, check, aad)
      let #(sum, data) = absorb(state, with_sum(check, sum), data, coded)
      GcmCheck(..check, sum:, aad: Absorbed(..aad, kept: <<>>), data:)
    }
    PolyCheck(aad:, data:, ..) as check -> {
      let sum = absorb_rest(state, check, aad)
      let #(sum, data) = absorb(state, with_sum(check, sum), data, coded)
      PolyCheck(..check, sum:, aad: Absorbed(..aad, kept: <<>>), data:)
    }
    check -> check
  }
  #(State(..state, check:), out)
}

/// a message all at once, with a cipher that would take it in pieces
pub fn run(
  cipher: Cipher,
  key: BitArray,
  iv: BitArray,
  data: BitArray,
  encrypts: Bool,
) -> Result(BitArray, Nil) {
  use state <- result.try(start(cipher, key, iv, encrypts, 16))
  let #(state, done) = update(state, data)
  case finish(state) {
    Ended(rest:, ..) -> Ok(<<done:bits, rest:bits>>)
    WrongLength | BadPadding -> Error(Nil)
  }
}

pub type Ended {
  Ended(rest: BitArray, tag: BitArray)
  /// openssl's reasons
  WrongLength
  BadPadding
}

/// what's left of the message, and the whole 16 bytes of its tag
pub fn finish(state: State) -> Ended {
  let State(family:, key:, encrypts:, kept:, block_size:, ..) = state
  case state.steps {
    Blocks(pads:, chained:) -> {
      let left = bit_array.byte_size(kept)
      let run = fn(block) {
        case chained {
          None -> ecb(family, key, block, encrypts)
          Some(iv) -> cbc(family, key, iv, block, encrypts)
        }
      }
      case pads, encrypts {
        False, _ if left == 0 -> Ended(<<>>, <<>>)
        False, _ -> WrongLength
        True, True -> {
          let missing = block_size - left
          let padding = list.repeat(<<missing>>, missing)
          Ended(run(bit_array.concat([kept, ..padding])), <<>>)
        }
        True, False if left != block_size -> WrongLength
        True, False ->
          case without_padding(run(kept), block_size) {
            Ok(rest) -> Ended(rest, <<>>)
            Error(Nil) -> BadPadding
          }
      }
    }
    Offsets(offset:, l:, l_star:, ..) ->
      case state.check {
        OcbCheck(sum:, aad_sum:, offset: aad_offset, kept: aad_kept, ..) -> {
          let size = bit_array.byte_size(kept)
          let #(out, sum, offset) = case size {
            0 -> #(<<>>, sum, offset)
            _ -> {
              let offset = int.bitwise_exclusive_or(offset, l_star)
              let pad = ecb(family, key, <<offset:128>>, True)
              let out = xor(kept, take(pad, size))
              let plain = coded_half(encrypts, out, kept)
              #(out, sum_blocks(ended_with_one(plain), sum), offset)
            }
          }
          let aad_sum = case bit_array.byte_size(aad_kept) {
            0 -> aad_sum
            _ -> {
              let offset = int.bitwise_exclusive_or(aad_offset, l_star)
              let block = xor(ended_with_one(aad_kept), <<offset:128>>)
              sum_blocks(ecb(family, key, block, True), aad_sum)
            }
          }
          let last =
            sum
            |> int.bitwise_exclusive_or(offset)
            |> int.bitwise_exclusive_or(halved(l))
          let tag =
            encrypted_number(family, key, <<last:128>>)
            |> int.bitwise_exclusive_or(aad_sum)
          Ended(out, <<tag:128>>)
        }
        _ -> Ended(<<>>, <<>>)
      }
    _ -> Ended(<<>>, tag_of(state))
  }
}

fn tag_of(state: State) -> BitArray {
  let finished = fn(check, aad: Absorbed, data: Absorbed) {
    let sum = absorb_rest(state, check, aad)
    let sum = absorb_rest(state, with_sum(check, sum), data)
    with_sum(check, sum)
  }
  case state.check {
    GcmCheck(h:, mask:, aad:, data:, ..) as check ->
      case finished(check, aad, data) {
        GcmCheck(sum:, ..) -> {
          let sizes = <<{ aad.size * 8 }:64, { data.size * 8 }:64>>
          let sum = ghash(state.family, state.key, h, sum, sizes)
          <<int.bitwise_exclusive_or(sum, mask):128>>
        }
        _ -> <<>>
      }
    PolyCheck(r:, s:, aad:, data:, ..) as check ->
      case finished(check, aad, data) {
        PolyCheck(sum:, ..) -> {
          let sizes = <<aad.size:little-64, data.size:little-64>>
          <<{ poly1305(sum, r, sizes) + s }:little-128>>
        }
        _ -> <<>>
      }
    NoCheck | OcbCheck(..) -> <<>>
  }
}

fn with_sum(check: Check, sum: Int) -> Check {
  case check {
    GcmCheck(..) -> GcmCheck(..check, sum:)
    PolyCheck(..) -> PolyCheck(..check, sum:)
    _ -> check
  }
}

fn absorb(state: State, check: Check, before: Absorbed, data: BitArray) {
  let #(blocks, kept) = split(<<before.kept:bits, data:bits>>, 16)
  let size = before.size + bit_array.byte_size(data)
  #(absorb_blocks(state, check, blocks), Absorbed(size:, kept:))
}

fn absorb_rest(state: State, check: Check, absorbed: Absorbed) -> Int {
  absorb_blocks(state, check, filled(absorbed.kept))
}

fn absorb_blocks(state: State, check: Check, blocks: BitArray) -> Int {
  case check {
    GcmCheck(h:, sum:, ..) -> ghash(state.family, state.key, h, sum, blocks)
    PolyCheck(r:, sum:, ..) -> poly1305(sum, r, blocks)
    _ -> 0
  }
}

// ---- a message in one piece ----

pub type Extra {
  Extra(
    aad: List(BitArray),
    /// for a cipher with a tag, the one that came with the message
    tag: BitArray,
    tag_size: Int,
    variant: String,
    /// eight bytes that nobody could guess, for des3-wrap
    random: BitArray,
  )
}

/// what the message comes out as, and its tag. An error if it can't be right
pub fn whole(
  cipher: Cipher,
  key: BitArray,
  iv: BitArray,
  data: BitArray,
  encrypts: Bool,
  extra: Extra,
) -> Result(#(BitArray, BitArray), Nil) {
  let key = des_key(cipher.family, key)
  let size = bit_array.byte_size(data)
  let untagged = fn(out) { Ok(#(out, <<>>)) }
  case cipher.mode {
    Cts if size < 16 -> Error(Nil)
    Cts -> untagged(cts(key, iv, data, encrypts, extra.variant))
    Xts if size < 16 -> Error(Nil)
    Xts -> {
      // gb's own cipher goes by gb's standard unless told otherwise
      let gb = cipher.family == Sm4 && extra.variant != "IEEE"
      untagged(xts(cipher.family, key, iv, data, encrypts, gb))
    }
    Wrap(pads: False, inverse:) -> {
      use out <- result.map(case encrypts {
        True -> wrap(key, iv, data, !inverse)
        False -> unwrap(key, iv, data, !inverse)
      })
      #(out, <<>>)
    }
    Wrap(pads: True, inverse:) -> {
      use out <- result.map(case encrypts {
        True -> wrap_padded(key, iv, data, !inverse)
        False -> unwrap_padded(key, iv, data, !inverse)
      })
      #(out, <<>>)
    }
    DesWrap -> {
      use out <- result.map(case encrypts {
        True -> des_wrap(key, data, extra.random)
        False -> des_unwrap(key, data)
      })
      #(out, <<>>)
    }
    Ccm -> ccm(cipher.family, key, iv, data, encrypts, extra)
    Siv -> siv(key, data, encrypts, extra)
    GcmSiv -> gcm_siv(key, iv, data, encrypts, extra)
    _ -> Error(Nil)
  }
}

fn cts(key, iv, data, encrypts, variant) -> BitArray {
  let size = bit_array.byte_size(data)
  // the last piece has 1 to 16 bytes
  let ragged = { size - 1 } % 16 + 1
  let front = size - ragged - 16
  let swaps = case variant {
    "CS3" -> True
    "CS2" -> ragged < 16
    _ -> False
  }
  case front < 0, encrypts {
    True, _ -> cbc(Aes, key, iv, data, encrypts)
    False, True -> {
      let coded = cbc(Aes, key, iv, filled(data), True)
      let short = slice(coded, front, ragged)
      let last = slice(coded, front + 16, 16)
      case swaps {
        True -> <<take(coded, front):bits, last:bits, short:bits>>
        False -> <<take(coded, front):bits, short:bits, last:bits>>
      }
    }
    False, False -> {
      let #(short, last) = case swaps {
        True -> #(slice(data, front + 16, ragged), slice(data, front, 16))
        False -> #(slice(data, front, ragged), slice(data, front + ragged, 16))
      }
      let opened = ecb(Aes, key, last, False)
      let before = <<short:bits, drop(opened, ragged):bits>>
      let plain =
        cbc(Aes, key, iv, <<take(data, front):bits, before:bits>>, False)
      <<plain:bits, xor(take(opened, ragged), short):bits>>
    }
  }
}

fn xts(family, key, iv, data, encrypts, gb) -> BitArray {
  let half = bit_array.byte_size(key) / 2
  let tweak = ecb(family, drop(key, half), iv, True)
  let key = take(key, half)
  let run = fn(blocks, masks) {
    xor(ecb(family, key, xor(blocks, masks), encrypts), masks)
  }
  let size = bit_array.byte_size(data)
  let count = size / 16
  case size % 16 {
    0 -> run(data, tweaks(gb, tweak, count, []).0)
    ragged -> {
      let #(masks, before_last) = tweaks(gb, tweak, count - 1, [])
      let front = run(take(data, size - ragged - 16), masks)
      let block = slice(data, size - ragged - 16, 16)
      let short = drop(data, size - ragged)
      let #(_, last) = tweaks(gb, before_last, 1, [])
      // to decrypt, the two last masks change places
      let #(one, other) = case encrypts {
        True -> #(before_last, last)
        False -> #(last, before_last)
      }
      let swapped = run(block, one)
      let end = run(<<short:bits, drop(swapped, ragged):bits>>, other)
      <<front:bits, end:bits, take(swapped, ragged):bits>>
    }
  }
}

fn wrap(key, iv, data, forward) -> Result(BitArray, Nil) {
  let size = bit_array.byte_size(data)
  case size % 8 == 0 && size != 8 {
    True if size == 0 -> Ok(<<>>)
    True -> Ok(wrap_rounds(key, iv, data, forward))
    False -> Error(Nil)
  }
}

fn wrap_rounds(key, iv, data, forward) -> BitArray {
  let pieces = eights(data)
  let #(a, pieces, _) =
    list.fold(list.repeat(Nil, 6), #(iv, pieces, 1), fn(round, _) {
      let #(a, pieces, count) = round
      let #(#(a, count), pieces) =
        list.map_fold(pieces, #(a, count), fn(before, piece) {
          let #(a, count) = before
          let coded = ecb(Aes, key, <<a:bits, piece:bits>>, forward)
          #(#(xor(take(coded, 8), <<count:64>>), count + 1), drop(coded, 8))
        })
      #(a, pieces, count)
    })
  bit_array.concat([a, ..pieces])
}

fn unwrap_rounds(key, data, forward) -> #(BitArray, BitArray) {
  let pieces = eights(drop(data, 8)) |> list.reverse
  let #(a, pieces, _) =
    list.fold(
      list.repeat(Nil, 6),
      #(take(data, 8), pieces, list.length(pieces) * 6),
      fn(round, _) {
        let #(a, pieces, count) = round
        let #(#(a, count), pieces) =
          list.map_fold(pieces, #(a, count), fn(before, piece) {
            let #(a, count) = before
            let block = <<xor(a, <<count:64>>):bits, piece:bits>>
            let plain = ecb(Aes, key, block, !forward)
            #(#(take(plain, 8), count - 1), drop(plain, 8))
          })
        #(a, pieces, count)
      },
    )
  #(a, bit_array.concat(list.reverse(pieces)))
}

fn unwrap(key, iv, data, forward) -> Result(BitArray, Nil) {
  let size = bit_array.byte_size(data)
  case size {
    0 -> Ok(<<>>)
    _ if size % 8 != 0 || size < 24 -> Error(Nil)
    _ ->
      case unwrap_rounds(key, data, forward) {
        #(a, plain) if a == iv -> Ok(plain)
        _ -> Error(Nil)
      }
  }
}

fn wrap_padded(key, iv, data, forward) -> Result(BitArray, Nil) {
  let size = bit_array.byte_size(data)
  let padded = <<data:bits, zeros({ 8 - size % 8 } % 8):bits>>
  let a = <<iv:bits, size:32>>
  case size {
    0 -> Ok(<<>>)
    _ if size <= 8 -> Ok(ecb(Aes, key, <<a:bits, padded:bits>>, forward))
    _ -> Ok(wrap_rounds(key, a, padded, forward))
  }
}

fn unwrap_padded(key, iv, data, forward) -> Result(BitArray, Nil) {
  let size = bit_array.byte_size(data)
  let opened = case size {
    0 -> Ok(#(<<iv:bits, 0:32>>, <<>>))
    16 -> {
      let plain = ecb(Aes, key, data, !forward)
      Ok(#(take(plain, 8), drop(plain, 8)))
    }
    _ if size % 8 != 0 || size < 16 -> Error(Nil)
    _ -> Ok(unwrap_rounds(key, data, forward))
  }
  use #(a, plain) <- result.try(opened)
  let length = bit_array.byte_size(plain)
  case a {
    <<first:bytes-4, wanted:32>>
      if first == iv && wanted <= length && wanted > length - 8
    -> {
      let padding = length - wanted
      case drop(plain, wanted) == zeros(padding) {
        True -> Ok(take(plain, wanted))
        False -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  }
}

const des_wrap_iv = <<0x4adda22c79e82105:64>>

fn des_wrap(key, data, random) -> Result(BitArray, Nil) {
  case bit_array.byte_size(data) % 8 {
    0 -> {
      let check = take(sha1(data), 8)
      let inner = cbc(Des, key, random, <<data:bits, check:bits>>, True)
      let turned = reversed(<<random:bits, inner:bits>>)
      Ok(cbc(Des, key, des_wrap_iv, turned, True))
    }
    _ -> Error(Nil)
  }
}

fn des_unwrap(key, data) -> Result(BitArray, Nil) {
  let size = bit_array.byte_size(data)
  case size % 8 == 0 && size >= 24 {
    True -> {
      let turned = reversed(cbc(Des, key, des_wrap_iv, data, False))
      let plain = cbc(Des, key, take(turned, 8), drop(turned, 8), False)
      let out = take(plain, size - 16)
      case drop(plain, size - 16) == take(sha1(out), 8) {
        True -> Ok(out)
        False -> Error(Nil)
      }
    }
    False -> Error(Nil)
  }
}

// the tag, or an error if it isn't the one that came with the message
fn tagged(out, tag, encrypts, extra: Extra) {
  let tag = take(tag, extra.tag_size)
  case encrypts || tag == extra.tag {
    True -> Ok(#(out, tag))
    False -> Error(Nil)
  }
}

// rfc 3610
fn ccm(family, key, iv, data, encrypts, extra: Extra) {
  let size = bit_array.byte_size(data)
  let width = 15 - bit_array.byte_size(iv)
  let counter = <<{ width - 1 }, iv:bits, 0:size({ width * 8 })>>
  let out = ctr(family, key, counted(counter, 1), data)
  let plain = coded_half(encrypts, out, data)
  let aad = bit_array.concat(extra.aad)
  let aad_size = bit_array.byte_size(aad)
  let flag = case aad_size {
    0 -> 0
    _ -> 64
  }
  let flags = flag + { extra.tag_size - 2 } / 2 * 8 + width - 1
  let first = <<flags, iv:bits, size:size({ width * 8 })>>
  let aad = case aad_size {
    0 -> <<>>
    _ if aad_size < 0xff00 -> filled(<<aad_size:16, aad:bits>>)
    _ -> filled(<<0xfffe:16, aad_size:32, aad:bits>>)
  }
  let blocks = <<first:bits, aad:bits, filled(plain):bits>>
  let sum = last_block(cbc(family, key, <<0:128>>, blocks, True), 16, <<>>)
  tagged(out, xor(sum, ecb(family, key, counter, True)), encrypts, extra)
}

// rfc 5297
fn siv(key, data, encrypts, extra: Extra) {
  let half = bit_array.byte_size(key) / 2
  let mac_key = take(key, half)
  let key = drop(key, half)
  let code = fn(tag, data) {
    case tag {
      <<a:64, _:1, b:31, _:1, c:31>> ->
        ctr(Aes, key, <<a:64, 0:1, b:31, 0:1, c:31>>, data)
      _ -> <<>>
    }
  }
  let plain = case encrypts {
    True -> data
    False -> code(extra.tag, data)
  }
  let mixed =
    list.fold(extra.aad, number(cmac(mac_key, <<0:128>>)), fn(sum, aad) {
      int.bitwise_exclusive_or(doubled(sum), number(cmac(mac_key, aad)))
    })
  let size = bit_array.byte_size(plain)
  let last = case size >= 16 {
    True -> <<
      take(plain, size - 16):bits,
      xor(drop(plain, size - 16), <<mixed:128>>):bits,
    >>
    False -> xor(ended_with_one(plain), <<{ doubled(mixed) }:128>>)
  }
  let tag = cmac(mac_key, last)
  case encrypts {
    True -> tagged(code(tag, data), tag, True, extra)
    False -> tagged(plain, tag, False, extra)
  }
}

// rfc 8452
fn gcm_siv(key, iv, data, encrypts, extra: Extra) {
  let derived = fn(counts) {
    list.map(counts, fn(count) {
      take(ecb(Aes, key, <<count:little-32, iv:bits>>, True), 8)
    })
    |> bit_array.concat
  }
  let mac_key = derived([0, 1])
  let key =
    derived(case bit_array.byte_size(key) {
      16 -> [2, 3]
      24 -> [2, 3, 4]
      _ -> [2, 3, 4, 5]
    })
  let code = fn(tag, data) {
    case tag {
      <<front:bytes-15, last>> -> {
        let counter = <<front:bits, { int.bitwise_or(last, 128) }>>
        let size = bit_array.byte_size(data)
        xor(data, take(key_stream(key, counter, { size + 15 } / 16, Aes), size))
      }
      _ -> <<>>
    }
  }
  let plain = case encrypts {
    True -> data
    False -> code(extra.tag, data)
  }
  let aad = bit_array.concat(extra.aad)
  let sizes = <<
    bit_array.bit_size(aad):little-64,
    bit_array.bit_size(plain):little-64,
  >>
  // gcm's checksum with everything back to front
  let h = case mac_key {
    <<h:little-128>> -> field_product(h, int.bitwise_shift_left(1, 126))
    _ -> 0
  }
  let sum =
    <<filled(aad):bits, filled(plain):bits, sizes:bits>>
    |> sum_backwards(h, 0)
  let masked = xor(<<sum:little-128>>, <<iv:bits, 0:32>>)
  let tag = case masked {
    <<front:bytes-15, _:1, last:7>> -> ecb(Aes, key, <<front:bits, last>>, True)
    _ -> <<>>
  }
  case encrypts {
    True -> tagged(code(tag, data), tag, True, extra)
    False -> tagged(plain, tag, False, extra)
  }
}

fn sum_backwards(blocks: BitArray, h: Int, sum: Int) -> Int {
  case blocks {
    <<block:little-128, rest:bits>> ->
      int.bitwise_exclusive_or(sum, block)
      |> field_product(h)
      |> sum_backwards(rest, h, _)
    _ -> sum
  }
}

// ---- helpers ----

fn des_key(family: Family, key: BitArray) -> BitArray {
  case family, key {
    Des, <<first:bytes-8, _:bytes-8>> -> <<key:bits, first:bits>>
    _, _ -> key
  }
}

// of what went in and what came out, the encrypted one
fn coded_half(encrypts: Bool, given: BitArray, out: BitArray) -> BitArray {
  case encrypts {
    True -> out
    False -> given
  }
}

fn take(bytes: BitArray, size: Int) -> BitArray {
  slice(bytes, 0, size)
}

fn drop(bytes: BitArray, size: Int) -> BitArray {
  slice(bytes, size, bit_array.byte_size(bytes) - size)
}

fn slice(bytes: BitArray, at: Int, size: Int) -> BitArray {
  bit_array.slice(bytes, at, size) |> result.unwrap(<<>>)
}

// whole blocks, and what comes after them
fn split(bytes: BitArray, block: Int) -> #(BitArray, BitArray) {
  let size = bit_array.byte_size(bytes)
  let whole = size / block * block
  #(take(bytes, whole), drop(bytes, whole))
}

fn split_before_last(bytes: BitArray, block: Int) -> #(BitArray, BitArray) {
  let size = bit_array.byte_size(bytes)
  case size > 0 && size % block == 0 {
    True -> #(take(bytes, size - block), drop(bytes, size - block))
    False -> split(bytes, block)
  }
}

fn last_block(bytes: BitArray, block: Int, otherwise: BitArray) -> BitArray {
  case bit_array.byte_size(bytes) >= block {
    True -> drop(bytes, bit_array.byte_size(bytes) - block)
    False -> otherwise
  }
}

fn eights(bytes: BitArray) -> List(BitArray) {
  case bytes {
    <<piece:bytes-8, rest:bits>> -> [piece, ..eights(rest)]
    _ -> []
  }
}

fn zeros(size: Int) -> BitArray {
  <<0:size({ size * 8 })>>
}

// with zeros up to a whole block
fn filled(bytes: BitArray) -> BitArray {
  case bit_array.byte_size(bytes) % 16 {
    0 -> bytes
    over -> <<bytes:bits, zeros(16 - over):bits>>
  }
}

// a last block that isn't whole, with a single bit after it
fn ended_with_one(bytes: BitArray) -> BitArray {
  filled(<<bytes:bits, 128>>)
}

fn reversed(bytes: BitArray) -> BitArray {
  let size = bit_array.bit_size(bytes)
  case bytes {
    <<number:little-size(size)>> -> <<number:size(size)>>
    _ -> bytes
  }
}

fn without_padding(block: BitArray, size: Int) -> Result(BitArray, Nil) {
  use padding <- result.try(case drop(block, size - 1) {
    <<count>> if count >= 1 && count <= size -> Ok(count)
    _ -> Error(Nil)
  })
  let expected = bit_array.concat(list.repeat(<<padding>>, padding))
  case drop(block, size - padding) == expected {
    True -> Ok(take(block, size - padding))
    False -> Error(Nil)
  }
}

fn number(block: BitArray) -> Int {
  case block {
    <<number:128>> -> number
    _ -> 0
  }
}

fn encrypted_number(family, key, block) -> Int {
  number(ecb(family, key, block, True))
}

const top = 0x80000000000000000000000000000000

// times two in the field that cmac and ocb use
fn doubled(number: Int) -> Int {
  let shifted =
    int.bitwise_shift_left(number, 1) |> int.bitwise_and(top * 2 - 1)
  case number >= top {
    True -> int.bitwise_exclusive_or(shifted, 0x87)
    False -> shifted
  }
}

fn halved(number: Int) -> Int {
  let shifted = int.bitwise_shift_right(number, 1)
  case int.bitwise_and(number, 1) {
    0 -> shifted
    _ ->
      int.bitwise_shift_right(int.bitwise_exclusive_or(number, 0x87), 1)
      |> int.bitwise_or(top)
  }
}

fn sum_blocks(blocks: BitArray, sum: Int) -> Int {
  case blocks {
    <<block:128, rest:bits>> ->
      sum_blocks(rest, int.bitwise_exclusive_or(sum, block))
    _ -> sum
  }
}

fn counted(counter: BitArray, by: Int) -> BitArray {
  <<{ number(counter) + by }:128>>
}

fn counted_32(counter: BitArray, by: Int) -> BitArray {
  case counter {
    <<front:bytes-12, count:32>> -> <<front:bits, { count + by }:32>>
    _ -> counter
  }
}

// the vm counts in all 16 bytes, so stop where the last four start over
fn ctr_32(family, key, counter: BitArray, data: BitArray) -> BitArray {
  let until = case counter {
    <<_:bytes-12, count:32>> -> { 0x100000000 - count } * 16
    _ -> 0
  }
  case bit_array.byte_size(data) <= until {
    True -> ctr(family, key, counter, data)
    False -> <<
      ctr(family, key, counter, take(data, until)):bits,
      ctr(family, key, counted_32(counter, until / 16), drop(data, until)):bits,
    >>
  }
}

// rfc 7253's first offset for a nonce
fn first_offset(family, key, iv, tag_size) -> Int {
  let size = bit_array.bit_size(iv)
  let nonce = <<
    { tag_size * 8 % 128 }:7,
    0:size({ 120 - size }),
    1:1,
    iv:bits,
  >>
  case nonce {
    <<front:bits-122, bottom:6>> ->
      case ecb(family, key, <<front:bits, 0:6>>, True) {
        <<first:64, second:64>> as top -> {
          let mixed =
            int.bitwise_exclusive_or(
              first,
              int.bitwise_shift_left(first, 8)
                |> int.bitwise_or(int.bitwise_shift_right(second, 56))
                |> int.bitwise_and(0xffffffffffffffff),
            )
          let stretched = <<top:bits, mixed:64>>
          case stretched {
            <<_:size(bottom), offset:128, _:bits>> -> offset
            _ -> 0
          }
        }
        _ -> 0
      }
    _ -> 0
  }
}

@external(erlang, "spark_cipher_ffi", "ecb")
fn ecb(
  family: Family,
  key: BitArray,
  data: BitArray,
  encrypts: Bool,
) -> BitArray

@external(erlang, "spark_cipher_ffi", "cbc")
fn cbc(
  family: Family,
  key: BitArray,
  iv: BitArray,
  data: BitArray,
  encrypts: Bool,
) -> BitArray

@external(erlang, "spark_cipher_ffi", "ctr")
fn ctr(
  family: Family,
  key: BitArray,
  counter: BitArray,
  data: BitArray,
) -> BitArray

@external(erlang, "spark_cipher_ffi", "chacha")
fn chacha(key: BitArray, counter: BitArray, data: BitArray) -> BitArray

@external(erlang, "spark_cipher_ffi", "cfb")
fn cfb(
  family: Family,
  key: BitArray,
  iv: BitArray,
  data: BitArray,
  encrypts: Bool,
) -> BitArray

@external(erlang, "spark_cipher_ffi", "cfb_small")
fn cfb_small(
  family: Family,
  key: BitArray,
  iv: BitArray,
  data: BitArray,
  encrypts: Bool,
  bits: Int,
) -> #(BitArray, BitArray)

@external(erlang, "spark_cipher_ffi", "xor_bytes")
fn xor(a: BitArray, b: BitArray) -> BitArray

@external(erlang, "spark_cipher_ffi", "field_product")
fn field_product(a: Int, b: Int) -> Int

@external(erlang, "spark_cipher_ffi", "ghash")
fn ghash(
  family: Family,
  key: BitArray,
  h: Int,
  sum: Int,
  blocks: BitArray,
) -> Int

@external(erlang, "spark_cipher_ffi", "poly1305")
fn poly1305(sum: Int, r: Int, blocks: BitArray) -> Int

@external(erlang, "spark_cipher_ffi", "cmac")
fn cmac(key: BitArray, data: BitArray) -> BitArray

@external(erlang, "spark_cipher_ffi", "sha1")
fn sha1(data: BitArray) -> BitArray

@external(erlang, "spark_cipher_ffi", "tweaks")
fn tweaks(
  gb: Bool,
  first: BitArray,
  count: Int,
  masks: List(BitArray),
) -> #(BitArray, BitArray)

@external(erlang, "spark_cipher_ffi", "offsets")
fn offsets_after(
  offset: Int,
  number: Int,
  count: Int,
  l: Int,
) -> #(BitArray, Int)

@external(erlang, "spark_cipher_ffi", "count")
fn key_stream(
  key: BitArray,
  counter: BitArray,
  blocks: Int,
  family: Family,
) -> BitArray

@external(erlang, "erlang", "term_to_binary")
pub fn pack(state: State) -> BitArray

/// `data` has to come from `pack`
@external(erlang, "erlang", "binary_to_term")
pub fn unpack(data: BitArray) -> State
