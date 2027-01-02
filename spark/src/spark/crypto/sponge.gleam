//// what comes out of Keccak besides SHA-3 and SHAKE: NIST SP 800-185 and
//// RFC 9861

import gleam/bit_array

@external(erlang, "spark_keccak_ffi", "sponge")
fn sponge(
  rounds: Int,
  rate: Int,
  suffix: Int,
  data: BitArray,
  size: Int,
) -> BitArray

/// how many bits hard it is to break
pub type Strength {
  Bits128
  Bits256
}

fn rate(strength: Strength) -> Int {
  case strength {
    Bits128 -> 168
    Bits256 -> 136
  }
}

/// with `name` for what NIST builds on it, and `customization` for anyone else
pub fn cshake(
  strength: Strength,
  name: BitArray,
  customization: BitArray,
  data: BitArray,
  size: Int,
) -> BitArray {
  let rate = rate(strength)
  case name, customization {
    <<>>, <<>> -> sponge(24, rate, 0x1f, data, size)
    _, _ -> {
      let head =
        padded(<<encoded(name):bits, encoded(customization):bits>>, rate)
      sponge(24, rate, 0x04, <<head:bits, data:bits>>, size)
    }
  }
}

/// `is_xof` is for when the size isn't known from the start
pub fn kmac(
  strength: Strength,
  key: BitArray,
  customization: BitArray,
  data: BitArray,
  size: Int,
  is_xof: Bool,
) -> BitArray {
  let written = case is_xof {
    True -> 0
    False -> size * 8
  }
  let data = <<
    padded(encoded(key), rate(strength)):bits,
    data:bits,
    right_encode(written):bits,
  >>
  cshake(strength, <<"KMAC">>, customization, data, size)
}

fn encoded(bytes: BitArray) -> BitArray {
  <<left_encode(bit_array.byte_size(bytes) * 8):bits, bytes:bits>>
}

fn padded(bytes: BitArray, rate: Int) -> BitArray {
  let bytes = <<left_encode(rate):bits, bytes:bits>>
  let zeros = { rate - bit_array.byte_size(bytes) % rate } % rate
  <<bytes:bits, 0:size(zeros)-unit(8)>>
}

fn left_encode(number: Int) -> BitArray {
  let bytes = at_least_one(number)
  <<bit_array.byte_size(bytes), bytes:bits>>
}

fn right_encode(number: Int) -> BitArray {
  let bytes = at_least_one(number)
  <<bytes:bits, bit_array.byte_size(bytes)>>
}

fn at_least_one(number: Int) -> BitArray {
  binary_encode(number)
}

@external(erlang, "binary", "encode_unsigned")
fn binary_encode(number: Int) -> BitArray

/// SHAKE with half the rounds
pub fn turboshake(
  strength: Strength,
  domain: Int,
  data: BitArray,
  size: Int,
) -> BitArray {
  sponge(12, rate(strength), domain, data, size)
}

/// a tree of TurboSHAKEs over pieces of the data
pub fn kangaroo(
  strength: Strength,
  customization: BitArray,
  data: BitArray,
  size: Int,
) -> BitArray {
  let length = short_encode(bit_array.byte_size(customization))
  let data = <<data:bits, customization:bits, length:bits>>
  case data {
    <<first:bytes-size(8192), rest:bytes>> if rest != <<>> -> {
      let #(leaves, count) = leaves(strength, rest, <<>>, 0)
      let node = <<
        first:bits,
        3,
        0:56,
        leaves:bits,
        short_encode(count):bits,
        0xff,
        0xff,
      >>
      turboshake(strength, 0x06, node, size)
    }
    _ -> turboshake(strength, 0x07, data, size)
  }
}

fn leaves(
  strength: Strength,
  data: BitArray,
  seen: BitArray,
  count: Int,
) -> #(BitArray, Int) {
  let leaf = fn(piece) {
    let size = case strength {
      Bits128 -> 32
      Bits256 -> 64
    }
    <<seen:bits, turboshake(strength, 0x0b, piece, size):bits>>
  }
  case data {
    <<piece:bytes-size(8192), rest:bytes>> if rest != <<>> ->
      leaves(strength, rest, leaf(piece), count + 1)
    _ -> #(leaf(data), count + 1)
  }
}

// which has nothing for zero, unlike the one of NIST
fn short_encode(number: Int) -> BitArray {
  case number {
    0 -> <<0>>
    _ -> right_encode(number)
  }
}
