//// Diffie-Hellman over the numbers below a prime

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import spark/crypto/key.{type DhGroup, type Key, DhGroup}
import spark/crypto/prime
import spark/tls/der

/// the groups of RFC 2409 and RFC 3526: the name that node has for one, how many
/// bits its prime has, the number that makes it one, and how many bits openssl
/// gives a private key
const groups = [
  #("modp1", 768, 149_686, None),
  #("modp2", 1024, 129_093, None),
  #("modp5", 1536, 741_804, Some(200)),
  #("modp14", 2048, 124_476, Some(225)),
  #("modp15", 3072, 1_690_314, Some(275)),
  #("modp16", 4096, 240_904, Some(325)),
  #("modp17", 6144, 929_484, Some(375)),
  #("modp18", 8192, 4_743_158, Some(400)),
]

pub fn named(name: String) -> Result(DhGroup, Nil) {
  use #(_, bits, number, length) <- result.map(
    list.find(groups, fn(group) { group.0 == name }),
  )
  DhGroup(p: known_prime(bits, number), g: 2, q: None, length:)
}

/// with the length of a private key, if openssl knows the group
pub fn group(p: Int, g: Int) -> DhGroup {
  let length = {
    use <- bool.guard(g != 2, Error(Nil))
    let size = key.bit_size(der.unsigned_bytes(p))
    use #(_, bits, number, length) <- result.try(
      list.find(groups, fn(group) { group.1 == size }),
    )
    case known_prime(bits, number) == p {
      True -> option.to_result(length, Nil)
      False -> Error(Nil)
    }
  }
  DhGroup(p:, g:, q: None, length: option.from_result(length))
}

fn is_known(group: DhGroup) -> Bool {
  option.is_some(group.length) && group == dh_group(group)
}

fn dh_group(like: DhGroup) -> DhGroup {
  group(like.p, like.g)
}

// 64 ones, then digits of pi, then 64 ones
fn known_prime(bits: Int, number: Int) -> Int {
  let power = int.bitwise_shift_left(1, _)
  power(bits) - power(bits - 64) - 1 + power(64) * { pi(bits - 130) + number }
}

// pi times two to the power of `bits`, by Machin's formula
fn pi(bits: Int) -> Int {
  let one = int.bitwise_shift_left(1, bits + 32)
  let sum = 16 * arctan(one, 5) - 4 * arctan(one, 239)
  int.bitwise_shift_right(sum, 32)
}

fn arctan(one: Int, over: Int) -> Int {
  let first = one / over
  arctan_from(first, 0 - over * over, 1, 0)
}

fn arctan_from(power: Int, step: Int, divisor: Int, sum: Int) -> Int {
  case power {
    0 -> sum
    _ -> arctan_from(power / step, step, divisor + 2, sum + power / divisor)
  }
}

/// what's wrong with the group, by openssl's numbers
pub fn check(group: DhGroup) -> Int {
  let DhGroup(p:, g:, ..) = group
  use <- bool.guard(is_known(group), 0)
  let size = key.bit_size(der.unsigned_bytes(p))
  let found = fn(wrong, number) {
    case wrong {
      True -> number
      False -> 0
    }
  }
  let rounds = case size > 2048 {
    True -> 128
    False -> 64
  }
  let is_prime = prime.is_prime(p, rounds)
  found(!is_prime, 1)
  + found(is_prime && !prime.is_prime(p / 2, rounds), 2)
  + found(g <= 1 || g >= p - 1, 8)
  + found(size < 512, 128)
  + found(size > 10_000, 256)
}

pub type PeerFault {
  TooSmall
  TooLarge
  Invalid
  Failed
}

pub fn check_peer(group: DhGroup, peer: Int) -> Result(Nil, PeerFault) {
  let DhGroup(p:, q:, ..) = group
  use <- bool.guard(peer <= 1, Error(TooSmall))
  use <- bool.guard(peer >= p - 1, Error(TooLarge))
  let q = case is_known(group) {
    True -> Some(p / 2)
    False -> q
  }
  case q {
    Some(q) ->
      case key.power(peer, q, p) == 1 {
        True -> Ok(Nil)
        False -> Error(Invalid)
      }
    None -> Ok(Nil)
  }
}

/// as long as the prime
pub fn secret(
  group: DhGroup,
  private: Int,
  peer: Int,
) -> Result(BitArray, PeerFault) {
  use Nil <- result.try(check_peer(group, peer))
  use <- bool.guard(!is_usable(group), Error(Failed))
  case key.power(peer, private, group.p) {
    secret if secret <= 1 -> Error(Failed)
    secret ->
      Ok(der.padded(secret, bit_array.byte_size(der.unsigned_bytes(group.p))))
  }
}

/// openssl doesn't make keys for the smallest primes
pub fn is_usable(group: DhGroup) -> Bool {
  let size = key.bit_size(der.unsigned_bytes(group.p))
  size >= 512 && size <= 10_000
}

pub fn public_of(group: DhGroup, private: Int) -> Result(Int, Nil) {
  case is_usable(group) {
    True -> Ok(key.power(group.g, private, group.p))
    False -> Error(Nil)
  }
}

/// a new key. Not to be called where spark has to be pure
pub fn generate(group: DhGroup) -> Result(Key, String) {
  use <- bool.guard(!is_usable(group), Error("modulus too small"))
  let private = new_private(group)
  let public = key.power(group.g, private, group.p)
  // openssl doesn't write down how long the key is
  Ok(key.Dh(
    group: DhGroup(..group, length: None),
    public:,
    private: Some(private),
  ))
}

fn new_private(group: DhGroup) -> Int {
  let DhGroup(p:, g:, q:, length:) = group
  let end = int.bitwise_shift_left(1, _)
  case is_known(group), q {
    True, _ -> 1 + prime.random_below(end(option.unwrap(length, 0)) - 1)
    False, Some(q) -> 1 + prime.random_below(q - 1)
    False, None -> {
      let bits = case length {
        Some(bits) -> bits
        None -> key.bit_size(der.unsigned_bytes(p)) - 1
      }
      let top = end(bits - 1)
      let private = top + prime.random_below(top)
      // an odd one would say a bit about itself
      case g == 2 && p % 8 == 3 {
        True -> private - private % 2
        False -> private
      }
    }
  }
}

/// a group of its own, with a prime of so many bits
pub fn make(bits: Int, generator: Int) -> Result(DhGroup, String) {
  use <- bool.guard(bits < 512, Error("modulus too small"))
  use <- bool.guard(generator <= 1, Error("bad generator"))
  // so that the generator makes half of the numbers
  let #(add, remainder) = case generator {
    2 -> #(24, 23)
    5 -> #(60, 59)
    _ -> #(12, 11)
  }
  let p = prime.make(bits, True, add, remainder)
  Ok(DhGroup(p:, g: generator, q: None, length: None))
}
