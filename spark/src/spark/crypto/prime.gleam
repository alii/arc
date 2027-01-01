//// big primes: whether a number is one, and new ones

import gleam/int
import gleam/list
import spark/crypto/key
import spark/tls/der

type Algorithm {
  Sha256
}

/// whether a number is a prime. Each round finds at least three in four of the
/// numbers that aren't, whoever made them
pub fn is_prime(number: Int, rounds: Int) -> Bool {
  case number < 2 || has_small_factor(number, small_primes) {
    True -> list.contains(small_primes, number)
    // nothing smaller divides it, so it's the first one that could
    False if number < 1_018_081 -> True
    False -> {
      let #(odd, halvings) = halve(number - 1, 0)
      passes(number, odd, halvings, rounds)
    }
  }
}

fn has_small_factor(number: Int, primes: List(Int)) -> Bool {
  case primes {
    [] -> False
    [prime, ..rest] -> number % prime == 0 || has_small_factor(number, rest)
  }
}

fn halve(number: Int, times: Int) -> #(Int, Int) {
  case number % 2 {
    0 -> halve(number / 2, times + 1)
    _ -> #(number, times)
  }
}

// Miller and Rabin's test. What a round starts from comes from a digest of the
// number, so nobody can pick a number with that in mind
fn passes(number: Int, odd: Int, halvings: Int, rounds: Int) -> Bool {
  case rounds {
    0 -> True
    _ -> {
      let seed =
        hash(Sha256, <<rounds:32, der.unsigned_bytes(number):bits>>)
        |> der.number
      let start = key.power(2 + seed % { number - 3 }, odd, number)
      { start == 1 || squares_to_minus_one(start, number, halvings) }
      && passes(number, odd, halvings, rounds - 1)
    }
  }
}

fn squares_to_minus_one(value: Int, number: Int, halvings: Int) -> Bool {
  case halvings {
    0 -> False
    _ ->
      value == number - 1
      || squares_to_minus_one(value * value % number, number, halvings - 1)
  }
}

@external(erlang, "crypto", "hash")
fn hash(algorithm: Algorithm, data: BitArray) -> BitArray

const generating_rounds = 32

/// a random one of so many bits. If `safe` is set, half of it is a prime too. If
/// `add` isn't 0, dividing by that leaves `remainder`
pub fn make(bits: Int, safe: Bool, add: Int, remainder: Int) -> Int {
  let top = int.bitwise_shift_left(1, bits - 1)
  let random = random_below(top)
  let #(first, step) = case add, safe {
    // the two highest bits are set, so that the product of two of them is as
    // long as it should be
    0, False if bits > 2 -> #(
      int.bitwise_or(int.bitwise_or(top + random, top / 2), 1),
      2,
    )
    0, True if bits > 3 -> #(
      int.bitwise_or(int.bitwise_or(top + random, top / 2), 3),
      4,
    )
    0, _ -> #(top + random, 1)
    _, _ -> {
      let start = top + random
      let start = start - start % add + remainder
      case start < top {
        True -> #(start + add, add)
        False -> #(start, add)
      }
    }
  }
  let end = case add {
    0 -> int.bitwise_shift_left(top, 1)
    // openssl lets these get longer
    _ -> first + 4096 * add
  }
  case search(first, step, safe, end, 4096) {
    Ok(prime) -> prime
    Error(Nil) -> make(bits, safe, add, remainder)
  }
}

fn search(
  number: Int,
  step: Int,
  safe: Bool,
  end: Int,
  tries: Int,
) -> Result(Int, Nil) {
  case tries == 0 || number >= end {
    True -> Error(Nil)
    False ->
      case fits(number, safe) {
        True -> Ok(number)
        False -> search(number + step, step, safe, end, tries - 1)
      }
  }
}

// one quick round of each comes before the rest
fn fits(number: Int, safe: Bool) -> Bool {
  let half = number / 2
  case safe {
    False -> is_prime(number, 1) && is_prime(number, generating_rounds)
    True ->
      {
        number < 1_000_000
        || !has_small_factor(number, small_primes)
        && !has_small_factor(half, small_primes)
      }
      && is_prime(half, 1)
      && is_prime(number, generating_rounds)
      && is_prime(half, generating_rounds)
  }
}

/// a random number from 0 up to but not including `end`
pub fn random_below(end: Int) -> Int {
  let bits = key.bit_size(der.unsigned_bytes(end))
  let bytes = { bits + 7 } / 8
  let extra = bytes * 8 - bits
  let assert <<_:size(extra), number:size(bits)>> = random_bytes(bytes)
  case number < end {
    True -> number
    False -> random_below(end)
  }
}

/// not to be called where spark has to be pure
@external(erlang, "crypto", "strong_rand_bytes")
pub fn random_bytes(count: Int) -> BitArray

const small_primes = [
  2,
  3,
  5,
  7,
  11,
  13,
  17,
  19,
  23,
  29,
  31,
  37,
  41,
  43,
  47,
  53,
  59,
  61,
  67,
  71,
  73,
  79,
  83,
  89,
  97,
  101,
  103,
  107,
  109,
  113,
  127,
  131,
  137,
  139,
  149,
  151,
  157,
  163,
  167,
  173,
  179,
  181,
  191,
  193,
  197,
  199,
  211,
  223,
  227,
  229,
  233,
  239,
  241,
  251,
  257,
  263,
  269,
  271,
  277,
  281,
  283,
  293,
  307,
  311,
  313,
  317,
  331,
  337,
  347,
  349,
  353,
  359,
  367,
  373,
  379,
  383,
  389,
  397,
  401,
  409,
  419,
  421,
  431,
  433,
  439,
  443,
  449,
  457,
  461,
  463,
  467,
  479,
  487,
  491,
  499,
  503,
  509,
  521,
  523,
  541,
  547,
  557,
  563,
  569,
  571,
  577,
  587,
  593,
  599,
  601,
  607,
  613,
  617,
  619,
  631,
  641,
  643,
  647,
  653,
  659,
  661,
  673,
  677,
  683,
  691,
  701,
  709,
  719,
  727,
  733,
  739,
  743,
  751,
  757,
  761,
  769,
  773,
  787,
  797,
  809,
  811,
  821,
  823,
  827,
  829,
  839,
  853,
  857,
  859,
  863,
  877,
  881,
  883,
  887,
  907,
  911,
  919,
  929,
  937,
  941,
  947,
  953,
  967,
  971,
  977,
  983,
  991,
  997,
]
