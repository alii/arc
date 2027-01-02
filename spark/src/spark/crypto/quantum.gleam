//// the three families of keys that a quantum computer doesn't break, seen as
//// one: ML-DSA and SLH-DSA sign, and ML-KEM makes secrets

import gleam/bit_array
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import spark/crypto/mldsa
import spark/crypto/mlkem
import spark/crypto/slhdsa

pub type Kind {
  MlDsa(mldsa.Kind)
  MlKem(mlkem.Kind)
  SlhDsa(slhdsa.Kind)
}

/// a seed is what all of a key is made from. SLH-DSA has none, and a key of the
/// others can come without it
pub type Private {
  Private(seed: Option(BitArray), expanded: BitArray)
}

fn kinds() -> List(Kind) {
  let dsa = [mldsa.MlDsa44, mldsa.MlDsa65, mldsa.MlDsa87] |> list.map(MlDsa)
  let kem = [mlkem.MlKem512, mlkem.MlKem768, mlkem.MlKem1024] |> list.map(MlKem)
  let slh = {
    use family <- list.flat_map([slhdsa.Sha2, slhdsa.Shake])
    use strength <- list.flat_map([128, 192, 256])
    use speed <- list.map([slhdsa.Small, slhdsa.Fast])
    SlhDsa(slhdsa.Kind(family:, strength:, speed:))
  }
  list.flatten([dsa, kem, slh])
}

/// node's name for it
pub fn name(kind: Kind) -> String {
  case kind {
    MlDsa(mldsa.MlDsa44) -> "ml-dsa-44"
    MlDsa(mldsa.MlDsa65) -> "ml-dsa-65"
    MlDsa(mldsa.MlDsa87) -> "ml-dsa-87"
    MlKem(mlkem.MlKem512) -> "ml-kem-512"
    MlKem(mlkem.MlKem768) -> "ml-kem-768"
    MlKem(mlkem.MlKem1024) -> "ml-kem-1024"
    SlhDsa(slhdsa.Kind(family:, strength:, speed:)) -> {
      let family = case family {
        slhdsa.Sha2 -> "sha2"
        slhdsa.Shake -> "shake"
      }
      let speed = case speed {
        slhdsa.Small -> "s"
        slhdsa.Fast -> "f"
      }
      "slh-dsa-" <> family <> "-" <> int.to_string(strength) <> speed
    }
  }
}

pub fn named(wanted: String) -> Result(Kind, Nil) {
  list.find(kinds(), fn(kind) { name(kind) == wanted })
}

pub fn oid(kind: Kind) -> String {
  let signs = "2.16.840.1.101.3.4.3."
  let hides = "2.16.840.1.101.3.4.4."
  case kind {
    MlDsa(mldsa.MlDsa44) -> signs <> "17"
    MlDsa(mldsa.MlDsa65) -> signs <> "18"
    MlDsa(mldsa.MlDsa87) -> signs <> "19"
    MlKem(mlkem.MlKem512) -> hides <> "1"
    MlKem(mlkem.MlKem768) -> hides <> "2"
    MlKem(mlkem.MlKem1024) -> hides <> "3"
    SlhDsa(slhdsa.Kind(family:, strength:, speed:)) -> {
      let family = case family {
        slhdsa.Sha2 -> 20
        slhdsa.Shake -> 26
      }
      let speed = case speed {
        slhdsa.Small -> 0
        slhdsa.Fast -> 1
      }
      signs <> int.to_string(family + { strength - 128 } / 32 + speed)
    }
  }
}

pub fn by_oid(wanted: String) -> Result(Kind, Nil) {
  list.find(kinds(), fn(kind) { oid(kind) == wanted })
}

pub fn public_size(kind: Kind) -> Int {
  case kind {
    MlDsa(kind) -> mldsa.public_size(kind)
    MlKem(kind) -> mlkem.public_size(kind)
    SlhDsa(kind) -> slhdsa.public_size(kind)
  }
}

fn private_size(kind: Kind) -> Int {
  case kind {
    MlDsa(kind) -> mldsa.private_size(kind)
    MlKem(kind) -> mlkem.private_size(kind)
    SlhDsa(kind) -> slhdsa.private_size(kind)
  }
}

pub fn seed_size(kind: Kind) -> Option(Int) {
  case kind {
    MlDsa(_) -> Some(32)
    MlKem(_) -> Some(64)
    SlhDsa(_) -> None
  }
}

pub fn is_public(kind: Kind, public: BitArray) -> Bool {
  bit_array.byte_size(public) == public_size(kind)
  && case kind {
    MlKem(kind) -> mlkem.is_public(kind, public)
    MlDsa(_) | SlhDsa(_) -> True
  }
}

/// how many random bytes a new key takes
pub fn random_size(kind: Kind) -> Int {
  case kind {
    // three quarters of the private half are random, and the rest is a hash
    SlhDsa(kind) -> slhdsa.private_size(kind) * 3 / 4
    MlDsa(_) | MlKem(_) -> option.unwrap(seed_size(kind), 0)
  }
}

/// both halves of the key that these bytes make
pub fn make(kind: Kind, random: BitArray) -> #(BitArray, Private) {
  let #(public, expanded) = case kind {
    MlDsa(kind) -> mldsa.keys(kind, random)
    MlKem(kind) -> mlkem.keys(kind, random)
    SlhDsa(kind) -> slhdsa.keys(kind, random)
  }
  let seed = option.map(seed_size(kind), fn(_size) { random })
  #(public, Private(seed:, expanded:))
}

pub fn from_seed(
  kind: Kind,
  seed: BitArray,
) -> Result(#(BitArray, Private), Nil) {
  case seed_size(kind) == Some(bit_array.byte_size(seed)) {
    True -> Ok(make(kind, seed))
    False -> Error(Nil)
  }
}

pub fn from_expanded(
  kind: Kind,
  expanded: BitArray,
) -> Result(#(BitArray, Private), Nil) {
  use <- bool.guard(
    bit_array.byte_size(expanded) != private_size(kind),
    Error(Nil),
  )
  use public <- result.map(case kind {
    MlDsa(kind) -> mldsa.public_of(kind, expanded)
    MlKem(kind) -> mlkem.public_of(kind, expanded)
    SlhDsa(kind) -> slhdsa.public_of(kind, expanded)
  })
  #(public, Private(seed: None, expanded:))
}

/// the shortest bytes that say all of a private key, if it has them
pub fn raw(kind: Kind, private: Private) -> Option(BitArray) {
  case kind {
    SlhDsa(_) -> Some(private.expanded)
    MlDsa(_) | MlKem(_) -> private.seed
  }
}

/// what `raw` gave, read again
pub fn from_raw(
  kind: Kind,
  private: BitArray,
) -> Result(#(BitArray, Private), Nil) {
  case kind {
    SlhDsa(_) -> from_expanded(kind, private)
    MlDsa(_) | MlKem(_) -> from_seed(kind, private)
  }
}

/// how many random bytes a signature takes
pub fn salt_size(kind: Kind) -> Int {
  case kind {
    SlhDsa(kind) -> slhdsa.public_size(kind) / 2
    MlDsa(_) | MlKem(_) -> 32
  }
}

pub fn sign(
  kind: Kind,
  private: Private,
  context: BitArray,
  message: BitArray,
  random: BitArray,
) -> Result(BitArray, Nil) {
  case kind {
    MlDsa(kind) -> mldsa.sign(kind, private.expanded, context, message, random)
    SlhDsa(kind) ->
      slhdsa.sign(kind, private.expanded, context, message, random)
    MlKem(_) -> Error(Nil)
  }
}

pub fn verify(
  kind: Kind,
  public: BitArray,
  context: BitArray,
  message: BitArray,
  signature: BitArray,
) -> Bool {
  case kind {
    MlDsa(kind) -> mldsa.verify(kind, public, context, message, signature)
    SlhDsa(kind) -> slhdsa.verify(kind, public, context, message, signature)
    MlKem(_) -> False
  }
}
