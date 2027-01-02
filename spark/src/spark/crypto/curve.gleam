//// the elliptic curves that openssl knows by name, and DER for one

import gleam/bit_array
import gleam/bool
import gleam/list
import gleam/option.{type Option, Some}
import gleam/result
import spark/crypto/point
import spark/tls/der.{type Der, Der}

pub type Curve {
  Curve(
    /// openssl's name for it, or none for one that it doesn't know
    name: String,
    field: Field,
    a: BitArray,
    b: BitArray,
    seed: BitArray,
    /// where it starts, with both coordinates
    base: BitArray,
    order: Int,
    cofactor: Int,
  )
}

pub type Field {
  Prime(Int)
  /// the powers of the polynomial in between its first and its last one
  Binary(degree: Int, powers: List(Int))
}

pub fn names() -> List(String) {
  list.map(named, fn(curve) { curve.0 })
}

/// openssl also takes the names that NIST has for some
pub fn by_name(name: String) -> Result(Curve, Nil) {
  let name = case name {
    "P-256" -> "prime256v1"
    "P-192" -> "prime192v1"
    "P-224" -> "secp224r1"
    "P-384" -> "secp384r1"
    "P-521" -> "secp521r1"
    "K-163" -> "sect163k1"
    "K-233" -> "sect233k1"
    "K-283" -> "sect283k1"
    "K-409" -> "sect409k1"
    "K-571" -> "sect571k1"
    "B-163" -> "sect163r2"
    "B-233" -> "sect233r1"
    "B-283" -> "sect283r1"
    "B-409" -> "sect409r1"
    "B-571" -> "sect571r1"
    _ -> name
  }
  use #(name, _) <- result.try(list.find(named, fn(curve) { curve.0 == name }))
  lookup(name)
}

/// how many bytes a coordinate takes
pub fn field_size(curve: Curve) -> Int {
  case curve.field {
    Prime(p) -> bit_array.byte_size(der.unsigned_bytes(p))
    Binary(degree:, ..) -> { degree + 7 } / 8
  }
}

/// how many bytes a private key takes
pub fn order_size(curve: Curve) -> Int {
  bit_array.byte_size(der.unsigned_bytes(curve.order))
}

// ---- points ----

/// the point with both of its coordinates, or nothing if the curve doesn't have
/// it
pub fn whole_point(curve: Curve, point: BitArray) -> Result(BitArray, Nil) {
  let size = field_size(curve) * 8
  case point, curve.field {
    <<4, x:size(size), y:size(size)>>, Prime(p) ->
      case x < p && y < p && y * y % p == right_side(curve, x, p) {
        True -> Ok(point)
        False -> Error(Nil)
      }
    <<form, x:size(size), y:size(size)>>, Prime(_) if form == 6 || form == 7 -> {
      use <- bool.guard(form - 6 != y % 2, Error(Nil))
      whole_point(curve, <<4, x:size(size), y:size(size)>>)
    }
    <<form, x:size(size)>>, Prime(p) if form == 2 || form == 3 -> {
      use <- bool.guard(x >= p, Error(Nil))
      use y <- result.map(square_root(right_side(curve, x, p), p))
      let y = case y % 2 == form - 2 {
        True -> y
        False -> p - y
      }
      <<4, x:size(size), y:size(size)>>
    }
    // openssl checks that one of these is on the curve
    <<4, _:size(size), _:size(size)>>, Binary(..) ->
      shared_secret(curve, point, <<1>>) |> result.replace(point)
    _, _ -> Error(Nil)
  }
}

pub fn holds(curve: Curve, point: BitArray) -> Bool {
  case curve.field, point {
    Binary(..), <<form, _:bits>> if form != 4 ->
      shared_secret(curve, point, <<1>>) |> result.is_ok
    _, _ -> whole_point(curve, point) |> result.is_ok
  }
}

pub type Form {
  Compressed
  Uncompressed
  Hybrid
}

pub fn point_as(
  curve: Curve,
  point: BitArray,
  form: Form,
) -> Result(BitArray, Nil) {
  use whole <- result.try(whole_point(curve, point))
  let size = field_size(curve) * 8
  case whole, curve.field, form {
    _, _, Uncompressed -> Ok(whole)
    <<_, x:size(size), y:size(size)>>, Prime(_), Compressed ->
      Ok(<<{ 2 + y % 2 }, x:size(size)>>)
    <<_, x:size(size), y:size(size)>>, Prime(_), Hybrid ->
      Ok(<<{ 6 + y % 2 }, x:size(size), y:size(size)>>)
    _, _, _ -> Error(Nil)
  }
}

/// the two coordinates of a whole point
pub fn coordinates(
  curve: Curve,
  point: BitArray,
) -> Result(#(BitArray, BitArray), Nil) {
  use whole <- result.try(whole_point(curve, point))
  let size = field_size(curve)
  use x <- result.try(bit_array.slice(whole, 1, size))
  use y <- result.map(bit_array.slice(whole, 1 + size, size))
  #(x, y)
}

// x³ + ax + b
fn right_side(curve: Curve, x: Int, p: Int) -> Int {
  { { x * x + der.number(curve.a) } % p * x + der.number(curve.b) } % p
}

// a number whose square is n, by Tonelli and Shanks
fn square_root(n: Int, p: Int) -> Result(Int, Nil) {
  let root = case p % 4 {
    3 -> power(n, { p + 1 } / 4, p)
    _ -> {
      let #(odd, twos) = halves(p - 1, 0)
      let other = not_a_square(2, p)
      let c = power(other, odd, p)
      let root = power(n, { odd + 1 } / 2, p)
      shanks(root, power(n, odd, p), c, twos, p)
    }
  }
  case root * root % p == n {
    True -> Ok(root)
    False -> Error(Nil)
  }
}

fn halves(n: Int, count: Int) -> #(Int, Int) {
  case n % 2 {
    0 -> halves(n / 2, count + 1)
    _ -> #(n, count)
  }
}

fn not_a_square(n: Int, p: Int) -> Int {
  case power(n, { p - 1 } / 2, p) == p - 1 {
    True -> n
    False -> not_a_square(n + 1, p)
  }
}

fn shanks(root: Int, t: Int, c: Int, twos: Int, p: Int) -> Int {
  use <- bool.guard(t <= 1, root)
  let least = squares_until_one(t, 0, twos, p)
  // n isn't the square of anything
  use <- bool.guard(least >= twos, 0)
  let b = square_times(c, twos - least - 1, p)
  let c = b * b % p
  shanks(root * b % p, t * c % p, c, least, p)
}

fn squares_until_one(t: Int, count: Int, most: Int, p: Int) -> Int {
  case t == 1 || count >= most {
    True -> count
    False -> squares_until_one(t * t % p, count + 1, most, p)
  }
}

fn square_times(n: Int, times: Int, p: Int) -> Int {
  case times {
    0 -> n
    _ -> square_times(n * n % p, times - 1, p)
  }
}

fn power(base: Int, exponent: Int, modulus: Int) -> Int {
  mod_pow(base, exponent, modulus) |> der.number
}

@external(erlang, "crypto", "mod_pow")
fn mod_pow(base: Int, exponent: Int, modulus: Int) -> BitArray

// ---- DER ----

const prime_field = "1.2.840.10045.1.1"

const binary_field = "1.2.840.10045.1.2"

const three_powers = "1.2.840.10045.1.2.3.2"

const five_powers = "1.2.840.10045.1.2.3.3"

/// a curve by its name or by its parameters, and which of the two it was
pub fn read(der: Der) -> Result(#(Curve, Bool), Nil) {
  case der.tag {
    0x06 -> {
      let oid = der.oid(der.content)
      use #(name, _) <- result.try(
        list.find(named, fn(curve) { curve.1 == oid }),
      )
      use curve <- result.map(lookup(name))
      #(curve, False)
    }
    _ -> {
      use fields <- result.try(der.open(der, 0x30))
      case fields {
        [_version, field, coefficients, base, order, ..rest] -> {
          use field <- result.try(read_field(field))
          use #(a, b, seed) <- result.try(case der.open(coefficients, 0x30) {
            Ok([a, b]) -> Ok(#(a.content, b.content, <<>>))
            Ok([a, b, seed]) -> {
              use seed <- result.map(der.bit_string(seed))
              #(a.content, b.content, seed)
            }
            _ -> Error(Nil)
          })
          use order <- result.try(der.integer(order))
          let cofactor =
            list.first(rest) |> result.try(der.integer) |> result.unwrap(1)
          let curve =
            Curve(
              name: "",
              field:,
              a:,
              b:,
              seed:,
              base: base.content,
              order:,
              cofactor:,
            )
          use base <- result.map(whole_point(curve, base.content))
          #(recognised(Curve(..curve, base:)), True)
        }
        _ -> Error(Nil)
      }
    }
  }
}

// openssl gives a curve its name back when the parameters are the same
fn recognised(curve: Curve) -> Curve {
  let found = {
    use #(name, _) <- list.find_map(named)
    use known <- result.try(lookup(name))
    case known.order == curve.order && known.base == curve.base {
      True -> Ok(known)
      False -> Error(Nil)
    }
  }
  case found {
    Ok(known) -> Curve(..known, seed: curve.seed)
    Error(Nil) -> curve
  }
}

fn read_field(der: Der) -> Result(Field, Nil) {
  use fields <- result.try(der.open(der, 0x30))
  case fields {
    [Der(tag: 0x06, content: oid, ..), params] ->
      case der.oid(oid) {
        oid if oid == prime_field -> der.integer(params) |> result.map(Prime)
        oid if oid == binary_field -> {
          use fields <- result.try(der.open(params, 0x30))
          case fields {
            [degree, _basis, powers] -> {
              use degree <- result.try(der.integer(degree))
              use powers <- result.map(case powers.tag {
                0x02 -> der.integer(powers) |> result.map(list.wrap)
                _ ->
                  der.open(powers, 0x30)
                  |> result.try(list.try_map(_, der.integer))
              })
              Binary(degree:, powers:)
            }
            _ -> Error(Nil)
          }
        }
        _ -> Error(Nil)
      }
    _ -> Error(Nil)
  }
}

pub fn write(curve: Curve, explicit: Bool) -> BitArray {
  case explicit, oid(curve) {
    False, Some(oid) -> der.write_oid(oid)
    _, _ -> {
      let Curve(field:, a:, b:, seed:, base:, order:, cofactor:, ..) = curve
      let size = field_size(curve)
      let coefficient = fn(bytes) {
        der.write_octets(der.padded(der.number(bytes), size))
      }
      der.sequence([
        der.write_integer(1),
        write_field(field),
        der.sequence([
          coefficient(a),
          coefficient(b),
          case seed {
            <<>> -> <<>>
            _ -> der.write_bits(seed)
          },
        ]),
        der.write_octets(base),
        der.write_integer(order),
        der.write_integer(cofactor),
      ])
    }
  }
}

fn write_field(field: Field) -> BitArray {
  case field {
    Prime(p) -> der.sequence([der.write_oid(prime_field), der.write_integer(p)])
    Binary(degree:, powers:) -> {
      let #(basis, powers) = case powers {
        [power] -> #(three_powers, der.write_integer(power))
        _ -> #(five_powers, der.sequence(list.map(powers, der.write_integer)))
      }
      der.sequence([
        der.write_oid(binary_field),
        der.sequence([
          der.write_integer(degree),
          der.write_oid(basis),
          powers,
        ]),
      ])
    }
  }
}

pub fn oid(curve: Curve) -> Option(String) {
  list.key_find(named, curve.name) |> option.from_result
}

/// whether the identifier is one that we made up, for a curve that has a name
/// and no identifier
pub fn is_nameless(curve: Curve) -> Bool {
  case oid(curve) {
    Some("2.999." <> _) -> True
    _ -> False
  }
}

// ---- what openssl does with one ----

/// whether the vm's openssl knows it by name
pub fn is_hidden(curve: Curve) -> Bool {
  curve.name == "SM2"
}

/// fails for a private key that the curve can't have
pub fn public_of(curve: Curve, private: BitArray) -> Result(BitArray, Nil) {
  let number = der.number(private)
  use <- bool.guard(number <= 0 || number >= curve.order, Error(Nil))
  public_point(curve, private)
}

@external(erlang, "spark_keys_ffi", "curve")
fn lookup(name: String) -> Result(Curve, Nil)

/// where a few points end up together, each as many times as the number with it.
/// This is for a hidden curve
pub fn sum(
  curve: Curve,
  parts: List(#(BitArray, Int)),
) -> Result(#(Int, Int), Nil) {
  let size = field_size(curve) * 8
  use p <- result.try(case curve.field {
    Prime(p) -> Ok(p)
    Binary(..) -> Error(Nil)
  })
  use points <- result.try(
    list.try_map(parts, fn(part) {
      case whole_point(curve, part.0) {
        Ok(<<4, x:size(size), y:size(size)>>) ->
          Ok(point.multiply(point.Point(x, y, 1), part.1, p))
        _ -> Error(Nil)
      }
    }),
  )
  point.place(
    list.fold(points, point.nowhere, fn(a, b) { point.add(a, b, p) }),
    p,
  )
}

fn public_point(curve: Curve, private: BitArray) -> Result(BitArray, Nil) {
  use <- bool.lazy_guard(!is_hidden(curve), fn() {
    known_public_point(curve, private)
  })
  let size = field_size(curve) * 8
  use #(x, y) <- result.map(sum(curve, [#(curve.base, der.number(private))]))
  <<4, x:size(size), y:size(size)>>
}

pub fn shared_secret(
  curve: Curve,
  public: BitArray,
  private: BitArray,
) -> Result(BitArray, Nil) {
  use <- bool.lazy_guard(!is_hidden(curve), fn() {
    known_shared_secret(curve, public, private)
  })
  use #(x, _) <- result.map(sum(curve, [#(public, der.number(private))]))
  der.padded(x, field_size(curve))
}

@external(erlang, "spark_keys_ffi", "public_point")
fn known_public_point(curve: Curve, private: BitArray) -> Result(BitArray, Nil)

@external(erlang, "spark_keys_ffi", "shared_secret")
fn known_shared_secret(
  curve: Curve,
  public: BitArray,
  private: BitArray,
) -> Result(BitArray, Nil)

/// each name that openssl has, and its object identifier
const named = [
  #("Oakley-EC2N-3", "2.999.3"),
  #("Oakley-EC2N-4", "2.999.4"),
  #("SM2", "1.2.156.10197.1.301"),
  #("brainpoolP160r1", "1.3.36.3.3.2.8.1.1.1"),
  #("brainpoolP160t1", "1.3.36.3.3.2.8.1.1.2"),
  #("brainpoolP192r1", "1.3.36.3.3.2.8.1.1.3"),
  #("brainpoolP192t1", "1.3.36.3.3.2.8.1.1.4"),
  #("brainpoolP224r1", "1.3.36.3.3.2.8.1.1.5"),
  #("brainpoolP224t1", "1.3.36.3.3.2.8.1.1.6"),
  #("brainpoolP256r1", "1.3.36.3.3.2.8.1.1.7"),
  #("brainpoolP256t1", "1.3.36.3.3.2.8.1.1.8"),
  #("brainpoolP320r1", "1.3.36.3.3.2.8.1.1.9"),
  #("brainpoolP320t1", "1.3.36.3.3.2.8.1.1.10"),
  #("brainpoolP384r1", "1.3.36.3.3.2.8.1.1.11"),
  #("brainpoolP384t1", "1.3.36.3.3.2.8.1.1.12"),
  #("brainpoolP512r1", "1.3.36.3.3.2.8.1.1.13"),
  #("brainpoolP512t1", "1.3.36.3.3.2.8.1.1.14"),
  #("c2pnb163v1", "1.2.840.10045.3.0.1"),
  #("c2pnb163v2", "1.2.840.10045.3.0.2"),
  #("c2pnb163v3", "1.2.840.10045.3.0.3"),
  #("c2pnb176v1", "1.2.840.10045.3.0.4"),
  #("c2pnb208w1", "1.2.840.10045.3.0.10"),
  #("c2pnb272w1", "1.2.840.10045.3.0.16"),
  #("c2pnb304w1", "1.2.840.10045.3.0.17"),
  #("c2pnb368w1", "1.2.840.10045.3.0.19"),
  #("c2tnb191v1", "1.2.840.10045.3.0.5"),
  #("c2tnb191v2", "1.2.840.10045.3.0.6"),
  #("c2tnb191v3", "1.2.840.10045.3.0.7"),
  #("c2tnb239v1", "1.2.840.10045.3.0.11"),
  #("c2tnb239v2", "1.2.840.10045.3.0.12"),
  #("c2tnb239v3", "1.2.840.10045.3.0.13"),
  #("c2tnb359v1", "1.2.840.10045.3.0.18"),
  #("c2tnb431r1", "1.2.840.10045.3.0.20"),
  #("prime192v1", "1.2.840.10045.3.1.1"),
  #("prime192v2", "1.2.840.10045.3.1.2"),
  #("prime192v3", "1.2.840.10045.3.1.3"),
  #("prime239v1", "1.2.840.10045.3.1.4"),
  #("prime239v2", "1.2.840.10045.3.1.5"),
  #("prime239v3", "1.2.840.10045.3.1.6"),
  #("prime256v1", "1.2.840.10045.3.1.7"),
  #("secp112r1", "1.3.132.0.6"),
  #("secp112r2", "1.3.132.0.7"),
  #("secp128r1", "1.3.132.0.28"),
  #("secp128r2", "1.3.132.0.29"),
  #("secp160k1", "1.3.132.0.9"),
  #("secp160r1", "1.3.132.0.8"),
  #("secp160r2", "1.3.132.0.30"),
  #("secp192k1", "1.3.132.0.31"),
  #("secp224k1", "1.3.132.0.32"),
  #("secp224r1", "1.3.132.0.33"),
  #("secp256k1", "1.3.132.0.10"),
  #("secp384r1", "1.3.132.0.34"),
  #("secp521r1", "1.3.132.0.35"),
  #("sect113r1", "1.3.132.0.4"),
  #("sect113r2", "1.3.132.0.5"),
  #("sect131r1", "1.3.132.0.22"),
  #("sect131r2", "1.3.132.0.23"),
  #("sect163k1", "1.3.132.0.1"),
  #("sect163r1", "1.3.132.0.2"),
  #("sect163r2", "1.3.132.0.15"),
  #("sect193r1", "1.3.132.0.24"),
  #("sect193r2", "1.3.132.0.25"),
  #("sect233k1", "1.3.132.0.26"),
  #("sect233r1", "1.3.132.0.27"),
  #("sect239k1", "1.3.132.0.3"),
  #("sect283k1", "1.3.132.0.16"),
  #("sect283r1", "1.3.132.0.17"),
  #("sect409k1", "1.3.132.0.36"),
  #("sect409r1", "1.3.132.0.37"),
  #("sect571k1", "1.3.132.0.38"),
  #("sect571r1", "1.3.132.0.39"),
  #("wap-wsg-idm-ecid-wtls1", "2.23.43.1.4.1"),
  #("wap-wsg-idm-ecid-wtls10", "2.23.43.1.4.10"),
  #("wap-wsg-idm-ecid-wtls11", "2.23.43.1.4.11"),
  #("wap-wsg-idm-ecid-wtls12", "2.23.43.1.4.12"),
  #("wap-wsg-idm-ecid-wtls3", "2.23.43.1.4.3"),
  #("wap-wsg-idm-ecid-wtls4", "2.23.43.1.4.4"),
  #("wap-wsg-idm-ecid-wtls5", "2.23.43.1.4.5"),
  #("wap-wsg-idm-ecid-wtls6", "2.23.43.1.4.6"),
  #("wap-wsg-idm-ecid-wtls7", "2.23.43.1.4.7"),
  #("wap-wsg-idm-ecid-wtls8", "2.23.43.1.4.8"),
  #("wap-wsg-idm-ecid-wtls9", "2.23.43.1.4.9"),
]
