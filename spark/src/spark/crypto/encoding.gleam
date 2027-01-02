//// the ways to write a key down: PEM or DER, with a password or without

import arc/rt/utf8
import gleam/bit_array
import gleam/bool
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string
import spark/crypto/cipher.{type Cipher}
import spark/crypto/curve
import spark/crypto/key.{type Key}
import spark/tls/certificate
import spark/tls/der
import spark/tls/locked
import spark/tls/pem

pub type Format {
  Pem
  /// what's in it
  Der(Structure)
}

pub type Structure {
  /// what only rsa has
  Pkcs1
  Pkcs8
  Spki
  /// what only curves have
  Sec1
}

pub type Fault {
  NeedsPassword
  /// the password is wrong
  BadDecrypt
  /// nothing in it looks like a key
  Unsupported
  /// it's DER of some sort, or isn't
  BadDer
}

// ---- reading ----

pub fn read_public(bytes: BitArray, format: Format) -> Result(Key, Fault) {
  case format {
    Der(Pkcs1) -> key.read_rsa_public(bytes) |> result.replace_error(BadDer)
    Der(_) -> key.read_public(bytes) |> result.replace_error(BadDer)
    Pem -> {
      let blocks = blocks(bytes)
      let labelled = fn(label) {
        list.find(blocks, fn(block: pem.Block) { block.label == label })
      }
      // openssl takes the first of each in this order
      case
        labelled("PUBLIC KEY"),
        labelled("RSA PUBLIC KEY"),
        list.find(blocks, pem.is_certificate)
      {
        Ok(block), _, _ ->
          key.read_public(block.der) |> result.replace_error(BadDer)
        _, Ok(block), _ ->
          key.read_rsa_public(block.der) |> result.replace_error(BadDer)
        _, _, Ok(block) ->
          certificate.decode(block.der)
          |> result.try(fn(cert) { key.read_public(cert.key_info) })
          |> result.replace_error(BadDer)
        _, _, _ -> Error(Unsupported)
      }
    }
  }
}

pub fn read_private(
  bytes: BitArray,
  format: Format,
  password: Option(BitArray),
) -> Result(Key, Fault) {
  case format {
    Pem ->
      case list.find(blocks(bytes), is_private) {
        Ok(block) -> read_private_block(block, password)
        Error(Nil) -> Error(Unsupported)
      }
    Der(Pkcs8) ->
      case is_locked(bytes) {
        True -> read_locked(bytes, password)
        False -> key.read_private(bytes) |> result.replace_error(BadDer)
      }
    Der(_) ->
      key.read_rsa_private(bytes)
      |> result.lazy_or(fn() { key.read_ec_private(bytes, None) })
      |> result.lazy_or(fn() { key.read_dsa_private(bytes) })
      |> result.lazy_or(fn() { key.read_private(bytes) })
      |> result.replace_error(Unsupported)
  }
}

fn blocks(bytes: BitArray) -> List(pem.Block) {
  bit_array.to_string(bytes) |> result.map(pem.blocks) |> result.unwrap([])
}

fn is_private(block: pem.Block) -> Bool {
  case block.label {
    "PRIVATE KEY"
    | "ENCRYPTED PRIVATE KEY"
    | "RSA PRIVATE KEY"
    | "EC PRIVATE KEY"
    | "DSA PRIVATE KEY" -> True
    _ -> False
  }
}

fn read_private_block(
  block: pem.Block,
  password: Option(BitArray),
) -> Result(Key, Fault) {
  use der <- result.try(unlocked_block(block, password))
  case block.label {
    "ENCRYPTED PRIVATE KEY" -> read_locked(block.der, password)
    "RSA PRIVATE KEY" ->
      key.read_rsa_private(der) |> result.replace_error(Unsupported)
    "EC PRIVATE KEY" ->
      key.read_ec_private(der, None) |> result.replace_error(Unsupported)
    "DSA PRIVATE KEY" ->
      key.read_dsa_private(der) |> result.replace_error(Unsupported)
    _ -> key.read_private(der) |> result.replace_error(Unsupported)
  }
}

// the headers say how an old block is locked
fn unlocked_block(
  block: pem.Block,
  password: Option(BitArray),
) -> Result(BitArray, Fault) {
  case pem.header(block, "DEK-Info") {
    Error(Nil) -> Ok(block.der)
    Ok(info) -> {
      use password <- result.try(option.to_result(password, NeedsPassword))
      let how = {
        use #(name, iv) <- result.try(string.split_once(info, ","))
        use cipher <- result.try(cipher.by_name(name))
        use <- bool.guard(!is_old_lock(cipher), Error(Nil))
        use iv <- result.map(bit_array.base16_decode(iv))
        #(cipher, iv)
      }
      use #(cipher, iv) <- result.try(result.replace_error(how, Unsupported))
      use <- bool.guard(
        bit_array.byte_size(iv) != cipher.iv_size,
        Error(Unsupported),
      )
      locked.unlock_old(cipher, iv, block.der, password)
      |> result.replace_error(BadDecrypt)
    }
  }
}

// a PrivateKeyInfo starts with a number and a locked one with an algorithm
fn is_locked(bytes: BitArray) -> Bool {
  case der.first(bytes) |> result.try(fn(it) { der.open(it.0, 0x30) }) {
    Ok([der.Der(tag: 0x30, ..), ..]) -> True
    _ -> False
  }
}

fn read_locked(
  bytes: BitArray,
  password: Option(BitArray),
) -> Result(Key, Fault) {
  let fields = {
    use #(info, _) <- result.try(der.first(bytes))
    der.open(info, 0x30)
  }
  case fields {
    Ok([how, content]) -> {
      use password <- result.try(option.to_result(password, NeedsPassword))
      use plain <- result.try(
        locked.unlock(how, content.content, password)
        |> result.map_error(fn(fault) {
          case fault {
            locked.WrongPassword -> BadDecrypt
            locked.Malformed -> BadDer
            locked.Unsupported -> Unsupported
          }
        }),
      )
      // the padding can look right by luck
      key.read_private(plain) |> result.replace_error(BadDecrypt)
    }
    _ -> Error(BadDer)
  }
}

// ---- writing ----

/// what comes in the way of writing a key
pub type Refusal {
  /// it can't be written that way
  Incompatible
  /// openssl's reason
  Refused(String)
}

/// what PEM says it is, its headers and the DER
pub type Written {
  Written(label: String, headers: String, der: BitArray)
}

pub fn write_public(
  key: Key,
  structure: Structure,
) -> Result(Written, Refusal) {
  use <- bool.guard(is_nameless(key), Error(Refused("missing OID")))
  case structure, key {
    Pkcs1, key.Rsa(modulus:, exponent:, use_: key.AnyUse, ..) ->
      Ok(Written("RSA PUBLIC KEY", "", key.write_rsa_public(modulus, exponent)))
    Pkcs1, _ -> Error(Incompatible)
    _, _ -> Ok(Written("PUBLIC KEY", "", key.write_public(key)))
  }
}

pub type Lock {
  /// `random` is 32 bytes that nothing else has used
  Lock(cipher: Cipher, password: BitArray, random: BitArray)
}

// the ciphers that can lock what came before PKCS #8
fn is_old_lock(cipher: Cipher) -> Bool {
  case cipher.mode {
    cipher.Cbc
    | cipher.Cfb
    | cipher.Cfb1
    | cipher.Cfb8
    | cipher.Ofb
    | cipher.Ctr
    | cipher.Stream -> True
    _ -> False
  }
}

/// only PEM can lock what came before PKCS #8
pub fn write_private(
  key: Key,
  structure: Structure,
  lock: Option(Lock),
) -> Result(Written, Refusal) {
  let old = fn(label, der) {
    use der <- result.try(result.replace_error(der, Incompatible))
    case lock {
      None -> Ok(Written(label, "", der))
      Some(lock) ->
        case is_old_lock(lock.cipher) {
          True -> Ok(write_old(label, der, lock))
          False -> Error(Refused("unsupported cipher"))
        }
    }
  }
  use <- bool.guard(is_nameless(key), Error(Refused("missing OID")))
  case structure, key {
    Pkcs1, key.Rsa(use_: key.AnyUse, ..) ->
      old("RSA PRIVATE KEY", key.write_rsa_private(key))
    Sec1, key.Ec(..) ->
      old("EC PRIVATE KEY", key.write_ec_private(key, named: True))
    Pkcs1, _ | Sec1, _ | Spki, _ -> Error(Incompatible)
    Pkcs8, _ -> {
      use der <- result.try(
        key.write_private(key) |> result.replace_error(Incompatible),
      )
      case lock {
        None -> Ok(Written("PRIVATE KEY", "", der))
        Some(Lock(cipher:, password:, random:)) -> {
          let assert <<salt:bytes-size(16), iv:bytes-size(16)>> = random
          let assert Ok(iv) = bit_array.slice(iv, 0, cipher.iv_size)
          use #(how, bytes) <- result.map(
            locked.lock(cipher, der, password, salt, iv)
            |> result.map_error(Refused),
          )
          let der = der.sequence([how, der.write_octets(bytes)])
          Written("ENCRYPTED PRIVATE KEY", "", der)
        }
      }
    }
  }
}

fn is_nameless(key: Key) -> Bool {
  case key {
    key.Ec(curve:, explicit: False, ..) -> curve.is_nameless(curve)
    _ -> False
  }
}

fn write_old(label: String, der: BitArray, lock: Lock) -> Written {
  let Lock(cipher:, password:, random:) = lock
  let assert Ok(iv) = bit_array.slice(random, 0, cipher.iv_size)
  // the one name that openssl has in small letters too
  let name = case cipher.mode {
    cipher.Stream -> "ChaCha20"
    _ -> utf8.uppercase(cipher.name)
  }
  let headers =
    "Proc-Type: 4,ENCRYPTED\nDEK-Info: "
    <> name
    <> ","
    <> bit_array.base16_encode(iv)
    <> "\n\n"
  Written(label, headers, locked.lock_old(cipher, iv, der, password))
}
