//// what src/histogram.cc needs of the normal, Student's t, beta and binomial
//// distributions

import gleam/bool
import gleam/float
import gleam/int
import spark/histogram.{exp, log, sqrt}

const pi = 3.141592653589793

@external(erlang, "math", "erfc")
fn erfc(x: Float) -> Float

// log(1 + x), exact for small x too
fn log1p(x: Float) -> Float {
  let sum = 1.0 +. x
  case sum == 1.0 {
    True -> x
    False -> log(sum) *. x /. { sum -. 1.0 }
  }
}

// what Stirling's formula for the logarithm of the gamma function leaves out
fn stirling_rest(x: Float) -> Float {
  let inverse = 1.0 /. x
  let squared = inverse *. inverse
  let series = -1.0 /. 1680.0 +. squared /. 1188.0
  let series = 1.0 /. 1260.0 +. squared *. series
  let series = -1.0 /. 360.0 +. squared *. series
  inverse *. { 1.0 /. 12.0 +. squared *. series }
}

fn log_gamma(x: Float) -> Float {
  log_gamma_from(x, 1.0)
}

// the formula is only good enough from about here on
fn log_gamma_from(x: Float, product: Float) -> Float {
  case x <. 20.0 {
    True -> log_gamma_from(x +. 1.0, product *. x)
    False ->
      { x -. 0.5 }
      *. log(x)
      -. x
      +. 0.5
      *. log(2.0 *. pi)
      +. stirling_rest(x)
      -. log(product)
  }
}

pub type Beta {
  Beta(
    a: Float,
    b: Float,
    log_normalization: Float,
    mean: Float,
    deviation: Float,
    skewness: Float,
    excess_kurtosis: Float,
    log_scale: Float,
    symmetry_point: Float,
    /// whether a and b are large enough for approximations of the density, and
    /// of the share below a point
    has_rough_front: Bool,
    has_rough_share: Bool,
  )
}

pub fn beta(a: Float, b: Float, may_approximate: Bool) -> Beta {
  let sum = a +. b
  let mean = a /. sum
  let has_rough_front = may_approximate && a >=. 8.0 && b >=. 8.0
  let variance = mean *. { 1.0 -. mean } /. { sum +. 1.0 }
  let excess_kurtosis =
    6.0
    *. {
      { a -. b } *. { a -. b } *. { sum +. 1.0 } -. a *. b *. { sum +. 2.0 }
    }
    /. { a *. b *. { sum +. 2.0 } *. { sum +. 3.0 } }
  Beta(
    a:,
    b:,
    log_normalization: case has_rough_front {
      True -> 0.0
      False -> log_gamma(sum) -. log_gamma(a) -. log_gamma(b)
    },
    mean:,
    deviation: sqrt(variance),
    skewness: 2.0
      *. { b -. a }
      *. sqrt(sum +. 1.0)
      /. { { sum +. 2.0 } *. sqrt(a *. b) },
    excess_kurtosis:,
    log_scale: case has_rough_front {
      True ->
        0.5
        *. log(sum *. mean *. { 1.0 -. mean } /. { 2.0 *. pi })
        +. stirling_rest(sum)
        -. stirling_rest(a)
        -. stirling_rest(b)
      False -> 0.0
    },
    symmetry_point: { a +. 1.0 } /. { sum +. 2.0 },
    has_rough_front:,
    // the exact way takes more steps the larger both are. From here on, what it
    // would leave out is more than what the approximation gets wrong
    has_rough_share: may_approximate && a *. b /. sum >=. 25_000.0,
  )
}

/// the same distribution seen from 1 down
pub fn reflect(beta: Beta) -> Beta {
  Beta(
    ..beta,
    a: beta.b,
    b: beta.a,
    mean: 1.0 -. beta.mean,
    skewness: float.negate(beta.skewness),
    symmetry_point: 1.0 -. beta.symmetry_point,
  )
}

fn front(beta: Beta, x: Float) -> Float {
  use <- bool.guard(x <=. 0.0 || x >=. 1.0, 0.0)
  let Beta(a:, b:, mean:, ..) = beta
  case beta.has_rough_front {
    True ->
      a
      *. log1p({ x -. mean } /. mean)
      +. b
      *. log1p({ mean -. x } /. { 1.0 -. mean })
      +. beta.log_scale
    False -> beta.log_normalization +. a *. log(x) +. b *. log(1.0 -. x)
  }
  |> exp
}

/// the share of a beta distribution below x, and its density there times
/// x (1 - x)
pub fn beta_share(beta: Beta, x: Float) -> #(Float, Float) {
  use <- bool.guard(x <=. 0.0, #(0.0, 0.0))
  use <- bool.guard(x >=. 1.0, #(1.0, 0.0))
  use <- bool.lazy_guard(beta.has_rough_share, fn() { rough_share(beta, x) })
  let front = front(beta, x)
  let share = case x <. beta.symmetry_point {
    True -> front *. fraction(beta.a, beta.b, x) /. beta.a
    False -> 1.0 -. front *. fraction(beta.b, beta.a, 1.0 -. x) /. beta.b
  }
  #(share, front)
}

// an Edgeworth series
fn rough_share(beta: Beta, x: Float) -> #(Float, Float) {
  let Beta(deviation:, skewness:, excess_kurtosis:, ..) = beta
  let z = { x -. beta.mean } /. deviation
  let normal = 0.5 *. erfc(float.negate(z) /. 1.4142135623730951)
  use <- bool.guard(float.absolute_value(z) >=. 8.0, #(normal, 0.0))
  let z2 = z *. z
  let z3 = z2 *. z
  let z4 = z2 *. z2
  let density = exp(-0.5 *. z2) /. sqrt(2.0 *. pi)
  let density_correction =
    1.0
    +. skewness
    /. 6.0
    *. { z3 -. 3.0 *. z }
    +. excess_kurtosis
    /. 24.0
    *. { z4 -. 6.0 *. z2 +. 3.0 }
    +. skewness
    *. skewness
    /. 72.0
    *. { z3 *. z3 -. 15.0 *. z4 +. 45.0 *. z2 -. 15.0 }
  let front =
    x
    *. { 1.0 -. x }
    *. density
    /. deviation
    *. float.max(0.0, density_correction)
  let correction =
    skewness
    /. 6.0
    *. { 1.0 -. z2 }
    -. excess_kurtosis
    /. 24.0
    *. { z3 -. 3.0 *. z }
    -. skewness
    *. skewness
    /. 72.0
    *. { z3 *. z2 -. 10.0 *. z3 +. 15.0 *. z }
  #(float.clamp(normal +. density *. correction, 0.0, 1.0), front)
}

// Lentz's method for the continued fraction of the incomplete beta function, as
// in Numerical Recipes in C, 6.4
fn fraction(a: Float, b: Float, x: Float) -> Float {
  let d = 1.0 /. away_from_zero(1.0 -. { a +. b } *. x /. { a +. 1.0 })
  fraction_step(a, b, x, 1, 1.0, d, d)
}

const smallest = 1.0e-30

fn away_from_zero(x: Float) -> Float {
  case float.absolute_value(x) <. smallest {
    True -> smallest
    False -> x
  }
}

fn fraction_step(
  a: Float,
  b: Float,
  x: Float,
  step: Int,
  c: Float,
  d: Float,
  h: Float,
) -> Float {
  let m = int.to_float(step)
  let even =
    m *. { b -. m } *. x /. { { a -. 1.0 +. 2.0 *. m } *. { a +. 2.0 *. m } }
  let d = 1.0 /. away_from_zero(1.0 +. even *. d)
  let c = away_from_zero(1.0 +. even /. c)
  let h = h *. d *. c
  let odd =
    float.negate(a +. m)
    *. { a +. b +. m }
    *. x
    /. { { a +. 2.0 *. m } *. { a +. 1.0 +. 2.0 *. m } }
  let d = 1.0 /. away_from_zero(1.0 +. odd *. d)
  let c = away_from_zero(1.0 +. odd /. c)
  let change = d *. c
  let h = h *. change
  case step >= 200 || float.absolute_value(change -. 1.0) <=. 3.0e-12 {
    True -> h
    False -> fraction_step(a, b, x, step + 1, c, d, h)
  }
}

/// the share of a normal distribution below x
pub fn normal_share(x: Float) -> Float {
  0.5 *. erfc(float.negate(x) *. 1.4142135623730951 /. 2.0)
}

/// the share of Student's t distribution below t
pub fn student_share(t: Float, freedom: Float) -> Float {
  let squared = t *. t
  let sum = freedom +. squared
  let share = fn(a, b, x) { beta_share(beta(a, b, False), x).0 }
  case squared <. freedom, t >=. 0.0 {
    True, True -> 0.5 +. 0.5 *. share(0.5, freedom /. 2.0, squared /. sum)
    True, False -> 0.5 -. 0.5 *. share(0.5, freedom /. 2.0, squared /. sum)
    False, True -> 1.0 -. 0.5 *. share(freedom /. 2.0, 0.5, freedom /. sum)
    False, False -> 0.5 *. share(freedom /. 2.0, 0.5, freedom /. sum)
  }
}

/// how large t is when this share is above it
pub fn student_quantile(above: Float, freedom: Float) -> Float {
  let high = double_until(1.0, above, freedom)
  halve(0.0, high, above, freedom, 100)
}

fn double_until(high: Float, above: Float, freedom: Float) -> Float {
  case student_share(float.negate(high), freedom) >. above {
    True -> double_until(high *. 2.0, above, freedom)
    False -> high
  }
}

fn halve(
  low: Float,
  high: Float,
  above: Float,
  freedom: Float,
  times: Int,
) -> Float {
  let middle = { low +. high } /. 2.0
  // nothing lies between them any more
  use <- bool.guard(times == 0 || middle == low || middle == high, middle)
  case student_share(float.negate(middle), freedom) >. above {
    True -> halve(middle, high, above, freedom, times - 1)
    False -> halve(low, middle, above, freedom, times - 1)
  }
}

/// the chance of at most k successes in n tries
pub fn binomial_share(k: Int, n: Int, chance: Float) -> Float {
  use <- bool.guard(k < 0, 0.0)
  use <- bool.guard(k >= n, 1.0)
  let beta = beta(int.to_float(n - k), int.to_float(k + 1), False)
  beta_share(beta, 1.0 -. chance).0
}
