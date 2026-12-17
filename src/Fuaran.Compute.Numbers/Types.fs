namespace Fuaran.Compute.Numbers

// ============================================================================
//  compute#7 — complex, dual, polynomial and rational-function values
//  (docs/decisions/D1000007.1.md). The conventions, ruled once:
//
//   * a complex number is `Re + Im i`; a dual number `Value + Derivative ε`
//     with `ε² = 0`;
//   * a polynomial has REAL coefficients listed LOWEST POWER FIRST: index `k`
//     is the coefficient of `xᵏ`, the order `Signal.convolve` multiplies in
//     (D1000003.1 item 1). It is stored trimmed: no zero at its highest
//     power, every `−0` read as `+0`, and the zero polynomial is the empty
//     list, so a polynomial has one representation;
//   * a rational function is a numerator over a denominator that is not the
//     zero polynomial, and no common factor is ever cancelled silently.
//
//  FSharp.Core, Fuaran.Compute.Elementary and Fuaran.Compute.LinearAlgebra's
//  granted kernels only; Fable-clean.
// ============================================================================

/// A complex number `Re + Im i`. Equality is the floats' own.
[<Struct>]
type Complex = { Re: float; Im: float }

/// A dual number `Value + Derivative ε` with `ε² = 0`: a value and its exact first derivative, carried through
/// any calculation written over duals. Seed a variable with `Derivative = 1` and a constant with `0`.
[<Struct>]
type Dual = { Value: float; Derivative: float }

/// A polynomial with real coefficients, listed LOWEST POWER FIRST: coefficient `k` multiplies `xᵏ`. Every
/// coefficient is finite; the list is trimmed (its last coefficient is not zero) and holds `+0`, never `−0`,
/// so a polynomial has one representation, and the zero polynomial is the empty list. Built by
/// `Polynomial.ofCoefficients`; read by `Polynomial.coefficients`.
type Polynomial = internal { Coefficients: float[] }

/// A rational function: a numerator over a denominator that is not the zero polynomial, each a `Polynomial`.
/// Its parts are kept as given and as the operations form them: no common factor is cancelled. Built by
/// `RationalFunction.ofPolynomials`.
type RationalFunction =
    internal
        { Numerator: Polynomial
          Denominator: Polynomial }

/// Why an operation of this package refused. A part's name and an index say where.
type NumbersError =
    /// An argument that must be finite is not: the argument's name and the index of the offending number (a
    /// coefficient's power; for a complex or dual argument, 0 for its real part or value and 1 for its
    /// imaginary part or derivative).
    | NotFinite of argument: string * index: int
    /// The divisor of a complex or dual quotient is zero.
    | ZeroDivisor
    /// The true value of a quotient's part (0 the real part or the value, 1 the imaginary part or the
    /// derivative), formed with no intermediate leaving the range, rounds beyond the largest double.
    | QuotientOverflow of index: int
    /// A dual's value outside the function's domain: the logarithm's is positive, the square root's not
    /// negative.
    | OutsideDomain
    /// The square root of a dual whose value is zero: the derivative there is unbounded.
    | NoDerivative
    /// A coefficient of a polynomial an operation forms (its part: "sum", "difference", "product",
    /// "quotient", "remainder" or "derivative", and the power), formed with no intermediate leaving the range,
    /// rounds beyond the largest double.
    | CoefficientOverflow of part: string * index: int
    /// A coefficient of a polynomial an operation forms falls below the least normal double where the doubles
    /// cannot hold it exactly, so its rounding would keep no relative accuracy (for a product: a term of that
    /// coefficient, the product of two non-zero coefficients, does, at the scale its largest term needs).
    | CoefficientUnderflow of part: string * index: int
    /// The divisor of a polynomial quotient, or the denominator of a rational function, is the zero
    /// polynomial.
    | ZeroPolynomialDivisor
    /// The denominator at the point is within its stated rounding bound of zero (zero included): the point is
    /// a pole, or too near one for the quotient to be told from it. The denominator's computed value (for a
    /// complex point, the larger magnitude of its parts) and the bound.
    | AtPole of denominator: float * bound: float
    /// The roots of the zero polynomial were asked for: every number is one (compute#8).
    | ZeroPolynomial
    /// The roots' QR iteration ran its cap without splitting off a root; every iteration run (compute#8,
    /// `D1000008.1`). The method's own failure on this polynomial, never a value that left a range.
    | NotConverged of iterations: int
    /// A root has a real or an imaginary part beyond the largest double, formed with no intermediate leaving
    /// the range (compute#8): the lowest position, in the order the roots are answered.
    | RootOverflow of index: int
