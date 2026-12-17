namespace Fuaran.Compute.Numbers

/// Every public operation of this package with its exactness class (D43's vocabulary; compute#7,
/// `D1000007.1`), as data a schema walk reads through. Every operation is `Pinned`: each is `+ − × ÷`,
/// comparisons, the correctly rounded square root, multiplications by exact powers of two and
/// `Fuaran.Compute.Elementary`'s pinned exponential, logarithm, sine, cosine and arc tangents, in one stated
/// order, with no fused multiply-add, so it answers the same bits on every conformant host. The suite holds the
/// table to the package's public surface both ways.
[<RequireQualifiedAccess>]
module NumbersOperations =

    /// How exact an operation's bytes are across hosts — D43's vocabulary. Declared inside this module, so
    /// `open Fuaran.Compute.Numbers` brings no type named `Exactness` into a caller's scope.
    [<RequireQualifiedAccess>]
    type Exactness =
        | Pinned
        | HostRounded

    /// `(operation, class)`, the operation spelled `<Module>.<function>`, in surface order.
    let exactness: (string * Exactness) list =
        [ "Complex.add", Exactness.Pinned
          "Complex.sub", Exactness.Pinned
          "Complex.multiply", Exactness.Pinned
          "Complex.divide", Exactness.Pinned
          "Complex.conjugate", Exactness.Pinned
          "Complex.modulus", Exactness.Pinned
          "Complex.argument", Exactness.Pinned
          "Complex.exp", Exactness.Pinned
          "Complex.log", Exactness.Pinned
          "Complex.sqrt", Exactness.Pinned
          "Dual.add", Exactness.Pinned
          "Dual.sub", Exactness.Pinned
          "Dual.multiply", Exactness.Pinned
          "Dual.divide", Exactness.Pinned
          "Dual.exp", Exactness.Pinned
          "Dual.ln", Exactness.Pinned
          "Dual.sqrt", Exactness.Pinned
          "Dual.sin", Exactness.Pinned
          "Dual.cos", Exactness.Pinned
          "Dual.atan", Exactness.Pinned
          "Polynomial.ofCoefficients", Exactness.Pinned
          "Polynomial.coefficients", Exactness.Pinned
          "Polynomial.degree", Exactness.Pinned
          "Polynomial.add", Exactness.Pinned
          "Polynomial.sub", Exactness.Pinned
          "Polynomial.multiply", Exactness.Pinned
          "Polynomial.divide", Exactness.Pinned
          "Polynomial.derivative", Exactness.Pinned
          "Polynomial.evaluate", Exactness.Pinned
          "Polynomial.evaluateComplex", Exactness.Pinned
          "Polynomial.roots", Exactness.Pinned
          "Polynomial.rootsWithin", Exactness.Pinned
          "RationalFunction.ofPolynomials", Exactness.Pinned
          "RationalFunction.numerator", Exactness.Pinned
          "RationalFunction.denominator", Exactness.Pinned
          "RationalFunction.add", Exactness.Pinned
          "RationalFunction.sub", Exactness.Pinned
          "RationalFunction.multiply", Exactness.Pinned
          "RationalFunction.divide", Exactness.Pinned
          "RationalFunction.evaluate", Exactness.Pinned
          "RationalFunction.evaluateComplex", Exactness.Pinned ]

    /// The class of one operation, or `None` for a name this package does not publish.
    let exactnessOf (operation: string) : Exactness option =
        exactness |> List.tryFind (fun (o, _) -> o = operation) |> Option.map snd
