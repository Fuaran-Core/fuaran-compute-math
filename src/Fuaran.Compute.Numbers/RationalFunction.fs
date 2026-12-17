namespace Fuaran.Compute.Numbers

/// Rational functions, a numerator over a denominator that is not the zero polynomial: what a transfer function
/// is (compute#7, `D1000007.1` item 8). The sum, product and quotient are formed by the polynomial operations
/// and NO common factor is ever cancelled: a common factor of numerator and denominator is a pole and a zero at
/// one place, which a floating-point greatest common divisor cannot tell from two near ones, and which a model
/// may need to see (a cancelled unstable pole is still unstable). A caller who knows a factor is common divides
/// it out with `Polynomial.divide`. Evaluation is the compensated Horner value of each part in the wide-exponent
/// arithmetic, and the quotient one wide quotient rounded once; a point where the denominator cannot be told
/// from zero is refused by name.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module RationalFunction =

    /// `numerator / denominator`, the parts kept as given. Refused: `ZeroPolynomialDivisor` where the
    /// denominator is the zero polynomial.
    let ofPolynomials (numerator: Polynomial) (denominator: Polynomial) : Result<RationalFunction, NumbersError> =
        if Polynomial.degree denominator < 0 then
            Error ZeroPolynomialDivisor
        else
            Ok
                { Numerator = numerator
                  Denominator = denominator }

    /// The numerator, as the function holds it.
    let numerator (r: RationalFunction) : Polynomial = r.Numerator

    /// The denominator, as the function holds it: never the zero polynomial.
    let denominator (r: RationalFunction) : Polynomial = r.Denominator

    let private bind (f: 'a -> Result<'b, NumbersError>) (r: Result<'a, NumbersError>) = Result.bind f r

    let private over (n: Polynomial) (d: Polynomial) : Result<RationalFunction, NumbersError> =
        Ok { Numerator = n; Denominator = d }

    /// `a + b` = `(a.n · b.d + b.n · a.d) / (a.d · b.d)`, the products and the sum by `Polynomial.multiply` and
    /// `Polynomial.add`, in that order; no common factor is cancelled, so the degrees add. Refused: the
    /// polynomial operations' refusals.
    let add (a: RationalFunction) (b: RationalFunction) : Result<RationalFunction, NumbersError> =
        Polynomial.multiply a.Numerator b.Denominator
        |> bind (fun left ->
            Polynomial.multiply b.Numerator a.Denominator
            |> bind (fun right ->
                Polynomial.add left right
                |> bind (fun n -> Polynomial.multiply a.Denominator b.Denominator |> bind (over n))))

    /// `a − b` = `(a.n · b.d − b.n · a.d) / (a.d · b.d)`, as `add` with the difference. Refused: the
    /// polynomial operations' refusals.
    let sub (a: RationalFunction) (b: RationalFunction) : Result<RationalFunction, NumbersError> =
        Polynomial.multiply a.Numerator b.Denominator
        |> bind (fun left ->
            Polynomial.multiply b.Numerator a.Denominator
            |> bind (fun right ->
                Polynomial.sub left right
                |> bind (fun n -> Polynomial.multiply a.Denominator b.Denominator |> bind (over n))))

    /// `a · b` = `(a.n · b.n) / (a.d · b.d)`; no common factor is cancelled. Refused: `Polynomial.multiply`'s
    /// refusals.
    let multiply (a: RationalFunction) (b: RationalFunction) : Result<RationalFunction, NumbersError> =
        Polynomial.multiply a.Numerator b.Numerator
        |> bind (fun n -> Polynomial.multiply a.Denominator b.Denominator |> bind (over n))

    /// `a / b` = `(a.n · b.d) / (a.d · b.n)`; no common factor is cancelled. Refused: `ZeroPolynomialDivisor`
    /// where `b`'s numerator is the zero polynomial, and `Polynomial.multiply`'s refusals.
    let divide (a: RationalFunction) (b: RationalFunction) : Result<RationalFunction, NumbersError> =
        if Polynomial.degree b.Numerator < 0 then
            Error ZeroPolynomialDivisor
        else
            Polynomial.multiply a.Numerator b.Denominator
            |> bind (fun n -> Polynomial.multiply a.Denominator b.Numerator |> bind (over n))

    /// `r(x)`: each part's compensated Horner value in the wide-exponent arithmetic (`Polynomial.evaluate`'s), the
    /// quotient one wide quotient, rounded once. The denominator's value carries a bound `μ` that holds where its
    /// true value is zero, `(8 (n + 1) u)² Σ |d[k]| |x|ᵏ`; where the value's magnitude is not above `μ` the point
    /// is a pole or too near one to tell, and is refused `AtPole (value, μ)` (an exact zero is refused with
    /// it). Elsewhere the denominator is certainly not zero, and the quotient is within a few units in the last
    /// place of the larger of each part's relative error. Refused also: `NotFinite ("x", 0)` and
    /// `QuotientOverflow 0`. A value below the least normal double is rounded once onto the subnormal grid.
    let evaluate (r: RationalFunction) (x: float) : Result<float, NumbersError> =
        if not (Wide.finite x) then
            Error(NotFinite("x", 0))
        else
            let struct (d, mu) = Horner.real r.Denominator.Coefficients x

            if not (Wide.greater d mu) then
                Error(AtPole(Wide.toFloat d, Wide.toFloat mu))
            else
                let n =
                    let c = r.Numerator.Coefficients

                    if c.Length = 0 then
                        Wide.zero
                    else
                        let struct (v, _) = Horner.real c x
                        v

                let q = Wide.div n d

                if Wide.overflows q then
                    Error(QuotientOverflow 0)
                else
                    Ok(Wide.toFloat q)

    /// `r(z)` at a complex point, as `evaluate` with `Polynomial.evaluateComplex`'s compensated complex Horner
    /// values and `Complex.divide`'s wide quotient. The pole test reads the larger magnitude of the
    /// denominator's two parts against `(16 (n + 1) u)² Σ |d[k]| |z|ᵏ`. Refused: `NotFinite ("z", part)`,
    /// `AtPole (larger part's magnitude, μ)` and `QuotientOverflow` naming the part.
    let evaluateComplex (r: RationalFunction) (z: Complex) : Result<Complex, NumbersError> =
        if not (Wide.finite z.Re) then
            Error(NotFinite("z", 0))
        elif not (Wide.finite z.Im) then
            Error(NotFinite("z", 1))
        else
            let struct (dr, di, mu) = Horner.complex r.Denominator.Coefficients z.Re z.Im

            if not (Wide.greater dr mu || Wide.greater di mu) then
                let larger = if Wide.greater di dr then di else dr
                Error(AtPole(Wide.toFloat (Wide.abs larger), Wide.toFloat mu))
            else
                let struct (nr, ni) =
                    let c = r.Numerator.Coefficients

                    if c.Length = 0 then
                        struct (Wide.zero, Wide.zero)
                    else
                        let struct (a, b, _) = Horner.complex c z.Re z.Im
                        struct (a, b)

                let struct (re, im) = Complex.quotient nr ni dr di

                if Wide.overflows re then
                    Error(QuotientOverflow 0)
                elif Wide.overflows im then
                    Error(QuotientOverflow 1)
                else
                    Ok
                        { Re = Wide.toFloat re
                          Im = Wide.toFloat im }
