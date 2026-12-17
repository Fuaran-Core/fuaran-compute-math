namespace Fuaran.Compute.Numbers

open System
open Fuaran.Compute.Elementary

/// Dual numbers `Value + Derivative ε`, `ε² = 0` (compute#7, `D1000007.1` item 6): a value and its exact first
/// derivative carried through the four operations and the elementary functions, so a calculation written over
/// duals answers its derivative at the same time, with no step size and no truncation error. Each value part
/// is the real operation's own answer (the pinned function's, for an elementary function); each derivative is
/// the closed form's, formed in the wide-exponent arithmetic where it is a product or a quotient, so it is
/// rounded once and no intermediate overflows or underflows. A derivative below the least normal double is
/// rounded once onto the subnormal grid; that is the limit of the doubles, stated, not a refusal. `x^p` for a
/// constant `p` is `exp (p · ln x)`, whose derivative the chain rule then carries.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Dual =

    let private w (x: float) = Wide.ofFloat x

    let private finite (d: Dual) =
        Wide.finite d.Value && Wide.finite d.Derivative

    let private canonical (x: float) =
        if Double.IsNaN x then Double.NaN else x

    /// `a + b`: `(a.Value + b.Value) + (a.Derivative + b.Derivative) ε`, one IEEE operation each.
    let add (a: Dual) (b: Dual) : Dual =
        { Value = a.Value + b.Value
          Derivative = a.Derivative + b.Derivative }

    /// `a − b`: `(a.Value − b.Value) + (a.Derivative − b.Derivative) ε`, one IEEE operation each.
    let sub (a: Dual) (b: Dual) : Dual =
        { Value = a.Value - b.Value
          Derivative = a.Derivative - b.Derivative }

    /// `a · b` = `a.Value b.Value + (a.Value b.Derivative + a.Derivative b.Value) ε`, the product rule. The value
    /// is one IEEE product; the derivative's two products are formed exactly and summed as if in twice the
    /// precision (`Dot2`), in that order, then rounded once. With a part not finite, the plain formula's IEEE
    /// answer.
    let multiply (a: Dual) (b: Dual) : Dual =
        if finite a && finite b then
            { Value = a.Value * b.Value
              Derivative = Wide.toFloat (Wide.dot2 (w a.Value) (w b.Derivative) (w a.Derivative) (w b.Value)) }
        else
            { Value = canonical (a.Value * b.Value)
              Derivative = canonical (a.Value * b.Derivative + a.Derivative * b.Value) }

    /// `a / b` = `a.Value / b.Value + ((a.Derivative b.Value − a.Value b.Derivative) / b.Value²) ε`, the
    /// quotient rule. The value is one IEEE quotient checked in the wide arithmetic; the derivative's numerator
    /// is `Dot2`, `b.Value²` one wide product, the quotient one wide quotient, so `b.Value²` neither overflows
    /// nor underflows where the derivative is representable. Refused: `NotFinite` for a part of `a` or `b`,
    /// `ZeroDivisor` where `b.Value` is zero, `QuotientOverflow` naming the part (0 the value, 1 the
    /// derivative) whose value rounds beyond the largest double.
    let divide (a: Dual) (b: Dual) : Result<Dual, NumbersError> =
        if not (Wide.finite a.Value) then
            Error(NotFinite("a", 0))
        elif not (Wide.finite a.Derivative) then
            Error(NotFinite("a", 1))
        elif not (Wide.finite b.Value) then
            Error(NotFinite("b", 0))
        elif not (Wide.finite b.Derivative) then
            Error(NotFinite("b", 1))
        elif b.Value = 0.0 then
            Error ZeroDivisor
        else
            let bv = w b.Value
            let value = Wide.div (w a.Value) bv

            let derivative =
                Wide.div (Wide.dot2 (w a.Derivative) bv (w (-a.Value)) (w b.Derivative)) (Wide.mul bv bv)

            if Wide.overflows value then
                Error(QuotientOverflow 0)
            elif Wide.overflows derivative then
                Error(QuotientOverflow 1)
            else
                Ok
                    { Value = Wide.toFloat value
                      Derivative = Wide.toFloat derivative }

    /// `exp a` = `e^v + e^v · d ε`. The value is the pinned exponential; the derivative is `e^v` formed with no
    /// range for `|v| ≤ 1456` (`Wide.exp`) times `d`, rounded once, so it is answered where `e^v` itself
    /// underflows or overflows and the product does not. Beyond `|v| = 1456` a non-zero derivative is an infinity
    /// (`v > 0`) or a zero (`v < 0`) of `d`'s sign without the product being formed: no finite `d`, from
    /// `2⁻¹⁰⁷⁴` to the largest double, brings it back (D1000007.1 item 5). With a part not finite, the plain
    /// formula's IEEE answer.
    let exp (a: Dual) : Dual =
        let value = Elementary.exp a.Value

        if not (finite a) then
            { Value = canonical value
              Derivative = canonical (value * a.Derivative) }
        else
            let derivative =
                match Wide.exp a.Value with
                | Some e -> Wide.toFloat (Wide.mul e (w a.Derivative))
                | None ->
                    if a.Derivative = 0.0 then
                        a.Derivative
                    elif a.Value > 0.0 then
                        (if a.Derivative < 0.0 then
                             Double.NegativeInfinity
                         else
                             Double.PositiveInfinity)
                    elif a.Derivative < 0.0 then
                        -0.0
                    else
                        0.0

            { Value = value
              Derivative = derivative }

    /// `ln a` = `ln v + (d / v) ε`. The value is the pinned logarithm; the derivative one wide quotient rounded
    /// once. Refused: `NotFinite`, `OutsideDomain` where `v` is not positive (zero included), and
    /// `QuotientOverflow 1` where `d / v` rounds beyond the largest double.
    let ln (a: Dual) : Result<Dual, NumbersError> =
        if not (Wide.finite a.Value) then
            Error(NotFinite("a", 0))
        elif not (Wide.finite a.Derivative) then
            Error(NotFinite("a", 1))
        elif a.Value <= 0.0 then
            Error OutsideDomain
        else
            let derivative = Wide.div (w a.Derivative) (w a.Value)

            if Wide.overflows derivative then
                Error(QuotientOverflow 1)
            else
                Ok
                    { Value = Elementary.ln a.Value
                      Derivative = Wide.toFloat derivative }

    /// `√a` = `√v + (d / (2√v)) ε`. The value is the correctly rounded root; the derivative one wide quotient by
    /// the root, doubled exactly, rounded once. Refused: `NotFinite`, `OutsideDomain` where `v` is negative,
    /// `NoDerivative` where `v` is zero (the derivative is unbounded there), and `QuotientOverflow 1`.
    let sqrt (a: Dual) : Result<Dual, NumbersError> =
        if not (Wide.finite a.Value) then
            Error(NotFinite("a", 0))
        elif not (Wide.finite a.Derivative) then
            Error(NotFinite("a", 1))
        elif a.Value < 0.0 then
            Error OutsideDomain
        elif a.Value = 0.0 then
            Error NoDerivative
        else
            let root = Wide.sqrt (w a.Value)
            let derivative = Wide.div (w a.Derivative) { root with E = root.E + 1 }

            if Wide.overflows derivative then
                Error(QuotientOverflow 1)
            else
                Ok
                    { Value = Wide.toFloat root
                      Derivative = Wide.toFloat derivative }

    /// `sin a` = `sin v + (cos v · d) ε`: the pinned sine and cosine, the derivative one product rounded once.
    let sin (a: Dual) : Dual =
        let struct (s, c) = Elementary.sinCos a.Value

        { Value = canonical s
          Derivative = canonical (c * a.Derivative) }

    /// `cos a` = `cos v − (sin v · d) ε`: the pinned sine and cosine, the derivative one product rounded once.
    let cos (a: Dual) : Dual =
        let struct (s, c) = Elementary.sinCos a.Value

        { Value = canonical c
          Derivative = canonical (-(s * a.Derivative)) }

    /// `atan a` = `atan v + (d / (1 + v²)) ε`: the pinned arc tangent; the derivative's `1 + v²` and the quotient
    /// in the wide arithmetic, rounded once, so a large `v` does not overflow `v²`. With a part not finite, the
    /// plain formula's IEEE answer (`d / ∞` is a zero).
    let atan (a: Dual) : Dual =
        let value = Elementary.atan a.Value

        if not (finite a) then
            { Value = canonical value
              Derivative = canonical (a.Derivative / (1.0 + a.Value * a.Value)) }
        else
            let v = w a.Value

            { Value = value
              Derivative = Wide.toFloat (Wide.div (w a.Derivative) (Wide.add Wide.one (Wide.mul v v))) }
