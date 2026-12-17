namespace Fuaran.Compute.Numbers

open System
open Fuaran.Compute.Elementary

/// Complex numbers (compute#7, `D1000007.1` items 3 to 5). The four operations in stated orders, the
/// conjugate, modulus and argument, and the exponential, logarithm and principal square root built from the
/// pinned real functions. Every product, quotient and modulus is formed in the wide-exponent arithmetic, so no
/// intermediate overflows, underflows or is rounded away: each part of an answer is rounded ONCE from its wide
/// value, onto the subnormal grid below the least normal double (where it keeps its absolute accuracy, not its
/// relative accuracy) and to an infinity only where that value is beyond the largest double. A quotient beyond
/// the largest double is refused by name, never answered as an infinity.
///
/// Branch cuts, and the answers at zero, infinity and NaN (D1000007.1 item 4):
///
/// | operation | zero | a part infinite or NaN | branch cut |
/// |---|---|---|---|
/// | `add`, `sub`, `conjugate` | part by part | IEEE-754, part by part | — |
/// | `multiply` | signed zeros, IEEE | the plain formula's IEEE answer | — |
/// | `divide` | `0 / b` is a signed zero; `a / 0` refused `ZeroDivisor` | refused `NotFinite` | — |
/// | `modulus` | `+0` | `+∞` if a part is infinite, else NaN | — |
/// | `argument` | `±0` or `±π` by the signs, as `Elementary.atan2` | `Elementary.atan2`'s table | the negative real axis: `+π` above (`Im = +0`), `−π` below (`Im = −0`) |
/// | `exp` | `1` | NaN in both parts | — |
/// | `log` | `−∞ + i·argument` | NaN in both parts | the negative real axis, as `argument` |
/// | `sqrt` | `+0 + i·Im` (the zero's own sign) | NaN in both parts | the negative real axis: `+i√|x|` above, `−i√|x|` below |
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Complex =

    let private nan: Complex = { Re = Double.NaN; Im = Double.NaN }

    let private w (x: float) = Wide.ofFloat x

    let private bothFinite (z: Complex) = Wide.finite z.Re && Wide.finite z.Im

    /// `a + b`: `(a.Re + b.Re) + (a.Im + b.Im) i`, one IEEE operation each.
    let add (a: Complex) (b: Complex) : Complex = { Re = a.Re + b.Re; Im = a.Im + b.Im }

    /// `a − b`: `(a.Re − b.Re) + (a.Im − b.Im) i`, one IEEE operation each.
    let sub (a: Complex) (b: Complex) : Complex = { Re = a.Re - b.Re; Im = a.Im - b.Im }

    /// `a · b` = `(a.Re b.Re − a.Im b.Im) + (a.Re b.Im + a.Im b.Re) i`. Each part is a sum of two products formed
    /// exactly and summed as if in twice the precision (`Dot2`), in that order, then rounded once: each part is
    /// within about one unit in the last place of its true value, cancellation included. A part beyond the
    /// largest double is an infinity of its sign; one below the least normal double is rounded onto the
    /// subnormal grid. With a part not finite, the plain formula's IEEE answer.
    let multiply (a: Complex) (b: Complex) : Complex =
        if bothFinite a && bothFinite b then
            { Re = Wide.toFloat (Wide.dot2 (w a.Re) (w b.Re) (w (-a.Im)) (w b.Im))
              Im = Wide.toFloat (Wide.dot2 (w a.Re) (w b.Im) (w a.Im) (w b.Re)) }
        else
            let re = a.Re * b.Re - a.Im * b.Im
            let im = a.Re * b.Im + a.Im * b.Re

            { Re = (if Double.IsNaN re then Double.NaN else re)
              Im = (if Double.IsNaN im then Double.NaN else im) }

    /// The wide quotient's parts, `b` not zero: `((a.Re b.Re + a.Im b.Im) + (a.Im b.Re − a.Re b.Im) i) /
    /// (b.Re² + b.Im²)`, each numerator by `Dot2`, the denominator two rounded squares and their rounded sum.
    let internal quotient (ar: Wide) (ai: Wide) (br: Wide) (bi: Wide) : struct (Wide * Wide) =
        let den = Wide.add (Wide.mul br br) (Wide.mul bi bi)
        let re = Wide.div (Wide.dot2 ar br ai bi) den
        let im = Wide.div (Wide.dot2 ai br (Wide.neg ar) bi) den
        struct (re, im)

    /// `a / b` = `((a.Re b.Re + a.Im b.Im) + (a.Im b.Re − a.Re b.Im) i) / (b.Re² + b.Im²)`, every step in the
    /// wide-exponent arithmetic: each numerator by `Dot2`, the denominator two rounded squares and their sum,
    /// each part one rounded quotient, then rounded once to a double. So a part is answered wherever its true
    /// value is representable, at either end of the range: no scaling rounds an operand away. Refused:
    /// `NotFinite` for a part of `a` (`"a"`) or `b` (`"b"`) not finite, `ZeroDivisor` where both parts of `b`
    /// are zero, and `QuotientOverflow` naming the part (0 real, 1 imaginary) whose value rounds beyond the
    /// largest double. A part below the least normal double is rounded once onto the subnormal grid, and below
    /// half the least subnormal is a zero of its sign: that is the limit of the doubles, stated, not a refusal.
    let divide (a: Complex) (b: Complex) : Result<Complex, NumbersError> =
        if not (Wide.finite a.Re) then
            Error(NotFinite("a", 0))
        elif not (Wide.finite a.Im) then
            Error(NotFinite("a", 1))
        elif not (Wide.finite b.Re) then
            Error(NotFinite("b", 0))
        elif not (Wide.finite b.Im) then
            Error(NotFinite("b", 1))
        elif b.Re = 0.0 && b.Im = 0.0 then
            Error ZeroDivisor
        else
            let struct (re, im) = quotient (w a.Re) (w a.Im) (w b.Re) (w b.Im)

            if Wide.overflows re then
                Error(QuotientOverflow 0)
            elif Wide.overflows im then
                Error(QuotientOverflow 1)
            else
                Ok
                    { Re = Wide.toFloat re
                      Im = Wide.toFloat im }

    /// The conjugate, `Re − Im i`: the imaginary part negated, exactly.
    let conjugate (z: Complex) : Complex = { Re = z.Re; Im = -z.Im }

    /// `√(Re² + Im²)` in the wide arithmetic, the two squares exact and summed as if in twice the precision.
    let internal modulusWide (z: Complex) : Wide =
        let re = w z.Re
        let im = w z.Im
        Wide.sqrt (Wide.dot2 re re im im)

    /// The modulus `|z| = √(Re² + Im²)`, formed with no intermediate leaving the range (the squares exact, their
    /// sum as if in twice the precision, the root correctly rounded, then one rounding), so it is answered at
    /// either end of the range and within about one unit in the last place. `+∞` only where the true modulus is
    /// beyond the largest double (at most `√2` times it); `+∞` for a part infinite, NaN for a part NaN and
    /// neither infinite.
    let modulus (z: Complex) : float =
        if bothFinite z then
            Wide.toFloat (modulusWide z)
        elif Double.IsInfinity z.Re || Double.IsInfinity z.Im then
            Double.PositiveInfinity
        else
            Double.NaN

    /// The argument, `Elementary.atan2 Im Re`, in `[−π, π]`: `+π` on the negative real axis approached from
    /// above (`Im = +0`) and `−π` from below (`Im = −0`); the signs of a zero decide at the origin.
    let argument (z: Complex) : float = Elementary.atan2 z.Im z.Re

    /// The exponential, `e^Re (cos Im + i sin Im)`: the pinned sine and cosine of `Im`, and `e^Re` formed with no
    /// range for `|Re| ≤ 1456` (`Wide.exp`), each part one wide product rounded once. A part is an infinity of its
    /// sign only where its true value is beyond the largest double, and a zero of its sign at or below half the
    /// least subnormal. Beyond `|Re| = 1456` every non-zero part is that infinity or zero without the product
    /// being formed: no finite non-zero cosine or sine, the least being `sin 2⁻¹⁰⁷⁴ = 2⁻¹⁰⁷⁴`, brings it back
    /// (D1000007.1 item 5). NaN in both parts for a part not finite.
    let exp (z: Complex) : Complex =
        if not (bothFinite z) then
            nan
        else
            let struct (s, c) = Elementary.sinCos z.Im

            match Wide.exp z.Re with
            | Some e ->
                { Re = Wide.toFloat (Wide.mul e (w c))
                  Im = Wide.toFloat (Wide.mul e (w s)) }
            | None ->
                // Beyond `|Re| = 1456` a non-zero part times `e^Re` is beyond the largest double or at or below
                // half the least subnormal, since `2⁻¹⁰⁷⁴ ≤ |part| ≤ 1`; the sine of a double is zero only at zero.
                let huge = z.Re > 0.0

                let part (f: float) =
                    if f = 0.0 then
                        f
                    elif huge then
                        (if f < 0.0 then
                             Double.NegativeInfinity
                         else
                             Double.PositiveInfinity)
                    elif f < 0.0 then
                        -0.0
                    else
                        0.0

                { Re = part c; Im = part s }

    let private sqrtHalf = 0.70710678118654752440

    /// The principal logarithm, `ln |z| + i·argument z`. `ln |z|` is read from `|z|² = s + σ + π₁ + π₂`, the two
    /// squares and their sum split exactly, with no range. Where `s` lies in `[√½, √2)`, as `½ ln (1 + w)` with
    /// `w = (s − 1) + σ + π₁ + π₂`, `s − 1` exact (Sterbenz) and the four summed error-free and rounded once
    /// (`Wide.sum`), so a modulus near one keeps its relative accuracy however far its terms cancel; `ln (1 + w)`
    /// is the pinned logarithm by Goldberg's identity, `ln (1 + w) · w / ((1 + w) − 1)`, and `w / 2` where `1 + w`
    /// rounds to one. Elsewhere as `½ (k ln 2 + ln m + (σ + (π₁ + π₂)) / s)`, `s = m · 2ᵏ` with `m` in `[√½, √2)`
    /// and `k ≠ 0`: the low part is rounded twice there, at `2⁻¹⁰⁶ |z|²`, beside `|ln |z|²| ≥ ½ ln 2`. The cut is
    /// the negative real axis, as `argument`'s. `log 0` is `−∞ + i·argument`; NaN in both parts for a part not
    /// finite.
    let log (z: Complex) : Complex =
        if not (bothFinite z) then
            nan
        elif z.Re = 0.0 && z.Im = 0.0 then
            { Re = Double.NegativeInfinity
              Im = Elementary.atan2 z.Im z.Re }
        else
            let re = w z.Re
            let im = w z.Im
            let struct (p, pe) = Wide.twoProd re re
            let struct (q, qe) = Wide.twoProd im im
            let struct (s, se) = Wide.twoSum p q
            // `|z|² = s + se + pe + qe` exactly; `s = M · 2^E`, `M` in `[1, 2)`.
            let m, k =
                if s.M >= 2.0 * sqrtHalf then
                    s.M * 0.5, s.E + 1
                else
                    s.M, s.E

            let lnModulus =
                if k = 0 then
                    // `s` in `[√½, √2)`: `|z|² − 1` is the four exact terms' sum, rounded once.
                    let d = Wide.sum [| Wide.sub s Wide.one; se; pe; qe |]
                    let u = Wide.toFloat d
                    let v = 1.0 + u

                    if v = 1.0 then
                        // `½ ln (1 + d) = (d / 2)(1 − d / 2 + …)` with `|d| ≤ 2⁻⁵³`: `d / 2`, rounded once.
                        Wide.toFloat { d with E = d.E - 1 }
                    else
                        0.5 * (Elementary.ln v * u / (v - 1.0))
                else
                    // `ln (s + lo) = ln s + lo / s` to the precision kept.
                    let lo = Wide.add se (Wide.add pe qe)
                    let kf = float k
                    let tail = Wide.toFloat (Wide.div lo s)
                    0.5 * (kf * Wide.ln2Hi + (kf * Wide.ln2Lo + (Elementary.ln m + tail)))

            { Re = lnModulus
              Im = Elementary.atan2 z.Im z.Re }

    /// The principal square root, with a real part not negative (Kahan's form): `t = √((|Re| + |z|) / 2)`, then
    /// `t + i·Im / (2t)` where `Re ≥ 0`, and `|Im| / (2t) ± i·t` (the sign of `Im`) where `Re < 0`. `|z|` and
    /// every step are in the wide arithmetic, so no intermediate leaves the range and each part is rounded once.
    /// The cut is the negative real axis: `√(−4 + 0i) = 2i`, `√(−4 − 0i) = −2i`. `√(±0 ± 0i) = +0 ± 0i`, the
    /// imaginary zero's sign kept. NaN in both parts for a part not finite.
    let sqrt (z: Complex) : Complex =
        if not (bothFinite z) then
            nan
        elif z.Re = 0.0 && z.Im = 0.0 then
            { Re = 0.0; Im = z.Im }
        else
            let r = modulusWide z
            let half = { M = 1.0; E = -1 }
            let t = Wide.sqrt (Wide.mul (Wide.add (Wide.abs (w z.Re)) r) half)
            let twoT = { t with E = t.E + 1 }

            if z.Re >= 0.0 then
                { Re = Wide.toFloat t
                  Im = Wide.toFloat (Wide.div (w z.Im) twoT) }
            else
                let tf = Wide.toFloat t

                { Re = Wide.toFloat (Wide.div (Wide.abs (w z.Im)) twoT)
                  Im =
                    (if z.Im < 0.0 || (z.Im = 0.0 && 1.0 / z.Im < 0.0) then
                         -tf
                     else
                         tf) }
