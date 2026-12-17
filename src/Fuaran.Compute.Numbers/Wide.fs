namespace Fuaran.Compute.Numbers

open Fuaran.Compute.LinearAlgebra

/// A finite double held as a mantissa and an exponent, `M · 2^E`: `M` is a signed zero (with `E = 0`) or has
/// magnitude in `[1, 2)`. Internal: the arithmetic every quotient, modulus and evaluation of this package is
/// formed in (D1000007.1 item 2).
[<Struct>]
type internal Wide = { M: float; E: int }

/// The wide-exponent arithmetic (D1000007.1 item 2). Every operation rounds its mantissa exactly as IEEE-754
/// rounds the same operation on doubles, but the exponent is an integer with no range, so nothing overflows,
/// underflows or is rounded away before the one final rounding `toFloat` makes. Where no double operation would
/// have left the normal range, each operation's answer is the double operation's, bit for bit. Built on
/// LinearAlgebra's exact power-of-two scaling (`Binary`, compute#5), under its grant: comparisons,
/// multiplications by powers of two and `+ − × ÷ √` only, no host mathematics call, so every host forms the
/// same bits.
module internal Wide =

    /// `|x|`, by a comparison and an exact negation; `+0` for either zero.
    let mag (x: float) : float =
        if x < 0.0 then -x
        elif x = 0.0 then 0.0
        else x

    /// Whether `x` is neither an infinity nor NaN.
    let finite (x: float) : bool = x - x = 0.0

    let zero: Wide = { M = 0.0; E = 0 }
    let one: Wide = { M = 1.0; E = 0 }

    /// `2⁻ᵈ` for `d = 0 .. 60`, each exact.
    let private down: float[] =
        let a = Array.create 61 1.0

        for d in 1..60 do
            a[d] <- a[d - 1] * 0.5

        a

    /// `m · 2ᵉ` normalised. `m` is finite, and a zero or at least `2⁻²⁰⁰` in magnitude, so its scaling is exact.
    let norm (m: float) (e: int) : Wide =
        if m = 0.0 then
            { M = m; E = 0 }
        else
            let a = mag m

            if a >= 2.0 && a < 4.0 then
                { M = m * 0.5; E = e + 1 }
            elif a >= 1.0 && a < 2.0 then
                { M = m; E = e }
            else
                let k = Binary.exponent m
                { M = Binary.ldexp m (-k); E = e + k }

    /// A finite double, exactly.
    let ofFloat (x: float) : Wide = norm x 0

    /// The double nearest `w`, rounded ONCE: exact in the normal range, onto the subnormal grid below the least
    /// normal double, a zero of `w`'s sign below half the least subnormal, an infinity of its sign beyond the
    /// largest double.
    let toFloat (w: Wide) : float =
        if w.M = 0.0 then w.M else Binary.ldexp w.M w.E

    let neg (w: Wide) : Wide = { w with M = -w.M }

    let isZero (w: Wide) : bool = w.M = 0.0

    let isNegative (w: Wide) : bool = w.M < 0.0

    /// `|w|`.
    let abs (w: Wide) : Wide = { w with M = mag w.M }

    /// `a · b`, rounded once.
    let mul (a: Wide) (b: Wide) : Wide =
        let m = a.M * b.M

        if m = 0.0 then { M = m; E = 0 }
        elif mag m >= 2.0 then { M = m * 0.5; E = a.E + b.E + 1 }
        else { M = m; E = a.E + b.E }

    /// `a / b`, rounded once; `b` is not zero.
    let div (a: Wide) (b: Wide) : Wide =
        let m = a.M / b.M

        if m = 0.0 then { M = m; E = 0 }
        elif mag m < 1.0 then { M = m * 2.0; E = a.E - b.E - 1 }
        else { M = m; E = a.E - b.E }

    /// `√a`, correctly rounded; `a` is not negative.
    let sqrt (a: Wide) : Wide =
        if a.M = 0.0 then
            a
        elif a.E % 2 = 0 then
            { M = sqrt a.M; E = a.E / 2 }
        else
            // `E` odd: `M · 2 ∈ [2, 4)`, whose root is in `[√2, 2)`; `E − 1` is even.
            { M = sqrt (a.M * 2.0)
              E = (a.E - 1) / 2 }

    /// The two operands at the larger exponent: `(x, y, E)` with `x + y` their sum at scale `2^E`, each exact,
    /// when the exponents are within 60 of each other. Both non-zero.
    let inline private aligned (a: Wide) (b: Wide) (d: int) : struct (float * float * int) =
        if d >= 0 then
            struct (a.M, b.M * down[d], a.E)
        else
            struct (a.M * down[-d], b.M, b.E)

    /// `a + b`, rounded once. Where the exponents differ by more than 60, the smaller is below a quarter of the
    /// larger's last place and the sum rounds to the larger, as IEEE-754 rounds it.
    let add (a: Wide) (b: Wide) : Wide =
        if a.M = 0.0 then
            (if b.M = 0.0 then { M = a.M + b.M; E = 0 } else b)
        elif b.M = 0.0 then
            a
        else
            let d = a.E - b.E

            if d > 60 then
                a
            elif d < -60 then
                b
            else
                let struct (x, y, e) = aligned a b d
                norm (x + y) e

    let sub (a: Wide) (b: Wide) : Wide = add a (neg b)

    /// `a · b` exactly, as `hi + lo`: `hi` the rounded product, `lo` its error (Dekker's product, on the
    /// mantissas, so no split overflows).
    let twoProd (a: Wide) (b: Wide) : struct (Wide * Wide) =
        let p = a.M * b.M

        if p = 0.0 then
            struct ({ M = p; E = 0 }, zero)
        else
            let split (x: float) =
                let c = 134217729.0 * x
                let h = c - (c - x)
                struct (h, x - h)

            let struct (ah, al) = split a.M
            let struct (bh, bl) = split b.M
            let err = ((ah * bh - p) + ah * bl + al * bh) + al * bl
            let e = a.E + b.E
            struct (norm p e, norm err e)

    /// `a + b` exactly, as `s + err`: `s` the rounded sum, `err` its error (Knuth's sum, at the larger exponent).
    let twoSum (a: Wide) (b: Wide) : struct (Wide * Wide) =
        if a.M = 0.0 || b.M = 0.0 then
            struct (add a b, zero)
        else
            let d = a.E - b.E

            if d > 60 then
                struct (a, b)
            elif d < -60 then
                struct (b, a)
            else
                let struct (x, y, e) = aligned a b d
                let s = x + y
                let bb = s - x
                let err = (x - (s - bb)) + (y - bb)
                struct (norm s e, norm err e)

    /// `a · b + c · d`, as if formed in twice the precision and then rounded (Ogita, Rump and Oishi's `Dot2`):
    /// the two products exactly, their rounded sum and its error, then the errors summed in the stated order
    /// `s + (σ + (π₁ + π₂))`.
    let dot2 (a: Wide) (b: Wide) (c: Wide) (d: Wide) : Wide =
        let struct (p, pe) = twoProd a b
        let struct (q, qe) = twoProd c d
        let struct (s, se) = twoSum p q
        add s (add se (add pe qe))

    /// Whether `|a| > |b|`.
    let greater (a: Wide) (b: Wide) : bool =
        if a.M = 0.0 then false
        elif b.M = 0.0 then true
        elif a.E <> b.E then a.E > b.E
        else mag a.M > mag b.M

    /// Whether the value rounds beyond the largest double.
    let overflows (w: Wide) : bool = w.E > 1023

    /// Whether the value is not zero and lies below the least normal double.
    let underflows (w: Wide) : bool = w.M <> 0.0 && w.E < -1022

    /// The sum of `terms`, each exact, as if formed exactly and then rounded: Knuth's sum applied along the list
    /// (`VecSum`, which changes no sum) until a pass changes nothing, so that each term is at most half a unit in
    /// the last place of the next. The last term is then the exact sum to within half a unit in its last place,
    /// and a little over only where the rest is exactly such a half (Priest's distillation). Every pass is
    /// error-free, so no cancellation among the terms costs a digit.
    let sum (terms: Wide[]) : Wide =
        let t = Array.copy terms
        let last = t.Length - 1
        let mutable moving = true

        while moving do
            moving <- false

            for i in 1..last do
                let struct (s, e) = twoSum t[i] t[i - 1]

                if s.M <> t[i].M || s.E <> t[i].E || e.M <> t[i - 1].M || e.E <> t[i - 1].E then
                    moving <- true

                t[i] <- s
                t[i - 1] <- e

        t[last]

    /// `ln 2` split so that `k · ln2Hi` is exact for `|k| < 2²⁰` (fdlibm's split); `ln2Hi + ln2Lo` is `ln 2`
    /// within `2⁻⁸⁶`.
    let ln2Hi = 6.93147180369123816490e-01
    let ln2Lo = 1.90821492927058770002e-10

    /// How far `exp` forms `eˣ`: beyond `|x| = 1456` every product of `eˣ` with a finite non-zero double is an
    /// infinity (`x > 0`) or a zero (`x < 0`) of the product's sign, so the caller answers that without the
    /// factor. The least non-zero `|d|` is `2⁻¹⁰⁷⁴` and a product rounds to infinity from `(2 − 2⁻⁵³) · 2¹⁰²³`,
    /// so every product overflows where `x ≥ ln ((2 − 2⁻⁵³) · 2¹⁰²³) + 1074 ln 2 ≈ 1454.2228`; the largest `|d|` is
    /// `(2 − 2⁻⁵²) · 2¹⁰²³` and a product rounds to zero at or below `2⁻¹⁰⁷⁵`, so every product underflows where
    /// `x ≤ −1075 ln 2 − ln ((2 − 2⁻⁵²) · 2¹⁰²³) ≈ −1454.9159` (D1000007.1 item 5).
    let expReach = 1456.0

    /// `eˣ` for a finite `x` with `|x| ≤ expReach`, with no range: the pinned exponential where it is a normal
    /// double (`|x| ≤ 708`); the square of the pinned exponential of `x / 2` (`x / 2` exact, its exponential a
    /// normal double) to `|x| ≤ 1416`; beyond that `2ᵏ · eʳ⁺ᶜ`, `x = k ln 2 + r + c` with `k` whole, `k · ln2Hi`
    /// and `x − k · ln2Hi` exact (Sterbenz), `r + c` that difference less `k · ln2Lo` as Knuth's sum, and `eʳ⁺ᶜ`
    /// the pinned `eʳ` plus `eʳ c`, rounded once. Beyond `expReach`, `None`: the sign of `x` says which end.
    let exp (x: float) : Wide option =
        if x <= 708.0 && x >= -708.0 then
            Some(ofFloat (Fuaran.Compute.Elementary.Elementary.exp x))
        elif x <= 1416.0 && x >= -1416.0 then
            let t = ofFloat (Fuaran.Compute.Elementary.Elementary.exp (x * 0.5))
            Some(mul t t)
        elif x <= expReach && x >= -expReach then
            let k = int (x * 1.4426950408889634 + (if x > 0.0 then 0.5 else -0.5))

            let kf = float k
            let hi = x - kf * ln2Hi
            let lo = -(kf * ln2Lo)
            let r = hi + lo
            let bb = r - hi
            let c = (hi - (r - bb)) + (lo - bb)
            let er = Fuaran.Compute.Elementary.Elementary.exp r
            let v = add (ofFloat er) (ofFloat (er * c))
            Some { v with E = v.E + k }
        else
            None
