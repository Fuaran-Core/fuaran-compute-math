namespace Fuaran.Compute.Distributions

open System
open Fuaran.Compute.Solvers
open Fuaran.Compute.Elementary

// ============================================================================
//  Phase 618 — the pinned distribution functions: the cumulative distribution
//  function and the quantile of the standard normal, Student's t, the
//  chi-square and Fisher's F distributions (DECISIONS.md D79).
//
//  Every function is `+ − × ÷`, comparisons, the correctly rounded square root
//  and the pinned functions of Fuaran.Compute.Elementary (`exp`, `ln`, the
//  normal pair, and `Special`'s incomplete gamma and beta functions, the
//  incomplete beta function's complement and the inverses of the two), in one
//  order, with no fused multiply-add and no host mathematics call, so a host
//  that transcribes them answers the same bits. No special function is
//  written here. The one iteration, the chi-square quantile, is
//  `Root.bracketedNewton` under a stated `StoppingRule`; the t and F quantiles
//  read `Special.inverseRegularizedBeta` and its complement's inverse, and
//  their distribution functions the complement where the argument is the
//  small one (Phase 636, DECISIONS.md D81).
//
//  The accuracy stated for each function is measured against a fifty-digit
//  reference (`tests/Fuaran.Compute.Math.Tests/DistributionsReference/
//  distributions_reference.py`, D79, D81 and benchmarks/results/), not proved,
//  and it inherits the special functions' own (D78, D81).
//
//  FSharp.Core, the solvers and Elementary only; Fable-clean.
// ============================================================================

/// What the families share: the float tests, `ln (1 + x)` and `exp x − 1` held to their relative
/// accuracy, the saddle-point forms of the Poisson and binomial masses every density at a large
/// parameter is read from, the draw a sample reads, and the odds at a root of the incomplete beta
/// function.
module internal Kernel =

    /// `2⁻¹⁰²²`, the smallest normal double.
    let minNormal = 2.2250738585072014e-308

    /// Neither an infinity nor a NaN.
    let finite (x: float) : bool = x - x = 0.0

    /// A parameter a distribution admits: above zero and finite.
    let positiveFinite (a: float) : bool = a > 0.0 && finite a

    /// A probability a quantile refuses: a NaN, or outside `[0, 1]`.
    let notProbability (p: float) : bool = Double.IsNaN p || p < 0.0 || p > 1.0

    /// `|x|`, by a comparison and a negation.
    let magnitude (x: float) : float = if x < 0.0 then -x else x

    /// `½ ln 2π`.
    let halfLn2Pi = 0.9189385332046727

    /// `ln 2`.
    let ln2 = 0.6931471805599453

    /// `2⁵³`: from here `1 + v` is `v` to the last place.
    let twoTo53 = 9007199254740992.0

    /// `ln (1 + x)` for `x ≥ −1`, by Goldberg's correction (What Every Computer Scientist Should Know
    /// About Floating-Point Arithmetic, 1991, theorem 4): `ln w · x / (w − 1)` with `w = 1 + x`, and `x`
    /// itself where `w` rounds to one, so an `x` far below one keeps its relative accuracy. It is two
    /// operations over the pinned `ln`, in this order (Phase 629, D629.1 item 6). `−∞` at `−1`, `+∞` at
    /// `+∞`, NaN below `−1`.
    let ln1p (x: float) : float =
        let w = 1.0 + x

        if w = 1.0 then x
        elif not (finite w) then Elementary.ln w
        else Elementary.ln w * x / (w - 1.0)

    /// `exp x − 1`, by the same correction read the other way (Kahan): `(u − 1) · x / ln u` with
    /// `u = exp x`, `x` itself where `u` rounds to one, and `−1` where `u − 1` does. So an `x` near
    /// zero keeps its relative accuracy. `+∞` at `+∞`.
    let expm1 (x: float) : float =
        let u = Elementary.exp x

        if u = 1.0 then
            x
        else
            let v = u - 1.0

            if v = -1.0 then -1.0
            elif not (finite u) then u
            else v * x / Elementary.ln u

    /// Stirling's error at `n = j / 2` for `j = 0 … 15`, the half-integers below eight: each the true
    /// value rounded once to the nearest double (the table of Loader's paper, re-derived at sixty
    /// digits; the entry at zero is never read).
    let private stirlingHalves: float[] =
        [| 0.0
           0.15342640972002736
           0.08106146679532726
           0.05481412105191765
           0.0413406959554093
           0.03316287351993629
           0.02767792568499834
           0.023746163656297496
           0.020790672103765093
           0.018488450532673187
           0.016644691189821193
           0.015134973221917378
           0.013876128823070748
           0.012810465242920227
           0.01189670994589177
           0.011104559758206917 |]

    /// Stirling's error `ln Γ(n + 1) − (n + ½) ln n + n − ½ ln 2π` for `n > 0`: what is left of
    /// `ln n!` once Stirling's formula is taken away, the small term a mass or density at a large
    /// parameter is made of (Loader, Fast and Accurate Computation of Binomial Probabilities, 2000).
    ///
    /// From `n = 8` it is the first eight terms of its asymptotic series in `1 / n`, the next term
    /// below `1e-16` there. Below, a whole number or a half one reads `stirlingHalves`, so a count's
    /// error is the true one to its last place; any other `n` is the definition read directly, whose
    /// terms are no larger than eighteen, so the answer is within a few units of `1e-15`, in absolute
    /// terms, of the true one.
    let stirlingError (n: float) : float =
        if n >= 8.0 then
            let r = 1.0 / n
            let w = r * r

            r
            * (1.0 / 12.0
               - w
                 * (1.0 / 360.0
                    - w
                      * (1.0 / 1260.0
                         - w
                           * (1.0 / 1680.0
                              - w
                                * (1.0 / 1188.0
                                   - w * (691.0 / 360360.0 - w * (1.0 / 156.0 - w * (3617.0 / 122400.0))))))))
        else
            let twice = n + n
            let index = int twice

            if twice = float index then
                stirlingHalves[index]
            else
                Special.gammaLn (n + 1.0) - (n + 0.5) * Elementary.ln n + n - halfLn2Pi

    /// The deviance part `x ln (x / m) + m − x` for `x > 0` and `m > 0`: zero at `x = m` and positive
    /// elsewhere (Loader's `bd0`).
    ///
    /// Where `x` and `m` are within a tenth of their sum it is the series in `v = (x − m) / (x + m)`,
    /// `(x − m) v + 2 x v Σ v^(2j) / (2j + 1)` over `j = 1 … 10`, every term of one sign, so the
    /// cancellation of the definition's three terms never happens; the terms left out are below
    /// `1e-22` of the sum. Elsewhere the definition, whose answer is then at least a fiftieth of `x`.
    /// The logarithm is of the quotient, and the difference of two logarithms where the quotient is
    /// outside the normal doubles.
    let deviance (x: float) (m: float) : float =
        let d = x - m
        let sum = x + m

        if finite sum && magnitude d < 0.1 * sum then
            let v = d / sum
            let w = v * v

            d * v
            + 2.0
              * x
              * v
              * w
              * (1.0 / 3.0
                 + w
                   * (1.0 / 5.0
                      + w
                        * (1.0 / 7.0
                           + w
                             * (1.0 / 9.0
                                + w
                                  * (1.0 / 11.0
                                     + w
                                       * (1.0 / 13.0
                                          + w * (1.0 / 15.0 + w * (1.0 / 17.0 + w * (1.0 / 19.0 + w * (1.0 / 21.0))))))))))
        else
            let r = x / m

            let l =
                if r >= minNormal && finite r then
                    Elementary.ln r
                else
                    Elementary.ln x - Elementary.ln m

            x * l + m - x

    /// `ln (e^(−m) m^x / Γ(x + 1))` for `x ≥ 0` and a finite `m > 0`, the Poisson mass with `x` any
    /// real: `−m` at `x = 0`, else `−stirlingError x − deviance x m − ½ ln (2π x)` (Loader's
    /// saddle-point form). No term is large where the answer is not, so a mass near its mode at a mean
    /// of a million is as accurate as one at a mean of ten.
    let poissonLog (x: float) (m: float) : float =
        if x = 0.0 then
            -m
        else
            (0.0 - stirlingError x - deviance x m) - (halfLn2Pi + 0.5 * Elementary.ln x)

    /// `ln (Γ(n + 1) / (Γ(x + 1) Γ(y + 1)) p^x q^y)` at `n = x + y`, for `x ≥ 0` and `y ≥ 0`, any
    /// reals, and `p + q = 1`: the binomial mass at `x` successes and `y` failures. The caller gives
    /// `y` and `q` themselves, each as accurately as it holds them, so neither is a rounded
    /// difference here.
    ///
    /// `stirlingError n − stirlingError x − stirlingError y − deviance x (n p) − deviance y (n q)
    /// − ½ ln (2π x y / n)` (Loader). With no successes it is `y ln q`, by `ln1p (−p)` below a `p` of
    /// one tenth, and with no failures `x ln p` likewise. At `p = 0` the mass is all at `x = 0`, and
    /// at `q = 0` all at `y = 0`.
    let binomialLog (x: float) (y: float) (p: float) (q: float) : float =
        if p = 0.0 then
            if x = 0.0 then 0.0 else Double.NegativeInfinity
        elif q = 0.0 then
            if y = 0.0 then 0.0 else Double.NegativeInfinity
        elif x = 0.0 then
            if y = 0.0 then 0.0
            elif p < 0.1 then y * ln1p -p
            else y * Elementary.ln q
        elif y = 0.0 then
            if q < 0.1 then x * ln1p -q else x * Elementary.ln p
        else
            let n = x + y

            (stirlingError n
             - stirlingError x
             - stirlingError y
             - deviance x (n * p)
             - deviance y (n * q))
            - (halfLn2Pi + 0.5 * Elementary.ln (x * (y / n)))

    /// The probability a sample reads its quantile at: the next draw of `Rng.uniform53`, a multiple of
    /// `2⁻⁵³` in `[0, 1)`, with the one draw that is zero read as `2⁻⁵⁴`. So a sample is a quantile
    /// strictly inside `(0, 1)` and is never a distribution's infinite end (D629.1 item 8).
    let openUniform (stream: Rng.Stream) : float =
        let u = Rng.uniform53 stream
        if u = 0.0 then 5.551115123125783e-17 else u

    /// The odds `x / (1 − x)` at the root of `I_x(a, b) = p`, for a `p` in `(0, 1)` held exactly.
    ///
    /// `Special.inverseRegularizedBeta a b p` is read first. A root at or below one half is accurate to
    /// its own last place and so are the odds. Above one half the function has answered `1 − y` for a
    /// small `y`, and the odds would divide by a `y` the subtraction rounded to the last place of one.
    /// Then the same root is read from its other end, `Special.inverseRegularizedBetaComplement b a p`,
    /// which is `y` itself and takes the same `p` (DECISIONS.md D81). No iteration is written here:
    /// each root is the special function's own.
    let betaOdds (a: float) (b: float) (p: float) : float =
        let x = Special.inverseRegularizedBeta a b p

        if not (x > 0.5) then
            x / (1.0 - x)
        else
            let y = Special.inverseRegularizedBetaComplement b a p
            (1.0 - y) / y

/// The standard normal distribution (DECISIONS.md D58, D79). Both functions ARE
/// `Fuaran.Compute.Elementary`'s `Elementary.normalCdf` and `Elementary.normalQuantile`, read under
/// the distribution's name: one implementation, the same bits.
[<RequireQualifiedAccess>]
module Normal =

    /// `Φ(x)`, the probability that a standard normal variate is at most `x`. `Φ(NaN)` is NaN; `0` at
    /// `−∞` and `1` at `+∞`.
    let cdf (x: float) : float = Elementary.normalCdf x

    /// `Φ⁻¹(p)`. `−∞` at `p = 0` and `+∞` at `p = 1`; NaN for a NaN and for a `p` outside `[0, 1]`.
    let quantile (p: float) : float = Elementary.normalQuantile p

/// Student's t distribution with `ν` degrees of freedom, any `ν` above zero (DECISIONS.md D79).
[<RequireQualifiedAccess>]
module StudentT =

    open Kernel

    /// `2³⁰`: from `|t| = 2³⁰ √ν` the tail is its leading term.
    let private farFrom = 1073741824.0

    /// `P(T ≤ −t)` for `t ≥ 0` (which is `P(T ≥ t)`): half the incomplete beta function
    /// `I_z(ν/2, ½)` at `z = ν / (ν + t²)`, in three arms by the size of `w = t² / (ν + t²) = 1 − z`.
    ///
    ///   - `t ≥ 2³⁰ √ν`: `z` is below `2⁻⁶⁰`, and the function is its leading term to the last place,
    ///     `(√ν / t)^ν / (ν B(ν/2, ½))`, the power the pinned `pow`. Nothing overflows or underflows
    ///     before the tail itself does, and the answer does not carry the error of an exponential of a
    ///     large exponent, as the function's own prefix does this far out.
    ///   - `t² (ν + 2) ≤ 3ν` (a `t²` below about three), or `2t² < ν`: it is `w` that is known to its
    ///     last place, and the function is the complement read there, `½ (1 − I_w(½, ν/2))` by
    ///     `Special.regularizedBetaComplement` (DECISIONS.md D81). That keeps a small tail's relative
    ///     accuracy at a large `ν`, where `ν / (ν + t²)` formed directly rounds away most of `t`, and it
    ///     is the centre too, where the tail is near one half.
    ///   - otherwise `z` is formed directly and is at most two thirds.
    let private upperTail (nu: float) (t: float) : float =
        let a = 0.5 * nu
        let t2 = t * t

        if t >= farFrom * sqrt nu then
            Elementary.pow (sqrt nu / t) nu / (nu * Special.beta a 0.5)
        elif t2 * (nu + 2.0) <= 3.0 * nu || 2.0 * t2 < nu then
            0.5 * Special.regularizedBetaComplement 0.5 a (t2 / (nu + t2))
        else
            0.5 * Special.regularizedBeta a 0.5 (nu / (nu + t2))

    /// `P(T ≤ x)`.
    ///
    /// The tail beyond `|x|` is computed once (see `upperTail`) and is the answer for `x < 0`; for
    /// `x ≥ 0` the answer is one minus it. So a lower tail keeps its relative accuracy, and
    /// `cdf ν (−x)` and `cdf ν x` sum to one within a rounding.
    ///
    /// `0` at `−∞` and `1` at `+∞`. NaN for a NaN and for a `ν` not above zero or not finite.
    let cdf (nu: float) (x: float) : float =
        if Double.IsNaN x || not (positiveFinite nu) then Double.NaN
        elif x < 0.0 then upperTail nu -x
        else 1.0 - upperTail nu x

    /// The quantile at a `p` in `(0, ½)`: negative.
    ///
    /// `t² / ν` is the odds at a root of the incomplete beta function, which has two names: the `z`
    /// with `I_z(ν/2, ½) = 2p`, and the `w = 1 − z` with `1 − I_w(½, ν/2) = 2p`. `2p` is exact, so each
    /// is read as it stands and the small one is used (DECISIONS.md D81): `z` while it is at most one
    /// half (`t² ≥ ν`), and `w` by `Special.inverseRegularizedBetaComplement` beyond. From `p = ¼`
    /// `1 − 2p` is exact too, and the odds are `betaOdds ½ (ν/2) (1 − 2p)`, the same two roots.
    ///
    /// An answer at or beyond `−2³⁰ √ν`, where `ν / t²` is below `2⁻⁶⁰` (and underflows long before
    /// the quantile overflows), is replaced by the leading term of the tail solved for `t`,
    /// `−√ν / (p ν B(ν/2, ½))^(1/ν)`, the power the pinned `pow`.
    let private lowerQuantile (nu: float) (p: float) : float =
        let a = 0.5 * nu

        let t =
            if p >= 0.25 then
                -(sqrt (nu * betaOdds 0.5 a (1.0 - 2.0 * p)))
            else
                let z = Special.inverseRegularizedBeta a 0.5 (2.0 * p)

                if not (z > 0.5) then
                    -(sqrt (nu * (1.0 - z) / z))
                else
                    let w = Special.inverseRegularizedBetaComplement 0.5 a (2.0 * p)
                    -(sqrt (nu * w / (1.0 - w)))

        if -t >= farFrom * sqrt nu then
            -(sqrt nu / Elementary.pow (p * nu * Special.beta a 0.5) (1.0 / nu))
        else
            t

    /// The `t` with `P(T ≤ t) = p`.
    ///
    /// Below one half it is `lowerQuantile`; above, the negation of the quantile at `1 − p`, a
    /// subtraction that is exact, so the function is odd about one half bit for bit. It reads
    /// `Special.inverseRegularizedBeta` and iterates nothing of its own.
    ///
    /// `0` at `p = ½`, `−∞` at `p = 0` and `+∞` at `p = 1`; `−∞` or `+∞` also where the quantile is
    /// beyond the largest double. NaN for a NaN, for a `ν` not above zero or not finite, for a `p`
    /// outside `[0, 1]`, and where the special function answers NaN.
    let quantile (nu: float) (p: float) : float =
        if notProbability p || not (positiveFinite nu) then
            Double.NaN
        elif p = 0.0 then
            Double.NegativeInfinity
        elif p = 1.0 then
            Double.PositiveInfinity
        elif p = 0.5 then
            0.0
        elif p < 0.5 then
            lowerQuantile nu p
        else
            -(lowerQuantile nu (1.0 - p))

/// The chi-square distribution with `k` degrees of freedom, any `k` above zero (DECISIONS.md D79).
[<RequireQualifiedAccess>]
module ChiSquare =

    open Kernel

    /// `P(X ≤ x) = P(k/2, x/2)`, the regularized lower incomplete gamma function.
    ///
    /// `0` for every `x ≤ 0` and `1` at `+∞`. NaN for a NaN, for a `k` not above zero or not finite, and
    /// where the special function answers NaN: a `k` beyond about `1.624 × 10⁸`, at an `x` just below
    /// `k + 2`, where the incomplete gamma function's series has not settled in 65536 terms. Measured,
    /// not proved: every `x` is answered up to `k = 1.624 × 10⁸`, and some `x` answers NaN from about
    /// `1.62418 × 10⁸`, the stretch of such `x` widening as `k` grows.
    let cdf (k: float) (x: float) : float =
        if Double.IsNaN x || not (positiveFinite k) then Double.NaN
        elif x <= 0.0 then 0.0
        else Special.regularizedGammaP (0.5 * k) (0.5 * x)

    /// The quantile's rule: Newton stops when a step moved the point by less than `2⁻⁴⁰` of itself, or
    /// at one hundred iterations, where the function answers NaN.
    let private rule: StoppingRule =
        StoppingRule.create 100 (StoppingTest.RelativeChange(9.094947017729282e-13, minNormal))

    /// `(f u, f′ u)` for the root of `P(a, u) = p`, with `q = 1 − p`: `P − p`, read as `q − Q` where
    /// `p > ½` so an upper tail keeps its precision, and the density `uᵃ⁻¹ e⁻ᵘ / Γ(a)`. At `u = 0` the
    /// value is `−p`.
    let private residual (a: float) (p: float) (q: float) (u: float) : float * float =
        if u = 0.0 then
            -p, 0.0
        else
            (if p <= 0.5 then
                 Special.regularizedGammaP a u - p
             else
                 q - Special.regularizedGammaQ a u),
            Elementary.exp ((a - 1.0) * Elementary.ln u - u - Special.gammaLn a)

    /// The `x` with `P(X ≤ x) = p`: twice the root `u` of `P(k/2, u) = p`, found by
    /// `Root.bracketedNewton`.
    ///
    ///   - The residual is `P(a, u) − p`, read as `(1 − p) − Q(a, u)` where `p > ½`; the derivative is
    ///     the density.
    ///   - The bracket is `[0, a + √(2aL) + L]` with `L = ln 2` where `p ≤ ½` and `−ln (1 − p)` above:
    ///     the gamma distribution's tail beyond that point is at most `e⁻ᴸ`, so the residual there is
    ///     not negative.
    ///   - The start is the leading term of the function at zero solved for `u`,
    ///     `exp ((ln p + ln Γ(a + 1)) / a)`, where `a < −0.62 ln p`; otherwise Wilson and Hilferty's
    ///     `a (1 − 1/(9a) + z √(1/(9a)))³` over the pinned normal quantile `z`; and half the bracket
    ///     where that lands outside it.
    ///   - The shrink fraction is one, and the rule: stop when a step moved the point by less than
    ///     `2⁻⁴⁰` of itself, at most one hundred iterations.
    ///
    /// `0` at `p = 0` and `+∞` at `p = 1`; `0` where the start at zero underflows. NaN for a NaN, for a
    /// `k` not above zero or not finite, for a `p` outside `[0, 1]`, and where the solver refuses (the
    /// cap, or a special function that answered NaN at any point it read, so a NaN is never passed
    /// over). The median answers NaN beyond a `k` of about `1.624 × 10⁸` (measured: answered at
    /// `1.624 × 10⁸`, NaN at `1.626 × 10⁸`), a tail level further out.
    let quantile (k: float) (p: float) : float =
        if notProbability p || not (positiveFinite k) then
            Double.NaN
        elif p = 0.0 then
            0.0
        elif p = 1.0 then
            Double.PositiveInfinity
        else
            let a = 0.5 * k
            let q = 1.0 - p
            let l = if p <= 0.5 then ln2 else -(Elementary.ln q)
            let hi = a + sqrt (2.0 * a * l) + l
            let lnP = Elementary.ln p
            let small = a < -0.62 * lnP

            let start =
                if small then
                    Elementary.exp ((lnP + Special.gammaLn (a + 1.0)) / a)
                else
                    let c = 1.0 / (9.0 * a)
                    let s = 1.0 - c + Elementary.normalQuantile p * sqrt c
                    a * s * s * s

            if small && start = 0.0 then
                0.0
            else
                let u0 = if start > 0.0 && start < hi then start else 0.5 * hi

                let solved: Result<Stopped<float>, SolverError<float, unit>> =
                    Root.bracketedNewton rule 1.0 (residual a p q) 0.0 hi u0

                match solved with
                | Ok at -> 2.0 * at.State
                | Error _ -> Double.NaN

/// Fisher's F distribution with `d1` and `d2` degrees of freedom, each above zero (DECISIONS.md D79).
[<RequireQualifiedAccess>]
module FisherF =

    open Kernel

    /// `P(F ≤ x) = I_w(d1/2, d2/2)` at `w = d1 x / (d1 x + d2)`.
    ///
    /// Where `d1 x ≤ d2` the function is read at `w`, formed directly. Beyond, `w` is near one and it is
    /// `z = d2 / (d1 x + d2)` that is known to its last place: the function is the complement read
    /// there, `1 − I_z(d2/2, d1/2)` by `Special.regularizedBetaComplement` (DECISIONS.md D81), so a
    /// small probability at a large `d1` keeps its relative accuracy.
    ///
    /// `0` for every `x ≤ 0` and `1` at `+∞`. NaN for a NaN, for a `d1` or `d2` not above zero or not
    /// finite, and where the special function answers NaN.
    let cdf (d1: float) (d2: float) (x: float) : float =
        if Double.IsNaN x || not (positiveFinite d1 && positiveFinite d2) then
            Double.NaN
        elif x <= 0.0 then
            0.0
        else
            let a = 0.5 * d1
            let b = 0.5 * d2
            let n = d1 * x

            if n <= d2 then
                Special.regularizedBeta a b (n / (n + d2))
            else
                Special.regularizedBetaComplement b a (d2 / (n + d2))

    /// The `x` with `P(F ≤ x) = p`: `(d2 / d1) · w / (1 − w)` at the root `w` of
    /// `I_w(d1/2, d2/2) = p`.
    ///
    /// Up to `p = ½` the odds are `betaOdds` of that problem. Above, `1 − p` is exact and the mirrored
    /// problem `I_z(d2/2, d1/2) = 1 − p` is the one read, the answer the reciprocal of its odds. It
    /// reads `Special.inverseRegularizedBeta` and its complement's inverse and iterates nothing of its
    /// own.
    ///
    /// `0` at `p = 0` and `+∞` at `p = 1`; `0` or `+∞` also where the root is nearer an end than the
    /// smallest double. NaN for a NaN, for a `d1` or `d2` not above zero or not finite, for a `p`
    /// outside `[0, 1]`, and where the special function answers NaN.
    let quantile (d1: float) (d2: float) (p: float) : float =
        if notProbability p || not (positiveFinite d1 && positiveFinite d2) then
            Double.NaN
        elif p = 0.0 then
            0.0
        elif p = 1.0 then
            Double.PositiveInfinity
        else
            let a = 0.5 * d1
            let b = 0.5 * d2

            if p <= 0.5 then
                d2 * betaOdds a b p / d1
            else
                d2 / (d1 * betaOdds b a (1.0 - p))
