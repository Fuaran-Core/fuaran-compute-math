namespace Fuaran.Compute.Distributions

open System
open Fuaran.Compute.Elementary

// ============================================================================
//  Phase 629 — a continuous distribution as a value (D629.1): a closed union
//  of nine families, constructors that refuse an invalid parameter by name, and
//  one set of operations over every case: the log-density and the density, the
//  distribution function, the survival function, the quantile, four moments
//  and seeded draws.
//
//  Every operation is `+ − × ÷`, comparisons, the correctly rounded square root
//  and the pinned functions of Fuaran.Compute.Elementary, in one order, with no
//  fused multiply-add and no host mathematics call. No special function and no
//  iteration is written here: the incomplete gamma and beta functions and their
//  inverses are `Special`'s, and the t, chi-square and F cases read the four
//  modules of Distributions.fs, whose bits they keep.
//
//  FSharp.Core, the solvers and Elementary only; Fable-clean.
// ============================================================================

/// Why a constructor refused a parameter, by name (D629.1 item 2). `parameter` is the constructor's
/// own name of the argument.
[<RequireQualifiedAccess>]
type ParameterError =
    /// A NaN or an infinity, where every parameter is a finite number.
    | NotFinite of parameter: string
    /// Zero or below, where the family takes a value above zero (a scale, a shape, a rate, degrees of
    /// freedom).
    | NotPositive of parameter: string * value: float
    /// Below zero, where the family takes a count or a mean that is not negative.
    | Negative of parameter: string * value: float
    /// Outside `[0, 1]`, where the family takes a probability.
    | NotProbability of parameter: string * value: float
    /// A uniform distribution whose lower end is not below its upper end.
    | NotOrdered of lower: float * upper: float
    /// A hypergeometric count above the population it is drawn from.
    | ExceedsPopulation of parameter: string * value: int * population: int

/// The named checks the constructors and `validate` read, each `None` where the parameter is
/// admitted.
module internal Check =

    open Kernel

    /// A finite number.
    let real (name: string) (v: float) : ParameterError option =
        if finite v then
            None
        else
            Some(ParameterError.NotFinite name)

    /// A finite number above zero.
    let positive (name: string) (v: float) : ParameterError option =
        if not (finite v) then
            Some(ParameterError.NotFinite name)
        elif not (v > 0.0) then
            Some(ParameterError.NotPositive(name, v))
        else
            None

    /// A finite number that is not negative.
    let notNegative (name: string) (v: float) : ParameterError option =
        if not (finite v) then Some(ParameterError.NotFinite name)
        elif v < 0.0 then Some(ParameterError.Negative(name, v))
        else None

    /// A probability: a finite number in `[0, 1]`.
    let probability (name: string) (v: float) : ParameterError option =
        if not (finite v) then
            Some(ParameterError.NotFinite name)
        elif v < 0.0 || v > 1.0 then
            Some(ParameterError.NotProbability(name, v))
        else
            None

    /// A count that is not negative.
    let count (name: string) (n: int) : ParameterError option =
        if n < 0 then
            Some(ParameterError.Negative(name, float n))
        else
            None

/// A continuous distribution, as data: one case a family, carrying its parameters (D629.1 item 1).
/// The set is closed, so a family added later is a new case and a change every exhaustive match
/// sees. A value built by a constructor of the `Continuous` module is valid; one built from a case
/// directly is held to the same rule by `Continuous.validate`, and every operation answers NaN over
/// a value the rule refuses.
[<RequireQualifiedAccess>]
type Continuous =
    /// The normal distribution with this mean and standard deviation (above zero).
    | Normal of mean: float * sd: float
    /// The distribution of `exp Z` for a normal `Z` with mean `mu` and standard deviation `sigma`.
    | LogNormal of mu: float * sigma: float
    /// The gamma distribution with this shape and scale, each above zero; its mean is their product.
    | Gamma of shape: float * scale: float
    /// The beta distribution on `[0, 1]` with parameters `a` and `b`, each above zero.
    | Beta of a: float * b: float
    /// The Weibull distribution with this shape and scale, each above zero.
    | Weibull of shape: float * scale: float
    /// Student's t distribution with `nu` degrees of freedom, above zero.
    | StudentT of nu: float
    /// The chi-square distribution with `k` degrees of freedom, above zero.
    | ChiSquare of k: float
    /// Fisher's F distribution with `d1` and `d2` degrees of freedom, each above zero.
    | FisherF of d1: float * d2: float
    /// The uniform distribution on `[lower, upper]`, `lower` below `upper`.
    | Uniform of lower: float * upper: float

/// The constructors of a `Continuous` value and the operations over one (Phase 629, D629.1).
///
/// Every operation answers NaN for a NaN argument and for a value `validate` refuses. Outside the
/// family's support a density is zero (its logarithm `−∞`), the distribution function is zero below
/// and one above, and the survival function the reverse. A quantile answers NaN for a probability
/// outside `[0, 1]` and the ends of the support at zero and one. A moment that does not exist is
/// NaN, and one whose integral diverges upwards with every lower moment finite is `+∞`.
[<RequireQualifiedAccess>]
module Continuous =

    open Kernel

    let private nan = Double.NaN
    let private inf = Double.PositiveInfinity
    let private negInf = Double.NegativeInfinity

    /// The named refusal of a value's parameters, or `None` for a value its family admits.
    let private refusal (d: Continuous) : ParameterError option =
        match d with
        | Continuous.Normal(mean, sd) -> Check.real "mean" mean |> Option.orElse (Check.positive "sd" sd)
        | Continuous.LogNormal(mu, sigma) -> Check.real "mu" mu |> Option.orElse (Check.positive "sigma" sigma)
        | Continuous.Gamma(shape, scale)
        | Continuous.Weibull(shape, scale) ->
            Check.positive "shape" shape |> Option.orElse (Check.positive "scale" scale)
        | Continuous.Beta(a, b) -> Check.positive "a" a |> Option.orElse (Check.positive "b" b)
        | Continuous.StudentT nu -> Check.positive "nu" nu
        | Continuous.ChiSquare k -> Check.positive "k" k
        | Continuous.FisherF(d1, d2) -> Check.positive "d1" d1 |> Option.orElse (Check.positive "d2" d2)
        | Continuous.Uniform(lower, upper) ->
            Check.real "lower" lower
            |> Option.orElse (Check.real "upper" upper)
            |> Option.orElse (
                if not (lower < upper) then
                    Some(ParameterError.NotOrdered(lower, upper))
                elif not (finite (upper - lower)) then
                    Some(ParameterError.NotFinite "upper - lower")
                else
                    None
            )

    /// The value itself where its family admits its parameters, else the refusal by name: what a
    /// constructor answers, over a value built from a case directly (one read from data, say).
    let validate (d: Continuous) : Result<Continuous, ParameterError> =
        match refusal d with
        | None -> Ok d
        | Some why -> Error why

    // ---- the constructors ---------------------------------------------------------------------------

    /// The normal distribution with this mean and standard deviation. Refused: a mean that is not
    /// finite, a standard deviation that is not finite or not above zero.
    let normal (mean: float) (sd: float) : Result<Continuous, ParameterError> = validate (Continuous.Normal(mean, sd))

    /// The log-normal distribution: `exp Z` for a normal `Z` with mean `mu` and standard deviation
    /// `sigma`. Refused as `normal`.
    let logNormal (mu: float) (sigma: float) : Result<Continuous, ParameterError> =
        validate (Continuous.LogNormal(mu, sigma))

    /// The gamma distribution with this shape and scale. Refused: either not finite or not above zero.
    let gamma (shape: float) (scale: float) : Result<Continuous, ParameterError> =
        validate (Continuous.Gamma(shape, scale))

    /// The exponential distribution with this rate: the gamma distribution of shape one and scale
    /// `1 / rate`. Refused: a rate that is not finite or not above zero.
    let exponential (rate: float) : Result<Continuous, ParameterError> =
        match Check.positive "rate" rate with
        | Some why -> Error why
        | None -> validate (Continuous.Gamma(1.0, 1.0 / rate))

    /// The Erlang distribution, the sum of `k` exponential variables of this rate: the gamma
    /// distribution of shape `k` and scale `1 / rate`. Refused: a `k` below one, a rate that is not
    /// finite or not above zero.
    let erlang (k: int) (rate: float) : Result<Continuous, ParameterError> =
        if k < 1 then
            Error(ParameterError.NotPositive("k", float k))
        else
            match Check.positive "rate" rate with
            | Some why -> Error why
            | None -> validate (Continuous.Gamma(float k, 1.0 / rate))

    /// The beta distribution with parameters `a` and `b`. Refused: either not finite or not above zero.
    let beta (a: float) (b: float) : Result<Continuous, ParameterError> = validate (Continuous.Beta(a, b))

    /// The Weibull distribution with this shape and scale. Refused: either not finite or not above
    /// zero.
    let weibull (shape: float) (scale: float) : Result<Continuous, ParameterError> =
        validate (Continuous.Weibull(shape, scale))

    /// Student's t distribution with `nu` degrees of freedom. Refused: not finite or not above zero.
    let studentT (nu: float) : Result<Continuous, ParameterError> = validate (Continuous.StudentT nu)

    /// The chi-square distribution with `k` degrees of freedom. Refused: not finite or not above zero.
    let chiSquare (k: float) : Result<Continuous, ParameterError> = validate (Continuous.ChiSquare k)

    /// Fisher's F distribution with `d1` and `d2` degrees of freedom. Refused: either not finite or not
    /// above zero.
    let fisherF (d1: float) (d2: float) : Result<Continuous, ParameterError> = validate (Continuous.FisherF(d1, d2))

    /// The uniform distribution on `[lower, upper]`. Refused: an end that is not finite, a lower end
    /// not below the upper one, a width beyond the largest double.
    let uniform (lower: float) (upper: float) : Result<Continuous, ParameterError> =
        validate (Continuous.Uniform(lower, upper))

    // ---- the log-densities --------------------------------------------------------------------------

    /// `c · l`, and zero at a coefficient of zero whatever `l` is: the logarithm of a zeroth power.
    let private times (c: float) (l: float) : float = if c = 0.0 then 0.0 else c * l

    /// The log-density at the lower end of a support that starts at zero, where the density is
    /// `x^(shape − 1)` times a factor that is `1 / scale` there: `+∞` below a shape of one, `−ln scale`
    /// at one and `−∞` above.
    let private atZero (shape: float) (scale: float) : float =
        if shape < 1.0 then inf
        elif shape = 1.0 then 0.0 - Elementary.ln scale
        else negInf

    let private normalLogPdf (mean: float) (sd: float) (x: float) : float =
        let z = (x - mean) / sd
        -0.5 * z * z - Elementary.ln sd - halfLn2Pi

    let private logNormalLogPdf (mu: float) (sigma: float) (x: float) : float =
        if not (x > 0.0) || x = inf then
            negInf
        else
            let l = Elementary.ln x
            let z = (l - mu) / sigma
            -0.5 * z * z - Elementary.ln sigma - l - halfLn2Pi

    /// `ln (u^(shape − 1) e^(−u) / (Γ(shape) scale))` at `u = x / scale`, read from the Poisson mass
    /// (`Kernel.poissonLog`, D629.1 item 5): from a shape of one, the mass at `shape − 1` with mean
    /// `u`, less `ln scale`; below, the mass at `shape` times `shape / x`.
    let private gammaLogPdf (shape: float) (scale: float) (x: float) : float =
        if x < 0.0 || x = inf then
            negInf
        else
            let u = x / scale

            if u = 0.0 then
                atZero shape scale
            elif u = inf then
                negInf
            elif shape < 1.0 then
                let r = shape / x

                poissonLog shape u
                + (if finite r then
                       Elementary.ln r
                   else
                       Elementary.ln shape - Elementary.ln x)
            else
                poissonLog (shape - 1.0) u - Elementary.ln scale

    /// `ln (x^(a − 1) (1 − x)^(b − 1) / B(a, b))`. With both parameters above two it is
    /// `ln (a + b − 1)` and the binomial mass at `a − 1` successes and `b − 1` failures
    /// (`Kernel.binomialLog`); else the three terms as written, the second logarithm by `ln1p`. At an
    /// end of the support the density is that of the one factor left: unbounded below a parameter of
    /// one, the other parameter at one, and zero above.
    let private betaLogPdf (a: float) (b: float) (x: float) : float =
        if x < 0.0 || x > 1.0 then
            negInf
        elif x = 0.0 then
            if a < 1.0 then inf
            elif a = 1.0 then Elementary.ln b
            else negInf
        elif x = 1.0 then
            if b < 1.0 then inf
            elif b = 1.0 then Elementary.ln a
            else negInf
        elif a <= 2.0 || b <= 2.0 then
            times (a - 1.0) (Elementary.ln x) + times (b - 1.0) (ln1p -x)
            - Special.betaLn a b
        else
            Elementary.ln (a + b - 1.0) + binomialLog (a - 1.0) (b - 1.0) x (1.0 - x)

    /// `ln shape − ln scale + (shape − 1) ln u − u^shape` at `u = x / scale`. At zero the factor beside
    /// `u^(shape − 1)` is `shape / scale`.
    let private weibullLogPdf (shape: float) (scale: float) (x: float) : float =
        if x < 0.0 || x = inf then
            negInf
        else
            let u = x / scale

            if u = 0.0 then
                atZero shape (scale / shape)
            elif u = inf then
                negInf
            else
                Elementary.ln shape - Elementary.ln scale
                + times (shape - 1.0) (Elementary.ln u)
                - Elementary.pow u shape

    /// `−½ ln ν − ln B(ν/2, ½) − ½ (ν + 1) ln (1 + x²/ν)`. The last logarithm is `ln1p (r²)` at
    /// `r = |x| / √ν`, and `2 ln r` from `r = 2⁵³`, where the one is below the last place and the
    /// square would overflow.
    let private studentLogPdf (nu: float) (x: float) : float =
        let r = magnitude x / sqrt nu

        let l = if r > twoTo53 then 2.0 * Elementary.ln r else ln1p (r * r)

        -0.5 * Elementary.ln nu - Special.betaLn (0.5 * nu) 0.5 - 0.5 * (nu + 1.0) * l

    /// The F log-density at `x > 0`. With `v = (d1 / d2) x`, `p = v / (1 + v)` and `q = 1 / (1 + v)`,
    /// it is the binomial mass (`Kernel.binomialLog`) at `d1/2 − 1` successes and `d2/2` failures
    /// with `ln (d1 q / 2)`, from a `d1` of two; below, the mass at `d1/2` successes with
    /// `ln (d1² q / (2 p (d1 + d2)))`. Where `v` is beyond `2⁵³` or below the normal doubles, the
    /// terms as written: `a ln r + (a − 1) ln x − (a + b) ln (1 + v) − ln B(a, b)` at `a = d1/2`,
    /// `b = d2/2` and `r = d1 / d2`, the last logarithm `ln r + ln x` beyond `2⁵³`.
    let private fisherLogPdf (d1: float) (d2: float) (x: float) : float =
        if x < 0.0 || x = inf then
            negInf
        else
            let a = 0.5 * d1
            let b = 0.5 * d2

            if x = 0.0 then
                atZero a 1.0
            else
                let r = d1 / d2
                let v = r * x

                if v > twoTo53 || v < minNormal then
                    let l =
                        if v > twoTo53 then
                            Elementary.ln r + Elementary.ln x
                        else
                            ln1p v

                    a * Elementary.ln r + times (a - 1.0) (Elementary.ln x)
                    - (a + b) * l
                    - Special.betaLn a b
                else
                    let q = 1.0 / (1.0 + v)
                    let p = v / (1.0 + v)

                    if d1 >= 2.0 then
                        Elementary.ln (0.5 * d1 * q) + binomialLog (a - 1.0) b p q
                    else
                        Elementary.ln (0.5 * d1 * q * (d1 / (d1 + d2)) / p) + binomialLog a b p q

    /// The logarithm of the density at `x`. `−∞` outside the support and where the density is zero,
    /// `+∞` where it is unbounded (the lower end of a gamma, Weibull, chi-square, F or beta
    /// distribution whose shape there is below one, and the beta's upper end likewise).
    let logPdf (d: Continuous) (x: float) : float =
        if Double.IsNaN x || Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal(mean, sd) -> normalLogPdf mean sd x
            | Continuous.LogNormal(mu, sigma) -> logNormalLogPdf mu sigma x
            | Continuous.Gamma(shape, scale) -> gammaLogPdf shape scale x
            | Continuous.Beta(a, b) -> betaLogPdf a b x
            | Continuous.Weibull(shape, scale) -> weibullLogPdf shape scale x
            | Continuous.StudentT nu -> studentLogPdf nu x
            | Continuous.ChiSquare k -> gammaLogPdf (0.5 * k) 2.0 x
            | Continuous.FisherF(d1, d2) -> fisherLogPdf d1 d2 x
            | Continuous.Uniform(lower, upper) ->
                if x < lower || x > upper then
                    negInf
                else
                    0.0 - Elementary.ln (upper - lower)

    /// The density at `x`: the pinned exponential of `logPdf`, taken once, so a tail's density does
    /// not underflow before it is formed.
    let pdf (d: Continuous) (x: float) : float = Elementary.exp (logPdf d x)

    // ---- the distribution function and its complement -----------------------------------------------

    /// `P(X ≤ x)`. The t, chi-square and F cases are `StudentT.cdf`, `ChiSquare.cdf` and `FisherF.cdf`
    /// bit for bit, and a normal case of mean zero and deviation one is `Normal.cdf`.
    ///
    /// NaN where the special function answers NaN: the gamma beyond a shape of about `8.12 × 10⁷`
    /// (the chi-square beyond `k` of about `1.624 × 10⁸`), at an `x / scale` just below the shape plus
    /// one, where the incomplete gamma function's series has not settled in 65536 terms. Measured, not
    /// proved: every point is answered up to a shape of `8.12 × 10⁷`, and some point answers NaN from
    /// about `8.1209 × 10⁷`, the stretch of such points widening as the shape grows.
    let cdf (d: Continuous) (x: float) : float =
        if Double.IsNaN x || Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal(mean, sd) -> Normal.cdf ((x - mean) / sd)
            | Continuous.LogNormal(mu, sigma) ->
                if not (x > 0.0) then
                    0.0
                else
                    Normal.cdf ((Elementary.ln x - mu) / sigma)
            | Continuous.Gamma(shape, scale) ->
                if not (x > 0.0) then
                    0.0
                else
                    Special.regularizedGammaP shape (x / scale)
            | Continuous.Beta(a, b) ->
                if x <= 0.0 then 0.0
                elif x >= 1.0 then 1.0
                else Special.regularizedBeta a b x
            | Continuous.Weibull(shape, scale) ->
                if not (x > 0.0) then
                    0.0
                else
                    -(expm1 (-(Elementary.pow (x / scale) shape)))
            | Continuous.StudentT nu -> StudentT.cdf nu x
            | Continuous.ChiSquare k -> ChiSquare.cdf k x
            | Continuous.FisherF(d1, d2) -> FisherF.cdf d1 d2 x
            | Continuous.Uniform(lower, upper) ->
                if x <= lower then 0.0
                elif x >= upper then 1.0
                else (x - lower) / (upper - lower)

    /// The F distribution's upper tail, `FisherF.cdf`'s two arms each read at its complement: where
    /// `d1 x ≤ d2` the complement of the function at `w = d1 x / (d1 x + d2)`, and beyond it the
    /// mirrored function at `z = d2 / (d1 x + d2)`, the small argument formed directly.
    let private fisherSf (d1: float) (d2: float) (x: float) : float =
        let a = 0.5 * d1
        let b = 0.5 * d2
        let n = d1 * x

        if n <= d2 then
            Special.regularizedBetaComplement a b (n / (n + d2))
        else
            Special.regularizedBeta b a (d2 / (n + d2))

    /// `P(X > x)`, the survival function, computed from the complementary kernel and never as one
    /// minus `cdf`, so an upper tail keeps its relative accuracy: the normal function at the reflected
    /// argument, `Special.regularizedGammaQ`, `Special.regularizedBetaComplement`, the exponential
    /// itself for the Weibull, and the t at the negated point. NaN where `cdf` is, the gamma beyond a
    /// shape of about `8.12 × 10⁷` and the chi-square beyond `k` of about `1.624 × 10⁸`.
    let sf (d: Continuous) (x: float) : float =
        if Double.IsNaN x || Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal(mean, sd) -> Normal.cdf ((mean - x) / sd)
            | Continuous.LogNormal(mu, sigma) ->
                if not (x > 0.0) then
                    1.0
                else
                    Normal.cdf ((mu - Elementary.ln x) / sigma)
            | Continuous.Gamma(shape, scale) ->
                if not (x > 0.0) then
                    1.0
                else
                    Special.regularizedGammaQ shape (x / scale)
            | Continuous.Beta(a, b) ->
                if x <= 0.0 then 1.0
                elif x >= 1.0 then 0.0
                else Special.regularizedBetaComplement a b x
            | Continuous.Weibull(shape, scale) ->
                if not (x > 0.0) then
                    1.0
                else
                    Elementary.exp (-(Elementary.pow (x / scale) shape))
            | Continuous.StudentT nu -> StudentT.cdf nu -x
            | Continuous.ChiSquare k ->
                if not (x > 0.0) then
                    1.0
                else
                    Special.regularizedGammaQ (0.5 * k) (0.5 * x)
            | Continuous.FisherF(d1, d2) -> if not (x > 0.0) then 1.0 else fisherSf d1 d2 x
            | Continuous.Uniform(lower, upper) ->
                if x <= lower then 1.0
                elif x >= upper then 0.0
                else (upper - x) / (upper - lower)

    // ---- the quantile -------------------------------------------------------------------------------

    /// The `x` with `P(X ≤ x) = p`. No iteration is written here:
    ///
    ///   - the normal and log-normal read the pinned normal quantile;
    ///   - the gamma is the chi-square quantile at twice the shape, scaled (`ChiSquare.quantile`, the
    ///     solvers' bracketed Newton), and the chi-square, t and F cases are their modules' quantiles
    ///     bit for bit;
    ///   - the beta reads `Special.inverseRegularizedBeta` up to one half and, above it, the
    ///     complement's inverse at `1 − p`, which is exact there;
    ///   - the Weibull and the uniform are closed forms, the Weibull's logarithm by `ln1p`.
    ///
    /// The lower end of the support at `p = 0` and the upper at `p = 1`. NaN for a `p` outside
    /// `[0, 1]`, and where the special function or the solver answers NaN. The solver refuses a
    /// distribution function that answers NaN at any point it reads, so a NaN is never passed over:
    /// the gamma's median answers NaN beyond a shape of about `8.12 × 10⁷` (the chi-square's beyond `k`
    /// of about `1.624 × 10⁸`; measured, answered at `8.12 × 10⁷` and NaN at `8.13 × 10⁷`), and a tail
    /// level further out.
    let quantile (d: Continuous) (p: float) : float =
        if notProbability p || Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal(mean, sd) -> mean + sd * Normal.quantile p
            | Continuous.LogNormal(mu, sigma) -> Elementary.exp (mu + sigma * Normal.quantile p)
            | Continuous.Gamma(shape, scale) -> scale * (0.5 * ChiSquare.quantile (2.0 * shape) p)
            | Continuous.Beta(a, b) ->
                if p <= 0.5 then
                    Special.inverseRegularizedBeta a b p
                else
                    Special.inverseRegularizedBetaComplement a b (1.0 - p)
            | Continuous.Weibull(shape, scale) ->
                if p = 1.0 then
                    inf
                else
                    scale * Elementary.pow (-(ln1p -p)) (1.0 / shape)
            | Continuous.StudentT nu -> StudentT.quantile nu p
            | Continuous.ChiSquare k -> ChiSquare.quantile k p
            | Continuous.FisherF(d1, d2) -> FisherF.quantile d1 d2 p
            | Continuous.Uniform(lower, upper) ->
                if p = 1.0 then
                    upper
                else
                    let x = lower + p * (upper - lower)
                    if x > upper then upper else x

    // ---- the moments --------------------------------------------------------------------------------

    /// `Γ(1 + j / shape)`, the `j`-th raw moment of a Weibull variable of scale one.
    let private weibullMoment (shape: float) (j: float) : float = Special.gamma (1.0 + j / shape)

    /// The mean. NaN for a t distribution with at most one degree of freedom, and `+∞` for an F
    /// distribution whose second is at most two.
    let mean (d: Continuous) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal(mean, _) -> mean
            | Continuous.LogNormal(mu, sigma) -> Elementary.exp (mu + 0.5 * sigma * sigma)
            | Continuous.Gamma(shape, scale) -> shape * scale
            | Continuous.Beta(a, b) -> a / (a + b)
            | Continuous.Weibull(shape, scale) -> scale * weibullMoment shape 1.0
            | Continuous.StudentT nu -> if nu > 1.0 then 0.0 else nan
            | Continuous.ChiSquare k -> k
            | Continuous.FisherF(_, d2) -> if d2 > 2.0 then d2 / (d2 - 2.0) else inf
            | Continuous.Uniform(lower, upper) -> 0.5 * lower + 0.5 * upper

    /// The variance. `+∞` for a t distribution with more than one and at most two degrees of freedom
    /// and for an F distribution whose second is above two and at most four; NaN below those.
    let variance (d: Continuous) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal(_, sd) -> sd * sd
            | Continuous.LogNormal(mu, sigma) ->
                let s2 = sigma * sigma
                expm1 s2 * Elementary.exp (2.0 * mu + s2)
            | Continuous.Gamma(shape, scale) -> shape * scale * scale
            | Continuous.Beta(a, b) ->
                let s = a + b
                a * b / (s * s * (s + 1.0))
            | Continuous.Weibull(shape, scale) ->
                let g1 = weibullMoment shape 1.0
                scale * scale * (weibullMoment shape 2.0 - g1 * g1)
            | Continuous.StudentT nu ->
                if nu > 2.0 then nu / (nu - 2.0)
                elif nu > 1.0 then inf
                else nan
            | Continuous.ChiSquare k -> 2.0 * k
            | Continuous.FisherF(d1, d2) ->
                if d2 > 4.0 then
                    2.0 * d2 * d2 * (d1 + d2 - 2.0) / (d1 * (d2 - 2.0) * (d2 - 2.0) * (d2 - 4.0))
                elif d2 > 2.0 then
                    inf
                else
                    nan
            | Continuous.Uniform(lower, upper) ->
                let w = upper - lower
                w * w / 12.0

    /// The skewness, the third central moment over the variance to the power three halves. NaN for a
    /// t distribution with at most three degrees of freedom; `+∞` for an F distribution whose second
    /// is above four and at most six, NaN below that.
    let skewness (d: Continuous) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal _ -> 0.0
            | Continuous.LogNormal(_, sigma) ->
                let s2 = sigma * sigma
                (Elementary.exp s2 + 2.0) * sqrt (expm1 s2)
            | Continuous.Gamma(shape, _) -> 2.0 / sqrt shape
            | Continuous.Beta(a, b) ->
                let s = a + b
                2.0 * (b - a) * sqrt (s + 1.0) / ((s + 2.0) * sqrt (a * b))
            | Continuous.Weibull(shape, _) ->
                let g1 = weibullMoment shape 1.0
                let g2 = weibullMoment shape 2.0
                let g3 = weibullMoment shape 3.0
                let v = g2 - g1 * g1
                (g3 - 3.0 * g1 * g2 + 2.0 * g1 * g1 * g1) / (v * sqrt v)
            | Continuous.StudentT nu -> if nu > 3.0 then 0.0 else nan
            | Continuous.ChiSquare k -> sqrt (8.0 / k)
            | Continuous.FisherF(d1, d2) ->
                if d2 > 6.0 then
                    (2.0 * d1 + d2 - 2.0) * sqrt (8.0 * (d2 - 4.0))
                    / ((d2 - 6.0) * sqrt (d1 * (d1 + d2 - 2.0)))
                elif d2 > 4.0 then
                    inf
                else
                    nan
            | Continuous.Uniform _ -> 0.0

    /// The excess kurtosis, the fourth central moment over the squared variance, less three. `+∞` for
    /// a t distribution with more than two and at most four degrees of freedom and for an F
    /// distribution whose second is above six and at most eight; NaN below those.
    let excessKurtosis (d: Continuous) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Continuous.Normal _ -> 0.0
            | Continuous.LogNormal(_, sigma) ->
                let s2 = sigma * sigma
                let w = Elementary.exp s2
                expm1 s2 * (((w + 3.0) * w + 6.0) * w + 6.0)
            | Continuous.Gamma(shape, _) -> 6.0 / shape
            | Continuous.Beta(a, b) ->
                let s = a + b

                6.0 * ((a - b) * (a - b) * (s + 1.0) - a * b * (s + 2.0))
                / (a * b * (s + 2.0) * (s + 3.0))
            | Continuous.Weibull(shape, _) ->
                let g1 = weibullMoment shape 1.0
                let g2 = weibullMoment shape 2.0
                let g3 = weibullMoment shape 3.0
                let g4 = weibullMoment shape 4.0
                let v = g2 - g1 * g1

                (g4 - 4.0 * g1 * g3 + 6.0 * g1 * g1 * g2 - 3.0 * g1 * g1 * g1 * g1) / (v * v)
                - 3.0
            | Continuous.StudentT nu ->
                if nu > 4.0 then 6.0 / (nu - 4.0)
                elif nu > 2.0 then inf
                else nan
            | Continuous.ChiSquare k -> 12.0 / k
            | Continuous.FisherF(d1, d2) ->
                if d2 > 8.0 then
                    12.0
                    * (d1 * (5.0 * d2 - 22.0) * (d1 + d2 - 2.0) + (d2 - 4.0) * (d2 - 2.0) * (d2 - 2.0))
                    / (d1 * (d2 - 6.0) * (d2 - 8.0) * (d1 + d2 - 2.0))
                elif d2 > 6.0 then
                    inf
                else
                    nan
            | Continuous.Uniform _ -> -1.2

    // ---- seeded draws -------------------------------------------------------------------------------

    /// One draw: the quantile at the next uniform of `stream`, one uniform a draw, a draw of zero read
    /// as `2⁻⁵⁴` (D629.1 item 8). The stream is advanced by one step. So a draw is a function of the
    /// seed and the pinned quantile alone, and replays bit for bit on every host.
    let sample (d: Continuous) (stream: Rng.Stream) : float = quantile d (openUniform stream)

    /// `n` draws, in order, each as `sample`. A negative `n` is refused.
    let sampleN (d: Continuous) (stream: Rng.Stream) (n: int) : float[] =
        if n < 0 then
            invalidArg "n" "Continuous.sampleN: n is not negative"

        Array.init n (fun _ -> sample d stream)
