namespace Fuaran.Compute.Regression

open Fuaran.Core
open Fuaran.Compute.Elementary
open Fuaran.Compute.LinearAlgebra
open Fuaran.Compute.Solvers

/// The error distribution a generalised linear model assumes (Phase 595, DECISIONS.md D49 items 14 to
/// 19 and D55; Phase 598, D57; Phase 600, D58). Which links each family is fitted under is
/// `Glm.admitted`'s table.
[<RequireQualifiedAccess>]
type GlmFamily =
    /// Variance `V(μ) = 1`.
    | Gaussian
    /// Variance `V(μ) = μ`, dispersion fixed at one.
    | Poisson
    /// Variance `V(μ) = μ²`, dispersion estimated by Pearson's statistic.
    | Gamma
    /// Variance `V(μ) = μ^power` (Phase 598), dispersion estimated by Pearson's statistic. A power
    /// strictly between zero and one, or not finite, is refused (`LinAlgError.InvalidPower`).
    | Tweedie of power: float
    /// Poisson's mean model and iterations (`V(μ) = μ`), the dispersion estimated by Pearson's statistic
    /// rather than fixed at one (Phase 598).
    | QuasiPoisson
    /// Variance `V(μ) = μ(1 − μ)`, dispersion fixed at one (Phase 600). The response is a proportion in
    /// `[0, 1]` — a 0/1 outcome, or successes over trials with the trials carried as prior weights.
    | Binomial
    /// The binomial mean model and iterations, the dispersion estimated by Pearson's statistic (Phase 600).
    | QuasiBinomial
    /// Variance `V(μ) = μ³`, dispersion estimated by Pearson's statistic (Phase 600).
    | InverseGaussian
    /// Variance `V(μ) = μ + μ²/θ`, dispersion fixed at one (Phase 600): `Some θ` fits at that θ, which
    /// must be finite and positive (`LinAlgError.InvalidTheta`); `None` estimates θ by maximum likelihood,
    /// alternating with the coefficients (DECISIONS.md D58).
    | NegativeBinomial of theta: float option

/// The link a generalised linear model relates the linear predictor `η` to the mean through. Every
/// `g`, `g⁻¹` and `dμ/dη` is built from pinned operations (`Glm.linkFunction`, `Glm.inverseLink`,
/// `Glm.meanDerivative`).
[<RequireQualifiedAccess>]
type GlmLink =
    /// `μ = η`.
    | Identity
    /// `μ = exp η`, through the pinned `Elementary.exp`.
    | Log
    /// `μ = 1 / (1 + exp(−η))` (Phase 600).
    | Logit
    /// `μ = Φ(η)`, through the pinned `Elementary.normalCdf` (Phase 600).
    | Probit
    /// `μ = 1 − exp(−exp η)`, the complementary log-log (Phase 600).
    | Cloglog
    /// `μ = 1/η` (Phase 600).
    | Inverse
    /// `μ = 1/√η` (Phase 600).
    | InverseSquare
    /// `μ = η²` (Phase 600).
    | Sqrt

/// The iteration control of an IRLS fit: the most iterations and the convergence tolerance, checked
/// when it is made (`GlmControl.create`), so a fit never meets an out-of-range control.
[<Sealed>]
type GlmControl internal (maxIter: int, tol: float) =

    /// The most iterations, at least one.
    member _.MaxIter: int = maxIter

    /// The convergence tolerance, finite and positive: the relative change of deviance below which an
    /// iteration may stop. It stops there only if it is also within a fifth of a standard error of the
    /// estimate, as `Glm.fit` states; the tolerance alone says nothing about that.
    member _.Tol: float = tol

/// Construction of a `GlmControl`.
[<RequireQualifiedAccess>]
module GlmControl =

    /// R's `glm.control`: at most 25 iterations, tolerance `1e-8` (D49 item 17).
    let defaults: GlmControl = GlmControl(25, 1e-8)

    /// A control of at most `maxIter` iterations under tolerance `tol`; `None` unless `maxIter ≥ 1`
    /// and `tol` is finite and positive.
    let create (maxIter: int) (tol: float) : GlmControl option =
        if
            maxIter >= 1
            && not (System.Double.IsNaN tol || System.Double.IsInfinity tol)
            && tol > 0.0
        then
            Some(GlmControl(maxIter, tol))
        else
            None

/// A generalised linear model fitted by IRLS (Phase 595): the coefficients and their standard errors,
/// the mean and linear predictor at every row, the deviance, the dispersion, and the final iteration's
/// weighted least-squares fit, whose `R` the standard errors are read from.
[<Sealed>]
type GlmFit
    internal
    (
        coefficients: float option list,
        stdErrors: float option list,
        fitted: Vector<float>,
        linearPredictor: Vector<float>,
        deviance: float,
        dispersion: float option,
        iterations: int,
        last: LeastSquaresFit,
        workingWeights: Vector<float>,
        workingResiduals: Vector<float>,
        theta: float option,
        thetaStdError: float option,
        alternations: int,
        scaled: (GlmFit * int) option
    ) =

    /// One coefficient per design column, in column order; `None` at a column the final iteration's
    /// solve aliased.
    member _.Coefficients: float option list = coefficients

    /// One standard error per design column, `√(φ · diag((RᵀR)⁻¹))` over the final iteration's `R`;
    /// `None` at an aliased column, everywhere when the dispersion is unknown, and where the error is past the
    /// largest float. One below the least float is zero.
    member _.StdErrors: float option list = stdErrors

    /// The mean `μ` at every row, zero-weight rows included.
    member _.Fitted: Vector<float> = fitted

    /// The linear predictor `η = Xβ + offset` at every row.
    member _.LinearPredictor: Vector<float> = linearPredictor

    /// `Σ w · unit deviance` over the rows of positive weight, in row order. Like `Dispersion`, `WorkingWeights`,
    /// `WorkingResiduals` and `LeastSquares`, it is the float nearest its value: an infinity where that is past the
    /// largest float and a zero where it is below the least, at responses whose mean and coefficients are neither.
    member _.Deviance: float = deviance

    /// The dispersion `φ`: one for Poisson, binomial and negative binomial; Pearson's statistic over
    /// the residual degrees of freedom (`Σ w·(y − μ)²/V(μ)`) for Gamma, inverse Gaussian, the quasi
    /// families and Tweedie, and the deviance over them for Gaussian; `None` where those are zero.
    member _.Dispersion: float option = dispersion

    /// The iterations run by the final IRLS; one for Gaussian under Identity.
    member _.Iterations: int = iterations

    /// The rows of positive weight, `n`.
    member _.Count: int = last.Count

    /// The columns kept by the final iteration's solve.
    member _.Rank: int = last.Rank

    /// `n − rank`, never below zero.
    member _.ResidualDf: int = max 0 (last.Count - last.Rank)

    /// The final iteration's weighted least-squares fit: its `R`, `R⁻¹` and aliased columns.
    member _.LeastSquares: LeastSquaresFit = last

    /// The working weights the final iteration's solve was folded under (Phase 598): the prior weights
    /// under Gaussian and Identity, otherwise `w · (dμ/dη)² / V(μ)` at the point the final iteration
    /// started from — R's `weights(fit, "working")`.
    member _.WorkingWeights: Vector<float> = workingWeights

    /// The working residuals at the final mean (Phase 598): `(y − μ) / (dμ/dη)` — `y − μ` under the
    /// identity link, `(y − μ)/μ` under the log link — R's `residuals(fit, "working")`.
    member _.WorkingResiduals: Vector<float> = workingResiduals

    /// The negative binomial's θ (Phase 600): the caller's under `NegativeBinomial (Some θ)`; the
    /// maximum-likelihood estimate under `NegativeBinomial None`; `None` for every other family.
    member _.Theta: float option = theta

    /// The standard error of an estimated θ, `1/√I(θ)` with `I` the observed information at the final
    /// mean (MASS's `theta.ml`); `None` unless θ was estimated.
    member _.ThetaStdError: float option = thetaStdError

    /// The alternations between the coefficients and θ an estimated θ took; zero otherwise.
    member _.Alternations: int = alternations

    /// The fit at the scale it was run at, and the exponent `e` with which its coefficients are this one's over `2ᵉ`,
    /// where the response was scaled (D1000026.1).
    member internal _.Scaled: (GlmFit * int) option = scaled

/// Generalised linear models by iteratively reweighted least squares over the streaming Givens QR
/// (Phase 595, DECISIONS.md D49 items 14 to 19; Phase 600, D58). Every step is a pinned operation —
/// `+ − × ÷ √` and the `Elementary` functions — in one stated order, so the coefficients, the
/// iteration count and the convergence decision are the same bits on every host.
[<RequireQualifiedAccess>]
module Glm =

    let private familyText (f: GlmFamily) : string =
        match f with
        | GlmFamily.Gaussian -> "gaussian"
        | GlmFamily.Poisson -> "poisson"
        | GlmFamily.Gamma -> "gamma"
        | GlmFamily.Tweedie _ -> "tweedie"
        | GlmFamily.QuasiPoisson -> "quasiPoisson"
        | GlmFamily.Binomial -> "binomial"
        | GlmFamily.QuasiBinomial -> "quasiBinomial"
        | GlmFamily.InverseGaussian -> "inverseGaussian"
        | GlmFamily.NegativeBinomial _ -> "negativeBinomial"

    let private linkText (l: GlmLink) : string =
        match l with
        | GlmLink.Identity -> "identity"
        | GlmLink.Log -> "log"
        | GlmLink.Logit -> "logit"
        | GlmLink.Probit -> "probit"
        | GlmLink.Cloglog -> "cloglog"
        | GlmLink.Inverse -> "inverse"
        | GlmLink.InverseSquare -> "inverseSquare"
        | GlmLink.Sqrt -> "sqrt"

    let private finite (v: float) : bool =
        not (System.Double.IsNaN v || System.Double.IsInfinity v)

    /// The pairs this package fits (D58 item 1): R's `family` table restricted to this link set.
    /// Gaussian under Identity, Log and Inverse; binomial and quasi-binomial under Logit, Probit and
    /// Cloglog; Poisson and quasi-Poisson under Log, Identity and Sqrt; Gamma under Inverse, Identity
    /// and Log; inverse Gaussian under InverseSquare, Inverse, Identity and Log; negative binomial under
    /// Log, Sqrt and Identity; Tweedie under Log.
    let admitted (family: GlmFamily) (link: GlmLink) : bool =
        match family, link with
        | GlmFamily.Gaussian, (GlmLink.Identity | GlmLink.Log | GlmLink.Inverse)
        | (GlmFamily.Binomial | GlmFamily.QuasiBinomial), (GlmLink.Logit | GlmLink.Probit | GlmLink.Cloglog)
        | (GlmFamily.Poisson | GlmFamily.QuasiPoisson), (GlmLink.Log | GlmLink.Identity | GlmLink.Sqrt)
        | GlmFamily.Gamma, (GlmLink.Inverse | GlmLink.Identity | GlmLink.Log)
        | GlmFamily.InverseGaussian, (GlmLink.InverseSquare | GlmLink.Inverse | GlmLink.Identity | GlmLink.Log)
        | GlmFamily.NegativeBinomial _, (GlmLink.Log | GlmLink.Sqrt | GlmLink.Identity)
        | GlmFamily.Tweedie _, GlmLink.Log -> true
        | _ -> false

    /// The family's default link: its canonical link where the set has it (Gaussian Identity, binomial
    /// Logit, Poisson Log, Gamma Inverse, inverse Gaussian InverseSquare), and Log for the negative
    /// binomial and Tweedie families, whose canonical links are not in the set.
    let defaultLink (family: GlmFamily) : GlmLink =
        match family with
        | GlmFamily.Gaussian -> GlmLink.Identity
        | GlmFamily.Binomial
        | GlmFamily.QuasiBinomial -> GlmLink.Logit
        | GlmFamily.Gamma -> GlmLink.Inverse
        | GlmFamily.InverseGaussian -> GlmLink.InverseSquare
        | GlmFamily.Poisson
        | GlmFamily.QuasiPoisson
        | GlmFamily.NegativeBinomial _
        | GlmFamily.Tweedie _ -> GlmLink.Log

    /// `ε = 2⁻⁵²`, the clamp of the binomial links' means and derivatives (D58 item 2).
    let private eps = 2.220446049250313e-16

    /// `μ` held to `[ε, 1 − ε]`; a NaN passes through.
    let private clampUnit (m: float) : float =
        if m < eps then eps
        elif m > 1.0 - eps then 1.0 - eps
        else m

    /// `1 − exp(−t)` for `t ≥ 0`: below one half the alternating series `t(1 − t/2(1 − t/3(…)))` to its
    /// eighteenth term, Horner from the highest, so a small `t` keeps its relative precision; otherwise
    /// `1 − exp(−t)`.
    let private oneMinusExpNeg (t: float) : float =
        if t < 0.5 then
            let mutable a = 0.0

            for k in 18..-1..2 do
                a <- (t / float k) * (1.0 - a)

            t * (1.0 - a)
        else
            1.0 - Elementary.exp (-t)

    /// `η` held at or below `700`, the cloglog link's guard against `exp η` overflowing; a NaN passes.
    let private capEta (eta: float) : float = if eta > 700.0 then 700.0 else eta

    /// The link `η = g(μ)`: Identity `μ`; Log `ln μ`; Logit `ln(μ / (1 − μ))`; Probit `Φ⁻¹(μ)`; Cloglog
    /// `ln(−ln(1 − μ))`; Inverse `1/μ`; InverseSquare `1/(μ·μ)`; Sqrt `√μ` — each through the pinned
    /// `Elementary` functions.
    let linkFunction (link: GlmLink) (mu: float) : float =
        match link with
        | GlmLink.Identity -> mu
        | GlmLink.Log -> Elementary.ln mu
        | GlmLink.Logit -> Elementary.ln (mu / (1.0 - mu))
        | GlmLink.Probit -> Elementary.normalQuantile mu
        | GlmLink.Cloglog -> Elementary.ln (-(Elementary.ln (1.0 - mu)))
        | GlmLink.Inverse -> 1.0 / mu
        | GlmLink.InverseSquare -> 1.0 / (mu * mu)
        | GlmLink.Sqrt -> sqrt mu

    /// The mean `μ = g⁻¹(η)`: Identity `η`; Log `exp η`; Logit `1 / (1 + exp(−η))`; Probit `Φ(η)`;
    /// Cloglog `1 − exp(−exp η)` with `η` capped at `700`; Inverse `1/η`; InverseSquare `1/√η`; Sqrt
    /// `η·η`. The three binomial links' means are held to `[ε, 1 − ε]`, `ε = 2⁻⁵²` (D58 item 2).
    let inverseLink (link: GlmLink) (eta: float) : float =
        match link with
        | GlmLink.Identity -> eta
        | GlmLink.Log -> Elementary.exp eta
        | GlmLink.Logit -> clampUnit (1.0 / (1.0 + Elementary.exp (-eta)))
        | GlmLink.Probit -> clampUnit (Elementary.normalCdf eta)
        | GlmLink.Cloglog -> clampUnit (oneMinusExpNeg (Elementary.exp (capEta eta)))
        | GlmLink.Inverse -> 1.0 / eta
        | GlmLink.InverseSquare -> 1.0 / sqrt eta
        | GlmLink.Sqrt -> eta * eta

    /// `dμ/dη` at `η`: Identity `1`; Log `exp η`; Logit `μ(1 − μ)` at the held mean; Probit `φ(η)`;
    /// Cloglog `t · exp(−t)` with `t = exp η`, `η` capped at `700`; Inverse `−1/(η·η)`; InverseSquare
    /// `−1/(2·η·√η)`; Sqrt `2η`. The three binomial links' derivatives are held at or above `ε`.
    let meanDerivative (link: GlmLink) (eta: float) : float =
        let floor (d: float) = if d < eps then eps else d

        match link with
        | GlmLink.Identity -> 1.0
        | GlmLink.Log -> Elementary.exp eta
        | GlmLink.Logit ->
            let m = inverseLink GlmLink.Logit eta
            floor (m * (1.0 - m))
        | GlmLink.Probit -> floor (Elementary.normalDensity eta)
        | GlmLink.Cloglog ->
            let t = Elementary.exp (capEta eta)
            floor (t * Elementary.exp (-t))
        | GlmLink.Inverse -> -1.0 / (eta * eta)
        | GlmLink.InverseSquare -> -1.0 / (2.0 * eta * sqrt eta)
        | GlmLink.Sqrt -> 2.0 * eta

    /// The variance function `V(μ)`.
    let internal variance (family: GlmFamily) (mu: float) : float =
        match family with
        | GlmFamily.Gaussian -> 1.0
        | GlmFamily.Poisson
        | GlmFamily.QuasiPoisson -> mu
        | GlmFamily.Gamma -> mu * mu
        | GlmFamily.Tweedie p -> Elementary.pow mu p
        | GlmFamily.Binomial
        | GlmFamily.QuasiBinomial -> mu * (1.0 - mu)
        | GlmFamily.InverseGaussian -> mu * mu * mu
        | GlmFamily.NegativeBinomial(Some theta) -> mu + mu * mu / theta
        | GlmFamily.NegativeBinomial None -> nan

    /// `ab/(a + b)` for `a` and `b` not negative and not both zero, formed from the smaller, so neither the
    /// product nor the sum can overflow.
    let private reducedSum (a: float) (b: float) : float =
        let lo, hi = if a < b then a, b else b, a
        lo / (1.0 + lo / hi)

    /// The negative binomial's `(dμ/dη)²/V(μ)`. Where a square passes the float range (a mean near
    /// `1.3·10¹⁵⁴`) it is `((dμ/dη)/μ)²·(μθ/(μ + θ))`, which does not; below that the spelling, and so the
    /// bits, are every other family's.
    let private negativeBinomialWeight (theta: float) (dmu: float) (mu: float) : float =
        let v = variance (GlmFamily.NegativeBinomial(Some theta)) mu
        let d2 = dmu * dmu

        if finite v && finite d2 then
            d2 / v
        else
            let r = dmu / mu
            r * r * reducedSum mu theta

    /// `(dμ/dη)²/V(μ)` for every other family. Where the square passes the float range and the ratio need not
    /// (Poisson under the square root link, `4` at every mean) it is formed from `(dμ/dη)/V(μ)`.
    let private workingWeight (family: GlmFamily) (dmu: float) (mu: float) : float =
        let d2 = dmu * dmu
        let v = variance family mu
        if finite d2 then d2 / v else dmu / v * dmu

    /// The smallest float of full precision, `2⁻¹⁰²²`.
    let private minNormal = 2.2250738585072014e-308

    /// Whether `v` is a float of full precision, neither past the largest nor below `minNormal`.
    let private full (v: float) : bool = finite v && abs v >= minNormal

    /// `d/√V(μ)`. The root is not taken of `V(μ)` but divided by in parts that all shrink `d` or all grow it, so
    /// every quotient on the way is in the range where the answer is.
    let private overRootVariance (family: GlmFamily) (d: float) (mu: float) : float =
        match family with
        | GlmFamily.Gamma -> d / mu
        | GlmFamily.QuasiPoisson -> d / sqrt mu
        | GlmFamily.Tweedie p ->
            let fourth = Elementary.pow mu (0.25 * p)
            d / fourth / fourth
        | GlmFamily.QuasiBinomial -> d / sqrt mu / sqrt (1.0 - mu)
        | GlmFamily.InverseGaussian -> d / mu / sqrt mu
        | _ -> d / sqrt (variance family mu)

    /// `(dμ/dη)·η/μ` for the links that are powers of the mean, where it is a constant.
    let private linkPower (link: GlmLink) : float =
        match link with
        | GlmLink.Inverse -> -1.0
        | GlmLink.InverseSquare -> -0.5
        | GlmLink.Sqrt -> 2.0
        | _ -> 1.0

    /// The square root of a row's working weight `ww = w·(dμ/dη)²/V(μ)`: its own root where it is a full float, and
    /// otherwise, for the families a response can take out of range, formed in parts, whose range is twice as wide.
    let private rootWeight (family: GlmFamily) (link: GlmLink) (w: float) (eta: float) (mu: float) (ww: float) =
        match family with
        | _ when full ww || w = 0.0 -> sqrt ww
        | GlmFamily.Gaussian
        | GlmFamily.Gamma
        | GlmFamily.QuasiPoisson
        | GlmFamily.InverseGaussian
        | GlmFamily.Tweedie _ ->
            let r = overRootVariance family mu mu

            sqrt w
            * (match link with
               | GlmLink.Log -> r
               | GlmLink.Identity -> r / mu
               | _ -> abs (linkPower link) * (r / abs eta))
        | _ -> sqrt ww

    /// The working residual `(y − μ)/(dμ/dη)`, formed from `y/μ − 1` where `dmu` is not a full float.
    let private workingResidual (link: GlmLink) (y: float) (eta: float) (mu: float) (dmu: float) : float =
        if full dmu then
            (y - mu) / dmu
        else
            (y / mu - 1.0) * eta / linkPower link

    /// A row's term of Pearson's statistic, `w·(y − μ)²/V(μ)`; under Gamma with the log link the square is that of
    /// the working residual `(y − μ)/μ`. Where the square, the variance or their quotient passes the largest float,
    /// or loses digits below `minNormal`, the term need not, and is formed as `(√w·r)²`, `r = (y − μ)/√V(μ)` by
    /// `overRootVariance`. Elsewhere the spelling, and so the bits, are the plain ones.
    let internal pearsonTerm (family: GlmFamily) (link: GlmLink) (w: float) (y: float) (mu: float) : float =
        let d = y - mu

        let square, v =
            match family, link with
            | GlmFamily.Gamma, GlmLink.Log -> d / mu * (d / mu), 1.0
            | _ -> d * d, variance family mu

        let q = square / v

        if full square && full v && full q then
            w * q
        else
            let root = sqrt w * overRootVariance family d mu
            root * root

    /// Whether the family's mean must be positive.
    let private positiveMean (family: GlmFamily) : bool =
        match family with
        | GlmFamily.Gaussian
        | GlmFamily.Binomial
        | GlmFamily.QuasiBinomial -> false
        | _ -> true

    /// Whether `η` is a linear predictor the pair has a mean for (D58 item 3): `μ = g⁻¹(η)` finite and
    /// inside the family's range — positive for every family but Gaussian and the binomials, inside
    /// `(0, 1)` for the binomials — and `η` positive under InverseSquare and Sqrt, where the link's
    /// inverse is defined on the positive half-line only.
    let validPredictor (family: GlmFamily) (link: GlmLink) (eta: float) : bool =
        let m = inverseLink link eta

        finite eta
        && finite m
        && (match link with
            | GlmLink.InverseSquare
            | GlmLink.Sqrt -> eta > 0.0
            | _ -> true)
        && (match family with
            | GlmFamily.Binomial
            | GlmFamily.QuasiBinomial -> m > 0.0 && m < 1.0
            | GlmFamily.Gaussian -> link <> GlmLink.Log || m > 0.0
            | _ -> m > 0.0)

    /// An interval `[lo, hi]` on the linear predictor's scale carried to the mean's (D58 item 7): each
    /// end mapped through `g⁻¹`, not a symmetric interval about the mean. Where the link meets the
    /// boundary of the mean's range at `η = 0` — Identity under a family with a positive mean, Sqrt,
    /// InverseSquare, and Inverse, on the side of zero `centre` lies — an end beyond zero is first held
    /// at zero. The ends are ordered (Inverse and InverseSquare decrease), and an end the link maps to no
    /// finite mean is `None`: unbounded on that side.
    let responseInterval
        (family: GlmFamily)
        (link: GlmLink)
        (centre: float)
        (lo: float)
        (hi: float)
        : float option * float option =
        let positiveSide =
            match link with
            | GlmLink.Identity -> if positiveMean family then Some true else None
            | GlmLink.Sqrt
            | GlmLink.InverseSquare -> Some true
            | GlmLink.Inverse -> Some(centre > 0.0)
            | _ -> None

        let hold (v: float) =
            match positiveSide with
            | Some true when v < 0.0 -> 0.0
            | Some false when v > 0.0 -> -0.0
            | _ -> v

        let decreasing =
            match link with
            | GlmLink.Inverse
            | GlmLink.InverseSquare -> true
            | _ -> false

        let map (v: float) =
            let m = inverseLink link (hold v)
            if finite m then Some m else None

        if decreasing then map hi, map lo else map lo, map hi

    /// A Tweedie power some Tweedie distribution has: finite, and not strictly between zero and one
    /// (Phase 598).
    let private invalidPower (family: GlmFamily) : float option =
        match family with
        | GlmFamily.Tweedie p when not (finite p) || (p > 0.0 && p < 1.0) -> Some p
        | _ -> None

    /// A caller's θ the negative binomial has: finite and positive (Phase 600).
    let private invalidTheta (family: GlmFamily) : float option =
        match family with
        | GlmFamily.NegativeBinomial(Some t) when not (finite t && t > 0.0) -> Some t
        | _ -> None

    /// Whether a finite `v` is a whole number.
    let private whole (v: float) : bool = v % 1.0 = 0.0

    /// A response the pair admits (D49 item 15; Phase 598; Phase 600, D58 item 4): finite; not
    /// negative under Poisson, quasi-Poisson and the negative binomial, and a whole count where θ is
    /// estimated (its likelihood is the count's); positive under Gamma and inverse Gaussian; in `[0, 1]`
    /// under the binomials; under Tweedie, positive at a power of two or more and not negative below
    /// it; under Gaussian, positive under the log link and not zero under the inverse link, so the start
    /// `g(y)` exists.
    let private admits (family: GlmFamily) (link: GlmLink) (y: float) : bool =
        finite y
        && (match family with
            | GlmFamily.Gaussian ->
                match link with
                | GlmLink.Log -> y > 0.0
                | GlmLink.Inverse -> y <> 0.0
                | _ -> true
            | GlmFamily.Poisson
            | GlmFamily.QuasiPoisson
            | GlmFamily.NegativeBinomial(Some _) -> y >= 0.0
            | GlmFamily.NegativeBinomial None -> y >= 0.0 && whole y
            | GlmFamily.Gamma
            | GlmFamily.InverseGaussian -> y > 0.0
            | GlmFamily.Binomial
            | GlmFamily.QuasiBinomial -> y >= 0.0 && y <= 1.0
            | GlmFamily.Tweedie p -> if p >= 2.0 then y > 0.0 else y >= 0.0)

    /// `ln(1 + u)` for `u > −1` by Goldberg's correction (What Every Computer Scientist Should Know About
    /// Floating-Point Arithmetic, 1991, theorem 4): `ln w · u / (w − 1)` with `w = 1 + u`, and `u` itself
    /// where `w` rounds to one, so a `u` far below one keeps its relative precision.
    let private ln1p (u: float) : float =
        let w = 1.0 + u
        if w = 1.0 then u else Elementary.ln w * u / (w - 1.0)

    /// `ln(1 + u)/u` by the same correction, `1` where `w` rounds to one: a factor for a `u` that may itself
    /// have underflowed.
    let private ln1pOver (u: float) : float =
        let w = 1.0 + u
        if w = 1.0 then 1.0 else Elementary.ln w / (w - 1.0)

    /// `Σ_{k≥1} t^k/(2k + 1)`, eleven terms by Horner from the highest: `(atanh v − v)/v` at `t = v²`. At
    /// `t ≤ 0.01` the first term left out is below `10⁻²⁵`.
    let private atanhTail (t: float) : float =
        let mutable a = 0.0

        for k in 11..-1..1 do
            a <- t * (1.0 / float (2 * k + 1) + a)

        a

    /// Whether `a` and `b`, `d = a − b`, are near enough that `a·ln(a/b) − d` is left with few of its digits.
    let private close (a: float) (b: float) (d: float) : bool = abs d < 0.2 * (0.5 * a + 0.5 * b)

    /// `a·ln(a/b) − d` for `a ≥ 0`, `b > 0` and `d = a − b`, the caller's own difference (D1000022.1): `b` at
    /// `a = 0`. Near `a = b` the two terms are of the size of `d` and what they leave is `d²/2b`, so there it
    /// is `v·(d + 2a·Σ v²ᵏ/(2k + 1))`, `v = d/(a + b)`, from `ln(a/b) = 2·atanh v`. The second term is at most a
    /// thirtieth of the first, so nothing cancels.
    /// The sum is halved, and `a` doubled last, so that neither passes the float range.
    let private logDivergence (a: float) (b: float) (d: float) : float =
        if a = 0.0 then
            b
        elif close a b d then
            let v = 0.5 * d / (0.5 * a + 0.5 * b)
            v * (d + 2.0 * (a * atanhTail (v * v)))
        else
            a * Elementary.ln (a / b) - d

    /// Half the unit deviance at the Tweedie power `p` near the mean (D1000022.1): with `u = (y − μ)/μ` it is
    /// `μ^(2−p)·u²·Σ_j C(−p, j)·u^j/((j + 1)(j + 2))`, the binomial series of `(1 + u)^(−p)` integrated twice,
    /// where the textbook form subtracts two terms of the size of `u` to leave one of the size of `u²`. Read
    /// at `|u|·max(1, |p|) < 0.1`, where the first of the terms left out is below `10⁻²⁰` of the sum.
    let private tweedieHalfDevianceNear (p: float) (u: float) (mu: float) : float =
        let mutable a = 0.0

        for j in 18..-1..0 do
            let next = -(p + float j) / float (j + 1) * u
            a <- 1.0 / float ((j + 1) * (j + 2)) + next * a

        Elementary.pow mu (2.0 - p) * (u * u * a)

    /// `y·ln(y/μ)`, pinned to zero at `y = 0`.
    let private yLogY (y: float) (mu: float) : float =
        if y = 0.0 then 0.0 else y * Elementary.ln (y / mu)

    /// Half the negative binomial's unit deviance at a finite positive `θ` and `μ` (D1000018.1):
    /// `y·ln q − θ·ln r`, `q = 1 + a` and `r = 1 + b` with `a = θ(y − μ)/(μ(y + θ))` and
    /// `b = (y − μ)/(μ + θ)`. The textbook form `y·ln(y/μ) − (y + θ)·ln r` subtracts two terms of the size of
    /// `y − μ` to leave one no larger than about `θ`, and at large counts nothing is left but their
    /// rounding. Here, near the mean, each term is `(y − μ)/μ` times a number below `θ`: `y·a` is
    /// `(y − μ)/μ · yθ/(y + θ)` and `θ·b` is `(y − μ)/μ · μθ/(μ + θ)`. A logarithm of a ratio further than one
    /// half from one is read from the ratio itself, where `1 + t` would lose a ratio near zero (a zero count at
    /// a large mean). The sums are halved so that neither passes the float range.
    let private negativeBinomialHalfDeviance (theta: float) (y: float) (mu: float) : float =
        let d = y - mu
        let relative = d / mu
        let yt = 0.5 * y + 0.5 * theta
        let mt = 0.5 * mu + 0.5 * theta
        let a = relative * (0.5 * theta / yt)
        let b = 0.5 * d / mt

        let count =
            if y = 0.0 then
                0.0
            elif abs a < 0.5 then
                ln1pOver a * (relative * reducedSum y theta)
            else
                y * Elementary.ln (y / yt / (mu / mt))

        let shape =
            if abs b < 0.5 then
                ln1pOver b * (relative * reducedSum mu theta)
            else
                theta * Elementary.ln (yt / mt)

        count - shape

    /// One row's unit deviance (D49 item 18; Phase 598, D57; Phase 600, D58): Gaussian `(y − μ)²`;
    /// Poisson and quasi-Poisson `2 (y·ln(y/μ) − (y − μ))`; Gamma `2 (−ln(y/μ) + (y − μ)/μ)`; Tweedie at
    /// `p = 1` Poisson's and at `p = 2` Gamma's, and otherwise `2 (y·(y₁^(1−p) − μ^(1−p))/(1 − p) −
    /// (y^(2−p) − μ^(2−p))/(2 − p))` with `y₁ = y`, or `1` at `y = 0` (R's `statmod::tweedie`); the
    /// binomials `2 (y·ln(y/μ) + (1 − y)·ln((1 − y)/(1 − μ)))`; inverse Gaussian `(y − μ)²/(y·μ²)`; the
    /// negative binomial `2 (y·ln(y/μ) − (y + θ)·ln((y + θ)/(μ + θ)))`, evaluated as
    /// `negativeBinomialHalfDeviance` states. Each `y·ln(y/μ)` is pinned to zero at `y = 0`, and the
    /// binomial's second term to zero at `y = 1`. Near `y = μ` the terms of Poisson, Gamma, Tweedie and the
    /// binomials are of the size of `y − μ` and what they leave is of the size of its square: there each is
    /// evaluated in a form that keeps the difference (`logDivergence`, `tweedieHalfDevianceNear`; D1000022.1).
    let rec internal unitDeviance (family: GlmFamily) (y: float) (mu: float) : float =
        match family with
        | GlmFamily.Gaussian ->
            let r = y - mu
            r * r
        | GlmFamily.Poisson
        | GlmFamily.QuasiPoisson -> 2.0 * logDivergence y mu (y - mu)
        | GlmFamily.Gamma ->
            let d = mu - y

            if close mu y d then
                2.0 * (logDivergence mu y d / mu)
            else
                2.0 * (-(Elementary.ln (y / mu)) + (y - mu) / mu)
        | GlmFamily.Tweedie p when p = 1.0 -> unitDeviance GlmFamily.Poisson y mu
        | GlmFamily.Tweedie p when p = 2.0 -> unitDeviance GlmFamily.Gamma y mu
        | GlmFamily.Tweedie p ->
            let u = (y - mu) / mu

            if abs u * max 1.0 (abs p) < 0.1 then
                2.0 * tweedieHalfDevianceNear p u mu
            else
                let y1 = if y = 0.0 then 1.0 else y
                let a = 1.0 - p
                let b = 2.0 - p
                let theta = (Elementary.pow y1 a - Elementary.pow mu a) / a
                let kappa = (Elementary.pow y b - Elementary.pow mu b) / b
                2.0 * (y * theta - kappa)
        | GlmFamily.Binomial
        | GlmFamily.QuasiBinomial ->
            let d = y - mu
            let failures, missed = 1.0 - y, 1.0 - mu

            if close y mu d || close failures missed d then
                2.0 * (logDivergence y mu d + logDivergence failures missed -d)
            else
                2.0 * (yLogY y mu + yLogY failures missed)
        | GlmFamily.InverseGaussian ->
            let r = y - mu
            let square, cube = r * r, y * mu * mu

            if full square && full cube then
                square / cube
            else
                r / mu * (r / mu) / y
        | GlmFamily.NegativeBinomial(Some theta) -> 2.0 * negativeBinomialHalfDeviance theta y mu
        | GlmFamily.NegativeBinomial None -> nan

    /// The largest count of positive weight; zero where there is none.
    let private largestCount (y: float[]) (w: float[]) : float =
        let mutable largest = 0.0

        for i in 0 .. y.Length - 1 do
            if w[i] > 0.0 && y[i] > largest then
                largest <- y[i]

        largest

    /// The mean a zero count starts at under the negative binomial: `1/6`, or `2⁻⁴⁰` of the largest count
    /// where that is more, from a count of about `1.8·10¹¹` (D1000018.1). At a fixed `1/6` the start's
    /// `ln μ` falls ever further below the other rows' as the counts grow, and the first solve, which weighs
    /// that row about as much as any other, throws the coefficients so far off that no step brings them back.
    let private zeroCountStart (y: float[]) (w: float[]) : float =
        max (1.0 / 6.0) (largestCount y w * 9.094947017729282e-13)

    /// The mean from which a step has overshot at a negative binomial's zero count: `2⁵⁴·θ` or `2²⁰` times
    /// the largest count, whichever is more; infinite for every other family. The likelihood hardly tells
    /// such means apart, and the iteration comes back from one by one in `ln μ` a step, so the step is halved
    /// instead. The deviance's earlier form was infinite from `2⁵⁴·θ`, by its rounding, and so halved it
    /// too; the rule is now stated, and at a small θ or large counts leaves room for a mean the data can
    /// have. An estimate past it is not ruled out, so what no halving brings below it is `NotConverged` and
    /// never `Separation` (D1000018.1).
    let private zeroCountCeiling (family: GlmFamily) (y: float[]) (w: float[]) : float =
        match family with
        | GlmFamily.NegativeBinomial(Some theta) -> max (18014398509481984.0 * theta) (1048576.0 * largestCount y w)
        | _ -> infinity

    /// The first row whose mean leaves the pair's range (`validPredictor`, and not positive under the
    /// log link) or, at a row of positive weight, whose unit deviance is not finite.
    let private firstBad
        (family: GlmFamily)
        (link: GlmLink)
        (y: float[])
        (w: float[])
        (eta: float[])
        (mu: float[])
        : int option =
        let mutable bad = None
        let mutable i = 0

        while Option.isNone bad && i < mu.Length do
            let m = mu[i]

            let outside =
                not (finite m)
                || (link = GlmLink.Log && m <= 0.0)
                || (positiveMean family && m <= 0.0)
                || ((family = GlmFamily.Binomial || family = GlmFamily.QuasiBinomial)
                    && not (m > 0.0 && m < 1.0))
                || ((link = GlmLink.InverseSquare || link = GlmLink.Sqrt) && not (eta[i] > 0.0))
                || (w[i] > 0.0 && not (finite (unitDeviance family y[i] m)))

            if outside then
                bad <- Some i

            i <- i + 1

        bad

    /// The refusal of a mean out of range at `row`: `Separation` under the log link (its overflow, Phase
    /// 306) and under the binomials; `MeanOutOfRange` otherwise (D58 item 3).
    let private outOfRange (family: GlmFamily) (link: GlmLink) (row: int) : LinAlgError =
        match family, link with
        | _, GlmLink.Log
        | GlmFamily.Binomial, _
        | GlmFamily.QuasiBinomial, _ -> LinAlgError.Separation row
        | _ -> LinAlgError.MeanOutOfRange row

    /// The deviance: `Σ w · unit deviance` over the rows of positive weight, in row order, from `+0`. A
    /// zero-weight row is not counted (D49 item 13), and leaving it out of the fold is the same bits as
    /// adding its `+0` wherever its unit deviance is finite.
    let internal deviance (family: GlmFamily) (y: float[]) (w: float[]) (mu: float[]) : float =
        let mutable acc = 0.0

        for i in 0 .. y.Length - 1 do
            if w[i] > 0.0 then
                acc <- acc + w[i] * unitDeviance family y[i] mu[i]

        acc

    /// `η = Σⱼ xᵢⱼ·βⱼ + offsetᵢ`: the kept columns `j` ascending, from `+0`, the offset added last — the
    /// order a fitted value of a least-squares fit is formed in.
    let private predictor (x: float[]) (n: int) (beta: float option[]) (offset: float[]) : float[] =
        Array.init n (fun i ->
            let mutable acc = 0.0

            for j in 0 .. beta.Length - 1 do
                match beta[j] with
                | Some b -> acc <- acc + x[j * n + i] * b
                | None -> ()

            acc + offset[i])

    /// One weighted least-squares solve of `z` on the columns of `x` under working weights `ww`,
    /// through a fresh accumulator. Where a weight is no full float and its root is, the rows are scaled by their
    /// roots here instead, so that a row is not lost, nor a column with it, for a weight below the least float. A
    /// scaled row that overflowed is a mean out of range at that row.
    let private solve
        (family: GlmFamily)
        (link: GlmLink)
        (x: Matrix)
        (z: float[])
        (ww: float[])
        (root: float[])
        : Result<LeastSquaresFit, LinAlgError> =
        let x, z, ww =
            if Array.forall2 (fun v r -> full v || r = 0.0) ww root then
                x, z, ww
            else
                let xs = Matrix.toColumnMajor x

                Matrix(x.Rows, x.Cols, Kernels.adopt (Array.mapi (fun k v -> v * root[k % x.Rows]) xs)),
                Array.map2 (*) z root,
                Array.map (fun r -> if r > 0.0 then 1.0 else 0.0) root

        QRAccumulator.empty x.Cols
        |> QRAccumulator.addRows x (Vector.adopt z) (Vector.adopt ww)
        |> Result.mapError (fun e ->
            match e with
            | LinAlgError.NotFinite(r, _)
            | LinAlgError.InvalidWeight r -> outOfRange family link r
            | other -> other)
        |> Result.bind LeastSquares.ofAccumulator

    /// The checks before any iteration, in this order, each naming the first offending row: the shapes,
    /// the pairing, the Tweedie power, the negative binomial's θ, the weights, the responses, the
    /// design, the offset (D49 item 15; D58 item 4).
    let private validate
        (family: GlmFamily)
        (link: GlmLink)
        (x: Matrix)
        (y: float[])
        (w: float[])
        (o: float[])
        : Result<unit, LinAlgError> =
        let n = x.Rows
        let vd (len: int) : Dims = { Rows = len; Cols = 1 }

        let firstIndex (bad: float -> bool) (a: float[]) =
            let mutable r = None
            let mutable i = 0

            while Option.isNone r && i < a.Length do
                if bad a[i] then
                    r <- Some i

                i <- i + 1

            r

        if y.Length <> n then
            Error(LinAlgError.ShapeMismatch("Glm.fit", x.Dims, vd y.Length))
        elif w.Length <> n then
            Error(LinAlgError.ShapeMismatch("Glm.fit", x.Dims, vd w.Length))
        elif o.Length <> n then
            Error(LinAlgError.ShapeMismatch("Glm.fit", x.Dims, vd o.Length))
        elif not (admitted family link) then
            Error(LinAlgError.UnsupportedModel(familyText family, linkText link))
        else
            match invalidPower family, invalidTheta family with
            | Some p, _ -> Error(LinAlgError.InvalidPower p)
            | None, Some t -> Error(LinAlgError.InvalidTheta t)
            | None, None ->
                match firstIndex (fun v -> not (finite v) || v < 0.0) w with
                | Some r -> Error(LinAlgError.InvalidWeight r)
                | None ->
                    match firstIndex (fun v -> not (admits family link v)) y with
                    | Some r -> Error(LinAlgError.InvalidResponse r)
                    | None ->
                        let xs = Matrix.toColumnMajor x
                        let mutable bad = None
                        let mutable i = 0

                        while Option.isNone bad && i < n do
                            let mutable j = 0

                            while Option.isNone bad && j < x.Cols do
                                if not (finite xs[j * n + i]) then
                                    bad <- Some(LinAlgError.NotFinite(i, j))

                                j <- j + 1

                            i <- i + 1

                        match bad with
                        | Some e -> Error e
                        | None ->
                            match firstIndex (fun v -> not (finite v)) o with
                            | Some r -> Error(LinAlgError.NotFinite(r, x.Cols))
                            | None -> Ok()

    /// The standard errors over a solve's `R` under dispersion `phi` (D53 item 8).
    let private standardErrors (phi: float option) (ls: LeastSquaresFit) (p: int) : float option list =
        match phi with
        | Some phi -> LeastSquares.standardErrors phi ls
        | None -> List.replicate p None

    /// The binomials' separation rule (D58 item 5): at the end of the iteration, the first row of
    /// positive weight whose fitted probability lies within `2⁻²⁰` of zero or one.
    let private separated (family: GlmFamily) (w: float[]) (mu: float[]) : int option =
        match family with
        | GlmFamily.Binomial
        | GlmFamily.QuasiBinomial ->
            let tau = 9.5367431640625e-07
            let mutable r = None
            let mutable i = 0

            while Option.isNone r && i < mu.Length do
                if w[i] > 0.0 && (mu[i] <= tau || mu[i] >= 1.0 - tau) then
                    r <- Some i

                i <- i + 1

            r
        | _ -> None

    /// The start of an iteration (D49 item 14; Phase 598; D58 item 6): `μ₀ = y + 0.1` for Poisson and
    /// quasi-Poisson; `y` with `0.1` in place of a zero for Tweedie; `(w·y + 0.5)/(w + 1)` for the
    /// binomials; `y` with `zeroCountStart` in place of a zero for the negative binomial; `y` otherwise; and
    /// `η₀ = g(μ₀)`.
    let private start (family: GlmFamily) (link: GlmLink) (y: float[]) (w: float[]) : float[] * float[] =
        let mu0 =
            match family with
            | GlmFamily.Poisson
            | GlmFamily.QuasiPoisson -> y |> Array.map (fun v -> v + 0.1)
            | GlmFamily.Tweedie _ -> y |> Array.map (fun v -> if v = 0.0 then 0.1 else v)
            | GlmFamily.Binomial
            | GlmFamily.QuasiBinomial -> Array.init y.Length (fun i -> (w[i] * y[i] + 0.5) / (w[i] + 1.0))
            | GlmFamily.NegativeBinomial _ ->
                let zero = zeroCountStart y w
                y |> Array.map (fun v -> if v = 0.0 then zero else v)
            | _ -> Array.copy y

        mu0 |> Array.map (linkFunction link), mu0

    /// The step an IRLS iteration proposed (D1000022.1), before any halving. Every length is in the metric of
    /// the working weights, `√Σ ww·Δη²`: divided by `√φ` it bounds how many of its own standard errors any
    /// coefficient moved, and any combination of them.
    type private IrlsStep =
        {
            /// The linear predictor and the means the step was proposed from.
            FromEta: float[]
            FromMu: float[]
            /// The change of the linear predictor, row by row.
            Move: float[]
            /// The length of `Move`.
            Length: float
            /// Whether `Length` is no more than sixteen roundings of the linear predictor and the working
            /// response, so that nothing is left to move. A seed's step is never read so: the seed is no
            /// point of the model.
            AtRounding: bool
            /// The largest change of the linear predictor at a row of positive weight.
            Widest: float
        }

    /// What an IRLS iteration stands on: the coefficients (none at the seed), the linear predictor and
    /// means they give, why they are inadmissible where they are, and the working weights, their roots, and the
    /// solve and step that proposed them (none at the seed).
    type private IrlsState =
        { Beta: float option[]
          Eta: float[]
          Mu: float[]
          Bad: LinAlgError option
          Ww: float[]
          Root: float[]
          Ls: LeastSquaresFit option
          Step: IrlsStep option }

    /// The largest magnitude in `v` at a row of positive `w`.
    let private largestAt (w: float[]) (v: float[]) : float =
        let mutable large = 0.0

        for i in 0 .. v.Length - 1 do
            if w[i] > 0.0 && abs v[i] > large then
                large <- abs v[i]

        large

    /// `√Σ ww·v²` from the roots of the weights, by the norm that no square takes past the float range.
    let private weightedLength (root: float[]) (v: float[]) : float =
        Kernels.norm2 (Array.map2 (fun r v -> if r > 0.0 then r * v else 0.0) root v) 0 v.Length

    /// Whether the link is the family's canonical one, where the observed information is the expected.
    let private canonicalLink (family: GlmFamily) (link: GlmLink) : bool =
        match family, link with
        | (GlmFamily.Binomial | GlmFamily.QuasiBinomial), GlmLink.Logit
        | (GlmFamily.Poisson | GlmFamily.QuasiPoisson), GlmLink.Log
        | GlmFamily.Gamma, GlmLink.Inverse
        | GlmFamily.InverseGaussian, GlmLink.InverseSquare -> true
        | _ -> false

    /// `d ln((dμ/dη)/V(μ))/dη` at `η`: `μ″/μ′ − V′(μ)·μ′/V(μ)`, zero under a canonical link. A row's observed
    /// information is its expected times `1 − (y − μ)/μ′` of this.
    let private scoreCurvature (family: GlmFamily) (link: GlmLink) (eta: float) (mu: float) (dmu: float) : float =
        let bend =
            match link with
            | GlmLink.Identity -> 0.0
            | GlmLink.Log -> 1.0
            | GlmLink.Logit -> 1.0 - 2.0 * mu
            | GlmLink.Probit -> -eta
            | GlmLink.Cloglog -> 1.0 - Elementary.exp (capEta eta)
            | GlmLink.Inverse -> -2.0 / eta
            | GlmLink.InverseSquare -> -1.5 / eta
            | GlmLink.Sqrt -> 1.0 / eta

        let relative = if full dmu then dmu / mu else linkPower link / eta

        let spread =
            match family with
            | GlmFamily.Gaussian -> 0.0
            | GlmFamily.Poisson
            | GlmFamily.QuasiPoisson -> relative
            | GlmFamily.Gamma -> 2.0 * relative
            | GlmFamily.InverseGaussian -> 3.0 * relative
            | GlmFamily.Tweedie p -> p * relative
            | GlmFamily.Binomial
            | GlmFamily.QuasiBinomial -> relative * ((1.0 - 2.0 * mu) / (1.0 - mu))
            | GlmFamily.NegativeBinomial(Some theta) -> relative * (1.0 + 1.0 / (1.0 + theta / mu))
            | GlmFamily.NegativeBinomial None -> nan

        bend - spread

    /// Whether Newton's step from where `step` began is no longer than `bound` in `step`'s metric
    /// (D1000022.1): the distance to the estimate as the likelihood's own curvature has it, where the scoring
    /// step reads the expected curvature and is short along a direction in which the likelihood is nearly
    /// flat. Never where the likelihood does not curve down in every direction, which is no maximum. With `Q`
    /// the orthonormal rows of the solve that proposed the step, `c = Qᵀ√ww·Δη` and `H = I − Qᵀ·diag(t)·Q`,
    /// `t` the part of each row's observed information its expected lacks, the step is `H⁻¹c`. A zero count whose
    /// deviance is within `bound²` has `t = 0`: its likelihood rises all the way to a mean of zero, under the
    /// identity link without curvature, and has no more than that left to give. With `rising` set that holds only of
    /// one whose mean the step still lowers: where the step raises it, the other rows ask for more than its expected
    /// information, vast at a small mean, lets one step give, and the estimate may be far (D1000026.1).
    let private newtonWithin
        (rising: bool)
        (bound: float)
        (family: GlmFamily)
        (link: GlmLink)
        (xs: float[])
        (y: float[])
        (w: float[])
        (root: float[])
        (ls: LeastSquaresFit)
        (step: IrlsStep)
        : bool =
        let n = y.Length
        let kept = List.toArray ls.Kept
        let p = kept.Length
        let inverse = Matrix.toColumnMajor ls.RInverse
        let h = Array.init (p * p) (fun k -> if k / p = k % p then 1.0 else 0.0)
        let c = Array.zeroCreate<float> p
        let q = Array.zeroCreate<float> p

        for i in 0 .. n - 1 do
            if root[i] > 0.0 then
                let eta, mu = step.FromEta[i], step.FromMu[i]
                let dmu = meanDerivative link eta

                let t =
                    if
                        y[i] = 0.0
                        && (not rising || step.Move[i] <= 0.0)
                        && w[i] * unitDeviance family 0.0 mu <= bound * bound
                    then
                        0.0
                    else
                        workingResidual link y[i] eta mu dmu * scoreCurvature family link eta mu dmu

                for j in 0 .. p - 1 do
                    let mutable acc = 0.0

                    for k in 0..j do
                        acc <- acc + xs[kept[k] * n + i] * inverse[j * p + k]

                    q[j] <- root[i] * acc
                    c[j] <- c[j] + q[j] * (root[i] * step.Move[i])

                    for k in 0..j do
                        h[j * p + k] <- h[j * p + k] - q[k] * (t * q[j])

        for j in 0 .. p - 1 do
            for k in 0 .. j - 1 do
                h[k * p + j] <- h[j * p + k]

        match
            Cholesky.factor (Matrix(p, p, Kernels.adopt h))
            |> Result.bind (fun f -> Cholesky.solve f (Vector.adopt c))
        with
        | Ok newton -> Kernels.norm2 (Vector.toArray newton) 0 p <= bound
        | Error _ -> false

    /// The most standard errors the last step may have begun from the estimate, as `newtonWithin` has it
    /// (D1000022.1).
    let private settledWithin = 0.2

    /// The floor `c` a rise of deviance is read against, `dev − dev_prev ≥ tol·(|dev| + c)` (D1000022.1): `0.1`,
    /// the stopping test's, or two hundred times `Σ w·y²/V(y)` where that is less. The deviance of every family
    /// but Poisson, the binomials and the negative binomial carries the units of its response, and at a response
    /// small enough (large, under inverse Gaussian) `0.1` is more than the whole of it and hides any rise. The sum
    /// is the deviance's own scale in the same units; `1` stands for each binomial row's.
    let private riseFloor (family: GlmFamily) (y: float[]) (w: float[]) : float =
        let scale (v: float) =
            match family with
            | GlmFamily.Gaussian -> v * v
            | GlmFamily.Poisson
            | GlmFamily.QuasiPoisson -> v
            | GlmFamily.Gamma
            | GlmFamily.Binomial
            | GlmFamily.QuasiBinomial -> 1.0
            | GlmFamily.InverseGaussian -> 1.0 / v
            | GlmFamily.Tweedie p -> if v = 0.0 then 0.0 else Elementary.pow v (2.0 - p)
            | GlmFamily.NegativeBinomial _ -> infinity

        let mutable acc = 0.0

        for i in 0 .. y.Length - 1 do
            if w[i] > 0.0 then
                acc <- acc + w[i] * scale y[i]

        if acc > 0.0 && 200.0 * acc < 0.1 then 200.0 * acc else 0.1

    /// IRLS from `(η₀, μ₀)` under a family whose variance is known (every family but an estimated
    /// negative binomial), with `observe iteration workingWeights` called once per iteration before its
    /// solve. `beta0` holds the coefficients that give `(η₀, μ₀)`, and is empty where none do. `final` is false where
    /// the answer only starts another iteration, which needs it no closer. `taken` is what finding the start has used of
    /// the cap, and is counted with the iterations.
    let private irls
        (final: bool)
        (taken: int)
        (observe: int -> float[] -> unit)
        (family: GlmFamily)
        (link: GlmLink)
        (control: GlmControl)
        (x: Matrix)
        (ya: float[])
        (w: float[])
        (o: float[])
        (beta0: float option[])
        (eta0: float[])
        (mu0: float[])
        : Result<GlmFit, LinAlgError> =
        let n = x.Rows
        let p = x.Cols
        let xs = Matrix.toColumnMajor x

        let dispersion (mu: float[]) (dev: float) (ls: LeastSquaresFit) : float option =
            let df = max 0 (ls.Count - ls.Rank)

            // Pearson's statistic over the rows of positive weight, in row order, from `+0`, over the residual
            // degrees of freedom; null where those are zero. Where the sum passes the largest float the quotient
            // need not, and is summed with the weights divided instead.
            let pearson () =
                let sum (over: float) =
                    let mutable acc = 0.0

                    for i in 0 .. n - 1 do
                        if w[i] > 0.0 then
                            acc <- acc + pearsonTerm family link (w[i] / over) ya[i] mu[i]

                    acc

                if df > 0 then
                    let total = sum 1.0
                    Some(if finite total then total / float df else sum (float df))
                else
                    None

            match family with
            | GlmFamily.Poisson
            | GlmFamily.Binomial
            | GlmFamily.NegativeBinomial _ -> Some 1.0
            | GlmFamily.Gaussian -> if df > 0 then Some(dev / float df) else None
            | GlmFamily.Gamma
            | GlmFamily.QuasiPoisson
            | GlmFamily.Tweedie _
            | GlmFamily.QuasiBinomial
            | GlmFamily.InverseGaussian -> pearson ()

        let finish (beta: float option[]) (eta: float[]) (mu: float[]) (dev: float) (iterations: int) (ww: float[]) ls =
            let phi = dispersion mu dev ls

            let residuals =
                match link with
                | GlmLink.Identity -> Array.init n (fun i -> ya[i] - mu[i])
                | GlmLink.Log -> Array.init n (fun i -> (ya[i] - mu[i]) / mu[i])
                | _ -> Array.init n (fun i -> workingResidual link ya[i] eta[i] mu[i] (meanDerivative link eta[i]))

            let theta =
                match family with
                | GlmFamily.NegativeBinomial t -> t
                | _ -> None

            GlmFit(
                List.ofArray beta |> List.map (Option.map Kernels.canonical),
                standardErrors phi ls p,
                Kernels.adopt (Array.copy mu),
                Kernels.adopt (Array.copy eta),
                Kernels.canonical dev,
                phi |> Option.map Kernels.canonical,
                iterations,
                ls,
                Kernels.adopt (Array.copy ww),
                Kernels.adopt residuals,
                theta,
                None,
                0,
                None
            )

        match family, link with
        | GlmFamily.Gaussian, GlmLink.Identity ->
            // One solve: the working response is `y − offset` and the working weight the prior
            // weight, independent of `μ`, so the first solve is the fixed point (Phase 595's entry).
            observe 1 w
            let z = Array.init n (fun i -> ya[i] - o[i])

            solve family link x z w (Array.map sqrt w)
            |> Result.map (fun ls ->
                let beta = ls.Coefficients |> List.toArray
                let eta = predictor xs n beta o
                let mu = eta |> Array.map (inverseLink link)
                finish beta eta mu (deviance family ya w mu) 1 w ls)
        | _ ->
            // D77 item 7 and D80: the iteration is `Damped.iterate`'s. The step is the weighted solve;
            // a state is inadmissible where a mean leaves the pair's range (`firstBad`) or a zero count's
            // has overshot (`zeroCountCeiling`); the objective is the deviance, never read at an
            // inadmissible state; a failing candidate is halved towards the coefficients the iteration
            // stands on, at most ten times (D49 item 16), and under the negative binomial with the log link
            // at most twenty, the eleventh being a step of its own (`observedStep`); a start without
            // coefficients is a seed, `μ₀` not being a point of the model, so the first proposal is neither
            // halved nor held to its deviance. The rule is D49 item 17's,
            // `|dev − dev_prev| / (|dev| + 0.1) < Tol`, strict, read before the cap `MaxIter`; a rise is that
            // test over the signed change, or `hiddenRise`. Where the test holds, `settled` must hold as well, or
            // the iteration goes on (D1000022.1).
            let ceiling = zeroCountCeiling family ya w
            let sizes = Array.map abs xs
            let seeded = Array.isEmpty beta0
            let mutable iteration = taken
            let mutable halvings = 0

            let evaluate (beta: float option[]) (from: IrlsState) : IrlsState =
                let eta = predictor xs n beta o
                let mu = eta |> Array.map (inverseLink link)

                let overshot () =
                    ceiling < infinity
                    && Seq.exists (fun i -> w[i] > 0.0 && ya[i] = 0.0 && mu[i] >= ceiling) (seq { 0 .. n - 1 })

                { from with
                    Beta = beta
                    Eta = eta
                    Mu = mu
                    Bad =
                        match firstBad family link ya w eta mu with
                        | Some row -> Some(outOfRange family link row)
                        | None when overshot () -> Some(LinAlgError.NotConverged iteration)
                        | None -> None }

            // The working response `z = (η − offset) + (y − μ)/(dμ/dη)` and weight `w·(dμ/dη)²/V(μ)`.
            // Under the log link `dμ/dη` is the mean itself, so `z` divides by `μ`, and the weight keeps
            // Phase 595's and 598's spellings: `w·μ` under Poisson and quasi-Poisson, the prior weight
            // under Gamma, `w·μ^(2−p)` under Tweedie.
            let step (s: IrlsState) : Result<IrlsState, LinAlgError> =
                iteration <- iteration + 1
                halvings <- 0

                let dmu =
                    match link with
                    | GlmLink.Log -> s.Mu
                    | _ -> s.Eta |> Array.map (meanDerivative link)

                let z =
                    Array.init n (fun i -> (s.Eta[i] - o[i]) + workingResidual link ya[i] s.Eta[i] s.Mu[i] dmu[i])

                let ww =
                    match family, link with
                    | (GlmFamily.Poisson | GlmFamily.QuasiPoisson), GlmLink.Log ->
                        Array.init n (fun i -> w[i] * s.Mu[i])
                    | GlmFamily.Tweedie pw, _ -> Array.init n (fun i -> w[i] * Elementary.pow s.Mu[i] (2.0 - pw))
                    | GlmFamily.Gamma, GlmLink.Log -> Array.copy w
                    | GlmFamily.NegativeBinomial(Some theta), _ ->
                        Array.init n (fun i -> w[i] * negativeBinomialWeight theta dmu[i] s.Mu[i])
                    | _ -> Array.init n (fun i -> w[i] * workingWeight family dmu[i] s.Mu[i])

                let root =
                    Array.init n (fun i -> rootWeight family link w[i] s.Eta[i] s.Mu[i] ww[i])

                observe iteration ww

                solve family link x z ww root
                |> Result.map (fun ls ->
                    let next =
                        evaluate
                            (List.toArray ls.Coefficients)
                            { s with
                                Ww = ww
                                Root = root
                                Ls = Some ls }

                    let move = Array.init n (fun i -> next.Eta[i] - s.Eta[i])

                    // Sixteen roundings: a coefficient, and so `η`, is known to a rounding of the terms its row
                    // adds up, and `z` to one of `μ` over `dμ/dη`. The terms are quartered, so that their sum
                    // stays in the float range where a mean is near its end.
                    let quarter (v: float) = 0.25 * abs v

                    let size =
                        predictor sizes n (Array.map (Option.map quarter) next.Beta) (Array.map quarter o)

                    let sixteen =
                        64.0
                        * eps
                        * weightedLength
                            root
                            (Array.init n (fun i ->
                                size[i]
                                + quarter (
                                    if full dmu[i] then
                                        s.Mu[i] / dmu[i]
                                    else
                                        s.Eta[i] / linkPower link
                                )))

                    let length = weightedLength root move

                    { next with
                        Step =
                            Some
                                { FromEta = s.Eta
                                  FromMu = s.Mu
                                  Move = move
                                  Length = length
                                  AtRounding = length <= sixteen && (iteration > 1 || not seeded)
                                  Widest = largestAt w move } })

            // The negative binomial's step where ten halvings of the scoring step have failed. A row far
            // below its count asks for `(y − μ)/μ` in `η`, which no small number of halvings undoes, and
            // a larger number stops the iteration where it stands: the change of deviance falls below the
            // tolerance because the step is short, not because the estimate is near. With the observed
            // information of such a row, the scoring weight times `(y + θ)/(μ + θ)`, in place of the
            // expected, the gradient is the same and the row asks for `(1 + θ/μ)·(y − μ)/(y + θ)`. Rows
            // above their counts keep the scoring weight, the larger of the two there (D1000018.1).
            let observedStep (theta: float) (standing: IrlsState) (scoring: IrlsState) : IrlsState option =
                let mu = standing.Mu
                let below i = ya[i] > mu[i]

                let z =
                    Array.init n (fun i ->
                        let eta = standing.Eta[i] - o[i]

                        if below i then
                            eta
                            + (1.0 + theta / mu[i]) * ((0.5 * (ya[i] - mu[i])) / (0.5 * ya[i] + 0.5 * theta))
                        else
                            eta + (ya[i] - mu[i]) / mu[i])

                let ww =
                    Array.init n (fun i ->
                        if below i then
                            scoring.Ww[i] * ((0.5 * ya[i] + 0.5 * theta) / (0.5 * mu[i] + 0.5 * theta))
                        else
                            scoring.Ww[i])

                match solve family link x z ww (Array.map sqrt ww) with
                | Ok ls -> Some(evaluate (List.toArray ls.Coefficients) scoring)
                | Error _ -> None

            // A column the new solve aliased stays aliased.
            let halved (standing: IrlsState) (candidate: IrlsState) : IrlsState =
                let half =
                    Array.init p (fun j ->
                        match candidate.Beta[j] with
                        | Some b ->
                            let old = standing.Beta[j] |> Option.defaultValue 0.0
                            Some(0.5 * old + 0.5 * b)
                        | None -> None)

                evaluate half candidate

            let midpoint (standing: IrlsState) (candidate: IrlsState) : IrlsState =
                halvings <- halvings + 1

                match family, link with
                | GlmFamily.NegativeBinomial(Some theta), GlmLink.Log when halvings = 11 ->
                    observedStep theta standing candidate
                    |> Option.defaultWith (fun () -> halved standing candidate)
                | _ -> halved standing candidate

            // A rise that the stopping test's `0.1` hides, read against `riseFloor`'s `c` instead, and refused as
            // one it does not hide is.
            let floor = riseFloor family ya w

            let hiddenRise (s: IrlsState) : LinAlgError option =
                match s.Step with
                | Some step when floor < 0.1 && not step.AtRounding && (iteration > 1 || not seeded) ->
                    let before, now = deviance family ya w step.FromMu, deviance family ya w s.Mu

                    if now - before >= control.Tol * (abs now + floor) then
                        Some(LinAlgError.NotConverged iteration)
                    else
                        None
                | _ -> None

            let problem: DampedProblem<IrlsState, LinAlgError> =
                { Step = step
                  Inadmissible = fun s -> s.Bad |> Option.orElseWith (fun () -> hiddenRise s)
                  // A step at the rounding of `η` leaves the deviance where it was: what a sum over the rows
                  // would show of it is that sum's own rounding, which is no rise.
                  Objective =
                    fun s ->
                        match s.Step with
                        | Some step when step.AtRounding -> deviance family ya w step.FromMu
                        | _ -> deviance family ya w s.Mu
                  Midpoint = midpoint
                  Halvings =
                    match family, link with
                    | GlmFamily.NegativeBinomial _, GlmLink.Log -> 20
                    | _ -> 10
                  Seeded = seeded }

            let rule =
                StoppingRule.create control.MaxIter (StoppingTest.RelativeChange(control.Tol, 0.1))

            // Whether the iteration may stop where the deviance test holds (D1000022.1): the last step was within
            // `settledWithin` standard errors and began within as many of the estimate, as Newton's step has the
            // distance; or it is at the rounding of `η`, and the likelihood curves down where it began. Under the
            // log link no row's `η` may still be moving by one half or more: at counts with no finite maximum it
            // falls by about one a step for ever, while the standard error grows and the step shortens against it.
            // The first step from a seed begins at no point of the model and says nothing. With no residual degrees
            // of freedom an estimated dispersion gives no standard error, and the deviance alone decides.
            // Nor under Gaussian and Inverse may the last step have moved a row's `η` by two fifths of itself: a mean
            // running to zero there is an `η` running to infinity, along which the deviance flattens towards a limit
            // that no estimate has, and the steps, however many times `η` they are, are no part of a standard error.
            let running (step: IrlsStep) : bool =
                family = GlmFamily.Gaussian
                && link = GlmLink.Inverse
                && Seq.exists
                    (fun i -> w[i] > 0.0 && not (abs step.Move[i] < 0.4 * abs step.FromEta[i]))
                    (seq { 0 .. n - 1 })

            // Nor may it stop where the last solve aliased a column that the design, under the caller's weights, does
            // not: means that have run far apart leave some rows no weight beside the others (D1000026.1).
            let determined (ls: LeastSquaresFit) : bool =
                List.isEmpty ls.Aliased
                || (match solve family link x (Array.zeroCreate n) w (Array.map sqrt w) with
                    | Ok design -> design.Rank = ls.Rank
                    | Error _ -> false)

            // The negative binomial's likelihood is not concave under the identity link, and has a maximum at a zero
            // count's mean of zero that such a step does not leave.
            let rising =
                final
                && (match family with
                    | GlmFamily.NegativeBinomial _ -> false
                    | _ -> true)

            let settled (s: IrlsState) : bool =
                match s.Step, s.Ls with
                | Some step, Some ls when
                    (link <> GlmLink.Log || step.Widest <= 0.5)
                    && not (running step)
                    && determined ls
                    ->
                    let phi = dispersion s.Mu (deviance family ya w s.Mu) ls

                    let within bound =
                        canonicalLink family link
                        || newtonWithin rising bound family link xs ya w s.Root ls step

                    if step.AtRounding then
                        within infinity
                    else
                        match phi with
                        | None -> true
                        | Some _ when seeded && iteration = 1 -> false
                        | Some phi ->
                            let bound = settledWithin * sqrt phi
                            step.Length <= bound && within bound
                | _ -> false

            let seed =
                { Beta = beta0
                  Eta = eta0
                  Mu = mu0
                  Bad = None
                  Ww = Array.empty
                  Root = Array.empty
                  Ls = None
                  Step = None }

            // The iteration resumes where the deviance test alone has stopped it: from the state it stopped at,
            // under what is left of the cap, it proposes and halves as if it had not. `iteration` counts across.
            let rec run (problem: DampedProblem<IrlsState, LinAlgError>) (from: IrlsState) =
                match
                    Damped.iterate
                        { rule with
                            Cap = control.MaxIter - iteration }
                        problem
                        from
                with
                | Ok s when not (settled s.State) ->
                    if iteration >= control.MaxIter then
                        Error(SolverError.NotConverged s)
                    else
                        run { problem with Seeded = false } s.State
                | answer -> answer

            // The binomials' separation rule (D58 item 5) is read wherever the iteration ends.
            match run problem seed with
            | Ok s ->
                match separated family w s.State.Mu with
                | Some r -> Error(LinAlgError.Separation r)
                | None ->
                    let dev = deviance family ya w s.State.Mu
                    Ok(finish s.State.Beta s.State.Eta s.State.Mu dev iteration s.State.Ww s.State.Ls.Value)
            | Error(SolverError.NotConverged last) ->
                match separated family w last.State.Mu with
                | Some r -> Error(LinAlgError.Separation r)
                | None -> Error(LinAlgError.NotConverged iteration)
            | Error(SolverError.StepRefused e)
            | Error(SolverError.HalvingExhausted(_, Some e)) -> Error e
            | Error(SolverError.HalvingExhausted(_, None)) -> Error(LinAlgError.NotConverged iteration)
            // Unreachable: a `GlmControl` is a valid rule by construction, and `Damped.iterate` answers no
            // bracket or point refusal.
            | Error SolverError.RuleInvalid
            | Error SolverError.BracketInvalid
            | Error(SolverError.NotFinite _) -> Error(LinAlgError.NotConverged 0)

    // ---- counts whose mean has an edge at zero (D1000027.1) ---------------------------------------

    /// A Poisson likelihood under the identity or the square-root link, as a sum over the rows of
    /// `cost·η + curve·η²/2 − count·ln η` to be made least over `η > 0`: half the deviance but for a constant. It is
    /// convex, so a least point inside is the least of all, and quasi-Poisson has the same. The units are those in which the
    /// mean weight and the mean response are one, so that nothing below turns on the caller's.
    type private Counts =
        {
            /// The columns the design has under the caller's weights, and their cells.
            Design: Matrix
            Cells: float[]
            Offset: float[]
            Cost: float[]
            Curve: float[]
            Count: float[]
        }

    let private countsPredictor (c: Counts) (beta: float[]) : float[] =
        predictor c.Cells c.Count.Length (Array.map Some beta) c.Offset

    /// `d = (XᵀhX)⁻¹Xᵀg`, by the factor of the rows under the weights `h`, and `X·d`; none where the weights leave a
    /// column undetermined.
    let private countsStep (c: Counts) (h: float[]) (g: float[]) : (float[] * float[]) option =
        let n, p = c.Count.Length, c.Design.Cols
        let zeros = Array.zeroCreate<float> n

        match solve GlmFamily.Poisson GlmLink.Identity c.Design zeros h (Array.map sqrt h) with
        | Ok ls when ls.Rank = p ->
            let inverse = Matrix.toColumnMajor ls.RInverse

            // `Seq.sumBy` and `Array.sum` would each leave a public member in a Debug build.
            let sum terms (term: int -> float) =
                Seq.fold (fun acc i -> acc + term i) 0.0 (seq { 0 .. terms - 1 })

            let score = Array.init p (fun j -> sum n (fun i -> c.Cells[j * n + i] * g[i]))
            let along = Array.init p (fun j -> sum p (fun k -> inverse[j * p + k] * score[k]))
            let d = Array.init p (fun j -> sum p (fun k -> inverse[k * p + j] * along[k]))
            Some(d, predictor c.Cells n (Array.map Some d) zeros)
        | _ -> None

    /// Newton's method on the sum itself from `η > 0`: its least point and the steps to it, counted from `steps` and at
    /// most `cap`. None where an `η` ends at zero, below it, or within sixteen roundings of what it is a difference of; or where the
    /// rows with a count leave a column undetermined.
    let private countsNewton (cap: int) (c: Counts) (steps: int) (beta: float[]) : (float[] * int) option =
        let rows = seq { 0 .. c.Count.Length - 1 }
        let sizes = Array.map abs c.Cells

        let rec follow (k: int) (beta: float[]) =
            let eta = countsPredictor c beta

            let curve i =
                c.Curve[i] + c.Count[i] / eta[i] / eta[i]

            let slope i =
                c.Cost[i] + c.Curve[i] * eta[i] - c.Count[i] / eta[i]

            match countsStep c (Array.init eta.Length curve) (Array.init eta.Length (fun i -> -(slope i))) with
            | None -> None
            | Some(d, move) ->
                let next = Array.map2 (+) beta d
                let there = countsPredictor c next

                let size =
                    predictor sizes eta.Length (Array.map (abs >> Some) next) (Array.map abs c.Offset)

                // The step after one of `10⁻⁸` of `η` is at its rounding.
                let still i =
                    abs move[i] <= 1e-8 * eta[i]
                    || c.Count[i] = 0.0 && abs move[i] <= 1e-12 * size[i]

                if Seq.exists (fun i -> not (there[i] > 16.0 * eps * (size[i] + eta[i]))) rows then
                    None
                elif Seq.forall still rows then
                    Some(next, k + 1)
                elif k + 1 >= cap then
                    None
                else
                    follow (k + 1) next

        follow steps beta

    /// The least point from no start at all, and the steps to it, at most `cap`; or why there is none inside. Newton's
    /// method on `η` and the multipliers `λ` together, where `λ = count/η` and `Xᵀ(cost + curve·η − λ) = 0`: a primal-dual
    /// path. `response` is where `η` begins, above zero and no point of the model; it is one from the first whole step on, and
    /// where that never comes the design gives no valid mean. Every count has `τ` added, which keeps `η` above zero, and
    /// `τ` goes to zero. Then `countsNewton` finds the least point if there is one inside. If not, a row without a count that
    /// has kept its `λ` has an `η` of zero at every least point; and where none has, the least point is not the only one.
    let private countsPath (cap: int) (c: Counts) (response: float[]) : Result<float[] * int, LinAlgError> =
        let rows = seq { 0 .. response.Length - 1 }
        let least = 1e-10

        // The longest step, to one, that leaves a twentieth of every value.
        let reach (v: float[]) (d: float[]) =
            Seq.fold (fun t i -> if d[i] < 0.0 then min t (-0.95 * v[i] / d[i]) else t) 1.0 rows

        let rec follow (k: int) (tau: float) (valid: bool) (beta: float[]) (eta: float[]) (lambda: float[]) =
            let gap = Array.map2 (-) (countsPredictor c beta) eta
            let held = Array.map2 (/) lambda eta
            let want = Array.map2 (fun count e -> (count + tau) / e) c.Count eta
            let h = Array.map2 (+) c.Curve held

            let g =
                Array.init eta.Length (fun i -> want[i] - c.Cost[i] - c.Curve[i] * eta[i] - h[i] * gap[i])

            match countsStep c h g with
            | None -> Error(LinAlgError.NotConverged k)
            | Some(d, move) ->
                let dEta = Array.map2 (+) gap move

                let dLambda =
                    Array.init eta.Length (fun i -> want[i] - lambda[i] - held[i] * dEta[i])

                let a, b = reach eta dEta, reach lambda dLambda
                let along (t: float) = Array.map2 (fun v dv -> v + t * dv)
                let beta, eta, lambda = along a beta d, along a eta dEta, along b lambda dLambda
                let valid = valid || a = 1.0

                let central i =
                    let r = lambda[i] * eta[i] / (c.Count[i] + tau)
                    r > 0.5 && r < 2.0

                if valid && tau <= least && Seq.forall central rows then
                    let most = min cap (k + 8)

                    match (if k < most then countsNewton most c k beta else None) with
                    | Some inside -> Ok inside
                    | None ->
                        match Seq.tryFind (fun i -> c.Count[i] = 0.0 && lambda[i] > 1e-4 * eta[i]) rows with
                        | Some row -> Error(LinAlgError.MeanOutOfRange row)
                        | None -> Error(LinAlgError.NotConverged most)
                elif k >= cap then
                    let own = countsPredictor c beta

                    match Seq.tryFind (fun i -> not (own[i] > 0.0)) rows with
                    | Some row -> Error(LinAlgError.MeanOutOfRange row)
                    | None -> Error(LinAlgError.NotConverged k)
                else
                    let step = min a b

                    let factor =
                        if tau <= least then 1.0
                        elif step > 0.9 then 0.01
                        elif step > 0.5 then 0.1
                        elif step > 0.2 then 0.5
                        else 1.0

                    follow (k + 1) (factor * tau) valid beta eta lambda

        Array.map2 (fun count e -> (count + 1.0) / e) c.Count response
        |> follow 1 1.0 false (Array.zeroCreate c.Design.Cols) response

    /// A Poisson or quasi-Poisson fit under the identity or the square-root link, from the outcome `first` of its
    /// iteration from the counts. The first proposal from there is a weighted line held near the zero counts; it crosses
    /// zero at many a panel, and has nothing valid to be halved towards. So what `first` refuses is started `again` at the
    /// maximum of the likelihood where that is inside the region, and is refused by `countsPath` where it is not. What
    /// `first` answers stands, but for a row without a count under the identity link. The deviance settles towards a
    /// maximum on the edge as it does towards an estimate, and short of an estimate where such a row's mean is still small:
    /// the one is refused. The other is started again, and what that answers stands instead where the two differ by more than
    /// `settledWithin` standard errors, or their standard errors by a twentieth; if it answers nothing, `first` stands.
    let private countsFit
        (link: GlmLink)
        (cap: int)
        (x: Matrix)
        (y: float[])
        (w: float[])
        (o: float[])
        (first: Result<GlmFit, LinAlgError>)
        (again: int -> float option[] -> float[] -> Result<GlmFit, LinAlgError>)
        : Result<GlmFit, LinAlgError> =
        let n = x.Rows
        let weight = Array.fold (+) 0.0 w / float n
        let relative = Array.map (fun v -> v / weight) w
        let rate = Array.fold2 (fun acc v u -> acc + v * (u / float n)) 0.0 relative y

        let kept =
            match solve GlmFamily.Poisson GlmLink.Identity x (Array.zeroCreate n) w (Array.map sqrt w) with
            | Ok ls -> List.toArray ls.Kept
            | Error _ -> [||]

        if kept.Length = 0 || not (rate > 0.0 && finite rate) then
            first
        else
            let root = link = GlmLink.Sqrt
            let unit = if root then sqrt rate else rate
            let design = Matrix.init n kept.Length (fun i j -> Matrix.item i kept[j] x)
            let twice = Array.map ((*) 2.0) relative
            let zeros = Array.zeroCreate<float> n

            let c =
                { Design = design
                  Cells = Matrix.toColumnMajor design
                  Offset = Array.map (fun v -> v / unit) o
                  Cost = if root then zeros else relative
                  Curve = if root then twice else zeros
                  Count = Array.map2 (fun v u -> v * (u / rate)) (if root then twice else relative) y }

            let path cap =
                y
                |> Array.map (fun u -> if root then sqrt (u / rate + 1.0) else u / rate + 1.0)
                |> countsPath cap c

            // The coefficients in the caller's units, and the linear predictor they give.
            let caller (beta: float[]) =
                let all = Array.create x.Cols None
                kept |> Array.iteri (fun k j -> all[j] <- Some(beta[k] * unit))
                all, predictor (Matrix.toColumnMajor x) n all o

            // Whether an answer is within `settledWithin` standard errors of the maximum, as they are at the maximum,
            // every combination of its coefficients counted.
            let near (f: GlmFit) (eta: float[]) =
                let away = Array.map2 (-) (Vector.toArray f.LinearPredictor) eta

                f.Dispersion
                |> Option.forall (fun phi ->
                    weightedLength (Array.map2 (fun v e -> sqrt (v / e)) w eta) away
                    <= settledWithin * sqrt phi)

            // Whether the standard errors of two answers are within a twentieth. A row weighs `1/μ`, so one small mean can
            // decide them, and be far from its value while every coefficient is near.
            let alike (f: GlmFit) (g: GlmFit) =
                List.forall2
                    (fun a b -> Option.map2 (fun a b -> abs (a - b) <= 0.05 * b) a b |> Option.defaultValue true)
                    f.StdErrors
                    g.StdErrors

            match first with
            | Ok _ when root || Seq.forall (fun k -> k > 0.0) c.Count -> first
            | Ok f ->
                let beta = List.toArray f.Coefficients

                // Not the fit's own iteration, and not held to its cap.
                countsNewton 8 c 0 (kept |> Array.map (fun j -> Option.defaultValue 0.0 beta[j] / unit))
                |> Option.map Ok
                |> Option.defaultWith (fun () -> path (max cap 50))
                |> Result.map (fun (beta, _) ->
                    let beta, eta = caller beta

                    match again (min f.Iterations (cap - 1)) beta eta with
                    | Ok there when not (near f eta && alike f there) -> there
                    | _ -> f)
            | Error _ ->
                match path cap with
                | Ok(beta, steps) when steps < cap -> caller beta ||> again steps
                | Ok _ -> first
                // Not settled within the cap, so that nothing better is known than what refused the fit.
                | Error(LinAlgError.NotConverged k) when k >= cap -> first
                | Error e -> Error e

    // ---- the negative binomial's θ (D58 item 8, after MASS's glm.nb and theta.ml) -----------------

    /// `Σ_{k<n} f(θ + k)`, `k` ascending from `+0`, over a whole `n`.
    let private finiteSum (f: float -> float) (theta: float) (n: float) : float =
        let mutable acc = 0.0
        let mutable k = 0.0

        while k < n do
            acc <- acc + f (theta + k)
            k <- k + 1.0

        acc

    /// `2¹⁰`: a count below it is summed a term per unit, as it always was, so its answers keep their
    /// bits; from it the sum is its closed form, whose work does not grow with the count. The closed form
    /// is within 18 and 20 units of `2⁻⁵³` of the two sums (ψ, ψ′), a first-order worst case over its
    /// roundings; the largest measured, over 2400000 drawn points, are 9.9 and 9.8. `gammaLnRemainder`,
    /// which stands for the third from the threshold, is within 20, measured 6.0 over 300000. The finite
    /// sum's rounding grows with the count (measured at counts in `[2¹⁰, 2¹¹)`: up to 59 and 265 units), so
    /// the threshold is as low as it can be while every count an answer was recorded at, 829 the largest,
    /// stays below it.
    let internal countSumClosedFrom = 1024.0

    /// The terms summed before the closed form takes over: it reads its argument at `θ + 16` and above,
    /// where seven terms of each asymptotic series are good to `3·10⁻²⁰` of the leading term.
    let private countShift = 16.0

    /// `Σ c_j z^j` by Horner's rule, the coefficients highest degree first.
    let private horner (c: float[]) (z: float) : float =
        let mutable r = c[0]

        for j in 1 .. c.Length - 1 do
            r <- r * z + c[j]

        r

    /// `B₂ₖ/(2k)`, `k` from 7 down to 1: `ψ(x) = ln x − 1/(2x) − Σ_k B₂ₖ/(2k)·x⁻²ᵏ`.
    let private digammaSeries: float[] =
        [| 0.08333333333333333
           -0.021092796092796094
           0.007575757575757576
           -0.004166666666666667
           0.003968253968253968
           -0.008333333333333333
           0.08333333333333333 |]

    /// `B₂ₖ`, `k` from 7 down to 1: `ψ′(x) = 1/x + 1/(2x²) + Σ_k B₂ₖ·x⁻²ᵏ⁻¹`.
    let private trigammaSeries: float[] =
        [| 1.1666666666666667
           -0.2531135531135531
           0.07575757575757576
           -0.03333333333333333
           0.023809523809523808
           -0.03333333333333333
           0.16666666666666666 |]

    /// `B₂ₖ/(2k(2k − 1))`, `k` from 7 down to 1: `ln Γ(x) = (x − ½)·ln x − x + ½·ln 2π + Σ_k
    /// B₂ₖ/(2k(2k − 1))·x¹⁻²ᵏ`.
    let private gammaLnSeries: float[] =
        [| 0.00641025641025641
           -0.0019175269175269176
           0.0008417508417508417
           -0.0005952380952380953
           0.0007936507936507937
           -0.002777777777777778
           0.08333333333333333 |]

    /// `1/x²`, which is `0` once `x²` overflows, where each series is far below its leading term.
    let private inverseSquare (x: float) : float = 1.0 / (x * x)

    /// `ln(1 + v)` for `v ≥ 0`: `ln1p` below `2⁵²`, whose product `ln w · v` overflows once `v` passes
    /// about `2.5·10³⁰⁵`; `ln v` from `2⁵²`, which is `ln(1 + v)` to within `2⁻⁵²` of a unit of `ln v ≥ 36`.
    let private lnOnePlus (v: float) : float =
        if v < 4503599627370496.0 then ln1p v else Elementary.ln v

    /// `Σ_{k<y} f(θ + k)` over a whole count `y`: below `countSumClosedFrom` the finite sum; from it
    /// the first `countShift` terms and then `tail x d`, the rest in closed form at `x = θ + 16` and
    /// `d = y − 16`.
    let private countSum (f: float -> float) (tail: float -> float -> float) (theta: float) (y: float) : float =
        if y < countSumClosedFrom then
            finiteSum f theta y
        else
            finiteSum f theta countShift + tail (theta + countShift) (y - countShift)

    /// `ψ(x + d) − ψ(x)` for `x ≥ 16` and `d > 0` as a sum of positive terms, none a difference of
    /// the two functions: `ln(1 + d/x) + q/2 + G(x) − G(b)`, `b = x + d`, `q = 1/x − 1/b = (d/b)/x`
    /// and `G` the series, decreasing.
    let private digammaTail (x: float) (d: float) : float =
        let b = x + d
        let q = d / b / x
        let zx = inverseSquare x
        let zb = inverseSquare b

        lnOnePlus (d / x)
        + 0.5 * q
        + (zx * horner digammaSeries zx - zb * horner digammaSeries zb)

    /// `ψ′(x) − ψ′(x + d)` for `x ≥ 16` and `d > 0`: `q·(1 + 1/(2x) + 1/(2b)) + H(x) − H(b)`, the
    /// first term `1/x − 1/b` and `1/(2x²) − 1/(2b²)` together, and `H` the series, decreasing.
    let private trigammaTail (x: float) (d: float) : float =
        let b = x + d
        let q = d / b / x
        let zx = inverseSquare x
        let zb = inverseSquare b

        q * (1.0 + 0.5 / x + 0.5 / b)
        + (zx * horner trigammaSeries zx / x - zb * horner trigammaSeries zb / b)

    /// `ψ(θ + y) − ψ(θ) = Σ_{k<y} 1/(θ + k)`.
    let internal digammaCountSum (theta: float) (y: float) : float =
        countSum (fun v -> 1.0 / v) digammaTail theta y

    /// `ψ′(θ) − ψ′(θ + y) = Σ_{k<y} 1/(θ + k)²`.
    let internal trigammaCountSum (theta: float) (y: float) : float =
        countSum (fun v -> 1.0 / (v * v)) trigammaTail theta y

    /// `ln Γ(θ + y) − ln Γ(θ) + θ·ln θ − (θ + y)·ln(θ + y) + y − 16` for a count `y` from
    /// `countSumClosedFrom`: what the θ log-likelihood keeps of a large count once the terms that hold only the
    /// count are left out (D1000018.1). With `x = θ + 16` and `b = θ + y` it is
    /// `Σ_{k<16} ln((θ + k)/x) − θ·ln(1 + 16/θ) − ½·ln(1 + (y − 16)/x) + J(b) − J(x)`, `J` the series: every
    /// term is negative, so none is lost to another, and it is below 400 in size at any count, where
    /// `ln Γ(θ + y) − ln Γ(θ)` grows as `y·ln y`.
    let internal gammaLnRemainder (theta: float) (y: float) : float =
        let x = theta + countShift
        let b = theta + y

        finiteSum (fun v -> Elementary.ln (v / x)) theta countShift
        - theta * lnOnePlus (countShift / theta)
        - 0.5 * lnOnePlus ((y - countShift) / x)
        - (horner gammaLnSeries (inverseSquare x) / x
           - horner gammaLnSeries (inverseSquare b) / b)

    /// The finite sums themselves at any count, for measuring them against the closed form.
    let internal finiteCountSums (theta: float) (y: float) : float * float =
        finiteSum (fun v -> 1.0 / v) theta y, finiteSum (fun v -> 1.0 / (v * v)) theta y

    /// The θ score `Σ w·(ψ(θ + y) − ψ(θ) + ln θ + 1 − ln(θ + μ) − (y + θ)/(μ + θ))` and the observed
    /// information `Σ w·(ψ′(θ) − ψ′(θ + y) − 1/θ + 2/(μ + θ) − (y + θ)/(μ + θ)²)` over the rows of positive
    /// weight, in row order.
    let private thetaScoreInfo (ya: float[]) (w: float[]) (mu: float[]) (theta: float) : float * float =
        let mutable score = 0.0
        let mutable info = 0.0
        let lnTheta = Elementary.ln theta

        for i in 0 .. ya.Length - 1 do
            if w[i] > 0.0 then
                let y = ya[i]
                let mt = mu[i] + theta
                let s1 = digammaCountSum theta y
                let s2 = trigammaCountSum theta y
                score <- score + w[i] * (s1 + lnTheta + 1.0 - Elementary.ln mt - (y + theta) / mt)
                info <- info + w[i] * (s2 - 1.0 / theta + 2.0 / mt - (y + theta) / (mt * mt))

        score, info

    /// `2⁻²⁰`: θ has converged when a step changes it by less than this, relative to `|θ| + 2⁻²⁰` (D653.1).
    /// MASS's absolute step of `2⁻¹³` was a relative `1e-2` at small θ and a looser rule than this one
    /// at every θ below `2⁷`.
    let private thetaRelTol = 9.5367431640625e-07

    /// `[2⁻²⁰, 2²⁰]`, the bracket θ is solved in (D80). Below it no count model is meant; above it the
    /// score's value is within a few hundred units of its rounding, so its sign, which a bracket reads,
    /// is no longer the data's — data no more dispersed than Poisson's, whose likelihood rises towards
    /// the Poisson limit.
    let private thetaLow = 9.5367431640625e-07

    let private thetaHigh = 1048576.0

    /// The start moved into `[2⁻¹⁹, 2¹⁹]` when it lies outside (D653.1): the moment estimate falls below
    /// the bracket's floor on data whose θ lies inside it, and a start there is no reason to refuse.
    let private thetaStart (s: float) : float =
        if s < 2.0 * thetaLow then 2.0 * thetaLow
        elif s > 0.5 * thetaHigh then 0.5 * thetaHigh
        else s

    /// θ by Newton's method on its score at fixed means (after MASS's `theta.ml`), as one call of
    /// `Root.bracketedNewton` (D80): `f` the score and `f′` minus the observed information, so a Newton
    /// step is `θ + score/info`; from `θ₀ = Σw / Σ w·(y/μ − 1)²`, moved into `[2⁻¹⁹, 2¹⁹]` where it lies
    /// outside (D653.1), inside the bracket `[2⁻²⁰, 2²⁰]`, every narrowing admitted (`shrink = 1`), so a
    /// step is replaced by the bracket's midpoint only where it leaves the bracket; the rule a change of
    /// less than `2⁻²⁰` relative to `|θ| + 2⁻²⁰` (D653.1), at most `MaxIter − 1` steps. Answers θ and the
    /// information at it, read from the evaluation that found it. Any refusal of the solver — the score
    /// not changing sign over the bracket (no estimate inside it, as for data no more dispersed than
    /// Poisson's), a start that is not a number, a value that is not finite, the cap — is
    /// `ThetaNotConverged alternation`.
    let private thetaMl
        (control: GlmControl)
        (alternation: int)
        (ya: float[])
        (w: float[])
        (mu: float[])
        : Result<float * float, LinAlgError> =
        let mutable sw = 0.0
        let mutable sr = 0.0

        for i in 0 .. ya.Length - 1 do
            if w[i] > 0.0 then
                let r = ya[i] / mu[i] - 1.0
                sw <- sw + w[i]
                sr <- sr + w[i] * (r * r)

        // The last point evaluated and its information: the answer is always that point.
        let mutable last = nan, nan

        let fdf (t: float) =
            let score, info = thetaScoreInfo ya w mu t
            last <- t, info
            score, -info

        if control.MaxIter < 2 then
            Error(LinAlgError.ThetaNotConverged alternation)
        else
            let rule =
                StoppingRule.create (control.MaxIter - 1) (StoppingTest.RelativeChange(thetaRelTol, thetaLow))

            match Root.bracketedNewton rule 1.0 fdf thetaLow thetaHigh (thetaStart (sw / sr)) with
            | Ok s when s.State <= thetaLow || s.State >= thetaHigh ->
                // A score of exactly zero at an end of the bracket is rounding, not an estimate: it is
                // met where the means reproduce the counts and the score is below its own rounding
                // across the bracket (D80).
                Error(LinAlgError.ThetaNotConverged alternation)
            | Ok s ->
                match last with
                | t, info when t = s.State -> Ok(s.State, info)
                | _ -> Ok(s.State, snd (thetaScoreInfo ya w mu s.State))
            | Error(_: SolverError<float, unit>) -> Error(LinAlgError.ThetaNotConverged alternation)

    /// The negative binomial log-likelihood at θ and the means, without the terms that hold only the counts,
    /// which no comparison between alternations reads: `Σ w·(Σ_{k<y} ln(θ + k) + θ·ln θ + y·ln(μ + [y = 0]) −
    /// (θ + y)·ln(θ + μ))` over the rows of positive weight, in row order. From `countSumClosedFrom` those
    /// terms are of size `y·ln y` and their sum's change is lost in their rounding, so a row there is the same
    /// quantity less `y·ln y − y + 16`: `gammaLnRemainder` less half the unit deviance (D1000018.1).
    let private thetaLogLik (ya: float[]) (w: float[]) (mu: float[]) (theta: float) : float =
        let mutable acc = 0.0
        let lnTheta = Elementary.ln theta

        for i in 0 .. ya.Length - 1 do
            if w[i] > 0.0 then
                let y = ya[i]

                let row =
                    if y < countSumClosedFrom then
                        let mz = if y = 0.0 then mu[i] + 1.0 else mu[i]

                        finiteSum Elementary.ln theta y + theta * lnTheta + y * Elementary.ln mz
                        - (theta + y) * Elementary.ln (theta + mu[i])
                    else
                        gammaLnRemainder theta y - negativeBinomialHalfDeviance theta y mu[i]

                acc <- acc + w[i] * row

        acc

    /// The negative binomial with θ estimated (D58 item 8): Poisson under the same link from its own
    /// start, stopped as quasi-Poisson is; θ by `thetaMl` at its means; then alternations, each an IRLS at the current θ from the
    /// previous fit's linear predictor and a fresh θ at the new means, while
    /// `|ℓ₀ − ℓ|/d₁ + |Δθ|/d₂ > tol` (MASS's `glm.nb`: `d₁ = √(2·max(1, df))`, `ℓ` the log-likelihood;
    /// `d₂ = max(1, θ)` (D653.1), MASS's `1` below one, so above it the change is read relative to θ,
    /// which the score resolves only to a relative `1e-10` or so at θ in the hundreds), at most `MaxIter`
    /// of them. The coefficients are the last alternation's, fitted at
    /// the θ before its re-estimate; `Theta` is the re-estimate and `ThetaStdError` `1/√I` at it. A
    /// change that is not finite is refused `ThetaNotConverged` at that alternation rather than read as
    /// settled.
    let private fitNegativeBinomial
        (observe: int -> float[] -> unit)
        (link: GlmLink)
        (control: GlmControl)
        (x: Matrix)
        (ya: float[])
        (w: float[])
        (o: float[])
        : Result<GlmFit, LinAlgError> =
        let eta0, mu0 = start GlmFamily.Poisson link ya w

        // Quasi-Poisson, whose iteration is Poisson's: θ starts from its means, and the counts, more dispersed
        // than Poisson's, tell them no closer than its own standard errors.
        irls false 0 observe GlmFamily.QuasiPoisson link control x ya w o Array.empty eta0 mu0
        |> Result.bind (fun poisson ->
            let mu = Vector.toArray poisson.Fitted

            thetaMl control 0 ya w mu
            |> Result.bind (fun (theta, info) ->
                let d1 = sqrt (2.0 * float (max 1 poisson.ResidualDf))
                let lm = thetaLogLik ya w mu theta

                let rec alternate
                    (k: int)
                    (fit: GlmFit)
                    (theta: float)
                    (info: float)
                    (lm0: float)
                    (lm: float)
                    (step: float)
                    : Result<GlmFit, LinAlgError> =
                    let change = abs (lm0 - lm) / d1 + abs step / max 1.0 theta

                    if not (finite change) then
                        // Weights may carry the log-likelihood past the float range; the change is then not
                        // a number, and would compare as settled.
                        Error(LinAlgError.ThetaNotConverged k)
                    elif not (change > control.Tol) then
                        let se =
                            if info > 0.0 then
                                Some(Kernels.canonical (sqrt (1.0 / info)))
                            else
                                None

                        Ok(
                            GlmFit(
                                fit.Coefficients,
                                fit.StdErrors,
                                fit.Fitted,
                                fit.LinearPredictor,
                                fit.Deviance,
                                fit.Dispersion,
                                fit.Iterations,
                                fit.LeastSquares,
                                fit.WorkingWeights,
                                fit.WorkingResiduals,
                                Some(Kernels.canonical theta),
                                se,
                                k,
                                None
                            )
                        )
                    elif k >= control.MaxIter then
                        Error(LinAlgError.ThetaNotConverged k)
                    else
                        let family = GlmFamily.NegativeBinomial(Some theta)
                        let beta = List.toArray fit.Coefficients
                        let eta = Vector.toArray fit.LinearPredictor
                        let mu = Vector.toArray fit.Fitted

                        irls true 0 observe family link control x ya w o beta eta mu
                        |> Result.bind (fun next ->
                            let muN = Vector.toArray next.Fitted

                            thetaMl control (k + 1) ya w muN
                            |> Result.bind (fun (thetaN, infoN) ->
                                alternate
                                    (k + 1)
                                    next
                                    thetaN
                                    infoN
                                    lm
                                    (thetaLogLik ya w muN thetaN)
                                    (theta - thetaN)))

                alternate 0 poisson theta info (lm + 2.0 * d1) lm 1.0))

    /// The exponent `k`, even, of the units `2ᵏ` a fit is run in: the responses are fitted over `2ᵏ` and the answer is
    /// carried back (D1000026.1). Zero, so that nothing changes, unless a response of positive weight lies outside
    /// `[2⁻¹²⁸, 2¹²⁸]`; then the middle of the exponents, or under Gaussian and Identity, which reads no small
    /// response's inverse or logarithm, the largest. Quasi-Poisson starts at the response and `0.1`, and a Tweedie below
    /// power two at `0.1` for a zero, which is too far from very small responses: units in which every one is below
    /// `2⁻³⁰`, under the identity link `2⁻⁵⁶`, are left too. Only a family whose variance is a power of the mean and
    /// whose dispersion is estimated has such units. Gamma with the log link reads the response over its mean, and
    /// needs them only below `2⁻¹⁰¹⁰`. The offset is in the linear predictor's units and limits `k` to what leaves it a float.
    let private unitExponent (family: GlmFamily) (link: GlmLink) (y: float[]) (w: float[]) (o: float[]) : int =
        let mutable lo, hi = System.Int32.MaxValue, System.Int32.MinValue

        for i in 0 .. y.Length - 1 do
            if w[i] > 0.0 && y[i] <> 0.0 then
                let e = Binary.exponent y[i]
                lo <- min lo e
                hi <- max hi e

        let farFromStart =
            match family with
            | GlmFamily.QuasiPoisson -> hi < (if link = GlmLink.Identity then -56 else -30)
            | GlmFamily.Tweedie p -> p < 2.0 && hi < -30
            | _ -> false

        let wanted =
            match family, link with
            | _ when hi < lo -> 0
            | GlmFamily.Gaussian, GlmLink.Identity -> if abs hi > 128 then hi else 0
            | GlmFamily.Gamma, GlmLink.Log when lo > -1010 -> 0
            | (GlmFamily.Gaussian | GlmFamily.Gamma | GlmFamily.QuasiPoisson | GlmFamily.InverseGaussian | GlmFamily.Tweedie _),
              _ ->
                if hi > 128 || lo < -128 || farFromStart then
                    // The largest stays a float.
                    max (hi - 1000) ((lo + hi) / 2)
                else
                    0
            | _ -> 0

        let largest = Binary.maxAbs o 0 o.Length

        let room =
            if largest = 0.0 then
                10000
            else
                500 - Binary.exponent largest

        let even (v: int) = v - v % 2

        match link with
        | GlmLink.Inverse -> even (min wanted room)
        | GlmLink.InverseSquare -> even (min wanted (room / 2))
        | GlmLink.Identity
        | GlmLink.Sqrt -> even (max wanted -room)
        | _ -> even wanted

    /// `ln 2`, the nearest float.
    let private ln2 = 0.6931471805599453

    /// The exponent the linear predictor, and so an offset, a coefficient and its standard error, takes when the
    /// response takes `k`: zero under the log link, which adds `k·ln 2` to the predictor instead.
    let private predictorExponent (link: GlmLink) (k: int) : int =
        match link with
        | GlmLink.Identity -> k
        | GlmLink.Inverse -> -k
        | GlmLink.InverseSquare -> -2 * k
        | GlmLink.Sqrt -> k / 2
        | _ -> 0

    /// The power of the response's units in its deviance and its dispersion, `2 − p` where the variance is `μᵖ`.
    let private deviancePower (family: GlmFamily) : float =
        match family with
        | GlmFamily.Gaussian -> 2.0
        | GlmFamily.QuasiPoisson -> 1.0
        | GlmFamily.InverseGaussian -> -1.0
        | GlmFamily.Tweedie p -> 2.0 - p
        | _ -> 0.0

    /// Standard errors times `2ᵉ`, `None` past the largest float.
    let private errorsTimes (e: int) (errors: float option list) : float option list =
        errors
        |> List.map (Option.map (fun v -> Binary.ldexp v e) >> Option.filter finite)

    /// The fit of the responses over `2ᵏ` carried back to the caller's units, each value rounded once: the variance
    /// is `μᵖ`, so the deviance and the dispersion take the units to `deviancePower`. A mean, a linear predictor or a
    /// coefficient that is no float there, where it was one in the fit's units, gives a mean out of range, and is refused
    /// at the first such row, as `firstBad` does.
    let private carriedBack
        (family: GlmFamily)
        (link: GlmLink)
        (x: Matrix)
        (k: int)
        (f: GlmFit)
        : Result<GlmFit, LinAlgError> =
        let e = predictorExponent link k

        // `v · 2ᵗ` for a `t` that a Tweedie power need not make whole.
        let times (t: float) (v: float) =
            let whole = t - t % 1.0
            Kernels.canonical (Binary.ldexp (v * Elementary.pow 2.0 (t - whole)) (int whole))

        let spread = deviancePower family * float k
        let half = 0.5 * spread - float e

        let each (g: float -> float) (v: Vector<float>) =
            Kernels.adopt (Array.map g (Vector.toArray v))

        let mapped (g: float -> float) (m: Matrix) =
            Matrix(m.Rows, m.Cols, each g m.Storage)

        let scaled (t: int) (v: float) = Binary.ldexp v t
        let coefficients = f.Coefficients |> List.map (Option.map (scaled e))
        let mu = f.Fitted |> each (scaled k)

        let eta =
            match link with
            | GlmLink.Log -> f.LinearPredictor |> each (fun v -> v + float k * ln2)
            | _ -> f.LinearPredictor |> each (scaled e)

        let lost = coefficients |> List.map (Option.exists (finite >> not)) |> List.toArray

        let outside (i: int) =
            not (finite mu[i])
            || not (finite eta[i])
            || (link <> GlmLink.Identity || positiveMean family) && mu[i] = 0.0
            || Seq.exists (fun j -> lost[j] && Matrix.item i j x <> 0.0) (seq { 0 .. x.Cols - 1 })

        match Seq.tryFind outside (seq { 0 .. x.Rows - 1 }) with
        | Some row -> Error(outOfRange family link row)
        | None ->
            let ls = f.LeastSquares

            Ok(
                GlmFit(
                    coefficients,
                    errorsTimes e f.StdErrors,
                    mu,
                    eta,
                    times spread f.Deviance,
                    f.Dispersion |> Option.map (times spread),
                    f.Iterations,
                    LeastSquaresFit(
                        coefficients,
                        ls.Kept,
                        ls.Aliased,
                        times spread ls.Rss,
                        ls.Count,
                        UpperTriangular(mapped (times half) ls.R.Matrix),
                        mapped (times -half) ls.RInverse,
                        each (times (0.5 * spread)) ls.Qty
                    ),
                    each (times (2.0 * half)) f.WorkingWeights,
                    each (scaled e) f.WorkingResiduals,
                    f.Theta,
                    f.ThetaStdError,
                    f.Alternations,
                    Some(f, e)
                )
            )

    /// The first row whose linear predictor loses its digits below `minNormal` in the caller's units (D1000026.1). There a
    /// float is within `2⁻¹⁰⁷⁵` of its value and no nearer. So may the predictor be out, and each coefficient times its cell but
    /// for one whose standard error is a million times that. The row has lost its digits where the sum of these is more than
    /// sixteen roundings, `2⁻⁴⁹`, of the terms it adds up, so a coefficient that is small beside the others passes. A Gaussian
    /// mean under the identity link has no edge at zero: there it is `2⁻³³`, ten digits, of the largest term or response
    /// of any row, and a fit of zeros to zeros passes. The links left out read a predictor's distance from zero,
    /// which loses nothing there.
    let private predictorLost
        (family: GlmFamily)
        (link: GlmLink)
        (x: Matrix)
        (y: float[])
        (o: float[])
        (f: GlmFit)
        : int option =
        let below v = abs v < minNormal
        let b = f.Coefficients |> List.map (Option.defaultValue nan) |> List.toArray
        let columns = Array.init b.Length id
        let kept = columns |> Array.filter (fun j -> finite b[j])
        let errors = List.toArray f.StdErrors

        let vague j =
            Option.forall (fun e -> e >= Binary.ldexp 1.0 -1055) errors[j]

        let small = columns |> Array.filter (fun j -> below b[j] && not (vague j))

        let sum (cell: int -> float) (first: float) (over: int[]) =
            Array.fold (fun acc j -> acc + cell j) first over

        let size i =
            sum (fun j -> abs (Matrix.item i j x * b[j])) (abs o[i]) kept

        // `2⁻¹⁰⁷⁵` over `2⁻⁴⁹`, for the predictor and for each such coefficient times its cell.
        let loss i =
            let at = Binary.ldexp 1.0 -1026
            let own = if below (Vector.item i f.LinearPredictor) then at else 0.0
            sum (fun j -> at * abs (Matrix.item i j x)) own small

        let rows = seq { 0 .. y.Length - 1 }

        match link with
        | GlmLink.Identity
        | GlmLink.Inverse
        | GlmLink.InverseSquare
        | GlmLink.Sqrt when small.Length > 0 || Array.exists below (Vector.toArray f.LinearPredictor) ->
            if family = GlmFamily.Gaussian && link = GlmLink.Identity then
                let largest = Seq.fold (fun acc i -> max acc (max (abs y[i]) (size i))) 0.0 rows
                rows |> Seq.tryFind (fun i -> largest > 0.0 && loss i > Binary.ldexp largest 16)
            else
                rows |> Seq.tryFind (fun i -> loss i > size i)
        | _ -> None

    /// The fit, with `observe iteration workingWeights` called once per iteration before its solve, in the units
    /// it is run in (`unitExponent`) — the seam `LinearAlgebraLaws` reads the working weights through.
    let internal fitObserved
        (observe: int -> float[] -> unit)
        (family: GlmFamily)
        (link: GlmLink)
        (control: GlmControl)
        (x: Matrix)
        (y: Vector<float>)
        (weights: Vector<float>)
        (offset: Vector<float>)
        : Result<GlmFit, LinAlgError> =
        let ya = Vector.toArray y
        let w = Vector.toArray weights
        let o = Vector.toArray offset

        validate family link x ya w o
        |> Result.bind (fun () ->
            match family with
            | GlmFamily.NegativeBinomial None -> fitNegativeBinomial observe link control x ya w o
            | _ ->
                let run ya o =
                    let iterate taken beta eta mu =
                        irls true taken observe family link control x ya w o beta eta mu

                    let first = start family link ya w ||> iterate 0 Array.empty

                    match family, link with
                    | (GlmFamily.Poisson | GlmFamily.QuasiPoisson), (GlmLink.Identity | GlmLink.Sqrt) ->
                        countsFit link control.MaxIter x ya w o first (fun taken beta eta ->
                            iterate taken beta eta (Array.map (inverseLink link) eta))
                    | _ -> first

                match unitExponent family link ya w o with
                | 0 -> run ya o
                | k ->
                    let e = predictorExponent link k

                    let moved v =
                        if link = GlmLink.Log then
                            v - float k * ln2
                        else
                            Binary.ldexp v -e

                    run (Array.map (fun v -> Binary.ldexp v -k) ya) (Array.map moved o)
                    |> Result.bind (carriedBack family link x k)
            |> Result.bind (fun f ->
                match predictorLost family link x ya o f with
                | Some row -> Error(outOfRange family link row)
                | None -> Ok f))

    /// The generalised linear model of `y` on the columns of `x` under `family` and `link`, with prior
    /// `weights` and an `offset` added to the linear predictor (Phase 595, D49 items 14 to 19; Phase
    /// 598, D57; Phase 600, D58).
    ///
    /// `Gaussian` under `Identity` is one weighted least-squares solve of `y − offset` — the same fold as
    /// `QRAccumulator.addRows` into an empty accumulator and `LeastSquares.ofAccumulator`, byte for byte
    /// — and reports one iteration. Every other admitted pair (`admitted`) iterates from `η₀ = g(μ₀)`
    /// (`μ₀` per family: `y + 0.1` for Poisson, `(w·y + 0.5)/(w + 1)` for the binomials, `y` with `1/6`
    /// for a zero under the negative binomial, or `2⁻⁴⁰` of the largest count where that is more, `y` with
    /// `0.1` for a zero under Tweedie, `y` otherwise), solving for `z = (η − offset) + (y − μ)/(dμ/dη)`
    /// under working weights `w·(dμ/dη)²/V(μ)`. Each halves a step at most ten times on a mean out of range
    /// or a deviance rise (`(dev − dev_prev) / (|dev| + c) ≥ tol`, from the second iteration, with `c = 0.1`,
    /// or `200·Σ w·y²/V(y)` where that is less).
    ///
    /// It stops when `|dev − dev_prev| / (|dev| + 0.1) < tol` and the last step was short and began near the
    /// estimate (D1000022.1): both it and the Newton step from where it began within 0.2 of a standard error,
    /// every combination of the coefficients counted; or, whatever the standard error, a step of at most
    /// sixteen roundings of the linear predictor. Either way the likelihood must curve down there: a saddle
    /// is no answer. Under the log link no fitted `η` may still move by one half or more; under Gaussian and
    /// `Inverse` by two fifths of itself; and a zero count whose mean the last step still raised counts as
    /// moving. A column the last solve aliased must be one the design itself does. A small
    /// change of deviance alone does not stop it: at large counts, and along a direction in which the
    /// likelihood is nearly flat, it comes long before the estimate. The negative binomial
    /// under the log link then solves once more, with the observed information of the rows below their
    /// counts, and halves that step at most nine times. `NegativeBinomial None` alternates with θ (D58
    /// item 8).
    ///
    /// Poisson and quasi-Poisson under `Identity` and `Sqrt` start a second time where that iteration refuses the fit
    /// (D1000027.1): at the maximum of the likelihood, which an interior path finds with no valid start, and whose steps
    /// count as iterations. Under `Identity` with a response of zero an answer is held to that maximum too, its standard errors with it. A maximum at
    /// which such a row's mean is zero is on the edge of the range, and no estimate: `MeanOutOfRange`, the row named.
    ///
    /// The units of the response do not change the answer (D1000026.1). Where the variance is a power of the
    /// mean and the dispersion is estimated, a response outside `[2⁻¹²⁸, 2¹²⁸]` is fitted over a power of two, some
    /// small ones sooner, and the answer carried back. Where a float does not hold the means, the linear predictor
    /// or the coefficients the fit is refused (below). A standard error past the largest float is `None`; a
    /// deviance, dispersion, working weight, residual or least-squares member is its nearest float, so infinity or
    /// zero where its own value is outside the range. Poisson, the binomials and the negative binomial have no
    /// units, and are fitted as they stand.
    ///
    /// Refused before any iteration, each naming the first offending row: a shape mismatch, a pairing
    /// not admitted (`UnsupportedModel`), a Tweedie power strictly between zero and one or not finite
    /// (`InvalidPower`), a θ not finite and positive (`InvalidTheta`), a negative or non-finite weight
    /// (`InvalidWeight`), a response outside the pair (`InvalidResponse`), a non-finite design cell
    /// (`NotFinite (row, column)`) or offset (`NotFinite (row, cols x)`). Refused while iterating: a
    /// mean no halving brings into range, a maximum with a mean of zero, or an estimate whose mean, linear predictor or coefficient is no float,
    /// or below the least normal one has lost the digits of a row's predictor, and so gives none in range
    /// (`Separation` under the log link, its overflow; `MeanOutOfRange` otherwise), a binomial fitted probability within `2⁻²⁰` of zero or one where the iteration ends
    /// (`Separation`), a deviance no halving brings down, a negative binomial's zero count whose mean no
    /// halving brings back from an overshoot, or no stop by `MaxIter` (`NotConverged`, naming the
    /// iteration), which is also how a fit with no finite estimate ends, and a θ that does not converge (`ThetaNotConverged`).
    let fit
        (family: GlmFamily)
        (link: GlmLink)
        (control: GlmControl)
        (x: Matrix)
        (y: Vector<float>)
        (weights: Vector<float>)
        (offset: Vector<float>)
        : Result<GlmFit, LinAlgError> =
        fitObserved (fun _ _ -> ()) family link control x y weights offset

    /// The deviance of the null model (R's `glm.fit`): without an intercept the mean is `g⁻¹(offset)`;
    /// with one, the intercept-only model with the same offset — under the identity link its closed form,
    /// `μᵢ = m + offsetᵢ` with `m = Σw(y − offset) / Σw`; under any other link with every offset zero the
    /// weighted mean `Σwy / Σw`, and with an offset the model fitted by `fit`, whose refusals it shares.
    /// Each sum is folded in row order; the deviance over the rows of positive weight. An estimated
    /// negative binomial has no null model of its own: pass the fit's `Theta` (`NegativeBinomial None`
    /// is refused as `InvalidTheta NaN`).
    let nullDeviance
        (family: GlmFamily)
        (link: GlmLink)
        (control: GlmControl)
        (intercept: bool)
        (y: Vector<float>)
        (weights: Vector<float>)
        (offset: Vector<float>)
        : Result<float, LinAlgError> =
        let n = y.Length
        let ones = Matrix.init n 1 (fun _ _ -> 1.0)
        let ya = Vector.toArray y
        let w = Vector.toArray weights
        let o = Vector.toArray offset

        match family with
        | GlmFamily.NegativeBinomial None -> Error(LinAlgError.InvalidTheta nan)
        | _ ->
            validate family link ones ya w o
            |> Result.bind (fun () ->
                let devOf (eta: float[]) (mu: float[]) =
                    match firstBad family link ya w eta mu with
                    | Some r -> Error(outOfRange family link r)
                    | None -> Ok(Kernels.canonical (deviance family ya w mu))

                // `Σw(y − offset) / Σw`, each sum a fold in row order.
                let weightedMean () =
                    let mutable sw = 0.0
                    let mutable swy = 0.0

                    for i in 0 .. n - 1 do
                        sw <- sw + w[i]
                        swy <- swy + w[i] * (ya[i] - o[i])

                    swy / sw

                if not intercept then
                    devOf o (o |> Array.map (inverseLink link))
                else
                    match link with
                    | GlmLink.Identity ->
                        let m = weightedMean ()
                        let mu = o |> Array.map (fun v -> m + v)
                        devOf mu mu
                    | _ when o |> Array.forall (fun v -> v = 0.0) ->
                        let m = weightedMean ()
                        devOf (Array.create n (linkFunction link m)) (Array.create n m)
                    | _ ->
                        fit family link control ones y weights offset
                        |> Result.map (fun f -> f.Deviance))

    /// The heteroskedasticity-consistent standard errors of `fit` (Phase 598, DECISIONS.md D57): the
    /// sandwich `LeastSquares.robustStandardErrors` forms over the final iteration's `R`, with the
    /// scores stated in the fit's working weights and working residuals — R's `sandwich::vcovHC` on a
    /// `glm`, which is free of the dispersion. `x` is the design `fit` was fitted on; refused as
    /// `robustStandardErrors` refuses.
    let robustStandardErrors
        (variant: RobustVariant)
        (x: Matrix)
        (fit: GlmFit)
        : Result<float option list, LinAlgError> =
        // From the units the fit was run in, where its weights and residuals are floats.
        let f, e = fit.Scaled |> Option.defaultValue (fit, 0)

        LeastSquares.robustStandardErrors variant x f.WorkingWeights f.WorkingResiduals f.LeastSquares
        |> Result.map (errorsTimes e)
