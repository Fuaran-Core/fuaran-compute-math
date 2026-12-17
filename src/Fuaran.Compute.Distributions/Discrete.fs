namespace Fuaran.Compute.Distributions

open System
open Fuaran.Compute.Solvers
open Fuaran.Compute.Elementary

// ============================================================================
//  Phase 629 — a discrete distribution as a value (D629.1): a closed union of
//  six families over the integers, constructors that refuse an invalid
//  parameter by name, and one set of operations over every case: the log-mass
//  and the mass, the distribution function, the survival function, the
//  quantile, four moments and seeded draws.
//
//  Every operation is `+ − × ÷`, comparisons, the correctly rounded square root
//  and the pinned functions of Fuaran.Compute.Elementary, in one order. No
//  special function and no loop is written here: the binomial and negative
//  binomial tails are the incomplete beta function and its complement, the
//  Poisson's the incomplete gamma functions, every quantile is the solvers'
//  `Root.integerSearch`, and the hypergeometric tail is a sum run by
//  `Damped.iterate` under a stopping rule stated in bits.
//
//  FSharp.Core, the solvers and Elementary only; Fable-clean.
// ============================================================================

/// A discrete distribution over the integers, as data: one case a family, carrying its parameters
/// (D629.1 item 1). The set is closed, as `Continuous` is. A value built by a constructor of the
/// `Discrete` module is valid; one built from a case directly is held to the same rule by
/// `Discrete.validate`, and every operation answers NaN over a value the rule refuses.
[<RequireQualifiedAccess>]
type Discrete =
    /// One trial that succeeds with probability `p`: one with probability `p`, zero otherwise.
    | Bernoulli of p: float
    /// The successes in `n` independent trials, each succeeding with probability `p`.
    | Binomial of n: int * p: float
    /// The Poisson distribution with this rate, its mean, above zero.
    | Poisson of rate: float
    /// The failures before the `r`-th success in trials that each succeed with probability `p`;
    /// `r` is above zero and need not be an integer, and `p` is in `(0, 1]`.
    | NegativeBinomial of r: float * p: float
    /// The failures before the first success in trials that each succeed with probability `p`, in
    /// `(0, 1]`.
    | Geometric of p: float
    /// The successes in `draws` drawn without replacement from a population of `population`, of which
    /// `successes` are successes.
    | Hypergeometric of population: int * successes: int * draws: int

/// The constructors of a `Discrete` value and the operations over one (Phase 629, D629.1).
///
/// Every operation answers NaN for a value `validate` refuses. Outside the family's support the mass
/// is zero (its logarithm `−∞`), the distribution function is zero below and one above, and the
/// survival function the reverse. A quantile is an integer held in a float: NaN for a probability
/// outside `[0, 1]`, and `+∞` at one where the support has no upper end. A moment that does not
/// exist (the skewness and kurtosis of a distribution with no spread) is NaN.
[<RequireQualifiedAccess>]
module Discrete =

    open Kernel

    let private nan = Double.NaN
    let private inf = Double.PositiveInfinity
    let private negInf = Double.NegativeInfinity

    /// A success probability a waiting-time family admits: in `(0, 1]`.
    let private successProbability (p: float) : ParameterError option =
        Check.probability "p" p
        |> Option.orElse (
            if p = 0.0 then
                Some(ParameterError.NotPositive("p", p))
            else
                None
        )

    /// The named refusal of a value's parameters, or `None` for a value its family admits.
    let private refusal (d: Discrete) : ParameterError option =
        match d with
        | Discrete.Bernoulli p -> Check.probability "p" p
        | Discrete.Binomial(n, p) -> Check.count "n" n |> Option.orElse (Check.probability "p" p)
        | Discrete.Poisson rate -> Check.positive "rate" rate
        | Discrete.NegativeBinomial(r, p) -> Check.positive "r" r |> Option.orElse (successProbability p)
        | Discrete.Geometric p -> successProbability p
        | Discrete.Hypergeometric(population, successes, draws) ->
            Check.count "population" population
            |> Option.orElse (Check.count "successes" successes)
            |> Option.orElse (Check.count "draws" draws)
            |> Option.orElse (
                if successes > population then
                    Some(ParameterError.ExceedsPopulation("successes", successes, population))
                elif draws > population then
                    Some(ParameterError.ExceedsPopulation("draws", draws, population))
                else
                    None
            )

    /// The value itself where its family admits its parameters, else the refusal by name: what a
    /// constructor answers, over a value built from a case directly (one read from data, say).
    let validate (d: Discrete) : Result<Discrete, ParameterError> =
        match refusal d with
        | None -> Ok d
        | Some why -> Error why

    // ---- the constructors ---------------------------------------------------------------------------

    /// One trial that succeeds with probability `p`. Refused: a `p` that is not finite or is outside
    /// `[0, 1]`.
    let bernoulli (p: float) : Result<Discrete, ParameterError> = validate (Discrete.Bernoulli p)

    /// The successes in `n` trials of success probability `p`. Refused: a negative `n`, a `p` that is
    /// not finite or is outside `[0, 1]`.
    let binomial (n: int) (p: float) : Result<Discrete, ParameterError> = validate (Discrete.Binomial(n, p))

    /// The Poisson distribution with this rate. Refused: a rate that is not finite or not above zero.
    let poisson (rate: float) : Result<Discrete, ParameterError> = validate (Discrete.Poisson rate)

    /// The negative binomial distribution by its failure count: the failures before the `r`-th success
    /// at success probability `p`. Refused: an `r` that is not finite or not above zero, a `p` that is
    /// not finite, is outside `[0, 1]` or is zero.
    let negativeBinomial (r: float) (p: float) : Result<Discrete, ParameterError> =
        validate (Discrete.NegativeBinomial(r, p))

    /// The negative binomial distribution by its mean and its dispersion parameter `theta`, as a
    /// count regression states it: the variance is `mean + mean² / theta`. It is the value
    /// `NegativeBinomial (theta, theta / (theta + mean))`. Refused: a mean that is not finite or is
    /// negative, a `theta` that is not finite or not above zero, and a mean so far above `theta` that
    /// the success probability is not above zero.
    let negativeBinomialOfMean (mean: float) (theta: float) : Result<Discrete, ParameterError> =
        match Check.notNegative "mean" mean |> Option.orElse (Check.positive "theta" theta) with
        | Some why -> Error why
        | None -> validate (Discrete.NegativeBinomial(theta, theta / (theta + mean)))

    /// The failures before the first success at success probability `p`. Refused: a `p` that is not
    /// finite, is outside `[0, 1]` or is zero.
    let geometric (p: float) : Result<Discrete, ParameterError> = validate (Discrete.Geometric p)

    /// The successes in `draws` drawn without replacement from `population`, `successes` of which are
    /// successes. Refused: a negative count, and a `successes` or `draws` above `population`.
    let hypergeometric (population: int) (successes: int) (draws: int) : Result<Discrete, ParameterError> =
        validate (Discrete.Hypergeometric(population, successes, draws))

    // ---- the log-masses -----------------------------------------------------------------------------

    let private bernoulliLogPmf (p: float) (k: int) : float =
        if k = 0 then ln1p -p
        elif k = 1 then Elementary.ln p
        else negInf

    /// The binomial mass at `k` successes and `n − k` failures, by `Kernel.binomialLog` (D629.1
    /// item 5).
    let private binomialLogPmf (n: int) (p: float) (k: int) : float =
        if k < 0 || k > n then
            negInf
        else
            binomialLog (float k) (float n - float k) p (1.0 - p)

    /// The Poisson mass at `k`, by `Kernel.poissonLog`.
    let private poissonLogPmf (rate: float) (k: int) : float =
        if k < 0 then negInf else poissonLog (float k) rate

    /// `ln (Γ(k + r) / (k! Γ(r)) p^r (1 − p)^k)`: the binomial mass at `r` successes and `k`
    /// failures, a real number of successes, times `r / (r + k)`.
    let private negativeBinomialLogPmf (r: float) (p: float) (k: int) : float =
        if k < 0 then
            negInf
        else
            let fk = float k
            binomialLog r fk p (1.0 - p) + Elementary.ln (r / (r + fk))

    /// `ln p + k ln (1 − p)`.
    let private geometricLogPmf (p: float) (k: int) : float =
        if k < 0 then
            negInf
        elif p = 1.0 then
            if k = 0 then 0.0 else negInf
        else
            Elementary.ln p + float k * ln1p -p

    /// The least value a hypergeometric variable takes: `max (0, draws − (population − successes))`.
    let private hypergeometricLow (population: int) (successes: int) (draws: int) : int =
        let spare = draws - (population - successes)
        if spare > 0 then spare else 0

    /// The greatest: `min (draws, successes)`.
    let private hypergeometricHigh (successes: int) (draws: int) : int =
        if draws < successes then draws else successes

    /// `ln (C(K, k) C(N − K, n − k) / C(N, n))` as three binomial masses of one success probability
    /// `n / N` (`Kernel.binomialLog`): the mass at `k` of `K` trials, times the mass at `n − k` of
    /// `N − K`, over the mass at `n` of `N`. The powers of the probability cancel and no logarithm of
    /// a factorial is formed, so a population of thousands keeps the answer's last places.
    let private hypergeometricLogPmf (population: int) (successes: int) (draws: int) (k: int) : float =
        if
            k < hypergeometricLow population successes draws
            || k > hypergeometricHigh successes draws
        then
            negInf
        else
            let fN = float population
            let fK = float successes
            let fn = float draws
            let fk = float k
            let p = fn / fN
            let q = (fN - fn) / fN

            binomialLog fk (fK - fk) p q + binomialLog (fn - fk) (fN - fK - (fn - fk)) p q
            - binomialLog fn (fN - fn) p q

    /// The logarithm of the mass at `k`. `−∞` outside the support.
    let logPmf (d: Discrete) (k: int) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Discrete.Bernoulli p -> bernoulliLogPmf p k
            | Discrete.Binomial(n, p) -> binomialLogPmf n p k
            | Discrete.Poisson rate -> poissonLogPmf rate k
            | Discrete.NegativeBinomial(r, p) -> negativeBinomialLogPmf r p k
            | Discrete.Geometric p -> geometricLogPmf p k
            | Discrete.Hypergeometric(population, successes, draws) -> hypergeometricLogPmf population successes draws k

    /// The mass at `k`: the pinned exponential of `logPmf`, taken once, so a tail's mass does not
    /// underflow before it is formed. The Bernoulli's two masses are `1 − p` and `p` themselves.
    let pmf (d: Discrete) (k: int) : float =
        match d with
        | Discrete.Bernoulli p when Option.isNone (refusal d) ->
            if k = 0 then 1.0 - p
            elif k = 1 then p
            else 0.0
        | _ -> Elementary.exp (logPmf d k)

    // ---- the hypergeometric tails -------------------------------------------------------------------

    /// A tail sum in progress: the point last added, its mass, and the sum.
    [<Struct>]
    type private Tail = { At: int; Term: float; Sum: float }

    /// The rule a tail sum runs under, stated in bits: it stops when adding a term left the sum's bits
    /// as they were (an absolute step of exactly zero). The cap is never the reason it stops: a term
    /// past the end of the support is zero.
    let private summed: StoppingRule =
        StoppingRule.create 2147483647 (StoppingTest.AbsoluteStep 0.0)

    /// The sum from `start` on, each further term by `next`, run by `Damped.iterate`: the objective
    /// is the negated sum, which never rises, nothing is halved, and the rule is `summed`.
    let private tail (next: Tail -> Tail) (start: Tail) : float =
        let problem: DampedProblem<Tail, unit> =
            { Step = fun s -> Ok(next s)
              Inadmissible = fun _ -> None
              Objective = fun s -> -s.Sum
              Midpoint = fun _ candidate -> candidate
              Halvings = 0
              Seeded = false }

        match Damped.iterate summed problem start with
        | Ok at -> at.State.Sum
        | Error _ -> nan

    /// `P(X ≤ k)` for a `k` inside the support, summed downwards from `k`: the mass at `k` is the
    /// exponential of its logarithm, and each mass below it is the one above times the exact ratio
    /// `j (N − K − n + j) / ((K − j + 1) (n − j + 1))`, formed in that order.
    let private hypergeometricLower (population: int) (successes: int) (draws: int) (k: int) : float =
        let low = hypergeometricLow population successes draws
        let fN = float population
        let fK = float successes
        let fn = float draws
        let first = Elementary.exp (hypergeometricLogPmf population successes draws k)

        let next (s: Tail) : Tail =
            let fj = float s.At

            let term =
                if s.At - 1 < low then
                    0.0
                else
                    s.Term * (fj * (fN - fK - fn + fj)) / ((fK - fj + 1.0) * (fn - fj + 1.0))

            { At = s.At - 1
              Term = term
              Sum = s.Sum + term }

        tail next { At = k; Term = first; Sum = first }

    /// `P(X > k)` for a `k` inside the support and below its upper end, summed upwards from `k + 1`,
    /// each mass the one below it times `(K − j) (n − j) / ((j + 1) (N − K − n + j + 1))`.
    let private hypergeometricUpper (population: int) (successes: int) (draws: int) (k: int) : float =
        let high = hypergeometricHigh successes draws
        let fN = float population
        let fK = float successes
        let fn = float draws

        let first = Elementary.exp (hypergeometricLogPmf population successes draws (k + 1))

        let next (s: Tail) : Tail =
            let fj = float s.At

            let term =
                if s.At + 1 > high then
                    0.0
                else
                    s.Term * ((fK - fj) * (fn - fj)) / ((fj + 1.0) * (fN - fK - fn + fj + 1.0))

            { At = s.At + 1
              Term = term
              Sum = s.Sum + term }

        tail
            next
            { At = k + 1
              Term = first
              Sum = first }

    /// Whether `k` is below the mean `n K / N`: the side whose tail is summed directly. The other is
    /// one minus it, so each tail is formed where it is the small one.
    let private belowMean (population: int) (successes: int) (draws: int) (k: int) : bool =
        float k < float draws * float successes / float population

    // ---- the distribution function and its complement -----------------------------------------------

    /// `P(X ≤ k)`.
    ///
    ///   - Binomial: `Special.regularizedBetaComplement (k + 1) (n − k) p`.
    ///   - Poisson: `Special.regularizedGammaQ (k + 1) rate`.
    ///   - Negative binomial: `Special.regularizedBeta r (k + 1) p`.
    ///   - Geometric: `−expm1 ((k + 1) ln1p (−p))`.
    ///   - Hypergeometric: below the mean, the masses summed downwards from `k` until a term leaves
    ///     the sum's bits unchanged; from the mean, one minus the upper tail summed the same way.
    ///
    /// NaN where the special function answers NaN. For the Poisson that is beyond a rate of about
    /// `8.12 × 10⁷`, at a `k` just below the rate, where the incomplete gamma function's series has not
    /// settled in 65536 terms: measured, every `k` is answered up to a rate of `8.12 × 10⁷`, and some
    /// `k` answers NaN from about `8.1209 × 10⁷` (an integer rate from about `8.1211 × 10⁷`), the
    /// stretch of such `k` widening as the rate grows. A bound found by measurement, not a proved one.
    let cdf (d: Discrete) (k: int) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Discrete.Bernoulli p ->
                if k < 0 then 0.0
                elif k = 0 then 1.0 - p
                else 1.0
            | Discrete.Binomial(n, p) ->
                if k < 0 then
                    0.0
                elif k >= n then
                    1.0
                else
                    Special.regularizedBetaComplement (float k + 1.0) (float n - float k) p
            | Discrete.Poisson rate ->
                if k < 0 then
                    0.0
                else
                    Special.regularizedGammaQ (float k + 1.0) rate
            | Discrete.NegativeBinomial(r, p) ->
                if k < 0 then
                    0.0
                else
                    Special.regularizedBeta r (float k + 1.0) p
            | Discrete.Geometric p -> if k < 0 then 0.0 else -(expm1 ((float k + 1.0) * ln1p -p))
            | Discrete.Hypergeometric(population, successes, draws) ->
                if k < hypergeometricLow population successes draws then
                    0.0
                elif k >= hypergeometricHigh successes draws then
                    1.0
                elif belowMean population successes draws k then
                    hypergeometricLower population successes draws k
                else
                    1.0 - hypergeometricUpper population successes draws k

    /// `P(X > k)`, the survival function, computed from the complementary kernel and never as one
    /// minus `cdf` where it is the small one: `Special.regularizedBeta (k + 1) (n − k) p` for the
    /// binomial, `Special.regularizedGammaP (k + 1) rate` for the Poisson,
    /// `Special.regularizedBetaComplement r (k + 1) p` for the negative binomial, the power
    /// `exp ((k + 1) ln1p (−p))` for the geometric, and the hypergeometric's upper tail summed
    /// upwards from the mean on. NaN where `cdf` is, the Poisson beyond a rate of about `8.12 × 10⁷`.
    let sf (d: Discrete) (k: int) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Discrete.Bernoulli p ->
                if k < 0 then 1.0
                elif k = 0 then p
                else 0.0
            | Discrete.Binomial(n, p) ->
                if k < 0 then
                    1.0
                elif k >= n then
                    0.0
                else
                    Special.regularizedBeta (float k + 1.0) (float n - float k) p
            | Discrete.Poisson rate ->
                if k < 0 then
                    1.0
                else
                    Special.regularizedGammaP (float k + 1.0) rate
            | Discrete.NegativeBinomial(r, p) ->
                if k < 0 then
                    1.0
                else
                    Special.regularizedBetaComplement r (float k + 1.0) p
            | Discrete.Geometric p ->
                if k < 0 then
                    1.0
                else
                    Elementary.exp ((float k + 1.0) * ln1p -p)
            | Discrete.Hypergeometric(population, successes, draws) ->
                if k < hypergeometricLow population successes draws then
                    1.0
                elif k >= hypergeometricHigh successes draws then
                    0.0
                elif belowMean population successes draws k then
                    1.0 - hypergeometricLower population successes draws k
                else
                    hypergeometricUpper population successes draws k

    // ---- the quantile -------------------------------------------------------------------------------

    /// The smallest `k` in `[low, high]` with `P(X ≤ k) ≥ p`, by `Root.integerSearch`. Up to one half
    /// the search reads `cdf`; above it, where `1 − p` is exact, it reads the survival function and
    /// finds the smallest `k` with `P(X > k) ≤ 1 − p`, so an upper quantile is decided on the tail
    /// that is small. NaN where the search refuses its bracket, and NaN where the function it reads
    /// answers NaN at any point the search reads: `Root.integerSearch` takes a NaN for a value below
    /// the target and moves on, so the point it would then answer is not a quantile.
    let private search (d: Discrete) (p: float) (low: int) (high: int) : float =
        let unanswered = ref false

        let read (f: int -> float) (k: int) : float =
            let v = f k

            if Double.IsNaN v then
                unanswered.Value <- true

            v

        let solved: Result<Stopped<int>, SolverError<int, unit>> =
            if p <= 0.5 then
                Root.integerSearch (read (cdf d)) p low high
            else
                Root.integerSearch (read (fun k -> -(sf d k))) (-(1.0 - p)) low high

        match solved with
        | Ok at when not unanswered.Value -> float at.State
        | _ -> nan

    /// `−ln` of the tail a quantile's bracket must leave above it: `ln 2` up to one half, and
    /// `−ln (1 − p)` above.
    let private tailLog (p: float) : float =
        if p <= 0.5 then ln2 else -(Elementary.ln (1.0 - p))

    /// The search over a support with no upper end, from zero to `bound`, a point the tail beyond
    /// which is at most `1 − p`. NaN where the bound is not below `2³¹ − 1`.
    let private unbounded (d: Discrete) (p: float) (bound: float) : float =
        if not (bound < 2147483647.0) then
            nan
        else
            search d p 0 (int bound)

    /// A point the negative binomial's tail beyond which is at most `e⁻ᴸ`:
    /// `2 (r ln (1 + √(1 − p)) + L) / (−ln (1 − p)) + 2`, from Markov's inequality on
    /// `(1 − p)^(−X/2)`, whose mean is `(1 + √(1 − p))^r`.
    let private negativeBinomialBound (r: float) (p: float) (l: float) : float =
        2.0 * (r * ln1p (sqrt (1.0 - p)) + l) / (-(ln1p -p)) + 2.0

    /// The smallest `k` with `P(X ≤ k) ≥ p`: `Root.integerSearch` over the support, on the survival
    /// function where `p` is above one half.
    ///
    ///   - Binomial and hypergeometric: the support is the bracket.
    ///   - Poisson: from zero to `rate + √(2 rate L) + L + 2`, the tail beyond which is at most
    ///     `e⁻ᴸ` (Bernstein's inequality), `L` being `ln 2` up to one half and `−ln (1 − p)` above.
    ///   - Negative binomial and geometric: from zero to `negativeBinomialBound`.
    ///
    /// The least point of the support at `p = 0`. `+∞` at `p = 1` for the Poisson, and for a negative
    /// binomial or geometric distribution whose `p` is below one. NaN for a `p` outside `[0, 1]`,
    /// where the bracket's upper end is not below `2³¹ − 1`, and where `cdf` or `sf` answers NaN at any
    /// `k` the search reads: never a number read past a NaN. For the Poisson that is beyond a rate of
    /// about `8.12 × 10⁷` (measured: the median is answered at `8.12 × 10⁷` and NaN from about
    /// `8.1211 × 10⁷`; a tail level is answered further, and by `10⁹` every level answers NaN). A
    /// bound found by measurement, not a proved one.
    let quantile (d: Discrete) (p: float) : float =
        if notProbability p || Option.isSome (refusal d) then
            nan
        else
            match d with
            | Discrete.Bernoulli success -> if p <= 1.0 - success then 0.0 else 1.0
            | Discrete.Binomial(n, _) -> search d p 0 n
            | Discrete.Poisson rate ->
                if p = 1.0 then
                    inf
                else
                    let l = tailLog p
                    unbounded d p (rate + sqrt (2.0 * rate * l) + l + 2.0)
            | Discrete.NegativeBinomial(r, success) ->
                if success = 1.0 then
                    0.0
                elif p = 1.0 then
                    inf
                else
                    unbounded d p (negativeBinomialBound r success (tailLog p))
            | Discrete.Geometric success ->
                if success = 1.0 then
                    0.0
                elif p = 1.0 then
                    inf
                else
                    unbounded d p (negativeBinomialBound 1.0 success (tailLog p))
            | Discrete.Hypergeometric(population, successes, draws) ->
                search d p (hypergeometricLow population successes draws) (hypergeometricHigh successes draws)

    // ---- the moments --------------------------------------------------------------------------------

    /// The mean.
    let mean (d: Discrete) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Discrete.Bernoulli p -> p
            | Discrete.Binomial(n, p) -> float n * p
            | Discrete.Poisson rate -> rate
            | Discrete.NegativeBinomial(r, p) -> r * (1.0 - p) / p
            | Discrete.Geometric p -> (1.0 - p) / p
            | Discrete.Hypergeometric(population, successes, draws) ->
                if population = 0 then
                    0.0
                else
                    float draws * float successes / float population

    /// The variance.
    let variance (d: Discrete) : float =
        if Option.isSome (refusal d) then
            nan
        else
            match d with
            | Discrete.Bernoulli p -> p * (1.0 - p)
            | Discrete.Binomial(n, p) -> float n * p * (1.0 - p)
            | Discrete.Poisson rate -> rate
            | Discrete.NegativeBinomial(r, p) -> r * (1.0 - p) / (p * p)
            | Discrete.Geometric p -> (1.0 - p) / (p * p)
            | Discrete.Hypergeometric(population, successes, draws) ->
                if population < 2 then
                    0.0
                else
                    let fN = float population
                    let fK = float successes
                    let fn = float draws
                    fn * fK * (fN - fK) * (fN - fn) / (fN * fN * (fN - 1.0))

    /// The skewness of a variable taking two adjacent values with variance `v`, the upper with
    /// probability `p`.
    let private twoPointSkewness (p: float) (v: float) : float = (1.0 - 2.0 * p) / sqrt v

    /// Its excess kurtosis.
    let private twoPointKurtosis (v: float) : float = (1.0 - 6.0 * v) / v

    /// The skewness. NaN where the variance is zero.
    let skewness (d: Discrete) : float =
        let v = variance d

        if not (v > 0.0) then
            nan
        else
            match d with
            | Discrete.Bernoulli p -> twoPointSkewness p v
            | Discrete.Binomial(_, p) -> (1.0 - 2.0 * p) / sqrt v
            | Discrete.Poisson rate -> 1.0 / sqrt rate
            | Discrete.NegativeBinomial(r, p) -> (2.0 - p) / sqrt (r * (1.0 - p))
            | Discrete.Geometric p -> (2.0 - p) / sqrt (1.0 - p)
            | Discrete.Hypergeometric(population, successes, draws) ->
                let low = hypergeometricLow population successes draws

                if hypergeometricHigh successes draws - low = 1 then
                    twoPointSkewness (mean d - float low) v
                else
                    let fN = float population
                    let fK = float successes
                    let fn = float draws

                    (fN - 2.0 * fK) * sqrt (fN - 1.0) * (fN - 2.0 * fn)
                    / (sqrt (fn * fK * (fN - fK) * (fN - fn)) * (fN - 2.0))

    /// The excess kurtosis. NaN where the variance is zero.
    let excessKurtosis (d: Discrete) : float =
        let v = variance d

        if not (v > 0.0) then
            nan
        else
            match d with
            | Discrete.Bernoulli _ -> twoPointKurtosis v
            | Discrete.Binomial(_, p) -> (1.0 - 6.0 * p * (1.0 - p)) / v
            | Discrete.Poisson rate -> 1.0 / rate
            | Discrete.NegativeBinomial(r, p) -> 6.0 / r + p * p / (r * (1.0 - p))
            | Discrete.Geometric p -> 6.0 + p * p / (1.0 - p)
            | Discrete.Hypergeometric(population, successes, draws) ->
                if
                    hypergeometricHigh successes draws
                    - hypergeometricLow population successes draws = 1
                then
                    twoPointKurtosis v
                else
                    let fN = float population
                    let fK = float successes
                    let fn = float draws
                    let spread = fn * fK * (fN - fK) * (fN - fn)

                    ((fN - 1.0)
                     * fN
                     * fN
                     * (fN * (fN + 1.0) - 6.0 * fK * (fN - fK) - 6.0 * fn * (fN - fn))
                     + 6.0 * spread * (5.0 * fN - 6.0))
                    / (spread * (fN - 2.0) * (fN - 3.0))

    // ---- seeded draws -------------------------------------------------------------------------------

    /// One draw: the quantile at the next uniform of `stream`, one uniform a draw, a draw of zero read
    /// as `2⁻⁵⁴` (D629.1 item 8). The stream is advanced by one step. `−1`, which no family here
    /// takes, where the quantile is NaN: a value `validate` refuses, a quantile beyond the 32-bit
    /// integers, or a distribution function that answers NaN where the search reads it.
    let sample (d: Discrete) (stream: Rng.Stream) : int =
        let k = quantile d (openUniform stream)
        if k = k then int k else -1

    /// `n` draws, in order, each as `sample`. A negative `n` is refused.
    let sampleN (d: Discrete) (stream: Rng.Stream) (n: int) : int[] =
        if n < 0 then
            invalidArg "n" "Discrete.sampleN: n is not negative"

        Array.init n (fun _ -> sample d stream)
