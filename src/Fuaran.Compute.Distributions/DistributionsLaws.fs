namespace Fuaran.Compute.Distributions

open System
open Fuaran.Compute.Elementary

/// The laws the pinned distributions are held to, on whichever host runs them (Phase 618,
/// DECISIONS.md D79; the distributions as values since Phase 629, D629.1, the ten laws that follow
/// the first five): every row of the special-value table answered as stated, the normal pair the
/// elementary package's own bit for bit, each quantile inverted by its distribution function, the
/// identity between the F distribution with one numerator degree of freedom and the square of a t,
/// the t's symmetry, and no distribution function falling as its argument rises.
///
/// Every input is drawn by a pinned generator whose every step is an exact float operation, so a seed
/// draws the same numbers on every host, and running the laws under Fable runs them over the same
/// numbers as on .NET. The generator is the one `ElementaryLaws` draws with. A law answers `Ok ()`
/// when it held at every iteration, else the first failure with its iteration. Each bound is stated
/// on its law in units of `u = 2⁻⁵³`; they are bounds over the drawn ranges (parameters from one
/// quarter to five hundred and twelve), and the accuracy against the reference is the vectors' to
/// hold.
[<RequireQualifiedAccess>]
module DistributionsLaws =

    /// The unit roundoff of binary64, `2⁻⁵³`.
    let private u: float = 1.0 / 9007199254740992.0

    let private bits (x: float) : int64 = BitConverter.DoubleToInt64Bits x

    /// The pinned generator: Park and Miller's minimal standard, run in float arithmetic. Every
    /// intermediate is an integer below `2⁵³`, so each step is exact on every host.
    type private Draw(seed: int) =
        let mutable state =
            ((float seed % 2147483646.0) + 2147483646.0) % 2147483646.0 + 1.0

        member _.Next() : float =
            state <- (state * 48271.0) % 2147483647.0
            state

        /// An integer in `lo .. hi`.
        member this.Int (lo: int) (hi: int) : int =
            lo + int (this.Next() % float (hi - lo + 1))

        /// A float in `(−1, 1)`.
        member this.Unit() : float =
            2.0 * (this.Next() / 2147483647.0) - 1.0

    /// `2ᵏ`, by exact doublings or halvings — no host `pow` is read.
    let private pow2 (k: int) : float =
        let mutable p = 1.0

        for _ in 1 .. abs k do
            p <- if k > 0 then p * 2.0 else p * 0.5

        p

    /// Run `body` at `count` iterations over one draw from `seed`; the first failure is the verdict.
    let private law (seed: int) (count: int) (body: Draw -> string option) : Result<unit, string> =
        let d = Draw seed

        let rec go i =
            if i >= count then
                Ok()
            else
                match body d with
                | None -> go (i + 1)
                | Some why -> Error(sprintf "iteration %d (seed %d): %s" i seed why)

        go 0

    /// The first of `checks` that is false, named, with the inputs it failed at.
    let private firstFailure (inputs: string) (checks: (string * bool) list) : string option =
        checks
        |> List.tryFind (fun (_, held) -> not held)
        |> Option.map (fun (name, _) -> sprintf "%s failed at %s" name inputs)

    /// A parameter of magnitude `2^e · (1 + m)` for a drawn `e` in `−2 .. 8`: one quarter to 512.
    let private parameter (d: Draw) : float =
        pow2 (d.Int -2 8) * (1.0 + (d.Unit() + 1.0) * 0.5)

    /// A probability in `[0.001, 0.999]`.
    let private probability (d: Draw) : float = 0.5 + d.Unit() * 0.499

    /// Every row of the special-value table (DECISIONS.md D79 item 7).
    let private specialValues (_: Draw) =
        let inf = Double.PositiveInfinity
        let nan = Double.NaN
        let isNaN (x: float) = Double.IsNaN x
        let is (expected: float) (x: float) = bits x = bits expected

        firstFailure
            "the table"
            [ "Normal.cdf NaN", isNaN (Normal.cdf nan)
              "Normal.cdf -inf", is 0.0 (Normal.cdf -inf)
              "Normal.cdf +inf", is 1.0 (Normal.cdf inf)
              "Normal.quantile 0", is -inf (Normal.quantile 0.0)
              "Normal.quantile 1", is inf (Normal.quantile 1.0)
              "Normal.quantile 1/2", is 0.0 (Normal.quantile 0.5)
              "Normal.quantile below 0", isNaN (Normal.quantile -0.25)
              "Normal.quantile above 1", isNaN (Normal.quantile 1.25)
              "Normal.quantile NaN", isNaN (Normal.quantile nan)
              "StudentT.cdf NaN", isNaN (StudentT.cdf 3.0 nan)
              "StudentT.cdf nu NaN", isNaN (StudentT.cdf nan 1.0)
              "StudentT.cdf nu = 0", isNaN (StudentT.cdf 0.0 1.0)
              "StudentT.cdf nu < 0", isNaN (StudentT.cdf -2.0 1.0)
              "StudentT.cdf nu = inf", isNaN (StudentT.cdf inf 1.0)
              "StudentT.cdf -inf", is 0.0 (StudentT.cdf 3.0 -inf)
              "StudentT.cdf +inf", is 1.0 (StudentT.cdf 3.0 inf)
              "StudentT.cdf 0", is 0.5 (StudentT.cdf 3.0 0.0)
              "StudentT.cdf -0", is 0.5 (StudentT.cdf 3.0 -0.0)
              "StudentT.quantile 0", is -inf (StudentT.quantile 3.0 0.0)
              "StudentT.quantile 1", is inf (StudentT.quantile 3.0 1.0)
              "StudentT.quantile 1/2", is 0.0 (StudentT.quantile 3.0 0.5)
              "StudentT.quantile below 0", isNaN (StudentT.quantile 3.0 -0.25)
              "StudentT.quantile above 1", isNaN (StudentT.quantile 3.0 1.25)
              "StudentT.quantile NaN", isNaN (StudentT.quantile 3.0 nan)
              "StudentT.quantile nu = 0", isNaN (StudentT.quantile 0.0 0.25)
              "StudentT.quantile nu < 0", isNaN (StudentT.quantile -1.0 0.25)
              "StudentT.quantile nu = inf", isNaN (StudentT.quantile inf 0.25)
              "StudentT.quantile nu NaN", isNaN (StudentT.quantile nan 0.25)
              "ChiSquare.cdf NaN", isNaN (ChiSquare.cdf 3.0 nan)
              "ChiSquare.cdf k = 0", isNaN (ChiSquare.cdf 0.0 1.0)
              "ChiSquare.cdf k < 0", isNaN (ChiSquare.cdf -1.0 1.0)
              "ChiSquare.cdf k = inf", isNaN (ChiSquare.cdf inf 1.0)
              "ChiSquare.cdf k NaN", isNaN (ChiSquare.cdf nan 1.0)
              "ChiSquare.cdf 0", is 0.0 (ChiSquare.cdf 3.0 0.0)
              "ChiSquare.cdf below 0", is 0.0 (ChiSquare.cdf 3.0 -1.0)
              "ChiSquare.cdf -inf", is 0.0 (ChiSquare.cdf 3.0 -inf)
              "ChiSquare.cdf +inf", is 1.0 (ChiSquare.cdf 3.0 inf)
              "ChiSquare.quantile 0", is 0.0 (ChiSquare.quantile 3.0 0.0)
              "ChiSquare.quantile 1", is inf (ChiSquare.quantile 3.0 1.0)
              "ChiSquare.quantile below 0", isNaN (ChiSquare.quantile 3.0 -0.25)
              "ChiSquare.quantile above 1", isNaN (ChiSquare.quantile 3.0 1.25)
              "ChiSquare.quantile NaN", isNaN (ChiSquare.quantile 3.0 nan)
              "ChiSquare.quantile k = 0", isNaN (ChiSquare.quantile 0.0 0.25)
              "ChiSquare.quantile k = inf", isNaN (ChiSquare.quantile inf 0.25)
              "FisherF.cdf NaN", isNaN (FisherF.cdf 3.0 4.0 nan)
              "FisherF.cdf d1 = 0", isNaN (FisherF.cdf 0.0 4.0 1.0)
              "FisherF.cdf d2 < 0", isNaN (FisherF.cdf 3.0 -4.0 1.0)
              "FisherF.cdf d1 = inf", isNaN (FisherF.cdf inf 4.0 1.0)
              "FisherF.cdf d2 NaN", isNaN (FisherF.cdf 3.0 nan 1.0)
              "FisherF.cdf 0", is 0.0 (FisherF.cdf 3.0 4.0 0.0)
              "FisherF.cdf below 0", is 0.0 (FisherF.cdf 3.0 4.0 -1.0)
              "FisherF.cdf +inf", is 1.0 (FisherF.cdf 3.0 4.0 inf)
              "FisherF.quantile 0", is 0.0 (FisherF.quantile 3.0 4.0 0.0)
              "FisherF.quantile 1", is inf (FisherF.quantile 3.0 4.0 1.0)
              "FisherF.quantile below 0", isNaN (FisherF.quantile 3.0 4.0 -0.25)
              "FisherF.quantile above 1", isNaN (FisherF.quantile 3.0 4.0 1.25)
              "FisherF.quantile NaN", isNaN (FisherF.quantile 3.0 4.0 nan)
              "FisherF.quantile d1 = 0", isNaN (FisherF.quantile 0.0 4.0 0.25)
              "FisherF.quantile d2 = inf", isNaN (FisherF.quantile 3.0 inf 0.25) ]

    /// `Normal.cdf` and `Normal.quantile` are `Elementary.normalCdf` and `Elementary.normalQuantile`
    /// bit for bit: one implementation under two names.
    let private normalIsElementary (d: Draw) =
        let x = d.Unit() * 40.0
        let p = (d.Unit() + 1.0) * 0.5

        firstFailure
            (sprintf "x = %.17g, p = %.17g" x p)
            [ "Normal.cdf = Elementary.normalCdf", bits (Normal.cdf x) = bits (Elementary.normalCdf x)
              "Normal.quantile = Elementary.normalQuantile",
              bits (Normal.quantile p) = bits (Elementary.normalQuantile p) ]

    /// The distribution function of a quantile is `p` within `2⁻⁴⁴`, for each family, parameters from
    /// one quarter to 512 and `p` in `[0.001, 0.999]`.
    let private quantilesInvert (d: Draw) =
        let nu = parameter d
        let k = parameter d
        let d1 = parameter d
        let d2 = parameter d
        let p = probability d
        let bound = pow2 -44
        let near (back: float) = abs (back - p) <= bound

        firstFailure
            (sprintf "nu = %.17g, k = %.17g, d1 = %.17g, d2 = %.17g, p = %.17g" nu k d1 d2 p)
            [ "Normal.cdf (Normal.quantile p) = p", near (Normal.cdf (Normal.quantile p))
              "StudentT.cdf (StudentT.quantile p) = p", near (StudentT.cdf nu (StudentT.quantile nu p))
              "ChiSquare.cdf (ChiSquare.quantile p) = p", near (ChiSquare.cdf k (ChiSquare.quantile k p))
              "FisherF.cdf (FisherF.quantile p) = p", near (FisherF.cdf d1 d2 (FisherF.quantile d1 d2 p)) ]

    /// The square of a t variate with `ν` degrees of freedom is an F variate with `1` and `ν`:
    /// `FisherF.cdf 1 ν (t²) = 2 · StudentT.cdf ν |t| − 1` within `2⁻⁴⁴`, for `ν` from one quarter to 512
    /// and `|t|` up to sixteen. And the t is symmetric: `cdf ν (−t) + cdf ν t` is one within `2u`, and
    /// the quantile above one half is the negation of the quantile at `1 − p` bit for bit.
    let private tSquaredIsFAndTIsSymmetric (d: Draw) =
        let nu = parameter d
        let t = pow2 (d.Int -8 3) * (1.0 + (d.Unit() + 1.0) * 0.5)
        let p = 0.5 + (d.Unit() + 1.0) * 0.2495
        let upper = StudentT.cdf nu t
        let lower = StudentT.cdf nu -t

        firstFailure
            (sprintf "nu = %.17g, t = %.17g, p = %.17g" nu t p)
            [ "FisherF.cdf 1 nu (t * t) = 2 StudentT.cdf nu t - 1",
              abs (FisherF.cdf 1.0 nu (t * t) - (2.0 * upper - 1.0)) <= pow2 -44
              "StudentT.cdf nu (-t) + StudentT.cdf nu t = 1", abs (lower + upper - 1.0) <= 2.0 * u
              "StudentT.quantile nu p = -StudentT.quantile nu (1 - p)",
              bits (StudentT.quantile nu p) = bits (-(StudentT.quantile nu (1.0 - p))) ]

    /// No distribution function falls as its argument rises, beyond `2⁻⁴⁴` of its own value: each is read
    /// at a drawn point and at one up to one part in a hundred above it.
    let private nothingFalls (d: Draw) =
        let nu = parameter d
        let k = parameter d
        let d1 = parameter d
        let d2 = parameter d
        let x = d.Unit() * 12.0
        let rise = (d.Unit() + 1.0) * 0.005
        let xUp = x + (abs x + 1.0) * rise
        let y = pow2 (d.Int -10 6) * (1.0 + (d.Unit() + 1.0) * 0.5)
        let yUp = y * (1.0 + rise)
        let slack = 1.0 - pow2 -44
        let rises (low: float) (high: float) = high >= low * slack

        firstFailure
            (sprintf
                "nu = %.17g, k = %.17g, d1 = %.17g, d2 = %.17g, x = %.17g to %.17g, y = %.17g to %.17g"
                nu
                k
                d1
                d2
                x
                xUp
                y
                yUp)
            [ "Normal.cdf does not fall", rises (Normal.cdf x) (Normal.cdf xUp)
              "StudentT.cdf does not fall", rises (StudentT.cdf nu x) (StudentT.cdf nu xUp)
              "ChiSquare.cdf does not fall", rises (ChiSquare.cdf k y) (ChiSquare.cdf k yUp)
              "FisherF.cdf does not fall", rises (FisherF.cdf d1 d2 y) (FisherF.cdf d1 d2 yUp) ]

    // ---- Phase 629: the distributions as values (D629.1) -------------------------------------------

    let private isNaN (x: float) : bool = Double.IsNaN x

    /// A parameter from one quarter to sixty-four.
    let private modest (d: Draw) : float =
        pow2 (d.Int -2 5) * (1.0 + (d.Unit() + 1.0) * 0.5)

    /// A continuous value of the family at `index` (nine families), its parameters drawn: a scale or a
    /// shape from one quarter to sixty-four, a location within fifty of zero, a log-normal `sigma` and
    /// a Weibull shape of moderate size.
    let private continuousOf (d: Draw) (index: int) : Continuous =
        let first = modest d
        let second = modest d
        let place = d.Unit() * 50.0

        match index with
        | 0 -> Continuous.Normal(place, first)
        | 1 -> Continuous.LogNormal(place * 0.0625, 0.125 + first * 0.015625)
        | 2 -> Continuous.Gamma(first, second)
        | 3 -> Continuous.Beta(first, second)
        | 4 -> Continuous.Weibull(0.5 + first * 0.0625, second)
        | 5 -> Continuous.StudentT first
        | 6 -> Continuous.ChiSquare first
        | 7 -> Continuous.FisherF(first, second)
        | _ -> Continuous.Uniform(place, place + first)

    /// A discrete value of the family at `index` (six families): up to two hundred trials, a rate or
    /// an `r` from one quarter to sixty-four, a population up to three hundred.
    let private discreteOf (d: Draw) (index: int) : Discrete =
        let p = probability d
        let size = modest d
        let trials = d.Int 1 200
        let population = d.Int 1 300
        let successes = d.Int 0 population
        let draws = d.Int 0 population

        match index with
        | 0 -> Discrete.Bernoulli p
        | 1 -> Discrete.Binomial(trials, p)
        | 2 -> Discrete.Poisson size
        | 3 -> Discrete.NegativeBinomial(size, 0.05 + 0.9 * p)
        | 4 -> Discrete.Geometric(0.05 + 0.9 * p)
        | _ -> Discrete.Hypergeometric(population, successes, draws)

    /// The ends of a continuous family's support.
    let private supportOf (c: Continuous) : float * float =
        match c with
        | Continuous.Normal _
        | Continuous.StudentT _ -> Double.NegativeInfinity, Double.PositiveInfinity
        | Continuous.Beta _ -> 0.0, 1.0
        | Continuous.Uniform(lower, upper) -> lower, upper
        | _ -> 0.0, Double.PositiveInfinity

    /// The least point of a discrete family's support, and the greatest where it has one.
    let private rangeOf (c: Discrete) : int * int option =
        match c with
        | Discrete.Bernoulli _ -> 0, Some 1
        | Discrete.Binomial(n, _) -> 0, Some n
        | Discrete.Hypergeometric(population, successes, draws) ->
            max 0 (draws - (population - successes)), Some(min draws successes)
        | _ -> 0, None

    /// Each constructor admits a valid parameter set as its union case and refuses an invalid one by
    /// name; `validate` holds a value built from a case to the same rule.
    let private constructorsRefuseByName (_: Draw) =
        let inf = Double.PositiveInfinity
        let nan = Double.NaN

        let notFinite (name: string) (r: Result<'a, ParameterError>) =
            match r with
            | Error(ParameterError.NotFinite n) -> n = name
            | _ -> false

        firstFailure
            "the table"
            [ "normal admits", Continuous.normal 1.5 2.0 = Ok(Continuous.Normal(1.5, 2.0))
              "normal mean NaN", notFinite "mean" (Continuous.normal nan 1.0)
              "normal sd zero", Continuous.normal 0.0 0.0 = Error(ParameterError.NotPositive("sd", 0.0))
              "normal sd infinite", notFinite "sd" (Continuous.normal 0.0 inf)
              "logNormal admits", Continuous.logNormal 0.25 0.75 = Ok(Continuous.LogNormal(0.25, 0.75))
              "logNormal sigma negative",
              Continuous.logNormal 0.0 -1.0 = Error(ParameterError.NotPositive("sigma", -1.0))
              "gamma admits", Continuous.gamma 2.5 1.5 = Ok(Continuous.Gamma(2.5, 1.5))
              "gamma shape zero", Continuous.gamma 0.0 1.0 = Error(ParameterError.NotPositive("shape", 0.0))
              "gamma scale negative", Continuous.gamma 1.0 -2.0 = Error(ParameterError.NotPositive("scale", -2.0))
              "exponential is a gamma of shape one", Continuous.exponential 4.0 = Ok(Continuous.Gamma(1.0, 0.25))
              "exponential rate zero", Continuous.exponential 0.0 = Error(ParameterError.NotPositive("rate", 0.0))
              "erlang is a gamma of whole shape", Continuous.erlang 3 2.0 = Ok(Continuous.Gamma(3.0, 0.5))
              "erlang k zero", Continuous.erlang 0 2.0 = Error(ParameterError.NotPositive("k", 0.0))
              "erlang rate NaN", notFinite "rate" (Continuous.erlang 3 nan)
              "beta admits", Continuous.beta 2.0 3.0 = Ok(Continuous.Beta(2.0, 3.0))
              "beta b zero", Continuous.beta 2.0 0.0 = Error(ParameterError.NotPositive("b", 0.0))
              "weibull admits", Continuous.weibull 1.5 2.0 = Ok(Continuous.Weibull(1.5, 2.0))
              "weibull shape infinite", notFinite "shape" (Continuous.weibull inf 2.0)
              "studentT admits", Continuous.studentT 3.0 = Ok(Continuous.StudentT 3.0)
              "studentT nu zero", Continuous.studentT 0.0 = Error(ParameterError.NotPositive("nu", 0.0))
              "chiSquare admits", Continuous.chiSquare 4.0 = Ok(Continuous.ChiSquare 4.0)
              "chiSquare k negative", Continuous.chiSquare -1.0 = Error(ParameterError.NotPositive("k", -1.0))
              "fisherF admits", Continuous.fisherF 3.0 7.0 = Ok(Continuous.FisherF(3.0, 7.0))
              "fisherF d2 NaN", notFinite "d2" (Continuous.fisherF 3.0 nan)
              "uniform admits", Continuous.uniform -1.0 3.0 = Ok(Continuous.Uniform(-1.0, 3.0))
              "uniform reversed", Continuous.uniform 3.0 -1.0 = Error(ParameterError.NotOrdered(3.0, -1.0))
              "uniform empty", Continuous.uniform 1.0 1.0 = Error(ParameterError.NotOrdered(1.0, 1.0))
              "uniform wider than the doubles", notFinite "upper - lower" (Continuous.uniform -1e308 1e308)
              "validate refuses a case built directly",
              Continuous.validate (Continuous.Normal(0.0, -1.0)) = Error(ParameterError.NotPositive("sd", -1.0))
              "bernoulli admits", Discrete.bernoulli 0.3 = Ok(Discrete.Bernoulli 0.3)
              "bernoulli admits zero and one",
              Discrete.bernoulli 0.0 = Ok(Discrete.Bernoulli 0.0)
              && Discrete.bernoulli 1.0 = Ok(Discrete.Bernoulli 1.0)
              "bernoulli p above one", Discrete.bernoulli 1.5 = Error(ParameterError.NotProbability("p", 1.5))
              "binomial admits", Discrete.binomial 10 0.3 = Ok(Discrete.Binomial(10, 0.3))
              "binomial n negative", Discrete.binomial -1 0.3 = Error(ParameterError.Negative("n", -1.0))
              "binomial p NaN", notFinite "p" (Discrete.binomial 10 nan)
              "poisson admits", Discrete.poisson 4.5 = Ok(Discrete.Poisson 4.5)
              "poisson rate zero", Discrete.poisson 0.0 = Error(ParameterError.NotPositive("rate", 0.0))
              "negativeBinomial admits", Discrete.negativeBinomial 2.5 0.4 = Ok(Discrete.NegativeBinomial(2.5, 0.4))
              "negativeBinomial r zero", Discrete.negativeBinomial 0.0 0.4 = Error(ParameterError.NotPositive("r", 0.0))
              "negativeBinomial p zero", Discrete.negativeBinomial 2.5 0.0 = Error(ParameterError.NotPositive("p", 0.0))
              "negativeBinomialOfMean is the failure-count form",
              Discrete.negativeBinomialOfMean 6.0 2.0 = Ok(Discrete.NegativeBinomial(2.0, 0.25))
              "negativeBinomialOfMean mean negative",
              Discrete.negativeBinomialOfMean -1.0 2.0 = Error(ParameterError.Negative("mean", -1.0))
              "negativeBinomialOfMean theta zero",
              Discrete.negativeBinomialOfMean 6.0 0.0 = Error(ParameterError.NotPositive("theta", 0.0))
              "geometric admits", Discrete.geometric 0.2 = Ok(Discrete.Geometric 0.2)
              "geometric p zero", Discrete.geometric 0.0 = Error(ParameterError.NotPositive("p", 0.0))
              "geometric p below zero", Discrete.geometric -0.5 = Error(ParameterError.NotProbability("p", -0.5))
              "hypergeometric admits", Discrete.hypergeometric 50 20 40 = Ok(Discrete.Hypergeometric(50, 20, 40))
              "hypergeometric successes above the population",
              Discrete.hypergeometric 10 11 5 = Error(ParameterError.ExceedsPopulation("successes", 11, 10))
              "hypergeometric draws above the population",
              Discrete.hypergeometric 10 4 12 = Error(ParameterError.ExceedsPopulation("draws", 12, 10))
              "hypergeometric population negative",
              Discrete.hypergeometric -1 0 0 = Error(ParameterError.Negative("population", -1.0))
              "validate refuses a discrete case built directly",
              Discrete.validate (Discrete.Binomial(10, 1.5)) = Error(ParameterError.NotProbability("p", 1.5)) ]

    /// Every operation answers as stated at the ends: NaN over a value `validate` refuses and for a
    /// NaN argument, a density of zero outside the support, the distribution function zero below the
    /// support and one above with the survival function the reverse, and a quantile the support's
    /// ends at zero and one and NaN for a probability outside `[0, 1]`.
    let private endsAreAnsweredAsStated (d: Draw) =
        let inf = Double.PositiveInfinity
        let nan = Double.NaN
        let is (expected: float) (x: float) = bits x = bits expected
        let c = continuousOf d (d.Int 0 8)
        let k = discreteOf d (d.Int 0 5)
        let lower, upper = supportOf c
        let low, high = rangeOf k
        let refusedC = Continuous.Normal(0.0, -1.0)
        let refusedK = Discrete.Binomial(10, 1.5)
        let stream () = Rng.ofSeed 629L 0

        firstFailure
            (sprintf "%A and %A" c k)
            [ "a refused continuous value answers NaN",
              [ Continuous.logPdf refusedC 0.0
                Continuous.pdf refusedC 0.0
                Continuous.cdf refusedC 0.0
                Continuous.sf refusedC 0.0
                Continuous.quantile refusedC 0.5
                Continuous.mean refusedC
                Continuous.variance refusedC
                Continuous.skewness refusedC
                Continuous.excessKurtosis refusedC
                Continuous.sample refusedC (stream ()) ]
              |> List.forall isNaN
              "a refused discrete value answers NaN, and minus one as a draw",
              ([ Discrete.logPmf refusedK 3
                 Discrete.pmf refusedK 3
                 Discrete.cdf refusedK 3
                 Discrete.sf refusedK 3
                 Discrete.quantile refusedK 0.5
                 Discrete.mean refusedK
                 Discrete.variance refusedK
                 Discrete.skewness refusedK
                 Discrete.excessKurtosis refusedK ]
               |> List.forall isNaN)
              && Discrete.sample refusedK (stream ()) = -1
              "a NaN argument answers NaN",
              [ Continuous.logPdf c nan
                Continuous.pdf c nan
                Continuous.cdf c nan
                Continuous.sf c nan
                Continuous.quantile c nan
                Discrete.quantile k nan ]
              |> List.forall isNaN
              "a probability outside [0, 1] answers NaN",
              [ Continuous.quantile c -0.125
                Continuous.quantile c 1.125
                Discrete.quantile k -0.125
                Discrete.quantile k 1.125 ]
              |> List.forall isNaN
              "the continuous distribution function at the infinities",
              is 0.0 (Continuous.cdf c -inf)
              && is 1.0 (Continuous.cdf c inf)
              && is 1.0 (Continuous.sf c -inf)
              && is 0.0 (Continuous.sf c inf)
              "the continuous density at the infinities is zero",
              is -inf (Continuous.logPdf c -inf)
              && is -inf (Continuous.logPdf c inf)
              && is 0.0 (Continuous.pdf c inf)
              "the continuous quantile at zero and one is the support's ends",
              is lower (Continuous.quantile c 0.0) && is upper (Continuous.quantile c 1.0)
              "below a discrete support",
              is 0.0 (Discrete.cdf k (low - 1))
              && is 1.0 (Discrete.sf k (low - 1))
              && is -inf (Discrete.logPmf k (low - 1))
              && is 0.0 (Discrete.pmf k (low - 1))
              "the discrete quantile at zero is the least point", is (float low) (Discrete.quantile k 0.0)
              "the discrete quantile at one is the greatest point, or infinite",
              (match high with
               | Some top ->
                   is (float top) (Discrete.quantile k 1.0)
                   && is 1.0 (Discrete.cdf k top)
                   && is 0.0 (Discrete.sf k top)
                   && is -inf (Discrete.logPmf k (top + 1))
               | None -> is inf (Discrete.quantile k 1.0)) ]

    /// A t, chi-square or F value answers `cdf` and `quantile` as `StudentT`, `ChiSquare` and
    /// `FisherF` do, bit for bit, and a normal value of mean zero and deviation one as `Normal` does:
    /// the four families kept their bits when the distribution became a value.
    let private valuesAreTheFunctions (d: Draw) =
        let nu = parameter d
        let k = parameter d
        let d1 = parameter d
        let d2 = parameter d
        let x = d.Unit() * 12.0
        let y = pow2 (d.Int -10 6) * (1.0 + (d.Unit() + 1.0) * 0.5)
        let p = probability d
        let same (a: float) (b: float) = bits a = bits b
        let standard = Continuous.Normal(0.0, 1.0)

        firstFailure
            (sprintf "nu = %.17g, k = %.17g, d1 = %.17g, d2 = %.17g, x = %.17g, y = %.17g, p = %.17g" nu k d1 d2 x y p)
            [ "Normal (0, 1) cdf", same (Continuous.cdf standard x) (Normal.cdf x)
              "Normal (0, 1) quantile", same (Continuous.quantile standard p) (Normal.quantile p)
              "StudentT cdf", same (Continuous.cdf (Continuous.StudentT nu) x) (StudentT.cdf nu x)
              "StudentT quantile", same (Continuous.quantile (Continuous.StudentT nu) p) (StudentT.quantile nu p)
              "ChiSquare cdf", same (Continuous.cdf (Continuous.ChiSquare k) y) (ChiSquare.cdf k y)
              "ChiSquare quantile", same (Continuous.quantile (Continuous.ChiSquare k) p) (ChiSquare.quantile k p)
              "FisherF cdf", same (Continuous.cdf (Continuous.FisherF(d1, d2)) y) (FisherF.cdf d1 d2 y)
              "FisherF quantile", same (Continuous.quantile (Continuous.FisherF(d1, d2)) p) (FisherF.quantile d1 d2 p) ]

    /// A quantile is inverted by its distribution function. Continuous: `cdf (quantile p)` is `p`
    /// within `2⁻⁴⁰`. Discrete, where the quantile is the SMALLEST `k` with `P(X ≤ k) ≥ p`: up to one
    /// half, `cdf k ≥ p` and `cdf (k − 1) < p` exactly; above, on the tail the search read,
    /// `sf k ≤ 1 − p` and `sf (k − 1) > 1 − p` exactly, and `cdf k ≥ p` within `2⁻⁴⁰`.
    let private quantilesInvertOverTheFamilies (d: Draw) =
        let c = continuousOf d (d.Int 0 8)
        let k = discreteOf d (d.Int 0 5)
        let p = probability d
        let bound = pow2 -40
        let x = Continuous.quantile c p
        let q = Discrete.quantile k p
        let at = int q
        let low, _ = rangeOf k

        firstFailure
            (sprintf "%A and %A at p = %.17g (quantiles %.17g and %.17g)" c k p x q)
            [ "the continuous distribution function of a quantile is p", abs (Continuous.cdf c x - p) <= bound
              "the discrete quantile is a point of the support", q = float at && at >= low
              "the discrete quantile reaches p",
              (if p <= 0.5 then
                   Discrete.cdf k at >= p
               else
                   Discrete.sf k at <= 1.0 - p && Discrete.cdf k at >= p - bound)
              "no smaller point reaches p",
              at = low
              || (if p <= 0.5 then
                      Discrete.cdf k (at - 1) < p
                  else
                      Discrete.sf k (at - 1) > 1.0 - p) ]

    /// The distribution function and the survival function sum to one within `2⁻⁴⁰`, each computed
    /// from its own kernel, at the quantile of a drawn probability.
    let private tailsSumToOne (d: Draw) =
        let c = continuousOf d (d.Int 0 8)
        let k = discreteOf d (d.Int 0 5)
        let p = probability d
        let x = Continuous.quantile c p
        let at = int (Discrete.quantile k p)
        let bound = pow2 -40

        firstFailure
            (sprintf "%A at %.17g and %A at %d" c x k at)
            [ "continuous cdf + sf = 1", abs (Continuous.cdf c x + Continuous.sf c x - 1.0) <= bound
              "discrete cdf + sf = 1", abs (Discrete.cdf k at + Discrete.sf k at - 1.0) <= bound ]

    /// The masses from the least point of the support up to `k` sum to `cdf k` within `2⁻⁴⁰`, the
    /// mass is the exponential of its logarithm bit for bit (but the Bernoulli's, which is `p` and
    /// `1 − p` themselves), and so is the density.
    let private massesSumToTheDistributionFunction (d: Draw) =
        let k = discreteOf d (d.Int 0 5)
        let c = continuousOf d (d.Int 0 8)
        let p = probability d
        let at = int (Discrete.quantile k p)
        let x = Continuous.quantile c p
        let low, _ = rangeOf k
        let mutable total = 0.0

        for j in low..at do
            total <- total + Discrete.pmf k j

        firstFailure
            (sprintf "%A up to %d (sum %.17g) and %A at %.17g" k at total c x)
            [ "the masses sum to the distribution function", abs (total - Discrete.cdf k at) <= pow2 -40
              "pmf = exp logPmf",
              (match k with
               | Discrete.Bernoulli _ -> true
               | _ -> bits (Discrete.pmf k at) = bits (Elementary.exp (Discrete.logPmf k at)))
              "pdf = exp logPdf", bits (Continuous.pdf c x) = bits (Elementary.exp (Continuous.logPdf c x)) ]

    /// The identities between the families. A chi-square value with `k` degrees of freedom and the
    /// gamma value of shape `k/2` and scale two have one density, bit for bit, and distribution
    /// functions within `2⁻⁴⁰`. The exponential (a gamma of shape one) has the closed forms
    /// `exp (−rate x)` and its complement within `2⁻⁴⁰`. A binomial of one trial is the Bernoulli
    /// trial, and a negative binomial of one success the geometric, each mass within `2⁻⁴⁰`.
    let private familiesAgree (d: Draw) =
        let k = parameter d
        let rate = modest d
        let p = probability d
        let x = pow2 (d.Int -6 6) * (1.0 + (d.Unit() + 1.0) * 0.5)
        let j = d.Int 0 40
        let bound = pow2 -40
        let near (a: float) (b: float) = abs (a - b) <= bound
        let chi = Continuous.ChiSquare k
        let gamma = Continuous.Gamma(0.5 * k, 2.0)
        let waiting = Continuous.Gamma(1.0, 1.0 / rate)
        let t = x / (1.0 / rate)

        firstFailure
            (sprintf "k = %.17g, rate = %.17g, p = %.17g, x = %.17g, j = %d" k rate p x j)
            [ "chi-square logPdf = gamma logPdf", bits (Continuous.logPdf chi x) = bits (Continuous.logPdf gamma x)
              "chi-square cdf = gamma cdf", near (Continuous.cdf chi x) (Continuous.cdf gamma x)
              "chi-square sf = gamma sf", near (Continuous.sf chi x) (Continuous.sf gamma x)
              "exponential sf = exp (-rate x)", near (Continuous.sf waiting x) (Elementary.exp -t)
              "exponential cdf = 1 - exp (-rate x)", near (Continuous.cdf waiting x) (1.0 - Elementary.exp -t)
              "exponential logPdf = ln rate - rate x",
              abs (Continuous.logPdf waiting x - (0.0 - Elementary.ln (1.0 / rate) - t))
              <= pow2 -40 * (1.0 + t)
              "binomial of one trial = Bernoulli",
              near (Discrete.pmf (Discrete.Binomial(1, p)) 0) (Discrete.pmf (Discrete.Bernoulli p) 0)
              && near (Discrete.pmf (Discrete.Binomial(1, p)) 1) (Discrete.pmf (Discrete.Bernoulli p) 1)
              && near (Discrete.cdf (Discrete.Binomial(1, p)) 0) (Discrete.cdf (Discrete.Bernoulli p) 0)
              "negative binomial of one success = geometric",
              near (Discrete.pmf (Discrete.NegativeBinomial(1.0, p)) j) (Discrete.pmf (Discrete.Geometric p) j)
              && near (Discrete.cdf (Discrete.NegativeBinomial(1.0, p)) j) (Discrete.cdf (Discrete.Geometric p) j) ]

    /// The normal limits. A t value with `2⁴⁰` degrees of freedom has the normal distribution function
    /// within `2⁻³⁶`. A Poisson value with a rate from `2¹⁶` to `2²⁰` has the normal one, read with the
    /// continuity correction at `(k + ½ − rate) / √rate`, within `1 / √rate`.
    let private normalLimits (d: Draw) =
        let x = d.Unit() * 8.0
        let rate = pow2 (d.Int 16 19) * (1.0 + (d.Unit() + 1.0) * 0.5)
        let z = d.Unit() * 5.0
        let k = int (rate + z * sqrt rate)
        let t = Continuous.StudentT(pow2 40)
        let limit = Normal.cdf ((float k + 0.5 - rate) / sqrt rate)

        firstFailure
            (sprintf "x = %.17g, rate = %.17g, k = %d" x rate k)
            [ "the t at a large degree of freedom is the normal", abs (Continuous.cdf t x - Normal.cdf x) <= pow2 -36
              "the Poisson at a large rate is the normal",
              abs (Discrete.cdf (Discrete.Poisson rate) k - limit) <= 1.0 / sqrt rate ]

    /// A draw is the quantile at the stream's next uniform (a draw of zero read as `2⁻⁵⁴`), one uniform
    /// a draw: `sample` is `quantile` at it bit for bit, `sampleN` is `sample` repeated, and two
    /// streams of one seed draw the same values.
    let private drawsAreQuantiles (d: Draw) =
        let c = continuousOf d (d.Int 0 8)
        let k = discreteOf d (d.Int 0 5)
        let seed = int64 (d.Int 0 1000000)
        let stream = d.Int 0 7
        let uniforms = Rng.ofSeed seed stream

        let expectedC =
            Array.init 5 (fun _ -> Continuous.quantile c (Kernel.openUniform uniforms))

        let again = Rng.ofSeed seed stream

        let expectedK =
            Array.init 5 (fun _ -> int (Discrete.quantile k (Kernel.openUniform again)))

        let one = Rng.ofSeed seed stream
        let singles = Array.init 5 (fun _ -> Continuous.sample c one)

        let same (a: float[]) (b: float[]) =
            Array.forall2 (fun x y -> bits x = bits y) a b

        firstFailure
            (sprintf "%A and %A, seed %d stream %d" c k seed stream)
            [ "Continuous.sampleN is the quantile at each uniform",
              same (Continuous.sampleN c (Rng.ofSeed seed stream) 5) expectedC
              "Continuous.sample repeated is sampleN", same singles expectedC
              "Discrete.sampleN is the quantile at each uniform",
              Discrete.sampleN k (Rng.ofSeed seed stream) 5 = expectedK
              "no draws is the empty array", Continuous.sampleN c (Rng.ofSeed seed stream) 0 = [||] ]

    /// The moments are those of a large seeded draw. For one family an iteration, `2048` draws from
    /// stream `iteration` of the drawn seed: the sample mean is within seven standard errors of
    /// `mean`, and the sample variance within seven of its own (`variance · √((κ + 2) / n)` with `κ`
    /// the excess kurtosis) of `variance`. A t value has at least ten degrees of freedom here, an F
    /// value at least eighteen in its second and a log-normal a `sigma` of at most one half, so the
    /// fourth moment the bound reads is finite.
    let private momentsAreTheSampleMoments (d: Draw) =
        let n = 2048
        let index = d.Int 0 14
        let seed = int64 (d.Int 0 1000000)
        let stream = Rng.ofSeed seed index
        let first = modest d
        let p = probability d

        let draws, mean, variance, kurtosis, name =
            if index < 9 then
                let c =
                    match index with
                    | 1 -> Continuous.LogNormal(0.25, 0.125 + 0.375 * p)
                    | 5 -> Continuous.StudentT(10.0 + first)
                    | 7 -> Continuous.FisherF(first, 18.0 + first)
                    | _ -> continuousOf d index

                Continuous.sampleN c stream n,
                Continuous.mean c,
                Continuous.variance c,
                Continuous.excessKurtosis c,
                sprintf "%A" c
            else
                let k = discreteOf d (index - 9)

                Discrete.sampleN k stream n |> Array.map float,
                Discrete.mean k,
                Discrete.variance k,
                Discrete.excessKurtosis k,
                sprintf "%A" k

        let count = float n
        let sampleMean = Array.sum draws / count

        let sampleVariance =
            (draws |> Array.sumBy (fun x -> (x - sampleMean) * (x - sampleMean)))
            / (count - 1.0)

        let spread = sqrt variance
        // a kurtosis that is NaN at a variance of zero (a point mass) reads as none
        let excess = if isNaN kurtosis then 0.0 else kurtosis

        firstFailure
            (sprintf
                "%s, seed %d: sample mean %.17g against %.17g, sample variance %.17g against %.17g"
                name
                seed
                sampleMean
                mean
                sampleVariance
                variance)
            [ "the sample mean is the mean", abs (sampleMean - mean) <= 7.0 * spread / sqrt count + 1e-12 * abs mean
              "the sample variance is the variance",
              abs (sampleVariance - variance)
              <= 7.0 * variance * sqrt ((excess + 2.0) / count) + 1e-12 * variance ]

    /// The laws, by name, each run at `count` iterations drawn from `seed`.
    let laws (seed: int) (count: int) : (string * Result<unit, string>) list =
        [ "every special-value row of the distribution functions is answered as stated", specialValues
          "Normal.cdf and Normal.quantile are the elementary package's functions bit for bit", normalIsElementary
          "the distribution function of a quantile is p", quantilesInvert
          "the square of a t is an F with one numerator degree of freedom, and the t is symmetric",
          tSquaredIsFAndTIsSymmetric
          "no distribution function falls as its argument rises", nothingFalls
          "each constructor admits a valid parameter set and refuses an invalid one by name", constructorsRefuseByName
          "every operation over a distribution answers its ends, a refused value and a NaN as stated",
          endsAreAnsweredAsStated
          "a t, chi-square, F or standard normal value answers as the four families' functions bit for bit",
          valuesAreTheFunctions
          "a quantile is inverted by its distribution function, and a discrete quantile is the smallest such point",
          quantilesInvertOverTheFamilies
          "the distribution function and the survival function sum to one", tailsSumToOne
          "the masses sum to the distribution function, and a mass or density is the exponential of its logarithm",
          massesSumToTheDistributionFunction
          "the families agree where they coincide: chi-square and gamma, exponential, Bernoulli, geometric",
          familiesAgree
          "a t with many degrees of freedom and a Poisson with a large rate have the normal distribution function",
          normalLimits
          "a draw is the quantile at the stream's next uniform, so a seed replays", drawsAreQuantiles
          "the moments are the sample moments of a large seeded draw", momentsAreTheSampleMoments ]
        |> List.map (fun (name, body) -> name, law seed count body)
