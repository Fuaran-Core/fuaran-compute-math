namespace Fuaran.Compute.Tests

// ============================================================================
//  Phase 629 — the law vectors of the distributions as values (D629.1):
//  authored hard inputs over the fifteen families, each answer computed by
//  calling `Continuous` or `Discrete`, rendered as the second part of
//  `conformance/laws/distributions-laws.json` (DistributionsVectors.render).
//
//  The inputs are every family at an ordinary value, and the hard ones: a gamma
//  shape near zero and very large, a beta with both parameters below one and at
//  both sides of the incomplete beta function's switch, a binomial with `p`
//  near zero and near one and a large `n`, a Poisson rate near zero and of a
//  million, its median on both sides of the rate where the incomplete gamma
//  function stops answering, the hypergeometric at the ends of its support,
//  tail probabilities to `1e-10`, the ends of every support, and values no
//  family admits. A seeded `sampleN` of every family is a vector too, replayed
//  byte for byte.
//
//  A density, a mass, a distribution function, a survival function and a
//  continuous quantile computed to a finite, non-zero answer carry `reference`,
//  the true value rounded once to the nearest double (fifty digits,
//  DistributionsReference/distributions_reference.py), and `ulps`.
//
//  Fable-clean: the node leg compiles this file.
// ============================================================================

open System
open Fuaran.Core
open Fuaran.Compute.Elementary
open Fuaran.Compute.Distributions

module DistributionsFamilyVectors =

    /// A distribution of either kind.
    type Held =
        | Cont of Continuous
        | Disc of Discrete

    /// One vector: the operation (`Continuous.cdf`), the value's family (its union case) with its
    /// parameters in the case's order, and the operands. An integer is the float that holds it.
    type Case =
        { Id: string
          Op: string
          Family: string
          Parameters: (string * float) list
          Input: (string * float) list }

    /// The value a family and its parameters name, built from the case directly: a vector may carry a
    /// value no constructor admits.
    let held (family: string) (parameters: (string * float) list) : Held =
        let v (i: int) = snd (List.item i parameters)

        match family with
        | "Normal" -> Cont(Continuous.Normal(v 0, v 1))
        | "LogNormal" -> Cont(Continuous.LogNormal(v 0, v 1))
        | "Gamma" -> Cont(Continuous.Gamma(v 0, v 1))
        | "Beta" -> Cont(Continuous.Beta(v 0, v 1))
        | "Weibull" -> Cont(Continuous.Weibull(v 0, v 1))
        | "StudentT" -> Cont(Continuous.StudentT(v 0))
        | "ChiSquare" -> Cont(Continuous.ChiSquare(v 0))
        | "FisherF" -> Cont(Continuous.FisherF(v 0, v 1))
        | "Uniform" -> Cont(Continuous.Uniform(v 0, v 1))
        | "Bernoulli" -> Disc(Discrete.Bernoulli(v 0))
        | "Binomial" -> Disc(Discrete.Binomial(int (v 0), v 1))
        | "Poisson" -> Disc(Discrete.Poisson(v 0))
        | "NegativeBinomial" -> Disc(Discrete.NegativeBinomial(v 0, v 1))
        | "Geometric" -> Disc(Discrete.Geometric(v 0))
        | "Hypergeometric" -> Disc(Discrete.Hypergeometric(int (v 0), int (v 1), int (v 2)))
        | other -> failwithf "no family %s" other

    let private operand (c: Case) (name: string) : float =
        match c.Input |> List.tryFind (fun (n, _) -> n = name) with
        | Some(_, x) -> x
        | None -> failwithf "distribution vector %s has no operand %s" c.Id name

    /// What the package answers for a case: one float, or the draws of a `sampleN`.
    let answers (c: Case) : float list =
        let v = operand c

        let stream () =
            Rng.ofSeed (int64 (v "seed")) (int (v "stream"))

        match held c.Family c.Parameters, c.Op with
        | Cont d, "Continuous.logPdf" -> [ Continuous.logPdf d (v "x") ]
        | Cont d, "Continuous.pdf" -> [ Continuous.pdf d (v "x") ]
        | Cont d, "Continuous.cdf" -> [ Continuous.cdf d (v "x") ]
        | Cont d, "Continuous.sf" -> [ Continuous.sf d (v "x") ]
        | Cont d, "Continuous.quantile" -> [ Continuous.quantile d (v "p") ]
        | Cont d, "Continuous.mean" -> [ Continuous.mean d ]
        | Cont d, "Continuous.variance" -> [ Continuous.variance d ]
        | Cont d, "Continuous.skewness" -> [ Continuous.skewness d ]
        | Cont d, "Continuous.excessKurtosis" -> [ Continuous.excessKurtosis d ]
        | Cont d, "Continuous.sample" -> [ Continuous.sample d (stream ()) ]
        | Cont d, "Continuous.sampleN" -> Continuous.sampleN d (stream ()) (int (v "n")) |> List.ofArray
        | Disc d, "Discrete.logPmf" -> [ Discrete.logPmf d (int (v "k")) ]
        | Disc d, "Discrete.pmf" -> [ Discrete.pmf d (int (v "k")) ]
        | Disc d, "Discrete.cdf" -> [ Discrete.cdf d (int (v "k")) ]
        | Disc d, "Discrete.sf" -> [ Discrete.sf d (int (v "k")) ]
        | Disc d, "Discrete.quantile" -> [ Discrete.quantile d (v "p") ]
        | Disc d, "Discrete.mean" -> [ Discrete.mean d ]
        | Disc d, "Discrete.variance" -> [ Discrete.variance d ]
        | Disc d, "Discrete.skewness" -> [ Discrete.skewness d ]
        | Disc d, "Discrete.excessKurtosis" -> [ Discrete.excessKurtosis d ]
        | Disc d, "Discrete.sample" -> [ float (Discrete.sample d (stream ())) ]
        | Disc d, "Discrete.sampleN" -> Discrete.sampleN d (stream ()) (int (v "n")) |> Array.map float |> List.ofArray
        | _, other -> failwithf "distribution vector %s: %s is not an operation of a %s" c.Id other c.Family

    /// The operation's own name: `cdf` of `Continuous.cdf`.
    let operation (op: string) : string = op.Substring(op.IndexOf '.' + 1)

    /// Whether an op carries a reference where its answer is finite and not zero: a density or mass, a
    /// distribution function, a survival function, and a continuous quantile.
    let referenced (op: string) : bool =
        match operation op with
        | "pdf"
        | "pmf"
        | "cdf"
        | "sf" -> true
        | "quantile" -> op.StartsWith "Continuous."
        | _ -> false

    // ---- the authored cases -------------------------------------------------------------------------

    let private inf = Double.PositiveInfinity
    let private nan = Double.NaN

    type private Family = string * (string * float) list

    let private continuous (family: string) : bool =
        match held family [ "", 1.0; "", 1.0; "", 1.0 ] with
        | Cont _ -> true
        | Disc _ -> false

    let private kindOf (family: string) : string =
        if continuous family then "Continuous" else "Discrete"

    let private case (tag: string) ((family, parameters): Family) (name: string) (label: string) input : Case =
        { Id = sprintf "value-%s-%s-%s" tag name label
          Op = kindOf family + "." + name
          Family = family
          Parameters = parameters
          Input = input }

    /// The log-density (or log-mass), the density, the distribution function and the survival function
    /// at each labelled point.
    let private at (tag: string) (d: Family) (points: (string * float) list) : Case list =
        let isContinuous = continuous (fst d)
        let point = if isContinuous then "x" else "k"

        [ for label, x in points do
              for name in
                  (if isContinuous then
                       [ "logPdf"; "pdf"; "cdf"; "sf" ]
                   else
                       [ "logPmf"; "pmf"; "cdf"; "sf" ]) do
                  yield case tag d name label [ point, x ] ]

    /// The quantile at each labelled probability.
    let private quantiles (tag: string) (d: Family) (probabilities: (string * float) list) : Case list =
        [ for label, p in probabilities -> case tag d "quantile" label [ "p", p ] ]

    /// The four moments.
    let private moments (tag: string) (d: Family) : Case list =
        [ for name in [ "mean"; "variance"; "skewness"; "excessKurtosis" ] -> case tag d name "of" [] ]

    /// One seeded draw and eight, from stream `stream` of seed 629.
    let private draws (tag: string) (d: Family) (stream: int) : Case list =
        [ case tag d "sample" "seeded" [ "seed", 629.0; "stream", float stream ]
          case tag d "sampleN" "seeded" [ "seed", 629.0; "stream", float stream; "n", 8.0 ] ]

    /// The probabilities every family's quantile is read at: both ends, the two tails to `1e-10`, the
    /// usual critical levels and the median.
    let private levels: (string * float) list =
        [ "zero", 0.0
          "1e-10", 1e-10
          "2.5-percent", 0.025
          "half", 0.5
          "97.5-percent", 0.975
          "upper-1e-10", 1.0 - 1e-10
          "one", 1.0 ]

    /// What every family carries: its operations at the points, its quantile at `levels`, its moments
    /// and its seeded draws.
    let private family (tag: string) (d: Family) (stream: int) (points: (string * float) list) : Case list =
        at tag d points @ quantiles tag d levels @ moments tag d @ draws tag d stream

    /// Every authored case, in file order.
    let cases: Case list =
        [ // ---- the continuous families, each at an ordinary value ----
          yield!
              family
                  "normal"
                  ("Normal", [ "mean", 1.5; "sd", 2.0 ])
                  0
                  [ "far-below", -25.0
                    "below", -3.0
                    "mean", 1.5
                    "above", 4.25
                    "far-above", 20.0 ]
          yield!
              family
                  "log-normal"
                  ("LogNormal", [ "mu", 0.25; "sigma", 0.75 ])
                  1
                  [ "below-support", -1.0
                    "zero", 0.0
                    "small", 0.01
                    "one", 1.0
                    "above", 3.5
                    "far", 60.0 ]
          yield!
              family
                  "gamma"
                  ("Gamma", [ "shape", 2.5; "scale", 1.5 ])
                  2
                  [ "below-support", -1.0
                    "zero", 0.0
                    "small", 0.1
                    "mean", 3.75
                    "above", 12.0
                    "far", 40.0
                    "infinity", inf ]
          yield!
              family
                  "beta"
                  ("Beta", [ "a", 2.0; "b", 3.0 ])
                  3
                  [ "below-support", -0.25
                    "zero", 0.0
                    "small", 0.01
                    "below-switch", 0.42857142857142855
                    "above-switch", 0.4285714285714286
                    "high", 0.9
                    "near-one", 0.999
                    "one", 1.0
                    "above-support", 1.25 ]
          yield!
              family
                  "weibull"
                  ("Weibull", [ "shape", 1.5; "scale", 2.0 ])
                  4
                  [ "below-support", -1.0
                    "zero", 0.0
                    "tiny", 1e-8
                    "small", 0.5
                    "scale", 2.0
                    "far", 9.0 ]
          yield!
              family
                  "t"
                  ("StudentT", [ "nu", 3.0 ])
                  5
                  [ "far-below", -40.0
                    "below", -1.0
                    "zero", 0.0
                    "above", 2.5
                    "square-overflows", 1e160 ]
          yield!
              family
                  "chi-square"
                  ("ChiSquare", [ "k", 4.0 ])
                  6
                  [ "zero", 0.0; "small", 0.01; "middle", 3.0; "far", 30.0 ]
          yield!
              family
                  "f"
                  ("FisherF", [ "d1", 3.0; "d2", 7.0 ])
                  7
                  [ "zero", 0.0; "small", 0.01; "one", 1.0; "above", 9.0; "far", 1e6 ]
          yield!
              family
                  "uniform"
                  ("Uniform", [ "lower", -1.0; "upper", 3.0 ])
                  8
                  [ "below-support", -2.0
                    "lower", -1.0
                    "inside", 0.0
                    "near-upper", 2.999
                    "upper", 3.0
                    "above-support", 5.0 ]

          // ---- the discrete families, each at an ordinary value ----
          yield!
              family
                  "bernoulli"
                  ("Bernoulli", [ "p", 0.3 ])
                  9
                  [ "below-support", -1.0; "zero", 0.0; "one", 1.0; "above-support", 2.0 ]
          yield!
              family
                  "binomial"
                  ("Binomial", [ "n", 10.0; "p", 0.3 ])
                  10
                  [ "below-support", -1.0
                    "zero", 0.0
                    "mode", 3.0
                    "high", 8.0
                    "n", 10.0
                    "above-support", 11.0 ]
          yield!
              family
                  "poisson"
                  ("Poisson", [ "rate", 4.5 ])
                  11
                  [ "below-support", -1.0; "zero", 0.0; "mode", 4.0; "far", 20.0; "deep", 60.0 ]
          yield!
              family
                  "negative-binomial"
                  ("NegativeBinomial", [ "r", 2.5; "p", 0.4 ])
                  12
                  [ "below-support", -1.0; "zero", 0.0; "middle", 3.0; "far", 40.0 ]
          yield!
              family
                  "geometric"
                  ("Geometric", [ "p", 0.2 ])
                  13
                  [ "below-support", -1.0; "zero", 0.0; "middle", 3.0; "far", 60.0 ]
          yield!
              family
                  "hypergeometric"
                  ("Hypergeometric", [ "population", 50.0; "successes", 20.0; "draws", 40.0 ])
                  14
                  [ "below-support", 9.0
                    "low", 10.0
                    "middle", 16.0
                    "above-mean", 17.0
                    "high", 20.0
                    "above-support", 21.0 ]

          // ---- the gamma at a shape near zero and very large; the exponential ----
          let nearZero = ("Gamma", [ "shape", 0.001; "scale", 1.0 ])

          yield! at "gamma-shape-near-zero" nearZero [ "1e-300", 1e-300; "1e-10", 1e-10; "half", 0.5; "five", 5.0 ]

          yield!
              quantiles "gamma-shape-near-zero" nearZero [ "half", 0.5; "99-percent", 0.99; "upper-1e-10", 1.0 - 1e-10 ]

          yield! moments "gamma-shape-near-zero" nearZero
          let large = ("Gamma", [ "shape", 1e5; "scale", 0.01 ])

          yield! at "gamma-shape-1e5" large [ "below", 990.0; "mean", 1000.0; "above", 1010.0; "far-above", 1030.0 ]

          yield! quantiles "gamma-shape-1e5" large [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]
          let million = ("Gamma", [ "shape", 1e6; "scale", 1.0 ])
          yield! at "gamma-shape-million" million [ "mean", 1e6; "above", 1003000.0 ]
          yield! quantiles "gamma-shape-million" million [ "half", 0.5 ]
          let exponential = ("Gamma", [ "shape", 1.0; "scale", 2.0 ])
          yield! at "exponential" exponential [ "zero", 0.0; "tiny", 0.001; "scale", 2.0; "far", 30.0 ]
          yield! quantiles "exponential" exponential [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]

          // ---- the beta with both parameters below one, and with one large ----
          let arcsine = ("Beta", [ "a", 0.5; "b", 0.5 ])

          yield!
              at
                  "beta-arcsine"
                  arcsine
                  [ "zero", 0.0
                    "1e-10", 1e-10
                    "quarter", 0.25
                    "half", 0.5
                    "near-one", 0.999999
                    "one", 1.0 ]

          yield! quantiles "beta-arcsine" arcsine levels
          yield! moments "beta-arcsine" arcsine
          let skewed = ("Beta", [ "a", 0.01; "b", 0.3 ])
          yield! at "beta-small-parameters" skewed [ "1e-20", 1e-20; "half", 0.5; "high", 0.99 ]
          yield! quantiles "beta-small-parameters" skewed [ "2.5-percent", 0.025; "half", 0.5; "97.5-percent", 0.975 ]
          let steep = ("Beta", [ "a", 500.0; "b", 1.5 ])
          yield! at "beta-large-a" steep [ "low", 0.98; "high", 0.99; "near-one", 0.9999 ]
          yield! quantiles "beta-large-a" steep [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]

          // ---- the Weibull below a shape of one; the t's limits; the F at its density's corner ----
          let heavy = ("Weibull", [ "shape", 0.5; "scale", 1.0 ])
          yield! at "weibull-shape-half" heavy [ "zero", 0.0; "1e-12", 1e-12; "one", 1.0; "far", 400.0 ]
          yield! quantiles "weibull-shape-half" heavy [ "1e-10", 1e-10; "upper-1e-10", 1.0 - 1e-10 ]
          yield! moments "weibull-shape-half" heavy
          let nearNormal = ("StudentT", [ "nu", 1e6 ])
          yield! at "t-million" nearNormal [ "below", -1.5; "above", 1.5; "far", 6.5 ]
          yield! moments "t-million" nearNormal
          let cauchy = ("StudentT", [ "nu", 1.0 ])
          yield! at "t-cauchy" cauchy [ "one", 1.0; "far", 1e8 ]
          yield! moments "t-cauchy" cauchy
          yield! moments "t-two-and-a-half" ("StudentT", [ "nu", 2.5 ])
          yield! moments "t-three-and-a-half" ("StudentT", [ "nu", 3.5 ])
          yield! moments "t-five" ("StudentT", [ "nu", 5.0 ])
          let chiOne = ("ChiSquare", [ "k", 1.0 ])
          yield! at "chi-square-one" chiOne [ "zero", 0.0; "1e-8", 1e-8; "one", 1.0 ]
          let fTwo = ("FisherF", [ "d1", 2.0; "d2", 5.0 ])
          yield! at "f-two-five" fTwo [ "zero", 0.0; "one", 1.0 ]
          yield! moments "f-two-five" fTwo
          yield! moments "f-three-seven" ("FisherF", [ "d1", 3.0; "d2", 7.0 ])
          yield! moments "f-three-nine" ("FisherF", [ "d1", 3.0; "d2", 9.0 ])
          yield! moments "f-three-two" ("FisherF", [ "d1", 3.0; "d2", 2.0 ])
          let standard = ("Normal", [ "mean", 0.0; "sd", 1.0 ])
          yield! at "normal-standard" standard [ "tail-1e-10", -6.5; "upper", 8.25 ]
          yield! quantiles "normal-standard" standard [ "1e-300", 1e-300; "2.5-percent", 0.025 ]

          // ---- the binomial with p near zero and near one, and a large n ----
          let rare = ("Binomial", [ "n", 1e6; "p", 1e-6 ])
          yield! at "binomial-rare" rare [ "zero", 0.0; "one", 1.0; "five", 5.0; "twelve", 12.0 ]
          yield! quantiles "binomial-rare" rare levels
          yield! moments "binomial-rare" rare
          let nearCertain = ("Binomial", [ "n", 1000.0; "p", 0.999 ])
          yield! at "binomial-near-certain" nearCertain [ "low", 990.0; "mode", 999.0; "n", 1000.0 ]

          yield!
              quantiles "binomial-near-certain" nearCertain [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]

          let fair = ("Binomial", [ "n", 100000.0; "p", 0.5 ])
          yield! at "binomial-large-n" fair [ "below", 49000.0; "mean", 50000.0; "above", 50700.0 ]
          yield! quantiles "binomial-large-n" fair [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]
          let one = ("Binomial", [ "n", 1.0; "p", 0.3 ])
          yield! at "binomial-one-trial" one [ "zero", 0.0; "one", 1.0 ]
          let certain = ("Binomial", [ "n", 10.0; "p", 1.0 ])
          yield! at "binomial-certain" certain [ "nine", 9.0; "ten", 10.0 ]
          yield! quantiles "binomial-certain" certain [ "zero", 0.0; "half", 0.5; "one", 1.0 ]
          yield! moments "binomial-certain" certain

          // ---- the Poisson with a rate near zero and of a million ----
          let faint = ("Poisson", [ "rate", 1e-8 ])
          yield! at "poisson-rate-near-zero" faint [ "zero", 0.0; "one", 1.0; "two", 2.0 ]
          yield! quantiles "poisson-rate-near-zero" faint [ "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]
          yield! moments "poisson-rate-near-zero" faint
          let busy = ("Poisson", [ "rate", 1e6 ])
          yield! at "poisson-rate-million" busy [ "below", 993000.0; "mean", 1e6; "above", 1006500.0 ]
          yield! quantiles "poisson-rate-million" busy [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]

          // ---- the Poisson median on both sides of the rate where the incomplete gamma function's
          //      series stops settling in 65536 terms: answered below, NaN beyond, never a number read
          //      past a NaN ----
          let settled = ("Poisson", [ "rate", 8.12e7 ])
          yield! quantiles "poisson-rate-81.2-million" settled [ "half", 0.5 ]
          let unsettled = ("Poisson", [ "rate", 8.2e7 ])
          yield! quantiles "poisson-rate-82-million" unsettled [ "half", 0.5 ]

          // ---- the negative binomial and the geometric at their corners ----
          let almostSure = ("NegativeBinomial", [ "r", 0.1; "p", 0.999 ])
          yield! at "negative-binomial-near-certain" almostSure [ "zero", 0.0; "one", 1.0; "three", 3.0 ]
          let longWait = ("NegativeBinomial", [ "r", 50.0; "p", 0.01 ])
          yield! at "negative-binomial-long-wait" longWait [ "below", 4000.0; "mean", 4950.0; "above", 9000.0 ]

          yield!
              quantiles
                  "negative-binomial-long-wait"
                  longWait
                  [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]

          let sure = ("NegativeBinomial", [ "r", 3.0; "p", 1.0 ])
          yield! at "negative-binomial-certain" sure [ "zero", 0.0; "one", 1.0 ]
          yield! quantiles "negative-binomial-certain" sure [ "half", 0.5; "one", 1.0 ]
          yield! moments "negative-binomial-certain" sure
          let patient = ("Geometric", [ "p", 1e-10 ])
          yield! at "geometric-rare" patient [ "zero", 0.0; "billion", 1e9 ]
          yield! quantiles "geometric-rare" patient [ "1e-10", 1e-10; "2.5-percent", 0.025 ]

          // ---- the hypergeometric at the ends of its support, large, and on two points ----
          let survey =
              ("Hypergeometric", [ "population", 10000.0; "successes", 3000.0; "draws", 500.0 ])

          yield!
              at
                  "hypergeometric-large"
                  survey
                  [ "zero", 0.0; "below", 100.0; "mean", 150.0; "above", 200.0; "far", 300.0 ]

          yield! quantiles "hypergeometric-large" survey [ "1e-10", 1e-10; "half", 0.5; "upper-1e-10", 1.0 - 1e-10 ]
          yield! moments "hypergeometric-large" survey
          let pair = ("Hypergeometric", [ "population", 3.0; "successes", 2.0; "draws", 2.0 ])
          yield! at "hypergeometric-two-points" pair [ "one", 1.0; "two", 2.0 ]
          yield! moments "hypergeometric-two-points" pair
          let all = ("Hypergeometric", [ "population", 7.0; "successes", 7.0; "draws", 4.0 ])
          yield! at "hypergeometric-one-point" all [ "three", 3.0; "four", 4.0 ]
          yield! moments "hypergeometric-one-point" all

          // ---- a NaN argument, a probability outside the unit interval, a value no family admits ----
          let gamma = ("Gamma", [ "shape", 2.5; "scale", 1.5 ])
          yield! at "gamma" gamma [ "nan", nan ]
          yield! quantiles "gamma" gamma [ "below-zero", -0.125; "above-one", 1.125; "nan", nan ]
          let poisson = ("Poisson", [ "rate", 4.5 ])
          yield! quantiles "poisson" poisson [ "below-zero", -0.125; "above-one", 1.125; "nan", nan ]
          let negativeScale = ("Normal", [ "mean", 0.0; "sd", -1.0 ])
          yield! at "normal-negative-sd" negativeScale [ "zero", 0.0 ]
          yield! quantiles "normal-negative-sd" negativeScale [ "half", 0.5 ]
          yield! moments "normal-negative-sd" negativeScale
          yield! draws "normal-negative-sd" negativeScale 15
          let reversed = ("Uniform", [ "lower", 3.0; "upper", -1.0 ])
          yield! at "uniform-reversed" reversed [ "zero", 0.0 ]
          let infiniteShape = ("Gamma", [ "shape", inf; "scale", 1.0 ])
          yield! at "gamma-infinite-shape" infiniteShape [ "one", 1.0 ]
          let overCertain = ("Binomial", [ "n", 10.0; "p", 1.5 ])
          yield! at "binomial-p-above-one" overCertain [ "three", 3.0 ]
          yield! quantiles "binomial-p-above-one" overCertain [ "half", 0.5 ]
          yield! moments "binomial-p-above-one" overCertain
          yield! draws "binomial-p-above-one" overCertain 16
          let noRate = ("Poisson", [ "rate", 0.0 ])
          yield! at "poisson-zero-rate" noRate [ "zero", 0.0 ]

          let overdrawn =
              ("Hypergeometric", [ "population", 10.0; "successes", 4.0; "draws", 12.0 ])

          yield! at "hypergeometric-draws-above-population" overdrawn [ "two", 2.0 ] ]

    // ---- the references -----------------------------------------------------------------------------

    /// `<op>/<family>`: the name the reference script reads and the bounds are stated by.
    let key (c: Case) : string = c.Op + "/" + c.Family

    /// The one answer of a case that is not a `sampleN`.
    let answer (c: Case) : float = List.head (answers c)

    /// Whether a case carries a reference: an op that is `referenced`, answered with a finite value
    /// that is neither zero nor, for a probability, exactly one. A quantile at a probability of zero
    /// or one is the support's end and carries none.
    let carriesReference (c: Case) : bool =
        if not (referenced c.Op) then
            false
        else
            let value = answer c
            let finite = not (Double.IsNaN value) && not (Double.IsInfinity value)
            let probability = operation c.Op = "cdf" || operation c.Op = "sf"

            let atAnEnd =
                operation c.Op = "quantile"
                && c.Input |> List.exists (fun (_, p) -> p = 0.0 || p = 1.0)

            finite && value <> 0.0 && not (probability && value = 1.0) && not atAnEnd

    /// The lines `distributions_reference.py references` reads, one per case that carries a reference:
    /// `<id> <op>/<family> <parameter bits> … <operand bits>`, and for a quantile the package's answer
    /// last (its reference is the root nearest that answer).
    let referenceCases () : string list =
        cases
        |> List.filter carriesReference
        |> List.map (fun c ->
            let operands =
                (c.Parameters @ c.Input |> List.map (snd >> ElementaryVectors.hex))
                @ (if operation c.Op = "quantile" then
                       [ ElementaryVectors.hex (answer c) ]
                   else
                       [])

            String.concat " " (c.Id :: key c :: operands))

    /// The true value for every case that carries a reference, rounded once to the nearest double:
    /// mpmath 1.4.1 at fifty digits, by `DistributionsReference/distributions_reference.py references`
    /// over `referenceCases ()`.
    let references: (string * string) list = DistributionsFamilyReferences.references

    /// The most units in the last place an operation's answer is from its reference on any vector here
    /// that carries one, by `<op>/<family>`: each a power of two at or above the worst vector
    /// (D629.1 item 9). The drawn sample's figures are in the decision.
    let referenceUlps: (string * int) list = DistributionsFamilyReferences.referenceUlps

    /// The bound a case's answer is held to.
    let boundOf (c: Case) : int =
        match referenceUlps |> List.tryFind (fun (k, _) -> k = key c) with
        | Some(_, bound) -> bound
        | None -> failwithf "no recorded bound for %s" (key c)

    // ---- the document's rows ------------------------------------------------------------------------

    let private referenceCells (c: Case) (value: float) : (string * CorpusCell) list =
        match references |> List.tryFind (fun (id, _) -> id = c.Id) with
        | None -> []
        | Some(_, h) ->
            [ "reference", CorpusFile.str h
              "ulps", CorpusFile.num (int (ElementaryVectors.ulpsApart value (ElementaryVectors.ofHex h))) ]

    let private row (c: Case) : CorpusCell =
        let hexes (cells: (string * float) list) =
            cells |> List.map (fun (n, x) -> n, CorpusFile.str (ElementaryVectors.hex x))

        let values = answers c

        let expected, reference =
            if operation c.Op = "sampleN" then
                [ "values", CorpusCell.List(values |> List.map (ElementaryVectors.hex >> CorpusFile.str)) ], []
            else
                [ "value", CorpusFile.str (ElementaryVectors.hex (List.head values)) ],
                referenceCells c (List.head values)

        CorpusCell.Row(
            [ "id", CorpusFile.str c.Id
              "op", CorpusFile.str c.Op
              "distribution", CorpusCell.Row([ "family", CorpusFile.str c.Family ] @ hexes c.Parameters)
              "input", CorpusCell.Row(hexes c.Input)
              "expected", CorpusCell.Row([ "verdict", CorpusFile.str "ok" ] @ expected) ]
            @ reference
        )

    /// The rows of the document, in file order.
    let rows () : CorpusCell list = cases |> List.map row

    /// What the document's description says of these rows.
    let description =
        " Since Phase 629 (D629.1) the document also holds the distributions as values: `op` is "
        + "`Continuous.<operation>` or `Discrete.<operation>`, `distribution` names the value by its union "
        + "case (`family`) and its parameters in the case's order, and `input` the operands (`x`; `k`; `p`; "
        + "none for a moment; `seed`, `stream` and `n` for a draw, the stream being `Rng.ofSeed seed stream`). "
        + "An integer is the float that holds it. A value is built from its case directly, so a vector may "
        + "carry one no constructor admits, which every operation answers with NaN. A `sampleN` answers "
        + "`{ verdict: ok, values }`, its draws in order, a discrete draw the float holding the integer. The "
        + "inputs are every family at an ordinary value, a gamma shape near zero and up to a million, a beta "
        + "with both parameters below one and at both sides of the incomplete beta function's switch, a "
        + "binomial with `p` near zero and near one and a large `n`, a Poisson rate near zero and of a million, "
        + "the Poisson median on both sides of the rate (about 8.12e7) beyond which the incomplete gamma function "
        + "answers NaN and the quantile with it, the hypergeometric at the ends of its support, tail probabilities to `1e-10`, and the ends of every "
        + "support. A density, a mass, a distribution function, a survival function and a continuous quantile "
        + "computed to a finite, non-zero answer carry `reference` and `ulps` as above; a discrete tail's "
        + "reference is the masses summed at fifty digits."
