module Fuaran.Compute.Tests.DistributionsFamilyTests

// ============================================================================
//  Phase 629 — the distributions as values (D629.1): the family vectors'
//  references and bounds, the hard inputs the phase names, the source rules
//  the two value modules are held to, and a handful of values worked by hand.
//
//  The laws themselves (`DistributionsLaws.laws`, fifteen since this phase) and
//  the committed document's bytes are DistributionsTests'; the node leg runs
//  both under Fable (LinearAlgebraTests).
// ============================================================================

open System
open System.IO
open Expecto
open Fuaran.Compute.Elementary
open Fuaran.Compute.Distributions

module Family = DistributionsFamilyVectors

/// The rendered document's lines, one a row (the committed file is held to them, byte for byte, by
/// DistributionsTests).
let private renderedLines = lazy (DistributionsVectors.render().Split('\n'))

let private lineOf (id: string) : string =
    let quoted = sprintf "\"id\": \"%s\"" id
    renderedLines.Value |> Array.find (fun l -> l.Contains quoted)

let private source (file: string) : string =
    File.ReadAllText(Snapshots.repoFile (Path.Combine("src", "Fuaran.Compute.Distributions", file)))

/// Code only: comment lines describe the mathematics in words.
let private codeOf (file: string) : string =
    (source file).Split('\n')
    |> Array.filter (fun l -> not (l.TrimStart().StartsWith "//"))
    |> String.concat "\n"

/// The operations that build or check a value: held by the constructor law, with no vector.
let private constructors: string list =
    [ for name in
          [ "validate"
            "normal"
            "logNormal"
            "gamma"
            "exponential"
            "erlang"
            "beta"
            "weibull"
            "studentT"
            "chiSquare"
            "fisherF"
            "uniform" ] -> "Continuous." + name
      for name in
          [ "validate"
            "bernoulli"
            "binomial"
            "poisson"
            "negativeBinomial"
            "negativeBinomialOfMean"
            "geometric"
            "hypergeometric" ] -> "Discrete." + name ]

/// `actual` is within `ulps` units in the last place of `expected`. A density or a mass is held to
/// four; a distribution function, which is one of the special functions, to their thirty-two.
let private within (ulps: int64) (expected: float) (actual: float) (what: string) =
    let apart = ElementaryVectors.ulpsApart actual expected

    if apart > ulps then
        failtestf "%s: %.17g is %d ulps from %.17g, beyond %d" what actual apart expected ulps

[<Tests>]
let tests =
    testList
        "Phase 629 - distributions as values"
        [ testCase "every operation over a value has vectors, and every constructor is the law's"
          <| fun () ->
              let ofValues =
                  DistributionsOperations.exactness
                  |> List.map fst
                  |> List.filter (fun op -> op.StartsWith "Continuous." || op.StartsWith "Discrete.")

              Expect.equal ofValues.Length 42 "the forty-two operations of the two value modules"

              let withVectors =
                  Family.cases |> List.map (fun c -> c.Op) |> List.distinct |> Set.ofList

              Expect.equal
                  (Set.ofList ofValues - withVectors)
                  (Set.ofList constructors)
                  "every operation has vectors but the constructors and validate, which the constructor law holds"

              Expect.isTrue (Set.isSubset withVectors (Set.ofList ofValues)) "no vector names an unpublished operation"

              let ids = Family.cases |> List.map (fun c -> c.Id)
              Expect.equal (List.distinct ids) ids "no family vector id is used twice"

              Expect.isEmpty
                  (Set.intersect (Set.ofList ids) (DistributionsVectors.cases |> List.map (fun c -> c.Id) |> Set.ofList))
                  "no family vector takes an id of the four families' vectors"

              Expect.isTrue (ids.Length > 900) "the family vectors are not a token set"

          testCase "every referenced family vector is within its operation's bound, and each bound is tight"
          <| fun () ->
              let computed =
                  Family.referenceCases ()
                  |> List.map (fun line -> line.Substring(0, line.IndexOf ' '))

              Expect.equal
                  (Family.references |> List.map fst)
                  computed
                  "the references are the vectors that carry one, in file order"

              Expect.isTrue (computed.Length > 400) "the referenced vectors are not a token set"

              let distances = DistributionsVectors.familyDistances ()

              for id, key, apart in distances do
                  let c = Family.cases |> List.find (fun c -> c.Id = id)
                  let bound = Family.boundOf c

                  Expect.isLessThanOrEqual
                      apart
                      (int64 bound)
                      (sprintf "%s is %d ulps from its reference; the bound of %s is %d" id apart key bound)

                  let reference = Family.references |> List.find (fun (i, _) -> i = id) |> snd

                  Expect.stringContains
                      (lineOf id)
                      (sprintf "\"reference\": \"%s\", \"ulps\": %d" reference apart)
                      (sprintf "%s states its reference and its distance" id)

              // Each bound is the power of two at or above its operation's worst vector, and the table
              // is exactly the operations that have a referenced vector.
              Expect.equal
                  (Family.referenceUlps |> List.map fst)
                  (distances |> List.map (fun (_, key, _) -> key) |> List.distinct)
                  "the bounds are stated for the operations with a referenced vector, in file order"

              for key, bound in Family.referenceUlps do
                  let worst =
                      distances
                      |> List.filter (fun (_, k, _) -> k = key)
                      |> List.map (fun (_, _, apart) -> apart)
                      |> List.max

                  Expect.isTrue
                      (if bound = 1 then worst <= 1L else worst * 2L > int64 bound)
                      (sprintf "the bound %d of %s is the power of two at or above its worst vector, %d" bound key worst)

              // Every family has a referenced vector of each of its four operations and its quantile.
              let keys = Family.referenceUlps |> List.map fst |> Set.ofList

              for kind, families, operations in
                  [ "Continuous",
                    [ "Normal"
                      "LogNormal"
                      "Gamma"
                      "Beta"
                      "Weibull"
                      "StudentT"
                      "ChiSquare"
                      "FisherF"
                      "Uniform" ],
                    [ "pdf"; "cdf"; "sf"; "quantile" ]
                    "Discrete",
                    [ "Bernoulli"
                      "Binomial"
                      "Poisson"
                      "NegativeBinomial"
                      "Geometric"
                      "Hypergeometric" ],
                    [ "pmf"; "cdf"; "sf" ] ] do
                  for family in families do
                      for operation in operations do
                          let key = sprintf "%s.%s/%s" kind operation family
                          Expect.isTrue (Set.contains key keys) (sprintf "%s has a referenced vector" key)

          testCase "the hard inputs the phase names are vectors"
          <| fun () ->
              let has (what: string) (test: Family.Case -> bool) =
                  Expect.isTrue (Family.cases |> List.exists test) what

              let parameter (c: Family.Case) (name: string) : float =
                  c.Parameters
                  |> List.tryFind (fun (n, _) -> n = name)
                  |> Option.map snd
                  |> Option.defaultValue nan

              let input (c: Family.Case) (name: string) : float =
                  c.Input
                  |> List.tryFind (fun (n, _) -> n = name)
                  |> Option.map snd
                  |> Option.defaultValue nan

              has "a gamma shape near zero" (fun c -> c.Family = "Gamma" && parameter c "shape" <= 0.001)
              has "a gamma shape of a million" (fun c -> c.Family = "Gamma" && parameter c "shape" >= 1e6)

              has "a beta with both parameters below one" (fun c ->
                  c.Family = "Beta" && parameter c "a" < 1.0 && parameter c "b" < 1.0)

              // Beta (2, 3): the incomplete beta function's switch is at (a + 1) / (a + b + 2) = 3/7.
              has "a beta just below the switch" (fun c -> c.Family = "Beta" && input c "x" = 0.42857142857142855)
              has "a beta just above the switch" (fun c -> c.Family = "Beta" && input c "x" = 0.4285714285714286)

              has "a binomial p near zero at a large n" (fun c ->
                  c.Family = "Binomial" && parameter c "p" <= 1e-6 && parameter c "n" >= 1e6)

              has "a binomial p near one" (fun c ->
                  c.Family = "Binomial" && parameter c "p" >= 0.999 && parameter c "p" < 1.0)

              has "a Poisson rate near zero" (fun c -> c.Family = "Poisson" && parameter c "rate" <= 1e-8)
              has "a Poisson rate of a million" (fun c -> c.Family = "Poisson" && parameter c "rate" >= 1e6)

              // Hypergeometric (50, 20, 40): the support is 10 .. 20.
              for k in [ 9.0; 10.0; 20.0; 21.0 ] do
                  has (sprintf "the hypergeometric at %g, an end of its support or one beyond" k) (fun c ->
                      c.Id.StartsWith "value-hypergeometric-"
                      && c.Op = "Discrete.cdf"
                      && input c "k" = k)

              for family in Family.cases |> List.map (fun c -> c.Family) |> List.distinct do
                  for p in [ 1e-10; 1.0 - 1e-10 ] do
                      has (sprintf "the %s quantile at a tail probability of 1e-10 (p = %.17g)" family p) (fun c ->
                          c.Family = family && c.Op.EndsWith ".quantile" && input c "p" = p)

                  has (sprintf "a seeded sampleN of the %s" family) (fun c ->
                      c.Family = family && c.Op.EndsWith ".sampleN" && input c "n" = 8.0)

              Expect.equal
                  (Family.cases |> List.map (fun c -> c.Family) |> List.distinct |> List.length)
                  15
                  "the fifteen families"

          testCase "a seeded draw replays, and another stream draws other values"
          <| fun () ->
              let gamma = Continuous.Gamma(2.5, 1.5)
              let first = Continuous.sampleN gamma (Rng.ofSeed 629L 2) 64
              let again = Continuous.sampleN gamma (Rng.ofSeed 629L 2) 64
              let other = Continuous.sampleN gamma (Rng.ofSeed 629L 3) 64

              Expect.equal
                  (first |> Array.map BitConverter.DoubleToInt64Bits)
                  (again |> Array.map BitConverter.DoubleToInt64Bits)
                  "one seed and stream draw the same bits"

              Expect.notEqual first other "another stream draws other values"

              Expect.isTrue
                  (first |> Array.forall (fun x -> x > 0.0 && x < infinity))
                  "every draw is inside the support"

              let poisson = Discrete.Poisson 4.5

              Expect.equal
                  (Discrete.sampleN poisson (Rng.ofSeed 629L 11) 64)
                  (Discrete.sampleN poisson (Rng.ofSeed 629L 11) 64)
                  "a discrete draw replays"

              // The committed document carries the draws themselves: the row's eight values are these.
              let row = lineOf "value-gamma-sampleN-seeded"

              for x in Continuous.sampleN gamma (Rng.ofSeed 629L 2) 8 do
                  Expect.stringContains row (ElementaryVectors.hex x) "the committed sampleN row holds the draw"

              Expect.throws
                  (fun () -> Continuous.sampleN gamma (Rng.ofSeed 629L 2) -1 |> ignore)
                  "a negative n is refused"

              Expect.throws
                  (fun () -> Discrete.sampleN poisson (Rng.ofSeed 629L 2) -1 |> ignore)
                  "a negative n is refused"

          testCase "the value modules reach no host mathematics call and write no loop"
          <| fun () ->
              let hostCall =
                  Text.RegularExpressions.Regex(
                      @"Math\.\w+|(?<![\w.])(exp|log|log10|log2|pown|floor|ceil|round|truncate|abs|sin|cos|tan|sinh|cosh|tanh|atan|atan2|asin|acos)\s+[\w(]|\*\*"
                  )

              for file in [ "Continuous.fs"; "Discrete.fs" ] do
                  let code = codeOf file

                  Expect.isEmpty
                      (hostCall.Matches code
                       |> Seq.map (fun m -> m.Value)
                       |> Seq.distinct
                       |> List.ofSeq)
                      (sprintf "no host mathematics call in %s: exp, ln and pow are Elementary's" file)

                  Expect.isFalse
                      (Text.RegularExpressions.Regex.IsMatch(code, @"\bwhile\b|\bfor\b|\blet\s+rec\b|\bmutable\b"))
                      (sprintf "no loop is written in %s: every iteration is the solvers'" file)

              let continuous = codeOf "Continuous.fs"
              let discrete = codeOf "Discrete.fs"

              // The upper tails and the upper quantiles read the complementary kernels (Phase 632).
              Expect.isTrue
                  (continuous.Contains "Special.regularizedBetaComplement a b x")
                  "the beta survival function is the complement, read directly"

              Expect.isTrue
                  (continuous.Contains "Special.inverseRegularizedBetaComplement a b (1.0 - p)")
                  "the beta quantile above one half is the complement's inverse"

              Expect.isTrue (continuous.Contains "Special.regularizedGammaQ") "the gamma survival function is Q"

              Expect.isTrue
                  (discrete.Contains "Special.regularizedBetaComplement (float k + 1.0) (float n - float k) p"
                   && discrete.Contains "Special.regularizedBetaComplement r (float k + 1.0) p")
                  "the binomial distribution function and the negative binomial survival function are the complement"

              Expect.isTrue
                  (discrete.Contains "Root.integerSearch")
                  "the discrete quantile is the solvers' integer search"

              Expect.isTrue (discrete.Contains "Damped.iterate") "the hypergeometric sum is the solvers' iteration"

              // The package depends on the elementary functions and the solvers only.
              let referenced =
                  typeof<Continuous>.Assembly.GetReferencedAssemblies()
                  |> Array.map (fun a -> a.Name)
                  |> Array.filter (fun n -> n.StartsWith "Fuaran.")
                  |> Array.sort

              Expect.equal
                  referenced
                  [| "Fuaran.Compute.Elementary"; "Fuaran.Compute.Solvers" |]
                  "the package reads Elementary and Solvers, and no other package of the workspace"

          testCase "values worked by hand"
          <| fun () ->
              let binomial = Discrete.Binomial(10, 0.5)
              within 4L (252.0 / 1024.0) (Discrete.pmf binomial 5) "C(10, 5) / 2^10"
              within 32L (638.0 / 1024.0) (Discrete.cdf binomial 5) "the sum of C(10, j) to five is 638"
              within 32L (386.0 / 1024.0) (Discrete.sf binomial 5) "and 386 above"
              Expect.equal (Discrete.quantile binomial 0.5) 5.0 "the median of ten fair trials"
              Expect.equal (Discrete.quantile binomial 0.63) 6.0 "638/1024 is below 0.63"
              Expect.equal (Discrete.mean binomial) 5.0 "n p"
              Expect.equal (Discrete.variance binomial) 2.5 "n p (1 - p)"
              Expect.equal (Discrete.skewness binomial) 0.0 "a fair binomial is symmetric"
              within 2L -0.2 (Discrete.excessKurtosis binomial) "(1 - 6 p q) / (n p q)"

              // Hypergeometric (5, 2, 2): C(2, k) C(3, 2 - k) / C(5, 2) is 3/10, 6/10 and 1/10.
              let urn = Discrete.Hypergeometric(5, 2, 2)
              within 4L 0.3 (Discrete.pmf urn 0) "3/10"
              within 4L 0.6 (Discrete.pmf urn 1) "6/10"
              within 4L 0.1 (Discrete.pmf urn 2) "1/10"
              within 32L 0.9 (Discrete.cdf urn 1) "9/10"
              within 2L 0.8 (Discrete.mean urn) "n K / N"

              let poisson = Discrete.Poisson 1.0
              within 2L 0.36787944117144233 (Discrete.pmf poisson 0) "1/e"
              within 4L 0.36787944117144233 (Discrete.pmf poisson 1) "1/e"
              within 32L 0.7357588823428847 (Discrete.cdf poisson 1) "2/e"

              let geometric = Discrete.Geometric 0.5
              within 2L 0.125 (Discrete.pmf geometric 2) "(1/2)^3"
              within 2L 0.875 (Discrete.cdf geometric 2) "1 - (1/2)^3"

              Expect.equal
                  (Discrete.quantile geometric 0.8)
                  2.0
                  "the smallest k that reaches 0.8: 3/4 is below it and 7/8 above"

              let waiting = Continuous.Gamma(1.0, 2.0)
              within 2L 1.3862943611198906 (Continuous.quantile waiting 0.5) "the exponential's median, scale ln 2"
              within 32L 0.6321205588285577 (Continuous.cdf waiting 2.0) "1 - 1/e"
              within 32L 0.36787944117144233 (Continuous.sf waiting 2.0) "1/e"
              Expect.equal (Continuous.pdf waiting 0.0) 0.5 "the density at zero is the rate"
              Expect.equal (Continuous.skewness waiting) 2.0 "2 / sqrt shape"
              Expect.equal (Continuous.excessKurtosis waiting) 6.0 "6 / shape"

              let normal = Continuous.Normal(1.5, 2.0)
              Expect.equal (Continuous.cdf normal 1.5) 0.5 "half the mass is below the mean"
              Expect.equal (Continuous.quantile normal 0.5) 1.5 "the median is the mean"
              within 2L 0.19947114020071635 (Continuous.pdf normal 1.5) "1 / (2 sqrt (2 pi))"

              let uniform = Continuous.Uniform(-1.0, 3.0)
              Expect.equal (Continuous.quantile uniform 0.25) 0.0 "a quarter of the way"
              Expect.equal (Continuous.cdf uniform 0.0) 0.25 "a quarter of the mass"
              Expect.equal (Continuous.pdf uniform 0.0) 0.25 "one over the width"
              Expect.equal (Continuous.mean uniform) 1.0 "the midpoint"
              within 2L (16.0 / 12.0) (Continuous.variance uniform) "width^2 / 12"
              within 2L -1.2 (Continuous.excessKurtosis uniform) "-6/5"

              let beta = Continuous.Beta(2.0, 3.0)
              within 4L 1.728 (Continuous.pdf beta 0.4) "12 x (1 - x)^2"
              within 32L 0.5248 (Continuous.cdf beta 0.4) "6 x^2 - 8 x^3 + 3 x^4"
              Expect.equal (Continuous.mean beta) 0.4 "a / (a + b)"
              within 2L 0.04 (Continuous.variance beta) "a b / ((a + b)^2 (a + b + 1))"

              // The Weibull of shape one is the exponential, and of shape two the Rayleigh.
              within 4L 0.36787944117144233 (Continuous.sf (Continuous.Weibull(1.0, 2.0)) 2.0) "1/e"
              within 4L 0.8862269254527580 (Continuous.mean (Continuous.Weibull(2.0, 1.0))) "sqrt pi / 2"

              let logNormal = Continuous.LogNormal(0.0, 1.0)
              Expect.equal (Continuous.cdf logNormal 1.0) 0.5 "the median is exp mu"
              within 2L 1.6487212707001282 (Continuous.mean logNormal) "sqrt e"

              // The moments that do not exist, and the ones that diverge.
              Expect.isTrue (Double.IsNaN(Continuous.mean (Continuous.StudentT 1.0))) "the Cauchy has no mean"

              Expect.equal
                  (Continuous.variance (Continuous.StudentT 2.0))
                  infinity
                  "the t at two has an infinite variance"

              Expect.equal (Continuous.variance (Continuous.StudentT 3.0)) 3.0 "nu / (nu - 2)"
              Expect.equal (Continuous.excessKurtosis (Continuous.StudentT 5.0)) 6.0 "6 / (nu - 4)"
              Expect.equal (Continuous.mean (Continuous.FisherF(3.0, 2.0))) infinity "the F mean diverges at d2 = 2"
              Expect.equal (Continuous.mean (Continuous.FisherF(3.0, 4.0))) 2.0 "d2 / (d2 - 2)" ]
