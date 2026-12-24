module Fuaran.Compute.Tests.GlmSolversTests

// ============================================================================
//  Phase 634 (DECISIONS.md D80): `Glm` calls the solvers. Its IRLS is one
//  call of `Damped.iterate` and θ's Newton one call of `Root.bracketedNewton`;
//  the hand-written loops are gone.
//
//  Phase 633's reproduction law (D77 item 9) held the solvers to those loops
//  bit for bit by transcribing what they called. With the loops deleted, the
//  transcription would only repeat `Glm`'s own calls, so it is replaced by
//  what it established: the bits `Glm.fit` answered BEFORE the swap, on every
//  case of the reference corpus (`fixtures/glm-reference/general.json`) and on
//  the authored cases that halve a step and that are refused, under three
//  controls, recorded in `fixtures/glm-reference/glm-bits.txt` by the
//  pre-swap build and compared line for line. The θ cases where the bracketed
//  Newton decides differently from the old loop are held here too.
//
//  Phase 653 (D653.1) moved three lines of it, each named there with its distance
//  from the reference before and after: the alternation reads θ's change relative to
//  max(1, θ), so counts-negbin-sqrt (defaults, tight) and counts-negbin-log (tight)
//  stop sooner.
//
//  Phase 18 (D1000018.1) moved four, each in its deviance alone and by no more than 4.5e-16 of it:
//  counts-negbin-log-fixed and counts-negbin-sqrt, defaults and tight, whose unit deviance is now
//  a difference of two terms of its own size.
//
//  Phase 22 (D1000022.1) moved twenty-two. Twenty-one in the deviance alone, by at most 2.0e-14 of it: the binomials
//  and the clotting Gamma fits under every control, and the Dobson counts under the identity and square-root links.
//  Each is as near to the deviance at its own means as before or nearer, but for clotting-gamma-identity's defaults,
//  1.4e-16 of it away before and 4.1e-16 now. One is a refusal: under three iterations
//  authored-negative-binomial-underdispersed is NotConverged 3, its Poisson start not having settled in them, where it
//  was ThetaNotConverged 0; under the other controls it is still that.
//
//  The record is regenerated only with a decision that moves those bits:
//    CORE_APPROVE_GLM_BITS=1 dotnet run --project tests/Fuaran.Compute.Math.Tests -- --filter "Phase 634 - Glm calls the solvers"
// ============================================================================

open System
open System.IO
open System.Text.Json
open Expecto
open Fuaran.Core
open Fuaran.Compute.LinearAlgebra
open Fuaran.Compute.Regression

let private hex (x: float) =
    BitConverter.DoubleToInt64Bits(x).ToString("x16")

// ---- the cases ---------------------------------------------------------------------------------

type private Case =
    { Name: string
      Family: GlmFamily
      Link: GlmLink
      X: Matrix
      Y: float[]
      W: float[] }

let private parse (s: string) : float =
    Double.Parse(s, Globalization.CultureInfo.InvariantCulture)

let private family (name: string) (theta: float option) : GlmFamily =
    match name with
    | "gaussian" -> GlmFamily.Gaussian
    | "poisson" -> GlmFamily.Poisson
    | "quasiPoisson" -> GlmFamily.QuasiPoisson
    | "gamma" -> GlmFamily.Gamma
    | "binomial" -> GlmFamily.Binomial
    | "quasiBinomial" -> GlmFamily.QuasiBinomial
    | "inverseGaussian" -> GlmFamily.InverseGaussian
    | "negativeBinomial" -> GlmFamily.NegativeBinomial theta
    | other -> failtestf "no family %s" other

let private link (name: string) : GlmLink =
    match name with
    | "identity" -> GlmLink.Identity
    | "log" -> GlmLink.Log
    | "logit" -> GlmLink.Logit
    | "probit" -> GlmLink.Probit
    | "cloglog" -> GlmLink.Cloglog
    | "inverse" -> GlmLink.Inverse
    | "inverseSquare" -> GlmLink.InverseSquare
    | "sqrt" -> GlmLink.Sqrt
    | other -> failtestf "no link %s" other

/// Every case of the reference corpus `FitGeneralTests` holds `Glm.fit` to R with.
let private referenceCases () : Case list =
    let path =
        Snapshots.repoFile (
            Path.Combine("tests", "Fuaran.Compute.Math.Tests", "fixtures", "glm-reference", "general.json")
        )

    use doc = JsonDocument.Parse(File.ReadAllText path)

    let strings (e: JsonElement) =
        [| for v in e.EnumerateArray() -> parse (v.GetString()) |]

    [ for c in doc.RootElement.GetProperty("cases").EnumerateArray() ->
          let rows = [| for r in c.GetProperty("x").EnumerateArray() -> strings r |]

          let theta =
              match c.GetProperty("theta").ValueKind with
              | JsonValueKind.Null -> None
              | _ -> Some(c.GetProperty("theta").GetDouble())

          { Name = c.GetProperty("name").GetString()
            Family = family (c.GetProperty("family").GetString()) theta
            Link = link (c.GetProperty("link").GetString())
            X = Matrix.init rows.Length rows[0].Length (fun i j -> rows[i][j])
            Y = strings (c.GetProperty "y")
            W = strings (c.GetProperty "weights") } ]

/// Authored cases for the paths the reference corpus does not reach: Poisson fits under the identity
/// link with a step that is halved back (found by a seeded search over small designs, then written
/// down), fits whose first step leaves the mean's range, a separated binomial and counts no more
/// dispersed than Poisson's. No case here exhausts its ten halvings: that refusal is held by the solver's
/// own vectors and laws, not against `Glm`.
let private authoredCases () : Case list =
    let design (xs: float list) =
        let a = List.toArray xs
        Matrix.init a.Length 2 (fun i j -> if j = 0 then 1.0 else a[i])

    let ones (n: int) = Array.create n 1.0

    [ { Name = "authored-poisson-identity-halved"
        Family = GlmFamily.Poisson
        Link = GlmLink.Identity
        X = design [ 0.0; 1.0; 2.0; 3.0; 4.0; 5.0; 6.0 ]
        Y = [| 15.0; 7.0; 17.0; 2.0; 24.0; 1.0; 37.0 |]
        W = ones 7 }
      { Name = "authored-poisson-identity-halved-late"
        Family = GlmFamily.Poisson
        Link = GlmLink.Identity
        X = design [ 0.0; 1.0; 2.0; 3.0; 4.0; 5.0; 6.0 ]
        Y = [| 6.0; 6.0; 7.0; 5.0; 1.0; 40.0; 34.0 |]
        W = ones 7 }
      { Name = "authored-poisson-identity-steep"
        Family = GlmFamily.Poisson
        Link = GlmLink.Identity
        X = design [ 0.0; 1.0; 2.0; 3.0; 4.0; 5.0; 6.0; 7.0 ]
        Y = [| 0.0; 0.0; 0.0; 1.0; 0.0; 9.0; 30.0; 80.0 |]
        W = ones 8 }
      { Name = "authored-poisson-identity-falling"
        Family = GlmFamily.Poisson
        Link = GlmLink.Identity
        X = design [ 0.0; 1.0; 2.0; 3.0; 4.0; 5.0 ]
        Y = [| 40.0; 12.0; 3.0; 0.0; 0.0; 0.0 |]
        W = ones 6 }
      { Name = "authored-gamma-inverse-wide"
        Family = GlmFamily.Gamma
        Link = GlmLink.Inverse
        X = design [ 1.0; 2.0; 3.0; 4.0; 5.0; 6.0 ]
        Y = [| 0.01; 50.0; 0.02; 80.0; 0.5; 200.0 |]
        W = ones 6 }
      { Name = "authored-binomial-separated"
        Family = GlmFamily.Binomial
        Link = GlmLink.Logit
        X = design [ 1.0; 2.0; 3.0; 4.0; 5.0; 6.0 ]
        Y = [| 0.0; 0.0; 0.0; 1.0; 1.0; 1.0 |]
        W = ones 6 }
      { Name = "authored-negative-binomial-underdispersed"
        Family = GlmFamily.NegativeBinomial None
        Link = GlmLink.Log
        X = design [ 1.0; 2.0; 3.0; 4.0; 5.0; 6.0 ]
        Y = [| 2.0; 2.0; 2.0; 2.0; 2.0; 2.0 |]
        W = ones 6 } ]

let private controls: (string * GlmControl) list =
    [ "defaults", GlmControl.defaults
      "tight", (GlmControl.create 200 1e-13).Value
      "three iterations", (GlmControl.create 3 1e-8).Value ]

/// One line per case and control: the outcome, and for a fit the bits of every compared cell.
let private render (c: Case) (label: string) (control: GlmControl) : string =
    let o = Array.zeroCreate c.X.Rows

    match Glm.fit c.Family c.Link control c.X (Vector.adopt c.Y) (Vector.adopt c.W) (Vector.adopt o) with
    | Error e -> sprintf "%s | %s | error %A" c.Name label e
    | Ok g ->
        let floats (xs: float seq) = xs |> Seq.map hex |> String.concat ","

        let coefficients =
            g.Coefficients
            |> List.map (Option.map hex >> Option.defaultValue "aliased")
            |> String.concat ","

        let optional (v: float option) =
            v |> Option.map hex |> Option.defaultValue "-"

        sprintf
            "%s | %s | ok coefficients=%s means=%s predictor=%s deviance=%s iterations=%d theta=%s thetaError=%s alternations=%d"
            c.Name
            label
            coefficients
            (floats (Vector.toArray g.Fitted))
            (floats (Vector.toArray g.LinearPredictor))
            (hex g.Deviance)
            g.Iterations
            (optional g.Theta)
            (optional g.ThetaStdError)
            g.Alternations

let private recordPath () =
    Snapshots.repoFile (Path.Combine("tests", "Fuaran.Compute.Math.Tests", "fixtures", "glm-reference", "glm-bits.txt"))

let private rendered () : string list =
    [ for c in referenceCases () @ authoredCases () do
          for label, control in controls -> render c label control ]

/// The negative binomial with θ estimated over `counts` at `x_i = i / 10`.
let private negbinUnder (control: GlmControl) (counts: float list) =
    let y = List.toArray counts
    let n = y.Length
    let x = Matrix.init n 2 (fun i j -> if j = 0 then 1.0 else float i / 10.0)

    Glm.fit
        (GlmFamily.NegativeBinomial None)
        GlmLink.Log
        control
        x
        (Vector.adopt y)
        (Vector.adopt (Array.create n 1.0))
        (Vector.adopt (Array.zeroCreate n))

let private negbin = negbinUnder GlmControl.defaults

[<Tests>]
let tests =
    testList
        "Phase 634 - Glm calls the solvers"
        [ testCase "Glm.fit answers the bits it answered before its loops became calls of the solvers"
          <| fun () ->
              let lines = rendered ()
              let path = recordPath ()

              if Environment.GetEnvironmentVariable "CORE_APPROVE_GLM_BITS" = "1" then
                  File.WriteAllText(path, String.concat "\n" lines + "\n")

              let recorded =
                  File.ReadAllText(path).Split('\n', StringSplitOptions.RemoveEmptyEntries)
                  |> List.ofArray

              Expect.equal lines.Length recorded.Length "one line per case and control"

              for now, was in List.zip lines recorded do
                  Expect.equal now was "the fit's bits, its iteration count and its refusal are unchanged"

              // The record is worth its green only if it holds fits, refusals, halvings and estimated θ.
              let count (s: string) =
                  recorded |> List.filter (fun l -> l.Contains s) |> List.length

              Expect.isGreaterThan (count "| ok ") 40 "most lines are fits"
              Expect.isGreaterThan (count "| error ") 5 "the cut runs are recorded as refusals"

              Expect.isGreaterThanOrEqual
                  (recorded
                   |> List.filter (fun l -> l.Contains "alternations=" && not (l.Contains "alternations=0"))
                   |> List.length)
                  2
                  "θ is estimated"

              Expect.isGreaterThan (count "authored-poisson-identity-halved") 0 "a run that halves is recorded"

          testCase "a rule that stops elsewhere moves the recorded cells, so the comparison sees a different decision"
          <| fun () ->
              let c = referenceCases () |> List.find (fun c -> c.Name = "dobson-poisson-sqrt")
              let loose = render c "control" (GlmControl.create 200 1e-2).Value
              let tight = render c "control" (GlmControl.create 200 1e-10).Value
              Expect.notEqual loose tight "a tighter rule stops at another fit"

          testCase "θ on data the old loop's reflection could not settle is estimated (D80)"
          <| fun () ->
              // Fifteen overdispersed counts whose θ lies near 0.4: the unbracketed Newton overshot below
              // zero, reflected and reached its cap, so the fit was refused at the first alternation.
              match negbin [ 0.0; 8.0; 0.0; 6.0; 16.0; 4.0; 0.0; 7.0; 9.0; 0.0; 0.0; 0.0; 0.0; 5.0; 2.0 ] with
              | Ok g ->
                  let theta = g.Theta.Value
                  Expect.isTrue (theta > 0.3 && theta < 0.6) (sprintf "θ near 0.4, not %g" theta)
                  Expect.isGreaterThan g.Alternations 0 "the alternation ran"
              | Error e -> failtestf "the fit was refused: %A" e

          testCase "counts the means reproduce exactly have no θ: a score of zero at the bracket's end is refused"
          <| fun () ->
              match negbin (List.replicate 12 3.0) with
              | Error(LinAlgError.ThetaNotConverged 0) -> ()
              | other -> failtestf "expected ThetaNotConverged 0, got %A" (other |> Result.map (fun g -> g.Theta)) ]

// ============================================================================
//  Phase 653 (D653.1): θ stops on a change relative to |θ| + 2⁻²⁰ below 2⁻²⁰, its start is
//  moved into the bracket, and the alternation reads θ's change relative to max(1, θ). Each
//  case is a design of the benchmark's sweep (`GlmBench.fs`, `glm` family), held to the joint
//  maximum-likelihood estimate `fixtures/glm-reference/fit_reference.py` computes at fifty digits.
// ============================================================================

[<Tests>]
let relativeRuleTests =
    let near (reference: float) (bound: float) (g: GlmFit) =
        let theta = g.Theta.Value
        let d = abs (theta - reference) / reference
        Expect.isLessThan d bound (sprintf "θ %.17g is a relative %g from the estimate %.17g" theta d reference)

    testList
        "Phase 653 - theta stops on a relative rule"
        [ testCase "small θ is good to the relative rule, not to an absolute step of 2^-13 (sweep-487)"
          <| fun () ->
              // Under the absolute step this fit answered 0.0172673; the estimate is 0.017268228074620840.
              let counts =
                  [ 0.0; 0.0; 0.0; 0.0; 0.0; 0.0; 35.0; 0.0; 0.0; 0.0; 53.0 ]
                  @ List.replicate 17 0.0
                  @ [ 128.0; 0.0; 0.0; 0.0 ]

              match negbin counts with
              | Ok g -> near 0.017268228074620840 1e-9 g
              | Error e -> failtestf "the fit was refused: %A" e

          testCase "θ in the hundreds settles: its change is read relative to θ (sweep-3132)"
          <| fun () ->
              // MASS's absolute |Δθ| < 1e-8 sits below what the score resolves at θ ≈ 252, so the
              // alternation wandered to its cap and the fit was refused ThetaNotConverged 25.
              match negbin [ 7.0; 15.0; 9.0; 15.0; 9.0; 10.0; 5.0; 7.0; 7.0; 8.0; 13.0 ] with
              | Ok g ->
                  near 252.11467541682637 1e-9 g
                  Expect.isLessThan g.Alternations GlmControl.defaults.MaxIter "the alternation settled"
              | Error e -> failtestf "the fit was refused: %A" e

          testCase
              "a moment start below the bracket's floor is moved into it, and the fit answers given the iterations (sweep-3200)"
          <| fun () ->
              // The start Σw/Σw(y/μ − 1)² is 9.6e-10, below 2⁻²⁰, where θ at the Poisson means is 3.6e-5. The
              // first fit at that θ then needs more than the default 25 iterations. The estimate is
              // 0.087224239397370244 (`large_counts_reference.py`'s method at 140 digits); to 0.58.0 the first
              // step, thrown far off and never halved, refused this fit `Separation`.
              let counts = List.replicate 9 0.0 @ [ 1.0; 10.0; 0.0; 0.0; 0.0; 0.0; 0.0; 829.0 ]

              match negbin counts with
              | Error(LinAlgError.NotConverged 25) -> ()
              | other -> failtestf "expected NotConverged 25, got %A" (other |> Result.map (fun g -> g.Theta))

              match negbinUnder (GlmControl.create 200 1e-12).Value counts with
              | Ok g -> near 0.087224239397370244 1e-9 g
              | Error e -> failtestf "the fit was refused: %A" e ]

// ============================================================================
//  The negative binomial at large counts. θ's score, information and log-likelihood read
//  ψ(θ + y) − ψ(θ), ψ′(θ) − ψ′(θ + y) and ln Γ(θ + y) − ln Γ(θ) for every count. Summed one
//  term per unit of the count, a fit at counts near 10⁶ took seconds, at 10¹⁰ did not finish,
//  and above 2⁵³ could never finish: `k + 1` no longer moves `k`. From about 10⁷ the deviance and
//  the log-likelihood were then lost in their own rounding, and fits were refused by chance; they
//  now keep their differences (D1000018.1), and a fit answers at every count.
// ============================================================================

/// `run` on a worker, and its answer if it came within `seconds`.
let private within (seconds: float) (run: unit -> 'T) : 'T option =
    let task = Threading.Tasks.Task.Run(fun () -> run ())

    if task.Wait(TimeSpan.FromSeconds seconds) then
        Some task.Result
    else
        None

/// Overdispersed counts around `scale`, at `x_i = i / 10`.
let private scaled (scale: float) =
    [ 1.0; 1.7; 0.6; 2.4; 1.1; 0.4; 1.9; 3.1; 0.8; 1.3; 2.2; 0.7 ]
    |> List.map (fun r -> Math.Round(r * scale))

[<Tests>]
let largeCountTests =
    let answered (scale: float) =
        match within 10.0 (fun () -> negbin (scaled scale)) with
        | Some r -> r
        | None -> failtestf "the fit at counts near %g did not answer within ten seconds" scale

    testList
        "negative binomial at large counts"
        [ for scale in [ 1e6; 1e8; 1e10; 1e15; 1e20; 1e100; 1e300; 1.4e307 ] ->
              testCase (sprintf "θ at counts near %g is estimated in bounded time" scale)
              <| fun () ->
                  match answered scale with
                  | Ok g ->
                      // The counts are one shape at every scale, so θ is near its value at 10⁴, 3.178.
                      let theta = g.Theta.Value
                      Expect.isTrue (abs (theta - 3.178) < 0.01) (sprintf "θ %.17g near 3.178" theta)
                      Expect.isTrue (g.ThetaStdError.Value > 0.0) "θ has a standard error"
                  | Error e -> failtestf "the fit at counts near %g was refused: %A" scale e ]

/// The θ of the measurement: `2^(k/4)`, `k` from −80 to 80, the bracket's ends among them.
let private thetaGrid = [ for k in -80 .. 80 -> Math.Pow(2.0, float k / 4.0) ]

/// The counts of the measurement: the threshold and the next count; `2^(j/4)` rounded to a whole
/// number from the threshold to the largest float; and the counts where a float's spacing passes one.
let private countGrid =
    let t = Glm.countSumClosedFrom

    [ t; t + 1.0 ]
    @ [ for j in 4 * int (Math.Log2 t) + 1 .. 4095 -> Math.Round(Math.Pow(2.0, float j / 4.0)) ]
    @ [ 9007199254740991.0; 9007199254740992.0; 9007199254740994.0; Double.MaxValue ]
    |> List.filter (fun y -> y >= t)
    |> List.distinct

/// `Glm.gammaLnRemainder` in the terms it is defined by, `Σ_{k<y} ln(θ + k) + θ·ln θ − (θ + y)·ln(θ + y) + y − 16`,
/// whose rounding is that of `y·ln y`.
let private termwiseRemainder (theta: float) (y: float) : float =
    let ln = Fuaran.Compute.Elementary.Elementary.ln
    let mutable acc = 0.0
    let mutable k = 0.0

    while k < y do
        acc <- acc + ln (theta + k)
        k <- k + 1.0

    acc + theta * ln theta - (theta + y) * ln (theta + y) + y - 16.0

/// One line per (θ, count): `<θ> <y> <ψ(θ+y) − ψ(θ)> <ψ′(θ) − ψ′(θ+y)> <the log-gamma remainder>`, each a bit
/// pattern. `closed`: the grid, then `draws` pairs drawn log-uniformly over the bracket and the counts.
/// `drawn`: `draws` pairs with full random mantissas, a quarter from each of four strata — θ over the
/// whole bracket or over `[2⁻²⁰, 2⁻⁶]`, where the error is largest, crossed with counts over `[2¹⁰, 2¹⁰²⁴)` or
/// `[2¹⁰, 2¹³)`; θ is `2^u` and the count `⌊2^v⌋`, `u` and `v` uniform. `finite`: the finite sums at counts up
/// to `2¹⁶`, to measure them by.
let countSumCases (mode: string) (draws: int) : seq<string> =
    let g = Fuaran.Compute.Elementary.Rng.ofSeed 1000013L 0

    let uniform () =
        Fuaran.Compute.Elementary.Rng.uniform53 g

    let finite = (mode = "finite")

    let line (theta: float) (y: float) =
        let (s1, s2), l =
            if finite then
                Glm.finiteCountSums theta y, termwiseRemainder theta y
            else
                (Glm.digammaCountSum theta y, Glm.trigammaCountSum theta y), Glm.gammaLnRemainder theta y

        String.Join(" ", [ hex theta; hex y; hex s1; hex s2; hex l ])

    let between (lo: float) (hi: float) = lo + (hi - lo) * uniform ()
    let drawTheta () = Math.Pow(2.0, between -20.0 20.0)
    let low = Math.Log2 Glm.countSumClosedFrom

    match mode with
    | "finite" ->
        seq {
            for theta in thetaGrid |> List.filter (fun t -> t = 1.0 || Math.Abs(Math.Log2 t % 2.0) = 0.0) do
                for j in 0..64 -> line theta (Math.Round(Math.Pow(2.0, float j / 4.0)))

            for _ in 1..draws -> line (drawTheta ()) (Math.Round(Math.Pow(2.0, 16.0 * uniform ())))
        }
    | "drawn" ->
        seq {
            for i in 0 .. draws - 1 do
                let small = i % 2 = 1
                let near = (i / 2) % 2 = 1

                let theta =
                    Math.Pow(2.0, (if small then between -20.0 -6.0 else between -20.0 20.0))

                let y =
                    Math.Floor(Math.Pow(2.0, (if near then between low 13.0 else between low 1024.0)))

                yield line theta (if Double.IsInfinity y then Double.MaxValue else y)
        }
    | _ ->
        let top = Math.Log2 Double.MaxValue

        seq {
            for theta in thetaGrid do
                for y in countGrid -> line theta y

            for _ in 1..draws ->
                let theta = drawTheta ()
                let y = Math.Round(Math.Pow(2.0, low + (top - low) * uniform ()))
                line theta (if Double.IsInfinity y then Double.MaxValue else y)
        }

/// The derived bound of each sum (ψ, ψ′, the log-gamma remainder), in units of `2⁻⁵³` relative to the sum: a
/// first-order worst case over every rounding the sixteen summed terms and the closed form make, `Elementary.ln`
/// within one unit in the last place (0.57.1's release entry gives the accounting of the first two, D1000018.1
/// the third's).
let private countSumBound = [| 18.0; 20.0; 20.0 |]

/// The measured worst of each sum, in units of `2⁻⁵³`: ψ's and ψ′'s over 2400000 pairs drawn with full random
/// mantissas (`--count-sums-cases drawn 2400000`), the remainder's over 300000.
let private countSumMeasured = [| 9.868; 9.818; 5.972 |]

let private unit53 = 1.0 / 9007199254740992.0

let private fromHex (h: string) =
    BitConverter.Int64BitsToDouble(Convert.ToInt64(h, 16))

/// The recorded reference: `<θ> <y> <ψ> <ψ′> <the log-gamma remainder>` a line.
let private countSumReference () =
    File.ReadAllLines(
        Snapshots.repoFile (
            Path.Combine("tests", "Fuaran.Compute.Math.Tests", "fixtures", "glm-reference", "count-sums.txt")
        )
    )
    |> Array.filter (fun l -> l.Length > 0 && not (l.StartsWith "#"))
    |> Array.map (fun l -> l.Split ' ' |> Array.map fromHex)

/// The distance of `answer` from `reference` in units of `2⁻⁵³` relative to the reference; infinite
/// where the answer is.
let private distance (answer: float) (reference: float) =
    if Double.IsInfinity answer then
        infinity
    else
        abs (answer - reference) / abs reference / unit53

[<Tests>]
let countSumTests =
    testList
        "negative binomial count sums"
        [ testCase "below the threshold ψ's and ψ′'s sums are the finite sums, bit for bit"
          <| fun () ->
              for theta in thetaGrid do
                  for y in [ 0.0; 1.0; 2.0; 17.0; 255.0; 829.0; Glm.countSumClosedFrom - 1.0 ] do
                      let s1, s2 = Glm.finiteCountSums theta y

                      Expect.equal
                          (hex (Glm.digammaCountSum theta y), hex (Glm.trigammaCountSum theta y))
                          (hex s1, hex s2)
                          (sprintf "θ %.17g, y %g" theta y)

          testCase "from the threshold each sum is within its derived bound, and reaches its measured worst"
          <| fun () ->
              let rows = countSumReference ()
              Expect.isGreaterThan rows.Length 440 "the recorded points are read"
              let worst = Array.zeroCreate 3

              for r in rows do
                  let theta, y = r[0], r[1]

                  let answers =
                      [| Glm.digammaCountSum theta y
                         Glm.trigammaCountSum theta y
                         Glm.gammaLnRemainder theta y |]

                  for i in 0..2 do
                      let d = distance answers[i] r[2 + i]

                      Expect.isLessThanOrEqual
                          d
                          countSumBound[i]
                          (sprintf "sum %d at θ %.17g, y %.17g: %.17g against %.17g" i theta y answers[i] r[2 + i])

                      worst[i] <- max worst[i] d

              // Held from below too: the recorded points include the measured worst, and the distance from
              // the reference rounded once is within one unit of the true distance (half a unit in the last
              // place of the reference), so a sum that moved, or a fixture that stopped reaching its worst, is seen.
              for i in 0..2 do
                  Expect.isGreaterThan
                      worst[i]
                      (countSumMeasured[i] - 1.0)
                      (sprintf "sum %d reaches its measured worst, %.3f: %.3f" i countSumMeasured[i] worst[i])

          testCase "the finite sum the closed form replaces is outside the bound just above the threshold"
          <| fun () ->
              // The comparison can fail: at the recorded points with counts below 2¹², the finite sum,
              // a term per unit, is further than the bound from the reference for some sum.
              let outside =
                  countSumReference ()
                  |> Array.filter (fun r -> r[1] < 4096.0)
                  |> Array.exists (fun r ->
                      let s1, s2 = Glm.finiteCountSums r[0] r[1]

                      distance s1 r[2] > countSumBound[0]
                      || distance s2 r[3] > countSumBound[1]
                      || distance (termwiseRemainder r[0] r[1]) r[4] > countSumBound[2])

              Expect.isTrue outside "the bound tells the closed form from the finite sum"

          testCase "the closed form's work does not grow with the count"
          <| fun () ->
              match
                  within 5.0 (fun () ->
                      [ for y in countGrid -> Glm.gammaLnRemainder 0.5 y + Glm.digammaCountSum 0.5 y ])
              with
              | Some sums -> Expect.equal sums.Length countGrid.Length "every count answered"
              | None -> failtest "the sums over every count did not answer within five seconds" ]

// ============================================================================
//  D1000018.1: the negative binomial's deviance keeps its difference at any count. Its half is
//  `y·ln q − θ·ln r`, `q = y(μ + θ)/(μ(y + θ))` and `r = (y + θ)/(μ + θ)`, whose terms are of the size
//  of `min(y, θ)` times the relative residual, where the textbook form's are of the size of `y − μ`.
// ============================================================================

/// `draws` lines `<θ> <y> <μ> <half the unit deviance>`, each a bit pattern: θ over its bracket, or for every
/// other draw over `[10⁻³⁰, 10¹⁰⁰]`; the count zero for one draw in sixteen, and otherwise `⌊2^v⌋` with `v` over
/// `[0, 1024)` or `[0, 64)`; the mean next to the count (`y(1 ± 2^−s)`, `s` to 52), up to `2⁶⁰` times off it, or
/// drawn apart from it, above `y/10³⁰⁰` (below `10³⁰⁰·θ` at a zero count), so that no ratio passes the float range.
let halfDevianceCases (draws: int) : seq<string> =
    let g = Fuaran.Compute.Elementary.Rng.ofSeed 1000018L 0

    let between (lo: float) (hi: float) =
        lo + (hi - lo) * Fuaran.Compute.Elementary.Rng.uniform53 g

    let power (b: float) (e: float) = min Double.MaxValue (Math.Pow(b, e))

    seq {
        for i in 0 .. draws - 1 do
            let theta =
                if i % 2 = 0 then
                    power 2.0 (between -20.0 20.0)
                else
                    power 10.0 (between -30.0 100.0)

            let y =
                if (i / 2) % 16 = 0 then
                    0.0
                elif (i / 2) % 2 = 0 then
                    Math.Floor(power 2.0 (between 0.0 1024.0))
                else
                    Math.Floor(power 2.0 (between 0.0 64.0))

            let sign = if between 0.0 1.0 < 0.5 then -1.0 else 1.0

            let mu =
                match (i / 32) % 4 with
                | _ when y = 0.0 -> min (1e300 * min theta 1e8) (power 2.0 (between -40.0 1024.0))
                | 0
                | 1 -> min Double.MaxValue (y * (1.0 + sign * power 2.0 (between -52.0 -1.0)))
                | 2 -> min Double.MaxValue (y * power 2.0 (between -60.0 60.0))
                | _ -> max (y / 1e300) (power 2.0 (between -40.0 1024.0))

            let h = 0.5 * Glm.unitDeviance (GlmFamily.NegativeBinomial(Some theta)) y mu
            yield String.Join(" ", [ hex theta; hex y; hex mu; hex h ])
    }

/// The derived bound of the half deviance, in units of `2⁻⁵³` of `y·|ln q| + θ·|ln r|` (D1000018.1 gives the
/// accounting), and the largest measured over 60000 drawn points (`--half-deviance-cases 60000`).
let private halfDevianceBound = 17.0

let private halfDevianceMeasured = 4.860

let private glmReference (file: string) =
    Snapshots.repoFile (Path.Combine("tests", "Fuaran.Compute.Math.Tests", "fixtures", "glm-reference", file))

/// The textbook form the deviance had to 0.58.0, halved.
let private textbookHalfDeviance (theta: float) (y: float) (mu: float) =
    let ln = Fuaran.Compute.Elementary.Elementary.ln
    let v = (y - mu) / (mu + theta)
    let w = 1.0 + v
    let l = if w = 1.0 then v else ln w * v / (w - 1.0)
    (if y = 0.0 then 0.0 else y * ln (y / mu)) - (y + theta) * l

type private LargeFit =
    { Given: float option
      Theta: float
      Coefficients: float[]
      Deviance: float
      StandardErrors: float[]
      NullDeviance: float option }

type private LargeCase =
    { Panel: string
      Design: Matrix
      Counts: float[]
      Weights: float[]
      Offset: float[]
      Fits: LargeFit list }

/// The panels and fits of a file of `fixtures/glm-reference/large_counts_reference.py`: standard library `decimal`
/// at 110 digits and more, Newton's method on the likelihood itself, nothing of `Glm`'s.
let private largeCases (file: string) : LargeCase list =
    use doc = JsonDocument.Parse(File.ReadAllText(glmReference file))

    let floats (e: JsonElement) =
        [| for v in e.EnumerateArray() -> v.GetDouble() |]

    let optional (e: JsonElement) =
        if e.ValueKind = JsonValueKind.Null then
            None
        else
            Some(e.GetDouble())

    [ for c in doc.RootElement.GetProperty("cases").EnumerateArray() ->
          let rows = [| for r in c.GetProperty("x").EnumerateArray() -> floats r |]

          { Panel = c.GetProperty("name").GetString()
            Design = Matrix.init rows.Length rows[0].Length (fun i j -> rows[i][j])
            Counts = floats (c.GetProperty "y")
            Weights = floats (c.GetProperty "weights")
            Offset = floats (c.GetProperty "offset")
            Fits =
              [ for f in c.GetProperty("fits").EnumerateArray() ->
                    { Given = optional (f.GetProperty "given")
                      Theta = f.GetProperty("theta").GetDouble()
                      Coefficients = floats (f.GetProperty "coefficients")
                      Deviance = f.GetProperty("deviance").GetDouble()
                      StandardErrors = floats (f.GetProperty "standardErrors")
                      NullDeviance = optional (f.GetProperty "nullDeviance") } ] } ]

let private fitLarge (link: GlmLink) (control: GlmControl) (c: LargeCase) (theta: float option) =
    Glm.fit
        (GlmFamily.NegativeBinomial theta)
        link
        control
        c.Design
        (Vector.adopt c.Counts)
        (Vector.adopt c.Weights)
        (Vector.adopt c.Offset)

/// The largest distance of a fit from its reference, `[| coefficient; deviance; standard error; θ |]`: a
/// coefficient's in its own standard errors, the deviance's relative to `|deviance| + 0.1` as the stopping rule
/// reads it, the other two relative.
let private distances (g: GlmFit) (f: LargeFit) : float[] =
    let relative (a: float) (b: float) = abs (a - b) / b

    [| Seq.zip3 g.Coefficients f.Coefficients f.StandardErrors
       |> Seq.map (fun (a, b, s) -> abs (a.Value - b) / s)
       |> Seq.max
       abs (g.Deviance - f.Deviance) / (f.Deviance + 0.1)
       Seq.map2 (fun (a: float option) b -> relative a.Value b) g.StdErrors f.StandardErrors
       |> Seq.max
       relative g.Theta.Value f.Theta |]

/// The eight rows `x` = 1 to 8 with counts 2, 3, 5, 4, 7, 8, 8, 11 times `scale`.
let private eightRows (scale: float) =
    { Panel = sprintf "eight rows at %g" scale
      Design = Matrix.init 8 2 (fun i j -> if j = 0 then 1.0 else float (i + 1))
      Counts = [| 2.0; 3.0; 5.0; 4.0; 7.0; 8.0; 8.0; 11.0 |] |> Array.map ((*) scale)
      Weights = Array.create 8 1.0
      Offset = Array.zeroCreate 8
      Fits = [] }

let private thetas = [ Some 0.5; Some 2.0; Some 50.0; None ]

[<Tests>]
let largeCountReferenceTests =
    let cases = lazy (largeCases "large-counts.json")
    let zeros = lazy (largeCases "zero-counts.json")
    let tight = (GlmControl.create 400 1e-12).Value

    // Every fit of a reference file under a control, each distance within its tolerance. On `cases` that is about
    // twice the largest measured, 4.6e-3, 1.8e-8, 4.0e-6 and 4.0e-9 under the default rule, 5.9e-5, 1.5e-12, 4.1e-8
    // and 2.0e-12 under the tight one. The rule stops on the deviance, which is flat at its minimum, so a
    // coefficient is good to the root of what the deviance is. On `zeros` the largest are 0.13, 9.0e-8, 3.1e-7 and
    // 4.8e-8, and 1.8e-3, 4.6e-11, 2.7e-9 and 1.4e-12: a zero count's share of the deviance grows as θ·ln μ, to 5e5
    // here, and the rule is relative to it.
    let hold (cases: Lazy<LargeCase list>) (count: int) (control: GlmControl) (tolerance: float[]) =
        let mutable fits = 0

        for c in cases.Force() do
            for f in c.Fits do
                match fitLarge GlmLink.Log control c f.Given with
                | Error e -> failtestf "%s, θ %A: refused %A" c.Panel f.Given e
                | Ok g ->
                    fits <- fits + 1

                    distances g f
                    |> Array.iteri (fun i d ->
                        Expect.isLessThanOrEqual d tolerance[i] (sprintf "%s, θ %A: distance %d" c.Panel f.Given i))

        Expect.equal fits count "every fit of the reference is compared"

    testList
        "Phase 18 - the negative binomial answers at large counts"
        [ testCase "half the unit deviance is within its derived bound of the reference, and reaches its measured worst"
          <| fun () ->
              let mutable worst = 0.0
              let mutable textbook = 0.0
              let mutable points = 0

              for l in File.ReadAllLines(glmReference "half-deviance.txt") do
                  if l.Length > 0 && not (l.StartsWith "#") then
                      let r = l.Split ' ' |> Array.map fromHex
                      let theta, y, mu, reference, size = r[0], r[1], r[2], r[3], r[4]

                      let units (h: float) =
                          if reference = infinity then
                              (if h = infinity then 0.0 else infinity)
                          elif size = 0.0 then
                              (if h = 0.0 then 0.0 else infinity)
                          else
                              abs (h - reference) / size / unit53

                      let d = units (0.5 * Glm.unitDeviance (GlmFamily.NegativeBinomial(Some theta)) y mu)

                      Expect.isLessThanOrEqual d halfDevianceBound (sprintf "θ %.17g, y %.17g, μ %.17g" theta y mu)
                      worst <- max worst d

                      let old = units (textbookHalfDeviance theta y mu)

                      if Double.IsFinite old then
                          textbook <- max textbook old

                      points <- points + 1

              Expect.equal points 324 "the recorded points are read"

              Expect.isGreaterThan
                  worst
                  (halfDevianceMeasured - 1.0)
                  (sprintf "the measured worst is reached: %g" worst)

              Expect.isGreaterThan textbook 1e6 "the textbook form is far outside the bound"

          testCase "under the default rule every fit answers, and is the maximum-likelihood fit"
          <| fun () -> hold cases 298 (GlmControl.create 50 1e-8).Value [| 1e-2; 5e-8; 1e-5; 1e-8 |]

          testCase "under a rule of 1e-12 every fit is the maximum-likelihood fit more closely still"
          <| fun () -> hold cases 298 tight [| 1e-4; 1e-11; 1e-7; 1e-10 |]

          testCase "panels with many zero counts answer at every scale, and near the maximum-likelihood fit"
          <| fun () -> hold zeros 160 (GlmControl.create 50 1e-8).Value [| 0.25; 2e-7; 1e-6; 1e-7 |]

          testCase "panels with many zero counts are the maximum-likelihood fit under a rule of 1e-12"
          <| fun () -> hold zeros 160 tight [| 4e-3; 1e-10; 1e-8; 1e-11 |]

          testCase "a small θ is not refused for its zero counts"
          <| fun () ->
              // The ceiling on a zero count's mean was once a multiple of θ alone, which a fitted mean passes here.
              let counts = [| 200.0; 0.0; 500.0; 400.0; 0.0; 800.0; 800.0; 1100.0 |]

              for theta in [ 1e-3; 1e-6; 1e-9; 1e-12; 1e-14 ] do
                  for scale in [ 1.0; 1e3; 1e6; 1e12; 1e30 ] do
                      let panel =
                          { eightRows 1.0 with
                              Counts = counts |> Array.map ((*) scale) }

                      match fitLarge GlmLink.Log (GlmControl.create 200 1e-8).Value panel (Some theta) with
                      | Ok _ -> ()
                      | Error e -> failtestf "θ %g at %g: refused %A" theta scale e

          testCase "a zero count whose fitted mean is far above every count is NotConverged, and short of it answers"
          <| fun () ->
              // Seven counts `scale·e^x` at x = 0 to 6, and a zero of weight 1e-6 at a far x, whose fitted `ln μ` is
              // then x − 6 above the largest count's. The ceiling is 2²⁰ times that count, 13.9 above it, or 2⁵⁴·θ,
              // up to 19.2 above it here.
              for scale in [ 1e7; 1e12; 1e30 ] do
                  for theta in [ 0.5; 2.0; 50.0 ] do
                      let fit far =
                          let x = [| 0.0; 1.0; 2.0; 3.0; 4.0; 5.0; 6.0; far |]

                          fitLarge
                              GlmLink.Log
                              GlmControl.defaults
                              { eightRows 1.0 with
                                  Design = Matrix.init 8 2 (fun i j -> if j = 0 then 1.0 else x[i])
                                  Counts = Array.init 8 (fun i -> if i = 7 then 0.0 else Math.Round(scale * exp x[i]))
                                  Weights = Array.init 8 (fun i -> if i = 7 then 1e-6 else 1.0) }
                              (Some theta)

                      match fit 18.0 with
                      | Ok g ->
                          let above = (Vector.toArray g.LinearPredictor)[7] - log scale - 6.0
                          Expect.isLessThan (abs (above - 12.0)) 0.01 (sprintf "%g, θ %g" scale theta)
                      | Error e -> failtestf "%g, θ %g: refused %A" scale theta e

                      match fit 26.0 with
                      | Error(LinAlgError.NotConverged _) -> ()
                      | other -> failtestf "%g, θ %g: %A" scale theta (other |> Result.map (fun g -> g.Deviance))

          testCase "a null deviance whose means are the offset's is not refused for a zero count"
          <| fun () ->
              // The first mean is e^60, past the ceiling on a step's; its share is 2θ·ln(1 + μ/θ).
              match
                  Glm.nullDeviance
                      (GlmFamily.NegativeBinomial(Some 2.0))
                      GlmLink.Log
                      GlmControl.defaults
                      false
                      (Vector.adopt [| 0.0; 5.0 |])
                      (Vector.adopt [| 1.0; 1.0 |])
                      (Vector.adopt [| 60.0; log 5.0 |])
              with
              | Ok d -> Expect.isLessThan (abs (d - 4.0 * (60.0 - log 2.0))) 1e-9 "the deviance"
              | Error e -> failtestf "refused %A" e

          testCase "the null deviance is the reference's"
          <| fun () ->
              let mutable compared = 0

              for c in cases.Force() do
                  for f in c.Fits do
                      match f.NullDeviance with
                      | None -> ()
                      | Some reference ->
                          let answer =
                              Glm.nullDeviance
                                  (GlmFamily.NegativeBinomial f.Given)
                                  GlmLink.Log
                                  GlmControl.defaults
                                  true
                                  (Vector.adopt c.Counts)
                                  (Vector.adopt c.Weights)
                                  (Vector.adopt c.Offset)

                          match answer with
                          | Ok d ->
                              let distance = abs (d - reference) / (reference + 0.1)
                              Expect.isLessThanOrEqual distance 1e-13 c.Panel
                              compared <- compared + 1
                          | Error e -> failtestf "%s, θ %A: refused %A" c.Panel f.Given e

              Expect.equal compared 192 "the panels without an offset are compared"

          testCase "whether a fit answers does not turn on the scale of its counts"
          <| fun () ->
              // Three scales a decade from 1 to 10³⁰⁷: the refusals of 0.58.0 came and went from one to the next.
              // Below 10² the estimated θ runs past the bracket (the counts are hardly dispersed).
              for link in [ GlmLink.Log; GlmLink.Sqrt ] do
                  for k in 0..921 do
                      let scale = Math.Round(Math.Pow(10.0, float k / 3.0))

                      for theta in thetas do
                          if theta.IsSome || scale >= 1e2 then
                              match fitLarge link GlmControl.defaults (eightRows scale) theta with
                              | Ok _ -> ()
                              | Error e -> failtestf "%A at %g, θ %A: refused %A" link scale theta e

          testCase "under the square-root and identity links one shape of counts has one deviance at every scale"
          <| fun () ->
              for link in [ GlmLink.Sqrt; GlmLink.Identity ] do
                  for theta in thetas do
                      let deviance scale =
                          match fitLarge link GlmControl.defaults (eightRows scale) theta with
                          | Ok g -> g.Deviance
                          | Error e -> failtestf "%A at %g, θ %A: refused %A" link scale theta e

                      let limit = deviance 1e16

                      for scale in [ 1e9; 1e10; 1e12; 1e15; 1e30; 1e60 ] do
                          let d = abs (deviance scale - limit) / limit
                          Expect.isLessThan d 1e-6 (sprintf "%A at %g, θ %A" link scale theta)

          testCase "a fit is refused for its means only where one passes the largest float"
          <| fun () ->
              // The eighth fitted mean is e^709.775 at the first scale and e^709.788 at the second, either side of the
              // largest float, e^709.783; every count is finite at both.
              for theta in thetas do
                  match fitLarge GlmLink.Log GlmControl.defaults (eightRows 1.54e307) theta with
                  | Ok _ -> ()
                  | Error e -> failtestf "θ %A below the end: refused %A" theta e

                  match fitLarge GlmLink.Log GlmControl.defaults (eightRows 1.56e307) theta with
                  | Error(LinAlgError.Separation 7) -> ()
                  | other -> failtestf "θ %A past the end: %A" theta (other |> Result.map (fun g -> g.Deviance))

          testCase "with θ estimated, zeros whose first step is thrown off are not refused Separation at any scale"
          <| fun () ->
              // The first is sweep-3200, whose θ the reference puts at the values beside its scales; the second has
              // seven zeros in fifteen, and answers under the default rule.
              let slow = List.replicate 9 0.0 @ [ 1.0; 10.0; 0.0; 0.0; 0.0; 0.0; 0.0; 829.0 ]

              for scale, theta in
                  [ 1.0, 0.08722423939737024
                    1e3, 0.027969860581978208
                    1e6, 0.015895238079626964 ] do
                  match negbinUnder tight (slow |> List.map ((*) scale)) with
                  | Ok g -> Expect.isLessThan (abs (g.Theta.Value / theta - 1.0)) 1e-6 (sprintf "θ at %g" scale)
                  | Error e -> failtestf "at %g: refused %A" scale e

              let settles =
                  [ 0.0; 8.0; 0.0; 6.0; 16.0; 4.0; 0.0; 7.0; 9.0; 0.0; 0.0; 0.0; 0.0; 5.0; 2.0 ]

              for scale in [ 1.0; 1e3; 1e6; 1e10; 1e100; 1e200 ] do
                  match negbin (slow |> List.map ((*) scale)) with
                  | Error(LinAlgError.NotConverged _) -> ()
                  | other -> failtestf "at %g: %A" scale (other |> Result.map (fun g -> g.Theta))

                  match negbin (settles |> List.map ((*) scale)) with
                  | Ok _ -> ()
                  | Error e -> failtestf "at %g: refused %A" scale e

          testCase
              "counts that agree too well for a θ inside the bracket are refused for θ, and just short of it answer"
          <| fun () ->
              // Counts `scale·(1 ± d)` under an intercept have θ near 1/d²: 907000 and 1.11·10⁶, either side of 2²⁰.
              for scale in [ 1e10; 1e12; 1e15 ] do
                  let fit d =
                      Glm.fit
                          (GlmFamily.NegativeBinomial None)
                          GlmLink.Log
                          GlmControl.defaults
                          (Matrix.init 8 1 (fun _ _ -> 1.0))
                          (Vector.init 8 (fun i -> Math.Round(scale * (if i % 2 = 0 then 1.0 + d else 1.0 - d))))
                          (Vector.init 8 (fun _ -> 1.0))
                          (Vector.init 8 (fun _ -> 0.0))

                  match fit 0.00105 with
                  | Ok g ->
                      let theta = g.Theta.Value
                      Expect.isLessThan (abs (theta / 907029.0 - 1.0)) 1e-3 (sprintf "θ %g at %g" theta scale)
                  | Error e -> failtestf "at %g: refused %A" scale e

                  match fit 0.00095 with
                  | Error(LinAlgError.ThetaNotConverged _) -> ()
                  | other -> failtestf "at %g: %A" scale (other |> Result.map (fun g -> g.Theta)) ]

// ============================================================================
//  Phase 22 (D1000022.1): a fit stops only near its estimate, and the unit
//  deviances it reads keep their difference near the mean.
// ============================================================================

let private devianceFamilies = [| "poisson"; "gamma"; "tweedie"; "binomial" |]

let private devianceFamily (name: string) (p: float) : GlmFamily =
    match name with
    | "poisson" -> GlmFamily.Poisson
    | "gamma" -> GlmFamily.Gamma
    | "tweedie" -> GlmFamily.Tweedie p
    | "binomial" -> GlmFamily.Binomial
    | other -> failtestf "no unit deviance %s" other

/// `draws` lines `<family> <p> <y> <μ> <half the unit deviance>`, the last four bit patterns, a quarter of them
/// each family's. The mean is next to the response (`y(1 ± 2^−s)`, `s` to 52), up to `2⁶⁰` times off it, or drawn
/// apart from it. A Poisson response is zero for one draw in sixteen and otherwise `⌊2^v⌋`, `v` over `[0, 1024)`
/// or `[0, 64)`, with no mean below `y/10³⁰⁰`; a Gamma one is `2^v`, `v` over `[−500, 500)`; a Tweedie one is over
/// `[2⁻⁶⁰, 2⁶⁰)`, or zero, at nine powers; a binomial one is a share of up to `2⁴⁰` trials, the mean inside `(0, 1)`.
let unitDevianceCases (draws: int) : seq<string> =
    let g = Fuaran.Compute.Elementary.Rng.ofSeed 1000022L 0

    let between (lo: float) (hi: float) =
        lo + (hi - lo) * Fuaran.Compute.Elementary.Rng.uniform53 g

    let power (e: float) = min Double.MaxValue (Math.Pow(2.0, e))

    let powers = [| -2.0; 0.0; 1.05; 1.2; 1.5; 1.8; 2.5; 3.0; 5.0 |]

    seq {
        for i in 0 .. draws - 1 do
            let family = devianceFamilies[i % 4]
            let k = i / 4
            let p = if family = "tweedie" then powers[k % 9] else 0.0
            let zero = k % 16 = 0

            let y =
                match family with
                | "poisson" ->
                    if zero then
                        0.0
                    else
                        Math.Floor(power (between 0.0 (if k % 2 = 0 then 1024.0 else 64.0)))
                | "gamma" -> power (between -500.0 500.0)
                | "tweedie" ->
                    if zero && p < 2.0 && p > 0.0 then
                        0.0
                    else
                        power (between -60.0 60.0)
                | _ ->
                    let trials = Math.Floor(power (between 0.0 40.0))
                    Math.Floor(between 0.0 (trials + 1.0)) / trials

            let sign = if between 0.0 1.0 < 0.5 then -1.0 else 1.0
            let next = 1.0 + sign * power (between -52.0 -1.0)

            let mu =
                match family, (k / 16) % 4 with
                | "binomial", (0 | 1) when y > 0.0 && y < 1.0 ->
                    // Next to the share, on the nearer side's scale.
                    if y < 0.5 then y * next else 1.0 - (1.0 - y) * next
                | "binomial", _ ->
                    let tail = power (between -30.0 -1.0)
                    if sign < 0.0 then tail else 1.0 - tail
                | "gamma", (0 | 1) -> y * next
                | "gamma", 2 -> y * power (between -60.0 60.0)
                | "gamma", _ -> power (between -500.0 500.0)
                | "tweedie", (0 | 1) when y > 0.0 -> y * next
                | "tweedie", _ -> power (between -60.0 60.0)
                | _, _ when y = 0.0 -> power (between -40.0 1023.0)
                | _, (0 | 1) -> min Double.MaxValue (y * next)
                | _, 2 -> min Double.MaxValue (y * power (between -60.0 60.0))
                | _ -> max (y / 1e300) (power (between -40.0 1024.0))

            let h = 0.5 * Glm.unitDeviance (devianceFamily family p) y mu
            yield String.Join(" ", [ family; hex p; hex y; hex mu; hex h ])
    }

type private StoppingCase =
    {
        Panel: string
        Family: GlmFamily
        Link: GlmLink
        Scale: string
        Design: Matrix
        Response: float[]
        Weights: float[]
        Offset: float[]
        Coefficients: float[]
        StandardErrors: float[]
        Deviance: float
        Dispersion: float
        /// The rows whose mean is zero at the maximum, where that is on the edge; it is then no estimate, and no figure is given.
        AtZero: int list
    }

/// The fits of `stopping_reference.py`, `extreme_reference.py` and `identity_zeros_reference.py` in
/// `fixtures/glm-reference/`: standard library `decimal` at 110 digits or more, on the deviance itself, nothing of `Glm`'s.
let private stoppingCases (file: string) : StoppingCase list =
    use doc = JsonDocument.Parse(File.ReadAllText(glmReference file))

    let floats (e: JsonElement) =
        [| for v in e.EnumerateArray() -> v.GetDouble() |]

    // One past the largest float is recorded as null, and so is one there is not.
    let orInfinity (e: JsonElement) =
        if e.ValueKind = JsonValueKind.Null then
            infinity
        else
            e.GetDouble()

    [ for c in doc.RootElement.GetProperty("cases").EnumerateArray() ->
          let text (name: string) = c.GetProperty(name).GetString()
          let rows = [| for r in c.GetProperty("x").EnumerateArray() -> floats r |]

          { Panel = text "name"
            Family =
              match text "family" with
              | "tweedie" -> GlmFamily.Tweedie(c.GetProperty("power").GetDouble())
              | "negativeBinomial" as name -> family name (Some(c.GetProperty("power").GetDouble()))
              | name -> family name None
            Link = link (text "link")
            Scale = text "scale"
            Design = Matrix.init rows.Length rows[0].Length (fun i j -> rows[i][j])
            Response = floats (c.GetProperty "y")
            Weights = floats (c.GetProperty "weights")
            Offset = floats (c.GetProperty "offset")
            Coefficients = floats (c.GetProperty "coefficients")
            StandardErrors = floats (c.GetProperty "standardErrors")
            Deviance = orInfinity (c.GetProperty "deviance")
            Dispersion = orInfinity (c.GetProperty "dispersion")
            AtZero =
              match c.TryGetProperty "atZero" with
              | true, rows -> [ for r in rows.EnumerateArray() -> r.GetInt32() ]
              | _ -> [] } ]

let private fitStopping (control: GlmControl) (c: StoppingCase) =
    Glm.fit c.Family c.Link control c.Design (Vector.adopt c.Response) (Vector.adopt c.Weights) (Vector.adopt c.Offset)

/// The largest distance of a coefficient from its reference, in its own standard errors.
let private standardErrorsAway (g: GlmFit) (c: StoppingCase) : float =
    Seq.zip3 g.Coefficients c.Coefficients c.StandardErrors
    |> Seq.map (fun (a, b, s) -> abs (a.Value - b) / s)
    // Expecto's bounds accept a NaN.
    |> Seq.map (fun d -> if Double.IsNaN d then infinity else d)
    |> Seq.max

/// The derived bounds of Poisson's half deviance, in units of `2⁻⁵³` of itself, where the mean is within a fifth of
/// the count and elsewhere (D1000022.1 gives the accounting), and the largest measured over 60000 drawn points
/// (`--unit-deviance-cases 60000`), of which a quarter are each family's.
let private poissonBounds = 5.0, 96.0

let private unitDevianceMeasured =
    Map [ "poisson", 33.8; "gamma", 35.0; "binomial", 33.9; "tweedie", 5055.0 ]

[<Tests>]
let stoppingReferenceTests =
    let cases = lazy (stoppingCases "stopping.json")
    let fifty = (GlmControl.create 50 1e-8).Value
    let flat, drawn = "rows", "drawn"

    let panels (name: string) =
        cases.Force() |> List.filter (fun c -> c.Panel.Contains name)

    testList
        "Phase 22 - a fit stops only near its estimate"
        [ testCase "half a unit deviance is within its bound of the reference, and reaches its measured worst"
          <| fun () ->
              let mutable worst = Map.empty<string, float>
              let mutable points = 0

              for l in File.ReadAllLines(glmReference "unit-deviance.txt") do
                  if l.Length > 0 && not (l.StartsWith "#") then
                      let family = (l.Split ' ')[0]
                      let r = (l.Split ' ')[1..] |> Array.map fromHex
                      let p, y, mu, reference = r[0], r[1], r[2], r[3]
                      let h = 0.5 * Glm.unitDeviance (devianceFamily family p) y mu

                      let d =
                          if reference = 0.0 then
                              (if h = 0.0 then 0.0 else infinity)
                          elif reference > 0.5 * Double.MaxValue then
                              (if h = infinity then 0.0 else infinity)
                          else
                              abs (h - reference) / reference / unit53

                      let near = abs (y - mu) < 0.2 * (0.5 * y + 0.5 * mu)

                      let bound =
                          match family with
                          | "poisson" -> (if near then fst poissonBounds else snd poissonBounds)
                          | _ -> unitDevianceMeasured[family] + 1.0

                      Expect.isLessThanOrEqual d bound (sprintf "%s %g, y %.17g, μ %.17g" family p y mu)
                      worst <- worst.Add(family, max d (worst.TryFind family |> Option.defaultValue 0.0))
                      points <- points + 1

              Expect.equal points 281 "the recorded points are read"

              for KeyValue(family, measured) in unitDevianceMeasured do
                  Expect.isGreaterThan
                      worst[family]
                      (0.97 * measured)
                      (sprintf "%s: the measured worst is reached" family)

          testCase "every answered fit of the drawn panels is within a tenth of a standard error of its estimate"
          <| fun () ->
              // The largest is 0.0615, Poisson under the square root at 10⁹. The largest of 0.58.1 was 181, Poisson under
              // the identity at 10¹², and it refused 47. 0.58.2 refused 27, of which 16 were Poisson and quasi-Poisson
              // panels whose first step left the range (D1000027.1).
              let mutable refused = 0

              for c in panels drawn do
                  match fitStopping fifty c with
                  | Ok g ->
                      Expect.isLessThanOrEqual
                          (standardErrorsAway g c)
                          0.1
                          (sprintf "%s, %A under %A at %s" c.Panel c.Family c.Link c.Scale)
                  | Error _ -> refused <- refused + 1

              Expect.equal (panels drawn).Length 405 "every fit of the reference is compared"
              Expect.equal refused 11 "the refused"

          testCase "a fit along a flat direction is refused at fifty iterations, and answered once it is near"
          <| fun () ->
              // Four of these twelve 0.58.1 refused; the other eight it answered 0.8 to 13800 standard errors away.
              for c in panels flat do
                  match fitStopping fifty c with
                  | Error(LinAlgError.NotConverged 50) -> ()
                  | other -> failtestf "%s, %A: %A" c.Panel c.Family (other |> Result.map (fun g -> g.Iterations))

              for c in panels "thirteen rows" do
                  match fitStopping (GlmControl.create 1000 1e-8).Value c with
                  | Ok g -> Expect.isLessThanOrEqual (standardErrorsAway g c) 0.2 (sprintf "%A at %s" c.Family c.Scale)
                  | Error e -> failtestf "%A at %s: refused %A" c.Family c.Scale e

          testCase "whether a fit answers, and how near, does not turn on the units of its response"
          <| fun () ->
              // The deviance of these carries the units, and 0.1 was more than the whole of it at one end of the scales.
              for c in panels drawn do
                  match c.Family, c.Scale with
                  | (GlmFamily.Gaussian | GlmFamily.InverseGaussian | GlmFamily.Tweedie _), "1e-6" ->
                      let same =
                          cases.Force()
                          |> List.find (fun d ->
                              d.Panel = c.Panel && d.Family = c.Family && d.Link = c.Link && d.Scale = "1e9")

                      match fitStopping fifty c, fitStopping fifty same with
                      | Ok a, Ok b ->
                          Expect.isLessThan (standardErrorsAway a c) 0.1 (sprintf "%s, %A" c.Panel c.Family)
                          Expect.isLessThan (standardErrorsAway b same) 0.1 (sprintf "%s, %A" c.Panel c.Family)
                      | Error _, Error _ -> ()
                      | a, b ->
                          failtestf "%s, %A: %b at 1e-6, %b at 1e9" c.Panel c.Family (Result.isOk a) (Result.isOk b)
                  | _ -> ()

          testCase "counts with no finite estimate are refused, however many iterations are given"
          <| fun () ->
              // The last group's counts are all zero, so its mean falls towards zero by a factor of e a step.
              for family in
                  [ GlmFamily.Poisson
                    GlmFamily.QuasiPoisson
                    GlmFamily.NegativeBinomial(Some 2.0) ] do
                  for cap in [ 25; 50; 200 ] do
                      let y = [| 3e9; 4e9; 6e9; 5e9; 0.0; 0.0; 0.0 |]

                      match
                          Glm.fit
                              family
                              GlmLink.Log
                              (GlmControl.create cap 1e-8).Value
                              (Matrix.init 7 2 (fun i j -> if j = 0 || i > 3 then 1.0 else 0.0))
                              (Vector.adopt y)
                              (Vector.init 7 (fun _ -> 1.0))
                              (Vector.init 7 (fun _ -> 0.0))
                      with
                      | Error(LinAlgError.NotConverged k) when k <= cap -> ()
                      | other -> failtestf "%A at %d: %A" family cap (other |> Result.map (fun g -> g.Iterations))

          testCase "a point the iteration cannot leave is no answer where the deviance curves down from it"
          <| fun () ->
              // The deviance (5 − eᵇ)² + (5 − e⁻ᵇ)² is even, so the start gives b = 0 and every step is zero there. Its
              // second derivative at 0 is −12: that is a crest, and the estimates are near b = ±1.6.
              let fit (y: float) =
                  Glm.fit
                      GlmFamily.Gaussian
                      GlmLink.Log
                      GlmControl.defaults
                      (Matrix.init 2 1 (fun i _ -> if i = 0 then 1.0 else -1.0))
                      (Vector.adopt [| y; y |])
                      (Vector.adopt [| 1.0; 1.0 |])
                      (Vector.adopt [| 0.0; 0.0 |])

              Expect.equal (fit 5.0 |> Result.map ignore) (Error(LinAlgError.NotConverged 25)) "the crest"

              match fit 1.5 with
              | Ok g ->
                  Expect.isLessThan (abs g.Coefficients[0].Value) 1e-12 "below y = 2 the same point is the estimate"
              | Error e -> failtestf "refused %A" e

          testCase "counts their means nearly reproduce are answered, and with θ estimated refused for θ"
          <| fun () ->
              // Poisson's own deviance lost its difference here, and the fit was refused NotConverged by chance.
              let g = Fuaran.Compute.Elementary.Rng.ofSeed 1000022L 1

              for scale in [ 1e8; 1e10; 1e12; 1e15 ] do
                  for spread in [ 1e-5; 1e-6; 1e-7 ] do
                      for _ in 1..10 do
                          let uniform () =
                              Fuaran.Compute.Elementary.Rng.uniform53 g

                          let x = Array.init 20 (fun _ -> 4.0 * uniform () - 2.0)

                          let y =
                              x
                              |> Array.map (fun v ->
                                  Math.Round(scale * exp (0.5 * v) * (1.0 + spread * (2.0 * uniform () - 1.0))))

                          let fit family =
                              Glm.fit
                                  family
                                  GlmLink.Log
                                  GlmControl.defaults
                                  (Matrix.init 20 2 (fun i j -> if j = 0 then 1.0 else x[i]))
                                  (Vector.adopt y)
                                  (Vector.init 20 (fun _ -> 1.0))
                                  (Vector.init 20 (fun _ -> 0.0))

                          match fit GlmFamily.Poisson with
                          | Ok g ->
                              let b = g.Coefficients |> List.map Option.get
                              Expect.isLessThan (abs (b[0] - log scale)) 1e-4 "the intercept"
                              Expect.isLessThan (abs (b[1] - 0.5)) 1e-4 "the slope"
                          | Error e -> failtestf "Poisson at %g, %g: refused %A" scale spread e

                          match fit (GlmFamily.NegativeBinomial None) with
                          | Error(LinAlgError.ThetaNotConverged _) -> ()
                          | other -> failtestf "θ at %g, %g: %A" scale spread (other |> Result.map (fun g -> g.Theta))

          testCase "Poisson under the square root answers wherever its counts are finite"
          <| fun () ->
              // Its working weight is 4 at every mean, and was a quotient of overflows from 5·10³⁰⁷.
              for family in [ GlmFamily.Poisson; GlmFamily.QuasiPoisson; GlmFamily.NegativeBinomial None ] do
                  for scale in [ 1e300; 4e306; 1e307; 1.5e307 ] do
                      let c = eightRows scale

                      match
                          Glm.fit
                              family
                              GlmLink.Sqrt
                              GlmControl.defaults
                              c.Design
                              (Vector.adopt c.Counts)
                              (Vector.adopt c.Weights)
                              (Vector.adopt c.Offset)
                      with
                      | Ok g ->
                          let at = (g.Coefficients |> List.map Option.get |> List.head) / sqrt scale
                          Expect.isLessThan (abs (at - 1.3)) 0.2 (sprintf "%A at %g: %g" family scale at)
                      | Error e -> failtestf "%A at %g: refused %A" family scale e ]

// ============================================================================
//  Pearson's statistic where a square or a variance leaves the float range
//  and the statistic does not (D1000022.1).
// ============================================================================

[<Tests>]
let pearsonStatisticTests =
    let doubles k = Math.ScaleB(1.0, k)

    // Twelve rows under a design of an intercept and a slope, near enough to every family's mean model.
    let response = [| 2.0; 3.0; 5.0; 4.0; 7.0; 8.0; 8.0; 11.0; 9.0; 13.0; 12.0; 15.0 |]

    let fitAt (family: GlmFamily) (link: GlmLink) (k: int) =
        match
            Glm.fit
                family
                link
                (GlmControl.create 200 1e-12).Value
                (Matrix.init 12 2 (fun i j -> if j = 0 then 1.0 else float (i + 1)))
                (Vector.adopt (response |> Array.map ((*) (doubles k))))
                (Vector.init 12 (fun i -> if i % 3 = 0 then 2.0 else 1.0))
                (Vector.init 12 (fun _ -> 0.0))
        with
        | Ok g -> g
        | Error e -> failtestf "%A under %A at 2^%d: refused %A" family link k e

    testList
        "Pearson's statistic at the ends of the float range"
        [ testCase "a row's term is within its bound of the reference, and keeps its bits where nothing left the range"
          <| fun () ->
              let mutable points = 0
              let mutable rearranged = Set.empty<string>

              for l in File.ReadAllLines(glmReference "pearson-terms.txt") do
                  if not (l.StartsWith "#") then
                      let name = (l.Split ' ')[0]
                      let r = (l.Split ' ')[1..] |> Array.map fromHex
                      let p, w, y, mu, reference = r[0], r[1], r[2], r[3], r[4]

                      let family, link =
                          match name with
                          | "gamma-log" -> GlmFamily.Gamma, GlmLink.Log
                          | "tweedie" -> GlmFamily.Tweedie p, GlmLink.Log
                          | name -> family name None, GlmLink.Identity

                      let term = Glm.pearsonTerm family link w y mu
                      let d = y - mu
                      let square, variance = d * d, Glm.variance family mu

                      let plain =
                          if name = "gamma-log" then
                              w * (d / mu * (d / mu))
                          else
                              w * (square / variance)

                      let inside (v: float) = Double.IsNormal v

                      if
                          name = "gamma-log"
                          || (inside square && inside variance && inside (square / variance))
                      then
                          Expect.equal (hex term) (hex plain) (sprintf "%s: the plain spelling's bits" l)
                      else
                          rearranged <- rearranged.Add name

                      Expect.isLessThanOrEqual (abs (term - reference) / reference / unit53) 16.0 l
                      points <- points + 1

              Expect.equal points 132 "every point is read"

              Expect.equal
                  rearranged
                  (Set.ofList [ "gamma"; "quasiPoisson"; "quasiBinomial"; "inverseGaussian"; "tweedie" ])
                  "every family has points with an intermediate outside the range"

          testCase "the estimated dispersion scales as the family says, however large or small the response"
          <| fun () ->
              // With the response in units of 2ᵏ the same fit has the same means in those units, so φ is multiplied by
              // 2^(k(2 − p)), where V(μ) = μᵖ. The expected value is the panel's own at scale one. Before 0.58.1
              // quasi-Poisson's was infinite at all of the large ones, and Tweedie's infinite, zero or not a number.
              // The bound is what a tolerance of 1e-12 on the deviance leaves in φ: outside 2^±128 a fit is run in
              // other units (D1000026.1), where quasi-Poisson's start `y + 0.1` is another point.
              for family, link, power, scales in
                  [ GlmFamily.QuasiPoisson, GlmLink.Log, 1.0, [ -600; 512; 600; 900; 1000 ]
                    GlmFamily.QuasiPoisson, GlmLink.Identity, 1.0, [ -600; 520; 600; 900; 1000 ]
                    GlmFamily.QuasiPoisson, GlmLink.Sqrt, 1.0, [ -600; 520; 600; 900; 1000 ]
                    GlmFamily.Tweedie 1.5, GlmLink.Log, 1.5, [ -600; -680; -900; 520; 680; 1000 ]
                    GlmFamily.Tweedie 2.5, GlmLink.Log, 2.5, [ -520; -600; 520; 1000 ]
                    GlmFamily.Gamma, GlmLink.Log, 2.0, [ 600; 1000; -600; -1000 ] ] do
                  let own = (fitAt family link 0).Dispersion.Value

                  for k in scales do
                      let expected = own * doubles (int (float k * (2.0 - power)))
                      let actual = (fitAt family link k).Dispersion.Value

                      Expect.isTrue
                          (abs (actual / expected - 1.0) <= 1e-8)
                          (sprintf "%A under %A at 2^%d: %.17g, expected %.17g" family link k actual expected)

          testCase "a statistic past the largest float is divided by its degrees of freedom term by term"
          <| fun () ->
              // One count of m and eleven of zero under an intercept: the mean is m/12, Pearson's statistic 11·m and φ
              // exactly m. At m = 2¹⁰²¹ the statistic, and the first row's term alone, are past the largest float.
              match
                  Glm.fit
                      GlmFamily.QuasiPoisson
                      GlmLink.Sqrt
                      (GlmControl.create 200 1e-12).Value
                      (Matrix.init 12 1 (fun _ _ -> 1.0))
                      (Vector.init 12 (fun i -> if i = 0 then doubles 1021 else 0.0))
                      (Vector.init 12 (fun _ -> 1.0))
                      (Vector.init 12 (fun _ -> 0.0))
              with
              | Ok g -> Expect.isLessThan (abs (g.Dispersion.Value / doubles 1021 - 1.0)) 1e-10 "φ"
              | Error e -> failtestf "refused %A" e

          testCase "a Gaussian dispersion past the largest float is infinite, as its true value is"
          <| fun () ->
              Expect.equal (fitAt GlmFamily.Gaussian GlmLink.Identity 600).Dispersion (Some infinity) "φ is near 2^1200" ]

// ============================================================================
//  A response or a design near an end of the float range (D1000026.1).
// ============================================================================

[<Tests>]
let extremeScaleTests =
    let cases = lazy (stoppingCases "extremes.json")

    let named (name: string) =
        cases.Force() |> List.filter (fun c -> c.Panel = name)

    let tight = (GlmControl.create 200 1e-13).Value

    let label (c: StoppingCase) =
        sprintf "%s, %A under %A at %s" c.Panel c.Family c.Link c.Scale

    let near (bound: float) (actual: float) (reference: float) (what: string) =
        // Not `Expect.isLessThanOrEqual`, which accepts a NaN: two zeros over two zeros agree with nothing.
        if reference = 0.0 || reference = infinity then
            Expect.equal actual reference what
        else
            Expect.isTrue (abs (actual / reference - 1.0) <= bound) (sprintf "%s: %g for %g" what actual reference)

    /// Every number of a fit against its reference. Halving takes off the digits a deviance below the least normal
    /// float does not have, which none of these reaches but as zero.
    let agrees (c: StoppingCase) =
        for control, away, bound in [ GlmControl.defaults, 0.1, 0.05; tight, 1e-6, 1e-6 ] do
            match fitStopping control c with
            | Error e -> failtestf "%s: refused %A" (label c) e
            | Ok g ->
                Expect.isEmpty g.LeastSquares.Aliased (sprintf "%s: no column is dropped" (label c))
                Expect.isTrue (g.StdErrors |> List.forall Option.isSome) (sprintf "%s: the standard errors" (label c))
                Expect.isLessThanOrEqual (standardErrorsAway g c) away (sprintf "%s: the coefficients" (label c))

                for actual, reference in Seq.zip g.StdErrors c.StandardErrors do
                    near bound actual.Value reference (sprintf "%s: a standard error" (label c))

                near bound g.Deviance c.Deviance (sprintf "%s: the deviance" (label c))
                near bound (Option.defaultValue 1.0 g.Dispersion) c.Dispersion (sprintf "%s: the dispersion" (label c))

    let doubles k = Math.ScaleB(1.0, k)
    let u = [| 0.3; 0.9; 1.4; 0.6; 1.9; 1.1; 0.2; 1.7; 0.8; 1.3 |]
    let y = [| 2.0; 3.0; 5.0; 3.0; 9.0; 4.0; 1.0; 7.0; 3.0; 6.0 |]

    let units =
        [ GlmFamily.Gaussian, [ GlmLink.Identity; GlmLink.Log; GlmLink.Inverse ]
          GlmFamily.Gamma, [ GlmLink.Inverse; GlmLink.Identity; GlmLink.Log ]
          GlmFamily.InverseGaussian, [ GlmLink.InverseSquare; GlmLink.Inverse; GlmLink.Identity; GlmLink.Log ]
          GlmFamily.Tweedie 1.5, [ GlmLink.Log ]
          GlmFamily.QuasiPoisson, [ GlmLink.Log; GlmLink.Identity; GlmLink.Sqrt ] ]
        |> List.collect (fun (f, links) -> links |> List.map (fun l -> f, l))

    let fitIn family link columns (cell: int -> int -> float) (scale: float) =
        Glm.fit
            family
            link
            tight
            (Matrix.init 10 columns cell)
            (Vector.adopt (y |> Array.map ((*) scale)))
            (Vector.init 10 (fun _ -> 1.0))
            (Vector.init 10 (fun _ -> 0.0))

    testList
        "Phase 26 - a fit at extreme scales answers right or refuses by name"
        [ testCase "every family with units answers at its reference from 1e-180 to 1e301"
          <| fun () ->
              Expect.equal (named "scaled").Length 157 "every fit of the reference is compared"
              named "scaled" |> List.iter agrees

          testCase "a full-rank design keeps its columns where the working weights leave the float range"
          <| fun () ->
              Expect.equal (named "two groups").Length 9 "every fit of the reference is compared"
              named "two groups" |> List.iter agrees

          testCase "a design column in units of 1e200 or 1e-200 has its standard error"
          <| fun () ->
              Expect.equal (named "column").Length 10 "every fit of the reference is compared"
              named "column" |> List.iter agrees

          testCase "a fit is not answered while a zero count's mean is still rising to its estimate"
          <| fun () ->
              Expect.equal (named "zero counts").Length 2 "both scales"

              for c in named "zero counts" do
                  for cap in [ 25; 50; 1000 ] do
                      match fitStopping (GlmControl.create cap 1e-8).Value c with
                      | Ok g -> Expect.isLessThanOrEqual (standardErrorsAway g c) 0.2 (sprintf "%s in %d" (label c) cap)
                      | Error(LinAlgError.NotConverged k) when k = cap && cap < 1000 -> ()
                      | Error e -> failtestf "%s in %d: refused %A" (label c) cap e

          testCase "small responses are answered at the default cap, whatever the family starts at"
          <| fun () ->
              // Quasi-Poisson starts at the response and 0.1, and a Tweedie below two at 0.1 for a zero: 0.58.1 used all
              // its iterations on the way down from there.
              for family, link in
                  [ GlmFamily.QuasiPoisson, GlmLink.Log
                    GlmFamily.QuasiPoisson, GlmLink.Sqrt
                    GlmFamily.QuasiPoisson, GlmLink.Identity
                    GlmFamily.Tweedie 1.5, GlmLink.Log ] do
                  let fit (scale: float) =
                      match
                          Glm.fit
                              family
                              link
                              GlmControl.defaults
                              (Matrix.init 10 2 (fun i j -> if j = 0 then 1.0 else u[i]))
                              (Vector.init 10 (fun i ->
                                  if family <> GlmFamily.QuasiPoisson && i = 2 then
                                      0.0
                                  else
                                      y[i] * scale))
                              (Vector.init 10 (fun _ -> 1.0))
                              (Vector.init 10 (fun _ -> 0.0))
                      with
                      | Ok g -> g.Coefficients[1].Value / g.StdErrors[1].Value
                      | Error e -> failtestf "%A under %A at %g: refused %A" family link scale e

                  let own = fit 1.0

                  for scale in [ 1e-9; 1e-11; 1e-14; 1e-16; 1e-18; 1e-25; 1e-60 ] do
                      near 0.02 (fit scale) own (sprintf "%A under %A at %g" family link scale)

          testCase "a Gaussian inverse fit is answered at a true minimum and refused where there is none"
          <| fun () ->
              let c = (named "offset").Head
              agrees c

              // The offset stays as the response grows, and past a thousand times its inverse no minimum is left.
              for scale in [ 1e3; 1e7; 1e10; 1e28; 1e100 ] do
                  match
                      fitStopping
                          (GlmControl.create 200 1e-8).Value
                          { c with
                              Response = c.Response |> Array.map ((*) scale) }
                  with
                  | Error(LinAlgError.NotConverged _ | LinAlgError.MeanOutOfRange _) -> ()
                  | other ->
                      failtestf
                          "at %g: %A"
                          scale
                          (other |> Result.map (fun g -> g.Coefficients, g.LeastSquares.Aliased))

          testCase "a linear predictor below the least normal float is refused, and not answered as zero"
          <| fun () ->
              // Under the inverse square link a response of `s` has a predictor of `s⁻²`. Rounded, every
              // coefficient, error and predictor is zero from 1e162, and they lose their digits from 1e154.
              let line i j = if j = 0 then 1.0 else u[i]

              let ratio (g: GlmFit) =
                  g.Coefficients[1].Value / g.StdErrors[1].Value

              for family, link in units do
                  let fit = fitIn family link 2 line

                  let own =
                      match fit 1.0 with
                      | Ok g -> ratio g
                      | Error e -> failtestf "%A under %A at one: refused %A" family link e

                  // The scales that are answered, and those whose predictor has no digits left or is no float at all.
                  let answered, refused =
                      match link with
                      | GlmLink.InverseSquare ->
                          [ 1e-153; 1e-150; 1e150; 1e153 ], [ 1e-180; 1e-155; 1e155; 1e160; 1e162; 1e180; 1e301 ]
                      | GlmLink.Inverse -> [ 1e-307; 1e-300; 1e301; 1e307 ], [ 1e-310 ]
                      | GlmLink.Identity when family = GlmFamily.Gaussian ->
                          [ 1e-312; 1e-307; 1e-300; 1e301 ], [ 1e-317; 1e-320; 1e-322 ]
                      | GlmLink.Identity -> [ 1e-307; 1e-300; 1e301 ], [ 1e-311; 1e-316; 1e-320 ]
                      | _ -> [ 1e-312; 1e-307; 1e-300; 1e301; 1e307 ], []

                  for scale in answered do
                      match fit scale with
                      | Ok g -> near 1e-6 (ratio g) own (sprintf "%A under %A at %g" family link scale)
                      | Error e -> failtestf "%A under %A at %g: refused %A" family link scale e

                  for scale in refused do
                      match fit scale with
                      | Error(LinAlgError.MeanOutOfRange _) -> ()
                      | other ->
                          failtestf
                              "%A under %A at %g: %A"
                              family
                              link
                              scale
                              (other |> Result.map (fun g -> g.Coefficients, g.StdErrors))

          testCase "a coefficient below the least normal float is refused only where a predictor loses by it"
          <| fun () ->
              let fit family link (unit: float) (response: float[]) =
                  Glm.fit
                      family
                      link
                      tight
                      (Matrix.init 10 2 (fun i j -> if j = 0 then 1.0 else u[i] * unit))
                      (Vector.adopt response)
                      (Vector.init 10 (fun _ -> 1.0))
                      (Vector.init 10 (fun _ -> 0.0))

              // A slope of 1e-310, 1e-320 and 1e-325 that carries a predictor of an ordinary size. The last two have no digits.
              for unit, response, held in [ 1e300, 1e-10, true; 1e300, 1e-20, false; 1e300, 1e-25, false ] do
                  match fit GlmFamily.Gaussian GlmLink.Identity unit (y |> Array.map ((*) response)), held with
                  | Ok g, true ->
                      let own =
                          match fit GlmFamily.Gaussian GlmLink.Identity 1.0 y with
                          | Ok g -> g.Coefficients[1].Value / g.StdErrors[1].Value
                          | Error e -> failtestf "refused %A" e

                      near 1e-6 (g.Coefficients[1].Value / g.StdErrors[1].Value) own "the slope"
                  | Error(LinAlgError.MeanOutOfRange _), false -> ()
                  | other, _ ->
                      failtestf "a response of %g: %A" response (other |> Result.map (fun g -> g.Coefficients))

              // A slope that is rounding, 1e-17 of the intercept over 1e300, and one whose standard error is 1e-300 beside it.
              let level = y |> Array.mapi (fun i _ -> 3.0 + (if i % 2 = 0 then 1e-9 else -1e-9))

              for family, link, unit, response in
                  [ GlmFamily.Gaussian, GlmLink.Identity, 1e300, level
                    GlmFamily.Gamma, GlmLink.Inverse, 1e300, level
                    GlmFamily.Poisson, GlmLink.Sqrt, 1e304, y |> Array.map ((*) 1e-20)
                    GlmFamily.Gaussian, GlmLink.Identity, 1.0, Array.create 10 0.0 ] do
                  match fit family link unit response with
                  | Ok g -> Expect.isEmpty g.LeastSquares.Aliased (sprintf "%A under %A" family link)
                  | Error e -> failtestf "%A under %A: refused %A" family link e

          testCase "a column that is a sum of others is reported at every scale"
          <| fun () ->
              let cell i j =
                  match j with
                  | 0 -> 1.0
                  | 1 -> u[i]
                  | _ -> 1.0 + u[i]

              for family, link in units do
                  for k in [ -590; -300; -100; 0; 100; 300; 590; 1000 ] do
                      // The inverse square link is refused past 2^±511 or so, where its predictor is no float.
                      if not (link = GlmLink.InverseSquare && abs k > 511) then
                          match fitIn family link 3 cell (doubles k) with
                          | Ok g ->
                              Expect.equal g.LeastSquares.Aliased [ 2 ] (sprintf "%A under %A at 2^%d" family link k)
                              Expect.equal g.Coefficients[2] None "and has no coefficient"
                          | Error e -> failtestf "%A under %A at 2^%d: refused %A" family link k e

          testCase "the robust standard errors carry the units of the response as the model's own do"
          <| fun () ->
              let cell i j = if j = 0 then 1.0 else u[i]

              for family, link in units do
                  let x = Matrix.init 10 2 cell

                  let ratios (k: int) =
                      match fitIn family link 2 cell (doubles k) with
                      | Error e -> failtestf "%A under %A at 2^%d: refused %A" family link k e
                      | Ok g ->
                          match Glm.robustStandardErrors RobustVariant.HC1 x g with
                          | Error e -> failtestf "%A under %A at 2^%d: robust refused %A" family link k e
                          | Ok r ->
                              List.map2 (fun (a: float option) (b: float option) -> a.Value / b.Value) r g.StdErrors

                  let own = ratios 0

                  for k in [ -590; -300; 300; 590; 1000 ] do
                      if not (link = GlmLink.InverseSquare && abs k > 511) then
                          for a, b in List.zip (ratios k) own do
                              near 1e-6 a b (sprintf "%A under %A at 2^%d" family link k)

          testCase "a standard error that is no float itself is none"
          <| fun () ->
              // A slope of 0.69 with a standard error of 1.26, over 4.5e-309: the slope is a float, its error is not.
              let noise = [| 3.0; -2.0; 1.0; -1.0; 2.0; -3.0; -2.0; 1.0; 2.0; -1.0 |]

              match
                  Glm.fit
                      GlmFamily.Gaussian
                      GlmLink.Identity
                      GlmControl.defaults
                      (Matrix.init 10 2 (fun i j -> if j = 0 then 1.0 else u[i] * 4.5e-309))
                      (Vector.adopt noise)
                      (Vector.init 10 (fun _ -> 1.0))
                      (Vector.init 10 (fun _ -> 0.0))
              with
              | Ok g ->
                  Expect.isTrue (Double.IsFinite g.Coefficients[1].Value) "the slope"
                  Expect.equal g.StdErrors[1] None "its standard error, near 2.8e308"
                  Expect.isTrue g.StdErrors[0].IsSome "the intercept's"
              | Error e -> failtestf "refused %A" e ]

// ============================================================================
//  Counts of zero under the identity and the square-root link: a fit is answered
//  where the maximum has every mean above zero, and refused where it has a mean
//  of zero (D1000027.1).
// ============================================================================

[<Tests>]
let zeroCountEdgeTests =
    let cases = lazy (stoppingCases "identity-zeros.json")

    let inside, edge =
        lazy (cases.Force() |> List.filter (fun c -> List.isEmpty c.AtZero)),
        lazy (cases.Force() |> List.filter (fun c -> not (List.isEmpty c.AtZero)))

    /// The panel under quasi-Poisson with its response in units of `s`: the estimate and its standard errors move with it.
    let quasi (s: float) (c: StoppingCase) =
        let u = if c.Link = GlmLink.Sqrt then sqrt s else s

        { c with
            Family = GlmFamily.QuasiPoisson
            Scale = string s
            Response = Array.map ((*) s) c.Response
            Offset = Array.map ((*) u) c.Offset
            Coefficients = Array.map ((*) u) c.Coefficients
            StandardErrors = Array.map ((*) (u * sqrt c.Dispersion)) c.StandardErrors }

    let label (c: StoppingCase) =
        sprintf "%s, %A under %A at %s" c.Panel c.Family c.Link c.Scale

    let below (bound: float) (v: float) (what: string) =
        // Expecto's bounds accept a NaN.
        Expect.isTrue (Double.IsFinite v && v <= bound) (sprintf "%s: %g, not within %g" what v bound)

    /// Answered within `away` standard errors, each of them within `off` of itself; none where the dispersion has none.
    let agrees (control: GlmControl) (away: float) (off: float) (c: StoppingCase) =
        match fitStopping control c with
        | Error e -> failtestf "%s: refused %A" (label c) e
        | Ok g when Double.IsInfinity c.StandardErrors[0] ->
            Expect.isTrue (List.forall Option.isNone g.StdErrors) (sprintf "%s: no dispersion" (label c))
        | Ok g ->
            Expect.isLessThanOrEqual g.Iterations control.MaxIter (sprintf "%s: the cap" (label c))
            below away (standardErrorsAway g c) (label c)

            for actual, reference in Seq.zip g.StdErrors c.StandardErrors do
                below off (abs (actual.Value / reference - 1.0)) (sprintf "%s: a standard error" (label c))

    let tight = (GlmControl.create 200 1e-13).Value
    let capped cap = (GlmControl.create cap 1e-8).Value

    let refusedAt (rows: int list) (what: string) (r: Result<GlmFit, LinAlgError>) =
        match r with
        | Error(LinAlgError.MeanOutOfRange row) -> Expect.contains rows row (sprintf "%s: the row named" what)
        | other ->
            failtestf "%s: %A" what (other |> Result.map (fun g -> g.Coefficients, Seq.min (Vector.toArray g.Fitted)))

    // The ends 0.58.2 states, and units of no power of two between.
    let units =
        [ 1e-280
          1e-100
          1e-18
          1e-14
          1e-8
          1e-3
          0.037
          7.3
          1e3
          1e8
          1e14
          1e40
          1e290 ]

    testList
        "Phase 27 - counts of zero under the identity and the square-root link"
        [ testCase "a panel whose maximum has every mean above zero is answered there at the default cap"
          <| fun () ->
              // 0.58.2 refused 61 of the 113 under the identity and one of the 74 under the square root, in either family.
              Expect.equal (inside.Force()).Length 187 "every such panel of the reference is compared"

              for c in inside.Force() do
                  for c in [ c; quasi 1.0 c ] do
                      agrees GlmControl.defaults 0.1 0.05 c
                      agrees tight 1e-2 1e-3 c

          testCase "an answer has the standard errors of the maximum, and not only its coefficients"
          <| fun () ->
              // 0.58.2 was 0.04 of a standard error out here with a standard error 1.73 times its value: a zero count's mean
              // had got to 5.0e-4 of 1.7e-4, and its row weighs `1/μ`. It answered at the tenth iteration, and at that cap
              // a start again has one left to it.
              let c = inside.Force() |> List.find (fun c -> c.Panel = "a mean short")

              for cap in [ 10; 11; 25; 1000 ] do
                  for scale in [ 1.0; 1e-14 ] do
                      agrees (capped cap) 1e-3 1e-3 (quasi scale c)

                  agrees (capped cap) 1e-3 1e-3 c

          testCase "a panel whose maximum has a mean of zero is refused at that row, however many iterations are given"
          <| fun () ->
              // 46 under the identity, of which 0.58.2 answered nine in 25 iterations, and 11 under the square root.
              Expect.equal (edge.Force()).Length 57 "every such panel of the reference is compared"

              for e in edge.Force() do
                  for c in [ e; quasi 1.0 e; quasi 1e6 e ] do
                      for cap in [ 25; 50; 1000 ] do
                          fitStopping (capped cap) c
                          |> refusedAt e.AtZero (sprintf "%s in %d" (label c) cap)

          testCase "a quasi-Poisson fit under the identity link has the same outcome in every unit"
          <| fun () ->
              for c in cases.Force() do
                  if c.Link = GlmLink.Identity then
                      let own = fitStopping GlmControl.defaults (quasi 1.0 c)

                      for s in units do
                          let c = quasi s c

                          match own, fitStopping GlmControl.defaults c with
                          | Ok _, Ok _ when Double.IsInfinity c.Dispersion -> ()
                          | Ok _, Ok _ -> agrees GlmControl.defaults 0.2 0.0501 c
                          | Error a, Error b ->
                              Expect.equal b a (label c)
                              refusedAt c.AtZero (label c) (Error b)
                          | _, r -> failtestf "%s: %A" (label c) (Result.map (fun (g: GlmFit) -> g.Coefficients) r)

          testCase "a panel of no valid mean at all is refused at a row that has none"
          <| fun () ->
              // No intercept, and a column of both signs: a mean above zero at the one row is below it at the other.
              for family in [ GlmFamily.Poisson; GlmFamily.QuasiPoisson ] do
                  for link in [ GlmLink.Identity; GlmLink.Sqrt ] do
                      for scale in [ 1e-6; 1.0; 1e6 ] do
                          Glm.fit
                              family
                              link
                              GlmControl.defaults
                              (Matrix.init 4 1 (fun i _ -> if i < 2 then 1.0 else -1.0))
                              (Vector.adopt [| 3.0 * scale; 0.0; 2.0 * scale; 0.0 |])
                              (Vector.init 4 (fun _ -> 1.0))
                              (Vector.init 4 (fun _ -> 0.0))
                          |> refusedAt [ 0; 1; 2; 3 ] (sprintf "%A under %A at %g" family link scale)

          testCase "a maximum that is not the only one is no estimate"
          <| fun () ->
              // Every line through 3 at the middle rows has the same likelihood while its ends are above zero. 0.58.2
              // answered with the level one.
              for family in [ GlmFamily.Poisson; GlmFamily.QuasiPoisson ] do
                  for middle in [ 1.0; 1.25 ] do
                      match
                          Glm.fit
                              family
                              GlmLink.Identity
                              GlmControl.defaults
                              (Matrix.init 4 2 (fun i j ->
                                  if j = 0 then
                                      1.0
                                  else
                                      [| 0.0; middle; middle; 2.0 * middle |][i]))
                              (Vector.adopt [| 0.0; 5.0; 7.0; 0.0 |])
                              (Vector.init 4 (fun _ -> 1.0))
                              (Vector.init 4 (fun _ -> 0.0))
                      with
                      | Error(LinAlgError.NotConverged _) -> ()
                      | other -> failtestf "%A: %A" family (other |> Result.map (fun g -> g.Coefficients))

          testCase "a column that is a sum of others is still reported, and the rest answered as without it"
          <| fun () ->
              for c in inside.Force() |> List.filter (fun c -> c.Panel.StartsWith "1 to 4") do
                  let n = c.Design.Rows

                  let wider =
                      { c with
                          Design =
                              Matrix.init n 3 (fun i j ->
                                  if j < 2 then
                                      Matrix.item i j c.Design
                                  else
                                      Matrix.item i 0 c.Design + 2.0 * Matrix.item i 1 c.Design) }

                  match fitStopping tight wider with
                  | Ok g ->
                      Expect.equal g.LeastSquares.Aliased [ 2 ] (label c)
                      Expect.equal g.Coefficients[2] None (label c)

                      for a, b, s in
                          List.zip3
                              (List.take 2 g.Coefficients)
                              (List.ofArray c.Coefficients)
                              (List.ofArray c.StandardErrors) do
                          below 1e-6 (abs (a.Value - b) / s) (label c)
                  | Error e -> failtestf "%s: refused %A" (label c) e

          testCase "a cap the path does not end within is reported as reached, and never passed"
          <| fun () ->
              // The first panel the counts give no valid start.
              let c =
                  inside.Force()
                  |> List.find (fun c -> c.Panel.StartsWith "1 to 4" && c.Response[0] = 0.0)

              let mutable least = 0

              for cap in 1..25 do
                  match fitStopping (capped cap) c with
                  | Ok g ->
                      Expect.isLessThanOrEqual g.Iterations cap "the cap"

                      if least = 0 then
                          least <- cap
                  | Error(LinAlgError.NotConverged k) ->
                      Expect.equal k cap "the iteration named"
                      Expect.equal least 0 "answered at a smaller cap"
                  | Error(LinAlgError.MeanOutOfRange _) -> Expect.equal least 0 "answered at a smaller cap"
                  | Error e -> failtestf "at %d: %A" cap e

              Expect.isGreaterThan least 1 "answered within the default cap" ]
