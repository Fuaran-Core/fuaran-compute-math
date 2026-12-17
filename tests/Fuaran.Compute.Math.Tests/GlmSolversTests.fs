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
let private negbin (counts: float list) =
    let y = List.toArray counts
    let n = y.Length
    let x = Matrix.init n 2 (fun i j -> if j = 0 then 1.0 else float i / 10.0)

    Glm.fit
        (GlmFamily.NegativeBinomial None)
        GlmLink.Log
        GlmControl.defaults
        x
        (Vector.adopt y)
        (Vector.adopt (Array.create n 1.0))
        (Vector.adopt (Array.zeroCreate n))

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
              "a moment start below the bracket's floor is moved into it: the refusal is the coefficients' (sweep-3200)"
          <| fun () ->
              // The start Σw/Σw(y/μ − 1)² is 9.6e-10, below 2⁻²⁰, where θ at the Poisson means is 3.6e-5;
              // the coefficients then run off (no finite estimate), so the fit is refused for them.
              let counts = List.replicate 9 0.0 @ [ 1.0; 10.0; 0.0; 0.0; 0.0; 0.0; 0.0; 829.0 ]

              match negbin counts with
              | Error(LinAlgError.Separation _) -> ()
              | other -> failtestf "expected Separation, got %A" (other |> Result.map (fun g -> g.Theta)) ]

// ============================================================================
//  The negative binomial at large counts. θ's score, information and log-likelihood read
//  ψ(θ + y) − ψ(θ), ψ′(θ) − ψ′(θ + y) and ln Γ(θ + y) − ln Γ(θ) for every count. Summed one
//  term per unit of the count, a fit at counts near 10⁶ took seconds, at 10¹⁰ did not finish,
//  and above 2⁵³ could never finish: `k + 1` no longer moves `k`.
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
        [ for scale in [ 1e6; 1e8 ] ->
              testCase (sprintf "θ at counts near %g is estimated in bounded time" scale)
              <| fun () ->
                  match answered scale with
                  | Ok g ->
                      // The counts are one shape at every scale, so θ is near its value at 10⁴, 3.178.
                      let theta = g.Theta.Value
                      Expect.isTrue (abs (theta - 3.178) < 0.01) (sprintf "θ %.17g near 3.178" theta)
                      Expect.isTrue (g.ThetaStdError.Value > 0.0) "θ has a standard error"
                  | Error e -> failtestf "the fit at counts near %g was refused: %A" scale e

          for scale in [ 1e10; 1e15; 1e20; 1e100; 1e300 ] ->
              testCase (sprintf "a fit at counts near %g is refused by name in bounded time" scale)
              <| fun () ->
                  // From about 10⁹ the deviance the coefficients' iteration reads is below its own
                  // rounding, so that iteration does not settle; it is refused, and in bounded time.
                  match answered scale with
                  | Ok g -> failtestf "the fit at counts near %g answered θ %A" scale g.Theta
                  | Error _ -> ()

          yield
              testCase "a log-likelihood past the float range is refused, not read as settled"
              <| fun () ->
                  // The change the alternation reads is ∞ − ∞ here; compared as a number, NaN read as settled
                  // and the Poisson coefficients came back as the fit.
                  match answered 1.4e307 with
                  | Error(LinAlgError.ThetaNotConverged 0) -> ()
                  | other -> failtestf "expected ThetaNotConverged 0, got %A" (other |> Result.map (fun g -> g.Theta)) ]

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

/// One line per (θ, count): `<θ> <y> <ψ(θ+y) − ψ(θ)> <ψ′(θ) − ψ′(θ+y)> <ln Γ(θ+y) − ln Γ(θ)>`, each a bit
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
        let s1, s2, l =
            if finite then
                Glm.finiteCountSums theta y
            else
                Glm.digammaCountSum theta y, Glm.trigammaCountSum theta y, Glm.gammaLnCountSum theta y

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

/// The derived bound of each sum (ψ, ψ′, ln Γ), in units of `2⁻⁵³` relative to the sum: a first-order worst
/// case over every rounding the sixteen summed terms and the closed form make, `Elementary.ln` within one unit
/// in the last place (the release entry gives the accounting).
let private countSumBound = [| 18.0; 20.0; 14.0 |]

/// The measured worst of each sum: over 2400000 pairs drawn with full random mantissas
/// (`--count-sums-cases drawn 2400000`), 9.868, 9.818 and 5.183 units of `2⁻⁵³`.
let private countSumMeasured = [| 9.868; 9.818; 5.183 |]

let private unit53 = 1.0 / 9007199254740992.0

let private fromHex (h: string) =
    BitConverter.Int64BitsToDouble(Convert.ToInt64(h, 16))

/// The recorded reference: `<θ> <y> <ψ> <ψ′> <ln Γ>` a line.
let private countSumReference () =
    File.ReadAllLines(
        Snapshots.repoFile (
            Path.Combine("tests", "Fuaran.Compute.Math.Tests", "fixtures", "glm-reference", "count-sums.txt")
        )
    )
    |> Array.filter (fun l -> l.Length > 0 && not (l.StartsWith "#"))
    |> Array.map (fun l -> l.Split ' ' |> Array.map fromHex)

/// The distance of `answer` from `reference` in units of `2⁻⁵³` relative to the reference; infinite
/// where one is infinite and the other not.
let private distance (answer: float) (reference: float) =
    if Double.IsInfinity reference || Double.IsInfinity answer then
        (if answer = reference then 0.0 else infinity)
    else
        abs (answer - reference) / abs reference / unit53

[<Tests>]
let countSumTests =
    testList
        "negative binomial count sums"
        [ testCase "below the threshold each sum is the finite sum, bit for bit"
          <| fun () ->
              for theta in thetaGrid do
                  for y in [ 0.0; 1.0; 2.0; 17.0; 255.0; 829.0; Glm.countSumClosedFrom - 1.0 ] do
                      let s1, s2, l = Glm.finiteCountSums theta y

                      Expect.equal
                          (hex (Glm.digammaCountSum theta y),
                           hex (Glm.trigammaCountSum theta y),
                           hex (Glm.gammaLnCountSum theta y))
                          (hex s1, hex s2, hex l)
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
                         Glm.gammaLnCountSum theta y |]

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

              // Past the float range the log-gamma difference is infinite, and answered so.
              Expect.isGreaterThan
                  (rows |> Array.filter (fun r -> Double.IsPositiveInfinity r[4]) |> Array.length)
                  10
                  "points past the float range are recorded"

          testCase "the finite sum the closed form replaces is outside the bound just above the threshold"
          <| fun () ->
              // The comparison can fail: at the recorded points with counts below 2¹², the finite sum,
              // a term per unit, is further than the bound from the reference for some sum.
              let outside =
                  countSumReference ()
                  |> Array.filter (fun r -> r[1] < 4096.0)
                  |> Array.exists (fun r ->
                      let s1, s2, l = Glm.finiteCountSums r[0] r[1]

                      distance s1 r[2] > countSumBound[0]
                      || distance s2 r[3] > countSumBound[1]
                      || distance l r[4] > countSumBound[2])

              Expect.isTrue outside "the bound tells the closed form from the finite sum"

          testCase "the closed form's work does not grow with the count"
          <| fun () ->
              match
                  within 5.0 (fun () -> [ for y in countGrid -> Glm.gammaLnCountSum 0.5 y + Glm.digammaCountSum 0.5 y ])
              with
              | Some sums -> Expect.equal sums.Length countGrid.Length "every count answered"
              | None -> failtest "the sums over every count did not answer within five seconds" ]
