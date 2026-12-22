module Fuaran.Compute.Tests.RegressionTests

// ---------------------------------------------------------------------------
// Phase 632 — Fuaran.Compute.Regression held on .NET; the node leg that runs its
// laws and renders its document under Fable is LinearAlgebraTests' (one Fable
// compile for the three packages).
//
//   * `RegressionLaws.laws` on .NET, at the seed and count the linear-algebra
//     laws run at, and the probe that shows the fold's byte laws see an order.
//   * The committed hard-input vectors (`conformance/laws/regression-laws.json`)
//     are the package's answers, and a handful are checked against values worked
//     by hand.
//   * `RegressionOperations.exactness` is the published operation set, both ways.
//
// Every test here left LinearAlgebraTests with the code it holds (Phases 591,
// 595, 598 and 600), its body unchanged.
// ---------------------------------------------------------------------------

open System
open System.IO
open System.Reflection
open Expecto
open Fuaran.Core
open Fuaran.Compute.LinearAlgebra
open Fuaran.Compute.Regression

let private bits (x: float) = BitConverter.DoubleToInt64Bits x

let private committedPath () =
    Snapshots.repoFile (Path.Combine("conformance", "laws", RegressionVectors.fileName))

/// The vector with this id, as the document's line for it.
let private lineOf (id: string) : string =
    RegressionVectors.render().Split('\n')
    |> Array.find (fun l -> l.Contains(sprintf "\"id\": \"%s\"" id))

/// The public functions of the package's operation modules, spelled `<Module>.<function>` — the census
/// `RegressionOperations.exactness` is held to.
let private publishedOperations () : Set<string> =
    let modules =
        set
            [ "QRAccumulator"
              "LeastSquares"
              "LimitedLeastSquares"
              "RegressionWire"
              "GlmControl"
              "Glm" ]

    typeof<QRAccumulator>.Assembly.GetExportedTypes()
    |> Array.filter (fun t -> t.IsAbstract && t.IsSealed && t.Namespace = "Fuaran.Compute.Regression")
    |> Array.collect (fun t ->
        let name =
            if t.Name.EndsWith "Module" then
                t.Name.Substring(0, t.Name.Length - "Module".Length)
            else
                t.Name

        if modules.Contains name then
            t.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
            |> Array.filter (fun m -> not m.IsSpecialName)
            |> Array.map (fun m -> name + "." + m.Name)
        else
            [||])
    |> Set.ofArray

[<Tests>]
let tests =
    testList
        "Phase 632 - regression"
        [ testCase "regressionLaws hold on .NET"
          <| fun () ->
              for name, verdict in RegressionLaws.laws 590 200 do
                  match verdict with
                  | Ok() -> ()
                  | Error why -> failtestf "%s: %s" name why

          testCase "rows folded in another order answer other bits, so the byte laws see an order"
          <| fun () ->
              // The fold is the contract (DECISIONS.md D49 items 1 and 9): reversing the rows of a
              // generic design moves the last bits of R, which is why the append and codec laws can fail.
              let x = Matrix.init 7 3 (fun i j -> float ((i * 7 + j * 3) % 11) / 7.0 - 0.6)
              let y = Vector.init 7 (fun i -> float (i * i % 5) / 3.0)
              let w = Vector.init 7 (fun _ -> 1.0)
              let rev = Matrix.init 7 3 (fun i j -> x[6 - i, j])
              let ry = Vector.init 7 (fun i -> y[6 - i])

              let fold a b =
                  QRAccumulator.empty 3 |> QRAccumulator.addRows a b w

              let state (r: Result<QRAccumulator, LinAlgError>) =
                  match r with
                  | Ok acc ->
                      Array.append (Matrix.toColumnMajor (QRAccumulator.r acc)) (Vector.toArray (QRAccumulator.qty acc))
                      |> Array.map bits
                  | Error e -> failtestf "refused: %A" e

              Expect.notEqual (state (fold rev ry)) (state (fold x y)) "a reversed fold differs in its bits"

          testCase "the least-squares vectors answer what was worked by hand"
          <| fun () ->
              let has (id: string) (fragment: string) =
                  Expect.stringContains (lineOf id) fragment (sprintf "%s answers %s" id fragment)

              let h = LinearAlgebraVectors.hex
              // y = 2 + 3t exactly: the coefficients are 2 and 3 to the bit.
              has "lsq-exact-line" (sprintf "\"coefficients\": [\"%s\", \"%s\"]" (h 2.0) (h 3.0))
              // The later copy of a column is aliased, its coefficient the token.
              has "lsq-duplicate-column-aliased" "\"aliased\"], \"rank\": 2, \"aliased\": [2]"
              has "lsq-zero-column-aliased" "\"rank\": 1, \"aliased\": [0]"
              has "lsq-no-rows" "\"rank\": 0, \"aliased\": [0, 1]"
              // A zero weight is not counted; a negative or infinite one is refused by row.
              has "lsq-zero-weight-outlier-ignored" "\"count\": 3"
              has "qr-refuses-negative-weight" "{ \"case\": \"invalidWeight\", \"row\": 1 }"
              has "qr-refuses-nan-cell" "{ \"case\": \"notFinite\", \"row\": 1, \"col\": 1 }"
              has "qr-refuses-infinite-response" "{ \"case\": \"notFinite\", \"row\": 0, \"col\": 1 }"

          testCase "every limited vector is the best of every combination of its limits, and the one the rule names"
          <| fun () ->
              // Up to nine columns, by the slow answer, which shares only the plain solve with the search
              // (D1000019.1 item 7). The bound is that of `RegressionLaws`' laws.
              let compared =
                  RegressionVectors.cases
                  |> List.filter (fun c -> c.Op = "limitedLeastSquares")
                  |> List.choose (fun c ->
                      match RegressionVectors.limited c with
                      | Error _ -> None
                      | Ok fit ->
                          // A response near the largest double is brought down with its limits and its
                          // coefficients, so that its squares are doubles.
                          let b = RegressionLaws.limitedValues fit

                          let part name =
                              LinearAlgebraVectors.vec c name |> Vector.toArray

                          let down =
                              if part "y" |> Array.exists (fun v -> abs v > 1e150) then
                                  1e-300
                              else
                                  1.0

                          let lowered = Array.map (fun v -> v * down)

                          let x, y, w =
                              LinearAlgebraVectors.mat c "x",
                              Vector.ofArray (lowered (part "y")),
                              Vector.ofArray (part "w")

                          let lower, upper, b = lowered (part "lower"), lowered (part "upper"), lowered b
                          let norms, size = RegressionLaws.limitedSize x y w
                          let answers = RegressionLaws.limitedAnswers lower upper x y w
                          let best, at = List.minBy fst answers
                          let own = RegressionLaws.limitedAnswers b b x y w |> List.head |> fst
                          let s = max (size b) (size at)
                          let r = 4.0 * float (max x.Rows x.Cols) * 2.220446049250313e-16 * s
                          Expect.isLessThanOrEqual (own - best) (r * (norms[0] + sqrt own + r)) (c.Id + ": the fit")

                          Array.iteri
                              (fun j v ->
                                  Expect.isTrue
                                      (v >= lower[j] && v <= upper[j])
                                      (sprintf "%s: column %d is allowed" c.Id j))
                              b

                          // Over a near-copy, equal fits are too close to tell which coefficients tie.
                          if not (c.Id.Contains "near-copy") then
                              let named = RegressionLaws.limitedRule (1e-12 * s * s) norms s answers

                              Array.iteri
                                  (fun j v ->
                                      Expect.isLessThanOrEqual
                                          (norms[j + 1] * abs (v - named[j]))
                                          (1e-12 * s)
                                          (sprintf "%s: column %d is the rule's, %.17g" c.Id j named[j]))
                                  b

                          Some c.Id)

              Expect.isGreaterThan compared.Length 20 "the limited vectors were compared"

          testCase "the limited vectors answer what was worked by hand"
          <| fun () ->
              let has (id: string) (fragment: string) =
                  Expect.stringContains (lineOf id) fragment (sprintf "%s answers %s" id fragment)

              has "limited-not-reached" "\"solves\": 1"

              has
                  "limited-one-column-held-low"
                  (sprintf "\"coefficients\": [\"%s\"], \"states\": [\"lower\"]" (LinearAlgebraVectors.hex 2.5))
              // Three copies share 2.5 with a limit of 1 each: the last takes what the others cannot.
              has "limited-copies-share" "\"states\": [\"upper\", \"upper\", \"free\"]"
              has "limited-copy-left-out" "\"omitted\""
              // 1 and 1 at their limits, so the sum of the two columns is needed, and is found.
              has "limited-dependent-column-determined" "\"states\": [\"upper\", \"upper\", \"free\"]"
              // Raising the second as far as it goes brings the last a little nearer to zero.
              has "limited-thinner-dependence" "\"states\": [\"free\", \"upper\", \"free\"]"
              has "limited-copy-not-allowed-zero" "\"states\": [\"free\", \"lower\"]"
              has "limited-refuses-a-faint-column" "{ \"case\": \"outOfRange\", \"column\": 1 }"
              has "limited-refuses-a-faint-response" "{ \"case\": \"outOfRange\", \"column\": 1 }"
              has "limited-refuses-a-vanished-column" "{ \"case\": \"outOfRange\", \"column\": 1 }"
              has "limited-refuses-an-overflow" "{ \"case\": \"solutionOverflow\", \"column\": 1 }"
              has "limited-refuses-a-nan-limit" "{ \"case\": \"limitNotANumber\", \"column\": 0 }"
              has "limited-refuses-crossed-limits" "{ \"case\": \"noValueAllowed\", \"column\": 1 }"

          testCase "a column for each group beside shared columns is answered, not refused"
          <| fun () ->
              // Three to ten groups, one to four shared columns constant within them, coefficients at least
              // zero, whole-number data (whose ties are exact) and not (D1000019.1 item 4).
              let mutable s = 19.0

              let next (n: int) =
                  s <- (s * 48271.0) % 2147483647.0
                  int (s % float n)

              let mutable refused = []

              for k in 1..4000 do
                  let whole = k % 2 = 0
                  let groups, shared, rows = 3 + next 8, 1 + next 4, 1 + next 3

                  let level () =
                      if whole then
                          float (next 4)
                      else
                          float (1 + next 100000) / 100000.0

                  let levels = Array2D.init shared groups (fun _ _ -> level ())

                  let x =
                      Matrix.init (groups * rows) (groups + shared) (fun i j ->
                          let g = i / rows

                          if j >= groups then levels[j - groups, g]
                          elif j = g then 1.0
                          else 0.0)

                  let y = Vector.init x.Rows (fun _ -> 4.0 * level () - 1.0)
                  let all v = Vector.init x.Cols (fun _ -> v)

                  match LimitedLeastSquares.solve (all 0.0) (all infinity) x y (Vector.init x.Rows (fun _ -> 1.0)) with
                  | Ok _ -> ()
                  | Error e -> refused <- sprintf "%d: %A" k e :: refused

              Expect.isEmpty refused "every one of 4,000 designs is answered"

          testCase "the committed law vectors are the package's answers"
          <| fun () ->
              let committed = File.ReadAllText(committedPath ())

              match CorpusFile.firstDifference committed (RegressionVectors.render ()) with
              | None -> ()
              | Some d ->
                  failtestf
                      "%s is stale at line %d:\n  committed: %A\n  rendered:  %A\n  Remedy: dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws"
                      RegressionVectors.fileName
                      d.Line
                      d.Committed
                      d.Rendered

          testCase "RegressionOperations.exactness classifies exactly the published operations, every one Pinned"
          <| fun () ->
              let declared = RegressionOperations.exactness |> List.map fst
              Expect.equal (List.distinct declared) declared "no operation is classified twice"
              let published = publishedOperations ()
              Expect.isNonEmpty (Set.toList published) "the census found the operation modules"
              Expect.equal (Set.ofList declared) published "the table is the published operation set"

              Expect.isTrue
                  (RegressionOperations.exactness
                   |> List.forall (fun (_, e) -> e = RegressionOperations.Exactness.Pinned))
                  "every operation here is Pinned (DECISIONS.md D49 item 7)"

              Expect.equal
                  (RegressionOperations.exactnessOf "Glm.fit")
                  (Some RegressionOperations.Exactness.Pinned)
                  "a lookup"

              Expect.equal
                  (RegressionOperations.exactnessOf "Blas.gemv")
                  None
                  "a matrix operation is not this package's" ]
