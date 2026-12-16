module Fuaran.Compute.Tests.ProbabilityTests

// ============================================================================
//  compute#2 — the suite over Fuaran.Compute.Probability (D1000002.1):
//
//   * the laws hold on .NET (the node leg, LinearAlgebraTests, runs the same
//     laws and renders the same document under JavaScript);
//   * the committed law vectors are the package's answers;
//   * the eliminations are within a stated bound of the fifty-digit reference
//     `ProbabilityReference/probability_reference.py` computes, nearly
//     decomposable chains included;
//   * the consumer cycle answers its closed forms;
//   * every refusal is answered by name;
//   * the source reaches no host mathematics call;
//   * the operation table is the public surface.
// ============================================================================

open System
open System.IO
open System.Reflection
open Expecto
open Fuaran.Core
open Fuaran.Compute.LinearAlgebra
open Fuaran.Compute.Probability

let private committedPath () =
    Snapshots.repoFile (Path.Combine("conformance", "laws", ProbabilityVectors.fileName))

let private probabilityAssembly = typeof<ProbabilityOperations.Exactness>.Assembly

let private sourceName (t: Type) : string =
    let n = t.Name.Split('`').[0]

    if n.EndsWith "Module" then
        n.Substring(0, n.Length - "Module".Length)
    else
        n

/// The public functions of the `Chain` module, spelled `Chain.<function>`: the census
/// `ProbabilityOperations.exactness` is held to.
let private publishedOperations () : Set<string> =
    probabilityAssembly.GetExportedTypes()
    |> Array.filter (fun t -> t.IsAbstract && t.IsSealed && not t.IsNested)
    |> Array.collect (fun t ->
        let name = sourceName t

        if name = "Chain" then
            t.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
            |> Array.filter (fun m -> not m.IsSpecialName)
            |> Array.map (fun m -> name + "." + m.Name)
        else
            [||])
    |> Set.ofArray

let private move (s: string) (t: string) (p: float) : Move = { From = s; To = t; Probability = p }

let private ok (r: Result<'a, ChainError>) : 'a =
    match r with
    | Ok v -> v
    | Error e -> failtestf "refused: %A" e

let private consumer () : Chain =
    ok (Chain.ofMoves ProbabilityVectors.consumer.States ProbabilityVectors.consumer.Moves)

let private refusedAs (expected: ChainError) (r: Result<'a, ChainError>) (what: string) =
    match r with
    | Error e -> Expect.equal e expected what
    | Ok v -> failtestf "%s: answered %A" what v

/// The distance in units in the last place between two finite doubles of one sign.
let private ulps (a: float) (b: float) : int64 =
    abs (BitConverter.DoubleToInt64Bits a - BitConverter.DoubleToInt64Bits b)

// ---- the fifty-digit references ----------------------------------------------------------------------

/// Each elimination vector's answers, rounded to the nearest double from fifty digits by
/// `ProbabilityReference/probability_reference.py` over the committed vectors' own tables, each with the
/// answer's field. The script prints this table; a change to a vector's chain is a change here.
let private references: (string * string * float list) list =
    [ "stationary-consumer", "shares", [ 0.5263157894736842; 0.3157894736842105; 0.15789473684210525 ]
      "stationary-two-cycle", "shares", [ 0.5; 0.5 ]
      "stationary-transient-into-cycle", "shares", [ 0.0; 0.3333333333333333; 0.3333333333333333; 0.3333333333333333 ]
      "stationary-nearly-decomposable-1e-6",
      "shares",
      [ 0.38016520925253544
        0.19008260187173523
        0.1652894178446825
        0.2644627710310468 ]
      "stationary-nearly-decomposable-1e-10",
      "shares",
      [ 0.380165289248198
        0.19008264462382352
        0.16528925621451176
        0.26446280991346677 ]
      "stationary-nearly-decomposable-1e-14",
      "shares",
      [ 0.3801652892561976
        0.19008264462809873
        0.16528925619834872
        0.264462809917355 ]
      "stationary-birth-death",
      "shares",
      [ 0.99998
        1.99996e-05
        3.9999200000000005e-10
        7.999840000000003e-15
        1.5999680000000005e-19
        3.1999360000000014e-24 ]
      "stationary-drawn-6",
      "shares",
      [ 2.139071675661577e-15
        2.1344643469494977e-15
        7.128934724169461e-16
        8.602250546517551e-10
        0.9999999985210818
        6.186881715203915e-10 ]
      "stationary-drawn-8",
      "shares",
      [ 0.00024018352345038242
        0.07940805679913386
        0.21548406259323763
        0.0002403282643650022
        0.21600661909679356
        0.216246189899323
        0.13618727991197777
        0.1361872799117188 ]
      "stationary-drawn-12",
      "shares",
      [ 1.430972340484142e-09
        9.430079794463885e-07
        0.27199339000714057
        3.771961702757272e-07
        0.00038833676735035955
        4.883182532405688e-07
        4.672013785725558e-10
        9.432787219403126e-07
        0.18447255089652714
        8.673848370234762e-07
        0.27160543127576925
        0.271536669969077 ]
      "absorption-fair-ruin-5",
      "expectedVisits",
      [ 1.6
        1.2
        0.8
        0.4
        1.2
        2.4
        1.6
        0.8
        0.8
        1.6
        2.4
        1.2
        0.4
        0.8
        1.2
        1.6 ]
      "absorption-fair-ruin-5", "probabilities", [ 0.8; 0.2; 0.6; 0.4; 0.4; 0.6; 0.2; 0.8 ]
      "absorption-fair-ruin-5", "expectedSteps", [ 4.0; 6.0; 6.0; 4.0 ]
      "absorption-ruin-6-up-0.4",
      "expectedVisits",
      [ 1.586466165413534
        0.9774436090225564
        0.5714285714285715
        0.30075187969924816
        0.12030075187969928
        1.4661654135338347
        2.443609022556391
        1.4285714285714288
        0.7518796992481204
        0.30075187969924816
        1.2857142857142856
        2.142857142857143
        2.7142857142857144
        1.4285714285714288
        0.5714285714285715
        1.0150375939849623
        1.6917293233082706
        2.142857142857143
        2.443609022556391
        0.9774436090225564
        0.6090225563909774
        1.0150375939849623
        1.2857142857142856
        1.4661654135338347
        1.586466165413534 ]
      "absorption-ruin-6-up-0.4",
      "probabilities",
      [ 0.9518796992481203
        0.048120300751879716
        0.8796992481203008
        0.12030075187969928
        0.7714285714285714
        0.22857142857142862
        0.6090225563909774
        0.3909774436090226
        0.3654135338345864
        0.6345864661654136 ]
      "absorption-ruin-6-up-0.4",
      "expectedSteps",
      [ 3.5563909774436095
        6.390977443609023
        8.142857142857142
        8.270676691729323
        5.962406015037594 ]
      "absorption-rare",
      "expectedVisits",
      [ 333333333334.5556; 222222222222.5926; 333333333333.2222; 222222222223.03702 ]
      "absorption-rare",
      "probabilities",
      [ 0.3333333333342222
        0.6666666666657778
        0.3333333333328889
        0.6666666666671112 ]
      "absorption-rare", "expectedSteps", [ 555555555557.1482; 555555555556.2593 ]
      "passage-consumer-to-bought", "times", [ 6.666666666666667; 3.333333333333333; 6.333333333333334 ]
      "passage-consumer-to-not-ready", "times", [ 1.9; 3.0; 1.25 ]
      "passage-nearly-decomposable-1e-10",
      "times",
      [ 7500000003.447917; 7500000002.614583; 4.0625000001445315; 3.781250000055599 ]
      "passage-birth-death-to-top",
      "times",
      [ 6.250250007500197e+23
        6.250250007500197e+23
        6.250250007500147e+23
        6.250250005000098e+23
        6.250125002500048e+23
        3.125062501250024e+23 ]
      "passage-drawn-8",
      "times",
      [ 1.0035645446155206
        4164.7724887657005
        4163.7724887643435
        4160.975416862475
        4160.9696508396855
        4159.9696508396855
        4162.371231381036
        4161.371231381031 ] ]

/// The bound, in units in the last place, each elimination answer keeps from its reference: twice the
/// largest distance measured, four units (D1000002.1).
let private referenceBound = 8L

let private answerOf (id: string) (field: string) : float list =
    let case = ProbabilityVectors.cases |> List.find (fun c -> c.Id = id)

    let rec floats (cell: CorpusCell) : float list =
        match cell with
        | CorpusCell.List xs -> xs |> List.collect floats
        | CorpusCell.Value(JStr h) -> [ ElementaryVectors.ofHex h ]
        | other -> failtestf "%s: %A is not a float" id other

    match case.Run() with
    | CorpusCell.Row fields ->
        match fields |> List.tryFind (fun (k, _) -> k = field) with
        | Some(_, cell) -> floats cell
        | None -> failtestf "%s answers no %s" id field
    | other -> failtestf "%s: %A" id other

[<Tests>]
let tests =
    testList
        "compute#2 - probability"
        [ testCase "probabilityLaws hold on .NET"
          <| fun () ->
              let laws = ProbabilityLaws.laws 590 200
              Expect.equal laws.Length 10 "the family is the ten laws of compute#2"

              for name, verdict in laws do
                  match verdict with
                  | Ok() -> ()
                  | Error why -> failtestf "%s: %s" name why

          testCase "the committed law vectors are the package's answers"
          <| fun () ->
              let committed = File.ReadAllText(committedPath ())

              match CorpusFile.firstDifference committed (ProbabilityVectors.render ()) with
              | None -> ()
              | Some d ->
                  failtestf
                      "%s is stale at line %d:\n  committed: %A\n  rendered:  %A\n  Remedy: dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws"
                      ProbabilityVectors.fileName
                      d.Line
                      d.Committed
                      d.Rendered

          testCase "every elimination is within its bound of the fifty-digit reference"
          <| fun () ->
              Expect.equal references.Length 24 "a reference for every answer of every elimination vector"

              for id, field, expected in references do
                  let answered = answerOf id field
                  Expect.equal answered.Length expected.Length (sprintf "%s: one reference per %s" id field)

                  for a, r in List.zip answered expected do
                      if r = 0.0 then
                          Expect.equal a 0.0 (sprintf "%s: an exact zero stays zero" id)
                      else
                          let d = ulps a r

                          if d > referenceBound then
                              failtestf "%s: %s answered %.17g, %d ulps from the reference %.17g" id field a d r

          testCase "the consumer cycle answers its closed forms"
          <| fun () ->
              // p = 0.3, q = 0.4, r = 0.1, s = 0.2: D = 0.5 · 0.8 + 0.3 · 0.8 + 0.3 · 0.4 = 0.76.
              let c = consumer ()
              let shares = ok (Chain.stationary c)
              let times = ok (Chain.passageTimes c "bought")

              for answered, exact in List.zip shares [ 10.0 / 19.0; 6.0 / 19.0; 3.0 / 19.0 ] do
                  Expect.isLessThanOrEqual (ulps answered exact) 4L "a long-run share is its closed form"

              for answered, exact in List.zip times [ 20.0 / 3.0; 10.0 / 3.0; 19.0 / 3.0 ] do
                  Expect.isLessThanOrEqual (ulps answered exact) 4L "an expected time to purchase is its closed form"

              Expect.equal (Chain.closedClasses c) [ [ "not ready"; "ready"; "bought" ] ] "one closed class"

          testCase "the estimate from counts is the table the counts were taken from"
          <| fun () ->
              let estimated =
                  ok (Chain.estimate ProbabilityVectors.consumer.States ProbabilityVectors.consumerTallies)

              let stated = consumer ()

              for i in 0..2 do
                  for j in 0..2 do
                      Expect.equal
                          (Matrix.item i j (Chain.matrix estimated))
                          (Matrix.item i j (Chain.matrix stated))
                          "a share of a hundred counts is the decimal probability"

              Expect.equal (Chain.moves estimated) ProbabilityVectors.consumer.Moves "the table reads back"

          testCase "a periodic chain is answered, and its distribution cycles about the shares"
          <| fun () ->
              let c = ok (Chain.ofMoves [ "a"; "b" ] [ move "a" "b" 1.0; move "b" "a" 1.0 ])
              Expect.equal (ok (Chain.stationary c)) [ 0.5; 0.5 ] "the long-run shares"
              Expect.equal (ok (Chain.distributionAfter c [ 1.0; 0.0 ] 7)) [ 0.0; 1.0 ] "an odd period is at b"
              Expect.equal (ok (Chain.distributionAfter c [ 1.0; 0.0 ] 8)) [ 1.0; 0.0 ] "an even period is at a"

          testCase "every refusal is answered by name"
          <| fun () ->
              let c = consumer ()
              let states = ProbabilityVectors.consumer.States
              let tallies = ProbabilityVectors.consumerTallies
              refusedAs ChainError.NoStates (Chain.ofMoves [] []) "no states"
              refusedAs (ChainError.DuplicateState "a") (Chain.ofMoves [ "a"; "b"; "a" ] []) "a repeated state"

              refusedAs
                  (ChainError.UnknownState "c")
                  (Chain.ofMoves [ "a"; "b" ] [ move "a" "c" 1.0 ])
                  "a move to a state not in the order"

              refusedAs
                  (ChainError.DuplicateMove("a", "b"))
                  (Chain.ofMoves [ "a"; "b" ] [ move "a" "b" 0.5; move "a" "b" 0.5; move "b" "a" 1.0 ])
                  "a move listed twice"

              refusedAs
                  (ChainError.NegativeCount("bought", "ready", -1))
                  (Chain.estimate
                      states
                      ({ From = "bought"
                         To = "ready"
                         Count = -1 }
                       :: tallies))
                  "a negative count"

              refusedAs
                  (ChainError.NoMovesOut "ready")
                  (Chain.estimate states (tallies |> List.filter (fun t -> t.From <> "ready")))
                  "a state never seen to leave"

              refusedAs
                  (ChainError.NotFinite("a", "b"))
                  (Chain.ofMoves [ "a"; "b" ] [ move "a" "b" infinity; move "b" "a" 1.0 ])
                  "a probability that is not finite"

              refusedAs
                  (ChainError.NegativeProbability("a", "a", -0.5))
                  (Chain.ofMoves [ "a"; "b" ] [ move "a" "a" -0.5; move "a" "b" 1.5; move "b" "a" 1.0 ])
                  "a negative probability"

              refusedAs
                  (ChainError.RowSum("a", 0.875))
                  (Chain.ofMoves [ "a"; "b" ] [ move "a" "b" 0.875; move "b" "a" 1.0 ])
                  "a row that does not sum to one"

              refusedAs (ChainError.StartLength(3, 2)) (Chain.distributionAfter c [ 0.5; 0.5 ] 1) "a short start"

              refusedAs
                  (ChainError.InvalidStart("ready", -0.25))
                  (Chain.distributionAfter c [ 1.25; -0.25; 0.0 ] 1)
                  "a negative start share"

              match Chain.distributionAfter c [ 1.0; nan; 0.0 ] 1 with
              | Error(ChainError.InvalidStart("ready", v)) -> Expect.isTrue (Double.IsNaN v) "the share is named"
              | other -> failtestf "a start that is not a number: %A" other

              refusedAs
                  (ChainError.StartSum 0.75)
                  (Chain.distributionAfter c [ 0.5; 0.25; 0.0 ] 1)
                  "a start that does not sum to one"

              refusedAs
                  (ChainError.NegativePeriods -1)
                  (Chain.distributionAfter c [ 1.0; 0.0; 0.0 ] -1)
                  "negative periods"

              refusedAs (ChainError.NegativeStream -1) (Chain.simulate c "ready" 3 1L -1) "a negative stream"
              refusedAs (ChainError.NegativePeriods -2) (Chain.simulate c "ready" -2 1L 0) "a negative path length"
              refusedAs (ChainError.UnknownState "browsing") (Chain.simulate c "browsing" 3 1L 0) "an unknown start"

              let split =
                  ok (
                      Chain.ofMoves
                          [ "a"; "b"; "c" ]
                          [ move "a" "a" 1.0; move "b" "a" 0.5; move "b" "c" 0.5; move "c" "c" 1.0 ]
                  )

              refusedAs
                  (ChainError.MultipleClosedClasses [ [ "a" ]; [ "c" ] ])
                  (Chain.stationary split)
                  "two closed classes, named"

              refusedAs ChainError.NoAbsorbingState (Chain.absorption c) "no absorbing state"

              let trapped =
                  ok (Chain.ofMoves [ "a"; "b"; "end" ] [ move "a" "b" 1.0; move "b" "a" 1.0; move "end" "end" 1.0 ])

              refusedAs
                  (ChainError.Unreachable "a")
                  (Chain.absorption trapped)
                  "a transient pair that is never absorbed"

              refusedAs (ChainError.Unreachable "end") (Chain.passageTimes trapped "a") "a target never reached"
              refusedAs (ChainError.UnknownState "browsing") (Chain.passageTimes c "browsing") "an unknown target"

          testCase "a seeded path replays and reads one uniform number a period"
          <| fun () ->
              let c = consumer ()
              let path = ok (Chain.simulate c "not ready" 50 2026L 0)
              Expect.equal path (ok (Chain.simulate c "not ready" 50 2026L 0)) "the same seed and stream replay"
              Expect.equal path.Length 51 "the start, then one state a period"
              Expect.equal (ok (Chain.simulate c "not ready" 0 2026L 0)) [ "not ready" ] "no periods is the start"

              Expect.notEqual path (ok (Chain.simulate c "not ready" 50 2026L 1)) "another stream is another path"

          testCase "the package's source reaches no host mathematics call"
          <| fun () ->
              let hostCall =
                  Text.RegularExpressions.Regex(
                      @"Math\.\w+|(?<![\w.])(exp|log|log10|log2|pown|floor|ceil|round|truncate|abs|sqrt|sin|cos|tan|sinh|cosh|tanh|atan|atan2|asin|acos)\s+[\w(]|\*\*"
                  )

              for file in [ "Chain.fs"; "ProbabilityOperations.fs" ] do
                  let source =
                      File.ReadAllText(Snapshots.repoFile (Path.Combine("src", "Fuaran.Compute.Probability", file)))

                  let code =
                      source.Split('\n')
                      |> Array.filter (fun l -> not (l.TrimStart().StartsWith "//"))
                      |> String.concat "\n"

                  let hits =
                      hostCall.Matches code
                      |> Seq.map (fun m -> m.Value)
                      |> Seq.distinct
                      |> List.ofSeq

                  Expect.isEmpty hits (sprintf "no host mathematics call in %s" file)

          testCase "ProbabilityOperations.exactness classifies exactly the published operations, every one Pinned"
          <| fun () ->
              let declared = ProbabilityOperations.exactness |> List.map fst
              Expect.equal (List.distinct declared) declared "no operation is classified twice"
              let published = publishedOperations ()
              Expect.equal published.Count 11 "the census found the eleven operations of the Chain module"
              Expect.equal (Set.ofList declared) published "the table is the published operation set"

              Expect.isTrue
                  (ProbabilityOperations.exactness
                   |> List.forall (fun (_, e) -> e = ProbabilityOperations.Exactness.Pinned))
                  "every operation here is Pinned (D1000002.1)"

              Expect.equal
                  (ProbabilityOperations.exactnessOf "Chain.stationary")
                  (Some ProbabilityOperations.Exactness.Pinned)
                  "a lookup"

              Expect.equal (ProbabilityOperations.exactnessOf "Chain.eigenvalues") None "no spectrum is published" ]
