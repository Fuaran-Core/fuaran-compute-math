module Fuaran.Compute.Tests.QueueingTests

// ============================================================================
//  compute#4 — the suite over Fuaran.Compute.Queueing (D1000004.1):
//
//   * the laws hold on .NET (the node leg, LinearAlgebraTests, runs the same
//     laws and renders the same document under JavaScript);
//   * the committed law vectors are the package's answers;
//   * the answers are within a stated bound of the fifty-digit reference
//     `QueueingReference/queueing_reference.py` computes, populations of a
//     million included;
//   * the consumer cycle's worked example answers its closed forms, open and
//     closed, for a market of a million;
//   * the source reaches no host mathematics call;
//   * the operation table is the public surface.
// ============================================================================

open System
open System.IO
open System.Reflection
open Expecto
open Fuaran.Core
open Fuaran.Compute.Distributions
open Fuaran.Compute.Probability
open Fuaran.Compute.Queueing

let private committedPath () =
    Snapshots.repoFile (Path.Combine("conformance", "laws", QueueingVectors.fileName))

let private queueingAssembly = typeof<QueueingOperations.Exactness>.Assembly

let private sourceName (t: Type) : string =
    let n = t.Name.Split('`').[0]

    if n.EndsWith "Module" then
        n.Substring(0, n.Length - "Module".Length)
    else
        n

/// The public functions of the operation modules, spelled `<Module>.<function>`: the census
/// `QueueingOperations.exactness` is held to.
let private publishedOperations () : Set<string> =
    queueingAssembly.GetExportedTypes()
    |> Array.filter (fun t -> t.IsAbstract && t.IsSealed && not t.IsNested)
    |> Array.collect (fun t ->
        let name = sourceName t

        if Set.contains name (set [ "InfiniteServer"; "OpenNetwork"; "ClosedNetwork" ]) then
            t.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
            |> Array.filter (fun m -> not m.IsSpecialName)
            |> Array.map (fun m -> name + "." + m.Name)
        else
            [||])
    |> Set.ofArray

let private ok (r: Result<'a, QueueingError>) : 'a =
    match r with
    | Ok v -> v
    | Error e -> failtestf "refused: %A" e

let private chainOf (d: QueueingVectors.Data) : Chain =
    match Chain.ofMoves d.States d.Moves with
    | Ok c -> c
    | Error e -> failtestf "refused: %A" e

/// The distance in units in the last place between two finite doubles of one sign.
let private ulps (a: float) (b: float) : int64 =
    abs (BitConverter.DoubleToInt64Bits a - BitConverter.DoubleToInt64Bits b)

// ---- the fifty-digit references ----------------------------------------------------------------------

/// Answers of the committed vectors, each rounded to the nearest double from fifty digits by
/// `QueueingReference/queueing_reference.py` over the vector's own input, with the answer's field (a
/// distribution's field is `present.<index>.<member>`). The script prints this table; a change to a vector's
/// input is a change here.
let private references: (string * string * float list) list =
    [ "infinite-server-just-bought", "present.mean", [ 15000.0 ]
      "infinite-server-just-bought", "present.pmf", [ 0.00325733198301374 ]
      "infinite-server-just-bought", "present.cdf", [ 0.5021715482211473 ]
      "infinite-server-million", "present.mean", [ 1000000.0 ]
      "infinite-server-million", "present.pmf", [ 0.00039894224715624404 ]
      "infinite-server-million", "present.cdf", [ 0.5002659614862837 ]
      "infinite-server-at-the-ceiling", "present.mean", [ 67108864.0 ]
      "infinite-server-at-the-ceiling", "present.pmf", [ 4.8699008777592865e-05 ]
      "infinite-server-at-the-ceiling", "present.cdf", [ 0.5000324660058302 ]
      "infinite-server-nobody-arrives", "present.mean", [ 0.0 ]
      "infinite-server-nobody-arrives", "present.pmf", [ 1.0 ]
      "infinite-server-nobody-arrives", "present.cdf", [ 1.0 ]
      "infinite-server-subnormal-mean", "present.mean", [ 5e-324 ]
      "infinite-server-subnormal-mean", "present.pmf", [ 1.0 ]
      "infinite-server-subnormal-mean", "present.cdf", [ 1.0 ]
      "open-consumer-market", "arrivalRates", [ 124999.99999999999; 124999.99999999999; 100000.0 ]
      "open-consumer-market", "departures", [ 5000.0 ]
      "open-consumer-market", "present.0.mean", [ 416666.6666666666 ]
      "open-consumer-market", "present.0.pmf", [ 0.0006180387644397083 ]
      "open-consumer-market", "present.0.cdf", [ 0.5000000000293132 ]
      "open-consumer-market", "present.1.mean", [ 249999.99999999997 ]
      "open-consumer-market", "present.1.pmf", [ 0.0007978842948413896 ]
      "open-consumer-market", "present.1.cdf", [ 0.4997340384738526 ]
      "open-consumer-market", "present.2.mean", [ 300000.0 ]
      "open-consumer-market", "present.2.pmf", [ 0.000728365418070964 ]
      "open-consumer-market", "present.2.cdf", [ 0.5004855768734555 ]
      "open-consumer-markov", "arrivalRates", [ 333333.3333333333; 199999.99999999997; 100000.0 ]
      "open-consumer-markov", "departures", [ 5000.0 ]
      "open-consumer-markov", "present.0.mean", [ 333333.3333333333 ]
      "open-consumer-markov", "present.0.pmf", [ 0.0006909883565249932 ]
      "open-consumer-markov", "present.0.cdf", [ 0.5002303294419416 ]
      "open-consumer-markov", "present.1.mean", [ 199999.99999999997 ]
      "open-consumer-markov", "present.1.pmf", [ 0.0008920616863839388 ]
      "open-consumer-markov", "present.1.cdf", [ 0.5005947076587846 ]
      "open-consumer-markov", "present.2.mean", [ 100000.0 ]
      "open-consumer-markov", "present.2.pmf", [ 0.0012615652097053005 ]
      "open-consumer-markov", "present.2.cdf", [ 0.5008410430993471 ]
      "open-nobody-arrives", "arrivalRates", [ 0.0; 0.0; 0.0 ]
      "open-nobody-arrives", "departures", [ 0.0 ]
      "open-nobody-arrives", "present.0.mean", [ 0.0 ]
      "open-nobody-arrives", "present.0.pmf", [ 1.0 ]
      "open-nobody-arrives", "present.0.cdf", [ 1.0 ]
      "open-nobody-arrives", "present.1.mean", [ 0.0 ]
      "open-nobody-arrives", "present.1.pmf", [ 1.0 ]
      "open-nobody-arrives", "present.1.cdf", [ 1.0 ]
      "open-nobody-arrives", "present.2.mean", [ 0.0 ]
      "open-nobody-arrives", "present.2.pmf", [ 1.0 ]
      "open-nobody-arrives", "present.2.cdf", [ 1.0 ]
      "open-at-the-ceiling", "arrivalRates", [ 67108864.0 ]
      "open-at-the-ceiling", "departures", [ 67108864.0 ]
      "open-at-the-ceiling", "present.0.mean", [ 67108864.0 ]
      "open-at-the-ceiling", "present.0.pmf", [ 4.8699008777592865e-05 ]
      "open-at-the-ceiling", "present.0.cdf", [ 0.5000324660058302 ]
      "open-largest-rate", "arrivalRates", [ 0.0 ]
      "open-largest-rate", "departures", [ 1.7976931348623157e+308 ]
      "open-largest-rate", "present.0.mean", [ 0.0 ]
      "open-largest-rate", "present.0.pmf", [ 1.0 ]
      "open-largest-rate", "present.0.cdf", [ 1.0 ]
      "open-largest-rates-two-ways-out", "arrivalRates", [ 0.0 ]
      "open-largest-rates-two-ways-out", "departures", [ 1.7976931348623157e+308; 1.7976931348623157e+308 ]
      "open-largest-rates-two-ways-out", "present.0.mean", [ 0.0 ]
      "open-largest-rates-two-ways-out", "present.0.pmf", [ 1.0 ]
      "open-largest-rates-two-ways-out", "present.0.cdf", [ 1.0 ]
      "closed-consumer-million", "shares", [ 0.4310344827586207; 0.2586206896551724; 0.3103448275862069 ]
      "closed-consumer-million", "present.0.mean", [ 431034.4827586207 ]
      "closed-consumer-million", "present.0.pmf", [ 0.0008055839895792736 ]
      "closed-consumer-million", "present.0.cdf", [ 0.5000324085778606 ]
      "closed-consumer-million", "present.1.mean", [ 258620.6896551724 ]
      "closed-consumer-million", "present.1.pmf", [ 0.0009110828840737167 ]
      "closed-consumer-million", "present.1.cdf", [ 0.4999005139170542 ]
      "closed-consumer-million", "present.2.mean", [ 310344.8275862069 ]
      "closed-consumer-million", "present.2.pmf", [ 0.000862325644904081 ]
      "closed-consumer-million", "present.2.cdf", [ 0.4997720286279235 ]
      "closed-consumer-markov-million", "shares", [ 0.5263157894736842; 0.3157894736842105; 0.15789473684210525 ]
      "closed-consumer-markov-million", "present.0.mean", [ 526315.7894736843 ]
      "closed-consumer-markov-million", "present.0.pmf", [ 0.0007989906994980718 ]
      "closed-consumer-markov-million", "present.0.cdf", [ 0.4997617041833903 ]
      "closed-consumer-markov-million", "present.1.mean", [ 315789.4736842105 ]
      "closed-consumer-markov-million", "present.1.pmf", [ 0.0008582546873679151 ]
      "closed-consumer-markov-million", "present.1.cdf", [ 0.500075285555104 ]
      "closed-consumer-markov-million", "present.2.mean", [ 157894.73684210525 ]
      "closed-consumer-markov-million", "present.2.pmf", [ 0.001094064052591259 ]
      "closed-consumer-markov-million", "present.2.cdf", [ 0.499865641269141 ]
      "closed-at-the-smallest-normal-time", "shares", [ 0.5; 0.5 ]
      "closed-at-the-smallest-normal-time", "present.0.mean", [ 5.0 ]
      "closed-at-the-smallest-normal-time", "present.0.pmf", [ 0.24609375 ]
      "closed-at-the-smallest-normal-time", "present.0.cdf", [ 0.623046875 ]
      "closed-at-the-smallest-normal-time", "present.1.mean", [ 5.0 ]
      "closed-at-the-smallest-normal-time", "present.1.pmf", [ 0.24609375 ]
      "closed-at-the-smallest-normal-time", "present.1.cdf", [ 0.623046875 ]
      "closed-largest-time", "shares", [ 0.5; 0.5 ]
      "closed-largest-time", "present.0.mean", [ 5.0 ]
      "closed-largest-time", "present.0.pmf", [ 0.24609375 ]
      "closed-largest-time", "present.0.cdf", [ 0.623046875 ]
      "closed-largest-time", "present.1.mean", [ 5.0 ]
      "closed-largest-time", "present.1.pmf", [ 0.24609375 ]
      "closed-largest-time", "present.1.cdf", [ 0.623046875 ]
      "closed-beyond-the-largest-time", "shares", [ 0.42857142857142855; 0.5714285714285714 ]
      "closed-beyond-the-largest-time", "present.0.mean", [ 4.285714285714286 ]
      "closed-beyond-the-largest-time", "present.0.pmf", [ 0.24665155707146574 ]
      "closed-beyond-the-largest-time", "present.0.cdf", [ 0.5600918896791556 ]
      "closed-beyond-the-largest-time", "present.1.mean", [ 5.714285714285714 ]
      "closed-beyond-the-largest-time", "present.1.pmf", [ 0.22198640136431919 ]
      "closed-beyond-the-largest-time", "present.1.cdf", [ 0.4399081103208444 ]
      "closed-nobody", "shares", [ 0.5; 0.5 ]
      "closed-nobody", "present.0.mean", [ 0.0 ]
      "closed-nobody", "present.0.pmf", [ 1.0 ]
      "closed-nobody", "present.0.cdf", [ 1.0 ]
      "closed-nobody", "present.1.mean", [ 0.0 ]
      "closed-nobody", "present.1.pmf", [ 1.0 ]
      "closed-nobody", "present.1.cdf", [ 1.0 ]
      "occupancy-consumer-million-near-the-mode", "probability", [ 8.5567588810794e-07 ]
      "occupancy-consumer-million-near-the-mode", "logProbability", [ -13.971374167893067 ]
      "occupancy-consumer-million-far-out", "probability", [ 0.0 ]
      "occupancy-consumer-million-far-out", "logProbability", [ -4480.108824537658 ]
      "occupancy-consumer-million-everyone-bought", "probability", [ 0.0 ]
      "occupancy-consumer-million-everyone-bought", "logProbability", [ -1170071.2526502546 ]
      "occupancy-two-cycle", "probability", [ 0.4444444444444444 ]
      "occupancy-two-cycle", "logProbability", [ -0.8109302162163288 ]
      "occupancy-not-the-population", "probability", [ 0.0 ]
      "occupancy-a-negative-count", "probability", [ 0.0 ]
      "open-reached-share-normal", "arrivalRates", [ 1.0; 1e-307 ]
      "open-reached-share-normal", "departures", [ 1.0 ]
      "open-reached-share-normal", "present.0.mean", [ 1.0 ]
      "open-reached-share-normal", "present.0.pmf", [ 0.36787944117144233 ]
      "open-reached-share-normal", "present.0.cdf", [ 0.7357588823428847 ]
      "open-reached-share-normal", "present.1.mean", [ 1e-307 ]
      "open-reached-share-normal", "present.1.pmf", [ 1.0 ]
      "open-reached-share-normal", "present.1.cdf", [ 1.0 ]
      "open-path-of-small-moves", "arrivalRates", [ 1e+200; 1e+50; 1e-100 ]
      "open-path-of-small-moves", "departures", [ 1e+200 ]
      "open-path-of-small-moves", "present.0.mean", [ 0.0 ]
      "open-path-of-small-moves", "present.0.pmf", [ 1.0 ]
      "open-path-of-small-moves", "present.0.cdf", [ 1.0 ]
      "open-path-of-small-moves", "present.1.mean", [ 0.0 ]
      "open-path-of-small-moves", "present.1.pmf", [ 1.0 ]
      "open-path-of-small-moves", "present.1.cdf", [ 1.0 ]
      "open-path-of-small-moves", "present.2.mean", [ 1e-100 ]
      "open-path-of-small-moves", "present.2.pmf", [ 1.0 ]
      "open-path-of-small-moves", "present.2.cdf", [ 1.0 ]
      "open-leaving-at-the-smallest-normal", "arrivalRates", [ 44942328.3715579 ]
      "open-leaving-at-the-smallest-normal", "departures", [ 1e-300 ]
      "open-leaving-at-the-smallest-normal", "present.0.mean", [ 44942328.3715579 ]
      "open-leaving-at-the-smallest-normal", "present.0.pmf", [ 5.950894923056734e-05 ]
      "open-leaving-at-the-smallest-normal", "present.0.cdf", [ 0.5000175616126824 ]
      "open-subnormal-rate", "arrivalRates", [ 1e-310 ]
      "open-subnormal-rate", "departures", [ 1e-310 ]
      "open-subnormal-rate", "present.0.mean", [ 1e-310 ]
      "open-subnormal-rate", "present.0.pmf", [ 1.0 ]
      "open-subnormal-rate", "present.0.cdf", [ 1.0 ]
      "open-unreached-state", "arrivalRates", [ 1.0; 0.0 ]
      "open-unreached-state", "departures", [ 1.0 ]
      "open-unreached-state", "present.0.mean", [ 1.0 ]
      "open-unreached-state", "present.0.pmf", [ 0.36787944117144233 ]
      "open-unreached-state", "present.0.cdf", [ 0.7357588823428847 ]
      "open-unreached-state", "present.1.mean", [ 0.0 ]
      "open-unreached-state", "present.1.pmf", [ 1.0 ]
      "open-unreached-state", "present.1.cdf", [ 1.0 ] ]

/// The bound the package's own answers are held to, in units in the last place, twice the largest measured
/// (`D1000004.1` item 9): a rate, a departure, a share, a mean and an occupancy's probability and its
/// logarithm, measured within 2.
let private ownBound = 4L

/// The bound a mass the queue reports is held to, twice the largest measured: these are
/// `Fuaran.Compute.Distributions`' Poisson and binomial masses, measured within 15 at a Poisson mean of about
/// `4.5 × 10⁷` (`D1000004.1` item 9).
let private massBound = 30L

/// The bound a distribution function at its mean is held to, twice the largest measured: these are
/// `Fuaran.Compute.Distributions`' Poisson and binomial distribution functions, whose relative error grows
/// with the mean, 1208 units at a Poisson mean of `2²⁶` and 701 at a binomial over a million (`D1000004.1`
/// item 9).
let private cdfBound = 2416L

/// The floats of a vector's answer at a dotted path: a field of the answer row, then an index into a list or
/// a member of a row.
let private answerOf (id: string) (path: string) : float list =
    let case = QueueingVectors.cases |> List.find (fun c -> c.Id = id)

    let rec floats (cell: CorpusCell) : float list =
        match cell with
        | CorpusCell.List xs -> xs |> List.collect floats
        | CorpusCell.Value(JStr h) -> [ ElementaryVectors.ofHex h ]
        | other -> failtestf "%s: %A is not a float" id other

    let rec walk (cell: CorpusCell) (steps: string list) : CorpusCell =
        match steps, cell with
        | [], _ -> cell
        | s :: rest, CorpusCell.Row fields ->
            match fields |> List.tryFind (fun (k, _) -> k = s) with
            | Some(_, c) -> walk c rest
            | None -> failtestf "%s answers no %s" id s
        | s :: rest, CorpusCell.List xs -> walk xs[int s] rest
        | _, other -> failtestf "%s: %A" id other

    floats (walk (case.Run()) (List.ofArray (path.Split '.')))

[<Tests>]
let tests =
    testList
        "compute#4 - queueing"
        [ testCase "queueingLaws hold on .NET"
          <| fun () ->
              let laws = QueueingLaws.laws 590 200
              Expect.equal laws.Length 6 "the family is six laws"

              for name, verdict in laws do
                  match verdict with
                  | Ok() -> ()
                  | Error why -> failtestf "%s: %s" name why

          testCase "the committed law vectors are the package's answers"
          <| fun () ->
              let committed = File.ReadAllText(committedPath ())

              match CorpusFile.firstDifference committed (QueueingVectors.render ()) with
              | None -> ()
              | Some d ->
                  failtestf
                      "%s is stale at line %d:\n  committed: %A\n  rendered:  %A\n  Remedy: dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws"
                      QueueingVectors.fileName
                      d.Line
                      d.Committed
                      d.Rendered

          testCase "every answer is within its bound of the fifty-digit reference"
          <| fun () ->
              Expect.isNonEmpty references "the references are stated"

              for id, path, expected in references do
                  let answered = answerOf id path
                  Expect.equal answered.Length expected.Length (sprintf "%s: one reference per %s" id path)

                  for a, r in List.zip answered expected do
                      if r = 0.0 then
                          Expect.equal a 0.0 (sprintf "%s %s: an exact zero stays zero" id path)
                      else
                          let bound =
                              if path.EndsWith ".cdf" then cdfBound
                              elif path.EndsWith ".pmf" then massBound
                              else ownBound

                          if ulps a r > bound then
                              failtestf "%s: %s answered %.17g, %d ulps from the reference %.17g" id path a (ulps a r) r

          testCase "the consumer market of a million answers its closed forms, open and closed"
          <| fun () ->
              // p = 0.3, q = 0.4, r = 0.1, three periods just bought, a way out after a purchase at 0.05 and
              // 5000 entering a period: rates a(q + r)/(ql) = 125 000 into not ready and ready, a/l = 100 000
              // into bought; means 416 666.67, 250 000 and 300 000.
              let o =
                  ok (
                      OpenNetwork.ofChain
                          (chainOf QueueingVectors.consumerOpen)
                          [ 5000.0; 0.0; 0.0; 0.0 ]
                          (QueueingVectors.consumerStays @ [ 0.0 ])
                  )

              Expect.equal o.States [ "not ready"; "ready"; "bought" ] "the states consumers stay in"
              Expect.equal o.Exits [ "gone" ] "the way out"

              for answered, exact in List.zip o.ArrivalRates [ 125000.0; 125000.0; 100000.0 ] do
                  Expect.isLessThanOrEqual (ulps answered exact) 4L "an arrival rate is its closed form"

              for answered, exact in
                  List.zip (o.Present |> List.map Discrete.mean) [ 1250000.0 / 3.0; 250000.0; 300000.0 ] do
                  Expect.isLessThanOrEqual (ulps answered exact) 4L "a mean number is its closed form"

              Expect.isLessThanOrEqual (ulps o.Departures.Head 5000.0) 4L "everyone who enters leaves"

              // Closed, a million: shares 25/58, 15/58 and 9/29 (D1000003.1's worked example).
              let c =
                  ok (
                      ClosedNetwork.ofChain
                          (chainOf QueueingVectors.consumerClosed)
                          1000000
                          QueueingVectors.consumerStays
                  )

              for answered, exact in List.zip c.Shares [ 25.0 / 58.0; 15.0 / 58.0; 9.0 / 29.0 ] do
                  Expect.isLessThanOrEqual (ulps answered exact) 4L "a share is its closed form"

              Expect.equal
                  c.Present
                  (c.Shares |> List.map (fun s -> Discrete.Binomial(1000000, s)))
                  "each number is binomial over the million"

          testCase "a market of a million neither overflows nor underflows"
          <| fun () ->
              let c =
                  ok (
                      ClosedNetwork.ofChain
                          (chainOf QueueingVectors.consumerClosed)
                          1000000
                          QueueingVectors.consumerStays
                  )

              let near = ok (ClosedNetwork.probability c [ 431035; 258621; 310344 ])
              let nearLog = ok (ClosedNetwork.logProbability c [ 431035; 258621; 310344 ])

              Expect.isTrue (near > 1e-7 && near < 1e-5) (sprintf "the probability near the mode is %g" near)
              Expect.isTrue (Double.IsFinite nearLog) "its logarithm is finite"

              // Everyone just bought: the probability underflows and its logarithm does not.
              let all = ok (ClosedNetwork.probability c [ 0; 0; 1000000 ])
              let allLog = ok (ClosedNetwork.logProbability c [ 0; 0; 1000000 ])
              Expect.equal all 0.0 "the probability underflows to zero"

              Expect.isTrue (allLog < -1e6 && Double.IsFinite allLog) (sprintf "its logarithm is a finite %g" allLog)

              for d in c.Present do
                  let q = Discrete.quantile d 0.975

                  Expect.isTrue
                      (Double.IsFinite q && Discrete.cdf d (int q) >= 0.975)
                      "each margin's quantile is answered"

          testCase "the package's source reaches no host mathematics call"
          <| fun () ->
              let hostCall =
                  Text.RegularExpressions.Regex(
                      @"Math\.\w+|(?<![\w.])(exp|log|log10|log2|pown|floor|ceil|round|truncate|abs|sqrt|sin|cos|tan|sinh|cosh|tanh|atan|atan2|asin|acos)\s+[\w(]|\*\*"
                  )

              for file in [ "Queueing.fs"; "QueueingOperations.fs" ] do
                  let source =
                      File.ReadAllText(Snapshots.repoFile (Path.Combine("src", "Fuaran.Compute.Queueing", file)))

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

          testCase "QueueingOperations.exactness classifies exactly the published operations, every one Pinned"
          <| fun () ->
              let declared = QueueingOperations.exactness |> List.map fst
              Expect.equal (List.distinct declared) declared "no operation is classified twice"
              let published = publishedOperations ()
              Expect.equal published.Count 5 "the census found the five operations"
              Expect.equal (Set.ofList declared) published "the table is the published operation set"

              Expect.isTrue
                  (QueueingOperations.exactness
                   |> List.forall (fun (_, e) -> e = QueueingOperations.Exactness.Pinned))
                  "every operation here is Pinned (D1000004.1)"

              Expect.equal
                  (QueueingOperations.exactnessOf "OpenNetwork.ofChain")
                  (Some QueueingOperations.Exactness.Pinned)
                  "a lookup"

              Expect.equal (QueueingOperations.exactnessOf "Queue.waitingTime") None "no waiting time is published" ]
