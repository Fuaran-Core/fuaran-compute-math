namespace Fuaran.Compute.Tests

// ============================================================================
//  compute#2 — the probability law vectors: each operation of
//  Fuaran.Compute.Probability over authored chains, its answer computed by
//  calling the package, rendered through the substrate's one corpus writer
//  (`CorpusFile`) into `conformance/laws/probability-laws.json`
//  (docs/decisions/D1000002.1.md).
//
//  The chains are the consumer cycle (estimated from counts and stated as a
//  table), periodic and reducible chains, nearly decomposable chains coupled at
//  10⁻⁶, 10⁻¹⁰ and 10⁻¹⁴, a birth-death chain whose shares run from one down
//  to 3 · 10⁻²⁴, drawn chains whose probabilities span thirty, the
//  gambler's ruin, and an absorbing chain whose absorption is rare; each refusal
//  appears by name. Every float is its IEEE-754 binary64 bit pattern.
//
//  Fable-clean: the node leg (LinearAlgebraNode/) compiles this file and
//  renders the same document under JavaScript, and the suite holds the two
//  renderings and the committed file equal.
// ============================================================================

open Fuaran.Core
open Fuaran.Compute.Elementary
open Fuaran.Compute.LinearAlgebra
open Fuaran.Compute.Probability

module ProbabilityVectors =

    /// The file this family is written to under `laws/`.
    let fileName = "probability-laws.json"

    /// One authored case: an operation over a chain, and the run that answers it.
    type Case =
        { Id: string
          Op: string
          Input: (string * CorpusCell) list
          Run: unit -> CorpusCell }

    let private hex (x: float) : CorpusCell =
        CorpusFile.str (ElementaryVectors.hex x)

    let private floats (xs: float list) : CorpusCell = CorpusCell.List(xs |> List.map hex)

    let private strings (xs: string list) : CorpusCell =
        CorpusCell.List(xs |> List.map CorpusFile.str)

    let private rows (m: Matrix) : CorpusCell =
        CorpusCell.List
            [ for i in 0 .. Matrix.rows m - 1 -> floats [ for j in 0 .. Matrix.cols m - 1 -> Matrix.item i j m ] ]

    // ---- answers and refusals -----------------------------------------------------------------------

    let private refusal (e: ChainError) : (string * CorpusCell) list =
        let pair (s: string) (t: string) =
            [ "source", CorpusFile.str s; "target", CorpusFile.str t ]

        match e with
        | ChainError.NoStates -> [ "error", CorpusFile.str "NoStates" ]
        | ChainError.DuplicateState s -> [ "error", CorpusFile.str "DuplicateState"; "state", CorpusFile.str s ]
        | ChainError.UnknownState s -> [ "error", CorpusFile.str "UnknownState"; "state", CorpusFile.str s ]
        | ChainError.DuplicateMove(s, t) -> ("error", CorpusFile.str "DuplicateMove") :: pair s t
        | ChainError.NegativeCount(s, t, c) ->
            (("error", CorpusFile.str "NegativeCount") :: pair s t)
            @ [ "count", CorpusFile.num c ]
        | ChainError.NoMovesOut s -> [ "error", CorpusFile.str "NoMovesOut"; "state", CorpusFile.str s ]
        | ChainError.NotFinite(s, t) -> ("error", CorpusFile.str "NotFinite") :: pair s t
        | ChainError.NegativeProbability(s, t, p) ->
            (("error", CorpusFile.str "NegativeProbability") :: pair s t)
            @ [ "probability", hex p ]
        | ChainError.RowSum(s, sum) -> [ "error", CorpusFile.str "RowSum"; "state", CorpusFile.str s; "sum", hex sum ]
        | ChainError.StartLength(n, k) ->
            [ "error", CorpusFile.str "StartLength"
              "states", CorpusFile.num n
              "entries", CorpusFile.num k ]
        | ChainError.InvalidStart(s, v) ->
            [ "error", CorpusFile.str "InvalidStart"
              "state", CorpusFile.str s
              "share", hex v ]
        | ChainError.StartSum sum -> [ "error", CorpusFile.str "StartSum"; "sum", hex sum ]
        | ChainError.NegativePeriods k -> [ "error", CorpusFile.str "NegativePeriods"; "periods", CorpusFile.num k ]
        | ChainError.NegativeStream k -> [ "error", CorpusFile.str "NegativeStream"; "stream", CorpusFile.num k ]
        | ChainError.MultipleClosedClasses classes ->
            [ "error", CorpusFile.str "MultipleClosedClasses"
              "classes", CorpusCell.List(classes |> List.map strings) ]
        | ChainError.NoAbsorbingState -> [ "error", CorpusFile.str "NoAbsorbingState" ]
        | ChainError.Unreachable s -> [ "error", CorpusFile.str "Unreachable"; "state", CorpusFile.str s ]
        | ChainError.InvalidStay(k, v) ->
            [ "error", CorpusFile.str "InvalidStay"
              "period", CorpusFile.num k
              "probability", hex v ]
        | ChainError.ZeroStay v -> [ "error", CorpusFile.str "ZeroStay"; "probability", hex v ]
        | ChainError.StaySum sum -> [ "error", CorpusFile.str "StaySum"; "sum", hex sum ]
        | ChainError.InvalidLeave v -> [ "error", CorpusFile.str "InvalidLeave"; "leave", hex v ]
        | ChainError.InfiniteMean -> [ "error", CorpusFile.str "InfiniteMean" ]
        | ChainError.StayCount(n, k) ->
            [ "error", CorpusFile.str "StayCount"
              "states", CorpusFile.num n
              "stays", CorpusFile.num k ]

    /// A run's answer: `{ verdict: ok, ... }` with the answer's fields, or `{ verdict: refused, error }` with
    /// the refusal's name and its fields.
    let private answer (fields: 'a -> (string * CorpusCell) list) (r: Result<'a, ChainError>) : CorpusCell =
        match r with
        | Ok v -> CorpusCell.Row(("verdict", CorpusFile.str "ok") :: fields v)
        | Error e -> CorpusCell.Row(("verdict", CorpusFile.str "refused") :: refusal e)

    let private chainFields (c: Chain) : (string * CorpusCell) list =
        [ "states", strings (Chain.states c); "probabilities", rows (Chain.matrix c) ]

    let private sharesFields (xs: float list) : (string * CorpusCell) list = [ "shares", floats xs ]

    // ---- the chains, each a table in a stated order -------------------------------------------------

    /// A chain's data: its states in order and its table.
    type Data =
        { States: string list
          Moves: Move list }

    let private move (s: string) (t: string) (p: float) : Move = { From = s; To = t; Probability = p }

    /// A table of rows of probabilities over `states`, each row listing only its entries above zero.
    let private ofRows (states: string list) (rows: float list list) : Data =
        { States = states
          Moves =
            [ for s, row in List.zip states rows do
                  for t, p in List.zip states row do
                      if p > 0.0 then
                          yield move s t p ] }

    /// A row of weights normalised to probabilities, the total summed in order.
    let private normalise (w: float list) : float list =
        let total = List.fold (+) 0.0 w
        w |> List.map (fun v -> v / total)

    let private consumerStates = [ "not ready"; "ready"; "bought" ]

    /// The consumer cycle at `p = 0.3`, `q = 0.4`, `r = 0.1`, `s = 0.2` (`D1000002.1`, the worked example).
    let consumer: Data =
        ofRows consumerStates [ [ 0.7; 0.3; 0.0 ]; [ 0.1; 0.5; 0.4 ]; [ 0.8; 0.0; 0.2 ] ]

    /// The consumer cycle's counts: a hundred moves out of each state.
    let consumerTallies: Tally list =
        [ { From = "not ready"
            To = "not ready"
            Count = 70 }
          { From = "not ready"
            To = "ready"
            Count = 30 }
          { From = "ready"
            To = "not ready"
            Count = 10 }
          { From = "ready"
            To = "ready"
            Count = 50 }
          { From = "ready"
            To = "bought"
            Count = 40 }
          { From = "bought"
            To = "not ready"
            Count = 80 }
          { From = "bought"
            To = "bought"
            Count = 20 } ]

    let private twoCycle: Data = ofRows [ "a"; "b" ] [ [ 0.0; 1.0 ]; [ 1.0; 0.0 ] ]

    /// A transient state leading into a periodic class of three.
    let private transientIntoCycle: Data =
        ofRows
            [ "t"; "a"; "b"; "c" ]
            [ [ 0.25; 0.75; 0.0; 0.0 ]
              [ 0.0; 0.0; 1.0; 0.0 ]
              [ 0.0; 0.0; 0.0; 1.0 ]
              [ 0.0; 1.0; 0.0; 0.0 ] ]

    /// Two closed classes, `{a, b}` and `{d}`, and a transient state between them.
    let private twoClasses: Data =
        ofRows
            [ "a"; "b"; "c"; "d" ]
            [ [ 0.5; 0.5; 0.0; 0.0 ]
              [ 0.25; 0.75; 0.0; 0.0 ]
              [ 0.25; 0.25; 0.25; 0.25 ]
              [ 0.0; 0.0; 0.0; 1.0 ] ]

    /// Two blocks of two states coupled at `eps`: nearly decomposable.
    let private nearlyDecomposable (eps: float) : Data =
        ofRows
            [ "a1"; "a2"; "b1"; "b2" ]
            [ normalise [ 0.7; 0.3; eps; 0.0 ]
              normalise [ 0.6; 0.4; 0.0; 2.0 * eps ]
              normalise [ 3.0 * eps; 0.0; 0.2; 0.8 ]
              normalise [ 0.0; eps; 0.5; 0.5 ] ]

    /// A birth-death chain of six states, up `10⁻⁵` and down one half: each share is `2 · 10⁻⁵` of the one
    /// below it.
    let private birthDeath: Data =
        let up = 0.00001
        let states = [ for i in 0..5 -> "n" + string i ]

        ofRows
            states
            [ for i in 0..5 ->
                  [ for j in 0..5 ->
                        if j = i + 1 then
                            up
                        elif j = i - 1 then
                            0.5
                        elif j = i then
                            (if i = 0 then 1.0 - up
                             elif i = 5 then 0.5
                             else 0.5 - up)
                        else
                            0.0 ] ]

    /// A chain of `n` states drawn from stream `stream` of seed `1000002`: each move present half the time,
    /// with a weight over thirty orders of magnitude, the cycle through every state always present.
    let private drawn (n: int) (stream: int) : Data =
        let g = Rng.ofSeed 1000002L stream

        let weight () =
            let mutable w = 0.5 + Rng.uniform53 g
            // The count is drawn once, before the loop: Fable re-reads a loop's bound at every pass.
            let k = int (Rng.uniform53 g * 11.0)

            for _ in 1..k do
                w <- w * 0.001

            w

        let states = [ for i in 0 .. n - 1 -> "d" + string i ]

        ofRows
            states
            [ for i in 0 .. n - 1 ->
                  normalise
                      [ for j in 0 .. n - 1 ->
                            if j = (i + 1) % n || Rng.uniform53 g < 0.5 then
                                weight ()
                            else
                                0.0 ] ]

    /// The gambler's ruin over `0 .. size`, a step up with probability `up`.
    let private ruin (size: int) (up: float) : Data =
        let states = [ for i in 0..size -> "w" + string i ]

        ofRows
            states
            [ for i in 0..size ->
                  [ for j in 0..size ->
                        if i = 0 || i = size then (if j = i then 1.0 else 0.0)
                        elif j = i + 1 then up
                        elif j = i - 1 then 1.0 - up
                        else 0.0 ] ]

    /// Two transient states that pass between each other and leave, rarely, to one of two absorbing states.
    let private rareAbsorption: Data =
        ofRows
            [ "x"; "y"; "gone"; "won" ]
            [ normalise [ 0.5; 0.5; 1e-12; 0.0 ]
              normalise [ 0.75; 0.25; 0.0; 3e-12 ]
              [ 0.0; 0.0; 1.0; 0.0 ]
              [ 0.0; 0.0; 0.0; 1.0 ] ]

    /// A transient pair that leads to an absorbing state, beside a closed pair that never does.
    let private trappedPair: Data =
        ofRows
            [ "a"; "b"; "c"; "d"; "end" ]
            [ [ 0.5; 0.25; 0.0; 0.0; 0.25 ]
              [ 0.0; 0.5; 0.25; 0.0; 0.25 ]
              [ 0.0; 0.0; 0.5; 0.5; 0.0 ]
              [ 0.0; 0.0; 0.5; 0.5; 0.0 ]
              [ 0.0; 0.0; 0.0; 0.0; 1.0 ] ]

    // ---- compute#3: stays and processes ------------------------------------------------------------------

    /// A stay as authored: its probabilities over periods from zero, or a chance of leaving each period.
    type StayData =
        | Periods of float list
        | Leave of float

    /// The stay a vector names, built by the package.
    let private stayOf (d: StayData) : Result<Stay, ChainError> =
        match d with
        | Periods ps -> Stay.ofPeriods ps
        | Leave v -> Stay.geometric v

    /// A stay of exactly `k` periods.
    let private fixedAt (k: int) : StayData =
        Periods(List.init (k + 1) (fun i -> if i = k then 1.0 else 0.0))

    /// A stay of one, two or three periods at a quarter, a half and a quarter: mean two.
    let spread: StayData = Periods [ 0.0; 0.25; 0.5; 0.25 ]

    /// The moves of the consumer cycle at the end of a stay (`D1000003.1`, the worked example): not ready
    /// to ready; ready to not ready at `r / (q + r) = 0.2` and to bought at `q / (q + r) = 0.8`; bought to not
    /// ready.
    let consumerMoves: Data =
        ofRows consumerStates [ [ 0.0; 1.0; 0.0 ]; [ 0.2; 0.0; 0.8 ]; [ 1.0; 0.0; 0.0 ] ]

    /// The consumer cycle's stays with a fixed stay of three periods just bought: geometric at `p = 0.3` and
    /// at `q + r = 0.5`, then three periods. Its long-run shares are 25/58, 15/58 and 9/29.
    let consumerFixedStays: StayData list = [ Leave 0.3; Leave 0.5; fixedAt 3 ]


    let private dataCells (d: Data) : (string * CorpusCell) list =
        [ "states", strings d.States
          "moves",
          CorpusCell.List
              [ for m in d.Moves ->
                    CorpusCell.Row
                        [ "from", CorpusFile.str m.From
                          "to", CorpusFile.str m.To
                          "probability", hex m.Probability ] ] ]

    let private talliesCell (ts: Tally list) : CorpusCell =
        CorpusCell.List
            [ for t in ts ->
                  CorpusCell.Row
                      [ "from", CorpusFile.str t.From
                        "to", CorpusFile.str t.To
                        "count", CorpusFile.num t.Count ] ]

    let private chainOf (d: Data) : Chain =
        match Chain.ofMoves d.States d.Moves with
        | Ok c -> c
        | Error e -> failwithf "a vector's own chain was refused: %A" e

    // ---- the cases ---------------------------------------------------------------------------------------

    let private ofMoves (id: string) (d: Data) : Case =
        { Id = id
          Op = "Chain.ofMoves"
          Input = dataCells d
          Run = fun () -> answer chainFields (Chain.ofMoves d.States d.Moves) }

    let private estimate (id: string) (states: string list) (ts: Tally list) : Case =
        { Id = id
          Op = "Chain.estimate"
          Input = [ "states", strings states; "tallies", talliesCell ts ]
          Run = fun () -> answer chainFields (Chain.estimate states ts) }

    let private after (id: string) (d: Data) (start: float list) (periods: int) : Case =
        { Id = id
          Op = "Chain.distributionAfter"
          Input = dataCells d @ [ "start", floats start; "periods", CorpusFile.num periods ]
          Run = fun () -> answer sharesFields (Chain.distributionAfter (chainOf d) start periods) }

    let private stationary (id: string) (d: Data) : Case =
        { Id = id
          Op = "Chain.stationary"
          Input = dataCells d
          Run = fun () -> answer sharesFields (Chain.stationary (chainOf d)) }

    let private closedClasses (id: string) (d: Data) : Case =
        { Id = id
          Op = "Chain.closedClasses"
          Input = dataCells d
          Run =
            fun () ->
                CorpusCell.Row
                    [ "verdict", CorpusFile.str "ok"
                      "classes", CorpusCell.List(Chain.closedClasses (chainOf d) |> List.map strings) ] }

    let private absorption (id: string) (d: Data) : Case =
        { Id = id
          Op = "Chain.absorption"
          Input = dataCells d
          Run =
            fun () ->
                answer
                    (fun (a: Absorption) ->
                        [ "transient", strings a.Transient
                          "absorbing", strings a.Absorbing
                          "expectedVisits", rows a.ExpectedVisits
                          "probabilities", rows a.Probabilities
                          "expectedSteps", floats a.ExpectedSteps ])
                    (Chain.absorption (chainOf d)) }

    let private passage (id: string) (d: Data) (target: string) : Case =
        { Id = id
          Op = "Chain.passageTimes"
          Input = dataCells d @ [ "target", CorpusFile.str target ]
          Run = fun () -> answer (fun ts -> [ "times", floats ts ]) (Chain.passageTimes (chainOf d) target) }

    let private simulate (id: string) (d: Data) (start: string) (periods: int) (seed: int) (stream: int) : Case =
        { Id = id
          Op = "Chain.simulate"
          Input =
            dataCells d
            @ [ "start", CorpusFile.str start
                "periods", CorpusFile.num periods
                "seed", CorpusFile.num seed
                "stream", CorpusFile.num stream ]
          Run =
            fun () ->
                answer
                    (fun path -> [ "path", strings path ])
                    (Chain.simulate (chainOf d) start periods (int64 seed) stream) }

    let private stayCell (d: StayData) : CorpusCell =
        match d with
        | Periods ps -> CorpusCell.Row [ "periods", floats ps ]
        | Leave v -> CorpusCell.Row [ "leave", hex v ]

    let private stayFields (s: Stay) : (string * CorpusCell) list = [ "mean", hex (Stay.mean s) ]

    let private ofPeriods (id: string) (ps: float list) : Case =
        { Id = id
          Op = "Stay.ofPeriods"
          Input = [ "periods", floats ps ]
          Run = fun () -> answer stayFields (Stay.ofPeriods ps) }

    let private geometric (id: string) (leave: float) : Case =
        { Id = id
          Op = "Stay.geometric"
          Input = [ "leave", hex leave ]
          Run = fun () -> answer stayFields (Stay.geometric leave) }

    let private processCells (d: Data) (stays: StayData list) : (string * CorpusCell) list =
        dataCells d @ [ "stays", CorpusCell.List(stays |> List.map stayCell) ]

    /// The process a vector names: its chain, then each stay, then the process, the first refusal answered.
    let private processOf (d: Data) (stays: StayData list) : Result<SemiMarkov, ChainError> =
        let rec built (ds: StayData list) (acc: Stay list) =
            match ds with
            | [] -> Ok(List.rev acc)
            | x :: rest ->
                match stayOf x with
                | Ok st -> built rest (st :: acc)
                | Error e -> Error e

        Chain.ofMoves d.States d.Moves
        |> Result.bind (fun c -> built stays [] |> Result.bind (SemiMarkov.ofChain c))

    let private ofChain (id: string) (d: Data) (stays: StayData list) : Case =
        { Id = id
          Op = "SemiMarkov.ofChain"
          Input = processCells d stays
          Run = fun () -> answer (fun _ -> [ "states", strings d.States ]) (processOf d stays) }

    let private semiStationary (id: string) (d: Data) (stays: StayData list) : Case =
        { Id = id
          Op = "SemiMarkov.stationary"
          Input = processCells d stays
          Run = fun () -> answer sharesFields (processOf d stays |> Result.bind SemiMarkov.stationary) }

    let private overTime (id: string) (d: Data) (stays: StayData list) (start: float list) (periods: int) : Case =
        { Id = id
          Op = "SemiMarkov.sharesOverTime"
          Input =
            processCells d stays
            @ [ "start", floats start; "periods", CorpusFile.num periods ]
          Run =
            fun () ->
                answer
                    (fun m -> [ "shares", rows m ])
                    (processOf d stays
                     |> Result.bind (fun p -> SemiMarkov.sharesOverTime p start periods)) }

    let private startName (start: RenewalStart) : string =
        match start with
        | RenewalStart.Fresh -> "Fresh"
        | RenewalStart.Steady -> "Steady"

    let private renewal
        (id: string)
        (op: string)
        (f: RenewalStart -> Stay -> int -> Result<float list, ChainError>)
        (field: string)
        (start: RenewalStart)
        (stay: StayData)
        (periods: int)
        : Case =
        { Id = id
          Op = op
          Input =
            [ "start", CorpusFile.str (startName start)
              "stay", stayCell stay
              "periods", CorpusFile.num periods ]
          Run =
            fun () -> answer (fun xs -> [ field, floats xs ]) (stayOf stay |> Result.bind (fun s -> f start s periods)) }

    let private events (id: string) (start: RenewalStart) (stay: StayData) (periods: int) : Case =
        renewal id "Renewal.expectedEvents" Renewal.expectedEvents "expected" start stay periods

    let private timeToNext (id: string) (start: RenewalStart) (stay: StayData) (periods: int) : Case =
        renewal id "Renewal.timeToNext" Renewal.timeToNext "probabilities" start stay periods

    let private fromNotReady = [ 1.0; 0.0; 0.0 ]

    /// A cycle through 42 states: each moves to the next for certain.
    let private cycle42: Data =
        let states = [ for i in 0..41 -> "c" + string i ]
        ofRows states [ for i in 0..41 -> [ for j in 0..41 -> if j = (i + 1) % 42 then 1.0 else 0.0 ] ]

    // ---- compute#11 (D1000011.1): the quasi-random sequences -------------------------------------------

    let private sequenceRefusal (e: SequenceError) : (string * CorpusCell) list =
        match e with
        | SequenceError.NegativeIndex i -> [ "error", CorpusFile.str "NegativeIndex"; "index", CorpusFile.num i ]
        | SequenceError.IndexBeyondLimit(i, h) ->
            [ "error", CorpusFile.str "IndexBeyondLimit"
              "index", CorpusFile.num i
              "highest", CorpusFile.num h ]
        | SequenceError.NoDimensions d -> [ "error", CorpusFile.str "NoDimensions"; "dimensions", CorpusFile.num d ]
        | SequenceError.DimensionsBeyondTable(d, h) ->
            [ "error", CorpusFile.str "DimensionsBeyondTable"
              "dimensions", CorpusFile.num d
              "highest", CorpusFile.num h ]

    let private sequencePoint
        (id: string)
        (op: string)
        (f: int -> int -> Result<float list, SequenceError>)
        (index: int)
        (dimensions: int)
        : Case =
        { Id = id
          Op = op
          Input = [ "index", CorpusFile.num index; "dimensions", CorpusFile.num dimensions ]
          Run =
            fun () ->
                match f index dimensions with
                | Ok xs -> CorpusCell.Row [ "verdict", CorpusFile.str "ok"; "point", floats xs ]
                | Error e -> CorpusCell.Row(("verdict", CorpusFile.str "refused") :: sequenceRefusal e) }

    let private sobol (id: string) (index: int) (dimensions: int) : Case =
        sequencePoint id "Sobol.point" Sobol.point index dimensions

    let private halton (id: string) (index: int) (dimensions: int) : Case =
        sequencePoint id "Halton.point" Halton.point index dimensions

    let cases: Case list =
        [ // Estimation, and the table read back.
          estimate "estimate-consumer-counts" consumerStates consumerTallies
          { Id = "moves-consumer-estimated"
            Op = "Chain.moves"
            Input = [ "states", strings consumerStates; "tallies", talliesCell consumerTallies ]
            Run =
              fun () ->
                  answer
                      (fun c ->
                          (dataCells
                              { States = Chain.states c
                                Moves = Chain.moves c }))
                      (Chain.estimate consumerStates consumerTallies) }
          estimate
              "estimate-refuses-no-moves-out"
              consumerStates
              (consumerTallies |> List.filter (fun t -> t.From <> "ready"))
          estimate
              "estimate-refuses-negative-count"
              consumerStates
              (consumerTallies
               @ [ { From = "bought"
                     To = "ready"
                     Count = -3 } ])
          estimate
              "estimate-refuses-repeated-move"
              consumerStates
              (consumerTallies
               @ [ { From = "ready"
                     To = "bought"
                     Count = 1 } ])
          estimate
              "estimate-refuses-unknown-state"
              consumerStates
              [ { From = "browsing"
                  To = "ready"
                  Count = 4 } ]
          estimate "estimate-refuses-repeated-state" [ "a"; "b"; "a" ] []
          estimate "estimate-refuses-no-states" [] []

          // A table, checked.
          ofMoves "of-moves-consumer" consumer
          ofMoves
              "of-moves-refuses-row-sum"
              (ofRows consumerStates [ [ 0.7; 0.3; 0.0 ]; [ 0.1; 0.5; 0.3 ]; [ 0.8; 0.0; 0.2 ] ])
          ofMoves
              "of-moves-refuses-negative"
              { consumer with
                  Moves = consumer.Moves @ [ move "bought" "ready" -0.125 ] }
          ofMoves
              "of-moves-refuses-not-finite"
              { consumer with
                  Moves = move "not ready" "bought" nan :: consumer.Moves }
          ofMoves
              "of-moves-row-within-the-bound"
              (ofRows [ "a"; "b"; "c" ] [ [ 0.1; 0.2; 0.7 ]; [ 1.0 / 3.0; 1.0 / 3.0; 1.0 / 3.0 ]; [ 0.0; 0.0; 1.0 ] ])

          // The distribution after n periods.
          after "after-consumer-0" consumer fromNotReady 0
          after "after-consumer-1" consumer fromNotReady 1
          after "after-consumer-12" consumer fromNotReady 12
          after "after-consumer-100" consumer fromNotReady 100
          after "after-two-cycle-3" twoCycle [ 1.0; 0.0 ] 3
          after "after-refuses-negative-periods" consumer fromNotReady -1
          after "after-refuses-start-length" consumer [ 0.5; 0.5 ] 1
          after "after-refuses-negative-share" consumer [ 1.25; -0.25; 0.0 ] 1
          after "after-refuses-start-sum" consumer [ 0.5; 0.25; 0.125 ] 1

          // Closed classes and the long-run shares.
          closedClasses "classes-consumer" consumer
          closedClasses "classes-two" twoClasses
          closedClasses "classes-transient-into-cycle" transientIntoCycle
          stationary "stationary-consumer" consumer
          stationary "stationary-two-cycle" twoCycle
          stationary "stationary-transient-into-cycle" transientIntoCycle
          stationary "stationary-refuses-two-classes" twoClasses
          stationary "stationary-nearly-decomposable-1e-6" (nearlyDecomposable 1e-6)
          stationary "stationary-nearly-decomposable-1e-10" (nearlyDecomposable 1e-10)
          stationary "stationary-nearly-decomposable-1e-14" (nearlyDecomposable 1e-14)
          stationary "stationary-birth-death" birthDeath
          stationary "stationary-drawn-6" (drawn 6 0)
          stationary "stationary-drawn-8" (drawn 8 1)
          stationary "stationary-drawn-12" (drawn 12 2)

          // Absorbing chains and passage times.
          absorption "absorption-fair-ruin-5" (ruin 5 0.5)
          absorption "absorption-ruin-6-up-0.4" (ruin 6 0.4)
          absorption "absorption-rare" rareAbsorption
          absorption "absorption-refuses-no-absorbing-state" consumer
          absorption "absorption-refuses-unreachable" trappedPair
          passage "passage-consumer-to-bought" consumer "bought"
          passage "passage-consumer-to-not-ready" consumer "not ready"
          passage "passage-nearly-decomposable-1e-10" (nearlyDecomposable 1e-10) "b2"
          passage "passage-birth-death-to-top" birthDeath "n5"
          passage "passage-drawn-8" (drawn 8 1) "d3"
          passage "passage-refuses-unreachable" twoClasses "a"
          passage "passage-refuses-unknown-target" consumer "browsing"

          // Seeded paths.
          simulate "simulate-consumer-seed-2026-stream-0" consumer "not ready" 30 2026 0
          simulate "simulate-consumer-seed-2026-stream-1" consumer "not ready" 30 2026 1
          simulate "simulate-drawn-8" (drawn 8 1) "d0" 40 7 3
          simulate "simulate-refuses-negative-stream" consumer "not ready" 3 2026 -1
          simulate "simulate-refuses-unknown-start" consumer "browsing" 3 2026 0

          // compute#3 — stays (D1000003.1).
          ofPeriods "stay-fixed-3" [ 0.0; 0.0; 0.0; 1.0 ]
          ofPeriods "stay-spread-mean-2" [ 0.0; 0.25; 0.5; 0.25 ]
          ofPeriods "stay-decimal-tenths" [ 0.0; 0.1; 0.2; 0.3; 0.4 ]
          ofPeriods "stay-refuses-zero-periods" [ 0.5; 0.5 ]
          ofPeriods "stay-refuses-sum" [ 0.0; 0.5; 0.25 ]
          ofPeriods "stay-refuses-negative" [ 0.0; 1.25; -0.25 ]
          ofPeriods "stay-refuses-not-finite" [ 0.0; infinity ]
          ofPeriods "stay-refuses-empty" []
          geometric "stay-geometric-0.3" 0.3
          geometric "stay-geometric-1" 1.0
          geometric "stay-geometric-refuses-zero" 0.0
          geometric "stay-geometric-refuses-above-one" 1.5
          geometric "stay-geometric-refuses-negative" -0.25
          { Id = "stay-mean-geometric-third"
            Op = "Stay.mean"
            Input = [ "stay", stayCell (Leave(1.0 / 3.0)) ]
            Run = fun () -> answer stayFields (stayOf (Leave(1.0 / 3.0))) }

          // Semi-Markov processes.
          ofChain "semi-markov-consumer-fixed-3" consumerMoves consumerFixedStays
          ofChain "semi-markov-refuses-stay-count" consumerMoves [ Leave 0.3; Leave 0.5 ]
          ofChain "semi-markov-refuses-a-stay" consumerMoves [ Leave 0.3; Leave 0.0; fixedAt 3 ]
          semiStationary "semi-stationary-consumer-fixed-3" consumerMoves consumerFixedStays
          semiStationary
              "semi-stationary-consumer-geometric-mean-3"
              consumerMoves
              [ Leave 0.3; Leave 0.5; Leave(1.0 / 3.0) ]
          semiStationary "semi-stationary-consumer-spread-mean-2" consumerMoves [ Leave 0.3; Leave 0.5; spread ]
          semiStationary "semi-stationary-consumer-markov" consumerMoves [ Leave 0.3; Leave 0.5; Leave 0.8 ]
          semiStationary "semi-stationary-two-cycle-fixed-2-and-3" twoCycle [ fixedAt 2; fixedAt 3 ]
          semiStationary "semi-stationary-refuses-two-classes" twoClasses [ spread; spread; spread; spread ]
          overTime "over-time-consumer-fixed-3-from-not-ready" consumerMoves consumerFixedStays fromNotReady 40
          overTime "over-time-consumer-fixed-3-from-bought" consumerMoves consumerFixedStays [ 0.0; 0.0; 1.0 ] 40
          overTime "over-time-consumer-unit-stays" consumer [ fixedAt 1; fixedAt 1; fixedAt 1 ] fromNotReady 12
          overTime "over-time-two-cycle-fixed-2-and-3" twoCycle [ fixedAt 2; fixedAt 3 ] [ 1.0; 0.0 ] 12
          overTime "over-time-refuses-negative-periods" consumerMoves consumerFixedStays fromNotReady -1
          overTime "over-time-refuses-start-length" consumerMoves consumerFixedStays [ 1.0 ] 3
          overTime "over-time-refuses-start-sum" consumerMoves consumerFixedStays [ 0.5; 0.25; 0.125 ] 3

          // Renewal processes.
          events "events-spread-fresh" RenewalStart.Fresh spread 40
          events "events-spread-steady" RenewalStart.Steady spread 40
          events "events-geometric-fresh" RenewalStart.Fresh (Leave 0.3) 20
          events "events-fixed-3-fresh" RenewalStart.Fresh (fixedAt 3) 10
          events "events-refuses-negative-periods" RenewalStart.Fresh spread -1
          timeToNext "next-spread-fresh" RenewalStart.Fresh spread 5
          timeToNext "next-spread-steady" RenewalStart.Steady spread 5
          timeToNext "next-fixed-3-steady" RenewalStart.Steady (fixedAt 3) 4
          timeToNext "next-geometric-steady" RenewalStart.Steady (Leave 0.3) 8
          timeToNext "next-refuses-a-stay" RenewalStart.Steady (Leave nan) 3

          // compute#3 review: a mean beyond the largest double is refused; the largest finite means are answered,
          // and their products' total, which overflows on a cycle of 42, is formed from halved means.
          geometric "stay-geometric-refuses-overflowing-mean" 5.562684646268003e-309
          geometric "stay-geometric-smallest-finite-mean" 5.56268464626801e-309
          semiStationary
              "semi-stationary-largest-means-cycle-42"
              cycle42
              (List.replicate 42 (Leave 5.56268464626801e-309))

          // compute#11 (D1000011.1): the Sobol and Halton sequences, on both sides of every limit.
          sobol "sobol-index-0" 0 8
          sobol "sobol-index-1" 1 8
          sobol "sobol-index-2" 2 8
          sobol "sobol-index-3" 3 8
          sobol "sobol-index-12345-dims-40" 12345 40
          sobol "sobol-index-2-pow-20-dims-1000" 1048576 1000
          sobol "sobol-highest-index-dims-1000" 1073741823 1000
          sobol "sobol-refuses-index-2-pow-30" 1073741824 1
          sobol "sobol-refuses-negative-index" -1 1
          sobol "sobol-one-dimension" 7 1
          sobol "sobol-refuses-no-dimensions" 7 0
          sobol "sobol-refuses-1001-dimensions" 7 1001
          halton "halton-index-0" 0 8
          halton "halton-index-1" 1 8
          halton "halton-index-7" 7 8
          halton "halton-index-12345-dims-40" 12345 40
          halton "halton-index-2-pow-20-dims-1000" 1048576 1000
          halton "halton-highest-index-dims-1000" 2147483647 1000
          halton "halton-refuses-negative-index" -1 1
          halton "halton-one-dimension" 7 1
          halton "halton-refuses-no-dimensions" 7 0
          halton "halton-refuses-1001-dimensions" 7 1001 ]

    let private caseCell (c: Case) : CorpusCell =
        CorpusCell.Row
            [ "id", CorpusFile.str c.Id
              "op", CorpusFile.str c.Op
              "input", CorpusCell.Row c.Input
              "expected", c.Run() ]

    let private description =
        "The reference answers for Fuaran.Compute.Probability over AUTHORED chains (compute#2, D1000002.1): "
        + "`Chain.estimate`, `Chain.ofMoves`, `Chain.moves`, `Chain.distributionAfter`, `Chain.closedClasses`, "
        + "`Chain.stationary`, `Chain.absorption`, `Chain.passageTimes` and `Chain.simulate`. A float is its "
        + "IEEE-754 binary64 bit pattern as sixteen lowercase hex digits, or `nan`. A chain is `states`, in their "
        + "stated order, and `moves`, a table of `from`, `to` and `probability` (a pair it does not list has "
        + "probability zero), or `tallies` of `from`, `to` and `count`. `probabilities` and every matrix are "
        + "listed row by row. Each vector answers `{ verdict: ok, ... }` with the answer's fields, or `{ verdict: "
        + "refused, error }` with the refusal's name and its fields. The chains: the consumer cycle (not ready, "
        + "ready, bought) at p = 0.3, q = 0.4, r = 0.1, s = 0.2, whose long-run shares are 10/19, 6/19 and 3/19 and "
        + "whose expected times to the next purchase are 20/3, 10/3 and 19/3; a two-cycle; a transient state into "
        + "a three-cycle; two closed classes; two blocks coupled at 1e-6, 1e-10 and 1e-14; a birth-death chain "
        + "whose shares run from one down to 3e-24; chains drawn from seed 1000002 whose probabilities "
        + "span thirty; the gambler's ruin; and a chain whose absorption is rare. compute#3 (D1000003.1) adds "
        + "`Stay.ofPeriods`, `Stay.geometric`, `Stay.mean`, `SemiMarkov.ofChain`, `SemiMarkov.stationary`, "
        + "`SemiMarkov.sharesOverTime`, `Renewal.expectedEvents` and `Renewal.timeToNext`. A stay is `{ periods }`, "
        + "its probabilities over periods from zero, or `{ leave }`, a geometric stay's chance of leaving each "
        + "period; a process is a chain's `states` and `moves`, the moves at the end of a stay, and `stays`, one "
        + "per state; a renewal question names its `start`, `Fresh` or `Steady`. The processes: the consumer "
        + "cycle's moves (not ready to ready; ready to not ready at 0.2 and to bought at 0.8; bought to not "
        + "ready) with geometric stays at 0.3 and 0.5 and three periods just bought, whose long-run shares are "
        + "25/58, 15/58 and 9/29, beside the same with a geometric or a spread stay just bought; and a two-cycle "
        + "with fixed stays, which is periodic. `sharesOverTime` answers a row a period from zero. compute#11 "
        + "(D1000011.1) adds `Sobol.point` and `Halton.point`: a question is an `index` from zero and a number of "
        + "`dimensions` from one to 1000, and the answer a `point`, its coordinates in dimension order. Sobol is "
        + "unscrambled, in Gray-code order, over the direction numbers of Joe and Kuo (new-joe-kuo-6.21201), each "
        + "coordinate a multiple of 2^-30, to index 2^30 - 1; Halton is the radical inverse in the first 1000 "
        + "primes, each coordinate rounded once, to index 2^31 - 1. Every cell is compared byte for byte on .NET "
        + "and under node."

    /// The family's document as the one corpus writer renders it.
    let render () : string =
        CorpusFile.render
            { Head =
                [ "family", CorpusFile.str "probability"
                  "description", CorpusFile.str description ]
              Items = "vectors"
              Rows = cases |> List.map caseCell }
