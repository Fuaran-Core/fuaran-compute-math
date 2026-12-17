namespace Fuaran.Compute.Tests

// ============================================================================
//  compute#4 — the queueing law vectors: each operation of
//  Fuaran.Compute.Queueing over authored queues and networks, its answer
//  computed by calling the package, rendered through the substrate's one corpus
//  writer (`CorpusFile`) into `conformance/laws/queueing-laws.json`
//  (docs/decisions/D1000004.1.md).
//
//  The networks are the consumer cycle (not ready, ready, just bought) as an
//  open market of about a million, entering at 5000 a period and leaving after
//  a purchase with chance 0.05, and as a closed market of exactly a million;
//  every refusal appears by name, and every ceiling with a vector on each side.
//  Each distribution answered carries its mean, its 2.5%, 50% and 97.5%
//  quantiles and its mass and distribution function at the whole part of its
//  mean. Every float is its IEEE-754 binary64 bit pattern.
//
//  Fable-clean: the node leg (LinearAlgebraNode/) compiles this file and
//  renders the same document under JavaScript, and the suite holds the two
//  renderings and the committed file equal.
// ============================================================================

open Fuaran.Core
open Fuaran.Compute.Distributions
open Fuaran.Compute.Probability
open Fuaran.Compute.Queueing

module QueueingVectors =

    /// The file this family is written to under `laws/`.
    let fileName = "queueing-laws.json"

    /// One authored case: an operation, its input, and the run that answers it.
    type Case =
        { Id: string
          Op: string
          Input: (string * CorpusCell) list
          Run: unit -> CorpusCell }

    /// A chain as the vectors author it: states in their stated order and rows of probabilities.
    type Data =
        { States: string list
          Moves: Move list }

    let private hex (x: float) : CorpusCell =
        CorpusFile.str (ElementaryVectors.hex x)

    let private floats (xs: float list) : CorpusCell = CorpusCell.List(xs |> List.map hex)

    let private strings (xs: string list) : CorpusCell =
        CorpusCell.List(xs |> List.map CorpusFile.str)

    let private ints (xs: int list) : CorpusCell =
        CorpusCell.List(xs |> List.map CorpusFile.num)

    let private ofRows (states: string list) (rows: float list list) : Data =
        { States = states
          Moves =
            [ for from, row in List.zip states rows do
                  for into, p in List.zip states row do
                      if p > 0.0 then
                          yield
                              { From = from
                                To = into
                                Probability = p } ] }

    let private chainOf (d: Data) : Chain =
        match Chain.ofMoves d.States d.Moves with
        | Ok c -> c
        | Error e -> failwithf "a vector's own chain was refused: %A" e

    let private dataCells (d: Data) : (string * CorpusCell) list =
        [ "states", strings d.States
          "moves",
          CorpusCell.List
              [ for m in d.Moves ->
                    CorpusCell.Row
                        [ "from", CorpusFile.str m.From
                          "to", CorpusFile.str m.To
                          "probability", hex m.Probability ] ] ]

    // ---- the chains -----------------------------------------------------------------------------------

    let private consumerStates = [ "not ready"; "ready"; "bought" ]

    /// The consumer cycle's moves at the end of a stay (`D1000003.1` item 8, `p = 0.3`, `q = 0.4`,
    /// `r = 0.1`): not ready to ready; ready to not ready at `r/(q + r) = 0.2` and to bought at `0.8`; bought
    /// to not ready. The closed market.
    let consumerClosed: Data =
        ofRows consumerStates [ [ 0.0; 1.0; 0.0 ]; [ 0.2; 0.0; 0.8 ]; [ 1.0; 0.0; 0.0 ] ]

    /// The same moves with a way out of the category: a stay in bought ends out of the category, in `gone`,
    /// with chance `0.05`. The open market.
    let consumerOpen: Data =
        ofRows
            (consumerStates @ [ "gone" ])
            [ [ 0.0; 1.0; 0.0; 0.0 ]
              [ 0.2; 0.0; 0.8; 0.0 ]
              [ 0.95; 0.0; 0.0; 0.05 ]
              [ 0.0; 0.0; 0.0; 1.0 ] ]

    /// The consumer cycle's mean stays: `1/p`, `1/(q + r)` and three periods just bought.
    let consumerStays: float list = [ 1.0 / 0.3; 2.0; 3.0 ]

    /// The consumer cycle as a Markov chain a period at a time (`D1000002.1` item 7, `s = 0.2`), each stay
    /// one period, with a way out after a purchase at `0.05`.
    let markovOpen: Data =
        ofRows
            (consumerStates @ [ "gone" ])
            [ [ 0.7; 0.3; 0.0; 0.0 ]
              [ 0.1; 0.5; 0.4; 0.0 ]
              [ 0.75; 0.0; 0.2; 0.05 ]
              [ 0.0; 0.0; 0.0; 1.0 ] ]

    let private twoCycle: Data = ofRows [ "a"; "b" ] [ [ 0.0; 1.0 ]; [ 1.0; 0.0 ] ]

    /// A two-state chain whose long-run shares times the largest double overflow when summed.
    let private lazyCycle: Data = ofRows [ "a"; "b" ] [ [ 0.0; 1.0 ]; [ 0.75; 0.25 ] ]

    let private twoClasses: Data = ofRows [ "a"; "b" ] [ [ 1.0; 0.0 ]; [ 0.0; 1.0 ] ]

    let private exitOnly: Data = ofRows [ "a"; "out" ] [ [ 0.0; 1.0 ]; [ 0.0; 1.0 ] ]

    /// Two states, each leaving at once through the way out `x`.
    let private twoLeaving: Data =
        ofRows [ "a"; "b"; "x" ] [ [ 0.0; 0.0; 1.0 ]; [ 0.0; 0.0; 1.0 ]; [ 0.0; 0.0; 1.0 ] ]

    /// `a` to `b` to `c` with chance `p` at each step, else out through `x`.
    let private pathOf (p: float) : Data =
        ofRows
            [ "a"; "b"; "c"; "x" ]
            [ [ 0.0; p; 0.0; 1.0 - p ]
              [ 0.0; 0.0; p; 1.0 - p ]
              [ 0.0; 0.0; 0.0; 1.0 ]
              [ 0.0; 0.0; 0.0; 1.0 ] ]

    /// One state that stays with `1 − l` and leaves through `x` with `l`.
    let private lingering (l: float) : Data =
        ofRows [ "a"; "x" ] [ [ 1.0 - l; l ]; [ 0.0; 1.0 ] ]

    let private twoExits: Data =
        ofRows [ "a"; "out"; "away" ] [ [ 0.0; 1.0; 0.0 ]; [ 0.0; 1.0; 0.0 ]; [ 0.0; 0.0; 1.0 ] ]

    // ---- answers and refusals -----------------------------------------------------------------------

    let private refusal (e: QueueingError) : (string * CorpusCell) list =
        let named (n: string) = "error", CorpusFile.str n

        let classes (cs: string list list) = CorpusCell.List(cs |> List.map strings)

        match e with
        | QueueingError.InvalidRate v -> [ named "InvalidRate"; "rate", hex v ]
        | QueueingError.InvalidMeanStay v -> [ named "InvalidMeanStay"; "meanStay", hex v ]
        | QueueingError.TooMany v -> [ named "TooMany"; "mean", hex v ]
        | QueueingError.ArrivalCount(s, a) ->
            [ named "ArrivalCount"
              "states", CorpusFile.num s
              "arrivals", CorpusFile.num a ]
        | QueueingError.StayCount(s, a) -> [ named "StayCount"; "states", CorpusFile.num s; "stays", CorpusFile.num a ]
        | QueueingError.InvalidArrival(s, v) -> [ named "InvalidArrival"; "state", CorpusFile.str s; "rate", hex v ]
        | QueueingError.InvalidStay(s, v) -> [ named "InvalidStay"; "state", CorpusFile.str s; "meanStay", hex v ]
        | QueueingError.NoWayOut cs -> [ named "NoWayOut"; "classes", classes cs ]
        | QueueingError.RateOverflow s -> [ named "RateOverflow"; "state", CorpusFile.str s ]
        | QueueingError.RateUnderflow s -> [ named "RateUnderflow"; "state", CorpusFile.str s ]
        | QueueingError.StateTooMany(s, v) -> [ named "StateTooMany"; "state", CorpusFile.str s; "mean", hex v ]
        | QueueingError.MultipleClosedClasses cs -> [ named "MultipleClosedClasses"; "classes", classes cs ]
        | QueueingError.NegativePopulation p -> [ named "NegativePopulation"; "population", CorpusFile.num p ]
        | QueueingError.TotalStay v -> [ named "TotalStay"; "total", hex v ]
        | QueueingError.OccupancyCount(s, a) ->
            [ named "OccupancyCount"
              "states", CorpusFile.num s
              "entries", CorpusFile.num a ]

    let private answer (r: Result<(string * CorpusCell) list, QueueingError>) : CorpusCell =
        match r with
        | Ok fields -> CorpusCell.Row(("verdict", CorpusFile.str "ok") :: fields)
        | Error e -> CorpusCell.Row(("verdict", CorpusFile.str "refused") :: refusal e)

    /// The probabilities each distribution's quantiles are read at.
    let quantileProbabilities: float list = [ 0.025; 0.5; 0.975 ]

    /// The whole part of a distribution's mean, the point its mass and distribution function are read at.
    let private atMean (d: Discrete) : int = int (Discrete.mean d)

    /// A distribution, with its mean, its quantiles and its mass and distribution function at its mean.
    let private distribution (d: Discrete) : CorpusCell =
        let family =
            match d with
            | Discrete.Poisson rate -> [ "family", CorpusFile.str "Poisson"; "rate", hex rate ]
            | Discrete.Bernoulli p -> [ "family", CorpusFile.str "Bernoulli"; "p", hex p ]
            | Discrete.Binomial(n, p) -> [ "family", CorpusFile.str "Binomial"; "n", CorpusFile.num n; "p", hex p ]
            | other -> failwithf "a number present is never %A" other

        let k = atMean d

        CorpusCell.Row(
            family
            @ [ "mean", hex (Discrete.mean d)
                "quantiles", floats (quantileProbabilities |> List.map (Discrete.quantile d))
                "at", CorpusFile.num k
                "pmf", hex (Discrete.pmf d k)
                "cdf", hex (Discrete.cdf d k) ]
        )

    // ---- the cases ------------------------------------------------------------------------------------

    let private infiniteServer (id: string) (rate: float) (meanStay: float) : Case =
        { Id = id
          Op = "InfiniteServer.numberPresent"
          Input = [ "rate", hex rate; "meanStay", hex meanStay ]
          Run =
            fun () ->
                InfiniteServer.numberPresent rate meanStay
                |> Result.map (fun d -> [ "present", distribution d ])
                |> answer }

    let private openNetwork (id: string) (d: Data) (arrivals: float list) (stays: float list) : Case =
        { Id = id
          Op = "OpenNetwork.ofChain"
          Input = dataCells d @ [ "arrivals", floats arrivals; "meanStays", floats stays ]
          Run =
            fun () ->
                OpenNetwork.ofChain (chainOf d) arrivals stays
                |> Result.map (fun o ->
                    [ "states", strings o.States
                      "arrivalRates", floats o.ArrivalRates
                      "present", CorpusCell.List(o.Present |> List.map distribution)
                      "exits", strings o.Exits
                      "departures", floats o.Departures ])
                |> answer }

    let private closedNetwork (id: string) (d: Data) (population: int) (stays: float list) : Case =
        { Id = id
          Op = "ClosedNetwork.ofChain"
          Input =
            dataCells d
            @ [ "population", CorpusFile.num population; "meanStays", floats stays ]
          Run =
            fun () ->
                ClosedNetwork.ofChain (chainOf d) population stays
                |> Result.map (fun c ->
                    [ "shares", floats c.Shares
                      "present", CorpusCell.List(c.Present |> List.map distribution) ])
                |> answer }

    let private occupancy (id: string) (d: Data) (population: int) (stays: float list) (counts: int list) : Case =
        { Id = id
          Op = "ClosedNetwork.probability"
          Input =
            dataCells d
            @ [ "population", CorpusFile.num population
                "meanStays", floats stays
                "occupancy", ints counts ]
          Run =
            fun () ->
                match ClosedNetwork.ofChain (chainOf d) population stays with
                | Error e -> answer (Error e)
                | Ok c ->
                    match ClosedNetwork.probability c counts, ClosedNetwork.logProbability c counts with
                    | Ok p, Ok l -> answer (Ok [ "probability", hex p; "logProbability", hex l ])
                    | Error e, _
                    | _, Error e -> answer (Error e) }

    let private ceiling = 67108864.0

    let private aboveCeiling =
        System.BitConverter.Int64BitsToDouble(System.BitConverter.DoubleToInt64Bits ceiling + 1L)

    let private big = System.Double.MaxValue
    let private nan = System.Double.NaN
    let private inf = System.Double.PositiveInfinity
    let private smallestNormal = 2.2250738585072014e-308

    let cases: Case list =
        [ // One state, M/G/∞.
          infiniteServer "infinite-server-just-bought" 5000.0 3.0
          infiniteServer "infinite-server-million" 100000.0 10.0
          infiniteServer "infinite-server-at-the-ceiling" ceiling 1.0
          infiniteServer "infinite-server-refuses-above-the-ceiling" aboveCeiling 1.0
          infiniteServer "infinite-server-refuses-an-overflowing-mean" 1e200 1e200
          infiniteServer "infinite-server-nobody-arrives" 0.0 3.0
          infiniteServer "infinite-server-subnormal-mean" 5e-324 1.0
          infiniteServer "infinite-server-refuses-a-nan-rate" nan 1.0
          infiniteServer "infinite-server-refuses-a-negative-rate" -1.0 1.0
          infiniteServer "infinite-server-refuses-an-infinite-mean-stay" 1.0 inf
          // Open networks.
          openNetwork "open-consumer-market" consumerOpen [ 5000.0; 0.0; 0.0; 0.0 ] (consumerStays @ [ 0.0 ])
          openNetwork "open-consumer-markov" markovOpen [ 5000.0; 0.0; 0.0; 0.0 ] [ 1.0; 1.0; 1.0; 0.0 ]
          openNetwork "open-nobody-arrives" consumerOpen [ 0.0; 0.0; 0.0; 0.0 ] (consumerStays @ [ 0.0 ])
          openNetwork "open-refuses-a-closed-market" consumerClosed [ 5000.0; 0.0; 0.0 ] consumerStays
          openNetwork
              "open-refuses-a-way-out-with-a-stay"
              consumerOpen
              [ 5000.0; 0.0; 0.0; 0.0 ]
              (consumerStays @ [ 1.0 ])
          openNetwork "open-refuses-arrival-count" consumerOpen [ 5000.0 ] (consumerStays @ [ 0.0 ])
          openNetwork "open-refuses-a-nan-arrival" consumerOpen [ 5000.0; nan; 0.0; 0.0 ] (consumerStays @ [ 0.0 ])
          openNetwork "open-refuses-stay-count" consumerOpen [ 5000.0; 0.0; 0.0; 0.0 ] consumerStays
          openNetwork "open-refuses-an-infinite-stay" consumerOpen [ 5000.0; 0.0; 0.0; 0.0 ] [ 3.0; inf; 3.0; 0.0 ]
          openNetwork "open-at-the-ceiling" exitOnly [ ceiling; 0.0 ] [ 1.0; 0.0 ]
          openNetwork "open-refuses-above-the-ceiling" exitOnly [ aboveCeiling; 0.0 ] [ 1.0; 0.0 ]
          openNetwork "open-largest-rate" exitOnly [ 0.0; big ] [ 1.0; 0.0 ]
          openNetwork "open-refuses-an-overflowing-rate" exitOnly [ big; big ] [ 0.0; 0.0 ]
          openNetwork "open-largest-rates-two-ways-out" twoExits [ 0.0; big; big ] [ 1.0; 0.0; 0.0 ]
          // Closed networks.
          closedNetwork "closed-consumer-million" consumerClosed 1000000 consumerStays
          closedNetwork "closed-consumer-markov-million" consumerClosed 1000000 [ 1.0 / 0.3; 2.0; 1.25 ]
          closedNetwork "closed-refuses-two-classes" twoClasses 10 [ 1.0; 1.0 ]
          closedNetwork "closed-refuses-a-negative-population" twoCycle -1 [ 1.0; 1.0 ]
          closedNetwork "closed-refuses-stay-count" twoCycle 10 [ 1.0 ]
          closedNetwork "closed-refuses-a-negative-stay" twoCycle 10 [ 1.0; -1.0 ]
          closedNetwork "closed-refuses-no-time" twoCycle 10 [ 0.0; 0.0 ]
          closedNetwork "closed-at-the-smallest-normal-time" twoCycle 10 [ smallestNormal; smallestNormal ]
          closedNetwork "closed-refuses-below-the-smallest-normal-time" twoCycle 10 [ smallestNormal; 0.0 ]
          closedNetwork "closed-largest-time" twoCycle 10 [ big; big ]
          closedNetwork "closed-beyond-the-largest-time" lazyCycle 10 [ big; big ]
          closedNetwork "closed-nobody" twoCycle 0 [ 1.0; 1.0 ]
          occupancy
              "occupancy-consumer-million-near-the-mode"
              consumerClosed
              1000000
              consumerStays
              [ 431035; 258621; 310344 ]
          occupancy "occupancy-consumer-million-far-out" consumerClosed 1000000 consumerStays [ 400000; 300000; 300000 ]
          occupancy "occupancy-consumer-million-everyone-bought" consumerClosed 1000000 consumerStays [ 0; 0; 1000000 ]
          occupancy "occupancy-two-cycle" twoCycle 3 [ 1.0; 2.0 ] [ 1; 2 ]
          occupancy "occupancy-not-the-population" twoCycle 3 [ 1.0; 2.0 ] [ 2; 2 ]
          occupancy "occupancy-a-negative-count" twoCycle 3 [ 1.0; 2.0 ] [ -1; 4 ]
          occupancy "occupancy-refuses-count" twoCycle 3 [ 1.0; 2.0 ] [ 3 ]
          // The underflow boundary (`D1000004.1` item 3), a vector on each side of each check.
          openNetwork "open-reached-share-normal" twoLeaving [ 1.0; 1e-307; 0.0 ] [ 1.0; 1.0; 0.0 ]
          openNetwork
              "open-refuses-a-reached-share-below-normal"
              twoLeaving
              [ 1.0; smallestNormal; 0.0 ]
              [ 1.0; 1.0; 0.0 ]
          openNetwork
              "open-refuses-an-entering-share-that-underflows"
              twoLeaving
              [ 1e200; 1e-200; 0.0 ]
              [ 0.0; 1.0; 0.0 ]
          openNetwork "open-refuses-an-entering-share-1e-324" twoLeaving [ 1e20; 1e-304; 0.0 ] [ 0.0; 1.0; 0.0 ]
          openNetwork "open-path-of-small-moves" (pathOf 1e-150) [ 1e200; 0.0; 0.0; 0.0 ] [ 0.0; 0.0; 1.0; 0.0 ]
          openNetwork
              "open-refuses-a-path-of-smaller-moves"
              (pathOf 1e-200)
              [ 1e200; 0.0; 0.0; 0.0 ]
              [ 0.0; 0.0; 1.0; 0.0 ]
          openNetwork "open-leaving-at-the-smallest-normal" (lingering smallestNormal) [ 1e-300; 0.0 ] [ 1.0; 0.0 ]
          openNetwork "open-refuses-leaving-below-normal" (lingering 1e-310) [ 1e-307; 0.0 ] [ 1.0; 0.0 ]
          openNetwork "open-subnormal-rate" exitOnly [ 1e-310; 0.0 ] [ 1.0; 0.0 ]
          openNetwork "open-unreached-state" twoLeaving [ 1.0; 0.0; 0.0 ] [ 1.0; 1.0; 0.0 ] ]

    let private caseCell (c: Case) : CorpusCell =
        CorpusCell.Row
            [ "id", CorpusFile.str c.Id
              "op", CorpusFile.str c.Op
              "input", CorpusCell.Row c.Input
              "expected", c.Run() ]

    let private description =
        "The reference answers for Fuaran.Compute.Queueing over AUTHORED queues and networks (compute#4, "
        + "D1000004.1): `InfiniteServer.numberPresent`, `OpenNetwork.ofChain`, `ClosedNetwork.ofChain`, "
        + "`ClosedNetwork.probability` and `ClosedNetwork.logProbability`. A float is its IEEE-754 binary64 bit "
        + "pattern as sixteen lowercase hex digits, or `nan`. A chain is `states`, in their stated order, and "
        + "`moves`, a table of `from`, `to` and `probability`, the moves at the end of a stay; `arrivals` and "
        + "`meanStays` are one per state in that order. A state with no move out and a mean stay of zero is a way "
        + "out. A distribution is its `family` and parameters, its `mean`, its `quantiles` at 0.025, 0.5 and "
        + "0.975, and its `pmf` and `cdf` at `at`, the whole part of its mean; a Poisson whose mean would be zero "
        + "is the point mass at zero, `Bernoulli` at `p = 0`. Each vector answers `{ verdict: ok, ... }` with the "
        + "answer's fields, or `{ verdict: refused, error }` with the refusal's name and its fields. The networks: "
        + "the consumer cycle (not ready, ready, just bought) with mean stays 1/0.3, 2 and 3, as an open market "
        + "entering not ready at 5000 a period and leaving after a purchase with chance 0.05 (about 967 000 in the "
        + "market), as a Markov chain of one-period stays, and as a closed market of exactly a million, whose "
        + "shares are 25/58, 15/58 and 9/29; and every ceiling with a vector on each side: a mean number present of "
        + "2^26 and the next double, a rate of the largest double and an overflowing one, a circuit time of the "
        + "smallest normal double and one below it, and of the largest double and one whose total overflows and "
        + "is answered over halved means; and the underflow boundary, a state consumers reach whose share of those "
        + "entering, of the flow, or the flow passing outside is at or above the smallest normal double and one "
        + "below it, refused as `RateUnderflow`, with a subnormal rate answered and a state nobody reaches at zero. "
        + "Every cell is compared byte for byte on .NET and under node."

    /// The family's document as the one corpus writer renders it.
    let render () : string =
        CorpusFile.render
            { Head =
                [ "family", CorpusFile.str "queueing"
                  "description", CorpusFile.str description ]
              Items = "vectors"
              Rows = cases |> List.map caseCell }
