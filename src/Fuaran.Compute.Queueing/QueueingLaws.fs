namespace Fuaran.Compute.Queueing

open Fuaran.Compute.Elementary
open Fuaran.Compute.Distributions
open Fuaran.Compute.Probability

/// The laws the queue and the networks are held to, on whichever host runs them (compute#4, `D1000004.1`):
/// every refusal is reached by name, on both sides of every ceiling; the number present at one state is the
/// Poisson at the rate times the mean stay; an open network conserves flow at every state and in total over
/// probabilities spanning twelve orders of magnitude; a closed network's shares are its visit ratios
/// weighted by its mean stays, bit for bit the semi-Markov long-run shares of compute#3; the numbers in a
/// closed network are multinomial, the masses summing to one and each state's margin binomial; and the
/// consumer cycle, open and closed, answers its closed forms.
///
/// Every input is drawn from the pinned generator (`Rng.ofSeed seed 4`), so a seed draws the same networks
/// on every host, and running the laws under Fable runs them over the same networks as on .NET. A law answers
/// `Ok ()` when it held at every iteration, else the first failure with its iteration. Each bound is stated
/// on its law in units of `u = 2⁻⁵³` and of `n`, the number of states.
[<RequireQualifiedAccess>]
module QueueingLaws =

    /// The unit roundoff of binary64, `2⁻⁵³`.
    let private u: float = 1.0 / 9007199254740992.0

    let private bits (x: float) : int64 = System.BitConverter.DoubleToInt64Bits x

    /// The double after `x`, for a finite `x` above zero.
    let private nextUp (x: float) : float =
        System.BitConverter.Int64BitsToDouble(bits x + 1L)

    let private uniform (g: Rng.Stream) : float = Rng.uniform53 g

    /// An integer in `lo .. hi`.
    let private between (g: Rng.Stream) (lo: int) (hi: int) : int =
        lo + int (uniform g * float (hi - lo + 1))

    /// A weight of magnitude `10⁻³ᵏ` for a drawn `k` in `0 .. 4`: twelve orders of magnitude.
    let private weight (g: Rng.Stream) : float =
        let mutable w = 0.5 + uniform g
        // The count is drawn once, before the loop: Fable re-reads a loop's bound at every pass.
        let k = between g 0 4

        for _ in 1..k do
            w <- w * 0.001

        w

    /// Whether `a` and `b`, both non-negative, are within `bound` of the larger.
    let private close (bound: float) (a: float) (b: float) : bool =
        let larger = if a > b then a else b
        let gap = if a > b then a - b else b - a
        gap <= bound * larger

    let private chainOf (states: string list) (moves: Move list) : Chain =
        match Chain.ofMoves states moves with
        | Ok c -> c
        | Error e -> failwithf "a law's own chain was refused: %A" e

    /// The probabilities of a chain, row-major in the stated order.
    let private matrixOf (chain: Chain) : float[] =
        let names = Chain.states chain |> List.toArray
        let n = names.Length
        let index = names |> Array.mapi (fun i s -> s, i) |> Map.ofArray
        let p = Array.zeroCreate<float> (n * n)

        for m in Chain.moves chain do
            p[index[m.From] * n + index[m.To]] <- m.Probability

        p

    /// A row of weights normalised to probabilities, the total summed in order.
    let private normalise (w: float[]) : float[] =
        let mutable total = 0.0

        for v in w do
            total <- total + v

        Array.map (fun v -> v / total) w

    /// Run `body` at `count` iterations over one stream from `seed`; the first failure is the verdict.
    let private law (seed: int) (count: int) (body: Rng.Stream -> string option) : Result<unit, string> =
        let g = Rng.ofSeed (int64 seed) 4

        let rec go i =
            if i >= count then
                Ok()
            else
                match body g with
                | None -> go (i + 1)
                | Some why -> Error(sprintf "iteration %d (seed %d): %s" i seed why)

        go 0

    /// The first of `checks` that is false, named.
    let private firstFailure (checks: (string * bool) list) : string option =
        checks
        |> List.tryFind (fun (_, held) -> not held)
        |> Option.map (fun (name, _) -> name + " failed")

    /// An open network of `2 .. 6` states and one or two ways out: each state moves to the next (the last
    /// to the first way out) and, half the time each, to every state and way out, with weights over twelve
    /// orders of magnitude; an external rate and a mean stay per state, each zero a quarter of the time.
    let private openNetwork (g: Rng.Stream) : Chain * float[] * float[] * int =
        let n = between g 2 6
        let e = between g 1 2
        let size = n + e

        let names =
            List.init size (fun i -> if i < n then "s" + string i else "x" + string (i - n))

        let s = List.toArray names

        let moves =
            [ for i in 0 .. n - 1 do
                  let w =
                      Array.init size (fun j -> if j = i + 1 || uniform g < 0.5 then weight g else 0.0)

                  let p = normalise w

                  for j in 0 .. size - 1 do
                      if p[j] > 0.0 then
                          yield
                              { From = s[i]
                                To = s[j]
                                Probability = p[j] }
              for x in n .. size - 1 do
                  yield
                      { From = s[x]
                        To = s[x]
                        Probability = 1.0 } ]

        let drawn () =
            if uniform g < 0.25 then 0.0 else weight g

        let gamma = Array.init size (fun i -> if i < n then drawn () else 0.0)
        let stays = Array.init size (fun i -> if i < n then drawn () else 0.0)
        chainOf names moves, gamma, stays, n

    // ---- the laws -----------------------------------------------------------------------------------

    /// Each refusal, in the order its operation checks, by name; and each ceiling met on both sides: a mean
    /// number present of exactly `2²⁶` is answered and the next double above it refused, and a closed
    /// network's circuit time is answered at the smallest normal double and refused below it.
    let private refusalsByName (g: Rng.Stream) : string option =
        let x = weight g
        let nan = System.Double.NaN
        let inf = System.Double.PositiveInfinity
        let ceiling = 67108864.0

        let two =
            chainOf
                [ "a"; "b" ]
                [ { From = "a"
                    To = "b"
                    Probability = 1.0 }
                  { From = "b"
                    To = "a"
                    Probability = 1.0 } ]

        let exitOnly =
            chainOf
                [ "a"; "out" ]
                [ { From = "a"
                    To = "out"
                    Probability = 1.0 }
                  { From = "out"
                    To = "out"
                    Probability = 1.0 } ]

        let smallestNormal = 2.2250738585072014e-308

        // Two states, each leaving at once through the way out `x`.
        let twoExits =
            chainOf
                [ "a"; "b"; "x" ]
                [ { From = "a"
                    To = "x"
                    Probability = 1.0 }
                  { From = "b"
                    To = "x"
                    Probability = 1.0 }
                  { From = "x"
                    To = "x"
                    Probability = 1.0 } ]

        // `a` to `b` to `c` with chance `p` at each step, else out through `x`.
        let path (p: float) =
            chainOf
                [ "a"; "b"; "c"; "x" ]
                [ { From = "a"
                    To = "b"
                    Probability = p }
                  { From = "a"
                    To = "x"
                    Probability = 1.0 - p }
                  { From = "b"
                    To = "c"
                    Probability = p }
                  { From = "b"
                    To = "x"
                    Probability = 1.0 - p }
                  { From = "c"
                    To = "x"
                    Probability = 1.0 }
                  { From = "x"
                    To = "x"
                    Probability = 1.0 } ]

        // One state that stays with `1 − l` and leaves through `x` with `l`.
        let lingering (l: float) =
            chainOf
                [ "a"; "x" ]
                [ { From = "a"
                    To = "a"
                    Probability = 1.0 - l }
                  { From = "a"
                    To = "x"
                    Probability = l }
                  { From = "x"
                    To = "x"
                    Probability = 1.0 } ]

        let isTooMany (r: Result<Discrete, QueueingError>) (m: float) =
            match r with
            | Error(QueueingError.TooMany v) -> bits v = bits m
            | _ -> false

        firstFailure
            [ "a NaN rate",
              (match InfiniteServer.numberPresent nan x with
               | Error(QueueingError.InvalidRate v) -> System.Double.IsNaN v
               | _ -> false)
              "a negative rate", InfiniteServer.numberPresent -x x = Error(QueueingError.InvalidRate -x)
              "an infinite rate", InfiniteServer.numberPresent inf x = Error(QueueingError.InvalidRate inf)
              "a negative mean stay", InfiniteServer.numberPresent x -x = Error(QueueingError.InvalidMeanStay -x)
              "an infinite mean stay", InfiniteServer.numberPresent x inf = Error(QueueingError.InvalidMeanStay inf)
              "a mean of the ceiling is answered",
              InfiniteServer.numberPresent ceiling 1.0 = Ok(Discrete.Poisson ceiling)
              "a mean just above the ceiling is refused",
              isTooMany (InfiniteServer.numberPresent (nextUp ceiling) 1.0) (nextUp ceiling)
              "a mean beyond the largest double is refused", isTooMany (InfiniteServer.numberPresent 1e200 1e200) inf
              "a zero mean is the point mass at zero", InfiniteServer.numberPresent 0.0 x = Ok(Discrete.Bernoulli 0.0)
              "arrivals not one per state",
              OpenNetwork.ofChain two [ x ] [ x; x ] = Error(QueueingError.ArrivalCount(2, 1))
              "a negative arrival",
              OpenNetwork.ofChain two [ x; -x ] [ x; x ] = Error(QueueingError.InvalidArrival("b", -x))
              "stays not one per state", OpenNetwork.ofChain two [ x; x ] [ x ] = Error(QueueingError.StayCount(2, 1))
              "an infinite stay",
              OpenNetwork.ofChain two [ x; x ] [ inf; x ] = Error(QueueingError.InvalidStay("a", inf))
              "a set of states nobody can leave",
              OpenNetwork.ofChain two [ x; x ] [ x; x ] = Error(QueueingError.NoWayOut [ [ "a"; "b" ] ])
              "a state with no move out and a positive stay",
              OpenNetwork.ofChain exitOnly [ x; 0.0 ] [ x; x ] = Error(QueueingError.NoWayOut [ [ "out" ] ])
              "a state's mean number of the ceiling is answered",
              (match OpenNetwork.ofChain exitOnly [ ceiling; 0.0 ] [ 1.0; 0.0 ] with
               | Ok o -> o.Present = [ Discrete.Poisson ceiling ]
               | Error _ -> false)
              "a state's mean number just above the ceiling is refused",
              OpenNetwork.ofChain exitOnly [ nextUp ceiling; 0.0 ] [ 1.0; 0.0 ] =
                  Error(QueueingError.StateTooMany("a", nextUp ceiling))
              "a total arrival rate of the largest double is answered",
              (match OpenNetwork.ofChain exitOnly [ 0.0; System.Double.MaxValue ] [ 1.0; 0.0 ] with
               | Ok o -> o.Departures = [ System.Double.MaxValue ]
               | Error _ -> false)
              "a total arrival rate beyond the largest double is refused",
              OpenNetwork.ofChain exitOnly [ System.Double.MaxValue; System.Double.MaxValue ] [ 0.0; 0.0 ] =
                  Error(QueueingError.RateOverflow "out")
              "rates of the largest double into two ways out are answered",
              (match
                  OpenNetwork.ofChain
                      (chainOf
                          [ "a"; "out"; "away" ]
                          [ { From = "a"
                              To = "out"
                              Probability = 1.0 }
                            { From = "out"
                              To = "out"
                              Probability = 1.0 }
                            { From = "away"
                              To = "away"
                              Probability = 1.0 } ])
                      [ 0.0; System.Double.MaxValue; System.Double.MaxValue ]
                      [ 1.0; 0.0; 0.0 ]
               with
               | Ok o -> o.Departures = [ System.Double.MaxValue; System.Double.MaxValue ]
               | Error _ -> false)
              // The underflow boundary (`D1000004.1` item 3): a reached state whose share of the flow is
              // at or above the smallest normal double is answered, and one below it refused by name.
              "a reached state's share at a normal double is answered",
              (match OpenNetwork.ofChain twoExits [ 1.0; 1e-307; 0.0 ] [ 1.0; 1.0; 0.0 ] with
               | Ok o -> List.forall2 (close (8.0 * u)) o.ArrivalRates [ 1.0; 1e-307 ]
               | Error _ -> false)
              "a reached state's share below the smallest normal double is refused",
              OpenNetwork.ofChain twoExits [ 1.0; smallestNormal; 0.0 ] [ 1.0; 1.0; 0.0 ] =
                  Error(QueueingError.RateUnderflow "b")
              "an entering share that underflows is refused",
              OpenNetwork.ofChain twoExits [ 1e200; 1e-200; 0.0 ] [ 0.0; 1.0; 0.0 ] =
                  Error(QueueingError.RateUnderflow "b")
              "a share down a path of small moves is answered",
              (match OpenNetwork.ofChain (path 1e-150) [ 1e200; 0.0; 0.0; 0.0 ] [ 0.0; 0.0; 1.0; 0.0 ] with
               | Ok o -> close (8.0 * u) o.ArrivalRates[2] 1e-100
               | Error _ -> false)
              "a share down a path of smaller moves is refused",
              OpenNetwork.ofChain (path 1e-200) [ 1e200; 0.0; 0.0; 0.0 ] [ 0.0; 0.0; 1.0; 0.0 ] =
                  Error(QueueingError.RateUnderflow "c")
              "a chance of leaving of the smallest normal double is answered",
              (match OpenNetwork.ofChain (lingering smallestNormal) [ 1e-300; 0.0 ] [ 1.0; 0.0 ] with
               | Ok o -> List.forall2 (close (8.0 * u)) o.Departures [ 1e-300 ]
               | Error _ -> false)
              "a chance of leaving below the smallest normal double is refused, the outside's share too small",
              OpenNetwork.ofChain (lingering 1e-310) [ 1e-307; 0.0 ] [ 1.0; 0.0 ] =
                  Error(QueueingError.RateUnderflow "a")
              "a subnormal rate is answered",
              (match OpenNetwork.ofChain exitOnly [ 1e-310; 0.0 ] [ 1.0; 0.0 ] with
               | Ok o -> o.ArrivalRates = [ 1e-310 ]
               | Error _ -> false)
              "a state nobody reaches answers zero",
              (match OpenNetwork.ofChain twoExits [ 1.0; 0.0; 0.0 ] [ 1.0; 1.0; 0.0 ] with
               | Ok o -> o.ArrivalRates = [ 1.0; 0.0 ]
               | Error _ -> false)
              "a negative population",
              ClosedNetwork.ofChain two -1 [ x; x ] |> Result.map ignore = Error(QueueingError.NegativePopulation -1)
              "two closed classes",
              ClosedNetwork.ofChain
                  (chainOf
                      [ "a"; "b" ]
                      [ { From = "a"
                          To = "a"
                          Probability = 1.0 }
                        { From = "b"
                          To = "b"
                          Probability = 1.0 } ])
                  3
                  [ x; x ]
              |> Result.map ignore =
                  Error(QueueingError.MultipleClosedClasses [ [ "a" ]; [ "b" ] ])
              "a circuit of the smallest normal time is answered",
              ClosedNetwork.ofChain two 3 [ 2.2250738585072014e-308; 2.2250738585072014e-308 ]
              |> Result.isOk
              "a circuit below the smallest normal time is refused",
              ClosedNetwork.ofChain two 3 [ 2.2250738585072014e-308; 0.0 ]
              |> Result.map ignore =
                  Error(QueueingError.TotalStay 1.1125369292536007e-308)
              "a circuit of the largest double is answered as it stands",
              (match ClosedNetwork.ofChain two 3 [ System.Double.MaxValue; System.Double.MaxValue ] with
               | Ok c -> c.Shares = [ 0.5; 0.5 ]
               | Error _ -> false)
              "a circuit beyond the largest double is answered over halved means, as compute#3 answers it",
              (let lazyB =
                  chainOf
                      [ "a"; "b" ]
                      [ { From = "a"
                          To = "b"
                          Probability = 1.0 }
                        { From = "b"
                          To = "a"
                          Probability = 0.75 }
                        { From = "b"
                          To = "b"
                          Probability = 0.25 } ]

               let big = System.Double.MaxValue

               match Chain.stationary lazyB, ClosedNetwork.ofChain lazyB 3 [ big; big ] with
               | Ok [ va; vb ], Ok c ->
                   let half = big * 0.5
                   let total = va * half + vb * half

                   System.Double.IsInfinity(va * big + vb * big)
                   && List.map bits c.Shares = List.map bits [ va * half / total; vb * half / total ]
               | _ -> false)
              "a circuit of no time is refused",
              ClosedNetwork.ofChain two 3 [ 0.0; 0.0 ] |> Result.map ignore = Error(QueueingError.TotalStay 0.0)
              "an occupancy not one per state",
              (match ClosedNetwork.ofChain two 3 [ x; x ] with
               | Ok c -> ClosedNetwork.probability c [ 3 ] = Error(QueueingError.OccupancyCount(2, 1))
               | Error _ -> false) ]

    /// The number present at one state is the Poisson at the rate times the mean stay, bit for bit, and its
    /// mean is that product.
    let private infiniteServerIsPoisson (g: Rng.Stream) : string option =
        let rate = weight g * 1000.0
        let stay = weight g * 100.0
        let mean = rate * stay

        match InfiniteServer.numberPresent rate stay with
        | Ok d ->
            firstFailure
                [ "the Poisson at the product", d = Discrete.Poisson mean
                  "its mean is the product", bits (Discrete.mean d) = bits mean ]
        | Error e -> Some(sprintf "refused: %A" e)

    /// An open network conserves flow: at every state the flow in (its external rate and the moves into it
    /// from other states) equals the flow out (its arrival rate times its moves out to other states and ways
    /// out) within `8 n² u` of the larger, and the rates leaving through the ways out sum to the external
    /// rates within `8 n u`; each state's number present is the Poisson at its rate times its mean stay. The
    /// closed chain the rates are read from is never refused.
    let private openNetworksConserveFlow (g: Rng.Stream) : string option =
        let chain, gamma, stays, n = openNetwork g
        let size = gamma.Length
        let p = matrixOf chain
        let nf = float size

        match OpenNetwork.ofChain chain (List.ofArray gamma) (List.ofArray stays) with
        | Error(QueueingError.StateTooMany(_, m)) when m > 67108864.0 -> None
        | Error e -> Some(sprintf "refused: %A" e)
        | Ok o ->
            let lambda = Array.append (List.toArray o.ArrivalRates) (List.toArray o.Departures)

            let balanced =
                [ 0 .. n - 1 ]
                |> List.forall (fun j ->
                    let mutable flowIn = gamma[j]
                    let mutable moves = 0.0

                    for i in 0 .. n - 1 do
                        if i <> j then
                            flowIn <- flowIn + lambda[i] * p[i * size + j]

                    for k in 0 .. size - 1 do
                        if k <> j then
                            moves <- moves + p[j * size + k]

                    close (8.0 * nf * nf * u) flowIn (lambda[j] * moves))

            let mutable arriving = 0.0
            let mutable leaving = 0.0

            for v in gamma do
                arriving <- arriving + v

            for v in o.Departures do
                leaving <- leaving + v

            let poisson =
                List.zip o.Present [ 0 .. n - 1 ]
                |> List.forall (fun (d, i) ->
                    let m = lambda[i] * stays[i]

                    if m = 0.0 then
                        d = Discrete.Bernoulli 0.0
                    else
                        d = Discrete.Poisson m)

            firstFailure
                [ "every state's flow balances", balanced
                  "the ways out carry every arrival", close (8.0 * nf * u) arriving leaving
                  "each state's number is its Poisson", poisson ]

    /// A closed network's shares are the visit ratios weighted by the mean stays: bit for bit the long-run
    /// shares compute#3's `SemiMarkov.stationary` answers for listed stays with those means, summing to one
    /// within `n · 2⁻⁵²`, and each state's number is the binomial over the population with its share.
    let private closedSharesAreTheSemiMarkovShares (g: Rng.Stream) : string option =
        let n = between g 2 6
        let names = List.init n (fun i -> "s" + string i)
        let s = List.toArray names

        let moves =
            [ for i in 0 .. n - 1 do
                  let w =
                      Array.init n (fun j -> if j = (i + 1) % n || uniform g < 0.5 then weight g else 0.0)

                  let p = normalise w

                  for j in 0 .. n - 1 do
                      if p[j] > 0.0 then
                          yield
                              { From = s[i]
                                To = s[j]
                                Probability = p[j] } ]

        let chain = chainOf names moves

        let stays =
            [ for _ in 1..n do
                  let longest = between g 1 4
                  let w = Array.init longest (fun _ -> weight g)

                  match Stay.ofPeriods (0.0 :: List.ofArray (normalise w)) with
                  | Ok stay -> yield stay
                  | Error e -> failwithf "a law's own stay was refused: %A" e ]

        let population = between g 0 1000000

        match SemiMarkov.ofChain chain stays, ClosedNetwork.ofChain chain population (stays |> List.map Stay.mean) with
        | Ok semiMarkov, Ok network ->
            match SemiMarkov.stationary semiMarkov with
            | Ok semi ->
                let mutable total = 0.0

                for v in network.Shares do
                    total <- total + v

                firstFailure
                    [ "the shares are the semi-Markov shares, bit for bit",
                      List.map bits network.Shares = List.map bits semi
                      "the shares sum to one", abs (total - 1.0) <= float n * 2.0 * u
                      "each number is its binomial",
                      network.Present = (network.Shares |> List.map (fun v -> Discrete.Binomial(population, v))) ]
            | Error e -> Some(sprintf "the semi-Markov shares were refused: %A" e)
        | Error e, _ -> Some(sprintf "the process was refused: %A" e)
        | _, Error e -> Some(sprintf "the network was refused: %A" e)

    /// A closed network's numbers are multinomial: over a population of up to eight in up to four states,
    /// every occupancy's probability summed is one within `2⁻⁴⁰`, the margin of each state whose share is at
    /// most one half is its binomial within `2⁻⁴⁰` of the larger (above one half the binomial reads its
    /// complement as one less the share, which the multinomial never forms: `D1000004.1` item 5), an occupancy
    /// that does not hold the population has probability zero, and the probability is the pinned exponential
    /// of its logarithm within `2⁻⁴⁰` relatively.
    let private closedNumbersAreMultinomial (g: Rng.Stream) : string option =
        let n = between g 2 4
        let names = List.init n (fun i -> "s" + string i)
        let s = List.toArray names

        let moves =
            [ for i in 0 .. n - 1 do
                  let p = normalise (Array.init n (fun _ -> weight g))

                  for j in 0 .. n - 1 do
                      yield
                          { From = s[i]
                            To = s[j]
                            Probability = p[j] } ]

        let population = between g 0 8
        let stays = List.init n (fun _ -> weight g)

        match ClosedNetwork.ofChain (chainOf names moves) population stays with
        | Error e -> Some(sprintf "refused: %A" e)
        | Ok network ->
            let rec occupancies (states: int) (left: int) : int list list =
                if states = 1 then
                    [ [ left ] ]
                else
                    [ for k in 0..left do
                          for rest in occupancies (states - 1) (left - k) -> k :: rest ]

            let all = occupancies n population

            let prob (k: int list) =
                match ClosedNetwork.probability network k with
                | Ok v -> v
                | Error e -> failwithf "refused: %A" e

            let mutable total = 0.0

            for k in all do
                total <- total + prob k

            let margins =
                [ 0 .. n - 1 ]
                |> List.filter (fun i -> network.Shares[i] <= 0.5)
                |> List.forall (fun i ->
                    [ 0..population ]
                    |> List.forall (fun j ->
                        let mutable m = 0.0

                        for k in all do
                            if k[i] = j then
                                m <- m + prob k

                        let b = Discrete.pmf network.Present[i] j
                        abs (m - b) <= 9.094947017729282e-13 * (if m > b then m else b) + 1e-300))

            let logs =
                all
                |> List.forall (fun k ->
                    match ClosedNetwork.logProbability network k with
                    | Ok l ->
                        let v = prob k
                        let e = Elementary.exp l
                        v = 0.0 && e = 0.0 || abs (v - e) <= 9.094947017729282e-13 * v
                    | Error _ -> false)

            let outside =
                ClosedNetwork.probability network (List.init n (fun i -> if i = 0 then population + 1 else 0)) = Ok 0.0
                && ClosedNetwork.logProbability network (List.init n (fun i -> if i = 0 then -1 else 0)) = Ok
                    System.Double.NegativeInfinity

            firstFailure
                [ "the probabilities sum to one", abs (total - 1.0) <= 9.094947017729282e-13
                  "each margin is its binomial", margins
                  "the probability is the exponential of its logarithm", logs
                  "an occupancy not holding the population has probability zero", outside ]

    /// The consumer cycle, open and closed (`D1000004.1` item 8): not ready stays a mean `1/p`, ready
    /// `1/(q + r)`, just bought `L`; a stay in ready ends in just bought with `q/(q + r)` and back in not ready
    /// otherwise; a stay in just bought ends in not ready, or, in the open network, out of the category with
    /// chance `l`. Open, with arrivals at rate `a` into not ready, the arrival rates are
    /// `(a(q + r)/(ql), a(q + r)/(ql), a/l)` and the means those times the stays; closed, the shares are
    /// `((q + r), p, pqL)/(q + r + p + pqL)`. Each within `2⁻⁴⁸` relatively.
    let private consumerCycle (g: Rng.Stream) : string option =
        let p = 0.05 + 0.9 * uniform g
        let q = 0.05 + 0.4 * uniform g
        let r = 0.05 + 0.4 * uniform g
        let l = 0.01 + 0.98 * uniform g
        let a = 1.0 + 1000.0 * uniform g
        let bigL = float (between g 1 12)
        let qr = q + r
        let bound = 3.552713678800501e-15
        let states = [ "not ready"; "ready"; "bought"; "gone" ]

        let common =
            [ { From = "not ready"
                To = "ready"
                Probability = 1.0 }
              { From = "ready"
                To = "not ready"
                Probability = r / qr }
              { From = "ready"
                To = "bought"
                Probability = q / qr } ]

        let opened =
            chainOf
                states
                (common
                 @ [ { From = "bought"
                       To = "not ready"
                       Probability = 1.0 - l }
                     { From = "bought"
                       To = "gone"
                       Probability = l }
                     { From = "gone"
                       To = "gone"
                       Probability = 1.0 } ])

        let closed =
            chainOf
                (List.take 3 states)
                (common
                 @ [ { From = "bought"
                       To = "not ready"
                       Probability = 1.0 } ])

        let stays = [ 1.0 / p; 1.0 / qr; bigL ]
        let rates = [ a * qr / (q * l); a * qr / (q * l); a / l ]
        let d = qr + p + p * q * bigL
        let shares = [ qr / d; p / d; p * q * bigL / d ]

        match
            OpenNetwork.ofChain opened [ a; 0.0; 0.0; 0.0 ] (stays @ [ 0.0 ]),
            ClosedNetwork.ofChain closed 1000000 stays
        with
        | Ok o, Ok c ->
            firstFailure
                [ "the open rates", List.forall2 (close bound) o.ArrivalRates rates
                  "the open means",
                  List.forall2 (close bound) (o.Present |> List.map Discrete.mean) (List.map2 (*) rates stays)
                  "the ways out carry every arrival", close bound o.Departures.Head a
                  "the closed shares", List.forall2 (close bound) c.Shares shares ]
        | Error e, _
        | _, Error e -> Some(sprintf "refused: %A" e)

    /// The law family at `seed`, each law over `count` drawn inputs; the first failure of each is its verdict.
    let laws (seed: int) (count: int) : (string * Result<unit, string>) list =
        [ "every refusal is reached by name, on both sides of every ceiling", refusalsByName
          "the number present at one state is the Poisson at the rate times the mean stay", infiniteServerIsPoisson
          "an open network conserves flow at every state and in total", openNetworksConserveFlow
          "a closed network's shares are the visit ratios weighted by the mean stays, the semi-Markov shares bit for bit",
          closedSharesAreTheSemiMarkovShares
          "a closed network's numbers are multinomial, each margin binomial", closedNumbersAreMultinomial
          "the consumer cycle, open and closed, answers its closed forms", consumerCycle ]
        |> List.map (fun (name, body) -> name, law seed count body)
