namespace Fuaran.Compute.Probability

open Fuaran.Compute.Elementary
open Fuaran.Compute.LinearAlgebra

/// The laws the chains are held to, on whichever host runs them (compute#2, `D1000002.1`): estimation is a
/// count over its row's total, every refusal is reached by name, the distribution after a number of periods
/// stays a distribution, the long-run shares balance the flows in and out of every state over probabilities
/// spanning thirty orders of magnitude, a chain with two closed classes is refused, the consumer cycle
/// answers its closed forms, the absorbing answers and the passage times keep their identities, and a seed
/// replays a path whose shares are the long-run shares. The semi-Markov and renewal laws (compute#3,
/// `D1000003.1`): every refusal of a stay is reached by name, stays of one period are the chain, geometric
/// stays reproduce it, the long-run shares read each stay only through its mean, the shares over time
/// approach them where the process is aperiodic, the consumer cycle with a fixed stay just bought answers
/// its closed forms, and a renewal process approaches its steady state. The sequence laws (compute#11,
/// `D1000011.1`): every aligned block of a power of two of Sobol points, and of a prime power of Halton points,
/// fills each interval once in each dimension; a Sobol point read by index is the Gray-code step from the one
/// before; and every refusal of a point is reached by name.
///
/// Every input is drawn from the pinned generator (`Rng.ofSeed seed 2`), so a seed draws the same chains on
/// every host, and running the laws under Fable runs them over the same chains as on .NET. A law answers
/// `Ok ()` when it held at every iteration, else the first failure with its iteration. Each bound is stated
/// on its law in units of `u = 2⁻⁵³` and of `n`, the number of states.
[<RequireQualifiedAccess>]
module ProbabilityLaws =

    /// The unit roundoff of binary64, `2⁻⁵³`.
    let private u: float = 1.0 / 9007199254740992.0

    let private bits (x: float) : int64 = System.BitConverter.DoubleToInt64Bits x

    /// A float in `[0, 1)`.
    let private uniform (g: Rng.Stream) : float = Rng.uniform53 g

    /// An integer in `lo .. hi`.
    let private between (g: Rng.Stream) (lo: int) (hi: int) : int =
        lo + int (uniform g * float (hi - lo + 1))

    /// A weight of magnitude `10⁻³ᵏ` for a drawn `k` in `0 .. 10`: thirty orders of magnitude.
    let private weight (g: Rng.Stream) : float =
        let mutable w = 0.5 + uniform g
        // The count is drawn once, before the loop: Fable re-reads a loop's bound at every pass.
        let k = between g 0 10

        for _ in 1..k do
            w <- w * 0.001

        w

    let private names (n: int) : string list = List.init n (fun i -> "s" + string i)

    /// A row of weights normalised to probabilities, the total summed in order.
    let private normalise (w: float[]) : float[] =
        let mutable total = 0.0

        for v in w do
            total <- total + v

        Array.map (fun v -> v / total) w

    /// The table of a row-major probability array over `states`.
    let private table (states: string list) (p: float[]) : Move list =
        let s = List.toArray states
        let n = s.Length

        [ for i in 0 .. n - 1 do
              for j in 0 .. n - 1 do
                  if p[i * n + j] > 0.0 then
                      yield
                          { From = s[i]
                            To = s[j]
                            Probability = p[i * n + j] } ]

    /// An irreducible chain of `2 .. 8` states: each move drawn present half the time, with a weight over
    /// thirty orders of magnitude, and the cycle through every state always present.
    let private irreducible (g: Rng.Stream) : string list * float[] =
        let n = between g 2 8
        let p = Array.zeroCreate<float> (n * n)

        for i in 0 .. n - 1 do
            let w =
                Array.init n (fun j -> if j = (i + 1) % n || uniform g < 0.5 then weight g else 0.0)

            Array.blit (normalise w) 0 p (i * n) n

        names n, p

    let private ok (r: Result<'a, ChainError>) : 'a =
        match r with
        | Ok v -> v
        | Error e -> failwithf "a law's own chain was refused: %A" e

    let private chainOf (states: string list, p: float[]) : Chain =
        ok (Chain.ofMoves states (table states p))

    /// Run `body` at `count` iterations over one stream from `seed`; the first failure is the verdict.
    let private law (seed: int) (count: int) (body: Rng.Stream -> string option) : Result<unit, string> =
        let g = Rng.ofSeed (int64 seed) 2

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

    /// Whether `a` and `b`, both non-negative, are within `bound` of the larger.
    let private close (bound: float) (a: float) (b: float) : bool =
        let larger = if a > b then a else b
        let gap = if a > b then a - b else b - a
        gap <= bound * larger

    // ---- the laws -----------------------------------------------------------------------------------

    /// Each estimated probability is its count over its row's total, bit for bit; the table read back is
    /// the chain; a state with no counted move out is refused by name.
    let private estimation (g: Rng.Stream) =
        let n = between g 2 8
        let states = names n

        let counts =
            Array.init (n * n) (fun c ->
                if c % n = (c / n + 1) % n then
                    between g 1 40
                else
                    between g 0 40)

        let tallies =
            [ for c in 0 .. n * n - 1 do
                  if counts[c] > 0 || c % 3 = 0 then
                      yield
                          { Tally.From = List.item (c / n) states
                            To = List.item (c % n) states
                            Count = counts[c] } ]

        let chain = ok (Chain.estimate states tallies)
        let m = Chain.matrix chain

        let exact =
            [ for i in 0 .. n - 1 do
                  let mutable total = 0.0

                  for j in 0 .. n - 1 do
                      total <- total + float counts[i * n + j]

                  for j in 0 .. n - 1 do
                      yield bits (Matrix.item i j m) = bits (float counts[i * n + j] / total) ]
            |> List.forall id

        let readBack =
            match Chain.ofMoves states (Chain.moves chain) with
            | Ok c ->
                Matrix.toColumnMajor (Chain.matrix c) |> Array.map bits = (Matrix.toColumnMajor m |> Array.map bits)
            | Error _ -> false

        let silent = between g 0 (n - 1)

        let refused =
            Chain.estimate
                states
                (tallies
                 |> List.map (fun t ->
                     if t.From = List.item silent states then
                         { t with Count = 0 }
                     else
                         t))

        firstFailure
            [ "each probability is its count over its row's total", exact
              "the table read back is the chain", readBack
              "a state with no counted move out is NoMovesOut",
              refused = Error(ChainError.NoMovesOut(List.item silent states)) ]

    /// Every refusal of a table is reached by name.
    let private tablesAreRefusedByName (g: Rng.Stream) =
        let states, p = irreducible g
        let n = List.length states
        let moves = table states p
        let first = List.head moves
        let replace (m: Move) = m :: List.tail moves
        let off = 1.0 + float (n + between g 1 1000) * 2.0 * u

        firstFailure
            [ "no states", Chain.ofMoves [] [] = Error ChainError.NoStates
              "a repeated state", Chain.ofMoves (states @ [ "s0" ]) moves = Error(ChainError.DuplicateState "s0")
              "an unknown state",
              Chain.ofMoves states (replace { first with To = "elsewhere" }) =
                  Error(ChainError.UnknownState "elsewhere")
              "a repeated move",
              Chain.ofMoves states (moves @ [ first ]) = Error(ChainError.DuplicateMove(first.From, first.To))
              "a NaN",
              Chain.ofMoves states (replace { first with Probability = nan }) =
                  Error(ChainError.NotFinite(first.From, first.To))
              "an infinity",
              Chain.ofMoves states (replace { first with Probability = infinity }) =
                  Error(ChainError.NotFinite(first.From, first.To))
              "a negative probability",
              Chain.ofMoves states (replace { first with Probability = -0.25 }) =
                  Error(ChainError.NegativeProbability(first.From, first.To, -0.25))
              "a row that does not sum to one",
              (match Chain.ofMoves states [ for s in states -> { From = s; To = s; Probability = off } ] with
               | Error(ChainError.RowSum("s0", sum)) -> bits sum = bits off
               | _ -> false)
              "a row of zeros",
              (match Chain.ofMoves states (moves |> List.filter (fun m -> m.From <> "s0")) with
               | Error(ChainError.RowSum("s0", sum)) -> sum = 0.0
               | _ -> false)
              "a negative count",
              Chain.estimate states [ { From = "s0"; To = "s1"; Count = -1 } ] =
                  Error(ChainError.NegativeCount("s0", "s1", -1)) ]

    /// The distribution after `k + 1` periods is one product of the distribution after `k`, each share summed
    /// over the states moved from in the stated order, bit for bit; after none it is the start; every share is
    /// non-negative and they sum to one within `(k + 2) · n · 2⁻⁵²`.
    let private distributionsStayDistributions (g: Rng.Stream) =
        let states, p = irreducible g
        let chain = chainOf (states, p)
        let n = List.length states
        let start = normalise (Array.init n (fun _ -> uniform g))
        let k = between g 0 40

        let after =
            ok (Chain.distributionAfter chain (List.ofArray start) k) |> List.toArray

        // One more product by hand, each share summed over the states moved from in the stated order.
        let next =
            List.init n (fun j ->
                let mutable v = 0.0

                for i in 0 .. n - 1 do
                    v <- v + after[i] * p[i * n + j]

                v)

        let direct = ok (Chain.distributionAfter chain (List.ofArray start) (k + 1))
        let sum = List.fold (+) 0.0 direct
        let bound = float (k + 2) * float n * 2.0 * u

        firstFailure
            [ "after none is the start",
              (ok (Chain.distributionAfter chain (List.ofArray start) 0) |> List.map bits) =
                  (List.ofArray start |> List.map bits)
              "one more period is one more product", (next |> List.map bits) = (direct |> List.map bits)
              "the shares are not negative", List.forall (fun v -> v >= 0.0) direct
              "the shares sum to one within the bound", sum >= 1.0 - bound && sum <= 1.0 + bound
              "a negative number of periods is refused",
              Chain.distributionAfter chain (List.ofArray start) -1 = Error(ChainError.NegativePeriods -1)
              "a start of the wrong length is refused",
              Chain.distributionAfter chain [ 1.0 ] 1 = Error(ChainError.StartLength(n, 1))
              "a negative start share is refused",
              Chain.distributionAfter chain (-0.5 :: List.replicate (n - 1) (1.5 / float (n - 1))) 1 =
                  Error(ChainError.InvalidStart("s0", -0.5))
              "a start that does not sum to one is refused",
              (match Chain.distributionAfter chain (List.replicate n 1.0) 1 with
               | Error(ChainError.StartSum s) -> s = float n
               | _ -> false) ]

    /// The bound the long-run shares balance their flows within, relative to the larger flow: `4 n² u`.
    let balanceBound (n: int) : float = 4.0 * float n * float n * u

    /// The flows into and out of each state at the shares `pi`: `(out, in)`, each a sum of non-negative
    /// terms in the stated order.
    let private flows (p: float[]) (n: int) (pi: float[]) : (float * float)[] =
        Array.init n (fun j ->
            let mutable out = 0.0
            let mutable into = 0.0

            for k in 0 .. n - 1 do
                if k <> j then
                    out <- out + p[j * n + k]
                    into <- into + pi[k] * p[k * n + j]

            pi[j] * out, into)

    /// On an irreducible chain whose probabilities span thirty orders of magnitude, every share is positive,
    /// the shares sum to one within `n · 2⁻⁵²`, and each state's flow out equals its flow in within
    /// `balanceBound n` of the larger.
    let private sharesBalance (g: Rng.Stream) =
        let states, p = irreducible g
        let n = List.length states
        let pi = ok (Chain.stationary (chainOf (states, p))) |> List.toArray
        let sum = Array.fold (+) 0.0 pi

        firstFailure
            [ "every share is positive", Array.forall (fun v -> v > 0.0) pi
              "the shares sum to one", sum >= 1.0 - float n * 2.0 * u && sum <= 1.0 + float n * 2.0 * u
              "every flow balances",
              flows p n pi
              |> Array.forall (fun (out, into) -> close (balanceBound n) out into) ]

    /// Two closed classes are refused, named in the order of their first states; with one closed class, a
    /// transient state's share is zero and the class's shares are the class's own chain's, bit for bit.
    let private closedClassesDecide (g: Rng.Stream) =
        let statesA, a = irreducible g
        let statesB, b = irreducible g
        let na = List.length statesA
        let nb = List.length statesB
        // A transient state first, then the two classes: a's states, then b's.
        let n = 1 + na + nb
        let states = names n
        let p = Array.zeroCreate<float> (n * n)

        for i in 0 .. na - 1 do
            for j in 0 .. na - 1 do
                p[(1 + i) * n + 1 + j] <- a[i * na + j]

        for i in 0 .. nb - 1 do
            for j in 0 .. nb - 1 do
                p[(1 + na + i) * n + 1 + na + j] <- b[i * nb + j]

        p[0 * n + 0] <- 0.5
        p[0 * n + 1] <- 0.25
        p[0 * n + 1 + na] <- 0.25
        let both = chainOf (states, p)

        let classOf (from: int) (size: int) =
            List.init size (fun i -> "s" + string (from + i))

        // Only a's class: the transient state leads into a alone, and b's states are dropped.
        let m = 1 + na
        let q = Array.zeroCreate<float> (m * m)

        for i in 0 .. m - 1 do
            for j in 0 .. m - 1 do
                q[i * m + j] <- p[i * n + j]

        q[0 * m + 1] <- 0.5
        let one = ok (Chain.stationary (chainOf (names m, q)))
        let alone = ok (Chain.stationary (chainOf (names na, a)))

        firstFailure
            [ "two closed classes are refused by name",
              Chain.stationary both = Error(ChainError.MultipleClosedClasses [ classOf 1 na; classOf (1 + na) nb ])
              "the closed classes are listed", Chain.closedClasses both = [ classOf 1 na; classOf (1 + na) nb ]
              "a transient state's share is zero", bits (List.head one) = 0L
              "the class's shares are its own chain's", (List.tail one |> List.map bits) = (alone |> List.map bits) ]

    /// The consumer cycle (not ready to buy, ready to buy, just bought) with a chance `p` of becoming ready,
    /// `q` of buying and `r` of falling back once ready, and `s` of staying just bought, against its closed
    /// forms: with `D = (q + r)(1 − s) + p(1 − s) + pq`, the long-run shares are `(q + r)(1 − s)/D`,
    /// `p(1 − s)/D` and `pq/D`, and the expected times to the next purchase are `(p + q + r)/(pq)`,
    /// `(p + r)/(pq)` and, from just bought, `D/(pq)`. Each within `2⁻⁴⁸` of its closed form, relatively.
    let private consumerCycle (g: Rng.Stream) =
        let p = 0.01 + 0.98 * uniform g
        let q = 0.01 + 0.48 * uniform g
        let r = 0.01 + 0.48 * uniform g
        let s = 0.01 + 0.98 * uniform g
        let states = [ "not ready"; "ready"; "bought" ]

        let chain =
            ok (
                Chain.ofMoves
                    states
                    [ { From = "not ready"
                        To = "not ready"
                        Probability = 1.0 - p }
                      { From = "not ready"
                        To = "ready"
                        Probability = p }
                      { From = "ready"
                        To = "not ready"
                        Probability = r }
                      { From = "ready"
                        To = "ready"
                        Probability = 1.0 - q - r }
                      { From = "ready"
                        To = "bought"
                        Probability = q }
                      { From = "bought"
                        To = "not ready"
                        Probability = 1.0 - s }
                      { From = "bought"
                        To = "bought"
                        Probability = s } ]
            )

        let d = (q + r) * (1.0 - s) + p * (1.0 - s) + p * q
        let shares = [ (q + r) * (1.0 - s) / d; p * (1.0 - s) / d; p * q / d ]
        let times = [ (p + q + r) / (p * q); (p + r) / (p * q); d / (p * q) ]
        let bound = 1.0 / 281474976710656.0
        let within (a: float list) (b: float list) = List.forall2 (close bound) a b

        firstFailure
            [ "the long-run shares are the closed forms", within (ok (Chain.stationary chain)) shares
              "the expected times to the next purchase are the closed forms",
              within (ok (Chain.passageTimes chain "bought")) times ]

    /// On a random chain with absorbing states, the absorption probabilities from each transient state sum
    /// to one within `n · 2⁻⁵²` and the expected steps are the expected visits summed, within `n² u`; on the
    /// fair gambler's ruin over `0 .. N` the probability of reaching `N` from `i` is `i / N` and the expected
    /// steps `i (N − i)`, within `16 N² u`.
    let private absorbingIdentities (g: Rng.Stream) =
        let transient, a = irreducible g
        let m = List.length transient
        let e = between g 1 3
        let n = m + e
        let states = names n
        let p = Array.zeroCreate<float> (n * n)

        for i in 0 .. m - 1 do
            // Each transient row keeps its moves, scaled to leave room for the moves into the exits.
            let exits = Array.init e (fun _ -> if uniform g < 0.5 then weight g else 0.0)
            exits[0] <- (if i = 0 then weight g else exits[0])
            let row = normalise (Array.append (Array.sub a (i * m) m) exits)
            Array.blit row 0 p (i * n) n

        for x in 0 .. e - 1 do
            p[(m + x) * n + m + x] <- 1.0

        let ab = ok (Chain.absorption (chainOf (states, p)))
        let probabilities = ab.Probabilities
        let visits = ab.ExpectedVisits

        let rowsSum =
            [ for i in 0 .. m - 1 do
                  let mutable s = 0.0

                  for x in 0 .. e - 1 do
                      s <- s + Matrix.item i x probabilities

                  yield s >= 1.0 - float n * 2.0 * u && s <= 1.0 + float n * 2.0 * u ]
            |> List.forall id

        let stepsAreVisits =
            ab.ExpectedSteps
            |> List.mapi (fun i steps ->
                let mutable s = 0.0

                for j in 0 .. m - 1 do
                    s <- s + Matrix.item i j visits

                close (float n * float n * u) s steps)
            |> List.forall id

        let size = between g 2 30
        let ruinStates = names (size + 1)

        let ruin =
            ok (
                Chain.ofMoves
                    ruinStates
                    ([ { From = "s0"
                         To = "s0"
                         Probability = 1.0 }
                       { From = "s" + string size
                         To = "s" + string size
                         Probability = 1.0 } ]
                     @ [ for i in 1 .. size - 1 do
                             yield
                                 { From = "s" + string i
                                   To = "s" + string (i - 1)
                                   Probability = 0.5 }

                             yield
                                 { From = "s" + string i
                                   To = "s" + string (i + 1)
                                   Probability = 0.5 } ])
            )
            |> Chain.absorption
            |> ok

        let ruinBound = 16.0 * float size * float size * u

        let fair =
            [ for i in 1 .. size - 1 do
                  yield close ruinBound (Matrix.item (i - 1) 1 ruin.Probabilities) (float i / float size)
                  yield close ruinBound (List.item (i - 1) ruin.ExpectedSteps) (float (i * (size - i))) ]
            |> List.forall id

        firstFailure
            [ "the transient states are the first ones", ab.Transient = List.truncate m states
              "the absorption probabilities sum to one", rowsSum
              "the expected steps are the expected visits summed", stepsAreVisits
              "the fair gambler's ruin answers its closed forms", fair
              "a chain with no absorbing state is refused",
              Chain.absorption (chainOf (transient, a)) = Error ChainError.NoAbsorbingState ]

    /// On an irreducible chain the expected return time to a state is the reciprocal of its long-run share
    /// (Kac), within `4 n² u`, and each expected passage time is one period plus the expected time from
    /// where the moves lead, within `4 n² u`; a state that cannot reach the target is refused by name.
    let private passageTimesKeepTheirIdentities (g: Rng.Stream) =
        let states, p = irreducible g
        let n = List.length states
        let chain = chainOf (states, p)
        let t = between g 0 (n - 1)
        let times = ok (Chain.passageTimes chain ("s" + string t)) |> List.toArray
        let pi = ok (Chain.stationary chain) |> List.toArray

        let firstStep =
            [ for i in 0 .. n - 1 do
                  if i <> t then
                      let mutable v = 1.0

                      for j in 0 .. n - 1 do
                          if j <> t then
                              v <- v + p[i * n + j] * times[j]

                      yield close (4.0 * float n * float n * u) v times[i] ]
            |> List.forall id

        // A trap: one more state, reached from the target's chain and never left.
        let m = n + 1
        let q = Array.zeroCreate<float> (m * m)

        for i in 0 .. n - 1 do
            for j in 0 .. n - 1 do
                q[i * m + j] <- p[i * n + j] * 0.5

            q[i * m + n] <- 0.5

        q[n * m + n] <- 1.0
        let trapped = chainOf (names m, q)

        firstFailure
            [ "the return time is the reciprocal of the share", close (balanceBound n) (times[t] * pi[t]) 1.0
              "each passage time is one period plus the time from where the moves lead", firstStep
              "a state that cannot reach the target is refused",
              Chain.passageTimes trapped "s0" = Error(ChainError.Unreachable("s" + string n))
              "an unknown target is refused",
              Chain.passageTimes chain "elsewhere" = Error(ChainError.UnknownState "elsewhere") ]

    /// A seed and a stream replay a path; each period reads one uniform of the stream, in order, and moves to
    /// the first state at which the running sum exceeds it; a path moves only where the chain does.
    let private pathsReplay (g: Rng.Stream) =
        let states, p = irreducible g
        let n = List.length states
        let chain = chainOf (states, p)
        let seed = int64 (between g 0 1000000)
        let stream = between g 0 1000
        let periods = between g 0 60
        let path = ok (Chain.simulate chain "s0" periods seed stream)
        let again = ok (Chain.simulate chain "s0" periods seed stream)
        let index (s: string) = int (s.Substring 1)
        let rng = Rng.ofSeed seed stream

        let byHand =
            List.pairwise path
            |> List.forall (fun (a, b) ->
                let i = index a
                let draw = Rng.uniform53 rng
                let mutable cumulative = 0.0
                let mutable chosen = -1

                for j in 0 .. n - 1 do
                    if chosen < 0 then
                        cumulative <- cumulative + p[i * n + j]

                        if draw < cumulative then
                            chosen <- j

                chosen < 0 || chosen = index b)

        firstFailure
            [ "the path has one state a period and the start", List.length path = periods + 1
              "it starts at the start", List.head path = "s0"
              "a seed and a stream replay it", path = again
              "each period is the first state the running sum passes the period's uniform at", byHand
              "it moves only where the chain does",
              List.pairwise path |> List.forall (fun (a, b) -> p[index a * n + index b] > 0.0)
              "a negative stream is refused", Chain.simulate chain "s0" 1 seed -1 = Error(ChainError.NegativeStream -1)
              "a negative number of periods is refused",
              Chain.simulate chain "s0" -1 seed 0 = Error(ChainError.NegativePeriods -1)
              "an unknown start is refused",
              Chain.simulate chain "elsewhere" 1 seed 0 = Error(ChainError.UnknownState "elsewhere") ]

    // ---- compute#3: stays, semi-Markov and renewal processes (D1000003.1) --------------------------------

    /// A drawn chain of `2 .. 5` states whose probabilities lie within a factor of three of one another: each
    /// move present half the time with a weight in `[0.5, 1.5)`, and the cycle through every state always
    /// present.
    let private moderate (g: Rng.Stream) : string list * float[] =
        let n = between g 2 5
        let p = Array.zeroCreate<float> (n * n)

        for i in 0 .. n - 1 do
            let w =
                Array.init n (fun j ->
                    if j = (i + 1) % n || uniform g < 0.5 then
                        0.5 + uniform g
                    else
                        0.0)

            Array.blit (normalise w) 0 p (i * n) n

        names n, p

    /// The probabilities of a stay over `1 .. l` periods, `l` drawn in `lo .. 4`, each with a weight in
    /// `[0.5, 1.5)`, and zero at zero periods.
    let private listedStay (g: Rng.Stream) (lo: int) : float list =
        let l = between g lo 4
        0.0 :: (normalise (Array.init l (fun _ -> 0.5 + uniform g)) |> List.ofArray)

    /// A start of `n` shares, each drawn with a weight in `[0.5, 1.5)`.
    let private startOf (g: Rng.Stream) (n: int) : float list =
        normalise (Array.init n (fun _ -> 0.5 + uniform g)) |> List.ofArray

    /// Whether `a` and `b` are within `bound` of each other.
    let private near (bound: float) (a: float) (b: float) : bool =
        (if a > b then a - b else b - a) <= bound

    /// Every refusal of a stay, of a process and of a question put to one is reached by name.
    let private staysAreRefusedByName (g: Rng.Stream) =
        let p = listedStay g 2
        let k = between g 1 (List.length p - 1)

        let at (v: float) =
            p |> List.mapi (fun i x -> if i = k then v else x)

        let states, moves = irreducible g
        let chain = chainOf (states, moves)
        let n = List.length states
        let stay = ok (Stay.ofPeriods p)
        let half = p |> List.map (fun v -> v * 0.5)
        let proc = ok (SemiMarkov.ofChain chain (List.replicate n stay))

        firstFailure
            [ "a negative probability of a stay", Stay.ofPeriods (at -0.25) = Error(ChainError.InvalidStay(k, -0.25))
              "an infinite probability of a stay",
              Stay.ofPeriods (at infinity) = Error(ChainError.InvalidStay(k, infinity))
              "a NaN probability of a stay",
              (match Stay.ofPeriods (at nan) with
               | Error(ChainError.InvalidStay(i, v)) -> i = k && System.Double.IsNaN v
               | _ -> false)
              "a stay of zero periods", Stay.ofPeriods (0.125 :: List.tail p) = Error(ChainError.ZeroStay 0.125)
              "a stay that does not sum to one",
              (match Stay.ofPeriods half with
               | Error(ChainError.StaySum s) -> bits s = bits (List.fold (+) 0.0 half)
               | _ -> false)
              "an empty stay", Stay.ofPeriods [] = Error(ChainError.StaySum 0.0)
              "a negative chance of leaving", Stay.geometric -0.5 = Error(ChainError.InvalidLeave -0.5)
              "a chance of leaving above one", Stay.geometric 1.5 = Error(ChainError.InvalidLeave 1.5)
              "a NaN chance of leaving",
              (match Stay.geometric nan with
               | Error(ChainError.InvalidLeave v) -> System.Double.IsNaN v
               | _ -> false)
              "a stay that never ends", Stay.geometric 0.0 = Error ChainError.InfiniteMean
              // 2⁻¹⁰²⁴, whose reciprocal overflows, and the next double above it, the smallest chance admitted.
              "a stay whose mean overflows", Stay.geometric 5.562684646268003e-309 = Error ChainError.InfiniteMean
              "the smallest chance of leaving admitted, with a finite mean",
              (match Stay.geometric 5.56268464626801e-309 with
               | Ok s -> Stay.mean s = 1.7976931348623143e+308
               | Error _ -> false)
              "too few stays",
              SemiMarkov.ofChain chain (List.replicate (n - 1) stay) = Error(ChainError.StayCount(n, n - 1))
              "too many stays",
              SemiMarkov.ofChain chain (List.replicate (n + 1) stay) = Error(ChainError.StayCount(n, n + 1))
              "a negative number of periods over time",
              SemiMarkov.sharesOverTime proc (startOf g n) -1 = Error(ChainError.NegativePeriods -1)
              "a start of the wrong length",
              SemiMarkov.sharesOverTime proc [ 1.0 ] 3 = Error(ChainError.StartLength(n, 1))
              "a negative number of periods to count events",
              Renewal.expectedEvents RenewalStart.Fresh stay -1 = Error(ChainError.NegativePeriods -1)
              "a negative number of periods to the next event",
              Renewal.timeToNext RenewalStart.Steady stay -2 = Error(ChainError.NegativePeriods -2) ]

    /// With every stay one period long the process is the chain: its shares over time are the distribution
    /// after each period, bit for bit, and its long-run shares the chain's within `4 n u`.
    let private unitStaysAreTheChain (g: Rng.Stream) =
        let states, p = irreducible g
        let chain = chainOf (states, p)
        let n = List.length states
        let unit = ok (Stay.ofPeriods [ 0.0; 1.0 ])
        let proc = ok (SemiMarkov.ofChain chain (List.replicate n unit))
        let start = startOf g n
        let k = between g 0 40
        let over = ok (SemiMarkov.sharesOverTime proc start k)

        let sameOverTime =
            [ 0..k ]
            |> List.forall (fun t ->
                List.init n (fun j -> bits (Matrix.item t j over)) = (ok (Chain.distributionAfter chain start t)
                                                                      |> List.map bits))

        firstFailure
            [ "the shares over time are the distribution after each period, bit for bit", sameOverTime
              "the long-run shares are the chain's within 4 n u",
              List.forall2 (close (4.0 * float n * u)) (ok (SemiMarkov.stationary proc)) (ok (Chain.stationary chain))
              "a stay of one period has mean one", Stay.mean unit = 1.0 ]

    /// Geometric stays reproduce the Markov chain. From a drawn chain, the moves at the end of a stay are the
    /// moves out of each state over their total `λ`, summed in the stated order, and each stay is geometric at
    /// `λ`: the long-run shares are the chain's within `4 n² u`, and the shares after `t` periods its
    /// distribution after `t` periods within `4 (t + 1) n u`.
    let private geometricStaysAreTheChain (g: Rng.Stream) =
        let states, p = irreducible g
        let n = List.length states

        let leave =
            Array.init n (fun i ->
                let mutable s = 0.0

                for j in 0 .. n - 1 do
                    if j <> i then
                        s <- s + p[i * n + j]

                if s > 1.0 then 1.0 else s)

        let q =
            Array.init (n * n) (fun c -> if c / n = c % n then 0.0 else p[c] / leave[c / n])

        let markov = chainOf (states, p)

        let proc =
            ok (SemiMarkov.ofChain (chainOf (states, q)) [ for i in 0 .. n - 1 -> ok (Stay.geometric leave[i]) ])

        let start = startOf g n
        let k = between g 0 40
        let over = ok (SemiMarkov.sharesOverTime proc start k)

        let overTime =
            [ 0..k ]
            |> List.forall (fun t ->
                ok (Chain.distributionAfter markov start t)
                |> List.mapi (fun j v -> near (4.0 * float (t + 1) * float n * u) v (Matrix.item t j over))
                |> List.forall id)

        firstFailure
            [ "the long-run shares are the chain's within 4 n² u",
              List.forall2 (close (balanceBound n)) (ok (SemiMarkov.stationary proc)) (ok (Chain.stationary markov))
              "the shares over time are the chain's within 4 (t + 1) n u", overTime ]

    /// Two processes with the same moves and the same mean stays have the same long-run shares, bit for bit,
    /// whatever the stays: each state's stay is a fixed length `k`, or a quarter at `k − j`, a half at `k` and
    /// a quarter at `k + j`, whose means are `k` exactly. The shares sum to one within `n · 2⁻⁵²`.
    let private sharesDependOnlyOnMeans (g: Rng.Stream) =
        let states, p = irreducible g
        let chain = chainOf (states, p)
        let n = List.length states
        let means = Array.init n (fun _ -> between g 1 8)
        let spreads = Array.init n (fun i -> between g 0 (means[i] - 1))

        let fixedAt (k: int) =
            List.init (k + 1) (fun i -> if i = k then 1.0 else 0.0)

        let spread (k: int) (j: int) =
            if j = 0 then
                fixedAt k
            else
                List.init (k + j + 1) (fun i ->
                    if i = k then 0.5
                    elif i = k - j || i = k + j then 0.25
                    else 0.0)

        let fixedStays = [ for i in 0 .. n - 1 -> ok (Stay.ofPeriods (fixedAt means[i])) ]

        let spreadStays =
            [ for i in 0 .. n - 1 -> ok (Stay.ofPeriods (spread means[i] spreads[i])) ]

        let a = ok (SemiMarkov.stationary (ok (SemiMarkov.ofChain chain fixedStays)))
        let b = ok (SemiMarkov.stationary (ok (SemiMarkov.ofChain chain spreadStays)))
        let sum = List.fold (+) 0.0 a

        firstFailure
            [ "the means are the same, bit for bit",
              List.map (Stay.mean >> bits) fixedStays = List.map (Stay.mean >> bits) spreadStays
              "the long-run shares are the same, bit for bit", List.map bits a = List.map bits b
              "the shares sum to one within n · 2⁻⁵²", near (float n * 2.0 * u) sum 1.0 ]

    /// Where the process is aperiodic (here, the first state's stay has a chance at one period and at two)
    /// the shares over time approach the long-run shares: after 300 periods of a drawn process whose moves lie
    /// within a factor of three of one another and whose stays last at most four periods or leave at a chance
    /// of at least `0.2` a period, within `2⁻³⁰`. Every period's shares are a distribution: none negative, and
    /// their sum within `4 (t + 1) n u` of one.
    let private sharesOverTimeApproachTheLongRun (g: Rng.Stream) =
        let states, p = moderate g
        let chain = chainOf (states, p)
        let n = List.length states

        let stays =
            [ for i in 0 .. n - 1 ->
                  if i > 0 && uniform g < 0.25 then
                      ok (Stay.geometric (0.2 + 0.8 * uniform g))
                  else
                      ok (Stay.ofPeriods (listedStay g (if i = 0 then 2 else 1))) ]

        let proc = ok (SemiMarkov.ofChain chain stays)
        let horizon = 300
        let over = ok (SemiMarkov.sharesOverTime proc (startOf g n) horizon)
        let longRun = ok (SemiMarkov.stationary proc)

        let distributions =
            [ 0..horizon ]
            |> List.forall (fun t ->
                let row = List.init n (fun j -> Matrix.item t j over)

                List.forall (fun v -> v >= 0.0) row
                && near (4.0 * float (t + 1) * float n * u) (List.fold (+) 0.0 row) 1.0)

        firstFailure
            [ "every period's shares are a distribution", distributions
              "after 300 periods the shares are the long-run shares within 2⁻³⁰",
              longRun
              |> List.mapi (fun j v -> near (1.0 / 1073741824.0) v (Matrix.item horizon j over))
              |> List.forall id ]

    /// The consumer cycle with a fixed stay just bought: the moves of compute#2's cycle (not ready to buy,
    /// ready to buy, just bought) with a chance `p` of becoming ready, `q` of buying and `r` of falling back
    /// once ready, but a consumer who has just bought stays so for exactly `L` periods. The moves at the end
    /// of a stay are not ready to ready, ready to not ready at `r / (q + r)` and to bought at `q / (q + r)`,
    /// and bought to not ready; the stays are geometric at `p` and at `q + r`, and `L` periods. With
    /// `D = q + r + p + pqL`, the long-run shares are `(q + r)/D`, `p/D` and `pqL/D`, within `2⁻⁴⁸` relatively.
    /// A geometric stay just bought at `1 / L`, of the same mean, gives the same shares within `2⁻⁴⁸`; and one
    /// at `1 − s` gives compute#2's Markov cycle's shares within `2⁻⁴⁸`.
    let private consumerCycleWithAFixedStay (g: Rng.Stream) =
        let p = 0.01 + 0.98 * uniform g
        let q = 0.01 + 0.48 * uniform g
        let r = 0.01 + 0.48 * uniform g
        let s = 0.01 + 0.98 * uniform g
        let length = between g 1 12
        let states = [ "not ready"; "ready"; "bought" ]

        let moves =
            ok (
                Chain.ofMoves
                    states
                    [ { From = "not ready"
                        To = "ready"
                        Probability = 1.0 }
                      { From = "ready"
                        To = "not ready"
                        Probability = r / (q + r) }
                      { From = "ready"
                        To = "bought"
                        Probability = q / (q + r) }
                      { From = "bought"
                        To = "not ready"
                        Probability = 1.0 } ]
            )

        let sharesWith (bought: Stay) =
            ok (
                SemiMarkov.stationary (
                    ok (SemiMarkov.ofChain moves [ ok (Stay.geometric p); ok (Stay.geometric (q + r)); bought ])
                )
            )

        let fixedStay =
            ok (Stay.ofPeriods (List.init (length + 1) (fun k -> if k = length then 1.0 else 0.0)))

        let l = float length
        let d = q + r + p + p * q * l
        let closedForm = [ (q + r) / d; p / d; p * q * l / d ]

        let markov =
            ok (
                Chain.ofMoves
                    states
                    [ { From = "not ready"
                        To = "not ready"
                        Probability = 1.0 - p }
                      { From = "not ready"
                        To = "ready"
                        Probability = p }
                      { From = "ready"
                        To = "not ready"
                        Probability = r }
                      { From = "ready"
                        To = "ready"
                        Probability = 1.0 - q - r }
                      { From = "ready"
                        To = "bought"
                        Probability = q }
                      { From = "bought"
                        To = "not ready"
                        Probability = 1.0 - s }
                      { From = "bought"
                        To = "bought"
                        Probability = s } ]
            )

        let bound = 1.0 / 281474976710656.0
        let within (a: float list) (b: float list) = List.forall2 (close bound) a b

        firstFailure
            [ "the long-run shares are the closed forms", within (sharesWith fixedStay) closedForm
              "a geometric stay of the same mean gives the same shares",
              within (sharesWith (ok (Stay.geometric (1.0 / l)))) closedForm
              "a geometric stay at 1 − s gives the Markov cycle's shares",
              within (sharesWith (ok (Stay.geometric (1.0 - s)))) (ok (Chain.stationary markov)) ]

    /// A renewal process. Over a stay of at most ten periods with a chance at one and at two (so aperiodic),
    /// after 400 periods the expected events from a fresh start exceed the steady state's (`t / mean`) by
    /// `E[X(X − 1)] / (2 mean²) − 1 + 1 / mean` within `2⁻²⁶`, and never fall; the time to the next event from
    /// a fresh start is the stay, bit for bit, and in the steady state a distribution within `4 (l + 1) u`.
    /// A geometric stay is memoryless: its time to the next event is the same fresh and steady within `4 u`
    /// relatively, and its expected events by period `t` within `4 (t + 1) u`.
    let private renewalIdentities (g: Rng.Stream) =
        let l = between g 2 10

        let pr =
            normalise (
                Array.init (l + 1) (fun k ->
                    if k = 0 then 0.0
                    elif k <= 2 || uniform g < 0.5 then 0.5 + uniform g
                    else 0.0)
            )

        let stay = ok (Stay.ofPeriods (List.ofArray pr))
        let mean = Stay.mean stay
        let mutable factorial = 0.0

        for k in 0..l do
            factorial <- factorial + float k * float (k - 1) * pr[k]

        let constant = factorial / (2.0 * mean * mean) - 1.0 + 1.0 / mean
        let horizon = 400

        let fresh =
            ok (Renewal.expectedEvents RenewalStart.Fresh stay horizon) |> List.toArray

        let steady =
            ok (Renewal.expectedEvents RenewalStart.Steady stay horizon) |> List.toArray

        let next = ok (Renewal.timeToNext RenewalStart.Steady stay l)
        let geometric = ok (Stay.geometric (0.05 + 0.95 * uniform g))

        let geometricNext (start: RenewalStart) =
            ok (Renewal.timeToNext start geometric 50)

        let geometricEvents (start: RenewalStart) =
            ok (Renewal.expectedEvents start geometric 50)

        firstFailure
            [ "the fresh start's expected events approach the steady state's plus the constant",
              near (1.0 / 67108864.0) (fresh[horizon] - steady[horizon]) constant
              "the expected events never fall", Array.pairwise fresh |> Array.forall (fun (a, b) -> b >= a)
              "the fresh start's time to the next event is the stay",
              (ok (Renewal.timeToNext RenewalStart.Fresh stay l) |> List.map bits) = (List.ofArray pr |> List.map bits)
              "the steady state's time to the next event is a distribution",
              List.forall (fun v -> v >= 0.0) next
              && near (4.0 * float (l + 1) * u) (List.fold (+) 0.0 next) 1.0
              "a geometric stay's time to the next event is the same fresh and steady",
              List.forall2
                  (fun a b -> (a = 0.0 && b = 0.0) || close (4.0 * u) a b)
                  (geometricNext RenewalStart.Fresh)
                  (geometricNext RenewalStart.Steady)
              "a geometric stay's expected events are the same fresh and steady",
              List.zip (geometricEvents RenewalStart.Fresh) (geometricEvents RenewalStart.Steady)
              |> List.mapi (fun t (a, b) -> (a = 0.0 && b = 0.0) || close (4.0 * float (t + 1) * u) a b)
              |> List.forall id ]

    /// The Monte Carlo law, run once whatever the count: the consumer cycle at `p = 0.3`, `q = 0.4`,
    /// `r = 0.1`, `s = 0.2`, simulated for `100 000` periods from not ready on stream `0` of each of the seeds
    /// `1` to `4`; the share of the path in each state is the long-run share within `0.01`. The bound is
    /// over five times the asymptotic standard deviation of every share at that length (`D1000002.1`).
    let monteCarloSeeds: int64 list = [ 1L; 2L; 3L; 4L ]

    let private simulatedSharesAreLongRun () : Result<unit, string> =
        let states = [ "not ready"; "ready"; "bought" ]

        let chain =
            ok (
                Chain.ofMoves
                    states
                    [ { From = "not ready"
                        To = "not ready"
                        Probability = 0.7 }
                      { From = "not ready"
                        To = "ready"
                        Probability = 0.3 }
                      { From = "ready"
                        To = "not ready"
                        Probability = 0.1 }
                      { From = "ready"
                        To = "ready"
                        Probability = 0.5 }
                      { From = "ready"
                        To = "bought"
                        Probability = 0.4 }
                      { From = "bought"
                        To = "not ready"
                        Probability = 0.8 }
                      { From = "bought"
                        To = "bought"
                        Probability = 0.2 } ]
            )

        let pi = ok (Chain.stationary chain)
        let periods = 100000

        monteCarloSeeds
        |> List.tryPick (fun seed ->
            let path = ok (Chain.simulate chain "not ready" periods seed 0) |> List.tail

            states
            |> List.mapi (fun k s ->
                let share = float (path |> List.filter ((=) s) |> List.length) / float periods

                let gap =
                    if share > List.item k pi then
                        share - List.item k pi
                    else
                        List.item k pi - share

                if gap <= 0.01 then
                    None
                else
                    Some(sprintf "seed %d: the share of %s is %s" seed s (string share)))
            |> List.tryPick id)
        |> function
            | None -> Ok()
            | Some why -> Error why

    // ---- compute#11 (D1000011.1): the Sobol and Halton sequences ------------------------------------

    /// `2³⁰`, the scale of a Sobol coordinate.
    let private sobolScale: float = 1073741824.0

    /// A Sobol coordinate as its integer, exactly: every coordinate is a multiple of `2⁻³⁰`.
    let private sobolInteger (index: int) (dimension: int) : int =
        int (SequenceKernels.sobolCoordinate index dimension * sobolScale)

    /// The magnitude of `x`, written out: the package reaches no host mathematics call.
    let private magnitude (x: float) : float = if x < 0.0 then -x else x

    /// `a × b` as the double nearest it and the exact error of that rounding (Dekker's product over
    /// Veltkamp's split): additions and multiplications only, so the same on every host.
    let private twoProduct (a: float) (b: float) : float * float =
        let split (x: float) =
            let c = 134217729.0 * x
            let hi = c - (c - x)
            hi, x - hi

        let p = a * b
        let ah, al = split a
        let bh, bl = split b
        p, ((ah * bh - p) + ah * bl + al * bh) + al * bl

    /// `y × denominator − numerator` for a `y` within a few units of `numerator / denominator`: the product's
    /// rounding error is exact, and so is the difference of its head and the numerator (Sterbenz).
    let private residual (numerator: float) (denominator: float) (y: float) : float =
        let p, e = twoProduct y denominator
        (p - numerator) + e

    /// The exact radical inverse of `index` in prime `p`, as its integer numerator and denominator in binary64:
    /// the definition, written here apart from the kernel.
    let private reflected (index: int) (p: int) : float * float =
        let mutable i = index
        let mutable numerator = 0.0
        let mutable denominator = 1.0

        while i > 0 do
            numerator <- numerator * float p + float (i % p)
            denominator <- denominator * float p
            i <- i / p

        numerator, denominator

    /// Every coordinate is exact arithmetic's, checked first at the last allowed index and then at a drawn one,
    /// in a drawn dimension: a Sobol coordinate is a whole multiple of `2⁻³⁰` in `[0, 1)`, and a Halton
    /// coordinate is the double nearest its exact radical inverse, nearer than the doubles on either side of
    /// it (each distance formed exactly by Dekker's product), so it is rounded once and correctly.
    let private coordinatesAreExact (g: Rng.Stream) =
        let d = between g 0 (SequenceKernels.HighestDimension - 1)
        let p = SequenceKernels.primes[d]
        let sobolIndex = between g 0 SequenceKernels.HighestSobolIndex
        // `between` forms `hi − lo + 1`, so the draw stops one short of the largest int.
        let haltonIndex = between g 0 (System.Int32.MaxValue - 1)

        let sobolExact (index: int) =
            let x = SequenceKernels.sobolCoordinate index d
            let scaled = x * sobolScale
            x >= 0.0 && x < 1.0 && scaled = float (int scaled)

        let haltonExact (index: int) =
            let x = SequenceKernels.haltonCoordinate index d
            let numerator, denominator = reflected index p

            if numerator = 0.0 then
                x = 0.0
            else
                // The power of two at or below `x`, and the spacing of doubles there.
                let mutable binade = 1.0

                while binade > x do
                    binade <- binade * 0.5

                let spacing = binade * (1.0 / 4503599627370496.0)
                let below = if x = binade then x - spacing * 0.5 else x - spacing
                let above = x + spacing
                let at = magnitude (residual numerator denominator x)

                at <= magnitude (residual numerator denominator below)
                && at <= magnitude (residual numerator denominator above)

        firstFailure
            [ "the Sobol coordinate at the last allowed index is a multiple of 2^-30",
              sobolExact SequenceKernels.HighestSobolIndex
              "the Halton coordinate at the last allowed index is its radical inverse rounded once",
              haltonExact System.Int32.MaxValue
              "a drawn Sobol coordinate is a multiple of 2^-30", sobolExact sobolIndex
              "a drawn Halton coordinate is its radical inverse rounded once", haltonExact haltonIndex ]
        |> Option.map (fun why ->
            sprintf "dimension %d (prime %d), indices %d and %d: %s" (d + 1) p sobolIndex haltonIndex why)

    /// Every aligned block of `2^m` Sobol points, `m` from 0 to 10 and the block anywhere in the index range,
    /// puts exactly one point in each interval `[j 2⁻ᵐ, (j + 1) 2⁻ᵐ)` of each of four drawn dimensions, and each
    /// coordinate is a multiple of `2⁻³⁰` in `[0, 1)`.
    let private sobolBlocksFill (g: Rng.Stream) =
        let m = between g 0 10
        let size = 1 <<< m
        // Each bound is drawn before its loop: Fable re-reads a loop's bound at every pass.
        let blocks = 1 <<< (SequenceKernels.SobolBits - m)
        let block = between g 0 (blocks - 1)

        let dimensions =
            List.init 4 (fun _ -> between g 0 (SequenceKernels.HighestDimension - 1))

        dimensions
        |> List.tryPick (fun d ->
            let seen = Array.create size false
            let mutable why = None

            for j in 0 .. size - 1 do
                let index = block * size + j
                let x = SequenceKernels.sobolCoordinate index d

                if not (x >= 0.0 && x < 1.0) then
                    why <- Some(sprintf "index %d, dimension %d: %s is outside [0, 1)" index (d + 1) (string x))
                elif float (int (x * sobolScale)) <> x * sobolScale then
                    why <-
                        Some(sprintf "index %d, dimension %d: %s is not a multiple of 2^-30" index (d + 1) (string x))
                else
                    let cell = int (x * float size)

                    if seen[cell] then
                        why <-
                            Some(
                                sprintf
                                    "block %d of %d points, dimension %d: interval %d holds two points"
                                    block
                                    size
                                    (d + 1)
                                    cell
                            )
                    else
                        seen[cell] <- true

            why)

    /// A Sobol point read by index is the sequential construction's: stepping from index `i` to `i + 1`
    /// changes each coordinate by the direction number at the lowest zero bit of `i` (Antonov and Saleev's
    /// Gray-code step, as Joe and Kuo's program and the reference take it). The index is drawn over the whole
    /// range, so the last step reaches `2³⁰ − 1`.
    let private sobolStepsAreGrayCode (g: Rng.Stream) =
        let i = between g 0 (SequenceKernels.HighestSobolIndex - 1)
        let d = between g 0 (SequenceKernels.HighestDimension - 1)
        let mutable c = 0

        while (i >>> c) &&& 1 = 1 do
            c <- c + 1

        let stepped = sobolInteger i d ^^^ SequenceKernels.sobolDirections[d][c]

        if stepped = sobolInteger (i + 1) d then
            None
        else
            Some(sprintf "index %d to %d, dimension %d: the step is not the direction number %d" i (i + 1) (d + 1) c)

    /// Every aligned block of `p^m` Halton points, in a drawn dimension of prime `p` (`p^m` at most 8192, and
    /// one digit for a prime above it), puts exactly one point in each interval between the doubles nearest
    /// `j / p^m` and `(j + 1) / p^m`. Rounding is monotone, and an exact coordinate that does not sit on a
    /// boundary is at least `2⁻⁴⁴` from it (both are fractions over at most `p · 2³¹`), far more than a rounding,
    /// so the rounded points fill the rounded intervals exactly as the exact points fill the exact ones.
    let private haltonBlocksFill (g: Rng.Stream) =
        let d = between g 0 (SequenceKernels.HighestDimension - 1)
        let p = SequenceKernels.primes[d]
        let mutable most = 1
        let mutable power = p

        while power * p <= 8192 do
            power <- power * p
            most <- most + 1

        let m = between g 1 most
        let mutable size = 1

        for _ in 1..m do
            size <- size * p

        let blocks = System.Int32.MaxValue / size
        let block = between g 0 (blocks - 1)
        let boundary (j: int) = float j / float size
        let seen = Array.create size false
        let mutable why = None

        for j in 0 .. size - 1 do
            let index = block * size + j
            let x = SequenceKernels.haltonCoordinate index d
            let mutable cell = int (x * float size)

            if cell >= size then
                cell <- size - 1

            while cell > 0 && x < boundary cell do
                cell <- cell - 1

            while cell + 1 < size && x >= boundary (cell + 1) do
                cell <- cell + 1

            if seen[cell] then
                why <- Some(sprintf "block %d of %d points, prime %d: interval %d holds two points" block size p cell)
            else
                seen[cell] <- true

        why

    /// Every refusal of a point is reached by name, the index first; an answered point has its dimensions,
    /// and index zero is the origin in every dimension.
    let private sequencesRefuseByName (g: Rng.Stream) =
        let good = between g 1 SequenceKernels.HighestDimension
        let index = between g 0 SequenceKernels.HighestSobolIndex
        let negative = -(between g 1 1000000)
        let beyond = SequenceKernels.HighestSobolIndex + between g 1 1000000
        let few = -(between g 0 1000)
        let many = SequenceKernels.HighestDimension + between g 1 1000000
        let highest = SequenceKernels.HighestDimension

        let length r =
            match r with
            | Ok(xs: float list) -> xs.Length
            | Error _ -> -1

        firstFailure
            [ "a negative index is refused, before the dimensions",
              Sobol.point negative many = Error(SequenceError.NegativeIndex negative)
              && Halton.point negative few = Error(SequenceError.NegativeIndex negative)
              "a Sobol index beyond 2^30 - 1 is refused, naming the highest",
              Sobol.point beyond good = Error(SequenceError.IndexBeyondLimit(beyond, SequenceKernels.HighestSobolIndex))
              "the highest Sobol index is answered", length (Sobol.point SequenceKernels.HighestSobolIndex good) = good
              "the highest Sobol index is the Gray-code step from the one before it in every dimension asked",
              List.init good (fun d ->
                  let last = SequenceKernels.HighestSobolIndex
                  // The index before the last ends in twenty-nine ones and a zero: its lowest zero bit is bit 0.
                  (sobolInteger (last - 1) d ^^^ SequenceKernels.sobolDirections[d][0]) = sobolInteger last d)
              |> List.forall id
              "the highest Halton index is answered", length (Halton.point System.Int32.MaxValue good) = good
              "fewer than one dimension is refused",
              Sobol.point index few = Error(SequenceError.NoDimensions few)
              && Halton.point index few = Error(SequenceError.NoDimensions few)
              "more dimensions than the table holds are refused, naming the highest",
              Sobol.point index many = Error(SequenceError.DimensionsBeyondTable(many, highest))
              && Halton.point index many = Error(SequenceError.DimensionsBeyondTable(many, highest))
              "an answered point has its dimensions",
              length (Sobol.point index good) = good
              && length (Halton.point beyond good) = good
              "index zero is the origin",
              Sobol.point 0 good = Ok(List.replicate good 0.0)
              && Halton.point 0 good = Ok(List.replicate good 0.0) ]

    /// The laws, by name, each run at `count` iterations drawn from `seed`; the Monte Carlo law runs once.
    let laws (seed: int) (count: int) : (string * Result<unit, string>) list =
        [ "each estimated probability is its count over its row's total, and a state with no move out is refused",
          estimation
          "every refusal of a table is reached by name", tablesAreRefusedByName
          "the distribution after n periods is n products and stays a distribution", distributionsStayDistributions
          "the long-run shares balance every state's flows over probabilities spanning thirty orders of magnitude",
          sharesBalance
          "two closed classes are refused by name, and a transient state's share is zero", closedClassesDecide
          "the consumer cycle's long-run shares and expected times to the next purchase are their closed forms",
          consumerCycle
          "the absorbing answers keep their identities and the gambler's ruin its closed forms", absorbingIdentities
          "a return time is the reciprocal of its share, and a passage time is one period plus the next",
          passageTimesKeepTheirIdentities
          "a seed and a stream replay a path that reads one uniform a period", pathsReplay
          // compute#3 (D1000003.1).
          "every refusal of a stay, a process and a question put to one is reached by name", staysAreRefusedByName
          "with stays of one period the process is the chain, bit for bit", unitStaysAreTheChain
          "geometric stays reproduce the Markov chain", geometricStaysAreTheChain
          "two processes with the same moves and the same mean stays have the same long-run shares",
          sharesDependOnlyOnMeans
          "where the process is aperiodic its shares over time approach the long-run shares",
          sharesOverTimeApproachTheLongRun
          "the consumer cycle with a fixed stay just bought answers its closed forms", consumerCycleWithAFixedStay
          "a renewal process approaches its steady state, and a geometric stay is memoryless", renewalIdentities
          // compute#11 (D1000011.1), the reviewer's three first: the last allowed index and every refusal, exact
          // arithmetic, and the one-dimensional projections for repeats.
          "every refusal of a quasi-random point is reached by name, the last allowed index is answered, and index zero is the origin",
          sequencesRefuseByName
          "every Sobol coordinate is a multiple of 2^-30 and every Halton coordinate its radical inverse rounded once",
          coordinatesAreExact
          "every aligned block of 2^m Sobol points fills each interval of width 2^-m once in each dimension",
          sobolBlocksFill
          "every aligned block of p^m Halton points fills each interval of width p^-m once in its dimension",
          haltonBlocksFill
          "a Sobol point read by index is the Gray-code step from the point before it", sobolStepsAreGrayCode ]
        |> List.map (fun (name, body) -> name, law seed count body)
        |> fun drawn ->
            drawn
            @ [ "the simulated shares are the long-run shares within the Monte Carlo bound for the stated seeds",
                simulatedSharesAreLongRun () ]
