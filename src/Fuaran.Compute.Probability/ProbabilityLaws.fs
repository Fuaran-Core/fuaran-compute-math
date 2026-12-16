namespace Fuaran.Compute.Probability

open Fuaran.Compute.Elementary
open Fuaran.Compute.LinearAlgebra

/// The laws the chains are held to, on whichever host runs them (compute#2, `D1000002.1`): estimation is a
/// count over its row's total, every refusal is reached by name, the distribution after a number of periods
/// stays a distribution, the long-run shares balance the flows in and out of every state over probabilities
/// spanning thirty orders of magnitude, a chain with two closed classes is refused, the consumer cycle
/// answers its closed forms, the absorbing answers and the passage times keep their identities, and a seed
/// replays a path whose shares are the long-run shares.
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
          "a seed and a stream replay a path that reads one uniform a period", pathsReplay ]
        |> List.map (fun (name, body) -> name, law seed count body)
        |> fun drawn ->
            drawn
            @ [ "the simulated shares are the long-run shares within the Monte Carlo bound for the stated seeds",
                simulatedSharesAreLongRun () ]
