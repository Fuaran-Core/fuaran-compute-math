namespace Fuaran.Compute.Probability

open Fuaran.Compute.Elementary
open Fuaran.Compute.LinearAlgebra

// ============================================================================
//  compute#2 — discrete-time Markov chains (docs/decisions/D1000002.1.md).
//
//  A chain is data: a table of moves between named states with their
//  probabilities, in an order of states the caller states. Every answer that is
//  a linear system — the long-run shares, the absorbing answers, the expected
//  time to reach a state — is found by eliminating one state at a time with
//  additions, multiplications and divisions of non-negative numbers and no
//  subtraction (Grassmann, Taksar and Heyman, 1985): a state's own chance of
//  staying is never read, only the moves out of it. Every sum runs from +0.0 in
//  the order the chain's states are stated, so a chain answers the same bits on
//  every host.
//
//  FSharp.Core, Elementary (the generator) and LinearAlgebra (the matrix);
//  Fable-clean, no host mathematics call.
// ============================================================================

/// One row of the data a chain is read from: a move from one state to another and its probability. A pair
/// of states the table does not list has probability zero.
type Move =
    { From: string
      To: string
      Probability: float }

/// One row of counted data: the number of moves observed from one state to another.
type Tally =
    { From: string; To: string; Count: int }

/// Why a chain, a stay or a process built from them, or a question put to one, was refused. Nothing in this
/// package throws on data: an operation that can fail answers one of these.
[<RequireQualifiedAccess>]
type ChainError =
    /// The order of states is empty.
    | NoStates
    /// A state is named twice in the order of states; the state.
    | DuplicateState of state: string
    /// A row of the table, a start or a target names a state the order does not hold; the state.
    | UnknownState of state: string
    /// The table holds two rows for one move; the move's states.
    | DuplicateMove of source: string * target: string
    /// A count is negative; the move and the count.
    | NegativeCount of source: string * target: string * count: int
    /// A state has no counted move out, so its row of probabilities cannot be estimated; the state.
    | NoMovesOut of state: string
    /// A probability is a NaN or an infinity; the move.
    | NotFinite of source: string * target: string
    /// A probability is negative; the move and the probability.
    | NegativeProbability of source: string * target: string * probability: float
    /// A state's probabilities do not sum to one within the ruled bound, `n · 2⁻⁵²` for `n` states; the
    /// state and the sum.
    | RowSum of state: string * sum: float
    /// A start distribution does not hold one share per state; the number of states and of shares.
    | StartLength of states: int * entries: int
    /// A start share is negative, a NaN or an infinity; the state and the share.
    | InvalidStart of state: string * share: float
    /// The start shares do not sum to one within the ruled bound; the sum.
    | StartSum of sum: float
    /// A number of periods is negative; the number.
    | NegativePeriods of periods: int
    /// A generator stream index is negative; the index.
    | NegativeStream of stream: int
    /// The chain has more than one closed class, so it has no single long-run share; the classes, each in
    /// the order of states, in the order of their first states.
    | MultipleClosedClasses of classes: string list list
    /// No state of the chain is absorbing: none has every move out of it at zero.
    | NoAbsorbingState
    /// From this state the target (an absorbing state, or the state whose passage time is asked) cannot be
    /// reached by any sequence of moves; the state.
    | Unreachable of state: string
    /// A probability of a stay is negative, a NaN or an infinity; the stay's length in periods and the
    /// probability (compute#3).
    | InvalidStay of period: int * probability: float
    /// A stay has a probability above zero at zero periods: a stay lasts at least one period; the
    /// probability.
    | ZeroStay of probability: float
    /// A stay's probabilities do not sum to one within the ruled bound, `k · 2⁻⁵²` for `k` listed periods;
    /// the sum.
    | StaySum of sum: float
    /// A geometric stay's chance of leaving each period is a NaN, negative or above one; the chance.
    | InvalidLeave of leave: float
    /// A stay's mean is not finite: a geometric stay whose chance of leaving is zero never ends, and one whose
    /// chance is at most `2⁻¹⁰²⁴` has a mean, one over it, beyond the largest double.
    | InfiniteMean
    /// A process is not given one stay per state of its chain; the number of states and of stays.
    | StayCount of states: int * stays: int

/// A checked chain: its states in their stated order and its transition probabilities, every row
/// summing to one within `n · 2⁻⁵²`, no entry negative or non-finite. Built only by `Chain.ofMoves` and
/// `Chain.estimate`.
[<Sealed>]
type Chain internal (states: string list, names: string[], p: float[], matrix: Matrix) =
    /// The states, in their stated order.
    member internal _.States: string list = states
    /// The states as an array, indexed as the rows are.
    member internal _.Names: string[] = names
    /// The transition probabilities, row-major: the move from state `i` to state `j` at `i * n + j`.
    member internal _.P: float[] = p
    /// The same probabilities as a matrix, rows the states moved from.
    member internal _.Matrix: Matrix = matrix
    /// The number of states.
    member internal _.Size: int = names.Length

/// What an absorbing chain answers: its transient and its absorbing states, each in the stated order, the
/// expected number of visits to each transient state from each, the probability of ending in each absorbing
/// state from each transient one, and the expected number of steps before absorption from each.
type Absorption =
    {
        /// The states that are not absorbing, in the stated order: the rows of every answer.
        Transient: string list
        /// The absorbing states (every move out of each at zero), in the stated order.
        Absorbing: string list
        /// Transient by transient: the expected number of periods spent in the column's state, starting in
        /// the row's, counting the start.
        ExpectedVisits: Matrix
        /// Transient by absorbing: the probability that a chain started in the row's state is absorbed in
        /// the column's.
        Probabilities: Matrix
        /// The expected number of periods before absorption, from each transient state.
        ExpectedSteps: float list
    }

/// The internal kernels: the ruled bound, reachability and the elimination.
module internal ChainKernels =

    /// `2⁻⁵²`.
    let epsilon: float = 1.0 / 4503599627370496.0

    /// Whether a sum of `n` shares is one within the ruled bound `n · 2⁻⁵²`: twice the worst rounding of
    /// `n` decimal shares that sum to one, read into binary and summed in order.
    let sumsToOne (n: int) (sum: float) : bool =
        let bound = float n * epsilon
        sum >= 1.0 - bound && sum <= 1.0 + bound

    /// The states of a non-empty, repeat-free order, or the first refusal.
    let checkStates (states: string list) : Result<string[] * Map<string, int>, ChainError> =
        match states with
        | [] -> Error ChainError.NoStates
        | _ ->
            let names = List.toArray states

            let rec index (i: int) (seen: Map<string, int>) =
                if i >= names.Length then
                    Ok(names, seen)
                elif seen.ContainsKey names[i] then
                    Error(ChainError.DuplicateState names[i])
                else
                    index (i + 1) (seen.Add(names[i], i))

            index 0 Map.empty

    /// The cell of each row of a table, or the first refusal: an unknown state, then a repeated move.
    let cells (index: Map<string, int>) (rows: (string * string) list) : Result<(int * int) list, ChainError> =
        let n = index.Count
        let seen = Array.create (n * n) false

        let rec go (rows: (string * string) list) (acc: (int * int) list) =
            match rows with
            | [] -> Ok(List.rev acc)
            | (source, target) :: rest ->
                match index.TryFind source, index.TryFind target with
                | None, _ -> Error(ChainError.UnknownState source)
                | _, None -> Error(ChainError.UnknownState target)
                | Some i, Some j ->
                    if seen[i * n + j] then
                        Error(ChainError.DuplicateMove(source, target))
                    else
                        seen[i * n + j] <- true
                        go rest ((i, j) :: acc)

        go rows []

    /// The chain over checked states and a row-major table, or the first row that does not sum to one.
    let build (names: string[]) (p: float[]) : Result<Chain, ChainError> =
        let n = names.Length

        let rec rows (i: int) =
            if i >= n then
                Ok(Chain(List.ofArray names, names, p, Matrix.init n n (fun r c -> p[r * n + c])))
            else
                let mutable sum = 0.0

                for j in 0 .. n - 1 do
                    sum <- sum + p[i * n + j]

                if sumsToOne n sum then
                    rows (i + 1)
                else
                    Error(ChainError.RowSum(names[i], sum))

        rows 0

    /// `reach[i * n + j]`: whether some sequence of moves of positive probability leads from `i` to `j`
    /// (every state reaches itself).
    let reach (chain: Chain) : bool[] =
        let n = chain.Size
        let p = chain.P
        let r = Array.create (n * n) false

        for s in 0 .. n - 1 do
            let queue = Array.zeroCreate<int> n
            let mutable head = 0
            let mutable tail = 1
            queue[0] <- s
            r[s * n + s] <- true

            while head < tail do
                let i = queue[head]
                head <- head + 1

                for j in 0 .. n - 1 do
                    if p[i * n + j] > 0.0 && not r[s * n + j] then
                        r[s * n + j] <- true
                        queue[tail] <- j
                        tail <- tail + 1

        r

    /// The closed classes, each a list of state indices ascending, in the order of their first states.
    let closedClasses (chain: Chain) : int list list =
        let n = chain.Size
        let r = reach chain

        [ for i in 0 .. n - 1 do
              let members =
                  [ for j in 0 .. n - 1 do
                        if r[i * n + j] && r[j * n + i] then
                            yield j ]
              // The class is listed at its first member, and is closed when nothing it reaches is outside it.
              if List.head members = i then
                  let closed =
                      members
                      |> List.forall (fun m -> List.forall (fun j -> not r[m * n + j] || r[j * n + m]) [ 0 .. n - 1 ])

                  if closed then
                      yield members ]

    /// The long-run shares of a closed class (its state indices, ascending) by Grassmann, Taksar and
    /// Heyman's elimination: the last state is eliminated first, a state's moves out to the states left
    /// are summed in their order, and the shares are formed back from the first state and divided once
    /// by their total.
    let gth (chain: Chain) (members: int[]) : float[] =
        let n = chain.Size
        let c = members.Length
        let a = Array.zeroCreate<float> (c * c)

        for x in 0 .. c - 1 do
            for y in 0 .. c - 1 do
                if x <> y then
                    a[x * c + y] <- chain.P[members[x] * n + members[y]]

        for k in c - 1 .. -1 .. 1 do
            let mutable s = 0.0

            for j in 0 .. k - 1 do
                s <- s + a[k * c + j]

            for i in 0 .. k - 1 do
                a[i * c + k] <- a[i * c + k] / s

            for i in 0 .. k - 1 do
                let f = a[i * c + k]

                if f <> 0.0 then
                    for j in 0 .. k - 1 do
                        if j <> i then
                            a[i * c + j] <- a[i * c + j] + f * a[k * c + j]

        let x = Array.zeroCreate<float> c
        x[0] <- 1.0

        for j in 1 .. c - 1 do
            let mutable v = 0.0

            for i in 0 .. j - 1 do
                v <- v + x[i] * a[i * c + j]

            x[j] <- v

        let mutable total = 0.0

        for j in 0 .. c - 1 do
            total <- total + x[j]

        Array.map (fun v -> v / total) x

    /// The elimination for an absorbing problem: `m` transient states whose moves among themselves are
    /// `q` (`m` by `m`, row-major, its diagonal never read), whose moves into the exits are `r` (`m` by
    /// `e`), and right-hand sides `rhs` (`m` by `w`). Solves `(I − Q) x = rhs` and `(I − Q) b = r` with no
    /// subtraction: the last transient state is eliminated first, each pivot is its row's moves out to the
    /// states left (the transient ones in order, then the exits in order), and the solutions are formed
    /// back from the first state. Answers `(x, b)`, row-major. Every transient state must reach an exit.
    let eliminate (m: int) (q: float[]) (e: int) (r: float[]) (w: int) (rhs: float[]) : float[] * float[] =
        let d = Array.zeroCreate<float> m

        for k in m - 1 .. -1 .. 0 do
            let mutable s = 0.0

            for j in 0 .. k - 1 do
                s <- s + q[k * m + j]

            for x in 0 .. e - 1 do
                s <- s + r[k * e + x]

            d[k] <- s

            for i in 0 .. k - 1 do
                let f = q[i * m + k] / s

                if f <> 0.0 then
                    for j in 0 .. k - 1 do
                        if j <> i then
                            q[i * m + j] <- q[i * m + j] + f * q[k * m + j]

                    for x in 0 .. e - 1 do
                        r[i * e + x] <- r[i * e + x] + f * r[k * e + x]

                    for y in 0 .. w - 1 do
                        rhs[i * w + y] <- rhs[i * w + y] + f * rhs[k * w + y]

        let solve (width: int) (b: float[]) =
            let out = Array.zeroCreate<float> (m * width)

            for k in 0 .. m - 1 do
                for y in 0 .. width - 1 do
                    let mutable v = b[k * width + y]

                    for j in 0 .. k - 1 do
                        v <- v + q[k * m + j] * out[j * width + y]

                    out[k * width + y] <- v / d[k]

            out

        solve w rhs, solve e r

    /// The transient-by-transient and transient-by-exit blocks of a chain, for the transient and exit
    /// state indices given (each ascending).
    let blocks (chain: Chain) (transient: int[]) (exits: int[]) : float[] * float[] =
        let n = chain.Size
        let m = transient.Length
        let e = exits.Length
        let q = Array.zeroCreate<float> (m * m)
        let r = Array.zeroCreate<float> (m * e)

        for i in 0 .. m - 1 do
            for j in 0 .. m - 1 do
                if i <> j then
                    q[i * m + j] <- chain.P[transient[i] * n + transient[j]]

            for x in 0 .. e - 1 do
                r[i * e + x] <- chain.P[transient[i] * n + exits[x]]

        q, r

    /// A start distribution, checked against a chain of `n` states with names `names`: one share per state,
    /// each finite and not negative, summing to one within `n · 2⁻⁵²`; a negative zero is read as `+0.0`.
    /// Refused as `StartLength`, `InvalidStart` for the first bad share, then `StartSum`.
    let checkStart (names: string[]) (start: float list) : Result<float[], ChainError> =
        let n = names.Length

        if List.length start <> n then
            Error(ChainError.StartLength(n, List.length start))
        else
            let pi = List.toArray start

            match Array.tryFindIndex (fun v -> System.Double.IsNaN v || System.Double.IsInfinity v || v < 0.0) pi with
            | Some i -> Error(ChainError.InvalidStart(names[i], pi[i]))
            | None ->
                let mutable sum = 0.0

                for v in pi do
                    sum <- sum + v

                if not (sumsToOne n sum) then
                    Error(ChainError.StartSum sum)
                else
                    Ok(Array.map (fun v -> if v = 0.0 then 0.0 else v) pi)

    /// The first state, in the stated order, among `from` that reaches none of `targets`.
    let firstUnreaching (chain: Chain) (from: int[]) (targets: int[]) : int option =
        let n = chain.Size
        let r = reach chain

        from
        |> Array.tryFind (fun i -> targets |> Array.forall (fun t -> not r[i * n + t]))

/// Discrete-time Markov chains: built from a table of moves or estimated from counted ones, and asked
/// for the distribution after a number of periods, the closed classes, the long-run shares, the absorbing
/// answers, the expected time to reach a state and a seeded path.
[<RequireQualifiedAccess>]
module Chain =

    /// The chain a table of moves describes, over `states` in their stated order; a pair the table does not
    /// list has probability zero. Refused, in this order, as `NoStates`, `DuplicateState`, `UnknownState` or
    /// `DuplicateMove` at the first row that has one, `NotFinite` or `NegativeProbability` at the first row
    /// that has one, then `RowSum` at the first state whose probabilities, summed in the stated order, are
    /// not one within `n · 2⁻⁵²`.
    let ofMoves (states: string list) (moves: Move list) : Result<Chain, ChainError> =
        match ChainKernels.checkStates states with
        | Error e -> Error e
        | Ok(names, index) ->
            let n = names.Length

            match ChainKernels.cells index (moves |> List.map (fun m -> m.From, m.To)) with
            | Error e -> Error e
            | Ok cells ->
                let p = Array.zeroCreate<float> (n * n)

                let rec fill (rows: (Move * (int * int)) list) =
                    match rows with
                    | [] -> ChainKernels.build names p
                    | (m, (i, j)) :: rest ->
                        let v = m.Probability

                        if System.Double.IsNaN v || System.Double.IsInfinity v then
                            Error(ChainError.NotFinite(m.From, m.To))
                        elif v < 0.0 then
                            Error(ChainError.NegativeProbability(m.From, m.To, v))
                        else
                            // A negative zero is read as zero.
                            p[i * n + j] <- (if v = 0.0 then 0.0 else v)
                            fill rest

                fill (List.zip moves cells)

    /// The chain estimated from counted moves over `states` in their stated order: each probability is its
    /// count divided by its row's total, the total summed in the stated order. Refused, in this order, as
    /// `NoStates`, `DuplicateState`, `UnknownState` or `DuplicateMove` at the first row that has one,
    /// `NegativeCount` at the first negative count, then `NoMovesOut` at the first state with no counted
    /// move out. A row it estimates sums to one within the bound `ofMoves` rules, by construction.
    let estimate (states: string list) (tallies: Tally list) : Result<Chain, ChainError> =
        match ChainKernels.checkStates states with
        | Error e -> Error e
        | Ok(names, index) ->
            let n = names.Length

            match ChainKernels.cells index (tallies |> List.map (fun t -> t.From, t.To)) with
            | Error e -> Error e
            | Ok cells ->
                match tallies |> List.tryFind (fun t -> t.Count < 0) with
                | Some t -> Error(ChainError.NegativeCount(t.From, t.To, t.Count))
                | None ->
                    let counts = Array.zeroCreate<float> (n * n)

                    for t, (i, j) in List.zip tallies cells do
                        counts[i * n + j] <- float t.Count

                    let totals =
                        Array.init n (fun i ->
                            let mutable s = 0.0

                            for j in 0 .. n - 1 do
                                s <- s + counts[i * n + j]

                            s)

                    match Array.tryFindIndex (fun t -> t = 0.0) totals with
                    | Some i -> Error(ChainError.NoMovesOut names[i])
                    | None -> ChainKernels.build names (Array.init (n * n) (fun c -> counts[c] / totals[c / n]))

    /// The states, in their stated order.
    let states (chain: Chain) : string list = chain.States

    /// The chain as a table: one move for every pair with a probability above zero, row by row in the stated
    /// order. `ofMoves` over the same states reads it back to the same chain, bit for bit.
    let moves (chain: Chain) : Move list =
        let n = chain.Size

        [ for i in 0 .. n - 1 do
              for j in 0 .. n - 1 do
                  let v = chain.P[i * n + j]

                  if v > 0.0 then
                      yield
                          { From = chain.Names[i]
                            To = chain.Names[j]
                            Probability = v } ]

    /// The transition probabilities as a matrix: the row is the state moved from, the column the state moved
    /// to, each in the stated order.
    let matrix (chain: Chain) : Matrix = chain.Matrix

    /// The distribution over the states after `periods` periods from `start`, one share per state in the
    /// stated order: `periods` products of the shares by the transition probabilities, each new share the sum
    /// over the states moved from, in the stated order, from `+0.0`. Refused as `NegativePeriods`, then
    /// `StartLength`, `InvalidStart` for the first negative or non-finite share, and `StartSum` when the
    /// shares do not sum to one within `n · 2⁻⁵²`.
    let distributionAfter (chain: Chain) (start: float list) (periods: int) : Result<float list, ChainError> =
        let n = chain.Size

        if periods < 0 then
            Error(ChainError.NegativePeriods periods)
        else
            match ChainKernels.checkStart chain.Names start with
            | Error e -> Error e
            | Ok pi ->
                let mutable cur = pi

                for _ in 1..periods do
                    let next = Array.zeroCreate<float> n

                    for j in 0 .. n - 1 do
                        let mutable v = 0.0

                        for i in 0 .. n - 1 do
                            v <- v + cur[i] * chain.P[i * n + j]

                        next[j] <- v

                    cur <- next

                Ok(List.ofArray cur)

    /// The closed classes: each set of states that reach one another and lead nowhere else, its states in
    /// the stated order, the classes in the order of their first states. Every chain has at least one.
    let closedClasses (chain: Chain) : string list list =
        ChainKernels.closedClasses chain
        |> List.map (List.map (fun i -> chain.Names[i]))

    /// The long-run share of time in each state, in the stated order, by state elimination (Grassmann,
    /// Taksar and Heyman): the shares of the one closed class, and zero at every state outside it. A
    /// periodic chain is answered: its shares are the long-run fractions of time, which the distribution
    /// after `n` periods does not settle to. Refused as `MultipleClosedClasses`, naming them, when the chain
    /// has more than one closed class and so no single answer.
    let stationary (chain: Chain) : Result<float list, ChainError> =
        match ChainKernels.closedClasses chain with
        | [ members ] ->
            let shares = ChainKernels.gth chain (List.toArray members)
            let out = Array.zeroCreate<float> chain.Size
            members |> List.iteri (fun k i -> out[i] <- shares[k])
            Ok(List.ofArray out)
        | classes -> Error(ChainError.MultipleClosedClasses(classes |> List.map (List.map (fun i -> chain.Names[i]))))

    /// The absorbing answers: the transient and the absorbing states (a state is absorbing when every move
    /// out of it is zero), the expected visits to each transient state from each, the probability of
    /// absorption in each absorbing state, and the expected steps before absorption, all by the same
    /// elimination. Refused as `NoAbsorbingState`, and as `Unreachable` for the first transient state from
    /// which no absorbing state can be reached.
    let absorption (chain: Chain) : Result<Absorption, ChainError> =
        let n = chain.Size

        let isAbsorbing (i: int) =
            Seq.forall (fun j -> j = i || chain.P[i * n + j] = 0.0) (seq { 0 .. n - 1 })

        let absorbing =
            [| for i in 0 .. n - 1 do
                   if isAbsorbing i then
                       yield i |]

        let transient =
            [| for i in 0 .. n - 1 do
                   if not (isAbsorbing i) then
                       yield i |]

        if absorbing.Length = 0 then
            Error ChainError.NoAbsorbingState
        else
            match ChainKernels.firstUnreaching chain transient absorbing with
            | Some i -> Error(ChainError.Unreachable chain.Names[i])
            | None ->
                let m = transient.Length
                let e = absorbing.Length
                let q, r = ChainKernels.blocks chain transient absorbing
                // The right-hand sides: the identity (the expected visits), then a column of ones (the steps).
                let w = m + 1

                let rhs =
                    Array.init (m * w) (fun c ->
                        let row, col = c / w, c % w
                        if col = row || col = m then 1.0 else 0.0)

                let x, b = ChainKernels.eliminate m q e r w rhs

                let names (ix: int[]) =
                    ix |> Array.map (fun i -> chain.Names[i]) |> List.ofArray

                Ok
                    { Transient = names transient
                      Absorbing = names absorbing
                      ExpectedVisits = Matrix.init m m (fun i j -> x[i * w + j])
                      Probabilities = Matrix.init m e (fun i j -> b[i * e + j])
                      ExpectedSteps = List.init m (fun i -> x[i * w + m]) }

    /// The expected number of periods to reach `target` from each state, in the stated order; at the target
    /// itself, the expected number of periods to return to it (`1` plus the expected time to reach it from
    /// where its moves lead, summed in the stated order). By the same elimination, the target made the one
    /// exit. Refused as `UnknownState` for a target the chain does not hold, and as `Unreachable` for the
    /// first state from which the target cannot be reached.
    let passageTimes (chain: Chain) (target: string) : Result<float list, ChainError> =
        match Array.tryFindIndex (fun s -> s = target) chain.Names with
        | None -> Error(ChainError.UnknownState target)
        | Some t ->
            let n = chain.Size

            let others =
                [| for i in 0 .. n - 1 do
                       if i <> t then
                           yield i |]

            match ChainKernels.firstUnreaching chain others [| t |] with
            | Some i -> Error(ChainError.Unreachable chain.Names[i])
            | None ->
                let m = others.Length
                let q, r = ChainKernels.blocks chain others [| t |]
                let x, _ = ChainKernels.eliminate m q 1 r 1 (Array.create m 1.0)
                let times = Array.zeroCreate<float> n
                others |> Array.iteri (fun k i -> times[i] <- x[k])
                let mutable back = 1.0

                for k in 0 .. m - 1 do
                    back <- back + chain.P[t * n + others[k]] * x[k]

                times[t] <- back
                Ok(List.ofArray times)

    /// A path of `periods` periods from `start`: the start, then one state a period, `periods + 1` states.
    /// Each period reads one `Rng.uniform53` of stream `stream` of the generator seeded with `seed`, and moves
    /// to the first state, in the stated order, at which the running sum of the current state's probabilities
    /// exceeds it (to the last state with a probability above zero when rounding leaves the sum below the
    /// draw). The start reads no draw. Refused as `UnknownState`, `NegativePeriods` and `NegativeStream`.
    let simulate
        (chain: Chain)
        (start: string)
        (periods: int)
        (seed: int64)
        (stream: int)
        : Result<string list, ChainError> =
        match Array.tryFindIndex (fun s -> s = start) chain.Names with
        | None -> Error(ChainError.UnknownState start)
        | Some s0 ->
            if periods < 0 then
                Error(ChainError.NegativePeriods periods)
            elif stream < 0 then
                Error(ChainError.NegativeStream stream)
            else
                let n = chain.Size
                let g = Rng.ofSeed seed stream
                let path = Array.zeroCreate<int> (periods + 1)
                path[0] <- s0

                for t in 1..periods do
                    let i = path[t - 1]
                    let u = Rng.uniform53 g
                    let mutable cumulative = 0.0
                    let mutable chosen = -1
                    let mutable last = i

                    for j in 0 .. n - 1 do
                        let v = chain.P[i * n + j]

                        if v > 0.0 then
                            last <- j

                        if chosen < 0 then
                            cumulative <- cumulative + v

                            if u < cumulative then
                                chosen <- j

                    path[t] <- (if chosen < 0 then last else chosen)

                Ok(path |> Array.map (fun i -> chain.Names[i]) |> List.ofArray)
