namespace Fuaran.Compute.Queueing

open Fuaran.Compute.Distributions
open Fuaran.Compute.Probability

// ============================================================================
//  compute#4 — infinite-server queues and networks (docs/decisions/D1000004.1.md).
//
//  Systems in which nobody waits: every state has room for everyone. Consumers
//  arrive at constant rates, each stays a time of any distribution, and the
//  answer is the distribution of the number in each state, not only its mean.
//  One state (M/G/∞): the number present is Poisson with mean the arrival rate
//  times the mean stay. An open network: the numbers in the states are
//  independent Poissons, each state's arrival rate found from the external
//  rates and the moves by compute#2's elimination. A closed network of a fixed
//  population: the numbers are multinomial with the long-run shares, each
//  state's number binomial. In all three each stay is read only through its
//  mean, so the caller supplies means and no distribution.
//
//  FSharp.Core, Probability (the chain and its elimination) and Distributions
//  (the Poisson and the binomial); Fable-clean, no host mathematics call.
// ============================================================================

/// Why a question about a queue or a network has no answer, by name.
[<RequireQualifiedAccess>]
type QueueingError =
    /// An arrival rate is negative, a NaN or an infinity; the rate.
    | InvalidRate of rate: float
    /// A mean stay is negative, a NaN or an infinity; the mean.
    | InvalidMeanStay of meanStay: float
    /// The mean number present, the rate times the mean stay, is above `2²⁶` or beyond the largest double;
    /// the mean.
    | TooMany of mean: float
    /// The external arrival rates are not one per state of the chain; the counts.
    | ArrivalCount of states: int * arrivals: int
    /// The mean stays are not one per state of the chain; the counts.
    | StayCount of states: int * stays: int
    /// A state's external arrival rate is negative, a NaN or an infinity; the state and the rate.
    | InvalidArrival of state: string * rate: float
    /// A state's mean stay is negative, a NaN or an infinity; the state and the mean.
    | InvalidStay of state: string * meanStay: float
    /// An open network has sets of states that nobody who enters can leave, so no steady state: each such
    /// closed class, in the stated order, the classes in the order of their first states.
    | NoWayOut of classes: string list list
    /// A state's arrival rate, or the rate leaving through a way out, is beyond the largest double; the
    /// state.
    | RateOverflow of state: string
    /// A state consumers reach (one reachable by the chain's moves from a state with a positive external
    /// rate) would have its arrival rate formed from a quantity below the smallest normal double, so the rate
    /// would come back zero or with too few bits: its share of the consumers entering, the share of the
    /// network's flow passing outside, or its own share of that flow; the state.
    | RateUnderflow of state: string
    /// A state's mean number present is above `2²⁶` or beyond the largest double; the state and the mean.
    | StateTooMany of state: string * mean: float
    /// A closed network's chain has more than one closed class, so its long run depends on where the
    /// population starts; the classes.
    | MultipleClosedClasses of classes: string list list
    /// A closed network's population is negative; the population.
    | NegativePopulation of population: int
    /// The mean time of a circuit of a closed network, each state's share of visits times its mean stay
    /// summed in the stated order, is zero or below the smallest normal double, so the shares would be
    /// quotients of numbers with too few bits; the total.
    | TotalStay of total: float
    /// An occupancy does not give one number per state of the network; the counts.
    | OccupancyCount of states: int * entries: int

/// What an open network answers: its states and its ways out, each in the chain's stated order, the total
/// arrival rate at each state, the number present in each, and the rate leaving through each way out.
type OpenNetwork =
    {
        /// The states consumers stay in: every state of the chain that is not a way out, in the stated order.
        States: string list
        /// The total arrival rate at each state: its external rate plus the moves into it, a move from a
        /// state to itself counted as a new arrival.
        ArrivalRates: float list
        /// The number present in each state, independent of the others: Poisson with mean the arrival rate
        /// times the mean stay, or the point mass at zero (`Discrete.Bernoulli 0.0`) where that mean is zero,
        /// which the Poisson family does not admit.
        Present: Discrete list
        /// The ways out: the states with no move out and a mean stay of zero, in the stated order.
        Exits: string list
        /// The rate leaving through each way out. They sum to the total external arrival rate.
        Departures: float list
    }

/// A checked closed network: a fixed population circulating over a chain with one closed class, each
/// state's long-run share of the population, and the number in each state. Built only by
/// `ClosedNetwork.ofChain`.
[<Sealed>]
type ClosedNetwork internal (states: string list, population: int, shares: float[], present: Discrete list) =
    /// The states, in the chain's stated order.
    member _.States: string list = states
    /// The population.
    member _.Population: int = population
    /// The long-run share of the population in each state: the state's share of visits times its mean stay,
    /// over the total of those products.
    member _.Shares: float list = List.ofArray shares
    /// The number in each state: binomial over the population with the state's share.
    member _.Present: Discrete list = present
    /// The shares as an array, indexed as the states are.
    member internal _.ShareArray: float[] = shares

/// The internal kernels: the checks every question shares, and the ceiling on a mean number present.
module internal QueueingKernels =

    /// `2²⁶`: the largest mean number present answered. The Poisson family's distribution function answers
    /// NaN beyond about `8.1 · 10⁷` (D1000004.1 item 2), so a mean above `2²⁶` is refused rather than
    /// answered with a value whose distribution function and quantiles are NaN.
    let ceiling: float = 67108864.0

    /// `2⁻¹⁰²²`, the smallest normal double.
    let smallestNormal: float = 2.2250738585072014e-308

    /// Whether `v` is a finite number not below zero.
    let admitted (v: float) : bool =
        not (System.Double.IsNaN v || System.Double.IsInfinity v) && v >= 0.0

    /// The number present at mean `mean`: the Poisson at that rate, or the point mass at zero.
    let present (mean: float) : Discrete =
        if mean = 0.0 then
            Discrete.Bernoulli 0.0
        else
            Discrete.Poisson mean

    /// One entry per state, each admitted, else the refusal: the count first, then the first entry, in the
    /// stated order, that is negative or not finite.
    let perState
        (names: string[])
        (values: float list)
        (count: int * int -> QueueingError)
        (invalid: string * float -> QueueingError)
        : Result<float[], QueueingError> =
        if List.length values <> names.Length then
            Error(count (names.Length, List.length values))
        else
            let v = List.toArray values

            match Array.tryFindIndex (fun x -> not (admitted x)) v with
            | Some i -> Error(invalid (names[i], v[i]))
            | None -> Ok(Array.map (fun x -> if x = 0.0 then 0.0 else x) v)

    /// A name for the outside of an open network that no state of `names` takes.
    let outside (names: string[]) : string =
        let rec free (candidate: string) =
            if Array.contains candidate names then
                free (candidate + "'")
            else
                candidate

        free "outside"

/// One state where nobody waits (M/G/∞): consumers arrive at a constant rate, each stays a time of any
/// distribution, and every one is served at once.
[<RequireQualifiedAccess>]
module InfiniteServer =

    /// The number present in the steady state: Poisson with mean `rate · meanStay`, whatever the distribution
    /// of the stay; the point mass at zero (`Discrete.Bernoulli 0.0`) where that mean is zero. Its mean,
    /// quantiles, masses and tails are `Discrete`'s. Refused as `InvalidRate`, then `InvalidMeanStay`, for a
    /// value that is negative or not finite, and as `TooMany` when the mean is above `2²⁶` or beyond the
    /// largest double.
    let numberPresent (rate: float) (meanStay: float) : Result<Discrete, QueueingError> =
        if not (QueueingKernels.admitted rate) then
            Error(QueueingError.InvalidRate rate)
        elif not (QueueingKernels.admitted meanStay) then
            Error(QueueingError.InvalidMeanStay meanStay)
        else
            let mean = rate * meanStay

            if mean > QueueingKernels.ceiling then
                Error(QueueingError.TooMany mean)
            else
                Ok(QueueingKernels.present mean)

/// An open network: consumers enter the states from outside at constant rates, move between them as a
/// compute#2 chain says at the end of each stay, and leave through its ways out.
[<RequireQualifiedAccess>]
module OpenNetwork =

    /// The network over `chain`, with an external arrival rate and a mean stay per state in the chain's
    /// stated order. A state with no move out and a mean stay of zero is a way out: a consumer who reaches it
    /// leaves at once. Every other state's arrival rate is its external rate plus the moves into it, found by
    /// the elimination of `Chain.stationary` (Grassmann, Taksar and Heyman, with no subtraction) over the
    /// chain closed through an outside state; its number present is Poisson with mean the arrival rate times
    /// the mean stay, independent of every other state's.
    ///
    /// Refused, in this order: `ArrivalCount` and `InvalidArrival`, `StayCount` and `InvalidStay`; then
    /// `NoWayOut`, naming every closed class that is not a way out (a set of states nobody can leave, or a
    /// state with no move out and a mean stay above zero), because nobody who enters it ever leaves; then
    /// `RateUnderflow` at the first state consumers reach, in the stated order, whose rate would be formed
    /// from a quantity below the smallest normal double: its share of the consumers entering, then the share
    /// of the flow passing outside (named at the first state reached), then its own share of the flow; then
    /// `RateOverflow` at the first state whose arrival rate is beyond the largest double, and `StateTooMany`
    /// at the first whose mean number present is above `2²⁶`. A state nobody reaches answers a rate of zero.
    /// A rate that is itself below the smallest normal double is answered, rounded once from normal
    /// quantities (`D1000004.1` item 3).
    let ofChain (chain: Chain) (arrivals: float list) (meanStays: float list) : Result<OpenNetwork, QueueingError> =
        let names = Chain.states chain |> List.toArray
        let n = names.Length

        match QueueingKernels.perState names arrivals QueueingError.ArrivalCount QueueingError.InvalidArrival with
        | Error e -> Error e
        | Ok gamma ->
            match QueueingKernels.perState names meanStays QueueingError.StayCount QueueingError.InvalidStay with
            | Error e -> Error e
            | Ok stays ->
                let index = names |> Array.mapi (fun i s -> s, i) |> Map.ofArray
                let classes = Chain.closedClasses chain

                let isExit (c: string list) =
                    match c with
                    | [ s ] -> stays[index[s]] = 0.0
                    | _ -> false

                match classes |> List.filter (fun c -> not (isExit c)) with
                | (_ :: _) as trapped -> Error(QueueingError.NoWayOut trapped)
                | [] ->
                    let exit = Array.create n false

                    for c in classes do
                        for s in c do
                            exit[index[s]] <- true

                    // The total external rate, summed in the stated order. Where it is beyond the largest
                    // double every rate is first scaled by `2⁻ᵏ`, `2ᵏ` the least power of two at or above the
                    // number of states, so the total is finite and the shares of entering are the same
                    // quotients; the rates found are scaled back by `2ᵏ`, which overflows only where a rate
                    // itself is beyond the largest double.
                    let sum (scale: float) =
                        let mutable t = 0.0

                        for g in gamma do
                            t <- t + g * scale

                        t

                    let scale, total =
                        let whole = sum 1.0

                        if System.Double.IsInfinity whole then
                            let mutable s = 1.0

                            while s * float n > 1.0 || s = 1.0 do
                                s <- s * 0.5

                            s, sum s
                        else
                            1.0, whole

                    // The states consumers reach: those with a positive external rate, then every state a
                    // move leads to from one reached, in the stated order of discovery.
                    let reached = Array.init n (fun i -> gamma[i] > 0.0)
                    let moves = Chain.moves chain |> List.toArray
                    let mutable grew = true

                    while grew do
                        grew <- false

                        for m in moves do
                            let i = index[m.From]
                            let j = index[m.To]

                            if reached[i] && not reached[j] then
                                reached[j] <- true
                                grew <- true

                    let firstReached () = names[Array.findIndex id reached]

                    let tooSmall (x: float) =
                        not (x >= QueueingKernels.smallestNormal)

                    // The arrival rate at each state: zero everywhere when nobody arrives; otherwise the
                    // external rate times the expected visits per consumer entering, read from the long-run
                    // shares of the chain closed through an outside state placed first. Every quantity the
                    // rate of a reached state is formed from is held at or above the smallest normal double,
                    // or the state is refused by name: a share below it would answer zero, or a rate with too
                    // few bits, silently.
                    let lambda =
                        if total = 0.0 then
                            Ok(Array.zeroCreate<float> n)
                        else
                            let out = QueueingKernels.outside names
                            let share = Array.init n (fun i -> gamma[i] * scale / total)

                            match
                                Array.tryFindIndex (fun i -> gamma[i] > 0.0 && tooSmall share[i]) [| 0 .. n - 1 |]
                            with
                            | Some i -> Error(QueueingError.RateUnderflow names[i])
                            | None ->
                                let entering =
                                    [ for i in 0 .. n - 1 do
                                          if gamma[i] > 0.0 then
                                              yield
                                                  { From = out
                                                    To = names[i]
                                                    Probability = share[i] } ]

                                let rows =
                                    Chain.moves chain
                                    |> List.map (fun m -> if exit[index[m.From]] then { m with To = out } else m)

                                // The chain closed through the outside has one closed class and rows that sum
                                // to one by construction (D1000004.1 item 3); the law
                                // `openNetworksConserveFlow` reaches it over drawn networks.
                                let pi =
                                    match Chain.ofMoves (out :: List.ofArray names) (entering @ rows) with
                                    | Error e ->
                                        invalidOp (sprintf "the closed network of an open one was refused: %A" e)
                                    | Ok closed ->
                                        match Chain.stationary closed with
                                        | Error e ->
                                            invalidOp (sprintf "the closed network of an open one was refused: %A" e)
                                        | Ok shares -> List.toArray shares

                                if tooSmall pi[0] then
                                    Error(QueueingError.RateUnderflow(firstReached ()))
                                else
                                    match
                                        Array.tryFindIndex (fun i -> reached[i] && tooSmall pi[i + 1]) [| 0 .. n - 1 |]
                                    with
                                    | Some i -> Error(QueueingError.RateUnderflow names[i])
                                    | None -> Ok(Array.init n (fun i -> pi[i + 1] / pi[0] * total / scale))

                    match lambda with
                    | Error e -> Error e
                    | Ok lambda ->
                        match
                            Array.tryFindIndex (fun v -> System.Double.IsNaN v || System.Double.IsInfinity v) lambda
                        with
                        | Some i -> Error(QueueingError.RateOverflow names[i])
                        | None ->
                            let means = Array.init n (fun i -> lambda[i] * stays[i])

                            match
                                Array.tryFindIndex
                                    (fun i -> not exit[i] && not (means[i] <= QueueingKernels.ceiling))
                                    [| 0 .. n - 1 |]
                            with
                            | Some i -> Error(QueueingError.StateTooMany(names[i], means[i]))
                            | None ->
                                let kept = [ 0 .. n - 1 ] |> List.filter (fun i -> not exit[i])
                                let exits = [ 0 .. n - 1 ] |> List.filter (fun i -> exit[i])

                                Ok
                                    { States = kept |> List.map (fun i -> names[i])
                                      ArrivalRates = kept |> List.map (fun i -> lambda[i])
                                      Present = kept |> List.map (fun i -> QueueingKernels.present means[i])
                                      Exits = exits |> List.map (fun i -> names[i])
                                      Departures = exits |> List.map (fun i -> lambda[i]) }

/// A closed network: a fixed population circulating for ever over a compute#2 chain with one closed class,
/// each consumer independently of the others.
[<RequireQualifiedAccess>]
module ClosedNetwork =

    /// The network of `population` consumers over `chain`, with a mean stay per state in the chain's stated
    /// order. A state's long-run share is its share of visits (`Chain.stationary`) times its mean stay, over
    /// the total of those products summed in the stated order: the same expression, and so the same bits, as
    /// `SemiMarkov.stationary` over stays of those means. The number in each state is binomial over the
    /// population with that share, and the numbers together are multinomial (`probability`).
    ///
    /// Refused, in this order: `StayCount` and `InvalidStay`; `NegativePopulation`; `MultipleClosedClasses`,
    /// naming the classes, because the long run then depends on where the population starts; and
    /// `TotalStay` when the total is zero or below the smallest normal double. A total beyond the largest
    /// double is not refused: the means are halved first, as `SemiMarkov.stationary` halves them.
    let ofChain (chain: Chain) (population: int) (meanStays: float list) : Result<ClosedNetwork, QueueingError> =
        let names = Chain.states chain |> List.toArray

        match QueueingKernels.perState names meanStays QueueingError.StayCount QueueingError.InvalidStay with
        | Error e -> Error e
        | Ok stays ->
            if population < 0 then
                Error(QueueingError.NegativePopulation population)
            else
                match Chain.stationary chain with
                | Error(ChainError.MultipleClosedClasses classes) -> Error(QueueingError.MultipleClosedClasses classes)
                | Error e -> invalidOp (sprintf "a chain's long-run shares were refused: %A" e)
                | Ok visits ->
                    let v = List.toArray visits

                    // The same expression as `SemiMarkov.stationary`, its halving included: where the total
                    // is beyond the largest double the means are halved first, exactly, which leaves every share's
                    // quotient as it was.
                    let weigh (scale: float) =
                        let w = v |> Array.mapi (fun i x -> x * (stays[i] * scale))
                        let mutable total = 0.0

                        for x in w do
                            total <- total + x

                        w, total

                    let w, total =
                        match weigh 1.0 with
                        | _, total when System.Double.IsInfinity total -> weigh 0.5
                        | weighed -> weighed

                    if not (total >= QueueingKernels.smallestNormal) then
                        Error(QueueingError.TotalStay total)
                    else
                        let shares = w |> Array.map (fun x -> x / total)

                        let present =
                            shares |> Array.map (fun s -> Discrete.Binomial(population, s)) |> List.ofArray

                        Ok(ClosedNetwork(List.ofArray names, population, shares, present))

    /// The binomial factors of the multinomial mass at `occupancy`: each state's count among those not yet
    /// placed, with its share of the shares not yet placed, those still to place summed from the last state
    /// back. Where that share is above one half the factor is the same mass counted the other way, the
    /// placed left for later among those not yet placed with the later states' share of the shares not yet
    /// placed, so the binomial's complement `1 − p` is never one less a share near one: no quotient is formed
    /// by a subtraction. `None` at an occupancy with a negative count or whose counts do not sum to the
    /// population; refused as `OccupancyCount` when the counts are not one per state.
    let private factors
        (network: ClosedNetwork)
        (occupancy: int list)
        : Result<(Discrete * int)[] option, QueueingError> =
        let s = network.ShareArray
        let n = s.Length

        if List.length occupancy <> n then
            Error(QueueingError.OccupancyCount(n, List.length occupancy))
        else
            let k = List.toArray occupancy
            let mutable placed = 0L
            let mutable negative = false

            for c in k do
                placed <- placed + int64 c
                negative <- negative || c < 0

            if negative || placed <> int64 network.Population then
                Ok None
            else
                let still = Array.zeroCreate<float> n
                let mutable tail = 0.0

                for i in n - 1 .. -1 .. 0 do
                    tail <- s[i] + tail
                    still[i] <- tail

                let out = Array.zeroCreate<Discrete * int> n
                let mutable left = network.Population

                for i in 0 .. n - 1 do
                    let later = if i + 1 < n then still[i + 1] else 0.0
                    // A state whose share and every later share are zero takes nobody: its count must be zero.
                    let p = if still[i] = 0.0 then 0.0 else s[i] / still[i]

                    out[i] <-
                        if p > 0.5 then
                            (Discrete.Binomial(left, later / still[i]), left - k[i])
                        else
                            (Discrete.Binomial(left, p), k[i])

                    left <- left - k[i]

                Ok(Some out)

    /// The logarithm of the probability that the population is spread over the states as `occupancy`, one
    /// count per state in the stated order: the multinomial mass as a product of binomial masses, each the
    /// binomial's saddle-point form (`Discrete.logPmf`), their logarithms summed in the stated order. Minus
    /// infinity at an occupancy with a negative count or whose counts do not sum to the population. Refused as
    /// `OccupancyCount` when the counts are not one per state.
    let logProbability (network: ClosedNetwork) (occupancy: int list) : Result<float, QueueingError> =
        match factors network occupancy with
        | Error e -> Error e
        | Ok None -> Ok System.Double.NegativeInfinity
        | Ok(Some f) ->
            let mutable total = 0.0

            for d, k in f do
                total <- total + Discrete.logPmf d k

            Ok total

    /// The probability that the population is spread over the states as `occupancy`: the multinomial mass,
    /// the product, in the stated order, of the binomial masses (`Discrete.pmf`) whose logarithms
    /// `logProbability` sums. Zero at an occupancy with a negative count or whose counts do not sum to the
    /// population. Refused as `OccupancyCount`. Where the product underflows, `logProbability` answers.
    let probability (network: ClosedNetwork) (occupancy: int list) : Result<float, QueueingError> =
        match factors network occupancy with
        | Error e -> Error e
        | Ok None -> Ok 0.0
        | Ok(Some f) ->
            let mutable product = 1.0

            for d, k in f do
                product <- product * Discrete.pmf d k

            Ok product
