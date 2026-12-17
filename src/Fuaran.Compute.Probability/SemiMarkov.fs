namespace Fuaran.Compute.Probability

open Fuaran.Compute.LinearAlgebra

// ============================================================================
//  compute#3 — semi-Markov and renewal processes (docs/decisions/D1000003.1.md).
//
//  A chain says where a process goes when a stay ends; a stay per state, a
//  distribution over whole periods the caller chooses, says how long it lasts.
//  The long-run share of a state is its visit ratio times its mean stay over
//  their total, a closed form that reads each stay only through its mean. The
//  shares over time are the Markov renewal recursion over periods: the flow out
//  of a state at a period is a convolution of the flows into it with its stay,
//  and the share in it is a convolution of the flows into it with the chance of
//  a stay lasting longer. Both are read from the one convolution kernel of
//  Fuaran.Compute.LinearAlgebra (`SignalKernels`), so every sum is a direct sum
//  in index order from +0.0. A renewal process is the case of one state.
//
//  FSharp.Core and LinearAlgebra; Fable-clean, no host mathematics call.
// ============================================================================

/// The form a stay was built in.
[<RequireQualifiedAccess>]
type internal StayForm =
    /// The probability of a stay of `k` periods at `probabilities[k]`, `k` from zero (where it is zero), and
    /// the chance of a stay lasting more than `k` periods at `longer[k]`, summed from the longest stay down.
    | Listed of probabilities: float[] * longer: float[]
    /// A chance `leave` of leaving at the end of each period, and `stay = 1 − leave` of staying on.
    | Geometric of leave: float * stay: float

/// A checked distribution of the length of a stay, in whole periods: every stay lasts at least one period,
/// its probabilities sum to one within the ruled bound and its mean is finite. Built only by
/// `Stay.ofPeriods` and `Stay.geometric`.
[<Sealed>]
type Stay internal (form: StayForm, mean: float) =
    /// How the stay was given.
    member internal _.Form: StayForm = form
    /// The mean length of the stay, in periods.
    member internal _.Mean: float = mean

/// A semi-Markov process: a chain, whose moves say where the process goes when a stay ends, and one stay per
/// state in the chain's stated order. Built only by `SemiMarkov.ofChain`.
[<Sealed>]
type SemiMarkov internal (chain: Chain, stays: Stay[]) =
    /// The chain of moves at the end of a stay.
    member internal _.Chain: Chain = chain
    /// The stays, in the chain's stated order.
    member internal _.Stays: Stay[] = stays

/// Where a renewal process is observed from.
[<RequireQualifiedAccess>]
type RenewalStart =
    /// An event has just happened, at period zero: a stay begins there.
    | Fresh
    /// The process has run for ever, and is observed at a period chosen without regard to its events.
    | Steady

/// The internal kernels: a stay's probabilities and survival to a horizon, and the Markov renewal recursion.
module internal StayKernels =

    /// The probability of a stay of `k` periods, for `k` in `0 .. count − 1`.
    let masses (stay: Stay) (count: int) : float[] =
        match stay.Form with
        | StayForm.Listed(p, _) -> Array.init count (fun k -> if k < p.Length then p[k] else 0.0)
        | StayForm.Geometric(leave, on) ->
            let h = Array.zeroCreate<float> count
            // The chance of a stay lasting more than k − 1 periods, `on` raised to k − 1 by repeated products.
            let mutable longer = 1.0

            for k in 1 .. count - 1 do
                h[k] <- leave * longer
                longer <- longer * on

            h

    /// The chance of a stay lasting more than `k` periods, for `k` in `0 .. count − 1`.
    let survival (stay: Stay) (count: int) : float[] =
        match stay.Form with
        | StayForm.Listed(_, longer) -> Array.init count (fun k -> if k < longer.Length then longer[k] else 0.0)
        | StayForm.Geometric(_, on) ->
            let s = Array.zeroCreate<float> count
            let mutable longer = 1.0

            for k in 0 .. count - 1 do
                s[k] <- longer
                longer <- longer * on

            s

    /// The flows into each state at each period `0 .. periods` of a process whose moves at the end of a stay
    /// are `p` (`n` by `n`, row-major), whose stays have the probabilities `h` (one array a state, at least
    /// `periods + 1` long), started with a stay beginning in each state with the shares `start`. At period
    /// zero the flows are the start; at period `t` the flow out of state `i` is entry `t` of the convolution
    /// of its flows in with its stay, and the flow into state `j` is the sum over the states left, in the
    /// stated order from `+0.0`, of the flow out times the move.
    let entries (p: float[]) (n: int) (h: float[][]) (start: float[]) (periods: int) : float[][] =
        let e =
            Array.init n (fun i ->
                let a = Array.zeroCreate<float> (periods + 1)
                a[0] <- start[i]
                a)

        let out = Array.zeroCreate<float> n

        for t in 1..periods do
            for i in 0 .. n - 1 do
                // The flows in at periods 0 .. t − 1 against the stay's probabilities at 0 .. t: entry t of their
                // convolution. A stay never ends where it begins, so this is entry t of the whole run's.
                out[i] <- SignalKernels.entry e[i] 0 t h[i] 0 (t + 1) t

            for j in 0 .. n - 1 do
                let mutable v = 0.0

                for i in 0 .. n - 1 do
                    v <- v + out[i] * p[i * n + j]

                e[j][t] <- v

        e

    /// The share in each state at each period `0 .. periods`: entry `t` of the convolution of the flows into
    /// the state with the chance of a stay there lasting more than `0, 1, …` periods.
    let occupancy (e: float[][]) (longer: float[][]) (periods: int) : float[][] =
        let count = periods + 1
        Array.init e.Length (fun i -> SignalKernels.prefix e[i] 0 count longer[i] 0 count count)

/// Stays: a distribution of the length of a stay in whole periods, given as its probabilities or as a chance
/// of leaving each period.
[<RequireQualifiedAccess>]
module Stay =

    /// The stay whose probability of lasting `k` periods is the `k`-th entry of `probabilities`, `k` from zero;
    /// a stay longer than the list is listed has probability zero. Refused as `InvalidStay` for the first
    /// probability that is negative, a NaN or an infinity, then `ZeroStay` when a stay of zero periods has a
    /// probability above zero, then `StaySum` when the probabilities do not sum to one within `k · 2⁻⁵²` for
    /// `k` listed periods. A list always has a finite mean.
    let ofPeriods (probabilities: float list) : Result<Stay, ChainError> =
        let p = List.toArray probabilities

        match Array.tryFindIndex (fun v -> System.Double.IsNaN v || System.Double.IsInfinity v || v < 0.0) p with
        | Some k -> Error(ChainError.InvalidStay(k, p[k]))
        | None ->
            if p.Length > 0 && p[0] > 0.0 then
                Error(ChainError.ZeroStay p[0])
            else
                let mutable sum = 0.0

                for v in p do
                    sum <- sum + v

                if not (ChainKernels.sumsToOne p.Length sum) then
                    Error(ChainError.StaySum sum)
                else
                    let q = Array.map (fun v -> if v = 0.0 then 0.0 else v) p
                    let l = q.Length
                    let longer = Array.zeroCreate<float> l

                    for k in l - 2 .. -1 .. 0 do
                        longer[k] <- longer[k + 1] + q[k + 1]

                    let mutable mean = 0.0

                    for k in 1 .. l - 1 do
                        mean <- mean + float k * q[k]

                    Ok(Stay(StayForm.Listed(q, longer), mean))

    /// The geometric stay: a chance `leave` of leaving at the end of each period, so a stay of `k` periods has
    /// probability `leave · (1 − leave)^(k − 1)` and the mean is `1 / leave`. A Markov chain's stay in a state
    /// is this stay at the chance of moving out. Refused as `InvalidLeave` for a NaN, a negative chance or one
    /// above one, and as `InfiniteMean` wherever the mean `1 / leave` is not a finite double: at zero, where
    /// the stay never ends, and at every chance up to `2⁻¹⁰²⁴`, whose reciprocal overflows. The smallest chance
    /// admitted is the next double above it, with mean `1.7976931348623143 · 10³⁰⁸`.
    let geometric (leave: float) : Result<Stay, ChainError> =
        if System.Double.IsNaN leave || leave < 0.0 || leave > 1.0 then
            Error(ChainError.InvalidLeave leave)
        else
            let mean = 1.0 / leave

            if System.Double.IsInfinity mean then
                Error ChainError.InfiniteMean
            else
                Ok(Stay(StayForm.Geometric(leave, 1.0 - leave), mean))

    /// The mean length of the stay, in periods: the sum of each length times its probability, lengths
    /// ascending from `+0.0`, or `1 / leave` for a geometric stay.
    let mean (stay: Stay) : float = stay.Mean

/// Semi-Markov processes: where the process goes when a stay ends is a chain, and how long it stays in a
/// state is that state's stay.
[<RequireQualifiedAccess>]
module SemiMarkov =

    /// The process whose moves at the end of a stay are `chain`'s, with `stays`, one per state in the chain's
    /// stated order. A move from a state to itself begins a new stay there. Refused as `StayCount` when the
    /// stays are not one per state.
    let ofChain (chain: Chain) (stays: Stay list) : Result<SemiMarkov, ChainError> =
        let k = List.length stays

        if k <> chain.Size then
            Error(ChainError.StayCount(chain.Size, k))
        else
            Ok(SemiMarkov(chain, List.toArray stays))

    /// The long-run share of time in each state, in the stated order, in closed form: the chain's long-run
    /// share of visits to the state (`Chain.stationary`) times its mean stay, divided by the total of those
    /// products summed in the stated order. Each stay is read only through its mean, so two processes with the
    /// same moves and the same mean stays have the same shares, bit for bit. A periodic process is answered: its
    /// shares are the long-run fractions of time. Every mean is finite, but near the largest double the total
    /// of the products can overflow; then each mean is halved first, which is exact (a mean is at least one),
    /// so the shares are those the unbounded total would give. Refused as `MultipleClosedClasses`, naming them.
    let stationary (semiMarkov: SemiMarkov) : Result<float list, ChainError> =
        match Chain.stationary semiMarkov.Chain with
        | Error e -> Error e
        | Ok visits ->
            let v = List.toArray visits

            let weigh (scale: float) =
                let w = v |> Array.mapi (fun i x -> x * (semiMarkov.Stays[i].Mean * scale))
                let mutable total = 0.0

                for x in w do
                    total <- total + x

                w, total

            let w, total =
                match weigh 1.0 with
                | _, total when System.Double.IsInfinity total -> weigh 0.5
                | weighed -> weighed

            Ok(w |> Array.map (fun x -> x / total) |> List.ofArray)

    /// The share in each state at each period from `0` to `periods`, a stay beginning in each state at period
    /// zero with the shares `start`: a matrix with a row a period and a column a state, in the stated order.
    /// The flows into each state are found period by period (the Markov renewal recursion), each a
    /// convolution of earlier flows with a stay, and the share in a state is the convolution of its flows in
    /// with the chance of a stay lasting longer; every sum runs in index order from `+0.0`, and no share is
    /// renormalised. The cost is of order `n · periods²` for `n` states. Refused as `NegativePeriods`, then
    /// `StartLength`, `InvalidStart` and `StartSum` as `Chain.distributionAfter` refuses a start.
    let sharesOverTime (semiMarkov: SemiMarkov) (start: float list) (periods: int) : Result<Matrix, ChainError> =
        if periods < 0 then
            Error(ChainError.NegativePeriods periods)
        else
            match ChainKernels.checkStart semiMarkov.Chain.Names start with
            | Error e -> Error e
            | Ok pi ->
                let n = semiMarkov.Chain.Size
                let count = periods + 1
                let h = semiMarkov.Stays |> Array.map (fun s -> StayKernels.masses s count)
                let longer = semiMarkov.Stays |> Array.map (fun s -> StayKernels.survival s count)
                let e = StayKernels.entries semiMarkov.Chain.P n h pi periods
                let shares = StayKernels.occupancy e longer periods
                Ok(Matrix.init count n (fun t j -> shares[j][t]))

/// Renewal processes: events separated by independent stays with one distribution, the semi-Markov process
/// of one state.
[<RequireQualifiedAccess>]
module Renewal =

    /// The expected number of events in periods `1 .. t`, for each `t` from `0` to `periods`. From a fresh
    /// start, the chance of an event at each period is the recursion of `SemiMarkov.sharesOverTime` over one
    /// state (each a convolution of earlier chances with the stay), and the expected count is their running
    /// sum; in the steady state it is `t / mean`. Refused as `NegativePeriods`.
    let expectedEvents (start: RenewalStart) (stay: Stay) (periods: int) : Result<float list, ChainError> =
        if periods < 0 then
            Error(ChainError.NegativePeriods periods)
        else
            match start with
            | RenewalStart.Steady -> Ok(List.init (periods + 1) (fun t -> float t / stay.Mean))
            | RenewalStart.Fresh ->
                let h = StayKernels.masses stay (periods + 1)
                let u = (StayKernels.entries [| 1.0 |] 1 [| h |] [| 1.0 |] periods)[0]
                let m = Array.zeroCreate<float> (periods + 1)

                for t in 1..periods do
                    m[t] <- m[t - 1] + u[t]

                Ok(List.ofArray m)

    /// The distribution of the number of periods to the next event, for each number from `0` to `periods`
    /// (zero at `0`: the next event is strictly later). From a fresh start it is the stay itself; in the
    /// steady state the chance of `k` periods is the chance of a stay lasting more than `k − 1` periods over
    /// the mean. Refused as `NegativePeriods`.
    let timeToNext (start: RenewalStart) (stay: Stay) (periods: int) : Result<float list, ChainError> =
        if periods < 0 then
            Error(ChainError.NegativePeriods periods)
        else
            match start with
            | RenewalStart.Fresh -> Ok(List.ofArray (StayKernels.masses stay (periods + 1)))
            | RenewalStart.Steady ->
                let longer = StayKernels.survival stay periods
                Ok(List.init (periods + 1) (fun k -> if k = 0 then 0.0 else longer[k - 1] / stay.Mean))
