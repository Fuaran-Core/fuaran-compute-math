namespace Fuaran.Compute.Probability

/// Every public operation of this package with its exactness class (D43's vocabulary; compute#2,
/// `D1000002.1`, compute#3, `D1000003.1`, and compute#11, `D1000011.1`), as data a schema walk reads through. Every operation is
/// `Pinned`: each is `+ × ÷` (and a geometric stay's one `1 − leave`), comparisons and the pinned generator
/// of `Fuaran.Compute.Elementary` in one order, with no fused multiply-add and no host mathematics call, so
/// it answers the same bits on every conformant host. The
/// suite holds the table to the package's public surface both ways. The module is named for its package,
/// as `DistributionsOperations` is, because two opened modules named `Operations` shadow each other member
/// by member.
[<RequireQualifiedAccess>]
module ProbabilityOperations =

    /// How exact an operation's bytes are across hosts — D43's vocabulary. Declared inside this module, so
    /// `open Fuaran.Compute.Probability` brings no type named `Exactness` into a caller's scope.
    [<RequireQualifiedAccess>]
    type Exactness =
        | Pinned
        | HostRounded

    /// `(operation, class)`, the operation spelled `<Module>.<function>`, in surface order.
    let exactness: (string * Exactness) list =
        [ "Chain.ofMoves", Exactness.Pinned
          "Chain.estimate", Exactness.Pinned
          "Chain.states", Exactness.Pinned
          "Chain.moves", Exactness.Pinned
          "Chain.matrix", Exactness.Pinned
          "Chain.distributionAfter", Exactness.Pinned
          "Chain.closedClasses", Exactness.Pinned
          "Chain.stationary", Exactness.Pinned
          "Chain.absorption", Exactness.Pinned
          "Chain.passageTimes", Exactness.Pinned
          "Chain.simulate", Exactness.Pinned
          // compute#3 (D1000003.1): stays, semi-Markov and renewal processes.
          "Stay.ofPeriods", Exactness.Pinned
          "Stay.geometric", Exactness.Pinned
          "Stay.mean", Exactness.Pinned
          "SemiMarkov.ofChain", Exactness.Pinned
          "SemiMarkov.stationary", Exactness.Pinned
          "SemiMarkov.sharesOverTime", Exactness.Pinned
          "Renewal.expectedEvents", Exactness.Pinned
          "Renewal.timeToNext", Exactness.Pinned
          // compute#11 (D1000011.1): the Sobol and Halton sequences, integer operations and one exact scaling or
          // one division rounded once.
          "Sobol.point", Exactness.Pinned
          "Halton.point", Exactness.Pinned ]

    /// The class of one operation, or `None` for a name this package does not publish.
    let exactnessOf (operation: string) : Exactness option =
        exactness |> List.tryFind (fun (o, _) -> o = operation) |> Option.map snd
