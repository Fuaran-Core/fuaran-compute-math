namespace Fuaran.Compute.Queueing

/// Every public operation of this package with its exactness class (D43's vocabulary; compute#4,
/// `D1000004.1`), as data a schema walk reads through. Every operation is `Pinned`: each is `+ × ÷`,
/// comparisons, compute#2's elimination and the pinned masses of `Fuaran.Compute.Distributions` in one order,
/// with no fused multiply-add and no host mathematics call, so it answers the same bits on every conformant
/// host. The suite holds the table to the package's public surface both ways. The module is named for its
/// package, as `ProbabilityOperations` is.
[<RequireQualifiedAccess>]
module QueueingOperations =

    /// How exact an operation's bytes are across hosts — D43's vocabulary. Declared inside this module, so
    /// `open Fuaran.Compute.Queueing` brings no type named `Exactness` into a caller's scope.
    [<RequireQualifiedAccess>]
    type Exactness =
        | Pinned
        | HostRounded

    /// `(operation, class)`, the operation spelled `<Module>.<function>`, in surface order.
    let exactness: (string * Exactness) list =
        [ "InfiniteServer.numberPresent", Exactness.Pinned
          "OpenNetwork.ofChain", Exactness.Pinned
          "ClosedNetwork.ofChain", Exactness.Pinned
          "ClosedNetwork.logProbability", Exactness.Pinned
          "ClosedNetwork.probability", Exactness.Pinned ]

    /// The class of one operation, or `None` for a name this package does not publish.
    let exactnessOf (operation: string) : Exactness option =
        exactness |> List.tryFind (fun (o, _) -> o = operation) |> Option.map snd
