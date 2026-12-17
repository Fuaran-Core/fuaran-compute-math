namespace Fuaran.Compute.Describe

open Fuaran.Compute

/// The registries of the nine packages this repository describes: each package's exactness table, read as
/// data. A further package joins by one entry here and one card file (README, "Describe").
[<RequireQualifiedAccess>]
module MathKernels =

    let private kernel (package: string) (anchor: System.Type) (rows: (string * Exactness) list) : Kernel =
        { Package = package
          Namespace = package
          Assembly = anchor.Assembly
          Operations = rows }

    /// `Fuaran.Compute.Solvers`, from `SolversOperations.exactness`.
    let solvers: Kernel =
        kernel
            "Fuaran.Compute.Solvers"
            typeof<Solvers.StoppingRule>
            (Solvers.SolversOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | Solvers.SolversOperations.Exactness.Pinned -> Exactness.Pinned
                 | Solvers.SolversOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.Elementary`, from `ElementaryOperations.exactness`.
    let elementary: Kernel =
        kernel
            "Fuaran.Compute.Elementary"
            typeof<Elementary.SpecialValue>
            (Elementary.ElementaryOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | Elementary.ElementaryOperations.Exactness.Pinned -> Exactness.Pinned
                 | Elementary.ElementaryOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.Distributions`, from `DistributionsOperations.exactness`.
    let distributions: Kernel =
        kernel
            "Fuaran.Compute.Distributions"
            typeof<Distributions.DistributionsOperations.Exactness>
            (Distributions.DistributionsOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | Distributions.DistributionsOperations.Exactness.Pinned -> Exactness.Pinned
                 | Distributions.DistributionsOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.LinearAlgebra`, from `Operations.exactness`, whose class type is the package's
    /// namespace-level `Exactness`.
    let linearAlgebra: Kernel =
        kernel
            "Fuaran.Compute.LinearAlgebra"
            typeof<LinearAlgebra.Matrix>
            (LinearAlgebra.Operations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | LinearAlgebra.Exactness.Pinned -> Exactness.Pinned
                 | LinearAlgebra.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.Regression`, from `RegressionOperations.exactness`.
    let regression: Kernel =
        kernel
            "Fuaran.Compute.Regression"
            typeof<Regression.QRAccumulator>
            (Regression.RegressionOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | Regression.RegressionOperations.Exactness.Pinned -> Exactness.Pinned
                 | Regression.RegressionOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.Probability`, from `ProbabilityOperations.exactness` (compute#2).
    let probability: Kernel =
        kernel
            "Fuaran.Compute.Probability"
            typeof<Probability.Chain>
            (Probability.ProbabilityOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | Probability.ProbabilityOperations.Exactness.Pinned -> Exactness.Pinned
                 | Probability.ProbabilityOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.Queueing`, from `QueueingOperations.exactness` (compute#4).
    let queueing: Kernel =
        kernel
            "Fuaran.Compute.Queueing"
            typeof<Queueing.QueueingError>
            (Queueing.QueueingOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | Queueing.QueueingOperations.Exactness.Pinned -> Exactness.Pinned
                 | Queueing.QueueingOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.VectorAlgebra`, from `VectorAlgebraOperations.exactness` (compute#9).
    let vectorAlgebra: Kernel =
        kernel
            "Fuaran.Compute.VectorAlgebra"
            typeof<VectorAlgebra.VectorError>
            (VectorAlgebra.VectorAlgebraOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | VectorAlgebra.VectorAlgebraOperations.Exactness.Pinned -> Exactness.Pinned
                 | VectorAlgebra.VectorAlgebraOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// `Fuaran.Compute.Numbers`, from `NumbersOperations.exactness` (compute#7).
    let numbers: Kernel =
        kernel
            "Fuaran.Compute.Numbers"
            typeof<Numbers.NumbersError>
            (Numbers.NumbersOperations.exactness
             |> List.map (fun (op, e) ->
                 op,
                 match e with
                 | Numbers.NumbersOperations.Exactness.Pinned -> Exactness.Pinned
                 | Numbers.NumbersOperations.Exactness.HostRounded -> Exactness.HostRounded))

    /// The nine, in the order of the package graph.
    let all: Kernel list =
        [ solvers
          elementary
          distributions
          linearAlgebra
          regression
          probability
          queueing
          vectorAlgebra
          numbers ]
