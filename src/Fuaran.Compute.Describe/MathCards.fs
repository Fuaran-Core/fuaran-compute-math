namespace Fuaran.Compute.Describe

/// Each of the nine packages' kernels with the cards written for it.
module internal MathAuthored =

    let sets: (Kernel * Authored list) list =
        [ MathKernels.solvers, SolversCards.authored
          MathKernels.elementary, ElementaryCards.authored @ SpecialCards.authored
          MathKernels.distributions, DistributionsCards.authored
          MathKernels.linearAlgebra, LinearAlgebraCards.authored
          MathKernels.regression, RegressionCards.authored
          MathKernels.probability, ProbabilityCards.authored
          MathKernels.queueing, QueueingCards.authored
          MathKernels.vectorAlgebra, VectorAlgebraCards.authored
          MathKernels.numbers, NumbersCards.authored ]

/// The method cards of `Fuaran.Compute.Solvers`, `.Elementary`, `.Distributions`, `.LinearAlgebra`,
/// `.Regression`, `.Probability`, `.Queueing`, `.VectorAlgebra` and `.Numbers`: one per operation each package's exactness table publishes, in the order of the package
/// graph and of each table.
[<RequireQualifiedAccess>]
module MathCards =

    /// Every card. The suite holds the roster law over them, so a package that publishes an operation
    /// without a card, or a card that names none, does not build a green gate.
    let cards: MethodCard list =
        match Roster.derive MathAuthored.sets with
        | Ok cards -> cards
        | Error findings ->
            failwithf
                "the method cards break the roster law: %s"
                (findings |> List.map Roster.describe |> String.concat "; ")

    /// The card with this id.
    let card (id: string) : MethodCard option =
        cards |> List.tryFind (fun c -> c.Identity.Id = id)

    /// Every card as one canonical file: the bytes of `conformance/cards/compute-math-cards.json`.
    let document: string = MethodCard.document cards
