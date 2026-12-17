namespace Fuaran.Compute.Tests

// ============================================================================
//  The export of the five packages' law vectors: each package's answers over
//  its authored inputs, rendered by the package's own vector module and written
//  to this repository's committed `conformance/laws/`. The suite compares each
//  committed file with a fresh rendering on .NET and under node; this module is
//  what `--emit-laws` writes when an answer is meant to move.
// ============================================================================

module LawVectorExport =

    open System.IO

    /// The family directory under the target. The directory name is the interface — hosts resolve
    /// `laws/` — so it is named once here.
    let familyDirName = "laws"

    let familyDir (corpusDir: string) : string = Path.Combine(corpusDir, familyDirName)

    /// Every law set this repository emits, and its method cards, as (path under `corpusDir`, rendered
    /// bytes) — the one
    /// list `write` walks, so a family added here cannot be rendered and then forgotten by the
    /// writer. Six sets: the linear-algebra package's answers over its authored hard inputs
    /// (Phase 590), the elementary package's over its own (Phase 593; their own file since Phase 630,
    /// with the special functions' vectors since Phase 631), the regression package's (Phase 591; their
    /// own file since Phase 632), the solvers package's over its authored functions (Phase 633), the
    /// distributions package's over its authored hard inputs (Phase 618), the probability package's
    /// over its authored chains (compute#2), the queueing package's over its authored networks (compute#4), and the vector-algebra package's over its
    /// authored vectors, matrices, quaternions and transforms (compute#9); and the numbers package's, over
    /// authored complex, dual, polynomial and rational inputs (compute#7).
    let emitted (corpusDir: string) : (string * string) list =
        [ Path.Combine(familyDir corpusDir, LinearAlgebraVectors.fileName), LinearAlgebraVectors.render ()
          Path.Combine(familyDir corpusDir, ElementaryVectors.fileName), SpecialVectors.render ()
          Path.Combine(familyDir corpusDir, RegressionVectors.fileName), RegressionVectors.render ()
          Path.Combine(familyDir corpusDir, SolversVectors.fileName), SolversVectors.render ()
          Path.Combine(familyDir corpusDir, DistributionsVectors.fileName), DistributionsVectors.render ()
          Path.Combine(familyDir corpusDir, ProbabilityVectors.fileName), ProbabilityVectors.render ()
          // compute#4: the queue and the networks.
          Path.Combine(familyDir corpusDir, QueueingVectors.fileName), QueueingVectors.render ()
          // compute#9: the vectors, matrices, quaternions and transforms.
          Path.Combine(familyDir corpusDir, VectorAlgebraVectors.fileName), VectorAlgebraVectors.render ()
          // compute#7: complex, dual, polynomial and rational arithmetic.
          Path.Combine(familyDir corpusDir, NumbersVectors.fileName), NumbersVectors.render ()
          // compute#1: the method cards of the packages, one canonical file (D1000001.1).
          Path.Combine(corpusDir, DescribeTests.cardsDirName, DescribeTests.cardsFileName),
          Fuaran.Compute.Describe.MathCards.document ]

    /// Write the vectors with LF endings, whatever the host platform — each file is byte-compared on
    /// .NET and under node, on three operating systems.
    ///
    /// The cards are refused, and nothing is written, when a card's definition moved and its version did
    /// not: a new definition is a new version (D1000001.1).
    let write (corpusDir: string) : unit =
        let cards =
            Path.Combine(corpusDir, DescribeTests.cardsDirName, DescribeTests.cardsFileName)

        if File.Exists cards then
            match DescribeTests.unversioned (File.ReadAllText cards) Fuaran.Compute.Describe.MathCards.cards with
            | [] -> ()
            | moved -> failwithf "raise the version of each card whose definition moved: %s" (String.concat "; " moved)

        for path, text in emitted corpusDir do
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, text)
