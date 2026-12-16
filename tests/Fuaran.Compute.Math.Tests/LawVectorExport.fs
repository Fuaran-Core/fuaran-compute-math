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

    /// Every law set this repository emits, as (path under `corpusDir`, rendered bytes) — the one
    /// list `write` walks, so a family added here cannot be rendered and then forgotten by the
    /// writer. Five sets: the linear-algebra package's answers over its authored hard inputs
    /// (Phase 590), the elementary package's over its own (Phase 593; their own file since Phase 630,
    /// with the special functions' vectors since Phase 631), the regression package's (Phase 591; their
    /// own file since Phase 632), the solvers package's over its authored functions (Phase 633), and the
    /// distributions package's over its authored hard inputs (Phase 618).
    let emitted (corpusDir: string) : (string * string) list =
        [ Path.Combine(familyDir corpusDir, LinearAlgebraVectors.fileName), LinearAlgebraVectors.render ()
          Path.Combine(familyDir corpusDir, ElementaryVectors.fileName), SpecialVectors.render ()
          Path.Combine(familyDir corpusDir, RegressionVectors.fileName), RegressionVectors.render ()
          Path.Combine(familyDir corpusDir, SolversVectors.fileName), SolversVectors.render ()
          Path.Combine(familyDir corpusDir, DistributionsVectors.fileName), DistributionsVectors.render () ]

    /// Write the vectors with LF endings, whatever the host platform — each file is byte-compared on
    /// .NET and under node, on three operating systems.
    let write (corpusDir: string) : unit =
        Directory.CreateDirectory(familyDir corpusDir) |> ignore

        for path, text in emitted corpusDir do
            File.WriteAllText(path, text)
