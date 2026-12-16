module Fuaran.Compute.Tests.Program

open Expecto

/// Where an exporter writes: the directory named after the flag, else this repository's
/// committed `conformance/`. A following flag is not a directory.
let private emitTarget (rest: string list) : string =
    match rest with
    | dir :: _ when not (dir.StartsWith "--") -> dir
    | _ -> OwnedConformance.root ()

[<EntryPoint>]
let main argv =
    match List.ofArray argv with
    // Write the law sets this repository is the reference for — each package's answers over its
    // authored inputs:
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws [<dir>]
    // With no argument the target is THIS repository's committed `conformance/` — the source of
    // truth the default suite certifies against. Deliberately a flag rather than a test side-effect:
    // the suite COMPARES and names this command.
    | "--emit-laws" :: rest ->
        let dir = emitTarget rest
        LawVectorExport.write dir

        for path, _ in LawVectorExport.emitted dir do
            printfn "Wrote %s" path

        0
    // The lines the special functions' reference script reads (Phase 631), one per vector that carries
    // a reference:
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --special-reference-cases > cases.txt
    //   python tests/Fuaran.Compute.Math.Tests/SpecialReference/special_reference.py references < cases.txt
    // whose output is what `SpecialVectors.references` holds.
    | "--special-reference-cases" :: _ ->
        for line in SpecialVectors.referenceCases () do
            printfn "%s" line

        0
    // The lines the distributions' reference script reads (Phase 618), one per vector that carries a
    // reference:
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --distributions-reference-cases > cases.txt
    //   python tests/Fuaran.Compute.Math.Tests/DistributionsReference/distributions_reference.py references < cases.txt
    // whose output is what `DistributionsVectors.references` holds.
    | "--distributions-reference-cases" :: _ ->
        for line in DistributionsVectors.referenceCases () do
            printfn "%s" line

        0
    | _ -> runTestsInAssemblyWithCLIArgs [] argv
