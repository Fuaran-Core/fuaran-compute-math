module Fuaran.Compute.Tests.Program

open Expecto
open Fuaran.Compute.Distributions
open Fuaran.Compute.Regression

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
    // Phase 629: the bounds table of the family vectors, from the references they carry: what
    // `DistributionsFamilyReferences.referenceUlps` holds.
    | "--distributions-family-bounds" :: rest ->
        match rest with
        // every referenced vector's own distance, the worst first
        | "vectors" :: _ ->
            for id, key, distance in
                DistributionsVectors.familyDistances ()
                |> List.sortByDescending (fun (_, _, distance) -> distance) do
                printfn "%d %s %s" distance key id
        | _ ->
            for line in DistributionsVectors.familyBounds () do
                printfn "%s" line

        0
    // Phase 629: the drawn sample the accuracy is measured over (D629.1 item 9), `<count>` values a
    // family (1000 where none is given):
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --distributions-measure-cases > answers.txt
    //   python tests/Fuaran.Compute.Math.Tests/DistributionsReference/distributions_reference.py check < answers.txt
    | "--distributions-measure-cases" :: rest ->
        let count =
            match rest with
            | n :: _ -> int n
            | [] -> 1000

        for line in DistributionsSample.measureCases count do
            printfn "%s" line

        0
    // Phase 629 (D629.2): what moving Glm's unit deviance onto the distributions would do to its bits.
    // For each family of `Glm` that has a distribution here, over `<count>` seeded pairs of a response
    // and a mean (1000 where none is given): the deviance read from the distributions,
    // `2 (logLikelihood at the saturated mean - logLikelihood at the mean)`, against `Glm.unitDeviance`.
    // Prints, a family a line, how many pairs differ in a bit and the largest distance in units in the
    // last place.
    | "--distributions-glm-moves" :: rest ->
        let count =
            match rest with
            | n :: _ -> int n
            | [] -> 1000

        let g = Fuaran.Compute.Elementary.Rng.ofSeed 629L 100

        let uniform () =
            Fuaran.Compute.Elementary.Rng.uniform53 g

        let positive () = 0.05 + 40.0 * uniform ()
        let whole () = float (int (60.0 * uniform ()))

        let continuous (d: Continuous) (y: float) = Continuous.logPdf d y
        let discrete (d: Discrete) (y: float) = Discrete.logPmf d (int y)

        // family, a response, and the log-likelihood of that response at a mean
        let families: (string * GlmFamily * (unit -> float) * (float -> float -> float)) list =
            [ "Gaussian",
              GlmFamily.Gaussian,
              (fun () -> 80.0 * uniform () - 40.0),
              (fun mu y -> continuous (Continuous.Normal(mu, 1.0)) y)
              "Poisson", GlmFamily.Poisson, whole, (fun mu y -> discrete (Discrete.Poisson mu) y)
              "Gamma", GlmFamily.Gamma, positive, (fun mu y -> continuous (Continuous.Gamma(1.0, mu)) y)
              "Binomial",
              GlmFamily.Binomial,
              (fun () -> if uniform () < 0.5 then 0.0 else 1.0),
              (fun mu y -> discrete (Discrete.Bernoulli mu) y)
              "NegativeBinomial (theta 2.5)",
              GlmFamily.NegativeBinomial(Some 2.5),
              whole,
              (fun mu y -> discrete (Discrete.NegativeBinomial(2.5, 2.5 / (2.5 + mu))) y) ]

        for name, family, response, logLikelihood in families do
            let mutable differing = 0
            let mutable worst = 0L

            for _ in 1..count do
                let y = response ()

                let mu =
                    match family with
                    | GlmFamily.Binomial -> 0.02 + 0.96 * uniform ()
                    | GlmFamily.Gaussian -> 80.0 * uniform () - 40.0
                    | _ -> positive ()

                // The saturated mean is the response itself, and the likelihood there is one where the
                // family has no distribution at it (a Poisson or negative binomial mean of zero, a
                // Bernoulli probability of zero or one, each a point mass at the response).
                let saturated =
                    match family with
                    | GlmFamily.Gaussian
                    | GlmFamily.Gamma -> logLikelihood y y
                    | GlmFamily.Binomial -> 0.0
                    | _ -> if y = 0.0 then 0.0 else logLikelihood y y

                let swapped = 2.0 * (saturated - logLikelihood mu y)
                let held = Glm.unitDeviance family y mu
                let apart = ElementaryVectors.ulpsApart swapped held

                if apart <> 0L then
                    differing <- differing + 1

                if apart > worst then
                    worst <- apart

            printfn "%s: %d of %d pairs differ, the worst by %d ulps" name differing count worst

        0
    // Phase 629: nanoseconds a value over the same sample, by operation and family, on .NET. The node
    // figures are `node LinearAlgebraNode.js --distributions-cost` over the Fable build of the node leg.
    | "--distributions-cost" :: _ ->
        let clock = System.Diagnostics.Stopwatch.StartNew()
        let now () = clock.Elapsed.TotalMilliseconds
        // Once unmeasured, so the figures are of compiled code.
        DistributionsSample.cost now 200 2 |> ignore

        for name, nanoseconds in DistributionsSample.cost now 200 20 do
            printfn "%s %.0f" name nanoseconds

        0
    // compute#9: the drawn sample the vector algebra's accuracy is measured over (D1000009.1 item 10),
    // `<count>` inputs an operation (1000 where none is given):
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --vector-measure-cases > sample.json
    //   python tests/Fuaran.Compute.Math.Tests/VectorAlgebraReference/vector_reference.py --summary sample.json
    | "--vector-measure-cases" :: rest ->
        let count =
            match rest with
            | n :: _ -> int n
            | [] -> 1000

        printf "%s" (VectorAlgebraVectors.measureDocument count)
        0
    // compute#9: nanoseconds an operation of the vector algebra on .NET, on its struct records, on reference
    // records and on plain arrays (D1000009.1 item 9). The node figures are
    // `node LinearAlgebraNode.js --vector-cost` over the Fable build of the node leg.
    | "--vector-cost" :: _ ->
        let clock = System.Diagnostics.Stopwatch.StartNew()
        let now () = clock.Elapsed.TotalMilliseconds
        // Once unmeasured, so the figures are of compiled code.
        VectorAlgebraVectors.cost now 20000 1 |> ignore
        let rows, _ = VectorAlgebraVectors.cost now 20000 20

        for name, nanoseconds in rows do
            printfn "%s %.1f" name nanoseconds

        0
    // Phase 19: milliseconds a call of a limited least-squares solve and of the plain one on .NET, at 150 rows by
    // 10 and by 40 columns (D1000019.1 item 8). The node figures are `node LinearAlgebraNode.js --limited-cost`
    // over the Fable build of the node leg.
    | "--limited-cost" :: _ ->
        let clock = System.Diagnostics.Stopwatch.StartNew()
        let now () = clock.Elapsed.TotalMilliseconds
        // Once unmeasured, so the figures are of compiled code.
        RegressionVectors.limitedCost now [ 10; 40 ] 101 |> ignore

        for name, milliseconds in RegressionVectors.limitedCost now [ 10; 40 ] 101 do
            printfn "%s %.3f" name milliseconds

        0
    // The negative binomial's count sums, ψ(θ+y) − ψ(θ), ψ′(θ) − ψ′(θ+y) and the log-gamma remainder, at
    // `<draws>` points (10000 where none is given): `closed` over θ's bracket and the counts from the closed
    // form's threshold to the largest float, a grid and then drawn pairs; `drawn` at drawn pairs only, with full
    // random mantissas, dense where the error is largest; `finite` the finite sums below 2^16 instead:
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --count-sums-cases drawn 2400000 > drawn.txt
    //   python tests/Fuaran.Compute.Math.Tests/fixtures/glm-reference/count_sums_reference.py check < drawn.txt
    | "--count-sums-cases" :: rest ->
        let mode, draws =
            match rest with
            | mode :: n :: _ -> mode, int n
            | mode :: _ -> mode, 10000
            | [] -> "closed", 10000

        for line in GlmSolversTests.countSumCases mode draws do
            printfn "%s" line

        0
    // Half the negative binomial's unit deviance at `<draws>` points (D1000018.1), for its reference:
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --half-deviance-cases 200000 > drawn.txt
    //   python tests/Fuaran.Compute.Math.Tests/fixtures/glm-reference/large_counts_reference.py deviance < drawn.txt
    | "--half-deviance-cases" :: rest ->
        let draws =
            match rest with
            | n :: _ -> int n
            | [] -> 10000

        for line in GlmSolversTests.halfDevianceCases draws do
            printfn "%s" line

        0
    // Half the unit deviances of Poisson, Gamma, Tweedie and the binomial at `<draws>` points (D1000022.1), for
    // their reference:
    //   dotnet run --project tests/Fuaran.Compute.Math.Tests -- --unit-deviance-cases 60000 > drawn.txt
    //   python tests/Fuaran.Compute.Math.Tests/fixtures/glm-reference/stopping_reference.py deviance < drawn.txt
    | "--unit-deviance-cases" :: rest ->
        let draws =
            match rest with
            | n :: _ -> int n
            | [] -> 10000

        for line in GlmSolversTests.unitDevianceCases draws do
            printfn "%s" line

        0
    | _ -> runTestsInAssemblyWithCLIArgs [] argv
