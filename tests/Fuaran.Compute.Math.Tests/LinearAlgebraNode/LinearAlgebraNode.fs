/// Phase 590 — the node leg of the linear-algebra package: `LinearAlgebraLaws.laws` at the seed and
/// count the .NET suite runs, then the hard-input law-vector document rendered under JavaScript. Since
/// Phase 630 it runs the elementary package's leg too: `ElementaryLaws.laws` at the same seed and
/// count, and `elementary-laws.json` rendered beside the linear-algebra document; and since Phase 632
/// the regression package's: `RegressionLaws.laws` and `regression-laws.json`; and since Phase 633 the
/// solvers package's: `SolversLaws.laws` and `solvers-laws.json`; since Phase 618 the
/// distributions package's: `DistributionsLaws.laws` and `distributions-laws.json`; and since compute#2 the
/// probability package's: `ProbabilityLaws.laws` and `probability-laws.json`; and since compute#4 the queueing
/// package's: `QueueingLaws.laws` and `queueing-laws.json`.
///
///   dotnet fable LinearAlgebraNode.fsproj -o <out>; node <out>/LinearAlgebraNode.js
///
/// Prints each law's verdict, each document between `BEGIN` and `END` marker lines, and "linear
/// algebra laws under node: held"; exits 0 when every law held, 1 otherwise. The suite compares the
/// documents with the committed files, so the vectors are held on this host byte for byte.
///
/// Since Phase 629, `node <out>/LinearAlgebraNode.js --distributions-cost` prints instead the cost of
/// the distributions' operations on this host, nanoseconds a value by operation and family over the
/// drawn sample (`DistributionsSample.cost`, D629.1 item 9), and runs no law; and since compute#5,
/// `--factor-cost` prints the cost of the factorizations, milliseconds a call at orders 50 and 200
/// (`LinearAlgebraVectors.factorCost`, D1000005.1 item 12), and runs no law.
module Fuaran.Compute.Tests.LinearAlgebraNode

#if FABLE_COMPILER
open Fable.Core
open Fuaran.Compute.Elementary
open Fuaran.Compute.LinearAlgebra
open Fuaran.Compute.Regression
open Fuaran.Compute.Solvers
open Fuaran.Compute.Distributions
open Fuaran.Compute.Probability
open Fuaran.Compute.Queueing
open Fuaran.Compute.Tests

/// Sets the exit code and lets node exit once stdout drains. `process.exit` would end the process at once,
/// and on a POSIX pipe stdout is written asynchronously, so a transcript longer than the pipe buffer loses its
/// tail — the "held" line first. That happened once the elementary document joined the leg (Phase 631).
[<Emit("process.exitCode = $0")>]
let private exit (code: int) : unit = jsNative

[<Emit("process.argv.includes($0)")>]
let private argued (flag: string) : bool = jsNative

[<Emit("performance.now()")>]
let private now () : float = jsNative

let private factorCostOnly = argued "--factor-cost"
let private costOnly = argued "--distributions-cost" || factorCostOnly

if factorCostOnly then
    // Once unmeasured, so the figures are of compiled code.
    LinearAlgebraVectors.factorCost now [ 50; 200 ] 1 |> ignore

    for name, milliseconds in LinearAlgebraVectors.factorCost now [ 50; 200 ] 20 do
        printfn "%s %.3f" name milliseconds
elif costOnly then
    // Once unmeasured, so the figures are of compiled code.
    DistributionsSample.cost now 200 2 |> ignore

    for name, nanoseconds in DistributionsSample.cost now 200 20 do
        printfn "%s %.0f" name nanoseconds

let private failures =
    if costOnly then
        []
    else
        LinearAlgebraLaws.laws 590 200
        @ ElementaryLaws.laws 590 200
        @ RegressionLaws.laws 590 200
        @ SolversLaws.laws 590 200
        @ DistributionsLaws.laws 590 200
        @ ProbabilityLaws.laws 590 200
        @ QueueingLaws.laws 590 200
        |> List.choose (fun (name, verdict) ->
            match verdict with
            | Ok() -> None
            | Error why -> Some(name + ": " + why))

if not costOnly then
    for f in failures do
        printfn "FAILED %s" f

    printfn "BEGIN %s" LinearAlgebraVectors.fileName
    printfn "%s" (LinearAlgebraVectors.render ())
    printfn "END %s" LinearAlgebraVectors.fileName

    printfn "BEGIN %s" ElementaryVectors.fileName
    printfn "%s" (SpecialVectors.render ())
    printfn "END %s" ElementaryVectors.fileName

    printfn "BEGIN %s" RegressionVectors.fileName
    printfn "%s" (RegressionVectors.render ())
    printfn "END %s" RegressionVectors.fileName

    printfn "BEGIN %s" SolversVectors.fileName
    printfn "%s" (SolversVectors.render ())
    printfn "END %s" SolversVectors.fileName

    printfn "BEGIN %s" DistributionsVectors.fileName
    printfn "%s" (DistributionsVectors.render ())
    printfn "END %s" DistributionsVectors.fileName

    printfn "BEGIN %s" ProbabilityVectors.fileName
    printfn "%s" (ProbabilityVectors.render ())
    printfn "END %s" ProbabilityVectors.fileName

    printfn "BEGIN %s" QueueingVectors.fileName
    printfn "%s" (QueueingVectors.render ())
    printfn "END %s" QueueingVectors.fileName

    printfn "linear algebra laws under node: %s" (if List.isEmpty failures then "held" else "FAILED")
    exit (if List.isEmpty failures then 0 else 1)
#endif
