# Contributing to Fuaran.Compute.Math

Thanks for your interest. This repository produces pinned numerics for F# and Fable — root finding and
minimisation, the elementary and special functions, probability distributions, dense linear algebra and regression —
each written so that its answers are the same bits on .NET, under Fable and in every host that transcribes it, over
the [Fuaran.Core](https://github.com/Fuaran-Core/fuaran-core) substrate, which it consumes by package.

## Building and testing

Requirements: the .NET SDK pinned in [`global.json`](global.json), and node on `PATH` (the suite runs every law
family and renders every vector document under node, through the Fable compiler the tool manifest pins).

```powershell
./run.ps1            # restore tools, format, sweep, build, test
./verify.ps1         # format-check + publication sweep + build + tests (the green gate)
./verify.ps1 -Configuration Release   # the same in Release, as the publish workflow runs it
```

A change is ready to propose when `./verify.ps1` is green.

## Coding standards

- **F# formatting is Fantomas.** Run `./run.ps1` (or `dotnet fantomas src tests`) before every
  commit; `./verify.ps1` fails on unformatted code.
- **One pinned order.** Every function is `+ − × ÷`, comparisons and the correctly rounded square root in one written
  order, with no fused multiply-add and no host mathematics call; the source-reading tests refuse a host call.
- **FSharp.Core only, Fable-clean** for every package: no `System.Text.Json`, no host or native
  dependency. `fable-exclusions.json` records any package deliberately off that surface, and why;
  it is empty.
- **The substrate by package, and only two packages of it.** `Fuaran.Core.Column` and `Fuaran.Core.Wire`, at the one
  `FuaranCoreVersion` pin, and only `LinearAlgebra` and `Regression` take them. The `Compute boundary` tests refuse
  anything more; a change that needs more is a design conversation, not a reference.
- **A moved answer is a moved vector.** A change that moves an answer re-emits the law vectors
  (`dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws`) in the same commit, and says why.
- **Public-surface moves are classified, not argued.** A change to a package's public contract
  regenerates its baseline under `api/` (`CORE_APPROVE_API=1 dotnet run --project
  tests/Fuaran.Compute.Math.Tests`) in the same commit, and records the change under the standing
  version, as below.
- **A change records itself in one new file.** Its entry is
  `docs/releases/<standing version>/phase-<n>.md`, `<n>` the phase's number zero-padded to four digits
  (`change-<slug>.md` where no phase made it): the entry's `###` heading with its class, then its body. It
  edits no other entry. The layout is [`docs/releases/README.md`](docs/releases/README.md); the contract it records
  against is [`STABILITY.md`](STABILITY.md).
- **A decision is a file of its own, named for the phase that made it.** A change that decides something
  writes `docs/decisions/D<phase>.<n>.md`, `<phase>` zero-padded to four digits and `<n>` counting that phase's
  decisions from `1`, headed `# D<phase>.<n>: <title>` with `**Date:** <yyyy-mm-dd>. **Phase:** <phase>.` on
  its third line, and cites it `D<phase>.<n>` without the padding (`D804.1`). A `DECISIONS.md` `D<n>` citation in a
  carried source names the record of the repository these packages were cut from ([`D804.1`](docs/decisions/D0804.1.md)).

A change that adds a public surface should add or extend a law family that certifies it.

## Developer Certificate of Origin (DCO)

Contributions are accepted under the [Developer Certificate of Origin](https://developercertificate.org/).
Sign off every commit with `git commit -s`, certifying you wrote the change (or otherwise have the
right to submit it) under the project's Apache-2.0 license:

```
Signed-off-by: Your Name <you@example.com>
```

## Pull requests

Keep PRs focused and describe what changed and why. Make sure `./verify.ps1` passes. By contributing
you agree that your contribution is licensed under the Apache License, Version 2.0.
