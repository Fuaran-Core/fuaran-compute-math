### The five pinned-numerics packages are produced by this repository, on their own version line (Phase 804, `D804.1`) — additive

**What changed.** `Fuaran.Compute.Solvers`, `Fuaran.Compute.Elementary`, `Fuaran.Compute.Distributions`,
`Fuaran.Compute.LinearAlgebra` and `Fuaran.Compute.Regression` are built, tested and packed here, carried from the
Fuaran.Core.Compute repository with their history. Their public surface, their wire bytes and their law vectors are
the ones that repository's `0.54.0` draft carries, byte for byte: the baselines under `api/` and `api/wire/` and the
files under `conformance/laws/` were carried, not re-derived. Each package now carries its XML documentation, its
symbols as a snupkg, SourceLink and its `fable/` sources, as it did there. `Fuaran.Compute.Elementary`'s package
description now names the one package it references, `Fuaran.Compute.Solvers`, where it said FSharp.Core alone.

**Why.** So that a breaking change to the dataframe layer no longer moves the version of the mathematics, and a change
here no longer moves the dataframe's (`D804.1`).

**What a consumer must do.** Nothing in its code: the ids and the namespaces are unchanged. A consumer that pins these
packages at `0.55.0` or above restores them from this repository's releases; `0.54.0` and below remain the previous
producer's.
