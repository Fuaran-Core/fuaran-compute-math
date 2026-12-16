module Fuaran.Compute.Tests.OwnedConformance

// ---------------------------------------------------------------------------
// Where the conformance vectors THIS repository emits live: the committed
// `conformance/` directory at the repository root, which the suite reads and
// `--emit-laws` writes. Resolved from the repository's own root marker, so a
// linked worktree reads ITS OWN copy rather than the main tree's.
// ---------------------------------------------------------------------------

/// The directory at the repository root that holds the families this repository emits.
[<Literal>]
let dirName = "conformance"

/// The committed `conformance/` directory of the checkout this binary was built from.
let root () : string = Snapshots.repoFile dirName
