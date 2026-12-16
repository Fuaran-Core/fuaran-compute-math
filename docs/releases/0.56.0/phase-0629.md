### The standard continuous and discrete distributions, as values: `Fuaran.Compute.Distributions` (Phase 629, `D629.1`) — additive

**What changed.** `Fuaran.Compute.Distributions` gains the distribution as a value. Two closed unions, `Continuous`
(`Normal`, `LogNormal`, `Gamma`, `Beta`, `Weibull`, `StudentT`, `ChiSquare`, `FisherF`, `Uniform`) and `Discrete`
(`Bernoulli`, `Binomial`, `Poisson`, `NegativeBinomial`, `Geometric`, `Hypergeometric`), each case carrying its
parameters; a constructor a family in the module of its kind (`Continuous.gamma shape scale`,
`Discrete.binomial n p`, and `Continuous.exponential`, `Continuous.erlang` and `Discrete.negativeBinomialOfMean` for
the second names of a family), answering the value or a `ParameterError` that names the parameter it refuses;
`validate`, the same rule over a value built from a case directly; and one set of operations over every family:
`logPdf` and `pdf` (`logPmf` and `pmf`), `cdf`, `sf`, `quantile`, `mean`, `variance`, `skewness`, `excessKurtosis`,
and the seeded draws `sample` and `sampleN` over an `Rng.Stream`. Every operation is `Pinned`: forty-two new rows of
`DistributionsOperations.exactness`, each with its method card in `Fuaran.Compute.Describe` (159 cards now). The law
family is fifteen laws, and `conformance/laws/distributions-laws.json` gains the family vectors after the existing
rows. The four families' functions (`Normal`, `StudentT`, `ChiSquare`, `FisherF`) are unchanged, bit for bit, and a
value of one of those families answers as they do.

**Why.** So that a likelihood, a tail probability, a critical value or a seeded draw of a standard family can be
read from one pinned place and be the same bits on every host, where a caller had to write its own or read a host
library whose answers differ ([`D629.1`](../../decisions/D0629.1.md), which also states the measured accuracy and
cost of each family). The generalised linear models are not moved onto the values:
[`D629.2`](../../decisions/D0629.2.md) measures the bits that would move.

**The class.** The surface baseline classes this change additive: two new types with their modules, and nothing
that existed moved. It rides the `0.56.0` draft, which is already a minor step past `v0.55.0`. What it introduces is
not additive to extend: the unions are closed, so a family added later is a new case, breaks an exhaustive match,
and ships as a minor version while the line is below `1.0` (`D629.1` item 11).

**What a consumer must do.** Nothing: no existing surface moved. A consumer adopting the values builds one with a
constructor and handles its `Result`; a draw needs a stream from `Rng.ofSeed`.
