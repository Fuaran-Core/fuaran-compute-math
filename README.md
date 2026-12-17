# Fuaran.Compute.Math

Pinned numerics for F# and Fable: root finding, minimisation and damped iteration; the elementary and special
functions; the normal, Student's t, chi-square and Fisher's F distributions; a dense column-major linear-algebra
contract; least squares and generalised linear models over it; and discrete-time Markov chains — with a method card
for every method they publish.
**Every function is written in one pinned order**
— `+ − × ÷`, comparisons and the correctly rounded square root, with no fused multiply-add and no host mathematics
call — so its answers are the same bits on .NET, under Fable and in every host that transcribes it, and a law-vector
document per package holds those bits on .NET and under node.

FSharp.Core-only and Fable-clean (all but the method cards, `Fuaran.Compute.Describe`, which is .NET only), over two packages of the [Fuaran.Core](https://github.com/Fuaran-Core/fuaran-core)
substrate. Apache-2.0.

These packages shipped from the [Fuaran.Core.Compute](https://github.com/Fuaran-Core/fuaran-core-compute) repository
through `0.53.0` (and its `0.54.0` draft), beside its dataframe packages, and are produced here from `0.55.0` on a
version line of their own. **The package ids and the namespaces are unchanged**: a consumer changes no `open` and no
reference, only the producer it restores from. Why they moved is [`D804.1`](docs/decisions/D0804.1.md).

## Packages

| Package | What it owns | Built over |
|---|---|---|
| **`Fuaran.Compute.Solvers`** | pinned root finding, one-dimensional minimisation and damped iteration at the bottom of the graph, generic over the caller's functions (`DECISIONS.md` D77): `StoppingRule`, the one value every solver takes (a cap and a test from a closed set: an absolute step, a relative change against a stated floor, a bracket width in units in the last place, a function value of exactly zero), with the answer naming the arm that stopped it and the iteration, and a cap reached answered as `NotConverged`, never as a convergence; `Root.bisect`; `Root.bracketedNewton` (Newton's step from the caller's `f` and `f′`, kept inside a bracket every iteration narrows, the midpoint taken instead when a step leaves the bracket or the last narrowing fell short of the fraction the caller states); `Root.integerSearch` (the smallest integer in a bracket at which a rising function reaches a target); `Minimise.goldenSection`, its two constants written as literals; and `Damped.iterate`, the accept-or-halve loop of an iteratively reweighted fit, given the caller's step, admissibility test, objective and midpoint. Each is `+ − × ÷` and comparisons in one order, with no fused multiply-add and no host mathematics call, so a solver given pinned functions makes the same decisions and answers the same bits on every host; every refusal is named (`RuleInvalid`, `BracketInvalid`, `NotFinite`, `NotConverged`, `StepRefused`, `HalvingExhausted`). `SolversOperations.exactness` classifies every operation and `SolversLaws.laws` is the law family | FSharp.Core only |
| **`Fuaran.Compute.Elementary`** | the scalar pinned mathematics, one step above `Solvers` at the bottom of the graph (`DECISIONS.md` D52, D74): `Elementary.exp`, `ln`, `log10` and the float-exponent `pow`, each answered first by D43's special-value table (`expTable`, `lnTable`, `powTable`, published as data), and `erfc` with the normal distribution, density and quantile (`normalCdf`, `normalDensity`, `normalQuantile`, D58) — each one argument reduction and one polynomial in `+ − × ÷` and comparisons, within one ulp of the true value and byte-identical on every host that transcribes it; the pinned `sin`, `cos`, `sinCos`, `atan` and `atan2` (D84), each behind its own table (`sinTable`, `cosTable`, `atanTable`, `atan2Table`, IEEE 754's quadrant table in full), the argument reduced exactly at every finite double so a large one is answered as accurately as a small one, each form chosen by measurement against a fifty-digit reference and within one unit in the last place over the measured sample (a wider search of each function's worst inputs finds none a whole unit from the true value: D84 item 9); the pinned SplitMix64 generator `Rng` (`ofSeed`, `next`, `uniform53`, `below`, D76), computed in 16-bit limbs so every host draws the same bits; the pinned special functions `Special` (`gammaLn`, `gamma`, `betaLn`, `beta`, `regularizedGammaP`, `regularizedGammaQ`, `regularizedBeta`, `inverseRegularizedBeta`, `polygamma`, `digamma`, `trigamma`, D78, and the incomplete beta function's complement and its inverse, `regularizedBetaComplement` and `inverseRegularizedBetaComplement`, D81), each chosen by measurement against a fifty-digit reference with its accuracy stated by range, and the module where the next special function lands; every operation's exactness class (`ElementaryOperations.exactness`) and `ElementaryLaws.laws`; no fused multiply-add and no host mathematics call | `Solvers` |
| **`Fuaran.Compute.Distributions`** | pinned probability distributions over the special functions (`DECISIONS.md` D79): the cumulative distribution function and the quantile of the standard normal (`Normal.cdf`, `Normal.quantile`, which are `Elementary`'s `normalCdf` and `normalQuantile` under the distribution's name), Student's t (`StudentT.cdf ν x`, `StudentT.quantile ν p`), the chi-square (`ChiSquare.cdf k x`, `ChiSquare.quantile k p`) and Fisher's F (`FisherF.cdf d1 d2 x`, `FisherF.quantile d1 d2 p`), at any degrees of freedom above zero, an integer or not. Each is `+ − × ÷ √`, comparisons and `Elementary`'s pinned functions in one order, so it answers the same bits on every host that transcribes it: the t and the F read the incomplete beta function, its complement and their inverses (D81) and iterate nothing; the chi-square quantile is `Root.bracketedNewton` on the incomplete gamma function under a stated `StoppingRule`. A lower tail keeps its relative accuracy, a quantile is odd about one half bit for bit, and the special-value table is stated on each function (NaN for a parameter that is not above zero and finite and for a probability outside `[0, 1]`; the distribution's bounds at `p = 0` and `p = 1`). The accuracy is measured against a fifty-digit reference and stated by range in D79 and, re-measured to a million degrees of freedom, in D81; it inherits the special functions' own. **The distribution as a value** (Phase 629, [`D629.1`](docs/decisions/D0629.1.md)): two closed unions, `Continuous` (`Normal`, `LogNormal`, `Gamma`, `Beta`, `Weibull`, `StudentT`, `ChiSquare`, `FisherF`, `Uniform`) and `Discrete` (`Bernoulli`, `Binomial`, `Poisson`, `NegativeBinomial`, `Geometric`, `Hypergeometric`), a constructor a family that refuses an invalid parameter by name (`Continuous.gamma shape scale`, `Discrete.binomial n p`; the exponential, the Erlang and the negative binomial by mean and dispersion are constructors of their family), and one set of operations over every family: `logPdf` and `pdf` (`logPmf` and `pmf`), `cdf`, `sf`, `quantile`, `mean`, `variance`, `skewness`, `excessKurtosis`, and the seeded draws `sample` and `sampleN` over an `Rng.Stream`. The survival function and the upper quantiles read the complementary kernels, a density at a large parameter its saddle-point form, a discrete quantile is the smallest count that reaches the probability (`Root.integerSearch`), and a draw is the quantile at the stream's next uniform number, so a seed replays on every host. A `StudentT`, `ChiSquare` or `FisherF` value answers as the functions above do, bit for bit. The unions are closed: a family added later is a new case and a minor version, never an additive change. The measured accuracy and cost of every family are in D629.1; the generalised linear models keep their own deviances ([`D629.2`](docs/decisions/D0629.2.md)). Any host that needs a pinned likelihood, tail probability, critical value or seeded draw of a standard family reads it here. `DistributionsOperations.exactness` classifies every operation and `DistributionsLaws.laws` is the law family; no fused multiply-add and no host mathematics call | `Solvers`, `Elementary` |
| **`Fuaran.Compute.LinearAlgebra`** | a small dense linear-algebra contract in which every operation runs in one pinned floating-point order, so its answers are byte-identical on .NET, under Fable and in every host that ports it (`DECISIONS.md` D49, D50): an opaque immutable column-major `Matrix` (`Matrix.init` / `identity` / `ofColumns` / `column` / `transpose`), vectors as the substrate's `Vector<float>` (a float column is an input without a copy), levels 1 to 3 in module `Blas` (`dot`, `axpy`, `scale`, `add`, `sub`, the scaled `norm2`, `gemv` in column-axpy order, `gemm` in per-element `k` order, `gram`), the checked `UpperTriangular` with `solveUpper` / `solveUpperT`, the one `Givens` rotation, the batch `QR.householder` / `QR.pivoted` with D49's one rank rule, the bit-exact matrix codec `LinAlgWire` (D51), the full discrete convolution `Signal.convolve` as a direct sum in index order, the one convolution in the repository (compute#3, D1000003.1), the Cholesky and LU factorisations of a square matrix at an exact per-column unit scale — `Cholesky.factor` / `solve`, `LU.factor` with partial pivoting (the lowest row on a tie) / `solve` / `solveTransposed`, and `LU.determinant` as a sign, a significand and a binary exponent that cannot overflow — refused by name in `FactorError`, with a wire form for each factor (compute#5, D1000005.1), typed `LinAlgError`s, canonical NaN out, every operation's exactness class (`Operations.exactness`), and `LinearAlgebraLaws.laws`; matrix operations only, depending on no other package here (D75); no fused multiply-add on any host | `Fuaran.Core.Column`, `Fuaran.Core.Wire` |
| **`Fuaran.Compute.Regression`** | regression modelling over the matrix operations, every answer byte-identical on .NET, under Fable and in every host that ports it (`DECISIONS.md` D49, D75): least squares by a streaming Givens QR (`QRAccumulator`: O(p²) state, weighted rows, `LeastSquares.ofAccumulator` / `solve` with aliased columns reported), its bit-exact codec `RegressionWire` so a primed fit survives a restart (D51), generalised linear models by IRLS in `Glm` over `Fuaran.Compute.Elementary`'s pinned functions (`Glm.fit`, `Glm.nullDeviance`: Gaussian, Poisson, quasi-Poisson, Gamma, Tweedie, binomial, quasi-binomial, inverse Gaussian and negative binomial families under the identity, log, logit, probit, cloglog, inverse, inverse-square and square-root links, D55, D57, D58), sandwich standard errors HC0 to HC3 (`RobustVariant`, `LeastSquares.robustStandardErrors`, `Glm.robustStandardErrors`, D57), every operation's exactness class (`RegressionOperations.exactness`), and `RegressionLaws.laws`; no fused multiply-add on any host | `LinearAlgebra`, `Elementary`, `Solvers`, `Fuaran.Core.Column`, `Fuaran.Core.Wire` |
| **`Fuaran.Compute.Probability`** | discrete-time Markov chains over the matrix contract (compute#2, D1000002.1): a chain built from a table of moves (`Chain.ofMoves`, each state's probabilities checked non-negative, finite and summing to one within `n · 2⁻⁵²`) or estimated from counted moves (`Chain.estimate`), over states in a stated order; the distribution after a number of periods by repeated products in that order (`Chain.distributionAfter`); the closed classes (`Chain.closedClasses`); the long-run shares by state elimination with no subtraction, after Grassmann, Taksar and Heyman, so a share keeps its relative accuracy on a chain whose probabilities span many orders of magnitude, nearly decomposable chains included (`Chain.stationary`; a periodic chain is answered, more than one closed class refused naming the classes); absorbing chains — expected visits, absorption probabilities and expected periods to absorption (`Chain.absorption`) — and expected passage and return times (`Chain.passageTimes`) by the same elimination; and a seeded path, one uniform number of the pinned generator a period (`Chain.simulate`). Every refusal is named (`ChainError`). `ProbabilityOperations.exactness` classifies every operation and `ProbabilityLaws.laws` is the law family, the consumer cycle (not ready, ready, just bought) held to its closed forms among it. Semi-Markov and renewal processes (compute#3, D1000003.1): a stay of any length, its probabilities over whole periods (`Stay.ofPeriods`) or geometric (`Stay.geometric`), refused by name for mass at zero periods, probabilities not summing to one and a stay with no finite mean; a process of a chain's moves with a stay per state (`SemiMarkov.ofChain`); the long-run shares in closed form, each state's share of visits times its mean stay (`SemiMarkov.stationary`); the shares at each period from a start to a horizon, by the Markov renewal recursion over the one convolution kernel (`SemiMarkov.sharesOverTime`); and a renewal process's expected events by each period and its distribution of time to the next event, from a fresh start or in the steady state (`Renewal.expectedEvents`, `Renewal.timeToNext`) | `Elementary`, `LinearAlgebra` |
| **`Fuaran.Compute.Queueing`** | results for systems in which nobody waits, every state having room for everyone, so the answer is the distribution of the number in each state and not only its mean (compute#4, D1000004.1): one state with arrivals at a constant rate and stays of any distribution, M/G/∞, whose number present is Poisson with mean the rate times the mean stay (`InfiniteServer.numberPresent`); an open network over a compute#2 chain, consumers entering at constant rates and leaving through its ways out (states with no move out and a mean stay of zero), each state's arrival rate found by the chain's elimination with no subtraction and its number an independent Poisson, a set of states nobody can leave refused naming it (`OpenNetwork.ofChain`); and a closed network of a fixed population, each state's long-run share its share of visits times its mean stay (bit for bit `SemiMarkov.stationary`), its number binomial and the numbers together multinomial, the multinomial mass and its logarithm formed as a product of binomial masses so a population of millions neither overflows nor underflows (`ClosedNetwork.ofChain`, `ClosedNetwork.probability`, `ClosedNetwork.logProbability`). Each stay is read only through its mean; a mean number present above `2²⁶` is refused by name. Every refusal is named (`QueueingError`). `QueueingOperations.exactness` classifies every operation and `QueueingLaws.laws` is the law family, the consumer cycle as an open and a closed market of a million among it | `Probability`, `Distributions` |
| **`Fuaran.Compute.VectorAlgebra`** | the small fixed-size vectors and matrices graphics and mechanics are written in, beside the geometric algebra, for a caller who thinks in vectors and matrices (compute#9, D1000009.1): `Vec2`, `Vec3` and `Vec4`; `Mat2`, `Mat3` and `Mat4`; `Quaternion`; and the transforms `Transform2` (3×3 homogeneous) and `Transform3` (4×4), each a struct record. One set of conventions, stated on each type: column vectors and matrices acting on the left, entries listed column by column (`toArray`, `ofArray`, the geometric algebra's order), right-handed space with angles counter-clockwise about an axis seen from its tip, quaternions `W X Y Z` (Hamilton) rotating `q v q̄`, a camera looking down `−Z` with `Y` up, and depth mapped to `[0, 1]`. Sums, `dot`, `cross`, `norm`, `normalise`, `transpose`, `determinant`, `inverse`, `multiply` and `apply`; the quaternion product (the geometric algebra's rotor product, term for term and bit for bit), `conjugate`, `rotate`, `toMatrix`, `ofMatrix`, `ofAxisAngle`, `toAxisAngle` and `slerp` along the shorter arc; `translation`, `rotation`, `scale`, `shear`, `lookAt`, `perspective` and `orthographic`, a `point` (divided by its weight) and a `direction` (the linear part alone) transformed apart. No intermediate leaves the range of the doubles while the answer lies in it: norms are scaled by the largest magnitude, a sum of products that overflows on finite operands is formed again under an exact power of two, a determinant and an inverse are formed on columns scaled by exact powers of two; a unit vector of a zero vector, the inverse of a singular matrix or of one whose inverse leaves the range, and a projection entry not finite or below the least normal double are refused by name (`VectorError`). No line, plane, sphere, intersection or motor: those are the geometric algebra's. `VectorAlgebraOperations.exactness` classifies every operation and `VectorAlgebraLaws.laws` is the law family; no fused multiply-add and no host mathematics call but the square root | `Elementary` |
| **`Fuaran.Compute.Describe`** | a method card for every method the eight packages publish, in the published method card format (`method-card/v1`): what the method does, when it applies, its arguments, its outputs, how its answer is read and what must not be claimed from it, so a host can offer the method to an assistant without writing that text itself (D1000001.1). Each card's identity, exactness and signature are **derived** from its kernel — the package's exactness table and the compiled operation — never written by hand; `MathCards.cards`, `MathCards.card id`, `MethodCard.toWire` (the canonical text) and `MethodCard.hash`; the record, the derivation (`Derive`) and the roster law (`Roster`) are public for a package that ships cards of its own. .NET only: the derivation reads compiled metadata | `Solvers`, `Elementary`, `Distributions`, `LinearAlgebra`, `Regression`, `Probability`, `Queueing`, `VectorAlgebra`, `Fuaran.Core.Wire` |

Dependency order, the order of the table and of `pack.ps1`: `Solvers` → `Elementary` → `Distributions` →
`LinearAlgebra` → `Regression` → `Probability` → `Queueing` → `VectorAlgebra` → `Describe`. **This table is a derived roster, not a hand-kept list**: the suite holds its rows
equal to the packable projects under `src/`. A `DECISIONS.md` `D<n>` citation here and in the sources names the
decision record of the Fuaran.Core.Compute repository, where these packages' contracts were made
([`D804.1`](docs/decisions/D0804.1.md) item 4).

## How it sits on the substrate

`Fuaran.Compute.LinearAlgebra` and `Fuaran.Compute.Regression` stand on two `Fuaran.Core` packages and on nothing
above them: `Fuaran.Core.Column`, whose `Vector<float>` is every vector here (a float column is an input without a
copy), and `Fuaran.Core.Wire`, the canonical JSON a matrix and an accumulator travel through. Both are taken **by
package**, at one pin (`FuaranCoreVersion` in [`Directory.Packages.props`](Directory.Packages.props)), and the
`Compute boundary` tests refuse a third — or any reference that is not a public package. `Solvers`, `Elementary` and
`Distributions` take nothing of the substrate, and neither does `Probability`, which takes `Elementary` and
`LinearAlgebra` alone, nor `Queueing`, which takes `Probability` and `Distributions`, nor `VectorAlgebra`, which takes `Elementary` alone.
`Fuaran.Compute.Describe` takes `Fuaran.Core.Wire` (the canonical writer a card is written through) and the eight packages it describes, and meets the method card format as data: it takes no
reference on the format's library.

## Law vectors

Each package's answers over authored hard inputs are committed under [`conformance/laws/`](conformance/laws/) —
`solvers-laws.json`, `elementary-laws.json`, `distributions-laws.json`, `linear-algebra-laws.json`,
`regression-laws.json`, `probability-laws.json`, `queueing-laws.json` and `vector-algebra-laws.json`. The suite renders each document afresh on .NET and, through the Fable compiler the tool
manifest pins, under node, and compares both with the committed file byte for byte; a host that ports a package
certifies against the same file. `dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws` re-emits them.
The fifty-digit references the elementary, special and distribution vectors carry were computed by the Python scripts
beside the suite (`SpecialReference/`, `DistributionsReference/`, `fixtures/glm-reference/`); the Markov chains'
accuracy is measured against the fifty-digit script in `ProbabilityReference/`, the networks' in
`QueueingReference/`, and the vector algebra's in `VectorAlgebraReference/`.

## Method cards

Every card is committed, in one canonical file, as
[`conformance/cards/compute-math-cards.json`](conformance/cards/compute-math-cards.json): the bytes
`MathCards.document` writes, which `--emit-laws` re-emits and the suite compares byte for byte. The suite validates
every card against a copy of the format's published schemas pinned under
[`conformance/cards/method-card-v1/`](conformance/cards/method-card-v1/) (each file held to the digest `pin.json`
records), refuses a malformed card, and holds the **roster law** both ways: an operation a package's exactness table
publishes with no card fails, and so does a card naming an operation no table publishes. A card's `definitionHash`
is SHA-256 over its kernel's definition (the package, the operation, its exactness class, its parameters by name and
type, its result type); when it moves, the card's version must be raised before `--emit-laws` will rewrite the file.

**Adding cards.** A new operation in a package's exactness table fails the roster law until its card is written: add
an `Author.card` entry to that package's card file under `src/Fuaran.Compute.Describe/` (one file per package, the
operations in table order), state each kernel parameter as an argument the call carries (`Author.call`,
`Author.bounded`) or one the host supplies (`Author.host`), name its refusals from the kernel's error cases, then
re-emit. A new package is one entry in `MathKernels` (its exactness table, read as data), one card file, and one line
in `MathAuthored.sets`.

## Building and testing

Requirements: the .NET SDK pinned in [`global.json`](global.json), and node on `PATH`.

```powershell
./run.ps1            # restore tools, format, sweep, build, test
./verify.ps1         # format-check + publication sweep + build + tests (the gate)
./verify.ps1 -Configuration Release   # the gate in Release, as the publish workflow runs it
./pack.ps1           # the eight packages into a local folder feed
```

The substrate packages restore from nuget.org; `nuget.config` also names a local folder feed so a
maintainer's fresh pack of the substrate shadows the released package at the same version.

## Releases

A `v*` tag runs [`.github/workflows/publish-packages.yml`](.github/workflows/publish-packages.yml),
which runs the gate in Release, packs every packable project under `src/` (the eight in the table above)
with its snupkg of symbols, pushes them to nuget.org under **Trusted Publishing** — an OIDC exchange, no
API key — and then asks nuget.org for each of the eight ids at the tagged version.
**The nuget.org trusted-publishing policy for THIS repository
(`Fuaran-Core/fuaran-compute-math`, workflow `publish-packages.yml`) must be registered by the package
owner before the first tag**; until it is, the run fails at the `NuGet/login` step. That failure
reads like an authentication problem and is the missing registration. A branch push publishes
nothing. [`docs/releases/`](docs/releases/README.md) records each version's changes by class, a file per change,
against the contract in [`STABILITY.md`](STABILITY.md).

## Decisions

Every decision made in this repository is a file of its own under [`docs/decisions/`](docs/decisions/), named for the
phase that made it and cited `D<phase>.<n>` ([`D804.1`](docs/decisions/D0804.1.md), the cut). The decisions these
packages were built under before it are the Fuaran.Core.Compute repository's, cited `DECISIONS.md` `D<n>`. A phase of
this repository's own track, `compute#<n>`, files its decisions as `D<1000000 + n>.<k>`
([`D1000001.1`](docs/decisions/D1000001.1.md) is compute#1's), so its numbers can never collide with a phase number
of that repository.

## License

Apache-2.0 — see [`LICENSE`](LICENSE) and [`NOTICE`](NOTICE).
