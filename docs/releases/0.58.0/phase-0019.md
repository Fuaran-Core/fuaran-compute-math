### Least squares with limits on the coefficients: `LimitedLeastSquares` (Phase 19, `D1000019.1`) — additive

**What changed.** `Fuaran.Compute.Regression` gains `LimitedLeastSquares.solve` and `LimitedLeastSquares.ofAccumulator`:
the best least-squares fit whose every coefficient is within a lower and an upper limit. An infinite limit is none, and
equal limits fix a coefficient. It is a direct active-set search with no round count and no tolerance to choose, the
same bits on .NET and under Fable. The answer (`LimitedFit`) says which coefficients a limit holds, and a held one has
its limit's exact bits. Where the plain fit is within the limits its bits are the answer. Of equally good answers, which
dependent columns allow, the one given is stated by a rule (`D1000019.1` item 4) and not left to chance. A refusal is a
named case of a new type, `LimitedError`. `RegressionWire` gains the `limitedFit` codec, `RegressionLaws` ten laws,
`regression-laws.json` its vectors, and `Fuaran.Compute.Describe` six method cards.

**Why.** Clipping a plain fit to its limits does not give the best allowed fit, and an iteration with a tolerance gives
an answer that depends on the tolerance and on the host.

**What a consumer must do.** Nothing: the surface only gains. A penalty towards a stated value is one more row, as the
documentation of `LimitedLeastSquares` says.
