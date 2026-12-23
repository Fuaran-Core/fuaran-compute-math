### A negative binomial fit answers at large counts (Phase 18, `D1000018.1`) — fix, no public-surface move

**What changed.** From counts near `10⁷` a negative binomial fit could be refused `NotConverged` although it had an
answer, and whether it was turned on the last bits of the counts. The unit deviance was the difference of two terms of the
size of `y − μ`, so what was left was mostly their rounding, and the iteration stops on a change of it. It is now
evaluated as `y·ln q − θ·ln r`, whose terms are a relative residual times a number below θ. The log-likelihood that the θ
alternation reads leaves out, from a count of `2¹⁰`, the terms that hold only the count. A working weight no longer
overflows from a mean of `1.3·10¹⁵⁴`. `Glm.fit` and `Glm.nullDeviance` read all of it; no signature, stopping rule or
other family changes.

**Panels with zero counts.** A zero count starts at `2⁻⁴⁰` of the largest count where that is more than `1/6`, and a step
that carries its mean to `2⁵⁴·θ` or `2²⁰` times the largest count, whichever is more, is halved. Under the log link a
step may be halved twenty times, not ten, and the eleventh time it is solved again with the observed information of the
rows below their counts: more halvings of the same step would have answered some fits far from their estimate. With θ
estimated, each fit of the alternation starts from the coefficients of the one before, so that its first step can be
halved too.

**How good it is.** Half the unit deviance is within 17 units of `2⁻⁵³` of the size of its two terms, derived; 4.86 is
the largest measured over 60000 points against 450 digits. 458 fits at scales from `10³` to `10³⁰⁰`, 160 of them on
panels with many zero counts, are held to a reference of 110 digits and more. Under the default tolerance the deviance
is within `2·10⁻⁷`, a standard error within `10⁻⁵` and θ within `10⁻⁷`; a coefficient is within 0.01 of its standard
error, and within 0.25 of it on the panels with many zero counts, where the deviance the tolerance is relative to is
large. `0.58.0` refuses 264 of them.

**What moves.** Four recorded fits, each in its deviance alone and by at most `4.5·10⁻¹⁶` of it: `counts-negbin-log-fixed`
and `counts-negbin-sqrt`, under the default and the tight control. No law vector and no card. The recorded third count sum
of the regression law, `ln Γ(θ + y) − ln Γ(θ)`, is replaced by the part of it the log-likelihood now keeps. One refusal
the suite recorded as `Separation`, of a panel said to have no finite estimate, was false: the panel has one, and is
`NotConverged` at the default `MaxIter` and answered at 100.

Against `0.58.0`, over 97200 fits to 2700 drawn panels at nine scales, under fifty iterations: without zero counts, 13978
more answer and 5 no longer do; with them, 22843 and 40. Those 45 are refused for the iterations, and answer under a
larger `MaxIter`. None is refused `Separation`. The decision record has the counts by scale.

**What it still cannot do.** A fitted mean past the largest float is refused. About one fit in 250 of the panels
without zero counts, and one in 37 of those with, needs more than fifty iterations, at large counts as at small ones.
A panel whose estimate puts a zero count's mean above `2²⁰` times the largest count is refused `NotConverged`. And an
answer can be wrong: the stopping rule reads the change of the deviance and not the step, so where the deviance is
nearly flat a fit can stop far from its estimate. Of 63479 answers with θ given, none up to a scale of `10¹²` was more
than 0.31 of a standard error away; at `10³⁰` and `10²⁰⁰` two panels, each with four or more zero counts in thirteen
rows or fewer, were answered up to 46 and 8041 standard errors away at `θ = 300`. The decision record lists these and
the narrower limits.
