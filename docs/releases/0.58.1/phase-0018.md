### A negative binomial fit answers at large counts (Phase 18, `D1000018.1`) — fix, no public-surface move

**What changed.** From counts near `10⁷` a negative binomial fit could be refused `NotConverged` although it had an
answer, and whether it was turned on the last bits of the counts. The unit deviance was the difference of two terms of the
size of `y − μ`, so what was left was mostly their rounding, and the iteration stops on a change of it. It is now
evaluated as `y·ln q − θ·ln r`, whose terms are a relative residual times a number below θ. The log-likelihood that the θ
alternation reads leaves out, from a count of `2¹⁰`, the terms that hold only the count. A working weight no longer
overflows from a mean of `1.3·10¹⁵⁴`. A zero count starts at `2⁻²³` of the largest count where that is more than `1/6`.
`Glm.fit` and `Glm.nullDeviance` read all of it; no signature, stopping rule or other family changes.

**How good it is.** Half the unit deviance is within 17 units of `2⁻⁵³` of the size of its two terms, derived; 4.86 is
the largest measured over 60000 points against 450 digits. 298 fits at scales from `10³` to `10³⁰⁰` are held to a
reference of 110 digits and more: under the default tolerance a coefficient is within 0.01 of its standard error, the
deviance within `5·10⁻⁸`, a standard error within `10⁻⁵` and θ within `10⁻⁸`. `0.58.0` refuses 164 of them.

**What moves.** Four recorded fits, each in its deviance alone and by at most `4.5·10⁻¹⁶` of it: `counts-negbin-log-fixed`
and `counts-negbin-sqrt`, under the default and the tight control. No law vector and no card. The recorded third count sum
of the regression law, `ln Γ(θ + y) − ln Γ(θ)`, is replaced by the part of it the log-likelihood now keeps. At scales below
`10⁶` no answer moved outside the fit's own tolerance over 12160 drawn fits; three refused fits now answer, and one that
took 49 of its 50 iterations now needs 98, so it is refused at the default `MaxIter`.

**What it still cannot do.** A fitted mean past the largest float is refused, as are coefficients that run off. About
one drawn panel in a hundred needs more than fifty iterations and is refused at the default `MaxIter`, at large counts
as at small ones. Rarely, a panel with many zero counts needs more than the ten halvings the iteration allows, and is
refused `Separation` although it has an answer. The decision record lists these and four narrower limits.
