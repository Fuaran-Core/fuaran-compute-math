### A fit stops only near its estimate (Phase 22, `D1000022.1`) — fix, no public-surface move

**What changed.** `Glm.fit` stopped when the deviance changed by less than the tolerance, which says nothing of how far
the coefficients are from the estimate. It could answer far from it: at large counts, where the deviance is so large that
a relative `10⁻⁸` of it is many standard errors; at a response in small units, where the `0.1` in the test is more than
the whole deviance; and along a direction in which the likelihood is nearly flat. It now stops where the same test holds
and the last step was short and began near the estimate, both within a fifth of a standard error; or where that step is
down to the rounding of the linear predictor. Either way the likelihood must curve down there, so a saddle is no answer.
Otherwise it goes on, and is refused `NotConverged` at the cap. The default
cap, 25, and the default tolerance, `10⁻⁸`, are unchanged, and so is every signature.

**The unit deviances of Poisson, Gamma, Tweedie and the binomials** keep their difference near the mean, where they were
the difference of two terms of the size of `y − μ`. Counts that a model nearly reproduces were refused `NotConverged` by
chance, about half of them from `10⁹`; they answer. With θ estimated, such counts are refused `ThetaNotConverged`, which is
the reason, and no longer `NotConverged`. Half of Poisson's is within 5 units of `2⁻⁵³` of itself near the mean and 96
elsewhere, derived; 3.1 and 33.8 are the largest measured against 150 digits.

**Poisson and quasi-Poisson under the square-root link** answer at every finite count: their working weight, 4 at every
mean, was a quotient of overflows from about `5·10³⁰⁷`.

**What it costs.** A fit may need more iterations, and some that were answered now reach the cap. Two sets of drawn fits
were compared one by one with `0.58.1` as Phase 18 left it. The first is 162900 fits of seven families; the second is
29700 with offsets, unequal weights and up to six columns. Answered before and refused now, with how many of those were
within a fifth of a standard error already:

| | fits | at 25 | of them near | at 50 | of them near |
|---|---|---|---|---|---|
| Poisson, identity | 5400 | 226 | 1 | 68 | 0 |
| Poisson, square root | 5400 | 107 | 0 | 10 | 0 |
| Poisson, log | 5400 | 13 | 12 | 19 | 16 |
| inverse Gaussian, log | 7200 | 36 | 0 | 12 | 0 |
| Tweedie 3, log | 7200 | 36 | 0 | 12 | 0 |
| inverse Gaussian, identity | 7200 | 32 | 1 | 6 | 0 |
| negative binomial, θ = 0.1, 2 and 300, log | 16200 | 34 | 34 | 62 | 59 |
| negative binomial, the same, square root | 16200 | 2 | 2 | 2 | 1 |
| negative binomial, the same, identity | 16200 | 0 | 0 | 1 | 0 |
| Gaussian, inverse | 7200 | 6 | 2 | 2 | 2 |
| Gaussian, log | 7200 | 1 | 0 | 2 | 0 |
| Tweedie 1.5, log | 7200 | 0 | 0 | 8 | 0 |
| binomial, complementary log-log | 4500 | 1 | 0 | 1 | 0 |
| every other pair | 50400 | 0 | 0 | 0 | 0 |
| **the first set** | 162900 | 494 | 52 | 205 | 78 |
| Tweedie 0, log, with zero responses | 1440 | 56 | 35 | 55 | 43 |
| inverse Gaussian, identity | 1440 | 9 | 0 | 0 | 0 |
| inverse Gaussian, log | 1440 | 6 | 0 | 0 | 0 |
| Gaussian, inverse | 1440 | 2 | 1 | 0 | 0 |
| Gaussian, log | 1440 | 2 | 0 | 0 | 0 |
| negative binomial, θ = 20, log | 1080 | 2 | 2 | 3 | 3 |
| negative binomial, θ = 20, square root | 1080 | 0 | 0 | 3 | 0 |
| quasi-Poisson, log | 1080 | 1 | 0 | 2 | 0 |
| Tweedie 1.2, log | 1440 | 0 | 0 | 2 | 0 |
| every other pair | 17820 | 0 | 0 | 0 | 0 |
| **the second set** | 29700 | 78 | 38 | 65 | 46 |

`0.58.1` answered 140674 of the first set at 25 and 144403 at 50; of the 494 lost at 25, 360 answer by 50. Most of those
counted near had no estimate to be near. At 25 five of the 90 were near it and lost: they answer after 27 to 43
iterations. At 50 one of the 124 was, and answers after 59. The others do not answer in a thousand. Nearly all have a
zero response under the log link, whose fitted mean falls towards zero for ever while its standard error grows, so that
the distance means nothing; one panel, in seven units, was answered at a saddle. More fits answer as well: 64 of the
first set at 25 and 128 at 50, which rounding refused before. Against `0.58.0`, 532 of the first set are lost at 25 and
219 at 50, and 15031 and 16178 are gained, nearly all of them Phase 18's.

**How near an answer is.** Of the 145000 answers at 50 in the two sets, at scales up to `10¹²`, with an estimate inside the
range, seven are more than a fifth of a standard error from it. Three are at 0.35, each with a zero count whose mean is
nearly zero. One Gaussian panel, in two units, is at 0.4 and 1.3, beside a stretch where the likelihood is all but
level. One, in two units, is at 32: it is at a second maximum. `0.58.1` answers these seven no nearer, and 4300 fits in
all at more than a third of a standard error, 3100 of them at more than one. At `10³⁰` a standard error can be less than
a rounding of the linear predictor, and an answer is then as near as that rounding allows. 405 drawn fits of
`fixtures/glm-reference/stopping.json`, against 200 digits, are within 0.062 of a standard error where they answer;
`0.58.1` was up to 181 away.
(Note, 2026-12-24: `0.58.2` mends two of the seven, and finds a third at its estimate: [its entry](../0.58.2/phase-0026.md).)

**What moves.** No law vector. In the recorded fits (`glm-bits.txt`), twenty-one lines in their deviance alone, by at most
`2·10⁻¹⁴` of it: `beetle-logit`, `beetle-probit`, `beetle-cloglog` and `beetle-quasibinomial` (defaults and tight),
`dobson-poisson-identity`, `dobson-quasipoisson-identity`, `clotting-gamma-inverse` (all three controls),
`dobson-poisson-sqrt` and `clotting-gamma-identity` (defaults and tight). The decision record gives each one's
distance before and after; twenty are nearer the exact deviance of their own means, and one is a last bit further. No coefficient moves. One
refusal: `authored-negative-binomial-underdispersed` under three iterations is `NotConverged 3`, its Poisson start not
having settled, and was `ThetaNotConverged 0`; under the other controls it is as it was. One card, `GlmControl.create`, changes its text, to say what the tolerance means. The card of `Glm.fit` is in the wire
record and keeps its bytes. It still offers a looser tolerance as a remedy for `NotConverged`; that now helps only
where the deviance is what holds the fit back, and a higher cap is the remedy to try first.
(Note, 2026-12-23: Phase 24, in this same version, corrects that card: [its entry](phase-0024.md).)

**What it still cannot do.** The panel of ten rows that Phase 18 reported is refused at any practical cap: at `10³⁰` it needs
about 12000 iterations. The panel of thirteen rows answers after 293 to 775. The negative binomial under the identity link
is still refused `MeanOutOfRange` from means of about `10¹⁶⁰`: its weight, `θ/μ²`, is itself below the smallest float.
