### A fit at extreme scales answers right or is refused by name (Phase 26, `D1000026.1`) — fix, no public-surface move

**What changed.** `0.58.1` could answer a full-rank design with a column dropped, report a standard error of infinity or
of zero where the true one is an ordinary float, and refuse a fit whose estimate and standard errors are floats. The
working weights are powers of the mean, and they left the range long before the mean did.

- **Any units.** Under the Gaussian, Gamma, inverse Gaussian, Tweedie and quasi-Poisson families a response outside
  `[2⁻¹²⁸, 2¹²⁸]` is fitted over a power of two and the answer is carried back. Under quasi-Poisson, and Tweedie below power
  two, small responses are from `2⁻³⁰` (`2⁻⁵⁶` under the identity link).
- **Past the floats, a refusal.** A fit whose mean, linear predictor or coefficient is past the largest float, or has lost its
  digits below the least normal one, is refused `MeanOutOfRange`, or `Separation` under the log link. None is answered as
  zero. Under the inverse square link that is a response above about `10¹⁵⁴` or below `10⁻¹⁵⁴`, whose predictor is `10⁻³⁰⁸` or
  `10³⁰⁸`; under the others the range is the response's own, from about `10⁻³⁰⁸` (Gaussian, identity `10⁻³¹⁴`).
- **Standard errors** of `Glm.fit`, `Glm.robustStandardErrors` and `LeastSquares` are formed at the scale of their own
  column, so a design column in units of `10²⁰⁰` or `10⁻²⁰⁰` has its true one. One that is past the largest float is
  `None`, as an aliased column's is; it was infinity.
- **Deviance, dispersion, working weights, working residuals and the members of `LeastSquares`** are the nearest float
  to their own value in the caller's units: infinity or zero where that is outside the range. A Gaussian dispersion at a
  response of `10²⁰⁰` is infinite, and its standard errors are right.
- **A quasi-Poisson fit goes on** while the last step still raises a zero count's mean. It stopped up to 1.7 standard
  errors short.
- **A Gaussian fit under the inverse link** does not stop while a row's linear predictor moves by two fifths of itself, nor
  any fit where the weights have dropped a column that the design does not. With an offset far above the inverse of the
  responses there is no maximum, and such a fit was answered with means near zero or a column dropped.

**What it was, and is.** 40 drawn panels a pair, of 8 to 40 rows and 2 to 5 columns with unequal weights, an offset in half
of them in the linear predictor's units, and zero counts where the family has them; each at 25 scales from `10⁻¹⁸⁰` to
`10³⁰¹`, in at most 50 iterations: 1000 fits a pair, but 980 for the inverse square link, whose offset is no float in 20.
`0.58.1` first, then this version:

| | answered right | refused | standard error falsely zero | falsely infinite | column dropped |
|---|---|---|---|---|---|
| Gaussian, identity | 760, 1000 | 0, 0 | 40, 0 | 200, 0 | 0, 0 |
| Gaussian, log | 760, 1000 | 240, 0 | 0, 0 | 0, 0 | 0, 0 |
| Gaussian, inverse | 440, 1000 | 461, 0 | 0, 0 | 39, 0 | 60, 0 |
| Gamma, inverse | 636, 1000 | 304, 0 | 0, 0 | 0, 0 | 60, 0 |
| Gamma, identity | 760, 1000 | 140, 0 | 0, 0 | 0, 0 | 100, 0 |
| Gamma, log | 1000, 1000 | 0, 0 | 0, 0 | 0, 0 | 0, 0 |
| inverse Gaussian, inverse square | 440, 760 | 440, 220 | 40, 0 | 0, 0 | 60, 0 |
| inverse Gaussian, inverse | 555, 1000 | 385, 0 | 0, 0 | 0, 0 | 60, 0 |
| inverse Gaussian, identity | 600, 1000 | 360, 0 | 0, 0 | 0, 0 | 40, 0 |
| inverse Gaussian, log | 600, 1000 | 400, 0 | 0, 0 | 0, 0 | 0, 0 |
| Tweedie 1.5, log | 712, 1000 | 288, 0 | 0, 0 | 0, 0 | 0, 0 |
| Tweedie 2.5, log | 880, 1000 | 120, 0 | 0, 0 | 0, 0 | 0, 0 |
| Tweedie 3, log | 760, 1000 | 240, 0 | 0, 0 | 0, 0 | 0, 0 |
| quasi-Poisson, log | 680, 1000 | 320, 0 | 0, 0 | 0, 0 | 0, 0 |
| quasi-Poisson, identity | 349, 581 | 586, 419 | 10, 0 | 55, 0 | 0, 0 |
| quasi-Poisson, square root | 687, 997 | 313, 3 | 0, 0 | 0, 0 | 0, 0 |
| Poisson, log | 680, 680 | 320, 320 | 0, 0 | 0, 0 | 0, 0 |
| Poisson, identity | 414, 414 | 586, 586 | 0, 0 | 0, 0 | 0, 0 |
| Poisson, square root | 986, 986 | 14, 14 | 0, 0 | 0, 0 | 0, 0 |
| negative binomial 2, log | 696, 696 | 304, 304 | 0, 0 | 0, 0 | 0, 0 |
| negative binomial 2, identity | 491, 511 | 409, 489 | 0, 0 | 0, 0 | 100, 0 |
| negative binomial 2, square root | 347, 347 | 653, 653 | 0, 0 | 0, 0 | 0, 0 |

No answer of a family with units is more than 0.074 of a standard error from the same panel's at scale one, and none has a
coefficient of zero. The 220 inverse Gaussian refusals are `MeanOutOfRange` and have no answer: 20 at `10⁻¹⁸⁰`, where the
linear predictor is near `10³⁶⁰`, and 200 from `10¹⁸⁰` up, where it is near `10⁻³⁶⁰` and below.

**Ordinary data.** 424800 drawn fits, under every pair but probit, at scales from `10⁻⁶` to `10³⁰`, at 25 and at 50 iterations,
one by one against `0.58.1`: 370351 answers have the same bits and 54391 refusals are the same. 33 answers are now refused, 18
at 25 iterations and 15 at 50, and none of them was right: 20 had a column of a full-rank design dropped (Gaussian under the
inverse link, and the negative binomial under the identity link from `10¹²`), and 13, quasi-Poisson under the identity
link, were 0.29 to 1.7 standard errors from the estimate. 3 are gained, all one Tweedie panel. 5 answers moved, each to its
estimate: 2 from a dropped column and 3 from 0.86 and 1.7 standard errors away. 17 refusals name another iteration, 2
of them another cause. No recorded fit (`glm-bits.txt`) and no law vector moves.

**The limits `0.58.1` stated.** Its seven answers more than 0.2 of a standard error from the estimate:

- The three at 0.35. Two are one quasi-Poisson panel under the identity link in two units, 1.0 in the farthest combination of its
  coefficients: mended. It is refused at 25 and at 50 iterations, and answers after some 300. The third, a negative binomial
  one, does not reproduce: its estimate has a zero count's mean at zero, on the edge of the range, and `0.58.1` was `4·10⁻⁴`
  from it.
- The Gaussian panel under the log link, at 0.4 and 1.3: unchanged. The likelihood is level for a stretch short of its
  maximum, and Newton's step there is 0.19 of a standard error. A bound that refused it would refuse right answers.
- The Gaussian panel under the inverse link, at 32: unchanged, and no early stop. It is at another maximum.

**What it still cannot do.**

- An answer whose predictor or coefficients are no floats is not given in other units: the fit is refused, and the response is
  to be stated in others. A design column in units of `10²⁷⁰` has a coefficient that small, and moves the lower end up: a
  Gaussian fit under the identity link is then answered from about `10⁻⁴⁶`. `0.58.1` answered some of these, with few digits
  of the coefficient or none.
- Counts have no units. In at most 25 iterations Poisson under the log link refuses responses that are all below about `10⁻¹²`,
  in 50 below `10⁻²³`; under the identity link below about `10⁻¹⁸` in any number.
- Quasi-Poisson under the identity link with zero responses is refused in some units and answered in others, as the start is the
  response and `0.1`: 37 to 60 of 60 drawn panels.
  (Note, 2026-12-24: `0.58.3` lifts this limit, and the one above under the identity link: [its entry](../0.58.3/phase-0027.md).)
- Responses about `10¹³` times apart in one panel can leave a coefficient that is the difference of two groups, or its
  standard error, without a correct digit. Under the inverse link groups a million times apart are refused, or answered
  with a standard error up to 2.5 times off, where it is thousands of times the coefficient. That is precision, not range.
- Prior weights more than about `10³⁰` times apart still report a column as dropped, in `LeastSquares` as well.
