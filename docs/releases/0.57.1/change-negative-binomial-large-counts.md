### The negative binomial with θ estimated answers at any count in bounded time — fix, no public-surface move

**What changed.** θ's score, its information and the log-likelihood the alternation reads take, for every count `y`,
`ψ(θ + y) − ψ(θ)`, `ψ′(θ) − ψ′(θ + y)` and `ln Γ(θ + y) − ln Γ(θ)`. Each was a finite sum of one term per unit of the
count, at every step of θ's Newton iteration. A fit at counts near `10⁶` took about eleven seconds, at `10¹⁰` gave no
answer in forty, and above `2⁵³` could never answer: there `k + 1` rounds to `k`, so the sum's counter stopped. Now a
count below `2¹⁰` is still summed a term per unit, so every answer there keeps its bits; from `2¹⁰` the first sixteen
terms are summed and the rest is the closed form at `x = θ + 16` and `d = y − 16`, written so that the two values of a
function are never subtracted:

- `ψ(x + d) − ψ(x) = ln(1 + d/x) + q/2 + G(x) − G(x + d)`, `q = (d/(x + d))/x`;
- `ψ′(x) − ψ′(x + d) = q·(1 + 1/(2x) + 1/(2(x + d))) + H(x) − H(x + d)`;
- `ln Γ(x + d) − ln Γ(x) = (x + d − ½)·ln(1 + d/x) + d·(ln x − 1) + J(x + d) − J(x)`,

with `G`, `H` and `J` the asymptotic series of the digamma, trigamma and log-gamma functions to seven Bernoulli terms,
whose truncation at `x ≥ 16` is below `3·10⁻²⁰` of the leading term. Every leading term is positive and no two are
subtracted. The work is at most `1024` terms a count, whatever the count. It is `+ − × ÷` and `Elementary.ln` in one
written order, so every host answers the same bits; a regression law records eight of them, and runs under Fable.

**How good it is.** Against a 110-digit reference (`tests/…/fixtures/glm-reference/count_sums_reference.py`, standard
library only, itself checked against the finite sums summed exactly), over every θ `2^(k/4)` of the bracket
`[2⁻²⁰, 2²⁰]` and every count `2^(j/4)` from `2¹⁰` to the largest float, with 20000 drawn pairs (673660 in all), the
largest relative distances are 6.64, 6.99 and 4.81 units of `2⁻⁵³` for the three sums. The suite holds 410 of those
points, the worst among them, to 8 units, and holds the worst to above 4, so the stated bound stays close to what is
measured. A first-order worst case gives about 18, 19 and 11 units: the sixteen summed terms add up to 17 of them, and
the closed form about 9. The finite sum is less accurate than the closed form from about `2⁴` up, and its error grows
with the count (up to 59, 265 and 33 units at counts in `[2¹⁰, 2¹¹)`), so the threshold is the lowest power of two
above every count any recorded answer reads (829).

**What it still cannot do.** `ln Γ(θ + y) − ln Γ(θ)` and the log-likelihood pass the largest float from a count near
`2.6·10³⁰⁵`; the sum then answers infinity. The alternation read the change of a log-likelihood that is not a number as
settled and answered the Poisson coefficients as the fit; such a change is now refused `ThetaNotConverged` at that
alternation. From counts near `10⁹` the negative binomial's deviance, a difference of two terms of size `y·ln y`, is
below its own rounding, so the coefficients' iteration does not settle and the fit is refused `NotConverged`, with θ
stated or estimated, as it was; at counts near `10³⁰⁰` the Poisson start can be refused `Separation`. Every one of those
answers comes in bounded time.
