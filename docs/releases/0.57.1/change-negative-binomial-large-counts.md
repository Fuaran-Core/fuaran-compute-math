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

**How good it is.** The bound, derived to first order over every rounding with `Elementary.ln` within one unit in the
last place (relative error at most `2u`, `u = 2⁻⁵³`), is 18, 20 and 14 units of `2⁻⁵³` relative to `ψ(θ + y) − ψ(θ)`,
`ψ′(θ) − ψ′(θ + y)` and `ln Γ(θ + y) − ln Γ(θ)`. The sixteen summed terms carry at most 17, 19 and (for `ln Γ`, against a
sum of at least 6000) 0.2 units of their own size: two roundings a term for `ψ` (`θ + k`, the quotient), four for `ψ′`
(`θ + k` twice through the square, the product, the quotient), and fifteen additions. The closed form carries at most
10.2, 10.1 and 12.2: for `ψ`, `x` and `d` (1.07 and 1, the sum's sensitivity to each being about its size), `d/x`
(1), `ln(1 + d/x)` (5: Goldberg's substitution, the logarithm, a product and a quotient), `q/2` (0.1, its weight below
`1/32`) and two additions; for `ψ′`, `x` (2, the sensitivity `(b + x)/b`), `d` (1), the main term `q·(…)` (6.1) and an
addition; for `ln Γ`, `x` (0.11) and `d` (1.03), `(b − ½)·ln(1 + d/x)` (9), `d·(ln x − 1)` (5.2, the logarithm's error
amplified by `ln x/(ln x − 1) ≤ 1.57`) and two additions. The series terms weigh below `10⁻³` of each sum, and the last
addition adds one unit. Measured against a 110-digit reference (`tests/…/fixtures/glm-reference/count_sums_reference.py`,
standard library only, itself checked against the finite sums summed exactly): over 2400000 pairs drawn with full random
mantissas, θ `2^u` and the count `⌊2^v⌋`, half with θ below `2⁻⁶` and half with the count below `2¹³` (where the error is
largest), the worst are 9.87, 9.82 and 5.18 units; 43 and 59 of the pairs lie above 8 units for `ψ` and `ψ′`. Over the
grid of every θ `2^(k/4)` of the bracket and every count `2^(j/4)` from `2¹⁰` to the largest float (673660 pairs, which
reach the worst rounding of `θ + k` less often) the worst are 6.64, 6.99 and 4.81. The suite holds 450 points, among
them the worst of both measurements, to the derived bound, and holds each sum's worst recorded point within 0.6 units of
its measured worst. The finite sum is less accurate than the closed form from about `2⁴` up, and its error grows with
the count (up to 59, 265 and 33 units at counts in `[2¹⁰, 2¹¹)`), so the threshold is the lowest power of two above
every count any recorded answer reads (829).

**What moves.** A fit whose counts all lie below `2¹⁰` answers the same bits as before. A fit holding a count of `2¹⁰`
or above answered before and now answers slightly differently; no fit changes between answered and refused. Over 1500
drawn fits (counts to about `5·10⁶`, θ from 0.3 to 200), the 1374 that hold such a count all moved. Where the alternation
stops at the same step (1353 of them), θ moved by at most `3·10⁻¹⁰` relative (median `1·10⁻¹³`), and a coefficient by at
most `8·10⁻⁷` (median `10⁻¹⁴`). Where it stops a step earlier or later (21), θ moved by up to `6.3·10⁻⁹` and a
coefficient by up to `7.7·10⁻⁴` relative: the coefficients' iteration stops on a relative change of the deviance, which
fixes them only to about the square root of its tolerance, so two stops a step apart land that far apart. What drives it
is the old sums' rounding, which the stopping rules then amplify: summing the old way with compensated additions,
accurate to about a unit, moves the old answers by the same amounts (θ by up to `3·10⁻¹⁰` at the same step), while that
compensated sum and the closed form agree to `4·10⁻¹²` in θ at the same step, without growing with the count (they still
stop a step apart in 10 of the fits).

**What it still cannot do.** `ln Γ(θ + y) − ln Γ(θ)` and the log-likelihood pass the largest float from a count near
`2.6·10³⁰⁵`; the sum then answers infinity. The alternation read the change of a log-likelihood that is not a number as
settled and answered the Poisson coefficients as the fit; such a change is now refused `ThetaNotConverged` at that
alternation. From counts near `10⁹` the negative binomial's deviance, a difference of two terms of size `y·ln y`, is
below its own rounding, so the coefficients' iteration does not settle and the fit is refused `NotConverged`, with θ
stated or estimated, as it was; at counts near `10³⁰⁰` the Poisson start can be refused `Separation`. Every one of those
answers comes in bounded time.
