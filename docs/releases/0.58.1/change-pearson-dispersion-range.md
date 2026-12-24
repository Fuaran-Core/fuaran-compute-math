### The estimated dispersion no longer overflows where its value does not (`D1000022.1`) — fix, no public-surface move

**What changed.** The dispersion that `Glm.fit` estimates by Pearson's statistic, for the Gamma, quasi-Poisson, Tweedie,
quasi-binomial and inverse Gaussian families, squared each residual and formed the variance before dividing. From a
residual of about `10¹⁵⁴` the square is past the largest float, so a quasi-Poisson fit at such counts had an infinite
dispersion and infinite standard errors, though the dispersion itself is an ordinary number. A variance leaves the range
sooner under a higher power, and at very small responses both fall below the smallest float: Tweedie's dispersion was
then infinite, zero or not a number. Where that happens a row's term is now formed from the residual over the root of
the variance, and is within 9.2 units of `2⁻⁵³` of itself over 22000 drawn points against 80 digits. A statistic that is past
the largest float when its quotient by the degrees of freedom is not is summed with the weights already divided.

**What moves.** Only a dispersion some term of which left the range, or lost digits below the smallest float of full
precision, `2.2·10⁻³⁰⁸`; and the standard errors made from it. Every other answer keeps its bits, every recorded fit
and law vector among them. No signature and no card moves.

**Where a fit stops** reads the dispersion too. Over 6600 drawn fits at scales from `10⁻¹⁸⁰` to `10³⁰¹`, at 25 and at 50
iterations, none is refused that was answered. Where the dispersion was infinite every fit takes the iterations it took.
Where it was zero or not a number, which was Tweedie's, every fit takes fewer, and 70 more answer at 25. The decision
record has the counts.

**What it still cannot do.** A dispersion whose true value is past the largest float is infinite: a Gaussian one is, from
residuals of about `10¹⁵⁴`. Under the identity link a standard error at such counts is still infinite. The inverse Gaussian is still refused, or answered with its columns dropped, from means of about
`10¹⁰²`, and Gamma under the identity and inverse links from about `10¹⁵³`: their working weights leave the range there.
(Note, 2026-12-24: `0.58.2` lifts these limits on the standard errors, the inverse Gaussian and Gamma: [its entry](../0.58.2/phase-0026.md).)
