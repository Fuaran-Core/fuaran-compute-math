### A discrete quantile answers NaN where its distribution function does (`D629.1`) — fix, no public-surface move

**What changed.** `Discrete.quantile` (and so `Discrete.sample` and `Discrete.sampleN`) answers NaN where the
distribution function or the survival function answers NaN at any count its integer search reads. Before, the search
read a NaN as a value below the target and moved on, so the answer was a number that was not the quantile: the
median of a Poisson distribution of rate `8.2 × 10⁷` came back as `82000306`, and of rate `10⁸` as `100008320`. The
incomplete gamma function's series stops at 65536 terms, so the Poisson distribution function answers NaN at a count
just below the rate once the rate is beyond about `8.12 × 10⁷`; the gamma's and the chi-square's distribution
functions do the same beyond a shape of about `8.12 × 10⁷` and `1.624 × 10⁸` degrees of freedom. Their quantiles
already answered NaN there (the bracketed Newton refuses a value that is not finite). Each limit is stated, as a
measured bound, in the functions' documentation and on their method cards. Law vectors pin the Poisson median on both
sides of it; no existing vector moved.
