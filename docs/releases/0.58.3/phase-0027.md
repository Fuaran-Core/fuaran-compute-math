### A Poisson fit under the identity link answers with zero counts (Phase 27, `D1000027.1`) — fix, no public-surface move

**What changed.** `0.58.2` refused about half the ordinary panels that hold a count of zero, `MeanOutOfRange`, though their
estimate exists. The first step from the counts is a line held near the zeros; it crosses zero, and there was no valid fit to
halve back to. Such a fit now starts a second time, at the maximum of the likelihood.

- **An estimate with every fitted mean above zero is answered**, under Poisson and quasi-Poisson, the identity and the
  square-root link.
- **A maximum at which a fitted mean is zero is refused** `MeanOutOfRange` under the identity link, and the row named is one of those
  at zero. It is the edge of the range, where there is no estimate and no standard error. `0.58.2` answered some of these,
  with a mean of `10⁻⁶` to `10⁻¹¹`. A maximum that is not the only one is `NotConverged`.
- **Quasi-Poisson under the identity link has one outcome in every unit** of the response.
- **Small counts.** Poisson under the identity link refused responses all below about `10⁻¹⁸`. It answers them from `10⁻³⁰⁰`.

**What it was, and is.** Drawn panels with a zero count, at the default control; each verdict is an independent calculation's.
`0.58.2` first, then this version. Quasi-Poisson has the same figures but where two are given.

| panels | with an estimate | answered | without | answered |
|---|---|---|---|---|
| 200 lines of 12 counts, means 1 to 4 | 179 | 71, 179 | 21 | 1, 0 |
| 200, means 0.5 to 8 | 116 | 46, 116 | 84 | 12, 0 |
| 200, means 3 to 1 | 184 | 100, 184 | 16 | 0, 0 |
| 1920 of 4 to 200 rows, one to four columns | 1213 | 627 (quasi 629), 1213 | 698 | 75 (quasi 76), 0 |

The 1920 have binary columns, offsets, unequal weights and weights of zero, no intercept, counts to `10⁸` with one zero, or most
counts zero. Nine of them have a column that is a sum of others: each has the outcome of the panel without it, and reports
it. No answer is more than 0.042 of a standard error from the estimate, and no standard error is off by more than 0.3%. There
is no exception. 21000 more panels have the same outcome at 25 iterations as at 1000, and a fit that is gained took at
most 20.

**Units.** 2100 of these panels under quasi-Poisson, each in 22 units from `10⁻²⁸⁰` to `10²⁹⁰` in at most 50 iterations: none has an outcome that turns on its unit, where
1153 had. The farthest answer from the same panel's in its own unit is 0.195 of a standard error, inside the bound of 0.2.

**Ordinary data.** 144000 fits, every family and link, one by one against `0.58.2`: all 36583 answers that stay have the same
bits, and none moved. Four are now refused, two panels under both families, and both have their maximum on the edge.
196 are gained, each within `10⁻¹³` of a standard error of its estimate. 18 refusals name another cause or row. No recorded fit (`glm-bits.txt`)
and no law vector moves.

**The square root** had the same fault less often: of the 600 lines two were refused that have an estimate, and of
336 varied panels that have one, 22. None is now. It gets the same second start. An
answer it gave stands, so a maximum on the edge can still be answered there when the count at that row is zero: 14
of 82 such panels, as before.

**What it still cannot do.**

- Fit a panel whose maximum is on the edge, 121 of the 600 lines above. Another link, or fewer terms, is the remedy; a higher cap is not.
- At a cap well below the default, a fit whose second start does not end in time is refused as before, `MeanOutOfRange` or
  `NotConverged`.
- The negative binomial under the identity link is unchanged. With θ stated as 2 it refuses 310 of the 600 lines. Its likelihood is not
  concave there, so the same start would not prove an estimate.
