"""The fifty-digit reference for Fuaran.Compute.Distributions (Phase 618, DECISIONS.md D79; the
distributions as values since Phase 629, D629.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 50`. Install it
into a virtual environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`);
nothing here is installed into the system Python and the environment is never committed. The incomplete
gamma and beta references are `../SpecialReference/special_reference.py`'s (Phase 631), imported, so the
two packages are measured against one reference.

Two modes, each reading and writing plain text:

  python distributions_reference.py references < cases.txt
      Each input line is `<id> <op> <hex> [<hex> ...]`, the operands as IEEE-754 binary64 bit patterns in
      sixteen lowercase hex digits, in the function's argument order; a quantile carries the package's
      answer as one more operand. Each output line is `<id> <hex>`: the true value rounded once to the
      nearest double. This is how `DistributionsVectors.references` was made.

  python distributions_reference.py check < answers.txt
      Each input line is `<op> <hex> [<hex> ...] <hex>`: the operands and then the package's answer (an
      `<op>` of the form `<function>:<candidate>` or `<function>@<range>`, or both, is scored under its
      own heading). Prints, per op, the
      count, the largest and the 99th-percentile distance from the reference in units in the last place
      of the correctly rounded value, the mean, and the three worst inputs. An input whose true value is
      below `1e-290` in magnitude, or that mpmath cannot take, is counted as unreferenced.

The functions:

  `Normal.cdf` is `ncdf`, and `Normal.quantile` the root of it nearest the answer.
  `StudentT.cdf nu x`: the tail beyond `|x|` is `I_z(nu/2, 1/2) / 2` at `z = nu / (nu + x^2)` formed at fifty
      digits, by `betainc` at every `nu` (with one parameter one half its hypergeometric route is quick and
      agrees with itself at seventy digits; integrating the density instead is five parts in `1e12` out
      in a deep tail). The lower tail is the tail and the upper its complement.
  `ChiSquare.cdf k x` is `P(k/2, x/2)`.
  `FisherF.cdf d1 d2 x` is `I_w(d1/2, d2/2)` at `w = d1 x / (d1 x + d2)` formed at fifty digits, the
      special functions' reference as it is.
  A quantile has no closed reference: the package's answer is corrected by Newton steps on the
      distribution function taken at fifty digits, which land within `1e-25` of the root from any answer
      the package gives, and that corrected value is the reference (the root nearest the answer).

The distributions as values (Phase 629). An op is `<Kind>.<operation>/<Family>`, the family the union
case, and its operands are the case's parameters in order, then the point (or the probability, and for
a quantile the package's answer):

  `Continuous.logPdf`, `.pdf`, `.cdf`, `.sf` and `.quantile` over `Normal`, `LogNormal`, `Gamma`, `Beta`,
      `Weibull`, `StudentT`, `ChiSquare`, `FisherF` and `Uniform`: each log-density is its closed form in
      `log`, `log1p` and `loggamma`; each distribution function and survival function is `ncdf`, the
      special functions' reference (`gamma_p`, `gamma_q`, `regularized_beta` and its complement) or a
      closed form in `expm1`, the survival function read on its own side; a quantile is the Newton
      correction above, its residual read on the upper tail above one half.
  `Discrete.logPmf`, `.pmf`, `.cdf` and `.sf` over `Bernoulli`, `Binomial`, `Poisson`, `NegativeBinomial`,
      `Geometric` and `Hypergeometric`: each log-mass is its closed form in `loggamma`; each tail is the
      masses SUMMED at fifty digits from the point outwards, each from the last by its exact ratio, until
      a term is below `1e-60` of the sum and falling. No incomplete function is read, so the package's
      tails (which are incomplete beta and gamma functions) are measured against an independent sum.
      The geometric tail alone is its closed form, `(1 - p)^(k + 1)`.
      A discrete quantile is an integer and has no reference here: the laws hold it to its definition.

In `check`, an op whose operation is `logPdf` or `logPmf` also prints `either`: the largest, over the
inputs, of the smaller of the logarithm's distance in its own last place and its absolute error in
units of `2^-53` (the relative error of the density itself, in the last place of one). A logarithm near
zero is far from its reference in its own last place and exact as a density; one of minus a thousand
is the other way about. `either` is the measure that says a value is right in one of the two senses.
"""
import math
import os
import sys

import mpmath
from mpmath import mp, mpf

sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "SpecialReference"))
from special_reference import (  # noqa: E402
    beta_ln,
    gamma_p,
    gamma_q,
    of_hex,
    regularized_beta,
    regularized_beta_complement,
    to_hex,
    ulps,
)

mp.dps = 50

TINY_RESULT = mpf(10) ** -290
HALF = mpf(1) / 2


def t_density(nu, t):
    nu, t = mpf(nu), mpf(t)
    return mpmath.exp(-(nu + 1) / 2 * mpmath.log1p(t * t / nu) - mpmath.log(nu) / 2 - beta_ln(nu / 2, HALF))


def t_tail(nu, t):
    """P(T >= t) for t >= 0, to the tail's own last places."""
    nu, t = mpf(nu), mpf(t)
    if t == 0:
        return HALF
    return mpmath.betainc(nu / 2, HALF, 0, nu / (nu + t * t), regularized=True) / 2


def t_cdf(nu, x):
    return t_tail(nu, -mpf(x)) if x < 0 else 1 - t_tail(nu, x)


def chi_cdf(k, x):
    return gamma_p(mpf(k) / 2, mpf(x) / 2)


def chi_density(k, x):
    a, x = mpf(k) / 2, mpf(x)
    return mpmath.exp((a - 1) * mpmath.log(x / 2) - x / 2 - mpmath.loggamma(a)) / 2


def f_cdf(d1, d2, x):
    # The special functions' reference as it is. (Until Phase 636 that reference integrated the density
    # where both parameters are large, parts in a million out forty decades down a tail, and this
    # function read `betainc` there instead; the reference is a continued fraction now, accurate in a
    # tail, and every vector's reference re-derives to the same bits.)
    d1, d2, x = mpf(d1), mpf(d2), mpf(x)
    return regularized_beta(d1 / 2, d2 / 2, d1 * x / (d1 * x + d2))


def f_density(d1, d2, x):
    d1, d2, x = mpf(d1), mpf(d2), mpf(x)
    a, b = d1 / 2, d2 / 2
    return mpmath.exp(
        a * mpmath.log(d1 / d2) + (a - 1) * mpmath.log(x) - (a + b) * mpmath.log1p(d1 * x / d2) - beta_ln(a, b)
    )


def newton(distribution, density, p, answer, upper=None):
    """The root of `distribution x = p` nearest `answer`. `upper x`, where given, is `1 - distribution x`
    computed directly, and is what the residual reads above one half."""
    x, p = mpf(answer), mpf(p)
    for _ in range(4):
        if upper is not None and p > HALF:
            residual = (1 - p) - upper(x)
        else:
            residual = distribution(x) - p
        x = x - residual / density(x)
    return x


def t_quantile(nu, p, answer):
    # the lower tail is the function computed directly: above one half, the mirrored root
    if answer < 0:
        return newton(lambda x: t_tail(nu, -x), lambda x: t_density(nu, x), p, answer)
    return -newton(lambda x: t_tail(nu, -x), lambda x: t_density(nu, x), 1 - mpf(p), -answer)


def chi_quantile(k, p, answer):
    return newton(
        lambda x: chi_cdf(k, x), lambda x: chi_density(k, x), p, answer, lambda x: gamma_q(mpf(k) / 2, x / 2)
    )


def f_quantile(d1, d2, p, answer):
    # above one half, the root of the mirrored distribution at the reciprocal
    if p > 0.5:
        return 1 / newton(lambda x: f_cdf(d2, d1, x), lambda x: f_density(d2, d1, x), 1 - mpf(p), 1 / mpf(answer))
    return newton(lambda x: f_cdf(d1, d2, x), lambda x: f_density(d1, d2, x), p, answer)


def normal_quantile(p, answer):
    return newton(mpmath.ncdf, mpmath.npdf, p, answer, lambda x: mpmath.ncdf(-x))


CDF = {
    "Normal.cdf": lambda x: mpmath.ncdf(mpf(x)),
    "StudentT.cdf": t_cdf,
    "ChiSquare.cdf": chi_cdf,
    "FisherF.cdf": f_cdf,
}

QUANTILE = {
    "Normal.quantile": normal_quantile,
    "StudentT.quantile": t_quantile,
    "ChiSquare.quantile": chi_quantile,
    "FisherF.quantile": f_quantile,
}


# ---- Phase 629: a distribution as a value ----------------------------------------------------------

HALF_LN_2PI = mpmath.log(2 * mpmath.pi) / 2
NEG_INF = mpf("-inf")


def times_log(c, z):
    """`c log z`, and zero at a coefficient of zero whatever `z` is: the logarithm of a zeroth power."""
    return mpf(0) if c == 0 else c * mpmath.log(z)


def times_log1p(c, z):
    """`c log (1 + z)`, zero at a coefficient of zero."""
    return mpf(0) if c == 0 else c * mpmath.log1p(z)


def gamma_log_density(shape, scale, x):
    u = x / scale
    return times_log(shape - 1, u) - u - mpmath.loggamma(shape) - mpmath.log(scale)


def continuous(family, params):
    """`(log density, P(X <= x), P(X > x))` of a continuous family, each a function of the point,
    inside the support."""
    p = [mpf(v) for v in params]
    if family == "Normal":
        m, s = p
        return (
            lambda x: -((x - m) / s) ** 2 / 2 - mpmath.log(s) - HALF_LN_2PI,
            lambda x: mpmath.ncdf((x - m) / s),
            lambda x: mpmath.ncdf((m - x) / s),
        )
    if family == "LogNormal":
        m, s = p
        return (
            lambda x: -((mpmath.log(x) - m) / s) ** 2 / 2 - mpmath.log(s) - mpmath.log(x) - HALF_LN_2PI,
            lambda x: mpmath.ncdf((mpmath.log(x) - m) / s),
            lambda x: mpmath.ncdf((m - mpmath.log(x)) / s),
        )
    if family in ("Gamma", "ChiSquare"):
        shape, scale = p if family == "Gamma" else (p[0] / 2, mpf(2))
        return (
            lambda x: gamma_log_density(shape, scale, x),
            lambda x: gamma_p(shape, x / scale),
            lambda x: gamma_q(shape, x / scale),
        )
    if family == "Beta":
        a, b = p
        return (
            lambda x: times_log(a - 1, x) + times_log1p(b - 1, -x) - beta_ln(a, b),
            lambda x: regularized_beta(a, b, x),
            lambda x: regularized_beta_complement(a, b, x),
        )
    if family == "Weibull":
        k, scale = p
        return (
            lambda x: mpmath.log(k) - mpmath.log(scale) + times_log(k - 1, x / scale) - (x / scale) ** k,
            lambda x: -mpmath.expm1(-((x / scale) ** k)),
            lambda x: mpmath.exp(-((x / scale) ** k)),
        )
    if family == "StudentT":
        (nu,) = p
        return (
            lambda x: mpmath.log(t_density(nu, x)),
            lambda x: t_cdf(nu, x),
            lambda x: t_cdf(nu, -x),
        )
    if family == "FisherF":
        d1, d2 = p
        return (
            # the density at zero is one where `d1` is two, a zeroth power of zero
            lambda x: mpf(0) if x == 0 and d1 == 2 else mpmath.log(f_density(d1, d2, x)),
            # each on the side whose argument is not a rounded complement at fifty digits
            lambda x: f_cdf(d1, d2, x) if d1 * x <= d2 else 1 - regularized_beta(d2 / 2, d1 / 2, d2 / (d1 * x + d2)),
            lambda x: regularized_beta(d2 / 2, d1 / 2, d2 / (d1 * x + d2)) if d1 * x > d2 else 1 - f_cdf(d1, d2, x),
        )
    if family == "Uniform":
        lo, hi = p
        return (
            lambda x: -mpmath.log(hi - lo),
            lambda x: (x - lo) / (hi - lo),
            lambda x: (hi - x) / (hi - lo),
        )
    raise ValueError(f"no continuous family {family}")


def discrete(family, params):
    """`(log mass, low, high, down, up)` of a discrete family: the support's ends (`high` None where it
    has none), and the exact ratios `mass (j - 1) / mass j` and `mass (j + 1) / mass j`."""
    if family == "Bernoulli":
        return discrete("Binomial", [1.0, params[0]])
    if family == "Geometric":
        return discrete("NegativeBinomial", [1.0, params[0]])
    if family == "Binomial":
        n, p = int(params[0]), mpf(params[1])
        return (
            lambda k: mpmath.loggamma(n + 1) - mpmath.loggamma(k + 1) - mpmath.loggamma(n - k + 1)
            + times_log(k, p) + times_log1p(n - k, -p),
            0,
            n,
            lambda j: j * (1 - p) / ((n - j + 1) * p),
            lambda j: (n - j) * p / ((j + 1) * (1 - p)),
        )
    if family == "Poisson":
        rate = mpf(params[0])
        return (
            lambda k: k * mpmath.log(rate) - rate - mpmath.loggamma(k + 1),
            0,
            None,
            lambda j: j / rate,
            lambda j: rate / (j + 1),
        )
    if family == "NegativeBinomial":
        r, p = mpf(params[0]), mpf(params[1])
        return (
            lambda k: mpmath.loggamma(k + r) - mpmath.loggamma(k + 1) - mpmath.loggamma(r)
            + r * mpmath.log(p) + times_log1p(k, -p),
            0,
            None,
            lambda j: j / ((j - 1 + r) * (1 - p)),
            lambda j: (j + r) * (1 - p) / (j + 1),
        )
    if family == "Hypergeometric":
        big, good, drawn = (int(v) for v in params)

        def choose(n, k):
            return mpmath.loggamma(n + 1) - mpmath.loggamma(k + 1) - mpmath.loggamma(n - k + 1)

        return (
            lambda k: choose(good, k) + choose(big - good, drawn - k) - choose(big, drawn),
            max(0, drawn - (big - good)),
            min(drawn, good),
            lambda j: mpf(j) * (big - good - drawn + j) / (mpf(good - j + 1) * (drawn - j + 1)),
            lambda j: mpf(good - j) * (drawn - j) / (mpf(j + 1) * (big - good - drawn + j + 1)),
        )
    raise ValueError(f"no discrete family {family}")


def summed(log_mass, start, ratio, step, end):
    """The masses summed from `start` in steps of `step` to `end` (None: no end), each from the last
    by `ratio`, until a term is below `1e-60` of the sum and falling."""
    term = mpmath.exp(log_mass(start))
    total, j = term, start
    while end is None or j != end:
        following = term * ratio(j)
        j += step
        total += following
        if following < term and following < total * mpf(10) ** -60:
            break
        term = following
    return total


def discrete_tail(family, params, k, upper):
    """`P(X > k)` where `upper`, else `P(X <= k)`. The geometric tail is its closed form,
    `(1 - p)^(k + 1)`, a sum of ten thousand million terms at a `p` of `1e-10`; every other is summed."""
    if family == "Geometric" and k >= 0:
        log_tail = (k + 1) * mpmath.log1p(-mpf(params[0]))
        return mpmath.exp(log_tail) if upper else -mpmath.expm1(log_tail)
    log_mass, low, high, down, up = discrete(family, params)
    if upper:
        if high is not None and k >= high:
            return mpf(0)
        return mpf(1) if k < low else summed(log_mass, k + 1, up, 1, high)
    if k < low:
        return mpf(0)
    return mpf(1) if high is not None and k >= high else summed(log_mass, k, down, -1, low)


def family_reference(op, operands, answer):
    """The reference of `<Kind>.<operation>/<Family>`."""
    name, family = op.split("/")
    kind, operation = name.split(".")
    params, point = operands[:-1], operands[-1]
    if kind == "Continuous":
        log_density, lower, upper = continuous(family, params)
        if operation == "logPdf":
            return log_density(mpf(point))
        if operation == "pdf":
            return mpmath.exp(log_density(mpf(point)))
        if operation == "cdf":
            return lower(mpf(point))
        if operation == "sf":
            return upper(mpf(point))
        if operation == "quantile":
            if answer != answer or math.isinf(answer) or answer == 0.0:
                raise ValueError("a quantile's reference is taken from a finite, non-zero answer")
            return newton(lower, lambda x: mpmath.exp(log_density(x)), point, answer, upper)
    if kind == "Discrete":
        k = int(point)
        if operation == "logPmf":
            return discrete(family, params)[0](k)
        if operation == "pmf":
            return mpmath.exp(discrete(family, params)[0](k))
        if operation in ("cdf", "sf"):
            return discrete_tail(family, params, k, operation == "sf")
    raise ValueError(f"no reference for {op}")


def is_quantile(op):
    return op.split("/")[0].endswith(".quantile")


def reference(op, operands, answer):
    if "/" in op:
        return family_reference(op, operands, answer)
    if op in CDF:
        return CDF[op](*operands)
    if answer != answer or math.isinf(answer) or answer == 0.0:
        raise ValueError("a quantile's reference is taken from a finite, non-zero answer")
    return QUANTILE[op](*operands, answer)


def references():
    for line in sys.stdin:
        parts = line.split()
        if not parts:
            continue
        identity, op, values = parts[0], parts[1], [of_hex(h) for h in parts[2:]]
        if is_quantile(op):
            want = reference(op, values[:-1], values[-1])
        else:
            want = reference(op, values, None)
        print(identity, to_hex(float(want)))


def check():
    by_op = {}
    log_error = {}
    for line in sys.stdin:
        parts = line.split()
        if not parts:
            continue
        # `<function>:<label>` scores the function under its own heading (a range, or a candidate).
        op, values = parts[0], [of_hex(h) if h != "nan" else math.nan for h in parts[1:]]
        operands, answer = values[:-1], values[-1]
        try:
            want = reference(op.split("@")[0].split(":")[0], operands, answer)
        except Exception as error:  # a reference mpmath cannot take is counted, never dropped quietly
            by_op.setdefault(op, []).append((math.nan, operands, str(error)))
            continue
        if want != 0 and abs(want) < TINY_RESULT:
            # rounded on the subnormal grid, where a unit in the last place is not a relative measure
            by_op.setdefault(op, []).append((math.nan, operands, "below 1e-290"))
            continue
        by_op.setdefault(op, []).append((ulps(answer, want), operands, ""))
        if ".log" in op and answer == answer and not math.isinf(answer):
            apart = float(abs(mpf(answer) - want) * mpf(2) ** 53)
            log_error[op] = max(log_error.get(op, 0.0), min(apart, ulps(answer, want)))
    for op, rows in by_op.items():
        unreferenced = [r for r in rows if r[0] != r[0]]
        scored = sorted((r for r in rows if r[0] == r[0]), key=lambda r: -r[0])
        if not scored:
            print(f"{op}: no reference for any of {len(rows)} inputs ({unreferenced[0][2]})")
            continue
        finite = [r[0] for r in scored if r[0] != math.inf]
        print(
            f"{op}: n={len(scored)} max={scored[0][0]:.4g} p99={scored[len(scored) // 100][0]:.4g} "
            f"mean={sum(finite) / max(1, len(finite)):.4g} unreferenced={len(unreferenced)} "
            f"worst={[tuple(r[1]) for r in scored[:3]]}"
            + (f" either={log_error[op]:.4g}" if op in log_error else "")
        )


if __name__ == "__main__":
    mode = sys.argv[1] if len(sys.argv) > 1 else ""
    if mode == "references":
        references()
    elif mode == "check":
        check()
    else:
        sys.exit(__doc__)
