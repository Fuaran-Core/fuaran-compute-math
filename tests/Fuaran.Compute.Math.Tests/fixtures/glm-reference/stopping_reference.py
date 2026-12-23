"""The high-precision reference for where a GLM fit stops, and for the unit deviances it reads (D1000022.1).

Standard library only, `decimal`, and the elimination and the negative binomial's half deviance of
`large_counts_reference.py` beside this file. Run under CPython 3.

    python stopping_reference.py fits > stopping.json                  # the fits the suite holds `Glm.fit` to
    dotnet run --project tests/Fuaran.Compute.Math.Tests -- --unit-deviance-cases 60000 > drawn.txt
    python stopping_reference.py deviance < drawn.txt                  # scores the unit deviances
    python stopping_reference.py points < cases.txt                    # `<family> <p> <y> <mu>`, adds the reference

**The fits.** Each count, weight, offset and design cell is the exact value of its double. Two negative binomial panels
that 0.58.1 answered far from their estimate; and drawn panels of two to four columns, with zero counts, unequal weights
and offsets, at a small and a large scale, under every family and link that iterates but probit. The estimate is a zero of
the gradient of the deviance where the deviance curves up in every direction, found by Newton's method from the
coefficients the panel was drawn with (the two from an intercept alone): the second derivatives are those of the deviance itself, each a central difference
at 1e-60 in arithmetic of 200 digits, and a step is halved until the deviance falls. `Glm` starts from the responses and
steps by weighted least squares on the expected second derivatives, so the two share neither start, steps nor stopping.
A step below 1e-30 standard errors ends it. A panel for which that does not come is left out, and so named on stderr. The
standard errors are the roots of the diagonal of the inverse expected information times the dispersion: one for the counts
and the binomial, the deviance over its degrees of freedom for the Gaussian, Pearson's statistic over them otherwise.

**The unit deviances.** Each input line is `<family> <p> <y> <mu> <h>`, the family a name and the rest IEEE-754 bit
patterns in hex, `h` half the unit deviance as evaluated, infinite where the whole passes the largest float. The reference is the textbook form at 150 digits, which cancels
at most about 40 of them. The distance is in units of 2^-53 of the half deviance itself.
"""
import json
import math
import random
import sys
from decimal import Decimal as D, getcontext

import large_counts_reference as counts
from count_sums_reference import from_hex, to_hex

U = D(2) ** -53


# ---- the unit deviances --------------------------------------------------------------------------------------------


def y_log(a, b):
    return D(0) if a == 0 else a * (a / b).ln()


def half(family, p, y, mu):
    """Half the unit deviance, by its textbook form."""
    if family == "tweedie" and p == 1:
        family = "poisson"
    if family == "tweedie" and p == 2:
        family = "gamma"
    if family in ("poisson", "quasiPoisson"):
        return y_log(y, mu) - (y - mu)
    if family == "gamma":
        return (y - mu) / mu - (y / mu).ln()
    if family == "tweedie":
        a, b = 1 - p, 2 - p
        first = D(0) if y == 0 else y * (y**a - mu**a) / a
        second = ((D(0) if y == 0 else y**b) - mu**b) / b
        return first - second
    if family == "binomial":
        return y_log(y, mu) + y_log(1 - y, 1 - mu)
    if family == "gaussian":
        return (y - mu) ** 2 / 2
    if family == "inverseGaussian":
        return (y - mu) ** 2 / (2 * y * mu * mu)
    if family == "negativeBinomial":
        return counts.half_deviance(p, y, mu)
    raise ValueError(family)


def score(line):
    family = line.split()[0]
    p, y, mu, h = (from_hex(v) for v in line.split()[1:5])
    getcontext().prec = 150
    ref = half(family, D(p), D(y), D(mu))
    if ref == 0:
        return family, (0.0 if h == 0 else math.inf), line
    if not math.isfinite(h):
        return family, (0.0 if 2 * ref > sys.float_info.max else math.inf), line
    return family, float(abs(D(h) - ref) / ref / U), line


def deviance():
    from multiprocessing import Pool

    lines = [v for v in sys.stdin.read().splitlines() if len(v.split()) == 5]
    with Pool() as pool:
        rows = list(pool.imap_unordered(score, lines, 500))
    for family in sorted({r[0] for r in rows}):
        scored = sorted((r for r in rows if r[0] == family), key=lambda e: e[1], reverse=True)
        n = len(scored)
        print(
            f"{family}: {n} lines, largest {scored[0][1]:.3f} u, 99.9th percentile {scored[n // 1000][1]:.3f} u, "
            f"median {scored[n // 2][1]:.3f} u"
        )
        for _, d, line in scored[:6]:
            p, y, mu, _ = (from_hex(v) for v in line.split()[1:])
            print(f"    {d:.3f} u at p = {p!r}, y = {y!r}, mu = {mu!r}    worst {' '.join(line.split()[:4])}")


def points():
    getcontext().prec = 150
    for line in sys.stdin:
        if line.split():
            family, p, y, mu = line.split()[:4]
            ref = half(family, *(D(from_hex(v)) for v in (p, y, mu)))
            print(family, p, y, mu, to_hex(float(ref)))


# ---- the fits ------------------------------------------------------------------------------------------------------

# The two panels 0.58.1 answered far from their estimate: x by columns, and the counts at scale one.
FLAT = {
    "ten rows, four zero": (
        [
            [-0.18, 0.32, 0.568, 0.296, 0.388, -0.282, 0.722, 0.236, 0.018, -0.384],
            [0.094, -0.079, 0.308, 0.626, 0.174, 1.391, -0.69, -1.644, 1.16, -0.616],
            [0.753, -1.664, -0.607, 2.521, 1.442, 0.452, -0.101, -1.202, -1.314, -1.26],
        ],
        [
            *(0.0, 0.22673638747723426, 0.20019766959943033, 0.0, 0.0),
            *(0.3604778462193624, 0.7877876987742897, 0.0, 0.030378317849781913, 1.3999734868037144),
        ],
    ),
    "thirteen rows, six zero": (
        [
            [-0.056, -1.106, -0.941, -0.591, -0.437, 1.33, 0.825, -0.6, 1.354, -0.109, 0.636, -1.104, -0.545],
            [-0.952, -1.27, -1.38, -0.344, -0.011, -0.253, -1.866, 0.136, -0.159, -0.732, -0.81, -0.718, -1.553],
            [-1.881, 0.65, -0.621, 1.955, -0.559, -1.258, 1.715, -0.421, -0.628, 3.148, -0.002, 1.325, 0.257],
        ],
        [
            *(0.8702898953905148, 0.0, 0.8486229605906983, 0.0, 3.117635251584927, 4.0547961804622386),
            *(0.025649588010910586, 4.098875657724409, 0.0, 0.0, 1.3418639236192187, 0.0, 0.0),
        ],
    ),
}

COUNTS = [
    *(("poisson", "log", None), ("poisson", "identity", None), ("poisson", "sqrt", None)),
    *(("quasiPoisson", "log", None), ("quasiPoisson", "identity", None)),
    *(("negativeBinomial", "log", 2.0), ("negativeBinomial", "sqrt", 2.0)),
]
MEASURES = [
    *(("gaussian", "log", None), ("gaussian", "inverse", None), ("gamma", "log", None), ("gamma", "identity", None)),
    *(("inverseGaussian", "log", None), ("inverseGaussian", "identity", None), ("inverseGaussian", "inverseSquare", None)),
    *(("tweedie", "log", 1.5), ("tweedie", "log", 3.0)),
]
SHARES = [("binomial", "logit", None), ("binomial", "cloglog", None), ("quasiBinomial", "cloglog", None)]


def variance(family, p, m):
    return {
        "gaussian": lambda: D(1),
        "poisson": lambda: m,
        "quasiPoisson": lambda: m,
        "gamma": lambda: m * m,
        "inverseGaussian": lambda: m**3,
        "tweedie": lambda: m**p,
        "binomial": lambda: m * (1 - m),
        "quasiBinomial": lambda: m * (1 - m),
        "negativeBinomial": lambda: m + m * m / p,
    }[family]()


def mean(link, e):
    """The mean at a linear predictor and its derivative; None outside the link's domain, or past `Decimal`'s."""
    if link in ("inverse", "inverseSquare", "sqrt") and e <= 0 or link == "log" and e > 5000:
        return None
    if link == "identity":
        return e, D(1)
    if link == "log":
        return e.exp(), e.exp()
    if link == "logit":
        m = 1 / (1 + (-e).exp())
        return m, m * (1 - m)
    if link == "cloglog":
        miss = (-e.exp()).exp()
        return 1 - miss, e.exp() * miss
    if link == "inverse":
        return 1 / e, -1 / (e * e)
    if link == "inverseSquare":
        return 1 / e.sqrt(), -1 / (2 * e * e.sqrt())
    if link == "sqrt":
        return e * e, 2 * e
    raise ValueError(link)


class Model:
    def __init__(self, family, link, p, x, y, w, o):
        self.family, self.link, self.p = family, link, None if p is None else D(p)
        self.x = [[D(v) for v in r] for r in x]
        self.y, self.w, self.o = ([D(v) for v in c] for c in (y, w, o))

    def eta(self, b):
        return [sum(p * q for p, q in zip(r, b)) + o for r, o in zip(self.x, self.o)]

    def slope(self, y, e):
        """The derivative of a row's half deviance in its linear predictor, sign turned."""
        m, d = mean(self.link, e)
        return (y - m) / variance(self.family, self.p, m) * d

    def deviance(self, b):
        """The deviance; None where a mean is outside the family's range."""
        kind = "binomial" if self.family == "quasiBinomial" else self.family
        total = D(0)
        for y, w, e in zip(self.y, self.w, self.eta(b)):
            at = mean(self.link, e)
            if at is None or (self.family != "gaussian" and at[0] <= 0) or (kind == "binomial" and at[0] >= 1):
                return None
            total += 2 * w * half(kind, self.p, y, at[0])
        return total

    def expected(self, b):
        def one(e):
            m, d = mean(self.link, e)
            return d * d / variance(self.family, self.p, m)

        return counts.gram(self.x, [w * one(e) for w, e in zip(self.w, self.eta(b))])

    def observed(self, b):
        def one(y, e):
            h = D("1e-60") * abs(e)
            return -(self.slope(y, e + h) - self.slope(y, e - h)) / (2 * h)

        return counts.gram(self.x, [w * one(y, e) for y, w, e in zip(self.y, self.w, self.eta(b))])

    def errors(self, b):
        n = len(b)
        inverse = counts.solve(self.expected(b), [[D(int(i == j)) for i in range(n)] for j in range(n)])
        return [inverse[j][j].sqrt() for j in range(n)]

    def dispersion(self, b):
        if self.family in ("poisson", "binomial", "negativeBinomial"):
            return D(1)
        df = len(self.y) - len(b)
        if self.family == "gaussian":
            return self.deviance(b) / df
        means = [mean(self.link, e)[0] for e in self.eta(b)]
        return sum(w * (y - m) ** 2 / variance(self.family, self.p, m) for y, w, m in zip(self.y, self.w, means)) / df

    def estimate(self, b):
        """The zero of the gradient Newton's method reaches from b, or None."""
        at = self.deviance(b)
        for _ in range(400):
            if at is None:
                return None
            g = [
                sum(w * self.slope(y, e) * r[j] for y, w, e, r in zip(self.y, self.w, self.eta(b), self.x))
                for j in range(len(b))
            ]
            curve = self.observed(b)
            up = convex(curve)
            (step,) = counts.solve(curve if up else self.expected(b), [g])
            if up and max(abs(s) / e for s, e in zip(step, self.errors(b))) < D("1e-30"):
                return [p + s for p, s in zip(b, step)]
            for _ in range(200):
                to = [p + s for p, s in zip(b, step)]
                then = self.deviance(to)
                if then is not None and then <= at:
                    break
                step = [s / 2 for s in step]
            else:
                return None
            b, at = to, then
        return None


def convex(a):
    """Whether a symmetric matrix is positive definite, by the pivots of its elimination."""
    m = [list(r) for r in a]
    for k in range(len(m)):
        if m[k][k] <= 0:
            return False
        for r in range(k + 1, len(m)):
            f = m[r][k] / m[k][k]
            m[r] = [x - f * y for x, y in zip(m[r], m[k])]
    return True


def short(v, digits):
    return float(f"{v:.{digits}g}")


def drawn():
    for seed in range(1, 10):
        g = random.Random(1000022 + seed)
        n, p = g.randint(9, 20), g.randint(2, 4)
        # Every third panel is nearly exact; of the others one has zero counts.
        spread, share = (1e-6, 0.0) if seed % 3 == 0 else (0.6, 0.2 * (seed % 3 - 1))
        noise = [spread * g.gauss(0, 1) for _ in range(n)]
        zero = [g.random() < share for _ in range(n)]
        w = [round(g.uniform(0.2, 3), 2) if seed % 2 else 1.0 for _ in range(n)]
        shift = [round(g.gauss(0, 0.4), 2) if seed % 4 > 1 else 0.0 for _ in range(n)]
        wide = [[1.0] + [round(g.gauss(0, 1), 2) for _ in range(p - 1)] for _ in range(n)]
        positive = [[1.0] + [round(g.random(), 2) for _ in range(p - 1)] for _ in range(n)]
        at = [round(g.gauss(0, 0.5), 2) for _ in range(p)]
        above = [round(g.uniform(0.2, 1.5), 2) for _ in range(p)]
        digits = 14 if spread < 1e-3 else 6
        for family, link, power in COUNTS + MEASURES + SHARES:
            free = link in ("log", "logit", "cloglog")
            x, b = (wide, at) if free else (positive, above)
            o = shift if free else [0.0] * n
            eta = [sum(p * q for p, q in zip(r, b)) + v for r, v in zip(x, o)]
            means = [float(mean(link, D(e))[0]) for e in eta]
            share_of = (family, link, power) in SHARES
            count = (family, link, power) in COUNTS
            for scale in ("30", "1e9") if share_of else ("1e2", "1e9", "1e12") if count else ("1e-6", "1e9"):
                s = float(scale)
                name = f"drawn {seed}"
                if share_of:
                    trials = [math.ceil(s * v) for v in w]
                    y = [round(min(1.0, m * math.exp(e)) * t) / t for m, e, t in zip(means, noise, trials)]
                    yield name, family, link, power, scale, x, y, [float(t) for t in trials], o, b
                    continue
                y = [short(m * math.exp(e) * s, digits) for m, e in zip(means, noise)]
                if count:
                    y = [float(round(v)) for v in y]
                if count or power == 1.5:
                    y = [0.0 if z else v for z, v in zip(zero, y)]
                d = D(s)
                to = {"identity": d, "sqrt": d.sqrt(), "inverse": 1 / d, "inverseSquare": 1 / (d * d)}.get(link)
                start = [D(b[0]) + d.ln(), *b[1:]] if link == "log" else [to * D(v) for v in b]
                yield name, family, link, power, scale, x, y, w, o, start


def flat():
    for name, (columns, rate) in FLAT.items():
        n = len(rate)
        x = [[1.0] + [c[i] for c in columns] for i in range(n)]
        for scale in ("1e30", "1e200"):
            y = [float(round(v * float(scale))) for v in rate]
            for theta in (0.1, 2.0, 300.0):
                yield name, "negativeBinomial", "log", theta, scale, x, y, [1.0] * n, [0.0] * n, [D(scale).ln(), 0, 0, 0]


def one(case):
    name, family, link, power, scale, x, y, w, o, start = case
    out = {"name": name, "family": family, "link": link, "power": power, "scale": scale}
    # The gradient at large counts cancels the counts' own digits.
    getcontext().prec = 200 + int(max(0, math.log10(max(y))))
    model = Model(family, link, power, x, y, w, o)
    b = model.estimate([D(v) for v in start])
    if b is None:
        return out, None
    phi = model.dispersion(b)
    deviance, errors = model.deviance(b), [e * phi.sqrt() for e in model.errors(b)]
    out.update(x=x, y=y, weights=w, offset=o)
    out.update(coefficients=[float(v) for v in b], standardErrors=[float(v) for v in errors])
    out.update(deviance=float(deviance), dispersion=float(phi))
    return out, True


def fits():
    from multiprocessing import Pool

    with Pool() as pool:
        done = pool.map(one, [*flat(), *drawn()], chunksize=1)
    for c, found in done:
        if found is None:
            print("no estimate found:", c, file=sys.stderr)
    sys.stdout.reconfigure(newline="\n")
    print('{"cases": [')
    print(",\n".join(json.dumps(c) for c, found in done if found))
    print("]}")


if __name__ == "__main__":  # the guard multiprocessing needs
    {"fits": fits, "deviance": deviance, "points": points}[sys.argv[1]]()
