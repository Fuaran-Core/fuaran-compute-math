"""The high-precision reference for the negative binomial at large counts (D1000018.1).

Standard library only: `decimal`, and the digamma and trigamma functions of `count_sums_reference.py` beside this
file. Run under CPython 3.

    python large_counts_reference.py fits > large-counts.json          # the fits the suite holds `Glm.fit` to
    python large_counts_reference.py zeros > zero-counts.json          # and those with many zero counts
    dotnet run --project tests/Fuaran.Compute.Math.Tests -- --half-deviance-cases 200000 > drawn.txt
    python large_counts_reference.py deviance < drawn.txt              # scores the half deviance
    python large_counts_reference.py points < cases.txt                # reads `<theta> <y> <mu>`, adds reference and size

**The fits.** Panels made here, each count, weight, offset and design cell the exact value of its double: the eight rows
`x` = 1..8, `y` = 2, 3, 5, 4, 7, 8, 8, 11 times a scale; and drawn panels of two to four columns with offsets, unequal
weights (some zero), zero counts, or counts that the means nearly reproduce. At a given theta the coefficients are the
minimum of `sum w ((y + theta) ln(mu + theta) - y ln mu)`, `ln mu = x b + offset`, which is convex, found by Newton's
method on the second derivatives themselves with the step halved until the sum falls, to a step below 1e-40. `Glm` finds
them by weighted least squares on the expected ones, so the two share neither steps nor stopping. An estimated theta is
the root of its score at the means, alternated with the coefficients until neither moves by 1e-35. The deviance is the
textbook `2 sum w (y ln(y/mu) - (y + theta) ln((y + theta)/(mu + theta)))`, evaluated with digits to spare over what it
cancels, and the standard errors are the roots of the diagonal of the inverse expected information. The null deviance is
given where theta is and there is no offset: the model of an intercept alone is then the weighted mean.

The panels of `zeros` have about 15 or 30 zero counts in a hundred, at four scales. They are ten of 1122 drawn the same
way. Eight are there because an earlier form of the change, with a start of 2^-23 of the largest count and ten halvings,
refused most of their fits, some of which 0.58.0 answered; two, 598 and 1101, because halving the scoring step up to
sixty times answers them tens to a thousand standard errors from the estimate.

**The half deviance.** Each input line is `<theta> <y> <mu> <h>` as IEEE-754 bit patterns in hex. The reference is the
textbook form at 450 digits, which cancels at most about 380 of them over the drawn range. The distance is in units of
2^-53 of `y |ln q| + theta |ln r|`, the size of the two terms the answer is a difference of, `q = y (mu + theta) / (mu (y
+ theta))` and `r = (y + theta)/(mu + theta)`.
"""
import json
import math
import random
import sys
from decimal import Decimal as D, getcontext

import count_sums_reference as sums
from count_sums_reference import from_hex, to_hex

U = D(2) ** -53


# ---- the fits ------------------------------------------------------------------------------------------------------


def solve(a, b):
    """The solution of a x = b by elimination with partial pivoting; b a list of right-hand sides (columns)."""
    n = len(a)
    m = [list(r) + [c[i] for c in b] for i, r in enumerate(a)]
    for k in range(n):
        pivot = max(range(k, n), key=lambda r: abs(m[r][k]))
        m[k], m[pivot] = m[pivot], m[k]
        for r in range(n):
            if r != k:
                f = m[r][k] / m[k][k]
                m[r] = [x - f * y for x, y in zip(m[r], m[k])]
    return [[m[i][n + c] / m[i][i] for i in range(n)] for c in range(len(b))]


def gram(rows, weights):
    p = len(rows[0])
    return [[sum(w * r[i] * r[j] for w, r in zip(weights, rows)) for j in range(p)] for i in range(p)]


class Panel:
    def __init__(self, x, y, w, o):
        kept = [i for i in range(len(y)) if w[i] > 0]
        self.x = [[D(v) for v in x[i]] for i in kept]
        self.y = [D(y[i]) for i in kept]
        self.w = [D(w[i]) for i in kept]
        self.o = [D(o[i]) for i in kept]

    def means(self, b):
        return [(sum(p * q for p, q in zip(r, b)) + o).exp() for r, o in zip(self.x, self.o)]

    def coefficients(self, theta, b):
        """The minimum at a given theta, from b."""

        def objective(b):
            eta = [sum(p * q for p, q in zip(r, b)) + o for r, o in zip(self.x, self.o)]
            return sum(w * ((y + theta) * (e.exp() + theta).ln() - y * e) for w, y, e in zip(self.w, self.y, eta))

        for _ in range(500):
            mu = self.means(b)
            slope = [w * theta * (m - y) / (m + theta) for w, y, m in zip(self.w, self.y, mu)]
            curve = [w * (y + theta) * m * theta / (m + theta) ** 2 for w, y, m in zip(self.w, self.y, mu)]
            g = [-sum(s * r[j] for s, r in zip(slope, self.x)) for j in range(len(b))]
            (step,) = solve(gram(self.x, curve), [g])
            size = max(abs(s) for s in step)
            if size < D("1e-40"):
                return [p + s for p, s in zip(b, step)]
            if size > D("1e-10"):
                before = objective(b)
                while objective([p + s for p, s in zip(b, step)]) > before:
                    step = [s / 2 for s in step]
            b = [p + s for p, s in zip(b, step)]
        raise RuntimeError("the coefficients did not settle")

    def score(self, theta, mu):
        s = i = D(0)
        at, slope_at = sums.psi(theta), sums.trigamma(theta)
        for w, y, m in zip(self.w, self.y, mu):
            t = m + theta
            s += w * (sums.psi(theta + y) - at + theta.ln() + 1 - t.ln() - (y + theta) / t)
            i += w * (slope_at - sums.trigamma(theta + y) - 1 / theta + 2 / t - (y + theta) / (t * t))
        return s, i

    def theta(self, mu, start):
        """The root of the score at the means: bracketed by doubling and halving, then Newton kept inside."""
        lo = hi = start
        while self.score(lo, mu)[0] <= 0:
            lo /= 2
        while self.score(hi, mu)[0] > 0:
            hi *= 2
        t = (lo + hi) / 2
        for _ in range(500):
            s, i = self.score(t, mu)
            lo, hi = (t, hi) if s > 0 else (lo, t)
            n = t + s / i if i != 0 else lo
            if not lo < n < hi:
                n = (lo + hi) / 2
            if abs(n - t) < D("1e-40") * t:
                return n
            t = n
        raise RuntimeError("theta did not settle")

    def fit(self, theta):
        mean = sum(w * y for w, y in zip(self.w, self.y)) / sum(self.w)
        b = [mean.ln()] + [D(0)] * (len(self.x[0]) - 1)
        if theta is not None:
            t = D(theta)
            b = self.coefficients(t, b)
        else:
            t = D(2)
            while True:
                b2 = self.coefficients(t, b)
                t2 = self.theta(self.means(b2), t)
                moved = max([abs(t2 - t) / t] + [abs(p - q) for p, q in zip(b, b2)])
                b, t = b2, t2
                if moved < D("1e-35"):
                    break
        mu = self.means(b)
        deviance = 2 * sum(w * half_deviance(t, y, m) for w, y, m in zip(self.w, self.y, mu))
        information = gram(self.x, [w * m * t / (m + t) for w, m in zip(self.w, mu)])
        p = len(b)
        inverse = solve(information, [[D(int(i == j)) for i in range(p)] for j in range(p)])
        errors = [inverse[j][j].sqrt() for j in range(p)]
        return t, b, deviance, errors

    def null_deviance(self, theta):
        """The deviance at the weighted mean, the fit of an intercept alone where there is no offset."""
        mean = sum(w * y for w, y in zip(self.w, self.y)) / sum(self.w)
        return 2 * sum(w * half_deviance(theta, y, mean) for w, y in zip(self.w, self.y))


def half_deviance(theta, y, mu):
    first = D(0) if y == 0 else y * (y / mu).ln()
    return first - (y + theta) * ((y + theta) / (mu + theta)).ln()


EIGHT = [2, 3, 5, 4, 7, 8, 8, 11]


def eight_rows():
    for scale in ["1e7", "1e8", "1e9", "1e10", "1e12", "1e100", "1e160", "1e300"]:
        y = [float(v) * float(scale) for v in EIGHT]
        x = [[1.0, float(i + 1)] for i in range(8)]
        yield f"eight rows at {scale}", [0.5, 2.0, 50.0, None], x, y, [1.0] * 8, [0.0] * 8


def drawn():
    g = random.Random(1000018)
    scales = ["1e3", "1e5", "3e6", "1e7", "4e7", "1e8", "7e8", "1e9", "1e10", "2e11", "1e12", "1e15", "1e150", "1e200"]
    for kind in ["offsets", "weights", "zeros", "columns", "near"]:
        for scale in scales:
            n = 14
            p = {"columns": 4, "near": 2}.get(kind, 3)
            x = [[1.0] + [round(g.gauss(0, 1), 3) for _ in range(p - 1)] for _ in range(n)]
            b = [round(g.uniform(-1, 1), 2) for _ in range(p)]
            o = [round(g.gauss(0, 1), 2) if kind == "offsets" else 0.0 for _ in range(n)]
            w = [round(g.uniform(0.2, 5), 2) if kind == "weights" else 1.0 for _ in range(n)]
            if kind == "weights":
                w[3] = 0.0
            shape = g.choice([1.0, 5.0, 40.0])
            y = []
            for r, off in zip(x, o):
                mean = math.exp(sum(p * q for p, q in zip(r, b)) + off) * float(scale)
                spread = 1 + 1e-5 * g.gauss(0, 1) if kind == "near" else g.gammavariate(shape, 1 / shape)
                y.append(float(round(mean * spread)))
            if kind == "zeros":
                y[2] = y[9] = 0.0
            # Counts the means nearly reproduce have no theta inside `Glm`'s bracket.
            thetas = [0.5, 2.0, 50.0] + ([] if kind == "near" else [None])
            yield f"{kind} at {scale}", thetas, x, y, w, o


def zeros():
    for seed in [203, 396, 598, 650, 701, 906, 1033, 1101, 1123, 1157]:
        g = random.Random(seed)
        n, p = g.randint(8, 24), g.randint(2, 4)
        x = [[1.0] + [round(g.gauss(0, 1), 3) for _ in range(p - 1)] for _ in range(n)]
        b = [g.gauss(0, 0.6) for _ in range(p)]
        rate = [math.exp(sum(p * q for p, q in zip(r, b)) + g.gauss(0, 0.7)) for r in x]
        share = g.choice([0.15, 0.3])
        rate = [0.0 if g.random() < share else v for v in rate]
        w = [round(g.uniform(0.2, 3), 2) if seed % 2 else 1.0 for _ in range(n)]
        o = [round(g.gauss(0, 0.5), 2) if seed % 4 > 1 else 0.0 for _ in range(n)]
        for scale in ["1e7", "1e9", "1e12", "1e30"]:
            y = [float(round(v * float(scale))) for v in rate]
            yield f"zeros {seed} at {scale}", [0.1, 2.0, 300.0, None], x, y, w, o


def one(case):
    name, thetas, x, y, w, o = case
    # What the textbook deviance cancels: the size of the counts, and twice the relative residual's digits.
    getcontext().prec = 110 + int(math.log10(max(y)))
    panel = Panel(x, y, w, o)
    out = []
    for theta in thetas:
        t, b, deviance, errors = panel.fit(theta)
        out.append(
            {
                "given": theta,
                "theta": float(t),
                "coefficients": [float(v) for v in b],
                "deviance": float(deviance),
                "standardErrors": [float(v) for v in errors],
                "nullDeviance": None if theta is None or any(o) else float(panel.null_deviance(D(theta))),
            }
        )
    return {"name": name, "x": x, "y": y, "weights": w, "offset": o, "fits": out}


def fits(cases):
    from multiprocessing import Pool

    with Pool() as pool:
        done = pool.map(one, cases, chunksize=1)
    sys.stdout.reconfigure(newline="\n")
    print('{"cases": [')
    print(",\n".join(json.dumps(c) for c in done))
    print("]}")


# ---- the half deviance ---------------------------------------------------------------------------------------------


def reference(theta, y, mu):
    """The half deviance and the size of the two terms it is a difference of."""
    getcontext().prec = 450
    t, y, mu = D(theta), D(y), D(mu)
    h = half_deviance(t, y, mu)
    r = ((y + t) / (mu + t)).ln()
    first = D(0) if y == 0 else y * (y * (mu + t) / (mu * (y + t))).ln()
    return h, abs(first) + t * abs(r)


def score(line):
    theta, y, mu, h = (from_hex(v) for v in line.split()[:4])
    ref, size = reference(theta, y, mu)
    if 2 * ref > sys.float_info.max:
        return None if h == math.inf else math.inf, line
    if size == 0:
        return (0.0 if h == 0 else math.inf), line
    if not math.isfinite(h):
        return math.inf, line
    return float(abs(D(h) - ref) / size / U), line


def deviance():
    from multiprocessing import Pool

    lines = [v for v in sys.stdin.read().splitlines() if len(v.split()) == 4]
    with Pool() as pool:
        rows = list(pool.imap_unordered(score, lines, 500))
    scored = sorted((r for r in rows if r[0] is not None), key=lambda e: e[0], reverse=True)
    n = len(scored)
    print(
        f"half deviance: {n} lines, largest {scored[0][0]:.3f} u, 99.9th percentile {scored[n // 1000][0]:.3f} u, "
        f"median {scored[n // 2][0]:.3f} u; {len(rows) - n} more pass the largest float, and are answered so"
    )
    for d, line in scored[:24]:
        theta, y, mu, _ = (from_hex(v) for v in line.split())
        print(f"    {d:.3f} u at theta = {theta!r}, y = {y!r}, mu = {mu!r}    worst {' '.join(line.split()[:3])}")


def points():
    for line in sys.stdin:
        if line.split():
            theta, y, mu = line.split()[:3]
            h, size = reference(from_hex(theta), from_hex(y), from_hex(mu))
            print(theta, y, mu, to_hex(float(h)), to_hex(float(size)))


if __name__ == "__main__":  # the guard multiprocessing needs
    {
        "fits": lambda: fits([*eight_rows(), *drawn()]),
        "zeros": lambda: fits([*zeros()]),
        "deviance": deviance,
        "points": points,
    }[sys.argv[1]]()
