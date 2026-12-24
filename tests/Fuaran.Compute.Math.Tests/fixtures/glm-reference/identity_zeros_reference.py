"""Where the maximum of Poisson's likelihood lies when counts are zero and a mean has an edge there (D1000027.1).

Standard library only, `decimal` at 110 digits, and the elimination of `large_counts_reference.py` beside this file. Run
under CPython 3.

    python identity_zeros_reference.py > identity-zeros.json           # the panels the suite holds `Glm.fit` to
    python identity_zeros_reference.py judge < panels.jsonl > out      # one `{"id","link","x","y","w","o"}` a line

The linear predictor is `e = x b + o`, the mean `e` under the identity link and `e^2` under the square root, and the
coefficients allowed are those that give every row an `e` of zero or more, a row of weight zero counted. Over them half the
deviance, `sum w (m - y ln m)` but for a constant, is convex under both links. So a point where its gradient vanishes, or is held by
constraints with multipliers of the right sign, is its minimum: what is found is proved by what it satisfies, not by how it
was reached. Quasi-Poisson has the same minimum.

1. A point with every `e` above zero, by minimising the `s` for which `x b + o + s >= 0` with a logarithmic barrier. Where
   the least `s` is not below zero there is none: `empty`.
2. From it the sum less `t` times the sum of `ln e` over the rows without a count, by Newton's method, for `t` from the
   largest count down to 1e-40 of it. The multiplier of such a row is `t / e`, and the sum is within `t` times the
   number of these rows of the least.
3. `inside`: from one of these points Newton's method on the sum itself, no barrier, ends at a zero of its gradient
   with every `e` above zero and the sum curving up in every direction. The estimate, and the only one.
4. `edge`: a row keeps a multiplier while its mean goes to zero with `t`, or loses both. Every maximum of the likelihood has
   a mean of zero at the first, and the only one has at the second.
5. `level`: neither. The sum is level along some direction.

`Glm` works on floats, by weighted least squares from the responses, and where that is refused by a path of its own in the
predictor and its multipliers. Nothing of it is used, and nothing here is taken on trust from how it was reached.
The standard errors are the roots of the diagonal of the inverse expected information, times the root of Pearson's
statistic over its degrees of freedom under quasi-Poisson.
"""
import json
import math
import random
import sys
from decimal import Decimal as D, getcontext

from large_counts_reference import gram, solve

getcontext().prec = 110


def convex(a):
    """Whether a symmetric matrix is positive definite beyond its rounding, by the pivots of its elimination."""
    m = [list(r) for r in a]
    size = [m[k][k] for k in range(len(m))]
    for k in range(len(m)):
        if not m[k][k] > D("1e-60") * size[k]:
            return False
        for r in range(k + 1, len(m)):
            f = m[r][k] / m[k][k]
            m[r] = [p - f * q for p, q in zip(m[r], m[k])]
    return True


def linear(rows, b, o):
    return [sum(p * q for p, q in zip(r, b)) + v for r, v in zip(rows, o)]


def newton(rows, o, cost, curve, count, b, stop, rounds=300, halvings=200):
    """The minimum of `sum cost e + curve e^2 / 2 - count ln e` from `b`, inside the region: `(b, reached)`."""

    def value(e):
        return sum(c * v + q * v * v / 2 - (k * v.ln() if k else 0) for c, q, k, v in zip(cost, curve, count, e))

    e = linear(rows, b, o)
    at = value(e)
    for _ in range(rounds):
        slope = [c + q * v - k / v for c, q, k, v in zip(cost, curve, count, e)]
        g = [sum(s * r[j] for s, r in zip(slope, rows)) for j in range(len(b))]
        h = gram(rows, [q + k / (v * v) for q, k, v in zip(curve, count, e)])
        if not convex(h):
            return b, False
        (step,) = solve(h, [[-v for v in g]])
        gain = -sum(p * q for p, q in zip(g, step))
        length = D(1)
        for _ in range(halvings):
            to = [p + length * q for p, q in zip(b, step)]
            then = linear(rows, to, o)
            if min(then) > 0:
                v = value(then)
                if v <= at or gain < stop:
                    break
            length /= 2
        else:
            return b, False
        b, e, at = to, then, v
        if gain < stop and length == 1:
            return b, True
    return b, False


def feasible(x, o, unit):
    """Coefficients that give every row an `e` above zero, or None."""
    p = len(x[0])
    rows = [r + [D(1)] for r in x]
    b = [D(0)] * p + [max(D(0), -min(o)) + unit]
    t = unit
    while t > D("1e-40") * unit:
        # `s` is minimised with the barrier, held above `-unit` so that it has a minimum where the region is a cone.
        held, shift = rows + [[D(0)] * p + [D(1)]], o + [unit]
        for _ in range(200):
            m = linear(held, b, shift)
            g = [-sum(t / v * r[j] for v, r in zip(m, held)) for j in range(p + 1)]
            g[p] += 1
            h = gram(held, [t / (v * v) for v in m])
            for j in range(p):  # a direction no row bounds is held where it is
                h[j][j] += D("1e-30") * (h[j][j] + D("1e-30"))
            (step,) = solve(h, [[-v for v in g]])
            gain = -sum(u * v for u, v in zip(g, step))
            length = D(1)
            while min(linear(held, [u + length * v for u, v in zip(b, step)], shift)) <= 0:
                length /= 2
            if gain > t:
                length = min(length, 1 / (1 + (gain / t).sqrt()))
            b = [u + length * v for u, v in zip(b, step)]
            if b[p] < 0:
                inside = b[:p]
                if min(linear(x, inside, o)) > 0:
                    return inside
            if gain < D("1e-3") * t:
                break
        t /= 10
    return None


def judge(link, x, y, w, o):
    """`(kind, coefficients or None, the rows at zero)`."""
    x = [[D(v) for v in r] for r in x]
    y, w, o = ([D(v) for v in c] for c in (y, w, o))
    n, unit = len(y), max(y)
    if not convex(gram(x, w)):
        return "deficient", None, []
    b = feasible(x, o, unit)
    if b is None:
        return "empty", None, []
    root = link == "sqrt"
    twice = [2 * v for v in w]
    cost, curve = ([D(0)] * n, twice) if root else (w, [D(0)] * n)
    count = [p * q for p, q in zip(twice if root else w, y)]
    bare = [i for i in range(n) if count[i] == 0]
    top = max(w) * unit

    def free(b, rounds, halvings):
        return newton(x, o, cost, curve, count, b, D("1e-70") * top, rounds, halvings)

    # Every panel but a few has its answer from one of the first points; the rest are followed to the end.
    for k in range(41):
        t = top * D(10) ** -k
        held = [t if count[i] == 0 else count[i] for i in range(n)]
        b, reached = newton(x, o, cost, curve, held, b, D("1e-6") * t)
        if not reached:
            return "unsolved", None, []
        if not bare or k in (2, 5):
            at, reached = free(b, 20, 12)
            if reached and min(linear(x, at, o)) > D("1e-30") * unit:
                return "inside", at, []
    e = linear(x, b, o)
    small = D("1e-12")
    rows = [i for i in bare if held[i] / e[i] > small * max(w) or e[i] < small * unit]
    if rows:
        return "edge", None, rows
    at, reached = free(b, 100, 300)
    return ("inside", at, []) if reached else ("level", None, [])


def errors(link, x, y, w, o, b):
    """The standard errors under Poisson, the deviance, the dispersion under quasi-Poisson, and the means."""
    x = [[D(v) for v in r] for r in x]
    y, w, o = ([D(v) for v in c] for c in (y, w, o))
    e, p = linear(x, b, o), len(b)
    m, weight = ([v * v for v in e], [4 * q for q in w]) if link == "sqrt" else (e, [q / v for q, v in zip(w, e)])
    inverse = solve(gram(x, weight), [[D(int(i == j)) for i in range(p)] for j in range(p)])
    df = sum(1 for v in w if v > 0) - p
    pearson = sum(q * (u - v) ** 2 / v for q, u, v in zip(w, y, m))
    deviance = 2 * sum(q * ((u * (u / v).ln() if u else 0) - (u - v)) for q, u, v in zip(w, y, m))
    return [inverse[j][j].sqrt() for j in range(p)], deviance, pearson / df if df > 0 else None, m


def answer(case):
    case = dict(case)
    link = case.setdefault("link", "identity")
    kind, b, rows = judge(link, case["x"], case["y"], case["w"], case["o"])
    case.update(kind=kind, rows=rows)
    if b is not None:
        se, deviance, phi, m = errors(link, case["x"], case["y"], case["w"], case["o"], b)
        case.update(coefficients=[float(v) for v in b], standardErrors=[float(v) for v in se], deviance=float(deviance))
        case.update(dispersion=None if phi is None else float(phi), least=float(min(m) / max(m)))
    return case


def answers(cases):
    from multiprocessing import Pool

    sys.stdout.reconfigure(newline="\n")
    with Pool() as pool:
        yield from pool.imap(answer, cases, 4)


# ---- the panels of the suite ----------------------------------------------------------------------------------------


def poisson(g, mean):
    if mean > 30:
        return float(max(0, round(g.gauss(mean, math.sqrt(mean)))))
    least, k, p = math.exp(-mean), 0, g.random()
    while p > least:
        k, p = k + 1, p * g.random()
    return float(k)


def panels():
    """Lines of twelve counts, the means along them 1 to 4, 0.5 to 8 and 3 to 1; and panels of other shapes."""
    for name, first, rise in (("1 to 4", 1.0, 3.0), ("0.5 to 8", 0.5, 7.5), ("3 to 1", 3.0, -2.0)):
        g, k = random.Random(f"1000027 {name}"), 0
        while k < 24:
            x = [[1.0, i / 11] for i in range(12)]
            y = [poisson(g, first + rise * r[1]) for r in x]
            if 0.0 in y and any(y):
                yield {"id": f"{name}, {k}", "link": "identity", "x": x, "y": y, "w": [1.0] * 12, "o": [0.0] * 12}
                k += 1
    shapes = [
        *(("weights and offset", 12), ("no intercept", 12), ("binary", 12), ("most zero", 12), ("near the edge", 12)),
        *(("large, one zero", 8), ("two hundred rows", 4), ("negative offset", 8), ("a weight of zero", 6)),
    ]
    for link in ("identity", "sqrt"):
        for shape, number in shapes:
            g, k = random.Random(f"1000027 {link} {shape}"), 0
            while k < number:
                n = 200 if shape == "two hundred rows" else g.choice([4, 5, 7, 10, 16, 24])
                p = g.randint(1, min(4, n - 2))
                x = [[1.0] + [round(g.random(), 2) for _ in range(p - 1)] for _ in range(n)]
                if shape == "no intercept":
                    x = [[round(g.uniform(0.05, 1), 2) for _ in range(p)] for _ in range(n)]
                if shape == "binary" and p > 1:
                    x = [[r[0], float(r[1] < 0.4), *r[2:]] for r in x]
                level = g.choice([1e3, 1e6, 1e9]) if shape == "large, one zero" else g.choice([1.0, 3.0, 10.0])
                b = [g.uniform(0, 0.15 if shape in ("near the edge", "two hundred rows") else 1)]
                b += [g.uniform(-0.3, 1.5) for _ in range(p - 1)]
                w, o = [1.0] * n, [0.0] * n
                if shape in ("weights and offset", "a weight of zero"):
                    w = [round(g.uniform(0.2, 3), 2) for _ in range(n)]
                    o = [round(math.sqrt(level) * g.uniform(0, 0.4), 2) for _ in range(n)]
                if shape == "negative offset":
                    o = [round(-g.uniform(0, 0.4), 2) for _ in range(n)]
                if shape == "a weight of zero":
                    w[g.randrange(n)] = 0.0
                e = [max(0.0, sum(u * v for u, v in zip(r, b)) * level + q) for r, q in zip(x, o)]
                y = [poisson(g, v) for v in e]
                if shape == "large, one zero":
                    y[g.randrange(n)] = 0.0
                if shape == "most zero":
                    y = [v if g.random() < 0.4 else 0.0 for v in y]
                count = [u * v for u, v in zip(y, w)]
                if any(count) and any(u == 0 and v > 0 for u, v in zip(y, w)):
                    yield {"id": f"{shape}, {k}", "link": link, "x": x, "y": y, "w": w, "o": o}
                    k += 1


if __name__ == "__main__":  # the guard multiprocessing needs
    if sys.argv[1:] == ["judge"]:
        for r in answers(map(json.loads, sys.stdin)):
            print(json.dumps(r))
    else:
        none = {"coefficients": [], "standardErrors": [], "deviance": None, "dispersion": None}
        found = [none | r for r in answers(panels()) if r["kind"] != "deficient"]
        renamed = {"id": "name", "w": "weights", "o": "offset", "rows": "atZero"}
        print('{"cases": [')
        print(",\n".join(json.dumps({"family": "poisson", "scale": "1"} | {renamed.get(k, k): r[k] for k in r}) for r in found))
        print("]}")
