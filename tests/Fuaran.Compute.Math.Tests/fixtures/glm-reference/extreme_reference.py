"""The high-precision reference for a GLM fit whose response or design is near an end of the float range (D1000026.1).

Standard library only: the model, the estimate and the standard errors are `stopping_reference.py`'s beside this file,
Newton's method on the deviance itself at 200 digits, which has no float range to leave, but for the last step, which is
below 1e-30 of the standard errors with the dispersion in them: a response has units here. Run under CPython 3.

    python extreme_reference.py > extremes.json

Each count, weight, offset and design cell is the exact value of its double. A deviance or a dispersion past the largest
float is written as null.

- `scaled`: a panel for every family and link whose response has units, zero counts where the family has them, unequal
  weights and an offset in the linear predictor's units, from 1e-180 to 1e301. Inverse Gaussian under the inverse square
  link has none at 1e-180, 1e180 and 1e301, where the linear predictor is past one end of the floats or the other.
- `two groups`: an intercept and one group's indicator, at scales where 0.58.1 answered with one of the two dropped.
- `column`: a design column in units of 1e-200 or 1e200, under families with units and without.
- `zero counts`: two zero counts beside large ones under quasi-Poisson and the identity link, where 0.58.1 stopped 0.29
  and 0.86 of a standard error from the estimate, in the combination of coefficients that is farthest.
- `offset`: a Gaussian response a hundred times the inverse of its offset under the inverse link: a true local minimum of
  the deviance, which the panel has no more of at the larger scales the suite fits it at.
"""
import json
import math
import random
import sys
from decimal import Decimal as D, getcontext

import stopping_reference as fits

UNITS = [
    *(("gaussian", "identity", None), ("gaussian", "log", None), ("gaussian", "inverse", None)),
    *(("gamma", "inverse", None), ("gamma", "identity", None), ("gamma", "log", None)),
    *(("inverseGaussian", "inverseSquare", None), ("inverseGaussian", "inverse", None)),
    *(("inverseGaussian", "identity", None), ("inverseGaussian", "log", None)),
    *(("tweedie", "log", 1.5), ("tweedie", "log", 2.5), ("tweedie", "log", 3.0)),
    *(("quasiPoisson", "log", None), ("quasiPoisson", "identity", None), ("quasiPoisson", "sqrt", None)),
]
SCALES = ("1e-180", "1e-150", "1e-120", "1e-80", "1e-55", "1e55", "1e80", "1e120", "1e180", "1e301")


def to_units(link, s):
    """What a response in units of `s` multiplies the linear predictor by; one under the log link, which adds."""
    return {"identity": s, "sqrt": s.sqrt(), "inverse": 1 / s, "inverseSquare": 1 / (s * s)}.get(link, D(1))


def start(link, s, b):
    return [D(b[0]) + s.ln(), *b[1:]] if link == "log" else [to_units(link, s) * D(v) for v in b]


def scaled():
    for at, (family, link, power) in enumerate(UNITS):
        g = random.Random(1000026 + at)
        n, p = g.randint(9, 14), g.randint(2, 4)
        x = [[1.0] + [round(g.random(), 2) for _ in range(p - 1)] for _ in range(n)]
        b = [round(g.uniform(0.3, 1.2), 2) for _ in range(p)]
        w = [round(g.uniform(0.2, 3), 2) for _ in range(n)]
        o = [round(g.uniform(0, 0.4), 2) for _ in range(n)]
        noise = [math.exp(g.gauss(0, 0.3)) for _ in range(n)]
        zeros = family == "quasiPoisson" or power == 1.5
        rate = [float(fits.mean(link, D(sum(p * q for p, q in zip(r, b)) + v))[0]) for r, v in zip(x, o)]
        rate = [0.0 if zeros and i == 4 else fits.short(m * e, 6) for i, (m, e) in enumerate(zip(rate, noise))]
        for scale in SCALES:
            s = D(scale)
            if link == "inverseSquare" and scale in ("1e-180", "1e180", "1e301"):
                continue
            y = [float(D(v) * s) for v in rate]
            shift = [float(D(v) * to_units(link, s)) for v in o]
            yield "scaled", family, link, power, scale, x, y, w, shift, start(link, s, b)


def two_groups():
    wobble = [1.1, 0.93, 1.04, 0.9, 1.07, 0.97, 1.12, 0.94, 1.02, 0.91, 1.05, 0.98]
    x = [[1.0, 1.0 if i > 5 else 0.0] for i in range(12)]
    for family, link, ratio, scale in (
        *(("gaussian", "inverse", 3, "1e-81"), ("gaussian", "inverse", 30, "1e-82")),
        *(("gamma", "inverse", 1e6, "1e-84.8"), ("gamma", "identity", 3, "1e154")),
        *(("inverseGaussian", "inverseSquare", 1e6, "1e-59"), ("inverseGaussian", "inverse", 3, "1e102.6")),
        *(("inverseGaussian", "inverse", 1e6, "1e-85.4"), ("inverseGaussian", "identity", 3, "1e102.6")),
        *(("inverseGaussian", "identity", 1e6, "1e101"),),
    ):
        s = D(10) ** D(scale[2:])
        low, high = s, s * D(ratio)
        y = [float((high if i > 5 else low) * D(v)) for i, v in enumerate(wobble)]
        e = {"identity": lambda m: m, "inverse": lambda m: 1 / m, "inverseSquare": lambda m: 1 / (m * m)}[link]
        b = [e(low), e(high) - e(low)]
        yield "two groups", family, link, None, scale, x, y, [1.0] * 12, [0.0] * 12, b


def columns():
    u = [0.3, 0.9, 1.4, 0.6, 1.9, 1.1, 0.2, 1.7, 0.8, 1.3]
    y = [2.0, 3.0, 5.0, 3.0, 9.0, 4.0, 1.0, 7.0, 3.0, 6.0]
    for scale in ("1e-200", "1e200"):
        s = float(scale)
        x = [[1.0, v * s] for v in u]
        for family, link, power, response, b in (
            ("gaussian", "identity", None, y, [1, 3]),
            ("inverseGaussian", "log", None, y, [0, 1]),
            ("poisson", "log", None, y, [0, 1]),
            ("negativeBinomial", "log", 2.0, y, [0, 1]),
            ("binomial", "logit", None, [v / 10 for v in y], [-1, 1]),
        ):
            yield "column", family, link, power, scale, x, response, [1.0] * 10, [0.0] * 10, [D(b[0]), D(b[1]) / D(s)]


def zero_counts():
    u = [
        [0.624, 0.095, 0.852, 0.999, 0.334, 0.442, 0.262, 0.876, 0.987],
        [0.071, 0.454, 0.734, 0.563, 0.175, 0.163, 0.378, 0.269, 0.04],
        [0.413, 0.773, 0.855, 0.969, 0.362, 0.854, 0.103, 0.843, 0.404],
    ]
    o = [0.1248, 0.019, 0.1704, 0.1998, 0.0668, 0.0884, 0.0524, 0.1752, 0.1974]
    counts = {
        "1e2": [225.0, 705.0, 686.0, 0.0, 271.0, 174.0, 503.0, 0.0, 237.0],
        "1e9": [
            *(2247085117.0, 7048202119.0, 6855485602.0, 0.0, 2710273249.0),
            *(1744991894.0, 5032908322.0, 0.0, 2374350637.0),
        ],
    }
    for scale, y in counts.items():
        s = float(scale)
        x = [[1.0] + [c[i] for c in u] for i in range(9)]
        b = [D(s) * v for v in (4, 0, 3, -4)]
        yield "zero counts", "quasiPoisson", "identity", None, scale, x, y, [1.0] * 9, [v * s for v in o], b


def offset():
    u = [0.2, 0.0, 0.1, 0.9, 0.5, 0.2, 0.8, 0.5]
    y = [170.0, 380.0, 270.0, 330.0, 470.0, 180.0, 130.0, 140.0]
    o = [0.4, 0.2, 0.2, 0.3, 0.3, 0.3, 0.3, 0.5]
    b = [D("-0.184"), D("-0.1256")]
    yield "offset", "gaussian", "inverse", None, "1e2", [[1.0, v] for v in u], y, [1.0] * 8, o, b


class Model(fits.Model):
    """The standard errors carry the dispersion, so that the last step is measured in the units of the response."""

    def errors(self, b):
        phi = self.dispersion(b).sqrt()
        return [e * phi for e in super(Model, self).errors(b)]


def one(case):
    name, family, link, power, scale, x, y, w, o, b = case
    getcontext().prec = 200
    getcontext().Emax, getcontext().Emin = 10**9, -(10**9)
    model = Model(family, link, power, x, y, w, o)
    found = model.estimate([D(v) for v in b])
    out = {"name": name, "family": family, "link": link, "power": power, "scale": scale}
    if found is None:
        return out, False
    phi = model.dispersion(found)
    errors = model.errors(found)
    number = lambda v: float(v) if math.isfinite(float(v)) else None
    out.update(x=x, y=y, weights=w, offset=o)
    out.update(coefficients=[float(v) for v in found], standardErrors=[float(v) for v in errors])
    out.update(deviance=number(model.deviance(found)), dispersion=number(phi))
    return out, True


def main():
    from multiprocessing import Pool

    cases = [*scaled(), *two_groups(), *columns(), *zero_counts(), *offset()]
    with Pool() as pool:
        done = pool.map(one, cases, chunksize=1)
    for c, found in done:
        if not found:
            print("no estimate found:", c, file=sys.stderr)
    sys.stdout.reconfigure(newline="\n")
    print('{"cases": [')
    print(",\n".join(json.dumps(c) for c, found in done if found))
    print("]}")


if __name__ == "__main__":  # the guard multiprocessing needs
    main()
