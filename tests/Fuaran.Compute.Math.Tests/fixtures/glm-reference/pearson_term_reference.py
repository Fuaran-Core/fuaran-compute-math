"""The high-precision reference for a row's term of Pearson's statistic, `w (y - mu)^2 / V(mu)` (D1000022.1).

Standard library only, `decimal` at 80 digits, whose exponents no square or cube here passes. Run under CPython 3.

    python pearson_term_reference.py > pearson-terms.txt

Each response, mean and weight is the exact value of its double. A mean is 2^v, v over [-1000, 1000) ([-1000, 0) for the
binomial), so many points have a square or a variance outside the range of a double; the response is next to the mean,
up to 2^40 times off it, or up to 2^500 times off it. Only points whose term is itself a double of full precision are kept.
"""
import random
from decimal import Decimal as D, getcontext

from count_sums_reference import to_hex

FAMILIES = [("gamma", 0.0), ("gamma-log", 0.0), ("quasiPoisson", 0.0), ("quasiBinomial", 0.0), ("inverseGaussian", 0.0),
            ("tweedie", -2.0), ("tweedie", 0.0), ("tweedie", 1.5), ("tweedie", 2.5), ("tweedie", 3.7), ("tweedie", 7.0)]


def term(family: str, p: float, w: float, y: float, mu: float) -> D:
    m = D(mu)
    v = {"gamma": m ** 2, "gamma-log": m ** 2, "quasiPoisson": m, "quasiBinomial": m * (1 - m),
         "inverseGaussian": m ** 3}.get(family)
    return D(w) * (D(y) - m) ** 2 / (m ** D(p) if v is None else v)


def main() -> None:
    getcontext().prec = 80
    draw = random.Random(1000022)
    print("# A row's term of Pearson's statistic, against 80 digits. GENERATED: python pearson_term_reference.py > pearson-terms.txt")
    print("# Each line: <family> <p> <w> <y> <mu> <the term, rounded once to the nearest double>, the last five as binary64 bit patterns.")
    for family, p in FAMILIES:
        kept = 0
        while kept < 12:
            binomial = family == "quasiBinomial"
            mu = 2.0 ** draw.uniform(*((-1000, 0) if binomial else (-1000, 1000)))
            near = 1 + draw.choice([-1, 1]) * 2.0 ** draw.uniform(-50, -1)
            y = [mu * near, mu * 2.0 ** draw.uniform(-40, 40), mu * 2.0 ** draw.uniform(-500, 500)][kept % 3] \
                if abs(mu) < 1e150 or kept % 3 == 0 else mu * near
            w = [1.0, 1.0, 2.0 ** draw.uniform(-60, 60)][kept // 3 % 3]
            if binomial and not 0 <= y <= 1 or y == mu:
                continue
            t = term(family, p, w, y, mu)
            if D(2) ** -1022 <= t <= D(2) ** 1023:
                kept += 1
                print(family, *(to_hex(v) for v in (p, w, y, mu, float(t))))


main()
