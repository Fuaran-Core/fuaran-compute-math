"""The high-precision reference for the roots of Fuaran.Compute.Numbers (compute#8, D1000008.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3. Install it into a virtual
environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`). Nothing here is
installed into the system Python, and the environment is never committed.

It reads a law-vector document in the format of `conformance/laws/numbers-laws.json`. For every
`Polynomial.roots` and `Polynomial.rootsWithin` vector the package answered, it forms the true roots of the
vector's own coefficients, the doubles as given, with mpmath's `polyroots` at 800 digits (the double range
spans 2^±2100, about 630 digits, so a root as small as the least subnormal beside one as large as the largest
double is resolved), with no clean-up of small parts, then each polished by Newton's method at that precision.
mpmath's numbers have no exponent range, so nothing is lost at either end of the double range. It then measures the package's answer
three ways:

  forward    each computed root against the true root it is matched to (nearest first, with multiplicity),
             in units of u = 2^-53 of that root's OWN magnitude (of the least normal double where that is larger,
             so a root rounded onto the subnormal grid measures at most one unit);
  residual   each computed root's componentwise backward error, |p(r)| / sum |c_k| |r|^k at 800 digits: the
             least relative change in the coefficients that makes r an exact root (Rigal and Gaches), in u;
  rebuild    the law's normwise measure: c_n prod (x - r) formed exactly, then max_k |rebuilt_k - c_k| over
             n^2 u |c_n| A^2, A the largest |c_k / c_n| (one at least). The law holds it to 16.

  python roots_reference.py <numbers-laws.json>
      One line per vector: its id, degree, worst forward, worst residual and rebuild. Then the reference
      roots, each rounded once to the nearest double, in the order of the package's answer, as the F# table
      `NumbersTests.rootReferences`.
"""

import json
import struct
import sys

from mpmath import mp, mpf, mpc, polyroots, fabs, fsum
from mpmath.libmp.libhyper import NoConvergence

mp.dps = 800
U = mpf(2) ** -53
NORMAL = mpf(2) ** -1022


def of_hex(h):
    return struct.unpack(">d", bytes.fromhex(h))[0]


def exact(h):
    """A double, exactly, as an mpmath number (the float's binary value has 53 digits)."""
    return mpf(of_hex(h))


def nearest(v):
    """The double nearest the real `v`, rounded once (mpmath's to-float conversion rounds to nearest)."""
    with mp.workprec(53):
        return float(+v)


def true_roots(c):
    """The roots of the polynomial with coefficients `c`, lowest power first, at 800 digits."""
    zeros = 0
    while c[zeros] == 0:
        zeros += 1
    rest = c[zeros:]
    roots = [mpc(0)] * zeros
    if len(rest) > 1:
        try:
            found = polyroots(list(reversed(rest)), maxsteps=4000, extraprec=800, cleanup=False)
        except NoConvergence:
            # A multiple root stalls polyroots' absolute test: the same Weierstrass (Durand-Kerner)
            # iteration, run a fixed number of steps, reaches it to about the m-th root of 10^-800.
            found = weierstrass(rest, 4000)
        derivative = [k * ck for k, ck in enumerate(rest)][1:]
        for r in found:
            for _ in range(60):
                d = evaluate(derivative, r)
                if d == 0:
                    break
                r = r - evaluate(rest, r) / d
            roots.append(r)
    return roots


def weierstrass(c, steps):
    """The Weierstrass (Durand-Kerner) iteration on the polynomial `c`, lowest power first, for `steps` steps."""
    n = len(c) - 1
    monic = [ck / c[n] for ck in c]
    roots = [mpc(0.4, 0.9) ** k for k in range(n)]
    for _ in range(steps):
        for i in range(n):
            x = evaluate(monic, roots[i])
            for j in range(n):
                if i != j and roots[i] != roots[j]:
                    x /= roots[i] - roots[j]
            roots[i] -= x
    return roots


def match(computed, truth):
    """For each computed root, the true root it is matched to: nearest unused first."""
    left = list(truth)
    out = []
    for r in computed:
        best = min(range(len(left)), key=lambda i: abs(r - left[i]))
        out.append(left.pop(best))
    return out


def evaluate(c, z):
    acc = mpc(0)
    for ck in reversed(c):
        acc = acc * z + ck
    return acc


def measure(c, computed):
    n = len(c) - 1
    truth = true_roots(c)
    matched = match(computed, truth)
    forward = mpf(0)
    for r, t in zip(computed, matched):
        scale = max(abs(t), NORMAL)
        forward = max(forward, abs(r - t) / scale / U)
    residual = mpf(0)
    for r in computed:
        size = fsum(fabs(ck) * abs(r) ** k for k, ck in enumerate(c))
        if size > 0:
            residual = max(residual, abs(evaluate(c, r)) / size / U)
    rebuilt = [c[n]]
    k = 0
    while k < len(computed):
        r = computed[k]
        if r.imag > 0:
            factor = [r.real ** 2 + r.imag ** 2, -2 * r.real, mpf(1)]
            k += 2
        else:
            factor = [-r.real, mpf(1)]
            k += 1
        nxt = [mpf(0)] * (len(rebuilt) + len(factor) - 1)
        for i, a in enumerate(rebuilt):
            for j, b in enumerate(factor):
                nxt[i + j] += a * b
        rebuilt = nxt
    lead = fabs(c[n])
    most = max([mpf(1)] + [fabs(ck) / lead for ck in c])
    gap = max(fabs(rebuilt[i] - c[i]) for i in range(n + 1))
    rebuild = gap / (n * n * U * lead * most * most) if n > 0 else mpf(0)
    return forward, residual, rebuild, matched


def main(path):
    with open(path, encoding="utf-8") as f:
        doc = json.load(f)
    table = []
    print(f"{'vector':55} {'n':>3} {'forward (u)':>12} {'residual (u)':>13} {'rebuild':>9}")
    for v in doc["vectors"]:
        if v["op"] not in ("Polynomial.roots", "Polynomial.rootsWithin"):
            continue
        e = v["expected"]
        if e["verdict"] != "ok" or not e["answer"]:
            continue
        c = [exact(h) for h in v["input"]["p"]]
        computed = [mpc(exact(re), exact(im)) for re, im in e["answer"]]
        forward, residual, rebuild, matched = measure(c, computed)
        print(f"{v['id']:55} {len(c) - 1:>3} {float(forward):>12.3g} {float(residual):>13.3g} {float(rebuild):>9.3g}")
        table.append((v["id"], [(nearest(t.real), nearest(t.imag)) for t in matched]))
    print()
    print("let private rootReferences: (string * (float * float) list) list =")
    for i, (vid, roots) in enumerate(table):
        head = "    [ " if i == 0 else "      "
        pairs = "; ".join(f"{repr(a)}, {repr(b)}" for a, b in roots)
        print(f'{head}"{vid}", [ {pairs} ]')
    print("    ]")


if __name__ == "__main__":
    main(sys.argv[1])
