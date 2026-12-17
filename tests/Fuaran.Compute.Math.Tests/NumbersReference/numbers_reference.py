"""The fifty-digit reference for Fuaran.Compute.Numbers (compute#7, D1000007.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3. Install it into a virtual
environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`); nothing here is
installed into the system Python and the environment is never committed.

It reads a law-vector document in the format of `conformance/laws/numbers-laws.json` and, for every vector the
package answered with numbers that are not NaN, over finite operands, forms the true answer of the vector's own input, the
mathematics', not the package's intermediate doubles, and rounds each number once to the nearest double
(onto the subnormal grid below the least normal double, to an infinity beyond the largest).

  A sum, a product, a quotient, a modulus and a polynomial or rational value: exactly, from the doubles the
  input carries, at 3,300 bits (every product and sum of doubles is exact at that precision), the modulus's
  square root and the quotient's division then rounded at that precision.
  The argument, the exponential, the logarithm and the square root of a complex number, and a dual number's
  functions and their derivatives (the closed forms e^v d, d / v, d / (2 sqrt v), cos v d, -sin v d and
  d / (1 + v^2)): at fifty digits. The square root follows the cut the package states: the real part not
  negative, the imaginary part's sign that of the operand's imaginary part, its zero's sign included.

  python numbers_reference.py <numbers-laws.json>
      Prints, for each answer, the id and its largest distance from the rounded reference in units of
      u = 2^-53 of each number's own reference magnitude (of the larger part's for a complex evaluation, whose
      bound is on the value as a whole), or of the least subnormal double where that is larger;
      the worst distance by operation; every QuotientOverflow refusal checked against the true quotient (a
      refusal whose true part is within the range is counted and named); then the F# table
      `NumbersTests.references` is made from.

  python numbers_reference.py --summary <document>
      The same distances over a drawn sample in the same format, and only the count, the median and the
      worst by operation: the accuracy D1000007.1 records.
"""

import json
import math
import struct
import sys

from mpmath import mp, mpf, sqrt, exp, log, sin, cos, atan2, floor, frexp, workprec

mp.dps = 50
EXACT = 3300
LEAST = mpf(2) ** -1074
MAX = (2 - mpf(2) ** -52) * mpf(2) ** 1023


def of_hex(h):
    if h == "nan":
        return float("nan")
    return struct.unpack(">d", bytes.fromhex(h))[0]


def x(cell):
    """A cell of the input, exactly: a float, or a list of floats."""
    if isinstance(cell, list):
        return [of_hex(c) for c in cell]
    return of_hex(cell)


def nearest(v):
    """The double nearest the real `v`, rounded once, ties to even; an infinity beyond the largest double."""
    if v == 0:
        return 0.0
    sign = -1.0 if v < 0 else 1.0
    a = abs(v)
    if a > 2 * MAX:
        return sign * math.inf
    with workprec(EXACT):
        # `a = m 2^(e + 1)` with `m` in [1/2, 1), exactly: `a` lies in [2^e, 2^(e + 1)).
        _, e = frexp(a)
        e = int(e) - 1
        unit = max(e - 52, -1074)
        q = a / mpf(2) ** unit
        n = int(floor(q))
        r = q - n
        if r > mpf(1) / 2 or (r == mpf(1) / 2 and n % 2 == 1):
            n += 1
        if n * mpf(2) ** unit > MAX:
            return sign * math.inf
    return sign * math.ldexp(float(n), unit)


def signed_zero(f):
    return f == 0 and math.copysign(1.0, f) < 0


def argument(re, im):
    """The two-argument arc tangent with the signs of zero the package states: on the negative real axis
    +pi above (Im = +0) and -pi below (Im = -0); at a zero imaginary part and a real part not negative, that
    zero (mpmath's zero carries no sign, so the sign is read from the double)."""
    if im == 0:
        below = signed_zero(im)
        if re < 0 or (re == 0 and signed_zero(re)):
            return -mp.pi if below else +mp.pi
        return mpf(0)
    return atan2(mpf(im), mpf(re))


def complex_quotient(a, b):
    with workprec(EXACT):
        ar, ai, br, bi = (mpf(t) for t in (a[0], a[1], b[0], b[1]))
        d = br * br + bi * bi
        return [(ar * br + ai * bi) / d, (ai * br - ar * bi) / d]


def complex_sqrt(z):
    re, im = z
    if re == 0 and im == 0:
        return [mpf(0), mpf(im)]
    with workprec(EXACT):
        r = sqrt(mpf(re) ** 2 + mpf(im) ** 2)
        t = sqrt((abs(mpf(re)) + r) / 2)
        if re >= 0:
            return [t, mpf(im) / (2 * t)]
        negative = im < 0 or signed_zero(im)
        return [abs(mpf(im)) / (2 * t), -t if negative else t]


def horner(c, xv):
    with workprec(EXACT):
        v = mpf(0)
        for k in reversed(c):
            v = v * xv + mpf(k)
        return v


def horner_complex(c, z):
    with workprec(EXACT):
        re, im = mpf(0), mpf(0)
        zr, zi = mpf(z[0]), mpf(z[1])
        for k in reversed(c):
            re, im = re * zr - im * zi + mpf(k), re * zi + im * zr
        return re, im


MEASURED = {
    "Complex.multiply",
    "Complex.divide",
    "Complex.modulus",
    "Complex.argument",
    "Complex.exp",
    "Complex.log",
    "Complex.sqrt",
    "Dual.divide",
    "Dual.exp",
    "Dual.ln",
    "Dual.sqrt",
    "Dual.sin",
    "Dual.cos",
    "Dual.atan",
    "Polynomial.evaluate",
    "Polynomial.evaluateComplex",
    "RationalFunction.evaluate",
    "RationalFunction.evaluateComplex",
}


def reference(op, inp):
    """The true answer of one vector of a measured operation, as a list of reals."""
    if op == "Complex.multiply":
        a, b = x(inp["a"]), x(inp["b"])
        with workprec(EXACT):
            ar, ai, br, bi = (mpf(t) for t in (a[0], a[1], b[0], b[1]))
            return [ar * br - ai * bi, ar * bi + ai * br]
    if op == "Complex.divide":
        return complex_quotient(x(inp["a"]), x(inp["b"]))
    if op == "Complex.modulus":
        z = x(inp["z"])
        with workprec(EXACT):
            return [sqrt(mpf(z[0]) ** 2 + mpf(z[1]) ** 2)]
    if op == "Complex.argument":
        z = x(inp["z"])
        return [argument(z[0], z[1])]
    if op == "Complex.exp":
        z = x(inp["z"])
        m = exp(mpf(z[0]))
        return [m * cos(mpf(z[1])), m * sin(mpf(z[1]))]
    if op == "Complex.log":
        z = x(inp["z"])
        with workprec(EXACT):
            sq = mpf(z[0]) ** 2 + mpf(z[1]) ** 2
        return [log(sq) / 2, argument(z[0], z[1])]
    if op == "Complex.sqrt":
        return complex_sqrt(x(inp["z"]))
    if op in ("Dual.exp", "Dual.ln", "Dual.sqrt", "Dual.sin", "Dual.cos", "Dual.atan", "Dual.divide"):
        if op == "Dual.divide":
            a, b = x(inp["a"]), x(inp["b"])
            with workprec(EXACT):
                v1, d1, v2, d2 = (mpf(t) for t in (a[0], a[1], b[0], b[1]))
                return [v1 / v2, (d1 * v2 - v1 * d2) / (v2 * v2)]
        a = x(inp["a"])
        v, d = mpf(a[0]), mpf(a[1])
        if op == "Dual.exp":
            return [exp(v), exp(v) * d]
        if op == "Dual.ln":
            return [log(v), d / v]
        if op == "Dual.sqrt":
            return [sqrt(v), d / (2 * sqrt(v))]
        if op == "Dual.sin":
            return [sin(v), cos(v) * d]
        if op == "Dual.cos":
            return [cos(v), -sin(v) * d]
        if op == "Dual.atan":
            from mpmath import atan

            return [atan(v), d / (1 + v * v)]
    if op == "Polynomial.evaluate":
        return [horner(x(inp["p"]), mpf(x(inp["x"])))]
    if op == "Polynomial.evaluateComplex":
        return list(horner_complex(x(inp["p"]), x(inp["z"])))
    if op == "RationalFunction.evaluate":
        r = inp["r"]
        xv = mpf(x(inp["x"]))
        with workprec(EXACT):
            return [horner(x(r["numerator"]), xv) / horner(x(r["denominator"]), xv)]
    if op == "RationalFunction.evaluateComplex":
        r = inp["r"]
        z = x(inp["z"])
        with workprec(EXACT):
            nr, ni = horner_complex(x(r["numerator"]), z)
            dr, di = horner_complex(x(r["denominator"]), z)
            d = dr * dr + di * di
            return [(nr * dr + ni * di) / d, (ni * dr - nr * di) / d]
    raise ValueError(op)


def flat(cell):
    if isinstance(cell, list):
        out = []
        for c in cell:
            out.extend(flat(c))
        return out
    if isinstance(cell, dict):
        out = []
        for c in cell.values():
            out.extend(flat(c))
        return out
    return [of_hex(cell)]


# The complex evaluations state a bound on the value as a whole (a unit plus the scheme's own term), so a part
# is measured against the larger part there; every other answer's parts are separate numbers, each measured
# against its own magnitude (a dual's derivative beside its value, a logarithm's real part beside its angle).
NORMWISE = {"Polynomial.evaluateComplex", "RationalFunction.evaluateComplex"}


def distance(op, answer, rounded):
    """The largest distance, in units of u = 2^-53 of each part's own reference magnitude (of the largest
    part's, for the operations in NORMWISE), or of the least subnormal double where that is larger."""
    scale = max(abs(r) for r in rounded)
    worst = mpf(0)
    for a, r in zip(answer, rounded):
        if a == r:
            continue
        if math.isinf(a) or math.isinf(r):
            return math.inf
        unit = max(mpf(scale if op in NORMWISE else abs(r)) * mpf(2) ** -53, LEAST)
        worst = max(worst, abs(mpf(a) - mpf(r)) / unit)
    return float(worst)


def measure(document, refusals):
    rows = []
    for v in document["vectors"]:
        expected = v["expected"]
        if v["op"] not in MEASURED:
            continue
        if expected["verdict"] != "ok":
            # A quotient refused as beyond the range must be: its true part rounds to an infinity.
            if expected.get("error") == "QuotientOverflow":
                part = nearest(reference(v["op"], v["input"])[expected["index"]])
                refusals.append((v["id"], v["op"], math.isinf(part)))
            continue
        answer = flat(expected["answer"])
        # The reference is of finite operands: an infinite or NaN operand's answer is the table's, not a value.
        if any(math.isnan(a) for a in answer) or not all(math.isfinite(t) for t in flat(v["input"])):
            continue
        rounded = [nearest(r) for r in reference(v["op"], v["input"])]
        rows.append((v["id"], v["op"], answer, rounded, distance(v["op"], answer, rounded)))
    return rows


def fs(f):
    if math.isinf(f):
        return "infinity" if f > 0 else "-infinity"
    if f == 0:
        return "-0.0" if signed_zero(f) else "0.0"
    r = repr(f)
    return r if ("." in r or "e" in r) else r + ".0"


def main(argv):
    summary = argv[1] == "--summary"
    path = argv[2] if summary else argv[1]
    with open(path, encoding="utf-8") as f:
        document = json.load(f)
    refusals = []
    rows = measure(document, refusals)
    worst = {}
    by_op = {}
    for id_, op, answer, rounded, d in rows:
        worst[op] = max(worst.get(op, 0.0), d)
        by_op.setdefault(op, []).append(d)
        if not summary:
            print(f"{id_} {d:.2f}")
    print()
    for op in sorted(worst):
        ds = sorted(by_op[op])
        median = ds[len(ds) // 2]
        print(f"{op}: count {len(ds)}, median {median:.2f} u, worst {worst[op]:.2f} u")
    false = [id_ for id_, _, true in refusals if not true]
    print(f"QuotientOverflow refusals: {len(refusals)}, of which not beyond the range: {len(false)} {false[:5]}")
    if not summary:
        print()
        print("let private references: (string * float list) list =")
        lines = [f'      "{id_}", [ {"; ".join(fs(r) for r in rounded)} ]' for id_, _, _, rounded, _ in rows]
        print("    [ " + lines[0].strip())
        for line in lines[1:]:
            print(line)
        print("    ]")


if __name__ == "__main__":
    main(sys.argv)
