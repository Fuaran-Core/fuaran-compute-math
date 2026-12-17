"""The reference for the Sobol and Halton sequences of Fuaran.Compute.Probability (compute#11, D1000011.1).

Source: SciPy's `scipy.stats.qmc` (https://scipy.org, BSD-3-Clause), version 1.18.1 measured, under CPython 3,
`qmc.Sobol(d, scramble=False, bits=30)` and `qmc.Halton(d, scramble=False)`; and, for Halton, Python's exact
`fractions.Fraction`. Install SciPy into a virtual environment (`python -m venv venv`, then
`venv/Scripts/python -m pip install scipy`); nothing here is installed into the system Python and the
environment is never committed.

  python sequence_reference.py <repository root> [<new-joe-kuo-6.21201>] [--slow]

It checks, and prints what it measured:

  1. The vendored table. The rows of `src/Fuaran.Compute.Probability/JoeKuo.fs`, each `d s a m_1 .. m_s` with a
     line feed after it, hash to the SHA-256 the suite pins. Given the published file
     (https://web.maths.unsw.edu.au/~fkuo/sobol/new-joe-kuo-6.21201), its rows for dimensions 2 to 1000, their
     whitespace written as one space, are the same bytes. Every row's degree, coefficients and initial
     integers are SciPy's own vendored copy of the same table (`_sobol_direction_numbers.npz`).
  2. Sobol. Every answered `Sobol.point` vector of `conformance/laws/probability-laws.json` is SciPy's
     unscrambled point at that index, bit for bit: SciPy's `fast_forward` to the index, then one draw; beyond
     2^24, unless `--slow` (about thirteen minutes for 2^30 - 1), SciPy's direction numbers at the Gray code.
  3. Halton. Every answered `Halton.point` vector is the exact radical inverse, a Fraction, rounded once to the
     nearest double, bit for bit; and, to index 2^20, SciPy's unscrambled point within the stated bound, the
     largest distance in units in the last place printed.
  4. Refusals. Every refused vector is refused where the limits say: the index below zero, a Sobol index above
     2^30 - 1, fewer than one dimension or more than 1000.
"""

import hashlib
import json
import os
import re
import struct
import sys
from fractions import Fraction

import numpy as np
from scipy.stats import qmc

PINNED_TABLE_SHA256 = "44320a8f3b6f43d6fce0cd25d5fa1f96edcf0e496ecfe7de66b16a1bfb5fa1e5"
HIGHEST_SOBOL_INDEX = 2**30 - 1
HIGHEST_DIMENSION = 1000
# SciPy's Halton `fast_forward` draws every point before the index, so the comparison with SciPy stops at 2^20;
# beyond it the exact Fraction is the reference alone.
SCIPY_HALTON_REACH = 2**20
SOBOL_DRAW_REACH = 2**24


def from_hex(h):
    return struct.unpack(">d", bytes.fromhex(h))[0]


def bits(x):
    return struct.unpack(">q", struct.pack(">d", x))[0]


def ulps(a, b):
    """Distance in units in the last place between two non-negative doubles."""
    return abs(bits(a) - bits(b))


def table_rows(root):
    source = open(os.path.join(root, "src", "Fuaran.Compute.Probability", "JoeKuo.fs"), encoding="utf-8").read()
    return re.findall(r'"(\d+(?: \d+)+)"', source)


def check_table(root, published):
    rows = table_rows(root)
    assert len(rows) == 999, len(rows)
    text = "".join(r + "\n" for r in rows)
    digest = hashlib.sha256(text.encode("ascii")).hexdigest()
    assert digest == PINNED_TABLE_SHA256, digest
    print(f"table: {len(rows)} rows, dimensions 2 to 1000, {len(text)} bytes, sha256 {digest}")

    if published:
        raw = open(published, "rb").read()
        print(f"published file: {len(raw)} bytes, sha256 {hashlib.sha256(raw).hexdigest()}")
        lines = raw.decode("ascii").splitlines()[1:]
        mine = [" ".join(l.split()) for l in lines if int(l.split()[0]) <= HIGHEST_DIMENSION]
        assert mine == rows, "the vendored rows are not the published file's"
        print("the vendored rows are the published file's first 999 rows, byte for byte")

    npz = np.load(os.path.join(os.path.dirname(qmc.__file__), "_sobol_direction_numbers.npz"))
    poly, vinit = npz["poly"], npz["vinit"]
    for d, row in enumerate(rows, start=1):
        cells = [int(c) for c in row.split()]
        s, a, m = cells[1], cells[2], cells[3:]
        # SciPy stores each polynomial with its leading and trailing ones: 2^s + 2a + 1.
        assert poly[d] == (1 << s) | (a << 1) | 1, (d + 1, poly[d], s, a)
        assert list(vinit[d][:s]) == m, (d + 1, list(vinit[d][:s]), m)
    print("every row is SciPy's vendored copy of the table")


def sobol_point(index, dims, slow):
    """SciPy's unscrambled point. Its `fast_forward` draws every point before the index (about 12 s to 2^24 at
    1000 dimensions), so beyond SOBOL_DRAW_REACH, unless `--slow` is given, the point is the exclusive-or of
    SciPy's own direction numbers (`engine._sv`, as SciPy initialises them) at the set bits of the index's Gray
    code, scaled by 2^-30: SciPy's generating matrices, applied directly."""
    engine = qmc.Sobol(d=dims, scramble=False, bits=30)
    if index <= SOBOL_DRAW_REACH or slow:
        if index > 0:
            engine.fast_forward(index)
        return [float(x) for x in engine.random(1)[0]], "drawn"
    gray = index ^ (index >> 1)
    point = []
    for d in range(dims):
        x = 0
        for k in range(30):
            if (gray >> k) & 1:
                x ^= int(engine._sv[d, k])
        point.append(x / 2**30)
    return point, "direction numbers"


def radical_inverse(index, p):
    numerator, denominator = 0, 1
    while index > 0:
        numerator = numerator * p + index % p
        denominator *= p
        index //= p
    return Fraction(numerator, denominator)


def primes(n):
    found = []
    k = 2
    while len(found) < n:
        if all(k % q for q in found if q * q <= k):
            found.append(k)
        k += 1
    return found


def main():
    root = sys.argv[1]
    slow = "--slow" in sys.argv
    rest = [a for a in sys.argv[2:] if a != "--slow"]
    published = rest[0] if rest else None
    check_table(root, published)

    ps = primes(HIGHEST_DIMENSION)
    assert ps[-1] == 7919
    vectors = json.load(open(os.path.join(root, "conformance", "laws", "probability-laws.json"), encoding="utf-8"))
    worst_scipy_halton = 0
    for v in vectors["vectors"]:
        if v["op"] not in ("Sobol.point", "Halton.point"):
            continue
        index, dims = v["input"]["index"], v["input"]["dimensions"]
        expected = v["expected"]
        highest = HIGHEST_SOBOL_INDEX if v["op"] == "Sobol.point" else 2**31 - 1
        if index < 0 or index > highest or dims < 1 or dims > HIGHEST_DIMENSION:
            assert expected["verdict"] == "refused", v["id"]
            print(f"{v['id']}: refused as {expected['error']}, as the limits say")
            continue
        assert expected["verdict"] == "ok", v["id"]
        point = [from_hex(h) for h in expected["point"]]
        assert len(point) == dims, v["id"]
        if v["op"] == "Sobol.point":
            reference, how = sobol_point(index, dims, slow)
            mismatched = [d + 1 for d in range(dims) if bits(point[d]) != bits(reference[d])]
            assert not mismatched, (v["id"], mismatched[:5])
            print(f"{v['id']}: {dims} coordinates, every one SciPy's bit for bit ({how})")
        else:
            exact = [float(radical_inverse(index, ps[d])) for d in range(dims)]
            mismatched = [d + 1 for d in range(dims) if bits(point[d]) != bits(exact[d])]
            assert not mismatched, (v["id"], mismatched[:5])
            if index > SCIPY_HALTON_REACH:
                print(f"{v['id']}: {dims} coordinates, every one the exact radical inverse rounded once")
                continue
            engine = qmc.Halton(d=dims, scramble=False)
            if index > 0:
                engine.fast_forward(index)
            scipy_point = [float(x) for x in engine.random(1)[0]]
            worst = max(ulps(point[d], scipy_point[d]) for d in range(dims))
            worst_scipy_halton = max(worst_scipy_halton, worst)
            print(f"{v['id']}: {dims} coordinates, every one the exact radical inverse rounded once; "
                  f"SciPy's within {worst} ulp")
    print(f"Halton against SciPy, largest distance: {worst_scipy_halton} ulp")


if __name__ == "__main__":
    main()
