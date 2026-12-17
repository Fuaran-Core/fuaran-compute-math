"""The high-precision reference for the eigenvalues of Fuaran.Compute.LinearAlgebra (compute#6, D1000006.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 120`. Install it
into a virtual environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`);
nothing here is installed into the system Python and the environment is never committed.

It reads the committed law vectors, `conformance/laws/linear-algebra-laws.json`, and for every eigenvalue
vector the package answered (`eigenvalues`, `eigenvaluesWithin`, `eigenvalueSteps`) forms the eigenvalues of
the vector's own input at 120 digits. The matrix is the doubles the vector carries, read exactly, whatever
their exponents. Its rows are first sorted into the strongly connected components of its non-zero pattern,
found here from the definition (two rows are together where each reaches the other through non-zero
entries), and taken in the order of their lowest rows: the eigenvalues of the matrix are those of the
components' own blocks, exactly, and the package's answer is read component by component in that order.
mpmath's `eig` does not balance, and 120 digits do not span a block whose entries run from 2^-500 to 2^500,
so `eig` is given B, a component's block under the balancing the decision pins (item 3), formed here exactly
by the same integer steps: B is an exact similarity of the block by powers of two, so its eigenvalues are
the block's. (A defective block of order n is found there to about 120 / n digits, which is the truth to
more digits than a double holds for every vector here.) Each vector is then measured, the worst of its
components:

  iterations  the QR iterations the package ran, read from the vector;
  forward     the largest distance of a package eigenvalue from the reference eigenvalue it is matched with
              (nearest first), over the largest reference magnitude;
  backward    the largest, over the package's eigenvalues, of the smallest singular value of B - lambda I
              over the Frobenius norm of B, at 120 digits: the size of the perturbation of the component's
              balanced block B that makes lambda an exact eigenvalue (for a block of zeros, the distance
              itself, which must be nothing);
  pairs       whether every complex eigenvalue sits beside its exact conjugate, positive imaginary part first.

A vector whose answer holds a subnormal part is marked `*`: that part was rounded to the subnormal grid at
the end, which is the stated limit of any double answer and not the method's error, so the vector is left
out of the worst backward error printed last.

The backward error is the method's promise (a small multiple of 2^-53); the forward error is that times the
eigenvalue's condition number, which is large for the defective and the Wilkinson vectors.

  python eigen_reference.py <linear-algebra-laws.json> [--values <vector id>]

With `--values`, the reference eigenvalues of one vector are printed to seventeen digits, sorted by real
part and then imaginary part: the constants the suite holds a few answers to.
"""

import json
import math
import struct
import sys

from mpmath import mp, mpf, mpc, matrix, eig, svd_c, nstr, sqrt, fabs

mp.dps = 120

SWEEP_CAP = 256
SHIFT_CAP = 16777216


def of_hex(h):
    return struct.unpack(">d", bytes.fromhex(h))[0]


def exponent(x):
    """The e with 2^e <= |x| < 2^(e+1), for a finite non-zero double."""
    m, e = math.frexp(abs(x))
    return e - 1


def balance(a, n):
    """The balancing of D1000006.1 item 3: integer exponents d, the matrix read as a[i][j] * 2^(d[j] - d[i])."""
    e = [[(exponent(a[i][j]) if a[i][j] != 0.0 else None) for j in range(n)] for i in range(n)]
    d = [0] * n
    sweeps = 0
    changed = True
    while changed and sweeps < SWEEP_CAP:
        changed = False
        sweeps += 1
        for i in range(n):
            c = None
            r = None
            for j in range(n):
                if j != i:
                    if e[j][i] is not None and (c is None or e[j][i] + d[i] - d[j] > c):
                        c = e[j][i] + d[i] - d[j]
                    if e[i][j] is not None and (r is None or e[i][j] + d[j] - d[i] > r):
                        r = e[i][j] + d[j] - d[i]
            if c is not None and r is not None:
                diff = r - c
                k = diff // 2 if diff >= 0 else -((-diff) // 2)
                if k != 0 and abs(d[i] + k) <= SHIFT_CAP:
                    d[i] += k
                    changed = True
    return d, sweeps


def read_square(cell):
    n, data = cell["rows"], cell["data"]
    return [[of_hex(data[j * n + i]) for j in range(n)] for i in range(n)]


def components(a, n):
    """The strongly connected components of the non-zero pattern, from the definition, by lowest row."""
    reach = [[i == j or a[i][j] != 0.0 for j in range(n)] for i in range(n)]
    for k in range(n):
        for i in range(n):
            if reach[i][k]:
                for j in range(n):
                    if reach[k][j]:
                        reach[i][j] = True
    parts = []
    for i in range(n):
        if not any(reach[i][j] and reach[j][i] for j in range(i)):
            parts.append([j for j in range(n) if reach[i][j] and reach[j][i]])
    return parts


def measure(vector):
    a = read_square(vector["input"]["a"])
    n = len(a)
    value = vector["expected"]["value"]
    got = [mpc(of_hex(r), of_hex(i)) for r, i in zip(value["real"], value["imaginary"])]
    if n == 0:
        return None
    sweeps = 0
    forward = mpf(0)
    backward = mpf(0)
    reference = []
    at = 0
    parts = components(a, n)
    for rows in parts:
        m = len(rows)
        block = [[a[i][j] for j in rows] for i in rows]
        d, swept = balance(block, m)
        sweeps = max(sweeps, swept)
        b = matrix(m, m)
        for i in range(m):
            for j in range(m):
                b[i, j] = mpf(block[i][j]) * mpf(2) ** (d[j] - d[i])
        found = eig(b, left=False, right=False)
        reference.extend(found)
        mine = got[at:at + m]
        at += m
        largest = max(fabs(z) for z in found)
        used = [False] * m
        worst = mpf(0)
        for g in mine:
            best = None
            for t in range(m):
                if not used[t] and (best is None or fabs(found[t] - g) < fabs(found[best] - g)):
                    best = t
            used[best] = True
            worst = max(worst, fabs(found[best] - g))
        forward = max(forward, worst / largest if largest != 0 else worst)
        norm = sqrt(sum(b[i, j] ** 2 for i in range(m) for j in range(m)))
        for g in mine:
            shifted = b.copy()
            for i in range(m):
                shifted[i, i] = shifted[i, i] - g
            least = min(svd_c(shifted, compute_uv=False))
            backward = max(backward, least / norm if norm != 0 else least)
    pairs = True
    for k in range(n):
        im = of_hex(value["imaginary"][k])
        if im > 0.0:
            pairs = pairs and k + 1 < n and value["imaginary"][k + 1] == struct.pack(">d", -im).hex() \
                and value["real"][k + 1] == value["real"][k]
        elif im < 0.0:
            pairs = pairs and k > 0 and of_hex(value["imaginary"][k - 1]) > 0.0
    values = [of_hex(h) for h in value["real"] + value["imaginary"]]
    subnormal = any(0.0 < abs(x) < 2.2250738585072014e-308 for x in values)
    return n, len(parts), value["iterations"], sweeps, forward, backward, pairs, reference, subnormal


def main():
    path = sys.argv[1]
    wanted = sys.argv[3] if len(sys.argv) > 3 and sys.argv[2] == "--values" else None
    with open(path, encoding="utf-8") as f:
        document = json.load(f)
    if wanted is None:
        print("%-48s %3s %5s %5s %6s %10s %10s %s" % (
            "vector", "n", "parts", "its", "sweeps", "forward", "backward", "pairs"))
    worst = mpf(0)
    for vector in document["vectors"]:
        if vector["op"] not in ("eigenvalues", "eigenvaluesWithin", "eigenvalueSteps"):
            continue
        if vector["expected"]["verdict"] != "ok":
            continue
        if wanted is not None and vector["id"] != wanted:
            continue
        measured = measure(vector)
        if measured is None:
            continue
        n, parts, iterations, sweeps, forward, backward, pairs, reference, subnormal = measured
        if wanted is not None:
            for z in sorted(reference, key=lambda z: (z.real, z.imag)):
                print(nstr(z.real, 17), nstr(z.imag, 17))
            continue
        if not subnormal:
            worst = max(worst, backward)
        print("%-48s %3d %5d %5d %6d %10s %10s %s%s" % (
            vector["id"], n, parts, iterations, sweeps, nstr(forward, 3), nstr(backward, 3),
            "yes" if pairs else "NO", " *" if subnormal else ""))
    if wanted is None:
        print("worst backward error: %s (2^-53 is %s)" % (nstr(worst, 3), nstr(mpf(2) ** -53, 3)))


if __name__ == "__main__":
    main()
