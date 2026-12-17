"""The fifty-digit reference for the factorizations of Fuaran.Compute.LinearAlgebra (compute#5, D1000005.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 50`. Install it
into a virtual environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`);
nothing here is installed into the system Python and the environment is never committed.

It reads the committed law vectors, `conformance/laws/linear-algebra-laws.json`, and for every solve and
determinant vector the package answered (`choleskySolve`, `luSolve`, `luSolveTransposed`, `luDeterminant`)
forms the true answer of the vector's own input at fifty digits: the matrix and the right-hand side are the
doubles the vector carries, read exactly, and the system is solved by Gaussian elimination with partial
pivoting in mpmath's fifty-digit arithmetic, with no singularity tolerance (mpmath's own `lu_solve` refuses
a matrix whose entries span more than its tolerance, as a diagonal from 1e-300 to 1e300 does); the
determinant is the product of the same elimination's pivots. A solve is then measured three ways:

  ulps      the largest distance of the package's answer from the true answer rounded once to the nearest
            double, in units in the last place;
  forward   the largest relative error of the answer, max |x - x*| / max |x*|;
  backward  the normwise backward error of the answer, max |b - A x| / (max_i sum_j |A_ij| |x_j| + max |b|),
            the residual formed at fifty digits;

and a determinant by its relative error. The condition number `kappa` (the infinity norm of A times that
of its inverse, at fifty digits) is printed beside each, so a forward error is read against
`kappa * 2^-53`.

  python factor_reference.py <linear-algebra-laws.json>
"""

import json
import struct
import sys

from mpmath import mp, mpf, matrix, fabs, nstr, floor, log

mp.dps = 50


def of_hex(h):
    return struct.unpack(">d", bytes.fromhex(h))[0]


def to_double(x):
    return float(x)


def ulp(x):
    a = abs(x)
    if a == 0.0 or a < 2.2250738585072014e-308:
        return 2.0 ** -1074
    e = int(floor(log(mpf(a), 2)))
    return 2.0 ** (e - 52)


def read_matrix(cell):
    rows, cols, data = cell["rows"], cell["cols"], cell["data"]
    m = matrix(rows, cols)
    for j in range(cols):
        for i in range(rows):
            m[i, j] = mpf(of_hex(data[j * rows + i]))
    return m


def eliminate(a, b):
    """Solve a x = b for each column of b by partial pivoting at fifty digits; also the determinant."""
    n = a.rows
    w = [[a[i, j] for j in range(n)] for i in range(n)]
    r = [[b[i, k] for k in range(b.cols)] for i in range(n)]
    d = mpf(1)
    for k in range(n):
        p = max(range(k, n), key=lambda i: fabs(w[i][k]))
        if w[p][k] == 0:
            return None, mpf(0)
        if p != k:
            w[k], w[p] = w[p], w[k]
            r[k], r[p] = r[p], r[k]
            d = -d
        d *= w[k][k]
        for i in range(k + 1, n):
            l = w[i][k] / w[k][k]
            for j in range(k, n):
                w[i][j] -= l * w[k][j]
            for c in range(len(r[i])):
                r[i][c] -= l * r[k][c]
    x = matrix(n, b.cols)
    for c in range(b.cols):
        for i in range(n - 1, -1, -1):
            t = r[i][c] - sum(w[i][j] * x[j, c] for j in range(i + 1, n))
            x[i, c] = t / w[i][i]
    return x, d


def norm_inf(m):
    return max(sum(fabs(m[i, j]) for j in range(m.cols)) for i in range(m.rows))


def main(path):
    with open(path, encoding="utf-8") as f:
        vectors = json.load(f)["vectors"]

    print("| vector | n | kappa | ulps | forward | backward |")
    print("|---|---|---|---|---|---|")

    for v in vectors:
        op = v["op"]
        if op not in ("choleskySolve", "luSolve", "luSolveTransposed", "luDeterminant"):
            continue
        if v["expected"]["verdict"] != "ok":
            continue
        a = read_matrix(v["input"]["a"])
        n = a.rows
        if n == 0:
            continue
        if op == "luSolveTransposed":
            a = a.T
        identity = matrix(n, n)
        for i in range(n):
            identity[i, i] = mpf(1)
        inv, true_det = eliminate(a, identity)
        kappa = mp.inf if inv is None else norm_inf(a) * norm_inf(inv)

        if op == "luDeterminant":
            got = v["expected"]["value"]
            value = got["sign"] * mpf(of_hex(got["significand"])) * mpf(2) ** got["exponent"]
            true = true_det
            rel = (0 if value == 0 else mp.inf) if true == 0 else fabs(value - true) / fabs(true)
            print("| %s | %d | %s | | %s (determinant) | |" % (v["id"], n, nstr(kappa, 3), nstr(rel, 3)))
            continue

        b = matrix([mpf(of_hex(h)) for h in v["input"]["b"]])
        x = matrix([mpf(of_hex(h)) for h in v["expected"]["value"]])
        true, _ = eliminate(a, b)
        ulps = max(abs(to_double(x[i]) - to_double(true[i])) / ulp(to_double(true[i])) for i in range(n))
        forward = max(fabs(x[i] - true[i]) for i in range(n)) / max(fabs(true[i]) for i in range(n))
        residual = a * x - b
        size = max(sum(fabs(a[i, j]) * fabs(x[j]) for j in range(n)) for i in range(n))
        backward = max(fabs(residual[i]) for i in range(n)) / (size + max(fabs(b[i]) for i in range(n)))
        print(
            "| %s | %d | %s | %s | %s | %s |"
            % (v["id"], n, nstr(kappa, 3), nstr(ulps, 3), nstr(forward, 3), nstr(backward, 3))
        )


if __name__ == "__main__":
    main(sys.argv[1])
