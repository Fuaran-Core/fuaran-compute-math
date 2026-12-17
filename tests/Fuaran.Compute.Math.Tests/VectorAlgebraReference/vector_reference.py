"""The fifty-digit reference for Fuaran.Compute.VectorAlgebra (compute#9, D1000009.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 50`. Install it
into a virtual environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`);
nothing here is installed into the system Python and the environment is never committed.

It reads the committed law vectors, `conformance/laws/vector-algebra-laws.json`, and for every vector the
package answered with finite numbers it forms the true answer of the vector's own input at fifty digits, the
mathematics', not the package's intermediate doubles, and rounds each number once to the nearest double.

  A sum, a product, a dot or cross product, a matrix product or a matrix applied to a vector: exactly, at
  fifty digits, from the doubles the input carries.
  A norm and a unit vector: the square root of the sum of squares and the quotient by it.
  A determinant: by cofactor expansion; an inverse: the adjugate over the determinant.
  A quaternion's matrix, its rotation of a vector (q v q-bar), its axis and angle (the vector part over its
  length; twice the arc tangent of that length over W): their definitions at fifty digits.
  A quaternion of an axis and an angle: the cosine and sine of half the angle at fifty digits, the axis
  normalised at fifty digits.
  A quaternion of a matrix: the branch the package states (the largest of the trace and the diagonal, the
  first in a tie, read from the input's doubles), its root and quotients at fifty digits, the sign rule
  applied.
  Interpolation: both quaternions normalised, the second negated where their dot product is negative, the
  arc twice the arc tangent of |a - b| over |a + b|, and the sines of the fractions of it, at fifty digits.
  A transform: its entries from their definitions at fifty digits; a point: the homogeneous product divided
  by its weight.

  One vector is measured by a law instead: a view whose up lies within 1e-15 of its direction
  (`ILL_POSED` below). Its side axis is the cross product of two nearly parallel vectors, so the true axis of
  the input's doubles and the axis of the view direction's rounded double differ in the first digits; the law
  `viewsKeepTheirAxes` holds the answer's axes perpendicular and unit instead.

  python vector_reference.py <vector-algebra-laws.json>
      Prints, for each answer, the id and its largest distance from the reference in units of u = 2^-53 of
      the answer's largest magnitude (or of the least subnormal double, where that is larger); the worst
      distance by operation; then the F# tables `VectorAlgebraTests.references` and
      `VectorAlgebraTests.bounds` are made from.

  python vector_reference.py --summary <document>
      The same distances over a drawn sample in the same format (`--vector-measure-cases` writes one), and
      only the count, the median and the worst by operation: the accuracy D1000009.1 records.
"""

import json
import math
import struct
import sys

from mpmath import mp, mpf, sqrt, sin, cos, atan2, matrix, workdps

mp.dps = 50
U = mpf(2) ** -53
LEAST = mpf(2) ** -1074
ILL_POSED = {"transform3-look-at-up-nearly-along-the-view"}


def of_hex(h):
    if h == "nan":
        return float("nan")
    return struct.unpack(">d", bytes.fromhex(h))[0]


def x(cell):
    """A cell of the input, exactly, as an mpf or a list of mpf."""
    if isinstance(cell, list):
        return [mpf(of_hex(c)) for c in cell]
    return mpf(of_hex(cell))


def numbers(cell):
    if isinstance(cell, str):
        return [of_hex(cell)]
    if isinstance(cell, list):
        return [n for c in cell for n in numbers(c)]
    if isinstance(cell, dict):
        return [n for v in cell.values() for n in numbers(v)]
    return []


def order(entries):
    return int(round(math.sqrt(len(entries))))


def to_matrix(entries):
    n = order(entries)
    m = matrix(n, n)
    for c in range(n):
        for r in range(n):
            m[r, c] = entries[n * c + r]
    return m


def of_matrix(m):
    n = m.rows
    return [m[r, c] for c in range(n) for r in range(n)]


def det(m):
    """By cofactor expansion along the first row, exactly enough: the products of at most four doubles are
    formed at 250 digits, so no cancellation between them loses a digit the fifty keep."""
    n = m.rows
    if n == 1:
        return m[0, 0]
    total = mpf(0)
    for c in range(n):
        minor = matrix(n - 1, n - 1)
        for r in range(1, n):
            cc = 0
            for k in range(n):
                if k != c:
                    minor[r - 1, cc] = m[r, k]
                    cc += 1
        total += (-1) ** c * m[0, c] * det(minor)
    return total


def inverse(m):
    """The adjugate over the determinant, each cofactor by `det`."""
    n = m.rows
    d = det(m)
    inv = matrix(n, n)
    for r in range(n):
        for c in range(n):
            minor = matrix(n - 1, n - 1)
            rr = 0
            for i in range(n):
                if i == r:
                    continue
                cc = 0
                for j in range(n):
                    if j == c:
                        continue
                    minor[rr, cc] = m[i, j]
                    cc += 1
                rr += 1
            inv[c, r] = (-1) ** (r + c) * det(minor) / d
    return inv


def norm(v):
    return sqrt(sum(a * a for a in v))


def unit(v):
    n = norm(v)
    return [a / n for a in v]


def qmul(a, b):
    w1, x1, y1, z1 = a
    w2, x2, y2, z2 = b
    return [
        w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2,
        w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2,
        w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2,
        w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2,
    ]


def qmatrix(q):
    w, a, b, c = q
    return [
        w * w + a * a - b * b - c * c,
        2 * (a * b + w * c),
        2 * (a * c - w * b),
        2 * (a * b - w * c),
        w * w - a * a + b * b - c * c,
        2 * (b * c + w * a),
        2 * (a * c + w * b),
        2 * (b * c - w * a),
        w * w - a * a - b * b + c * c,
    ]


def axis_angle(axis, angle):
    a = unit(axis)
    h = angle / 2
    return [cos(h)] + [sin(h) * t for t in a]


def homogeneous(n, entries, p):
    m = to_matrix(entries)
    v = matrix(list(p) + [mpf(1)])
    h = m * v
    return [h[i] / h[n - 1] for i in range(n - 1)]


def linear(n, entries, d):
    m = to_matrix(entries)
    k = n - 1
    return [sum(m[r, c] * d[c] for c in range(k)) for r in range(k)]


def shepperd(m):
    e = lambda r, c: m[3 * c + r]
    trace = e(0, 0) + e(1, 1) + e(2, 2)
    cands = [trace, e(0, 0), e(1, 1), e(2, 2)]
    # the branch the package reads from the doubles
    fl = [float(c) for c in cands]
    choice = 0
    for i in range(1, 4):
        if fl[i] > fl[choice]:
            choice = i
    rad = [1 + trace, 1 + e(0, 0) - e(1, 1) - e(2, 2), 1 - e(0, 0) + e(1, 1) - e(2, 2), 1 - e(0, 0) - e(1, 1) + e(2, 2)][choice]
    r = sqrt(rad)
    big = r / 2
    f = 1 / (2 * r)
    if choice == 0:
        q = [big, (e(2, 1) - e(1, 2)) * f, (e(0, 2) - e(2, 0)) * f, (e(1, 0) - e(0, 1)) * f]
    elif choice == 1:
        q = [(e(2, 1) - e(1, 2)) * f, big, (e(0, 1) + e(1, 0)) * f, (e(0, 2) + e(2, 0)) * f]
    elif choice == 2:
        q = [(e(0, 2) - e(2, 0)) * f, (e(0, 1) + e(1, 0)) * f, big, (e(1, 2) + e(2, 1)) * f]
    else:
        q = [(e(1, 0) - e(0, 1)) * f, (e(0, 2) + e(2, 0)) * f, (e(1, 2) + e(2, 1)) * f, big]
    if q[0] != 0:
        neg = q[0] < 0
    else:
        axis = q[1:]
        best = 0
        for i in (1, 2):
            if abs(axis[i]) > abs(axis[best]):
                best = i
        neg = axis[best] < 0
    return [-t for t in q] if neg else q


def slerp(t, a, b):
    p, q = unit(a), unit(b)
    if sum(i * j for i, j in zip(p, q)) < 0:
        q = [-i for i in q]
    apart = norm([i - j for i, j in zip(p, q)])
    together = norm([i + j for i, j in zip(p, q)])
    phi = 2 * atan2(apart, together)
    if phi == 0:
        return p
    s = sin(phi)
    ka, kb = sin((1 - t) * phi) / s, sin(t * phi) / s
    return [ka * i + kb * j for i, j in zip(p, q)]


def look_at(eye, target, up):
    f = unit([t - e for t, e in zip(target, eye)])
    s = unit([f[1] * up[2] - f[2] * up[1], f[2] * up[0] - f[0] * up[2], f[0] * up[1] - f[1] * up[0]])
    u = [s[1] * f[2] - s[2] * f[1], s[2] * f[0] - s[0] * f[2], s[0] * f[1] - s[1] * f[0]]
    dot = lambda a, b: sum(i * j for i, j in zip(a, b))
    return [s[0], u[0], -f[0], 0, s[1], u[1], -f[1], 0, s[2], u[2], -f[2], 0, -dot(s, eye), -dot(u, eye), dot(f, eye), 1]


def perspective(fov, aspect, near, far):
    f = cos(fov / 2) / sin(fov / 2)
    depth = far / (near - far)
    return [f / aspect, 0, 0, 0, 0, f, 0, 0, 0, 0, depth, -1, 0, 0, near * depth, 0]


def ortho2(l, r, b, t):
    return [2 / (r - l), 0, 0, 0, 2 / (t - b), 0, -(r + l) / (r - l), -(t + b) / (t - b), 1]


def ortho3(l, r, b, t, n, f):
    return [2 / (r - l), 0, 0, 0, 0, 2 / (t - b), 0, 0, 0, 0, 1 / (n - f), 0,
            -(r + l) / (r - l), -(t + b) / (t - b), n / (n - f), 1]


def reference(op, i):
    module, fn = op.split(".")
    if module.startswith("Vec"):
        if fn == "dot":
            return [sum(a * b for a, b in zip(x(i["a"]), x(i["b"])))]
        if fn == "cross":
            a, b = x(i["a"]), x(i["b"])
            return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]
        if fn == "norm":
            return [norm(x(i["v"]))]
        if fn == "normalise":
            return unit(x(i["v"]))
        return None
    if module.startswith("Mat"):
        if fn == "multiply":
            return of_matrix(to_matrix(x(i["a"])) * to_matrix(x(i["b"])))
        if fn == "apply":
            m = to_matrix(x(i["m"]))
            v = matrix(x(i["v"]))
            p = m * v
            return [p[k] for k in range(m.rows)]
        if fn == "determinant":
            with workdps(250):
                return [+det(to_matrix(x(i["m"])))]
        if fn == "inverse":
            with workdps(250):
                return of_matrix(inverse(to_matrix(x(i["m"]))))
        return None
    if module == "Quaternion":
        if fn == "multiply":
            return qmul(x(i["a"]), x(i["b"]))
        if fn == "norm":
            return [norm(x(i["q"]))]
        if fn == "normalise":
            return unit(x(i["q"]))
        if fn == "rotate":
            q = x(i["q"])
            r = qmul(qmul(q, [mpf(0)] + x(i["v"])), [q[0], -q[1], -q[2], -q[3]])
            return r[1:]
        if fn == "toMatrix":
            return qmatrix(x(i["q"]))
        if fn == "ofMatrix":
            return shepperd(x(i["m"]))
        if fn == "ofAxisAngle":
            return axis_angle(x(i["axis"]), x(i["angle"]))
        if fn == "toAxisAngle":
            q = x(i["q"])
            v = q[1:]
            return unit(v) + [2 * atan2(norm(v), q[0])]
        if fn == "slerp":
            return slerp(x(i["t"]), x(i["a"]), x(i["b"]))
        return None
    if module == "Transform2":
        if fn == "rotation":
            a = x(i["angle"])
            return [cos(a), sin(a), 0, -sin(a), cos(a), 0, 0, 0, 1]
        if fn == "orthographic":
            return ortho2(x(i["left"]), x(i["right"]), x(i["bottom"]), x(i["top"]))
        if fn == "point":
            return homogeneous(3, x(i["m"]), x(i["p"]))
        if fn == "direction":
            return linear(3, x(i["m"]), x(i["d"]))
        return None
    if module == "Transform3":
        if fn == "rotation":
            m = qmatrix(axis_angle(x(i["axis"]), x(i["angle"])))
            return m[0:3] + [0] + m[3:6] + [0] + m[6:9] + [0, 0, 0, 0, 1]
        if fn == "ofQuaternion":
            m = qmatrix(x(i["q"]))
            return m[0:3] + [0] + m[3:6] + [0] + m[6:9] + [0, 0, 0, 0, 1]
        if fn == "lookAt":
            return look_at(x(i["eye"]), x(i["target"]), x(i["up"]))
        if fn == "perspective":
            return perspective(x(i["fovY"]), x(i["aspect"]), x(i["near"]), x(i["far"]))
        if fn == "orthographic":
            return ortho3(x(i["left"]), x(i["right"]), x(i["bottom"]), x(i["top"]), x(i["near"]), x(i["far"]))
        if fn == "point":
            return homogeneous(4, x(i["m"]), x(i["p"]))
        if fn == "direction":
            return linear(4, x(i["m"]), x(i["d"]))
        return None
    return None


def fsfloat(v):
    r = repr(float(v))
    if r in ("0.0", "-0.0"):
        return r
    if "e" in r or "." in r:
        return r
    return r + ".0"


def main(path, summary=False):
    doc = json.load(open(path, encoding="utf-8"))
    rows, worst = [], {}
    for vec in doc["vectors"]:
        e = vec["expected"]
        if e["verdict"] != "ok" or vec["id"] in ILL_POSED:
            continue
        answer = numbers(e["answer"])
        if not all(math.isfinite(a) for a in answer):
            continue
        ref = reference(vec["op"], vec["input"])
        if ref is None:
            continue
        ref = [mpf(r) for r in ref]
        if len(ref) != len(answer):
            raise SystemExit("%s: the reference has %d numbers, the answer %d" % (vec["id"], len(ref), len(answer)))
        rounded = [float(r) for r in ref]
        scale = max(abs(r) for r in rounded)
        if scale == 0 or not math.isfinite(scale):
            continue
        distance = max(abs(mpf(a) - r) for a, r in zip(answer, ref)) / max(mpf(scale) * U, LEAST)
        rows.append((vec["id"], vec["op"], rounded, float(distance)))
        worst[vec["op"]] = max(worst.get(vec["op"], 0.0), float(distance))
    if summary:
        for op in sorted(worst):
            ds = sorted(d for _, o, _, d in rows if o == op)
            print("%-26s %6d answers  median %6.3f u  worst %6.3f u" % (op, len(ds), ds[len(ds) // 2], ds[-1]))
        return
    for i, op, _, d in rows:
        print("%8.3f u  %-26s %s" % (d, op, i))
    print()
    for op in sorted(worst):
        print("%8.3f u  worst of %s" % (worst[op], op))
    print()
    print("let private references: (string * float list) list =")
    lines = ['"%s", [ %s ]' % (i, "; ".join(fsfloat(r) for r in rs)) for i, _, rs, _ in rows]
    print("    [ " + "\n      ".join(lines) + " ]")
    print()
    print("let private bounds: (string * float) list =")
    blines = ['"%s", %s' % (op, fsfloat(max(1.0, math.ceil((worst[op] + 1.0) * 2) / 2))) for op in sorted(worst)]
    print("    [ " + "\n      ".join(blines) + " ]")


if __name__ == "__main__":
    if sys.argv[1] == "--summary":
        main(sys.argv[2], summary=True)
    else:
        main(sys.argv[1])
