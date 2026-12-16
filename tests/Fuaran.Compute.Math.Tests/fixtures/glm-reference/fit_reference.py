"""The fifty-digit reference for the negative binomial fit with theta estimated, whole (Phase 653, DECISIONS D653.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 50`, installed into a
virtual environment exactly as `theta_reference.py` says; nothing is installed into the system Python.

    dotnet <bench>/Fuaran.Core.Compute.Benchmarks.Node.dll 5 glm > run.txt     (or the node leg)
    python fit_reference.py < run.txt

The input is the benchmark's `glm` family (`benchmarks/Fuaran.Core.Compute.Benchmarks/GlmBench.fs` in the Fuaran.Core.Compute repository); only the lines
between `BEGIN glm-fits` and `END glm-fits` are read:

    fit <case> <y,...> ok <theta> <coefficients,...> <alternations>     the fit's answer, as bit patterns
    fit <case> <y,...> refused:<kind>                                   its refusal

Every design is the bench's: an intercept and `x_i = i / 10`, unit weights, the log link. The reference is the joint
maximum-likelihood estimate of the coefficients and theta, each count read as the exact value of its double: the
coefficients by iteratively reweighted least squares at fixed theta until a step is below 1e-40, theta by Newton's
method at fixed means kept inside a bracket on which the score changes sign from + to - (found from the last theta by
doubling and halving, from 2^-30 to 2^70), until the bracket or the step is below a relative 1e-40; alternated until
theta and the coefficients both move by less than a relative 1e-35. A design whose score at the means does not change
sign up to 2^70 has no estimate: its likelihood rises towards the Poisson limit, and the right answer is a refusal.
Nor has a design whose counts are all zero, or one whose coefficients run off (the weighted normal equations become
singular, or a coefficient passes 1e4, before the iteration settles): its likelihood rises as a mean goes to zero.

Printed: per design, the fit's theta and its relative distance from the reference theta, the largest distance of a
coefficient from its reference relative to the larger of the reference's magnitude and one, and the alternations;
then per kind of refusal, how many there were, which of them have an estimate inside [2^-20, 2^20], and why the
others have none; then the summary of the answers' distances.
"""
import struct
import sys

from mpmath import mp, mpf, log, exp

mp.dps = 50

LOW, HIGH = mpf(2) ** -30, mpf(2) ** 70
TINY = mpf(10) ** -40


def from_hex(h):
    return struct.unpack(">d", bytes.fromhex(h))[0]


def score_info(t, ys, mus):
    """theta's score and minus its derivative at unit weights, the digamma and trigamma differences as finite sums."""
    s, i = mpf(0), mpf(0)
    lt = log(t)
    for y, m in zip(ys, mus):
        k = int(y)
        s1 = sum((1 / (t + j) for j in range(k)), mpf(0))
        s2 = sum((1 / ((t + j) * (t + j)) for j in range(k)), mpf(0))
        mt = m + t
        s += s1 + lt + 1 - log(mt) - (y + t) / mt
        i += s2 - 1 / t + 2 / mt - (y + t) / (mt * mt)
    return s, i


def theta_at(ys, mus, t0):
    """The root of the score near t0 inside a + to - bracket, or None when the score keeps its sign up to 2^70."""
    t0 = min(max(t0, LOW), HIGH)
    s0, _ = score_info(t0, ys, mus)
    lo = hi = t0
    if s0 > 0:
        while True:
            hi = hi * 2
            if hi > HIGH:
                return None
            if score_info(hi, ys, mus)[0] <= 0:
                break
            lo = hi
    else:
        while True:
            lo = lo / 2
            if lo < LOW:
                return None
            if score_info(lo, ys, mus)[0] > 0:
                break
            hi = lo
    t = (lo + hi) / 2
    for _ in range(400):
        s, i = score_info(t, ys, mus)
        if s == 0:
            return t
        if s > 0:
            lo = t
        else:
            hi = t
        nt = t + s / i
        if not (lo < nt < hi):
            nt = (lo + hi) / 2
        if abs(nt - t) <= TINY * nt or (hi - lo) <= TINY * hi:
            return nt
        t = nt
    raise RuntimeError("theta did not settle")


class NoFiniteEstimate(Exception):
    """The coefficients run off: the weighted normal equations become singular, or a coefficient passes 1e4."""


def irls(xs, ys, theta, eta):
    """The coefficients at fixed theta (theta None: Poisson), from the linear predictor eta, log link."""
    beta = None
    for _ in range(5000):
        mus = [exp(e) for e in eta]
        ws = [m if theta is None else m * m / (m + m * m / theta) for m in mus]
        zs = [e + (y - m) / m for e, y, m in zip(eta, ys, mus)]
        a = sum(ws)
        b = sum(w * x for w, x in zip(ws, xs))
        c = sum(w * x * x for w, x in zip(ws, xs))
        u = sum(w * z for w, z in zip(ws, zs))
        v = sum(w * x * z for w, x, z in zip(ws, xs, zs))
        det = a * c - b * b
        if det == 0:
            raise NoFiniteEstimate()
        new = ((c * u - b * v) / det, (a * v - b * u) / det)
        if max(abs(new[0]), abs(new[1])) > 10000:
            raise NoFiniteEstimate()
        eta = [new[0] + new[1] * x for x in xs]
        if beta is not None and max(abs(p - q) for p, q in zip(new, beta)) < TINY:
            return new, eta
        beta = new
    raise RuntimeError("irls did not settle")


def reference(ys):
    """The joint estimate (theta, (b0, b1)); or why there is none: "all counts zero", "no finite estimate" (the
    coefficients run off), or "none" (theta's score keeps its sign up to 2^70 at some alternation's means)."""
    if all(y == 0 for y in ys):
        return "all counts zero"
    try:
        return joint(ys)
    except NoFiniteEstimate:
        return "no finite estimate"


def joint(ys):
    xs = [mpf(i) / 10 for i in range(len(ys))]
    mean = sum(ys) / len(ys)
    beta, eta = irls(xs, ys, None, [log(mean)] * len(ys))
    sr = sum((y / exp(e) - 1) ** 2 for y, e in zip(ys, eta))
    theta = theta_at(ys, [exp(e) for e in eta], len(ys) / sr if sr > 0 else HIGH)
    if theta is None:
        return "none"
    for _ in range(2000):
        beta2, eta = irls(xs, ys, theta, eta)
        theta2 = theta_at(ys, [exp(e) for e in eta], theta)
        if theta2 is None:
            return "none"
        moved = abs(theta2 - theta) / theta2
        step = max(abs(p - q) / (abs(p) + 1) for p, q in zip(beta2, beta))
        theta, beta = theta2, beta2
        if moved < mpf(10) ** -35 and step < mpf(10) ** -35:
            return theta, beta
    raise RuntimeError("the alternation did not settle")


def parse(stream):
    inside, rows = False, []
    for line in stream:
        line = line.strip()
        if line == "BEGIN glm-fits":
            inside = True
            continue
        if line == "END glm-fits":
            inside = False
            continue
        if inside and line.startswith("fit "):
            rows.append(line.split())
    return rows


def main():
    rows = parse(sys.stdin)
    print("| case | rows | answer | theta | reference theta | theta distance | coefficient distance | alternations |")
    print("|---|---:|---|---|---|---:|---:|---:|")
    dist, coef, kinds = [], [], {}
    for row in rows:
        case, yhex = row[1], row[2]
        ys = [mpf(from_hex(h)) for h in yhex.split(",")]
        ref = reference(ys)
        if isinstance(ref, str):
            refText, ref = ref, None
        else:
            refText = mp.nstr(ref[0], 17)
        if row[3] == "ok":
            theta = mpf(from_hex(row[4]))
            bs = [mpf(from_hex(h)) for h in row[5].split(",")]
            if ref is None:
                d, c = refText, ""
            else:
                dd = abs(theta - ref[0]) / ref[0]
                cc = max(abs(b - r) / max(abs(r), 1) for b, r in zip(bs, ref[1]))
                dist.append(dd)
                coef.append(cc)
                d, c = mp.nstr(dd, 3), mp.nstr(cc, 3)
            print("| %s | %d | ok | %r | %s | %s | %s | %s |" % (case, len(ys), float(theta), refText, d, c, row[6]))
        else:
            kind = row[3].split(":", 1)[1]
            inside = ref is not None and mpf(2) ** -20 <= ref[0] <= mpf(2) ** 20
            k = kinds.setdefault(kind, [0, [], {}])
            k[0] += 1
            if inside:
                k[1].append("%s (%s)" % (case, refText))
            else:
                key = refText if ref is None else "an estimate outside the bracket"
                k[2][key] = k[2].get(key, 0) + 1
            print("| %s | %d | %s | | %s | | | |" % (case, len(ys), row[3], refText))

    print()
    print("| refusal | count | with an estimate inside [2^-20, 2^20] | the others' reference |")
    print("|---|---:|---|---|")
    for kind, (n, inside, others) in sorted(kinds.items()):
        rest = "; ".join("%s %d" % (k, v) for k, v in sorted(others.items()))
        print("| %s | %d | %s | %s |" % (kind, n, "; ".join(inside) or "none", rest or "-"))

    def q(ds, f):
        return mp.nstr(ds[min(len(ds) - 1, int(f * len(ds)))], 3) if ds else "-"

    dist.sort()
    coef.sort()
    print()
    print("| answers held to an estimate | theta median | theta p90 | theta p99 | theta largest | coefficient median | coefficient largest |")
    print("|---:|---:|---:|---:|---:|---:|---:|")
    print("| %d | %s | %s | %s | %s | %s | %s |" % (len(dist), q(dist, .5), q(dist, .9), q(dist, .99), q(dist, 1), q(coef, .5), q(coef, 1)))


if __name__ == "__main__":
    main()
