"""The high-precision reference for the negative binomial's count sums.

Standard library only: `decimal` at 110 significant digits and `fractions` for the Bernoulli numbers. Run under
CPython 3.

For a whole count `y` and a theta `t`, the three sums `Glm` reads are

    S1 = psi(t + y) - psi(t)               = sum_{k<y} 1/(t + k)
    S2 = psi'(t) - psi'(t + y)             = sum_{k<y} 1/(t + k)^2
    L  = lnGamma(t + y) - lnGamma(t)       = sum_{k<y} ln(t + k)

Each function here is evaluated on its own at each argument, never as a difference of series: its argument
is raised to 100 or more by the recurrence (psi(z) = psi(z + 1) - 1/z, and alike), and the function is
then its asymptotic series to sixty Bernoulli terms, whose truncation at 100 is below 1e-130. The two values
are then subtracted at 110 digits. The worst cancellation over the measured range is in S1 at t = 2^20 and
y = 2^12, about four digits, so the reference is good to far beyond a double. `selftest` checks it against
the finite sums themselves, summed exactly at 110 digits.

    dotnet run --project tests/Fuaran.Compute.Math.Tests -- --count-sums-cases closed > closed.txt
    python count_sums_reference.py check < closed.txt

    dotnet run --project tests/Fuaran.Compute.Math.Tests -- --count-sums-cases finite > finite.txt
    python count_sums_reference.py bands < finite.txt

    python count_sums_reference.py references < cases.txt     # reads `<t> <y>`, writes `<t> <y> <S1> <S2> <L>`
    python count_sums_reference.py selftest

Each input line is `<t> <y> <S1> <S2> <L>`, each an IEEE-754 binary64 bit pattern as sixteen lowercase hex
digits. `check` prints, per sum, how many lines, the largest and the 99.9th-percentile relative distance
from the reference in units of 2^-53, and the five worst lines; and the lines where the reference passes the
largest float, which the answer must give as infinity. `bands` prints the largest relative distance per
sum and per binade of the count.
"""
import math
import struct
import sys
from decimal import Decimal as D, getcontext
from fractions import Fraction

getcontext().prec = 110

SHIFT = 100
TERMS = 60
U = D(2) ** -53
MAX = D(sys.float_info.max)


def from_hex(h):
    return struct.unpack(">d", bytes.fromhex(h))[0]


def to_hex(x):
    return struct.pack(">d", x).hex()


def bernoulli(n):
    """B_0 .. B_n by the Akiyama-Tanigawa algorithm, exactly."""
    out = []
    a = [Fraction(0)] * (n + 1)
    for m in range(n + 1):
        a[m] = Fraction(1, m + 1)
        for j in range(m, 0, -1):
            a[j - 1] = j * (a[j - 1] - a[j])
        out.append(a[0])
    return out


B = bernoulli(2 * TERMS)
PSI = [D(B[2 * k].numerator) / D(B[2 * k].denominator * 2 * k) for k in range(1, TERMS + 1)]
TRI = [D(B[2 * k].numerator) / D(B[2 * k].denominator) for k in range(1, TERMS + 1)]
LNG = [D(B[2 * k].numerator) / D(B[2 * k].denominator * 2 * k * (2 * k - 1)) for k in range(1, TERMS + 1)]


def raised(z):
    n = 0
    while z + n < SHIFT:
        n += 1
    return n, z + n


def psi(z):
    n, w = raised(z)
    acc = -sum((1 / (z + k) for k in range(n)), D(0))
    z2 = 1 / (w * w)
    p = z2
    s = D(0)
    for c in PSI:
        s += c * p
        p *= z2
    return acc + w.ln() - 1 / (2 * w) - s


def trigamma(z):
    n, w = raised(z)
    acc = sum((1 / ((z + k) * (z + k)) for k in range(n)), D(0))
    z2 = 1 / (w * w)
    p = z2 / w
    s = D(0)
    for c in TRI:
        s += c * p
        p *= z2
    return acc + 1 / w + 1 / (2 * w * w) + s


def gamma_ln(z):
    """ln Gamma(z) less the constant ln(2 pi)/2, which every difference cancels."""
    n, w = raised(z)
    prod = D(1)
    for k in range(n):
        prod *= z + k
    z2 = 1 / (w * w)
    p = 1 / w
    s = D(0)
    for c in LNG:
        s += c * p
        p *= z2
    return (w - D("0.5")) * w.ln() - w + s - prod.ln()


_at_theta = {}


def sums(t, y):
    """S1, S2, L at the exact values of the doubles t and y."""
    if t not in _at_theta:
        dt = D(t)
        _at_theta[t] = (psi(dt), trigamma(dt), gamma_ln(dt))
    p0, t0, l0 = _at_theta[t]
    b = D(t) + D(y)
    return psi(b) - p0, t0 - trigamma(b), gamma_ln(b) - l0


def distance(answer, reference):
    """The relative distance in units of 2^-53, or None where the reference passes the largest float."""
    if abs(reference) > MAX:
        return None
    if math.isinf(answer) or math.isnan(answer):
        return D("Infinity")
    if reference == 0:
        return D(0) if answer == 0 else D("Infinity")
    return abs(D(answer) - reference) / abs(reference) / U


def read():
    for line in sys.stdin:
        parts = line.split()
        if len(parts) == 5:
            yield tuple(from_hex(h) for h in parts)


def measure(row):
    t, y, s1, s2, l = row
    refs = sums(t, y)
    return t, y, [distance(a, r) for a, r in zip((s1, s2, l), refs)], [(a, r) for a, r in zip((s1, s2, l), refs)]


NAMES = ["psi(t+y)-psi(t)", "psi'(t)-psi'(t+y)", "lnGamma(t+y)-lnGamma(t)"]


def check():
    rows = [measure(r) for r in read()]
    for i, name in enumerate(NAMES):
        scored = [(d[i], t, y) for t, y, d, _ in rows if d[i] is not None]
        over = [(t, y, pr[i][0]) for t, y, d, pr in rows if d[i] is None]
        scored.sort(key=lambda e: e[0], reverse=True)
        n = len(scored)
        p999 = scored[n // 1000][0] if n else 0
        print(f"{name}: {n} lines, largest {float(scored[0][0]):.3f} u, 99.9th percentile {float(p999):.3f} u")
        for d, t, y in scored[:5]:
            print(f"    {float(d):.3f} u at t = {t!r}, y = {y!r}")
        if over:
            finite = [e for e in over if not math.isinf(e[2])]
            print(f"    {len(over)} lines past the largest float, {len(finite)} of them answered finite")
            for t, y, a in finite[:5]:
                print(f"        finite {a!r} at t = {t!r}, y = {y!r}")


def bands():
    rows = [measure(r) for r in read()]
    worst = {}
    for t, y, d, _ in rows:
        band = int(math.floor(math.log2(y))) if y >= 1 else -1
        cur = worst.setdefault(band, [D(0)] * 3)
        for i in range(3):
            if d[i] is not None and d[i] > cur[i]:
                cur[i] = d[i]
    print("binade  " + "  ".join(NAMES))
    for band in sorted(worst):
        print(f"2^{band:<5} " + "  ".join(f"{float(v):10.3f}" for v in worst[band]))


def references():
    for line in sys.stdin:
        if not line.split():
            continue
        t, y = (from_hex(h) for h in line.split()[:2])
        refs = sums(t, y)
        out = [to_hex(float(r)) if abs(r) <= MAX else to_hex(math.inf) for r in refs]
        print(" ".join([to_hex(t), to_hex(y)] + out))


def selftest():
    worst = D(0)
    for t in [2.0 ** -20, 0.37, 1.0, 15.5, 16.0, 1000.25, 2.0 ** 20]:
        for y in [1, 2, 17, 100, 4096, 5000]:
            dt = D(t)
            s1 = sum((1 / (dt + k) for k in range(y)), D(0))
            s2 = sum((1 / ((dt + k) * (dt + k)) for k in range(y)), D(0))
            prod = D(1)
            for k in range(y):
                prod *= dt + k
            exact = (s1, s2, prod.ln())
            for e, r in zip(exact, sums(t, float(y))):
                worst = max(worst, abs(e - r) / max(abs(e), D(1)))
    print(f"selftest: the largest relative distance from the exact finite sums is {float(worst):.3e}")
    if worst > D("1e-90"):
        sys.exit(1)


if __name__ == "__main__":
    mode = sys.argv[1] if len(sys.argv) > 1 else "check"
    {"check": check, "bands": bands, "references": references, "selftest": selftest}[mode]()
