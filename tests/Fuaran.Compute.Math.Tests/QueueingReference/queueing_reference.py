"""The fifty-digit reference for Fuaran.Compute.Queueing (compute#4, D1000004.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 50`. Install it
into a virtual environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`);
nothing here is installed into the system Python and the environment is never committed.

It reads the committed law vectors, `conformance/laws/queueing-laws.json`, and for every vector the package
answered it forms the true answer of the vector's own input at fifty digits, the model's, not the package's
intermediate doubles, and rounds it once to the nearest double.

  The chain a table states: a probability is the double the table carries, read exactly; a state's chance of
  staying is one less the sum of its moves out, formed at fifty digits, as compute#2's elimination reads it.
  One state: the Poisson at the rate times the mean stay, the product formed at fifty digits.
  An open network: the arrival rates solve `lambda = gamma + lambda P` over the states that are not ways out,
  by LU at fifty digits, each diagonal of `I - P` the sum of the state's moves out (never one less its stay,
  which loses a chance of leaving below 10^-50); a way out's rate is its external rate plus the moves into it.
  A closed network: the visit ratios solve the balance equations of the one closed class, the shares are
  the ratios times the mean stays over their total, and a state's number is the binomial over the
  population with its share, the complement of the share formed as the sum of the other shares.
  A distribution function is the sum of the masses at fifty digits, each from the last by the ratio of
  consecutive masses, from the point down to zero below the mean and as one less the upper tail above it,
  until a mass falls below 10^-60 of the sum past the mode; so a Poisson mean of 2^26 and a population of a
  million are summed exactly where mpmath's incomplete gamma and beta series do not converge.
  An occupancy: the multinomial mass, `ln K! - sum ln k_i! + sum k_i ln s_i` at fifty digits.
  A distribution's mass is formed from its logarithm, and its quantile is the smallest count whose
  distribution function at fifty digits reaches the probability.

  python queueing_reference.py <queueing-laws.json>
      Prints, for each answer, the id, the path and the largest distance of the package's answer from the
      reference in units in the last place (a quantile: in counts); then the F# table
      `QueueingTests.references` is made from.
"""

import json
import struct
import sys

from mpmath import mp, mpf, matrix, lu_solve, exp, log, loggamma

mp.dps = 50


def of_hex(h):
    if h == "nan":
        return float("nan")
    return struct.unpack(">d", bytes.fromhex(h))[0]


def ulps(a, b):
    ia = struct.unpack(">q", struct.pack(">d", a))[0]
    ib = struct.unpack(">q", struct.pack(">d", b))[0]
    return abs(ia - ib)


def chain(inp):
    states = inp["states"]
    index = {s: i for i, s in enumerate(states)}
    n = len(states)
    p = [[mpf(0)] * n for _ in range(n)]
    for m in inp["moves"]:
        i, j = index[m["from"]], index[m["to"]]
        if i != j:
            p[i][j] = mpf(of_hex(m["probability"]))
    for i in range(n):
        p[i][i] = 1 - sum(p[i][j] for j in range(n) if j != i)
    return states, p


def tail_sum(first, k, up, step, mode):
    """The masses from `k` on, upward or downward, each the last times `step(j)`, summed until, past the
    mode, a mass is below 10^-60 of the sum, or the support ends (`step` answers None)."""
    total = term = first
    j = k
    while True:
        r = step(j)
        if r is None:
            return total
        term *= r
        j = j + 1 if up else j - 1
        total += term
        past = j > mode if up else j < mode
        if past and term < total * mpf(10) ** -60:
            return total


def moves_out(p, i):
    return sum(p[i][j] for j in range(len(p)) if j != i)


def floats(xs):
    return [mpf(of_hex(x)) for x in xs]


# ---- distributions ------------------------------------------------------------------------------------


class Poisson:
    def __init__(self, rate):
        self.rate = rate

    def mean(self):
        return self.rate

    def logpmf(self, k):
        if self.rate == 0:
            return mpf(0) if k == 0 else -mp.inf
        return k * log(self.rate) - self.rate - loggamma(k + 1)

    def cdf(self, k):
        if self.rate == 0 or k < 0:
            return mpf(1) if k >= 0 else mpf(0)
        lam = self.rate
        top = exp(self.logpmf(k))
        if k <= lam:
            # The masses at k, k - 1, ..., 0, summed down.
            return tail_sum(top, k, False, lambda j: (j / lam) if j > 0 else None, lam)
        # One less the masses at k + 1, k + 2, ..., summed up.
        first = exp(self.logpmf(k + 1))
        return 1 - tail_sum(first, k + 1, True, lambda j: lam / (j + 1), lam)


class Binomial:
    def __init__(self, n, p, q):
        self.n, self.p, self.q = n, p, q

    def mean(self):
        return self.n * self.p

    def logpmf(self, k):
        if k < 0 or k > self.n:
            return -mp.inf
        if self.p == 0:
            return mpf(0) if k == 0 else -mp.inf
        if self.q == 0:
            return mpf(0) if k == self.n else -mp.inf
        return (
            loggamma(self.n + 1) - loggamma(k + 1) - loggamma(self.n - k + 1)
            + k * log(self.p) + (self.n - k) * log(self.q)
        )

    def cdf(self, k):
        if k < 0:
            return mpf(0)
        if k >= self.n or self.p == 0:
            return mpf(1)
        if self.q == 0:
            return mpf(0)
        n, p, q = self.n, self.p, self.q
        if k <= n * p:
            top = exp(self.logpmf(k))
            return tail_sum(top, k, False, lambda j: (j / (n - j + 1) * q / p) if j > 0 else None, n * p)
        first = exp(self.logpmf(k + 1))
        return 1 - tail_sum(
            first, k + 1, True, lambda j: ((n - j) / (j + 1) * p / q) if j < n else None, n * p)


def quantile_distance(d, prob, answered):
    """How many counts the package's quantile is from the smallest k with cdf(k) >= prob."""
    k = int(answered)
    c = d.cdf(k)
    if c < prob:
        while c < prob:
            k += 1
            c += exp(d.logpmf(k))
        return k - int(answered)
    while k > 0 and c - exp(d.logpmf(k)) >= prob:
        c -= exp(d.logpmf(k))
        k -= 1
    return int(answered) - k


QUANTILE_PROBABILITIES = [mpf("0.025"), mpf("0.5"), mpf("0.975")]

rows = []  # (id, path, answered doubles, reference doubles, distance)


def record(vid, path, answered, reference):
    ans = [of_hex(a) for a in answered]
    ref = [float(r) for r in reference]
    dist = max([0 if a == r else ulps(a, r) for a, r in zip(ans, ref)] or [0])
    rows.append((vid, path, ans, ref, dist))


def check_distribution(vid, path, cell, d):
    record(vid, path + ".mean", [cell["mean"]], [d.mean()])
    k = cell["at"]
    record(vid, path + ".pmf", [cell["pmf"]], [exp(d.logpmf(k))])
    record(vid, path + ".cdf", [cell["cdf"]], [d.cdf(k)])
    worst = 0
    for prob, q in zip(QUANTILE_PROBABILITIES, cell["quantiles"]):
        worst = max(worst, quantile_distance(d, prob, of_hex(q)))
    rows.append((vid, path + ".quantiles", None, None, worst))


def open_network(inp):
    states, p = chain(inp)
    n = len(states)
    gamma = floats(inp["arrivals"])
    stays = floats(inp["meanStays"])
    # A way out: no move out and a mean stay of zero.
    exits = [i for i in range(n) if p[i][i] == 1 and stays[i] == 0]
    kept = [i for i in range(n) if i not in exits]
    m = len(kept)
    a = matrix(m, m)
    for x, i in enumerate(kept):
        for y, j in enumerate(kept):
            # The diagonal of I - P is the sum of the moves out, never one less the stay: a chance of leaving
            # far below 10^-50 would vanish from `1 - (1 - l)` even at fifty digits.
            a[y, x] = moves_out(p, i) if x == y else -p[i][j]
    lam_kept = lu_solve(a, matrix([gamma[i] for i in kept])) if m else []
    lam = [mpf(0)] * n
    for x, i in enumerate(kept):
        lam[i] = lam_kept[x]
    for e in exits:
        lam[e] = gamma[e] + sum(lam[i] * p[i][e] for i in kept)
    return kept, exits, lam, stays


def closed_shares(inp):
    states, p = chain(inp)
    n = len(states)
    # The balance equations of the whole chain with the shares summing to one (one closed class).
    a = matrix(n, n)
    for j in range(n):
        for i in range(n):
            a[j, i] = -moves_out(p, i) if i == j else p[i][j]
    for i in range(n):
        a[n - 1, i] = 1
    b = matrix([0] * (n - 1) + [1])
    v = lu_solve(a, b)
    stays = floats(inp["meanStays"])
    w = [v[i] * stays[i] for i in range(n)]
    total = sum(w)
    return [x / total for x in w]


def main(path):
    doc = json.load(open(path, encoding="utf-8"))
    for vec in doc["vectors"]:
        print(vec["id"], file=sys.stderr, flush=True)
        vid, op, inp, exp_ = vec["id"], vec["op"], vec["input"], vec["expected"]
        if exp_["verdict"] != "ok":
            continue
        if op == "InfiniteServer.numberPresent":
            mean = mpf(of_hex(inp["rate"])) * mpf(of_hex(inp["meanStay"]))
            check_distribution(vid, "present", exp_["present"], Poisson(mean))
        elif op == "OpenNetwork.ofChain":
            kept, exits, lam, stays = open_network(inp)
            record(vid, "arrivalRates", exp_["arrivalRates"], [lam[i] for i in kept])
            record(vid, "departures", exp_["departures"], [lam[e] for e in exits])
            for x, i in enumerate(kept):
                check_distribution(vid, "present.%d" % x, exp_["present"][x], Poisson(lam[i] * stays[i]))
        elif op == "ClosedNetwork.ofChain":
            shares = closed_shares(inp)
            record(vid, "shares", exp_["shares"], shares)
            for i, s in enumerate(shares):
                q = sum(shares[j] for j in range(len(shares)) if j != i)
                check_distribution(vid, "present.%d" % i, exp_["present"][i], Binomial(inp["population"], s, q))
        elif op == "ClosedNetwork.probability":
            shares = closed_shares(inp)
            k = inp["occupancy"]
            population = inp["population"]
            if len(k) != len(shares) or any(c < 0 for c in k) or sum(k) != population:
                logp = -mp.inf
            else:
                logp = loggamma(population + 1) - sum(loggamma(c + 1) for c in k)
                for c, s in zip(k, shares):
                    if c > 0:
                        logp += c * log(s)
            if logp == -mp.inf:
                record(vid, "probability", [exp_["probability"]], [mpf(0)])
            else:
                record(vid, "probability", [exp_["probability"]], [exp(logp)])
                record(vid, "logProbability", [exp_["logProbability"]], [logp])

    print("%-48s %-24s %s" % ("vector", "answer", "distance"))
    for vid, p, _, _, dist in rows:
        print("%-48s %-24s %d" % (vid, p, dist))

    print()
    print("let private references: (string * string * float list) list =")
    first = True
    for vid, p, ans, ref, _ in rows:
        if ref is None:
            continue
        lead = "    [ " if first else "      "
        first = False
        print('%s"%s", "%s", [ %s ]' % (lead, vid, p, "; ".join(fs(r) for r in ref)))
    print("    ]")


def fs(x):
    r = repr(x)
    if r == "inf":
        return "infinity"
    if "e" not in r and "." not in r:
        r += ".0"
    return r


if __name__ == "__main__":
    main(sys.argv[1])
