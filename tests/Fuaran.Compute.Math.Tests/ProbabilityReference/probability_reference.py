"""The fifty-digit reference for Fuaran.Compute.Probability (compute#2, D1000002.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 50`. Install it
into a virtual environment (`python -m venv venv`, then `venv/Scripts/python -m pip install mpmath==1.4.1`);
nothing here is installed into the system Python and the environment is never committed.

It reads the committed law vectors, `conformance/laws/probability-laws.json`, and for every elimination
vector the package answered (`Chain.stationary`, `Chain.passageTimes`, `Chain.absorption`) it forms the
true answer of the vector's own table at fifty digits and rounds it once to the nearest double.

The chain a table states. A probability is the double the table carries, read exactly. A state's chance of
staying is one less the sum of its moves out, formed at fifty digits: the package's eliminations read the
moves out of a state and never its stay (D1000002.1 item 4), so the reference answers the chain those
moves define. A table whose rows sum to one within `n * 2^-52` defines the same chain to that bound either
way.

  Long-run shares: on the chain's one closed class, the balance equations `pi Q = 0` with the shares
  summing to one, solved by LU at fifty digits; a transient state's share is zero.
  Passage times to `t`: `(I - P) m = 1` over the states other than `t`, the diagonal of `I - P` the
  moves out; at `t`, one plus the moves out of `t` weighted by the times.
  Absorption: `N = (I - Q)^-1` over the transient states, `N R` and `N 1`.

  python probability_reference.py <probability-laws.json>
      Prints, for each answer, the id, the field, the reference doubles in hex, and the largest distance of
      the package's answer from them in units in the last place; then the F# table
      `ProbabilityTests.references` is made from.
"""

import json
import struct
import sys

from mpmath import mp, mpf, matrix, lu_solve

mp.dps = 50


def of_hex(h):
    return struct.unpack(">d", bytes.fromhex(h))[0]


def to_hex(x):
    return struct.pack(">d", x).hex()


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
    out = [sum(p[i][j] for j in range(n) if j != i) for i in range(n)]
    for i in range(n):
        p[i][i] = 1 - out[i]
    return states, p, out


def reach(p, n):
    r = [[i == j or p[i][j] > 0 for j in range(n)] for i in range(n)]
    for k in range(n):
        for i in range(n):
            if r[i][k]:
                for j in range(n):
                    if r[k][j]:
                        r[i][j] = True
    return r


def stationary(p, n):
    r = reach(p, n)
    closed = [i for i in range(n) if all(r[j][i] for j in range(n) if r[i][j])]
    k = len(closed)
    a = matrix(k, k)
    b = matrix(k, 1)
    for row in range(k - 1):
        j = closed[row]
        for col, i in enumerate(closed):
            a[row, col] = p[i][j] if i != j else -sum(p[j][x] for x in range(n) if x != j)
    for col in range(k):
        a[k - 1, col] = 1
    b[k - 1] = 1
    x = lu_solve(a, b)
    shares = [mpf(0)] * n
    for col, i in enumerate(closed):
        shares[i] = x[col]
    return shares


def passage(p, out, n, t):
    others = [i for i in range(n) if i != t]
    k = len(others)
    a = matrix(k, k)
    b = matrix(k, 1)
    for r_, i in enumerate(others):
        b[r_] = 1
        for c_, j in enumerate(others):
            a[r_, c_] = out[i] if i == j else -p[i][j]
    m = lu_solve(a, b) if k > 0 else []
    times = [mpf(0)] * n
    for r_, i in enumerate(others):
        times[i] = m[r_]
    times[t] = 1 + sum(p[t][j] * times[j] for j in others)
    return times


def absorption(p, out, n):
    absorbing = [i for i in range(n) if out[i] == 0]
    transient = [i for i in range(n) if out[i] != 0]
    k = len(transient)
    a = matrix(k, k)
    for r_, i in enumerate(transient):
        for c_, j in enumerate(transient):
            a[r_, c_] = out[i] if i == j else -p[i][j]
    visits = []
    for c_ in range(k):
        e = matrix(k, 1)
        e[c_] = 1
        visits.append(lu_solve(a, e))
    nmat = [[visits[c_][r_] for c_ in range(k)] for r_ in range(k)]
    probs = [[sum(nmat[r_][x] * p[transient[x]][j] for x in range(k)) for j in absorbing] for r_ in range(k)]
    steps = [sum(nmat[r_]) for r_ in range(k)]
    return (
        [v for row in nmat for v in row],
        [v for row in probs for v in row],
        steps,
    )


def main(path):
    with open(path, encoding="utf-8") as f:
        doc = json.load(f)
    rows = []
    for v in doc["vectors"]:
        exp = v["expected"]
        if exp.get("verdict") != "ok":
            continue
        if v["op"] not in ("Chain.stationary", "Chain.passageTimes", "Chain.absorption"):
            continue
        states, p, out = chain(v["input"])
        n = len(states)
        if v["op"] == "Chain.stationary":
            fields = [("shares", stationary(p, n), exp["shares"])]
        elif v["op"] == "Chain.passageTimes":
            t = states.index(v["input"]["target"])
            fields = [("times", passage(p, out, n, t), exp["times"])]
        elif v["op"] == "Chain.absorption":
            visits, probs, steps = absorption(p, out, n)
            flat = lambda m: [h for row in m for h in row]
            fields = [
                ("expectedVisits", visits, flat(exp["expectedVisits"])),
                ("probabilities", probs, flat(exp["probabilities"])),
                ("expectedSteps", steps, exp["expectedSteps"]),
            ]
        else:
            continue
        for name, ref, answered in fields:
            ref_d = [float(x) for x in ref]
            got = [of_hex(h) for h in answered]
            worst = max(ulps(a, r) if r != 0 else (0 if a == 0 else 1 << 62) for a, r in zip(got, ref_d))
            rows.append((v["id"], name, ref_d, worst))
            print("%-40s %-15s worst %4d ulps  %s" % (v["id"], name, worst, " ".join(to_hex(x) for x in ref_d)))
    print()
    for vid, name, ref_d, _ in rows:
        print('      "%s", "%s", [ %s ]' % (vid, name, "; ".join(repr(x) for x in ref_d)))


if __name__ == "__main__":
    main(sys.argv[1])
