"""The fifty-digit reference for the semi-Markov and renewal answers of Fuaran.Compute.Probability
(compute#3, D1000003.1).

Source: mpmath 1.4.1 (https://mpmath.org, BSD-3-Clause), run under CPython 3 at `mp.dps = 50`, in the same
virtual environment as `probability_reference.py` beside it (`python -m venv venv`, then
`venv/Scripts/python -m pip install mpmath==1.4.1`); nothing is installed into the system Python and the
environment is never committed.

It reads the committed law vectors, `conformance/laws/probability-laws.json`, and for every semi-Markov and
renewal vector the package answered forms the true answer of the vector's own input at fifty digits and
rounds it once to the nearest double.

The process a vector states. A probability is the double the vector carries, read exactly; the chain is
the one `probability_reference.chain` reads (a state's stay is one less its moves out). A listed stay's
probabilities are its doubles; a geometric stay leaving with chance `l` (the double, read exactly) has
probability `l (1 - l)^(k - 1)` of `k` periods and mean `1 / l`, both at fifty digits.

  SemiMarkov.stationary: the chain's long-run shares times each state's mean stay, over their total.
  SemiMarkov.sharesOverTime: the Markov renewal recursion at fifty digits: stays begun at period zero
  with the start shares; at each later period the stays ending, `sum_s e_i(s) h_i(t - s)`, moved by the
  chain; the share of a state at `t` is `sum_s e_i(s) S_i(t - s)`, `S_i(k)` the chance of a stay lasting
  more than `k` periods.
  Renewal.expectedEvents: Fresh, the running sum of the renewal density `u(t) = sum_s u(s) h(t - s)`,
  `u(0) = 1`; Steady, `t / mean`.
  Renewal.timeToNext: Fresh, the stay; Steady, `S(k - 1) / mean` at `k >= 1`, zero at zero.

  python semi_markov_reference.py <probability-laws.json>
      Prints, for each answer, the id, the field, and the largest distance of the package's answer from
      the reference in units in the last place (and, where the reference is zero, the package's absolute
      value); then the F# table `ProbabilityTests.semiMarkovReferences` is made from.
"""

import json
import sys

from mpmath import mp, mpf

import probability_reference as pr

mp.dps = 50


def stay(d, count):
    """The probabilities of a stay of 0 .. count - 1 periods, their survival and the mean."""
    if "leave" in d:
        l = mpf(pr.of_hex(d["leave"]))
        h = [mpf(0)] + [l * (1 - l) ** (k - 1) for k in range(1, count)]
        s = [(1 - l) ** k for k in range(count)]
        return h, s, 1 / l
    q = [mpf(pr.of_hex(x)) for x in d["periods"]]
    h = [q[k] if k < len(q) else mpf(0) for k in range(count)]
    s = [sum(q[k + 1 :]) if k < len(q) else mpf(0) for k in range(count)]
    mean = sum(k * q[k] for k in range(len(q)))
    return h, s, mean


def stationary(inp):
    states, p, _ = pr.chain(inp)
    n = len(states)
    visits = pr.stationary(p, n)
    means = [stay(d, 1)[2] for d in inp["stays"]]
    w = [visits[i] * means[i] for i in range(n)]
    total = sum(w)
    return [x / total for x in w]


def shares_over_time(inp):
    states, p, _ = pr.chain(inp)
    n = len(states)
    periods = inp["periods"]
    count = periods + 1
    hs = [stay(d, count) for d in inp["stays"]]
    e = [[mpf(0)] * count for _ in range(n)]
    for i in range(n):
        e[i][0] = mpf(pr.of_hex(inp["start"][i]))
    for t in range(1, count):
        out = [sum(e[i][s] * hs[i][0][t - s] for s in range(t + 1)) for i in range(n)]
        for j in range(n):
            e[j][t] = sum(out[i] * p[i][j] for i in range(n))
    return [[sum(e[i][s] * hs[i][1][t - s] for s in range(t + 1)) for i in range(n)] for t in range(count)]


def expected_events(inp):
    periods = inp["periods"]
    count = periods + 1
    h, _, mean = stay(inp["stay"], count)
    if inp["start"] == "Steady":
        return [mpf(t) / mean for t in range(count)]
    u = [mpf(1)] + [mpf(0)] * periods
    for t in range(1, count):
        u[t] = sum(u[s] * h[t - s] for s in range(t))
    run, acc = [], mpf(0)
    for t in range(count):
        if t > 0:
            acc += u[t]
        run.append(acc)
    return run


def time_to_next(inp):
    count = inp["periods"] + 1
    h, s, mean = stay(inp["stay"], count)
    if inp["start"] == "Fresh":
        return h
    return [mpf(0)] + [s[k - 1] / mean for k in range(1, count)]


def main(path):
    with open(path, encoding="utf-8") as f:
        doc = json.load(f)
    rows = []
    for v in doc["vectors"]:
        exp = v["expected"]
        if exp.get("verdict") != "ok":
            continue
        op = v["op"]
        if op == "SemiMarkov.stationary":
            name, ref, answered = "shares", stationary(v["input"]), exp["shares"]
        elif op == "SemiMarkov.sharesOverTime":
            ref = [x for row in shares_over_time(v["input"]) for x in row]
            name, answered = "shares", [h for row in exp["shares"] for h in row]
        elif op == "Renewal.expectedEvents":
            name, ref, answered = "expected", expected_events(v["input"]), exp["expected"]
        elif op == "Renewal.timeToNext":
            name, ref, answered = "probabilities", time_to_next(v["input"]), exp["probabilities"]
        else:
            continue
        ref_d = [float(x) for x in ref]
        got = [pr.of_hex(h) for h in answered]
        worst = max(pr.ulps(a, r) if r != 0 else 0 for a, r in zip(got, ref_d))
        at_zero = max([abs(a) for a, r in zip(got, ref_d) if r == 0] or [0.0])
        rows.append((v["id"], name, worst, at_zero))
        print("%-48s %-14s worst %4d ulps  at zero %.3g" % (v["id"], name, worst, at_zero))
    print()
    for vid, name, worst, at_zero in rows:
        print('      "%s", "%s", %d, %r' % (vid, name, worst, at_zero))


if __name__ == "__main__":
    main(sys.argv[1])
