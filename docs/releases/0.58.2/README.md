## 0.58.2 — released 2026-12-24 as `v0.58.2`

The slot opened by Phase 26, the first change after `v0.58.1`. A fit of a generalised linear model no longer depends on
the units of its response: at very large and very small scales it answers right, or is refused by name
([`D1000026.1`](../../decisions/D1000026.1.md)). No public member of `0.58.1` is removed or changed, and no law vector
moves. The text of five cards does: `Glm.fit` states its range and its limits, `Glm.nullDeviance` shares its refusals, and
the three of standard errors say when one is none.
