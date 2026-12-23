## 0.58.1 — released 2026-12-23 as `v0.58.1`

The slot opened by Phase 18, the first change after `v0.58.0`. A negative binomial fit at large counts now answers
where it was refused by chance ([`D1000018.1`](../../decisions/D1000018.1.md)). A fit of any family now stops only near
its estimate, so an answer that was far from it is refused or corrected
([`D1000022.1`](../../decisions/D1000022.1.md)). No public member of `0.58.0` is removed or changed, and no law vector
moves. The text of three cards does: `GlmControl.create` now says what the tolerance means, and `Glm.fit` and
`Glm.nullDeviance` name a higher cap as the remedy for a fit that does not settle
([`D1000024.1`](../../decisions/D1000024.1.md)).
