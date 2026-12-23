### The cards of `Glm.fit` and `Glm.nullDeviance` name the remedy that works (Phase 24, `D1000024.1`) — fix, no public-surface move

**What changed.** For a fit refused `NotConverged` both cards said "raise the cap or loosen the tolerance". Since Phase 22 a fit
stops only near its estimate, and a looser tolerance does not bring it nearer. They now say "raise the cap; the refusal
names the iteration it reached". The four solver cards that offer a looser tolerance are right to, and keep their text.

**What moves.** That sentence, on those two cards of `conformance/cards/compute-math-cards.json`, and so the two cards' hashes. Their
versions and definition hashes stand. No fit, signature or law vector moves.

**The wire record** `api/wire/Fuaran.Compute.Describe.txt` now holds the published card in it by its shape: members, names,
discriminators, numbers and flags, and not its sentences. Its class since `v0.58.0` is `unchanged`. A member of a card that is
renamed, removed or added still fails the gate.
