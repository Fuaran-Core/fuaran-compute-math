# Security Policy

## Supported versions

Fuaran.Compute.Math is pre-1.0. Security fixes are applied to the latest released `0.x` version on
the `main` branch. Older pre-releases are not maintained.

## Reporting a vulnerability

Please report suspected vulnerabilities privately — do **not** open a public issue.

- **Preferred:** GitHub's private vulnerability reporting (the repository's **Security** tab →
  **Report a vulnerability**).
- **Or email:** andrew@fuaran.com — include a description, the affected version, and steps
  to reproduce.

We aim to acknowledge a report within five business days and to agree a disclosure timeline with
you. Please allow a reasonable window to ship a fix before any public disclosure.

## Scope — what is and isn't a vulnerability

The packages here are **libraries of pure functions** with no I/O, no network, no process model and
no ambient authority (FSharp.Core-only, plus two Fuaran.Core substrate packages). Their threat
surface is correspondingly narrow. Two documented, by-design properties are **not** vulnerabilities:

- **Accuracy is a measurement, not a theorem.** Each function's accuracy is stated by range against a
  fifty-digit reference; an answer outside a range the record does not cover is not a defect of the
  pinned contract, which is that every host answers the same bits.
- **Cost is bounded by the input, not by a budget the library imposes.** A factorization of a very
  large matrix, or an iteration given a cap of very many steps, costs what it costs; a host that
  evaluates untrusted input bounds it itself.

Genuine issues we want to hear about include: a public function that throws where its documentation
promises a typed error, a decode path that admits a malformed matrix or accumulator as
valid, an answer that differs between .NET and Fable for the same input, or a law family that is
itself unsound.
