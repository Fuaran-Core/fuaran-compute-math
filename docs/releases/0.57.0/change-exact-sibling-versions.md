### `Regression`, `Probability` and `Numbers` ask for exactly their own `LinearAlgebra` (`D1000012.2`) — packaging

**What changed.** The three packages ask for exactly the version of `Fuaran.Compute.LinearAlgebra` they were released
with (`[0.57.0]`), where they asked for that version or later. No public member, answer or card moves, and every other
dependency between the packages is as it was.

**Why.** They call internal functions of `LinearAlgebra`, which may change in any release. An older `Regression` beside
a newer `LinearAlgebra` could have failed at run time with a missing method, and nothing warned of it.

**What a consumer must do.** Raise the four together, by one version property. Two of the three from different releases
are refused at restore (NU1107). A `LinearAlgebra` raised on its own, by a direct reference, restores with the warning
NU1608: treat it as an error.
