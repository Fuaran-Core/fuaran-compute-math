### The triangular solves read through the unchecked kernel accessor — performance, no public-surface move

**What changed.** `UpperTriangular.solveUpper` and `UpperTriangular.solveUpperT` (and the zero-diagonal and
`ofMatrix` scans beside them) read and write their arrays through the kernel accessor the rotation loops already use,
so under JavaScript they no longer pay Fable's checked index on every element; `solveUpper`'s descending loop is a
`while`, because Fable compiles a stepped range to an enumerator. The operations and their order are unchanged, so
every answer keeps its bits on both hosts and no law vector moved. A 200 × 200 solve under node went from about
0.14 ms to about 0.025 ms (`solveUpper`) and from about 0.15 ms to about 0.03 ms (`solveUpperT`).
