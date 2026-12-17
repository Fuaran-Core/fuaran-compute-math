namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

// ============================================================================
//  compute#6 — the eigenvalues of a general real square matrix
//  (docs/decisions/D1000006.1.md).
//
//  The matrix is first parted into the strongly connected components of its
//  non-zero pattern, and each is solved alone: a finite entry between two
//  components touches no eigenvalue, so none is read after the check that every
//  entry is finite (a NaN or an infinity there is refused, as anywhere).
//
//  The method on a component is DEFINED in 53-digit binary arithmetic, rounding
//  to nearest with ties to even, whose exponent has no bound: an exact balancing
//  by powers of two, the reduction to Hessenberg form by QR's reflections, then
//  the implicit double-shift QR iteration in real arithmetic. Nothing in that
//  arithmetic overflows or underflows, so no split, shift or refusal can come
//  from a value that left a range. Each eigenvalue is rounded to a double once,
//  at the end.
//
//  It is RUN in the doubles wherever the doubles are that arithmetic: at a
//  common exact scale, with every operation watched, and the run thrown away if
//  one result left the range in which a double holds 53 digits. Then, and for a
//  component no common scale holds exactly, the same text runs over values that
//  carry exponents of their own. The two runs answer the same bits.
// ============================================================================

/// Why `Eigenvalues.ofMatrix` refused its input (compute#6, `docs/decisions/D1000006.1.md` item 10). The
/// operation's own type, beside `LinAlgError` and `FactorError` and not a case of either: both are closed
/// unions released in 0.55.0 or drafted before this, and neither has a case for an answer beyond the
/// largest double. Nothing here throws on bad data.
[<RequireQualifiedAccess>]
type EigenError =
    /// The matrix is not square; its shape.
    | NotSquare of dims: Dims
    /// An entry of the matrix is a NaN or an infinity; the first in column-major order, by row and column.
    | NotFinite of row: int * col: int
    /// The iteration ran its cap of iterations without splitting off an eigenvalue; every iteration run,
    /// from the first, on all the eigenvalues together. It is the method's own failure on this matrix, in
    /// arithmetic that cannot overflow or underflow, and never a value that left a range.
    | NotConverged of iterations: int
    /// An eigenvalue the method computed has a real or an imaginary part beyond the largest double, so no
    /// double answers it; the lowest position. Never an intermediate's overflow.
    | Overflow of index: int

/// The eigenvalues of a real square matrix of order `n`, as two vectors of length `n`: eigenvalue `k` is
/// `Real[k] + i · Imaginary[k]`. Built only by `Eigenvalues.ofMatrix` and `Eigenvalues.ofMatrixWithin`.
///
/// The order is the method's own and is pinned. The matrix's rows fall into the strongly connected
/// components of its non-zero pattern; the components come in the order of their lowest rows, and each
/// answers as many adjacent positions as it has rows: its own eigenvalues, position by position down the
/// diagonal of the quasi-triangular form the iteration reaches on its rows and columns taken ascending.
/// A matrix whose pattern is one component (any matrix with no zero entry) is therefore answered in the
/// iteration's order, and a triangular matrix, or one with its rows and columns reordered together,
/// answers its diagonal in order. A complex eigenvalue is always one of a conjugate pair at adjacent
/// positions `k` and `k + 1`:
/// `Imaginary[k] > 0`, `Imaginary[k + 1]` its negation and `Real[k + 1] = Real[k]`, bit for bit. A real
/// eigenvalue has an imaginary part of `+0`. No part is a negative zero, a NaN or an infinity.
[<Sealed>]
type Eigenvalues internal (real: float[], imaginary: float[], iterations: int) =

    let re = Kernels.adopt real
    let im = Kernels.adopt imaginary

    /// The order of the matrix, and the number of eigenvalues.
    member _.Count: int = real.Length

    /// The real parts.
    member _.Real: Vector<float> = re

    /// The imaginary parts.
    member _.Imaginary: Vector<float> = im

    /// The QR iterations run, on all the eigenvalues together.
    member _.Iterations: int = iterations

/// The steps of the run on one component, for the step vectors (`D1000006.1` item 11): its rows, the
/// balancing, the Hessenberg form and every split.
type internal EigenSteps =
    {
        /// The component's rows in the matrix, ascending; the rows and columns below count within them.
        Rows: int[]
        /// The balancing's exponents `d`: the block reduced is `b[i,j] · 2^(d[j] − d[i])`, `b` the component's own.
        Shifts: int[]
        /// The balancing sweeps run, the last, which changed nothing, included.
        Sweeps: int
        /// Whether the answer came from the run over values with exponents of their own.
        Wide: bool
        /// The Hessenberg form of the balanced block, column-major, each entry rounded to a double once.
        Hessenberg: float[]
        /// One triple a split, in the order they happened: the iterations run so far on this component,
        /// the last row of the block split off, and its order (one or two).
        Splits: int[]
    }

/// The components (`D1000006.1` item 3): the strongly connected components of the directed graph with an
/// edge from row `i` to column `j` wherever `a[i,j]` is not zero, `i ≠ j`. Under the reordering that puts
/// each component's rows together the matrix is block triangular, so its eigenvalues are those of the
/// components' own square blocks, and every entry between two components is outside all of them. It
/// reads only whether an entry is zero, so it is the same on every host and at every scale.
module internal Components =

    /// The components of the `n` by `n` matrix at `a[o ..]`, column-major: each its rows ascending, the
    /// components in the order of their lowest rows. The partition does not depend on how it is found;
    /// this is Tarjan's search, kept on arrays so that its depth is not the host's call stack.
    let find (a: float[]) (o: int) (n: int) : int[][] =
        let index = Array.create n -1
        let low = Array.zeroCreate<int> n
        let waiting = Array.zeroCreate<bool> n
        let label = Array.create n -1
        // The vertices reached and not yet given a component, and the path from the root.
        let stack = Array.zeroCreate<int> n
        let path = Array.zeroCreate<int> n
        // The next column to look at from each vertex.
        let next = Array.zeroCreate<int> n
        let mutable held = 0
        let mutable counter = 0
        let mutable found = 0

        for root in 0 .. n - 1 do
            if index[root] < 0 then
                let mutable depth = 1
                path[0] <- root
                index[root] <- counter
                low[root] <- counter
                counter <- counter + 1
                stack[held] <- root
                held <- held + 1
                waiting[root] <- true

                while depth > 0 do
                    let v = path[depth - 1]
                    let mutable w = next[v]
                    let mutable descended = false

                    while w < n && not descended do
                        if w <> v && a[o + w * n + v] <> 0.0 then
                            if index[w] < 0 then
                                next[v] <- w + 1
                                index[w] <- counter
                                low[w] <- counter
                                counter <- counter + 1
                                stack[held] <- w
                                held <- held + 1
                                waiting[w] <- true
                                path[depth] <- w
                                depth <- depth + 1
                                descended <- true
                            elif waiting[w] && index[w] < low[v] then
                                low[v] <- index[w]

                        if not descended then
                            w <- w + 1

                    if not descended then
                        next[v] <- n

                        if low[v] = index[v] then
                            let mutable popping = true

                            while popping do
                                held <- held - 1
                                let x = stack[held]
                                waiting[x] <- false
                                label[x] <- found

                                if x = v then
                                    popping <- false

                            found <- found + 1

                        depth <- depth - 1

                        if depth > 0 then
                            let parent = path[depth - 1]

                            if low[v] < low[parent] then
                                low[parent] <- low[v]

        // In the order of their lowest rows, each ascending.
        let place = Array.create found -1
        let sizes = Array.zeroCreate<int> found
        let mutable count = 0

        for v in 0 .. n - 1 do
            if place[label[v]] < 0 then
                place[label[v]] <- count
                count <- count + 1

            sizes[place[label[v]]] <- sizes[place[label[v]]] + 1

        let parts = Array.init found (fun c -> Array.zeroCreate<int> sizes[c])
        let filled = Array.zeroCreate<int> found

        for v in 0 .. n - 1 do
            let c = place[label[v]]
            parts[c][filled[c]] <- v
            filled[c] <- filled[c] + 1

        parts

/// The balancing (`D1000006.1` item 3): integer exponents `d` with the matrix `a[i,j] · 2^(d[j] − d[i])`
/// better scaled. It reads and moves binary exponents only, so it is exact: the balanced matrix is a
/// similarity of the given one by powers of two, whatever `d` is.
module internal Balancing =

    /// The mark of a zero entry, which has no exponent.
    let none: int = System.Int32.MinValue

    /// The most sweeps run.
    let sweepCap: int = 256

    /// The largest magnitude of an exponent `d[i]`: a step that would pass it is not taken, so every
    /// exponent formed from `d` stays an exact integer on every host.
    let shiftCap: int = 16777216

    /// The binary exponent of each entry of the `n` by `n` matrix at `a[o ..]`, `none` for a zero.
    let exponents (a: float[]) (o: int) (n: int) : int[] =
        Array.init (n * n) (fun k ->
            let x = a[o + k]
            if x = 0.0 then none else Binary.exponent x)

    /// The exponents `d` and the sweeps run. From `d = 0`, a sweep visits `i = 0 .. n − 1` in turn. `c` is
    /// the largest exponent of a non-zero entry of column `i` off the diagonal, as balanced so far
    /// (`e[j,i] + d[i] − d[j]`), and `r` the largest of row `i` (`e[i,j] + d[j] − d[i]`). Where both
    /// exist, `k = (r − c) / 2` truncated towards zero is added to `d[i]`, unless `k = 0` or
    /// `|d[i] + k| > shiftCap`. Sweeps repeat until one changes nothing or `sweepCap` have run.
    let shifts (e: int[]) (n: int) : int[] * int =
        let d = Array.zeroCreate<int> n
        let mutable sweeps = 0
        let mutable changed = true

        while changed && sweeps < sweepCap do
            changed <- false
            sweeps <- sweeps + 1

            for i in 0 .. n - 1 do
                let mutable c = none
                let mutable r = none

                for j in 0 .. n - 1 do
                    if j <> i then
                        let ec = e[i * n + j]

                        if ec <> none && ec + d[i] - d[j] > c then
                            c <- ec + d[i] - d[j]

                        let er = e[j * n + i]

                        if er <> none && er + d[j] - d[i] > r then
                            r <- er + d[j] - d[i]

                if c <> none && r <> none then
                    let k = (r - c) / 2

                    if k <> 0 && abs (d[i] + k) <= shiftCap then
                        d[i] <- d[i] + k
                        changed <- true

        d, sweeps

    /// The largest exponent of a non-zero entry of the balanced matrix, `0` when every entry is zero.
    let top (e: int[]) (n: int) (d: int[]) : int =
        let mutable t = none

        for j in 0 .. n - 1 do
            for i in 0 .. n - 1 do
                let x = e[j * n + i]

                if x <> none && x + d[j] - d[i] > t then
                    t <- x + d[j] - d[i]

        if t = none then 0 else t

/// The implicit double-shift QR iteration on an upper Hessenberg matrix, eigenvalues only
/// (`D1000006.1` items 5 to 9), written over an arithmetic.
module internal QRIteration =

    /// The eigenvalues of the `n` by `n` upper Hessenberg matrix at `h`, column-major, which is destroyed:
    /// real parts to `wr`, imaginary parts to `wi`, and each split to `splits` as a triple. `cap` is the
    /// most iterations run between two splits. Answers the iterations run, or `−1 − iterations` when the
    /// cap was reached or the arithmetic was lost. `v` and `x` are scratch of length three and `out` of
    /// length two.
    let inline run<'A, 'T when 'A :> IArith<'T> and 'A :> ILoops<'T>>
        (ar: 'A)
        (h: 'T[])
        (n: int)
        (cap: int)
        (wr: 'T[])
        (wi: 'T[])
        (splits: int[])
        (v: 'T[])
        (out: 'T[])
        (x: 'T[])
        : int =
        let zero = Arith.lift ar 0.0
        let two = Arith.lift ar 2.0
        let half = Arith.lift ar 0.5
        // `2⁻⁵²`, the gap between one and the next double.
        let ulp = Arith.lift ar (1.0 / 4503599627370496.0)
        // `2⁻⁵³⁸`, the first stage's backstop (item 6): a cut at `s ≤ 2⁻⁵³⁸ · tst` costs no eigenvalue its
        // digits while it is above about `2⁻⁴⁸⁵` of `tst`, and the doubles decide the cut while `tst` is at least
        // `2⁻⁴⁸⁴` of the block's largest entry.
        let backstop = Arith.lift ar 1.1113793747425387e-162
        let threeQuarters = Arith.lift ar 0.75
        let sevenSixteenths = Arith.lift ar 0.4375
        let inline (+.) (a: 'T) (b: 'T) : 'T = Arith.add ar a b
        let inline (-.) (a: 'T) (b: 'T) : 'T = Arith.sub ar a b
        let inline ( *. ) (a: 'T) (b: 'T) : 'T = Arith.mul ar a b
        let inline (/.) (a: 'T) (b: 'T) : 'T = Arith.div ar a b
        let inline mag (a: 'T) : 'T = Arith.magnitude ar a
        let inline atMost (a: 'T) (b: 'T) : bool = not (Arith.less ar b a)
        let inline negative (a: 'T) : bool = Arith.less ar a zero
        let inline at (r: int) (c: int) : 'T = Kernels.get (c * n + r) h
        let inline put (r: int) (c: int) (value: 'T) : unit = Kernels.set h (c * n + r) value

        let mutable total = 0
        let mutable count = 0
        let mutable failed = false
        let mutable i = n - 1

        while i >= 0 && not failed do
            let mutable l = 0
            let mutable its = 0
            let mutable split = false

            while not split && not failed do
                // The lowest row `l` of the block ending at row `i` that no negligible subdiagonal entry
                // cuts (item 6).
                let mutable k = i
                let mutable cut = false

                while k > l && not cut do
                    let s = mag (at k (k - 1))

                    if Arith.isZero ar s then
                        cut <- true
                    else
                        let mutable tst = mag (at (k - 1) (k - 1)) +. mag (at k k)

                        if Arith.isZero ar tst then
                            if k - 2 >= l then
                                tst <- tst +. mag (at (k - 1) (k - 2))

                            if k + 1 <= i then
                                tst <- tst +. mag (at (k + 1) k)

                        let small = ulp *. tst

                        if atMost s small then
                            if atMost s (backstop *. tst) then
                                cut <- true
                            else
                                let above = mag (at (k - 1) k)
                                let ab = if Arith.less ar s above then above else s
                                let ba = if Arith.less ar s above then s else above
                                let hkk = mag (at k k)
                                let gap = mag (at (k - 1) (k - 1) -. at k k)
                                let aa = if Arith.less ar hkk gap then gap else hkk
                                let bb = if Arith.less ar hkk gap then hkk else gap
                                let ss = aa +. ab

                                if atMost (ba *. (ab /. ss)) (ulp *. (bb *. (aa /. ss))) then
                                    cut <- true

                    if not cut then
                        k <- k - 1

                l <- k

                if l > 0 then
                    put l (l - 1) zero

                if l >= i - 1 then
                    split <- true
                elif its >= cap || Arith.lost ar then
                    failed <- true
                else
                    its <- its + 1
                    total <- total + 1

                    // The 2 by 2 whose eigenvalues are the shifts (item 7).
                    let mutable h11 = at (i - 1) (i - 1)
                    let mutable h21 = at i (i - 1)
                    let mutable h12 = at (i - 1) i
                    let mutable h22 = at i i

                    if its % 20 = 0 then
                        let s = mag (at i (i - 1)) +. mag (at (i - 1) (i - 2))
                        h11 <- threeQuarters *. s +. at i i
                        h12 <- Arith.neg ar (sevenSixteenths *. s)
                        h21 <- s
                        h22 <- h11
                    elif its % 10 = 0 then
                        let s = mag (at (l + 1) l) +. mag (at (l + 2) (l + 1))
                        h11 <- threeQuarters *. s +. at l l
                        h12 <- Arith.neg ar (sevenSixteenths *. s)
                        h21 <- s
                        h22 <- h11

                    let mutable rt1r = zero
                    let mutable rt1i = zero
                    let mutable rt2r = zero
                    let mutable rt2i = zero
                    let s = ((mag h11 +. mag h12) +. mag h21) +. mag h22

                    if not (Arith.isZero ar s) then
                        let n11 = h11 /. s
                        let n21 = h21 /. s
                        let n12 = h12 /. s
                        let n22 = h22 /. s
                        let tr = (n11 +. n22) *. half
                        let det = (n11 -. tr) *. (n22 -. tr) -. n12 *. n21
                        let rtdisc = Arith.root ar (mag det)

                        if not (negative det) then
                            // A conjugate pair.
                            rt1r <- tr *. s
                            rt2r <- rt1r
                            rt1i <- rtdisc *. s
                            rt2i <- Arith.neg ar rt1i
                        else
                            // Two real roots: the one nearer the last diagonal entry, taken twice.
                            let up = tr +. rtdisc
                            let down = tr -. rtdisc

                            if atMost (mag (up -. n22)) (mag (down -. n22)) then
                                rt1r <- up *. s
                            else
                                rt1r <- down *. s

                            rt2r <- rt1r

                    // The row `m` the bulge starts at, and the first column of the shifted square there
                    // (item 8).
                    let mutable m = i - 2
                    let mutable searching = true
                    let mutable v1 = zero
                    let mutable v2 = zero
                    let mutable v3 = zero

                    while searching do
                        let hmm = at m m
                        let below = at (m + 1) m
                        let s1 = (mag (hmm -. rt2r) +. mag rt2i) +. mag below
                        let h21s = below /. s1

                        let u1 =
                            (h21s *. at m (m + 1) +. (hmm -. rt1r) *. ((hmm -. rt2r) /. s1))
                            -. rt1i *. (rt2i /. s1)

                        let u2 = h21s *. (((hmm +. at (m + 1) (m + 1)) -. rt1r) -. rt2r)
                        let u3 = h21s *. at (m + 2) (m + 1)
                        let s2 = (mag u1 +. mag u2) +. mag u3
                        v1 <- u1 /. s2
                        v2 <- u2 /. s2
                        v3 <- u3 /. s2

                        if m = l then
                            searching <- false
                        else
                            let around = (mag (at (m - 1) (m - 1)) +. mag hmm) +. mag (at (m + 1) (m + 1))

                            if atMost (mag (at m (m - 1)) *. (mag v2 +. mag v3)) ((ulp *. mag v1) *. around) then
                                searching <- false
                            else
                                m <- m - 1

                    // The chase (item 9): a reflection at each row from `m`, on the left and on the right,
                    // within the block.
                    let last = i

                    for k in m .. last - 1 do
                        let nr = min 3 (last - k + 1)
                        let mutable reflect = true

                        if k > m then
                            let mutable below = false

                            for t in 1 .. nr - 1 do
                                if not (Arith.isZero ar (at (k + t) (k - 1))) then
                                    below <- true

                            if below && Loops.reflect ar h ((k - 1) * n + k) nr v out then
                                put k (k - 1) (Kernels.get 1 out)

                                for t in 1 .. nr - 1 do
                                    put (k + t) (k - 1) zero
                            else
                                reflect <- false
                        else
                            Kernels.set x 0 v1
                            Kernels.set x 1 v2
                            Kernels.set x 2 v3
                            reflect <- Loops.reflect ar x 0 3 v out

                            if reflect && m > l then
                                let v0 = Kernels.get 0 v
                                let hk = at k (k - 1)
                                let f = (two *. (v0 *. hk)) /. Kernels.get 0 out
                                put k (k - 1) (hk -. f *. v0)

                        if reflect then
                            let vtv = Kernels.get 0 out

                            Loops.across ar v vtv h (k * n + k) 1 nr (last - k + 1) n
                            Loops.across ar v vtv h (k * n + l) n nr (min (k + 3) last - l + 1) 1

            if not failed then
                if l = i then
                    Kernels.set wr i (at i i)
                    Kernels.set wi i zero
                    Kernels.set splits (3 * count) total
                    Kernels.set splits (3 * count + 1) i
                    Kernels.set splits (3 * count + 2) 1
                else
                    // The eigenvalues of the trailing 2 by 2 (item 9).
                    let d = at i i
                    let p = (at (i - 1) (i - 1) -. d) *. half
                    let w = at i (i - 1) *. at (i - 1) i
                    let q = p *. p +. w
                    let z = Arith.root ar (mag q)

                    if not (negative q) then
                        let zz = if negative p then p -. z else p +. z
                        let first = d +. zz
                        Kernels.set wr (i - 1) first
                        Kernels.set wr i (if Arith.isZero ar zz then first else d -. w /. zz)
                        Kernels.set wi (i - 1) zero
                        Kernels.set wi i zero
                    else
                        let centre = d +. p
                        Kernels.set wr (i - 1) centre
                        Kernels.set wr i centre
                        Kernels.set wi (i - 1) z
                        Kernels.set wi i (Arith.neg ar z)

                    Kernels.set splits (3 * count) total
                    Kernels.set splits (3 * count + 1) i
                    Kernels.set splits (3 * count + 2) 2

                count <- count + 1
                i <- l - 1

        if failed then -1 - total else total

/// The eigenvalues of a general real square matrix (compute#6, `docs/decisions/D1000006.1.md`).
[<RequireQualifiedAccess>]
module Eigenvalues =

    /// The outcome of one run in one arithmetic: the iterations (`−1 − iterations` at the cap), the parts
    /// each rounded to a double once, the splits, and the Hessenberg form when it was asked for.
    type private Run =
        { Code: int
          Real: float[]
          Imaginary: float[]
          Splits: int[]
          Hessenberg: float[] }

    /// The run in the doubles, the balanced matrix at the scale `2^(−top)` in `w`; `None` when a result
    /// left the range in which a double is the method's arithmetic.
    let private plain (w: float[]) (n: int) (top: int) (cap: int) (keep: bool) : Run option =
        let flag = [| false |]
        let ar = GuardedDoubles flag
        let v = Array.zeroCreate<float> (max n 3)
        let out = Array.zeroCreate<float> 2
        let x = Array.zeroCreate<float> 3
        let wr = Array.zeroCreate<float> n
        let wi = Array.zeroCreate<float> n
        let splits = Array.zeroCreate<int> (3 * n)
        let place (t: float) = Binary.ldexp t top
        Hessenberg.reduce ar w n v out
        let hess = if keep then Array.map place w else [||]
        let code = QRIteration.run ar w n cap wr wi splits v out x

        if flag[0] then
            None
        else
            Some
                { Code = code
                  Real = Array.map place wr
                  Imaginary = Array.map place wi
                  Splits = splits
                  Hessenberg = hess }

    /// The exponent offset of entry `k`: `x[k]`, or `0` where no offsets are given (every public path).
    let private offset (x: int[]) (k: int) : int = if x.Length = 0 then 0 else x[k]

    /// The run over values with exponents of their own, from the balanced matrix exactly.
    let private wide (a: float[]) (x: int[]) (n: int) (d: int[]) (cap: int) (keep: bool) : Run =
        let ar = WideFloats()
        let zero = Factoring.Wide.make 0.0 0

        let h =
            Array.init (n * n) (fun k -> Factoring.Wide.make a[k] (d[k / n] - d[k % n] + offset x k))

        let v = Array.create (max n 3) zero
        let out = Array.create 2 zero
        let x = Array.create 3 zero
        let wr = Array.create n zero
        let wi = Array.create n zero
        let splits = Array.zeroCreate<int> (3 * n)
        Hessenberg.reduce ar h n v out
        let hess = if keep then Array.map Factoring.Wide.toFloat h else [||]
        let code = QRIteration.run ar h n cap wr wi splits v out x

        { Code = code
          Real = Array.map Factoring.Wide.toFloat wr
          Imaginary = Array.map Factoring.Wide.toFloat wi
          Splits = splits
          Hessenberg = hess }

    /// The method on one component: the `n` by `n` matrix at `a`, column-major, entry `k` standing for
    /// `a[k] · 2^x[k]` (`x` empty: `a[k]` itself), balanced, reduced and iterated. Answers the run, the
    /// balancing's exponents and sweeps, and whether the run was the one over values with exponents of
    /// their own. The offsets only move each entry's exponent, so the balancing, the unit scale and the
    /// wide values read the entry the offset stands for, in the arithmetic with no range.
    let private block
        (a: float[])
        (x: int[])
        (n: int)
        (cap: int)
        (forceWide: bool)
        (keep: bool)
        : Run * int[] * int * bool =
        let e =
            Balancing.exponents a 0 n
            |> Array.mapi (fun k t -> if t = Balancing.none then t else t + offset x k)

        let d, sweeps = Balancing.shifts e n
        let top = Balancing.top e n d

        // The balanced matrix at the scale that puts its largest entry in [1, 2), where every entry
        // is exactly a double there.
        let atUnit =
            if forceWide then
                None
            else
                let w = Array.zeroCreate<float> (n * n)
                let mutable exact = true

                for k in 0 .. n * n - 1 do
                    let s = d[k / n] - d[k % n] - top + offset x k
                    let y = Binary.ldexp a[k] s
                    w[k] <- y

                    if not (Factoring.exactAs a[k] y s) then
                        exact <- false

                if exact then plain w n top cap keep else None

        match atUnit with
        | Some r -> r, d, sweeps, false
        | None -> wide a x n d cap keep, d, sweeps, true

    /// The standing cap on the iterations between two splits of a component of order `m`: LAPACK's, which
    /// is likewise of the block it iterates on (`D1000006.1` item 6).
    let internal standingCap (m: int) : int = 30 * max 10 m

    /// The whole method over the matrix whose entry `k` (column-major) is `m`'s times `2^x[k]`, `x` empty
    /// for `m` itself: the components in order, each through `block`, their answers side by side. A zero
    /// entry is zero at any offset, so the components are `m`'s own. A component of order `k` is allowed
    /// `capOf k` iterations between two splits. `forceWide` runs every component over values with exponents
    /// of their own, which the laws hold to the same bits; `keep` keeps each Hessenberg form for the step
    /// vectors. The steps are one record a component, in the components' order.
    let private solveOver
        (x: int[])
        (capOf: int -> int)
        (forceWide: bool)
        (keep: bool)
        (m: Matrix)
        : Result<Eigenvalues * EigenSteps[], EigenError> =
        if m.Rows <> m.Cols then
            Error(EigenError.NotSquare m.Dims)
        else
            let n = m.Rows
            let a, o = Kernels.lend m.Storage

            match Factoring.firstNotFinite a o (n * n) with
            | Some k -> Error(EigenError.NotFinite(k % n, k / n))
            | None ->
                let parts = Components.find a o n
                let re = Array.zeroCreate<float> n
                let im = Array.zeroCreate<float> n
                let steps = ResizeArray<EigenSteps>()
                // A zero part has no sign: a negative zero leaves as `+0`.
                let positive (t: float) = if t = 0.0 then 0.0 else t
                let mutable total = 0
                let mutable failed = false
                let mutable at = 0
                let mutable c = 0

                while c < parts.Length && not failed do
                    let rows = parts[c]
                    let size = rows.Length

                    // The component's own block. No entry outside it is read from here on.
                    let place k = rows[k / size] * n + rows[k % size]
                    let own = Array.init (size * size) (fun k -> a[o + place k])

                    let ownOffsets =
                        if x.Length = 0 then
                            x
                        else
                            Array.init (size * size) (fun k -> x[place k])

                    let run, d, sweeps, isWide = block own ownOffsets size (capOf size) forceWide keep

                    if run.Code < 0 then
                        total <- total + (-1 - run.Code)
                        failed <- true
                    else
                        total <- total + run.Code

                        for k in 0 .. size - 1 do
                            re[at + k] <- positive run.Real[k]
                            im[at + k] <- positive run.Imaginary[k]

                        // The splits recorded: their orders sum to the component's.
                        let mutable splits = 0
                        let mutable covered = 0

                        while covered < size do
                            covered <- covered + run.Splits[3 * splits + 2]
                            splits <- splits + 1

                        steps.Add
                            { Rows = rows
                              Shifts = d
                              Sweeps = sweeps
                              Wide = isWide
                              Hessenberg = Array.map positive run.Hessenberg
                              Splits = Array.sub run.Splits 0 (3 * splits) }

                        at <- at + size

                    c <- c + 1

                if failed then
                    Error(EigenError.NotConverged total)
                else
                    let finite (t: float) = abs t <= System.Double.MaxValue
                    let mutable beyond = -1
                    let mutable k = n - 1

                    while k >= 0 do
                        if not (finite re[k] && finite im[k]) then
                            beyond <- k

                        k <- k - 1

                    if beyond >= 0 then
                        Error(EigenError.Overflow beyond)
                    else
                        Ok(Eigenvalues(re, im, total), steps.ToArray())

    /// The whole method on `m` (`solveOver` with no offsets): the public path.
    let internal solveBy
        (capOf: int -> int)
        (forceWide: bool)
        (keep: bool)
        (m: Matrix)
        : Result<Eigenvalues * EigenSteps[], EigenError> =
        solveOver [||] capOf forceWide keep m

    /// The eigenvalues of the `n` by `n` matrix whose entry `k`, column-major, is `significands[k] · 2^exponents[k]`,
    /// an exponent of any size (compute#8, `docs/decisions/D1000008.1.md`): the method of `ofMatrix` on a
    /// matrix the doubles may not hold, with no entry rounded and no scaling taken, each part rounded to a
    /// double once at the end. The roots of a polynomial read its companion matrix through this, the
    /// quotients of its coefficients by the leading one given at their own exponents. Answers the real and
    /// imaginary parts in `ofMatrix`'s order and pairing, and the iterations run; its refusals are
    /// `ofMatrix`'s.
    let internal ofScaled
        (capOf: int -> int)
        (n: int)
        (significands: float[])
        (exponents: int[])
        : Result<struct (float[] * float[] * int), EigenError> =
        Matrix(n, n, Kernels.adopt (Array.copy significands))
        |> solveOver exponents capOf false false
        |> Result.map (fun (e, _) -> struct (Vector.toArray e.Real, Vector.toArray e.Imaginary, e.Iterations))

    /// `solveBy` with one cap for every component.
    let internal solve
        (cap: int)
        (forceWide: bool)
        (keep: bool)
        (m: Matrix)
        : Result<Eigenvalues * EigenSteps[], EigenError> =
        solveBy (fun _ -> cap) forceWide keep m

    /// The eigenvalues of the square matrix `m`, with a cap of `cap` on the QR iterations run on a
    /// component between one split and the next (`D1000006.1` item 6): the method of `ofMatrix`, which
    /// allows a component of order `k` the cap `30 · max(10, k)`. A matrix that needs no iteration (one
    /// whose components are all of order two or less, a triangle with its rows and columns in any order
    /// among them) is answered at any cap; `cap ≤ 0` runs none, so any other is refused as
    /// `NotConverged 0`. The refusals are `ofMatrix`'s.
    let ofMatrixWithin (cap: int) (m: Matrix) : Result<Eigenvalues, EigenError> =
        solve cap false false m |> Result.map fst

    /// The eigenvalues of the square matrix `m`, real and complex, as two vectors (`Eigenvalues`), in the
    /// order and the conjugate pairing that type pins.
    ///
    /// The method (`docs/decisions/D1000006.1.md`): the matrix is parted into the strongly connected
    /// components of its non-zero pattern, and a finite entry between two components, which touches no
    /// eigenvalue, is never read after the check that every entry is finite. Then, on each component: an exact balancing by powers of two; the
    /// reduction to upper Hessenberg form by the batch QR's reflections; the implicit double-shift QR
    /// iteration in real arithmetic, with an exceptional shift every tenth iteration that splits nothing.
    /// It is defined in 53-digit arithmetic with an unbounded exponent, so no step overflows or
    /// underflows, and each part of each eigenvalue is rounded to a double once, at the end. The answer is
    /// the same bits on every host.
    ///
    /// Each answer is an exact eigenvalue of a matrix near its component's balanced one, within the
    /// backward error of the method. That says little about an ill-conditioned eigenvalue: one of a
    /// defective matrix of order `n` is found only to about the `n`-th root of the rounding unit. The
    /// balancing reads binary exponents only and stops at 256 sweeps, so it cannot repair every scaling.
    ///
    /// Refused: a matrix that is not square (`NotSquare`); a NaN or an infinity (`NotFinite`, the first in
    /// column-major order); `30 · max(10, k)` iterations with no split on a component of order `k`
    /// (`NotConverged`, with every iteration run on the components so far); an eigenvalue beyond the
    /// largest double (`Overflow`, the lowest position). Neither comes from a finite entry between components:
    /// every component is answered, or refused, exactly as its own block is alone. The empty matrix has
    /// no eigenvalues.
    let ofMatrix (m: Matrix) : Result<Eigenvalues, EigenError> =
        solveBy standingCap false false m |> Result.map fst
