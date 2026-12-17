namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

// ============================================================================
//  compute#5 — the LU factorization with partial pivoting, its two solves and
//  its determinant (docs/decisions/D1000005.1.md).
//
//  The factor is formed at the unit scale: each column of the matrix is first
//  multiplied by the power of two that puts its largest magnitude in [1, 2).
//  That is exact, and it changes no pivot and no computed entry but by its own
//  power of two. Element growth under partial pivoting is at most 2^(n−1) in
//  each column, so below order 1024 no entry of the elimination can overflow;
//  at or above it, an overflow is refused by name. The determinant is a sign, a significand and a binary
//  exponent, so it neither overflows nor underflows at any order.
// ============================================================================

/// A determinant as `Sign · Significand · 2^Exponent`: `Sign` is `−1`, `0` or `1`; `Significand` is in
/// `[1, 2)`, or `0` with `Sign` `0` for a singular matrix; `Exponent` is any integer. Its natural logarithm,
/// for a non-zero determinant, is `ln Significand + Exponent · ln 2`, which a caller forms with its own
/// logarithm: this package calls none.
type Determinant =
    { Sign: int
      Significand: float
      Exponent: int }

/// The LU factor of a square matrix `A` with partial pivoting: the row interchanges, the unit
/// lower-triangular `L`, the upper-triangular `U` and the column scales `c`, with `P · A · D = L · U` for
/// `D = diag(2^c_j)`. Built only
/// by `LU.factor` or the checked wire decoder, so every entry is finite and every multiplier is at most one
/// in magnitude. A zero on `U`'s diagonal is allowed — it is what an exactly singular matrix gives — and a
/// solve through one is refused as `Singular`.
[<Sealed>]
type LUFactor internal (packed: Matrix, pivots: int[], scales: int[]) =

    let n = packed.Rows
    let p, po = Kernels.lend packed.Storage

    /// `Lᵀ`, unit upper-triangular: row `j`, column `i > j` is `L[i,j]`.
    let lowerT =
        UpperTriangular(
            Matrix.init n n (fun i j ->
                if i = j then 1.0
                elif i < j then p[po + i * n + j]
                else 0.0)
        )

    /// `U`, at the unit scale.
    let upper =
        UpperTriangular(Matrix.init n n (fun i j -> if i <= j then p[po + j * n + i] else 0.0))

    /// The order of the matrix factored.
    member _.Order: int = n

    /// `L` below the diagonal and `U` on and above it, column-major, as the elimination leaves them.
    member internal _.Packed: Matrix = packed

    /// Row `k` was interchanged with row `Pivots[k] ≥ k` at step `k`. Never written.
    member internal _.Pivots: int[] = pivots

    /// `c`, with `P · A · D = L · U` for `D = diag(2^c_j)`. Never written.
    member internal _.Scales: int[] = scales

    member internal _.LowerT: UpperTriangular = lowerT

    member internal _.Upper: UpperTriangular = upper

    override _.Equals(other: obj) : bool =
        match other with
        | :? LUFactor as that -> scales = that.Scales && pivots = that.Pivots && packed.Equals that.Packed
        | _ -> false

    override _.GetHashCode() : int =
        Array.fold (fun h k -> h * 31 + k) (packed.GetHashCode()) (Array.append pivots scales)

/// The factorization, its two solves and its determinant.
[<RequireQualifiedAccess>]
module LU =

    /// The LU factor of `a` with partial pivoting, after two checks in this order: it is square
    /// (`NotSquare`); every entry is finite (`NotFinite`, the first in column-major order). An exactly
    /// singular matrix is factored; its solves are refused and its determinant is zero.
    ///
    /// The order is stated (`D1000005.1` item 5). Each column `j` is multiplied by `2^c_j`, the power that
    /// puts its largest magnitude in `[1, 2)` (zero for a zero column), each entry rounded once. Then, for
    /// each step `k` ascending: the pivot is the largest magnitude in column `k` on or below the diagonal,
    /// the LOWEST row on a tie; that row and row `k` are interchanged across every column; if the pivot is
    /// not zero, each entry below it is divided by it (the multiplier `L[i,k]`), and each entry `(i, j)`
    /// with `i, j > k` has `L[i,k] · U[k,j]` subtracted, the product rounded before the difference. So every
    /// entry is its original less its products in `k` order. A factor entry that is not finite is refused as `GrowthOverflow`, the column of the first.
    let factor (a: Matrix) : Result<LUFactor, FactorError> =
        match Factoring.squareAndFinite a with
        | Error e -> Error e
        | Ok(src, o, n) ->
            let c =
                Array.init n (fun j -> Binary.unitScale false (Binary.maxAbs src (o + j * n) n))

            let w = Factoring.scaled src o n (fun _ -> 0) (fun j -> c[j])
            let pivots = Array.zeroCreate<int> n

            for k in 0 .. n - 1 do
                let mutable p = k
                let mutable m = abs w[k * n + k]

                for i in k + 1 .. n - 1 do
                    let v = abs w[k * n + i]

                    if v > m then
                        p <- i
                        m <- v

                pivots[k] <- p

                if p <> k then
                    for j in 0 .. n - 1 do
                        let t = w[j * n + k]
                        w[j * n + k] <- w[j * n + p]
                        w[j * n + p] <- t

                let pivot = w[k * n + k]

                if pivot <> 0.0 then
                    for i in k + 1 .. n - 1 do
                        w[k * n + i] <- w[k * n + i] / pivot

                    // Unchecked under JavaScript (`Kernels.get`, `Kernels.set`): `w` is this call's own n² array.
                    for j in k + 1 .. n - 1 do
                        let ukj = w[j * n + k]

                        for i in k + 1 .. n - 1 do
                            let prod = Kernels.get (k * n + i) w * ukj
                            Kernels.set w (j * n + i) (Kernels.get (j * n + i) w - prod)

            match Factoring.firstNotFinite w 0 (n * n) with
            | Some k -> Error(FactorError.GrowthOverflow(k / n))
            | None -> Ok(LUFactor(Matrix(n, n, Kernels.adopt w), pivots, c))

    /// `x` with `A · x = b`: `b` scaled to `2^q · b`, the `q` putting its largest entry in `[1, 2)`, and its
    /// rows interchanged as the factor's were, then `L · y = P · b` by `UpperTriangular.solveUpperT`'s order
    /// over `Lᵀ` (its unit diagonal divides exactly) and `U · z = y` by `UpperTriangular.solveUpper`'s, then
    /// `x = 2^−q · D · z`, each entry rounded once. Refused, in this
    /// order: a right-hand side of another length (`RightSideLength`), an entry of it that is not finite
    /// (`RightSideNotFinite`), a zero pivot (`Singular`, the lowest column), and a solution entry beyond the
    /// largest double (`SolutionOverflow`).
    let solve (f: LUFactor) (b: Vector<float>) : Result<Vector<float>, FactorError> =
        Factoring.solveScaled f.Order (Array.zeroCreate f.Order) f.Scales b (fun b' ->
            for k in 0 .. f.Order - 1 do
                let p = f.Pivots[k]

                if p <> k then
                    let t = b'[k]
                    b'[k] <- b'[p]
                    b'[p] <- t

            FactorSolves.upperT f.LowerT b' |> Result.bind (FactorSolves.upper f.Upper))

    /// `x` with `Aᵀ · x = b`: `b` scaled to `2^q · D · b`, then `Uᵀ · w = b` by
    /// `UpperTriangular.solveUpperT`'s order and `Lᵀ · v = w` by `UpperTriangular.solveUpper`'s, then the
    /// interchanges undone in reverse order and `x = 2^−q · v`, each entry rounded once. Refused as `solve`
    /// is.
    let solveTransposed (f: LUFactor) (b: Vector<float>) : Result<Vector<float>, FactorError> =
        Factoring.solveScaled f.Order f.Scales (Array.zeroCreate f.Order) b (fun b' ->
            FactorSolves.upperT f.Upper b'
            |> Result.bind (FactorSolves.upper f.LowerT)
            |> Result.map (fun v ->
                for k in f.Order - 1 .. -1 .. 0 do
                    let p = f.Pivots[k]

                    if p <> k then
                        let t = v[k]
                        v[k] <- v[p]
                        v[p] <- t

                v))

    /// The determinant of the matrix factored, as a sign, a significand in `[1, 2)` and a binary exponent:
    /// the sign of the interchanges times the signs of `U`'s diagonal; the significands of `U`'s diagonal
    /// entries multiplied in `k` order, each product rounded once and halved, exactly, whenever it reaches
    /// two; and the exponents summed, less the column scales. It cannot overflow or underflow. A zero pivot
    /// gives `{ Sign = 0; Significand = 0; Exponent = 0 }`, and the empty matrix's determinant is one.
    let determinant (f: LUFactor) : Determinant =
        let n = f.Order
        let u, o = Kernels.lend f.Packed.Storage
        let mutable sign = 1
        let mutable zero = false
        let mutable m = 1.0
        let mutable e = 0

        for k in 0 .. n - 1 do
            if f.Pivots[k] <> k then
                sign <- -sign

            let d = u[o + k * n + k]

            if d = 0.0 then
                zero <- true
            else
                if d < 0.0 then
                    sign <- -sign

                let ex = Binary.exponent d
                m <- m * Binary.ldexp (abs d) (-ex)
                e <- e + ex

                if m >= 2.0 then
                    m <- m * 0.5
                    e <- e + 1

        if zero then
            { Sign = 0
              Significand = 0.0
              Exponent = 0 }
        else
            { Sign = sign
              Significand = m
              Exponent = Array.fold (-) e f.Scales }
