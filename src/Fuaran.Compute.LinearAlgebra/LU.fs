namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

// ============================================================================
//  compute#5 — the LU factorization with partial pivoting, its two solves and
//  its determinant (docs/decisions/D1000005.1.md).
//
//  The factor is formed at the unit scale: each column of the matrix is first
//  multiplied by the power of two that puts its largest magnitude in [1, 2),
//  or, where that would round an entry, by the one that keeps its smallest at
//  or above 2^−1022. Either is exact, and changes no pivot and no computed entry
//  but by its own power of two. Element growth under partial pivoting is at most
//  2^(n−1) in each column, so an overflow is possible only at a large order or
//  in a column spanning more than the double range, and is refused by name; so
//  is a pivot that gradual underflow has robbed of its digits. The determinant
//  is a sign, a significand and a binary exponent, so it neither overflows nor
//  underflows at any order.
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

    /// `U`, at the factor's scales.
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

    /// The elimination over `w`, the matrix at its scales, in place, with an optional account of what
    /// gradual underflow takes: `track` keeps a bound on each entry's loss and refuses a pivot that, or a
    /// candidate for it that, lost `2⁻⁵⁰` of the pivot's magnitude as `PivotUnderflow`. Without it, the
    /// answer says whether any product or quotient could have underflowed: one of an entry below `2⁻⁵¹¹`
    /// in magnitude, or a multiplier that rounded to zero.
    let private eliminate (w: float[]) (n: int) (track: bool) : Result<int[], FactorError> * bool =
        let pivots = Array.zeroCreate<int> n
        let lw = Array.zeroCreate<float> (if track then n * n else 0)
        let small = Binary.pow2 -511
        let mutable suspect = false
        let mutable failed = None
        let mutable k = 0

        while failed.IsNone && k < n do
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

                    if track then
                        let l = lw[j * n + k]
                        lw[j * n + k] <- lw[j * n + p]
                        lw[j * n + p] <- l

            let pivot = w[k * n + k]

            let lost =
                if track then
                    Array.fold max 0.0 (Array.sub lw (k * n + k) (n - k))
                else
                    0.0

            if track && not (System.Double.IsInfinity pivot || Factoring.withinLoss lost pivot) then
                failed <- Some(FactorError.PivotUnderflow k)
            elif pivot <> 0.0 then
                for i in k + 1 .. n - 1 do
                    let v = w[k * n + i]
                    let l = v / pivot
                    w[k * n + i] <- l

                    if l <> 0.0 && abs l < small || l = 0.0 && v <> 0.0 then
                        suspect <- true

                    if track then
                        lw[k * n + i] <-
                            (lw[k * n + i] + lw[k * n + k] * abs l) / abs pivot
                            + (if v <> 0.0 then Factoring.underflowed l else 0.0)

                // Unchecked under JavaScript (`Kernels.get`, `Kernels.set`): `w` is this call's own n² array.
                for j in k + 1 .. n - 1 do
                    let ukj = w[j * n + k]

                    if ukj <> 0.0 && abs ukj < small then
                        suspect <- true

                    if track then
                        let lukj = lw[j * n + k]

                        for i in k + 1 .. n - 1 do
                            let l = Kernels.get (k * n + i) w
                            let prod = l * ukj
                            Kernels.set w (j * n + i) (Kernels.get (j * n + i) w - prod)

                            lw[j * n + i] <-
                                lw[j * n + i]
                                + lw[k * n + i] * abs ukj
                                + abs l * lukj
                                + (if l <> 0.0 && ukj <> 0.0 then
                                       Factoring.underflowed prod
                                   else
                                       0.0)
                    else
                        for i in k + 1 .. n - 1 do
                            let prod = Kernels.get (k * n + i) w * ukj
                            Kernels.set w (j * n + i) (Kernels.get (j * n + i) w - prod)

            k <- k + 1

        (match failed with
         | Some e -> Error e
         | None ->
             match Factoring.firstNotFinite w 0 (n * n) with
             | Some i -> Error(FactorError.GrowthOverflow(i / n))
             | None -> Ok pivots),
        suspect

    /// The LU factor of `a` with partial pivoting, after two checks in this order: it is square
    /// (`NotSquare`); every entry is finite (`NotFinite`, the first in column-major order). An exactly
    /// singular matrix is factored; its solves are refused and its determinant is zero.
    ///
    /// The order is stated (`D1000005.1` items 3 and 5). Each column `j` is multiplied by `2^c_j`, the
    /// power that puts its largest magnitude in `[1, 2)` (zero for a zero column), where that rounds no
    /// entry; where it would round one, by the least power, at most one, that keeps its smallest non-zero
    /// magnitude at or above `2⁻¹⁰²²`, which rounds none. Then, for each step `k` ascending: the pivot is
    /// the largest magnitude in column `k` on or below the diagonal, the LOWEST row on a tie; that row and
    /// row `k` are interchanged across every column; if the pivot is not zero, each entry below it is
    /// divided by it (the multiplier `L[i,k]`), and each entry `(i, j)` with `i, j > k` has
    /// `L[i,k] · U[k,j]` subtracted, the product rounded before the difference. So every entry is its
    /// original less its products in `k` order. Where a product or quotient may have underflowed, the same
    /// steps run again with a bound on each entry's loss, and a pivot whose column may have lost `2⁻⁵⁰` of
    /// its magnitude, or more, is refused as `PivotUnderflow`, its step; so a zero pivot is always one the
    /// elimination's own rounding left, never an entry rounded away. A factor entry that is not finite is
    /// refused as `GrowthOverflow`, the column of the first. A multiplier or an entry of `U` above the
    /// diagonal that underflow rounds keeps an absolute error of at most `2⁻¹⁰⁷⁵` at the factor's scale,
    /// stated, not refused (`D1000005.1` item 3): when the matrix's entries span most of the double range,
    /// such an entry can be rounded to zero entirely.
    let factor (a: Matrix) : Result<LUFactor, FactorError> =
        match Factoring.squareAndFinite a with
        | Error e -> Error e
        | Ok(src, o, n) ->
            let c, w = Factoring.columnScaled src o n

            let result =
                match eliminate w n false with
                | r, false -> Result.map (fun p -> w, p) r
                | _, true ->
                    let w' = Factoring.scaled src o n (fun _ -> 0) (fun j -> c[j])
                    eliminate w' n true |> fst |> Result.map (fun p -> w', p)

            result
            |> Result.map (fun (w, pivots) -> LUFactor(Matrix(n, n, Kernels.adopt w), pivots, c))

    /// The lowest step whose pivot is zero, refused by both solves as `Singular`.
    let private zeroPivot (f: LUFactor) : int option =
        let u, o = Kernels.lend f.Packed.Storage
        Array.tryFindIndex (fun k -> u[o + k * f.Order + k] = 0.0) (Array.init f.Order id)

    /// The rows of `v` interchanged as the factor's were, in step order, in place.
    let private interchange (f: LUFactor) (v: 'T[]) : unit =
        for k in 0 .. f.Order - 1 do
            let p = f.Pivots[k]

            if p <> k then
                let t = v[k]
                v[k] <- v[p]
                v[p] <- t

    /// The interchanges undone, in reverse step order, in place.
    let private uninterchange (f: LUFactor) (v: 'T[]) : unit =
        for k in f.Order - 1 .. -1 .. 0 do
            let p = f.Pivots[k]

            if p <> k then
                let t = v[k]
                v[k] <- v[p]
                v[p] <- t

    /// `x` with `A · x = b`: `b` scaled to `2^q · b`, the `q` putting its largest entry in `[1, 2)`, and its
    /// rows interchanged as the factor's were, then `L · y = P · b` by `UpperTriangular.solveUpperT`'s order
    /// over `Lᵀ` (its unit diagonal divides exactly) and `U · z = y` by `UpperTriangular.solveUpper`'s, then
    /// `x = 2^−q · D · z`, each entry rounded once; where that plain solve would round an entry of `b`,
    /// leave the double range or lose digits to gradual underflow, the same steps over values with their
    /// own exponents (`Factoring.solveScaled`). Refused, in this order: a right-hand side of another length (`RightSideLength`), an entry of it that is not finite
    /// (`RightSideNotFinite`), a zero pivot (`Singular`, the lowest column), and a solution entry beyond the
    /// largest double (`SolutionOverflow`).
    ///
    /// When the matrix's entries span most of the double range, an entry of the solution very much smaller
    /// than the largest can be lost, though every other entry is right: a multiplier that underflow
    /// rounded to zero (`factor`) drops its row's coupling, which the solve cannot see. The residual
    /// `b − A · x` is then bounded by the usual multiple of the unit roundoff times `|L| · |U| · |x|` plus
    /// an absolute term of a few units of `2⁻¹⁰⁷⁴` times `|U| · |x|`, both at the factor's scale
    /// (`D1000005.1` item 3).
    let solve (f: LUFactor) (b: Vector<float>) : Result<Vector<float>, FactorError> =
        let n = f.Order
        let l, lo = Kernels.lend f.LowerT.Matrix.Storage
        let u, uo = Kernels.lend f.Upper.Matrix.Storage

        Factoring.solveScaled
            n
            (Array.zeroCreate n)
            f.Scales
            (zeroPivot f)
            b
            (fun y ly ->
                interchange f y
                let z, lz = Factoring.forward l lo n y ly
                Factoring.backward u uo n z lz)
            (fun y ->
                interchange f y
                Factoring.Wide.forward l lo n y
                Factoring.Wide.backward u uo n y)

    /// `x` with `Aᵀ · x = b`: `b` scaled to `2^q · D · b`, then `Uᵀ · w = b` by
    /// `UpperTriangular.solveUpperT`'s order and `Lᵀ · v = w` by `UpperTriangular.solveUpper`'s, then the
    /// interchanges undone in reverse order and `x = 2^−q · v`, each entry rounded once; where that plain
    /// solve would round an entry of `D · b`, leave the double range or lose digits to gradual underflow,
    /// the same steps over values with their own exponents (`Factoring.solveScaled`). Refused as `solve`
    /// is, and, like it, it can lose a solution entry very much smaller than the largest when the matrix's
    /// entries span most of the double range.
    let solveTransposed (f: LUFactor) (b: Vector<float>) : Result<Vector<float>, FactorError> =
        let n = f.Order
        let l, lo = Kernels.lend f.LowerT.Matrix.Storage
        let u, uo = Kernels.lend f.Upper.Matrix.Storage

        Factoring.solveScaled
            n
            f.Scales
            (Array.zeroCreate n)
            (zeroPivot f)
            b
            (fun y ly ->
                let w, lw = Factoring.forward u uo n y ly
                let v, lv = Factoring.backward l lo n w lw
                uninterchange f v
                uninterchange f lv
                v, lv)
            (fun y ->
                Factoring.Wide.forward u uo n y
                Factoring.Wide.backward l lo n y
                uninterchange f y)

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
