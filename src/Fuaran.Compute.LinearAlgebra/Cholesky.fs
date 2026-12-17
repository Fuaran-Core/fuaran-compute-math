namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

// ============================================================================
//  compute#5 — the Cholesky factorization of a symmetric positive definite
//  matrix, and its solve (docs/decisions/D1000005.1.md).
//
//  The factor is formed at the unit scale: row and column j of the matrix are
//  each multiplied by the power of two 2^d_j that puts the diagonal entry in
//  [1, 4), where that rounds no entry; otherwise only the diagonals below one
//  are lifted. The scaling is exact and symmetric, it leaves every computed
//  entry the textbook factor's times a power of two, and no entry of a positive
//  definite matrix's factor can overflow. A pivot that gradual underflow has
//  robbed of its digits is refused by name. The factor keeps the scales beside
//  it, and each solve answers at the matrix's own.
// ============================================================================

/// The Cholesky factor of a symmetric positive definite matrix `A`: the upper-triangular `R`, with a
/// positive diagonal, and the scales `d`, with `D · A · D = Rᵀ · R` for `D = diag(2^d_j)`. Built only by
/// `Cholesky.factor` or the checked wire decoder, so every entry is finite and every diagonal entry
/// positive.
[<Sealed>]
type CholeskyFactor internal (r: UpperTriangular, scales: int[]) =

    /// The order of the matrix factored.
    member _.Order: int = r.Order

    /// `R`, at the factor's scales.
    member internal _.R: UpperTriangular = r

    /// `d`, with `D · A · D = Rᵀ · R` for `D = diag(2^d_j)`. Never written.
    member internal _.Scales: int[] = scales

    override _.Equals(other: obj) : bool =
        match other with
        | :? CholeskyFactor as that -> scales = that.Scales && r.Equals that.R
        | _ -> false

    override _.GetHashCode() : int =
        Array.fold (fun h k -> h * 31 + k) (r.GetHashCode()) scales

/// The factorization and its solve.
[<RequireQualifiedAccess>]
module Cholesky =

    /// The first entry below the diagonal, in column-major order, that differs from its mirror.
    let private firstAsymmetry (a: float[]) (o: int) (n: int) : (int * int) option =
        let mutable found = None
        let mutable j = 0

        while found.IsNone && j < n do
            let mutable i = j + 1

            while found.IsNone && i < n do
                if a[o + j * n + i] <> a[o + i * n + j] then
                    found <- Some(i, j)

                i <- i + 1

            j <- j + 1

        found

    /// The elimination over `w`, the matrix at its scales, with an optional account of what gradual
    /// underflow takes: `track` keeps a bound on each entry's loss and refuses a pivot that lost `2⁻⁵⁰` of
    /// itself as `PivotUnderflow`. Without it, the answer says whether any product or quotient could have
    /// underflowed: one of an entry below `2⁻⁵¹¹` in magnitude, or a quotient that rounded to zero.
    let private eliminate (w: float[]) (n: int) (track: bool) : Result<float[], FactorError> * bool =
        let r = Array.zeroCreate<float> (n * n)
        let lr = Array.zeroCreate<float> (if track then n * n else 0)
        let small = Binary.pow2 -511
        let mutable suspect = false

        // The first column holding, on or above its diagonal, an entry the scales overflowed: no
        // positive definite matrix has one (its square would exceed the product of its diagonals).
        let mutable overflowed = n
        let mutable c = n - 1

        while c >= 0 do
            for i in 0..c do
                if System.Double.IsInfinity w[c * n + i] then
                    overflowed <- c

            c <- c - 1

        let mutable failed = None
        let mutable j = 0

        while failed.IsNone && j < n do
            let mutable radicand = w[j * n + j]
            let mutable lost = 0.0

            for k in 0 .. j - 1 do
                let rk = r[j * n + k]
                let p = rk * rk
                radicand <- radicand - p

                if track then
                    lost <-
                        lost
                        + 2.0 * abs rk * lr[j * n + k]
                        + (if rk <> 0.0 then Factoring.underflowed p else 0.0)

            // Not positive definite whatever underflow took: a diagonal entry that is not positive; a
            // radicand that left the double range, or is NaN, which only an entry of R past the largest
            // double gives, and no positive definite matrix's factor has one; or a radicand still at or
            // below zero with its whole loss added back (both in units of `2⁻¹⁰⁷⁵`).
            let certain =
                w[j * n + j] <= 0.0
                || not (radicand >= -System.Double.MaxValue && radicand <= System.Double.MaxValue)
                || radicand <= 0.0 && Binary.ldexp radicand 1075 + lost <= 0.0

            if j = overflowed || certain then
                failed <- Some(FactorError.NotPositiveDefinite j)
            elif track && not (Factoring.withinLoss lost radicand) then
                failed <- Some(FactorError.PivotUnderflow j)
            elif radicand > 0.0 then
                let root = sqrt radicand
                let lroot = lost / root
                r[j * n + j] <- root

                for i in j + 1 .. n - 1 do
                    let mutable t = w[i * n + j]
                    let mutable lt = 0.0

                    // Unchecked under JavaScript (`Kernels.get`): `r` is this call's own n² array.
                    if track then
                        for k in 0 .. j - 1 do
                            let u = Kernels.get (j * n + k) r
                            let v = Kernels.get (i * n + k) r
                            let p = u * v
                            t <- t - p

                            lt <-
                                lt
                                + abs u * lr[i * n + k]
                                + abs v * lr[j * n + k]
                                + (if u <> 0.0 && v <> 0.0 then
                                       Factoring.underflowed p
                                   else
                                       0.0)
                    else
                        for k in 0 .. j - 1 do
                            let p = Kernels.get (j * n + k) r * Kernels.get (i * n + k) r
                            t <- t - p

                    let q = t / root
                    r[i * n + j] <- q

                    if q <> 0.0 && abs q < small || q = 0.0 && t <> 0.0 then
                        suspect <- true

                    if track then
                        lr[i * n + j] <-
                            (lt + lroot * abs q) / root
                            + (if t <> 0.0 then Factoring.underflowed q else 0.0)
            else
                failed <- Some(FactorError.NotPositiveDefinite j)

            j <- j + 1

        (match failed with
         | Some e -> Error e
         | None -> Ok r),
        suspect

    /// The Cholesky factor of `a`, after four checks in this order: it is square (`NotSquare`); every
    /// entry is finite (`NotFinite`, the first in column-major order); it is exactly symmetric
    /// (`NotSymmetric`, the first entry below the diagonal that differs from its mirror); it is positive
    /// definite (`NotPositiveDefinite`, the first column whose radicand is not positive, or whose entry
    /// the scales overflow); and no pivot lost its digits to gradual underflow (`PivotUnderflow`).
    ///
    /// The order is stated (`D1000005.1` items 3 and 4). Row and column `j` are multiplied by `2^d_j`, the
    /// power that puts the diagonal entry's magnitude in `[1, 4)` (zero for a zero diagonal), where that
    /// rounds no entry; where it would round one, by `2^max(d_j, 0)` instead, which rounds none. Then, for
    /// each column `j` ascending, the radicand is the diagonal entry less `R[k,j] · R[k,j]` for `k`
    /// ascending, each product rounded before it is subtracted; `R[j,j]` is its correctly rounded square
    /// root; and for each `i > j`, `R[j,i]` is the entry above the diagonal at row `j`, column `i`, less
    /// `R[k,j] · R[k,i]` for `k` ascending, divided by `R[j,j]`. Both triangles are read: the lower one only
    /// to check that it mirrors the upper. Where a product or quotient may have underflowed, the same
    /// steps run again with a bound on each entry's loss. A radicand that is certainly not positive
    /// whatever underflow took (a diagonal entry not positive, a radicand beyond the double range, or one
    /// still at or below zero with its whole loss added back) is `NotPositiveDefinite`; one whose sign or
    /// digits the loss leaves in doubt, `2⁻⁵⁰` of it or more, is refused as `PivotUnderflow`, its column.
    /// The answer is the same either way. An entry of `R` off the diagonal that underflow rounds keeps an
    /// absolute error of at most `2⁻¹⁰⁷⁵` at the factor's scale, stated, not refused (`D1000005.1` item 3).
    let factor (a: Matrix) : Result<CholeskyFactor, FactorError> =
        match Factoring.squareAndFinite a with
        | Error e -> Error e
        | Ok(src, o, n) ->
            match firstAsymmetry src o n with
            | Some(i, j) -> Error(FactorError.NotSymmetric(i, j))
            | None ->
                let d, w = Factoring.symmetricScaled src o n

                let result =
                    match eliminate w n false with
                    | r, false -> r
                    | _, true -> fst (eliminate w n true)

                result
                |> Result.map (fun r -> CholeskyFactor(UpperTriangular(Matrix(n, n, Kernels.adopt r)), d))

    /// `x` with `A · x = b`, by `Factoring.solveScaled` with `pre` and `post` both `d`: `Rᵀ · y = 2^q · D · b`
    /// by `UpperTriangular.solveUpperT`'s order and `R · z = y` by `UpperTriangular.solveUpper`'s, then
    /// `x = 2^−q · D · z`, each entry rounded once; where that plain solve would round an entry of `b`,
    /// leave the double range or lose digits to gradual underflow, the same steps over values with their
    /// own exponents. Refused, in this order: a right-hand side of another length (`RightSideLength`), an
    /// entry of it that is not finite (`RightSideNotFinite`), and a solution entry beyond the largest
    /// double (`SolutionOverflow`).
    ///
    /// When the matrix's entries span most of the double range, an entry of the solution very much smaller
    /// than the largest can be lost, though every other entry is right: the factor's own entries that
    /// underflow rounded (`factor`) carry an absolute error the solve cannot see (`D1000005.1` item 3).
    let solve (f: CholeskyFactor) (b: Vector<float>) : Result<Vector<float>, FactorError> =
        let r, o = Kernels.lend f.R.Matrix.Storage
        let n = f.Order

        Factoring.solveScaled
            n
            f.Scales
            f.Scales
            None
            b
            (fun y ly ->
                let z, lz = Factoring.forward r o n y ly
                Factoring.backward r o n z lz)
            (fun y ->
                Factoring.Wide.forward r o n y
                Factoring.Wide.backward r o n y)
