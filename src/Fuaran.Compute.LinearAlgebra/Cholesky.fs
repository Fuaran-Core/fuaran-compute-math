namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

// ============================================================================
//  compute#5 — the Cholesky factorization of a symmetric positive definite
//  matrix, and its solve (docs/decisions/D1000005.1.md).
//
//  The factor is formed at the unit scale: row and column j of the matrix are
//  each multiplied by the power of two 2^d_j that puts the diagonal entry in
//  [1, 4). The scaling is exact and symmetric, it leaves every computed entry
//  the textbook factor's times a power of two, and it keeps every entry of a
//  positive definite matrix's factor below two, so nothing can overflow. The
//  factor keeps the scales beside it, and each solve answers at the matrix's own.
// ============================================================================

/// The two triangular solves both factorizations run, read through `UpperTriangular` rather than copied:
/// a factor never holds a zero diagonal it has not already been refused for, except an LU factor's.
module internal FactorSolves =

    /// The triangular solve's answer as the factorizations' own: its `Singular` is the factor's.
    let solved (r: Result<Vector<float>, LinAlgError>) : Result<float[], FactorError> =
        match r with
        | Ok v -> Ok(Vector.toArray v)
        | Error(LinAlgError.Singular i) -> Error(FactorError.Singular i)
        | Error _ -> invalidOp "a factor's triangular solve refused a checked right-hand side"

    /// `UpperTriangular.solveUpper` over a fresh array.
    let upper (r: UpperTriangular) (b: float[]) : Result<float[], FactorError> =
        UpperTriangular.solveUpper r (Kernels.adopt b) |> solved

    /// `UpperTriangular.solveUpperT` over a fresh array.
    let upperT (r: UpperTriangular) (b: float[]) : Result<float[], FactorError> =
        UpperTriangular.solveUpperT r (Kernels.adopt b) |> solved

/// The Cholesky factor of a symmetric positive definite matrix `A`: the upper-triangular `R`, with a
/// positive diagonal, and the scales `d`, with `D · A · D = Rᵀ · R` for `D = diag(2^d_j)`. Built only by
/// `Cholesky.factor` or the checked wire decoder, so every entry is finite and every diagonal entry
/// positive.
[<Sealed>]
type CholeskyFactor internal (r: UpperTriangular, scales: int[]) =

    /// The order of the matrix factored.
    member _.Order: int = r.Order

    /// `R`, at the unit scale.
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

    /// The Cholesky factor of `a`, after four checks in this order: it is square (`NotSquare`); every
    /// entry is finite (`NotFinite`, the first in column-major order); it is exactly symmetric
    /// (`NotSymmetric`, the first entry below the diagonal that differs from its mirror); it is positive
    /// definite (`NotPositiveDefinite`, the first column whose radicand is not positive).
    ///
    /// The order is stated (`D1000005.1` item 4). Row and column `j` are multiplied by `2^d_j`, the power
    /// that puts the diagonal entry's magnitude in `[1, 4)` (zero for a zero diagonal), each entry rounded
    /// once. Then, for each column `j` ascending, the radicand is the diagonal entry less `R[k,j] · R[k,j]`
    /// for `k` ascending, each product rounded before it is subtracted; `R[j,j]` is its correctly rounded
    /// square root; and for each `i > j`, `R[j,i]` is the entry above the diagonal at row `j`, column `i`,
    /// less `R[k,j] · R[k,i]` for `k` ascending, divided by `R[j,j]`. Both triangles are read: the lower one only to check that it mirrors the upper.
    let factor (a: Matrix) : Result<CholeskyFactor, FactorError> =
        match Factoring.squareAndFinite a with
        | Error e -> Error e
        | Ok(src, o, n) ->
            match firstAsymmetry src o n with
            | Some(i, j) -> Error(FactorError.NotSymmetric(i, j))
            | None ->
                let d = Array.init n (fun j -> Binary.unitScale true (abs src[o + j * n + j]) / 2)

                let w = Factoring.scaled src o n (fun i -> d[i]) (fun j -> d[j])
                let r = Array.zeroCreate<float> (n * n)
                let mutable failed = -1
                let mutable j = 0

                while failed < 0 && j < n do
                    let mutable radicand = w[j * n + j]

                    for k in 0 .. j - 1 do
                        let p = r[j * n + k] * r[j * n + k]
                        radicand <- radicand - p

                    // A NaN radicand fails this test too: it can only come of an entry the matrix's
                    // definiteness has already let grow past the largest double.
                    if radicand > 0.0 then
                        let root = sqrt radicand
                        r[j * n + j] <- root

                        for i in j + 1 .. n - 1 do
                            let mutable t = w[i * n + j]

                            // Unchecked under JavaScript (`Kernels.get`): `r` is this call's own n² array.
                            for k in 0 .. j - 1 do
                                let p = Kernels.get (j * n + k) r * Kernels.get (i * n + k) r
                                t <- t - p

                            r[i * n + j] <- t / root
                    else
                        failed <- j

                    j <- j + 1

                if failed >= 0 then
                    Error(FactorError.NotPositiveDefinite failed)
                else
                    Ok(CholeskyFactor(UpperTriangular(Matrix(n, n, Kernels.adopt r)), d))

    /// `x` with `A · x = b`: `b` scaled to `2^q · D · b`, the `q` putting its largest entry in `[1, 2)`,
    /// then `Rᵀ · y = b` by `UpperTriangular.solveUpperT`'s order and `R · z = y` by
    /// `UpperTriangular.solveUpper`'s, then `x = 2^−q · D · z`, each entry rounded once. Refused, in this
    /// order: a right-hand side of another length (`RightSideLength`), an entry of it that is not finite
    /// (`RightSideNotFinite`), and a solution entry beyond the largest double (`SolutionOverflow`).
    let solve (f: CholeskyFactor) (b: Vector<float>) : Result<Vector<float>, FactorError> =
        Factoring.solveScaled f.Order f.Scales f.Scales b (fun b' ->
            FactorSolves.upperT f.R b' |> Result.bind (FactorSolves.upper f.R))
