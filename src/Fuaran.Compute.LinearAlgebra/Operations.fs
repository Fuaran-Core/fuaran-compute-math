namespace Fuaran.Compute.LinearAlgebra

/// Every public operation of this package with its exactness class (DECISIONS.md D49 item 7, D43's
/// vocabulary), as data a schema walk reads through: a column computed by an operation listed here
/// carries that operation's class. Every operation is `Pinned` — built from `+ − × ÷ √` alone, in one
/// order, with no fused multiply-add and no host mathematics call anywhere — so each answers the same
/// bits on every conformant host. The least-squares accumulator, the solve and the generalised linear
/// models are Fuaran.Compute.Regression's since Phase 632 (DECISIONS.md D75), classified by that
/// package's own table. The suite holds the table to the package's public surface both ways: an operation published without a row, or a row naming nothing
/// published, is red.
[<RequireQualifiedAccess>]
module Operations =

    /// `(operation, class)`, the operation spelled `<Module>.<function>`, in surface order.
    let exactness: (string * Exactness) list =
        [ "Matrix.rows", Exactness.Pinned
          "Matrix.cols", Exactness.Pinned
          "Matrix.dims", Exactness.Pinned
          "Matrix.item", Exactness.Pinned
          "Matrix.init", Exactness.Pinned
          "Matrix.identity", Exactness.Pinned
          "Matrix.ofColumns", Exactness.Pinned
          "Matrix.column", Exactness.Pinned
          "Matrix.columns", Exactness.Pinned
          "Matrix.transpose", Exactness.Pinned
          "Matrix.toColumnMajor", Exactness.Pinned
          "Blas.dot", Exactness.Pinned
          "Blas.axpy", Exactness.Pinned
          "Blas.scale", Exactness.Pinned
          "Blas.add", Exactness.Pinned
          "Blas.sub", Exactness.Pinned
          "Blas.norm2", Exactness.Pinned
          "Blas.gemv", Exactness.Pinned
          "Blas.gemm", Exactness.Pinned
          "Blas.gram", Exactness.Pinned
          "UpperTriangular.ofMatrix", Exactness.Pinned
          "UpperTriangular.toMatrix", Exactness.Pinned
          "UpperTriangular.order", Exactness.Pinned
          "UpperTriangular.solveUpper", Exactness.Pinned
          "UpperTriangular.solveUpperT", Exactness.Pinned
          "Givens.make", Exactness.Pinned
          "Givens.apply", Exactness.Pinned
          "QR.householder", Exactness.Pinned
          "QR.pivoted", Exactness.Pinned
          "LinAlgWire.matrixToJson", Exactness.Pinned
          "LinAlgWire.matrixOfJson", Exactness.Pinned
          "LinAlgWire.encodeMatrix", Exactness.Pinned
          "LinAlgWire.decodeMatrix", Exactness.Pinned
          "Signal.convolve", Exactness.Pinned
          // compute#5 (D1000005.1): the factorizations, their solves and their wire forms.
          "Cholesky.factor", Exactness.Pinned
          "Cholesky.solve", Exactness.Pinned
          "LU.factor", Exactness.Pinned
          "LU.solve", Exactness.Pinned
          "LU.solveTransposed", Exactness.Pinned
          "LU.determinant", Exactness.Pinned
          "LinAlgWire.choleskyToJson", Exactness.Pinned
          "LinAlgWire.choleskyOfJson", Exactness.Pinned
          "LinAlgWire.encodeCholesky", Exactness.Pinned
          "LinAlgWire.decodeCholesky", Exactness.Pinned
          "LinAlgWire.luToJson", Exactness.Pinned
          "LinAlgWire.luOfJson", Exactness.Pinned
          "LinAlgWire.encodeLU", Exactness.Pinned
          "LinAlgWire.decodeLU", Exactness.Pinned
          // compute#6 (D1000006.1): the eigenvalues of a general real matrix.
          "Eigenvalues.ofMatrix", Exactness.Pinned
          "Eigenvalues.ofMatrixWithin", Exactness.Pinned ]

    /// The class of one operation, or `None` for a name this package does not publish.
    let exactnessOf (operation: string) : Exactness option =
        exactness |> List.tryFind (fun (o, _) -> o = operation) |> Option.map snd
