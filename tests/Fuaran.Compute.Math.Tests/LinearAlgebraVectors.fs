namespace Fuaran.Compute.Tests

// ============================================================================
//  Phase 590 — the linear-algebra law vectors: authored hard inputs, each
//  answer computed by calling Fuaran.Compute.LinearAlgebra, rendered through
//  the substrate's one corpus writer (`CorpusFile`, Phase 543's route) into
//  `conformance/laws/linear-algebra-laws.json`.
//
//  The inputs are the ones a port gets wrong: cancellation (a product and a sum
//  fused into one rounding, a fold taken in another order), subnormals,
//  scaling extremes (a norm that a naive sum of squares overflows or flushes),
//  rank deficiency and the refusals. Every float is written as its IEEE-754
//  binary64 bit pattern, so a host compares its answer byte for byte.
//
//  Fable-clean: the node leg (LinearAlgebraNode/) compiles this file and
//  renders the same document under JavaScript, and the suite holds the two
//  renderings and the committed file equal.
// ============================================================================

open System
open Fuaran.Core
open Fuaran.Compute.LinearAlgebra

module LinearAlgebraVectors =

    /// The file this family is written to under `laws/`.
    let fileName = "linear-algebra-laws.json"

    /// An operand.
    type Arg =
        | Scalar of float
        | Vec of float list
        /// Rows, columns, and the elements in column-major order.
        | Mat of rows: int * cols: int * data: float list

    /// One authored case: an operation over named operands.
    type Case =
        { Id: string
          Op: string
          Input: (string * Arg) list }

    /// A float's cell: its bit pattern as sixteen lowercase hex digits, or `nan` for any NaN — the one
    /// NaN every operation answers (DECISIONS.md D49 item 5) has a host-specific bit pattern (.NET's
    /// `Double.NaN` sets the sign bit, JavaScript's does not), so the pattern of a NaN is not compared.
    let hex (x: float) : string =
        if Double.IsNaN x then
            "nan"
        else
            let b = BitConverter.DoubleToInt64Bits x
            let digits = "0123456789abcdef"

            Array.init 16 (fun k -> string digits[int ((b >>> (4 * (15 - k))) &&& 0xFL)])
            |> String.concat ""

    let private dimsCell (d: Dims) : CorpusCell =
        CorpusCell.Row [ "rows", CorpusFile.num d.Rows; "cols", CorpusFile.num d.Cols ]

    let internal floats (xs: float seq) : CorpusCell =
        CorpusCell.List [ for x in xs -> CorpusFile.str (hex x) ]

    let internal matrixCell (m: Matrix) : CorpusCell =
        CorpusCell.Row
            [ "rows", CorpusFile.num m.Rows
              "cols", CorpusFile.num m.Cols
              "data", floats (Matrix.toColumnMajor m) ]

    let internal argCell (a: Arg) : CorpusCell =
        match a with
        | Scalar x -> CorpusFile.str (hex x)
        | Vec xs -> floats xs
        | Mat(r, c, data) -> CorpusCell.Row [ "rows", CorpusFile.num r; "cols", CorpusFile.num c; "data", floats data ]

    let internal errorCell (e: LinAlgError) : CorpusCell =
        match e with
        | LinAlgError.ShapeMismatch(op, l, r) ->
            CorpusCell.Row
                [ "case", CorpusFile.str "shapeMismatch"
                  "operation", CorpusFile.str op
                  "left", dimsCell l
                  "right", dimsCell r ]
        | LinAlgError.Singular i -> CorpusCell.Row [ "case", CorpusFile.str "singular"; "index", CorpusFile.num i ]
        | LinAlgError.RankDeficient r ->
            CorpusCell.Row [ "case", CorpusFile.str "rankDeficient"; "rank", CorpusFile.num r ]
        | LinAlgError.NotFinite(r, c) ->
            CorpusCell.Row
                [ "case", CorpusFile.str "notFinite"
                  "row", CorpusFile.num r
                  "col", CorpusFile.num c ]
        | LinAlgError.NotTriangular(r, c) ->
            CorpusCell.Row
                [ "case", CorpusFile.str "notTriangular"
                  "row", CorpusFile.num r
                  "col", CorpusFile.num c ]
        | LinAlgError.NotConverged n ->
            CorpusCell.Row [ "case", CorpusFile.str "notConverged"; "iterations", CorpusFile.num n ]
        | LinAlgError.InvalidWeight r ->
            CorpusCell.Row [ "case", CorpusFile.str "invalidWeight"; "row", CorpusFile.num r ]
        | LinAlgError.InvalidResponse r ->
            CorpusCell.Row [ "case", CorpusFile.str "invalidResponse"; "row", CorpusFile.num r ]
        | LinAlgError.Separation r -> CorpusCell.Row [ "case", CorpusFile.str "separation"; "row", CorpusFile.num r ]
        | LinAlgError.UnsupportedModel(family, link) ->
            CorpusCell.Row
                [ "case", CorpusFile.str "unsupportedModel"
                  "family", CorpusFile.str family
                  "link", CorpusFile.str link ]
        | LinAlgError.InvalidPower p ->
            CorpusCell.Row [ "case", CorpusFile.str "invalidPower"; "power", CorpusFile.str (hex p) ]
        | LinAlgError.MeanOutOfRange r ->
            CorpusCell.Row [ "case", CorpusFile.str "meanOutOfRange"; "row", CorpusFile.num r ]
        | LinAlgError.InvalidTheta t ->
            CorpusCell.Row [ "case", CorpusFile.str "invalidTheta"; "theta", CorpusFile.str (hex t) ]
        | LinAlgError.ThetaNotConverged k ->
            CorpusCell.Row [ "case", CorpusFile.str "thetaNotConverged"; "alternation", CorpusFile.num k ]

    /// compute#5: a factorization's refusal, its case and fields.
    let internal factorErrorCell (e: FactorError) : CorpusCell =
        let one (case: string) (field: string) (v: int) =
            CorpusCell.Row [ "case", CorpusFile.str case; field, CorpusFile.num v ]

        let two (case: string) (f1: string) (v1: int) (f2: string) (v2: int) =
            CorpusCell.Row [ "case", CorpusFile.str case; f1, CorpusFile.num v1; f2, CorpusFile.num v2 ]

        match e with
        | FactorError.NotSquare d -> CorpusCell.Row [ "case", CorpusFile.str "notSquare"; "dims", dimsCell d ]
        | FactorError.NotFinite(r, c) -> two "notFinite" "row" r "col" c
        | FactorError.NotSymmetric(r, c) -> two "notSymmetric" "row" r "col" c
        | FactorError.NotPositiveDefinite c -> one "notPositiveDefinite" "column" c
        | FactorError.Singular c -> one "singular" "column" c
        | FactorError.GrowthOverflow c -> one "growthOverflow" "column" c
        | FactorError.RightSideLength(o, l) -> two "rightSideLength" "order" o "length" l
        | FactorError.RightSideNotFinite i -> one "rightSideNotFinite" "index" i
        | FactorError.SolutionOverflow i -> one "solutionOverflow" "index" i
        | FactorError.PivotUnderflow c -> one "pivotUnderflow" "column" c

    /// compute#6: an eigenvalue refusal, its case and fields.
    let internal eigenErrorCell (e: EigenError) : CorpusCell =
        match e with
        | EigenError.NotSquare d -> CorpusCell.Row [ "case", CorpusFile.str "notSquare"; "dims", dimsCell d ]
        | EigenError.NotFinite(r, c) ->
            CorpusCell.Row
                [ "case", CorpusFile.str "notFinite"
                  "row", CorpusFile.num r
                  "col", CorpusFile.num c ]
        | EigenError.NotConverged k ->
            CorpusCell.Row [ "case", CorpusFile.str "notConverged"; "iterations", CorpusFile.num k ]
        | EigenError.Overflow k -> CorpusCell.Row [ "case", CorpusFile.str "overflow"; "index", CorpusFile.num k ]

    let private okCell (value: CorpusCell) : CorpusCell =
        CorpusCell.Row [ "verdict", CorpusFile.str "ok"; "value", value ]

    /// An answer or its refusal, the refusal written by `errorOf`.
    let internal answerBy (errorOf: 'E -> CorpusCell) (toCell: 'T -> CorpusCell) (r: Result<'T, 'E>) : CorpusCell =
        match r with
        | Ok v -> okCell (toCell v)
        | Error e -> CorpusCell.Row [ "verdict", CorpusFile.str "error"; "error", errorOf e ]

    let internal answer (toCell: 'T -> CorpusCell) (r: Result<'T, LinAlgError>) : CorpusCell =
        answerBy errorCell toCell r

    let private factorAnswer (toCell: 'T -> CorpusCell) (r: Result<'T, FactorError>) : CorpusCell =
        answerBy factorErrorCell toCell r

    let private determinantCell (d: Determinant) : CorpusCell =
        CorpusCell.Row
            [ "sign", CorpusFile.num d.Sign
              "significand", CorpusFile.str (hex d.Significand)
              "exponent", CorpusFile.num d.Exponent ]

    let private givensCell (g: Givens) : CorpusCell =
        CorpusCell.Row
            [ "cos", CorpusFile.str (hex g.Cos)
              "sin", CorpusFile.str (hex g.Sin)
              "radius", CorpusFile.str (hex g.Radius)
              "identity", CorpusCell.Value(JBool g.IsIdentity) ]

    let private arg (c: Case) (name: string) : Arg =
        match c.Input |> List.tryFind (fun (n, _) -> n = name) with
        | Some(_, a) -> a
        | None -> failwithf "linear-algebra vector %s has no operand %s" c.Id name

    let private scalar c name =
        match arg c name with
        | Scalar x -> x
        | _ -> failwithf "linear-algebra vector %s: %s is not a scalar" c.Id name

    let internal vec c name =
        match arg c name with
        | Vec xs -> Vector.ofList xs
        | _ -> failwithf "linear-algebra vector %s: %s is not a vector" c.Id name

    let internal mat c name =
        match arg c name with
        | Mat(r, k, data) ->
            let a = List.toArray data
            Matrix.init r k (fun i j -> a[j * r + i])
        | _ -> failwithf "linear-algebra vector %s: %s is not a matrix" c.Id name

    let internal vecCell (v: Vector<float>) : CorpusCell = floats (Vector.toArray v)

    let internal ints (xs: int list) : CorpusCell =
        CorpusCell.List [ for x in xs -> CorpusFile.num x ]

    /// compute#6: the eigenvalues, their two parts in the pinned order, and the iterations run.
    let private eigenFields (e: Eigenvalues) : (string * CorpusCell) list =
        [ "real", vecCell e.Real
          "imaginary", vecCell e.Imaginary
          "iterations", CorpusFile.num e.Iterations ]

    /// compute#6: a run's steps before its answer, one record a component in the components' order: its
    /// rows, the balancing's exponents and sweeps, the Hessenberg form of its balanced block, and each
    /// split as the iterations run so far on the component, the last row of the block split off (counted
    /// within the component) and its order.
    let private stepsCell (e: Eigenvalues, steps: EigenSteps[]) : CorpusCell =
        CorpusCell.Row(
            [ "components",
              CorpusCell.List
                  [ for s in steps ->
                        CorpusCell.Row
                            [ "rows", ints (List.ofArray s.Rows)
                              "shifts", ints (List.ofArray s.Shifts)
                              "sweeps", CorpusFile.num s.Sweeps
                              "hessenberg", floats s.Hessenberg
                              "splits",
                              CorpusCell.List
                                  [ for k in 0 .. s.Splits.Length / 3 - 1 ->
                                        CorpusCell.Row
                                            [ "iterations", CorpusFile.num s.Splits[3 * k]
                                              "row", CorpusFile.num s.Splits[3 * k + 1]
                                              "order", CorpusFile.num s.Splits[3 * k + 2] ] ] ] ] ]
            @ eigenFields e
        )

    let private pivotedCell (q: PivotedQR) : CorpusCell =
        CorpusCell.Row
            [ "r", matrixCell (UpperTriangular.toMatrix q.R)
              "permutation", ints q.Permutation
              "rank", CorpusFile.num q.Rank
              "aliased", ints q.Aliased ]

    /// The reference answer for one case, by calling the package.
    let expected (c: Case) : CorpusCell =
        match c.Op with
        | "dot" -> Blas.dot (vec c "x") (vec c "y") |> answer (hex >> CorpusFile.str)
        | "axpy" -> Blas.axpy (scalar c "a") (vec c "x") (vec c "y") |> answer vecCell
        | "scale" -> Blas.scale (scalar c "a") (vec c "x") |> Ok |> answer vecCell
        | "add" -> Blas.add (vec c "x") (vec c "y") |> answer vecCell
        | "sub" -> Blas.sub (vec c "x") (vec c "y") |> answer vecCell
        | "norm2" -> Blas.norm2 (vec c "x") |> Ok |> answer (hex >> CorpusFile.str)
        | "gemv" -> Blas.gemv (mat c "a") (vec c "x") |> answer vecCell
        | "gemm" -> Blas.gemm (mat c "a") (mat c "b") |> answer matrixCell
        | "gram" -> Blas.gram (mat c "a") |> Ok |> answer matrixCell
        | "transpose" -> Matrix.transpose (mat c "a") |> Ok |> answer matrixCell
        | "ofMatrix" ->
            UpperTriangular.ofMatrix (mat c "a")
            |> answer (UpperTriangular.toMatrix >> matrixCell)
        | "solveUpper" ->
            UpperTriangular.ofMatrix (mat c "r")
            |> Result.bind (fun r -> UpperTriangular.solveUpper r (vec c "b"))
            |> answer vecCell
        | "solveUpperT" ->
            UpperTriangular.ofMatrix (mat c "r")
            |> Result.bind (fun r -> UpperTriangular.solveUpperT r (vec c "b"))
            |> answer vecCell
        | "givens" -> Givens.make (scalar c "a") (scalar c "b") |> Ok |> answer givensCell
        | "givensApply" ->
            let x, y =
                Givens.apply (Givens.make (scalar c "a") (scalar c "b")) (scalar c "x") (scalar c "y")

            Ok [ x; y ] |> answer floats
        | "householder" -> QR.householder (mat c "a") |> answer (UpperTriangular.toMatrix >> matrixCell)
        | "pivoted" -> QR.pivoted (mat c "a") |> answer pivotedCell
        | "convolve" -> Signal.convolve (vec c "x") (vec c "y") |> Ok |> answer vecCell
        // compute#5 (D1000005.1): a factor is written as its wire value, which is its whole state.
        | "cholesky" ->
            Cholesky.factor (mat c "a")
            |> factorAnswer (LinAlgWire.choleskyToJson >> CorpusCell.Value)
        | "choleskySolve" ->
            Cholesky.factor (mat c "a")
            |> Result.bind (fun f -> Cholesky.solve f (vec c "b"))
            |> factorAnswer vecCell
        | "lu" -> LU.factor (mat c "a") |> factorAnswer (LinAlgWire.luToJson >> CorpusCell.Value)
        | "luSolve" ->
            LU.factor (mat c "a")
            |> Result.bind (fun f -> LU.solve f (vec c "b"))
            |> factorAnswer vecCell
        | "luSolveTransposed" ->
            LU.factor (mat c "a")
            |> Result.bind (fun f -> LU.solveTransposed f (vec c "b"))
            |> factorAnswer vecCell
        | "luDeterminant" ->
            LU.factor (mat c "a")
            |> Result.map LU.determinant
            |> factorAnswer determinantCell
        // compute#6 (D1000006.1): the eigenvalues, at the standing cap, at a given one, and with their steps.
        | "eigenvalues" ->
            Eigenvalues.ofMatrix (mat c "a")
            |> answerBy eigenErrorCell (eigenFields >> CorpusCell.Row)
        | "eigenvaluesWithin" ->
            Eigenvalues.ofMatrixWithin (int (scalar c "cap")) (mat c "a")
            |> answerBy eigenErrorCell (eigenFields >> CorpusCell.Row)
        | "eigenvalueSteps" ->
            let a = mat c "a"

            Eigenvalues.solveBy Eigenvalues.standingCap false true a
            |> answerBy eigenErrorCell stepsCell
        | other -> failwithf "linear-algebra vector %s: no operation %s" c.Id other

    // ---- the authored inputs ---------------------------------------------------------------------

    /// `1 + 2⁻³⁰`: squared, `1 + 2⁻²⁹ + 2⁻⁶⁰`, which rounds to `1 + 2⁻²⁹`.
    let private fa = 1.0 + 1.0 / 1073741824.0

    /// `−(1 + 2⁻²⁹)`: added to the rounded square above, exactly zero; to the fused one, `2⁻⁶⁰`.
    let private fc = -(1.0 + 1.0 / 536870912.0)

    /// `2¹⁰⁰⁰`, by exact doublings.
    let private p1000 = List.fold (fun p _ -> p * 2.0) 1.0 [ 1..1000 ]
    let private tiny = Double.Epsilon

    /// `2⁻⁵⁴⁰`, whose square, `2⁻¹⁰⁸⁰`, rounds to zero.
    let private m540 = List.fold (fun p _ -> p * 0.5) 1.0 [ 1..540 ]

    /// compute#6: `2⁻⁹⁷¹` and `2⁻⁹⁷²`. Twice the first, times `2⁻⁵²`, is the least normal double; twice the
    /// second, times `2⁻⁵²`, is half of it.
    let private m971 = List.fold (fun p _ -> p * 0.5) 1.0 [ 1..971 ]

    let private m972 = m971 * 0.5
    let private inf = Double.PositiveInfinity
    let private nan = Double.NaN

    /// `2⁻⁵²`: one above `1` is `1 + epsilon`, the next double.
    let private epsilon = 1.0 / 4503599627370496.0

    /// The Hilbert matrix of order `n`, `1 / (i + j + 1)`, each entry one correctly rounded quotient.
    let private hilbert (n: int) : Arg =
        Mat(
            n,
            n,
            [ for j in 0 .. n - 1 do
                  for i in 0 .. n - 1 -> 1.0 / float (i + j + 1) ]
        )

    /// compute#6: a square matrix from its rows.
    let private square (rows: float list list) : Arg =
        let n = rows.Length
        Mat(n, n, [ for j in 0 .. n - 1 -> [ for r in rows -> r[j] ] ] |> List.concat)

    /// compute#6 review: a row of its own, `5`, with links of `1e300` into the cyclic shift of order four
    /// below it. The shift is refused or answered as it is alone; the links are not read.
    let private linked: Arg =
        Mat(
            5,
            5,
            [ for j in 0..4 ->
                  [ for i in 0..4 ->
                        if i = 0 && j = 0 then 5.0
                        elif i = 0 then 1e300
                        elif j = 0 then 0.0
                        elif i - 1 = j % 4 then 1.0
                        else 0.0 ] ]
            |> List.concat
        )

    /// compute#6 review: the general matrix of order four, and below it, joined by nothing, the cyclic shift
    /// of order four.
    let private after: Arg =
        let general =
            [ [ 4.0; 1.0; -2.0; 2.0 ]
              [ 1.0; 2.0; 0.0; 1.0 ]
              [ -2.0; 0.0; 3.0; -2.0 ]
              [ 2.0; 1.0; -2.0; -1.0 ] ]

        Mat(
            8,
            8,
            [ for j in 0..7 ->
                  [ for i in 0..7 ->
                        if i < 4 && j < 4 then general[i][j]
                        elif i >= 4 && j >= 4 && i - 4 = (j - 3) % 4 then 1.0
                        else 0.0 ] ]
            |> List.concat
        )

    /// compute#6: the cyclic shift of order `n`, a one below each diagonal entry and one in the corner. Its
    /// eigenvalues are the `n`-th roots of one, and the plain double shift leaves it as it is.
    let private cyclic (n: int) : Arg =
        Mat(
            n,
            n,
            [ for j in 0 .. n - 1 -> [ for i in 0 .. n - 1 -> if i = (j + 1) % n then 1.0 else 0.0 ] ]
            |> List.concat
        )

    /// compute#6: the companion matrix of the monic polynomial with the given roots: ones below the
    /// diagonal and the negated coefficients, lowest first, down the last column. The coefficients are
    /// formed in doubles, one root at a time, each product rounded before it is subtracted.
    let private companion (roots: float list) : Arg =
        let mutable c = [| 1.0 |]

        for r in roots do
            let next = Array.append [| 0.0 |] c

            for i in 0 .. next.Length - 2 do
                let p = r * next[i + 1]
                next[i] <- next[i] - p

            c <- next

        let n = roots.Length

        Mat(
            n,
            n,
            [ for j in 0 .. n - 1 ->
                  [ for i in 0 .. n - 1 ->
                        if j = n - 1 then -c[i]
                        elif i = j + 1 then 1.0
                        else 0.0 ] ]
            |> List.concat
        )

    /// compute#6: the tridiagonal chain of order `n` with `2⁵⁰⁰` above the diagonal and `2⁻⁵⁰⁰` below it. A
    /// similarity by powers of two makes every entry one, so its eigenvalues are `2 · cos(kπ / (n + 1))`.
    let private chain (n: int) : Arg =
        let up = List.fold (fun p _ -> p * 2.0) 1.0 [ 1..500 ]
        let down = List.fold (fun p _ -> p * 0.5) 1.0 [ 1..500 ]

        Mat(
            n,
            n,
            [ for j in 0 .. n - 1 ->
                  [ for i in 0 .. n - 1 ->
                        if j = i + 1 then up
                        elif i = j + 1 then down
                        else 0.0 ] ]
            |> List.concat
        )

    let internal case (id: string) (op: string) (input: (string * Arg) list) : Case =
        { Id = id; Op = op; Input = input }

    /// Every authored case, in file order.
    let cases: Case list =
        [ // cancellation: a fused multiply-add answers 2⁻⁶⁰ where the pinned two roundings answer +0
          case "dot-fma-witness" "dot" [ "x", Vec [ 1.0; fa ]; "y", Vec [ fc; fa ] ]
          case "axpy-fma-witness" "axpy" [ "a", Scalar fa; "x", Vec [ fa ]; "y", Vec [ fc ] ]
          case "gemv-fma-witness" "gemv" [ "a", Mat(1, 2, [ 1.0; fa ]); "x", Vec [ fc; fa ] ]
          case "gemm-fma-witness" "gemm" [ "a", Mat(1, 2, [ 1.0; fa ]); "b", Mat(2, 1, [ fc; fa ]) ]
          // cancellation: the fold is left to right, so a large term absorbs a small one first
          case "dot-absorbed-then-cancelled" "dot" [ "x", Vec [ 1e16; 1.0; -1e16 ]; "y", Vec [ 1.0; 1.0; 1.0 ] ]
          case "dot-order-pinned" "dot" [ "x", Vec [ 1.0; 1e100; 1.0; -1e100 ]; "y", Vec [ 1.0; 1.0; 1.0; 1.0 ] ]
          case
              "gemv-order-pinned"
              "gemv"
              [ "a", Mat(2, 3, [ 1e16; 1.0; 1.0; 1e16; -1e16; -1e16 ])
                "x", Vec [ 1.0; 1.0; 1.0 ] ]
          case
              "gemm-overflow-cancels-to-nan"
              "gemm"
              [ "a", Mat(1, 2, [ 1e300; 1e300 ]); "b", Mat(2, 1, [ 1e10; -1e10 ]) ]
          case "sub-self-is-positive-zero" "sub" [ "x", Vec [ 1.5; -0.0; 1e300 ]; "y", Vec [ 1.5; -0.0; 1e300 ] ]
          case "add-signed-zeros" "add" [ "x", Vec [ -0.0; -0.0 ]; "y", Vec [ -0.0; 0.0 ] ]
          case "dot-empty-is-positive-zero" "dot" [ "x", Vec []; "y", Vec [] ]
          case "dot-infinities-cancel-to-nan" "dot" [ "x", Vec [ inf; 1.0 ]; "y", Vec [ 1.0; -inf ] ]
          // subnormals
          case "dot-subnormal-products" "dot" [ "x", Vec [ 1e-160; tiny ]; "y", Vec [ 1e-160; 0.5 ] ]
          case "scale-into-subnormal" "scale" [ "a", Scalar 1e-300; "x", Vec [ 1e-10; -3e-15; 1.0 ] ]
          case "norm2-least-subnormals" "norm2" [ "x", Vec [ tiny; tiny ] ]
          case "norm2-tiny" "norm2" [ "x", Vec [ 1e-200; -1e-200 ] ]
          case "gemv-subnormal" "gemv" [ "a", Mat(2, 2, [ tiny; 1e-310; 2.0; -0.5 ]); "x", Vec [ 0.5; tiny ] ]
          case "givens-tiny" "givens" [ "a", Scalar 1e-300; "b", Scalar -1e-300 ]
          // scaling extremes
          case "norm2-huge" "norm2" [ "x", Vec [ 1e300; 1e300 ] ]
          case "norm2-pythagorean-scaled" "norm2" [ "x", Vec [ 3.0 * p1000; -4.0 * p1000 ] ]
          case "norm2-overflows-honestly" "norm2" [ "x", Vec [ Double.MaxValue; Double.MaxValue ] ]
          case "norm2-infinity" "norm2" [ "x", Vec [ 1.0; -inf ] ]
          case "norm2-nan-beats-infinity" "norm2" [ "x", Vec [ inf; nan ] ]
          case "norm2-empty" "norm2" [ "x", Vec [] ]
          case "norm2-signed-zeros" "norm2" [ "x", Vec [ -0.0; 0.0 ] ]
          case "norm2-mixed-scales" "norm2" [ "x", Vec [ 1e-300; 1.0; 1e300 ] ]
          case "givens-huge" "givens" [ "a", Scalar 1e300; "b", Scalar 1e300 ]
          case "givens-negative-a" "givens" [ "a", Scalar -3.0; "b", Scalar 4.0 ]
          case "givens-identity" "givens" [ "a", Scalar -2.0; "b", Scalar 0.0 ]
          case "givens-identity-negative-zero" "givens" [ "a", Scalar 3.0; "b", Scalar -0.0 ]
          case "givens-apply" "givensApply" [ "a", Scalar 3.0; "b", Scalar 4.0; "x", Scalar 3.0; "y", Scalar 4.0 ]
          case
              "givens-apply-identity-keeps-infinity"
              "givensApply"
              [ "a", Scalar 1.0; "b", Scalar 0.0; "x", Scalar -0.0; "y", Scalar inf ]
          case
              "solveUpper-ill-scaled"
              "solveUpper"
              [ "r", Mat(2, 2, [ 1e-300; 0.0; 1.0; 1e300 ]); "b", Vec [ 1.0; 1.0 ] ]
          case
              "solveUpper-order-pinned"
              "solveUpper"
              [ "r", Mat(3, 3, [ 1.0; 0.0; 0.0; 1.0; 1.0; 0.0; 1.0; 0.0; 1.0 ])
                "b", Vec [ 1.0; 1e16; -1e16 ] ]
          case
              "solveUpperT-order-pinned"
              "solveUpperT"
              [ "r", Mat(3, 3, [ 1.0; 0.0; 0.0; 1e16; 1.0; 0.0; 1.0; 0.0; 1.0 ])
                "b", Vec [ 1.0; 1.0; 1.0 ] ]
          // rank deficiency
          case "gram-rank-deficient" "gram" [ "a", Mat(3, 2, [ 1.0; 2.0; 3.0; 1.0; 2.0; 3.0 ]) ]
          case
              "solveUpper-singular-lowest-index"
              "solveUpper"
              [ "r", Mat(3, 3, [ 1.0; 0.0; 0.0; 2.0; 0.0; 0.0; 3.0; 4.0; 0.0 ])
                "b", Vec [ 1.0; 1.0; 1.0 ] ]
          case "solveUpperT-singular" "solveUpperT" [ "r", Mat(2, 2, [ 0.0; 0.0; 1.0; 1.0 ]); "b", Vec [ 1.0; 1.0 ] ]
          // the refusals
          case "ofMatrix-not-square" "ofMatrix" [ "a", Mat(2, 3, [ 1.0; 0.0; 1.0; 1.0; 1.0; 1.0 ]) ]
          case "ofMatrix-not-finite" "ofMatrix" [ "a", Mat(2, 2, [ 1.0; 0.0; nan; 1.0 ]) ]
          case "ofMatrix-not-triangular" "ofMatrix" [ "a", Mat(2, 2, [ 1.0; 1e-300; 0.0; 1.0 ]) ]
          case "ofMatrix-negative-zero-below" "ofMatrix" [ "a", Mat(2, 2, [ 1.0; -0.0; 2.0; 3.0 ]) ]
          case "dot-shape-mismatch" "dot" [ "x", Vec [ 1.0 ]; "y", Vec [ 1.0; 2.0 ] ]
          case "gemv-shape-mismatch" "gemv" [ "a", Mat(2, 2, [ 1.0; 2.0; 3.0; 4.0 ]); "x", Vec [ 1.0 ] ]
          case "gemm-shape-mismatch" "gemm" [ "a", Mat(1, 2, [ 1.0; 2.0 ]); "b", Mat(1, 2, [ 1.0; 2.0 ]) ]
          case "solveUpper-shape-mismatch" "solveUpper" [ "r", Mat(1, 1, [ 1.0 ]); "b", Vec [ 1.0; 2.0 ] ]
          // shapes at the edge, NaN, the transpose
          case "gemv-no-columns" "gemv" [ "a", Mat(2, 0, []); "x", Vec [] ]
          case "gemm-no-inner" "gemm" [ "a", Mat(2, 0, []); "b", Mat(0, 3, []) ]
          case "gemv-nan-reaches-every-row" "gemv" [ "a", Mat(2, 2, [ 1.0; 2.0; 3.0; 4.0 ]); "x", Vec [ nan; 1.0 ] ]
          case "transpose" "transpose" [ "a", Mat(2, 3, [ 1.0; -0.0; tiny; inf; 5.0; 6.0 ]) ]
          // Phase 591 — the batch factorizations. The streaming QR's state, fit and wire form are
          // `RegressionVectors`' since Phase 632.
          case "householder-signs-normalised" "householder" [ "a", Mat(3, 2, [ -3.0; 4.0; 0.0; 1.0; -2.0; 2.0 ]) ]
          case "householder-wide" "householder" [ "a", Mat(1, 2, [ -2.0; 3.0 ]) ]
          case "pivoted-duplicate-column" "pivoted" [ "a", Mat(3, 3, [ 1.0; 0.0; 1.0; 2.0; 1.0; 0.0; 2.0; 1.0; 0.0 ]) ]
          case "pivoted-largest-first" "pivoted" [ "a", Mat(2, 3, [ 1.0; 0.0; 0.0; 5.0; 3.0; 4.0 ]) ]
          // Phase 780 — a Householder `v · v` that overflows or leaves the normal range is formed from `v`
          // divided by its column's largest entry. Before it, the near-overflow and the 1e-170 rows were
          // refused `notFinite` and the 1e-160 dense row lost five digits to a subnormal `v · v`.
          case
              "householder-near-overflow"
              "householder"
              [ "a", Mat(3, 2, [ 1e160; 2e160; 3e160; 3e160; 4e160; 5e160 ]) ]
          case
              "householder-near-underflow"
              "householder"
              [ "a", Mat(3, 2, [ 1e-160; 2e-160; 3e-160; 3e-160; 4e-160; 5e-160 ]) ]
          case "householder-identity-1e160" "householder" [ "a", Mat(2, 2, [ 1e160; 0.0; 0.0; 1e160 ]) ]
          case "householder-identity-1e-160" "householder" [ "a", Mat(2, 2, [ 1e-160; 0.0; 0.0; 1e-160 ]) ]
          case "householder-identity-1e-170" "householder" [ "a", Mat(2, 2, [ 1e-170; 0.0; 0.0; 1e-170 ]) ]
          case "pivoted-near-overflow" "pivoted" [ "a", Mat(3, 2, [ 1e160; 2e160; 3e160; 3e160; 4e160; 5e160 ]) ]
          case "pivoted-near-underflow" "pivoted" [ "a", Mat(3, 2, [ 1e-160; 2e-160; 3e-160; 3e-160; 4e-160; 5e-160 ]) ]
          // compute#3 — the convolution, a direct sum in index order (D1000003.1).
          case "convolve-polynomial-product" "convolve" [ "x", Vec [ 1.0; 2.0 ]; "y", Vec [ 3.0; 1.0; 1.0 ] ]
          case "convolve-order-pinned" "convolve" [ "x", Vec [ 1.0; 1e16; -1e16 ]; "y", Vec [ 1.0; 1.0; 1.0 ] ]
          case "convolve-order-pinned-swapped" "convolve" [ "x", Vec [ 1.0; 1.0; 1.0 ]; "y", Vec [ 1.0; 1e16; -1e16 ] ]
          case "convolve-empty" "convolve" [ "x", Vec []; "y", Vec [ 1.0; 2.0 ] ]
          case "convolve-impulse-shifts" "convolve" [ "x", Vec [ 0.0; 0.0; 1.0 ]; "y", Vec [ 1.5; -2.5; 4.0 ] ]
          case "convolve-signed-zeros" "convolve" [ "x", Vec [ -0.0 ]; "y", Vec [ -0.0; 1.0 ] ]
          case "convolve-infinity-into-nan" "convolve" [ "x", Vec [ inf; 1.0 ]; "y", Vec [ 1.0; 0.0 ] ]
          case "convolve-subnormal-products" "convolve" [ "x", Vec [ 1e-160; tiny ]; "y", Vec [ 1e-160; 0.5 ] ]
          case "convolve-two-stays" "convolve" [ "x", Vec [ 0.0; 0.25; 0.5; 0.25 ]; "y", Vec [ 0.0; 0.25; 0.5; 0.25 ] ]
          // compute#5 — the Cholesky factorization and its solve (D1000005.1).
          case "cholesky-2x2" "cholesky" [ "a", Mat(2, 2, [ 4.0; 2.0; 2.0; 3.0 ]) ]
          case "choleskySolve-2x2" "choleskySolve" [ "a", Mat(2, 2, [ 4.0; 2.0; 2.0; 3.0 ]); "b", Vec [ 1.0; 2.0 ] ]
          case "cholesky-1x1" "cholesky" [ "a", Mat(1, 1, [ 9.0 ]) ]
          case "choleskySolve-1x1" "choleskySolve" [ "a", Mat(1, 1, [ 9.0 ]); "b", Vec [ -3.0 ] ]
          case "cholesky-empty" "choleskySolve" [ "a", Mat(0, 0, []); "b", Vec [] ]
          case "cholesky-hilbert-8" "cholesky" [ "a", hilbert 8 ]
          case "choleskySolve-hilbert-8" "choleskySolve" [ "a", hilbert 8; "b", Vec(List.replicate 8 1.0) ]
          case "cholesky-negative-zero-is-symmetric" "cholesky" [ "a", Mat(2, 2, [ 1.0; -0.0; 0.0; 1.0 ]) ]
          case "cholesky-not-square" "cholesky" [ "a", Mat(2, 3, [ 1.0; 0.0; 0.0; 1.0; 0.0; 0.0 ]) ]
          case "cholesky-not-finite" "cholesky" [ "a", Mat(2, 2, [ 1.0; inf; inf; 1.0 ]) ]
          case "cholesky-not-symmetric" "cholesky" [ "a", Mat(2, 2, [ 2.0; 1.0 + epsilon; 1.0; 2.0 ]) ]
          case
              "cholesky-not-positive-definite"
              "cholesky"
              [ "a", Mat(3, 3, [ 4.0; 2.0; 0.0; 2.0; 1.0; 0.0; 0.0; 0.0; 1.0 ]) ]
          case "cholesky-indefinite" "cholesky" [ "a", Mat(2, 2, [ 1.0; 2.0; 2.0; 1.0 ]) ]
          case "cholesky-negative-diagonal" "cholesky" [ "a", Mat(2, 2, [ -1.0; 0.0; 0.0; 1.0 ]) ]
          case
              "choleskySolve-near-overflow"
              "choleskySolve"
              [ "a", Mat(2, 2, [ 1e308; 5e307; 5e307; 1e308 ]); "b", Vec [ 1e308; -1e308 ] ]
          case
              "choleskySolve-spanning-diagonal"
              "choleskySolve"
              [ "a", Mat(2, 2, [ 1e300; 0.0; 0.0; 1e-300 ]); "b", Vec [ 1.0; 1e-20 ] ]
          case "choleskySolve-subnormal-answered" "choleskySolve" [ "a", Mat(1, 1, [ 1e-310 ]); "b", Vec [ 1e-20 ] ]
          case "choleskySolve-subnormal-overflows" "choleskySolve" [ "a", Mat(1, 1, [ 1e-310 ]); "b", Vec [ 1.0 ] ]
          case "choleskySolve-least-subnormal" "choleskySolve" [ "a", Mat(1, 1, [ tiny ]); "b", Vec [ tiny ] ]
          case "choleskySolve-right-side-length" "choleskySolve" [ "a", Mat(1, 1, [ 1.0 ]); "b", Vec [ 1.0; 2.0 ] ]
          case
              "choleskySolve-right-side-not-finite"
              "choleskySolve"
              [ "a", Mat(2, 2, [ 2.0; 0.0; 0.0; 2.0 ]); "b", Vec [ 1.0; nan ] ]
          // compute#5 — the LU factorization with partial pivoting, its solves and its determinant.
          case
              "lu-pivot-tie-keeps-the-lowest-row"
              "lu"
              [ "a", Mat(3, 3, [ 0.5; -2.0; 2.0; 1.0; 1.0; 3.0; 4.0; 0.0; 1.0 ]) ]
          case "lu-pivot-tie-no-interchange" "lu" [ "a", Mat(2, 2, [ 1.0; -1.0; 2.0; 3.0 ]) ]
          case
              "luSolve-pivot-tie"
              "luSolve"
              [ "a", Mat(3, 3, [ 0.5; -2.0; 2.0; 1.0; 1.0; 3.0; 4.0; 0.0; 1.0 ])
                "b", Vec [ 1.0; 2.0; 3.0 ] ]
          case "lu-hilbert-8" "lu" [ "a", hilbert 8 ]
          case "luSolve-hilbert-8" "luSolve" [ "a", hilbert 8; "b", Vec(List.replicate 8 1.0) ]
          case "luSolveTransposed-hilbert-8" "luSolveTransposed" [ "a", hilbert 8; "b", Vec(List.replicate 8 1.0) ]
          case "luDeterminant-hilbert-8" "luDeterminant" [ "a", hilbert 8 ]
          case
              "luSolveTransposed-nonsymmetric"
              "luSolveTransposed"
              [ "a", Mat(3, 3, [ 2.0; 4.0; -2.0; 1.0; -6.0; 7.0; 1.0; 0.0; 2.0 ])
                "b", Vec [ 5.0; -2.0; 9.0 ] ]
          case "lu-1x1" "lu" [ "a", Mat(1, 1, [ -3.0 ]) ]
          case "luSolve-1x1" "luSolve" [ "a", Mat(1, 1, [ -3.0 ]); "b", Vec [ 6.0 ] ]
          case "luDeterminant-1x1" "luDeterminant" [ "a", Mat(1, 1, [ -3.0 ]) ]
          case "luDeterminant-empty-is-one" "luDeterminant" [ "a", Mat(0, 0, []) ]
          case "lu-singular-is-factored" "lu" [ "a", Mat(2, 2, [ 1.0; 2.0; 2.0; 4.0 ]) ]
          case "luSolve-singular" "luSolve" [ "a", Mat(2, 2, [ 1.0; 2.0; 2.0; 4.0 ]); "b", Vec [ 1.0; 1.0 ] ]
          case
              "luSolveTransposed-singular"
              "luSolveTransposed"
              [ "a", Mat(2, 2, [ 1.0; 2.0; 2.0; 4.0 ]); "b", Vec [ 1.0; 1.0 ] ]
          case "luDeterminant-singular" "luDeterminant" [ "a", Mat(2, 2, [ 1.0; 2.0; 2.0; 4.0 ]) ]
          case "luSolve-zero-1x1" "luSolve" [ "a", Mat(1, 1, [ -0.0 ]); "b", Vec [ 1.0 ] ]
          case "luDeterminant-signed-zero-pivot-row" "luDeterminant" [ "a", Mat(2, 2, [ -0.0; 1.0; 1.0; 0.0 ]) ]
          case "lu-near-overflow" "lu" [ "a", Mat(2, 2, [ 1e308; 1e308; 1e308; -1e308 ]) ]
          case
              "luSolve-near-overflow"
              "luSolve"
              [ "a", Mat(2, 2, [ 1e308; 1e308; 1e308; -1e308 ]); "b", Vec [ 1e308; 0.0 ] ]
          case "luDeterminant-near-overflow" "luDeterminant" [ "a", Mat(2, 2, [ 1e308; 1e308; 1e308; -1e308 ]) ]
          case
              "luSolve-subnormal-entries"
              "luSolve"
              [ "a", Mat(2, 2, [ 1e-310; 3e-310; 2e-310; 4e-310 ])
                "b", Vec [ 1e-310; 1e-310 ] ]
          case "luDeterminant-subnormal-entries" "luDeterminant" [ "a", Mat(2, 2, [ 1e-310; 3e-310; 2e-310; 4e-310 ]) ]
          case
              "luDeterminant-spanning-diagonal"
              "luDeterminant"
              [ "a", Mat(3, 3, [ p1000; 0.0; 0.0; 0.0; 1.0 / p1000; 0.0; 0.0; 0.0; -3.0 * p1000 ]) ]
          case "luDeterminant-least-subnormals" "luDeterminant" [ "a", Mat(2, 2, [ tiny; 0.0; 0.0; tiny ]) ]
          case "luSolve-answered-near-the-top" "luSolve" [ "a", Mat(1, 1, [ 1e-300 ]); "b", Vec [ 1e7 ] ]
          case "luSolve-solution-overflow" "luSolve" [ "a", Mat(1, 1, [ 1e-300 ]); "b", Vec [ 1e9 ] ]
          case "lu-not-square" "lu" [ "a", Mat(1, 2, [ 1.0; 2.0 ]) ]
          case "lu-not-finite" "lu" [ "a", Mat(2, 2, [ 1.0; 2.0; nan; 4.0 ]) ]
          case "luSolve-right-side-length" "luSolve" [ "a", Mat(2, 2, [ 1.0; 0.0; 0.0; 1.0 ]); "b", Vec [ 1.0 ] ]
          case
              "luSolve-right-side-not-finite"
              "luSolve"
              [ "a", Mat(2, 2, [ 1.0; 0.0; 0.0; 1.0 ]); "b", Vec [ -inf; 1.0 ] ]
          // compute#5 review: no scaling rounds an entry, and no solve answers an intermediate's overflow.
          // [[1e200, 1e200], [0, 1e-200]] by rows: the determinant is one, x is [−1e200, 1e200] and the
          // transposed solve's [1e-200, 0].
          case
              "luDeterminant-column-spanning-the-range"
              "luDeterminant"
              [ "a", Mat(2, 2, [ 1e200; 0.0; 1e200; 1e-200 ]) ]
          case
              "luSolve-column-spanning-the-range"
              "luSolve"
              [ "a", Mat(2, 2, [ 1e200; 0.0; 1e200; 1e-200 ]); "b", Vec [ 1.0; 1.0 ] ]
          case
              "luSolveTransposed-column-spanning-the-range"
              "luSolveTransposed"
              [ "a", Mat(2, 2, [ 1e200; 0.0; 1e200; 1e-200 ]); "b", Vec [ 1.0; 1.0 ] ]
          // [[1e160, 1e160], [0, 1e-160]]: the unit scale would leave 1e-160 subnormal.
          case "luDeterminant-column-scaled-subnormal" "luDeterminant" [ "a", Mat(2, 2, [ 1e160; 0.0; 1e160; 1e-160 ]) ]
          case
              "luSolve-column-scaled-subnormal"
              "luSolve"
              [ "a", Mat(2, 2, [ 1e160; 0.0; 1e160; 1e-160 ]); "b", Vec [ 1.0; 1.0 ] ]
          // [[1e300, 1e100], [0, 1e-210]] with b = [0, 1]: x is [−1e10, 1e210] and the transposed [0, 1e210].
          case
              "luSolve-intermediate-overflow"
              "luSolve"
              [ "a", Mat(2, 2, [ 1e300; 0.0; 1e100; 1e-210 ]); "b", Vec [ 0.0; 1.0 ] ]
          case
              "luSolveTransposed-intermediate-overflow"
              "luSolveTransposed"
              [ "a", Mat(2, 2, [ 1e300; 0.0; 1e100; 1e-210 ]); "b", Vec [ 0.0; 1.0 ] ]
          // The identity with b = [1e200, 1e-200]: x is b.
          case
              "choleskySolve-right-side-spanning-the-range"
              "choleskySolve"
              [ "a", Mat(2, 2, [ 1.0; 0.0; 0.0; 1.0 ]); "b", Vec [ 1e200; 1e-200 ] ]
          case
              "luSolve-right-side-spanning-the-range"
              "luSolve"
              [ "a", Mat(2, 2, [ 1.0; 0.0; 0.0; 1.0 ]); "b", Vec [ 1e200; 1e-200 ] ]
          case
              "luSolveTransposed-right-side-spanning-the-range"
              "luSolveTransposed"
              [ "a", Mat(2, 2, [ 1.0; 0.0; 0.0; 1.0 ]); "b", Vec [ 1e200; 1e-200 ] ]
          // The symmetric scales would round 1e-300 away; only the diagonals below one are lifted instead.
          case "cholesky-off-diagonal-below-the-scales" "cholesky" [ "a", Mat(2, 2, [ 4e300; 1e-300; 1e-300; 1.0 ]) ]
          case
              "choleskySolve-off-diagonal-below-the-scales"
              "choleskySolve"
              [ "a", Mat(2, 2, [ 4e300; 1e-300; 1e-300; 1.0 ]); "b", Vec [ 1.0; 1.0 ] ]
          // [[3, 3], [1e-310, 2e-310]]: the multiplier and its product fall below the double range, and the
          // second pivot, near 1e-310, may have lost more than 2⁻⁵⁰ of itself.
          case "lu-pivot-underflow" "lu" [ "a", Mat(2, 2, [ 3.0; 1e-310; 3.0; 2e-310 ]) ]
          // compute#5 second review. Not positive definite whatever underflow took: R[1,2]² is beyond the
          // double range, so the radicand is −∞ ([[1, 1e-170, 0], [1e-170, 1, 1e200], [0, 1e200, 1]]) ...
          case
              "cholesky-radicand-beyond-the-range"
              "cholesky"
              [ "a", Mat(3, 3, [ 1.0; 1e-170; 0.0; 1e-170; 1.0; 1e200; 0.0; 1e200; 1.0 ]) ]
          // ... and a diagonal entry that is not positive ([[1, 1e-170], [1e-170, 0]]).
          case "cholesky-zero-diagonal-beside-an-underflow" "cholesky" [ "a", Mat(2, 2, [ 1.0; 1e-170; 1e-170; 0.0 ]) ]
          // [[1, 0, 1], [0, 1, t], [1, t, 1]], t = 2⁻⁵⁴⁰: the radicand cancels to zero, less t² which rounds to
          // zero, so underflow alone decides its sign: the elimination cannot tell.
          case
              "cholesky-pivot-underflow"
              "cholesky"
              [ "a", Mat(3, 3, [ 1.0; 0.0; 1.0; 0.0; 1.0; m540; 1.0; m540; 1.0 ]) ]
          // The stated loss: [[2.107e99, 1.47e-225], [1.47e-225, 1.199e-93]] by rows. The multiplier
          // 1.47e-225 / 2.107e99 rounds to zero, so LU answers x₁ ≈ 1.16e-188 where the solution's is about
          // 9.42e44 (Cholesky's answer); x₀ is right.
          case
              "luSolve-multiplier-below-the-range"
              "luSolve"
              [ "a", Mat(2, 2, [ 2.107e99; 1.47e-225; 1.47e-225; 1.199e-93 ])
                "b", Vec [ -1.6185532529913924e276; 1.389348601273302e-281 ] ]
          case
              "choleskySolve-multiplier-below-the-range"
              "choleskySolve"
              [ "a", Mat(2, 2, [ 2.107e99; 1.47e-225; 1.47e-225; 1.199e-93 ])
                "b", Vec [ -1.6185532529913924e276; 1.389348601273302e-281 ] ]
          // compute#6 — the eigenvalues of a general real matrix (D1000006.1).
          case "eigenvalues-empty" "eigenvalues" [ "a", Mat(0, 0, []) ]
          case "eigenvalues-1x1" "eigenvalues" [ "a", Mat(1, 1, [ -3.5 ]) ]
          case "eigenvalues-1x1-negative-zero" "eigenvalues" [ "a", Mat(1, 1, [ -0.0 ]) ]
          case "eigenvalues-2x2-real" "eigenvalues" [ "a", square [ [ 2.0; 1.0 ]; [ 1.0; 2.0 ] ] ]
          // A quarter turn: i and −i, the positive imaginary part first.
          case "eigenvalues-2x2-conjugate-pair" "eigenvalues" [ "a", square [ [ 0.0; -1.0 ]; [ 1.0; 0.0 ] ] ]
          case "eigenvalues-2x2-pair-off-the-axis" "eigenvalues" [ "a", square [ [ 1.0; -2.0 ]; [ 3.0; 0.5 ] ] ]
          // An upper triangle answers its diagonal in order, whatever lies above it.
          case
              "eigenvalues-upper-triangle"
              "eigenvalues"
              [ "a", square [ [ 1.0; 1e300; -1e-300 ]; [ 0.0; -2.0; 5.0 ]; [ 0.0; 0.0; 3.0 ] ] ]
          // A lower triangle: no row reaches back to an earlier one, so every row is a component of its own
          // and the answer is the diagonal, exactly and in order, with no iteration.
          case
              "eigenvalues-lower-triangle"
              "eigenvalues"
              [ "a", square [ [ 1.0; 0.0; 0.0 ]; [ 4.0; -2.0; 0.0 ]; [ -1.0; 5.0; 3.0 ] ] ]
          case
              "eigenvalues-general-4x4"
              "eigenvalues"
              [ "a",
                square
                    [ [ 4.0; 1.0; -2.0; 2.0 ]
                      [ 1.0; 2.0; 0.0; 1.0 ]
                      [ -2.0; 0.0; 3.0; -2.0 ]
                      [ 2.0; 1.0; -2.0; -1.0 ] ] ]
          // Repeated eigenvalues of a matrix that is not defective: 1, 1 and 4.
          case
              "eigenvalues-repeated"
              "eigenvalues"
              [ "a", square [ [ 2.0; 1.0; 1.0 ]; [ 1.0; 2.0; 1.0 ]; [ 1.0; 1.0; 2.0 ] ] ]
          // Defective: the companion matrix of (x − 1)⁴, one Jordan block of order four. Its eigenvalue is
          // found only to about the fourth root of the rounding unit.
          case "eigenvalues-defective" "eigenvalues" [ "a", companion [ 1.0; 1.0; 1.0; 1.0 ] ]
          // Defective with an exact zero eigenvalue: a nilpotent Jordan block, already upper triangular.
          case
              "eigenvalues-nilpotent"
              "eigenvalues"
              [ "a", square [ [ 0.0; 1.0; 0.0 ]; [ 0.0; 0.0; 1.0 ]; [ 0.0; 0.0; 0.0 ] ] ]
          // A companion matrix of high degree: the polynomial with roots 1 to 20 (Wilkinson's), whose
          // roots are famously sensitive to its coefficients.
          case "eigenvalues-companion-degree-20" "eigenvalues" [ "a", companion [ for k in 1..20 -> float k ] ]
          // The cyclic shifts: no eigenvalue splits off until an exceptional shift is taken.
          case "eigenvalues-cyclic-3" "eigenvalues" [ "a", cyclic 3 ]
          case "eigenvalues-cyclic-4" "eigenvalues" [ "a", cyclic 4 ]
          case "eigenvalues-cyclic-24" "eigenvalues" [ "a", cyclic 24 ]
          // The cap is reached: the cyclic shift of order four first splits at its thirteenth iteration, and
          // not within twelve.
          case "eigenvaluesWithin-cap-just-enough" "eigenvaluesWithin" [ "cap", Scalar 13.0; "a", cyclic 4 ]
          case "eigenvaluesWithin-cap-reached" "eigenvaluesWithin" [ "cap", Scalar 12.0; "a", cyclic 4 ]
          case "eigenvaluesWithin-no-iteration-allowed" "eigenvaluesWithin" [ "cap", Scalar 0.0; "a", cyclic 4 ]
          case
              "eigenvaluesWithin-no-iteration-needed"
              "eigenvaluesWithin"
              [ "cap", Scalar 0.0; "a", square [ [ 2.0; 1.0 ]; [ 1.0; 2.0 ] ] ]
          // Badly scaled: the general 4x4 above as D⁻¹·A·D, D = diag(1, 2⁴⁰, 2⁻⁴⁰, 2⁸⁰). The balancing
          // undoes it exactly.
          case
              "eigenvalues-badly-scaled"
              "eigenvalues"
              [ "a",
                square
                    [ [ 4.0
                        1099511627776.0
                        -2.0 / 1099511627776.0
                        2.0 * 1099511627776.0 * 1099511627776.0 ]
                      [ 1.0 / 1099511627776.0; 2.0; 0.0; 1099511627776.0 ]
                      [ -2.0 * 1099511627776.0
                        0.0
                        3.0
                        -2.0 * 1099511627776.0 * 1099511627776.0 * 1099511627776.0 ]
                      [ 2.0 / 1099511627776.0 / 1099511627776.0
                        1.0 / 1099511627776.0
                        -2.0 / 1099511627776.0 / 1099511627776.0 / 1099511627776.0
                        -1.0 ] ] ]
          // A chain no common scale holds: 2⁵⁰⁰ above the diagonal and 2⁻⁵⁰⁰ below. At order 22 the
          // balancing ends of itself; at order 24 it stops at its 256 sweeps, close to it.
          case "eigenvalues-chain-22" "eigenvalues" [ "a", chain 22 ]
          case "eigenvalues-chain-24-balancing-stops" "eigenvalues" [ "a", chain 24 ]
          // One component whose unit scale holds its least subnormal entries exactly (the run in the doubles
          // is tried, and thrown away at the first product with one of them) ...
          case "eigenvalues-unit-scale-exact" "eigenvalues" [ "a", square [ [ tiny; 1.0 ]; [ 1.0; tiny ] ] ]
          // ... and one whose unit scale, a halving, would round them away (the run in the doubles is not
          // tried). Both are answered over values with exponents of their own, to every digit.
          case "eigenvalues-unit-scale-would-round" "eigenvalues" [ "a", square [ [ tiny; 2.0 ]; [ 2.0; tiny ] ] ]
          // One component in which the splitting test's product, 2⁻⁵² times the sum of two diagonal entries,
          // is the least normal double, 2⁻⁵² · 2⁻⁹⁷⁰ (the run in the doubles answers) ...
          case "eigenvalues-product-at-the-least-normal" "eigenvalues" [ "a", square [ [ m971; 1.0 ]; [ 1.0; m971 ] ] ]
          // ... and half of it, 2⁻⁵² · 2⁻⁹⁷¹, which a double does not hold to 53 digits (the run over values
          // with exponents of their own answers).
          case
              "eigenvalues-product-below-the-least-normal"
              "eigenvalues"
              [ "a", square [ [ m972; 1.0 ]; [ 1.0; m972 ] ] ]
          // The largest eigenvalue is the largest double ...
          case
              "eigenvalues-at-the-largest-double"
              "eigenvalues"
              [ "a",
                square
                    [ [ Double.MaxValue / 2.0; Double.MaxValue / 2.0 ]
                      [ Double.MaxValue / 2.0; Double.MaxValue / 2.0 ] ] ]
          // ... and twice it, which no double holds.
          case
              "eigenvalues-overflow"
              "eigenvalues"
              [ "a", square [ [ Double.MaxValue; Double.MaxValue ]; [ Double.MaxValue; Double.MaxValue ] ] ]
          // Entries at both ends of the range in one matrix: no intermediate leaves a range.
          case "eigenvalues-spanning-the-range" "eigenvalues" [ "a", square [ [ 1e300; 1e-300 ]; [ 1e-300; 1e-300 ] ] ]
          case "eigenvalues-spanning-pair" "eigenvalues" [ "a", square [ [ 0.0; -Double.MaxValue ]; [ tiny; 0.0 ] ] ]
          // Answers among the subnormals, each rounded once: 2 and 4 units of the least subnormal, exactly ...
          case
              "eigenvalues-subnormal-exact"
              "eigenvalues"
              [ "a", square [ [ 3.0 * tiny; tiny ]; [ tiny; 3.0 * tiny ] ] ]
          // ... and (3 ± √5) / 2 units, which round to 0 and 3.
          case "eigenvalues-subnormal-rounded" "eigenvalues" [ "a", square [ [ tiny; tiny ]; [ tiny; 2.0 * tiny ] ] ]
          case "eigenvalues-subnormal-pair" "eigenvalues" [ "a", square [ [ tiny; -tiny ]; [ tiny; tiny ] ] ]
          case "eigenvalues-not-square" "eigenvalues" [ "a", Mat(2, 3, [ 1.0; 0.0; 0.0; 1.0; 0.0; 0.0 ]) ]
          case
              "eigenvalues-not-finite-first-in-column-order"
              "eigenvalues"
              [ "a", square [ [ 1.0; inf; 2.0 ]; [ 0.0; 1.0; 0.0 ]; [ nan; 0.0; 1.0 ] ] ]
          // compute#6 review: an entry between two components touches no eigenvalue and is never read. Each
          // of the first four is a triangle with its rows and columns reordered, so it answers its diagonal.
          case
              "eigenvalues-one-way-link-into-a-zero"
              "eigenvalues"
              [ "a", square [ [ 2.0; 0.0; 0.0 ]; [ 0.0; -4.0; 0.0 ]; [ -4.0; -1e20; 0.0 ] ] ]
          case
              "eigenvalues-one-way-link-above-the-diagonal"
              "eigenvalues"
              [ "a", square [ [ -1.0; 0.0; 0.0 ]; [ -4.0; 0.0; 0.0 ]; [ 0.0; 1e20; 1.0 ] ] ]
          case
              "eigenvalues-one-way-link-below-a-zero"
              "eigenvalues"
              [ "a", square [ [ 3.0; 0.0; 0.0 ]; [ -3.0; 0.0; 0.0 ]; [ 0.0; -1e20; -2.0 ] ] ]
          // A chain of integrators: every eigenvalue is zero, exactly, so a reading of stability is right.
          case
              "eigenvalues-chain-of-integrators"
              "eigenvalues"
              [ "a", square [ [ 0.0; 0.0; 0.0 ]; [ 1e12; 0.0; 0.0 ]; [ 4.0; -5.0; 0.0 ] ] ]
          // Two blocks of order two joined by a block of `1e100`: each answers its own eigenvalues, the
          // first (5 ± √33) / 2 and the second ± i.
          case
              "eigenvalues-two-blocks-joined-by-a-huge-block"
              "eigenvalues"
              [ "a",
                square
                    [ [ 1.0; 2.0; 1e100; -1e100 ]
                      [ 3.0; 4.0; 1e100; 1e100 ]
                      [ 0.0; 0.0; 0.0; 1.0 ]
                      [ 0.0; 0.0; -1.0; 0.0 ] ] ]
          // The order: rows 0 and 2 are one component (a rotation, ± 2i) and rows 1 and 3 another (3 and
          // -1). The component of the lowest row comes first, its conjugate pair side by side.
          case
              "eigenvalues-components-interleaved"
              "eigenvalues"
              [ "a",
                square
                    [ [ 0.0; 1e20; 2.0; -1e300 ]
                      [ 0.0; 1.0; 0.0; 2.0 ]
                      [ -2.0; 1e-300; 0.0; 7.0 ]
                      [ 0.0; 2.0; 0.0; 1.0 ] ] ]
          // No link causes a refusal. Links at the largest double beside modest eigenvalues are answered ...
          case
              "eigenvalues-links-at-the-largest-double"
              "eigenvalues"
              [ "a",
                square
                    [ [ 1.0; 0.0; 0.0 ]
                      [ Double.MaxValue; 2.0; 0.0 ]
                      [ -Double.MaxValue; Double.MaxValue; 3.0 ] ] ]
          // ... and an eigenvalue beyond the range is still refused, where it is a component's own.
          case
              "eigenvalues-overflow-of-a-component"
              "eigenvalues"
              [ "a",
                square
                    [ [ 1.0; 0.0; 0.0 ]
                      [ Double.MaxValue; Double.MaxValue; Double.MaxValue ]
                      [ Double.MaxValue; Double.MaxValue; Double.MaxValue ] ] ]
          // A matrix whose links alone are large needs no iteration, so it is answered with none allowed ...
          case
              "eigenvaluesWithin-links-need-no-iteration"
              "eigenvaluesWithin"
              [ "cap", Scalar 0.0
                "a", square [ [ 2.0; 0.0; 0.0 ]; [ 0.0; -4.0; 0.0 ]; [ -4.0; -1e20; 0.0 ] ] ]
          // ... and beside a link of 1e300 the cyclic shift of order four is refused at the cap of twelve
          // and answered at thirteen, exactly as it is alone.
          case "eigenvaluesWithin-cap-reached-beside-a-link" "eigenvaluesWithin" [ "cap", Scalar 12.0; "a", linked ]
          case "eigenvaluesWithin-cap-just-enough-beside-a-link" "eigenvaluesWithin" [ "cap", Scalar 13.0; "a", linked ]
          // The refusal names every iteration run: the four of the general matrix above it, then the twelve
          // the cyclic shift was allowed.
          case "eigenvaluesWithin-cap-reached-after-a-component" "eigenvaluesWithin" [ "cap", Scalar 12.0; "a", after ]
          // The steps: the balancing, the Hessenberg form and each split, a record a component.
          case
              "eigenvalueSteps-components-interleaved"
              "eigenvalueSteps"
              [ "a",
                square
                    [ [ 0.0; 1e20; 2.0; -1e300 ]
                      [ 0.0; 1.0; 0.0; 2.0 ]
                      [ -2.0; 1e-300; 0.0; 7.0 ]
                      [ 0.0; 2.0; 0.0; 1.0 ] ] ]
          case
              "eigenvalueSteps-general-4x4"
              "eigenvalueSteps"
              [ "a",
                square
                    [ [ 4.0; 1.0; -2.0; 2.0 ]
                      [ 1.0; 2.0; 0.0; 1.0 ]
                      [ -2.0; 0.0; 3.0; -2.0 ]
                      [ 2.0; 1.0; -2.0; -1.0 ] ] ]
          case "eigenvalueSteps-cyclic-4" "eigenvalueSteps" [ "a", cyclic 4 ]
          case "eigenvalueSteps-defective" "eigenvalueSteps" [ "a", companion [ 1.0; 1.0; 1.0; 1.0 ] ]
          case
              "eigenvalueSteps-badly-scaled"
              "eigenvalueSteps"
              [ "a",
                square
                    [ [ 1.0; 1048576.0; 0.0 ]
                      [ 1.0 / 1048576.0; 2.0; 1048576.0 ]
                      [ 3.0 / 1048576.0 / 1048576.0; 1.0 / 1048576.0; 3.0 ] ] ]
          case
              "eigenvalueSteps-upper-triangle"
              "eigenvalueSteps"
              [ "a", square [ [ 1.0; 1e300; -1e-300 ]; [ 0.0; -2.0; 5.0 ]; [ 0.0; 0.0; 3.0 ] ] ] ]

    /// One case's row, its answer computed by `expected` — shared with `RegressionVectors` (Phase 632).
    let internal caseCellOf (expected: Case -> CorpusCell) (c: Case) : CorpusCell =
        CorpusCell.Row
            [ "id", CorpusFile.str c.Id
              "op", CorpusFile.str c.Op
              "input", CorpusCell.Row(c.Input |> List.map (fun (n, a) -> n, argCell a))
              "expected", expected c ]

    let private description =
        "The reference answers for Fuaran.Compute.LinearAlgebra over AUTHORED hard inputs (Phases 590 and 591): "
        + "cancellation that a fused multiply-add or a reordered fold would answer differently, subnormals, "
        + "scaling extremes that a naive sum of squares overflows or flushes, rank deficiency, and every "
        + "refusal. Each answer is computed by calling the package, whose every operation runs in the one "
        + "order DECISIONS.md D49 pins, so a conforming host answers each vector byte for byte. A float is "
        + "its IEEE-754 binary64 bit pattern as sixteen lowercase hex digits, or `nan` for any NaN (whose "
        + "pattern is the host's own canonical NaN and is not compared). A matrix is `{ rows, cols, data }` "
        + "with `data` in column-major order; a vector is a list of floats. `op` names the operation "
        + "(`givensApply` makes the rotation from `a` and `b` and applies it to `x` and `y`; `solveUpper` and "
        + "`solveUpperT` build the factor from `r` through the checked `ofMatrix` first). `expected` is "
        + "`{ verdict: ok, value }` or `{ verdict: error, error: { case, … } }`, the error's case and fields "
        + "compared exactly. Phase 591 adds `householder` and `pivoted`, the batch factorizations, pinned in "
        + "their own order and not byte-equal to the streaming least-squares kernel. The elementary "
        + "functions' vectors (Phase 593) are `elementary-laws.json`'s since Phase 630, which moved them with "
        + "`Fuaran.Compute.Elementary`, and the streaming kernel's (`qrAccumulator`, `leastSquares`, "
        + "`accumulatorWire`) are `regression-laws.json`'s since Phase 632, which moved them with "
        + "`Fuaran.Compute.Regression`. Phase 780 adds the batch factorizations near overflow and near "
        + "underflow: where `v · v` is not a normal float, `v` is first divided by the largest magnitude in "
        + "its column, and every other step is unchanged. compute#3 adds `convolve`, the full discrete "
        + "convolution of `x` and `y`: `m + n − 1` entries, entry `k` the sum of `x[i] · y[k − i]` over every `i` "
        + "with both indices in range, `i` ascending from +0, each product rounded before it is added (so the "
        + "two orders of a pair can differ in the last place, and the two `order-pinned` vectors show it). "
        + "compute#5 adds the Cholesky and LU factorizations (D1000005.1): `cholesky` and `lu` answer the factor as "
        + "its wire value, which is its whole state (the factor at the unit scale, its scales and, for LU, its "
        + "interchanges); `choleskySolve`, `luSolve` and `luSolveTransposed` factor `a` and solve for `b`; "
        + "`luDeterminant` answers `{ sign, significand, exponent }`, the determinant being sign times "
        + "significand times two to the exponent. A refusal is `{ case, … }` with the factorizations' own cases. "
        + "No scaling rounds an entry: where a column's unit scale, or the symmetric one, would, another "
        + "exact scale is taken, and where a solve at the unit scale would round an entry of `b`, leave the "
        + "double range or lose digits to gradual underflow, it runs over values with exponents of their own; "
        + "a pivot that gradual underflow may have robbed of `2⁻⁵⁰` of itself is refused as `pivotUnderflow`. "
        + "An entry of a factor off its pivots that gradual underflow rounds is not refused, so where the "
        + "matrix's entries span most of the double range a solution entry very much smaller than the "
        + "largest can be lost (`luSolve-multiplier-below-the-range`). "
        + "compute#6 adds the eigenvalues of a general real matrix (D1000006.1): `eigenvalues` answers "
        + "`{ real, imaginary, iterations }`, eigenvalue `k` being `real[k] + i · imaginary[k]`, in the method's "
        + "own pinned order: the strongly connected components of the matrix's non-zero pattern in the order of "
        + "their lowest rows, each filling adjacent positions with its own eigenvalues down the diagonal of the "
        + "form the iteration reaches on its rows and columns taken ascending (a triangle, in any simultaneous "
        + "order of its rows and columns, answers its diagonal exactly). An entry between two components is "
        + "never read. A complex eigenvalue sits beside its exact conjugate with the positive imaginary part "
        + "first, and no zero is negative; `iterations` is every QR iteration run. `eigenvaluesWithin` runs the "
        + "same method with `cap` iterations allowed on a component between one split and the next. "
        + "`eigenvalueSteps` answers the run's steps before its answer, as `components`, one record a component "
        + "in their order: `rows`, its rows in the matrix, ascending; `shifts`, the balancing's exponents `d` "
        + "(the block reduced is `b[i,j] · 2^(d[j] − d[i])`, `b` the component's own block); `sweeps`, the "
        + "balancing sweeps run; `hessenberg`, the Hessenberg form of the balanced block, column-major; and "
        + "`splits`, one `{ iterations, row, order }` a split: the iterations run so far on the component, the "
        + "last row of the block split off, counted within the component, and its order. The method is defined in "
        + "53-digit arithmetic with an unbounded exponent, each part rounded to a double once at the end, so a "
        + "vector's answer is the same whether a host runs it in doubles at an exact scale or over values with "
        + "exponents of their own. A refusal is `{ case, … }` with the eigenvalues' own cases: `notSquare`, "
        + "`notFinite` (the first in column-major order), `notConverged` (every iteration run, on the "
        + "components before the one that stalled and on it) and `overflow` "
        + "(the lowest position whose eigenvalue is beyond the largest double)."

    /// The family's document as the one corpus writer renders it.
    let render () : string =
        CorpusFile.render
            { Head =
                [ "family", CorpusFile.str "linearAlgebra"
                  "description", CorpusFile.str description ]
              Items = "vectors"
              Rows = cases |> List.map (caseCellOf expected) }

    /// compute#6 (D1000006.1 item 12): the cost of the eigenvalues on this host, in milliseconds a call, the
    /// fastest of `repeats` calls at each `order`, timed by `now` (milliseconds), with the iterations run.
    /// The matrix is fixed, so every host times the same arithmetic: `Eigenvalues.ofMatrix` in the doubles,
    /// the same run over values with exponents of their own, and the batch QR, whose reflection the
    /// reduction shares.
    let eigenCost (now: unit -> float) (orders: int list) (repeats: int) : (string * float) list =
        let fastest (f: unit -> unit) =
            let mutable best = Double.MaxValue

            for _ in 1..repeats do
                let t0 = now ()
                f ()
                let t = now () - t0

                if t < best then
                    best <- t

            best

        [ for n in orders do
              let a =
                  Matrix.init n n (fun i j -> float ((i * 37 + j * 11 + i * j) % 101) / 101.0 - 0.5)

              let cap = 30 * max 10 n

              let iterations =
                  match Eigenvalues.ofMatrix a with
                  | Ok e -> e.Iterations
                  | Error e -> failwithf "the cost matrix was refused: %A" e

              let at (name: string) = sprintf "%s %dx%d" name n n
              yield at "Eigenvalues.ofMatrix iterations", float iterations
              yield at "Eigenvalues.ofMatrix", fastest (fun () -> Eigenvalues.ofMatrix a |> ignore)

              yield
                  at "Eigenvalues.ofMatrix over wide values",
                  fastest (fun () -> Eigenvalues.solve cap true false a |> ignore)

              yield at "QR.householder", fastest (fun () -> QR.householder a |> ignore) ]

    /// compute#5 (D1000005.1 item 12): the cost of each factorization and of one solve on this host, in
    /// milliseconds a call, the fastest of `repeats` calls at each `order`, timed by `now` (milliseconds).
    /// The matrices are fixed, so every host times the same arithmetic: a diagonally dominant SPD matrix
    /// for Cholesky and a general one for LU.
    let factorCost (now: unit -> float) (orders: int list) (repeats: int) : (string * float) list =
        let fastest (f: unit -> unit) =
            let mutable best = Double.MaxValue

            for _ in 1..repeats do
                let t0 = now ()
                f ()
                let t = now () - t0

                if t < best then
                    best <- t

            best

        let refused e =
            failwithf "a cost matrix was refused: %A" e

        [ for n in orders do
              // Diagonally dominant, so nonsingular at every order: the residues alone repeat their rows
              // every 101, and a solve through a singular factor would time its refusal.
              let general =
                  Matrix.init n n (fun i j ->
                      float ((i * 37 + j * 11) % 101) / 101.0 - 0.5 + (if i = j then float n else 0.0))

              let spd =
                  Matrix.init n n (fun i j -> if i = j then float n else 1.0 / float (i + j + 1))

              let b = Vector.init n (fun i -> float (i % 7) - 3.0)

              let c, l =
                  match Cholesky.factor spd, LU.factor general with
                  | Ok c, Ok l -> c, l
                  | Error e, _
                  | _, Error e -> refused e

              let at (name: string) = sprintf "%s %dx%d" name n n
              yield at "Cholesky.factor", fastest (fun () -> Cholesky.factor spd |> ignore)

              let solved (r: Result<Vector<float>, FactorError>) =
                  match r with
                  | Ok _ -> ()
                  | Error e -> refused e

              yield at "Cholesky.solve", fastest (fun () -> Cholesky.solve c b |> solved)
              yield at "LU.factor", fastest (fun () -> LU.factor general |> ignore)
              yield at "LU.solve", fastest (fun () -> LU.solve l b |> solved)
              yield at "LU.determinant", fastest (fun () -> LU.determinant l |> ignore) ]
