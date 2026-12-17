namespace Fuaran.Compute.LinearAlgebra

open System
open Fuaran.Core

/// `linearAlgebraLaws` (Phase 590): the laws this package's operations are held to, on whichever host
/// runs them. Two kinds. BYTE laws hold a pinned operation to a reference spelling of the same roundings
/// in the same order — `gemv` to the dot of each row, `gemm` to the dot of each row and column, the
/// native column update to the portable one, an exact rescaling of `norm2` — and to inputs on which a
/// fused multiply-add would answer differently, so a contraction anywhere is observable. ALGEBRAIC laws
/// hold what rounding can only approximate — `gemm`'s associativity, a solve's residual, a rotation's
/// zero — within the standard backward-error bound for the operation's length.
///
/// Every input is drawn by a pinned generator whose every step is an exact float operation, so a seed
/// draws the same matrices on every host, and running the laws under Fable runs them over the same
/// numbers as on .NET. A law answers `Ok ()` when it held at every iteration, else the first failure
/// with its iteration. FSharp.Core and Fuaran.Core.Column only, so a consumer runs it without the
/// conformance kit; the `Result<unit, string>` verdict is the substrate codec laws' own
/// (`Corpus.codecLaws`).
[<RequireQualifiedAccess>]
module LinearAlgebraLaws =

    /// The unit roundoff of binary64, `2⁻⁵³`.
    let private u: float = 1.0 / 9007199254740992.0

    let private bits (x: float) : int64 = BitConverter.DoubleToInt64Bits x

    let private sameBits (xs: float[]) (ys: float[]) : bool =
        xs.Length = ys.Length && Array.forall2 (fun x y -> bits x = bits y) xs ys

    let private vecBits (v: Vector<float>) : float[] = Vector.toArray v

    /// The pinned generator: Park and Miller's minimal standard, run in float arithmetic. Every
    /// intermediate is an integer below `2⁵³`, so each step is exact on every host — no host's integer
    /// width or overflow rule is read.
    type private Draw(seed: int) =
        let mutable state =
            ((float seed % 2147483646.0) + 2147483646.0) % 2147483646.0 + 1.0

        member _.Next() : float =
            state <- (state * 48271.0) % 2147483647.0
            state

        /// An integer in `lo .. hi`.
        member this.Int (lo: int) (hi: int) : int =
            lo + int (this.Next() % float (hi - lo + 1))

        /// A float in `(−1, 1)`.
        member this.Unit() : float =
            2.0 * (this.Next() / 2147483647.0) - 1.0

    let private matrix (d: Draw) (rows: int) (cols: int) : Matrix =
        Matrix.init rows cols (fun _ _ -> d.Unit())

    let private vector (d: Draw) (n: int) : Vector<float> =
        Vector.adopt (Array.init n (fun _ -> d.Unit()))

    let private row (a: Matrix) (i: int) : Vector<float> = Vector.init a.Cols (fun j -> a[i, j])

    let private absM (a: Matrix) : Matrix =
        Matrix.init a.Rows a.Cols (fun i j -> abs a[i, j])

    let private ok (r: Result<'T, LinAlgError>) : 'T =
        match r with
        | Ok v -> v
        | Error e -> failwithf "an operation refused drawn input of a fitting shape: %A" e

    /// A well-conditioned upper triangle of order `n`: a diagonal of magnitude in `[1, 2)` with a drawn
    /// sign, and entries above it scaled by `1 / n`.
    let private triangle (d: Draw) (n: int) : UpperTriangular =
        Matrix.init n n (fun i j ->
            if i > j then
                0.0
            elif i = j then
                (if d.Unit() < 0.0 then -1.0 else 1.0) * (1.5 + 0.5 * d.Unit())
            else
                d.Unit() / float n)
        |> UpperTriangular.ofMatrix
        |> ok

    /// `2ᵏ`, by exact doublings or halvings — no host `pow` is read.
    let private pow2 (k: int) : float =
        let mutable p = 1.0

        for _ in 1 .. abs k do
            p <- if k > 0 then p * 2.0 else p * 0.5

        p

    /// Run `body` at `count` iterations over one draw from `seed`; the first failure is the verdict.
    let private law (seed: int) (count: int) (body: Draw -> string option) : Result<unit, string> =
        let d = Draw seed

        let rec go i =
            if i >= count then
                Ok()
            else
                match body d with
                | None -> go (i + 1)
                | Some why -> Error(sprintf "iteration %d (seed %d): %s" i seed why)

        go 0

    let private check (holds: bool) (why: unit -> string) : string option = if holds then None else Some(why ())

    // ---- byte laws -----------------------------------------------------------------------------

    let private transposeInvolution (d: Draw) =
        let a = matrix d (d.Int 0 6) (d.Int 0 6)
        let t = Matrix.transpose a

        let moved =
            [ for i in 0 .. a.Rows - 1 do
                  for j in 0 .. a.Cols - 1 -> bits a[i, j] = bits t[j, i] ]
            |> List.forall id

        check
            (moved
             && sameBits (Matrix.toColumnMajor a) (Matrix.toColumnMajor (Matrix.transpose t)))
            (fun () -> sprintf "transpose moved an element or did not invert at %dx%d" a.Rows a.Cols)

    let private gemvIsRowDots (d: Draw) =
        let a = matrix d (d.Int 0 9) (d.Int 0 9)
        let x = vector d a.Cols
        let y = Blas.gemv a x |> ok |> vecBits
        let reference = Array.init a.Rows (fun i -> Blas.dot (row a i) x |> ok)
        check (sameBits y reference) (fun () -> sprintf "gemv differs from the row dots at %dx%d" a.Rows a.Cols)

    let private nativeIsPortable (d: Draw) =
        // Rows up to 37 cross every SIMD width a .NET host offers and leave a tail behind each.
        let rows, cols = d.Int 0 37, d.Int 0 5
        let a = Matrix.toColumnMajor (matrix d rows cols)
        let x = Vector.toArray (vector d cols)
        let native = Kernels.gemv a 0 rows cols x 0
        let portable = Kernels.gemvWith Kernels.axpyColumnPortable a 0 rows cols x 0

        check (sameBits native portable) (fun () ->
            sprintf "the native column update differs from the portable one at %dx%d" rows cols)

    /// `gemm`'s reference: the k-order dot of each row of `a` with each column of `b`, column-major. Its
    /// element count is guarded as the kernel's is (Phase 780), so a wrapping shape raises, never shrinks.
    let internal gemmReference (a: Matrix) (b: Matrix) : float[] =
        Array.init (Kernels.elementCount "LinearAlgebraLaws.gemmReference" a.Rows b.Cols) (fun k ->
            let i, j = k % a.Rows, k / a.Rows
            Blas.dot (row a i) (Matrix.column j b) |> ok)

    let private gemmIsDots (d: Draw) =
        let a = matrix d (d.Int 0 6) (d.Int 0 6)
        let b = matrix d a.Cols (d.Int 0 6)
        let c = Blas.gemm a b |> ok
        let reference = gemmReference a b

        let byColumn =
            Array.concat [ for j in 0 .. b.Cols - 1 -> Blas.gemv a (Matrix.column j b) |> ok |> vecBits ]

        check
            (sameBits (Matrix.toColumnMajor c) reference
             && sameBits (Matrix.toColumnMajor c) byColumn)
            (fun () -> sprintf "gemm differs from its k-order dots at %dx%d by %dx%d" a.Rows a.Cols b.Rows b.Cols)

    let private gramIsGemm (d: Draw) =
        let a = matrix d (d.Int 0 7) (d.Int 0 5)
        let g = Blas.gram a
        let reference = Blas.gemm (Matrix.transpose a) a |> ok

        check
            (sameBits (Matrix.toColumnMajor g) (Matrix.toColumnMajor reference)
             && sameBits (Matrix.toColumnMajor g) (Matrix.toColumnMajor (Matrix.transpose g)))
            (fun () -> sprintf "gram is not gemm (Aᵀ, A), or not symmetric, at %dx%d" a.Rows a.Cols)

    /// Inputs on which `a·b + c` rounded twice is `+0.0` and fused once is `2⁻⁶⁰` (times a drawn power of
    /// two): `a = b = 1 + 2⁻³⁰`, whose product `1 + 2⁻²⁹ + 2⁻⁶⁰` rounds to `1 + 2⁻²⁹`, and `c` its negation.
    let private noContraction (d: Draw) =
        let k = d.Int (-20) 20
        let scale = pow2 k
        let a = 1.0 + 1.0 / 1073741824.0
        let c = -(1.0 + 1.0 / 536870912.0) * scale
        let sa = a * scale
        let x = Vector.ofList [ 1.0; sa ]
        let y = Vector.ofList [ c; a ]
        let dot = Blas.dot x y |> ok

        let gemv =
            Blas.gemv (Matrix.init 1 2 (fun _ j -> if j = 0 then 1.0 else sa)) y |> ok

        let gemm =
            Blas.gemm
                (Matrix.init 1 2 (fun _ j -> if j = 0 then 1.0 else sa))
                (Matrix.init 2 1 (fun i _ -> if i = 0 then c else a))
            |> ok

        let axpy = Blas.axpy sa (Vector.ofList [ a ]) (Vector.ofList [ c ]) |> ok
        let zero = bits 0.0

        check
            (bits dot = zero
             && bits gemv[0] = zero
             && bits gemm[0, 0] = zero
             && bits axpy[0] = zero)
            (fun () ->
                sprintf
                    "a product and a sum were fused at scale 2^%d: dot %g, gemv %g, gemm %g, axpy %g"
                    k
                    dot
                    gemv[0]
                    gemm[0, 0]
                    axpy[0])

    let private norm2ScalesExactly (d: Draw) =
        let x = vector d (d.Int 1 9)
        let k = d.Int (-8) 8
        let p = pow2 k
        let scaled = Blas.norm2 (Blas.scale p x)

        check (bits scaled = bits (p * Blas.norm2 x)) (fun () ->
            sprintf "norm2 did not scale exactly by 2^%d over %d elements" k x.Length)

    let private levelOneIdentities (d: Draw) =
        let n = d.Int 0 9
        let x, y = vector d n, vector d n
        let a = d.Unit()
        let xy = Blas.add x y |> ok |> vecBits
        let yx = Blas.add y x |> ok |> vecBits
        let xx = Blas.sub x x |> ok |> vecBits
        let axpy = Blas.axpy a x y |> ok |> vecBits
        let spelled = Blas.add (Blas.scale a x) y |> ok |> vecBits

        check
            (sameBits xy yx
             && Array.forall (fun v -> bits v = bits 0.0) xx
             && sameBits (vecBits (Blas.scale 1.0 x)) (vecBits x)
             && sameBits axpy spelled)
            (fun () -> sprintf "a level-1 identity failed over %d elements" n)

    /// compute#3 (`D1000003.1`): the convolution is the product of its Toeplitz matrix with `x`, byte for
    /// byte — `gemv` sums each row in column order from `+0.0`, the zero entries adding signed zeros that
    /// move nothing — and has `m + n − 1` entries, none when either vector is empty.
    let private convolveIsToeplitz (d: Draw) =
        let m, n = d.Int 1 12, d.Int 1 12
        let x, y = vector d m, vector d n
        let ys = vecBits y

        let toeplitz =
            Matrix.init (m + n - 1) m (fun k j -> if k - j >= 0 && k - j < n then ys[k - j] else 0.0)

        let direct = Signal.convolve x y |> vecBits

        check
            (sameBits direct (Blas.gemv toeplitz x |> ok |> vecBits)
             && direct.Length = m + n - 1
             && (Signal.convolve (Vector.ofList []) y).Length = 0
             && (Signal.convolve x (Vector.ofList [])).Length = 0)
            (fun () -> sprintf "the convolution of %d by %d entries is not its Toeplitz product" m n)

    /// compute#3: over whole numbers the convolution is exact, so it is the polynomial product, byte for
    /// byte, and the same in either order; a unit impulse is the identity, and an impulse at `k` shifts by
    /// `k` with positive zeros before.
    let private convolveOfWholeNumbers (d: Draw) =
        let m, n = d.Int 1 12, d.Int 1 12
        let xs = Array.init m (fun _ -> float (d.Int -50 50))
        let ys = Array.init n (fun _ -> float (d.Int -50 50))
        let x, y = Vector.ofList (List.ofArray xs), Vector.ofList (List.ofArray ys)
        let shift = d.Int 0 4

        let product =
            Array.init (m + n - 1) (fun k ->
                let mutable s = 0L

                for i in 0 .. m - 1 do
                    if k - i >= 0 && k - i < n then
                        s <- s + int64 xs[i] * int64 ys[k - i]

                float s)

        let impulse =
            Vector.ofList (List.init (shift + 1) (fun i -> if i = shift then 1.0 else 0.0))

        check
            (sameBits (Signal.convolve x y |> vecBits) product
             && sameBits (Signal.convolve y x |> vecBits) product
             && sameBits (Signal.convolve (Vector.ofList [ 1.0 ]) x |> vecBits) xs
             && sameBits (Signal.convolve impulse x |> vecBits) (Array.append (Array.zeroCreate shift) xs))
            (fun () -> sprintf "the convolution of whole numbers over %d by %d entries is not exact" m n)

    // ---- algebraic laws ------------------------------------------------------------------------

    /// compute#3: `convolve x y` and `convolve y x` sum each entry's products in opposite orders, so they
    /// agree within twice the bound of a sum of `min (m, n)` products: `2 · min (m, n) · u · Σ |x_i · y_(k−i)|`.
    let private convolveCommutes (d: Draw) =
        let m, n = d.Int 1 12, d.Int 1 12
        let x, y = vector d m, vector d n
        let xs, ys = vecBits x, vecBits y
        let a, b = Signal.convolve x y |> vecBits, Signal.convolve y x |> vecBits
        let terms = float (if m < n then m else n)

        let within =
            Array.init (m + n - 1) (fun k ->
                let mutable size = 0.0

                for i in 0 .. m - 1 do
                    if k - i >= 0 && k - i < n then
                        size <- size + abs (xs[i] * ys[k - i])

                abs (a[k] - b[k]) <= 2.0 * terms * u * size)

        check (Array.forall id within) (fun () ->
            sprintf "convolve is not commutative within its bound over %d by %d" m n)

    let private gemmAssociative (d: Draw) =
        let a = matrix d (d.Int 1 5) (d.Int 1 5)
        let b = matrix d a.Cols (d.Int 1 5)
        let c = matrix d b.Cols (d.Int 1 5)
        let left = Blas.gemm (Blas.gemm a b |> ok) c |> ok
        let right = Blas.gemm a (Blas.gemm b c |> ok) |> ok
        let bound = Blas.gemm (absM a) (Blas.gemm (absM b) (absM c) |> ok) |> ok
        let gamma = 2.0 * float (a.Cols + b.Cols + 2) * u

        let within =
            [ for i in 0 .. left.Rows - 1 do
                  for j in 0 .. left.Cols - 1 -> abs (left[i, j] - right[i, j]) <= gamma * bound[i, j] ]
            |> List.forall id

        check within (fun () -> sprintf "gemm is not associative within its bound at inner sizes %d, %d" a.Cols b.Cols)

    let private solveResiduals (d: Draw) =
        let n = d.Int 1 8
        let r = triangle d n
        let b = vector d n
        let rm = UpperTriangular.toMatrix r
        let gamma = float (2 * n + 4) * u

        let residualHolds (m: Matrix) (x: Vector<float>) =
            let rx = Blas.gemv m x |> ok
            let scale = Blas.gemv (absM m) (Vector.map abs x) |> ok

            [ for i in 0 .. n - 1 -> abs (rx[i] - b[i]) <= gamma * (scale[i] + abs b[i]) ]
            |> List.forall id

        let x = UpperTriangular.solveUpper r b |> ok
        let xt = UpperTriangular.solveUpperT r b |> ok

        check (residualHolds rm x && residualHolds (Matrix.transpose rm) xt) (fun () ->
            sprintf "a triangular solve's residual exceeds its bound at order %d" n)

    let private givensZeroes (d: Draw) =
        let a, b = d.Unit(), d.Unit()
        let g = Givens.make a b
        let x, y = Givens.apply g a b
        let r = g.Radius
        let identity = Givens.make a 0.0
        let ix, iy = Givens.apply identity (-0.0) Double.PositiveInfinity

        check
            (r > 0.0
             && not g.IsIdentity
             && abs (x - r) <= 8.0 * u * r
             && abs y <= 8.0 * u * r
             && identity.IsIdentity
             && bits identity.Radius = bits a
             && bits ix = bits (-0.0)
             && Double.IsPositiveInfinity iy)
            (fun () -> sprintf "the rotation of (%g, %g) did not zero its pair with a positive radius" a b)

    let private norm2NearNaive (d: Draw) =
        let x = vector d (d.Int 1 12)
        let naive = sqrt (Blas.dot x x |> ok)
        let n = Blas.norm2 x

        check (abs (n - naive) <= float (2 * x.Length + 6) * u * naive) (fun () ->
            sprintf "norm2 is %g where the plain root of the sum of squares is %g" n naive)

    // ---- refusals and NaN ----------------------------------------------------------------------

    let private refusals (d: Draw) =
        let n = d.Int 1 5
        let x, y = vector d n, vector d (n + 1)
        let a = matrix d n (n + 1)
        let sq = matrix d n n
        let vd (v: Vector<float>) = { Rows = v.Length; Cols = 1 }
        let zeroAt = d.Int 0 (n - 1)

        let singular =
            Matrix.init n n (fun i j ->
                if i > j then 0.0
                elif i = j && i >= zeroAt then 0.0
                else 1.0)
            |> UpperTriangular.ofMatrix
            |> ok

        let notFinite =
            Matrix.init n n (fun i j ->
                if i = n - 1 && j = n - 1 then
                    Double.PositiveInfinity
                else
                    0.0)

        let lower =
            Matrix.init n n (fun i j -> if i = n - 1 && j = 0 && n > 1 then -0.0 else 0.0)

        let below =
            Matrix.init (n + 1) (n + 1) (fun i j -> if i = n && j = n - 1 then 1.0 else 0.0)

        let expected: (string * bool) list =
            [ "dot", Blas.dot x y = Error(LinAlgError.ShapeMismatch("Blas.dot", vd x, vd y))
              "add", Blas.add x y = Error(LinAlgError.ShapeMismatch("Blas.add", vd x, vd y))
              "gemv", Blas.gemv a x = Error(LinAlgError.ShapeMismatch("Blas.gemv", a.Dims, vd x))
              "gemm", Blas.gemm a a = Error(LinAlgError.ShapeMismatch("Blas.gemm", a.Dims, a.Dims))
              "ofColumns", Matrix.ofColumns [ x; y ] = Error(LinAlgError.ShapeMismatch("Matrix.ofColumns", vd x, vd y))
              "ofMatrix shape",
              UpperTriangular.ofMatrix a =
                  Error(LinAlgError.ShapeMismatch("UpperTriangular.ofMatrix", a.Dims, { Rows = n + 1; Cols = n + 1 }))
              "ofMatrix finite", UpperTriangular.ofMatrix notFinite = Error(LinAlgError.NotFinite(n - 1, n - 1))
              // A negative zero below the diagonal is a zero.
              "ofMatrix -0", Result.isOk (UpperTriangular.ofMatrix lower)
              "ofMatrix triangular", UpperTriangular.ofMatrix below = Error(LinAlgError.NotTriangular(n, n - 1))
              "solveUpper singular", UpperTriangular.solveUpper singular x = Error(LinAlgError.Singular zeroAt)
              "solveUpperT singular", UpperTriangular.solveUpperT singular x = Error(LinAlgError.Singular zeroAt)
              "solveUpper shape",
              UpperTriangular.solveUpper (triangle d n) y =
                  Error(LinAlgError.ShapeMismatch("UpperTriangular.solveUpper", sq.Dims, vd y)) ]

        match expected |> List.filter (snd >> not) with
        | [] -> None
        | failed -> Some(sprintf "refusals not answered as stated: %s" (failed |> List.map fst |> String.concat ", "))

    let private canonicalNaN (d: Draw) =
        let n = d.Int 1 6
        let at = d.Int 0 (n - 1)
        // A NaN carrying the sign bit opposite to the canonical one's: `-NaN` flips it on every host.
        let odd = -Double.NaN
        let x = Vector.adopt (Array.init n (fun i -> if i = at then odd else d.Unit()))
        let a = matrix d 3 n
        let canon = bits Double.NaN
        let isCanon (v: float) = bits v = canon
        let gemv = Blas.gemv a x |> ok
        let scaled = Blas.scale 2.0 x
        let stored = Matrix.ofColumns [ x ] |> ok
        let rotation = Givens.make 1.0 odd

        check
            (Array.forall isCanon (vecBits gemv)
             && isCanon (Blas.dot x x |> ok)
             && isCanon (Blas.norm2 x)
             && isCanon scaled[at]
             && isCanon stored[at, 0]
             && isCanon rotation.Radius)
            (fun () -> "a NaN left an operation with bits other than Double.NaN's")

    // ---- Phase 591: the pair norm, the native rotation and the matrix codec ---------------------

    let private norm2Pair (d: Draw) =
        let special =
            [| 0.0
               -0.0
               Double.Epsilon
               1e-300
               1e300
               Double.MaxValue
               Double.PositiveInfinity
               Double.NaN |]

        let pick () =
            if d.Unit() < 0.0 then
                special[d.Int 0 (special.Length - 1)] * (if d.Unit() < 0.0 then -1.0 else 1.0)
            else
                d.Unit() * pow2 (d.Int (-40) 40)

        let a, b = pick (), pick ()
        let pair = Kernels.norm2Pair a b
        let spelled = Kernels.norm2 [| a; b |] 0 2

        check (bits (Kernels.canonical pair) = bits (Kernels.canonical spelled)) (fun () ->
            sprintf "the pair norm of (%g, %g) is %g where norm2 answers %g" a b pair spelled)

    let private nativeRotationIsPortable (d: Draw) =
        // Lengths up to 37 cross every SIMD width a .NET host offers and leave a tail behind each.
        let n = d.Int 0 37
        let g = Givens.make (d.Unit()) (d.Unit())
        let u = Array.init (n + 3) (fun _ -> d.Unit())
        let v = Array.init (n + 3) (fun _ -> d.Unit())
        let uo, vo = d.Int 0 3, d.Int 0 3
        let un, vn = Array.copy u, Array.copy v
        Kernels.rotatePortable g.Cos g.Sin u uo v vo n
        Kernels.rotateNative g.Cos g.Sin un uo vn vo n

        check (sameBits u un && sameBits v vn) (fun () ->
            sprintf "the native rotation differs from the portable one over %d pairs" n)

    let private matrixCodecRoundTrips (d: Draw) =
        let special =
            [| -0.0
               Double.Epsilon
               -Double.MaxValue
               Double.PositiveInfinity
               Double.NegativeInfinity
               nan |]

        let a =
            Matrix.init (d.Int 0 5) (d.Int 0 5) (fun _ _ ->
                if d.Unit() < -0.5 then
                    special[d.Int 0 (special.Length - 1)]
                else
                    d.Unit())

        let text = LinAlgWire.encodeMatrix a

        let held =
            match LinAlgWire.decodeMatrix text with
            | Ok back ->
                sameBits (Matrix.toColumnMajor back) (Matrix.toColumnMajor a)
                && back.Dims = a.Dims
                && LinAlgWire.encodeMatrix back = text
            | Error _ -> false

        check held (fun () -> sprintf "a %dx%d matrix did not round-trip through its codec bit for bit" a.Rows a.Cols)

    // ---- compute#5: the factorizations (D1000005.1) ----------------------------------------------

    /// `γ(m) = m·u / (1 − m·u)`, the backward-error constant of `m` roundings (Higham §3.1).
    let private gamma (m: int) : float = float m * u / (1.0 - float m * u)

    let private fok (r: Result<'T, FactorError>) : 'T =
        match r with
        | Ok v -> v
        | Error e -> failwithf "a factorization refused drawn input it admits: %A" e

    /// A symmetric positive definite matrix of order `n`: the Gram matrix of a drawn square, exactly
    /// symmetric, plus a drawn diagonal in `(0.5, 2.5)`.
    let private spd (d: Draw) (n: int) : Matrix =
        let g = Blas.gram (matrix d n n)
        let shift = Array.init n (fun _ -> 1.5 + d.Unit())
        Matrix.init n n (fun i j -> if i = j then g[i, j] + shift[i] else g[i, j])

    /// `|Rᵀ| · |R|` at row `i`, column `j`, the factor at the unit scale.
    let private absGram (r: Matrix) (i: int) (j: int) : float =
        let mutable t = 0.0

        for k in 0 .. min i j do
            t <- t + abs r[k, i] * abs r[k, j]

        t

    /// `D·A·D = Rᵀ·R` within `γ(2n + 2) · |Rᵀ|·|R|`: the factorization's `γ(n + 1)` (Higham Theorem 10.3),
    /// with the `γ(n)` of forming `Rᵀ·R` here and the rounding of the difference.
    let private choleskyReconstructs (d: Draw) =
        let n = d.Int 1 8
        let a = spd d n
        let f = Cholesky.factor a |> fok
        let r, s = f.R.Matrix, f.Scales

        let held =
            [ for j in 0 .. n - 1 do
                  for i in 0..j do
                      let mutable p = 0.0

                      for k in 0..i do
                          let t = r[k, i] * r[k, j]
                          p <- p + t

                      let target = Binary.ldexp a[i, j] (s[i] + s[j])
                      yield abs (target - p) <= gamma (2 * n + 2) * absGram r i j ]
            |> List.forall id

        check held (fun () ->
            sprintf "a Cholesky factor does not reconstruct its matrix within its bound at order %d" n)

    /// `|b − A·x| ≤ γ(3n + 2) · D⁻¹·|Rᵀ|·|R|·D⁻¹·|x| + γ(n + 2) · |A|·|x|`: the solve's backward error
    /// `γ(3n + 1) · |Rᵀ|·|R|` (Higham Theorem 10.4) at the matrix's own scale, with the rounding of the
    /// residual formed here.
    let private choleskySolves (d: Draw) =
        let n = d.Int 1 8
        let a = spd d n
        let b = vector d n
        let f = Cholesky.factor a |> fok
        let x = Cholesky.solve f b |> fok
        let r, s = f.R.Matrix, f.Scales
        let ax = Blas.gemv a x |> ok
        let size = Blas.gemv (absM a) (Vector.map abs x) |> ok

        let held =
            [ for i in 0 .. n - 1 ->
                  let mutable t = 0.0

                  for j in 0 .. n - 1 do
                      t <- t + Binary.ldexp (absGram r i j) (-(s[i] + s[j])) * abs x[j]

                  abs (b[i] - ax[i]) <= gamma (3 * n + 2) * t + gamma (n + 2) * size[i] ]
            |> List.forall id

        check held (fun () -> sprintf "a Cholesky solve's residual exceeds its bound at order %d" n)

    /// The interchanges `P` of an LU factor applied to the rows of `rows`, in step order.
    let private interchange (f: LUFactor) (rows: 'T[]) : unit =
        for k in 0 .. f.Order - 1 do
            let p = f.Pivots[k]

            if p <> k then
                let t = rows[k]
                rows[k] <- rows[p]
                rows[p] <- t

    /// `L[i,k]`, the unit diagonal included, and `U[k,j]`, from the packed factor.
    let private lAt (w: Matrix) (i: int) (k: int) : float =
        if i = k then 1.0
        elif i > k then w[i, k]
        else 0.0

    let private uAt (w: Matrix) (k: int) (j: int) : float = if k <= j then w[k, j] else 0.0

    /// `P·A·D = L·U` within `γ(2n + 1) · |L|·|U|`: the factorization's `γ(n)` (Higham Theorem 9.3), with
    /// the `γ(n)` of forming `L·U` here and the rounding of the difference.
    let private luReconstructs (d: Draw) =
        let n = d.Int 1 8
        let a = matrix d n n
        let f = LU.factor a |> fok
        let w = f.Packed

        let pad =
            Array.init n (fun i -> Array.init n (fun j -> Binary.ldexp a[i, j] f.Scales[j]))

        interchange f pad

        let held =
            [ for i in 0 .. n - 1 do
                  for j in 0 .. n - 1 do
                      let mutable p = 0.0
                      let mutable size = 0.0

                      for k in 0 .. min i j do
                          let t = lAt w i k * uAt w k j
                          p <- p + t
                          size <- size + abs t

                      yield abs (pad[i][j] - p) <= gamma (2 * n + 1) * size ]
            |> List.forall id

        check held (fun () -> sprintf "an LU factor does not reconstruct its matrix within its bound at order %d" n)

    /// `|b − A·x| ≤ γ(3n + 1) · Pᵀ·|L|·|U|·D⁻¹·|x| + γ(n + 2) · |A|·|x|`, the solve's backward error
    /// `γ(3n) · Pᵀ·|L|·|U|` (Higham Theorem 9.4) at the matrix's own scale, and the transpose's likewise.
    let private luSolves (d: Draw) =
        let n = d.Int 1 8
        let a = matrix d n n
        let b = vector d n
        let f = LU.factor a |> fok
        let w = f.Packed
        let c = f.Scales
        let x = LU.solve f b |> fok
        let xt = LU.solveTransposed f b |> fok

        let mul (m: int -> int -> float) (v: float[]) =
            Array.init n (fun i -> Array.fold (+) 0.0 (Array.init n (fun j -> m i j * v[j])))

        // Pᵀ·|L|·|U|·D⁻¹·|x|: the interchanges undone in reverse order.
        let t =
            let v = Array.init n (fun j -> Binary.ldexp (abs x[j]) (-c[j]))
            let lu = mul (fun i k -> abs (lAt w i k)) (mul (fun k j -> abs (uAt w k j)) v)

            for k in n - 1 .. -1 .. 0 do
                let p = f.Pivots[k]

                if p <> k then
                    let s = lu[k]
                    lu[k] <- lu[p]
                    lu[p] <- s

            lu

        // D⁻¹·|U|ᵀ·|L|ᵀ·P·|x|.
        let tt =
            let v = Array.init n (fun j -> abs xt[j])
            interchange f v

            mul (fun j k -> abs (uAt w k j)) (mul (fun k i -> abs (lAt w i k)) v)
            |> Array.mapi (fun j s -> Binary.ldexp s (-c[j]))

        let residual (m: Matrix) (y: Vector<float>) (bound: float[]) =
            let my = Blas.gemv m y |> ok
            let size = Blas.gemv (absM m) (Vector.map abs y) |> ok

            [ for i in 0 .. n - 1 -> abs (b[i] - my[i]) <= gamma (3 * n + 1) * bound[i] + gamma (n + 2) * size[i] ]
            |> List.forall id

        check (residual a x t && residual (Matrix.transpose a) xt tt) (fun () ->
            sprintf "an LU solve's residual exceeds its bound at order %d" n)

    /// The unit scale is exact: scaling the columns of `A` (LU), or its rows and columns symmetrically
    /// (Cholesky), by drawn powers of two leaves every computed entry and interchange of the factor byte for
    /// byte and moves only its scales, by exactly those powers; and each solve's answer moves by exactly
    /// the powers its right-hand side and the scaling imply.
    let private factorsScaleExactly (d: Draw) =
        let n = d.Int 1 8
        let p = Array.init n (fun _ -> d.Int -400 400)
        let q = d.Int -400 400
        let b = vector d n
        let colMajor (m: Matrix) = Matrix.toColumnMajor m

        let shifted (scales: int[]) (moved: int[]) =
            Array.forall2 (=) moved (Array.map2 (-) scales p)

        let movedBy (x: Vector<float>) (y: Vector<float>) (by: int -> int) =
            sameBits (Array.init n (fun j -> Binary.ldexp x[j] (by j))) (vecBits y)

        let a = matrix d n n
        let ap = Matrix.init n n (fun i j -> Binary.ldexp a[i, j] p[j])
        let f, g = LU.factor a |> fok, LU.factor ap |> fok
        let x = LU.solve f b |> fok
        let y = LU.solve g (Vector.map (fun v -> Binary.ldexp v q) b) |> fok
        let xt = LU.solveTransposed f b |> fok

        let yt =
            LU.solveTransposed g (Vector.init n (fun j -> Binary.ldexp b[j] (q + p[j])))
            |> fok

        let lu =
            sameBits (colMajor f.Packed) (colMajor g.Packed)
            && f.Pivots = g.Pivots
            && shifted f.Scales g.Scales
            && movedBy x y (fun j -> q - p[j])
            && movedBy xt yt (fun _ -> q)

        let s = spd d n
        let sp = Matrix.init n n (fun i j -> Binary.ldexp s[i, j] (p[i] + p[j]))
        let h, k = Cholesky.factor s |> fok, Cholesky.factor sp |> fok
        let z = Cholesky.solve h b |> fok

        let zp =
            Cholesky.solve k (Vector.init n (fun j -> Binary.ldexp b[j] (q + p[j]))) |> fok

        let cholesky =
            sameBits (colMajor h.R.Matrix) (colMajor k.R.Matrix)
            && shifted h.Scales k.Scales
            && movedBy z zp (fun j -> q - p[j])

        check (lu && cholesky) (fun () ->
            sprintf "a power-of-two scaling moved more than the scales at order %d (LU %b, Cholesky %b)" n lu cholesky)

    /// A permuted diagonal of entries `±m · 2ᵉ`, `m` in `{1, 3, 5, 7}` and `e` in `−1000 .. 1000`: its
    /// determinant is the sign of the permutation times the product, exactly, though the product is far
    /// beyond the double range.
    let private determinantIsExact (d: Draw) =
        let n = d.Int 1 12
        let odd = [| 1.0; 3.0; 5.0; 7.0 |]
        let m = Array.init n (fun _ -> odd[d.Int 0 3])
        let negative = Array.init n (fun _ -> d.Unit() < 0.0)
        let e = Array.init n (fun _ -> d.Int -1000 1000)
        let perm = Array.init n id

        for i in n - 1 .. -1 .. 1 do
            let j = d.Int 0 i
            let t = perm[i]
            perm[i] <- perm[j]
            perm[j] <- t

        let value j =
            (if negative[j] then -1.0 else 1.0) * Binary.ldexp m[j] e[j]

        let a = Matrix.init n n (fun i j -> if perm[j] = i then value j else 0.0)

        let mutable sign = 1

        for i in 0 .. n - 1 do
            if negative[i] then
                sign <- -sign

            for j in i + 1 .. n - 1 do
                if perm[i] > perm[j] then
                    sign <- -sign

        let product = Array.fold (*) 1.0 m
        let ex = Binary.exponent product

        let expected =
            { Sign = sign
              Significand = Binary.ldexp product (-ex)
              Exponent = Array.fold (+) ex e }

        let got = LU.factor a |> fok |> LU.determinant

        check
            (got.Sign = expected.Sign
             && bits got.Significand = bits expected.Significand
             && got.Exponent = expected.Exponent)
            (fun () -> sprintf "the determinant of a permuted diagonal of order %d is not exact" n)

    /// A value `m · 2^e` of unbounded range, `m` zero or of magnitude in `[1, 2)`: the reference
    /// arithmetic of `extremesAreTrue`, each step rounded once, independent of the solves' own.
    type private Ext = { M: float; E: int }

    let private ext (v: float) : Ext =
        if v = 0.0 then
            { M = 0.0; E = 0 }
        else
            let k = Binary.exponent v
            { M = Binary.ldexp v (-k); E = k }

    let private norm (x: Ext) : Ext =
        let n = ext x.M
        { n with E = n.E + x.E }

    let private xMul (a: Ext) (b: Ext) : Ext = norm { M = a.M * b.M; E = a.E + b.E }

    let private xDiv (a: Ext) (b: Ext) : Ext = norm { M = a.M / b.M; E = a.E - b.E }

    let private xAdd (a: Ext) (b: Ext) : Ext =
        if a.M = 0.0 then
            b
        elif b.M = 0.0 then
            a
        elif a.E >= b.E then
            norm
                { M = a.M + Binary.ldexp b.M (b.E - a.E)
                  E = a.E }
        else
            norm
                { M = Binary.ldexp a.M (a.E - b.E) + b.M
                  E = b.E }

    let private xNeg (a: Ext) : Ext = { a with M = -a.M }

    let private xAbs (a: Ext) : Ext = { a with M = abs a.M }

    /// `|a| ≤ |b|`.
    let private xLe (a: Ext) (b: Ext) : bool =
        a.M = 0.0 || b.M <> 0.0 && (a.E < b.E || a.E = b.E && abs a.M <= abs b.M)

    /// The magnitude at or beyond which a solve may refuse an entry as `SolutionOverflow`: the largest
    /// double, less sixteen units of its last place, for the reference's own rounding.
    let private overflowAt: Ext = { M = 2.0 - 32.0 * u; E = 1023 }

    /// Whether the answer `got` for the true `x` (held to the reference's rounding), or its refusal, is
    /// true: each entry within `16u · (|A⁻¹| · (|A| · |x̂| + |b|))_i + 16u · |x̂_i| + floor_i + 2⁻¹⁰⁷⁴` of
    /// `x_i`, the first term read through `bound` and `floor` the stated absolute term of the factor's
    /// gradual underflow (D1000005.1 item 3); a `SolutionOverflow` only of an entry at the top of the range.
    let private trueSolve
        (x: Ext[])
        (bound: float[] -> Ext[])
        (floor: float[] -> Ext[])
        (got: Result<Vector<float>, FactorError>)
        : bool =
        match got with
        | Ok v ->
            let xh = vecBits v
            let s = bound xh
            let f = floor xh

            Array.forall
                id
                (Array.init x.Length (fun i ->
                    let tol =
                        xAdd
                            (xAdd (xMul { M = 1.0; E = -49 } (xAdd s[i] (xAbs (ext xh[i])))) f[i])
                            (ext Double.Epsilon)

                    xLe (xAdd (ext xh[i]) (xNeg x[i])) tol))
        | Error(FactorError.SolutionOverflow i) -> xLe overflowAt x[i]
        | Error _ -> false

    /// A double from the whole range: a random significand at a random exponent, signed, or a value of
    /// `special`.
    let private anywhere (d: Draw) (special: float[]) : float =
        if d.Unit() < -0.5 then
            special[d.Int 0 (special.Length - 1)]
        else
            let v = Binary.ldexp (1.0 + abs (d.Unit())) (d.Int -1074 1023)
            if d.Unit() < 0.0 then -v else v

    /// Entries drawn at both ends of the double range, signed zeros and ordinary values. Any order: no
    /// factor holds an entry that is not finite, and every factor and solve answers finite values or a
    /// refusal by name. Order two, where the truth is in reach: an upper-triangular `[[a, c], [0, d]]` is
    /// factored by LU exactly, its determinant is `a · d` within `4u`, and both solves answer `x` within
    /// the componentwise bound or refuse an `x` the double range cannot hold, and nothing else; a
    /// positive definite `[[a, c], [c, d]]` with `|c| ≤ √(ad)/2` is factored by Cholesky and solved alike.
    /// No zero pivot, `Singular` or `PivotUnderflow` is admitted there that the exact matrix does not have.
    let private extremesStayFinite (d: Draw) =
        let special =
            [| Double.MaxValue
               -Double.MaxValue
               1e300
               -1e-300
               1e-310
               -Double.Epsilon
               Double.Epsilon
               0.0
               -0.0 |]

        let draw () =
            if d.Unit() < 0.0 then
                special[d.Int 0 (special.Length - 1)]
            else
                d.Unit()

        let n = d.Int 1 6
        let a = Matrix.init n n (fun _ _ -> draw ())
        let lower = Array.init (n * n) (fun _ -> draw ())

        let sym =
            Matrix.init n n (fun i j -> if i >= j then lower[j * n + i] else lower[i * n + j])

        let b = Vector.init n (fun _ -> draw ())

        let finite (xs: float[]) =
            Array.forall (fun v -> not (Double.IsNaN v || Double.IsInfinity v)) xs

        let solved (r: Result<Vector<float>, FactorError>) =
            match r with
            | Ok x -> finite (vecBits x)
            | Error(FactorError.Singular _)
            | Error(FactorError.SolutionOverflow _) -> true
            | Error _ -> false

        let lu =
            match LU.factor a with
            | Ok f ->
                finite (Matrix.toColumnMajor f.Packed)
                && solved (LU.solve f b)
                && solved (LU.solveTransposed f b)
            | Error(FactorError.PivotUnderflow _)
            | Error(FactorError.GrowthOverflow _) -> true
            | Error _ -> false

        let cholesky =
            match Cholesky.factor sym with
            | Ok f -> finite (Matrix.toColumnMajor f.R.Matrix) && solved (Cholesky.solve f b)
            | Error(FactorError.NotPositiveDefinite _)
            | Error(FactorError.PivotUnderflow _) -> true
            | Error _ -> false

        // Order two, the truth: `[[p, c], [0, q]]` by rows, then `[[s, t], [t, r]]` positive definite.
        let p = anywhere d special
        let c = anywhere d special
        let q = anywhere d special
        let rhs = [| anywhere d special; anywhere d special |]
        let x0, x1 = ext rhs[0], ext rhs[1]
        let ep, ec, eq = ext p, ext c, ext q

        let tri =
            Matrix.init 2 2 (fun i j ->
                if i = 0 then
                    (if j = 0 then p else c)
                else
                    (if j = 0 then 0.0 else q))

        let luTrue =
            match LU.factor tri with
            | Ok f ->
                let packed = Matrix.toColumnMajor f.Packed

                let exact =
                    f.Pivots = [| 0; 1 |]
                    && packed[1] = 0.0
                    && Binary.ldexp packed[0] (-f.Scales[0]) = p
                    && Binary.ldexp packed[2] (-f.Scales[1]) = c
                    && Binary.ldexp packed[3] (-f.Scales[1]) = q

                let det = LU.determinant f

                let detTrue =
                    if p = 0.0 || q = 0.0 then
                        det.Sign = 0
                    else
                        let want = xMul ep eq

                        let gotDet =
                            { M = float det.Sign * det.Significand
                              E = det.Exponent }

                        det.Sign <> 0 && xLe (xAdd gotDet (xNeg want)) (xMul { M = 1.0; E = -51 } want)

                let singular =
                    if p = 0.0 then Some 0
                    elif q = 0.0 then Some 1
                    else None

                // `A⁻¹ = [[1/p, −c/(pq)], [0, 1/q]]`, and `A⁻ᵀ` its transpose.
                let ip, iq = xDiv (ext 1.0) ep, xDiv (ext 1.0) eq
                let ipq = xAbs (xMul (xMul ip iq) ec)

                let bound (transposed: bool) (xh: float[]) =
                    let h0, h1 = xAbs (ext xh[0]), xAbs (ext xh[1])
                    let b0, b1 = xAbs x0, xAbs x1

                    if transposed then
                        let t0 = xAdd (xMul (xAbs ep) h0) b0
                        let t1 = xAdd (xAdd (xMul (xAbs ec) h0) (xMul (xAbs eq) h1)) b1
                        [| xMul (xAbs ip) t0; xAdd (xMul ipq t0) (xMul (xAbs iq) t1) |]
                    else
                        let t0 = xAdd (xAdd (xMul (xAbs ep) h0) (xMul (xAbs ec) h1)) b0
                        let t1 = xAdd (xMul (xAbs eq) h1) b1
                        [| xAdd (xMul (xAbs ip) t0) (xMul ipq t1); xMul (xAbs iq) t1 |]

                let solveTrue (transposed: bool) (got: Result<Vector<float>, FactorError>) =
                    match singular with
                    | Some k -> got = Error(FactorError.Singular k)
                    | None ->
                        let x =
                            if transposed then
                                let y0 = xDiv x0 ep
                                [| y0; xDiv (xAdd x1 (xNeg (xMul ec y0))) eq |]
                            else
                                let y1 = xDiv x1 eq
                                [| xDiv (xAdd x0 (xNeg (xMul ec y1))) ep; y1 |]

                        // The factor is `A` itself at its scales (checked above): no floor.
                        trueSolve x (bound transposed) (fun _ -> [| ext 0.0; ext 0.0 |]) got

                exact
                && detTrue
                && solveTrue false (LU.solve f (Vector.adopt (Array.copy rhs)))
                && solveTrue true (LU.solveTransposed f (Vector.adopt (Array.copy rhs)))
            | Error _ -> false

        let s = abs p
        let r = abs q
        // The off-diagonal entry: a drawn share of `√(sr)/2`, or a value from anywhere in the range held
        // to it, so that some lie far below the diagonal's scales.
        let cap = 0.5 * sqrt s * sqrt r

        let t =
            if d.Unit() < 0.0 then
                Binary.ldexp (d.Unit()) -1 * sqrt s * sqrt r
            else
                let v = anywhere d special

                if abs v <= cap then v
                elif v < 0.0 then -cap
                else cap

        let es, er, et = ext s, ext r, ext t

        let spdTwo =
            Matrix.init 2 2 (fun i j ->
                if i <> j then t
                elif i = 0 then s
                else r)

        let choleskyTrue =
            if s = 0.0 || r = 0.0 then
                true
            else
                match Cholesky.factor spdTwo with
                | Ok f ->
                    // `A⁻¹ = [[r, −t], [−t, s]] / (sr − t²)`.
                    let det = xAdd (xMul es er) (xNeg (xMul et et))
                    let num0 = xAdd (xMul er x0) (xNeg (xMul et x1))
                    let num1 = xAdd (xMul es x1) (xNeg (xMul et x0))
                    let x = [| xDiv num0 det; xDiv num1 det |]
                    let ir, it, is = xAbs (xDiv er det), xAbs (xDiv et det), xAbs (xDiv es det)

                    let bound (xh: float[]) =
                        let h0, h1 = xAbs (ext xh[0]), xAbs (ext xh[1])
                        let t0 = xAdd (xAdd (xMul es h0) (xMul (xAbs et) h1)) (xAbs x0)
                        let t1 = xAdd (xAdd (xMul (xAbs et) h0) (xMul er h1)) (xAbs x1)
                        [| xAdd (xMul ir t0) (xMul it t1); xAdd (xMul it t0) (xMul is t1) |]

                    // `|A⁻¹| · E · |x̂|`, with `E_ij = 2⁻¹⁰⁷² · max|R| · 2^−(d_i + d_j)`: what an entry of `R`
                    // rounded into the subnormal range moves `Rᵀ · R` by, at the matrix's own scale.
                    let m =
                        ext (Array.fold (fun acc v -> max acc (abs v)) 0.0 (Matrix.toColumnMajor f.R.Matrix))

                    let e i j =
                        xMul
                            m
                            { M = 1.0
                              E = -1072 - f.Scales[i] - f.Scales[j] }

                    let floor (xh: float[]) =
                        let h0, h1 = xAbs (ext xh[0]), xAbs (ext xh[1])
                        let t0 = xAdd (xMul (e 0 0) h0) (xMul (e 0 1) h1)
                        let t1 = xAdd (xMul (e 1 0) h0) (xMul (e 1 1) h1)
                        [| xAdd (xMul ir t0) (xMul it t1); xAdd (xMul it t0) (xMul is t1) |]

                    // The floor is the elimination's alone: the scales round no entry of `A`.
                    let scaledExactly =
                        Array.forall
                            id
                            (Array.init 4 (fun k ->
                                let i, j = k % 2, k / 2
                                let v = spdTwo[i, j]
                                let e = f.Scales[i] + f.Scales[j]
                                Binary.ldexp (Binary.ldexp v e) (-e) = v))

                    scaledExactly
                    && trueSolve x bound floor (Cholesky.solve f (Vector.adopt (Array.copy rhs)))
                | Error _ -> false

        check (lu && cholesky && luTrue && choleskyTrue) (fun () ->
            sprintf
                "an input at the ends of the double range was answered or refused untruly (order %d: LU %b, Cholesky %b; order two: LU %b of %g %g %g, Cholesky %b; b %g %g)"
                n
                lu
                cholesky
                luTrue
                p
                c
                q
                choleskyTrue
                rhs[0]
                rhs[1])

    /// Every refusal of the factorizations, reached by a drawn input and answered as stated.
    let private factorRefusals (d: Draw) =
        let n = d.Int 1 6
        let s = spd d n
        let at = d.Int 0 (n - 1)
        let other = d.Int 0 (n - 1)
        let wide = matrix d n (n + 1)

        let nan =
            Matrix.init n n (fun i j -> if i = at && j = other then Double.NaN else s[i, j])

        let asymmetric =
            Matrix.init n n (fun i j ->
                if n > 1 && i = n - 1 && j = 0 then
                    s[i, j] + 0.25
                else
                    s[i, j])

        let indefinite =
            Matrix.init n n (fun i j -> if i = at && j = at then -s[i, j] else s[i, j])

        let zeroColumn = Matrix.init n n (fun i j -> if j = at then 0.0 else s[i, j])
        let f = Cholesky.factor s |> fok
        let g = LU.factor s |> fok
        let z = LU.factor zeroColumn |> fok
        let long = vector d (n + 1)
        let b = vector d n
        let bad = Vector.init n (fun i -> if i = at then Double.PositiveInfinity else b[i])

        let expected: (string * bool) list =
            [ "cholesky square", Cholesky.factor wide = Error(FactorError.NotSquare wide.Dims)
              "lu square", LU.factor wide = Error(FactorError.NotSquare wide.Dims)
              "cholesky finite", Cholesky.factor nan = Error(FactorError.NotFinite(at, other))
              "lu finite", LU.factor nan = Error(FactorError.NotFinite(at, other))
              "symmetric", n = 1 || Cholesky.factor asymmetric = Error(FactorError.NotSymmetric(n - 1, 0))
              "definite", Cholesky.factor indefinite = Error(FactorError.NotPositiveDefinite at)
              "singular", LU.solve z b = Error(FactorError.Singular at)
              "singular transposed", LU.solveTransposed z b = Error(FactorError.Singular at)
              "singular determinant", (LU.determinant z).Sign = 0
              "cholesky length", Cholesky.solve f long = Error(FactorError.RightSideLength(n, n + 1))
              "lu length", LU.solve g long = Error(FactorError.RightSideLength(n, n + 1))
              "cholesky right side", Cholesky.solve f bad = Error(FactorError.RightSideNotFinite at)
              "lu right side", LU.solveTransposed g bad = Error(FactorError.RightSideNotFinite at) ]

        match expected |> List.filter (snd >> not) with
        | [] -> None
        | failed ->
            Some(
                sprintf
                    "factorization refusals not answered as stated: %s"
                    (failed |> List.map fst |> String.concat ", ")
            )

    /// A factor's wire form is its whole state: decoded, it is the same factor and re-encodes to the same
    /// bytes, and it solves the same bits.
    let private factorCodecsRoundTrip (d: Draw) =
        let n = d.Int 0 6
        let b = vector d n
        let f = Cholesky.factor (spd d n) |> fok
        let g = LU.factor (matrix d n n) |> fok
        let ct, lt = LinAlgWire.encodeCholesky f, LinAlgWire.encodeLU g

        let held =
            match LinAlgWire.decodeCholesky ct, LinAlgWire.decodeLU lt with
            | Ok f2, Ok g2 ->
                f2.Equals f
                && g2.Equals g
                && LinAlgWire.encodeCholesky f2 = ct
                && LinAlgWire.encodeLU g2 = lt
                && sameBits (Cholesky.solve f b |> fok |> vecBits) (Cholesky.solve f2 b |> fok |> vecBits)
                && sameBits (LU.solve g b |> fok |> vecBits) (LU.solve g2 b |> fok |> vecBits)
            | _ -> false

        check held (fun () -> sprintf "a factor of order %d did not round-trip through its codec" n)

    // ---- compute#6 (D1000006.1): the eigenvalues of a general real matrix ------------------------

    let private eok (r: Result<'T, EigenError>) : 'T =
        match r with
        | Ok v -> v
        | Error e -> failwithf "the eigenvalues of a drawn matrix were refused: %A" e

    /// A square matrix of order `n` of a drawn kind: dense; dense and then scaled as `D⁻¹ · A · D` by
    /// drawn powers of two, exactly; small whole numbers with many zeros, where eigenvalues repeat and
    /// matrices are defective; upper Hessenberg; or a permutation with drawn signs, whose eigenvalues
    /// lie on the unit circle, where the plain shift stalls.
    let private eigenMatrix (d: Draw) (n: int) : Matrix =
        match d.Int 0 5 with
        | 0
        | 1 -> matrix d n n
        | 2 ->
            let e = Array.init n (fun _ -> d.Int -30 30)
            let a = matrix d n n
            Matrix.init n n (fun i j -> a[i, j] * pow2 (e[j] - e[i]))
        | 3 ->
            let a =
                Array.init (n * n) (fun _ -> if d.Unit() < -0.5 then 0.0 else float (d.Int -3 3))

            Matrix.init n n (fun i j -> a[j * n + i])
        | 4 ->
            let a = matrix d n n
            Matrix.init n n (fun i j -> if i > j + 1 then 0.0 else a[i, j])
        | _ ->
            let p = Array.init n id

            for i in 0 .. n - 2 do
                let j = d.Int i (n - 1)
                let t = p[i]
                p[i] <- p[j]
                p[j] <- t

            let s = Array.init n (fun _ -> if d.Unit() < 0.0 then -1.0 else 1.0)
            Matrix.init n n (fun i j -> if p[j] = i then s[j] else 0.0)

    /// The shape every answer has: `n` of each part, each finite and no zero negative; a positive
    /// imaginary part followed at once by its negation beside the same real part, bit for bit, and no
    /// negative one without that before it.
    let private wellFormed (n: int) (e: Eigenvalues) : bool =
        let re, im = vecBits e.Real, vecBits e.Imaginary

        let plain (x: float) =
            abs x <= Double.MaxValue && bits x <> bits -0.0

        e.Count = n
        && re.Length = n
        && im.Length = n
        && e.Iterations >= 0
        && Array.forall plain re
        && Array.forall plain im
        && Array.forall
            id
            (Array.init n (fun k ->
                if im[k] > 0.0 then
                    k + 1 < n && bits im[k + 1] = bits (-im[k]) && bits re[k + 1] = bits re[k]
                elif im[k] < 0.0 then
                    k > 0 && im[k - 1] > 0.0
                else
                    true))

    /// The balanced matrix of one component of a run: its own rows and columns, each entry rounded once.
    let private balanced (a: Matrix) (s: EigenSteps) : Matrix =
        let m = s.Rows.Length
        Matrix.init m m (fun i j -> Binary.ldexp a[s.Rows[i], s.Rows[j]] (s.Shifts[j] - s.Shifts[i]))

    /// The eigenvalues of each component are those of a matrix within the method's backward error of its
    /// balanced matrix `B`, of order `m`: their sum is its trace within `64 · m² · u · ‖B‖` and their
    /// product its determinant within `64 · m² · u · ‖B‖ᵐ`, `‖B‖` the Frobenius norm; the imaginary parts
    /// cancel exactly in order. The determinant is LU's. The components' orders sum to the matrix's.
    let private eigenSumAndProduct (d: Draw) =
        let n = d.Int 1 8
        let a = eigenMatrix d n
        let e, steps = Eigenvalues.solveBy Eigenvalues.standingCap false false a |> eok
        let re, im = vecBits e.Real, vecBits e.Imaginary
        let mutable at = 0
        let mutable held = wellFormed n e
        let mutable said = ""

        for s in steps do
            let m = s.Rows.Length
            let b = balanced a s
            let mutable squares = 0.0
            let mutable trace = 0.0

            for i in 0 .. m - 1 do
                trace <- trace + b[i, i]

                for j in 0 .. m - 1 do
                    squares <- squares + b[i, j] * b[i, j]

            let frobenius = sqrt squares
            let mutable power = 1.0
            let mutable pr = 1.0
            let mutable pi = 0.0
            let mutable sum = 0.0
            let mutable turn = 0.0

            for k in at .. at + m - 1 do
                power <- power * frobenius
                let r = pr * re[k] - pi * im[k]
                let i = pr * im[k] + pi * re[k]
                pr <- r
                pi <- i
                sum <- sum + re[k]
                turn <- turn + im[k]

            let det =
                let t = LU.factor b |> fok |> LU.determinant
                Binary.ldexp (float t.Sign * t.Significand) t.Exponent

            let eps = 64.0 * float (m * m) * u

            if
                not (
                    abs (sum - trace) <= eps * frobenius
                    && turn = 0.0
                    && abs (pr - det) <= eps * power
                    && abs pi <= eps * power
                )
            then
                held <- false

                said <-
                    sprintf
                        "a component of order %d: sum %g against trace %g, product %g + %gi against determinant %g, at norm %g"
                        m
                        sum
                        trace
                        pr
                        pi
                        det
                        frobenius

            at <- at + m

        check (held && at = n) (fun () -> sprintf "eigenvalues of order %d: %s" n said)

    /// An upper triangle answers its diagonal in order, bit for bit (a zero as `+0`), with no iteration,
    /// every row a component of its own, whatever lies above the diagonal and wherever in the double range
    /// its entries are. And the reduction leaves each component of an upper Hessenberg matrix as it is.
    let private eigenOfTriangle (d: Draw) =
        let n = d.Int 0 8
        let special = [| 0.0; -0.0; 1.0; -1.0; Double.MaxValue; Double.Epsilon |]

        let cells = Array.init (n * n) (fun _ -> anywhere d special)

        let t = Matrix.init n n (fun i j -> if i > j then 0.0 else cells[j * n + i])
        let e, steps = Eigenvalues.solveBy Eigenvalues.standingCap false true t |> eok
        let positive (x: float) = if x = 0.0 then 0.0 else x
        let diagonal = Array.init n (fun k -> positive t[k, k])

        let h = eigenMatrix d n

        let hess = Matrix.init n n (fun i j -> if i > j + 1 then 0.0 else h[i, j])

        let _, hsteps = Eigenvalues.solveBy Eigenvalues.standingCap false true hess |> eok

        let alone =
            steps.Length = n
            && Array.forall id (Array.init n (fun k -> steps[k].Rows = [| k |] && steps[k].Splits = [| 0; 0; 1 |]))

        let unreduced =
            hsteps
            |> Array.forall (fun s ->
                sameBits s.Hessenberg (Array.map positive (Matrix.toColumnMajor (balanced hess s))))

        check
            (wellFormed n e
             && sameBits (vecBits e.Real) diagonal
             && sameBits (vecBits e.Imaginary) (Array.zeroCreate n)
             && e.Iterations = 0
             && alone
             && unreduced)
            (fun () -> sprintf "an upper triangle or a Hessenberg matrix of order %d was not answered as it stands" n)

    /// Every entry multiplied by one power of two multiplies every eigenvalue by it, bit for bit, in the
    /// same iterations: the method reads a matrix's scale only as an exponent.
    let private eigenScalesExactly (d: Draw) =
        let n = d.Int 1 7
        let a = eigenMatrix d n
        let k = d.Int -400 400
        let scaled = Matrix.init n n (fun i j -> Binary.ldexp a[i, j] k)
        let e = Eigenvalues.ofMatrix a |> eok
        let s = Eigenvalues.ofMatrix scaled |> eok

        let moved (v: Vector<float>) =
            vecBits v |> Array.map (fun x -> Binary.ldexp x k)

        check
            (sameBits (moved e.Real) (vecBits s.Real)
             && sameBits (moved e.Imaginary) (vecBits s.Imaginary)
             && e.Iterations = s.Iterations)
            (fun () -> sprintf "the eigenvalues of order %d did not scale exactly by 2^%d" n k)

    /// A dense matrix of order `n` whose entries have drawn binary exponents in `−span .. span`: at
    /// `span` 300 every entry is exactly a double at the unit scale, and products of entries leave the
    /// double range at both ends, so the run in the doubles is thrown away.
    let private eigenSpread (d: Draw) (n: int) (span: int) : Matrix =
        let a = Array.init (n * n) (fun _ -> Binary.ldexp (d.Unit()) (d.Int -span span))
        Matrix.init n n (fun i j -> a[j * n + i])

    /// The run in the doubles and the run over values with exponents of their own are one method: the
    /// same eigenvalues, iterations, splits and Hessenberg form, bit for bit, or the same refusal, at the
    /// standing cap and at a drawn small one, over matrices of every kind and over ones whose products
    /// leave the double range. Keeping the steps changes no bit.
    let private eigenPlainIsWide (d: Draw) =
        let n = d.Int 0 6

        let a =
            match d.Int 0 3 with
            | 0 -> eigenSpread d n 300
            | 1 -> eigenSpread d n 520
            | _ -> eigenMatrix d n

        let cap =
            if d.Unit() < 0.0 then
                d.Int 0 8
            else
                Eigenvalues.standingCap n

        let plain = Eigenvalues.solve cap false false a
        let kept = Eigenvalues.solve cap false true a
        let wide = Eigenvalues.solve cap true true a

        let same =
            match plain, kept, wide with
            | Ok(e1, s1), Ok(e2, s2), Ok(e3, s3) ->
                sameBits (vecBits e1.Real) (vecBits e2.Real)
                && sameBits (vecBits e1.Real) (vecBits e3.Real)
                && sameBits (vecBits e1.Imaginary) (vecBits e2.Imaginary)
                && sameBits (vecBits e1.Imaginary) (vecBits e3.Imaginary)
                && e1.Iterations = e2.Iterations
                && e1.Iterations = e3.Iterations
                && s1.Length = s2.Length
                && s1.Length = s3.Length
                && Array.forall
                    id
                    (Array.init s1.Length (fun c ->
                        s1[c].Rows = s3[c].Rows
                        && s1[c].Splits = s2[c].Splits
                        && s1[c].Splits = s3[c].Splits
                        && s1[c].Shifts = s3[c].Shifts
                        && s3[c].Wide
                        && sameBits s2[c].Hessenberg s3[c].Hessenberg))
            | Error x, Error y, Error z -> x = y && y = z
            | _ -> false

        check same (fun () -> sprintf "the two arithmetics disagree at order %d and cap %d" n cap)

    /// The values with exponents of their own are the doubles' arithmetic wherever a double holds the
    /// result: each sum, difference, product, quotient and root of drawn doubles, rounded back, is the
    /// double operation's bits (a zero of either sign as `+0`), and the order is the doubles' order.
    let private wideIsTheDoubles (d: Draw) =
        let draw () =
            let v = Binary.ldexp (1.0 + abs (d.Unit())) (d.Int -200 200)
            if d.Unit() < 0.0 then -v else v

        let x = if d.Unit() < -0.9 then 0.0 else draw ()
        let y = if d.Unit() < -0.9 then 0.0 else draw ()
        // A neighbour of `x`, so sums cancel.
        let near = x * (1.0 + float (d.Int -4 4) * 2.0 * u)
        let w = Factoring.Wide.make
        let back = Factoring.Wide.toFloat

        let pairs =
            [ "sum", back (Factoring.Wide.add (w x 0) (w y 0)), x + y
              "difference", back (Factoring.Wide.sub (w x 0) (w y 0)), x - y
              "cancelling difference", back (Factoring.Wide.sub (w x 0) (w near 0)), x - near
              "cancelling sum", back (Factoring.Wide.add (w x 0) (w -near 0)), x + -near
              "product", back (Factoring.Wide.mul (w x 0) (w y 0)), x * y
              "root", back (Factoring.Wide.root (w (abs x) 0)), sqrt (abs x)
              "magnitude", back (Factoring.Wide.magnitude (w x 0)), abs x
              "negation", back (Factoring.Wide.neg (w x 0)), -x ]
            @ (if y = 0.0 then
                   []
               else
                   [ "quotient", back (Factoring.Wide.div (w x 0) (w y 0)), x / y ])

        let ordered =
            Factoring.Wide.less (w x 0) (w y 0) = (x < y)
            && Factoring.Wide.less (w x 0) (w near 0) = (x < near)
            && Factoring.Wide.less (w near 0) (w x 0) = (near < x)
            && not (Factoring.Wide.less (w x 0) (w x 0))

        // A zero there has no sign, so a zero of either sign is compared as `+0`.
        match
            pairs
            |> List.filter (fun (_, got, want) -> bits (got + 0.0) <> bits (want + 0.0))
        with
        | [] -> check ordered (fun () -> sprintf "the order of %g, %g and %g is not the doubles'" x y near)
        | (name, got, want) :: _ -> Some(sprintf "the %s of %g and %g: %g against the double's %g" name x y got want)

    /// The dot and the scaled norm written once over an arithmetic are the doubles' own kernels, bit for
    /// bit, in each arithmetic: the doubles as they are, the watched doubles (which lose nothing on
    /// ordinary values), and values with exponents of their own, rounded back.
    let private foldsAreOneFold (d: Draw) =
        let n = d.Int 0 12
        let x = Array.init n (fun _ -> d.Unit())
        let y = Array.init n (fun _ -> d.Unit())
        let flag = [| false |]
        let watched = GuardedDoubles flag
        let wide = WideFloats()

        let lift (a: float[]) =
            Array.map (fun v -> Factoring.Wide.make v 0) a

        let dot = Kernels.dot x 0 y 0 n
        let norm = Kernels.norm2 x 0 n

        let dots =
            [ Kernels.dotOf Kernels.doubles x 0 1 y 0 n
              Kernels.dotOf watched x 0 1 y 0 n
              Factoring.Wide.toFloat (Kernels.dotOf wide (lift x) 0 1 (lift y) 0 n) ]

        let norms =
            [ Kernels.norm2Of Kernels.doubles x 0 n
              Kernels.norm2Of watched x 0 n
              Factoring.Wide.toFloat (Kernels.norm2Of wide (lift x) 0 n) ]

        check
            (List.forall (fun v -> bits v = bits dot) dots
             && List.forall (fun v -> bits v = bits norm) norms
             && not flag[0])
            (fun () -> sprintf "a fold of length %d over an arithmetic is not the doubles' own" n)

    /// Entries drawn from the whole double range, signed zeros and its two ends among them: every answer
    /// is well formed, and the only refusal is an eigenvalue beyond the largest double.
    let private eigenStaysFinite (d: Draw) =
        let n = d.Int 0 5

        let special =
            [| 0.0
               -0.0
               1.0
               -1.0
               Double.MaxValue
               -Double.MaxValue
               Double.Epsilon
               pow2 -1022 |]

        let cells = Array.init (n * n) (fun _ -> anywhere d special)

        let a = Matrix.init n n (fun i j -> cells[j * n + i])

        let held =
            match Eigenvalues.ofMatrix a with
            | Ok e -> wellFormed n e
            | Error(EigenError.Overflow k) -> k >= 0 && k < n
            | Error _ -> false

        check held (fun () -> sprintf "a matrix of order %d from the whole range was not answered or refused truly" n)

    /// `√x` of a reference value that is not negative, rounded once.
    let private xSqrt (a: Ext) : Ext =
        if a.M = 0.0 then
            a
        elif a.E % 2 = 0 then
            { M = sqrt a.M; E = a.E / 2 }
        else
            { M = sqrt (a.M * 2.0)
              E = (a.E - 1) / 2 }

    /// Order two, where the truth is in reach of the reference arithmetic: for `[[a, b], [c, d]]` with
    /// entries anywhere in the double range, and `s = max(|a|, |d|, √|b·c|)`, the eigenvalues sum to
    /// `a + d` within `16u · s` and multiply to `a·d − b·c` within `16u · s²`, each bound with the half
    /// unit of the least subnormal an answer may have been rounded by. An `Overflow` is admitted only
    /// where `3s` reaches the top of the range; nothing else is refused.
    let private eigenOfOrderTwo (d: Draw) =
        let special =
            [| 0.0
               -0.0
               1.0
               -1.0
               Double.MaxValue
               -Double.MaxValue
               Double.Epsilon
               pow2 -1022 |]

        let a = anywhere d special
        let b = anywhere d special
        let c = anywhere d special
        let dd = anywhere d special

        let m =
            Matrix.init 2 2 (fun i j ->
                if i = 0 then
                    (if j = 0 then a else b)
                else
                    (if j = 0 then c else dd))

        let trace = xAdd (ext a) (ext dd)
        let bc = xMul (ext b) (ext c)
        let det = xAdd (xMul (ext a) (ext dd)) (xNeg bc)
        let root = xSqrt (xAbs bc)
        let larger (x: Ext) (y: Ext) = if xLe x y then y else x
        let s = larger (larger (xAbs (ext a)) (xAbs (ext dd))) root
        let tol = xMul { M = 1.0; E = -49 } s
        let least = ext Double.Epsilon

        let held =
            match Eigenvalues.ofMatrix m with
            | Ok e ->
                let re, im = vecBits e.Real, vecBits e.Imaginary
                let sum = xAdd (ext re[0]) (ext re[1])

                let product =
                    if im[0] = 0.0 then
                        xMul (ext re[0]) (ext re[1])
                    else
                        xAdd (xMul (ext re[0]) (ext re[0])) (xMul (ext im[0]) (ext im[0]))

                let size = xAdd (xAdd (xAbs (ext re[0])) (xAbs (ext re[1]))) (xAbs (ext im[0]))

                wellFormed 2 e
                && xLe (xAdd sum (xNeg trace)) (xAdd tol least)
                && xLe (xAdd product (xNeg det)) (xAdd (xMul tol s) (xMul least (xAdd size least)))
            | Error(EigenError.Overflow _) -> xLe overflowAt (xMul { M = 1.5; E = 1 } s)
            | Error _ -> false

        check held (fun () -> sprintf "[[%g, %g], [%g, %g]] was not answered or refused truly" a b c dd)

    /// Whether two answers are one: the same bits and iterations, or the same refusal.
    let private sameAnswer (x: Result<Eigenvalues, EigenError>) (y: Result<Eigenvalues, EigenError>) : bool =
        match x, y with
        | Ok e, Ok f ->
            sameBits (vecBits e.Real) (vecBits f.Real)
            && sameBits (vecBits e.Imaginary) (vecBits f.Imaginary)
            && e.Iterations = f.Iterations
        | Error p, Error q -> p = q
        | _ -> false

    /// An entry between two components is not read. The rows are dealt into up to four groups; within a
    /// group every entry is non-zero, so each group is one component, and between groups entries stand
    /// only from a lower group to a higher, so no two groups join. Whatever stands there (nothing, an
    /// ordinary value, `1e100`, the largest double, the least subnormal), the answer is the same bits, the
    /// same iterations or the same refusal, at the standing cap and at a drawn small one; and it is each
    /// group's own block answered alone by the same call, the groups in the order of their lowest rows. One group in five
    /// sits at the top of the double range, where its own eigenvalues may be beyond it.
    let private eigenLinksAreNotRead (d: Draw) =
        let n = d.Int 2 8
        let groups = min 4 n
        let group = Array.init n (fun _ -> d.Int 0 (groups - 1))
        let lift = Array.init groups (fun _ -> if d.Unit() < -0.6 then 1021 else d.Int -3 3)

        let own =
            Array.init (n * n) (fun _ ->
                let v = d.Unit()
                if v = 0.0 then 1.0 else v)

        let links =
            [| 0.0
               1.0
               -1e12
               1e20
               -1e100
               Double.MaxValue
               -Double.MaxValue
               Double.Epsilon |]

        let link () =
            Array.init (n * n) (fun _ ->
                if d.Unit() < 0.3 then
                    links[d.Int 0 (links.Length - 1)]
                else
                    d.Unit())

        let first = link ()
        let second = link ()

        let build (between: float[]) =
            Matrix.init n n (fun i j ->
                if group[i] = group[j] then
                    Binary.ldexp own[j * n + i] lift[group[i]]
                elif group[i] < group[j] then
                    between[j * n + i]
                else
                    0.0)

        let a = build first
        let b = build second
        let none = build (Array.zeroCreate (n * n))
        // At a drawn small cap, the same for every component, or at the standing one, each component's own.
        let cap = if d.Unit() < 0.0 then d.Int 0 8 else -1

        let ask (m: Matrix) =
            if cap < 0 then
                Eigenvalues.ofMatrix m
            else
                Eigenvalues.ofMatrixWithin cap m

        // Each group's block alone, the groups in the order of their lowest rows, side by side: the first
        // block that does not converge refuses, naming the iterations before it and its own; else the
        // lowest position beyond the range refuses; else the answers stand side by side.
        let re = Array.zeroCreate<float> n
        let im = Array.zeroCreate<float> n
        let seen = Array.zeroCreate<bool> groups
        let mutable at = 0
        let mutable iterations = 0
        let mutable counted = true
        let mutable beyond = -1
        let mutable stalled = -1

        for i in 0 .. n - 1 do
            if not seen[group[i]] && stalled < 0 then
                seen[group[i]] <- true
                let rows = Array.filter (fun r -> group[r] = group[i]) (Array.init n id)
                let m = rows.Length
                let block = Matrix.init m m (fun p q -> a[rows[p], rows[q]])

                match ask block with
                | Ok e ->
                    let er, ei = vecBits e.Real, vecBits e.Imaginary

                    for k in 0 .. m - 1 do
                        re[at + k] <- er[k]
                        im[at + k] <- ei[k]

                    iterations <- iterations + e.Iterations
                | Error(EigenError.NotConverged k) -> stalled <- iterations + k
                | Error(EigenError.Overflow k) ->
                    // The iterations this block ran are not answered with its refusal.
                    counted <- false

                    if beyond < 0 then
                        beyond <- at + k
                | Error _ -> stalled <- Int32.MaxValue

                at <- at + m

        let got = ask a

        let alone =
            match got with
            | Error(EigenError.NotConverged k) -> stalled >= 0 && (k = stalled || not counted)
            | Error(EigenError.Overflow k) -> stalled < 0 && k = beyond
            | Ok e ->
                stalled < 0
                && beyond < 0
                && sameBits (vecBits e.Real) re
                && sameBits (vecBits e.Imaginary) im
                && e.Iterations = iterations
            | Error _ -> false

        check (sameAnswer got (ask b) && sameAnswer got (ask none) && alone) (fun () ->
            sprintf
                "an entry between components of an order-%d matrix was read, at cap %d (the standing one where negative)"
                n
                cap)

    /// A triangular matrix with its rows and columns reordered together answers exactly its own diagonal,
    /// position by position (a zero as `+0`), with no iteration and at a cap of none, whatever its other
    /// entries are and wherever in the double range any entry is: every row is a component of its own.
    let private eigenOfReorderedTriangle (d: Draw) =
        let n = d.Int 0 8

        let special =
            [| 0.0
               -0.0
               1.0
               -1.0
               Double.MaxValue
               -Double.MaxValue
               Double.Epsilon
               1e20 |]

        let cells = Array.init (n * n) (fun _ -> anywhere d special)
        let p = Array.init n id

        for i in 0 .. n - 2 do
            let j = d.Int i (n - 1)
            let t = p[i]
            p[i] <- p[j]
            p[j] <- t

        let a =
            Matrix.init n n (fun i j -> if p[i] > p[j] then 0.0 else cells[p[j] * n + p[i]])

        let positive (x: float) = if x = 0.0 then 0.0 else x
        let diagonal = Array.init n (fun k -> positive a[k, k])

        let exact (r: Result<Eigenvalues, EigenError>) =
            match r with
            | Ok e ->
                wellFormed n e
                && sameBits (vecBits e.Real) diagonal
                && sameBits (vecBits e.Imaginary) (Array.zeroCreate n)
                && e.Iterations = 0
            | Error _ -> false

        check (exact (Eigenvalues.ofMatrix a) && exact (Eigenvalues.ofMatrixWithin 0 a)) (fun () ->
            sprintf "a reordered triangle of order %d did not answer its diagonal" n)

    /// Every refusal, reached by a drawn input and answered as stated: a matrix that is not square, with
    /// its shape; the first entry that is not finite, in column-major order; a cap of no iterations on a
    /// matrix that needs one, with none run, and a cap of one, with the iterations run named; and an
    /// eigenvalue beyond the largest double, the lowest position.
    let private eigenRefusals (d: Draw) =
        let n = d.Int 1 6
        let a = matrix d n n
        let wide = matrix d n (n + 1)
        let at = d.Int 0 (n - 1)
        let other = d.Int 0 (n - 1)
        let later = d.Int 0 (n * n - 1)
        let first = other * n + at

        let bad =
            Matrix.init n n (fun i j ->
                let k = j * n + i

                if k = first then Double.NaN
                elif k > first && k = later then Double.PositiveInfinity
                else a[i, j])

        // A circulant shift of order `n + 2`, at least three: no eigenvalue splits without an iteration.
        let order = n + 2

        let shift =
            Matrix.init order order (fun i j -> if i = (j + 1) % order then 1.0 else 0.0)

        // `M · [[1, 1], [1, 1]]` beside a drawn diagonal below it: the eigenvalue `2M` is at position
        // `at` or the next, the lowest of the pair the block answers.
        let top = Double.MaxValue

        let beyond =
            Matrix.init (n + 1) (n + 1) (fun i j ->
                if (i = at || i = at + 1) && (j = at || j = at + 1) then top
                elif i = j then a[i % n, i % n]
                else 0.0)

        let refused (r: Result<Eigenvalues, EigenError>) (e: EigenError) =
            match r with
            | Error x -> x = e
            | Ok _ -> false

        let expected: (string * bool) list =
            [ "square", refused (Eigenvalues.ofMatrix wide) (EigenError.NotSquare wide.Dims)
              "finite", refused (Eigenvalues.ofMatrix bad) (EigenError.NotFinite(at, other))
              "no iteration", refused (Eigenvalues.ofMatrixWithin 0 shift) (EigenError.NotConverged 0)
              "below no iteration", refused (Eigenvalues.ofMatrixWithin -3 shift) (EigenError.NotConverged 0)
              "one iteration", refused (Eigenvalues.ofMatrixWithin 1 shift) (EigenError.NotConverged 1)
              "overflow", refused (Eigenvalues.ofMatrix beyond) (EigenError.Overflow at) ]

        match expected |> List.filter (snd >> not) with
        | [] -> None
        | failed ->
            Some(
                sprintf "eigenvalue refusals not answered as stated: %s" (failed |> List.map fst |> String.concat ", ")
            )

    /// The laws, by name, each run at `count` iterations drawn from `seed`.
    let laws (seed: int) (count: int) : (string * Result<unit, string>) list =
        [ "transpose is an involution, byte for byte", transposeInvolution
          "gemv is the dot of each row with x, byte for byte", gemvIsRowDots
          "the native column update is the portable one, byte for byte", nativeIsPortable
          "gemm is the k-order dot of each row and column, byte for byte", gemmIsDots
          "gram is gemm of the transpose and is symmetric, byte for byte", gramIsGemm
          "no fused multiply-add is observable", noContraction
          "norm2 scales exactly by a power of two", norm2ScalesExactly
          "the level-1 identities hold byte for byte", levelOneIdentities
          "gemm is associative within its rounding bound", gemmAssociative
          "a triangular solve's residual is within its backward-error bound", solveResiduals
          "a Givens rotation zeroes its pair with a positive radius", givensZeroes
          "norm2 is the root of the sum of squares within its bound", norm2NearNaive
          "every refusal is answered as stated", refusals
          "a NaN leaves as Double.NaN's bits", canonicalNaN
          "the pair norm is norm2 of the pair, byte for byte", norm2Pair
          "the native rotation is the portable one, byte for byte", nativeRotationIsPortable
          "a matrix round-trips through its codec, byte for byte", matrixCodecRoundTrips
          // compute#3 (D1000003.1).
          "the convolution is its Toeplitz product, byte for byte", convolveIsToeplitz
          "the convolution of whole numbers is exact, and an impulse shifts", convolveOfWholeNumbers
          "the convolution commutes within its rounding bound", convolveCommutes
          // compute#5 (D1000005.1).
          "a Cholesky factor reconstructs its matrix within its backward-error bound", choleskyReconstructs
          "a Cholesky solve's residual is within its backward-error bound", choleskySolves
          "an LU factor reconstructs its interchanged matrix within its backward-error bound", luReconstructs
          "an LU solve's residual, and its transpose's, are within their backward-error bound", luSolves
          "a scaling by powers of two moves only a factor's scales, byte for byte", factorsScaleExactly
          "a permuted diagonal's determinant is exact far beyond the double range", determinantIsExact
          "an input at the ends of the double range is answered or refused truly, never non-finite", extremesStayFinite
          "every factorization refusal is answered as stated", factorRefusals
          "a factor round-trips through its codec, byte for byte", factorCodecsRoundTrip
          // compute#6 (D1000006.1).
          "the eigenvalues sum to the trace and multiply to the determinant within their bounds", eigenSumAndProduct
          "an upper triangle answers its diagonal, and a Hessenberg matrix is reduced to itself, byte for byte",
          eigenOfTriangle
          "the eigenvalues scale exactly by a power of two", eigenScalesExactly
          "the eigenvalues in the doubles are those over unbounded exponents, byte for byte", eigenPlainIsWide
          "values with exponents of their own are the doubles wherever a double holds the result", wideIsTheDoubles
          "a fold written over an arithmetic is the doubles' own, byte for byte", foldsAreOneFold
          "a matrix from the whole double range has well-formed eigenvalues or one beyond the range", eigenStaysFinite
          "an order-two matrix anywhere in the double range is answered or refused truly", eigenOfOrderTwo
          "every eigenvalue refusal is answered as stated", eigenRefusals
          // compute#6, the components (D1000006.1 item 3).
          "an entry between two components of a matrix changes no bit of its eigenvalues", eigenLinksAreNotRead
          "a triangular matrix with its rows and columns reordered answers exactly its diagonal",
          eigenOfReorderedTriangle ]
        |> List.map (fun (name, body) -> name, law seed count body)
