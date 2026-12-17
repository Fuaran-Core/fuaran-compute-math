namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

// ============================================================================
//  Phase 590 — the storage, the error and exactness vocabularies, and the
//  internal kernels every operation in this package is built from.
//
//  The rules are DECISIONS.md D49, and every kernel below cites the item it
//  keeps: each reduction is a left-to-right fold from +0.0 (item 1), a product
//  and a sum are two roundings and never one (item 2), SIMD runs across
//  independent outputs only (item 3), the 2-norm is the scaled one (item 4),
//  and a NaN leaves a public function as `Double.NaN`'s bits (item 5). The
//  module names and the vocabularies are D50's.
//
//  FSharp.Core and Fuaran.Core.Column only; Fable-clean. The one native member
//  (the SIMD column update) is compiled on .NET only, and a law holds it
//  byte-equal to the portable one.
// ============================================================================

/// A shape, rows by columns: a vector of length `n` is `n` by `1`.
[<Struct>]
type Dims = { Rows: int; Cols: int }

/// Why a linear-algebra operation refused its input (DECISIONS.md D49 item 6). Nothing in this package
/// throws on bad data: an operation that can fail returns one of these.
[<RequireQualifiedAccess>]
type LinAlgError =
    /// The operands' shapes do not fit the operation: its name, the left operand's shape and the right's.
    | ShapeMismatch of operation: string * left: Dims * right: Dims
    /// A triangular solve met an exactly zero diagonal entry; the lowest such index.
    | Singular of index: int
    /// A factorization found the columns spanning fewer dimensions than there are columns; the rank.
    | RankDeficient of rank: int
    /// An entry that must be finite is a NaN or an infinity; its row and column.
    | NotFinite of row: int * col: int
    /// A matrix offered as upper triangular holds a nonzero entry below its diagonal; its row and column.
    | NotTriangular of row: int * col: int
    /// An iteration stopped at its bound without meeting its stopping rule; the iterations run.
    | NotConverged of iterations: int
    /// A row's prior weight is negative, a NaN or an infinity (DECISIONS.md D49 item 9); the row.
    | InvalidWeight of row: int
    /// A response outside its family's range (DECISIONS.md D49 item 15; Phase 595): a NaN or an
    /// infinity, a negative count under Poisson, a zero or negative value under Gamma; the first row.
    | InvalidResponse of row: int
    /// An iteration's mean left the range its link allows — an infinity, a NaN, zero, or a unit
    /// deviance that overflowed — and no halving of the step recovered it (D49 item 16, the separation
    /// refusal; Phase 595); the first such row.
    | Separation of row: int
    /// A family and link this package does not fit (Phase 595), each by its spelling.
    | UnsupportedModel of family: string * link: string
    /// A Tweedie variance power no Tweedie distribution has — strictly between zero and one — or a NaN
    /// or an infinity (Phase 598); the power.
    | InvalidPower of power: float
    /// An iteration's mean left the range its family and link allow — not positive where the family's
    /// mean is, or a linear predictor at or below zero under the inverse-square or square-root link —
    /// and no halving of the step recovered it (Phase 600, DECISIONS.md D58 item 3); the first such row.
    /// Under the log link and the binomial families the same event is `Separation`.
    | MeanOutOfRange of row: int
    /// A negative binomial θ that is not finite and positive (Phase 600); the θ.
    | InvalidTheta of theta: float
    /// The negative binomial's estimate of θ did not converge — its Newton step on θ stalled, left the
    /// positive reals, or the alternation with the coefficients reached its bound (Phase 600, D58 item
    /// 8); the alternation it failed at.
    | ThetaNotConverged of alternation: int

/// Why a Cholesky or LU factorization, or one of its solves, refused its input (compute#5,
/// `docs/decisions/D1000005.1.md`). The factorizations' own type, beside `LinAlgError` and not a case of
/// it: `LinAlgError` is a closed union released in 0.55.0, so a case added to it would break every
/// exhaustive match of its readers. Nothing in either factorization throws on bad data.
[<RequireQualifiedAccess>]
type FactorError =
    /// The matrix is not square; its shape.
    | NotSquare of dims: Dims
    /// An entry of the matrix is a NaN or an infinity; the first in column-major order, by row and column.
    | NotFinite of row: int * col: int
    /// The matrix offered to Cholesky is not exactly symmetric: the first entry below the diagonal, in
    /// column-major order, that differs from its mirror above it (a zero of either sign equals the other).
    | NotSymmetric of row: int * col: int
    /// The symmetric matrix is not positive definite at working precision: the first column whose
    /// radicand — its diagonal entry less the squares above it in the factor — is not positive, or the
    /// first column holding an entry whose square exceeds the product of its two diagonal entries by more
    /// than the double range allows.
    | NotPositiveDefinite of column: int
    /// A solve met an exactly zero pivot of the LU factor; the lowest such column. The matrix is singular,
    /// or the elimination's own rounding, in the normal range, cancelled the pivot to zero; never an entry
    /// rounded away by the scaling or by gradual underflow, which `PivotUnderflow` refuses instead.
    | Singular of column: int
    /// The elimination formed an entry beyond the largest double at the factor's scales; the column of the
    /// first such entry of the factor. Element growth under partial pivoting is at most `2ⁿ⁻¹`, so this
    /// needs an order of 1024 or more, or a column whose entries span more than the double range.
    | GrowthOverflow of column: int
    /// The right-hand side has a length other than the factor's order: the order, then the length.
    | RightSideLength of order: int * length: int
    /// An entry of the right-hand side is a NaN or an infinity; the first.
    | RightSideNotFinite of index: int
    /// The solution has an entry beyond the largest double, so no double answers it; the first. Never an
    /// intermediate's overflow: a solve that would leave the double range runs with exponents of its own.
    | SolutionOverflow of index: int
    /// A pivot of the elimination, or an entry it was chosen from, may have lost `2⁻⁵⁰` of the pivot's
    /// magnitude, or more, to gradual underflow, so no factor at working precision answers it; the column.
    | PivotUnderflow of column: int

/// How exact an operation's bytes are across hosts — the vocabulary `SchemaWalk` reads a column's
/// lineage in (DECISIONS.md D43): `Pinned`, every conformant host computes the same bits; `HostRounded`,
/// hosts agree within a stated ulp bound only. Every operation this package ships is `Pinned`
/// (DECISIONS.md D49 item 7); `Operations.exactness` classifies each one.
[<RequireQualifiedAccess>]
type Exactness =
    | Pinned
    | HostRounded

/// An opaque, immutable, dense matrix of floats, stored column-major: the element at row `i`, column
/// `j` sits at `j * Rows + i` of one backing vector. Nothing public writes; every operation answers a
/// new matrix. Its storage holds no NaN but `Double.NaN`'s bits, so a column read out of it is already
/// canonical.
///
/// Equality is by shape and by element under the substrate's float identity, the one `Vector<float>`
/// compares under: every NaN one value, `-0.0` equal to `0.0`. A byte-level comparison is a law's,
/// over `Matrix.toColumnMajor`, never `=`.
[<Sealed>]
type Matrix internal (rows: int, cols: int, storage: Vector<float>) =

    /// The number of rows.
    member _.Rows: int = rows

    /// The number of columns.
    member _.Cols: int = cols

    /// The shape.
    member _.Dims: Dims = { Rows = rows; Cols = cols }

    /// The column-major backing, shared with every column view handed out; never written.
    member internal _.Storage: Vector<float> = storage

    /// The element at row `i`, column `j`. Bounds-checked against the shape; the exception is
    /// `IndexOutOfRangeException`, as an array's would be.
    member _.Item
        with get (i: int, j: int): float =
            if i < 0 || i >= rows || j < 0 || j >= cols then
                raise (System.IndexOutOfRangeException())

            storage[j * rows + i]

    override _.Equals(other: obj) : bool =
        match other with
        | :? Matrix as that -> rows = that.Rows && cols = that.Cols && storage.Equals that.Storage
        | _ -> false

    override _.GetHashCode() : int =
        (rows * 31 + cols) * 31 + storage.GetHashCode()

/// The operations of an arithmetic over its number `'T`, so that a kernel written once runs in more than
/// one (compute#6, `docs/decisions/D1000006.1.md` item 2). The arithmetics are `PlainDoubles` (the doubles
/// as they are), `GuardedDoubles` (the doubles, noting whether a product or a quotient left the range in
/// which a double is 53 digits) and `WideFloats` (53 digits with an exponent of their own). Each is a
/// struct and each kernel is inlined where it is called, so the doubles pay for no indirection. The last
/// two are beside the reduction that runs in them (`Hessenberg.fs`).
type internal IArith<'T> =
    /// The number of a double.
    abstract Lift: x: float -> 'T
    abstract Add: x: 'T * y: 'T -> 'T
    abstract Sub: x: 'T * y: 'T -> 'T
    abstract Mul: x: 'T * y: 'T -> 'T
    abstract Div: x: 'T * y: 'T -> 'T
    /// The correctly rounded square root.
    abstract Root: x: 'T -> 'T
    abstract Neg: x: 'T -> 'T
    /// The absolute value.
    abstract Magnitude: x: 'T -> 'T
    /// `x < y`.
    abstract Less: x: 'T * y: 'T -> bool
    abstract IsZero: x: 'T -> bool
    /// Whether a positive `x` is in the range where a double holds 53 digits; always, where the exponent is
    /// the number's own.
    abstract Normal: x: 'T -> bool
    /// Whether the run so far is no longer the arithmetic it stands for, so its answer must not be used.
    abstract Lost: bool

/// `IArith`'s operations as functions, the arithmetic first.
module internal Arith =

    let inline lift<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: float) : 'T = ar.Lift x
    let inline add<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) (y: 'T) : 'T = ar.Add(x, y)
    let inline sub<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) (y: 'T) : 'T = ar.Sub(x, y)
    let inline mul<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) (y: 'T) : 'T = ar.Mul(x, y)
    let inline div<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) (y: 'T) : 'T = ar.Div(x, y)
    let inline root<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) : 'T = ar.Root x
    let inline neg<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) : 'T = ar.Neg x
    let inline magnitude<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) : 'T = ar.Magnitude x
    let inline less<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) (y: 'T) : bool = ar.Less(x, y)
    let inline isZero<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) : bool = ar.IsZero x
    let inline normal<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T) : bool = ar.Normal x
    let inline lost<'A, 'T when 'A :> IArith<'T>> (ar: 'A) : bool = ar.Lost

/// The doubles as they are: every operation the host's own, rounded once (D49 item 2).
[<Struct>]
type internal PlainDoubles =
    interface IArith<float> with
        member _.Lift(x: float) : float = x
        member _.Add(x: float, y: float) : float = x + y
        member _.Sub(x: float, y: float) : float = x - y
        member _.Mul(x: float, y: float) : float = x * y
        member _.Div(x: float, y: float) : float = x / y
        member _.Root(x: float) : float = sqrt x
        member _.Neg(x: float) : float = -x
        member _.Magnitude(x: float) : float = abs x
        member _.Less(x: float, y: float) : bool = x < y
        member _.IsZero(x: float) : bool = x = 0.0

        member _.Normal(x: float) : bool =
            x >= 2.2250738585072014e-308 && x <= System.Double.MaxValue

        member _.Lost: bool = false

/// The internal kernels: raw arrays in, raw arrays out, each in the order DECISIONS.md D49 pins. A
/// public operation borrows its inputs' backing arrays, runs a kernel into a fresh array it owns, and
/// adopts that array — so no input is copied and no output is shared.
module internal Kernels =

#if FABLE_COMPILER
    /// `a[i]` with no bounds check under JavaScript (Phase 591), where Fable's shared checked helper
    /// costs more than the arithmetic around it (the dataframe package's `Raw` measured the same in Phase
    /// 326). Used in the rotation loops, the triangular solves, the factorizations' inner loops, the
    /// reflections and the eigenvalue iteration: every index a caller passes is within an array it
    /// allocated or whose shape it checked.
    [<Fable.Core.Emit("$1[$0]")>]
    let get (i: int) (a: 'T[]) : 'T = Fable.Core.Util.jsNative

    /// `a[i] <- v` with no bounds check under JavaScript; the same rule as `get`.
    [<Fable.Core.Emit("$0[$1] = $2")>]
    let set (a: 'T[]) (i: int) (v: 'T) : unit = Fable.Core.Util.jsNative
#else
    /// `a[i]`: the plain index on .NET.
    let inline get (i: int) (a: 'T[]) : 'T = a[i]

    /// `a[i] <- v`: the plain index on .NET.
    let inline set (a: 'T[]) (i: int) (v: 'T) : unit = a[i] <- v
#endif

    /// The one witness of the doubles as they are.
    let doubles: PlainDoubles = PlainDoubles()

    /// THE NaN a float leaves this package with (D49 item 5, D16): `Double.NaN`'s bit pattern.
    let canonical (x: float) : float =
        if System.Double.IsNaN x then System.Double.NaN else x

    /// Canonicalise a fresh array in place, then hand it to a vector without a copy.
    let adopt (xs: float[]) : Vector<float> =
        for i in 0 .. xs.Length - 1 do
            xs[i] <- canonical xs[i]

        Vector.adopt xs

    /// The element count of a `rows` by `cols` result, formed in 64 bits so it cannot wrap (Phase 780).
    /// Raises `ArgumentOutOfRangeException`, naming the operation and the shape, when the count passes
    /// `0x7FFFFFC7`, the most elements one .NET array of floats holds: a shape no allocation can serve is
    /// refused before any is tried, never allowed to wrap to a small or negative length.
    let elementCount (operation: string) (rows: int) (cols: int) : int =
        if int64 rows * int64 cols > 0x7FFFFFC7L then
            raise (
                System.ArgumentOutOfRangeException(
                    sprintf "%s: %d by %d is more elements than one array holds" operation rows cols
                )
            )

        rows * cols

    /// The backing array of a vector and where the vector starts in it — a read-only loan.
    let lend (v: Vector<float>) : float[] * int =
        let b = Vector.Unsafe.borrow v
        b.Array, b.Offset

    /// `Σ x[xo + k · xs] · y[yo + k]` for `k = 0 .. n - 1`, folded left to right from `+0.0`, each product
    /// rounded before it is added (D49 items 1 and 2), in the arithmetic `ar`. `xs` is the stride of `x`: one
    /// for a run of a column, the row count for a run of a row.
    let inline dotOf<'A, 'T when 'A :> IArith<'T>>
        (ar: 'A)
        (x: 'T[])
        (xo: int)
        (xs: int)
        (y: 'T[])
        (yo: int)
        (n: int)
        : 'T =
        let mutable acc = Arith.lift ar 0.0

        for k in 0 .. n - 1 do
            let p = Arith.mul ar (get (xo + k * xs) x) (get (yo + k) y)
            acc <- Arith.add ar acc p

        acc

    /// `Σ x[xo + k] · y[yo + k]` for `k = 0 .. n - 1`, folded left to right from `+0.0`, each product
    /// rounded before it is added (D49 items 1 and 2): `dotOf` in the doubles, bit for bit, which
    /// `LinearAlgebraLaws` holds. The doubles keep a loop of their own because .NET runs the fold written
    /// over an arithmetic at about half the speed (D1000006.1 item 2).
    let dot (x: float[]) (xo: int) (y: float[]) (yo: int) (n: int) : float =
        let mutable acc = 0.0

        for k in 0 .. n - 1 do
            let p = x[xo + k] * y[yo + k]
            acc <- acc + p

        acc

    /// `y[i] <- y[i] + a · col[co + i]` for `i = 0 .. n - 1`: the portable column update. Each `y[i]`
    /// is an independent output, so the loop is elementwise in D49 item 3's sense.
    let axpyColumnPortable (a: float) (col: float[]) (co: int) (y: float[]) (n: int) : unit =
        for i in 0 .. n - 1 do
            let p = a * col[co + i]
            y[i] <- y[i] + p

    /// The same update, a SIMD lane per row on .NET (D49 item 3): each lane forms one rounded product
    /// and one rounded sum for its own `y[i]`, so the answer is the portable member's byte for byte —
    /// which `LinearAlgebraLaws` holds. Under Fable it IS the portable member.
    let axpyColumnNative (a: float) (col: float[]) (co: int) (y: float[]) (n: int) : unit =
#if FABLE_COMPILER
        axpyColumnPortable a col co y n
#else
        let width = System.Numerics.Vector<float>.Count

        if System.Numerics.Vector.IsHardwareAccelerated && n >= width then
            let av = System.Numerics.Vector<float>(a)
            let mutable i = 0

            while i <= n - width do
                let yv = System.Numerics.Vector<float>(y, i)
                let cv = System.Numerics.Vector<float>(col, co + i)
                let p = System.Numerics.Vector.Multiply(av, cv)
                System.Numerics.Vector.Add(yv, p).CopyTo(y, i)
                i <- i + width

            while i < n do
                let p = a * col[co + i]
                y[i] <- y[i] + p
                i <- i + 1
        else
            axpyColumnPortable a col co y n
#endif

    /// `y = A · x` for a column-major `a` of `rows` by `cols` starting at `ao`, column by column
    /// (`y += x[j] · A[:,j]`, `j` ascending), so each `y[i]` accumulates in `j` order from `+0.0`
    /// (D49 item 1) — the dot of row `i` with `x`, the same sequence of roundings.
    let gemvWith
        (update: float -> float[] -> int -> float[] -> int -> unit)
        (a: float[])
        (ao: int)
        (rows: int)
        (cols: int)
        (x: float[])
        (xo: int)
        : float[] =
        let y = Array.zeroCreate<float> rows

        for j in 0 .. cols - 1 do
            update x[xo + j] a (ao + j * rows) y rows

        y

    /// `gemvWith` over the native column update.
    let gemv (a: float[]) (ao: int) (rows: int) (cols: int) (x: float[]) (xo: int) : float[] =
        gemvWith axpyColumnNative a ao rows cols x xo

    /// The scaled 2-norm of the finite `x[xo .. xo + n - 1]` (D49 item 4) in the arithmetic `ar`:
    /// `m = max |x_i|`; `0` when `m = 0`; otherwise `m · √(Σ (x_i / m)²)`, the sum folded in index order.
    let inline norm2Of<'A, 'T when 'A :> IArith<'T>> (ar: 'A) (x: 'T[]) (xo: int) (n: int) : 'T =
        let zero = Arith.lift ar 0.0
        let mutable m = zero

        for k in 0 .. n - 1 do
            let v = Arith.magnitude ar (get (xo + k) x)

            if Arith.less ar m v then
                m <- v

        if Arith.isZero ar m then
            zero
        else
            let mutable acc = zero

            for k in 0 .. n - 1 do
                let q = Arith.div ar (get (xo + k) x) m
                let sq = Arith.mul ar q q
                acc <- Arith.add ar acc sq

            Arith.mul ar m (Arith.root ar acc)

    /// The scaled 2-norm of `x[xo .. xo + n - 1]` (D49 item 4): `m = max |x_i|`; NaN when any element is
    /// NaN; `+∞` when `m = +∞`; `0` when `m = 0`; otherwise `m · √(Σ (x_i / m)²)`, the sum folded in index
    /// order. The host's `hypot` is never called.
    let norm2 (x: float[]) (xo: int) (n: int) : float =
        let mutable m = 0.0
        let mutable nan = false

        for k in 0 .. n - 1 do
            let v = x[xo + k]

            if System.Double.IsNaN v then
                nan <- true
            elif abs v > m then
                m <- abs v

        if nan then
            System.Double.NaN
        elif System.Double.IsPositiveInfinity m then
            System.Double.PositiveInfinity
        elif m = 0.0 then
            0.0
        else
            let mutable acc = 0.0

            for k in 0 .. n - 1 do
                let q = x[xo + k] / m
                let sq = q * q
                acc <- acc + sq

            m * sqrt acc

    /// `norm2 [| a; b |]` without the array: the same comparisons, the same two quotients squared and
    /// folded from `+0.0` in the order `a`, `b`, the same product with the root — so the same bits,
    /// which `LinearAlgebraLaws` holds. The radius of every Givens rotation (D49 item 8).
    let norm2Pair (a: float) (b: float) : float =
        if System.Double.IsNaN a || System.Double.IsNaN b then
            System.Double.NaN
        else
            let mutable m = 0.0

            if abs a > m then
                m <- abs a

            if abs b > m then
                m <- abs b

            if System.Double.IsPositiveInfinity m then
                System.Double.PositiveInfinity
            elif m = 0.0 then
                0.0
            else
                let qa = a / m
                let qb = b / m
                let mutable acc = 0.0
                let sa = qa * qa
                acc <- acc + sa
                let sb = qb * qb
                acc <- acc + sb
                m * sqrt acc

    /// The rotation `(c, s)` applied to `n` pairs, `u[uo + k]` the first element of pair `k` and
    /// `v[vo + k]` the second: `u' = c·u + s·v`, `v' = c·v − s·u`, each two rounded products and one
    /// rounded sum or difference in that operand order (D49 items 2 and 8) — `Givens.apply` pair by
    /// pair. The portable member.
    let rotatePortable (c: float) (s: float) (u: float[]) (uo: int) (v: float[]) (vo: int) (n: int) : unit =
        for k in 0 .. n - 1 do
            let x = get (uo + k) u
            let y = get (vo + k) v
            let cx = c * x
            let sy = s * y
            let cy = c * y
            let sx = s * x
            set u (uo + k) (cx + sy)
            set v (vo + k) (cy - sx)

    /// The same rotation, a SIMD lane per pair on .NET (D49 item 3): each lane forms the same four
    /// rounded products and two rounded sums for its own pair, with no fused multiply-add, so the
    /// answer is the portable member's byte for byte — which `LinearAlgebraLaws` holds. Under Fable it
    /// IS the portable member.
    let rotateNative (c: float) (s: float) (u: float[]) (uo: int) (v: float[]) (vo: int) (n: int) : unit =
#if FABLE_COMPILER
        rotatePortable c s u uo v vo n
#else
        let width = System.Numerics.Vector<float>.Count

        if System.Numerics.Vector.IsHardwareAccelerated && n >= width then
            let cv = System.Numerics.Vector<float>(c)
            let sv = System.Numerics.Vector<float>(s)
            let mutable k = 0

            while k <= n - width do
                let xv = System.Numerics.Vector<float>(u, uo + k)
                let yv = System.Numerics.Vector<float>(v, vo + k)
                let cx = System.Numerics.Vector.Multiply(cv, xv)
                let sy = System.Numerics.Vector.Multiply(sv, yv)
                let cy = System.Numerics.Vector.Multiply(cv, yv)
                let sx = System.Numerics.Vector.Multiply(sv, xv)
                System.Numerics.Vector.Add(cx, sy).CopyTo(u, uo + k)
                System.Numerics.Vector.Subtract(cy, sx).CopyTo(v, vo + k)
                k <- k + width

            rotatePortable c s u (uo + k) v (vo + k) (n - k)
        else
            rotatePortable c s u uo v vo n
#endif

/// Exact scaling by powers of two (compute#5, `D1000005.1` item 3), from comparisons and multiplications
/// only — no host `frexp`, `ldexp` or `pow` — so every host forms the same bits. A product by `2ᵏ` is exact
/// wherever it stays in the normal range, which is what lets a factorization run at a unit scale and
/// answer at the matrix's own.
module internal Binary =

    /// `2^(2^i)` for `i = 0 .. 9`, each the square of the one before: exact.
    let private up: float[] =
        let a = Array.create 10 2.0

        for i in 1..9 do
            a[i] <- a[i - 1] * a[i - 1]

        a

    /// `2^(−2^i)` for `i = 0 .. 9`: exact.
    let private down: float[] =
        let a = Array.create 10 0.5

        for i in 1..9 do
            a[i] <- a[i - 1] * a[i - 1]

        a

    /// `2ᵉ` for `e` in `−1074 .. 1023`, every one representable: the binary digits of `e` multiplied in,
    /// every partial product a power of two no smaller than the answer, so exact.
    let pow2 (e: int) : float =
        if e >= 0 then
            let mutable p = 1.0

            for i in 0..9 do
                if (e >>> i) &&& 1 = 1 then
                    p <- p * up[i]

            p
        elif e >= -1022 then
            let mutable p = 1.0

            for i in 0..9 do
                if ((-e) >>> i) &&& 1 = 1 then
                    p <- p * down[i]

            p
        else
            // `2⁻¹⁰²²` is the least normal power; the rest is a factor `2^(e + 1022)` of `−52 .. −1`.
            let mutable p = 1.0

            for i in 0..9 do
                if (1022 >>> i) &&& 1 = 1 then
                    p <- p * down[i]

            let mutable q = 1.0

            for i in 0..9 do
                if ((-(e + 1022)) >>> i) &&& 1 = 1 then
                    q <- q * down[i]

            p * q

    /// The binary exponent of a finite, non-zero `x`: the `e` with `2ᵉ ≤ |x| < 2ᵉ⁺¹`, from `−1074` to
    /// `1023`. Each step multiplies by a power of two and stays in `[2⁻¹⁰¹⁰, 2¹⁰²⁴)`, so it is exact.
    let exponent (x: float) : int =
        let mutable a = abs x
        let mutable e = 0

        if a >= 2.0 then
            for i in 9..-1..0 do
                if a >= up[i] then
                    a <- a * down[i]
                    e <- e + (1 <<< i)
        elif a < 1.0 then
            // A subnormal is first lifted by `2⁶⁴`, so the ten steps below reach it.
            if a < down[9] * down[9] * 4.0 then
                a <- a * up[6]
                e <- e - 64

            for i in 9..-1..0 do
                if a < down[i] then
                    a <- a * up[i]
                    e <- e - (1 <<< i)

            // Now `a` is in `[1/2, 1)`.
            e <- e - 1

        e

    /// `x · 2ᵉ`, rounded once, for any integer `e`: exact in the normal range, an infinity beyond the
    /// largest double, the nearest subnormal or a zero of `x`'s sign below the least normal. A zero, an
    /// infinity or a NaN `x` is returned as it is.
    let ldexp (x: float) (e: int) : float =
        if x = 0.0 || System.Double.IsNaN x || System.Double.IsInfinity x then
            x
        elif e >= -1074 && e <= 1023 then
            // One product of two exact operands: IEEE-754 rounds it once.
            x * pow2 e
        elif e > 1023 then
            // Upward steps are exact until the answer itself passes the largest double.
            let mutable y = x
            let mutable r = e

            while r > 1023 do
                y <- y * pow2 1023
                r <- r - 1023

            y * pow2 r
        else
            let ex = exponent x
            let t = ex + e

            if t < -1075 then
                (if x < 0.0 then -0.0 else 0.0)
            else
                // `x · 2⁻ᵉˣ` is in `[1, 2)`, formed upward or downward in the normal range, so exact; halved,
                // still exact; then one product rounds it into the subnormals.
                let y =
                    if -ex > 1023 then
                        x * pow2 1023 * pow2 (-ex - 1023)
                    else
                        x * pow2 (-ex)

                (y * 0.5) * pow2 (t + 1)

    /// The largest magnitude of `a[o .. o + n − 1]`, every entry finite; `0` for none.
    let maxAbs (a: float[]) (o: int) (n: int) : float =
        let mutable m = 0.0

        for k in 0 .. n - 1 do
            let v = abs a[o + k]

            if v > m then
                m <- v

        m

    /// The exponent `s` that puts the largest magnitude `m` of a finite array at the unit scale:
    /// `2ˢ · m` in `[1, 2)`, or with `even` set, `s` even and `2ˢ · m` in `[1, 4)`, so that a square root
    /// scales by `2^(s/2)` exactly. `0` when `m` is zero.
    let unitScale (even: bool) (m: float) : int =
        if m = 0.0 then
            0
        else
            let ex = exponent m

            if not even || ex % 2 = 0 then -ex else -(ex - 1)

/// What the two factorizations share (compute#5, `D1000005.1` items 3 and 6): the checks of the matrix,
/// its copy at scales that round no entry, and the solve around a factor held at those scales.
module internal Factoring =

    let private finite (v: float) =
        not (System.Double.IsNaN v || System.Double.IsInfinity v)

    /// The first index of `a[o .. o + n − 1]` holding a NaN or an infinity.
    let firstNotFinite (a: float[]) (o: int) (n: int) : int option =
        let mutable bad = -1
        let mutable k = 0

        while bad < 0 && k < n do
            if not (finite a[o + k]) then
                bad <- k

            k <- k + 1

        if bad < 0 then None else Some bad

    /// The matrix's backing, offset and order, after two checks in this order: it is square (else
    /// `NotSquare`); every entry is finite (else `NotFinite`, the first in column-major order).
    let squareAndFinite (m: Matrix) : Result<float[] * int * int, FactorError> =
        if m.Rows <> m.Cols then
            Error(FactorError.NotSquare m.Dims)
        else
            let a, o = Kernels.lend m.Storage
            let n = m.Rows

            match firstNotFinite a o (n * n) with
            | Some k -> Error(FactorError.NotFinite(k % n, k / n))
            | None -> Ok(a, o, n)

    /// A fresh copy of the `n` by `n` matrix at `a[o ..]`, the entry at row `i`, column `j` multiplied by
    /// `2^(rowScale i + colScale j)` and rounded once.
    let scaled (a: float[]) (o: int) (n: int) (rowScale: int -> int) (colScale: int -> int) : float[] =
        let w = Array.zeroCreate<float> (n * n)

        for j in 0 .. n - 1 do
            let cj = colScale j

            for i in 0 .. n - 1 do
                w[j * n + i] <- Binary.ldexp a[o + j * n + i] (rowScale i + cj)

        w

    /// `2⁻¹⁰²²`, the least normal double: a result below it in magnitude has fewer than 53 digits.
    let tiny: float = Binary.pow2 -1022

    /// Whether `y`, `x · 2ˢ` rounded once, is `x · 2ˢ` exactly: a finite result at or above `2⁻¹⁰²²` in
    /// magnitude is; a subnormal, a zero or an infinity is when scaling it back recovers `x`.
    let exactAs (x: float) (y: float) (s: int) : bool =
        x = 0.0
        || abs y >= tiny && abs y <= System.Double.MaxValue
        || Binary.ldexp y (-s) = x

    /// Whether `x · 2ˢ` is exactly a double.
    let exact (x: float) (s: int) : bool = exactAs x (Binary.ldexp x s) s

    /// Whether a value whose loss to gradual underflow is at most `bound · 2⁻¹⁰⁷⁵` may be answered as it
    /// stands: the loss is below `2⁻⁵⁰` of its magnitude. A zero with any loss may not.
    let withinLoss (bound: float) (value: float) : bool =
        bound = 0.0 || bound < Binary.ldexp (abs value) 1025

    /// The loss, in units of `2⁻¹⁰⁷⁵`, of a product or quotient `r` of non-zero operands rounded to the
    /// subnormal range: one unit when it fell below `2⁻¹⁰²²` (to zero included), else none.
    let underflowed (r: float) : float = if abs r < tiny then 1.0 else 0.0

    /// The column scales of the `n` by `n` matrix at `a[o ..]`, and the matrix at them. Column `j`'s is
    /// the unit scale, putting its largest magnitude in `[1, 2)`, when every entry of the column is
    /// exactly a double at it; otherwise the least scale, no greater than zero, that keeps the smallest
    /// non-zero magnitude at or above `2⁻¹⁰²²`, at which every entry is exact. So no entry is rounded by
    /// the scaling (D1000005.1 item 3).
    let columnScaled (a: float[]) (o: int) (n: int) : int[] * float[] =
        let c =
            Array.init n (fun j -> Binary.unitScale false (Binary.maxAbs a (o + j * n) n))

        let w = scaled a o n (fun _ -> 0) (fun j -> c[j])

        for j in 0 .. n - 1 do
            let mutable ok = true

            for i in 0 .. n - 1 do
                if ok && not (exactAs a[o + j * n + i] w[j * n + i] c[j]) then
                    ok <- false

            if not ok then
                let mutable least = System.Double.MaxValue

                for i in 0 .. n - 1 do
                    let v = abs a[o + j * n + i]

                    if v <> 0.0 && v < least then
                        least <- v

                c[j] <- min (-1022 - Binary.exponent least) 0

                for i in 0 .. n - 1 do
                    w[j * n + i] <- Binary.ldexp a[o + j * n + i] c[j]

        c, w

    /// The symmetric scales of the `n` by `n` matrix at `a[o ..]`, and the matrix at them: `d_j`, half the
    /// even unit scale of the diagonal entry, when every entry `a[i,j] · 2^(d_i + d_j)` is exactly a
    /// double; otherwise `max(d_j, 0)`, which only scales up, so rounds no entry and overflows none of a
    /// positive definite matrix's (an entry it overflows has `a[i,j]² > a[i,i] · a[j,j]`).
    let symmetricScaled (a: float[]) (o: int) (n: int) : int[] * float[] =
        let d = Array.init n (fun j -> Binary.unitScale true (abs a[o + j * n + j]) / 2)

        let w = scaled a o n (fun i -> d[i]) (fun j -> d[j])
        let mutable ok = true

        for j in 0 .. n - 1 do
            for i in 0 .. n - 1 do
                if ok && not (exactAs a[o + j * n + i] w[j * n + i] (d[i] + d[j])) then
                    ok <- false

        if ok then
            d, w
        else
            let up = Array.map (fun s -> max s 0) d
            up, scaled a o n (fun i -> up[i]) (fun j -> up[j])

    /// Forward substitution `Rᵀ · z = y` over the upper-triangular `R` at `a[o ..]`, in
    /// `UpperTriangular.solveUpperT`'s order: `z_i = (((y_i − R[0,i]·z_0) − R[1,i]·z_1) − …) / R[i,i]`.
    /// Beside each `z_i`, a bound on what gradual underflow took from it, in units of `2⁻¹⁰⁷⁵`, carried
    /// from the bounds `ly` on `y`. The diagonal has no zero.
    let forward (a: float[]) (o: int) (n: int) (y: float[]) (ly: float[]) : float[] * float[] =
        let z = Array.zeroCreate<float> n
        let lz = Array.zeroCreate<float> n

        for i in 0 .. n - 1 do
            let mutable s = y[i]
            let mutable lost = ly[i]

            // Unchecked under JavaScript (`Kernels.get`): every index is within the order.
            for j in 0 .. i - 1 do
                let r = Kernels.get (o + i * n + j) a
                let zj = Kernels.get j z
                let p = r * zj
                s <- s - p
                lost <- lost + abs r * Kernels.get j lz

                if r <> 0.0 && zj <> 0.0 then
                    lost <- lost + underflowed p

            let d = a[o + i * n + i]
            let q = s / d
            z[i] <- q
            lz[i] <- lost / abs d + (if s <> 0.0 then underflowed q else 0.0)

        z, lz

    /// Back substitution `R · z = y` over the upper-triangular `R` at `a[o ..]`, in
    /// `UpperTriangular.solveUpper`'s order: for `j` from `n − 1` down, `z_j = y'_j / R[j,j]`, then
    /// `y'_i ← y'_i − z_j · R[i,j]` for every `i < j`. The bounds are carried as `forward`'s are.
    let backward (a: float[]) (o: int) (n: int) (y: float[]) (ly: float[]) : float[] * float[] =
        let x = Array.copy y
        let lx = Array.copy ly

        for j in n - 1 .. -1 .. 0 do
            let s = x[j]
            let d = a[o + j * n + j]
            let xj = s / d
            x[j] <- xj
            lx[j] <- lx[j] / abs d + (if s <> 0.0 then underflowed xj else 0.0)

            let lj = lx[j]

            // Unchecked under JavaScript (`Kernels.get`, `Kernels.set`): every index is within the order.
            for i in 0 .. j - 1 do
                let r = Kernels.get (o + j * n + i) a
                let p = xj * r
                Kernels.set x i (Kernels.get i x - p)

                let lost =
                    Kernels.get i lx
                    + abs r * lj
                    + (if r <> 0.0 && xj <> 0.0 then underflowed p else 0.0)

                Kernels.set lx i lost

        x, lx

    /// A value `m · 2^e` with an exponent of its own: `m` is zero or in `[1, 2)`. Products, quotients and
    /// differences of such values are each rounded once, to 53 digits, and never overflow or underflow.
    module Wide =

        /// `x · 2^e` with its significand put in `[1, 2)`, exactly.
        let make (x: float) (e: int) : struct (float * int) =
            let a = abs x

            if x = 0.0 then
                struct (0.0, 0)
            elif a >= 1.0 && a < 2.0 then
                struct (x, e)
            elif a >= 2.0 && a < 4.0 then
                // A product of two significands: one halving, exact.
                struct (x * 0.5, e + 1)
            elif a >= 0.5 && a < 1.0 then
                // A quotient of two significands: one doubling, exact.
                struct (x * 2.0, e - 1)
            else
                let k = Binary.exponent x
                struct (Binary.ldexp x (-k), e + k)

        let mul (struct (a: float, ea: int)) (struct (b: float, eb: int)) : struct (float * int) =
            make (a * b) (ea + eb)

        let div (struct (a: float, ea: int)) (struct (b: float, eb: int)) : struct (float * int) =
            make (a / b) (ea - eb)

        /// `a − b`: the smaller-exponent operand is brought to the larger's, where only a part below half
        /// a unit of the larger's last place can round, then the difference is rounded once.
        let sub (struct (a: float, ea: int) as u) (struct (b: float, eb: int)) : struct (float * int) =
            if b = 0.0 then u
            elif a = 0.0 then struct (-b, eb)
            elif ea >= eb then make (a - Binary.ldexp b (eb - ea)) ea
            else make (Binary.ldexp a (ea - eb) - b) eb

        let neg (struct (a: float, ea: int)) : struct (float * int) = struct (-a, ea)

        /// `a + b`, as `sub` forms `a − (−b)`.
        let add (u: struct (float * int)) (v: struct (float * int)) : struct (float * int) = sub u (neg v)

        let magnitude (struct (a: float, ea: int)) : struct (float * int) = struct (abs a, ea)

        /// The correctly rounded square root of a value that is not negative: an odd exponent gives one
        /// binade to the significand, exactly, so the host's root of a double in `[1, 4)` is the whole of it.
        let root (struct (a: float, ea: int)) : struct (float * int) =
            if a = 0.0 then struct (0.0, 0)
            elif ea % 2 = 0 then struct (sqrt a, ea / 2)
            else struct (sqrt (a * 2.0), (ea - 1) / 2)

        /// `a < b`.
        let less (struct (a: float, ea: int)) (struct (b: float, eb: int)) : bool =
            if a = 0.0 then b > 0.0
            elif b = 0.0 then a < 0.0
            elif a < 0.0 && b > 0.0 then true
            elif a > 0.0 && b < 0.0 then false
            elif a > 0.0 then ea < eb || (ea = eb && a < b)
            else ea > eb || (ea = eb && a < b)

        let isZero (struct (a: float, _: int)) : bool = a = 0.0

        /// The double nearest the value: rounded once, an infinity beyond the largest double.
        let toFloat (struct (a: float, ea: int)) : float = Binary.ldexp a ea

        /// `forward`'s order over values with their own exponents, in place.
        let forward (a: float[]) (o: int) (n: int) (y: struct (float * int)[]) : unit =
            for i in 0 .. n - 1 do
                let mutable s = y[i]

                for j in 0 .. i - 1 do
                    s <- sub s (mul (make a[o + i * n + j] 0) y[j])

                y[i] <- div s (make a[o + i * n + i] 0)

        /// `backward`'s order over values with their own exponents, in place.
        let backward (a: float[]) (o: int) (n: int) (y: struct (float * int)[]) : unit =
            for j in n - 1 .. -1 .. 0 do
                let xj = div y[j] (make a[o + j * n + j] 0)
                y[j] <- xj

                for i in 0 .. j - 1 do
                    y[i] <- sub y[i] (mul xj (make a[o + j * n + i] 0))

    /// The solve of a system through a factor held at its scales. `b` is checked: its length
    /// (`RightSideLength`), then its entries (`RightSideNotFinite`, the first); then `singular`, the
    /// lowest zero pivot, is refused as `Singular` before any arithmetic.
    ///
    /// The plain solve: each entry multiplied by `2^pre[i]` and the whole by the `2^q` that puts the
    /// largest of them in `[1, 2)`; `plain` solves at that scale; `x[i] = 2^(post[i] − q) · z[i]`, rounded
    /// once. It is answered when the scaling rounded no entry, no step left the double range, and every
    /// `z[i]` lost less than `2⁻⁵⁰` of itself to gradual underflow. Otherwise the wide solve answers: the
    /// same steps in the same order over values that carry their own exponents (`Wide`), from
    /// `b[i] · 2^pre[i]` exactly, with `x[i] = 2^post[i] · z[i]` rounded once. Either way, an entry of `x`
    /// beyond the largest double is `SolutionOverflow`, the first.
    let solveScaled
        (order: int)
        (pre: int[])
        (post: int[])
        (singular: int option)
        (b: Vector<float>)
        (plain: float[] -> float[] -> float[] * float[])
        (wide: struct (float * int)[] -> unit)
        : Result<Vector<float>, FactorError> =
        if b.Length <> order then
            Error(FactorError.RightSideLength(order, b.Length))
        else
            let ba, bo = Kernels.lend b

            match firstNotFinite ba bo order, singular with
            | Some i, _ -> Error(FactorError.RightSideNotFinite i)
            | None, Some k -> Error(FactorError.Singular k)
            | None, None ->
                // The largest binary exponent of `b[i] · 2^pre[i]`, read without forming the product.
                let mutable top = System.Int32.MinValue

                for i in 0 .. order - 1 do
                    let v = ba[bo + i]

                    if v <> 0.0 then
                        let e = Binary.exponent v + pre[i]

                        if e > top then
                            top <- e

                let q = if top = System.Int32.MinValue then 0 else -top

                let answered =
                    if Array.forall id (Array.init order (fun i -> exact ba[bo + i] (pre[i] + q))) then
                        let z, lz =
                            plain
                                (Array.init order (fun i -> Binary.ldexp ba[bo + i] (pre[i] + q)))
                                (Array.zeroCreate order)

                        let x = Array.init order (fun i -> Binary.ldexp z[i] (post[i] - q))

                        let clean =
                            Array.forall id (Array.init order (fun i -> finite z[i] && withinLoss lz[i] z[i]))

                        if clean then Some x else None
                    else
                        None

                let x =
                    match answered with
                    | Some x -> x
                    | None ->
                        let y = Array.init order (fun i -> Wide.make ba[bo + i] pre[i])
                        wide y

                        Array.init order (fun i ->
                            let struct (m, e) = y[i]
                            Binary.ldexp m (e + post[i]))

                match firstNotFinite x 0 order with
                | Some i -> Error(FactorError.SolutionOverflow i)
                | None -> Ok(Kernels.adopt x)

/// The storage operations over `Matrix`: construction, reads and the transpose. Every constructor
/// takes a fresh backing it owns; every read that answers a column answers a zero-copy view.
[<RequireQualifiedAccess>]
module Matrix =

    let private ofStorage (rows: int) (cols: int) (data: float[]) : Matrix = Matrix(rows, cols, Kernels.adopt data)

    /// The number of rows.
    let rows (m: Matrix) : int = m.Rows

    /// The number of columns.
    let cols (m: Matrix) : int = m.Cols

    /// The shape.
    let dims (m: Matrix) : Dims = m.Dims

    /// The element at row `i`, column `j`; raises `IndexOutOfRangeException` outside the shape.
    let item (i: int) (j: int) (m: Matrix) : float = m[i, j]

    /// A `rows` by `cols` matrix whose element at `(i, j)` is `f i j`, called column by column, rows
    /// ascending within a column. Raises `ArgumentOutOfRangeException` on a negative dimension, or on a
    /// shape of more elements than one array holds (Phase 780): a shape is an argument, not data.
    let init (rows: int) (cols: int) (f: int -> int -> float) : Matrix =
        if rows < 0 then
            raise (System.ArgumentOutOfRangeException "rows")

        if cols < 0 then
            raise (System.ArgumentOutOfRangeException "cols")

        let data = Array.zeroCreate<float> (Kernels.elementCount "Matrix.init" rows cols)

        for j in 0 .. cols - 1 do
            for i in 0 .. rows - 1 do
                data[j * rows + i] <- f i j

        ofStorage rows cols data

    /// The `n` by `n` identity. Raises `ArgumentOutOfRangeException` on a negative order.
    let identity (n: int) : Matrix =
        init n n (fun i j -> if i = j then 1.0 else 0.0)

    /// A matrix whose columns are `columns`, in order — one copy into contiguous column-major storage.
    /// No column is a `0` by `0` matrix; columns of unequal length are refused as a shape mismatch
    /// naming the first column's shape and the first that differs. Raises `ArgumentOutOfRangeException`
    /// when the columns hold more elements than one array does (Phase 780), as `init` does.
    let ofColumns (columns: Vector<float> list) : Result<Matrix, LinAlgError> =
        match columns with
        | [] -> Ok(Matrix(0, 0, Vector.empty))
        | first :: _ ->
            let rows = first.Length

            match columns |> List.tryFind (fun c -> c.Length <> rows) with
            | Some c ->
                Error(
                    LinAlgError.ShapeMismatch(
                        "Matrix.ofColumns",
                        { Rows = rows; Cols = 1 },
                        { Rows = c.Length; Cols = 1 }
                    )
                )
            | None ->
                let cols = List.length columns

                let data =
                    Array.zeroCreate<float> (Kernels.elementCount "Matrix.ofColumns" rows cols)

                columns
                |> List.iteri (fun j c ->
                    let src, off = Kernels.lend c

                    for i in 0 .. rows - 1 do
                        data[j * rows + i] <- src[off + i])

                Ok(ofStorage rows cols data)

    /// Column `j` as a vector — a ZERO-COPY view of the matrix's storage. Raises
    /// `IndexOutOfRangeException` outside `0 .. cols - 1`.
    let column (j: int) (m: Matrix) : Vector<float> =
        if j < 0 || j >= m.Cols then
            raise (System.IndexOutOfRangeException())

        Vector.slice (j * m.Rows) m.Rows m.Storage

    /// Every column, in order, each a zero-copy view.
    let columns (m: Matrix) : Vector<float> list =
        [ for j in 0 .. m.Cols - 1 -> column j m ]

    /// The transpose: a new matrix, every element moved and none computed.
    let transpose (m: Matrix) : Matrix =
        let src, off = Kernels.lend m.Storage
        let rows, cols = m.Rows, m.Cols
        let data = Array.zeroCreate<float> (rows * cols)

        for j in 0 .. cols - 1 do
            for i in 0 .. rows - 1 do
                data[i * cols + j] <- src[off + j * rows + i]

        ofStorage cols rows data

    /// The elements in column-major order — a fresh array, never the storage.
    let toColumnMajor (m: Matrix) : float[] = Vector.toArray m.Storage
