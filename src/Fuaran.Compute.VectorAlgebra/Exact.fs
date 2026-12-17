namespace Fuaran.Compute.VectorAlgebra

open System

/// Exact scaling by powers of two, and the guards that keep an intermediate from leaving the range of the
/// doubles while the answer lies in it (D1000009.1 items 4 to 6). Nothing here calls a host mathematics
/// function: every power is built by multiplications by two, which are exact, so each answers the same bits
/// on .NET and under Fable.
module internal Exact =

    /// Whether `x` is neither an infinity nor NaN.
    let finite (x: float) : bool =
        not (Double.IsNaN x || Double.IsInfinity x)

    /// `|x|`, by a comparison and an exact negation.
    let magnitude (x: float) : float = if x < 0.0 then -x else x

    /// `2ᵉ` for `e` in `−1074 .. 1023`, at index `e + 1074`: the least subnormal doubled 2097 times, each
    /// doubling exact.
    let private powers: float[] =
        let p = Array.create 2098 0.0
        p[0] <- 4.9406564584124654e-324

        for i in 1..2097 do
            p[i] <- p[i - 1] * 2.0

        p

    /// `2ᵉ`, for `e` in `−1074 .. 1023`.
    let pow2 (e: int) : float = powers[e + 1074]

    /// The least normal double, `2⁻¹⁰²²`.
    let leastNormal: float = pow2 -1022

    /// The binary exponent of a finite, non-zero `x`: the `e` with `2ᵉ ≤ |x| < 2ᵉ⁺¹`, by bisection over the
    /// powers, comparisons alone.
    let exponent (x: float) : int =
        let a = magnitude x
        // `powers[lo] ≤ a < powers[hi]`, with `hi = 2098` standing for `2¹⁰²⁴`.
        let mutable lo = 0
        let mutable hi = 2098

        while hi - lo > 1 do
            let mid = (lo + hi) / 2

            if powers[mid] <= a then lo <- mid else hi <- mid

        lo - 1074

    /// `x · 2ᵏ` for any `k`, the product of exact steps: exact wherever the answer is a normal double, an
    /// infinity of `x`'s sign beyond the largest, and otherwise rounded ONCE among the subnormals. `x` is
    /// finite; a zero is answered as itself.
    let ldexp (x: float) (k: int) : float =
        if x = 0.0 || not (finite x) then
            x
        else
            let e = exponent x
            // `m` is `x` brought to `[1, 2)` in magnitude, exactly: two steps where one power would leave the
            // range of the table.
            let down = -e

            let m =
                if down > 1023 then
                    x * pow2 (down - 1023) * pow2 1023
                else
                    x * pow2 down

            let target = e + k

            if target > 1023 then
                (if x < 0.0 then
                     Double.NegativeInfinity
                 else
                     Double.PositiveInfinity)
            elif target >= -1074 then
                // A normal answer is exact; a subnormal one is the one rounding of this product.
                m * pow2 target
            elif target >= -1076 then
                // Halve or quarter `m` exactly first, so the product with the least subnormal rounds once.
                m * pow2 (target + 1074) * pow2 -1074
            else
                // Below half the least subnormal: zero of `x`'s sign.
                m * 0.0

    /// The power `2ᵏ` that puts the largest magnitude of a list in `[1, 2)`, as `k`: zero for an all-zero
    /// list. Every entry is finite.
    let unitScale (largest: float) : int =
        if largest = 0.0 then 0 else -(exponent largest)

    /// `x · 2ᵏ`, exact where the product is a normal double: two steps where `2ᵏ` itself is beyond the table.
    let scaleBy (k: int) (x: float) : float =
        if k > 1023 then x * pow2 (k - 1023) * pow2 1023
        elif k < -1022 then x * pow2 (k + 1022) * pow2 -1022
        else x * pow2 k

    /// The factor an overflowing sum of products is formed under: both operands times `2⁻⁵¹⁴`, so no
    /// product of two finite doubles exceeds `2¹⁰²⁰` and no sum of four of them overflows.
    let shrink: float = pow2 -514

    /// The answer of a sum formed under `shrink` on both operands, brought back: two exact steps of `2⁵¹⁴`,
    /// exact or an infinity.
    let unshrink (x: float) : float = x * pow2 514 * pow2 514

    /// The scaled Euclidean norm of a list (the geometric algebra's `scaled`, D88): `m √(Σ (vᵢ/m)²)` with
    /// `m` the largest magnitude, the squares folded in index order from `+0.0`, so no square overflows or
    /// underflows to lose the answer. NaN for any NaN, `+∞` for any infinity, zero for all zeros.
    let norm (v: float[]) : float =
        let mutable m = 0.0
        let mutable nan = false
        let n = v.Length

        for i in 0 .. n - 1 do
            let x = v[i]

            if Double.IsNaN x then
                nan <- true
            elif x > m then
                m <- x
            elif -x > m then
                m <- -x

        if nan then
            Double.NaN
        elif Double.IsPositiveInfinity m then
            Double.PositiveInfinity
        elif m = 0.0 then
            0.0
        else
            let mutable s = 0.0

            for i in 0 .. n - 1 do
                let q = v[i] / m
                s <- s + q * q

            m * sqrt s

    /// The unit vector of a finite, non-zero list: `(vᵢ / m) / √(Σ (vᵢ/m)²)`. The quotients by the largest
    /// magnitude are at most one and the root lies in `[1, 2]`, so nothing overflows; a component far below
    /// the largest is answered among the subnormals with its one rounding.
    let unit (v: float[]) : Result<float[], VectorError> =
        let n = v.Length
        let mutable bad = -1
        let mutable m = 0.0

        for i in 0 .. n - 1 do
            let x = v[i]

            if bad < 0 && not (finite x) then
                bad <- i

            let a = magnitude x

            if a > m then
                m <- a

        if bad >= 0 then
            Error(VectorError.NotFinite bad)
        elif m = 0.0 then
            Error VectorError.ZeroVector
        else
            let q = Array.zeroCreate n
            let mutable s = 0.0

            for i in 0 .. n - 1 do
                let x = v[i] / m
                q[i] <- x
                s <- s + x * x

            let root = sqrt s

            for i in 0 .. n - 1 do
                q[i] <- q[i] / root

            Ok q


    /// The answers of a kernel of sums of products, `plain` formed on the operands and `shrunk` formed on both
    /// operands under `shrink`: each plain answer that is finite, else its shrunk answer brought back. Each
    /// kernel is a sum of products of one entry of each operand, so the shrunk answer is the plain one's image
    /// under `2⁻¹⁰²⁸` wherever neither under- nor overflows, and an infinity is answered only where the true
    /// sum lies beyond the largest double (D1000009.1 item 5). Read only where a plain answer is not finite
    /// and every operand is.
    let pick (plain: float[]) (shrunk: float[]) : float[] =
        Array.map2 (fun p s -> if finite p then p else unshrink s) plain shrunk

    /// The column scales of a finite `n`×`n` matrix listed column by column, and the scaled entries: column
    /// `j` multiplied by `2^kⱼ`, the power that puts its largest magnitude in `[1, 2)` (zero for a zero
    /// column). Exact, but for an entry far below its column's largest, which may round among the
    /// subnormals: an absolute error of at most `2⁻¹⁰⁷⁵` against entries near one.
    let scaleColumns (n: int) (a: float[]) : int[] * float[] =
        let scales =
            Array.init n (fun j ->
                let mutable m = 0.0

                for i in 0 .. n - 1 do
                    let x = magnitude a[n * j + i]

                    if x > m then
                        m <- x

                unitScale m)

        scales, Array.init (n * n) (fun index -> scaleBy scales[index / n] a[index])

    /// `(num / den) · 2ᵏ` for a finite `num` and a finite, non-zero `den`, formed without leaving the range of
    /// the doubles: both brought to `[1, 2)` exactly, their quotient rounded once, and the power restored by
    /// `ldexp` (a second rounding only for an answer among the subnormals). A zero numerator answers the
    /// zero of the quotient's sign.
    let quotient (num: float) (den: float) (k: int) : float =
        if num = 0.0 then
            num / den
        else
            let en = exponent num
            let ed = exponent den
            ldexp (scaleBy (-en) num / scaleBy (-ed) den) (en - ed + k)
