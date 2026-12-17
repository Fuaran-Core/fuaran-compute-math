namespace Fuaran.Compute.VectorAlgebra

open System

/// Exact scaling by powers of two, and the arithmetic with an exponent of its own (`Wide`) that keeps an
/// intermediate from leaving the range of the doubles while the answer lies in it (D1000009.1 items 4 to 6).
/// Nothing here calls a host mathematics function: every power is built by multiplications by two, which are
/// exact, so each answers the same bits on .NET and under Fable.
module internal Exact =

    /// Whether `x` is neither an infinity nor NaN.
    let inline finite (x: float) : bool =
        not (Double.IsNaN x || Double.IsInfinity x)

    /// `|x|`, by a comparison and an exact negation.
    let inline magnitude (x: float) : float = if x < 0.0 then -x else x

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

    /// `m · 2ᵉ` for an `m` of magnitude in `[1, 2)`, placed in the doubles with ONE rounding: exact wherever
    /// the answer is a normal double, an infinity of `m`'s sign beyond the largest, the one rounding of the
    /// product among the subnormals, and a zero of `m`'s sign below half the least subnormal.
    let place (m: float) (e: int) : float =
        if e > 1023 then
            (if m < 0.0 then
                 Double.NegativeInfinity
             else
                 Double.PositiveInfinity)
        elif e >= -1074 then
            m * pow2 e
        elif e >= -1076 then
            // Halve or quarter `m` exactly first, so the product with the least subnormal rounds once.
            m * pow2 (e + 1074) * pow2 -1074
        else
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

    /// `x · 2ᵏ` for any `k`: `x` brought to `[1, 2)` exactly and placed (`place`), so exact wherever the answer
    /// is a normal double and rounded once otherwise. `x` is finite; a zero is answered as itself.
    let ldexp (x: float) (k: int) : float =
        if x = 0.0 || not (finite x) then
            x
        else
            let e = exponent x
            place (scaleBy (-e) x) (e + k)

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

    /// `2⁻¹⁰²²`, `2⁻⁴⁰⁰` and `2⁴⁰⁰`, the squares of `2⁻⁵¹¹`, `2⁻²⁰⁰` and `2²⁰⁰`, written as the decimals that
    /// read back as them exactly. The guards below compare a square with them: a square is rounded
    /// monotonically and each bound is an exact square, so `x² ≥ 2⁻¹⁰²²` exactly when `|x| ≥ 2⁻⁵¹¹`, and
    /// so on, with no table read and no branch on a sign.
    [<Literal>]
    let ModerateSquare = 2.2250738585072014e-308

    [<Literal>]
    let TameLeastSquare = 3.8725919148493183e-121

    [<Literal>]
    let TameMostSquare = 2.5822498780869086e+120

    /// Whether `x` is zero or at least `2⁻⁵¹¹` in magnitude: a product of two such numbers is zero or at
    /// least the least normal double, so a sum of such products leaves the normal range only by overflowing,
    /// which shows in its answer, or by cancelling, which is exact. False for NaN.
    let inline moderate (x: float) : bool = x * x >= ModerateSquare || x = 0.0

    /// Whether `x` is zero or in `[2⁻²⁰⁰, 2²⁰⁰]` in magnitude. A determinant or an adjugate of at most four
    /// rows formed on such entries keeps every product and every difference of products that is not zero
    /// above `2⁻¹⁰⁰⁰` and below `2⁹⁰⁰` (a difference that cancels is a multiple of the granularity of its
    /// terms, so each level of the expansion costs at most `2⁻⁵²` more), so none leaves the normal range.
    let inline tame (x: float) : bool =
        let s = x * x
        (s >= TameLeastSquare && s <= TameMostSquare) || x = 0.0

    /// A double with an exponent of its own, `M · 2ᴱ`: `M` zero (with its sign) or of magnitude in `[1, 2)`.
    /// Each operation (`wAdd`, `wSub`, `wMul`, `wDiv`) rounds its `M` once to 53 bits, exactly as IEEE
    /// double arithmetic with an unbounded exponent would round it, so a formula evaluated here answers what
    /// the same formula in the doubles answers wherever no intermediate of it leaves the normal range, and its
    /// true rounded value everywhere else; `toFloat` then places it in the doubles with one rounding. An
    /// addend more than `2¹⁰⁷⁶` below the other is below half its last place and is absorbed, as IEEE absorbs
    /// it. Never NaN or infinite.
    [<Struct; NoEquality; NoComparison>]
    type Wide = { M: float; E: int }

    /// The `Wide` of a finite, non-zero `m` carrying the exponent `e`, its `M` brought to `[1, 2)`.
    let private settle (m: float) (e: int) : Wide =
        let a = magnitude m

        if a >= 2.0 then
            { M = 0.5 * m; E = e + 1 }
        elif a >= 1.0 then
            { M = m; E = e }
        else
            let k = exponent m
            { M = scaleBy (-k) m; E = e + k }

    /// `−a`, exact.
    let wNeg (a: Wide) : Wide = { M = -a.M; E = a.E }

    /// `a · b`, one rounding.
    let wMul (a: Wide) (b: Wide) : Wide =
        let p = a.M * b.M
        if p = 0.0 then { M = p; E = 0 } else settle p (a.E + b.E)

    /// `a + b`, one rounding; IEEE's signs of zero.
    let wAdd (a: Wide) (b: Wide) : Wide =
        if a.M = 0.0 then
            (if b.M = 0.0 then { M = a.M + b.M; E = 0 } else b)
        elif b.M = 0.0 then
            a
        else
            let big, small = if a.E >= b.E then a, b else b, a
            let d = big.E - small.E
            let s = if d > 1076 then big.M else big.M + scaleBy (-d) small.M
            if s = 0.0 then { M = s; E = 0 } else settle s big.E

    /// `a − b`, one rounding: `a + (−b)`, which IEEE answers in the same bits, zero signs included.
    let wSub (a: Wide) (b: Wide) : Wide = wAdd a (wNeg b)

    /// `a / b` for a non-zero `b`, one rounding.
    let wDiv (a: Wide) (b: Wide) : Wide =
        let q = a.M / b.M
        if q = 0.0 then { M = q; E = 0 } else settle q (a.E - b.E)

    /// The `Wide` form of a finite `x`, exact.
    let wide (x: float) : Wide =
        if x = 0.0 then
            { M = x; E = 0 }
        else
            let e = exponent x
            { M = scaleBy (-e) x; E = e }

    /// `+0` as a `Wide`.
    let wideZero: Wide = { M = 0.0; E = 0 }

    /// Whether `w` is zero.
    let isZero (w: Wide) : bool = w.M = 0.0

    /// `w` placed in the doubles with one rounding (`place`): an infinity beyond the largest double.
    let toFloat (w: Wide) : float =
        if w.M = 0.0 then w.M else place w.M w.E

    /// The unit vector of a finite, non-zero list: `(vᵢ / m) / √(Σ (vᵢ/m)²)`. The quotients by the largest
    /// magnitude are at most one and the root lies in `[1, 2]`, so nothing overflows. A component whose
    /// quotient falls below the least normal double is formed as `Wide` quotients, so it carries the same two
    /// roundings to 53 bits as any other and one more, its placing among the subnormals.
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
                q[i] <-
                    if q[i] <> 0.0 && magnitude q[i] < leastNormal then
                        toFloat (wDiv (wDiv (wide v[i]) (wide m)) (wide root))
                    else
                        q[i] / root

            Ok q

    /// `a b` for column-major `n`×`n` arrays, folded as the matrix modules' products fold it (entry `(r, c)`
    /// from `+0` over `k` ascending), in `Wide`, each entry placed once.
    let wideProduct (n: int) (a: float[]) (b: float[]) : float[] =
        let wa = Array.map wide a
        let wb = Array.map wide b

        Array.init (n * n) (fun index ->
            let r = index % n
            let c = index / n
            let mutable s = wideZero

            for k in 0 .. n - 1 do
                s <- wAdd s (wMul wa[n * k + r] wb[n * c + k])

            toFloat s)

    /// `m v` for a column-major `n`×`n` array and a vector, folded as the matrix modules' `apply` folds it
    /// (component `r` from `+0` over `k` ascending), in `Wide`, not yet placed.
    let wideApply (n: int) (m: float[]) (v: float[]) : Wide[] =
        let wm = Array.map wide m
        let wv = Array.map wide v

        Array.init n (fun r ->
            let mutable s = wideZero

            for k in 0 .. n - 1 do
                s <- wAdd s (wMul wm[n * k + r] wv[k])

            s)

    /// The entries of an `n`×`n` inverse, column-major: each adjugate entry over the determinant, one rounded
    /// quotient placed once. Refused as `Singular` for a zero determinant and as `InverseOverflow` at the
    /// first entry beyond the largest double.
    let inverseEntries (n: int) (det: Wide) (adjugate: Wide[]) : Result<float[], VectorError> =
        if isZero det then
            Error VectorError.Singular
        else
            let entries = adjugate |> Array.map (fun x -> toFloat (wDiv x det))

            match entries |> Array.tryFindIndex (fun x -> not (finite x)) with
            | Some index -> Error(VectorError.InverseOverflow(index % n, index / n))
            | None -> Ok entries

    /// `a / b` for a non-zero `b`, placed in the doubles with ONE rounding, the IEEE quotient's own: where the
    /// answer is normal or beyond the largest double, the 53-bit quotient placed exactly or as an infinity;
    /// where it lies among the subnormals, the quotient of the two mantissas brought to a normal numerator
    /// and divided, so IEEE division rounds it once onto the subnormals.
    let quotientOf (a: Wide) (b: Wide) : float =
        if a.M = 0.0 then
            a.M / b.M
        else
            let t = a.E - b.E

            if t >= -1021 then toFloat (wDiv a b)
            elif t >= -1076 then (a.M * pow2 (t + 54)) / (b.M * pow2 54)
            else (a.M / b.M) * 0.0
