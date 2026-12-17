namespace Fuaran.Compute.Probability

/// Why a quasi-random point was not answered (compute#11, `D1000011.1`). Checked in this order: the index,
/// then the number of dimensions.
[<RequireQualifiedAccess>]
type SequenceError =
    /// The index is below zero; the first point is index zero.
    | NegativeIndex of index: int
    /// The index is beyond the highest the sequence answers exactly, which is named.
    | IndexBeyondLimit of index: int * highest: int
    /// A point of fewer than one dimension was asked for.
    | NoDimensions of dimensions: int
    /// More dimensions were asked for than the sequence's table holds; the highest is named.
    | DimensionsBeyondTable of dimensions: int * highest: int

/// The kernels the two sequences share and the laws read: the tables, built once, and one coordinate by
/// index and dimension. Every integer is an `int` below `2³¹`; no 64-bit integer is formed, so the path is
/// exact under JavaScript, whose numbers hold integers exactly only to `2⁵³` and whose bitwise operations
/// read 32 bits.
module internal SequenceKernels =

    /// The bits of a Sobol coordinate: each is a multiple of `2⁻³⁰` (the reference's default resolution).
    [<Literal>]
    let SobolBits = 30

    /// The highest Sobol index answered: `2³⁰ − 1`. A Gray code of thirty bits reaches every index below
    /// `2³⁰`, and the direction numbers have thirty bits, so `2³⁰` would need a thirty-first.
    [<Literal>]
    let HighestSobolIndex = 1073741823

    /// The highest dimension either sequence answers: the vendored Joe and Kuo table's 1000, and the first
    /// 1000 primes for Halton.
    [<Literal>]
    let HighestDimension = 1000

    /// `2³⁰`, the scale of a Sobol coordinate, exact in binary64.
    let private sobolScale: float = 1073741824.0

    /// One row of the table: its degree `s`, its coefficients `a` and its initial integers `m_1 .. m_s`.
    let private parse (row: string) : int * int * int[] =
        let cells = row.Split ' ' |> Array.map int
        let s = cells[1]
        s, cells[2], Array.sub cells 3 s

    /// The direction numbers `v_k = m_k · 2^(30 − k)` for `k` from 1 to 30, one array a dimension, dimension
    /// 1 first. A dimension's `m_k` beyond its degree `s` are the Joe and Kuo recurrence
    /// `m_k = m_(k−s) ⊕ 2^s m_(k−s) ⊕ (⊕ over l from 1 to s − 1 of a_l 2^l m_(k−l))`, every value below `2³⁰`.
    let sobolDirections: int[][] =
        let directions (m: int[]) =
            Array.init SobolBits (fun k -> m[k] <<< (SobolBits - 1 - k))

        let first = directions (Array.create SobolBits 1)

        let rest =
            JoeKuo.rows
            |> Array.map (fun row ->
                let s, a, initial = parse row
                let m = Array.zeroCreate SobolBits

                for k in 0 .. s - 1 do
                    m[k] <- initial[k]

                for k in s .. SobolBits - 1 do
                    let mutable x = m[k - s] ^^^ (m[k - s] <<< s)

                    for l in 1 .. s - 1 do
                        if (a >>> (s - 1 - l)) &&& 1 = 1 then
                            x <- x ^^^ (m[k - l] <<< l)

                    m[k] <- x

                directions m)

        Array.append [| first |] rest

    /// The first 1000 primes, by trial division over integers.
    let primes: int[] =
        let found = ResizeArray<int>()
        let mutable n = 2

        while found.Count < HighestDimension do
            let mutable prime = true
            let mutable i = 0

            while prime && i < found.Count && found[i] * found[i] <= n do
                if n % found[i] = 0 then
                    prime <- false

                i <- i + 1

            if prime then
                found.Add n

            n <- n + 1

        found.ToArray()

    /// The Sobol coordinate of `index` in `dimension` (from zero), both in range: the exclusive-or of the
    /// direction numbers at the set bits of the index's Gray code `i ⊕ (i >> 1)`, an integer below `2³⁰`,
    /// scaled by `2⁻³⁰` exactly. Nothing is rounded.
    let sobolCoordinate (index: int) (dimension: int) : float =
        let v = sobolDirections[dimension]
        let gray = index ^^^ (index >>> 1)
        let mutable x = 0

        for k in 0 .. SobolBits - 1 do
            if (gray >>> k) &&& 1 = 1 then
                x <- x ^^^ v[k]

        float x / sobolScale

    /// The Halton coordinate of `index` in `dimension` (from zero), both in range: the radical inverse of the
    /// index in the dimension's prime `p`, its base-`p` digits reflected about the point. The numerator and the
    /// denominator `p^k`, `k` the index's digits, are integers formed in binary64 exactly (the denominator is
    /// at most `p · 2³¹`, below `2⁵³` for every prime of the table), and the one division rounds once, to
    /// nearest.
    let haltonCoordinate (index: int) (dimension: int) : float =
        let p = float primes[dimension]
        let base' = primes[dimension]
        let mutable i = index
        let mutable numerator = 0.0
        let mutable denominator = 1.0

        while i > 0 do
            numerator <- numerator * p + float (i % base')
            denominator <- denominator * p
            i <- i / base'

        numerator / denominator

    /// The checks of a point, in order: the index, then the number of dimensions.
    let check (highestIndex: int) (index: int) (dimensions: int) : SequenceError option =
        if index < 0 then
            Some(SequenceError.NegativeIndex index)
        elif index > highestIndex then
            Some(SequenceError.IndexBeyondLimit(index, highestIndex))
        elif dimensions < 1 then
            Some(SequenceError.NoDimensions dimensions)
        elif dimensions > HighestDimension then
            Some(SequenceError.DimensionsBeyondTable(dimensions, HighestDimension))
        else
            None

    /// The point of `index` over `dimensions`, each coordinate by `coordinate`, after the checks.
    let point
        (highestIndex: int)
        (coordinate: int -> int -> float)
        (index: int)
        (dimensions: int)
        : Result<float list, SequenceError> =
        match check highestIndex index dimensions with
        | Some e -> Error e
        | None -> Ok(List.init dimensions (coordinate index))

/// The Sobol sequence (compute#11, `D1000011.1`): a fixed list of points in the unit cube, by index and
/// dimension, with the direction numbers of Joe and Kuo (2008, `new-joe-kuo-6.21201`) in the order of their
/// table, unscrambled, in Gray-code order as their own program and the reference generate it. It takes no seed.
[<RequireQualifiedAccess>]
module Sobol =

    /// The point of `index` (from zero; index zero is the origin) over the first `dimensions` dimensions (from
    /// one to 1000). Each coordinate is a multiple of `2⁻³⁰`, exact. The index runs to `2³⁰ − 1`; beyond it is
    /// `IndexBeyondLimit`, and more than 1000 dimensions is `DimensionsBeyondTable`.
    let point (index: int) (dimensions: int) : Result<float list, SequenceError> =
        SequenceKernels.point SequenceKernels.HighestSobolIndex SequenceKernels.sobolCoordinate index dimensions

/// The Halton sequence (compute#11, `D1000011.1`): a fixed list of points in the unit cube, by index and
/// dimension, each dimension the radical inverse in its own prime, the first 1000 primes in order, unscrambled.
/// It takes no seed.
[<RequireQualifiedAccess>]
module Halton =

    /// The point of `index` (from zero, to `2³¹ − 1`; index zero is the origin) over the first `dimensions`
    /// dimensions (from one to 1000). Each coordinate is its exact radical inverse rounded once to the nearest
    /// double.
    let point (index: int) (dimensions: int) : Result<float list, SequenceError> =
        SequenceKernels.point System.Int32.MaxValue SequenceKernels.haltonCoordinate index dimensions
