namespace Fuaran.Compute.Numbers

open System
open Fuaran.Compute.LinearAlgebra

/// What evaluation by Horner's rule shares between polynomials and rational functions (D1000007.1 item 8):
/// the compensated Horner scheme over the wide arithmetic, its value and its error bound.
module internal Horner =

    let private u = 1.0 / 9007199254740992.0

    /// The compensated Horner value of coefficients `c` (lowest power first, non-empty) at a finite real `x`, in
    /// the wide arithmetic: each step `b ← b·x + cₖ` split exactly into its rounded value and its two errors
    /// (Dekker's product, Knuth's sum), the errors carried by a second Horner pass and joined at the end
    /// (Graillat, Langlois and Louvet). Answered with `μ`, a bound on its distance from the true value that
    /// holds where the true value is zero: `(8 (n + 1) u)² · Σ |cₖ| |x|ᵏ` for degree `n` and `u = 2⁻⁵³`, about
    /// sixteen times the scheme's own `2γ²₂ₙ` term.
    let real (c: float[]) (x: float) : struct (Wide * Wide) =
        let n = c.Length - 1
        let xw = Wide.ofFloat x
        let ax = Wide.abs xw
        let mutable b = Wide.ofFloat c[n]
        let mutable comp = Wide.zero
        let mutable s = Wide.abs b

        for k in n - 1 .. -1 .. 0 do
            let ck = Wide.ofFloat c[k]
            let struct (p, pe) = Wide.twoProd b xw
            let struct (t, te) = Wide.twoSum p ck
            b <- t
            comp <- Wide.add (Wide.mul comp xw) (Wide.add pe te)
            s <- Wide.add (Wide.mul s ax) (Wide.abs ck)

        let g = Wide.ofFloat (8.0 * float (n + 1) * u)
        struct (Wide.add b comp, Wide.mul (Wide.mul g g) s)

    /// The compensated Horner value of `c` at a finite complex `z = x + y i`, in the wide arithmetic: the
    /// complex step `b ← b·z + cₖ`, its four real products split exactly and the two parts' sums split exactly,
    /// the errors carried by a second complex Horner pass (Graillat and Ménissier-Morain). Answered with `μ`,
    /// `(16 (n + 1) u)² · Σ |cₖ| |z|ᵏ`, a bound on each part's distance from the true value that holds where
    /// the true value is zero.
    let complex (c: float[]) (x: float) (y: float) : struct (Wide * Wide * Wide) =
        let n = c.Length - 1
        let xw = Wide.ofFloat x
        let yw = Wide.ofFloat y
        let az = Wide.sqrt (Wide.dot2 xw xw yw yw)
        let mutable br = Wide.ofFloat c[n]
        let mutable bi = Wide.zero
        let mutable cr = Wide.zero
        let mutable ci = Wide.zero
        let mutable s = Wide.abs br

        for k in n - 1 .. -1 .. 0 do
            let ck = Wide.ofFloat c[k]
            // `b · z`: real `br x − bi y`, imaginary `br y + bi x`, each product exact as `hi + lo`.
            let struct (p1, e1) = Wide.twoProd br xw
            let struct (p2, e2) = Wide.twoProd bi yw
            let struct (p3, e3) = Wide.twoProd br yw
            let struct (p4, e4) = Wide.twoProd bi xw
            let struct (r1, f1) = Wide.twoSum p1 (Wide.neg p2)
            let struct (i1, f3) = Wide.twoSum p3 p4
            let struct (r2, f2) = Wide.twoSum r1 ck
            br <- r2
            bi <- i1
            let errRe = Wide.add (Wide.sub e1 e2) (Wide.add f1 f2)
            let errIm = Wide.add (Wide.add e3 e4) f3
            // The errors' own Horner step, `comp ← comp · z + err`, plainly.
            let ncr = Wide.add (Wide.sub (Wide.mul cr xw) (Wide.mul ci yw)) errRe
            let nci = Wide.add (Wide.add (Wide.mul cr yw) (Wide.mul ci xw)) errIm
            cr <- ncr
            ci <- nci
            s <- Wide.add (Wide.mul s az) (Wide.abs ck)

        let g = Wide.ofFloat (16.0 * float (n + 1) * u)
        struct (Wide.add br cr, Wide.add bi ci, Wide.mul (Wide.mul g g) s)

/// Polynomials with real coefficients (compute#7, `D1000007.1` item 7). The coefficients are listed LOWEST
/// POWER FIRST, `c[k]` multiplying `xᵏ`, the order the one convolution multiplies in (`Signal.convolve`,
/// D1000003.1 item 1), so a product is that convolution. Every coefficient is finite, `−0` is read as `+0`, and
/// the list is trimmed of zeros at its highest powers, so a polynomial has one representation and the zero
/// polynomial is the empty list, of degree `−1`. A coefficient an operation would form beyond the largest
/// double, or below the least normal double where the doubles cannot hold it exactly, is refused by name, never
/// held as an infinity or as a subnormal that kept no relative accuracy (a sum below the least normal double is
/// exact, and is answered).
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Polynomial =

    let private trimmed (c: float[]) : Polynomial =
        let mutable n = c.Length

        while n > 0 && c[n - 1] = 0.0 do
            n <- n - 1

        let out = Array.sub c 0 n

        for k in 0 .. n - 1 do
            if out[k] = 0.0 then
                out[k] <- 0.0

        { Coefficients = out }

    /// The polynomial whose coefficient of `xᵏ` is `coefficients[k]`, lowest power first, trimmed of zeros at
    /// its highest powers, every `−0` read as `+0`. Refused: `NotFinite ("coefficients", k)` for the first
    /// coefficient that is not finite. The empty list, or a list of zeros, is the zero polynomial.
    let ofCoefficients (coefficients: float[]) : Result<Polynomial, NumbersError> =
        match coefficients |> Array.tryFindIndex (fun c -> not (Wide.finite c)) with
        | Some k -> Error(NotFinite("coefficients", k))
        | None -> Ok(trimmed (Array.copy coefficients))

    /// The coefficients, lowest power first: a copy, trimmed, empty for the zero polynomial.
    let coefficients (p: Polynomial) : float[] = Array.copy p.Coefficients

    /// The degree: the highest power with a non-zero coefficient, or `−1` for the zero polynomial.
    let degree (p: Polynomial) : int = p.Coefficients.Length - 1

    let private combine (part: string) (op: float -> float -> float) (a: Polynomial) (b: Polynomial) =
        let x = a.Coefficients
        let y = b.Coefficients
        let n = max x.Length y.Length
        let out = Array.zeroCreate<float> n

        let at (c: float[]) k = if k < c.Length then c[k] else 0.0

        let mutable bad = -1

        for k in 0 .. n - 1 do
            let v = op (at x k) (at y k)
            out[k] <- v

            if bad < 0 && not (Wide.finite v) then
                bad <- k

        if bad >= 0 then
            Error(CoefficientOverflow(part, bad))
        else
            Ok(trimmed out)

    /// `a + b`, coefficient by coefficient, one IEEE sum each: exact wherever a sum is below the least normal
    /// double. Refused: `CoefficientOverflow ("sum", k)` for the first sum beyond the largest double.
    let add (a: Polynomial) (b: Polynomial) : Result<Polynomial, NumbersError> = combine "sum" (+) a b

    /// `a − b`, coefficient by coefficient, one IEEE difference each; a difference is zero only where the two
    /// coefficients are equal, so the degree drops only where the leading coefficients are equal. Refused:
    /// `CoefficientOverflow ("difference", k)`.
    let sub (a: Polynomial) (b: Polynomial) : Result<Polynomial, NumbersError> = combine "difference" (-) a b

    let private magnitudes (c: float[]) =
        let mutable most = 0.0
        let mutable least = Double.PositiveInfinity
        let mutable leastAt = 0

        for k in 0 .. c.Length - 1 do
            let m = Wide.mag c[k]

            if m > most then
                most <- m

            if m <> 0.0 && m < least then
                least <- m
                leastAt <- k

        struct (most, least, leastAt)

    let private bitLength (n: int) =
        let mutable b = 0
        let mutable r = n

        while r > 0 do
            b <- b + 1
            r <- r >>> 1

        b

    /// `a · b`: the full discrete convolution of the two coefficient lists, by the ONE convolution kernel of
    /// this repository (`Signal.convolve`'s, D1000003.1 item 1): coefficient `k` is `Σ a[i] · b[k − i]`, `i`
    /// ascending, each product rounded before it is added. Where a partial sum could pass the largest double,
    /// both lists are first scaled by exact powers of two (`2⁻ˢ¹`, `2⁻ˢ²`) so that none can, and each answer is
    /// scaled back exactly: the product is then the unscaled sum's image, bit for bit. The degree is the sum of
    /// the degrees exactly (the leading coefficient is one product of non-zero coefficients). Refused:
    /// `CoefficientUnderflow ("product", k)` where a product of two non-zero coefficients, a term of coefficient
    /// `k`, falls below the least normal double at that scale (it would keep no relative accuracy); and
    /// `CoefficientOverflow ("product", k)` for the first coefficient beyond the largest double.
    let multiply (a: Polynomial) (b: Polynomial) : Result<Polynomial, NumbersError> =
        let x = a.Coefficients
        let y = b.Coefficients

        if x.Length = 0 || y.Length = 0 then
            Ok { Coefficients = [||] }
        else
            let struct (mx, ax, ai) = magnitudes x
            let struct (my, ay, aj) = magnitudes y
            // Every partial sum is at most `min(m, n) · 2^(ex + 1) · 2^(ey + 1)`; at `2^-s` it stays below `2¹⁰²²`.
            let headroom =
                Binary.exponent mx + Binary.exponent my + 2 + bitLength (min x.Length y.Length)
                - 1022

            let s = max 0 headroom
            // Take the scale from `x` as far as its least coefficient stays normal, the rest from `y`.
            let s1 = min s (max 0 (Binary.exponent ax + 1022))
            let s2 = s - s1
            let least = Wide.mul (Wide.ofFloat ax) (Wide.ofFloat ay)

            // Both least coefficients stay normal at their scales, and so does the least product: else a term
            // would be rounded away.
            if least.E - s < -1022 || Binary.exponent ay - s2 < -1022 then
                Error(CoefficientUnderflow("product", ai + aj))
            else
                let xs =
                    if s1 = 0 then
                        x
                    else
                        x |> Array.map (fun v -> Binary.ldexp v (-s1))

                let ys =
                    if s2 = 0 then
                        y
                    else
                        y |> Array.map (fun v -> Binary.ldexp v (-s2))

                let c = SignalKernels.full xs 0 xs.Length ys 0 ys.Length

                let out =
                    if s = 0 then
                        c
                    else
                        c |> Array.map (fun v -> Binary.ldexp v s)

                match out |> Array.tryFindIndex (fun v -> not (Wide.finite v)) with
                | Some k -> Error(CoefficientOverflow("product", k))
                | None -> Ok(trimmed out)

    let private wideCoefficients (part: string) (ws: Wide[]) : Result<float[], NumbersError> =
        let out = Array.zeroCreate<float> ws.Length
        let mutable bad = None

        for k in 0 .. ws.Length - 1 do
            if bad.IsNone then
                if Wide.overflows ws[k] then
                    bad <- Some(CoefficientOverflow(part, k))
                elif Wide.underflows ws[k] && Wide.ofFloat (Wide.toFloat ws[k]) <> ws[k] then
                    bad <- Some(CoefficientUnderflow(part, k))
                else
                    out[k] <- Wide.toFloat ws[k]

        match bad with
        | Some e -> Error e
        | None -> Ok out

    /// `a` divided by `b`, as `(quotient, remainder)` with `a = quotient · b + remainder` and the remainder's
    /// degree below `b`'s: synthetic (long) division from the highest power down, each quotient coefficient
    /// one quotient by `b`'s leading coefficient, then `remainder[k + j] −= quotient[k] · b[j]` for `j`
    /// ascending; every step in the wide-exponent arithmetic, so a leading coefficient near the least subnormal
    /// or the largest double rounds nothing away. The remainder is what the steps leave, trimmed of exact zeros
    /// only: a remainder coefficient that cancelled to the level of rounding is not a zero and is kept. Refused:
    /// `ZeroPolynomialDivisor`; `CoefficientOverflow` and `CoefficientUnderflow` naming the part (`"quotient"`
    /// or `"remainder"`) and the power of the first coefficient beyond the largest double, or below the least
    /// normal double where its rounding onto the subnormal grid is not exact (a subnormal the steps form exactly
    /// is answered).
    let divide (a: Polynomial) (b: Polynomial) : Result<Polynomial * Polynomial, NumbersError> =
        let x = a.Coefficients
        let y = b.Coefficients

        if y.Length = 0 then
            Error ZeroPolynomialDivisor
        elif x.Length < y.Length then
            Ok({ Coefficients = [||] }, a)
        else
            let n = y.Length - 1
            let lead = Wide.ofFloat y[n]
            let yw = y |> Array.map Wide.ofFloat
            let r = x |> Array.map Wide.ofFloat
            let q = Array.create (x.Length - n) Wide.zero

            for k in x.Length - 1 - n .. -1 .. 0 do
                let qk = Wide.div r[k + n] lead
                q[k] <- qk
                r[k + n] <- Wide.zero

                for j in 0 .. n - 1 do
                    r[k + j] <- Wide.sub r[k + j] (Wide.mul qk yw[j])

            match wideCoefficients "quotient" q with
            | Error e -> Error e
            | Ok qc ->
                match wideCoefficients "remainder" (Array.sub r 0 n) with
                | Error e -> Error e
                | Ok rc -> Ok(trimmed qc, trimmed rc)

    /// The derivative, `Σ k · c[k] · xᵏ⁻¹`: each coefficient one IEEE product by the whole number `k`. Refused:
    /// `CoefficientOverflow ("derivative", k − 1)` for the first beyond the largest double.
    let derivative (p: Polynomial) : Result<Polynomial, NumbersError> =
        let c = p.Coefficients

        if c.Length <= 1 then
            Ok { Coefficients = [||] }
        else
            let out = Array.init (c.Length - 1) (fun k -> float (k + 1) * c[k + 1])

            match out |> Array.tryFindIndex (fun v -> not (Wide.finite v)) with
            | Some k -> Error(CoefficientOverflow("derivative", k))
            | None -> Ok(trimmed out)

    /// `p(x)` by Horner's rule from the highest power down, compensated: each step's rounding errors are formed
    /// exactly and carried by a second Horner pass, every step in the wide-exponent arithmetic, then the value
    /// is rounded ONCE. The answer is as accurate as Horner's rule in twice the precision: within about one unit
    /// in the last place, plus `(8 (n + 1) u)² Σ |c[k]| |x|ᵏ` near a zero of `p`. No intermediate overflows or
    /// underflows: the value is an infinity of its sign only where it is beyond the largest double, and is
    /// rounded onto the subnormal grid below the least normal double. The zero polynomial is `+0` everywhere.
    /// At a point not finite, Horner's rule in plain IEEE arithmetic (an infinity or NaN).
    let evaluate (p: Polynomial) (x: float) : float =
        let c = p.Coefficients

        if c.Length = 0 then
            0.0
        elif not (Wide.finite x) then
            let mutable b = c[c.Length - 1]

            for k in c.Length - 2 .. -1 .. 0 do
                b <- b * x + c[k]

            if Double.IsNaN b then Double.NaN else b
        else
            let struct (v, _) = Horner.real c x
            Wide.toFloat v

    /// `p(z)` at a complex point by Horner's rule, compensated, in the wide-exponent arithmetic: `b ← b·z + c[k]`
    /// with `b·z = (bᵣ x − bᵢ y) + (bᵣ y + bᵢ x) i`, each step's errors carried by a second complex pass, each part
    /// rounded once. Within a few units in the last place of the larger part, plus
    /// `(16 (n + 1) u)² Σ |c[k]| |z|ᵏ` near a zero. At a real point (`Im = ±0`) the real part is `evaluate`'s, bit
    /// for bit. At a point with a part not finite, NaN in both parts.
    let evaluateComplex (p: Polynomial) (z: Complex) : Complex =
        let c = p.Coefficients

        if c.Length = 0 then
            { Re = 0.0; Im = 0.0 }
        elif not (Wide.finite z.Re && Wide.finite z.Im) then
            { Re = Double.NaN; Im = Double.NaN }
        else
            let struct (re, im, _) = Horner.complex c z.Re z.Im

            { Re = Wide.toFloat re
              Im = Wide.toFloat im }

    /// The roots by the eigenvalues of the companion matrix (compute#8, `D1000008.1`), at the cap `capOf k` on
    /// the iterations between two splits of a component of order `k`.
    let private rootsBy (capOf: int -> int) (p: Polynomial) : Result<Complex[], NumbersError> =
        let c = p.Coefficients

        if c.Length = 0 then
            Error ZeroPolynomial
        else
            // The zero roots: one for each exact zero at the lowest powers, taken out before the matrix is
            // formed. The last coefficient is not zero, so the count stops below it.
            let mutable z = 0

            while c[z] = 0.0 do
                z <- z + 1

            let zeros = Array.create z { Re = 0.0; Im = 0.0 }
            let n = c.Length - 1 - z

            if n = 0 then
                Ok zeros
            else
                // The companion matrix of the monic `xⁿ + aₙ₋₁xⁿ⁻¹ + … + a₀`, `aₖ = c[z + k] / c[last]` each
                // rounded once to 53 digits with no range, column-major: `−aₙ₋₁₋ₖ` in row `k` of the first column
                // and ones above the diagonal, so the highest power's quotient is at the top and the matrix is
                // graded from large to small down its diagonal wherever the roots are spread, and the iteration
                // finds the small roots at the bottom, where their digits survive. Each entry is given as a
                // significand and an exponent, so no quotient is held as an infinity, a subnormal or a zero it
                // is not.
                let lead = Wide.ofFloat c[c.Length - 1]
                let significands = Array.zeroCreate<float> (n * n)
                let exponents = Array.zeroCreate<int> (n * n)

                for k in 0 .. n - 2 do
                    significands[(k + 1) * n + k] <- 1.0

                for k in 0 .. n - 1 do
                    let q = Wide.div (Wide.ofFloat c[z + n - 1 - k]) lead
                    significands[k] <- -q.M
                    exponents[k] <- q.E

                match Eigenvalues.ofScaled capOf n significands exponents with
                | Ok(struct (re, im, _)) -> Ok(Array.append zeros (Array.init n (fun k -> { Re = re[k]; Im = im[k] })))
                | Error(EigenError.NotConverged iterations) -> Error(NotConverged iterations)
                | Error(EigenError.Overflow k) -> Error(RootOverflow(z + k))
                | Error e -> invalidOp (sprintf "a companion matrix was refused as %A" e)

    /// The roots of `p`, every one with its multiplicity, as complex numbers: the eigenvalues of its
    /// companion matrix by the one eigenvalue method of this repository (`Eigenvalues.ofMatrix`,
    /// `D1000006.1`), with no second iteration (compute#8, `D1000008.1`).
    ///
    /// The order: first a `+0` for each exact zero coefficient at the lowest powers, taken out exactly
    /// before the matrix is formed; then the eigenvalues of the companion matrix of what is left, in the
    /// method's own order (the quasi-triangular form, read down its diagonal). A complex root is one of a
    /// conjugate pair at adjacent positions, the one with the positive imaginary part first, the parts
    /// equal and opposite bit for bit; a real root has an imaginary part of `+0`. No part is a negative zero.
    ///
    /// The companion matrix holds the coefficients divided by the leading one down its first column, the
    /// highest power's at the top, each rounded once to 53 digits and held with an exponent of its own, so
    /// none is rounded to an infinity, a subnormal or a zero: a polynomial whose quotients pass either end of
    /// the double range is answered wherever its roots are doubles. The method has no range; each part of
    /// each root is rounded to a double once, at the end. Degrees one and two are the matrix too, of order
    /// one and two, which the method answers with no iteration.
    ///
    /// Each root is an exact root of a polynomial whose coefficients are near `p`'s (the method is backward
    /// stable), which says little for an ill-conditioned root. A root much smaller than the largest may be
    /// answered wrongly: as `+0`, or as a non-zero real or complex number of either sign. Its error is bounded by
    /// the matrix's scale, not by the root's own size, so neither its sign nor whether it is real can be
    /// trusted. To check a root `r`, divide `evaluateComplex p r` by the derivative's `evaluateComplex` at `r`:
    /// for a simple root that quotient is about the root's error, and one as large as the root means it was not
    /// found. The measured figures, and the loss at a multiple root, are on the method card (`D1000008.1`
    /// item 7). A constant that is not zero has no roots and answers none.
    ///
    /// Refused: the zero polynomial (`ZeroPolynomial`); `30 · max(10, n)` iterations with no split on the
    /// companion matrix of degree `n` (`NotConverged`, every iteration run); a root with a part beyond the
    /// largest double (`RootOverflow`, the lowest position). A coefficient that is not finite cannot reach
    /// here: `ofCoefficients` refuses it (`NotFinite`).
    let roots (p: Polynomial) : Result<Complex[], NumbersError> = rootsBy Eigenvalues.standingCap p

    /// The roots of `p` by the method of `roots`, with the caller's cap on the QR iterations run between one
    /// root splitting off and the next, in place of `30 · max(10, n)`. `cap ≤ 0` runs none: a polynomial whose
    /// companion matrix needs no iteration (of degree two or less once its zero roots are out) is still
    /// answered, and any other is refused `NotConverged 0`. The refusals are `roots`'s.
    let rootsWithin (cap: int) (p: Polynomial) : Result<Complex[], NumbersError> = rootsBy (fun _ -> cap) p
