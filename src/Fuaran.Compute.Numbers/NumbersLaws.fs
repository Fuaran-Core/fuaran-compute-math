namespace Fuaran.Compute.Numbers

open Fuaran.Compute.Elementary
open Fuaran.Compute.LinearAlgebra

/// The laws the complex, dual, polynomial and rational-function operations are held to, on whichever host runs
/// them (compute#7, `D1000007.1` item 10). Every input is drawn from the pinned generator
/// (`Rng.ofSeed seed 7`), so a seed draws the same inputs on every host. A law answers `Ok ()` when it held at
/// every iteration, else the first failure with its iteration. Each bound is stated on its law in units of
/// `u = 2⁻⁵³`. The range laws hold an answer at either end of the range to the exact power-of-two image of the
/// answer at a moderate scale, bit for bit, and a refusal to the image's own verdict: so an answer near the
/// least subnormal or the largest double is TRUE, not merely finite.
[<RequireQualifiedAccess>]
module NumbersLaws =

    /// The unit roundoff of binary64, `2⁻⁵³`.
    let private u: float = 1.0 / 9007199254740992.0

    let private leastSubnormal = 4.9406564584124654e-324

    let private bits (x: float) : int64 = System.BitConverter.DoubleToInt64Bits x

    let private same (a: float) (b: float) = bits a = bits b

    let private mag (x: float) = Wide.mag x

    let private nan = System.Double.NaN
    let private infinity = System.Double.PositiveInfinity
    let private largest = System.Double.MaxValue

    let private square (x: float) = x * x

    /// `xⁱ` by repeated products.
    let private power (x: float) (i: int) =
        let mutable p = 1.0

        for _ in 1..i do
            p <- p * x

        p

    let private uniform (g: Rng.Stream) : float = Rng.uniform53 g

    /// An integer in `lo .. hi`.
    let private between (g: Rng.Stream) (lo: int) (hi: int) : int =
        lo + int (uniform g * float (hi - lo + 1))

    /// A magnitude in `[2⁻²⁰, 1]` of either sign: never a zero.
    let private moderate (g: Rng.Stream) : float =
        let m = Binary.pow2 (-(between g 0 20)) * (0.5 + 0.5 * uniform g)
        if uniform g < 0.5 then (-m) else m

    let private complexOf (g: Rng.Stream) : Complex = { Re = moderate g; Im = moderate g }

    let private scaled (k: int) (z: Complex) : Complex =
        { Re = Binary.ldexp z.Re k
          Im = Binary.ldexp z.Im k }

    let private cmag (z: Complex) = max (mag z.Re) (mag z.Im)

    /// Run `body` at `count` iterations over one stream from `seed`; the first failure is the verdict.
    let private law (seed: int) (count: int) (body: Rng.Stream -> string option) : Result<unit, string> =
        let g = Rng.ofSeed (int64 seed) 7

        let rec go i =
            if i >= count then
                Ok()
            else
                match body g with
                | None -> go (i + 1)
                | Some why -> Error(sprintf "iteration %d (seed %d): %s" i seed why)

        go 0

    /// The first of `checks` that is false, named.
    let private firstFailure (checks: (string * bool) list) : string option =
        checks
        |> List.tryFind (fun (_, held) -> not held)
        |> Option.map (fun (name, _) -> name + " failed")

    let private refusedAs (expected: NumbersError) (r: Result<'a, NumbersError>) : bool =
        match r with
        | Error e -> e = expected
        | Ok _ -> false

    let private answered (r: Result<'a, NumbersError>) : bool =
        match r with
        | Ok _ -> true
        | Error _ -> false

    let private poly (c: float list) : Polynomial =
        match Polynomial.ofCoefficients (Array.ofList c) with
        | Ok p -> p
        | Error e -> failwithf "a law's own polynomial was refused: %A" e

    let private rational (n: float list) (d: float list) : RationalFunction =
        match RationalFunction.ofPolynomials (poly n) (poly d) with
        | Ok r -> r
        | Error e -> failwithf "a law's own rational function was refused: %A" e

    /// The image of an answer `x` scaled by `2ᵏ`, rounded once: what a range-free computation answers.
    let private image (x: float) (k: int) = Binary.ldexp x k

    let private beyond (x: float) = System.Double.IsInfinity x

    /// `x² + y² − 1` exactly, then rounded: each square as three exact products of Dekker's 26-bit halves, and
    /// the seven terms distilled by Knuth's sum until a pass changes nothing, so the last is the exact sum to
    /// within half a unit in its last place. Formed here in plain doubles, apart from the package's own sum.
    let private unitDefect (x: float) (y: float) : float =
        let split (v: float) =
            let c = 134217729.0 * v
            let h = c - (c - v)
            struct (h, v - h)

        let struct (xh, xl) = split x
        let struct (yh, yl) = split y

        let t = [| -1.0; xh * xh; 2.0 * xh * xl; xl * xl; yh * yh; 2.0 * yh * yl; yl * yl |]

        let last = t.Length - 1
        let mutable moving = true

        while moving do
            moving <- false

            for i in 1..last do
                let a = t[i]
                let b = t[i - 1]
                let s = a + b
                let bb = s - a
                let e = (a - (s - bb)) + (b - bb)

                if s <> a || e <> b then
                    moving <- true

                t[i] <- s
                t[i - 1] <- e

        t[last]

    /// `½ ln (1 + w)` for `|w| ≤ 2⁻¹⁹`, by its series to `w⁴`: within a unit of its true value.
    let private halfLog1p (w: float) : float =
        0.5 * (w - 0.5 * w * w + w * w * w / 3.0 - 0.25 * w * w * w * w)

    /// Whether `x` agrees with `y`, an answer formed by another route, within `8u |y|` and a subnormal unit; an
    /// infinity agrees only with an infinity of its sign or a value within `8u` of the largest double.
    let private agrees (x: float) (y: float) : bool =
        if beyond x || beyond y then
            (x > 0.0) = (y > 0.0)
            && (beyond x && beyond y || min (mag x) (mag y) >= largest * (1.0 - 8.0 * u))
        else
            mag (x - y) <= 8.0 * u * mag y + leastSubnormal

    /// A real part `x` with `1416 ≤ |x| ≤ 1460`, of either sign: where `eˣ` is not the square of a normal
    /// double's square, and on both sides of the reach.
    let private farExponent (g: Rng.Stream) : float =
        let x = 1416.0 + 44.0 * uniform g
        if uniform g < 0.5 then (-x) else x

    // ---- every refusal, by name, on both sides of its boundary ------------------------------------------

    let private refusalsByName (_: Rng.Stream) : string option =
        let c re im : Complex = { Re = re; Im = im }
        let d v dv : Dual = { Value = v; Derivative = dv }
        let x = poly [ 0.0; 1.0 ]

        firstFailure
            [ "complex a / 0 is ZeroDivisor", refusedAs ZeroDivisor (Complex.divide (c 1.0 0.0) (c 0.0 (-0.0)))
              "complex NaN operand", refusedAs (NotFinite("a", 1)) (Complex.divide (c 1.0 nan) (c 1.0 0.0))
              "complex infinite divisor", refusedAs (NotFinite("b", 0)) (Complex.divide (c 1.0 0.0) (c infinity 0.0))
              "complex 1 / least subnormal overflows",
              refusedAs (QuotientOverflow 0) (Complex.divide (c 1.0 0.0) (c leastSubnormal 0.0))
              "complex 2⁻⁶⁰ / least subnormal is 2¹⁰¹⁴",
              (match Complex.divide (c (Binary.pow2 (-60)) 0.0) (c leastSubnormal 0.0) with
               | Ok q -> same q.Re (Binary.pow2 1014)
               | Error _ -> false)
              "complex imaginary part overflows",
              refusedAs (QuotientOverflow 1) (Complex.divide (c 0.0 (Binary.pow2 1000)) (c (Binary.pow2 (-30)) 0.0))
              "dual a / 0 is ZeroDivisor", refusedAs ZeroDivisor (Dual.divide (d 1.0 1.0) (d (-0.0) 1.0))
              "dual quotient rule overflows in the derivative",
              refusedAs (QuotientOverflow 1) (Dual.divide (d 1.0 0.0) (d (Binary.pow2 (-600)) 1.0))
              "dual quotient rule answers below it", answered (Dual.divide (d 1.0 0.0) (d (Binary.pow2 (-500)) 1.0))
              "dual ln 0 is OutsideDomain", refusedAs OutsideDomain (Dual.ln (d 0.0 1.0))
              "dual ln of a negative is OutsideDomain", refusedAs OutsideDomain (Dual.ln (d (-1.0) 1.0))
              "dual ln of the least subnormal overflows its derivative",
              refusedAs (QuotientOverflow 1) (Dual.ln (d leastSubnormal 1.0))
              "dual ln of 2⁻¹⁰⁰⁰ answers 2¹⁰⁰⁰",
              (match Dual.ln (d (Binary.pow2 (-1000)) 1.0) with
               | Ok r -> same r.Derivative (Binary.pow2 1000)
               | Error _ -> false)
              "dual sqrt 0 has no derivative", refusedAs NoDerivative (Dual.sqrt (d 0.0 1.0))
              "dual sqrt of a negative is OutsideDomain", refusedAs OutsideDomain (Dual.sqrt (d (-leastSubnormal) 1.0))
              "dual sqrt of the least subnormal answers", answered (Dual.sqrt (d leastSubnormal 1.0))
              "dual NaN", refusedAs (NotFinite("a", 1)) (Dual.ln (d 1.0 nan))
              "a coefficient NaN",
              refusedAs (NotFinite("coefficients", 2)) (Polynomial.ofCoefficients [| 1.0; 2.0; nan |])
              "a sum beyond the largest",
              refusedAs (CoefficientOverflow("sum", 0)) (Polynomial.add (poly [ largest ]) (poly [ largest ]))
              "a difference beyond the largest",
              refusedAs
                  (CoefficientOverflow("difference", 1))
                  (Polynomial.sub (poly [ 0.0; largest ]) (poly [ 0.0; -largest ]))
              "a product beyond the largest",
              refusedAs
                  (CoefficientOverflow("product", 0))
                  (Polynomial.multiply (poly [ Binary.pow2 1000 ]) (poly [ Binary.pow2 24 ]))
              "a product at the top of the range",
              answered (Polynomial.multiply (poly [ Binary.pow2 1000 ]) (poly [ Binary.pow2 23 ]))
              "a product term below the least normal",
              refusedAs
                  (CoefficientUnderflow("product", 1))
                  (Polynomial.multiply (poly [ 1.0; Binary.pow2 (-600) ]) (poly [ Binary.pow2 (-500) ]))
              "a product term at the least normal",
              answered (Polynomial.multiply (poly [ 1.0; Binary.pow2 (-600) ]) (poly [ Binary.pow2 (-422) ]))
              "a derivative beyond the largest",
              refusedAs (CoefficientOverflow("derivative", 1)) (Polynomial.derivative (poly [ 0.0; 1.0; largest ]))
              "division by the zero polynomial", refusedAs ZeroPolynomialDivisor (Polynomial.divide x (poly []))
              "a quotient by a leading coefficient near the least subnormal",
              refusedAs
                  (CoefficientOverflow("quotient", 0))
                  (Polynomial.divide (poly [ 0.0; 1.0 ]) (poly [ 1.0; Binary.pow2 (-1070) ]))
              "a quotient by a leading coefficient of 2⁻¹⁰⁰⁰",
              answered (Polynomial.divide (poly [ 0.0; 1.0 ]) (poly [ 1.0; Binary.pow2 (-1000) ]))
              "a quotient rounded into the subnormals",
              refusedAs
                  (CoefficientUnderflow("quotient", 0))
                  (Polynomial.divide (poly [ 0.0; Binary.pow2 (-1060) ]) (poly [ 1.0; 3.0 ]))
              "a remainder rounded into the subnormals",
              refusedAs
                  (CoefficientUnderflow("remainder", 0))
                  (Polynomial.divide (poly [ 0.0; 1.0 ]) (poly [ Binary.pow2 (-1060); 3.0 ]))
              "a remainder at a normal scale",
              answered (Polynomial.divide (poly [ 0.0; 1.0 ]) (poly [ Binary.pow2 (-1000); 3.0 ]))
              "a zero denominator", refusedAs ZeroPolynomialDivisor (RationalFunction.ofPolynomials x (poly [ 0.0 ]))
              "a quotient by a zero rational",
              refusedAs ZeroPolynomialDivisor (RationalFunction.divide (rational [ 1.0 ] [ 1.0 ]) (rational [] [ 1.0 ]))
              "1 / (x − 1) at 1 is AtPole",
              (match RationalFunction.evaluate (rational [ 1.0 ] [ -1.0; 1.0 ]) 1.0 with
               | Error(AtPole(v, _)) -> v = 0.0
               | _ -> false)
              "1 / (x − 1) at 1 + 2⁻⁵² is 2⁵²",
              (match RationalFunction.evaluate (rational [ 1.0 ] [ -1.0; 1.0 ]) (1.0 + Binary.pow2 (-52)) with
               | Ok v -> same v (Binary.pow2 52)
               | Error _ -> false)
              "2¹⁰⁰⁰ / (x − 1) at 1 + 2⁻⁵² overflows",
              refusedAs
                  (QuotientOverflow 0)
                  (RationalFunction.evaluate (rational [ Binary.pow2 1000 ] [ -1.0; 1.0 ]) (1.0 + Binary.pow2 (-52)))
              "1 / x at the least subnormal overflows",
              refusedAs (QuotientOverflow 0) (RationalFunction.evaluate (rational [ 1.0 ] [ 0.0; 1.0 ]) leastSubnormal)
              "1 / x at 2⁻¹⁰²³ is 2¹⁰²³",
              (match RationalFunction.evaluate (rational [ 1.0 ] [ 0.0; 1.0 ]) (Binary.pow2 (-1023)) with
               | Ok v -> same v (Binary.pow2 1023)
               | Error _ -> false)
              "1 / (x² + 1) at i is AtPole",
              (match RationalFunction.evaluateComplex (rational [ 1.0 ] [ 1.0; 0.0; 1.0 ]) { Re = 0.0; Im = 1.0 } with
               | Error(AtPole _) -> true
               | _ -> false)
              "a rational at NaN",
              refusedAs (NotFinite("x", 0)) (RationalFunction.evaluate (rational [ 1.0 ] [ 1.0 ]) nan) ]

    // ---- the range laws: an answer at either end is the image of the moderate answer ---------------------

    /// Complex division, multiplication, modulus and square root across the range: with the operands scaled by
    /// `2ᵏ` and `2ʲ` for `k, j` in `−1000 .. 1000` (so the operands are exact), each part is the moderate
    /// answer's image `2^(k − j)` (`2^(k + j)`, `2ᵏ`, `2^(k/2)`), rounded once, bit for bit, and the quotient is
    /// refused `QuotientOverflow` exactly where that image is beyond the largest double. The moderate quotient's
    /// residual `|q b − a|` is within `8u |q| |b|` (max norm, `Dot2` products).
    let private complexAcrossTheRange (g: Rng.Stream) : string option =
        let a = complexOf g
        let b = complexOf g
        let k = between g (-1000) 1000
        let j = between g (-1000) 1000
        let e = 2 * between g (-500) 500

        match Complex.divide a b with
        | Error why -> Some(sprintf "a moderate quotient was refused: %A" why)
        | Ok q ->
            let re = image q.Re (k - j)
            let im = image q.Im (k - j)
            let far = Complex.divide (scaled k a) (scaled j b)

            let divisionHeld =
                match far with
                | Ok f -> not (beyond re) && not (beyond im) && same f.Re re && same f.Im im
                | Error(QuotientOverflow 0) -> beyond re
                | Error(QuotientOverflow 1) -> not (beyond re) && beyond im
                | Error _ -> false

            let rRe =
                Wide.toFloat (
                    Wide.sub
                        (Wide.dot2 (Wide.ofFloat q.Re) (Wide.ofFloat b.Re) (Wide.ofFloat (-q.Im)) (Wide.ofFloat b.Im))
                        (Wide.ofFloat a.Re)
                )

            let rIm =
                Wide.toFloat (
                    Wide.sub
                        (Wide.dot2 (Wide.ofFloat q.Re) (Wide.ofFloat b.Im) (Wide.ofFloat q.Im) (Wide.ofFloat b.Re))
                        (Wide.ofFloat a.Im)
                )

            let residual = max (mag rRe) (mag rIm) <= 8.0 * u * cmag q * cmag b * 2.0
            let p = Complex.multiply a b
            let pf = Complex.multiply (scaled k a) (scaled j b)
            let m = Complex.modulus a
            let s = Complex.sqrt a
            let sf = Complex.sqrt (scaled e a)

            firstFailure
                [ "the quotient at either end is the image of the moderate one, or refused where the image overflows",
                  divisionHeld
                  "the moderate quotient's residual", residual
                  "the product at either end is the image",
                  same pf.Re (image p.Re (k + j)) && same pf.Im (image p.Im (k + j))
                  "the modulus at either end is the image", same (Complex.modulus (scaled k a)) (image m k)
                  "the square root at either end is the image",
                  same sf.Re (image s.Re (e / 2)) && same sf.Im (image s.Im (e / 2)) ]

    /// The complex functions agree with one another and with their series: `√z² = z` within `8u |z|`;
    /// `exp (log z) = z` within `64u |z|`. Near the unit circle `Re (log z)` is within `4u` of `½ ln (1 + w)` for
    /// the exact `w = |z|² − 1` (`unitDefect`), at two draws: `z = 1 + t e^(iθ)`, `t` in `[2⁻⁴¹, 2⁻²⁰]`, where
    /// `|z|²` rounds to one, so a logarithm read from the rounded `|z|²` would answer zero; and `x` uniform in
    /// `[0, 1)` with `y` the double nearest `√(1 − x²)`, signs and order drawn, where `|z|² − 1`'s exact terms
    /// cancel far below their own size. The modulus within `4u` of the scaled form (whose own five roundings are
    /// most of that) `m √(1 + (n/m)²)`; the conjugate of an argument gives the conjugate answer of `sqrt` and
    /// `log`, bit for bit. Beyond the reach of a squared exponential, `1416 ≤ |Re| ≤ 1460` with `Im` from
    /// `2⁻¹⁰⁷⁴` up, each part of `exp z` agrees with `e^(Re/2)` times the part of `exp (Re/2 + i Im)`, formed as a
    /// dual derivative (`agrees`).
    let private complexFunctions (g: Rng.Stream) : string option =
        let z = complexOf g
        let s = Complex.sqrt z
        let back = Complex.multiply s s
        let ez = Complex.exp (Complex.log z)
        let size = cmag z
        let t = Binary.pow2 (-(between g 20 40)) * (0.5 + 0.5 * uniform g)
        let theta = 6.283185307179586 * uniform g
        let struct (sn, cs) = Elementary.sinCos theta
        let near: Complex = { Re = 1.0 + t * cs; Im = t * sn }
        let ln1 = (Complex.log near).Re
        let nearTrue = halfLog1p (unitDefect near.Re near.Im)
        let x = uniform g
        let y = sqrt ((1.0 - x) * (1.0 + x))
        let sx = if uniform g < 0.5 then (-x) else x
        let sy = if uniform g < 0.5 then (-y) else y

        let circle: Complex =
            if uniform g < 0.5 then
                { Re = sx; Im = sy }
            else
                { Re = sy; Im = sx }

        let circleLog = (Complex.log circle).Re
        let circleTrue = halfLog1p (unitDefect x y)
        let fx = farExponent g

        let fy =
            if fx > 0.0 then
                Binary.ldexp (1.0 + uniform g) (-(between g 919 1074))
            else
                moderate g

        let far = Complex.exp { Re = fx; Im = fy }
        let half = Complex.exp { Re = 0.5 * fx; Im = fy }

        let twice (part: float) =
            (Dual.exp { Value = 0.5 * fx; Derivative = part }).Derivative

        let big = max (mag z.Re) (mag z.Im)
        let small = min (mag z.Re) (mag z.Im)
        let r = small / big
        let scaledForm = big * sqrt (1.0 + r * r)
        let conj = Complex.conjugate z
        let sc = Complex.sqrt conj
        let lc = Complex.log conj
        let lz = Complex.log z

        firstFailure
            [ "√z squared is z", cmag (Complex.sub back z) <= 8.0 * u * size
              "exp (log z) is z", cmag (Complex.sub ez z) <= 64.0 * u * size
              "log near one keeps its relative accuracy", mag (ln1 - nearTrue) <= 4.0 * u * mag nearTrue
              "log on the unit circle keeps its relative accuracy",
              mag (circleLog - circleTrue) <= 4.0 * u * mag circleTrue + leastSubnormal
              "exp beyond a squared exponential's reach is the two-step product",
              agrees far.Re (twice half.Re) && agrees far.Im (twice half.Im)
              "the modulus is the scaled form", mag (Complex.modulus z - scaledForm) <= 4.0 * u * scaledForm
              "√ of the conjugate is the conjugate", same sc.Re s.Re && same sc.Im (-s.Im)
              "log of the conjugate is the conjugate", same lc.Re lz.Re && same lc.Im (-lz.Im) ]

    // ---- dual numbers ---------------------------------------------------------------------------------

    /// Each derivative is its closed form: for a moderate value `v` in the function's domain and derivative
    /// `d`, `exp`'s `eᵛ d`, `ln`'s `d / v`, `sqrt`'s `d / (2√v)`, `sin`'s `cos v · d`, `cos`'s `−sin v · d` and
    /// `atan`'s `d / (1 + v²)`, each formed plainly, within `4u` of its magnitude; the product and quotient
    /// rules within `8u` of their terms; `sin² + cos²` has derivative zero within `4u |d|` and `exp (ln v)` has
    /// derivative `d` within `8u (1 + |ln v|) |d|` (the logarithm's absolute error is relative in its exponential). Across the range: `ln` and `divide` at a value scaled by `2ᵏ` and a
    /// derivative by `2ʲ`, `k, j` in `−1000 .. 1000`, answer the image of the moderate derivative bit for bit,
    /// or `QuotientOverflow 1` exactly where the image is beyond the largest double. Beyond the reach of a squared
    /// exponential, `1416 ≤ |v| ≤ 1460` with `d` drawn so that the answer spans the largest double (`v > 0`) or
    /// the subnormals (`v < 0`), `exp`'s derivative agrees with `e^(v/2) · (e^(v/2) d)`, two derivatives formed
    /// within the squared exponential's reach (`agrees`): never an infinity or a zero the other route does not give.
    let private dualDerivatives (g: Rng.Stream) : string option =
        let v = moderate g
        let pos = mag v
        let dv = moderate g
        let a: Dual = { Value = v; Derivative = dv }
        let p: Dual = { Value = pos; Derivative = dv }

        let b: Dual =
            { Value = moderate g
              Derivative = moderate g }

        let close (x: float) (y: float) (bound: float) = mag (x - y) <= bound

        let ok (r: Result<Dual, NumbersError>) =
            match r with
            | Ok d -> d
            | Error e -> failwithf "a moderate dual was refused: %A" e

        let ex = Dual.exp a
        let lnp = ok (Dual.ln p)
        let sq = ok (Dual.sqrt p)
        let sn = Dual.sin a
        let cs = Dual.cos a
        let at = Dual.atan a
        let pr = Dual.multiply a b
        let qu = ok (Dual.divide a b)
        let unity = Dual.add (Dual.multiply sn sn) (Dual.multiply cs cs)
        let round = Dual.exp lnp
        let k = between g (-1000) 1000
        let j = between g (-1000) 1000

        let farLn =
            Dual.ln
                { Value = Binary.ldexp pos k
                  Derivative = Binary.ldexp dv j }

        let lnImage = image lnp.Derivative (j - k)

        let farDiv =
            Dual.divide
                { Value = 1.0; Derivative = 0.0 }
                { Value = Binary.ldexp pos k
                  Derivative = Binary.ldexp dv j }

        let moderateDiv = ok (Dual.divide { Value = 1.0; Derivative = 0.0 } p)
        let divImage = image moderateDiv.Derivative (j - 2 * k)

        let rangeHeld (r: Result<Dual, NumbersError>) (expected: float) =
            match r with
            | Ok d -> not (beyond expected) && same d.Derivative expected
            | Error(QuotientOverflow 1) -> beyond expected
            | Error _ -> false

        let quotientTerm = mag (dv * b.Value) + mag (v * b.Derivative)
        let fv = farExponent g

        let fd =
            let m = 1.0 + uniform g

            let size =
                if fv > 0.0 then
                    Binary.ldexp m (-(between g 1014 1074))
                else
                    Binary.ldexp m (between g 963 1023)

            if uniform g < 0.5 then (-size) else size

        let expAt (value: float) (derivative: float) =
            (Dual.exp
                { Value = value
                  Derivative = derivative })
                .Derivative

        let farExp = expAt fv fd
        let twoStep = expAt (0.5 * fv) (expAt (0.5 * fv) fd)

        firstFailure
            [ "exp's derivative", close ex.Derivative (Elementary.exp v * dv) (4.0 * u * mag (Elementary.exp v * dv))
              "ln's derivative", close lnp.Derivative (dv / pos) (4.0 * u * mag (dv / pos))
              "sqrt's derivative", close sq.Derivative (dv / (2.0 * sqrt pos)) (4.0 * u * mag (dv / (2.0 * sqrt pos)))
              "sin's derivative", close sn.Derivative (Elementary.cos v * dv) (4.0 * u * mag dv)
              "cos's derivative", close cs.Derivative (-(Elementary.sin v * dv)) (4.0 * u * mag dv)
              "atan's derivative", close at.Derivative (dv / (1.0 + v * v)) (4.0 * u * mag dv)
              "the product rule", close pr.Derivative (v * b.Derivative + dv * b.Value) (8.0 * u * quotientTerm)
              "the quotient rule",
              close
                  qu.Derivative
                  ((dv * b.Value - v * b.Derivative) / (b.Value * b.Value))
                  (8.0 * u * quotientTerm / (b.Value * b.Value))
              "sin² + cos² is constant", mag unity.Derivative <= 4.0 * u * mag dv
              "exp (ln v) has derivative d",
              close round.Derivative dv (8.0 * u * (1.0 + mag (Elementary.ln pos)) * mag dv)
              "ln across the range is the image", rangeHeld farLn lnImage
              "a reciprocal across the range is the image", rangeHeld farDiv divImage
              "exp's derivative beyond a squared exponential's reach is the two-step product", agrees farExp twoStep ]

    // ---- polynomials ----------------------------------------------------------------------------------

    let private drawPolynomial (g: Rng.Stream) (degree: int) : float[] =
        Array.init (degree + 1) (fun _ -> moderate g)

    /// The product is the one convolution: bit for bit `SignalKernels.full` of the coefficient lists for moderate
    /// operands, its degree the sum of the degrees; whole numbers multiply exactly and in either order; at
    /// operands scaled by `2ᵏ` and `2ʲ`, `k, j` in `−480 .. 700`, the image of the moderate product bit for bit,
    /// or refused by name exactly where a coefficient of the image is beyond the largest double.
    let private productIsTheConvolution (g: Rng.Stream) : string option =
        let x = drawPolynomial g (between g 0 8)
        let y = drawPolynomial g (between g 0 8)
        let k = between g (-480) 700
        let j = between g (-480) 700

        let whole n =
            Array.init n (fun _ -> float (between g (-50) 50))

        let wx = whole (between g 1 6)
        let wy = whole (between g 1 6)

        match Polynomial.multiply (poly (List.ofArray x)) (poly (List.ofArray y)) with
        | Error e -> Some(sprintf "a moderate product was refused: %A" e)
        | Ok pr ->
            let c = Polynomial.coefficients pr
            let kernel = SignalKernels.full x 0 x.Length y 0 y.Length
            let im = c |> Array.map (fun v -> image v (k + j))

            let far =
                Polynomial.multiply
                    (poly (x |> Array.map (fun v -> Binary.ldexp v k) |> List.ofArray))
                    (poly (y |> Array.map (fun v -> Binary.ldexp v j) |> List.ofArray))

            let farHeld =
                match far with
                | Ok f ->
                    let fc = Polynomial.coefficients f
                    fc.Length = im.Length && Array.forall2 same fc im
                | Error(CoefficientOverflow("product", i)) ->
                    beyond im[i] && Array.forall (fun v -> not (beyond v)) im[.. i - 1]
                | Error _ -> false

            let exact =
                match
                    Polynomial.multiply (poly (List.ofArray wx)) (poly (List.ofArray wy)),
                    Polynomial.multiply (poly (List.ofArray wy)) (poly (List.ofArray wx))
                with
                | Ok l, Ok r ->
                    let reference = SignalKernels.full wx 0 wx.Length wy 0 wy.Length
                    let trimmedRef = (poly (List.ofArray reference) |> Polynomial.coefficients)
                    Polynomial.coefficients l = trimmedRef && Polynomial.coefficients r = trimmedRef
                | _ -> false

            firstFailure
                [ "the product is the convolution, bit for bit", c.Length = kernel.Length && Array.forall2 same c kernel
                  "the degrees add", Polynomial.degree pr = x.Length + y.Length - 2
                  "whole numbers multiply exactly in either order", exact
                  "the product across the range is the image, or refused where the image overflows", farHeld ]

    /// Division rebuilds its dividend: `q · b + r` within `8 (deg a + 2) u (|aₖ| + Σ |qᵢ| |bₖ₋ᵢ|)` of `a` at each
    /// power, the remainder's degree below the divisor's; a monic divisor of whole numbers divides whole
    /// numbers exactly; with the dividend scaled by `2ᵏ` and the divisor by `2ʲ` (`k, j` in `−900 .. 900`, a
    /// divisor's leading coefficient anywhere from near the least subnormal to near the largest double) the
    /// quotient is the moderate one's image `2^(k − j)` and the remainder `2ᵏ`, bit for bit, or refused by
    /// name exactly where an image is beyond the largest double or inexact below the least normal one.
    let private divisionRebuilds (g: Rng.Stream) : string option =
        let n = between g 0 8
        let m = between g 0 (min n 5)
        let a = drawPolynomial g n
        let b = drawPolynomial g m
        let k = between g (-900) 900
        let j = between g (-900) 900

        match Polynomial.divide (poly (List.ofArray a)) (poly (List.ofArray b)) with
        | Error e -> Some(sprintf "a moderate division was refused: %A" e)
        | Ok(q, r) ->
            let qc = Polynomial.coefficients q
            let rc = Polynomial.coefficients r
            let qb = SignalKernels.full qc 0 qc.Length b 0 b.Length

            let at (c: float[]) i =
                if i >= 0 && i < c.Length then c[i] else 0.0

            let rebuilt =
                Array.init a.Length (fun i ->
                    let terms =
                        Array.init qc.Length (fun s -> mag (at qc s) * mag (at b (i - s))) |> Array.sum

                    mag (at qb i + at rc i - a[i]) <= 8.0 * float (n + 2) * u * (mag a[i] + terms))
                |> Array.forall id

            let monic =
                Array.append (Array.init m (fun _ -> float (between g (-9) 9))) [| 1.0 |]

            let quotientWhole = Array.init (between g 1 4) (fun _ -> float (between g (-9) 9))
            let remainderWhole = Array.init m (fun _ -> float (between g (-9) 9))

            let product =
                SignalKernels.full quotientWhole 0 quotientWhole.Length monic 0 monic.Length

            let dividend =
                Array.init product.Length (fun i ->
                    product[i] + (if i < remainderWhole.Length then remainderWhole[i] else 0.0))

            let wholeHeld =
                match Polynomial.divide (poly (List.ofArray dividend)) (poly (List.ofArray monic)) with
                | Ok(wq, wr) ->
                    Polynomial.coefficients wq = Polynomial.coefficients (poly (List.ofArray quotientWhole))
                    && Polynomial.coefficients wr = Polynomial.coefficients (poly (List.ofArray remainderWhole))
                | Error _ -> false

            let qi = qc |> Array.map (fun v -> image v (k - j))
            let ri = rc |> Array.map (fun v -> image v k)
            let inexact (v: float) (scale: int) (img: float) = Binary.ldexp img (-scale) <> v

            let far =
                Polynomial.divide
                    (poly (a |> Array.map (fun v -> Binary.ldexp v k) |> List.ofArray))
                    (poly (b |> Array.map (fun v -> Binary.ldexp v j) |> List.ofArray))

            let farHeld =
                match far with
                | Ok(fq, fr) ->
                    let fqc = Polynomial.coefficients fq
                    let frc = Polynomial.coefficients fr

                    fqc.Length = qi.Length
                    && Array.forall2 same fqc qi
                    && frc.Length = ri.Length
                    && Array.forall2 same frc ri
                | Error(CoefficientOverflow("quotient", i)) -> beyond qi[i]
                | Error(CoefficientUnderflow("quotient", i)) -> inexact qc[i] (k - j) qi[i]
                | Error(CoefficientOverflow("remainder", i)) -> beyond ri[i]
                | Error(CoefficientUnderflow("remainder", i)) -> inexact rc[i] k ri[i]
                | Error _ -> false

            firstFailure
                [ "the remainder's degree is below the divisor's", Polynomial.degree r < m
                  "q · b + r rebuilds a", rebuilt
                  "a monic whole divisor divides whole numbers exactly", wholeHeld
                  "division across the range is the image, or refused by the image's verdict", farHeld ]

    /// Evaluation is as accurate as Horner's rule in twice the precision: for `p = Π (x − rᵢ)` with whole roots
    /// in `−8 .. 8` (its coefficients exact) at `x = r₁ + δ`, `δ` down to `2⁻⁴⁰`, within
    /// `(n + 2) u |p(x)| + (8 (n + 1) u)² Σ |cₖ| |x|ᵏ` of the product form `Π (x − rᵢ)` (each factor exact, the
    /// product within `(n − 1) u`), where plain Horner loses all its digits; `p (2ᵏ x)` is `evaluate` of the
    /// polynomial with coefficients `cᵢ 2^(k i)` at `x`, bit for bit; the complex evaluation at a real point is
    /// the real one, bit for bit; at `z = i + δ` near the root `i` of `(z² + 1)(z − 2)` within
    /// `8u |ref| + (16 (n + 1) u)² Σ |cₖ| |z|ᵏ` of the product form.
    let private evaluationIsTrue (g: Rng.Stream) : string option =
        let n = between g 1 7
        let roots = Array.init n (fun _ -> float (between g (-8) 8))

        let coefficients =
            roots
            |> Array.fold (fun c r -> SignalKernels.full c 0 c.Length [| -r; 1.0 |] 0 2) [| 1.0 |]

        let p = poly (List.ofArray coefficients)

        let delta =
            Binary.pow2 (-(between g 3 40)) * (if uniform g < 0.5 then (-1.0) else 1.0)

        let x = roots[0] + delta
        let reference = roots |> Array.fold (fun acc r -> acc * (x - r)) 1.0
        let s = coefficients |> Array.mapi (fun i c -> mag c * power (mag x) i) |> Array.sum
        let value = Polynomial.evaluate p x

        let accurate =
            mag (value - reference)
            <= float (n + 2) * u * mag reference + square (8.0 * float (n + 1) * u) * s

        let k = between g (-100) 100
        let moderatePoly = drawPolynomial g (between g 0 8)
        let x0 = moderate g

        let stretched =
            poly (moderatePoly |> Array.mapi (fun i c -> Binary.ldexp c (k * i)) |> List.ofArray)

        let scaledHeld =
            same
                (Polynomial.evaluate stretched x0)
                (Polynomial.evaluate (poly (List.ofArray moderatePoly)) (Binary.ldexp x0 k))

        let onTheAxis =
            Polynomial.evaluateComplex (poly (List.ofArray moderatePoly)) { Re = x0; Im = 0.0 }

        let realHeld =
            same onTheAxis.Re (Polynomial.evaluate (poly (List.ofArray moderatePoly)) x0)
            && onTheAxis.Im = 0.0

        let cubic = poly [ -2.0; 1.0; -2.0; 1.0 ]

        let z: Complex =
            { Re = delta * uniform g
              Im = 1.0 + delta }

        let iz: Complex = { Re = z.Re; Im = z.Im - 1.0 }
        let pz: Complex = { Re = z.Re; Im = z.Im + 1.0 }
        let tz: Complex = { Re = z.Re - 2.0; Im = z.Im }
        let complexRef = Complex.multiply (Complex.multiply iz pz) tz
        let complexValue = Polynomial.evaluateComplex cubic z
        let zm = Complex.modulus z
        let sz = 2.0 + zm + 2.0 * zm * zm + zm * zm * zm

        let complexHeld =
            cmag (Complex.sub complexValue complexRef)
            <= 8.0 * u * cmag complexRef + square (16.0 * 4.0 * u) * sz

        firstFailure
            [ "evaluation near a root is as accurate as twice the precision", accurate
              "evaluation is scale-covariant, bit for bit", scaledHeld
              "the complex evaluation on the real axis is the real one", realHeld
              "the complex evaluation near a complex root is accurate", complexHeld ]

    // ---- rational functions ---------------------------------------------------------------------------

    /// Rational arithmetic agrees with the arithmetic of the values: with positive coefficients and a point in
    /// `[1/2, 2]` (so nothing cancels), the sum, difference's parts, product and quotient evaluate within
    /// `16 (n + 2) u` of the sum, product and quotient of the values; and near a pole, `(x − a) / (x − b)` for
    /// whole `a ≠ b` at `x = b + δ`, `δ` from `2⁻¹` to `2⁻⁴⁸`, is answered within `4u` of `(x − a) / (x − b)`
    /// (each difference exact), and at `x = b` refused `AtPole` with a zero denominator.
    let private rationalLaws (g: Rng.Stream) : string option =
        let positive n =
            Array.init (n + 1) (fun _ -> 0.5 + 0.5 * uniform g) |> List.ofArray

        let n1 = between g 0 4
        let n2 = between g 0 4
        let r1 = rational (positive n1) (positive (between g 0 4))
        let r2 = rational (positive n2) (positive (between g 0 4))
        let x = 0.5 + 1.5 * uniform g

        let value r =
            match RationalFunction.evaluate r x with
            | Ok v -> v
            | Error e -> failwithf "a positive rational was refused: %A" e

        let v1 = value r1
        let v2 = value r2
        let degreeBound = 16.0 * float (12 + 2) * u

        let near (r: Result<RationalFunction, NumbersError>) (expected: float) =
            match r with
            | Ok f -> mag (value f - expected) <= degreeBound * mag expected
            | Error _ -> false

        let a = float (between g (-8) 8)
        let b = if a = 3.0 then (-3.0) else 3.0

        let delta =
            Binary.pow2 (-(between g 1 48)) * (if uniform g < 0.5 then (-1.0) else 1.0)

        let xp = b + delta
        let pole = rational [ -a; 1.0 ] [ -b; 1.0 ]

        let poleHeld =
            match RationalFunction.evaluate pole xp, RationalFunction.evaluate pole b with
            | Ok v, Error(AtPole(d, _)) -> d = 0.0 && mag (v - (xp - a) / (xp - b)) <= 4.0 * u * mag v
            | _ -> false

        firstFailure
            [ "the sum evaluates to the sum", near (RationalFunction.add r1 r2) (v1 + v2)
              "the product evaluates to the product", near (RationalFunction.multiply r1 r2) (v1 * v2)
              "the quotient evaluates to the quotient", near (RationalFunction.divide r1 r2) (v1 / v2)
              "the difference evaluates to the difference",
              (match RationalFunction.sub r1 r2 with
               | Ok f -> mag (value f - (v1 - v2)) <= degreeBound * (v1 + v2)
               | Error _ -> false)
              "near a pole the quotient is true, and at it refused", poleHeld ]

    /// The laws, at `count` iterations each from `seed`. The first is authored and runs once.
    let laws (seed: int) (count: int) : (string * Result<unit, string>) list =
        [ "every refusal is reached by name, on both sides of each boundary", law seed 1 refusalsByName
          "complex division, product, modulus and root at either end of the range are the moderate answers' images",
          law seed count complexAcrossTheRange
          "the complex functions agree with one another and with their series", law seed count complexFunctions
          "each dual derivative is its closed form, across the range", law seed count dualDerivatives
          "the polynomial product is the one convolution, across the range", law seed count productIsTheConvolution
          "polynomial division rebuilds its dividend, across the range", law seed count divisionRebuilds
          "evaluation is as accurate as twice the precision, and scale-covariant", law seed count evaluationIsTrue
          "rational arithmetic agrees with the values, and a pole is refused", law seed count rationalLaws ]
