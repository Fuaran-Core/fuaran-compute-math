namespace Fuaran.Compute.Tests

// ============================================================================
//  compute#7 — the numbers law vectors: every operation of
//  Fuaran.Compute.Numbers over authored inputs, its answer computed by calling
//  the package, rendered through the substrate's one corpus writer
//  (`CorpusFile`) into `conformance/laws/numbers-laws.json`
//  (docs/decisions/D1000007.1.md).
//
//  Every refusal appears by name, and every range boundary with a vector on
//  each side: complex quotients and moduli at both ends of the range (a
//  quotient a scaled form would round to zero is answered), quotients rounded
//  into the subnormals and beyond the largest double, a logarithm whose |z|²
//  rounds to one or whose |z|² − 1 cancels, an exponential whose e^x alone
//  overflows or underflows on each side of each reach, dual reciprocals
//  of the least subnormal and of 2⁻¹⁰⁰⁰, a polynomial product whose partial
//  sum passes the largest double, quotients by leading coefficients near
//  either end, evaluation near a triple root, and rational functions at,
//  beside and near a pole. Every float is its IEEE-754 binary64 bit pattern.
//
//  Fable-clean: the node leg (LinearAlgebraNode/) compiles this file and
//  renders the same document under JavaScript, and the suite holds the two
//  renderings and the committed file equal.
// ============================================================================

open System
open Fuaran.Core
open Fuaran.Compute.Numbers

module NumbersVectors =

    /// The file this family is written to under `laws/`.
    let fileName = "numbers-laws.json"

    /// One authored case: an operation, its input, and the run that answers it.
    type Case =
        { Id: string
          Op: string
          Input: (string * CorpusCell) list
          Run: unit -> CorpusCell }

    let private hex (x: float) : CorpusCell =
        CorpusFile.str (ElementaryVectors.hex x)

    let private floats (xs: float[]) : CorpusCell =
        CorpusCell.List(xs |> Array.toList |> List.map hex)

    let private cc (z: Complex) = floats [| z.Re; z.Im |]
    let private dc (d: Dual) = floats [| d.Value; d.Derivative |]
    let private pc (p: Polynomial) = floats (Polynomial.coefficients p)

    let private rc (r: RationalFunction) =
        CorpusCell.Row
            [ "numerator", pc (RationalFunction.numerator r)
              "denominator", pc (RationalFunction.denominator r) ]

    let private ok (fields: (string * CorpusCell) list) : CorpusCell =
        CorpusCell.Row(("verdict", CorpusFile.str "ok") :: fields)

    let private refusal (e: NumbersError) : CorpusCell =
        let named (n: string) = "error", CorpusFile.str n

        let fields =
            match e with
            | NumbersError.NotFinite(argument, index) ->
                [ named "NotFinite"
                  "argument", CorpusFile.str argument
                  "index", CorpusFile.num index ]
            | NumbersError.ZeroDivisor -> [ named "ZeroDivisor" ]
            | NumbersError.QuotientOverflow index -> [ named "QuotientOverflow"; "index", CorpusFile.num index ]
            | NumbersError.OutsideDomain -> [ named "OutsideDomain" ]
            | NumbersError.NoDerivative -> [ named "NoDerivative" ]
            | NumbersError.CoefficientOverflow(part, index) ->
                [ named "CoefficientOverflow"
                  "part", CorpusFile.str part
                  "index", CorpusFile.num index ]
            | NumbersError.CoefficientUnderflow(part, index) ->
                [ named "CoefficientUnderflow"
                  "part", CorpusFile.str part
                  "index", CorpusFile.num index ]
            | NumbersError.ZeroPolynomialDivisor -> [ named "ZeroPolynomialDivisor" ]
            | NumbersError.AtPole(denominator, bound) ->
                [ named "AtPole"; "denominator", hex denominator; "bound", hex bound ]
            | NumbersError.ZeroPolynomial -> [ named "ZeroPolynomial" ]
            | NumbersError.NotConverged iterations -> [ named "NotConverged"; "iterations", CorpusFile.num iterations ]
            | NumbersError.RootOverflow index -> [ named "RootOverflow"; "index", CorpusFile.num index ]

        CorpusCell.Row(("verdict", CorpusFile.str "refused") :: fields)

    let private answer (cell: 'a -> CorpusCell) (r: Result<'a, NumbersError>) : CorpusCell =
        match r with
        | Ok v -> ok [ "answer", cell v ]
        | Error e -> refusal e

    // ---- inputs ---------------------------------------------------------------------------------------

    let private c re im : Complex = { Re = re; Im = im }
    let private d v dv : Dual = { Value = v; Derivative = dv }

    let private sure (r: Result<'a, NumbersError>) : 'a =
        match r with
        | Ok v -> v
        | Error e -> failwithf "a vector's own input was refused: %A" e

    let private poly (xs: float list) =
        Polynomial.ofCoefficients (Array.ofList xs) |> sure

    let private rational n den =
        RationalFunction.ofPolynomials (poly n) (poly den) |> sure

    let private nan = Double.NaN
    let private inf = Double.PositiveInfinity
    let private largest = Double.MaxValue
    let private leastSubnormal = 4.9406564584124654e-324
    let private halfPi = 1.5707963267948966

    let private pow2 (k: int) : float =
        let mutable p = 1.0

        if k >= 0 then
            for _ in 1..k do
                p <- p * 2.0
        else
            for _ in 1 .. -k do
                p <- p * 0.5

        p

    let private case (id: string) (op: string) (input: (string * CorpusCell) list) (run: unit -> CorpusCell) : Case =
        { Id = id
          Op = op
          Input = input
          Run = run }

    // ---- complex ----------------------------------------------------------------------------------------

    let private binary (id: string) (op: string) (f: Complex -> Complex -> Complex) (a: Complex) (b: Complex) =
        case id op [ "a", cc a; "b", cc b ] (fun () -> ok [ "answer", cc (f a b) ])

    let private quotient (id: string) (a: Complex) (b: Complex) =
        case id "Complex.divide" [ "a", cc a; "b", cc b ] (fun () -> answer cc (Complex.divide a b))

    let private unary (id: string) (op: string) (f: Complex -> Complex) (z: Complex) =
        case id op [ "z", cc z ] (fun () -> ok [ "answer", cc (f z) ])

    let private real (id: string) (op: string) (f: Complex -> float) (z: Complex) =
        case id op [ "z", cc z ] (fun () -> ok [ "answer", hex (f z) ])

    let private complexCases: Case list =
        [ binary "complex-add" "Complex.add" Complex.add (c 1.5 (-2.0)) (c 0.25 4.0)
          binary "complex-add-beyond-the-largest" "Complex.add" Complex.add (c largest 1.0) (c largest 1.0)
          binary "complex-sub" "Complex.sub" Complex.sub (c 1.5 (-2.0)) (c 0.25 4.0)
          binary "complex-multiply" "Complex.multiply" Complex.multiply (c 1.0 2.0) (c 3.0 4.0)
          // Each product near 2¹⁰²⁵, the real part's difference 2¹⁰²³ in range; the imaginary part truly beyond.
          binary
              "complex-multiply-products-beyond-the-range"
              "Complex.multiply"
              Complex.multiply
              (c (pow2 600) (pow2 600))
              (c (1.25 * pow2 425) (pow2 425))
          // The real part `(1 + ε)(1 − ε) − 1 · 1` is `−ε²`, which plain products round to zero; the exact
          // products keep it.
          binary
              "complex-multiply-cancelling"
              "Complex.multiply"
              Complex.multiply
              (c (1.0 + pow2 (-52)) 1.0)
              (c (1.0 - pow2 (-52)) 1.0)
          binary "complex-multiply-infinite" "Complex.multiply" Complex.multiply (c inf 0.0) (c 1.0 0.0)
          quotient "complex-divide" (c 1.0 2.0) (c 3.0 4.0)
          quotient "complex-divide-by-zero" (c 1.0 0.0) (c 0.0 (-0.0))
          quotient "complex-divide-not-finite" (c 1.0 nan) (c 1.0 0.0)
          quotient "complex-divide-by-infinity" (c 1.0 0.0) (c inf 0.0)
          // Both at the top of the range: the plain formula's `b.Re² + b.Im²` overflows; the quotient is one.
          quotient "complex-divide-both-largest" (c (pow2 1023) (pow2 1023)) (c (pow2 1023) (pow2 1023))
          // Both at the least subnormal: the plain formula's squares underflow to zero.
          quotient "complex-divide-both-least-subnormal" (c leastSubnormal 0.0) (c leastSubnormal leastSubnormal)
          // A scaled form brings `b.Im = 2⁻¹⁰⁷⁴` to zero and answers a real part of 0; the true one is 2⁻⁵³.
          quotient "complex-divide-small-part-kept" (c 0.0 (pow2 1023)) (c 2.0 leastSubnormal)
          quotient "complex-divide-into-the-subnormals" (c (pow2 (-1060)) 0.0) (c 3.0 0.0)
          quotient "complex-divide-below-half-the-least-subnormal" (c leastSubnormal 0.0) (c 4.0 0.0)
          quotient "complex-divide-at-the-top" (c (pow2 (-60)) 0.0) (c leastSubnormal 0.0)
          quotient "complex-divide-beyond-the-largest" (c 1.0 0.0) (c leastSubnormal 0.0)
          quotient "complex-divide-imaginary-beyond-the-largest" (c 0.0 (pow2 1000)) (c (pow2 (-30)) 0.0)
          unary "complex-conjugate" "Complex.conjugate" Complex.conjugate (c 1.0 (-0.0))
          real "complex-modulus" "Complex.modulus" Complex.modulus (c 3.0 4.0)
          real "complex-modulus-near-the-largest" "Complex.modulus" Complex.modulus (c (0.7 * largest) (0.7 * largest))
          real "complex-modulus-beyond-the-largest" "Complex.modulus" Complex.modulus (c largest largest)
          real "complex-modulus-least-subnormal" "Complex.modulus" Complex.modulus (c leastSubnormal leastSubnormal)
          real
              "complex-modulus-subnormal-pair"
              "Complex.modulus"
              Complex.modulus
              (c (3.0 * leastSubnormal) (4.0 * leastSubnormal))
          real "complex-modulus-infinity-and-nan" "Complex.modulus" Complex.modulus (c inf nan)
          real "complex-modulus-nan" "Complex.modulus" Complex.modulus (c nan 1.0)
          real "complex-argument" "Complex.argument" Complex.argument (c 1.0 1.0)
          real "complex-argument-cut-above" "Complex.argument" Complex.argument (c (-1.0) 0.0)
          real "complex-argument-cut-below" "Complex.argument" Complex.argument (c (-1.0) (-0.0))
          real "complex-argument-negative-zero" "Complex.argument" Complex.argument (c (-0.0) 0.0)
          unary "complex-exp-zero" "Complex.exp" Complex.exp (c 0.0 0.0)
          unary "complex-exp" "Complex.exp" Complex.exp (c 1.0 halfPi)
          unary "complex-exp-beyond-the-largest" "Complex.exp" Complex.exp (c 710.0 0.0)
          // `e⁷¹⁰` alone overflows; times `cos (π/2)` the real part is in range.
          unary "complex-exp-overflowing-factor" "Complex.exp" Complex.exp (c 710.0 halfPi)
          unary "complex-exp-into-the-subnormals" "Complex.exp" Complex.exp (c (-740.0) 1.0)
          unary "complex-exp-below-the-subnormals" "Complex.exp" Complex.exp (c (-800.0) 1.0)
          unary "complex-exp-far-beyond" "Complex.exp" Complex.exp (c 1500.0 0.0)
          unary "complex-exp-far-below" "Complex.exp" Complex.exp (c (-1500.0) (-1.0))
          // `e¹⁴¹⁷` is beyond the largest double, and `e¹⁴¹⁷ · sin 2⁻¹⁰⁷⁴` is not.
          unary "complex-exp-tiny-sine" "Complex.exp" Complex.exp (c 1417.0 leastSubnormal)
          // Either side of `1454.2228`, beyond which `eˣ · 2⁻¹⁰⁷⁴` is beyond the largest double.
          unary "complex-exp-below-the-overflow-reach" "Complex.exp" Complex.exp (c 1454.2227 leastSubnormal)
          unary "complex-exp-above-the-overflow-reach" "Complex.exp" Complex.exp (c 1454.2228 leastSubnormal)
          // Either side of `|Re| = 1456`, beyond which `e^Re` is not formed.
          unary "complex-exp-at-the-reach" "Complex.exp" Complex.exp (c 1456.0 leastSubnormal)
          unary "complex-exp-beyond-the-reach" "Complex.exp" Complex.exp (c 1456.0000000000002 leastSubnormal)
          unary "complex-exp-at-the-negative-reach" "Complex.exp" Complex.exp (c (-1456.0) 1.0)
          unary "complex-exp-beyond-the-negative-reach" "Complex.exp" Complex.exp (c (-1456.0000000000002) 1.0)
          // Either side of `−1454.9159`, below which `eˣ` times the largest double is a zero; a cosine or sine
          // is at most one, so both are zeros, and either side of `−745.1332`, where `eˣ · 1` is.
          unary "complex-exp-above-the-underflow-reach" "Complex.exp" Complex.exp (c (-1454.9159) 1.0)
          unary "complex-exp-below-the-underflow-reach" "Complex.exp" Complex.exp (c (-1454.916) 1.0)
          unary "complex-exp-least-subnormal" "Complex.exp" Complex.exp (c (-745.13) 0.0)
          unary "complex-exp-below-the-least-subnormal" "Complex.exp" Complex.exp (c (-745.14) 0.0)
          unary "complex-exp-not-finite" "Complex.exp" Complex.exp (c inf 0.0)
          unary "complex-log" "Complex.log" Complex.log (c 1.0 1.0)
          unary "complex-log-zero" "Complex.log" Complex.log (c 0.0 (-0.0))
          unary "complex-log-cut-above" "Complex.log" Complex.log (c (-1.0) 0.0)
          unary "complex-log-cut-below" "Complex.log" Complex.log (c (-1.0) (-0.0))
          // `|z|² = 1 + 2⁻⁶⁰` rounds to one; `ln |z|` is `2⁻⁶¹`, not zero.
          unary "complex-log-modulus-rounding-to-one" "Complex.log" Complex.log (c 1.0 (pow2 (-30)))
          unary "complex-log-just-below-one" "Complex.log" Complex.log (c (1.0 - pow2 (-53)) 0.0)
          // `|z|² − 1` near `2⁻⁸¹`, its four exact terms near `2⁻⁵⁴` cancelling: they are summed error-free.
          unary
              "complex-log-near-one-cancelling"
              "Complex.log"
              Complex.log
              (c 0.9999998917043794 (-0.00046539362848724525))
          unary
              "complex-log-near-one-cancelling-small-angle"
              "Complex.log"
              Complex.log
              (c 0.9999997792056179 0.0006645214183693217)
          unary
              "complex-log-near-one-cancelling-wide-angle"
              "Complex.log"
              Complex.log
              (c 0.8716944745789568 0.49004973521931067)
          unary "complex-log-largest" "Complex.log" Complex.log (c largest largest)
          unary "complex-log-least-subnormal" "Complex.log" Complex.log (c leastSubnormal 0.0)
          unary "complex-log-not-finite" "Complex.log" Complex.log (c nan 0.0)
          unary "complex-sqrt" "Complex.sqrt" Complex.sqrt (c 3.0 4.0)
          unary "complex-sqrt-cut-above" "Complex.sqrt" Complex.sqrt (c (-4.0) 0.0)
          unary "complex-sqrt-cut-below" "Complex.sqrt" Complex.sqrt (c (-4.0) (-0.0))
          unary "complex-sqrt-zero" "Complex.sqrt" Complex.sqrt (c (-0.0) (-0.0))
          unary "complex-sqrt-largest" "Complex.sqrt" Complex.sqrt (c largest largest)
          unary "complex-sqrt-least-subnormal" "Complex.sqrt" Complex.sqrt (c (-leastSubnormal) leastSubnormal)
          unary "complex-sqrt-not-finite" "Complex.sqrt" Complex.sqrt (c 1.0 inf) ]

    // ---- dual -------------------------------------------------------------------------------------------

    let private dual (id: string) (op: string) (f: Dual -> Dual) (a: Dual) =
        case id op [ "a", dc a ] (fun () -> ok [ "answer", dc (f a) ])

    let private dualChecked (id: string) (op: string) (f: Dual -> Result<Dual, NumbersError>) (a: Dual) =
        case id op [ "a", dc a ] (fun () -> answer dc (f a))

    let private dualBinary (id: string) (op: string) (f: Dual -> Dual -> Dual) (a: Dual) (b: Dual) =
        case id op [ "a", dc a; "b", dc b ] (fun () -> ok [ "answer", dc (f a b) ])

    let private dualQuotient (id: string) (a: Dual) (b: Dual) =
        case id "Dual.divide" [ "a", dc a; "b", dc b ] (fun () -> answer dc (Dual.divide a b))

    let private dualCases: Case list =
        [ dualBinary "dual-add" "Dual.add" Dual.add (d 1.5 1.0) (d 0.25 (-2.0))
          dualBinary "dual-sub" "Dual.sub" Dual.sub (d 1.5 1.0) (d 0.25 (-2.0))
          dualBinary "dual-multiply" "Dual.multiply" Dual.multiply (d 3.0 1.0) (d 4.0 0.0)
          // The derivative's two products near 2¹⁰²⁵ cancel to 2¹⁰²³.
          dualBinary
              "dual-multiply-derivative-products-beyond-the-range"
              "Dual.multiply"
              Dual.multiply
              (d (pow2 600) (-(pow2 600)))
              (d (1.25 * pow2 425) (pow2 425))
          dualQuotient "dual-divide" (d 1.0 1.0) (d 4.0 1.0)
          dualQuotient "dual-divide-by-zero" (d 1.0 1.0) (d (-0.0) 1.0)
          dualQuotient "dual-divide-not-finite" (d 1.0 1.0) (d 1.0 inf)
          dualQuotient "dual-divide-value-beyond-the-largest" (d 1.0 0.0) (d leastSubnormal 0.0)
          dualQuotient "dual-divide-derivative-beyond-the-largest" (d 1.0 0.0) (d (pow2 (-600)) 1.0)
          dualQuotient "dual-divide-derivative-at-2^1000" (d 1.0 0.0) (d (pow2 (-500)) 1.0)
          dual "dual-exp" "Dual.exp" Dual.exp (d 0.0 1.0)
          dual "dual-exp-beyond-the-largest" "Dual.exp" Dual.exp (d 710.0 1.0)
          // `e⁻⁷⁴⁵` is the least subnormal; times 2¹⁰⁰⁰ the derivative is normal and is answered from `e⁻⁷⁴⁵`
          // with no range, not from the subnormal.
          dual "dual-exp-subnormal-value" "Dual.exp" Dual.exp (d (-745.0) (pow2 1000))
          dual "dual-exp-zero-value" "Dual.exp" Dual.exp (d (-800.0) (pow2 1000))
          // `e¹⁴¹⁷` and `e¹⁴⁴⁰` are beyond the largest double; times `2⁻¹⁰⁷⁴` they are not.
          dual "dual-exp-least-subnormal-derivative" "Dual.exp" Dual.exp (d 1417.0 leastSubnormal)
          dual "dual-exp-least-subnormal-derivative-1440" "Dual.exp" Dual.exp (d 1440.0 leastSubnormal)
          // `e⁻¹⁴¹⁷` and `e⁻¹⁴⁴⁰` are below the least subnormal; times `10³⁰⁸` or `−10³⁰⁰` they are not.
          dual "dual-exp-large-derivative" "Dual.exp" Dual.exp (d (-1417.0) 1e308)
          dual "dual-exp-large-derivative-1440" "Dual.exp" Dual.exp (d (-1440.0) 1e308)
          dual "dual-exp-large-negative-derivative" "Dual.exp" Dual.exp (d (-1417.0) (-1e300))
          // Either side of `1454.2228`, beyond which `eˣ · 2⁻¹⁰⁷⁴` is beyond the largest double.
          dual "dual-exp-below-the-overflow-reach" "Dual.exp" Dual.exp (d 1454.2227 leastSubnormal)
          dual "dual-exp-above-the-overflow-reach" "Dual.exp" Dual.exp (d 1454.2228 leastSubnormal)
          // Either side of `−1454.9159`, below which `eˣ` times the largest double is a zero.
          dual "dual-exp-above-the-underflow-reach" "Dual.exp" Dual.exp (d (-1454.9159) largest)
          dual "dual-exp-below-the-underflow-reach" "Dual.exp" Dual.exp (d (-1454.916) largest)
          // Either side of `|v| = 1456`, beyond which `e^v` is not formed.
          dual "dual-exp-at-the-reach" "Dual.exp" Dual.exp (d 1456.0 leastSubnormal)
          dual "dual-exp-beyond-the-reach" "Dual.exp" Dual.exp (d 1456.0000000000002 leastSubnormal)
          dual "dual-exp-at-the-negative-reach" "Dual.exp" Dual.exp (d (-1456.0) largest)
          dual "dual-exp-beyond-the-negative-reach" "Dual.exp" Dual.exp (d (-1456.0000000000002) (-largest))
          dual "dual-exp-beyond-the-reach-zero-derivative" "Dual.exp" Dual.exp (d 1500.0 (-0.0))
          dual "dual-exp-not-finite" "Dual.exp" Dual.exp (d nan 1.0)
          dualChecked "dual-ln" "Dual.ln" Dual.ln (d 1.0 1.0)
          dualChecked "dual-ln-zero" "Dual.ln" Dual.ln (d 0.0 1.0)
          dualChecked "dual-ln-negative" "Dual.ln" Dual.ln (d (-1.0) 1.0)
          dualChecked "dual-ln-least-subnormal" "Dual.ln" Dual.ln (d leastSubnormal 1.0)
          dualChecked "dual-ln-2^-1000" "Dual.ln" Dual.ln (d (pow2 (-1000)) 1.0)
          dualChecked "dual-ln-not-finite" "Dual.ln" Dual.ln (d 1.0 nan)
          dualChecked "dual-sqrt" "Dual.sqrt" Dual.sqrt (d 4.0 1.0)
          dualChecked "dual-sqrt-zero" "Dual.sqrt" Dual.sqrt (d 0.0 1.0)
          dualChecked "dual-sqrt-negative" "Dual.sqrt" Dual.sqrt (d (-leastSubnormal) 1.0)
          dualChecked "dual-sqrt-least-subnormal" "Dual.sqrt" Dual.sqrt (d leastSubnormal 1.0)
          dualChecked "dual-sqrt-largest" "Dual.sqrt" Dual.sqrt (d largest largest)
          dual "dual-sin" "Dual.sin" Dual.sin (d 1.0 1.0)
          dual "dual-sin-zero" "Dual.sin" Dual.sin (d 0.0 1.0)
          dual "dual-cos" "Dual.cos" Dual.cos (d 1.0 1.0)
          dual "dual-cos-zero" "Dual.cos" Dual.cos (d 0.0 1.0)
          dual "dual-atan" "Dual.atan" Dual.atan (d 1.0 1.0)
          // `v² = 2¹⁰⁴⁰` overflows; the derivative `2¹⁰⁰⁰ / (1 + 2¹⁰⁴⁰)` is `2⁻⁴⁰`.
          dual "dual-atan-square-beyond-the-largest" "Dual.atan" Dual.atan (d (pow2 520) (pow2 1000))
          dual "dual-atan-infinite" "Dual.atan" Dual.atan (d inf 1.0) ]

    // ---- polynomials --------------------------------------------------------------------------------------

    let private polyIn (p: Polynomial) = pc p

    let private polyCases: Case list =
        let construct id (xs: float[]) =
            case id "Polynomial.ofCoefficients" [ "coefficients", floats xs ] (fun () ->
                answer pc (Polynomial.ofCoefficients xs))

        let combine id op f (a: Polynomial) (b: Polynomial) =
            case id op [ "a", polyIn a; "b", polyIn b ] (fun () -> answer pc (f a b))

        let division id (a: Polynomial) (b: Polynomial) =
            case id "Polynomial.divide" [ "a", polyIn a; "b", polyIn b ] (fun () ->
                answer (fun (q, r) -> CorpusCell.Row [ "quotient", pc q; "remainder", pc r ]) (Polynomial.divide a b))

        let evaluation id (p: Polynomial) (x: float) =
            case id "Polynomial.evaluate" [ "p", polyIn p; "x", hex x ] (fun () ->
                ok [ "answer", hex (Polynomial.evaluate p x) ])

        let evaluationAt id (p: Polynomial) (z: Complex) =
            case id "Polynomial.evaluateComplex" [ "p", polyIn p; "z", cc z ] (fun () ->
                ok [ "answer", cc (Polynomial.evaluateComplex p z) ])

        let cubic = poly [ -1.0; 3.0; -3.0; 1.0 ]

        [ construct "polynomial-of-coefficients" [| 1.0; 2.0; 3.0 |]
          construct "polynomial-trimmed" [| 1.0; -0.0; 0.0; -0.0 |]
          construct "polynomial-zero" [| -0.0; 0.0 |]
          construct "polynomial-empty" [||]
          construct "polynomial-not-finite" [| 1.0; nan |]
          construct "polynomial-infinite" [| inf |]
          case "polynomial-coefficients" "Polynomial.coefficients" [ "p", polyIn (poly [ 0.0; 1.0; 2.0 ]) ] (fun () ->
              ok [ "answer", floats (Polynomial.coefficients (poly [ 0.0; 1.0; 2.0 ])) ])
          case "polynomial-degree" "Polynomial.degree" [ "p", polyIn (poly [ 0.0; 1.0; 2.0 ]) ] (fun () ->
              ok [ "answer", CorpusFile.num (Polynomial.degree (poly [ 0.0; 1.0; 2.0 ])) ])
          case "polynomial-degree-of-zero" "Polynomial.degree" [ "p", polyIn (poly []) ] (fun () ->
              ok [ "answer", CorpusFile.num (Polynomial.degree (poly [])) ])
          combine "polynomial-add" "Polynomial.add" Polynomial.add (poly [ 1.0; 2.0 ]) (poly [ 0.5; 0.0; 3.0 ])
          combine
              "polynomial-add-leading-cancels"
              "Polynomial.add"
              Polynomial.add
              (poly [ 1.0; 2.0; 3.0 ])
              (poly [ 1.0; 0.0; -3.0 ])
          combine
              "polynomial-add-beyond-the-largest"
              "Polynomial.add"
              Polynomial.add
              (poly [ largest ])
              (poly [ largest ])
          combine
              "polynomial-add-subnormal-exact"
              "Polynomial.add"
              Polynomial.add
              (poly [ 3.0 * leastSubnormal ])
              (poly [ -2.0 * leastSubnormal ])
          combine "polynomial-sub" "Polynomial.sub" Polynomial.sub (poly [ 1.0; 2.0; 3.0 ]) (poly [ 1.0; 2.0; 3.0 ])
          combine
              "polynomial-sub-beyond-the-largest"
              "Polynomial.sub"
              Polynomial.sub
              (poly [ 0.0; largest ])
              (poly [ 0.0; -largest ])
          combine
              "polynomial-multiply"
              "Polynomial.multiply"
              Polynomial.multiply
              (poly [ 1.0; 1.0 ])
              (poly [ -1.0; 1.0 ])
          combine "polynomial-multiply-by-zero" "Polynomial.multiply" Polynomial.multiply (poly [ 1.0; 1.0 ]) (poly [])
          // A partial sum of coefficient 2 passes the largest double (2¹⁰²³ + 2¹⁰²³) before the last term brings it
          // back; the lists are scaled by 2⁻⁵ first, and every coefficient is answered.
          combine
              "polynomial-multiply-partial-sum-beyond-the-range"
              "Polynomial.multiply"
              Polynomial.multiply
              (poly [ pow2 512; pow2 512; 0.75 * pow2 512 ])
              (poly [ -1.875 * pow2 511; pow2 511; pow2 511 ])
          combine
              "polynomial-multiply-at-the-top"
              "Polynomial.multiply"
              Polynomial.multiply
              (poly [ pow2 1000 ])
              (poly [ pow2 23 ])
          combine
              "polynomial-multiply-beyond-the-largest"
              "Polynomial.multiply"
              Polynomial.multiply
              (poly [ pow2 1000 ])
              (poly [ pow2 24 ])
          combine
              "polynomial-multiply-term-at-the-least-normal"
              "Polynomial.multiply"
              Polynomial.multiply
              (poly [ 1.0; pow2 (-600) ])
              (poly [ pow2 (-422) ])
          combine
              "polynomial-multiply-term-below-the-least-normal"
              "Polynomial.multiply"
              Polynomial.multiply
              (poly [ 1.0; pow2 (-600) ])
              (poly [ pow2 (-500) ])
          division "polynomial-divide" (poly [ -1.0; 0.0; 1.0 ]) (poly [ -1.0; 1.0 ])
          division "polynomial-divide-with-remainder" (poly [ 1.0; 0.0; 0.0; 1.0 ]) (poly [ 2.0; 1.0 ])
          division "polynomial-divide-lower-degree" (poly [ 1.0; 1.0 ]) (poly [ 1.0; 0.0; 1.0 ])
          division "polynomial-divide-by-zero" (poly [ 1.0; 1.0 ]) (poly [])
          division "polynomial-divide-leading-near-the-least-subnormal" (poly [ 0.0; 1.0 ]) (poly [ 1.0; pow2 (-1070) ])
          division "polynomial-divide-leading-2^-1000" (poly [ 0.0; 1.0 ]) (poly [ 1.0; pow2 (-1000) ])
          division "polynomial-divide-leading-near-the-largest" (poly [ 1.0; 1.0; 1.0 ]) (poly [ 1.0; largest ])
          division "polynomial-divide-quotient-into-the-subnormals" (poly [ 0.0; pow2 (-1060) ]) (poly [ 1.0; 3.0 ])
          division "polynomial-divide-quotient-exact-subnormal" (poly [ 0.0; pow2 (-1060) ]) (poly [ 1.0; 4.0 ])
          division "polynomial-divide-remainder-into-the-subnormals" (poly [ 0.0; 1.0 ]) (poly [ pow2 (-1060); 3.0 ])
          division "polynomial-divide-remainder-normal" (poly [ 0.0; 1.0 ]) (poly [ pow2 (-1000); 3.0 ])
          case "polynomial-derivative" "Polynomial.derivative" [ "p", polyIn (poly [ 1.0; 2.0; 3.0 ]) ] (fun () ->
              answer pc (Polynomial.derivative (poly [ 1.0; 2.0; 3.0 ])))
          case "polynomial-derivative-of-a-constant" "Polynomial.derivative" [ "p", polyIn (poly [ 5.0 ]) ] (fun () ->
              answer pc (Polynomial.derivative (poly [ 5.0 ])))
          case
              "polynomial-derivative-beyond-the-largest"
              "Polynomial.derivative"
              [ "p", polyIn (poly [ 0.0; 1.0; largest ]) ]
              (fun () -> answer pc (Polynomial.derivative (poly [ 0.0; 1.0; largest ])))
          evaluation "polynomial-evaluate" (poly [ 1.0; 2.0; 3.0 ]) 0.5
          // `(x − 1)³` expanded, at `1 + 2⁻²⁰`: the true value is `2⁻⁶⁰`, which plain Horner loses entirely.
          evaluation "polynomial-evaluate-near-a-triple-root" cubic (1.0 + pow2 (-20))
          evaluation "polynomial-evaluate-at-a-triple-root" cubic 1.0
          evaluation "polynomial-evaluate-beyond-the-largest" (poly [ 1.0; 1.0; 1.0 ]) (pow2 600)
          evaluation "polynomial-evaluate-near-the-largest" (poly [ 1.0; 1.0; 1.0 ]) (pow2 511)
          evaluation "polynomial-evaluate-below-the-subnormals" (poly [ 0.0; 0.0; 1.0 ]) (pow2 (-600))
          evaluation "polynomial-evaluate-into-the-subnormals" (poly [ 0.0; 0.0; 3.0 ]) (pow2 (-530))
          evaluation "polynomial-evaluate-tiny-point" (poly [ 0.0; 1.0; 1.0 ]) (pow2 (-540))
          evaluation "polynomial-evaluate-zero-polynomial" (poly []) 3.0
          evaluation "polynomial-evaluate-at-infinity" (poly [ 1.0; -1.0 ]) inf
          evaluation "polynomial-evaluate-at-nan" (poly [ 1.0; -1.0 ]) nan
          evaluationAt "polynomial-evaluate-complex" (poly [ 1.0; 0.0; 1.0 ]) (c 1.0 1.0)
          evaluationAt "polynomial-evaluate-complex-at-a-root" (poly [ 1.0; 0.0; 1.0 ]) (c 0.0 1.0)
          evaluationAt
              "polynomial-evaluate-complex-near-a-root"
              (poly [ -2.0; 1.0; -2.0; 1.0 ])
              (c (pow2 (-30)) (1.0 + pow2 (-30)))
          evaluationAt "polynomial-evaluate-complex-on-the-real-axis" (poly [ 1.0; 2.0; 3.0 ]) (c 0.5 0.0)
          evaluationAt "polynomial-evaluate-complex-not-finite" (poly [ 1.0; 2.0 ]) (c nan 0.0) ]

    // ---- roots (compute#8, D1000008.1) -------------------------------------------------------------------

    /// The roots as a list of `[Re, Im]` pairs.
    let private rootsCell (zs: Complex[]) : CorpusCell =
        CorpusCell.List(zs |> Array.toList |> List.map cc)

    /// The monic polynomial with the given real roots, its coefficients formed in doubles one root at a time,
    /// each product rounded before it is subtracted: the build of compute#6's companion vectors.
    let private withRoots (roots: float list) : float list =
        let mutable c = [| 1.0 |]

        for r in roots do
            let next = Array.append [| 0.0 |] c

            for i in 0 .. next.Length - 2 do
                let q = r * next[i + 1]
                next[i] <- next[i] - q

            c <- next

        List.ofArray c

    let private rootCases: Case list =
        let roots id (xs: float list) =
            let q = poly xs
            case id "Polynomial.roots" [ "p", polyIn q ] (fun () -> answer rootsCell (Polynomial.roots q))

        let within id (cap: int) (xs: float list) =
            let q = poly xs

            case id "Polynomial.rootsWithin" [ "cap", CorpusFile.num cap; "p", polyIn q ] (fun () ->
                answer rootsCell (Polynomial.rootsWithin cap q))

        [ // The degrees: a constant, a line, a quadratic with real roots and with a pair, a cubic.
          roots "roots-of-a-constant" [ 5.0 ]
          roots "roots-of-the-zero-polynomial" []
          roots "roots-linear" [ -6.0; 2.0 ]
          roots "roots-quadratic-real" [ 2.0; -3.0; 1.0 ]
          roots "roots-quadratic-pair" [ 1.0; 0.0; 1.0 ]
          roots "roots-cubic" [ -6.0; 11.0; -6.0; 1.0 ]
          roots "roots-cubic-with-a-pair" [ -2.0; 2.0; -1.0; 1.0 ]
          // Zero roots: an exact zero coefficient at the lowest powers is a zero root, taken out before the
          // matrix is formed; a tiny constant that is not zero is a tiny root, not a zero one.
          roots "roots-zero-roots" [ 0.0; 0.0; -1.0; 1.0 ]
          roots "roots-only-zero-roots" [ 0.0; 0.0; 0.0; 3.0 ]
          roots "roots-zero-root-and-a-pair" [ 0.0; 1.0; 0.0; 1.0 ]
          roots "roots-least-subnormal-constant-is-no-zero-root" [ leastSubnormal; 1.0; 1.0 ]
          roots "roots-zero-constant-is-a-zero-root" [ 0.0; 1.0; 1.0 ]
          // The leading coefficient at both ends: the quotients by it pass the range, the roots do not.
          // `2⁻¹⁰⁷⁴ x² − 1`: the constant's quotient is `−2¹⁰⁷⁴`, the roots `±2⁵³⁷`.
          roots "roots-leading-the-least-subnormal" [ -1.0; 0.0; leastSubnormal ]
          // `2⁻¹⁰⁷⁴ x − 1`: the root is `2¹⁰⁷⁴`, beyond the range, refused.
          roots "roots-leading-the-least-subnormal-root-beyond" [ -1.0; leastSubnormal ]
          // `max · x² + 1`: the roots `±i / √max`, near `2⁻⁵¹²`.
          roots "roots-leading-the-largest" [ 1.0; 0.0; largest ]
          // `2⁻⁵⁰⁰ x² − 2¹⁰² x + 3 · 2⁷⁰²`: the quotients are `−2⁶⁰²` and `3 · 2¹²⁰²`, beyond the largest double;
          // the roots `2⁶⁰⁰` and `3 · 2⁶⁰⁰` are answered.
          roots "roots-quotients-beyond-the-largest" [ 3.0 * pow2 702; -(pow2 102); pow2 (-500) ]
          // `2⁵⁰⁰ x² − 2⁻⁹⁸ x + 3 · 2⁻⁷⁰²`: the constant's quotient `3 · 2⁻¹²⁰²` is below the subnormals; the
          // roots `2⁻⁶⁰⁰` and `3 · 2⁻⁶⁰⁰` are answered to their full precision.
          roots "roots-quotients-below-the-subnormals" [ 3.0 * pow2 (-702); -(pow2 (-98)); pow2 500 ]
          // Coefficients spanning the range.
          // `x² + 2⁻¹⁰⁷⁴ x + 2¹⁰²³`: the roots are near `±i · 2⁵¹¹·⁵`.
          roots "roots-coefficients-span-the-range" [ pow2 1023; leastSubnormal; 1.0 ]
          // `2⁻¹⁰⁷⁴ x² + 2¹⁰²³ x + 2⁻¹⁰⁷⁴`: the roots are near `−2⁻²⁰⁹⁷` and `−2²⁰⁹⁷`; the second is beyond.
          roots "roots-coefficients-span-the-range-root-beyond" [ leastSubnormal; pow2 1023; leastSubnormal ]
          // `(x − 1)²` scaled by `2¹⁰²³` and by the least subnormal: the same roots, the quotients exact.
          roots "roots-double-root-scaled-to-the-top" [ pow2 1022; -(pow2 1023); pow2 1022 ]
          roots
              "roots-double-root-scaled-to-the-least-subnormal"
              [ leastSubnormal; -2.0 * leastSubnormal; leastSubnormal ]
          // Roots near the ends of the range, on both sides of each boundary.
          roots "roots-at-the-largest" [ -largest; 1.0 ]
          roots "roots-beyond-the-largest" [ -largest; 0.5 ]
          roots "roots-beyond-the-largest-after-a-zero-root" [ 0.0; -largest; 0.5 ]
          // `2⁻¹⁰⁰⁰ x² + 2¹⁰⁰⁰`: the pair `±i · 2¹⁰⁰⁰`, answered; at `2⁻¹⁰⁷⁴` the pair `±i · 2¹⁰³⁷` is beyond.
          roots "roots-pair-near-the-largest" [ pow2 1000; 0.0; pow2 (-1000) ]
          roots "roots-pair-beyond-the-largest" [ pow2 1000; 0.0; leastSubnormal ]
          roots "roots-at-the-least-normal" [ -(pow2 (-1022)); 1.0 ]
          roots "roots-exact-subnormal" [ -(pow2 (-1023)); 1.0 ]
          roots "roots-least-subnormal" [ -leastSubnormal; 1.0 ]
          // `1 / (3 · 2¹⁰²²)` is below the least normal double and not on the subnormal grid: rounded once.
          roots "roots-rounded-into-the-subnormals" [ -1.0; 3.0 * pow2 1022 ]
          // `2⁻⁶⁰ / 2¹⁰²⁰ = 2⁻¹⁰⁸⁰`, below half the least subnormal: answered `+0`.
          roots "roots-below-half-the-least-subnormal" [ -(pow2 (-60)); pow2 1020 ]
          // `2¹⁰⁰⁰ x² + 2⁻¹⁰⁰⁰`: the pair `±i · 2⁻¹⁰⁰⁰`; `2¹⁰²³ x² + 2⁻¹⁰⁷⁴`: the pair `±i · 2⁻¹⁰⁴⁸·⁵`, in the
          // subnormals, rounded once.
          roots "roots-pair-near-the-least-normal" [ pow2 (-1000); 0.0; pow2 1000 ]
          roots "roots-pair-in-the-subnormals" [ leastSubnormal; 0.0; pow2 1023 ]
          // Repeated and clustered roots.
          roots "roots-double" [ 1.0; -2.0; 1.0 ]
          roots "roots-multiplicity-five" [ -1.0; 5.0; -10.0; 10.0; -5.0; 1.0 ]
          roots "roots-repeated-pair" [ 1.0; 0.0; 2.0; 0.0; 1.0 ]
          // `(x − 1)(x − 1 − 2⁻²⁰)`, two roots `2⁻²⁰` apart, every coefficient exact.
          roots "roots-clustered" [ 1.0 + pow2 (-20); -(2.0 + pow2 (-20)); 1.0 ]
          // Wilkinson's polynomial, roots 1 to 20, its coefficients built as compute#6's
          // `eigenvalues-companion-degree-20` builds them.
          roots "roots-wilkinson-20" (withRoots [ for k in 1..20 -> float k ])
          // Roots spread over many orders of magnitude: `2⁻⁶⁰⁰`, `2⁻²⁰⁰`, `1`, `2²⁰⁰` and `2⁶⁰⁰`, each answered
          // to its own precision.
          roots "roots-spread-over-the-range" (withRoots [ pow2 (-600); pow2 (-200); 1.0; pow2 200; pow2 600 ])
          // A small root beside a large one, on both sides of the stated limit (`D1000008.1` item 7): in
          // `x² + 2¹⁰⁰ x + 2⁻⁸⁷⁴` the roots are near `−2¹⁰⁰` and `−2⁻⁹⁷⁴`, `2⁻¹⁰⁷⁴` apart, and both are answered;
          // in `x² + 2¹⁰⁰ x + 2⁻⁸⁷⁸`, `2⁻¹⁰⁷⁸` apart, the small one is lost and answered `+0`.
          roots "roots-small-beside-large-kept" [ pow2 (-874); pow2 100; 1.0 ]
          roots "roots-small-beside-large-lost" [ pow2 (-878); pow2 100; 1.0 ]
          // NOT accurate, and pinned as such (`D1000008.1` item 7): small roots lost beside much larger ones come
          // out as numbers far from any true root. Three real roots near `−10⁻¹¹`, `−10⁻¹³` and `−10⁻¹⁴` beside one
          // near `8.9 · 10¹¹`: two are answered as a complex pair near `10⁻¹⁹`.
          roots
              "roots-not-accurate-small-reals-answered-a-pair"
              [ -1.1421427024443158e-26
                -1.09602421468545e-12
                -6.803186806739479
                -887831468220.8408
                1.0 ]
          // A pair near `±5.4 · 10⁻¹⁰ i` beside a real root near `5.3 · 10²⁵⁰`: answered as two real roots near `±10⁶⁶`.
          roots
              "roots-not-accurate-small-pair-answered-real"
              [ 5.879839199198882e+34
                -6.846322128015615e-50
                2.004115509197375e+53
                -3.788931047610764e-198 ]
          // The cap: degree two needs no iteration and is answered with none allowed; a cubic is not.
          within "roots-within-no-iteration-degree-two" 0 [ 2.0; -3.0; 1.0 ]
          within "roots-within-no-iteration-cubic" 0 [ -6.0; 11.0; -6.0; 1.0 ]
          within "roots-within-below-no-iteration" -3 [ -6.0; 11.0; -6.0; 1.0 ]
          // `x⁴ − 1`: its companion matrix is the cyclic shift of order four, which first splits at its
          // thirteenth iteration, after the exceptional shift (compute#6's `eigenvaluesWithin-cap-*`).
          within "roots-within-one-short" 12 [ -1.0; 0.0; 0.0; 0.0; 1.0 ]
          within "roots-within-just-enough" 13 [ -1.0; 0.0; 0.0; 0.0; 1.0 ] ]

    // ---- rational functions -------------------------------------------------------------------------------

    let private rationalCases: Case list =
        let r1 = rational [ 1.0 ] [ 1.0; 1.0 ]
        let r2 = rational [ 0.0; 1.0 ] [ 2.0; 1.0 ]
        let pole = rational [ 1.0 ] [ -1.0; 1.0 ]

        let combine id op f (a: RationalFunction) (b: RationalFunction) =
            case id op [ "a", rc a; "b", rc b ] (fun () -> answer rc (f a b))

        let evaluation id (r: RationalFunction) (x: float) =
            case id "RationalFunction.evaluate" [ "r", rc r; "x", hex x ] (fun () ->
                answer hex (RationalFunction.evaluate r x))

        let evaluationAt id (r: RationalFunction) (z: Complex) =
            case id "RationalFunction.evaluateComplex" [ "r", rc r; "z", cc z ] (fun () ->
                answer cc (RationalFunction.evaluateComplex r z))

        [ case
              "rational-of-polynomials"
              "RationalFunction.ofPolynomials"
              [ "numerator", polyIn (poly [ 1.0 ])
                "denominator", polyIn (poly [ 1.0; 1.0 ]) ]
              (fun () -> answer rc (RationalFunction.ofPolynomials (poly [ 1.0 ]) (poly [ 1.0; 1.0 ])))
          case
              "rational-zero-denominator"
              "RationalFunction.ofPolynomials"
              [ "numerator", polyIn (poly [ 1.0 ]); "denominator", polyIn (poly []) ]
              (fun () -> answer rc (RationalFunction.ofPolynomials (poly [ 1.0 ]) (poly [])))
          case "rational-numerator" "RationalFunction.numerator" [ "r", rc r2 ] (fun () ->
              ok [ "answer", pc (RationalFunction.numerator r2) ])
          case "rational-denominator" "RationalFunction.denominator" [ "r", rc r2 ] (fun () ->
              ok [ "answer", pc (RationalFunction.denominator r2) ])
          combine "rational-add" "RationalFunction.add" RationalFunction.add r1 r2
          // `1/(x + 1) + x/(x + 1)` is one, but the common factor is kept: `(x + 1)² / (x + 1)²`.
          combine
              "rational-add-common-factor-kept"
              "RationalFunction.add"
              RationalFunction.add
              r1
              (rational [ 0.0; 1.0 ] [ 1.0; 1.0 ])
          combine "rational-sub" "RationalFunction.sub" RationalFunction.sub r1 r2
          combine "rational-multiply" "RationalFunction.multiply" RationalFunction.multiply r1 r2
          combine
              "rational-multiply-beyond-the-largest"
              "RationalFunction.multiply"
              RationalFunction.multiply
              (rational [ pow2 1000 ] [ 1.0 ])
              (rational [ pow2 24 ] [ 1.0 ])
          combine "rational-divide" "RationalFunction.divide" RationalFunction.divide r1 r2
          combine "rational-divide-by-zero" "RationalFunction.divide" RationalFunction.divide r1 (rational [] [ 1.0 ])
          evaluation "rational-evaluate" r2 3.0
          evaluation "rational-evaluate-at-a-pole" pole 1.0
          evaluation "rational-evaluate-beside-a-pole" pole (1.0 + pow2 (-52))
          evaluation "rational-evaluate-beyond-the-largest" (rational [ pow2 1000 ] [ -1.0; 1.0 ]) (1.0 + pow2 (-52))
          evaluation "rational-evaluate-reciprocal-at-2^-1023" (rational [ 1.0 ] [ 0.0; 1.0 ]) (pow2 (-1023))
          evaluation
              "rational-evaluate-reciprocal-at-the-least-subnormal"
              (rational [ 1.0 ] [ 0.0; 1.0 ])
              leastSubnormal
          // `(x − 1)³` expanded at `1 + 2⁻²⁰`: the denominator is `2⁻⁶⁰`, certainly not zero, and answered.
          evaluation
              "rational-evaluate-near-a-triple-pole"
              (rational [ 1.0 ] [ -1.0; 3.0; -3.0; 1.0 ])
              (1.0 + pow2 (-20))
          evaluation "rational-evaluate-not-finite" r1 nan
          evaluationAt "rational-evaluate-complex" r1 (c 0.0 1.0)
          evaluationAt "rational-evaluate-complex-at-a-pole" (rational [ 1.0 ] [ 1.0; 0.0; 1.0 ]) (c 0.0 1.0)
          evaluationAt
              "rational-evaluate-complex-beside-a-pole"
              (rational [ 1.0 ] [ 1.0; 0.0; 1.0 ])
              (c 0.0 (1.0 + pow2 (-52)))
          evaluationAt "rational-evaluate-complex-not-finite" r1 (c 0.0 inf) ]

    /// Every authored case, in surface order.
    let cases: Case list =
        complexCases @ dualCases @ polyCases @ rootCases @ rationalCases

    let private caseCell (case: Case) : CorpusCell =
        CorpusCell.Row
            [ "id", CorpusFile.str case.Id
              "op", CorpusFile.str case.Op
              "input", CorpusCell.Row case.Input
              "expected", case.Run() ]

    let private description =
        "The reference answers for Fuaran.Compute.Numbers over AUTHORED inputs (compute#7, D1000007.1): every "
        + "operation of Complex, Dual, Polynomial and RationalFunction. A float is its IEEE-754 binary64 bit "
        + "pattern as sixteen lowercase hex digits, or `nan`. A complex number is [Re, Im]; a dual number "
        + "[Value, Derivative]; a polynomial its coefficients LOWEST POWER FIRST, trimmed; a rational function "
        + "its numerator and denominator. Each vector answers `{ verdict: ok, answer }` or `{ verdict: refused, "
        + "error }` with the refusal's name and its fields. Every refusal appears by name, and every range "
        + "boundary with a vector on each side: complex quotients and moduli at both ends of the range, quotients "
        + "into the subnormals and beyond the largest double, a logarithm whose |z|^2 rounds to one or whose "
        + "|z|^2 - 1 cancels, an exponential whose e^x alone overflows or underflows on each side of each reach, "
        + "dual reciprocals of the least subnormal and of 2^-1000, a "
        + "polynomial product whose partial sum passes the largest double, quotients by leading coefficients "
        + "near either end, evaluation near a triple root, and rational functions at, beside and near a pole. "
        + "The roots (compute#8, D1000008.1) are a list of [Re, Im] pairs in the method's order: zero roots, "
        + "leading coefficients at both ends, coefficients spanning the range, roots on both sides of each end "
        + "of the range, repeated and clustered roots, Wilkinson's polynomial and the cap. "
        + "Every cell is compared byte for byte on .NET and under node."

    /// The family's document as the one corpus writer renders it.
    let render () : string =
        CorpusFile.render
            { Head =
                [ "family", CorpusFile.str "numbers"
                  "description", CorpusFile.str description ]
              Items = "vectors"
              Rows = cases |> List.map caseCell }
