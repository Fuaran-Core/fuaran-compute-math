namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Numbers` (compute#7, `D1000007.1`), one per row of
/// `NumbersOperations.exactness`. Every operation is pinned: each is `+ − × ÷`, the correctly rounded square
/// root and the pinned exponential, logarithm, sine, cosine and arc tangent, in one stated order, so a result is
/// the same bits on every host. A complex number, a dual number, a polynomial and a rational function are
/// values of the host program, which a call cannot carry (`D1000001.1` item 4), so the host supplies each; a
/// real point is a call argument. Every card states the package's conventions once, and every limit plainly:
/// where an answer is the double nearest a value below the least normal double, where it is infinity, and
/// where it is refused. The answers are pairs and lists, so the cards carry no worked example: the law vectors
/// hold the answers.
module internal NumbersCards =

    open Author

    let private pinned =
        "a result as differing between hosts: every operation is formed in a stated order, the same bits on every host"

    let private conventions =
        [ "a complex number is its real and imaginary parts, a dual number its value and its derivative"
          "a polynomial's coefficients are listed lowest power first, the constant term first, with no trailing zero; the zero polynomial has none"
          "a rational function is a numerator and a denominator polynomial, never reduced" ]

    let private notFinite =
        refusal
            "NotFinite"
            "every part of every operand is finite"
            "repair the part the refusal names: its argument and its index (0 the real part or value, 1 the imaginary part or derivative, or the coefficient's power)"

    let private zeroDivisor =
        refusal
            "ZeroDivisor"
            "the divisor is not zero"
            "a quotient by zero has no value; supply a divisor with a non-zero part"

    let private quotientOverflow =
        refusal
            "QuotientOverflow"
            "every part of the answer lies within the range of the doubles"
            "the true answer's part, named by its index, is beyond the largest double; rescale the operands"

    let private outsideDomain =
        refusal
            "OutsideDomain"
            "the value lies in the function's domain"
            "the real logarithm needs a value above zero and the real root one not below zero; use the complex function for the rest"

    let private noDerivative =
        refusal
            "NoDerivative"
            "the function has a finite derivative at the value"
            "the square root's derivative at zero is infinite; move the value off zero"

    let private coefficientOverflow =
        refusal
            "CoefficientOverflow"
            "every coefficient of the answer lies within the range of the doubles"
            "the true coefficient named by its part and power is beyond the largest double; rescale the operands"

    let private coefficientUnderflow =
        refusal
            "CoefficientUnderflow"
            "no coefficient of the answer is rounded below the least normal double"
            "the coefficient named by its part and power would be rounded away in the subnormals; rescale the operands"

    let private zeroPolynomialDivisor =
        refusal
            "ZeroPolynomialDivisor"
            "the divisor, or the denominator, is not the zero polynomial"
            "a quotient by the zero polynomial has no value; supply a non-zero divisor"

    let private atPole =
        refusal
            "AtPole"
            "the denominator at the point is certainly not zero"
            "the denominator's computed value lies within its error bound of zero, both named; the point is a pole or too close to one to tell"

    let private zeroPolynomial =
        refusal
            "ZeroPolynomial"
            "the polynomial is not the zero polynomial"
            "every number is a root of the zero polynomial, so there is no list to answer; supply a polynomial with a non-zero coefficient"

    let private rootOverflow =
        refusal
            "RootOverflow"
            "every part of every root lies within the range of the doubles"
            "the root at the named position has a part beyond the largest double, formed with no intermediate leaving the range; rescale the variable (substitute x = 2^k y) and divide the roots by 2^k"

    let private rootsResult =
        result
            "The roots: one row for each, every root with its multiplicity, in the method's own order, which is pinned."
            [ "re", "The real part."; "im", "The imaginary part: zero for a real root." ]

    let private rootsRules =
        [ "The order: first a +0 for each exact zero coefficient at the lowest powers, taken out exactly before the matrix is formed (only an exact zero coefficient makes a zero root; a tiny non-zero constant term makes a tiny non-zero root); then the eigenvalues of the companion matrix of what is left, in the eigenvalue method's own order, not a sorted one. So the exact zero roots are the first positions, as many as the zero coefficients at the lowest powers; a +0 at a later position is not an exact zero root (see the accuracy rule)."
          "A complex root is one of a conjugate pair at adjacent positions: the one with the positive imaginary part first, then its conjugate, with the same real part and the negated imaginary part bit for bit. A real root has an imaginary part of +0, and no part is a negative zero."
          "The roots are the eigenvalues of the companion matrix by Eigenvalues.ofMatrix's method, the one eigenvalue iteration of these packages. The matrix holds the negated coefficients divided by the leading one down its first column, the highest power's at the top, with ones above the diagonal: wherever the roots are spread it is graded from large to small down its diagonal, and the iteration finds the small roots at the bottom, where their digits survive. Each quotient of a coefficient by the leading one is rounded once to 53 digits and kept with an exponent of its own, so no entry is rounded to an infinity, a subnormal or a zero, whatever the sizes of the coefficients: a tiny or a huge leading coefficient is answered wherever the roots themselves are doubles. Degrees one and two are the companion matrix of order one and two, which the method answers with no iteration."
          "Each root is an exact root of a polynomial whose coefficients, divided by the leading one, are within a small multiple of n²·2⁻⁵³ times the square of the largest such quotient (at least one) of the given ones (n the degree): the method is backward stable. That bounds the rebuilt polynomial, not each root: a root's error is that backward error times its condition."
          "Accuracy, and its limits. A simple root well apart from the others, and of a size near the largest roots', keeps nearly all its digits. A root of multiplicity m is found only to about the m-th root of 2⁻⁵³ of its size: about eight digits for a double root, five for a triple and three for a root of multiplicity five (measured: 1.0·10⁻³ of its size), whose copies come out as m different values spread round the true root; roots closer together than that share the loss. Wilkinson's polynomial of degree 20, whose roots 1 to 20 are famously sensitive to its coefficients, is answered within 2.6·10⁻³ of each root's size of the true roots of its coefficients as stored. A root much smaller than the largest may be answered wrongly: as +0, or as a non-zero real or complex number of either sign. Its error is bounded by the matrix's scale, not by the root's own size, so it can be many times the root itself, and neither the sign of such a root nor whether it is real can be trusted (a pair of real roots can come out complex, and a complex pair real). Measured over 2,000 drawn polynomials of degree 2 to 12 with real roots between 10⁻²⁰ and 10²⁰ in size: per root, the median error was 7.4·10⁻¹⁶ of its size and one root in ten was worse than 1.2·10⁻¹⁰; 115 of 13,991 roots (0.8%), in 55 of the polynomials (2.75%), were lost, an error of at least half the root's size and up to 12.6 times it: 45 came out complex, 29 real with the wrong sign and 41 real with the right sign but far off; every lost root was more than 10²¹ times smaller than its polynomial's largest root. To check a root r: evaluate the polynomial and its derivative there with Polynomial.evaluateComplex; for a simple root the quotient p(r)/p′(r) is about its error, and one as large as the root means it was not found (where p(r) is beyond the largest double the check reads infinity and says nothing). In a pair, a small root beside one larger by more than about 2¹⁰⁷⁶ is answered +0. So a +0 after the exact zero roots is a root below half the least subnormal, or a small root lost beside much larger ones; the two cannot be told apart from the answer."
          "The method runs in 53-digit arithmetic with an unbounded exponent, so no step overflows, underflows or rounds a coefficient away. Each part of each root is rounded to a double once, at the end: a root below the least normal double keeps its absolute accuracy, not its relative accuracy, and a part below half the least subnormal is answered +0."
          "A constant that is not zero has no roots and answers an empty list." ]

    let private subnormals =
        "an answer below the least normal double is rounded once onto the subnormal grid, so it keeps its absolute accuracy, not its relative accuracy"

    let private op operation summary answers arguments refusals outputs rules say neverSay : Authored =
        let c = card operation summary answers

        { c with
            Meaning = { c.Meaning with Assumes = conventions }
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say (pinned :: neverSay)
            Presentation = shown [ "the answer" ] }

    let private a what = host "a" ("the first " + what)
    let private b what = host "b" ("the second " + what)
    let private z = host "z" "the complex number"
    let private dual = host "a" "the dual number: a value and its derivative"
    let private p = host "p" "the polynomial"
    let private r = host "r" "the rational function"

    let private complexResult meaning =
        result meaning [ "re", "The real part."; "im", "The imaginary part." ]

    let private dualResult meaning =
        result meaning [ "value", "The value."; "derivative", "The derivative." ]

    let private polynomialResult meaning =
        result meaning [ "coefficients", "The coefficients, lowest power first." ]

    let private rationalResult meaning =
        result
            meaning
            [ "numerator", "The numerator's coefficients, lowest power first."
              "denominator", "The denominator's coefficients, lowest power first." ]

    let private scalarResult meaning column = result meaning [ column, meaning ]

    let private complexCards: Authored list =
        [ op
              "Complex.add"
              "The sum of two complex numbers, part by part: one rounded sum each."
              "What is the sum of these two complex numbers?"
              [ a "complex number"; b "complex number" ]
              []
              (complexResult "The sum.")
              [ "A part beyond the largest double is infinity, as IEEE 754 answers." ]
              [ "The sum is {result}." ]
              []

          op
              "Complex.sub"
              "The difference of two complex numbers, part by part: one rounded difference each."
              "What is this complex number minus that one?"
              [ a "complex number"; b "complex number" ]
              []
              (complexResult "The difference.")
              [ "A part beyond the largest double is infinity, as IEEE 754 answers." ]
              [ "The difference is {result}." ]
              []

          op
              "Complex.multiply"
              "The product of two complex numbers, each part a difference or sum of two products formed exactly and summed as if in twice the precision."
              "What is the product of these two complex numbers?"
              [ a "complex number"; b "complex number" ]
              []
              (complexResult "The product.")
              [ "Each part is within two units in the last place of its own true value, even where its products cancel."
                "A part is infinity only where its true value is beyond the largest double, never because a product overflowed."
                subnormals
                "An operand with an infinite or NaN part is multiplied by the plain formula, as IEEE 754 answers it." ]
              [ "The product is {result}." ]
              []

          op
              "Complex.divide"
              "The quotient of two complex numbers, formed over values with exponents of their own so no intermediate overflows, underflows or is rounded away."
              "What is this complex number divided by that one?"
              [ a "complex number"; b "complex number" ]
              [ notFinite; zeroDivisor; quotientOverflow ]
              (complexResult "The quotient.")
              [ "Each part is the true quotient's part rounded once, within a few units in the last place of the quotient's larger part, at every pair of finite operands, the least subnormal and the largest double included."
                subnormals
                "A part beyond the largest double is refused, naming the part, never answered infinity." ]
              [ "The quotient is {result}." ]
              [ "that a part is zero because the plain formula's squares underflowed: no part is rounded away before the last step" ]

          op
              "Complex.conjugate"
              "The complex conjugate: the imaginary part negated, exactly."
              "What is the conjugate of this complex number?"
              [ z ]
              []
              (complexResult "The conjugate.")
              []
              [ "The conjugate is {result}." ]
              []

          op
              "Complex.modulus"
              "The modulus, the square root of the sum of the parts' squares, formed over values with exponents of their own so no square overflows or underflows."
              "How large is this complex number?"
              [ z ]
              []
              (scalarResult "The modulus." "modulus")
              [ "The modulus is within one unit in the last place of its true value at every finite operand."
                "It is infinity where its true value is beyond the largest double, or where either part is infinite (even if the other is NaN); NaN where a part is NaN and neither is infinite."
                subnormals ]
              [ "The modulus is {result}." ]
              []

          op
              "Complex.argument"
              "The argument, the angle from the positive real axis, in the interval from minus pi to pi: the pinned two-argument arc tangent of the imaginary over the real part."
              "What is the angle of this complex number?"
              [ z ]
              []
              (scalarResult "The argument, in radians." "argument")
              [ "On the negative real axis the sign of the imaginary part's zero chooses pi or minus pi."
                "At zero the answer is the signed zero or pi the two-argument arc tangent's table states." ]
              [ "The argument is {result} radians." ]
              []

          op
              "Complex.exp"
              "The complex exponential: e to the real part, times the cosine and the sine of the imaginary part, the real factor kept with an exponent of its own."
              "What is e raised to this complex number?"
              [ z ]
              []
              (complexResult "The exponential.")
              [ "A part is infinity only where its true value is beyond the largest double; e to a real part above 709 is not by itself an overflow, and no part is answered from e to the real part alone until a real part of 1456, beyond which no sine or cosine of a double brings it back."
                subnormals
                "A part with an infinite or NaN operand answers NaN in both parts." ]
              [ "The exponential is {result}." ]
              []

          op
              "Complex.log"
              "The principal complex logarithm: the logarithm of the modulus and the argument, the branch cut along the negative real axis."
              "What is the natural logarithm of this complex number?"
              [ z ]
              []
              (complexResult "The logarithm.")
              [ "The real part keeps its relative accuracy where the modulus is near one: the squared modulus minus one is four exact terms summed without error and rounded once, not a squared modulus rounded to one."
                "On the cut the sign of the imaginary part's zero chooses pi or minus pi as the imaginary part."
                "At zero the real part is minus infinity; an infinite or NaN operand answers NaN in both parts." ]
              [ "The logarithm is {result}." ]
              []

          op
              "Complex.sqrt"
              "The principal square root: the real part not negative, the branch cut along the negative real axis, by Kahan's formula over values with exponents of their own."
              "What is the square root of this complex number?"
              [ z ]
              []
              (complexResult "The square root.")
              [ "The root is answered at every finite operand, the largest and the least subnormal included, with no intermediate overflow or underflow."
                "On the cut the sign of the imaginary part's zero chooses the sign of the imaginary part."
                "The root of zero is zero with the imaginary part's sign; an infinite or NaN operand answers NaN in both parts." ]
              [ "The square root is {result}." ]
              [] ]

    let private dualCards: Authored list =
        [ op
              "Dual.add"
              "The sum of two dual numbers: the values summed and the derivatives summed."
              "What is the sum, and its derivative?"
              [ a "dual number"; b "dual number" ]
              []
              (dualResult "The sum.")
              [ "A part beyond the largest double is infinity, as IEEE 754 answers." ]
              [ "The sum is {result}." ]
              []

          op
              "Dual.sub"
              "The difference of two dual numbers: the values and the derivatives subtracted."
              "What is the difference, and its derivative?"
              [ a "dual number"; b "dual number" ]
              []
              (dualResult "The difference.")
              [ "A part beyond the largest double is infinity, as IEEE 754 answers." ]
              [ "The difference is {result}." ]
              []

          op
              "Dual.multiply"
              "The product of two dual numbers by the product rule, the derivative a sum of two products formed exactly and summed as if in twice the precision."
              "What is the product, and its derivative?"
              [ a "dual number"; b "dual number" ]
              []
              (dualResult "The product.")
              [ "The derivative is within two units in the last place of its true value, and infinity only where that is beyond the largest double." ]
              [ "The product is {result}." ]
              []

          op
              "Dual.divide"
              "The quotient of two dual numbers by the quotient rule, formed over values with exponents of their own so neither the value's square nor any product overflows or underflows."
              "What is the quotient, and its derivative?"
              [ a "dual number"; b "dual number" ]
              [ notFinite; zeroDivisor; quotientOverflow ]
              (dualResult "The quotient.")
              [ "The value is the true quotient rounded once; the derivative is within three units in the last place of its true value."
                subnormals
                "A part beyond the largest double is refused, naming it: index 0 the value, 1 the derivative." ]
              [ "The quotient is {result}." ]
              [ "that a derivative is zero or infinite because the divisor's square left the range: it never does" ]

          op
              "Dual.exp"
              "The exponential of a dual number: e to the value, and the derivative times e to the value formed with an exponent of its own."
              "What is e raised to this value, and its derivative?"
              [ dual ]
              []
              (dualResult "The exponential.")
              [ "The derivative is infinity only where its true value is beyond the largest double, and is formed from e to the value before rounding, so a value whose exponential is subnormal still gives a normal derivative its full precision; it is answered from e to the value alone only beyond a value of 1456, where no finite derivative brings it back."
                subnormals
                "A NaN operand answers NaN." ]
              [ "The exponential is {result}." ]
              []

          op
              "Dual.ln"
              "The natural logarithm of a dual number: the pinned logarithm of the value, and the derivative over the value."
              "What is the logarithm of this value, and its derivative?"
              [ dual ]
              [ notFinite; outsideDomain; quotientOverflow ]
              (dualResult "The logarithm.")
              [ "The derivative is the true quotient rounded once; one beyond the largest double is refused, never answered infinity."
                subnormals ]
              [ "The logarithm is {result}." ]
              []

          op
              "Dual.sqrt"
              "The square root of a dual number: the root of the value, and the derivative over twice the root."
              "What is the square root of this value, and its derivative?"
              [ dual ]
              [ notFinite; outsideDomain; noDerivative; quotientOverflow ]
              (dualResult "The square root.")
              [ "The derivative is within two units in the last place of its true value, a quotient by the correctly rounded root; one beyond the largest double is refused."
                subnormals
                "A value of zero is refused NoDerivative: the derivative there is infinite." ]
              [ "The square root is {result}." ]
              []

          op
              "Dual.sin"
              "The sine of a dual number: the pinned sine of the value, and the derivative times its cosine."
              "What is the sine of this value, and its derivative?"
              [ dual ]
              []
              (dualResult "The sine.")
              [ "A NaN or infinite value answers NaN." ]
              [ "The sine is {result}." ]
              []

          op
              "Dual.cos"
              "The cosine of a dual number: the pinned cosine of the value, and minus the derivative times its sine."
              "What is the cosine of this value, and its derivative?"
              [ dual ]
              []
              (dualResult "The cosine.")
              [ "A NaN or infinite value answers NaN." ]
              [ "The cosine is {result}." ]
              []

          op
              "Dual.atan"
              "The arc tangent of a dual number: the pinned arc tangent of the value, and the derivative over one plus the value's square, formed with an exponent of its own."
              "What is the arc tangent of this value, and its derivative?"
              [ dual ]
              []
              (dualResult "The arc tangent.")
              [ "The derivative is within two units in the last place of its true value, even where the value's square is beyond the largest double."
                subnormals
                "An infinite value answers its limit, plus or minus pi over two, with a zero derivative." ]
              [ "The arc tangent is {result}." ]
              [] ]

    let private polynomialCards: Authored list =
        [ op
              "Polynomial.ofCoefficients"
              "A polynomial from its coefficients, lowest power first; trailing zeros are dropped, so the zero polynomial has no coefficient."
              "What polynomial has these coefficients?"
              [ host "coefficients" "the coefficients, lowest power first" ]
              [ notFinite ]
              (polynomialResult "The polynomial.")
              [ "A negative zero coefficient is stored as zero." ]
              [ "The polynomial is {result}." ]
              []

          op
              "Polynomial.coefficients"
              "A polynomial's coefficients, lowest power first, with no trailing zero."
              "What are this polynomial's coefficients?"
              [ p ]
              []
              (polynomialResult "The coefficients.")
              []
              [ "The coefficients are {result}." ]
              []

          op
              "Polynomial.degree"
              "A polynomial's degree: the highest power with a non-zero coefficient, minus one for the zero polynomial."
              "What is this polynomial's degree?"
              [ p ]
              []
              (scalarResult "The degree." "degree")
              []
              [ "The degree is {result}." ]
              []

          op
              "Polynomial.add"
              "The sum of two polynomials, power by power, trailing zeros dropped."
              "What is the sum of these two polynomials?"
              [ a "polynomial"; b "polynomial" ]
              [ coefficientOverflow ]
              (polynomialResult "The sum.")
              [ "A coefficient beyond the largest double is refused, naming its power."
                subnormals ]
              [ "The sum is {result}." ]
              []

          op
              "Polynomial.sub"
              "The difference of two polynomials, power by power, trailing zeros dropped."
              "What is this polynomial minus that one?"
              [ a "polynomial"; b "polynomial" ]
              [ coefficientOverflow ]
              (polynomialResult "The difference.")
              [ "A coefficient beyond the largest double is refused, naming its power."
                subnormals ]
              [ "The difference is {result}." ]
              []

          op
              "Polynomial.multiply"
              "The product of two polynomials: the one convolution of their coefficients, as Signal.convolve forms it, at an exact power-of-two scale so no partial sum overflows."
              "What is the product of these two polynomials?"
              [ a "polynomial"; b "polynomial" ]
              [ coefficientOverflow; coefficientUnderflow ]
              (polynomialResult "The product.")
              [ "Each coefficient is the convolution's sum in index order, bit for bit the same as Signal.convolve's where nothing is scaled."
                "A coefficient beyond the largest double is refused, naming its power."
                "Where a product of two non-zero coefficients would fall below the least normal double at the scale the sum needs, the product is refused CoefficientUnderflow, naming the power, even if the coefficient's sum would be larger: no term is rounded away." ]
              [ "The product is {result}." ]
              []

          op
              "Polynomial.divide"
              "Division with remainder: the quotient and the remainder of lower degree than the divisor, by synthetic division over values with exponents of their own."
              "What are the quotient and the remainder of this polynomial divided by that one?"
              [ a "polynomial: the dividend"; b "polynomial: the divisor" ]
              [ zeroPolynomialDivisor; coefficientOverflow; coefficientUnderflow ]
              (result
                  "The quotient and the remainder."
                  [ "quotient", "The quotient's coefficients, lowest power first."
                    "remainder", "The remainder's coefficients, lowest power first." ])
              [ "No step overflows or underflows, whatever the divisor's leading coefficient: each coefficient is rounded once from its wide value."
                "A coefficient beyond the largest double is refused CoefficientOverflow; one that would be rounded inexactly below the least normal double is refused CoefficientUnderflow; each names the part and the power."
                "The remainder's coefficients carry the rounding of the steps that formed them; a remainder that should be zero may be a few units in the last place of the dividend's coefficients." ]
              [ "The quotient and the remainder are {result}." ]
              [ "that a small non-zero remainder proves the divisor is not a factor" ]

          op
              "Polynomial.derivative"
              "The derivative of a polynomial: each coefficient times its power, the constant term dropped."
              "What is the derivative of this polynomial?"
              [ p ]
              [ coefficientOverflow ]
              (polynomialResult "The derivative.")
              [ "A coefficient beyond the largest double is refused, naming its power." ]
              [ "The derivative is {result}." ]
              []

          op
              "Polynomial.evaluate"
              "The polynomial's value at a real point, by compensated Horner's rule over values with exponents of their own: as accurate as Horner's rule in twice the precision."
              "What is this polynomial's value at this point?"
              [ p; call "x" "The point." ]
              []
              (scalarResult "The value." "value")
              [ "The value is within a unit in the last place of the true value plus the squared-precision term (8(n+1)u)² Σ|cₖ||x|ᵏ, so near a multiple root it keeps digits plain Horner loses."
                "A value beyond the largest double is infinity; one below the least normal double is the nearest double, rounded once."
                "At an infinite or NaN point the plain rule answers, as IEEE 754 does." ]
              [ "The value at {x} is {result}." ]
              []

          op
              "Polynomial.evaluateComplex"
              "The polynomial's value at a complex point, by compensated complex Horner's rule over values with exponents of their own."
              "What is this polynomial's value at this complex point?"
              [ p; host "z" "the complex point" ]
              []
              (complexResult "The value.")
              [ "Each part is within a few units in the last place of the value's larger part plus the squared-precision term (16(n+1)u)² Σ|cₖ||z|ᵏ."
                "At a point on the real axis the real part is the real evaluation's, bit for bit."
                "A part beyond the largest double is infinity; an infinite or NaN point answers NaN in both parts." ]
              [ "The value is {result}." ]
              []

          // compute#8 (D1000008.1): the roots, from the companion matrix.
          op
              "Polynomial.roots"
              "The roots of a polynomial with real coefficients, real and complex, each with its multiplicity: the exact zero roots first, then the eigenvalues of the companion matrix by Eigenvalues.ofMatrix's method (an exact balancing by powers of two, the reduction to Hessenberg form and the implicit double-shift QR iteration), for at most 30 times the degree (300 at least) iterations between one root splitting off and the next."
              "What are the roots of this polynomial: the zeros or poles of a transfer function, the characteristic roots of a recurrence, whether an autoregressive model is stable?"
              [ p ]
              [ zeroPolynomial
                refusal
                    "NotConverged"
                    "a root splits off within the cap of iterations"
                    "the iteration did not converge on this polynomial: call Polynomial.rootsWithin with a larger cap; the refusal names every iteration run. It is the method's own failure, never a value that left the double range"
                rootOverflow ]
              rootsResult
              rootsRules
              [ "The roots of the polynomial are {result}." ]
              [ "that two roots printed with different bits are different roots: a multiple root comes out as a cluster"
                "that every digit of a root is correct: a root is as accurate as its condition allows" ]

          op
              "Polynomial.rootsWithin"
              "The roots of a polynomial with real coefficients by the method of Polynomial.roots, with the caller's cap on the QR iterations run between one root splitting off and the next, in place of 30 times the degree."
              "What are the roots of this polynomial, if the iteration is allowed this many steps for each?"
              [ call "cap" "The most iterations between one root splitting off and the next; zero or less runs none."
                p ]
              [ zeroPolynomial
                refusal
                    "NotConverged"
                    "a root splits off within the cap of iterations"
                    "raise the cap; the refusal names every iteration run, which is zero when the cap allowed none"
                rootOverflow ]
              rootsResult
              ("A polynomial whose companion matrix needs no iteration (of degree two or less once its zero roots are taken out) is answered at any cap."
               :: rootsRules)
              [ "The roots of the polynomial are {result}." ]
              [ "that two roots printed with different bits are different roots: a multiple root comes out as a cluster"
                "that every digit of a root is correct: a root is as accurate as its condition allows" ] ]

    let private rationalCards: Authored list =
        [ op
              "RationalFunction.ofPolynomials"
              "A rational function from a numerator and a denominator, kept as given: no common factor is cancelled."
              "What rational function has this numerator and denominator?"
              [ host "numerator" "the numerator polynomial"
                host "denominator" "the denominator polynomial" ]
              [ zeroPolynomialDivisor ]
              (rationalResult "The rational function.")
              [ "A common factor is kept: cancelling one in floating point needs a tolerance, and would hide a pole." ]
              [ "The rational function is {result}." ]
              [ "that the function is in lowest terms" ]

          op
              "RationalFunction.numerator"
              "A rational function's numerator polynomial."
              "What is this rational function's numerator?"
              [ r ]
              []
              (polynomialResult "The numerator.")
              []
              [ "The numerator is {result}." ]
              []

          op
              "RationalFunction.denominator"
              "A rational function's denominator polynomial."
              "What is this rational function's denominator?"
              [ r ]
              []
              (polynomialResult "The denominator.")
              []
              [ "The denominator is {result}." ]
              []

          op
              "RationalFunction.add"
              "The sum of two rational functions over the product of their denominators, no common factor cancelled."
              "What is the sum of these two rational functions?"
              [ a "rational function"; b "rational function" ]
              [ coefficientOverflow; coefficientUnderflow ]
              (rationalResult "The sum.")
              [ "The polynomial products and sum refuse as Polynomial.multiply and Polynomial.add do, naming the part." ]
              [ "The sum is {result}." ]
              [ "that the sum is in lowest terms" ]

          op
              "RationalFunction.sub"
              "The difference of two rational functions over the product of their denominators, no common factor cancelled."
              "What is this rational function minus that one?"
              [ a "rational function"; b "rational function" ]
              [ coefficientOverflow; coefficientUnderflow ]
              (rationalResult "The difference.")
              [ "The polynomial products and difference refuse as Polynomial.multiply and Polynomial.sub do, naming the part." ]
              [ "The difference is {result}." ]
              [ "that the difference is in lowest terms" ]

          op
              "RationalFunction.multiply"
              "The product of two rational functions: numerators multiplied and denominators multiplied, no common factor cancelled."
              "What is the product of these two rational functions?"
              [ a "rational function"; b "rational function" ]
              [ coefficientOverflow; coefficientUnderflow ]
              (rationalResult "The product.")
              [ "The polynomial products refuse as Polynomial.multiply does, naming the part." ]
              [ "The product is {result}." ]
              [ "that the product is in lowest terms" ]

          op
              "RationalFunction.divide"
              "The quotient of two rational functions: the first times the second inverted, no common factor cancelled."
              "What is this rational function divided by that one?"
              [ a "rational function"; b "rational function" ]
              [ zeroPolynomialDivisor; coefficientOverflow; coefficientUnderflow ]
              (rationalResult "The quotient.")
              [ "A divisor whose numerator is the zero polynomial is refused; the polynomial products refuse as Polynomial.multiply does." ]
              [ "The quotient is {result}." ]
              [ "that the quotient is in lowest terms" ]

          op
              "RationalFunction.evaluate"
              "The value at a real point: the numerator's and the denominator's compensated values divided over values with exponents of their own."
              "What is this rational function's value at this point?"
              [ r; call "x" "The point." ]
              [ notFinite; atPole; quotientOverflow ]
              (scalarResult "The value." "value")
              [ "Where the denominator's computed value is within its stated error bound of zero the point is refused AtPole, naming both: a true zero always is, so no quotient by a rounded zero is answered."
                "Beside a pole the value is answered as accurately as the denominator's compensated value allows."
                "A value beyond the largest double is refused QuotientOverflow; one below the least normal double is the nearest double, rounded once." ]
              [ "The value at {x} is {result}." ]
              [ "that a refused point is exactly a pole: it is a pole or too close to one to tell" ]

          op
              "RationalFunction.evaluateComplex"
              "The value at a complex point: the numerator's and the denominator's compensated complex values divided over values with exponents of their own."
              "What is this rational function's value at this complex point?"
              [ r; host "z" "the complex point" ]
              [ notFinite; atPole; quotientOverflow ]
              (complexResult "The value.")
              [ "Where both parts of the denominator's computed value are within its stated error bound of zero the point is refused AtPole, naming the larger part and the bound."
                "A part beyond the largest double is refused QuotientOverflow, naming the part." ]
              [ "The value is {result}." ]
              [ "that a refused point is exactly a pole: it is a pole or too close to one to tell" ] ]

    let authored: Authored list =
        complexCards @ dualCards @ polynomialCards @ rationalCards
