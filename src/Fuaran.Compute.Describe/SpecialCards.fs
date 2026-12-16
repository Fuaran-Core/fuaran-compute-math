namespace Fuaran.Compute.Describe

/// The cards of the `Special` module of `Fuaran.Compute.Elementary`: the gamma, beta and polygamma
/// families and the regularized incomplete gamma and beta functions with their inverses. Read against the
/// decisions that govern them (D81 among them, of the repository the package was cut from): each answers
/// the same bits on every host, and an argument outside the function's domain answers NaN, never a raise.
module internal SpecialCards =

    open Author

    let private pinned =
        "a result as differing between hosts: the function answers the same bits on every host"

    let private ex (vector: string) (title: string) (call: (string * float) list) (answer: float) : Worked =
        worked
            vector
            title
            call
            answer
            (sprintf "The answer every host gives, pinned by the package's law vector `%s`." vector)

    let private fn op summary answers arguments rules say examples : Authored =
        { card op summary answers with
            Arguments = arguments
            Outputs = result "The function's value." [ "value", "The function's value." ]
            Interpretation = reading rules say [ pinned ]
            Presentation = shown [ "the value" ]
            Examples = examples }

    let private shape (name: string) =
        bounded name "A shape parameter, above zero." (Some 0.0) None

    let private x = call "x" "The argument."

    let private unit (name: string) (meaning: string) =
        bounded name meaning (Some 0.0) (Some 1.0)

    let authored: Authored list =
        [ fn
              "Special.gammaLn"
              "The natural logarithm of the absolute value of the gamma function."
              "What is the logarithm of the gamma function's magnitude here?"
              [ x ]
              [ "Infinite at plus and minus infinity, at zero and at every negative integer, where the gamma function has its poles." ]
              [ "The logarithm of the magnitude of the gamma function at {x} is {result}." ]
              [ ex "gammaLn-half" "At one half" [ "x", 0.5 ] 0.5723649429247001 ]

          fn
              "Special.gamma"
              "The gamma function; at an integer from one to twenty-three, the exact factorial of one less."
              "What is the gamma function's value here?"
              [ x ]
              [ "Infinite at plus infinity and wherever the value passes the largest double."
                "At zero and the negative integers, the poles, the answer is not a number a caller can use." ]
              [ "The gamma function at {x} is {result}." ]
              [ ex "gamma-one" "At one" [ "x", 1.0 ] 1.0 ]

          fn
              "Special.digamma"
              "The digamma function, the derivative of the logarithm of the gamma function, keeping its relative accuracy at its positive root."
              "What is the digamma function's value here?"
              [ x ]
              [ "Plus infinity answers plus infinity; minus infinity, zero and every negative integer answer NaN." ]
              [ "The digamma function at {x} is {result}." ]
              [ ex "digamma-one" "At one, minus the Euler–Mascheroni constant" [ "x", 1.0 ] -0.5772156649015329 ]

          fn
              "Special.polygamma"
              "The polygamma function, the derivative of the digamma function of a given order, for an integer order from zero to one hundred and seventy."
              "What is the polygamma function of this order here?"
              [ bounded "n" "The order of the derivative: an integer, held as a number." (Some 0.0) (Some 170.0)
                x ]
              [ "Order zero is the digamma function; an order that is not an integer answers NaN." ]
              [ "The polygamma function of order {n} at {x} is {result}." ]
              [ ex "polygamma-one-is-trigamma" "Order one at one half" [ "n", 1.0; "x", 0.5 ] 4.93480220054468 ]

          fn
              "Special.trigamma"
              "The trigamma function, the polygamma function of order one."
              "What is the trigamma function's value here?"
              [ x ]
              [ "It is the polygamma function of order one, bit for bit." ]
              [ "The trigamma function at {x} is {result}." ]
              [ ex "trigamma-one" "At one, a sixth of pi squared" [ "x", 1.0 ] 1.6449340668482264 ]

          fn
              "Special.betaLn"
              "The natural logarithm of the beta function, symmetric in its arguments bit for bit."
              "What is the logarithm of the beta function here?"
              [ shape "a"; shape "b" ]
              [ "The arguments are ordered first, so swapping them answers the same bits; large arguments are combined so that no large terms cancel." ]
              [ "The logarithm of the beta function at {a} and {b} is {result}." ]
              [ ex "betaLn-halves" "At one half and one half" [ "a", 0.5; "b", 0.5 ] 1.1447298858494002 ]

          fn
              "Special.beta"
              "The beta function, symmetric in its arguments bit for bit."
              "What is the beta function's value here?"
              [ shape "a"; shape "b" ]
              [ "An argument not above zero, or not finite, answers NaN." ]
              [ "The beta function at {a} and {b} is {result}." ]
              [ ex "beta-halves" "At one half and one half, pi" [ "a", 0.5; "b", 0.5 ] 3.1415926535897936 ]

          fn
              "Special.regularizedGammaP"
              "The regularized lower incomplete gamma function, the probability that a gamma variable of the given shape and unit scale is at most the argument."
              "What fraction of the gamma function lies below this point?"
              [ shape "a"; bounded "x" "The point, at least zero." (Some 0.0) None ]
              [ "Zero at zero and one at infinity; a shape not above zero, a negative point or a series that has not settled answers NaN." ]
              [ "The lower regularized incomplete gamma function at shape {a} and point {x} is {result}." ]
              [ ex "gammaP-half-at-boundary" "Shape one half at one" [ "a", 0.5; "x", 1.0 ] 0.8427007929497149 ]

          fn
              "Special.regularizedGammaQ"
              "The regularized upper incomplete gamma function, one minus the lower, computed directly wherever it is the smaller of the two."
              "What fraction of the gamma function lies above this point?"
              [ shape "a"; bounded "x" "The point, at least zero." (Some 0.0) None ]
              [ "A small upper tail is computed, not subtracted from one, so it keeps its relative accuracy." ]
              [ "The upper regularized incomplete gamma function at shape {a} and point {x} is {result}." ]
              [ ex "gammaQ-half-at-boundary" "Shape one half at one" [ "a", 0.5; "x", 1.0 ] 0.15729920705028513 ]

          fn
              "Special.regularizedBeta"
              "The regularized incomplete beta function, the probability that a beta variable of the given shapes is at most the argument."
              "What fraction of the beta function lies below this point?"
              [ shape "a"; shape "b"; unit "x" "The point, in the unit interval." ]
              [ "Beyond the switch point the function is read as one minus its mirror, by a continued fraction." ]
              [ "The regularized incomplete beta function at shapes {a} and {b} and point {x} is {result}." ]
              [ ex
                    "beta-inc-halves"
                    "Shapes one half at three tenths"
                    [ "a", 0.5; "b", 0.5; "x", 0.3 ]
                    0.3690101195655451 ]

          fn
              "Special.inverseRegularizedBeta"
              "The point at which the regularized incomplete beta function reaches a probability: its inverse in its third argument, by a pinned start and bracketed Newton."
              "Below what point does a beta variable fall with this probability?"
              [ shape "a"; shape "b"; unit "p" "The probability." ]
              [ "The solver works on the smaller of the point and its distance from one, so a point near one keeps its accuracy." ]
              [ "A beta variable of shapes {a} and {b} falls below {result} with probability {p}." ]
              [ ex
                    "beta-inv-halves-middle"
                    "The median at shapes one half"
                    [ "a", 0.5; "b", 0.5; "p", 0.5 ]
                    0.5000000000000009 ]

          fn
              "Special.regularizedBetaComplement"
              "One minus the regularized incomplete beta function, computed rather than subtracted where it is small."
              "What fraction of the beta function lies above this point?"
              [ shape "a"; shape "b"; unit "x" "The point, in the unit interval." ]
              [ "The distance from one is taken in full, not as the double nearest it, so a small upper tail keeps its relative accuracy." ]
              [ "The upper regularized incomplete beta function at shapes {a} and {b} and point {x} is {result}." ]
              [ ex
                    "beta-comp-uniform"
                    "Uniform shapes at three tenths"
                    [ "a", 1.0; "b", 1.0; "x", 0.3 ]
                    0.7000000000000001 ]

          fn
              "Special.inverseRegularizedBetaComplement"
              "The point at which one minus the regularized incomplete beta function reaches a probability, the upper probability held exactly."
              "Above what point does a beta variable fall with this probability?"
              [ shape "a"; shape "b"; unit "q" "The upper probability." ]
              [ "A small upper probability is read as it is, not as one minus a probability rounded near one." ]
              [ "A beta variable of shapes {a} and {b} falls above {result} with probability {q}." ]
              [ ex "beta-inv-comp-uniform" "Uniform shapes at three tenths" [ "a", 1.0; "b", 1.0; "q", 0.3 ] 0.7 ] ]
