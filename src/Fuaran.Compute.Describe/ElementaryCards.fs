namespace Fuaran.Compute.Describe

/// The cards of the `Elementary` and `Rng` modules of `Fuaran.Compute.Elementary`, one per row of
/// `ElementaryOperations.exactness` (the `Special` module's are in `SpecialCards`). Read against the
/// decisions that govern the package (D43, D58 and D84 of the repository it was cut from): every function
/// answers its special-value table first, then a pinned routine that answers the same bits on every host.
module internal ElementaryCards =

    open Author

    let private value (meaning: string) =
        result "The answer." [ "value", meaning ]

    let private special =
        result
            "The table's verdict."
            [ "verdict",
              "NaN, Value (an answer the table fixes), Undefined (outside the reals) or Compute (the routine answers)."
              "value", "The fixed answer, when the verdict is Value." ]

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
            Outputs = value "The function's value."
            Interpretation = reading rules say [ pinned ]
            Presentation = shown [ "the value" ]
            Examples = examples }

    let private table op summary arguments rules : Authored =
        { card op summary "Does the special-value table fix this answer, or does the routine compute it?" with
            Arguments = arguments
            Outputs = special
            Interpretation =
                reading
                    rules
                    [ "The table's verdict for these arguments is in {result}." ]
                    [ "that a Compute verdict is an answer" ]
            Presentation = shown [ "the verdict" ] }

    let private x = call "x" "The argument."

    let authored: Authored list =
        [ table
              "Elementary.expTable"
              "The special-value table of the exponential: the answers fixed before the routine runs."
              [ x ]
              [ "A NaN propagates; above the natural logarithm of the largest double the answer is infinite, and below the natural logarithm of half the smallest subnormal it is zero." ]

          table
              "Elementary.lnTable"
              "The special-value table of the natural and common logarithms: the answers fixed before the routine runs."
              [ x ]
              [ "A NaN propagates; zero and below are outside the reals; one is exactly zero; infinity is infinity." ]

          table
              "Elementary.powTable"
              "The special-value table of the power function: the answers fixed before the routine runs."
              [ call "x" "The base."; call "y" "The exponent." ]
              [ "A NaN operand propagates, a base of one and a zero exponent included."
                "A zero exponent and a base of one answer one, as does a base of minus one under an infinite exponent."
                "A zero base under a negative exponent, and a finite negative base under a finite non-integer exponent, are outside the reals." ]

          fn
              "Elementary.exp"
              "The exponential function, within one unit in the last place of the true value, the same bits on every host."
              "What is e raised to this power?"
              [ x ]
              [ "The special-value table answers first: a NaN is NaN, an overflow is infinite and an underflow is zero." ]
              [ "e raised to {x} is {result}." ]
              [ ex "exp-one" "e itself" [ "x", 1.0 ] 2.7182818284590455 ]

          fn
              "Elementary.ln"
              "The natural logarithm, within one unit in the last place of the true value, the same bits on every host."
              "What is the natural logarithm of this number?"
              [ x ]
              [ "Zero and below answer NaN: the table reads them as outside the reals." ]
              [ "The natural logarithm of {x} is {result}." ]
              [ ex "ln-two" "The natural logarithm of two" [ "x", 2.0 ] 0.6931471805599453 ]

          fn
              "Elementary.log10"
              "The common (base ten) logarithm, the same bits on every host."
              "What is the base-ten logarithm of this number?"
              [ x ]
              [ "The same special-value table as the natural logarithm: zero and below answer NaN." ]
              [ "The common logarithm of {x} is {result}." ]
              [ ex "log10-two" "The common logarithm of two" [ "x", 2.0 ] 0.3010299956639812 ]

          fn
              "Elementary.pow"
              "Raises a number to a real power, the same bits on every host: the special-value table, IEEE 754's rules for infinite and zero operands, the exact cases of the exponents one, minus one, two and one half, and otherwise the exponential of the exponent times the logarithm, the product carried in double-double."
              "What is this number raised to this power?"
              [ call "x" "The base."; call "y" "The exponent." ]
              [ "A negative base under an integer exponent takes the sign of the exponent's parity; under a non-integer exponent it is outside the reals and answers NaN." ]
              [ "{x} raised to the power {y} is {result}." ]
              [ ex "pow-root-shortcut" "The square root of two as a power" [ "x", 2.0; "y", 0.5 ] 1.4142135623730951 ]

          fn
              "Elementary.erfc"
              "The complementary error function, one minus the error function, the same bits on every host."
              "What is the complementary error function at this point?"
              [ x ]
              [ "A NaN is NaN; at plus infinity the answer is zero and at minus infinity two." ]
              [ "The complementary error function at {x} is {result}." ]
              []

          fn
              "Elementary.normalCdf"
              "The standard normal distribution function, the probability that a standard normal variable is at most the argument, the same bits on every host."
              "What is the probability that a standard normal variable is at most this value?"
              [ x ]
              [ "Below minus forty the answer is zero and above forty it is one."
                "The tail does not amplify the rounding of the argument: its rounding error is folded back." ]
              [ "The probability that a standard normal variable is at most {x} is {result}." ]
              []

          fn
              "Elementary.normalDensity"
              "The standard normal density, the same bits on every host."
              "What is the standard normal density at this point?"
              [ x ]
              [ "Beyond forty in either direction the density is zero." ]
              [ "The standard normal density at {x} is {result}." ]
              []

          fn
              "Elementary.normalQuantile"
              "The standard normal quantile, the inverse of the normal distribution function, by Wichura's algorithm AS 241 with its published coefficients, the same bits on every host."
              "Below what value does a standard normal variable fall with this probability?"
              [ bounded "p" "The probability." (Some 0.0) (Some 1.0) ]
              [ "At zero the answer is minus infinity and at one plus infinity; outside the unit interval it is NaN." ]
              [ "A standard normal variable falls below {result} with probability {p}." ]
              []

          table
              "Elementary.sinTable"
              "The special-value table of the sine: the answers fixed before the routine runs."
              [ x ]
              [ "A NaN propagates; an infinity is outside the reals; a zero answers itself, its sign kept." ]

          table
              "Elementary.cosTable"
              "The special-value table of the cosine: the answers fixed before the routine runs."
              [ x ]
              [ "A NaN propagates; an infinity is outside the reals; everything else, a zero included, the routine answers." ]

          table
              "Elementary.atanTable"
              "The special-value table of the arc tangent: the answers fixed before the routine runs."
              [ x ]
              [ "A NaN propagates; a zero answers itself, its sign kept; an infinity answers a quarter turn of its sign." ]

          table
              "Elementary.atan2Table"
              "The special-value table of the two-argument arc tangent, IEEE 754's in full: the answers fixed before the routine runs."
              [ call "y" "The ordinate."; call "x" "The abscissa." ]
              [ "Every answer takes the sign of the ordinate, a zero's included; a NaN operand propagates."
                "A zero ordinate answers zero against a positive abscissa and a half turn against a negative one; a zero abscissa under a non-zero ordinate answers a quarter turn." ]

          fn
              "Elementary.sin"
              "The sine of an angle in radians, below one unit in the last place of the true value at every finite argument, the same bits on every host."
              "What is the sine of this angle?"
              [ call "x" "The angle, in radians." ]
              [ "The argument is reduced by its nearest multiple of a quarter turn, exactly, so a large argument is answered as accurately as a small one."
                "A NaN or an infinity answers NaN." ]
              [ "The sine of {x} radians is {result}." ]
              [ ex "sin-half" "The sine of one half" [ "x", 0.5 ] 0.479425538604203 ]

          fn
              "Elementary.cos"
              "The cosine of an angle in radians, below one unit in the last place of the true value at every finite argument, the same bits on every host."
              "What is the cosine of this angle?"
              [ call "x" "The angle, in radians." ]
              [ "The same reduction as the sine; a NaN or an infinity answers NaN." ]
              [ "The cosine of {x} radians is {result}." ]
              [ ex "cos-zero" "The cosine of zero" [ "x", 0.0 ] 1.0 ]

          { card
                "Elementary.sinCos"
                "The sine and the cosine of one angle, the argument reduced once, each bit for bit the answer of its own function."
                "What are the sine and the cosine of this angle?" with
              Arguments = [ call "x" "The angle, in radians." ]
              Outputs =
                  result
                      "The sine and the cosine."
                      [ "sin", "The sine, the bits the sine function answers."
                        "cos", "The cosine, the bits the cosine function answers." ]
              Interpretation =
                  reading
                      [ "Each answer is read from its own special-value table first." ]
                      [ "The sine and the cosine of {x} radians are in {result}." ]
                      [ pinned ]
              Presentation = shown [ "the sine and the cosine" ] }

          fn
              "Elementary.atan"
              "The arc tangent, below one unit in the last place of the true value, odd in its argument bit for bit, the same bits on every host."
              "What angle has this tangent?"
              [ x ]
              [ "A zero answers itself, its sign kept; an infinity answers a quarter turn of its sign." ]
              [ "The angle whose tangent is {x} is {result} radians." ]
              [ ex "atan-half" "The arc tangent of one half" [ "x", 0.5 ] 0.4636476090008061 ]

          fn
              "Elementary.atan2"
              "The angle of the point at the given ordinate and abscissa, between minus and plus a half turn, the same bits on every host."
              "What is the angle of this point from the positive horizontal axis?"
              [ call "y" "The ordinate."; call "x" "The abscissa." ]
              [ "IEEE 754's special-value table answers first; every answer takes the sign of the ordinate." ]
              [ "The angle of the point at ordinate {y} and abscissa {x} is {result} radians." ]
              [ ex "atan2-first-diagonal" "The angle of the first diagonal" [ "y", 1.0; "x", 1.0 ] 0.7853981633974483 ]

          { card
                "Rng.ofSeed"
                "Opens a stream of the package's random number generator from a seed and a stream index: the same seed and index give the same draws on every host."
                "Where does the random stream named by this seed and index start?" with
              Arguments =
                  [ call "seed" "The seed."
                    bounded
                        "stream"
                        "The stream's index; a seed's streams are named by it and nothing else."
                        (Some 0.0)
                        None ]
              Seed = Some "seed"
              Outputs = result "The stream's starting state." [ "state", "The generator state the stream starts from." ]
              Interpretation =
                  reading
                      [ "The starting state is a SplitMix64 draw of the seed, so every stream of one seed starts well mixed and a stream costs what the first does."
                        "A negative stream index is refused." ]
                      [ "The stream {stream} of seed {seed} starts from the state in {result}." ]
                      [ "that the draws are suitable for cryptography"; pinned ]
              Presentation = shown [ "the seed and the stream" ] }

          { card "Rng.next" "The next draw of a random stream, all sixty-four bits." "What is the stream's next draw?" with
              Arguments = [ host "g" "the stream, advanced by the draw" ]
              Outputs = value "The draw, an unsigned sixty-four-bit integer."
              Interpretation =
                  reading
                      [ "The stream advances by one draw." ]
                      [ "The next draw is {result}." ]
                      [ "that the draws are suitable for cryptography" ]
              Presentation = shown [ "the draw" ] }

          { card
                "Rng.uniform53"
                "The next draw of a random stream as a number from zero up to but not including one, every value a multiple of two to the minus fifty-three and each equally likely."
                "What is the stream's next uniform draw?" with
              Arguments = [ host "g" "the stream, advanced by the draw" ]
              Outputs = value "The draw, from zero up to but not including one."
              Interpretation =
                  reading
                      [ "The draw is the top fifty-three bits of the next draw, scaled; one is never drawn." ]
                      [ "The next uniform draw is {result}." ]
                      [ "that one can be drawn" ]
              Presentation = shown [ "the draw" ] }

          { card
                "Rng.below"
                "The next draw of a random stream as an integer from zero to one less than a bound, each equally likely, by rejection."
                "What is the stream's next integer below this bound?" with
              Arguments =
                  [ host "g" "the stream, advanced by the draws taken"
                    bounded "n" "The bound: the draw is below it." (Some 1.0) None ]
              Outputs = value "The draw, from zero to one less than the bound."
              Interpretation =
                  reading
                      [ "A draw the rejection refuses is redrawn, so the stream may advance by more than one draw."
                        "A bound below one is refused." ]
                      [ "The next integer below {n} is {result}." ]
                      [ "that the bound can be drawn" ]
              Presentation = shown [ "the draw" ] } ]
