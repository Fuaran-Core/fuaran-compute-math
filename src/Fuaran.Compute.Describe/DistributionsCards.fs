namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Distributions`: the normal, Student's t, chi-square and F distribution
/// functions and quantiles. Read against the decision that governs the package (D81 of the repository it
/// was cut from): each reads the pinned special functions, a small tail keeps its relative accuracy, and
/// an argument outside the domain answers NaN.
module internal DistributionsCards =

    open Author

    let private pinned =
        "a result as differing between hosts: the function answers the same bits on every host"

    let private pValue =
        "that a tail probability is the probability that a hypothesis is true"

    let private ex (vector: string) (title: string) (call: (string * float) list) (answer: float) : Worked =
        worked
            vector
            title
            call
            answer
            (sprintf "The answer every host gives, pinned by the package's law vector `%s`." vector)

    let private cdf op summary answers arguments rules say alternatives examples : Authored =
        { card op summary answers with
            Authored.Applicability.Alternatives = alternatives
            Arguments = arguments
            Outputs =
                result "The probability." [ "probability", "The probability that the variable is at most the point." ]
            Interpretation =
                reading
                    (rules
                     @ [ "An upper tail probability, as a test reads one, is one minus this answer; a small upper tail is better read from the opposite side of a symmetric distribution than by subtraction." ])
                    say
                    [ pValue; pinned ]
            Presentation = shown [ "the probability" ]
            Examples = examples }

    let private quantile op summary answers arguments rules say examples : Authored =
        { card op summary answers with
            Arguments = arguments
            Outputs =
                result
                    "The quantile."
                    [ "quantile", "The point below which the variable falls with the probability given." ]
            Interpretation = reading rules say [ "that the quantile is a likely value of the variable"; pinned ]
            Presentation = shown [ "the quantile" ]
            Examples = examples }

    let private probability = bounded "p" "The probability." (Some 0.0) (Some 1.0)
    let private freedom (name: string) (meaning: string) = bounded name meaning (Some 0.0) None

    let authored: Authored list =
        [ cdf
              "Normal.cdf"
              "The standard normal distribution function: the probability that a standard normal variable is at most the point."
              "How likely is a standard normal variable to be at most this value?"
              [ call "x" "The point, in standard deviations from the mean." ]
              [ "Zero at minus infinity and one at plus infinity; NaN for a NaN." ]
              [ "A standard normal variable is at most {x} with probability {result}." ]
              [ instead "compute.distributions.student-t.cdf" "the scale is estimated from a small sample" ]
              [ ex "normal-cdf-zero" "At the mean" [ "x", 0.0 ] 0.5 ]

          quantile
              "Normal.quantile"
              "The standard normal quantile: the point below which a standard normal variable falls with a given probability."
              "Below what value does a standard normal variable fall with this probability?"
              [ probability ]
              [ "Minus infinity at zero and plus infinity at one; NaN outside the unit interval." ]
              [ "A standard normal variable falls below {result} with probability {p}." ]
              [ ex
                    "normal-quantile-2.5-percent"
                    "The lower critical value of a two-sided five-percent test"
                    [ "p", 0.025 ]
                    -1.9599639845400538 ]

          cdf
              "StudentT.cdf"
              "Student's t distribution function: the probability that a t variable with the given degrees of freedom is at most the point."
              "How likely is a t variable with these degrees of freedom to be at most this value?"
              [ freedom "nu" "The degrees of freedom, above zero; not necessarily an integer."
                call "x" "The point." ]
              [ "The tail beyond the point's magnitude is computed once, so a lower tail keeps its relative accuracy and the answers at a point and its negation sum to one within a rounding." ]
              [ "A t variable with {nu} degrees of freedom is at most {x} with probability {result}." ]
              [ instead "compute.distributions.normal.cdf" "the scale is known rather than estimated" ]
              [ ex
                    "t-cdf-cauchy-one"
                    "One degree of freedom, the Cauchy distribution, at one"
                    [ "nu", 1.0; "x", 1.0 ]
                    0.7500000000000001 ]

          quantile
              "StudentT.quantile"
              "Student's t quantile: the point below which a t variable with the given degrees of freedom falls with a given probability."
              "Below what value does a t variable with these degrees of freedom fall with this probability?"
              [ freedom "nu" "The degrees of freedom, above zero."; probability ]
              [ "Odd about one half bit for bit; zero at one half; infinite at zero and one, and wherever the quantile passes the largest double." ]
              [ "A t variable with {nu} degrees of freedom falls below {result} with probability {p}." ]
              [ ex
                    "t-quantile-two-90-percent"
                    "Two degrees of freedom, the ninetieth percentile"
                    [ "nu", 2.0; "p", 0.9 ]
                    1.8856180831641265 ]

          cdf
              "ChiSquare.cdf"
              "The chi-square distribution function: the probability that a chi-square variable with the given degrees of freedom is at most the point."
              "How likely is a chi-square variable with these degrees of freedom to be at most this value?"
              [ freedom "k" "The degrees of freedom, above zero."; call "x" "The point." ]
              [ "Zero at every point at or below zero and one at infinity; NaN where the incomplete gamma function cannot settle, at degrees of freedom beyond about a hundred million with the point near them." ]
              [ "A chi-square variable with {k} degrees of freedom is at most {x} with probability {result}." ]
              []
              [ ex "chi-cdf-one-one" "One degree of freedom at one" [ "k", 1.0; "x", 1.0 ] 0.682689492137086 ]

          quantile
              "ChiSquare.quantile"
              "The chi-square quantile: the point below which a chi-square variable with the given degrees of freedom falls with a given probability, found by bracketed Newton."
              "Below what value does a chi-square variable with these degrees of freedom fall with this probability?"
              [ freedom "k" "The degrees of freedom, above zero."; probability ]
              [ "Above one half the residual is read on the upper tail, so a quantile far in that tail keeps its accuracy." ]
              [ "A chi-square variable with {k} degrees of freedom falls below {result} with probability {p}." ]
              [ ex
                    "chi-quantile-one-median"
                    "The median at one degree of freedom"
                    [ "k", 1.0; "p", 0.5 ]
                    0.4549364231195726 ]

          cdf
              "FisherF.cdf"
              "The F distribution function: the probability that an F variable with the given numerator and denominator degrees of freedom is at most the point."
              "How likely is an F variable with these degrees of freedom to be at most this value?"
              [ freedom "d1" "The numerator's degrees of freedom, above zero."
                freedom "d2" "The denominator's degrees of freedom, above zero."
                call "x" "The point." ]
              [ "Beyond the switch point the answer is read as the complement of the mirrored problem, so a small probability at a large numerator keeps its relative accuracy." ]
              [ "An F variable with {d1} and {d2} degrees of freedom is at most {x} with probability {result}." ]
              []
              [ ex
                    "f-cdf-one-one-median"
                    "One and one degrees of freedom at one"
                    [ "d1", 1.0; "d2", 1.0; "x", 1.0 ]
                    0.5000000000000001 ]

          quantile
              "FisherF.quantile"
              "The F quantile: the point below which an F variable with the given degrees of freedom falls with a given probability."
              "Below what value does an F variable with these degrees of freedom fall with this probability?"
              [ freedom "d1" "The numerator's degrees of freedom, above zero."
                freedom "d2" "The denominator's degrees of freedom, above zero."
                probability ]
              [ "Above one half the mirrored problem is solved with the upper probability held exactly." ]
              [ "An F variable with {d1} and {d2} degrees of freedom falls below {result} with probability {p}." ]
              [ ex
                    "f-quantile-one-one-median"
                    "The median at one and one degrees of freedom"
                    [ "d1", 1.0; "d2", 1.0; "p", 0.5 ]
                    0.9999999999999964 ] ]
