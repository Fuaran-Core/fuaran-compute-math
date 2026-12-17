namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Distributions`: the normal, Student's t, chi-square and F distribution
/// functions and quantiles. Read against the decision that governs the package (D81 of the repository it
/// was cut from): each reads the pinned special functions, a small tail keeps its relative accuracy, and
/// an argument outside the domain answers NaN.
///
/// And the distributions as values (Phase 629, D629.1): a constructor a family, whose arguments a call
/// carries and whose refusals are the cases of `ParameterError`, and the operations over a value. A
/// value is a case of a union that carries numbers, which a call cannot carry, so the host program
/// supplies it to every operation, and the generator state to a draw; an operation's card therefore
/// carries no worked example, and the law vectors hold its answers.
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

    /// The four families' functions (Phase 618).
    let private functions: Authored list =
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
              [ "Zero at every point at or below zero and one at infinity; NaN where the incomplete gamma function cannot settle in 65536 terms: at degrees of freedom beyond about 1.624 × 10⁸, with the point just below the degrees of freedom plus two. The bound is measured, not proved." ]
              [ "A chi-square variable with {k} degrees of freedom is at most {x} with probability {result}." ]
              []
              [ ex "chi-cdf-one-one" "One degree of freedom at one" [ "k", 1.0; "x", 1.0 ] 0.682689492137086 ]

          quantile
              "ChiSquare.quantile"
              "The chi-square quantile: the point below which a chi-square variable with the given degrees of freedom falls with a given probability, found by bracketed Newton."
              "Below what value does a chi-square variable with these degrees of freedom fall with this probability?"
              [ freedom "k" "The degrees of freedom, above zero."; probability ]
              [ "Above one half the residual is read on the upper tail, so a quantile far in that tail keeps its accuracy."
                "NaN where the distribution function answers NaN at any point the search reads, never a number past it: the median beyond about 1.624 × 10⁸ degrees of freedom, a tail level further out. The bound is measured, not proved." ]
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

    // ---- Phase 629: the distributions as values (D629.1) -------------------------------------------

    let private notFinite =
        refusal
            "NotFinite"
            "A parameter is a NaN or an infinity."
            "Give every parameter a finite number; the refusal names the parameter."

    let private notPositive =
        refusal
            "NotPositive"
            "A parameter the family takes above zero is zero or below."
            "Give the named parameter a value above zero."

    let private negative =
        refusal
            "Negative"
            "A count or a mean the family takes at zero or above is below zero."
            "Give the named parameter a value that is not negative."

    let private notProbability =
        refusal
            "NotProbability"
            "A probability is outside the interval from zero to one."
            "Give the named parameter a probability between zero and one."

    let private notOrdered =
        refusal
            "NotOrdered"
            "The lower end of the interval is not below its upper end."
            "Give the lower end first, strictly below the upper end."

    let private exceedsPopulation =
        refusal
            "ExceedsPopulation"
            "The number of successes or the number drawn is above the population."
            "Give counts that are at most the population they are part of."

    let private positive (name: string) (meaning: string) = bounded name meaning (Some 0.0) None

    let private chance (name: string) (meaning: string) =
        bounded name meaning (Some 0.0) (Some 1.0)

    /// A constructor: the family's value from parameters the call carries, or a refusal by name.
    let private construct op summary answers arguments refusals say : Authored =
        { card op summary answers with
            Arguments = arguments
            Refusals = refusals
            Outputs =
                result
                    "The distribution."
                    [ "distribution",
                      "The value: the family's case of the closed union, carrying the parameters as given." ]
            Interpretation =
                reading
                    [ "The value is data. The operations of its kind read it: the density or mass, the distribution function, the survival function, the quantile, the moments and the seeded draws."
                      "A refusal names the parameter it refuses. No parameter is rounded or clipped to one the family admits." ]
                    say
                    [ "that a refused parameter was corrected to a valid one"; pinned ]
            Presentation = shown [ "the family and its parameters" ] }

    let private continuousValue =
        host "d" "the continuous distribution, a value a constructor of this module answered"

    let private discreteValue =
        host "d" "the discrete distribution, a value a constructor of this module answered"

    let private stream =
        host "stream" "the generator state the draw reads and advances, one stream of a seed"

    let private refused =
        "NaN for a value its family does not admit (one built from a case directly and never validated)."

    /// An operation over a value the host supplies.
    let private over op summary answers arguments column meaning rules say neverSay alternatives : Authored =
        { card op summary answers with
            Authored.Applicability.Alternatives = alternatives
            Arguments = arguments
            Outputs = result meaning [ column, meaning ]
            Interpretation = reading (rules @ [ refused ]) say (neverSay @ [ pinned ])
            Presentation = shown [ "the " + column ] }

    let private point = call "x" "The point."
    let private count = call "k" "The count, a whole number."

    let private level =
        bounded "p" "The probability, between zero and one." (Some 0.0) (Some 1.0)

    let private densityIsNotProbability =
        "that a density is a probability: it is a probability per unit of the variable and may be above one"

    let private momentRules =
        [ "NaN where the moment does not exist, and plus infinity where its integral diverges upwards with every lower moment finite." ]

    let private drawRules =
        [ "A draw is the quantile at the stream's next uniform number, one number a draw, so a seed and a stream replay the same draws on every host."
          "The stream is advanced; draws from one stream are in sequence." ]

    let private notRandomEachRun =
        "that the draws differ from run to run: a seed and a stream fix them"

    /// The moments' four cards of one kind.
    let private moments (kind: string) (value: Argument) (variable: string) : Authored list =
        [ over
              (kind + ".mean")
              (sprintf "The mean of a %s distribution, from its parameters in closed form." variable)
              "What is the long-run average of a variable with this distribution?"
              [ value ]
              "mean"
              "The mean."
              momentRules
              [ "The distribution's mean is {result}." ]
              [ "that the mean is the most likely value" ]
              []
          over
              (kind + ".variance")
              (sprintf "The variance of a %s distribution, from its parameters in closed form." variable)
              "How widely does a variable with this distribution spread about its mean, in squared units?"
              [ value ]
              "variance"
              "The variance."
              momentRules
              [ "The distribution's variance is {result}." ]
              [ "that the variance is in the variable's own units: its square root, the standard deviation, is" ]
              []
          over
              (kind + ".skewness")
              (sprintf
                  "The skewness of a %s distribution: its third central moment over the cube of its standard deviation."
                  variable)
              "Is the distribution's longer tail above its mean or below it, and by how much?"
              [ value ]
              "skewness"
              "The skewness."
              (momentRules
               @ [ "Zero for a symmetric distribution, positive where the upper tail is the longer."
                   "NaN at a variance of zero, a point mass." ])
              [ "The distribution's skewness is {result}." ]
              [ "that a skewness of zero shows the distribution is normal" ]
              []
          over
              (kind + ".excessKurtosis")
              (sprintf
                  "The excess kurtosis of a %s distribution: its fourth central moment over the square of its variance, less the normal distribution's three."
                  variable)
              "Are the distribution's tails heavier or lighter than a normal distribution's?"
              [ value ]
              "excess kurtosis"
              "The excess kurtosis."
              (momentRules
               @ [ "Zero for a normal distribution, positive for heavier tails."
                   "NaN at a variance of zero, a point mass." ])
              [ "The distribution's excess kurtosis is {result}." ]
              [ "that it is the kurtosis itself: it is the kurtosis less three" ]
              [] ]

    let private continuous: Authored list =
        [ { card
                "Continuous.validate"
                "The rule every continuous constructor applies, over a value built from a case directly: the value itself where its family admits its parameters, else the refusal by name."
                "Is this continuous distribution, read from data or built by hand, one its family admits?" with
              Arguments =
                  [ host "d" "the continuous distribution to check, a case of the closed union with its parameters" ]
              Refusals = [ notFinite; notPositive; notOrdered ]
              Outputs = result "The distribution." [ "distribution", "The value itself, unchanged." ]
              Interpretation =
                  reading
                      [ "A value a constructor answered is always admitted; this is the check for one that was not built by a constructor."
                        "Every operation answers NaN over a value this refuses." ]
                      [ "The distribution is one its family admits." ]
                      [ "that a refused value was corrected"; pinned ]
              Presentation = shown [ "the family and its parameters" ] }

          construct
              "Continuous.normal"
              "The normal distribution with a given mean and standard deviation, as a value."
              "What is the normal distribution with this mean and this standard deviation?"
              [ call "mean" "The mean."; positive "sd" "The standard deviation, above zero." ]
              [ notFinite; notPositive ]
              [ "The normal distribution with mean {mean} and standard deviation {sd}." ]

          construct
              "Continuous.logNormal"
              "The log-normal distribution, as a value: the distribution of the exponential of a normal variable with the given mean and standard deviation."
              "What is the distribution of a variable whose logarithm is normal with this mean and this standard deviation?"
              [ call "mu" "The mean of the variable's logarithm."
                positive "sigma" "The standard deviation of the variable's logarithm, above zero." ]
              [ notFinite; notPositive ]
              [ "The log-normal distribution whose logarithm has mean {mu} and standard deviation {sigma}." ]

          construct
              "Continuous.gamma"
              "The gamma distribution with a given shape and scale, as a value; its mean is their product."
              "What is the gamma distribution with this shape and this scale?"
              [ positive "shape" "The shape, above zero."
                positive "scale" "The scale, above zero: the mean is the shape times the scale." ]
              [ notFinite; notPositive ]
              [ "The gamma distribution with shape {shape} and scale {scale}." ]

          construct
              "Continuous.exponential"
              "The exponential distribution with a given rate, as a value: the gamma distribution of shape one and scale one over the rate."
              "What is the distribution of the waiting time to an event that happens at this rate?"
              [ positive "rate" "The rate, above zero: the mean is one over it." ]
              [ notFinite; notPositive ]
              [ "The exponential distribution with rate {rate}, a gamma distribution of shape one." ]

          construct
              "Continuous.erlang"
              "The Erlang distribution, as a value: the sum of a whole number of exponential variables of one rate, the gamma distribution of that whole shape and scale one over the rate."
              "What is the distribution of the waiting time to the k-th event at this rate?"
              [ bounded "k" "The number of events, one or more." (Some 1.0) None
                positive "rate" "The rate of each, above zero." ]
              [ notFinite; notPositive ]
              [ "The Erlang distribution of {k} events at rate {rate}, a gamma distribution of whole shape." ]

          construct
              "Continuous.beta"
              "The beta distribution on the interval from zero to one with two shape parameters, as a value."
              "What is the beta distribution with these two parameters?"
              [ positive "a" "The first shape parameter, above zero."
                positive "b" "The second shape parameter, above zero." ]
              [ notFinite; notPositive ]
              [ "The beta distribution with parameters {a} and {b}." ]

          construct
              "Continuous.weibull"
              "The Weibull distribution with a given shape and scale, as a value."
              "What is the Weibull distribution with this shape and this scale?"
              [ positive "shape" "The shape, above zero: one is the exponential distribution."
                positive "scale" "The scale, above zero." ]
              [ notFinite; notPositive ]
              [ "The Weibull distribution with shape {shape} and scale {scale}." ]

          construct
              "Continuous.studentT"
              "Student's t distribution with given degrees of freedom, as a value."
              "What is the t distribution with these degrees of freedom?"
              [ positive "nu" "The degrees of freedom, above zero; not necessarily an integer." ]
              [ notFinite; notPositive ]
              [ "The t distribution with {nu} degrees of freedom." ]

          construct
              "Continuous.chiSquare"
              "The chi-square distribution with given degrees of freedom, as a value."
              "What is the chi-square distribution with these degrees of freedom?"
              [ positive "k" "The degrees of freedom, above zero." ]
              [ notFinite; notPositive ]
              [ "The chi-square distribution with {k} degrees of freedom." ]

          construct
              "Continuous.fisherF"
              "Fisher's F distribution with given numerator and denominator degrees of freedom, as a value."
              "What is the F distribution with these degrees of freedom?"
              [ positive "d1" "The numerator's degrees of freedom, above zero."
                positive "d2" "The denominator's degrees of freedom, above zero." ]
              [ notFinite; notPositive ]
              [ "The F distribution with {d1} and {d2} degrees of freedom." ]

          construct
              "Continuous.uniform"
              "The uniform distribution on a closed interval, as a value."
              "What is the distribution of a variable equally likely anywhere between these two ends?"
              [ call "lower" "The lower end of the interval."
                call "upper" "The upper end, above the lower end." ]
              [ notFinite; notOrdered ]
              [ "The uniform distribution between {lower} and {upper}." ]

          over
              "Continuous.logPdf"
              "The logarithm of a continuous distribution's density at a point, computed in the logarithm so that a density too small to hold as a number is still answered."
              "What is the log-density of this distribution at this point, as a likelihood reads it?"
              [ continuousValue; point ]
              "log-density"
              "The logarithm of the density."
              [ "Minus infinity outside the support and wherever the density is zero; plus infinity where the density is unbounded, at the end of a support whose shape parameter there is below one."
                "At a large parameter the density is read from the saddle-point form of the Poisson and binomial masses, so no large terms cancel." ]
              [ "The log-density at {x} is {result}." ]
              [ densityIsNotProbability ]
              []
          over
              "Continuous.pdf"
              "A continuous distribution's density at a point: the exponential of the log-density, taken once."
              "How dense is this distribution at this point?"
              [ continuousValue; point ]
              "density"
              "The density."
              [ "Zero outside the support; plus infinity where the density is unbounded." ]
              [ "The density at {x} is {result}." ]
              [ densityIsNotProbability ]
              [ instead
                    "compute.distributions.continuous.log-pdf"
                    "densities are multiplied, as in a likelihood, or the density may be below the smallest number" ]
          over
              "Continuous.cdf"
              "A continuous distribution's distribution function: the probability that the variable is at most the point."
              "How likely is a variable with this distribution to be at most this value?"
              [ continuousValue; point ]
              "probability"
              "The probability that the variable is at most the point."
              [ "Zero below the support and one above it."
                "NaN where the incomplete gamma function cannot settle in 65536 terms: the gamma beyond a shape of about 8.12 × 10⁷ and the chi-square beyond about 1.624 × 10⁸ degrees of freedom, at a point just below the mean. The bound is measured, not proved." ]
              [ "The variable is at most {x} with probability {result}." ]
              [ pValue ]
              [ instead "compute.distributions.continuous.sf" "the probability above the point is the small one" ]
          over
              "Continuous.sf"
              "A continuous distribution's survival function: the probability that the variable is above the point, computed from the complementary function and never as one minus the distribution function."
              "How likely is a variable with this distribution to exceed this value?"
              [ continuousValue; point ]
              "probability"
              "The probability that the variable is above the point."
              [ "One below the support and zero above it."
                "A small upper tail keeps its relative accuracy, where one minus the distribution function would have lost it."
                "NaN where the distribution function is: the gamma beyond a shape of about 8.12 × 10⁷ and the chi-square beyond about 1.624 × 10⁸ degrees of freedom." ]
              [ "The variable exceeds {x} with probability {result}." ]
              [ pValue ]
              [ instead "compute.distributions.continuous.cdf" "the probability at or below the point is the small one" ]
          over
              "Continuous.quantile"
              "A continuous distribution's quantile: the point below which the variable falls with a given probability."
              "Below what value does a variable with this distribution fall with this probability?"
              [ continuousValue; level ]
              "quantile"
              "The point below which the variable falls with the probability given."
              [ "The lower end of the support at zero and the upper end at one, either of which may be infinite; NaN for a probability outside the unit interval."
                "Above one half the problem is read on the upper tail, where one minus the probability is exact."
                "NaN where the distribution function answers NaN at any point the solver reads, never a number past it: the gamma's median beyond a shape of about 8.12 × 10⁷ and the chi-square's beyond about 1.624 × 10⁸ degrees of freedom, a tail level further out. The bound is measured, not proved." ]
              [ "The variable falls below {result} with probability {p}." ]
              [ "that the quantile is a likely value of the variable" ]
              [] ]
        @ moments "Continuous" continuousValue "continuous"
        @ [ over
                "Continuous.sample"
                "One seeded draw from a continuous distribution: the quantile at the next uniform number of the generator stream."
                "What is the next draw from this distribution on this stream?"
                [ continuousValue; stream ]
                "draw"
                "The draw."
                drawRules
                [ "The draw is {result}." ]
                [ notRandomEachRun ]
                [ instead "compute.distributions.continuous.sample-n" "more than one draw is wanted" ]
            over
                "Continuous.sampleN"
                "A given number of seeded draws from a continuous distribution, in order, each the quantile at the stream's next uniform number."
                "What are the next n draws from this distribution on this stream?"
                [ continuousValue
                  stream
                  bounded "n" "The number of draws, zero or more." (Some 0.0) None ]
                "draws"
                "The draws, in order."
                (drawRules @ [ "A negative number of draws is refused as an invalid argument." ])
                [ "The {n} draws, in order." ]
                [ notRandomEachRun ]
                [] ]

    let private discrete: Authored list =
        [ { card
                "Discrete.validate"
                "The rule every discrete constructor applies, over a value built from a case directly: the value itself where its family admits its parameters, else the refusal by name."
                "Is this discrete distribution, read from data or built by hand, one its family admits?" with
              Arguments =
                  [ host "d" "the discrete distribution to check, a case of the closed union with its parameters" ]
              Refusals = [ notFinite; notPositive; negative; notProbability; exceedsPopulation ]
              Outputs = result "The distribution." [ "distribution", "The value itself, unchanged." ]
              Interpretation =
                  reading
                      [ "A value a constructor answered is always admitted; this is the check for one that was not built by a constructor."
                        "Every operation answers NaN over a value this refuses, and a draw answers minus one." ]
                      [ "The distribution is one its family admits." ]
                      [ "that a refused value was corrected"; pinned ]
              Presentation = shown [ "the family and its parameters" ] }

          construct
              "Discrete.bernoulli"
              "One trial that succeeds with a given probability, as a value: one with that probability, else zero."
              "What is the distribution of the outcome of one trial with this chance of success?"
              [ chance "p" "The probability of success, from zero to one." ]
              [ notFinite; notProbability ]
              [ "One trial that succeeds with probability {p}." ]

          construct
              "Discrete.binomial"
              "The binomial distribution, as a value: the number of successes in a given number of independent trials of one success probability."
              "What is the distribution of the number of successes in this many trials at this chance of success?"
              [ bounded "n" "The number of trials, zero or more." (Some 0.0) None
                chance "p" "The probability of success at each trial, from zero to one." ]
              [ notFinite; negative; notProbability ]
              [ "The number of successes in {n} trials that each succeed with probability {p}." ]

          construct
              "Discrete.poisson"
              "The Poisson distribution with a given rate, as a value: the count of events in a period over which that many are expected."
              "What is the distribution of the count of events when this many are expected?"
              [ positive "rate" "The rate, above zero: the mean and the variance of the count." ]
              [ notFinite; notPositive ]
              [ "The Poisson distribution with rate {rate}." ]

          construct
              "Discrete.negativeBinomial"
              "The negative binomial distribution by its failure count, as a value: the failures before a given number of successes at one success probability."
              "What is the distribution of the number of failures before this many successes at this chance of success?"
              [ positive "r" "The number of successes waited for, above zero; not necessarily an integer."
                chance "p" "The probability of success at each trial, above zero and at most one." ]
              [ notFinite; notPositive; notProbability ]
              [ "The number of failures before {r} successes at success probability {p}." ]

          construct
              "Discrete.negativeBinomialOfMean"
              "The negative binomial distribution by its mean and its dispersion parameter, as a count regression states it: the variance is the mean plus the mean squared over the dispersion parameter. It is the failure-count form with the dispersion parameter as its number of successes."
              "What is the over-dispersed count distribution with this mean and this dispersion parameter?"
              [ bounded "mean" "The mean of the count, zero or above." (Some 0.0) None
                positive "theta" "The dispersion parameter, above zero: the larger, the nearer a Poisson distribution." ]
              [ notFinite; notPositive; negative ]
              [ "The negative binomial distribution with mean {mean} and dispersion parameter {theta}." ]

          construct
              "Discrete.geometric"
              "The geometric distribution, as a value: the failures before the first success at a given success probability."
              "What is the distribution of the number of failures before the first success at this chance of success?"
              [ chance "p" "The probability of success at each trial, above zero and at most one." ]
              [ notFinite; notPositive; notProbability ]
              [ "The number of failures before the first success at success probability {p}." ]

          construct
              "Discrete.hypergeometric"
              "The hypergeometric distribution, as a value: the number of successes among a given number drawn without replacement from a population that holds a given number of successes."
              "What is the distribution of the number of successes in a sample drawn without replacement from this population?"
              [ bounded "population" "The size of the population, zero or more." (Some 0.0) None
                bounded "successes" "The number of successes in the population, at most the population." (Some 0.0) None
                bounded "draws" "The number drawn, at most the population." (Some 0.0) None ]
              [ negative; exceedsPopulation ]
              [ "The number of successes among {draws} drawn without replacement from {population}, of which {successes} are successes." ]

          over
              "Discrete.logPmf"
              "The logarithm of a discrete distribution's probability mass at a count, computed in the logarithm so that a mass too small to hold as a number is still answered."
              "What is the log-probability that a variable with this distribution takes exactly this count, as a likelihood reads it?"
              [ discreteValue; count ]
              "log-probability"
              "The logarithm of the probability of exactly the count."
              [ "Minus infinity outside the support."
                "At a large parameter the mass is read from its saddle-point form, so no large terms cancel." ]
              [ "The log-probability of exactly {k} is {result}." ]
              [ "that it is the probability of at most the count: that is the distribution function" ]
              []
          over
              "Discrete.pmf"
              "A discrete distribution's probability mass at a count: the probability that the variable takes exactly that value."
              "How likely is a variable with this distribution to take exactly this count?"
              [ discreteValue; count ]
              "probability"
              "The probability of exactly the count."
              [ "Zero outside the support." ]
              [ "The variable is exactly {k} with probability {result}." ]
              [ "that it is the probability of at most the count: that is the distribution function" ]
              [ instead
                    "compute.distributions.discrete.log-pmf"
                    "probabilities are multiplied, as in a likelihood, or the mass may be below the smallest number" ]
          over
              "Discrete.cdf"
              "A discrete distribution's distribution function: the probability that the variable is at most the count."
              "How likely is a variable with this distribution to be at most this count?"
              [ discreteValue; count ]
              "probability"
              "The probability that the variable is at most the count."
              [ "Zero below the support and one from its greatest point."
                "The count itself is included: this is the probability of at most the count, not of fewer."
                "NaN where the incomplete gamma function cannot settle in 65536 terms: the Poisson beyond a rate of about 8.12 × 10⁷, at a count just below the rate. The bound is measured, not proved." ]
              [ "The variable is at most {k} with probability {result}." ]
              [ pValue ]
              [ instead "compute.distributions.discrete.sf" "the probability above the count is the small one" ]
          over
              "Discrete.sf"
              "A discrete distribution's survival function: the probability that the variable is above the count, computed from the complementary function where that is the small one."
              "How likely is a variable with this distribution to exceed this count?"
              [ discreteValue; count ]
              "probability"
              "The probability that the variable is above the count."
              [ "One below the support and zero from its greatest point."
                "The count itself is excluded: the probability of at least a count is this function at the count before it."
                "NaN where the distribution function is: the Poisson beyond a rate of about 8.12 × 10⁷." ]
              [ "The variable exceeds {k} with probability {result}." ]
              [ pValue
                "that it is the probability of at least the count: the count itself is excluded" ]
              [ instead "compute.distributions.discrete.cdf" "the probability at or below the count is the small one" ]
          over
              "Discrete.quantile"
              "A discrete distribution's quantile: the smallest count at or below which the variable falls with at least a given probability, found by an integer search over the support."
              "What is the smallest count that a variable with this distribution stays at or below with at least this probability?"
              [ discreteValue; level ]
              "quantile"
              "The smallest count whose distribution function reaches the probability, as a number."
              [ "The least point of the support at zero; at one, the greatest point, or plus infinity where the support has none."
                "Above one half the search reads the survival function, where one minus the probability is exact."
                "At a probability that is exactly a value of the distribution function the answer is decided by the computed function, and may be the next count."
                "NaN for a probability outside the unit interval, and where the search's upper end is beyond the 32-bit integers."
                "NaN where the distribution function answers NaN at any count the search reads, never a number past it: the Poisson's median beyond a rate of about 8.12 × 10⁷, a tail level further out, and every level by 10⁹. The bound is measured, not proved." ]
              [ "The variable is at most {result} with probability at least {p}." ]
              [ "that the variable falls below the quantile with exactly the probability given: a discrete distribution function steps over it" ]
              [] ]
        @ moments "Discrete" discreteValue "discrete"
        @ [ over
                "Discrete.sample"
                "One seeded draw from a discrete distribution: the quantile at the next uniform number of the generator stream, as an integer."
                "What is the next draw from this distribution on this stream?"
                [ discreteValue; stream ]
                "draw"
                "The draw."
                (drawRules
                 @ [ "Minus one, which no family takes, where the quantile is not a number: a value its family does not admit, a quantile beyond the 32-bit integers, or a distribution function that answers NaN where the search reads it." ])
                [ "The draw is {result}." ]
                [ notRandomEachRun ]
                [ instead "compute.distributions.discrete.sample-n" "more than one draw is wanted" ]
            over
                "Discrete.sampleN"
                "A given number of seeded draws from a discrete distribution, in order, each the quantile at the stream's next uniform number."
                "What are the next n draws from this distribution on this stream?"
                [ discreteValue
                  stream
                  bounded "n" "The number of draws, zero or more." (Some 0.0) None ]
                "draws"
                "The draws, in order."
                (drawRules @ [ "A negative number of draws is refused as an invalid argument." ])
                [ "The {n} draws, in order." ]
                [ notRandomEachRun ]
                [] ]

    let authored: Authored list = functions @ continuous @ discrete
