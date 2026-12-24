namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Regression`, one per row of `RegressionOperations.exactness`. Read against
/// the decisions that govern the package (D49, D53, D57 and D58 of the repository it was cut from, and
/// D1000019.1): a fit streams its rows through a QR accumulator in row order, an aliased column is reported
/// and not guessed at, a limited fit is the best its limits allow and says which coefficients they hold, a generalised linear model is fitted by iteratively reweighted least squares under a stated control,
/// and every refusal is a named case. Designs, responses, weights, fits and accumulators are values of the
/// host program: a call cannot carry them, so each is a host-supplied input.
module internal RegressionCards =

    open Author

    let private pinned =
        "a result as differing between hosts: the fit is formed in a stated order, the same bits on every host"

    let private causal =
        "that a coefficient measures a causal effect: a fit describes association in the data it was given"

    let private op operation summary answers arguments refusals outputs rules say neverSay : Authored =
        { card operation summary answers with
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say (neverSay @ [ pinned ])
            Presentation = shown [ "the answer" ] }

    let private acc = host "acc" "the QR accumulator"
    let private one (name: string) (meaning: string) = result meaning [ name, meaning ]
    let private accumulator = one "accumulator" "The accumulator."

    let private shapeMismatch (what: string) =
        refusal
            "ShapeMismatch"
            (sprintf "the shapes fit: %s" what)
            "supply operands whose shapes fit; the refusal names both shapes"

    let private notFinite =
        refusal
            "NotFinite"
            "every design cell and response is finite"
            "remove or repair the cell the refusal names, by row and column"

    let private invalidWeight =
        refusal
            "InvalidWeight"
            "every prior weight is finite and not negative"
            "repair the weight of the row the refusal names"

    let private decodeError =
        refusal
            "DecodeError"
            "the wire value holds an accumulator"
            "repair the wire value; the refusal names the member at fault"

    let private fitDecodeError =
        refusal
            "DecodeError"
            "the wire value holds a limited fit"
            "repair the wire value; the refusal names the member at fault"

    let private lower =
        host "lower" "each coefficient's lower limit, negative infinity for none"

    let private upper =
        host "upper" "each coefficient's upper limit, positive infinity for none; equal to the lower to fix it"

    let private limitedFitted = host "fit" "the limited least-squares fit"

    let private limitedFit =
        result
            "The fit."
            [ "coefficients", "One coefficient per design column, none at an omitted column, which stands for zero."
              "states",
              "What was done with each: solved for, held at its lower or its upper limit, fixed by equal limits, or omitted."
              "rss", "The residual sum of squares."
              "solves", "The least-squares solves the search ran, one when no limit binds." ]

    let private limitedRules =
        [ "No other coefficients within the limits leave a smaller residual sum of squares."
          "When the plain fit is within the limits it is the answer, bit for bit."
          "Of equally good answers this is the one whose last coefficient is nearest zero, then the last but one, and so on; a column left out by that rule is omitted and stands for zero." ]

    let private limitedRefusals =
        [ refusal
              "LimitLength"
              "there is one lower and one upper limit per design column"
              "supply one of each per column; the refusal names the lengths"
          refusal "LimitNotANumber" "every limit is a number or an infinity" "repair the limit the refusal names"
          refusal
              "NoValueAllowed"
              "every column's limits allow some number"
              "the lower limit is above the upper, or infinite on the wrong side; repair the column's limits"
          refusal
              "OutOfRange"
              "no decision rests on a number that overflowed or underflowed"
              "change the unit of the column the refusal names, the response being the column after the last"
          refusal
              "SolutionOverflow"
              "every free coefficient is a finite number"
              "change the unit of the column the refusal names"
          refusal
              "Dependent"
              "rounding does not bring back a choice among dependent columns already tried"
              "remove or combine the dependent columns the refusal names"
          refusal
              "NotSettled"
              "rounding does not bring back a set of held coefficients already settled"
              "remove or combine columns that are nearly dependent" ]

    let private limitedNever =
        [ causal
          "that a coefficient held at a limit was estimated: the limit set it, and the data ask for one beyond it"
          "that standard errors of the plain fit apply when a limit holds a coefficient" ]

    let private family =
        host
            "family"
            "the model's family: Gaussian, Poisson, Gamma, Tweedie with its power, quasi-Poisson, binomial, quasi-binomial, inverse Gaussian, or negative binomial with its theta or none to estimate it"

    let private link = call "link" "The link function."

    let private control =
        host "control" "the fitting control: the iteration cap and the tolerance"

    let private x = host "x" "the design matrix, one column per term"
    let private y = host "y" "the response, one value per row"
    let private weights = host "weights" "the prior weights, one per row"

    let private offset =
        host "offset" "the offset added to the linear predictor, one per row"

    let private variant =
        call "variant" "The heteroskedasticity-consistent variant: HC0, HC1, HC2 or HC3."

    let private errors =
        one
            "standardErrors"
            "One standard error per design column, none at an aliased column or past the largest float."

    let private glmRefusals =
        [ shapeMismatch "the response, weights and offset have one value per row of the design"
          notFinite
          invalidWeight
          refusal
              "InvalidResponse"
              "every response is in the family's range"
              "repair the response of the row the refusal names, or choose a family whose range holds it"
          refusal
              "UnsupportedModel"
              "the family and link are a pair the package fits"
              "choose an admitted link for the family"
          refusal "InvalidPower" "a Tweedie power is one the package fits" "state a power the package fits"
          refusal
              "InvalidTheta"
              "a stated negative binomial theta is finite and above zero"
              "state a valid theta, or none to estimate it"
          refusal
              "Separation"
              "no fitted mean is driven to the boundary of its range"
              "the data separate the response; reduce the design or choose another method"
          refusal
              "MeanOutOfRange"
              "every fitted mean stays inside the family's range"
              "choose another link; where the linear predictor is past either end of the floats, state the response in other units"
          refusal
              "NotConverged"
              "the iteration settles within the control's cap"
              "raise the cap; the refusal names the iteration it reached"
          refusal "ThetaNotConverged" "the estimate of theta settles" "state theta rather than estimating it" ]

    let private glmFit =
        result
            "The fit."
            [ "coefficients", "One coefficient per design column, none at an aliased column."
              "stdErrors", "The classical standard errors, none where one is past the largest float."
              "fitted", "The fitted means."
              "deviance", "The deviance, infinite where it is past the largest float and zero below the smallest."
              "dispersion", "The dispersion, estimated or fixed by the family; outside the floats as the deviance is."
              "theta", "The negative binomial theta, when estimated." ]

    let authored: Authored list =
        [ op
              "QRAccumulator.empty"
              "The QR accumulator of a given number of design columns, holding no rows."
              "Where does a streaming least-squares fit start?"
              [ bounded "cols" "The number of design columns." (Some 0.0) None ]
              []
              accumulator
              [ "A negative column count is raised as an error: a shape is an argument." ]
              [ "An accumulator of {cols} columns and no rows is in {result}." ]
              []
          op
              "QRAccumulator.cols"
              "The number of design columns of an accumulator."
              "How many design columns has this accumulator?"
              [ acc ]
              []
              (one "cols" "The number of design columns.")
              []
              [ "The accumulator has {result} design columns." ]
              []
          op
              "QRAccumulator.count"
              "The number of rows of positive weight an accumulator has folded in."
              "How many rows has this accumulator folded in?"
              [ acc ]
              []
              (one "count" "The number of rows of positive weight.")
              [ "A row of zero weight is accepted and not counted." ]
              [ "The accumulator has folded in {result} rows." ]
              []
          op
              "QRAccumulator.rss"
              "The residual sum of squares an accumulator holds, folded in row order from positive zero."
              "What residual sum of squares have the rows left?"
              [ acc ]
              []
              (one "rss" "The residual sum of squares.")
              []
              [ "The residual sum of squares is {result}." ]
              []
          op
              "QRAccumulator.r"
              "The triangular factor an accumulator holds, with a non-negative diagonal."
              "What is the accumulated triangular factor?"
              [ acc ]
              []
              (one "r" "The factor, as a plain matrix.")
              [ "An overflowing input can leave an infinity in it, which admitting it as a factor refuses." ]
              [ "The factor is in {result}." ]
              []
          op
              "QRAccumulator.qty"
              "The rotated response an accumulator holds: the leading entries of the transposed orthogonal factor times the response."
              "What is the accumulated rotated response?"
              [ acc ]
              []
              (one "qty" "The rotated response.")
              []
              [ "The rotated response is in {result}." ]
              []
          op
              "QRAccumulator.addRow"
              "Folds one row, its design cells, response and prior weight, into an accumulator by Givens rotations, the row scaled by the square root of its weight."
              "What does the accumulator hold after this row?"
              [ host "x" "the row's design cells"
                call "y" "The row's response."
                bounded "weight" "The row's prior weight." (Some 0.0) None
                acc ]
              [ shapeMismatch "the row has one cell per design column"
                notFinite
                invalidWeight ]
              accumulator
              [ "A refused row leaves the accumulator unchanged; a zero weight rotates nothing." ]
              [ "The accumulator after the row is in {result}." ]
              []
          op
              "QRAccumulator.addRows"
              "Folds the rows of a design, with their responses and prior weights, into an accumulator in row order, exactly as row-by-row folding would."
              "What does the accumulator hold after these rows?"
              [ x; y; weights; acc ]
              [ shapeMismatch
                    "the design has one column per accumulator column, and the response and weights one value per row"
                notFinite
                invalidWeight ]
              accumulator
              [ "A refusal leaves the accumulator unchanged and names the first row at fault." ]
              [ "The accumulator after the rows is in {result}." ]
              []
          op
              "LeastSquares.ofAccumulator"
              "The least-squares fit an accumulator's rows determine; a column whose diagonal is negligible is aliased, removed and reported."
              "What least-squares fit do these rows determine?"
              [ acc ]
              [ refusal
                    "NotFinite"
                    "the accumulator's factor is finite"
                    "an overflowing input left an infinity; rescale the design" ]
              (result
                  "The fit."
                  [ "coefficients", "One coefficient per design column, none at an aliased column."
                    "aliased", "The aliased columns."
                    "rank", "The number of columns kept."
                    "rss", "The residual sum of squares."
                    "residualDf", "The residual degrees of freedom." ])
              [ "An aliased column has no coefficient; it is reported, never given a value." ]
              [ "The fit, its aliased columns named, is in {result}." ]
              [ causal ]
          op
              "LeastSquares.solve"
              "The least-squares fit of a response on the columns of a design, every row of unit weight."
              "What linear combination of these columns best fits this response?"
              [ x; y ]
              [ shapeMismatch "the response has one value per row of the design"; notFinite ]
              (result
                  "The fit."
                  [ "coefficients", "One coefficient per design column, none at an aliased column."
                    "aliased", "The aliased columns."
                    "rss", "The residual sum of squares." ])
              [ "The rows are folded into an empty accumulator in order, then fitted." ]
              [ "The least-squares fit is in {result}." ]
              [ causal ]
          op
              "LeastSquares.requireFullRank"
              "Admits a fit only when no column is aliased."
              "Does this fit keep every column?"
              [ host "fit" "the least-squares fit" ]
              [ refusal
                    "RankDeficient"
                    "no design column is aliased"
                    "remove or combine the aliased columns; the refusal names the rank" ]
              (one "fit" "The fit, unchanged.")
              []
              [ "The fit keeps every column." ]
              []
          op
              "LeastSquares.standardErrors"
              "The classical standard errors of a least-squares fit under a stated dispersion, one per design column."
              "How precisely are these coefficients estimated, under this dispersion?"
              [ bounded "phi" "The dispersion: the residual variance the errors assume." (Some 0.0) None
                host "fit" "the least-squares fit" ]
              []
              errors
              [ "An aliased column has no standard error." ]
              [ "The standard errors under dispersion {phi} are in {result}." ]
              [ "that a standard error holds when the residual variance differs between rows" ]
          op
              "LeastSquares.robustStandardErrors"
              "The heteroskedasticity-consistent standard errors of a least-squares fit, by the sandwich of the chosen variant."
              "How precisely are these coefficients estimated, without assuming a common residual variance?"
              [ variant
                host "x" "the design the fit was folded from"
                host "weights" "the weights the fit's rows were scaled by"
                host "residuals" "the fit's residuals"
                host "fit" "the least-squares fit" ]
              [ shapeMismatch "the design, weights and residuals have one row per row of the fit"
                notFinite
                invalidWeight ]
              errors
              [ "HC0 is the plain sandwich; HC1 scales it by the degrees of freedom; HC2 and HC3 weight each row by its leverage." ]
              [ "The robust standard errors of variant {variant} are in {result}." ]
              []
          op
              "LimitedLeastSquares.ofAccumulator"
              "The least-squares fit an accumulator's rows determine with each coefficient within a lower and an upper limit, by an active-set search over the accumulator's triangle."
              "What fit do these rows determine when each coefficient must stay within its limits?"
              [ lower; upper; acc ]
              (refusal
                  "Refused"
                  "the accumulator's factor is finite"
                  "an overflowing input left an infinity; rescale the design"
               :: limitedRefusals)
              limitedFit
              (limitedRules
               @ [ "The cost after the rows are folded does not depend on how many there are, so changed limits need no new fold." ])
              [ "The limited fit, saying which coefficients a limit holds, is in {result}." ]
              limitedNever
          op
              "LimitedLeastSquares.solve"
              "The weighted least-squares fit of a response on the columns of a design with each coefficient within a lower and an upper limit."
              "What linear combination of these columns, each coefficient within its limits, best fits this response?"
              [ lower; upper; x; y; weights ]
              (refusal
                  "Refused"
                  "the rows fold: their shapes fit, every number is finite and every weight is finite and not negative"
                  "repair what the reason inside the refusal names"
               :: limitedRefusals)
              limitedFit
              (limitedRules
               @ [ "A penalty on a coefficient's distance from a stated value is one more row: one in its column, zero elsewhere, that value as the response and the penalty as the weight." ])
              [ "The limited fit, saying which coefficients a limit holds, is in {result}." ]
              limitedNever
          op
              "RegressionWire.accumulatorToJson"
              "An accumulator as a wire value."
              "What wire value carries this accumulator?"
              [ acc ]
              []
              (one "value" "The wire value.")
              []
              [ "The wire value is in {result}." ]
              []
          op
              "RegressionWire.accumulatorOfJson"
              "The accumulator a wire value holds, or a typed refusal."
              "What accumulator does this wire value hold?"
              [ host "value" "the wire value" ]
              [ decodeError ]
              accumulator
              [ "A diagonal entry or a residual sum of squares carrying the sign bit is refused: no accumulator builds one." ]
              [ "The accumulator is in {result}." ]
              []
          op
              "RegressionWire.encodeAccumulator"
              "The canonical text of an accumulator: the same bytes on every host."
              "What is this accumulator's canonical text?"
              [ acc ]
              []
              (one "text" "The canonical text.")
              []
              [ "The canonical text is in {result}." ]
              []
          op
              "RegressionWire.decodeAccumulator"
              "The accumulator canonical text holds, or a typed refusal."
              "What accumulator does this text hold?"
              [ call "text" "The canonical text." ]
              [ decodeError ]
              accumulator
              []
              [ "The accumulator is in {result}." ]
              []
          op
              "RegressionWire.limitedFitToJson"
              "A limited least-squares fit as a wire value."
              "What wire value carries this limited fit?"
              [ limitedFitted ]
              []
              (one "value" "The wire value.")
              []
              [ "The wire value is in {result}." ]
              []
          op
              "RegressionWire.limitedFitOfJson"
              "The limited least-squares fit a wire value holds, or a typed refusal."
              "What limited fit does this wire value hold?"
              [ host "value" "the wire value" ]
              [ fitDecodeError ]
              limitedFit
              [ "The document is checked for its form, not refitted: nothing in it shows the fit is the best allowed." ]
              [ "The limited fit is in {result}." ]
              []
          op
              "RegressionWire.encodeLimitedFit"
              "The canonical text of a limited least-squares fit: the same bytes on every host."
              "What is this limited fit's canonical text?"
              [ limitedFitted ]
              []
              (one "text" "The canonical text.")
              []
              [ "The canonical text is in {result}." ]
              []
          op
              "RegressionWire.decodeLimitedFit"
              "The limited least-squares fit canonical text holds, or a typed refusal."
              "What limited fit does this text hold?"
              [ call "text" "The canonical text." ]
              [ fitDecodeError ]
              limitedFit
              [ "The text is checked for its form, not refitted: nothing in it shows the fit is the best allowed." ]
              [ "The limited fit is in {result}." ]
              []
          op
              "GlmControl.create"
              "The control of a generalised linear model's fit: an iteration cap and a tolerance on the relative change in deviance, below which the fit may stop."
              "How long may a model fit iterate, and when may it stop?"
              [ bounded "maxIter" "The iteration cap." (Some 1.0) None
                bounded "tol" "The tolerance on the relative change in deviance, above zero." (Some 0.0) None ]
              []
              (one "control" "The control, or none when the cap or the tolerance is not valid.")
              [ "None unless the cap is at least one and the tolerance finite and above zero."
                "The tolerance is not a distance from the estimate: below it a fit stops only once it is also within a fifth of a standard error of the estimate, or its step is down to rounding." ]
              [ "A fit may iterate {maxIter} times and may stop once the deviance changes by less than {tol} of itself and the estimate is near." ]
              []
          op
              "Glm.admitted"
              "Says whether the package fits a family under a link."
              "Can this family be fitted under this link?"
              [ family; link ]
              []
              (one "admitted" "True when the pair is fitted.")
              [ "The pairs are the familiar table of family and link restricted to this link set." ]
              [ "Whether the pair is fitted is in {result}." ]
              []
          op
              "Glm.defaultLink"
              "The default link of a family: its canonical link where the set has it, and the log link for the negative binomial and Tweedie families."
              "Which link does this family take by default?"
              [ family ]
              []
              (one "link" "The default link.")
              []
              [ "The family's default link is {result}." ]
              [ "that the default link is the only appropriate one" ]
          op
              "Glm.linkFunction"
              "The link function at a mean: the linear predictor the mean corresponds to."
              "What linear predictor does this mean correspond to under this link?"
              [ link; call "mu" "The mean." ]
              []
              (one "eta" "The linear predictor.")
              [ "Each link is formed through the pinned elementary functions." ]
              [ "Under link {link}, the mean {mu} corresponds to the linear predictor {result}." ]
              []
          op
              "Glm.inverseLink"
              "The inverse link at a linear predictor: the mean it corresponds to."
              "What mean does this linear predictor correspond to under this link?"
              [ link; call "eta" "The linear predictor." ]
              []
              (one "mu" "The mean.")
              [ "The binomial links' means are held a unit roundoff inside the unit interval." ]
              [ "Under link {link}, the linear predictor {eta} corresponds to the mean {result}." ]
              []
          op
              "Glm.meanDerivative"
              "The derivative of the mean with respect to the linear predictor, under a link."
              "How fast does the mean move with the linear predictor here?"
              [ link; call "eta" "The linear predictor." ]
              []
              (one "derivative" "The derivative.")
              [ "The binomial links' derivatives are held at or above the unit roundoff." ]
              [ "Under link {link}, the mean's derivative at {eta} is {result}." ]
              []
          op
              "Glm.validPredictor"
              "Says whether a linear predictor has a mean in the family's range under the link."
              "Is this linear predictor one the model has a mean for?"
              [ family; link; call "eta" "The linear predictor." ]
              []
              (one "valid" "True when the predictor has a mean in range.")
              []
              [ "Whether the predictor {eta} has a mean in range is in {result}." ]
              []
          op
              "Glm.responseInterval"
              "Carries an interval on the linear predictor's scale to the mean's scale, each end through the inverse link."
              "What interval on the mean's scale does this predictor interval give?"
              [ family
                link
                call "centre" "The interval's centre, on the predictor's scale."
                call "lo" "The lower end, on the predictor's scale."
                call "hi" "The upper end, on the predictor's scale." ]
              []
              (result
                  "The interval on the mean's scale."
                  [ "lo", "The lower end, or none."; "hi", "The upper end, or none." ])
              [ "The interval is not symmetric about the mean; an end beyond the boundary of the mean's range is held at it." ]
              [ "The interval from {lo} to {hi} on the predictor's scale is {result} on the mean's." ]
              [ "that the interval is symmetric about the fitted mean" ]
          { op
                "Glm.fit"
                "Fits a generalised linear model of a response on the columns of a design under a family and a link, with prior weights and an offset, by iteratively reweighted least squares."
                "How does this response depend on these terms, under this family and link?"
                [ family; link; control; x; y; weights; offset ]
                glmRefusals
                { glmFit with
                    Diagnostics =
                        [ { Name = "iterations"
                            Meaning = "The iterations the fit took."
                            Healthy = "well below the control's cap"
                            Bands = [] } ]
                    Warnings = [ "A fit that stopped near the control's cap may be close to not converging." ] }
                [ "Gaussian under the identity link is one weighted least-squares solve; every other pair iterates under the control."
                  "An aliased column is reported, never given a coefficient."
                  "A coefficient is on the linear predictor's scale: its effect on the mean goes through the inverse link."
                  "The units of the response change no answer under Gaussian, gamma, inverse Gaussian, Tweedie and quasi-Poisson: measured from 1e-180 to 1e301, and under the inverse square link from 1e-154 to 1e154, where its linear predictor is a float. A fit whose mean, linear predictor or coefficient is past the largest float, or has lost its digits below the least normal one, is refused MeanOutOfRange, or Separation under the log link. It is not answered as zero."
                  "Counts have no units. Poisson refuses responses that are all far below one under the log link: from about 1e-12 in 25 iterations and 1e-23 in 50. The negative binomial does under the log link near 1e-200."
                  "Under Poisson or quasi-Poisson and the identity link, responses of zero can put the maximum of the likelihood where a fitted mean is zero. That is the edge of the range and no estimate: the fit is refused MeanOutOfRange, in every unit and at any cap, and the refusal names such a row. Where the maximum has every mean above zero the fit is answered."
                  "An answer is within a fifth of a standard error of a maximum of the likelihood, or sixteen roundings of the linear predictor. Under a link that is not canonical there can be more than one maximum, and it need not be the highest. Under Gaussian and the log link, where the likelihood is nearly level short of its maximum, one drawn panel stops 0.4 and 1.3 standard errors away."
                  "The standard errors are those at the answer. Where one is thousands of times its coefficient, as with groups of responses a million times apart under the inverse link, it can be off by a factor of two or three."
                  "One solve has the precision of one float. Responses about 1e13 times apart in one design can leave a coefficient or its standard error without a correct digit, and prior weights more than about 1e30 times apart can report a column of a full-rank design as aliased." ]
                [ "Under link {link}, the fitted coefficients are in {result}, after {iterations} iterations." ]
                [ causal
                  "that a coefficient is an effect on the mean's scale under a link that is not the identity" ] with
              Authored.Meaning.Assumes =
                  [ "the rows are independent given the terms"
                    "the family describes how the response varies about its mean" ] }
          op
              "Glm.nullDeviance"
              "The deviance of the null model: the intercept-only model with the same offset, or the offset alone without an intercept."
              "How much deviance is there before any term is fitted?"
              [ family
                link
                control
                call "intercept" "Whether the null model has an intercept."
                y
                weights
                offset ]
              glmRefusals
              (one "deviance" "The null deviance.")
              [ "Under any link but the identity with an offset, the null model is fitted, and shares the fit's refusals." ]
              [ "The null deviance is {result}." ]
              []
          op
              "Glm.robustStandardErrors"
              "The heteroskedasticity-consistent standard errors of a generalised linear model's fit, by the sandwich over its final iteration."
              "How precisely are these model coefficients estimated, without trusting the family's variance?"
              [ variant
                host "x" "the design the fit was fitted on"
                host "fit" "the model's fit" ]
              [ shapeMismatch "the design is the one the fit was fitted on"
                notFinite
                invalidWeight ]
              errors
              [ "The scores are stated in the fit's working weights and residuals, so the errors are free of the dispersion." ]
              [ "The robust standard errors of variant {variant} are in {result}." ]
              [] ]
