namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Solvers`, one per row of `SolversOperations.exactness`. Read against the
/// decision that governs the package (`DECISIONS.md` D77 of the repository the package was cut from): a
/// solver's own arithmetic is pinned, a cap reached is `NotConverged` and never a convergence, every
/// refusal is named, and the caller's functions carry their own exactness.
module internal SolversCards =

    open Author

    let private stopped =
        result
            "Where the run stopped."
            [ "state", "The point (or state) the run stopped at."
              "value", "The function or objective value there."
              "iterations", "The iterations the run took."
              "arm", "What stopped it: AbsoluteStep, RelativeChange, Bracket or ExactZero; never Cap." ]

    let private ruleInvalid =
        refusal
            "RuleInvalid"
            "the stopping rule is one a solver can run"
            "state a cap of at least one and a finite, non-negative tolerance"

    let private bracketInvalid =
        refusal
            "BracketInvalid"
            "the ends are finite and in order, and the function changes sign between them"
            "choose ends whose function values have opposite signs"

    let private notFinite =
        refusal
            "NotFinite"
            "the function answers a finite value at every point the solver evaluates"
            "narrow the bracket away from the point the refusal names"

    let private notConverged =
        refusal
            "NotConverged"
            "the run stops on its test before the cap"
            "raise the cap or loosen the tolerance; the refusal carries the last state"

    let private rule =
        host "rule" "the stopping rule: a cap on iterations and one termination test"

    let private test =
        host
            "test"
            "a termination test: an absolute step, a relative change against a floor, a bracket width in units in the last place, or a value of exactly zero"

    let private sameBits =
        "a result as differing between hosts when the caller's functions are pinned: the solver's own arithmetic answers the same bits everywhere"

    let authored: Authored list =
        [ { card
                "StoppingRule.create"
                "Builds the stopping rule every solver takes: a cap on the number of iterations and one termination test."
                "What rule should an iterative solver stop on?" with
              Arguments = [ call "cap" "The most iterations the solver may take."; test ]
              Outputs = result "The rule." [ "cap", "The cap."; "test", "The test." ]
              Interpretation =
                  reading
                      [ "The rule is not checked here; a solver refuses a rule that is not valid as RuleInvalid."
                        "Reaching the cap is never a convergence: a run that reaches it is refused as NotConverged." ]
                      [ "The solver stops after at most {cap} iterations, or earlier when its test is met." ]
                      [ "that a run which stopped at the cap converged" ]
              Presentation = shown [ "the cap and the test" ] }

          { card
                "StoppingRule.valid"
                "Says whether a solver can run a stopping rule: a cap of at least one, and a tolerance, floor and unit count that are finite and not negative, with a floor above zero."
                "Can a solver run this stopping rule?" with
              Arguments = [ rule ]
              Outputs = result "Whether the rule is valid." [ "valid", "True when a solver can run the rule." ]
              Interpretation =
                  reading
                      [ "A rule that is not valid is refused by every solver as RuleInvalid before any function is evaluated." ]
                      [ "Whether the rule can be run is in {result}." ]
                      [ "that a valid rule guarantees convergence" ]
              Presentation = shown [ "the verdict" ] }

          { card
                "StoppingRule.armOf"
                "Names the arm a termination test answers when it stops a run."
                "Which stopping arm does this test report?" with
              Arguments = [ test ]
              Outputs = result "The arm." [ "arm", "AbsoluteStep, RelativeChange, Bracket or ExactZero." ]
              Interpretation =
                  reading
                      [ "The cap has its own arm, Cap, which no test answers and which marks a run that did not converge." ]
                      [ "The test stops a run on the arm in {result}." ]
                      [ "that the Cap arm is a convergence" ]
              Presentation = shown [ "the arm" ] }

          { card
                "StoppingRule.bracketWithin"
                "Says whether a bracket is at most a given number of units in the last place of its larger end wide."
                "Is this bracket narrow enough to stop on?" with
              Arguments =
                  [ call "ulps" "The width allowed, in units in the last place of the larger end."
                    call "lo" "The lower end."
                    call "hi" "The upper end." ]
              Outputs =
                  result
                      "Whether the bracket is within the width."
                      [ "within", "True when hi − lo is at most ulps units of the larger end." ]
              Interpretation =
                  reading
                      [ "A unit is measured at the top of the larger end's binade: the width is compared with ulps × 2⁻⁵² × max(|lo|, |hi|), the product formed left to right." ]
                      [ "Whether the bracket from {lo} to {hi} is within {ulps} units is in {result}." ]
                      [ "that a narrow bracket holds a root without a sign change at its ends" ]
              Presentation = shown [ "the verdict" ] }

          { card
                "StoppingRule.stops"
                "Says whether a termination test stops a run that moved from one value to another by a given step, with a given bracket."
                "Does this test stop the run at this iteration?" with
              Arguments =
                  [ test
                    call "previous" "The value before the iteration."
                    call "current" "The value after it."
                    call "step" "The step the iteration took."
                    call "lo" "The bracket's lower end."
                    call "hi" "The bracket's upper end." ]
              Outputs = result "Whether the test stops the run." [ "stops", "True when the test is met." ]
              Interpretation =
                  reading
                      [ "An absolute step stops when |step| is at most the tolerance; a relative change when |current − previous| / (|current| + floor) is below it; a bracket width when the bracket is within the units stated."
                        "ExactZero answers false here: a solver reads a zero of its own function before it reads the rule." ]
                      [ "Whether the test stops a run moving from {previous} to {current} is in {result}." ]
                      [ "that a test which stops a run has found an exact root" ]
              Presentation = shown [ "the verdict" ] }

          { card
                "StoppingRule.rises"
                "Says whether an objective that moved from one value to another rose, as the rule's test would see it."
                "Did the objective rise, by this test's own comparison?" with
              Arguments =
                  [ test
                    call "previous" "The objective before the step."
                    call "current" "The objective after it." ]
              Outputs =
                  result "Whether the objective rose." [ "rises", "True when the test reads the change as a rise." ]
              Interpretation =
                  reading
                      [ "A rise is the test's own comparison over the signed change, so a change too small for the test to see is not a rise." ]
                      [ "Whether the objective rose from {previous} to {current} is in {result}." ]
                      [ "that no rise means the objective fell" ]
              Presentation = shown [ "the verdict" ] }

          { card
                "Root.bisect"
                "Finds a root of a function between two ends where it changes sign, by halving the bracket until the stopping rule is met."
                "Where does this function cross zero between these two ends?" with
              Authored.Meaning.Assumes = [ "the function is continuous between the ends and changes sign once" ]
              Authored.Applicability.DoesNotApply =
                  [ "the function has the same sign at both ends"
                    "the function is not continuous between the ends" ]
              Authored.Applicability.Alternatives =
                  [ instead
                        "compute.solvers.root.bracketed-newton"
                        "the function's derivative is available and fewer iterations matter" ]
              Arguments =
                  [ rule
                    host "f" "the function whose root is sought, of one number"
                    call "lo" "The lower end of the bracket."
                    call "hi" "The upper end of the bracket." ]
              Refusals = [ ruleInvalid; bracketInvalid; notFinite; notConverged ]
              Outputs = stopped
              Interpretation =
                  reading
                      [ "Each iteration evaluates the midpoint and keeps the half whose ends still differ in sign; a zero at the midpoint stops the run at once."
                        "The arm says what stopped the run; a bracket with no float strictly inside it stops on Bracket." ]
                      [ "The root between {lo} and {hi} is the state in {result}, reached in the iterations it reports." ]
                      [ "that the root is unique when the function changes sign more than once"
                        sameBits ]
              Presentation = shown [ "the root, its value and the iterations" ] }

          { card
                "Root.bracketedNewton"
                "Finds a root by Newton's method kept inside a bracket: each Newton step that leaves the bracket, or a narrowing that falls short of the stated fraction, is replaced by the midpoint."
                "Where does this function cross zero, given its derivative?" with
              Authored.Meaning.Assumes =
                  [ "the function changes sign between the ends"
                    "the derivative the host supplies is the function's own" ]
              Authored.Applicability.DoesNotApply = [ "the function has the same sign at both ends" ]
              Authored.Applicability.Alternatives =
                  [ instead "compute.solvers.root.bisect" "no derivative is available" ]
              Arguments =
                  [ rule
                    bounded
                        "shrink"
                        "The fraction of the bracket's width a narrowing must reach for Newton to be taken next."
                        (Some 0.0)
                        (Some 1.0)
                    host "fdf" "the function and its derivative at a point, as a pair"
                    call "lo" "The lower end of the bracket."
                    call "hi" "The upper end of the bracket."
                    call "x0" "The start, strictly inside the bracket." ]
              Refusals = [ ruleInvalid; bracketInvalid; notFinite; notConverged ]
              Outputs = stopped
              Interpretation =
                  reading
                      [ "A shrink outside (0, 1] is refused as RuleInvalid, and a start not strictly inside the bracket as BracketInvalid."
                        "A zero at an end is answered at once, in zero iterations, on ExactZero." ]
                      [ "The root between {lo} and {hi}, started from {x0}, is the state in {result}." ]
                      [ "that every iteration took a Newton step"; sameBits ]
              Presentation = shown [ "the root, its value and the iterations" ] }

          { card
                "Root.integerSearch"
                "Finds the smallest integer in a range at which a function that does not fall reaches a target, by halving the range."
                "What is the smallest integer at which this value reaches the target?" with
              Authored.Meaning.Assumes = [ "the function does not fall as the integer rises" ]
              Arguments =
                  [ host "g" "the function of an integer that does not fall as the integer rises"
                    call "target" "The value to reach."
                    call "lo" "The lowest integer considered."
                    call "hi" "The highest integer considered." ]
              Refusals =
                  [ refusal
                        "BracketInvalid"
                        "the range is in order, at most a 32-bit width, and the function reaches the target at its top"
                        "widen the range upward until the function reaches the target at its top" ]
              Outputs = stopped
              Interpretation =
                  reading
                      [ "The search takes at most thirty-one halvings and no stopping rule; it stops on Bracket."
                        "A value that is not a number counts as not reaching the target." ]
                      [ "The smallest integer from {lo} to {hi} reaching {target} is the state in {result}." ]
                      [ "a result for a function that falls somewhere in the range" ]
              Presentation = shown [ "the integer and the value there" ] }

          { card
                "Minimise.goldenSection"
                "Finds a minimum of a function of one number between two ends by golden-section search, narrowing the bracket by the golden ratio each iteration."
                "Where is this function smallest between these two ends?" with
              Authored.Meaning.Assumes = [ "the function has one minimum between the ends" ]
              Authored.Applicability.DoesNotApply = [ "the function has several minima between the ends" ]
              Authored.Applicability.Alternatives = []
              Arguments =
                  [ rule
                    host "f" "the function to minimise, of one number"
                    call "lo" "The lower end of the bracket."
                    call "hi" "The upper end of the bracket." ]
              Refusals = [ ruleInvalid; bracketInvalid; notFinite; notConverged ]
              Outputs = stopped
              Interpretation =
                  reading
                      [ "Of two interior points, the bracket keeps the side of the smaller value; a tie keeps the upper side." ]
                      [ "The minimum between {lo} and {hi} is at the state in {result}, with the value it reports." ]
                      [ "that the minimum found is the global minimum when the function has several"
                        sameBits ]
              Presentation = shown [ "the minimiser, the minimum and the iterations" ] }

          { card
                "Damped.iterate"
                "Runs an accept-or-halve iteration, the loop of an iteratively reweighted fit: each proposed step is accepted when admissible and the objective does not rise, and otherwise halved toward the current state a stated number of times."
                "Where does this damped iteration settle?" with
              Authored.Meaning.Assumes =
                  [ "the host's step, admissibility test, objective and midpoint describe one problem" ]
              Arguments =
                  [ rule
                    host
                        "problem"
                        "the problem: its step, its admissibility test, its objective, its midpoint and the number of halvings allowed"
                    host "start" "the state the iteration starts from" ]
              Refusals =
                  [ ruleInvalid
                    notConverged
                    refusal
                        "StepRefused"
                        "the step proposes a candidate"
                        "repair the state the problem's step refused; the refusal carries its reason"
                    refusal
                        "HalvingExhausted"
                        "a failed candidate is accepted within the halvings allowed"
                        "allow more halvings or start nearer a solution; the refusal names the iteration" ]
              Outputs = stopped
              Interpretation =
                  reading
                      [ "A bracket-width test reads no objective and is refused as RuleInvalid, as is a negative number of halvings."
                        "The answer's state is the last accepted state and its value the objective there." ]
                      [ "The iteration settled at the state in {result}, after the iterations it reports." ]
                      [ "that a run refused as HalvingExhausted is close to a solution"; sameBits ]
              Presentation = shown [ "the settled state, its objective and the iterations" ] } ]
