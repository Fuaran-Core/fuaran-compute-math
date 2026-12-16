namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Probability` (compute#2, `D1000002.1`): a discrete-time Markov chain built
/// from a table of moves or estimated from counted ones, and the operations over it. A chain, a table, a
/// start distribution and a list of states are values of the host program, which a call cannot carry
/// (`D1000001.1` item 4), so the host supplies them; a state's name, a number of periods, a seed and a stream
/// are call arguments. The operations' answers are lists and matrices, so the cards carry no worked example:
/// the law vectors hold the answers.
module internal ProbabilityCards =

    open Author

    let private pinned =
        "a result as differing between hosts: every sum is formed in the stated order of states, the same bits on every host"

    let private chain =
        host "chain" "the chain, built by Chain.ofMoves or Chain.estimate"

    let private states =
        host "states" "the states, in the order every row, column and answer is stated in"

    let private refused (name: string) (statement: string) (remedy: string) = refusal name statement remedy

    let private noStates =
        refused "NoStates" "the order of states is not empty" "state at least one state"

    let private duplicateState =
        refused "DuplicateState" "no state is named twice" "name each state once; the refusal names the repeat"

    let private unknownState =
        refused
            "UnknownState"
            "every state the data names is in the order of states"
            "add the state to the order, or correct the name the refusal gives"

    let private duplicateMove =
        refused "DuplicateMove" "the table holds one row for each move" "merge the rows of the move the refusal names"

    let private op operation summary answers arguments refusals outputs rules say neverSay : Authored =
        { card operation summary answers with
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say (neverSay @ [ pinned ])
            Presentation = shown [ "the answer" ] }

    let private periods =
        bounded "periods" "The number of periods, from zero." (Some 0.0) None

    let private shares (meaning: string) = result meaning [ "shares", meaning ]

    let private simulate: Authored =
        let drawn =
            op
                "Chain.simulate"
                "A seeded path of a chain from a start: one state a period, each period reading one uniform number of the pinned generator, so a seed and a stream replay the path on every host."
                "What path might the chain take from this start, replayably?"
                [ chain
                  call "start" "The state the path starts in."
                  periods
                  call "seed" "The seed."
                  bounded "stream" "The generator stream's index, from zero." (Some 0.0) None ]
                [ unknownState
                  refused "NegativePeriods" "the number of periods is not negative" "state zero or more periods"
                  refused "NegativeStream" "the stream index is not negative" "state a stream index of zero or more" ]
                (result "The path." [ "path", "The start, then one state a period." ])
                [ "Each period reads the stream's next uniform number and moves to the first state, in the stated order, at which the running sum of the current state's probabilities exceeds it."
                  "The shares of a long path approach the long-run shares; how closely depends on the chain's mixing." ]
                [ "From {start}, a path of {periods} periods is {result}." ]
                [ "that the path is the chain's most likely path: it is one draw" ]

        { drawn with Seed = Some "seed" }

    let authored: Authored list =
        [ op
              "Chain.ofMoves"
              "Builds a discrete-time Markov chain from a table of moves between states and their probabilities, checking that every state's probabilities are non-negative, finite and sum to one."
              "Is this table of moves a Markov chain, and which chain is it?"
              [ states
                host
                    "moves"
                    "the table of moves: from, to and probability; a pair the table does not list has probability zero" ]
              [ noStates
                duplicateState
                unknownState
                duplicateMove
                refused "NotFinite" "every probability is finite" "repair the probability of the move the refusal names"
                refused
                    "NegativeProbability"
                    "no probability is negative"
                    "repair the probability of the move the refusal names"
                refused
                    "RowSum"
                    "each state's probabilities sum to one within n times two to the minus fifty-two, for n states"
                    "correct the row of the state the refusal names; its sum is given" ]
              (result
                  "The chain."
                  [ "states", "The states, in the stated order."
                    "probabilities", "The transition probabilities, the row the state moved from." ])
              [ "A state's chance of staying is read only by the distribution after a number of periods and by a simulation; every other answer reads the moves out of a state, so a row's rounding never cancels."
                "The bound admits decimal probabilities that sum to one exactly, read into binary and summed; it admits nothing a renormalisation would be needed for." ]
              [ "The table is a Markov chain over the states in {result}." ]
              [ "that a row was renormalised: a row that does not sum to one is refused, never scaled" ]

          op
              "Chain.estimate"
              "Estimates a discrete-time Markov chain from counted moves: each probability is the count of a move divided by the total of moves out of its state."
              "What chain do these counted moves estimate?"
              [ states
                host "tallies" "the counted moves: from, to and the number of moves observed" ]
              [ noStates
                duplicateState
                unknownState
                duplicateMove
                refused "NegativeCount" "no count is negative" "repair the count of the move the refusal names"
                refused
                    "NoMovesOut"
                    "every state has at least one counted move out"
                    "count the moves out of the state the refusal names, or leave the state out" ]
              (result
                  "The estimated chain."
                  [ "states", "The states, in the stated order."
                    "probabilities", "The estimated transition probabilities." ])
              [ "The estimate is the maximum-likelihood one: the observed share of each move among the moves out of its state."
                "A state never observed to leave is refused rather than given a row of zeros or a stay of one." ]
              [ "The counted moves estimate the chain in {result}." ]
              [ "that an estimated probability is known exactly: it is a share of a sample, and a small count gives a rough one" ]

          op
              "Chain.states"
              "The states of a chain, in their stated order."
              "Which states has this chain, and in what order?"
              [ chain ]
              []
              (result "The states." [ "states", "The states, in the stated order." ])
              []
              [ "The chain's states are {result}." ]
              []

          op
              "Chain.moves"
              "A chain as a table: one move for every pair of states with a probability above zero, row by row in the stated order."
              "What table of moves is this chain?"
              [ chain ]
              []
              (result
                  "The table."
                  [ "from", "The state moved from."
                    "to", "The state moved to."
                    "probability", "The move's probability." ])
              [ "Building a chain from this table over the same states gives the same chain, bit for bit." ]
              [ "The chain's moves are in {result}." ]
              []

          op
              "Chain.matrix"
              "A chain's transition probabilities as a matrix: the row is the state moved from, the column the state moved to."
              "What is this chain's transition matrix?"
              [ chain ]
              []
              (result "The matrix." [ "matrix", "The transition probabilities, rows and columns in the stated order." ])
              []
              [ "The chain's transition matrix is in {result}." ]
              []

          op
              "Chain.distributionAfter"
              "The distribution over the states after a number of periods from a stated start: one product of the shares by the transition probabilities a period."
              "Where is the chain likely to be after this many periods, from this start?"
              [ chain
                host "start" "the start distribution, one share per state in the stated order"
                periods ]
              [ refused "NegativePeriods" "the number of periods is not negative" "state zero or more periods"
                refused
                    "StartLength"
                    "the start holds one share per state"
                    "give one share for each state, in the stated order"
                refused
                    "InvalidStart"
                    "every start share is finite and not negative"
                    "repair the share of the state the refusal names"
                refused
                    "StartSum"
                    "the start shares sum to one within n times two to the minus fifty-two"
                    "correct the start so that it sums to one" ]
              (shares "The share of each state after the periods, in the stated order.")
              [ "Each period's share of a state is summed over the states moved from, in the stated order, from zero."
                "The answer is not renormalised: its sum drifts from one by a rounding a period at most."
                "To continue a run, ask for the whole number of periods from the original start: the answer is the same bits as the run continued." ]
              [ "After {periods} periods the chain's distribution is {result}." ]
              [ "that the distribution after many periods is the long-run share of a periodic chain: it cycles, and does not settle" ]

          op
              "Chain.closedClasses"
              "The closed classes of a chain: each set of states that reach one another and lead nowhere else."
              "Which groups of states does this chain end up in and never leave?"
              [ chain ]
              []
              (result
                  "The closed classes."
                  [ "classes",
                    "Each class's states, in the stated order, the classes in the order of their first states." ])
              [ "A state outside every closed class is transient: the chain leaves it for good."
                "A chain with one closed class has one long-run share; with more, the long run depends on where it starts." ]
              [ "The chain's closed classes are {result}." ]
              []

          op
              "Chain.stationary"
              "The long-run share of time in each state, by eliminating one state at a time with no subtraction (Grassmann, Taksar and Heyman)."
              "What share of the time does this chain spend in each state in the long run?"
              [ chain ]
              [ refused
                    "MultipleClosedClasses"
                    "the chain has one closed class"
                    "the long run depends on the start; ask for the distribution after a number of periods, or study each class alone" ]
              (shares "The long-run share of each state, in the stated order; zero at every transient state.")
              [ "A share is the fraction of periods spent in the state over a long run, which is also the stationary distribution: a distribution that one period leaves unchanged."
                "A periodic chain is answered: its shares are the long-run fractions of time, and the distribution after n periods cycles about them rather than settling to them."
                "Each share keeps its relative accuracy, however small, on a chain whose probabilities span many orders of magnitude, nearly decomposable chains included." ]
              [ "In the long run the chain spends the shares {result} of its time in its states." ]
              [ "that a share is the probability of the state at a given future period: that is the distribution after a number of periods"
                "that the chain has settled to these shares from its start in any stated number of periods" ]

          op
              "Chain.absorption"
              "For a chain with absorbing states, the expected visits to each transient state, the probability of ending in each absorbing state and the expected periods before absorption, by the same elimination."
              "Where does this chain end up, how likely is each end, and how long does it take?"
              [ chain ]
              [ refused
                    "NoAbsorbingState"
                    "at least one state is absorbing: every move out of it is zero"
                    "use the long-run shares for a chain that is never absorbed"
                refused
                    "Unreachable"
                    "every transient state can reach an absorbing state"
                    "the chain stays for ever among the states the refusal begins with; make them absorbing or give them a way out" ]
              (result
                  "The absorbing answers."
                  [ "transient", "The transient states, the rows of every answer."
                    "absorbing", "The absorbing states, the columns of the probabilities."
                    "expectedVisits", "The expected periods in each transient state from each, counting the start."
                    "probabilities", "The probability of absorption in each absorbing state from each transient one."
                    "expectedSteps", "The expected periods before absorption from each transient state." ])
              [ "A rare absorption keeps its accuracy: no pivot is formed as one minus a probability of staying." ]
              [ "The absorbing answers are in {result}." ]
              [ "that absorption takes the expected number of periods: the number varies about it" ]

          op
              "Chain.passageTimes"
              "The expected number of periods to reach a target state from each state, and at the target the expected periods to return to it."
              "How long, on average, until the chain reaches this state from each state?"
              [ chain; call "target" "The state to reach." ]
              [ unknownState
                refused
                    "Unreachable"
                    "every state can reach the target"
                    "the target is never reached from the state the refusal names; the expected time is infinite" ]
              (result
                  "The expected times."
                  [ "times",
                    "The expected periods to reach the target from each state, in the stated order; at the target, the expected periods to return." ])
              [ "On a chain with one closed class holding the target, the return time to the target is the reciprocal of its long-run share."
                "From the consumer cycle's states the target just bought answers the expected time to the next purchase." ]
              [ "The expected periods to reach {target} from each state are {result}." ]
              [ "that the target is reached in the expected number of periods: the time varies about it" ]

          simulate ]
