namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Probability` (compute#2, `D1000002.1`): a discrete-time Markov chain built
/// from a table of moves or estimated from counted ones, and the operations over it; and (compute#3,
/// `D1000003.1`) stays, semi-Markov processes and renewal processes. A stay and a process are values of the
/// host program too, and a renewal question's start (`Fresh` or `Steady`) is a call argument. A chain, a table, a
/// start distribution and a list of states are values of the host program, which a call cannot carry
/// (`D1000001.1` item 4), so the host supplies them; a state's name, a number of periods, a seed and a stream
/// are call arguments. The operations' answers are lists and matrices, so the cards carry no worked example:
/// the law vectors hold the answers. The Sobol and Halton sequences (compute#11, `D1000011.1`) take an index and
/// a number of dimensions, both call arguments, and answer a point.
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

    let private stay = host "stay" "the stay, built by Stay.ofPeriods or Stay.geometric"

    let private semiMarkov =
        host "semiMarkov" "the semi-Markov process, built by SemiMarkov.ofChain"

    let private renewalStart =
        call
            "start"
            "Fresh: an event has just happened at period zero; Steady: the process has run for ever and is observed at a period chosen without regard to its events."

    let private invalidStay =
        refused
            "InvalidStay"
            "every probability of a stay is finite and not negative"
            "repair the probability at the number of periods the refusal names"

    let private staySum =
        refused
            "StaySum"
            "the probabilities of a stay sum to one within k times two to the minus fifty-two, for k listed periods"
            "correct the probabilities so that they sum to one; their sum is given"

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

    // ---- compute#11 (D1000011.1): the quasi-random sequences ----------------------------------------------

    let private negativeIndex =
        refused
            "NegativeIndex"
            "the index is not negative"
            "use an index of zero or more; the first point is index zero"

    let private noDimensions =
        refused "NoDimensions" "the point has at least one dimension" "ask for one or more dimensions"

    let private beyondTable =
        refused
            "DimensionsBeyondTable"
            "the point has at most 1000 dimensions"
            "ask for 1000 dimensions or fewer; the refusal names the highest"

    /// A sequence's card: the index and the number of dimensions are call arguments, and the answer is a point.
    let private sequence operation summary answers (highestIndex: float) refusals rules say neverSay : Authored =
        { card operation summary answers with
            Arguments =
                [ bounded "index" "The index of the point, from zero." (Some 0.0) (Some highestIndex)
                  bounded "dimensions" "The number of dimensions, from one to 1000." (Some 1.0) (Some 1000.0) ]
            Refusals = refusals
            Outputs =
                result "The point." [ "point", "The coordinates in the unit interval, the first dimension first." ]
            Interpretation =
                reading
                    rules
                    say
                    (neverSay
                     @ [ "a result as differing between hosts: every coordinate is formed from integers in one order, the same bits on every host" ])
            Presentation = shown [ "the answer" ] }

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

          simulate

          // compute#3 (D1000003.1): stays, semi-Markov and renewal processes.
          op
              "Stay.ofPeriods"
              "Builds the distribution of the length of a stay in a state from its probabilities over whole periods, checking that a stay lasts at least one period and that the probabilities are finite, not negative and sum to one."
              "Is this a distribution of the length of a stay, and what is its mean?"
              [ host "probabilities" "the probability of a stay of each number of periods, from zero periods up" ]
              [ invalidStay
                refused
                    "ZeroStay"
                    "a stay of zero periods has probability zero"
                    "a stay lasts at least one period; move the probability at zero periods to one or more"
                staySum ]
              (result "The stay." [ "mean", "The mean length of the stay, in periods." ])
              [ "A stay longer than the list has probability zero, so a listed stay always has a finite mean."
                "The mean is each length times its probability, summed from the shortest stay." ]
              [ "The stay has a mean of {result} periods." ]
              [ "that the probabilities were renormalised: a list that does not sum to one is refused, never scaled" ]

          op
              "Stay.geometric"
              "Builds the geometric stay: the same chance of leaving at the end of every period, so the time already spent says nothing about the time left. A Markov chain's stay in a state is this stay."
              "What is the stay that leaves with this chance each period?"
              [ bounded
                    "leave"
                    "The chance of leaving at the end of each period, at most one and large enough that one over it is a finite number (above two to the minus 1024)."
                    (Some 0.0)
                    (Some 1.0) ]
              [ refused
                    "InvalidLeave"
                    "the chance of leaving is a number from zero to one"
                    "state the chance of leaving as a probability"
                refused
                    "InfiniteMean"
                    "the mean, one over the chance of leaving, is a finite number: the chance is above two to the minus 1024"
                    "a stay that never ends, or whose mean is beyond the largest number, has no finite mean; make the state absorbing in the chain instead" ]
              (result "The stay." [ "mean", "The mean length of the stay, one over the chance of leaving." ])
              [ "A stay of k periods has probability leave times (1 − leave) to the power k − 1." ]
              [ "A stay leaving with chance {leave} a period has a mean of {result} periods." ]
              [ "that a consumer's time already spent in the state shortens the time left: under this stay it does not" ]

          op
              "Stay.mean"
              "The mean length of a stay, in periods."
              "How long, on average, does this stay last?"
              [ stay ]
              []
              (result "The mean." [ "mean", "The mean length of the stay, in periods." ])
              [ "The long-run shares of a semi-Markov process read each stay only through this mean." ]
              [ "The stay lasts {result} periods on average." ]
              [ "that every stay lasts the mean: stays vary about it" ]

          op
              "SemiMarkov.ofChain"
              "Builds a semi-Markov process: a chain says where the process goes when a stay ends, and a stay per state, a distribution the caller chooses, says how long it lasts there."
              "Is this chain with these stays a semi-Markov process?"
              [ chain; host "stays" "the stays, one per state in the chain's stated order" ]
              [ refused
                    "StayCount"
                    "there is one stay per state of the chain"
                    "give one stay for each state, in the chain's stated order" ]
              (result "The process." [ "states", "The states, in the stated order." ])
              [ "A move from a state to itself begins a new stay there."
                "With geometric stays the process is a Markov chain; with stays of one period it is the chain itself." ]
              [ "The chain with these stays is the semi-Markov process over {result}." ]
              [ "that a stay depends on where the process came from or goes next: each state has one stay" ]

          op
              "SemiMarkov.stationary"
              "The long-run share of time in each state, in closed form: the chain's long-run share of visits to the state times its mean stay, over the total of those products."
              "What share of the time does this process spend in each state in the long run?"
              [ semiMarkov ]
              [ refused
                    "MultipleClosedClasses"
                    "the chain has one closed class"
                    "the long run depends on the start; ask for the shares over time, or study each class alone" ]
              (shares "The long-run share of each state, in the stated order; zero at every transient state.")
              [ "Each stay is read only through its mean: two processes with the same moves and the same mean stays have the same shares, bit for bit."
                "A periodic process is answered: its shares are the long-run fractions of time, and the shares over time cycle about them rather than settling." ]
              [ "In the long run the process spends the shares {result} of its time in its states." ]
              [ "that the shares tell how long a stay lasts: processes with very different stays of the same mean have the same shares"
                "that the process has settled to these shares from its start in any stated number of periods" ]

          op
              "SemiMarkov.sharesOverTime"
              "The share in each state at each period from zero to a stated horizon, a stay beginning in each state at period zero with the stated shares: the Markov renewal recursion, each step a direct convolution."
              "Where is the process likely to be at each period up to this horizon, from this start?"
              [ semiMarkov
                host "start" "the start distribution: the share of a stay beginning in each state at period zero"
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
              (result
                  "The shares over time."
                  [ "shares", "A row a period from zero to the horizon, a column a state in the stated order." ])
              [ "At period zero each state's share is the start: a stay begins there."
                "Where the process is aperiodic the rows approach the long-run shares; where it is periodic they cycle."
                "The cost grows with the states and with the square of the periods; the answer is not renormalised." ]
              [ "Over {periods} periods the process's shares are {result}." ]
              [ "that the last row is the long-run share: it is the share at that period from this start" ]

          op
              "Renewal.expectedEvents"
              "The expected number of events in each period range from one to t, for t from zero to a horizon, of a renewal process: events separated by independent stays with one distribution, from a fresh start or in the steady state."
              "How many events are expected by each period?"
              [ renewalStart; stay; periods ]
              [ refused "NegativePeriods" "the number of periods is not negative" "state zero or more periods" ]
              (result
                  "The expected events."
                  [ "expected", "The expected number of events in periods one to t, for each t from zero." ])
              [ "From a fresh start an event has just happened at period zero, and is not counted; in the steady state the expected count is t over the mean stay."
                "Where the stay is aperiodic the fresh start's count approaches the steady state's plus a constant." ]
              [ "By each period the expected events are {result}." ]
              [ "that exactly the expected number of events happen: the count varies about it" ]

          op
              "Renewal.timeToNext"
              "The distribution of the number of periods to the next event of a renewal process, from a fresh start or in the steady state."
              "How long until the next event, and how likely is each wait?"
              [ renewalStart; stay; periods ]
              [ refused "NegativePeriods" "the number of periods is not negative" "state zero or more periods" ]
              (result
                  "The distribution."
                  [ "probabilities",
                    "The chance that the next event is k periods away, for k from zero to the horizon; zero at zero." ])
              [ "From a fresh start the wait is the stay itself; in the steady state the chance of a wait of k periods is the chance of a stay lasting more than k − 1 periods over the mean stay."
                "A geometric stay waits the same from a fresh start and in the steady state: it is memoryless." ]
              [ "The chances of waiting each number of periods are {result}." ]
              [ "that an observer arriving at a random time waits half a mean stay: the steady state's wait is longer, by the inspection paradox" ]

          // compute#11 (D1000011.1): the Sobol and Halton sequences.
          sequence
              "Sobol.point"
              "The point of the Sobol sequence at an index, over the first dimensions: unscrambled, in Gray-code order, with the direction numbers of Joe and Kuo (2008, new-joe-kuo-6.21201) in the order of their table."
              "Which evenly spread point of the unit cube comes at this index of the Sobol sequence?"
              1073741823.0
              [ negativeIndex
                refused
                    "IndexBeyondLimit"
                    "the index is at most two to the thirty, less one"
                    "use an index below two to the thirty; the refusal names the highest"
                noDimensions
                beyondTable ]
              [ "Each coordinate is a whole multiple of two to the minus thirty, formed from integers and scaled exactly: nothing is rounded."
                "Every aligned block of two to the m points, starting at a multiple of two to the m, puts exactly one point in each interval of width two to the minus m in each dimension."
                "Index zero is the origin in every dimension, and index one is one half in every dimension. The sequence starts at index zero: dropping the origin breaks the balance of every block that holds it. A quantile function maps a zero coordinate to minus infinity, so a caller transforming points through a quantile starts at index one, or replaces the zero."
                "The highest dimension is 1000, the vendored rows of the table; the highest index is two to the thirty, less one."
                "Nothing is skipped, leapt over or scrambled: no initial points are discarded and no random shift or digit scramble is applied." ]
              [ "The Sobol point at index {index} over {dimensions} dimensions is {result}." ]
              [ "that the points are random: they are a fixed sequence, and an average over them has no sampling error to quote"
                "that the coordinates are independent across dimensions" ]

          sequence
              "Halton.point"
              "The point of the Halton sequence at an index, over the first dimensions: in each dimension the radical inverse of the index in its own prime, the first 1000 primes in order, unscrambled."
              "Which evenly spread point of the unit cube comes at this index of the Halton sequence?"
              2147483647.0
              [ negativeIndex; noDimensions; beyondTable ]
              [ "Each coordinate is the exact fraction of the index's reflected digits over a power of its prime, both integers formed exactly, rounded once to the nearest double."
                "Index zero is the origin in every dimension. The sequence starts at index zero; a quantile function maps a zero coordinate to minus infinity, so a caller transforming points through a quantile starts at index one."
                "High dimensions are poorly filled: two neighbouring primes step almost together until the index passes them. Over the first 1000 points, dimensions 100 and 101 (primes 541 and 547) have a correlation of 0.96, where dimensions 1 and 2 have -0.002; over the first 4096 it is still 0.77. Prefer Sobol beyond a few tens of dimensions."
                "The highest dimension is 1000, the first 1000 primes (the last 7919); the highest index is two to the thirty-one, less one, the largest the call carries."
                "Nothing is skipped, leapt over or scrambled: no initial points are discarded and no random permutation of digits is applied." ]
              [ "The Halton point at index {index} over {dimensions} dimensions is {result}." ]
              [ "that the points are random: they are a fixed sequence, and an average over them has no sampling error to quote"
                "that the high dimensions are evenly filled over few points" ] ]
