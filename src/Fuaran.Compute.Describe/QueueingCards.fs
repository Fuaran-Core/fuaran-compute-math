namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.Queueing` (compute#4, `D1000004.1`): one state where nobody waits (M/G/∞), an
/// open network and a closed network over a compute#2 chain, and the probability of a closed network's
/// occupancy. Every card states the model's three assumptions: arrivals at a constant rate, no contention
/// (every state has room for everyone, so nobody waits) and consumers who move independently of one another.
/// A chain, a list of rates or of mean stays, a network and an occupancy are values of the host program, which
/// a call cannot carry (`D1000001.1` item 4), so the host supplies them; a rate, a mean stay and a population
/// are call arguments. The answers are distributions and lists, so the cards carry no worked example: the law
/// vectors hold the answers.
module internal QueueingCards =

    open Author

    let private pinned =
        "a result as differing between hosts: every sum is formed in the stated order of states, the same bits on every host"

    let private assumes =
        [ "consumers arrive at a constant rate"
          "there is no contention: every state has room for everyone, so nobody waits"
          "consumers move independently of one another" ]

    let private refused (name: string) (statement: string) (remedy: string) = refusal name statement remedy

    let private chain =
        host "chain" "the chain whose moves say where a consumer goes at the end of each stay, built by Chain.ofMoves"

    let private meanStays =
        host "meanStays" "the mean stay in each state, one per state in the chain's stated order"

    let private network =
        host "network" "the closed network, built by ClosedNetwork.ofChain"

    let private occupancy =
        host "occupancy" "the number of consumers in each state, one per state in the stated order"

    let private stayCount =
        refused
            "StayCount"
            "there is one mean stay per state of the chain"
            "give one mean stay for each state, in the chain's stated order"

    let private invalidStay =
        refused
            "InvalidStay"
            "every mean stay is finite and not negative"
            "repair the mean stay of the state the refusal names"

    let private occupancyCount =
        refused
            "OccupancyCount"
            "the occupancy gives one number per state"
            "give one count for each state, in the stated order"

    let private op operation summary answers arguments refusals outputs rules say neverSay : Authored =
        let c = card operation summary answers

        { c with
            Meaning = { c.Meaning with Assumes = assumes }
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say (neverSay @ [ pinned ])
            Presentation = shown [ "the answer" ] }

    let private probabilityRules =
        [ "The probability is the multinomial mass: the population's factorial over the counts' factorials, times each share raised to its count, formed as a product of binomial masses in the stated order."
          "An occupancy whose counts are negative or do not sum to the population has probability zero." ]

    let authored: Authored list =
        [ op
              "InfiniteServer.numberPresent"
              "The distribution of the number present at one state where nobody waits (M/G/∞): arrivals at a constant rate, each staying a time of any distribution. In the steady state the number present is Poisson with mean the rate times the mean stay."
              "How many are present at once, and how likely is each number?"
              [ bounded "rate" "The arrival rate, consumers a period, from zero." (Some 0.0) None
                bounded "meanStay" "The mean stay, in periods, from zero." (Some 0.0) None ]
              [ refused
                    "InvalidRate"
                    "the arrival rate is finite and not negative"
                    "state the rate as a number of zero or more"
                refused
                    "InvalidMeanStay"
                    "the mean stay is finite and not negative"
                    "state the mean stay as a number of zero or more"
                refused
                    "TooMany"
                    "the mean number present, the rate times the mean stay, is at most two to the twenty-sixth"
                    "the Poisson family's distribution function is not answered beyond about eighty million; study a scaled population" ]
              (result
                  "The number present."
                  [ "distribution",
                    "The Poisson at the rate times the mean stay, or the point mass at zero where that product is zero; its mean, quantiles, masses and tails are the Discrete operations'." ])
              [ "The answer depends on the distribution of the stay only through its mean."
                "The mean number present is the rate times the mean stay (Little's law); the variance equals the mean." ]
              [ "At {rate} arrivals a period, each staying {meanStay} periods on average, the number present is {result}." ]
              [ "that the number present is always its mean: it varies about it as a Poisson does"
                "that the answer holds while arrivals are building up: it is the steady state" ]

          op
              "OpenNetwork.ofChain"
              "The numbers in the states of an open network where nobody waits: consumers enter the states from outside at constant rates, move between them as a chain says at the end of each stay, and leave through its ways out (states with no move out and a mean stay of zero). Each state's arrival rate comes from the external rates and the moves by state elimination with no subtraction, and the number in each state is an independent Poisson."
              "How many consumers are in each state of this market, and at what rate do they arrive and leave?"
              [ chain
                host "arrivals" "the external arrival rate into each state, one per state in the chain's stated order"
                meanStays ]
              [ refused
                    "ArrivalCount"
                    "there is one arrival rate per state of the chain"
                    "give one arrival rate for each state, in the chain's stated order"
                refused
                    "InvalidArrival"
                    "every arrival rate is finite and not negative"
                    "repair the arrival rate of the state the refusal names"
                stayCount
                invalidStay
                refused
                    "NoWayOut"
                    "every closed class of the chain is a way out: one state with no move out and a mean stay of zero"
                    "a set of states nobody who enters can leave has no steady state; add a way out of each class the refusal names"
                refused
                    "RateUnderflow"
                    "every state consumers reach has a share of those entering, and of the flow through the network, at or above the smallest normal number, and so does the flow passing outside"
                    "a rate that small would come back as zero or with too few digits; state the external rates and the chances of moving in units nearer one another, or drop the state the refusal names"
                refused
                    "RateOverflow"
                    "every arrival rate, and every rate leaving through a way out, is within the largest number"
                    "scale the arrival rates down"
                refused
                    "StateTooMany"
                    "each state's mean number present is at most two to the twenty-sixth"
                    "the Poisson family's distribution function is not answered beyond about eighty million; study a scaled population" ]
              (result
                  "The network."
                  [ "states", "The states consumers stay in, in the stated order."
                    "arrivalRates", "The total arrival rate at each state: its external rate plus the moves into it."
                    "present",
                    "The number in each state: Poisson with mean the arrival rate times the mean stay, independent of the others; the point mass at zero where that mean is zero."
                    "exits", "The ways out, in the stated order."
                    "departures", "The rate leaving through each way out; they sum to the external arrival rates." ])
              [ "A move from a state to itself begins a new stay there and counts as a new arrival."
                "Each stay is read only through its mean: any distribution of stay with the same mean gives the same answer."
                "The numbers in different states are independent." ]
              [ "In the steady state the numbers in the states are {result}." ]
              [ "that the network has reached these numbers from any start in any stated time: they are the steady state"
                "that consumers in different states are correlated: in this model they are not" ]

          op
              "ClosedNetwork.ofChain"
              "A closed network of a fixed population circulating for ever over a chain with one closed class, where nobody waits: each state's long-run share is its share of visits times its mean stay over the total, the number in each state is binomial over the population with that share, and the numbers together are multinomial."
              "How is this fixed population spread over the states in the long run?"
              [ chain
                bounded "population" "The number of consumers, from zero." (Some 0.0) None
                meanStays ]
              [ stayCount
                invalidStay
                refused "NegativePopulation" "the population is not negative" "state a population of zero or more"
                refused
                    "MultipleClosedClasses"
                    "the chain has one closed class"
                    "the long run depends on where the population starts; study each class alone"
                refused
                    "TotalStay"
                    "the mean time of a circuit, each state's share of visits times its mean stay, is at least the smallest normal number"
                    "give the states of the closed class mean stays above zero" ]
              (result
                  "The network."
                  [ "shares", "The long-run share of the population in each state, in the stated order."
                    "present", "The number in each state: binomial over the population with the state's share." ])
              [ "The shares are the semi-Markov long-run shares of the same chain with stays of these means, bit for bit."
                "Each stay is read only through its mean."
                "A state outside the closed class has a share of zero." ]
              [ "Of {population} consumers, the long-run shares are {result}." ]
              [ "that the numbers in the states are independent: they sum to the population" ]

          op
              "ClosedNetwork.logProbability"
              "The logarithm of the probability that a closed network's population is spread over its states as a stated occupancy."
              "How likely, on a logarithmic scale, is this exact spread of the population?"
              [ network; occupancy ]
              [ occupancyCount ]
              (result
                  "The logarithm of the probability."
                  [ "logProbability", "The natural logarithm of the probability." ])
              (probabilityRules
               @ [ "Each binomial mass is read from its saddle-point form, so the logarithm stays accurate where the probability itself underflows." ])
              [ "The natural logarithm of the probability of that spread is {result}." ]
              [ "that the most likely occupancy is likely: with a large population every single occupancy is improbable" ]

          op
              "ClosedNetwork.probability"
              "The probability that a closed network's population is spread over its states as a stated occupancy: the multinomial mass."
              "How likely is this exact spread of the population?"
              [ network; occupancy ]
              [ occupancyCount ]
              (result "The probability." [ "probability", "The probability of the occupancy." ])
              (probabilityRules
               @ [ "Where the probability is below the smallest number it underflows to zero; logProbability answers there." ])
              [ "The probability of that spread is {result}." ]
              [ "that the most likely occupancy is likely: with a large population every single occupancy is improbable" ] ]
