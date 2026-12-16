namespace Fuaran.Compute.Tests

// ============================================================================
//  Phase 629 — the drawn sample the distributions' accuracy and cost are
//  measured over (D629.1 item 9). Every draw is `Rng.uniform53` of
//  `Rng.ofSeed 629 <family index>`, so the sample is the same numbers on every
//  host and on every run.
//
//  For each family: `count` values, each with its parameters drawn over the
//  stated range and one probability, a third of them in the lower tail
//  (`10^(−12u)`), a third in the upper (`1 − 10^(−12u)`) and a third uniform.
//  The point is the family's own quantile at that probability, so the sample
//  reaches both tails to `1e-12` at every parameter drawn.
//
//    --distributions-measure-cases   the lines `distributions_reference.py check` reads
//    --distributions-cost            nanoseconds a value, by operation and family
//
//  Fable-clean: the node leg compiles this file and prints the same cost table
//  under `node LinearAlgebraNode.js --distributions-cost`.
// ============================================================================

open Fuaran.Compute.Elementary
open Fuaran.Compute.Distributions

module DistributionsSample =

    type private Held = DistributionsFamilyVectors.Held

    /// One drawn value: its family, its parameters in the case's order, and the probability drawn.
    type Drawn =
        { Family: string
          Parameters: float list
          P: float }

    /// `2^(lo + (hi − lo) u)`: log-uniform over `[2^lo, 2^hi]`.
    let private logUniform (g: Rng.Stream) (lo: float) (hi: float) : float =
        Elementary.pow 2.0 (lo + (hi - lo) * Rng.uniform53 g)

    let private uniform (g: Rng.Stream) (lo: float) (hi: float) : float = lo + (hi - lo) * Rng.uniform53 g

    /// A whole number in `lo .. hi`.
    let private whole (g: Rng.Stream) (lo: int) (hi: int) : float = float (lo + Rng.below g (hi - lo + 1))

    /// The families and the range each parameter is drawn over (D629.1 item 9 states them).
    let private families: (string * (Rng.Stream -> float list)) list =
        [ "Normal", (fun g -> [ uniform g -100.0 100.0; logUniform g -6.0 6.0 ])
          "LogNormal", (fun g -> [ uniform g -4.0 4.0; logUniform g -4.0 1.0 ])
          "Gamma", (fun g -> [ logUniform g -4.0 10.0; logUniform g -6.0 6.0 ])
          "Beta", (fun g -> [ logUniform g -4.0 8.0; logUniform g -4.0 8.0 ])
          "Weibull", (fun g -> [ logUniform g -2.0 4.0; logUniform g -6.0 6.0 ])
          "StudentT", (fun g -> [ logUniform g -2.0 10.0 ])
          "ChiSquare", (fun g -> [ logUniform g -2.0 10.0 ])
          "FisherF", (fun g -> [ logUniform g -2.0 10.0; logUniform g -2.0 10.0 ])
          "Uniform",
          (fun g ->
              let lower = uniform g -100.0 100.0
              [ lower; lower + logUniform g -6.0 6.0 ])
          "Bernoulli", (fun g -> [ uniform g 0.001 0.999 ])
          "Binomial", (fun g -> [ whole g 1 2000; uniform g 0.001 0.999 ])
          "Poisson", (fun g -> [ logUniform g -6.0 13.0 ])
          "NegativeBinomial", (fun g -> [ logUniform g -3.0 7.0; uniform g 0.02 0.98 ])
          "Geometric", (fun g -> [ uniform g 0.001 0.999 ])
          "Hypergeometric",
          (fun g ->
              let population = whole g 1 4000
              [ population; whole g 0 (int population); whole g 0 (int population) ]) ]

    /// A probability: the lower tail, the upper tail or the middle, by the draw's index.
    let private probability (g: Rng.Stream) (index: int) : float =
        let u = Rng.uniform53 g

        match index % 3 with
        | 0 -> Elementary.pow 10.0 (-12.0 * u)
        | 1 -> 1.0 - Elementary.pow 10.0 (-12.0 * u)
        | _ -> u

    /// `count` values of each family, in family order.
    let draw (count: int) : Drawn list =
        families
        |> List.mapi (fun index (family, parameters) ->
            let g = Rng.ofSeed 629L index

            List.init count (fun i ->
                let drawn = parameters g

                { Family = family
                  Parameters = drawn
                  P = probability g i }))
        |> List.concat

    let private held (d: Drawn) : Held =
        DistributionsFamilyVectors.held d.Family (d.Parameters |> List.map (fun v -> "", v))

    /// The operations measured, each as `(name, the answer at a drawn value)`. The point of a density,
    /// a distribution function and a survival function is the value's quantile at its probability.
    let private operations (d: Drawn) : (string * (unit -> float) * float list) list =
        match held d with
        | DistributionsFamilyVectors.Cont c ->
            let x = Continuous.quantile c d.P

            [ "Continuous.logPdf", (fun () -> Continuous.logPdf c x), [ x ]
              "Continuous.cdf", (fun () -> Continuous.cdf c x), [ x ]
              "Continuous.sf", (fun () -> Continuous.sf c x), [ x ]
              "Continuous.quantile", (fun () -> Continuous.quantile c d.P), [ d.P ] ]
        | DistributionsFamilyVectors.Disc c ->
            let q = Discrete.quantile c d.P
            let k = if q = q && q < 2147483647.0 then int q else 0

            [ "Discrete.logPmf", (fun () -> Discrete.logPmf c k), [ float k ]
              "Discrete.cdf", (fun () -> Discrete.cdf c k), [ float k ]
              "Discrete.sf", (fun () -> Discrete.sf c k), [ float k ]
              "Discrete.quantile", (fun () -> Discrete.quantile c d.P), [ d.P ] ]

    /// The lines `distributions_reference.py check` reads: `<op>/<family> <parameter bits> … <operand
    /// bits> <answer bits>`. A discrete quantile is an integer with no reference and is left out.
    let measureCases (count: int) : string list =
        draw count
        |> List.collect (fun d ->
            operations d
            |> List.filter (fun (name, _, _) -> name <> "Discrete.quantile")
            |> List.map (fun (name, answer, operands) ->
                String.concat
                    " "
                    ((name + "/" + d.Family)
                     :: (d.Parameters @ operands @ [ answer () ] |> List.map ElementaryVectors.hex))))

    /// Nanoseconds a value, by `<op>/<family>`: each operation run `repeats` times over the family's
    /// `count` drawn values, timed by `now` (milliseconds).
    let cost (now: unit -> float) (count: int) (repeats: int) : (string * float) list =
        draw count
        |> List.groupBy (fun d -> d.Family)
        |> List.collect (fun (family, drawn) ->
            let prepared = drawn |> List.map operations

            [ 0..3 ]
            |> List.map (fun slot ->
                let name, _, _ = List.item slot (List.head prepared)

                let thunks =
                    prepared
                    |> List.map (fun ops -> let _, f, _ = List.item slot ops in f)
                    |> Array.ofList

                let started = now ()
                let mutable sink = 0.0

                for _ in 1..repeats do
                    for f in thunks do
                        sink <- sink + f ()

                let elapsed = now () - started
                ignore sink
                name + "/" + family, elapsed * 1e6 / float (repeats * thunks.Length)))
