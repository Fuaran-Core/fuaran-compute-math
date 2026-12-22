namespace Fuaran.Compute.Tests

// ============================================================================
//  Phase 632 — the regression law vectors: the streaming least-squares
//  kernel's authored hard inputs, each answer computed by calling
//  Fuaran.Compute.Regression, rendered through the substrate's one corpus
//  writer into `conformance/laws/regression-laws.json`.
//
//  The cases left `LinearAlgebraVectors` with the code they exercise (Phase
//  591's accumulator, fit and wire form), each row unchanged, and render
//  through that module's cells, so a row reads exactly as it did there.
//
//  Fable-clean: the node leg (LinearAlgebraNode/) compiles this file and
//  renders the same document under JavaScript, and the suite holds the two
//  renderings and the committed file equal.
// ============================================================================

open System
open Fuaran.Core
open Fuaran.Compute.LinearAlgebra
open Fuaran.Compute.Regression

module RegressionVectors =

    module LA = LinearAlgebraVectors

    /// The file this family is written to under `laws/`.
    let fileName = "regression-laws.json"

    /// The rows `x`, `y` and weights `w` folded into an empty accumulator by `addRows`.
    let private accumulate (c: LA.Case) : Result<QRAccumulator, LinAlgError> =
        let x = LA.mat c "x"

        QRAccumulator.empty x.Cols
        |> QRAccumulator.addRows x (LA.vec c "y") (LA.vec c "w")

    let private accumulatorCell (acc: QRAccumulator) : CorpusCell =
        CorpusCell.Row
            [ "r", LA.matrixCell (QRAccumulator.r acc)
              "qty", LA.vecCell (QRAccumulator.qty acc)
              "rss", CorpusFile.str (LA.hex (QRAccumulator.rss acc))
              "count", CorpusFile.num (QRAccumulator.count acc) ]

    /// A fit: each coefficient's bits, or the token `aliased`.
    let private fitCell (fit: LeastSquaresFit) : CorpusCell =
        CorpusCell.Row
            [ "coefficients",
              CorpusCell.List
                  [ for b in fit.Coefficients ->
                        match b with
                        | Some v -> CorpusFile.str (LA.hex v)
                        | None -> CorpusFile.str "aliased" ]
              "rank", CorpusFile.num fit.Rank
              "aliased", LA.ints fit.Aliased
              "rss", CorpusFile.str (LA.hex fit.Rss)
              "count", CorpusFile.num fit.Count
              "qty", LA.vecCell fit.Qty
              "rInverse", LA.matrixCell fit.RInverse ]

    /// The rows `x`, `y`, weights `w` and limits `lower` and `upper` of one case, solved within the limits.
    let internal limited (c: LA.Case) : Result<LimitedFit, LimitedError> =
        LimitedLeastSquares.solve (LA.vec c "lower") (LA.vec c "upper") (LA.mat c "x") (LA.vec c "y") (LA.vec c "w")

    /// A limited fit: each coefficient's bits or the token `omitted`, and what was done with each.
    let private limitedCell (fit: LimitedFit) : CorpusCell =
        CorpusCell.Row
            [ "coefficients",
              CorpusCell.List
                  [ for b in fit.Coefficients ->
                        match b with
                        | Some v -> CorpusFile.str (LA.hex v)
                        | None -> CorpusFile.str "omitted" ]
              "states",
              CorpusCell.List
                  [ for s in fit.States ->
                        match s with
                        | LimitState.Free -> CorpusFile.str "free"
                        | LimitState.AtLower -> CorpusFile.str "lower"
                        | LimitState.AtUpper -> CorpusFile.str "upper"
                        | LimitState.Fixed -> CorpusFile.str "fixed"
                        | LimitState.Omitted -> CorpusFile.str "omitted" ]
              "rss", CorpusFile.str (LA.hex fit.Rss)
              "count", CorpusFile.num fit.Count
              "solves", CorpusFile.num fit.Solves ]

    let private limitedErrorCell (e: LimitedError) : CorpusCell =
        let row (case: string) (fields: (string * CorpusCell) list) =
            CorpusCell.Row(("case", CorpusFile.str case) :: fields)

        let at (case: string) (column: int) =
            row case [ "column", CorpusFile.num column ]

        match e with
        | LimitedError.Refused inner -> row "refused" [ "error", LA.errorCell inner ]
        | LimitedError.LimitLength(cols, lower, upper) ->
            row
                "limitLength"
                [ "cols", CorpusFile.num cols
                  "lower", CorpusFile.num lower
                  "upper", CorpusFile.num upper ]
        | LimitedError.LimitNotANumber j -> at "limitNotANumber" j
        | LimitedError.NoValueAllowed j -> at "noValueAllowed" j
        | LimitedError.OutOfRange j -> at "outOfRange" j
        | LimitedError.SolutionOverflow j -> at "solutionOverflow" j
        | LimitedError.Dependent js -> row "dependent" [ "columns", LA.ints js ]
        | LimitedError.NotSettled n -> row "notSettled" [ "solves", CorpusFile.num n ]

    let private limitedAnswer (toCell: LimitedFit -> CorpusCell) (c: LA.Case) : CorpusCell =
        limited c |> LA.answerBy limitedErrorCell toCell

    /// The reference answer for one case, by calling the package.
    let expected (c: LA.Case) : CorpusCell =
        match c.Op with
        | "qrAccumulator" -> accumulate c |> LA.answer accumulatorCell
        | "accumulatorWire" -> accumulate c |> LA.answer (RegressionWire.encodeAccumulator >> CorpusFile.str)
        | "leastSquares" -> accumulate c |> Result.bind LeastSquares.ofAccumulator |> LA.answer fitCell
        | "limitedLeastSquares" -> limitedAnswer limitedCell c
        | "limitedFitWire" -> limitedAnswer (RegressionWire.encodeLimitedFit >> CorpusFile.str) c
        | other -> failwithf "regression vector %s: no operation %s" c.Id other

    // ---- the authored inputs ---------------------------------------------------------------------

    let private tiny = Double.Epsilon
    let private inf = Double.PositiveInfinity
    let private nan = Double.NaN

    /// A limited case: the design's columns, the responses, the weights, and each column's two limits.
    let private limitedOf (op: string) (id: string) (columns: float list list) y w (limits: (float * float) list) =
        let rows = List.length y

        LA.case
            id
            op
            [ "x", LA.Mat(rows, List.length columns, List.concat columns)
              "y", LA.Vec y
              "w", LA.Vec w
              "lower", LA.Vec(List.map fst limits)
              "upper", LA.Vec(List.map snd limits) ]

    let private limitedCase id columns y limits =
        limitedOf "limitedLeastSquares" id columns y (List.map (fun _ -> 1.0) y) limits

    /// Numbers of no pattern in `(−1, 1)`, the same on every host: the vectors' larger designs.
    let private scattered (seed: int) (count: int) : float list =
        [ 1..count ]
        |> List.scan (fun s _ -> (s * 48271.0) % 2147483647.0) (float seed * 48271.0)
        |> List.tail
        |> List.map (fun s -> 2.0 * (s / 2147483647.0) - 1.0)

    let private scatteredColumns (seed: int) (rows: int) (cols: int) : float list list =
        scattered seed (rows * cols) |> List.chunkBySize rows

    let private atLeast0 = 0.0, inf
    let private anyValue = -inf, inf

    /// One column for each of three groups of two rows.
    let private groupsOf2 =
        [ [ 1.0; 1.0; 0.0; 0.0; 0.0; 0.0 ]
          [ 0.0; 0.0; 1.0; 1.0; 0.0; 0.0 ]
          [ 0.0; 0.0; 0.0; 0.0; 1.0; 1.0 ] ]

    /// A column constant within each of those groups.
    let private sharedBy2 a b c = [ a; a; b; b; c; c ]

    /// Every authored case, in file order.
    let cases: LA.Case list =
        [ // Phase 591 — the streaming QR: the state, the fit and the wire form.
          // A design is `x` (column-major), `y` the responses, `w` the prior weights.
          LA.case
              "qr-state-diagonal-non-negative"
              "qrAccumulator"
              [ "x", LA.Mat(3, 2, [ -3.0; 4.0; -1.0; 2.0; -5.0; 0.5 ])
                "y", LA.Vec [ -1.0; 2.0; 3.0 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0 ] ]
          LA.case
              "qr-state-weights-scale-by-root"
              "qrAccumulator"
              [ "x", LA.Mat(3, 2, [ 1.0; 1.0; 1.0; 0.0; 1.0; 2.0 ])
                "y", LA.Vec [ 1.0; 2.0; 5.0 ]
                "w", LA.Vec [ 2.0; 0.0; 0.25 ] ]
          LA.case
              "qr-state-zero-cell-is-identity"
              "qrAccumulator"
              [ "x", LA.Mat(2, 2, [ 0.0; -0.0; 3.0; 4.0 ])
                "y", LA.Vec [ 1.0; 1.0 ]
                "w", LA.Vec [ 1.0; 1.0 ] ]
          LA.case
              "qr-state-tiny-and-huge-rows"
              "qrAccumulator"
              [ "x", LA.Mat(3, 2, [ 1e-300; 1e300; 1.0; tiny; -1e200; 1.0 ])
                "y", LA.Vec [ 1e-300; 1e100; 1.0 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0 ] ]
          LA.case
              "qr-refuses-negative-weight"
              "qrAccumulator"
              [ "x", LA.Mat(2, 1, [ 1.0; 2.0 ])
                "y", LA.Vec [ 1.0; 1.0 ]
                "w", LA.Vec [ 1.0; -0.5 ] ]
          LA.case
              "qr-refuses-nan-cell"
              "qrAccumulator"
              [ "x", LA.Mat(2, 2, [ 1.0; 2.0; 3.0; nan ])
                "y", LA.Vec [ 1.0; 1.0 ]
                "w", LA.Vec [ 1.0; 1.0 ] ]
          LA.case
              "qr-refuses-infinite-response"
              "qrAccumulator"
              [ "x", LA.Mat(1, 1, [ 1.0 ]); "y", LA.Vec [ -inf ]; "w", LA.Vec [ 1.0 ] ]
          LA.case
              "qr-refuses-infinite-weight"
              "qrAccumulator"
              [ "x", LA.Mat(1, 1, [ 1.0 ]); "y", LA.Vec [ 1.0 ]; "w", LA.Vec [ inf ] ]
          LA.case
              "qr-shape-mismatch"
              "qrAccumulator"
              [ "x", LA.Mat(2, 1, [ 1.0; 2.0 ])
                "y", LA.Vec [ 1.0 ]
                "w", LA.Vec [ 1.0; 1.0 ] ]
          LA.case
              "lsq-exact-line"
              "leastSquares"
              [ "x", LA.Mat(5, 2, [ 1.0; 1.0; 1.0; 1.0; 1.0; 0.0; 1.0; 2.0; 3.0; 4.0 ])
                "y", LA.Vec [ 2.0; 5.0; 8.0; 11.0; 14.0 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0; 1.0; 1.0 ] ]
          LA.case
              "lsq-noisy-line"
              "leastSquares"
              [ "x", LA.Mat(6, 2, [ 1.0; 1.0; 1.0; 1.0; 1.0; 1.0; 0.1; 0.7; 1.3; 2.2; 2.9; 4.1 ])
                "y", LA.Vec [ 0.3; 1.9; 2.8; 5.3; 6.6; 9.1 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0; 1.0; 1.0; 1.0 ] ]
          LA.case
              "lsq-zero-weight-outlier-ignored"
              "leastSquares"
              [ "x", LA.Mat(4, 2, [ 1.0; 1.0; 1.0; 1.0; 0.0; 1.0; 2.0; 3.0 ])
                "y", LA.Vec [ 1.0; 3.0; 1e6; 7.0 ]
                "w", LA.Vec [ 1.0; 3.0; 0.0; 0.5 ] ]
          LA.case
              "lsq-duplicate-column-aliased"
              "leastSquares"
              [ "x", LA.Mat(4, 3, [ 1.0; 1.0; 1.0; 1.0; 0.5; 1.5; 2.0; 4.0; 0.5; 1.5; 2.0; 4.0 ])
                "y", LA.Vec [ 1.0; 2.0; 2.5; 5.0 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0; 1.0 ] ]
          LA.case
              "lsq-zero-column-aliased"
              "leastSquares"
              [ "x", LA.Mat(3, 2, [ 0.0; 0.0; 0.0; 1.0; 2.0; 3.0 ])
                "y", LA.Vec [ 1.0; 2.0; 4.0 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0 ] ]
          LA.case
              "lsq-collinear-within-tolerance"
              "leastSquares"
              [ "x", LA.Mat(3, 2, [ 1.0; 2.0; 3.0; 1.0; 2.0; 3.0 + 1.0 / 562949953421312.0 ])
                "y", LA.Vec [ 1.0; 2.0; 3.0 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0 ] ]
          LA.case
              "lsq-more-columns-than-rows"
              "leastSquares"
              [ "x", LA.Mat(2, 3, [ 1.0; 2.0; 3.0; -1.0; 0.5; 0.25 ])
                "y", LA.Vec [ 1.0; 2.0 ]
                "w", LA.Vec [ 1.0; 1.0 ] ]
          LA.case "lsq-no-rows" "leastSquares" [ "x", LA.Mat(0, 2, []); "y", LA.Vec []; "w", LA.Vec [] ]
          LA.case
              "lsq-ill-scaled-columns"
              "leastSquares"
              [ "x", LA.Mat(3, 2, [ 1e-150; 2e-150; 4e-150; 1e150; -1e150; 3e150 ])
                "y", LA.Vec [ 1.0; 0.0; 1.0 ]
                "w", LA.Vec [ 1.0; 1.0; 1.0 ] ]
          LA.case
              "lsq-overflowing-state-refused"
              "leastSquares"
              [ "x", LA.Mat(2, 1, [ Double.MaxValue; Double.MaxValue ])
                "y", LA.Vec [ 0.0; 0.0 ]
                "w", LA.Vec [ 1.0; 1.0 ] ]
          LA.case
              "accumulator-wire"
              "accumulatorWire"
              [ "x", LA.Mat(3, 2, [ 1.0; 1.0; 1.0; -0.5; 2.0; 1e-300 ])
                "y", LA.Vec [ 0.1; -0.0; 3.0 ]
                "w", LA.Vec [ 1.0; 0.0; 2.0 ] ]
          // Phase 19 — a lower and an upper limit on each coefficient (D1000019.1).
          limitedCase
              "limited-not-reached"
              [ [ 1.0; 1.0; 1.0; 1.0; 1.0; 1.0 ]; [ 0.1; 0.7; 1.3; 2.2; 2.9; 4.1 ] ]
              [ 0.3; 1.9; 2.8; 5.3; 6.6; 9.1 ]
              [ -10.0, 10.0; atLeast0 ]
          limitedCase
              "limited-line-through-the-origin"
              [ [ 1.0; 1.0; 1.0; 1.0; 1.0; 1.0 ]; [ 0.1; 0.7; 1.3; 2.2; 2.9; 4.1 ] ]
              [ -0.3; 1.1; 2.0; 4.5; 5.8; 8.3 ]
              [ atLeast0; atLeast0 ]
          limitedCase "limited-one-column-held-low" [ [ 1.0; 2.0; 3.0 ] ] [ 1.0; 2.0; 2.0 ] [ 2.5, 4.0 ]
          limitedCase "limited-one-column-held-high" [ [ 1.0; 2.0; 3.0 ] ] [ 1.0; 2.0; 2.0 ] [ -4.0, 0.1 ]
          limitedCase "limited-one-column-inside" [ [ 1.0; 2.0; 3.0 ] ] [ 1.0; 2.0; 2.0 ] [ 0.0, 1.0 ]
          limitedCase "limited-fixed" [ [ 1.0; 0.0; 1.0 ]; [ 0.0; 1.0; 1.0 ] ] [ 1.0; 2.0; 4.0 ] [ 0.1, 0.1; anyValue ]
          limitedCase "limited-both-ends" (scatteredColumns 3 9 4) (scattered 4 9) (List.replicate 4 (-0.125, 0.25))
          limitedOf
              "limitedLeastSquares"
              "limited-weights"
              (scatteredColumns 5 7 3)
              (scattered 6 7)
              [ 1.0; 0.5; 0.0; 3.0; 0.1; 2.0; 1.0 ]
              [ atLeast0; -0.1, 0.1; atLeast0 ]
          // The last row is the penalty 2.5·(β₁ − 0.75)² on the second coefficient.
          limitedOf
              "limitedLeastSquares"
              "limited-penalty-row"
              [ [ 1.0; 1.0; 1.0; 1.0; 0.0 ]; [ 0.5; 1.0; 1.5; 2.5; 1.0 ] ]
              [ 1.0; 0.5; 2.0; 1.5; 0.75 ]
              [ 1.0; 1.0; 1.0; 1.0; 2.5 ]
              [ 0.75, inf; atLeast0 ]
          limitedCase
              "limited-eight-columns-at-least-zero"
              (scatteredColumns 11 12 8)
              (scattered 12 12)
              (List.replicate 8 atLeast0)
          limitedCase
              "limited-eight-columns-mixed"
              (scatteredColumns 13 14 8)
              (scattered 14 14)
              [ atLeast0
                -0.1, 0.1
                anyValue
                -inf, 0.0
                0.05, 0.05
                0.0, 0.2
                atLeast0
                -1.0, -0.2 ]
          // Orthogonal columns, two of the same pull.
          limitedCase
              "limited-equal-pulls"
              [ [ 1.0; 1.0; 1.0; 1.0 ]; [ 1.0; -1.0; 1.0; -1.0 ]; [ 1.0; 1.0; -1.0; -1.0 ] ]
              [ -1.0; 1.0; 1.0; -5.0 ]
              [ atLeast0; atLeast0; atLeast0 ]
          // The second column is the first, but for a relative difference of a thousandth, then of 10⁻¹².
          limitedCase
              "limited-near-copy-thousandth"
              [ [ 1.0; 2.0; 3.0; 4.0 ]
                [ 1.001; 2.0; 2.999; 4.002 ]
                [ 1.0; -1.0; 1.0; 1.0 ] ]
              [ 1.0; 2.5; 2.5; 4.0 ]
              [ atLeast0; atLeast0; atLeast0 ]
          limitedCase
              "limited-near-copy-billionth-of-a-thousandth"
              [ [ 1.0; 2.0; 3.0; 4.0 ]
                [ 1.0 + 1e-12; 2.0; 3.0 - 1e-12; 4.0 ]
                [ 1.0; -1.0; 1.0; 1.0 ] ]
              [ 1.0; 2.5; 2.5; 4.0 ]
              [ -0.5, 0.5; -0.75, 0.75; -10.0, 10.0 ]
          // Dependent columns: the last coefficient nearest zero, then the last but one, and so on.
          limitedCase
              "limited-copies-share"
              [ [ 1.0; 1.0; 2.0 ]; [ 1.0; 1.0; 2.0 ]; [ 1.0; 1.0; 2.0 ] ]
              [ 2.5; 2.5; 5.0 ]
              [ 0.0, 1.0; 0.0, 1.0; 0.0, 1.0 ]
          limitedCase
              "limited-copy-left-out"
              [ [ 1.0; 1.0; 2.0 ]; [ 1.0; 1.0; 2.0 ]; [ 1.0; 0.0; 0.0 ] ]
              [ 0.5; 0.75; 1.5 ]
              [ 0.0, 1.0; 0.0, 1.0; atLeast0 ]
          // The sum of the first two columns is needed once they reach their limits, and is then determined.
          limitedCase
              "limited-dependent-column-determined"
              [ [ 1.0; 0.0; 1.0 ]; [ 0.0; 1.0; 1.0 ]; [ 1.0; 1.0; 2.0 ] ]
              [ 2.5; 2.5; 5.0 ]
              [ 0.0, 1.0; 0.0, 1.0; atLeast0 ]
          // Zero is not allowed of a copy: it is held at the limit nearest zero.
          limitedCase
              "limited-copy-not-allowed-zero"
              [ [ 1.0; 2.0; 1.0 ]; [ 1.0; 2.0; 1.0 ] ]
              [ 3.0; 6.0; 3.5 ]
              [ anyValue; 0.5, 2.0 ]
          // Exact dependences with one small term: the first column is the second and 1/32 of the third; then the
          // second is the first and 2⁻²⁸ of the third. The rule turns on the small term.
          limitedCase
              "limited-thin-dependence"
              [ [ 0.75; -0.87109375; 0.0078125; 0.609375; 0.37109375; -1.03125 ]
                [ 0.75; -0.875; 0.0; 0.625; 0.375; -1.0 ]
                [ 0.0; 0.125; 0.25; -0.5; -0.125; -1.0 ]
                [ 0.5; -0.625; 1.0; -0.375; 0.0; 0.125 ] ]
              [ 1.25; 1.0; 0.75; 1.25; -0.5; -2.0 ]
              (List.replicate 4 (0.0, 1.0))
          (let small = 1.0 / 268435456.0

           limitedCase
               "limited-thinner-dependence"
               [ [ -0.25; -0.5; -0.125 ]
                 [ -0.25; -0.5 - 0.625 * small; -0.125 + 0.625 * small ]
                 [ 0.0; -0.625; 0.625 ] ]
               [ 0.25; -1.25; 0.5 ]
               [ -2.0, 2.0; 0.0, 2.0; -1.0, 2.0 ])
          limitedCase
              "limited-more-columns-than-rows"
              [ [ 1.0; 2.0 ]; [ 3.0; -1.0 ]; [ 0.5; 0.25 ]; [ -1.0; 1.0 ] ]
              [ 1.0; 2.0 ]
              [ 0.0, 0.5; atLeast0; atLeast0; atLeast0 ]
          limitedCase
              "limited-groups-and-shared-whole"
              (groupsOf2 @ [ sharedBy2 1.0 2.0 3.0; sharedBy2 2.0 0.0 1.0 ])
              [ 1.0; 3.0; 5.0; 3.0; 8.0; 4.0 ]
              (List.replicate 5 atLeast0)
          limitedCase
              "limited-groups-and-shared-first"
              ([ sharedBy2 0.3 1.1 0.7; sharedBy2 0.9 0.2 0.4 ] @ groupsOf2)
              [ 0.4; 1.3; -0.6; 1.9; 2.2; 0.1 ]
              (List.replicate 5 atLeast0)
          limitedCase
              "limited-groups-and-shared-capped"
              (groupsOf2
               @ [ sharedBy2 0.3 1.1 0.7; sharedBy2 0.9 0.2 0.4; sharedBy2 0.5 0.6 1.3 ])
              [ 2.4; 1.3; 1.6; 1.9; 2.2; 3.1 ]
              (List.replicate 3 (0.0, 0.5) @ List.replicate 3 (0.0, 1.0))
          // Six shared columns of three groups: whichever three are solved for, the rest depend on them, and through
          // an ill-conditioned three a dependent column is left with a part made of rounding.
          limitedCase
              "limited-shared-ill-conditioned"
              ([ [ 0.8208406091764758; 0.88422981551114; 0.4056068530332329 ]
                 [ 0.6933770327332323; 0.909453574060208; 0.7692819762831935 ]
                 [ 0.653748025490785; 0.5517548660523048; 0.1470416086479284 ]
                 [ 0.8537594116543231; 0.9686666200722878; 0.7457001673736144 ]
                 [ 0.7270545678804883; 0.8366331531836806; 0.4812688629521378 ]
                 [ 0.8696696631934818; 0.9779887893134676; 0.6996039509305749 ]
                 [ 1.0; 0.0; 0.0 ]
                 [ 0.0; 1.0; 0.0 ]
                 [ 0.0; 0.0; 1.0 ] ]
               |> List.map (List.collect (List.replicate 3)))
              [ -0.08614574702742772
                2.3892265350507698
                1.1136249369539435
                -0.7538150324271131
                2.531528800507788
                2.098225177777105
                2.4162880254053922
                1.960612723119842
                1.3762617532053318 ]
              (List.replicate 9 (0.0, 2.0))
          limitedCase "limited-no-rows" [ []; [] ] [] [ 0.0, 1.0; 2.0, 3.0 ]
          limitedCase "limited-no-columns" [] [ 1.0; 2.0 ] []
          // Entries near either end of the doubles.
          limitedCase
              "limited-near-both-ends"
              [ [ 1e-290; 2e-290; 4e-290; 1e-290 ]; [ 1e290; -1e290; 3e290; 2e290 ] ]
              [ 1.0; 2.0; -1.0; 1.0 ]
              [ 0.0, 1e289; -1e-290, inf ]
          limitedCase
              "limited-response-near-the-top"
              [ [ 1.0; 2.0; 3.0 ]; [ 1.0; 0.0; -1.0 ] ]
              [ 1e307; 2e307; 1e307 ]
              [ atLeast0; -inf, 1e306 ]
          limitedCase
              "limited-refuses-a-faint-column"
              [ [ 1.0; 2.0 ]; [ tiny; tiny ] ]
              [ 1.0; 1.0 ]
              [ atLeast0; atLeast0 ]
          limitedCase "limited-refuses-a-faint-response" [ [ 1.0; 2.0 ] ] [ 1e-310; 1e-310 ] [ atLeast0 ]
          limitedOf
              "limitedLeastSquares"
              "limited-refuses-a-vanished-column"
              [ [ 1.0; 2.0 ]; [ 1e-200; 1e-200 ] ]
              [ 1.0; 1.0 ]
              [ 1e-300; 1e-300 ]
              [ atLeast0; atLeast0 ]
          limitedCase
              "limited-refuses-an-overflow"
              [ [ 1.0; 0.0 ]; [ 0.0; 0.5 ] ]
              [ -1e300; 1.2e308 ]
              [ atLeast0; atLeast0 ]
          limitedCase "limited-refuses-a-length" [ [ 1.0; 2.0 ] ] [ 1.0; 1.0 ] [ 0.0, 1.0; 0.0, 1.0 ]
          limitedCase "limited-refuses-a-nan-limit" [ [ 1.0; 2.0 ] ] [ 1.0; 1.0 ] [ 0.0, nan ]
          limitedCase
              "limited-refuses-crossed-limits"
              [ [ 1.0; 2.0 ]; [ 1.0; 0.0 ] ]
              [ 1.0; 1.0 ]
              [ 0.0, 1.0; 1.0, 0.5 ]
          limitedCase "limited-refuses-no-finite-value" [ [ 1.0; 2.0 ] ] [ 1.0; 1.0 ] [ inf, inf ]
          limitedCase "limited-refuses-a-nan-response" [ [ 1.0; 2.0 ] ] [ 1.0; nan ] [ 0.0, 1.0 ]
          limitedOf
              "limitedLeastSquares"
              "limited-refuses-a-negative-weight"
              [ [ 1.0; 2.0 ] ]
              [ 1.0; 1.0 ]
              [ 1.0; -1.0 ]
              [ 0.0, 1.0 ]
          limitedOf
              "limitedFitWire"
              "limited-fit-wire"
              [ [ 1.0; 1.0; 2.0 ]
                [ 1.0; 1.0; 2.0 ]
                [ 1.0; 0.0; 0.0 ]
                [ 0.0; 1.0; 0.0 ]
                [ 0.0; 1.0; -1.0 ] ]
              [ 0.5; 1.75; 0.5 ]
              [ 1.0; 1.0; 1.0 ]
              [ atLeast0; 0.0, 1.0; atLeast0; 0.25, 0.25; -1.0, 0.25 ] ]

    let private description =
        "The reference answers for Fuaran.Compute.Regression over AUTHORED hard inputs (Phase 591; their own "
        + "file since Phase 632, every vector unchanged): the streaming least-squares kernel. `x`, `y` and `w` "
        + "are a design (column-major), its responses and prior weights folded by `QRAccumulator.addRows` into "
        + "an empty accumulator; `qrAccumulator` answers the state (`r`, `qty`, `rss`, `count`), `leastSquares` "
        + "the fit `LeastSquares.ofAccumulator` reads off it (each coefficient its bits or the token "
        + "`aliased`), and `accumulatorWire` the state's canonical wire text, compared byte for byte. Since "
        + "Phase 19 `lower` and `upper` are each column's limits, infinite for none: `limitedLeastSquares` "
        + "answers the best fit within them by `LimitedLeastSquares.solve` (each coefficient its bits or the "
        + "token `omitted`; each state `free`, `lower`, `upper`, `fixed` or `omitted`; `solves` the solves the "
        + "search ran) and `limitedFitWire` that fit's canonical wire text. Each "
        + "answer is computed by calling the package, whose every operation runs in the one order "
        + "DECISIONS.md D49 pins, so a conforming host answers each vector byte for byte. A float is its "
        + "IEEE-754 binary64 bit pattern as sixteen lowercase hex digits, or `nan` for any NaN (whose pattern "
        + "is the host's own canonical NaN and is not compared). A matrix is `{ rows, cols, data }` with "
        + "`data` in column-major order; a vector is a list of floats. `expected` is `{ verdict: ok, value }` "
        + "or `{ verdict: error, error: { case, … } }`, the error's case and fields compared exactly, as in "
        + "`linear-algebra-laws.json`, whose matrix operations these fold with."

    /// The family's document as the one corpus writer renders it.
    let render () : string =
        CorpusFile.render
            { Head =
                [ "family", CorpusFile.str "regression"
                  "description", CorpusFile.str description ]
              Items = "vectors"
              Rows = cases |> List.map (LA.caseCellOf expected) }

    /// The cost of a limited solve beside the plain one (D1000019.1 item 8): the median milliseconds of a call
    /// over `calls` calls, at 150 rows and each of `widths` columns, each row with the solves it ran.
    let limitedCost (now: unit -> float) (widths: int list) (calls: int) : (string * float) list =
        [ for p in widths do
              let n = 150
              let cells = scattered (17 + p) (n * p) |> List.toArray
              // Positive columns, as measured quantities are, and a response of which some have no part.
              let x = Matrix.init n p (fun i j -> 1.0 + cells[j * n + i])

              let y =
                  scattered 29 n
                  |> List.mapi (fun i e ->
                      e + List.sum [ for j in 0 .. p - 1 -> if j % 3 = 0 then 0.5 * x[i, j] else 0.0 ])
                  |> Vector.ofList

              let w = Vector.init n (fun _ -> 1.0)

              let acc =
                  match QRAccumulator.empty p |> QRAccumulator.addRows x y w with
                  | Ok acc -> acc
                  | Error e -> failwithf "%A" e

              let all v = Vector.init p (fun _ -> v)

              let within lower upper () =
                  match LimitedLeastSquares.solve (all lower) (all upper) x y w with
                  | Ok fit -> fit.Solves
                  | Error e -> failwithf "%A" e

              let folded lower upper () =
                  match LimitedLeastSquares.ofAccumulator (all lower) (all upper) acc with
                  | Ok fit -> fit.Solves
                  | Error e -> failwithf "%A" e

              for name, call in
                  [ "plain", (fun () -> if (LeastSquares.solve x y |> Result.isOk) then 1 else 0)
                    "limits not reached", within -1e6 1e6
                    "at least 0", within 0.0 inf
                    "0 to 0.4", within 0.0 0.4
                    "plain, rows folded",
                    (fun () ->
                        if (LeastSquares.ofAccumulator acc |> Result.isOk) then
                            1
                        else
                            0)
                    "at least 0, rows folded", folded 0.0 inf ] do
                  let times =
                      Array.init calls (fun _ ->
                          let start = now ()
                          call () |> ignore
                          now () - start)
                      |> Array.sort

                  sprintf "%d x %d, %s (%d solves)" n p name (call ()), times[calls / 2] ]
