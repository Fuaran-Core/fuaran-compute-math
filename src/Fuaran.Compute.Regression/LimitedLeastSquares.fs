namespace Fuaran.Compute.Regression

open Fuaran.Core
open Fuaran.Compute.LinearAlgebra

// ============================================================================
//  Phase 19 — least squares with a lower and an upper limit on each coefficient
//  (docs/decisions/D1000019.1.md).
//
//  The method is the bounded-variable active set: Lawson and Hanson, "Solving
//  Least Squares Problems" (1974), chapter 23, for limits of zero, and Stark and
//  Parker, "Bounded-variable least-squares: an algorithm and applications"
//  (Computational Statistics 10, 1995) for two limits. Some coefficients are held
//  at a limit, the others are solved exactly, and the held set changes until no
//  allowed change improves the fit.
//
//  Everything after the rows are folded runs on the accumulator's p×p triangle,
//  and every solve of a set of free coefficients is the package's own: the
//  triangle's rows folded by `QRAccumulator.rotateIn`, solved by
//  `LeastSquares.ofAccumulator` with its rank rule. There is no second
//  factorisation here.
// ============================================================================

/// What a limited least-squares answer did with one coefficient.
[<RequireQualifiedAccess>]
type LimitState =
    /// Solved for: inside its limits, the ends included.
    | Free
    /// Held at its lower limit, whose bits it has.
    | AtLower
    /// Held at its upper limit, whose bits it has.
    | AtUpper
    /// Its two limits are equal, so it was never solved for; it has the lower limit's bits.
    | Fixed
    /// Left out, because its column depends on earlier ones: it stands for a coefficient of zero, which its
    /// limits allow. Its coefficient is `None`, as an aliased column's is in `LeastSquaresFit`.
    | Omitted

/// Why a limited least-squares solve refused its input. The type is this operation's own, beside
/// `LinAlgError` and not a case of it: that union is closed and released.
[<RequireQualifiedAccess>]
type LimitedError =
    /// Folding the rows, or the plain solve, refused: its own reason.
    | Refused of error: LinAlgError
    /// The two lists of limits do not have one entry per column: the columns, then each length.
    | LimitLength of cols: int * lower: int * upper: int
    /// A limit is a NaN; the first column with one.
    | LimitNotANumber of column: int
    /// No number is within a column's limits: the lower is above the upper, or is `+∞`, or the upper is
    /// `−∞`; the first such column.
    | NoValueAllowed of column: int
    /// A column's size, or the response's (as column `cols`), leaves the range in which the doubles hold
    /// its digits, so a decision would rest on a number that overflowed or was rounded away.
    | OutOfRange of column: int
    /// A free coefficient is beyond the largest double; the first such column.
    | SolutionOverflow of column: int
    /// Rounding brought back a choice among these dependent columns already tried, so the one best allowed
    /// answer the rule names cannot be told.
    | Dependent of columns: int list
    /// Rounding brought back a set of held coefficients already settled; the solves run.
    | NotSettled of solves: int

/// The best allowed answer: the coefficients, what was done with each, and the fit they leave.
[<Sealed>]
type LimitedFit internal (coefficients: float option list, states: LimitState list, rss: float, count: int, solves: int)
    =

    /// One coefficient per design column, in column order; `None` at an omitted column, which stands for
    /// zero.
    member _.Coefficients: float option list = coefficients

    /// What was done with each coefficient, in column order.
    member _.States: LimitState list = states

    /// The residual sum of squares: the accumulator's, then what the limits and the omitted columns added.
    member _.Rss: float = rss

    /// The rows of positive weight, `n`.
    member _.Count: int = count

    /// The least-squares solves the search ran, the plain one included: `1` when no limit binds.
    member _.Solves: int = solves

/// The least-squares problem of an accumulator at unit size, and one solve of it with some coefficients
/// held (`docs/decisions/D1000019.1.md` item 6).
module internal LimitedProblem =

    /// The accumulator's triangle with every column brought to a norm in `[1, 2)` by a power of two.
    type Problem =
        {
            Cols: int
            /// The count the rank rule reads: the rows', or the columns' where there are fewer rows.
            Count: int
            /// `R` row by row, `Cols` wide, column `j` multiplied by `2^(−Scale[j])`.
            R: float[]
            /// `Qᵀy`, as the accumulator holds it.
            Qty: float[]
            QtyNorm: float
            /// The binary exponent of each column's norm; `0` for a column of zeros.
            Scale: int[]
            /// Each column's norm at its scale: `0`, or in `[1, 2)`.
            Norm: float[]
            Tau: float
        }

    /// One solve: the free columns, ascending, with the others held.
    type Solved =
        {
            Free: int[]
            /// Those of them solved for, and those left out because they depend on earlier ones.
            Kept: int[]
            Aliased: int[]
            /// The response less the held columns, at the scale `2^(−Exponent)`.
            Rest: float[]
            Exponent: int
            /// The sum of the sizes of the terms `Rest` was formed from, at its scale.
            Size: float
            /// The solve over `Kept`.
            Fit: LeastSquaresFit
            /// The solution at the working scale, by column; `0` at a held or aliased column.
            Z: float[]
        }

    /// The least norm of a column, not zero, whose digits a fold of doubles still holds: a product a rotation
    /// rounds into the subnormals loses at most `2⁻¹⁰⁷⁴`, which is `2⁻⁷⁴` of it.
    let private least: float = Binary.pow2 -1000

    /// Below this, at the working scale, a number may be made only of products that underflowed.
    let private faint: float = Binary.pow2 -900

    /// Is this norm one the search can work with?
    let private inRange (norm: float) : bool =
        norm = 0.0 || (norm >= least && norm <= System.Double.MaxValue)

    let private finite (v: float) : bool =
        not (System.Double.IsNaN v || System.Double.IsInfinity v)

    /// The problem an accumulator holds, its state being finite. Refused `OutOfRange` at the first column,
    /// the response last, whose norm is not in range.
    let ofAccumulator (acc: QRAccumulator) : Result<Problem, LimitedError> =
        let p = acc.Cols
        let w = p + 1
        let column = Array.zeroCreate<float> p
        let r = Array.zeroCreate<float> (p * p)
        let scale = Array.zeroCreate<int> p
        let norm = Array.zeroCreate<float> p
        let mutable refused = -1

        // The response is the last column read, and stays in `column`.
        for j in 0..p do
            let len = min (j + 1) p

            for i in 0 .. len - 1 do
                column[i] <- acc.State[i * w + j]

            let n = Kernels.norm2 column 0 len

            if not (inRange n) then
                (if refused < 0 then
                     refused <- j)
            elif j < p && n <> 0.0 then
                let e = Binary.exponent n
                scale[j] <- e
                norm[j] <- Binary.ldexp n -e

                for i in 0 .. len - 1 do
                    r[i * p + j] <- Binary.ldexp column[i] -e

        if refused >= 0 then
            Error(LimitedError.OutOfRange refused)
        else
            let count = max acc.Count p

            Ok
                { Cols = p
                  Count = count
                  R = r
                  Qty = column
                  QtyNorm = Kernels.norm2 column 0 p
                  Scale = scale
                  Norm = norm
                  Tau = Rank.tolerance count p }

    /// The triangle's columns `columns`, in that order, and the response `rest`, folded row by row into an
    /// accumulator of their own.
    let fold (pr: Problem) (columns: int[]) (rest: float[]) : QRAccumulator =
        let p = pr.Cols
        let m = columns.Length
        let state = Array.zeroCreate<float> (m * (m + 1))
        let buf = Array.zeroCreate<float> (m + 1)
        let mutable rss = 0.0

        for i in 0 .. p - 1 do
            for t in 0 .. m - 1 do
                buf[t] <- pr.R[i * p + columns[t]]

            buf[m] <- rest[i]
            let e = QRAccumulator.rotateIn Kernels.rotateNative m state buf
            let e2 = e * e
            rss <- rss + e2

        QRAccumulator(m, pr.Count, state, rss)

    /// For each column a solve kept, the sizes of the terms its part outside the earlier ones is the difference
    /// of, over the norm of that part.
    let termsOf (pr: Problem) (fit: LeastSquaresFit) (kept: int[]) : float[] =
        Array.init kept.Length (fun t ->
            let mutable sum = 0.0

            for i in 0..t do
                sum <- sum + abs fit.RInverse[i, t] * pr.Norm[kept[i]]

            sum)

    /// The least-squares solve over `columns`, with the columns it kept and those it left out.
    ///
    /// The plain rule compares a column's part outside the earlier ones with the column's norm. That part is
    /// what is left of a difference whose terms may be far larger than the column, so its rounding is a share
    /// of the terms, and a column that depends on ill-conditioned ones can pass the plain rule by rounding
    /// alone. The search changes its columns many times, so it asks more: the part must exceed the rounding of
    /// the terms, which the inverse triangle holds (D1000019.1 item 4).
    let independent
        (pr: Problem)
        (columns: int[])
        (rest: float[])
        : Result<LeastSquaresFit * int[] * int[], LinAlgError> =
        let rec go (columns: int[]) (out: int list) =
            LeastSquares.ofAccumulator (fold pr columns rest)
            |> Result.bind (fun fit ->
                let kept = fit.Kept |> List.map (fun t -> columns[t]) |> List.toArray

                match Array.tryFindIndex (fun terms -> not (pr.Tau * terms < 1.0)) (termsOf pr fit kept) with
                | Some t -> go (Array.filter (fun j -> j <> kept[t]) columns) (kept[t] :: out)
                | None ->
                    let aliased = fit.Aliased |> List.map (fun t -> columns[t])
                    Ok(fit, kept, Array.sort (List.toArray (aliased @ out))))

        go columns []

    /// The least-squares solution over the columns `free`, every other coefficient held at its `x`: with
    /// `plainly` by the plain solve's rule for a dependent column, otherwise by `independent`.
    let solve (plainly: bool) (pr: Problem) (free: int[]) (x: float[]) : Result<Solved, LimitedError> =
        let p = pr.Cols
        let contributes = Array.init p (fun j -> x[j] <> 0.0 && pr.Norm[j] <> 0.0)

        for j in free do
            contributes[j] <- false

        // The largest binary exponent of the response and of what the held columns contribute.
        let mutable top = System.Int32.MinValue

        if pr.QtyNorm <> 0.0 then
            top <- Binary.exponent pr.QtyNorm

        for j in 0 .. p - 1 do
            if contributes[j] then
                top <- max top (Binary.exponent x[j] + pr.Scale[j])

        let q = if top = System.Int32.MinValue then 0 else top
        let mutable exact = true

        let scaled (v: float) (e: int) : float =
            let s = Binary.ldexp v e

            if not (Factoring.exactAs v s e) then
                exact <- false

            s

        let rest = Array.init p (fun i -> scaled pr.Qty[i] -q)
        let mutable size = Kernels.norm2 rest 0 p

        for j in 0 .. p - 1 do
            if contributes[j] then
                let h = scaled x[j] (pr.Scale[j] - q)
                size <- size + pr.Norm[j] * abs h

                for i in 0..j do
                    let t = pr.R[i * p + j] * h
                    rest[i] <- rest[i] - t

        // A term the scaling rounded is below `2⁻¹⁰²²`: it matters only where nothing larger stands beside it.
        let lost =
            not exact
            && Array.exists
                (fun i ->
                    abs rest[i] < faint
                    && (pr.Qty[i] <> 0.0
                        || Array.exists (fun j -> contributes[j] && pr.R[i * p + j] <> 0.0) (Array.init p id)))
                (Array.init p id)

        if lost then
            Error(LimitedError.OutOfRange p)
        else
            let solved =
                if plainly then
                    LeastSquares.ofAccumulator (fold pr free rest)
                    |> Result.map (fun fit ->
                        let at = List.map (fun t -> free[t]) >> List.toArray
                        fit, at fit.Kept, at fit.Aliased)
                else
                    independent pr free rest

            match solved with
            | Error e -> Error(LimitedError.Refused e)
            | Ok(fit, kept, aliased) ->
                let z = Array.zeroCreate<float> p
                Array.iter2 (fun j b -> z[j] <- b) kept (fit.Coefficients |> List.choose id |> List.toArray)

                match Array.tryFind (fun j -> not (finite z[j])) free with
                | Some j -> Error(LimitedError.SolutionOverflow j)
                | None ->
                    Ok
                        { Free = free
                          Kept = kept
                          Aliased = aliased
                          Rest = rest
                          Exponent = q
                          Size = size
                          Fit = fit
                          Z = z }

    /// Coefficient `j` of a solve in the caller's units, rounded once.
    let value (pr: Problem) (s: Solved) (j: int) : float =
        Binary.ldexp s.Z[j] (s.Exponent - pr.Scale[j])

    /// The first free coefficient whose comparison with a limit an underflow could have decided: its size in
    /// the caller's units is below the normal doubles, or it lies within `faint` of the limit at the working
    /// scale, and the terms it was formed from are not all zero and all fainter than that.
    let undecided (pr: Problem) (s: Solved) (lower: float[]) (upper: float[]) : int option =
        let kept = s.Kept

        let lost (j: int) : bool =
            (finite lower[j] || finite upper[j])
            && not (Factoring.exactAs s.Z[j] (value pr s j) (s.Exponent - pr.Scale[j]))
            && finite (value pr s j)

        let small = Array.tryFind lost kept

        if small.IsSome then
            small
        elif not (Array.exists (fun j -> abs s.Z[j] < faint) kept) then
            None
        else
            let r = s.Fit.R.Matrix

            let near (j: int) (limit: float) : bool =
                finite limit
                && abs (s.Z[j] - Binary.ldexp limit (pr.Scale[j] - s.Exponent)) < faint

            let formedFaintly (t: int) : bool =
                let mutable largest = abs s.Fit.Qty[t]
                let mutable any = largest <> 0.0

                for k in t + 1 .. kept.Length - 1 do
                    let a, b = r[t, k], s.Z[kept[k]]

                    if a <> 0.0 && b <> 0.0 then
                        any <- true
                        largest <- max largest (abs (a * b))

                any && largest < faint

            Array.init kept.Length id
            |> Array.tryFind (fun t ->
                let j = kept[t]

                abs s.Z[j] < faint && (near j lower[j] || near j upper[j]) && formedFaintly t)
            |> Option.map (fun t -> kept[t])

/// Least squares with a lower and an upper limit on each coefficient (Phase 19,
/// `docs/decisions/D1000019.1.md`): the smallest `Σ wᵢ (yᵢ − xᵢ·β)²` among the `β` with
/// `lower[j] ≤ β[j] ≤ upper[j]`. It takes no round count and no tolerance.
///
/// **The limits** are two lists with one entry a column, `−∞` and `+∞` for none; equal limits fix a
/// coefficient. **Weights** are the rows' own. **A penalty** `k · (β[j] − m)²` is one more row: `1` in
/// column `j` and `0` elsewhere, the response `m`, the weight `k`; `m = 0` is a plain ridge.
///
/// **Dependent columns.** The fitted values of the best allowed answer are unique; its coefficients may
/// not be. Of all the best allowed answers this gives the one whose last coefficient is nearest to zero,
/// of those the one whose last but one is, and so on: without limits, the plain solve's rule that a column
/// depending on earlier ones is left out.
[<RequireQualifiedAccess>]
module LimitedLeastSquares =

    module Wide = Factoring.Wide

    /// `v` brought into `low .. high`, by comparisons alone: a host's own `min` and `max` may differ in the
    /// sign of a zero.
    let private between (low: float) (high: float) (v: float) : float =
        if v < low then low
        elif v > high then high
        else v

    /// `v` with an infinity replaced by the largest double of its sign.
    let private bounded (v: float) : float =
        between -System.Double.MaxValue System.Double.MaxValue v

    let private limitRefusal (cols: int) (lower: Vector<float>) (upper: Vector<float>) : LimitedError option =
        if lower.Length <> cols || upper.Length <> cols then
            Some(LimitedError.LimitLength(cols, lower.Length, upper.Length))
        else
            [ 0 .. cols - 1 ]
            |> List.tryPick (fun j ->
                if System.Double.IsNaN lower[j] || System.Double.IsNaN upper[j] then
                    Some(LimitedError.LimitNotANumber j)
                elif
                    lower[j] > upper[j]
                    || System.Double.IsPositiveInfinity lower[j]
                    || System.Double.IsNegativeInfinity upper[j]
                then
                    Some(LimitedError.NoValueAllowed j)
                else
                    None)

    /// The answer among the best allowed ones that the rule names (D1000019.1 item 4). `columns` are those no
    /// limit presses on, the independent `free` ones first; `x` is a best allowed answer. The fit depends on
    /// them only through dependences among them, so each coefficient, from the last, is moved to zero as far
    /// as the others can make up for it within their limits: a linear program in one variable, solved by the
    /// simplex method over a basis of the columns, the entering and the leaving column each the lowest that
    /// will do (Bland, "New finite pivoting rules for the simplex method", 1977), so in exact arithmetic it
    /// ends. `x` is moved in place. The answer is the columns left out of the basis: none where `columns` are
    /// independent, and then `x` stands.
    let private choose
        (pr: LimitedProblem.Problem)
        (lower: float[])
        (upper: float[])
        (columns: int[])
        (x: float[])
        : Result<int list, LimitedError> =
        let p = pr.Cols
        let zeros = Array.zeroCreate<float> p

        match LimitedProblem.independent pr columns zeros with
        | Error e -> Error(LimitedError.Refused e)
        | Ok(_, _, [||]) -> Ok []
        | Ok(_, basis, outside) ->
            let m = basis.Length
            // How each basic coefficient moves, at the working scale, for a unit move of each outside one.
            let moves = Array.zeroCreate<float> (m * outside.Length)
            let settled = Array.create p false

            let express () : Result<unit, LimitedError> =
                match LeastSquares.ofAccumulator (LimitedProblem.fold pr basis zeros) with
                | Ok fit when List.isEmpty fit.Aliased ->
                    let all = LimitedProblem.fold pr (Array.append basis outside) zeros
                    let w = m + outside.Length + 1

                    for t in 0 .. outside.Length - 1 do
                        let g =
                            Array.init m (fun i ->
                                let mutable sum = 0.0

                                for k in i .. m - 1 do
                                    let v = fit.RInverse[i, k] * all.State[k * w + m + t]
                                    sum <- sum + v

                                sum)

                        let mutable terms = pr.Norm[outside[t]]

                        for i in 0 .. m - 1 do
                            terms <- terms + abs g[i] * pr.Norm[basis[i]]

                        for i in 0 .. m - 1 do
                            let mutable spread = 0.0

                            for k in i .. m - 1 do
                                spread <- spread + abs fit.RInverse[i, k]

                            // A move no larger than the rounding of its terms is none.
                            moves[t * m + i] <-
                                if abs g[i] > 4.0 * pr.Tau * spread * terms then
                                    -g[i]
                                else
                                    0.0

                    Ok()
                // An independent basis has no such column, so rounding made one.
                | _ -> Error(LimitedError.Dependent(List.sort (List.ofArray columns)))

            /// Exchange a basic column for an outside one.
            let exchange (i: int) (t: int) : Result<unit, LimitedError> =
                let b = basis[i]
                basis[i] <- outside[t]
                outside[t] <- b
                express ()

            /// The nearest to zero coefficient `k` may come, on its own side of zero.
            let nearest (k: int) : float =
                if x[k] > 0.0 then
                    (if lower[k] > 0.0 then lower[k] else 0.0)
                elif x[k] < 0.0 then
                    (if upper[k] < 0.0 then upper[k] else 0.0)
                else
                    x[k]

            /// How far coefficient `j`, moving at the rate `rate`, may go: to `stop`.
            let room (j: int) (rate: float) (stop: float) : struct (float * int) =
                Wide.div
                    (Wide.magnitude (Wide.sub (Wide.make stop 0) (Wide.make x[j] 0)))
                    (Wide.make (abs rate) (-pr.Scale[j]))

            let rec level (k: int) (tried: Map<int list, float>) : Result<unit, LimitedError> =
                let row = Array.tryFindIndex (fun b -> b = k) basis

                let effect (t: int) : float =
                    if outside[t] = k then
                        1.0
                    else
                        match row with
                        | Some i -> moves[t * m + i]
                        | None -> 0.0

                let enters =
                    if x[k] = nearest k then
                        None
                    else
                        Array.init outside.Length id
                        |> Array.filter (fun t ->
                            let j = outside[t]
                            let e = effect t
                            let rising = (e < 0.0) = (x[k] > 0.0)

                            e <> 0.0
                            && not settled[j]
                            && (if rising then x[j] < upper[j] else x[j] > lower[j]))
                        |> fun ts ->
                            if ts.Length = 0 then
                                None
                            else
                                Some(Array.minBy (fun t -> outside[t]) ts)

                match enters with
                | None ->
                    // Settled: `k` leaves the basis, so no later move changes it.
                    settled[k] <- true

                    match row with
                    | None -> Ok()
                    | Some i ->
                        match
                            Array.init outside.Length id
                            |> Array.filter (fun t -> not settled[outside[t]] && moves[t * m + i] <> 0.0)
                        with
                        | [||] -> Ok()
                        | ts -> exchange i (Array.minBy (fun t -> outside[t]) ts)
                | Some t ->
                    let j = outside[t]
                    let rising = (effect t < 0.0) = (x[k] > 0.0)
                    let sign = if rising then 1.0 else -1.0

                    let stop (c: int) (rate: float) : float =
                        if c = k then nearest k
                        elif rate > 0.0 then upper[c]
                        else lower[c]

                    // Each coefficient that moves, its rate and where it must stop: the entering one first.
                    let moving =
                        Array.append
                            [| j, sign |]
                            (Array.init m (fun i -> basis[i], sign * moves[t * m + i])
                             |> Array.filter (fun (_, rate) -> rate <> 0.0))
                        |> Array.map (fun (c, rate) -> struct (c, rate, stop c rate))

                    let limited =
                        moving
                        |> Array.filter (fun (struct (_, _, s)) -> not (System.Double.IsInfinity s))
                        |> Array.map (fun (struct (c, rate, s)) -> struct (c, room c rate s))

                    let struct (_, step) =
                        Array.reduce
                            (fun (struct (_, a) as u) (struct (_, b) as v) -> if Wide.less b a then v else u)
                            limited

                    let leaves =
                        limited
                        |> Array.filter (fun (struct (_, a)) -> not (Wide.less step a))
                        |> Array.map (fun (struct (c, _)) -> c)
                        |> Array.min

                    for struct (c, rate, s) in moving do
                        let reached =
                            limited |> Array.exists (fun (struct (d, a)) -> d = c && not (Wide.less step a))

                        x[c] <-
                            if reached then
                                s
                            else
                                Wide.add (Wide.make x[c] 0) (Wide.mul step (Wide.make rate (-pr.Scale[c])))
                                |> Wide.toFloat
                                |> between lower[c] upper[c]

                    if leaves = j then
                        level k tried
                    else
                        exchange (Array.findIndex (fun b -> b = leaves) basis) t
                        |> Result.bind (fun () ->
                            let now = List.ofArray (Array.sort basis)

                            // Without rounding, a basis comes back only with `k` nearer to zero.
                            match Map.tryFind now tried with
                            | Some was when abs x[k] >= was ->
                                Error(LimitedError.Dependent(List.sort (List.ofArray columns)))
                            | _ -> level k (Map.add now (abs x[k]) tried))

            express ()
            |> Result.bind (fun () ->
                Array.sortDescending columns
                |> Array.fold (fun acc k -> acc |> Result.bind (fun () -> level k Map.empty)) (Ok()))
            |> Result.map (fun () -> List.ofArray outside)

    /// The search (D1000019.1 item 5), from the plain solution `start` brought within its limits.
    let private search
        (acc: QRAccumulator)
        (pr: LimitedProblem.Problem)
        (lower: float[])
        (upper: float[])
        (start: float[])
        : Result<LimitedFit, LimitedError> =
        let p = pr.Cols
        let clamp (j: int) (v: float) : float = between lower[j] upper[j] v

        // The iterate: always within the limits, a held coefficient exactly at its own.
        let x = Array.init p (fun j -> clamp j start[j])

        let state =
            Array.init p (fun j ->
                if lower[j] = upper[j] then LimitState.Fixed
                elif start[j] < lower[j] then LimitState.AtLower
                elif start[j] > upper[j] then LimitState.AtUpper
                else LimitState.Free)

        for j in 0 .. p - 1 do
            match state[j] with
            | LimitState.Fixed
            | LimitState.AtLower -> x[j] <- lower[j]
            | LimitState.AtUpper -> x[j] <- upper[j]
            | _ -> x[j] <- bounded x[j]

        let hold (j: int) (low: bool) : unit =
            state[j] <- if low then LimitState.AtLower else LimitState.AtUpper
            x[j] <- if low then lower[j] else upper[j]

        // The plain solve is the first.
        let mutable solves = 1

        let run () : Result<LimitedProblem.Solved, LimitedError> =
            solves <- solves + 1

            LimitedProblem.solve false pr (Array.filter (fun j -> state[j] = LimitState.Free) (Array.init p id)) x
            |> Result.bind (fun s ->
                match LimitedProblem.undecided pr s lower upper with
                | Some j -> Error(LimitedError.OutOfRange j)
                | None -> Ok s)

        /// Move towards the solve as far as the limits allow, holding what stops the move, until a solve is
        /// itself allowed.
        let rec settle (s: LimitedProblem.Solved) : Result<LimitedProblem.Solved, LimitedError> =
            let at = Array.map (LimitedProblem.value pr s) s.Free

            let blocked =
                Array.zip s.Free at |> Array.filter (fun (j, v) -> v < lower[j] || v > upper[j])

            if blocked.Length = 0 then
                Array.iter2 (fun j v -> x[j] <- bounded v) s.Free at

                for j in s.Aliased do
                    state[j] <- LimitState.Omitted

                Ok s
            else
                let towards (j: int) =
                    Wide.make s.Z[j] (s.Exponent - pr.Scale[j])

                // The part of the way to the solve at which each one meets its limit: in `[0, 1)`.
                let parts =
                    blocked
                    |> Array.map (fun (j, v) ->
                        let from = Wide.make x[j] 0
                        let limit = if v < lower[j] then lower[j] else upper[j]
                        Wide.div (Wide.sub from (Wide.make limit 0)) (Wide.sub from (towards j)))

                let part = Array.reduce (fun a b -> if Wide.less b a then b else a) parts

                for j in s.Free do
                    let from = Wide.make x[j] 0

                    x[j] <-
                        Wide.add from (Wide.mul part (Wide.sub (towards j) from))
                        |> Wide.toFloat
                        |> clamp j

                Array.iter2
                    (fun (j, v) a ->
                        if not (Wide.less part a) then
                            hold j (v < lower[j]))
                    blocked
                    parts

                run () |> Result.bind settle

        /// The ways a coefficient held or left out may move: up, down.
        let may (j: int) : bool * bool =
            match state[j] with
            | LimitState.AtLower -> true, false
            | LimitState.AtUpper -> false, true
            | LimitState.Omitted -> x[j] < upper[j], x[j] > lower[j]
            | _ -> false, false

        let answer (s: LimitedProblem.Solved) (idle: int[]) : Result<LimitedFit, LimitedError> =
            // The columns that depend on earlier ones no limit presses on: left out where they are at zero.
            let named =
                if idle.Length = 0 then
                    Ok [||]
                else
                    let columns = Array.sort (Array.append s.Free idle)

                    LimitedProblem.independent pr columns (Array.zeroCreate p)
                    |> Result.map (fun (_, _, aliased) -> aliased)
                    |> Result.mapError LimitedError.Refused

            named
            |> Result.bind (fun dependent ->
                for j in dependent do
                    if x[j] = 0.0 && state[j] <> LimitState.Free then
                        state[j] <- LimitState.Omitted

                let coefficients =
                    Array.init p (fun j ->
                        match state[j] with
                        | LimitState.Omitted -> None
                        | LimitState.Free -> Some(LimitedProblem.value pr s j)
                        | _ -> Some x[j])

                match Array.tryFindIndex (Option.exists System.Double.IsInfinity) coefficients with
                | Some j -> Error(LimitedError.SolutionOverflow j)
                | None ->
                    let rss = acc.RawRss + Binary.ldexp s.Fit.Rss (2 * s.Exponent)

                    Ok(
                        LimitedFit(
                            List.ofArray coefficients,
                            List.ofArray state,
                            Kernels.canonical rss,
                            acc.Count,
                            solves
                        )
                    ))

        /// The held set, as text.
        let key () : string =
            state
            |> Array.map (fun c ->
                match c with
                | LimitState.AtLower -> "l"
                | LimitState.AtUpper -> "u"
                | LimitState.Omitted -> "o"
                | _ -> "f")
            |> String.concat ""

        /// From a solve the limits allow: free the coefficient whose release gains most, or, when none gains,
        /// choose among the best answers and give the one the rule names.
        let rec improve (before: Set<string>) (s: LimitedProblem.Solved) : Result<LimitedFit, LimitedError> =
            if Set.contains (key ()) before then
                Error(LimitedError.NotSettled solves)
            else
                let seen = Set.add (key ()) before

                // The kept free columns folded first, then the others that may move: below the kept rows are
                // each one's part outside the free columns, and the residual.
                let kept = s.Kept
                let others = Array.filter (fun j -> may j <> (false, false)) (Array.init p id)
                let f = kept.Length
                let w = f + others.Length + 1

                let both = (LimitedProblem.fold pr (Array.append kept others) s.Rest).State
                let residual = Array.init others.Length (fun i -> both[(f + i) * w + w - 1])
                let residualNorm = Kernels.norm2 residual 0 residual.Length

                let size = Array.fold (fun acc j -> acc + pr.Norm[j] * abs s.Z[j]) s.Size kept

                let keptTerms = LimitedProblem.termsOf pr s.Fit kept

                // For each: the length the fit gains when it alone is freed (negative where its limit presses on
                // it), and the rounding of that length.
                let gains =
                    others
                    |> Array.mapi (fun a j ->
                        let part = Array.init (a + 1) (fun i -> both[(f + i) * w + f + a])
                        let apart = Kernels.norm2 part 0 part.Length

                        let pull =
                            if apart = 0.0 then
                                0.0
                            else
                                Kernels.dot part 0 residual 0 part.Length / apart

                        let up, down = may j

                        let gain =
                            if up && down then abs pull
                            elif up then pull
                            else -pull

                        // The part outside the free columns is a difference: its rounding is a share of its terms.
                        let top (i: int) = both[i * w + f + a]
                        let mutable most = pr.Norm[j]

                        for i in 0 .. f - 1 do
                            most <- most + abs (top i) * keptTerms[i]

                        let rounding (terms: float) =
                            pr.Tau * (terms / apart * residualNorm + size)

                        if apart > pr.Tau * most && abs gain > rounding most then
                            struct (gain, rounding most)
                        else
                            // `most` is an upper bound of the terms; these are the terms.
                            let mutable terms = pr.Norm[j]

                            for k in 0 .. f - 1 do
                                let mutable g = 0.0

                                for i in k .. f - 1 do
                                    let v = s.Fit.RInverse[k, i] * top i
                                    g <- g + v

                                terms <- terms + abs g * pr.Norm[kept[k]]

                            if apart <= pr.Tau * terms then
                                // It depends on the free columns, so freeing it changes no fitted value.
                                struct (0.0, 0.0)
                            else
                                struct (gain, rounding terms))

                let wanted =
                    List.init others.Length id
                    |> List.filter (fun a -> let struct (gain, rounding) = gains[a] in gain > rounding)
                    // Stable: the lowest column first where two gain the same.
                    |> List.sortWith (fun a b ->
                        let struct (ga, _) = gains[a]
                        let struct (gb, _) = gains[b]
                        compare gb ga)

                /// The first wanted column whose own solve finds it independent, then the solve the limits allow.
                /// A dependent one is passed over: its gain is made of rounding (D1000019.1 item 5).
                let rec free (candidates: int list) : Result<LimitedProblem.Solved option, LimitedError> =
                    match candidates with
                    | [] -> Ok None
                    | a :: rest ->
                        let was = state[others[a]]
                        state[others[a]] <- LimitState.Free

                        run ()
                        |> Result.bind (fun tried ->
                            if tried.Kept.Length = f then
                                state[others[a]] <- was
                                free rest
                            else
                                settle tried |> Result.map Some)

                free wanted
                |> Result.bind (fun freed ->
                    match freed with
                    | Some settled -> improve seen settled
                    | None ->
                        let idle =
                            Array.init others.Length id
                            |> Array.filter (fun a -> let struct (gain, rounding) = gains[a] in gain >= -rounding)
                            |> Array.map (fun a -> others[a])

                        if idle.Length = 0 then
                            answer s idle
                        else
                            let held = Array.copy state

                            choose pr lower upper (Array.append kept idle) x
                            |> Result.bind (fun outside ->
                                if List.isEmpty outside then
                                    // Independent: each value is determined, and one left out is one solved for.
                                    for j in idle do
                                        if state[j] = LimitState.Omitted then
                                            state[j] <- LimitState.Free
                                else
                                    for j in Array.append kept idle do
                                        if x[j] = lower[j] then
                                            hold j true
                                        elif x[j] = upper[j] then
                                            hold j false
                                        elif x[j] = 0.0 && List.contains j outside then
                                            state[j] <- LimitState.Omitted
                                        else
                                            state[j] <- LimitState.Free

                                if state = held then
                                    answer s idle
                                else
                                    run () |> Result.bind settle |> Result.bind (improve seen)))

        run () |> Result.bind settle |> Result.bind (improve Set.empty)

    /// The best allowed answer over the rows an accumulator holds. The plain solve,
    /// `LeastSquares.ofAccumulator`, runs first: where each of its coefficients is within its limits, the
    /// ends included, and each aliased column's limits allow zero, its bits are the answer. Otherwise the
    /// search runs on the accumulator's triangle, so its cost does not depend on the number of rows, and a
    /// caller whose limits change folds the rows once.
    let ofAccumulator
        (lower: Vector<float>)
        (upper: Vector<float>)
        (acc: QRAccumulator)
        : Result<LimitedFit, LimitedError> =
        match limitRefusal acc.Cols lower upper with
        | Some e -> Error e
        | None ->
            match LeastSquares.ofAccumulator acc with
            | Error e -> Error(LimitedError.Refused e)
            | Ok plain ->
                let low, high = Vector.toArray lower, Vector.toArray upper

                let start =
                    plain.Coefficients
                    |> List.map (fun c ->
                        match c with
                        | Some v when not (System.Double.IsNaN v) -> v
                        | _ -> 0.0)
                    |> List.toArray

                let asPlain () =
                    let states =
                        plain.Coefficients
                        |> List.map (fun c -> if c.IsSome then LimitState.Free else LimitState.Omitted)

                    Ok(LimitedFit(plain.Coefficients, states, plain.Rss, plain.Count, 1))

                let unlimited =
                    Array.forall System.Double.IsNegativeInfinity low
                    && Array.forall System.Double.IsPositiveInfinity high

                let every = Array.init acc.Cols id

                if unlimited then
                    // Nothing is decided, so nothing is asked of the range.
                    asPlain ()
                else
                    LimitedProblem.ofAccumulator acc
                    |> Result.bind (fun pr ->
                        if Array.forall (fun j -> start[j] >= low[j] && start[j] <= high[j]) every then
                            // The same solve at unit size. Where its answer differs, the plain one overflowed or
                            // rounded a product away, and its place within the limits says nothing.
                            LimitedProblem.solve true pr every start
                            |> Result.bind (fun s ->
                                match LimitedProblem.undecided pr s low high with
                                | Some j -> Error(LimitedError.OutOfRange j)
                                | None when
                                    s.Fit.Aliased = plain.Aliased
                                    && Array.forall (fun j -> LimitedProblem.value pr s j = start[j]) every
                                    ->
                                    asPlain ()
                                | None -> search acc pr low high start)
                        else
                            search acc pr low high start)

    /// The best allowed answer for the responses `y` on the columns of `x`, with prior weights `weights`:
    /// the rows folded into an empty accumulator in order, then `ofAccumulator`. Refused also as
    /// `QRAccumulator.addRows` refuses.
    let solve
        (lower: Vector<float>)
        (upper: Vector<float>)
        (x: Matrix)
        (y: Vector<float>)
        (weights: Vector<float>)
        : Result<LimitedFit, LimitedError> =
        QRAccumulator.empty x.Cols
        |> QRAccumulator.addRows x y weights
        |> Result.mapError LimitedError.Refused
        |> Result.bind (fun acc ->
            ofAccumulator lower upper acc
            |> Result.bind (fun fit ->
                // Every number of a column that is not zero, times its row's `√weight`, underflowed to zero: the
                // rows folded are not the caller's.
                let vanished (k: int) : bool =
                    let cell i = if k = x.Cols then y[i] else x[i, k]

                    let rows =
                        Array.filter (fun i -> weights[i] > 0.0 && cell i <> 0.0) (Array.init x.Rows id)

                    rows.Length > 0 && Array.forall (fun i -> cell i * sqrt weights[i] = 0.0) rows

                let limited =
                    Vector.toArray lower |> Array.exists (fun v -> not (System.Double.IsInfinity v))
                    || Vector.toArray upper |> Array.exists (fun v -> not (System.Double.IsInfinity v))

                match
                    (if limited then
                         Array.tryFind vanished (Array.init (x.Cols + 1) id)
                     else
                         None)
                with
                | Some k -> Error(LimitedError.OutOfRange k)
                | None -> Ok fit))
