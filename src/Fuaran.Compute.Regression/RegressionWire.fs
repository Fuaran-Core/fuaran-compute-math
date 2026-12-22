namespace Fuaran.Compute.Regression

open Fuaran.Core
open Fuaran.Compute.LinearAlgebra

/// The wire form of a `QRAccumulator` through `Fuaran.Core.Wire` (Phase 591), so a primed fit survives a
/// restart and continues to the same bits. Its floats are spelled as `LinAlgWire` spells a matrix's:
/// each the IEEE-754 binary64 bit pattern, sixteen lowercase hex digits, the floats of one member
/// concatenated in one string, a NaN written as `7ff8000000000000` on every host. The document is
/// canonical JSON (`Rendering.CrossHost`), its member set closed:
///
///   `{"$type":"qrAccumulator","cols":p,"count":n,"qty":…,"r":…,"rss":…}` — `r` the upper triangle
///   of `R` row by row (`R[0,0..p−1]`, then `R[1,1..p−1]`, …), `qty` the `p` entries of `Qᵀy`.
///
/// A decoded accumulator is refused unless it is one `QRAccumulator` could have built: every
/// diagonal entry of `R` and the residual sum of squares without the sign bit (a NaN aside). The codec
/// left `LinAlgWire` with the accumulator in Phase 632 (DECISIONS.md D75); its bytes did not move.
[<RequireQualifiedAccess>]
module RegressionWire =

    // ---- the accumulator -----------------------------------------------------------------------

    /// The accumulator as a wire value.
    let accumulatorToJson (acc: QRAccumulator) : JVal =
        let p = acc.Cols
        let w = p + 1

        let triangle =
            [| for i in 0 .. p - 1 do
                   for j in i .. p - 1 -> acc.State[i * w + j] |]

        Canonical.typed
            "qrAccumulator"
            [ "cols", JInt p
              "count", JInt acc.Count
              "qty", JStr(LinAlgWire.bitsText p (fun j -> acc.State[j * w + p]))
              "r", JStr(LinAlgWire.bitsText triangle.Length (fun k -> triangle[k]))
              "rss", JStr(LinAlgWire.bitsText 1 (fun _ -> acc.RawRss)) ]

    let private signBit (x: float) : bool =
        not (System.Double.IsNaN x) && (x < 0.0 || (x = 0.0 && 1.0 / x < 0.0))

    /// The accumulator a wire value holds, or the typed refusal: the matrix's refusals, plus a diagonal
    /// entry of `R` or the residual sum of squares carrying the sign bit, which no accumulator builds.
    let accumulatorOfJson (value: JVal) : Result<QRAccumulator, DecodeError> =
        Decoder.closed
            [ "$type"; "cols"; "count"; "qty"; "r"; "rss" ]
            (LinAlgWire.typeIs "qrAccumulator"
             |> Decoder.bind (fun () ->
                 Decoder.pair (LinAlgWire.nonNegativeInt "cols") (LinAlgWire.nonNegativeInt "count") (fun p n -> p, n)
                 |> Decoder.andThen (fun (p, n) -> LinAlgWire.bounded p (int64 p + 1L) |> Result.map (fun () -> p, n))
                 |> Decoder.bind (fun (p, n) ->
                     let w = p + 1

                     Decoder.pair (LinAlgWire.bitsField "r" (p * w / 2)) (LinAlgWire.bitsField "qty" p) (fun t q ->
                         t, q)
                     |> Decoder.bind (fun (triangle, q) ->
                         Decoder.field
                             "rss"
                             (Decoder.str
                              |> Decoder.andThen (LinAlgWire.floatsOf 1)
                              |> Decoder.andThen (fun rss ->
                                  if signBit rss[0] then
                                      Error(
                                          RootDecodeCode.OutOfRange,
                                          "a residual sum of squares without the sign bit",
                                          "a negative value"
                                      )
                                  else
                                      Ok rss[0]))
                         |> Decoder.andThen (fun rss ->
                             let state = Array.zeroCreate<float> (p * w)
                             let mutable k = 0
                             let mutable badDiagonal = -1

                             for i in 0 .. p - 1 do
                                 for j in i .. p - 1 do
                                     state[i * w + j] <- triangle[k]

                                     if i = j && badDiagonal < 0 && signBit triangle[k] then
                                         badDiagonal <- i

                                     k <- k + 1

                                 state[i * w + p] <- q[i]

                             if badDiagonal >= 0 then
                                 Error(
                                     RootDecodeCode.OutOfRange,
                                     "a diagonal of R without the sign bit",
                                     sprintf "R[%d,%d] is negative" badDiagonal badDiagonal
                                 )
                             else
                                 Ok(QRAccumulator(p, n, state, rss)))))))
            value

    /// The canonical text of an accumulator: the same bytes on every host.
    let encodeAccumulator (acc: QRAccumulator) : string =
        Canonical.write Rendering.CrossHost (accumulatorToJson acc)

    /// The accumulator canonical text holds.
    let decodeAccumulator (text: string) : Result<QRAccumulator, DecodeError> =
        Canonical.read text |> Result.bind accumulatorOfJson

    // ---- the limited fit (Phase 19) ------------------------------------------------------------

    let private stateName (s: LimitState) : string =
        match s with
        | LimitState.Free -> "free"
        | LimitState.AtLower -> "lower"
        | LimitState.AtUpper -> "upper"
        | LimitState.Fixed -> "fixed"
        | LimitState.Omitted -> "omitted"

    let private stateNamed (name: string) : Result<LimitState, RootDecodeCode * string * string> =
        [ LimitState.Free
          LimitState.AtLower
          LimitState.AtUpper
          LimitState.Fixed
          LimitState.Omitted ]
        |> List.tryFind (fun s -> stateName s = name)
        |> Option.map Ok
        |> Option.defaultValue (
            Error(RootDecodeCode.OutOfRange, "one of free, lower, upper, fixed and omitted", sprintf "'%s'" name)
        )

    /// A limited fit as a wire value:
    /// `{"$type":"limitedFit","coefficients":…,"cols":p,"count":n,"rss":…,"solves":s,"states":[…]}`, each
    /// state one of `free`, `lower`, `upper`, `fixed` and `omitted`, an omitted coefficient written as the
    /// `+0` it stands for.
    let limitedFitToJson (fit: LimitedFit) : JVal =
        let b = fit.Coefficients |> List.map (Option.defaultValue 0.0) |> List.toArray

        Canonical.typed
            "limitedFit"
            [ "coefficients", JStr(LinAlgWire.bitsText b.Length (fun j -> b[j]))
              "cols", JInt b.Length
              "count", JInt fit.Count
              "rss", JStr(LinAlgWire.bitsText 1 (fun _ -> fit.Rss))
              "solves", JInt fit.Solves
              "states", JArr [ for s in fit.States -> JStr(stateName s) ] ]

    /// The limited fit a wire value holds, or the typed refusal: a wrong `$type`, a member beyond the closed
    /// set, a negative count, `coefficients` or `states` not `cols` long, a state that is none of the five, a
    /// coefficient that is not finite, an omitted one that is not `+0`, a residual sum of squares that is a
    /// NaN or carries the sign bit, or no solve.
    let limitedFitOfJson (value: JVal) : Result<LimitedFit, DecodeError> =
        let outOfRange expected got =
            Error(RootDecodeCode.OutOfRange, expected, got)

        Decoder.closed
            [ "$type"; "coefficients"; "cols"; "count"; "rss"; "solves"; "states" ]
            (LinAlgWire.typeIs "limitedFit"
             |> Decoder.bind (fun () ->
                 Decoder.pair
                     (LinAlgWire.nonNegativeInt "cols")
                     (Decoder.pair (LinAlgWire.nonNegativeInt "count") (LinAlgWire.nonNegativeInt "solves") (fun n s ->
                         n, s))
                     (fun p ns -> p, ns)
                 |> Decoder.andThen (fun (p, ns) -> LinAlgWire.bounded p 1L |> Result.map (fun () -> p, ns))
                 |> Decoder.bind (fun (p, (count, solves)) ->
                     Decoder.pair
                         (LinAlgWire.bitsField "coefficients" p)
                         (Decoder.pair
                             (LinAlgWire.bitsField "rss" 1)
                             (Decoder.field "states" (Decoder.list (Decoder.str |> Decoder.andThen stateNamed)))
                             (fun rss states -> rss[0], states))
                         (fun b rest -> b, rest)
                     |> Decoder.andThen (fun (b, (rss, states)) ->
                         let finite (v: float) =
                             not (System.Double.IsNaN v || System.Double.IsInfinity v)

                         if states.Length <> p then
                             outOfRange (sprintf "%d states" p) (sprintf "%d states" states.Length)
                         elif solves < 1 then
                             outOfRange "at least one solve" "0 solves"
                         elif System.Double.IsNaN rss || signBit rss then
                             outOfRange
                                 "a residual sum of squares, not a NaN, without the sign bit"
                                 "one that is not"
                         elif not (Array.forall finite b) then
                             outOfRange "finite coefficients" "one that is not"
                         elif
                             List.exists2
                                 (fun s v -> s = LimitState.Omitted && (v <> 0.0 || signBit v))
                                 states
                                 (List.ofArray b)
                         then
                             outOfRange "an omitted coefficient written as +0" "another number"
                         else
                             let coefficients =
                                 List.map2
                                     (fun s v -> if s = LimitState.Omitted then None else Some v)
                                     states
                                     (List.ofArray b)

                             Ok(LimitedFit(coefficients, states, rss, count, solves))))))
            value

    /// The canonical text of a limited fit: the same bytes on every host.
    let encodeLimitedFit (fit: LimitedFit) : string =
        Canonical.write Rendering.CrossHost (limitedFitToJson fit)

    /// The limited fit canonical text holds.
    let decodeLimitedFit (text: string) : Result<LimitedFit, DecodeError> =
        Canonical.read text |> Result.bind limitedFitOfJson
