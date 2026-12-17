namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

/// The wire form of a `Matrix` through `Fuaran.Core.Wire` (Phase 591). Every float travels as its IEEE-754
/// binary64 bit pattern, sixteen lowercase hex digits, the floats of one member concatenated in one
/// string — never as decimal text, so nothing is rounded on the way through. A NaN is written as
/// `7ff8000000000000` on every host and read back as the host's own NaN, so the document a state
/// encodes to is the same bytes on every host. Each document is canonical JSON
/// (`Rendering.CrossHost`), its member set closed:
///
///   `{"$type":"matrix","bits":…,"cols":c,"rows":r}` — the elements in column-major order.
///
/// The bit-pattern spelling and the shape checks are `internal`, so the least-squares accumulator's
/// codec in Fuaran.Compute.Regression (`RegressionWire`, its own package since Phase 632, DECISIONS.md
/// D75) writes and reads its floats through the same routines rather than a copy of them.
[<RequireQualifiedAccess>]
module LinAlgWire =

    let private digits = "0123456789abcdef"

    /// The bit pattern written for any NaN.
    let private nanBits: int64 = 0x7ff8000000000000L

    let private writeBits (sb: System.Text.StringBuilder) (x: float) : unit =
        let b =
            if System.Double.IsNaN x then
                nanBits
            else
                System.BitConverter.DoubleToInt64Bits x

        for k in 0..15 do
            sb.Append(digits[int ((b >>> (4 * (15 - k))) &&& 0xFL)]) |> ignore

    let internal bitsText (count: int) (at: int -> float) : string =
        let sb = System.Text.StringBuilder(16 * count)

        for k in 0 .. count - 1 do
            writeBits sb (at k)

        sb.ToString()

    let private hexDigit (c: char) : int =
        if c >= '0' && c <= '9' then int c - int '0'
        elif c >= 'a' && c <= 'f' then int c - int 'a' + 10
        else -1

    /// The `count` floats of a bits text, or why it is not one.
    let internal floatsOf (count: int) (text: string) : Result<float[], RootDecodeCode * string * string> =
        if int64 text.Length <> 16L * int64 count then
            Error(
                RootDecodeCode.OutOfRange,
                sprintf "%d floats as %d hex digits" count (16 * count),
                sprintf "%d characters" text.Length
            )
        else
            let out = Array.zeroCreate<float> count
            let mutable bad = -1
            let mutable k = 0

            while bad < 0 && k < count do
                let mutable b = 0L
                let mutable d = 0

                while bad < 0 && d < 16 do
                    let h = hexDigit text[16 * k + d]

                    if h < 0 then
                        bad <- 16 * k + d
                    else
                        b <- (b <<< 4) ||| int64 h

                    d <- d + 1

                let x = System.BitConverter.Int64BitsToDouble b
                out[k] <- if System.Double.IsNaN x then System.Double.NaN else x
                k <- k + 1

            if bad >= 0 then
                Error(
                    RootDecodeCode.OutOfRange,
                    "lowercase hex digits",
                    sprintf "the character at %d is '%c'" bad text[bad]
                )
            else
                Ok out

    let internal bitsField (name: string) (count: int) : Decoder<float[]> =
        Decoder.field name (Decoder.str |> Decoder.andThen (floatsOf count))

    let internal nonNegativeInt (name: string) : Decoder<int> =
        Decoder.field
            name
            (Decoder.int
             |> Decoder.andThen (fun v ->
                 if v < 0 then
                     Error(RootDecodeCode.OutOfRange, "a count of zero or more", string v)
                 else
                     Ok v))

    let internal typeIs (tag: string) : Decoder<unit> =
        Decoder.field
            "$type"
            (Decoder.str
             |> Decoder.andThen (fun t ->
                 if t = tag then
                     Ok()
                 else
                     Error(RootDecodeCode.UnknownTag, tag, t)))

    /// Below `2³¹` floats in one member, so no length computed from a decoded count overflows.
    let internal bounded (rows: int) (cols: int64) : Result<unit, RootDecodeCode * string * string> =
        if int64 rows * cols > int64 System.Int32.MaxValue / 16L then
            Error(RootDecodeCode.LimitExceeded, "a matrix below 2^27 elements", sprintf "%d by %d" rows cols)
        else
            Ok()

    // ---- the matrix ----------------------------------------------------------------------------

    /// The matrix as a wire value.
    let matrixToJson (m: Matrix) : JVal =
        let data = Matrix.toColumnMajor m

        Canonical.typed
            "matrix"
            [ "bits", JStr(bitsText data.Length (fun k -> data[k]))
              "cols", JInt m.Cols
              "rows", JInt m.Rows ]

    /// The matrix a wire value holds, or the typed refusal: a member outside the closed set, a wrong
    /// `$type`, a negative or oversized shape, or a `bits` member that is not `rows · cols` floats.
    let matrixOfJson (value: JVal) : Result<Matrix, DecodeError> =
        Decoder.closed
            [ "$type"; "bits"; "cols"; "rows" ]
            (typeIs "matrix"
             |> Decoder.bind (fun () ->
                 Decoder.pair (nonNegativeInt "rows") (nonNegativeInt "cols") (fun r c -> r, c)
                 |> Decoder.andThen (fun (r, c) -> bounded r (int64 c) |> Result.map (fun () -> r, c))
                 |> Decoder.bind (fun (r, c) ->
                     bitsField "bits" (r * c)
                     |> Decoder.map (fun data -> Matrix.init r c (fun i j -> data[j * r + i])))))
            value

    /// The canonical text of a matrix: the same bytes on every host.
    let encodeMatrix (m: Matrix) : string =
        Canonical.write Rendering.CrossHost (matrixToJson m)

    /// The matrix canonical text holds.
    let decodeMatrix (text: string) : Result<Matrix, DecodeError> =
        Canonical.read text |> Result.bind matrixOfJson

    // ---- the factorizations (compute#5, D1000005.1 item 7) ----------------------------------------

    /// A factor's `n` scales, the exponents of the powers of two it is held at: `−1074 .. 1074` holds every one a finite
    /// matrix gives.
    let private scalesField (n: int) : Decoder<int[]> =
        Decoder.field
            "scales"
            (Decoder.list Decoder.int
             |> Decoder.andThen (fun cs ->
                 let cs = List.toArray cs

                 if cs.Length <> n then
                     Error(RootDecodeCode.OutOfRange, sprintf "%d scales" n, sprintf "%d scales" cs.Length)
                 else
                     match Array.tryFind (fun v -> v < -1074 || v > 1074) cs with
                     | Some v -> Error(RootDecodeCode.OutOfRange, "a scale from -1074 to 1074", string v)
                     | None -> Ok cs))

    /// A factor's order, bounded as a matrix's shape is.
    let private orderField: Decoder<int> =
        nonNegativeInt "order"
        |> Decoder.andThen (fun n -> bounded n (int64 n) |> Result.map (fun () -> n))

    let private outOfRange (what: string) (i: int) (j: int) =
        Error(RootDecodeCode.OutOfRange, what, sprintf "the entry at row %d, column %d" i j)

    /// The first entry of an `n` by `n` column-major array at which `bad i j v` holds.
    let private firstWhere (n: int) (a: float[]) (bad: int -> int -> float -> bool) : (int * int) option =
        let mutable found = None
        let mutable j = 0

        while found.IsNone && j < n do
            let mutable i = 0

            while found.IsNone && i < n do
                if bad i j a[j * n + i] then
                    found <- Some(i, j)

                i <- i + 1

            j <- j + 1

        found

    let private notFinite (v: float) =
        System.Double.IsNaN v || System.Double.IsInfinity v

    /// The Cholesky factor as a wire value: `{"$type":"cholesky","bits":…,"order":n,"scales":[…]}`, `bits`
    /// the factor `R` at its scales in column-major order, zeros below the diagonal, with
    /// `D · A · D = Rᵀ · R` for `D = diag(2^scales[j])`.
    let choleskyToJson (f: CholeskyFactor) : JVal =
        let data = Matrix.toColumnMajor f.R.Matrix

        Canonical.typed
            "cholesky"
            [ "bits", JStr(bitsText data.Length (fun k -> data[k]))
              "order", JInt f.Order
              "scales", JArr [ for c in f.Scales -> JInt c ] ]

    /// The Cholesky factor a wire value holds, or the typed refusal: a member outside the closed set, a
    /// wrong `$type`, a negative or oversized order, `scales` not `order` integers in `−1074 .. 1074`, a
    /// `bits` member that is not `order²` floats, or a factor no factorization gives — an entry not finite, an entry
    /// below the diagonal not zero, or a diagonal entry not positive.
    let choleskyOfJson (value: JVal) : Result<CholeskyFactor, DecodeError> =
        Decoder.closed
            [ "$type"; "bits"; "order"; "scales" ]
            (typeIs "cholesky"
             |> Decoder.bind (fun () ->
                 orderField
                 |> Decoder.bind (fun n -> scalesField n |> Decoder.map (fun s -> n, s))
                 |> Decoder.bind (fun (n, s) ->
                     bitsField "bits" (n * n)
                     |> Decoder.andThen (fun r ->
                         match firstWhere n r (fun _ _ v -> notFinite v) with
                         | Some(i, j) -> outOfRange "a finite entry" i j
                         | None ->
                             match firstWhere n r (fun i j v -> i > j && v <> 0.0) with
                             | Some(i, j) -> outOfRange "a zero below the diagonal" i j
                             | None ->
                                 match firstWhere n r (fun i j v -> i = j && not (v > 0.0)) with
                                 | Some(i, j) -> outOfRange "a positive diagonal entry" i j
                                 | None ->
                                     Ok(
                                         CholeskyFactor(
                                             UpperTriangular(Matrix.init n n (fun i j -> r[j * n + i])),
                                             s
                                         )
                                     )))))
            value

    /// The canonical text of a Cholesky factor: the same bytes on every host.
    let encodeCholesky (f: CholeskyFactor) : string =
        Canonical.write Rendering.CrossHost (choleskyToJson f)

    /// The Cholesky factor canonical text holds.
    let decodeCholesky (text: string) : Result<CholeskyFactor, DecodeError> =
        Canonical.read text |> Result.bind choleskyOfJson

    /// The LU factor as a wire value: `{"$type":"lu","bits":…,"order":n,"pivots":[…],"scales":[…]}`, `bits`
    /// the multipliers of `L` below the diagonal and `U` at its scales on and above it, column-major,
    /// and `pivots[k]` the row interchanged with row `k` at step `k`, with `P · A · D = L · U` for
    /// `D = diag(2^scales[j])`.
    let luToJson (f: LUFactor) : JVal =
        let data = Matrix.toColumnMajor f.Packed

        Canonical.typed
            "lu"
            [ "bits", JStr(bitsText data.Length (fun k -> data[k]))
              "order", JInt f.Order
              "pivots", JArr [ for p in f.Pivots -> JInt p ]
              "scales", JArr [ for c in f.Scales -> JInt c ] ]

    /// The LU factor a wire value holds, or the typed refusal: a member outside the closed set, a wrong
    /// `$type`, a negative or oversized order, `scales` not `order` integers in `−1074 .. 1074`, a `bits`
    /// member that is not `order²` floats, `pivots` not `order` rows with `pivots[k]` from `k` to
    /// `order − 1`, or a factor no factorization gives — an entry not finite, or a multiplier above one in
    /// magnitude.
    let luOfJson (value: JVal) : Result<LUFactor, DecodeError> =
        Decoder.closed
            [ "$type"; "bits"; "order"; "pivots"; "scales" ]
            (typeIs "lu"
             |> Decoder.bind (fun () ->
                 orderField
                 |> Decoder.bind (fun n -> scalesField n |> Decoder.map (fun s -> n, s))
                 |> Decoder.bind (fun (n, s) ->
                     Decoder.pair
                         (bitsField "bits" (n * n))
                         (Decoder.field
                             "pivots"
                             (Decoder.list Decoder.int
                              |> Decoder.andThen (fun ps ->
                                  let ps = List.toArray ps

                                  if ps.Length <> n then
                                      Error(
                                          RootDecodeCode.OutOfRange,
                                          sprintf "%d pivots" n,
                                          sprintf "%d pivots" ps.Length
                                      )
                                  else
                                      match
                                          Array.tryFindIndex (fun k -> ps[k] < k || ps[k] >= n) [| 0 .. n - 1 |]
                                      with
                                      | Some k ->
                                          Error(
                                              RootDecodeCode.OutOfRange,
                                              sprintf "a pivot from %d to %d" k (n - 1),
                                              sprintf "pivot %d is %d" k ps[k]
                                          )
                                      | None -> Ok ps)))
                         (fun lu ps -> lu, ps)
                     |> Decoder.andThen (fun (lu, ps) ->
                         match firstWhere n lu (fun _ _ v -> notFinite v) with
                         | Some(i, j) -> outOfRange "a finite entry" i j
                         | None ->
                             match firstWhere n lu (fun i j v -> i > j && abs v > 1.0) with
                             | Some(i, j) -> outOfRange "a multiplier at most one in magnitude" i j
                             | None -> Ok(LUFactor(Matrix.init n n (fun i j -> lu[j * n + i]), ps, s))))))
            value

    /// The canonical text of an LU factor: the same bytes on every host.
    let encodeLU (f: LUFactor) : string =
        Canonical.write Rendering.CrossHost (luToJson f)

    /// The LU factor canonical text holds.
    let decodeLU (text: string) : Result<LUFactor, DecodeError> =
        Canonical.read text |> Result.bind luOfJson
