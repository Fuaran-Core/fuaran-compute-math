module Fuaran.Compute.Tests.LinearAlgebraTests

// ---------------------------------------------------------------------------
// Phase 590 — Fuaran.Compute.LinearAlgebra held on both hosts.
//
//   * `LinearAlgebraLaws.laws` on .NET, and the probes that show its byte laws can
//     go red (a fused multiply-add answers the witness differently; a perturbed
//     column update is caught).
//   * The committed hard-input vectors (`conformance/laws/linear-algebra-laws.json`)
//     are the package's answers, rendered through the one corpus writer, and a
//     handful are checked against values worked by hand.
//   * The node leg: the same laws and the same document under Fable, the document
//     compared with the committed file byte for byte (since Phase 630 the elementary
//     package's laws and document too, ElementaryTests holding the .NET side, and
//     since Phase 632 the regression package's, RegressionTests holding its side).
//   * `Operations.exactness` is the published operation set, both ways.
//
// Phase 591 adds the batch factorizations and the matrix codec, and the probe that
// shows the rotation's byte law discriminates: a fused rotation answers other bits.
// Its streaming QR, least squares and the accumulator codec are Fuaran.Compute.Regression's
// since Phase 632 (RegressionTests).
// ---------------------------------------------------------------------------

open System
open System.Diagnostics
open System.IO
open System.Reflection
open Expecto
open Fuaran.Core
open Fuaran.Compute.LinearAlgebra

let private bits (x: float) = BitConverter.DoubleToInt64Bits x

let private committedPath () =
    Snapshots.repoFile (Path.Combine("conformance", "laws", LinearAlgebraVectors.fileName))

let private run (fileName: string) (arguments: string) (cwd: string) : int * string =
    let psi = ChildProcess.redirected fileName arguments
    psi.WorkingDirectory <- cwd
    use p = Process.Start psi
    let err = p.StandardError.ReadToEndAsync()
    let out = p.StandardOutput.ReadToEnd()
    p.WaitForExit()
    p.ExitCode, out + err.Result

/// The vector with this id, as the document's line for it.
let private lineOf (id: string) : string =
    LinearAlgebraVectors.render().Split('\n')
    |> Array.find (fun l -> l.Contains(sprintf "\"id\": \"%s\"" id))

/// The public functions of the package's operation modules, spelled `<Module>.<function>` — the census
/// `Operations.exactness` is held to.
let private publishedOperations () : Set<string> =
    let modules =
        set
            [ "Matrix"
              "Blas"
              "UpperTriangular"
              "Givens"
              "QR"
              "LinAlgWire"
              "Signal"
              "Cholesky"
              "LU"
              "Eigenvalues" ]

    typeof<Matrix>.Assembly.GetExportedTypes()
    |> Array.filter (fun t -> t.IsAbstract && t.IsSealed && t.Namespace = "Fuaran.Compute.LinearAlgebra")
    |> Array.collect (fun t ->
        let name =
            if t.Name.EndsWith "Module" then
                t.Name.Substring(0, t.Name.Length - "Module".Length)
            else
                t.Name

        if modules.Contains name then
            t.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
            |> Array.filter (fun m -> not m.IsSpecialName)
            |> Array.map (fun m -> name + "." + m.Name)
        else
            [||])
    |> Set.ofArray

[<Tests>]
let tests =
    testList
        "Phase 590 - linear algebra"
        [ testCase "linearAlgebraLaws hold on .NET"
          <| fun () ->
              for name, verdict in LinearAlgebraLaws.laws 590 200 do
                  match verdict with
                  | Ok() -> ()
                  | Error why -> failtestf "%s: %s" name why

          testCase "the fused-multiply-add witness discriminates: fused, it answers 2^-60; pinned, +0"
          <| fun () ->
              // The probe behind the no-contraction law, run the other way: were a product and a sum
              // fused, the witness would not answer zero, so the law's zero is evidence.
              let a = 1.0 + 1.0 / 1073741824.0
              let c = -(1.0 + 1.0 / 536870912.0)
              Expect.equal (Math.FusedMultiplyAdd(a, a, c)) (1.0 / 1152921504606846976.0) "fused: 2^-60"
              let pinned = Blas.dot (Vector.ofList [ 1.0; a ]) (Vector.ofList [ c; a ])
              Expect.equal (pinned |> Result.map bits) (Ok(bits 0.0)) "pinned: +0"

          testCase "a column update that rounds differently is caught by the native-versus-portable comparison"
          <| fun () ->
              // The witness of the law above, nine rows deep: column 0 holds -(1 + 2^-29) and column 1
              // 1 + 2^-30, so each row is (1 + 2^-30)^2 - (1 + 2^-29), +0 pinned and 2^-60 fused.
              let rows, cols = 9, 2
              let fa = 1.0 + 1.0 / 1073741824.0

              let a =
                  Array.init (rows * cols) (fun k -> if k < rows then -(1.0 + 1.0 / 536870912.0) else fa)

              let x = [| 1.0; fa |]
              let portable = Kernels.gemvWith Kernels.axpyColumnPortable a 0 rows cols x 0

              let fused =
                  Kernels.gemvWith
                      (fun s col co y n ->
                          for i in 0 .. n - 1 do
                              y[i] <- Math.FusedMultiplyAdd(s, col[co + i], y[i]))
                      a
                      0
                      rows
                      cols
                      x
                      0

              Expect.equal
                  (Kernels.gemv a 0 rows cols x 0 |> Array.map bits)
                  (portable |> Array.map bits)
                  "native = portable"

              Expect.notEqual (fused |> Array.map bits) (portable |> Array.map bits) "a fused update differs somewhere"

          testCase "a rotation that rounds differently is caught by the native-versus-portable comparison"
          <| fun () ->
              // The pair (1 + 2^-30, -(1 + 2^-29)) rotated by c = 1 + 2^-30, s = 1: the first output is
              // c·x + s·y, +0 rounded twice and 2^-60 fused — nine pairs, so the SIMD lanes are reached.
              let fa = 1.0 + 1.0 / 1073741824.0
              let fc = -(1.0 + 1.0 / 536870912.0)
              let fresh () = Array.create 9 fa, Array.create 9 fc
              let pu, pv = fresh ()
              Kernels.rotatePortable fa 1.0 pu 0 pv 0 9
              let nu, nv = fresh ()
              Kernels.rotateNative fa 1.0 nu 0 nv 0 9
              let fu, fv = fresh ()

              for k in 0..8 do
                  let x, y = fu[k], fv[k]
                  fu[k] <- Math.FusedMultiplyAdd(fa, x, 1.0 * y)
                  fv[k] <- fa * y - 1.0 * x

              Expect.equal (Array.map bits nu) (Array.map bits pu) "native = portable"
              Expect.equal (Array.map bits pu) (Array.create 9 (bits 0.0)) "pinned: +0 in every pair"
              Expect.notEqual (Array.map bits fu) (Array.map bits pu) "a fused rotation differs"

          testCase "the batch factorizations answer what was worked by hand"
          <| fun () ->
              let has (id: string) (fragment: string) =
                  Expect.stringContains (lineOf id) fragment (sprintf "%s answers %s" id fragment)

              let h = LinearAlgebraVectors.hex
              // A Householder R is normalised to a non-negative diagonal: |(-3, 4, 0)| = 5.
              has "householder-signs-normalised" (sprintf "\"data\": [\"%s\"" (h 5.0))
              // Pivoting takes the largest column first, the lower index of two of norm 5.
              has "pivoted-largest-first" "\"permutation\": [1, 2, 0]"

          testCase "a column is a zero-copy view, and an offset vector is read where it lies"
          <| fun () ->
              let m = Matrix.init 3 2 (fun i j -> float (10 * j + i))
              let col = Matrix.column 1 m

              Expect.isTrue
                  (obj.ReferenceEquals((Vector.Unsafe.borrow col).Array, (Vector.Unsafe.borrow m.Storage).Array))
                  "shared storage"

              Expect.equal (Vector.toList col) [ 10.0; 11.0; 12.0 ] "column 1"
              let x = Vector.slice 1 2 (Vector.ofList [ 99.0; 1.0; -1.0; 99.0 ])
              Expect.equal (Blas.gemv m x |> Result.map Vector.toList) (Ok [ -10.0; -10.0; -10.0 ]) "gemv over a slice"

          testCase "the committed law vectors are the package's answers"
          <| fun () ->
              let committed = File.ReadAllText(committedPath ())

              match CorpusFile.firstDifference committed (LinearAlgebraVectors.render ()) with
              | None -> ()
              | Some d ->
                  failtestf
                      "%s is stale at line %d:\n  committed: %A\n  rendered:  %A\n  Remedy: dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws"
                      LinearAlgebraVectors.fileName
                      d.Line
                      d.Committed
                      d.Rendered

          testCase "the hard inputs answer what was worked by hand"
          <| fun () ->
              let has (id: string) (fragment: string) =
                  Expect.stringContains (lineOf id) fragment (sprintf "%s answers %s" id fragment)

              let h = LinearAlgebraVectors.hex
              let p1000 = List.fold (fun p _ -> p * 2.0) 1.0 [ 1..1000 ]
              // Two roundings, not one: the fused answer would be 2^-60.
              has "dot-fma-witness" (sprintf "\"value\": \"%s\"" (h 0.0))
              has "gemm-fma-witness" (sprintf "\"data\": [\"%s\"]" (h 0.0))
              // Left to right: 1e16 absorbs the 1, then cancels.
              has "dot-absorbed-then-cancelled" (sprintf "\"value\": \"%s\"" (h 0.0))
              // The scaled norm keeps what a plain sum of squares flushes or overflows.
              has "norm2-least-subnormals" (sprintf "\"value\": \"%s\"" (h Double.Epsilon))
              has "norm2-pythagorean-scaled" (sprintf "\"value\": \"%s\"" (h (5.0 * p1000)))
              has "norm2-huge" (sprintf "\"value\": \"%s\"" (h (1e300 * sqrt 2.0)))
              has "norm2-nan-beats-infinity" "\"value\": \"nan\""
              has "norm2-signed-zeros" (sprintf "\"value\": \"%s\"" (h 0.0))
              // The sign convention: r > 0 whatever a's sign; the identity keeps a, sign and all.
              has
                  "givens-negative-a"
                  (sprintf "\"cos\": \"%s\", \"sin\": \"%s\", \"radius\": \"%s\"" (h -0.6) (h 0.8) (h 5.0))

              has "givens-identity" (sprintf "\"radius\": \"%s\", \"identity\": true" (h -2.0))

              has
                  "givens-apply-identity-keeps-infinity"
                  (sprintf "\"value\": [\"%s\", \"%s\"]" (h -0.0) (h Double.PositiveInfinity))
              // The refusals name the lowest offending index.
              has "solveUpper-singular-lowest-index" "{ \"case\": \"singular\", \"index\": 1 }"
              has "ofMatrix-not-triangular" "{ \"case\": \"notTriangular\", \"row\": 1, \"col\": 0 }"
              has "ofMatrix-not-finite" "{ \"case\": \"notFinite\", \"row\": 0, \"col\": 1 }"
              has "ofMatrix-negative-zero-below" "\"verdict\": \"ok\""

          testCase "Operations.exactness classifies exactly the published operations, every one Pinned"
          <| fun () ->
              let declared = Operations.exactness |> List.map fst
              Expect.equal (List.distinct declared) declared "no operation is classified twice"
              let published = publishedOperations ()
              Expect.isNonEmpty (Set.toList published) "the census found the operation modules"
              Expect.equal (Set.ofList declared) published "the table is the published operation set"

              Expect.isTrue
                  (Operations.exactness |> List.forall (fun (_, e) -> e = Exactness.Pinned))
                  "every operation here is Pinned (DECISIONS.md D49 item 7)"

              Expect.equal (Operations.exactnessOf "Blas.gemv") (Some Exactness.Pinned) "a lookup"
              Expect.equal (Operations.exactnessOf "Blas.hypot") None "no such operation"

          // The node leg: the same laws and the same document under the JavaScript host. It needs the
          // repository's own Fable and node on PATH, and fails rather than skips without them, because
          // the gate claims the leg.
          testCase "the laws hold and the vectors render byte for byte under node (Fable)"
          <| fun () ->
              let root = Snapshots.repoFile ""

              let project =
                  Path.Combine(
                      root,
                      "tests",
                      "Fuaran.Compute.Math.Tests",
                      "LinearAlgebraNode",
                      "LinearAlgebraNode.fsproj"
                  )

              let key =
                  Convert
                      .ToHexString(Security.Cryptography.SHA256.HashData(Text.Encoding.UTF8.GetBytes root))
                      .Substring(0, 12)
                      .ToLowerInvariant()

              // Keyed on the checkout, so two checkouts never share a scratch directory, and mirroring the
              // repository's layout under it: the linked vector file lands beside the output directory.
              let scratch = Path.Combine(Path.GetTempPath(), "fuaran-compute-linalg-node-" + key)

              let out =
                  Path.Combine(scratch, "tests", "Fuaran.Compute.Math.Tests", "LinearAlgebraNode")

              if Directory.Exists scratch then
                  Directory.Delete(scratch, true)

              Directory.CreateDirectory out |> ignore

              try
                  let code, transcript =
                      run "dotnet" (sprintf "fable \"%s\" -o \"%s\" --noCache" project out) root

                  Expect.equal code 0 ("the Fable compile of the node leg failed:\n" + transcript)
                  File.WriteAllText(Path.Combine(scratch, "package.json"), "{ \"type\": \"module\" }")
                  let code, transcript = run "node" "LinearAlgebraNode.js" out
                  Expect.equal code 0 ("the node leg's laws failed:\n" + transcript)
                  Expect.stringContains transcript "linear algebra laws under node: held" "the node leg ran to its end"

                  let lines = transcript.Replace("\r\n", "\n").Split('\n')

                  // Phase 630: the leg prints the elementary package's document beside this one, and since
                  // Phase 632 the regression package's, since Phase 633 the solvers package's, and since
                  // Phase 618 the distributions package's.
                  for fileName in
                      [ LinearAlgebraVectors.fileName
                        ElementaryVectors.fileName
                        RegressionVectors.fileName
                        SolversVectors.fileName
                        DistributionsVectors.fileName
                        ProbabilityVectors.fileName
                        QueueingVectors.fileName
                        VectorAlgebraVectors.fileName
                        NumbersVectors.fileName ] do
                      let first = Array.findIndex (fun l -> l = "BEGIN " + fileName) lines
                      let last = Array.findIndex (fun l -> l = "END " + fileName) lines
                      // The document ends in a newline and `printfn` adds one more: drop that one.
                      let rendered = String.Join("\n", lines[first + 1 .. last - 2]) + "\n"

                      let committed =
                          File.ReadAllText(Snapshots.repoFile (Path.Combine("conformance", "laws", fileName)))

                      match CorpusFile.firstDifference committed rendered with
                      | None -> ()
                      | Some d ->
                          failtestf
                              "under node, %s differs at line %d:\n  committed: %A\n  node:      %A"
                              fileName
                              d.Line
                              d.Committed
                              d.Rendered
              finally
                  try
                      Directory.Delete(scratch, true)
                  with _ ->
                      () ]

// ---------------------------------------------------------------------------
// Phase 780 — a shape whose element count wraps an int is refused before any
// allocation, and the Householder step forms `v · v` from a scaled vector when
// the plain one leaves the normal range.
// ---------------------------------------------------------------------------

/// Runs `f` and answers the exact type of what it raised, or `None` when it returned.
let private raised (f: unit -> 'T) : Type option =
    try
        f () |> ignore
        None
    with e ->
        Some(e.GetType())

let private zeros (n: int) : Vector<float> =
    Vector.adopt (Array.zeroCreate<float> n)

[<Tests>]
let phase780 =
    testList
        "LinearAlgebra.Phase780"
        [ testCase "Matrix.init refuses a shape whose element count wraps, before calling f"
          <| fun () ->
              let mutable called = 0

              Expect.equal
                  (raised (fun () ->
                      Matrix.init 65536 65537 (fun _ _ ->
                          called <- called + 1
                          0.0)))
                  (Some typeof<ArgumentOutOfRangeException>)
                  "65536 x 65537 wraps to 65536 elements"

              Expect.equal called 0 "f is never called"

              Expect.equal
                  (raised (fun () -> Matrix.init 46341 46341 (fun _ _ -> 0.0)))
                  (Some typeof<ArgumentOutOfRangeException>)
                  "46341 x 46341 wraps negative"

              Expect.equal (Matrix.init 0 Int32.MaxValue (fun _ _ -> 1.0)).Cols Int32.MaxValue "no element is admitted"

          testCase "Matrix.ofColumns refuses columns whose element count wraps"
          <| fun () ->
              let col = zeros 65536

              Expect.equal
                  (raised (fun () -> Matrix.ofColumns (List.replicate 65537 col)))
                  (Some typeof<ArgumentOutOfRangeException>)
                  "65537 columns of 65536"

          testCase "Blas.gemm refuses a product whose element count wraps"
          <| fun () ->
              let a = Matrix.init 65536 1 (fun _ _ -> 1.0)
              let b = Matrix.init 1 65537 (fun _ _ -> 1.0)

              Expect.equal
                  (raised (fun () -> Blas.gemm a b))
                  (Some typeof<ArgumentOutOfRangeException>)
                  "65536 x 1 times 1 x 65537"

          testCase "Blas.gram refuses a Gram matrix whose element count wraps"
          <| fun () ->
              let a = Matrix.init 0 65536 (fun _ _ -> 1.0)

              Expect.equal
                  (raised (fun () -> Blas.gram a))
                  (Some typeof<ArgumentOutOfRangeException>)
                  "65536 x 65536 wraps to zero"

          testCase "the gemm law's reference refuses a product whose element count wraps"
          <| fun () ->
              let a = Matrix.init 65536 0 (fun _ _ -> 1.0)
              let b = Matrix.init 0 65536 (fun _ _ -> 1.0)

              Expect.equal
                  (raised (fun () -> LinearAlgebraLaws.gemmReference a b))
                  (Some typeof<ArgumentOutOfRangeException>)
                  "65536 x 0 times 0 x 65536 wraps to zero"

          testCase "QR factors a matrix near overflow and near underflow"
          <| fun () ->
              // A = [1 3; 2 4; 3 5]: R = [sqrt 14, 26 / sqrt 14; 0, sqrt (12 / 7)], worked by hand.
              let exact = [| sqrt 14.0; 0.0; 26.0 / sqrt 14.0; sqrt (12.0 / 7.0) |]

              let within (s: float) (r: Matrix) =
                  Array.iter2
                      (fun (e: float) (x: float) ->
                          // The unscaled matrix's own R sits within 1e-15 of `exact` relative to its norm.
                          Expect.isLessThanOrEqual (abs (x / s - e)) 1e-14 (sprintf "R of %g * A is %g * R of A" s s))
                      exact
                      (Matrix.toColumnMajor r)

              for s in [ 1.0; 1e160; 1e200; 1e-160; 1e-170; 1e-200 ] do
                  let scaled = Matrix.init 3 2 (fun i j -> s * float (i + 2 * j + 1))

                  match QR.householder scaled, QR.pivoted scaled with
                  | Ok r, Ok p ->
                      within s r.Matrix
                      Expect.equal p.Rank 2 (sprintf "the rank at %g" s)
                  | h, p -> failtestf "at %g: householder %A, pivoted %A" s h p

              for s in [ 1e160; 1e-160; 1e-170; 1e-200 ] do
                  let eye = Matrix.init 2 2 (fun i j -> if i = j then s else 0.0)

                  match QR.householder eye with
                  | Ok r -> Expect.equal (Matrix.toColumnMajor r.Matrix) [| s; 0.0; 0.0; s |] (sprintf "%g * I" s)
                  | Error e -> failtestf "%g * I: %A" s e

          testCase "QR keeps the in-range answer bit for bit on a power-of-two scale"
          <| fun () ->
              let a = Matrix.init 4 3 (fun i j -> float ((i * 7 + j * 3) % 5) - 1.5)

              let bitsOf (m: Matrix) =
                  QR.householder m
                  |> Result.map (fun r -> Matrix.toColumnMajor r.Matrix |> Array.map BitConverter.DoubleToInt64Bits)

              let r0 = bitsOf a
              // 2^100 keeps every intermediate in range, so the scaled matrix's R is exact.
              let p = List.fold (fun p _ -> p * 2.0) 1.0 [ 1..100 ]

              let rp =
                  bitsOf (Matrix.init 4 3 (fun i j -> p * a[i, j]))
                  |> Result.map (
                      Array.map (fun b -> BitConverter.DoubleToInt64Bits(BitConverter.Int64BitsToDouble b / p))
                  )

              Expect.equal rp r0 "R of 2^100 A is 2^100 R of A, bit for bit" ]

// ---------------------------------------------------------------------------
// compute#5 — the Cholesky and LU factorizations (D1000005.1): the answers worked
// by hand, every refusal reached, the growth bound's edge, and the wire decoders'
// checks. The laws and vectors above hold them on both hosts.
// ---------------------------------------------------------------------------

let private vecOf (xs: float list) = Vector.ofList xs

let private square (n: int) (columnMajor: float list) =
    let a = List.toArray columnMajor
    Matrix.init n n (fun i j -> a[j * n + i])

let private solved (r: Result<Vector<float>, FactorError>) : float[] =
    match r with
    | Ok x -> Vector.toArray x
    | Error e -> failtestf "refused: %A" e

[<Tests>]
let factorizations =
    testList
        "compute#5 - Cholesky and LU"
        [ testCase "Cholesky and LU answer what was worked by hand"
          <| fun () ->
              // [[4, 2], [2, 2]]: the scales put the diagonal in [1, 4), 2^-1 and 2^0, so D A D = [[1, 1], [1, 2]]
              // = Rᵀ R with R = [[1, 1], [0, 1]], every step exact; A [1, 1] = [6, 4].
              match Cholesky.factor (square 2 [ 4.0; 2.0; 2.0; 2.0 ]) with
              | Ok f ->
                  Expect.equal f.Scales [| -1; 0 |] "the diagonal scales"
                  Expect.equal (Matrix.toColumnMajor f.R.Matrix) [| 1.0; 0.0; 1.0; 1.0 |] "R at the unit scale"
                  Expect.equal (solved (Cholesky.solve f (vecOf [ 6.0; 4.0 ]))) [| 1.0; 1.0 |] "x"
              | Error e -> failtestf "%A" e

              // [[1, 2], [4, 4]]: both columns scaled by 2^-2; the 4 is the pivot; det = −4.
              match LU.factor (square 2 [ 1.0; 4.0; 2.0; 4.0 ]) with
              | Ok f ->
                  Expect.equal f.Pivots [| 1; 1 |] "row 1 is interchanged into place"
                  Expect.equal f.Scales [| -2; -2 |] "the column scales"

                  Expect.equal
                      (LU.determinant f)
                      { Sign = -1
                        Significand = 1.0
                        Exponent = 2 }
                      "det = −4"

                  Expect.equal (solved (LU.solve f (vecOf [ 5.0; 12.0 ]))) [| 1.0; 2.0 |] "x"
                  Expect.equal (solved (LU.solveTransposed f (vecOf [ 9.0; 10.0 ]))) [| 1.0; 2.0 |] "xᵀ"
              | Error e -> failtestf "%A" e

          testCase "a pivot tie keeps the lowest row"
          <| fun () ->
              match LU.factor (square 3 [ 0.5; -2.0; 2.0; 1.0; 1.0; 3.0; 4.0; 0.0; 1.0 ]) with
              | Ok f -> Expect.equal f.Pivots.[0] 1 "|−2| = |2|: row 1, not row 2"
              | Error e -> failtestf "%A" e

          testCase "every refusal is reached"
          <| fun () ->
              let spd = square 2 [ 2.0; 1.0; 1.0; 2.0 ]
              let f = Cholesky.factor spd |> Result.defaultWith (failtestf "%A")
              let g = LU.factor spd |> Result.defaultWith (failtestf "%A")

              let z =
                  LU.factor (square 2 [ 1.0; 2.0; 2.0; 4.0 ])
                  |> Result.defaultWith (failtestf "%A")

              let wide = Matrix.init 1 2 (fun _ j -> float (j + 1))

              let tiny =
                  Cholesky.factor (square 1 [ 1e-310 ]) |> Result.defaultWith (failtestf "%A")

              let cases: (string * bool) list =
                  [ "NotSquare", LU.factor wide = Error(FactorError.NotSquare wide.Dims)
                    "NotFinite", Cholesky.factor (square 1 [ Double.NaN ]) = Error(FactorError.NotFinite(0, 0))
                    "NotSymmetric",
                    Cholesky.factor (square 2 [ 2.0; 1.0; 0.5; 2.0 ]) = Error(FactorError.NotSymmetric(1, 0))
                    "NotPositiveDefinite",
                    Cholesky.factor (square 2 [ 1.0; 2.0; 2.0; 1.0 ]) = Error(FactorError.NotPositiveDefinite 1)
                    "Singular", LU.solve z (vecOf [ 1.0; 1.0 ]) = Error(FactorError.Singular 1)
                    "RightSideLength", LU.solve g (vecOf [ 1.0 ]) = Error(FactorError.RightSideLength(2, 1))
                    "RightSideNotFinite",
                    Cholesky.solve f (vecOf [ 1.0; Double.PositiveInfinity ]) = Error(FactorError.RightSideNotFinite 1)
                    "SolutionOverflow", Cholesky.solve tiny (vecOf [ 1.0 ]) = Error(FactorError.SolutionOverflow 0)
                    "PivotUnderflow",
                    LU.factor (square 2 [ 3.0; 1e-310; 3.0; 2e-310 ]) = Error(FactorError.PivotUnderflow 1) ]

              for name, held in cases do
                  Expect.isTrue held name

          testCase "growth beyond the double range is refused at order 1025, and reached exactly at 1024"
          <| fun () ->
              // Wilkinson's matrix: unit diagonal, −1 below, 1 in the last column. Partial pivoting takes no
              // interchange and the last column doubles at every step, to 2^(n−1).
              let wilkinson n =
                  Matrix.init n n (fun i j ->
                      if j = n - 1 || i = j then 1.0
                      elif i > j then -1.0
                      else 0.0)

              Expect.equal
                  (LU.factor (wilkinson 1025) |> Result.map ignore)
                  (Error(FactorError.GrowthOverflow 1024))
                  "2^1024 overflows"

              match LU.factor (wilkinson 1024) with
              | Ok f ->
                  Expect.equal
                      (LU.determinant f)
                      { Sign = 1
                        Significand = 1.0
                        Exponent = 1023 }
                      "det = 2^1023"
              | Error e -> failtestf "%A" e

          testCase "the factor decoders refuse a value that is not a factor"
          <| fun () ->
              let one, two, neg, inf =
                  "3ff0000000000000", "4000000000000000", "bff0000000000000", "7ff0000000000000"

              let cholesky (bits: string list) (order: int) (scales: string) =
                  sprintf
                      "{\"$type\":\"cholesky\",\"bits\":\"%s\",\"order\":%d,\"scales\":[%s]}"
                      (String.concat "" bits)
                      order
                      scales

              let lu (bits: string list) (order: int) (pivots: string) (scales: string) =
                  sprintf
                      "{\"$type\":\"lu\",\"bits\":\"%s\",\"order\":%d,\"pivots\":[%s],\"scales\":[%s]}"
                      (String.concat "" bits)
                      order
                      pivots
                      scales

              let refused (text: string) =
                  Expect.isError (LinAlgWire.decodeCholesky text) text

              let refusedLU (text: string) =
                  Expect.isError (LinAlgWire.decodeLU text) text

              Expect.isOk (LinAlgWire.decodeCholesky (cholesky [ one ] 1 "0")) "a Cholesky factor"
              refused (cholesky [ neg ] 1 "0") // a diagonal entry not positive
              refused (cholesky [ inf ] 1 "0") // an entry not finite
              refused (cholesky [ one ] 1 "1075") // a scale out of range
              refused (cholesky [ one ] 1 "") // too few scales
              refused (cholesky [ one; one; one; one ] 2 "0,0") // an entry below the diagonal
              Expect.isError (LinAlgWire.decodeCholesky (lu [ one ] 1 "0" "0")) "the wrong type tag"
              Expect.isOk (LinAlgWire.decodeLU (lu [ one ] 1 "0" "0")) "an LU factor"
              refusedLU (lu [ one ] 1 "1" "0") // an interchange beyond the order
              refusedLU (lu [ one; one; one; one ] 2 "1,0" "0,0") // an interchange above its step
              refusedLU (lu [ one; two; one; one ] 2 "0,1" "0,0") // a multiplier larger than one
              // A member outside the closed set.
              refusedLU ((lu [ one ] 1 "0" "0").TrimEnd('}') + ",\"extra\":1}") ]

// ---------------------------------------------------------------------------
// compute#6 — the eigenvalues of a general real matrix (docs/decisions/D1000006.1.md):
// what was worked by hand, the cap reached with its iterations named, the run that
// answers on each side of each boundary of the arithmetic, the balancing's caps, and
// the answers against the reference (LinearAlgebraReference/eigen_reference.py).

/// The matrix of an authored eigenvalue vector.
let private vectorMatrix (id: string) : Matrix =
    LinearAlgebraVectors.mat (LinearAlgebraVectors.cases |> List.find (fun c -> c.Id = id)) "a"

let private eigen (r: Result<'T, EigenError>) : 'T =
    match r with
    | Ok v -> v
    | Error e -> failtestf "refused: %A" e

/// A run at the standing cap, with its steps kept, a record a component.
let private allStepsOf (m: Matrix) : Eigenvalues * EigenSteps[] =
    Eigenvalues.solveBy Eigenvalues.standingCap false true m |> eigen

/// The run of a matrix that is one component, with its steps.
let private stepsOf (m: Matrix) : Eigenvalues * EigenSteps =
    match allStepsOf m with
    | e, [| s |] -> e, s
    | _, parts -> failtestf "expected one component, found %d" parts.Length

/// The eigenvalues as pairs, sorted by real part and then imaginary part.
let private sorted (e: Eigenvalues) : (float * float)[] =
    Array.zip (Vector.toArray e.Real) (Vector.toArray e.Imaginary) |> Array.sort

/// Every eigenvalue within `tolerance` of its reference, both sorted.
let private near (tolerance: float) (reference: (float * float) list) (e: Eigenvalues) (why: string) =
    let got = sorted e
    Expect.equal got.Length reference.Length (why + ": the count")

    for (gr, gi), (wr, wi) in Array.zip got (List.toArray (List.sort reference)) do
        Expect.isTrue
            (abs (gr - wr) <= tolerance && abs (gi - wi) <= tolerance)
            (sprintf "%s: %g + %gi against the reference's %g + %gi" why gr gi wr wi)

[<Tests>]
let eigenvalues =
    testList
        "compute#6 - eigenvalues"
        [ testCase "the eigenvalues answer what was worked by hand"
          <| fun () ->
              // [[2, 1], [1, 2]]: x = 2, p = 0, w = 1, q = 1, √q = 1, so 2 + 1 first, then 2 − 1/1; every step exact.
              let e = Eigenvalues.ofMatrix (square 2 [ 2.0; 1.0; 1.0; 2.0 ]) |> eigen
              Expect.equal (Vector.toArray e.Real) [| 3.0; 1.0 |] "3, then 1"
              Expect.equal (Vector.toArray e.Imaginary) [| 0.0; 0.0 |] "both real"
              Expect.equal e.Iterations 0 "an order of two needs no iteration"
              Expect.equal e.Count 2 "two eigenvalues"

              // A quarter turn: p = 0, w = −1, q = −1, so the pair 0 ± 1i, the positive imaginary part first.
              let turn = Eigenvalues.ofMatrix (square 2 [ 0.0; 1.0; -1.0; 0.0 ]) |> eigen
              Expect.equal (Vector.toArray turn.Real) [| 0.0; 0.0 |] "on the imaginary axis"
              Expect.equal (Vector.toArray turn.Imaginary) [| 1.0; -1.0 |] "i, then −i"

              // An upper triangle answers its diagonal in order, a negative zero as +0.
              let t =
                  Eigenvalues.ofMatrix (square 3 [ -0.0; 0.0; 0.0; 1e300; 7.0; 0.0; 5.0; -1e-300; -2.0 ])
                  |> eigen

              Expect.equal
                  (Vector.toArray t.Real |> Array.map BitConverter.DoubleToInt64Bits)
                  ([| 0.0; 7.0; -2.0 |] |> Array.map BitConverter.DoubleToInt64Bits)
                  "the diagonal, in order"

              let empty = Eigenvalues.ofMatrix (Matrix.init 0 0 (fun _ _ -> 0.0)) |> eigen
              Expect.equal (empty.Count, empty.Iterations) (0, 0) "the empty matrix has no eigenvalues"

          testCase "the cap is reached, and the refusal names the iterations run"
          <| fun () ->
              let c4 = vectorMatrix "eigenvalues-cyclic-4"
              let whole = Eigenvalues.ofMatrix c4 |> eigen
              Expect.equal whole.Iterations 16 "the cyclic shift of order four takes sixteen iterations"

              // Its first split comes at the thirteenth iteration: a cap of twelve is reached, thirteen is enough.
              Expect.equal
                  (Eigenvalues.ofMatrixWithin 12 c4 |> Result.map ignore)
                  (Error(EigenError.NotConverged 12))
                  "a cap of twelve is reached, with twelve iterations run"

              Expect.equal
                  (Eigenvalues.ofMatrixWithin 13 c4 |> eigen |> _.Iterations)
                  16
                  "a cap of thirteen is enough: it bounds the iterations between two splits, not their sum"

              // The iterations named are all of them, not those of the component that stalled: above the
              // cyclic shift sits a component that is answered first, in `first` iterations of its own.
              let easy = vectorMatrix "eigenvalues-general-4x4"
              let first = (Eigenvalues.ofMatrix easy |> eigen).Iterations
              Expect.isGreaterThan first 0 "the upper component needs iterations"

              let both =
                  Matrix.init 8 8 (fun i j ->
                      if i < 4 && j < 4 then easy[i, j]
                      elif i >= 4 && j >= 4 then c4[i - 4, j - 4]
                      else 0.0)

              Expect.equal
                  (Eigenvalues.ofMatrixWithin 12 both |> Result.map ignore)
                  (Error(EigenError.NotConverged(first + 12)))
                  "the refusal names every iteration run"

              Expect.equal
                  (Eigenvalues.ofMatrixWithin 0 c4 |> Result.map ignore)
                  (Error(EigenError.NotConverged 0))
                  "no iteration allowed, none run"

              // The standing cap is asked of a component's own order, never the matrix's: the cyclic shift
              // of order four beside a row of its own, in a matrix of order five.
              let beside = vectorMatrix "eigenvaluesWithin-cap-just-enough-beside-a-link"

              Expect.isOk
                  (Eigenvalues.solveBy (fun order -> if order = 4 then 13 else 0) false false beside)
                  "the cap of a component of order four"

              Expect.equal
                  (Eigenvalues.solveBy (fun order -> if order = 5 then 13 else 0) false false beside
                   |> Result.map ignore)
                  (Error(EigenError.NotConverged 0))
                  "the order of the matrix is not asked"

              Expect.equal
                  (Eigenvalues.standingCap 4, Eigenvalues.standingCap 24)
                  (300, 720)
                  "thirty a row, 300 at least"

          testCase "a cyclic shift splits only after the exceptional shift"
          <| fun () ->
              // The plain double shift of a cyclic shift is zero, and a QR step with a zero shift maps the
              // matrix to itself: nothing splits in the first nine iterations, whatever the order. The
              // tenth takes the exceptional shift.
              for n in [ 3; 4; 5; 6; 8; 16 ] do
                  let c = Matrix.init n n (fun i j -> if i = (j + 1) % n then 1.0 else 0.0)
                  let e, steps = stepsOf c
                  Expect.isGreaterThanOrEqual steps.Splits[0] 10 (sprintf "order %d: no split before the tenth" n)

                  Expect.equal
                      (Eigenvalues.ofMatrixWithin 9 c |> Result.map ignore)
                      (Error(EigenError.NotConverged 9))
                      (sprintf "order %d: nine plain iterations split nothing" n)

                  // The n-th roots of one.
                  for re, im in sorted e do
                      Expect.floatClose Accuracy.high (re * re + im * im) 1.0 (sprintf "order %d: on the unit circle" n)

          testCase "each side of each boundary of the arithmetic is answered by the run it names"
          <| fun () ->
              let wide (id: string) =
                  allStepsOf (vectorMatrix id) |> snd |> Array.exists (fun s -> s.Wide)

              Expect.isFalse (wide "eigenvalues-general-4x4") "an ordinary matrix: the doubles"
              // A subnormal entry inside a component never stays in the doubles: the unit scale rounds it, or
              // holds it and its first product is below the range.
              Expect.isTrue (wide "eigenvalues-unit-scale-exact") "subnormal entries held, lost at a product: wide"
              Expect.isTrue (wide "eigenvalues-unit-scale-would-round") "an entry the unit scale would round: wide"
              Expect.isFalse (wide "eigenvalues-product-at-the-least-normal") "a product of 2^-1022: the doubles"
              Expect.isTrue (wide "eigenvalues-product-below-the-least-normal") "a product of 2^-1023: wide"

              Expect.isFalse
                  (wide "eigenvalues-chain-22")
                  "2^500 and 2^-500, which the balancing brings to one scale: the doubles"

              Expect.isTrue (wide "eigenvalues-spanning-the-range") "1e300 beside 1e-300, which no scale holds: wide"

              Expect.isFalse
                  (wide "eigenvalues-at-the-largest-double")
                  "the top of the range, at the unit scale: the doubles"

              // Whichever run answers, the other arithmetic gives the same bits.
              for c in LinearAlgebraVectors.cases |> List.filter (fun c -> c.Op = "eigenvalues") do
                  let m = LinearAlgebraVectors.mat c "a"
                  let cap = 30 * max 10 m.Rows

                  match Eigenvalues.solve cap false false m, Eigenvalues.solve cap true false m with
                  | Ok(e, _), Ok(w, _) ->
                      Expect.equal
                          (Vector.toArray e.Real |> Array.map BitConverter.DoubleToInt64Bits)
                          (Vector.toArray w.Real |> Array.map BitConverter.DoubleToInt64Bits)
                          (c.Id + ": the real parts")

                      Expect.equal
                          (Vector.toArray e.Imaginary |> Array.map BitConverter.DoubleToInt64Bits)
                          (Vector.toArray w.Imaginary |> Array.map BitConverter.DoubleToInt64Bits)
                          (c.Id + ": the imaginary parts")

                      Expect.equal e.Iterations w.Iterations (c.Id + ": the iterations")
                  | Error x, Error y -> Expect.equal x y (c.Id + ": the refusal")
                  | _ -> failtestf "%s: one arithmetic answered and the other refused" c.Id

          testCase "the watched doubles flag exactly the results that are not the unbounded arithmetic's"
          <| fun () ->
              let flagged (f: IArith<float> -> float) : bool =
                  let flag = [| false |]
                  f (GuardedDoubles flag) |> ignore
                  flag[0]

              let least = Binary.pow2 -1022
              let top = Double.MaxValue
              // A product at the least normal double is 53 digits; below it, it is not.
              Expect.isFalse (flagged (fun a -> a.Mul(Binary.pow2 -511, Binary.pow2 -511))) "2^-1022"
              Expect.isTrue (flagged (fun a -> a.Mul(Binary.pow2 -511, Binary.pow2 -512))) "2^-1023"
              Expect.isTrue (flagged (fun a -> a.Mul(Double.Epsilon, 0.25))) "a product rounded to zero"
              Expect.isFalse (flagged (fun a -> a.Mul(0.0, Double.Epsilon))) "the zero of a zero operand"
              Expect.isFalse (flagged (fun a -> a.Mul(top, 1.0))) "the largest double"
              Expect.isTrue (flagged (fun a -> a.Mul(top, 2.0))) "a product beyond it"
              Expect.isFalse (flagged (fun a -> a.Div(least, 1.0))) "a quotient at the least normal"
              Expect.isTrue (flagged (fun a -> a.Div(least, 2.0))) "a quotient below it"
              Expect.isFalse (flagged (fun a -> a.Div(0.0, 5.0))) "the zero of a zero numerator"
              Expect.isTrue (flagged (fun a -> a.Div(top, 0.5))) "a quotient beyond the largest double"
              Expect.isTrue (flagged (fun a -> a.Div(1.0, 0.0))) "a division by zero"
              Expect.isTrue (flagged (fun a -> a.Div(0.0, 0.0))) "a NaN"
              // A sum among the subnormals is exact; one beyond the largest double is not finite.
              Expect.isFalse (flagged (fun a -> a.Add(Double.Epsilon, Double.Epsilon))) "an exact subnormal sum"
              Expect.isFalse (flagged (fun a -> a.Sub(least, least * 0.5))) "an exact subnormal difference"
              Expect.isFalse (flagged (fun a -> a.Add(top, -top))) "an exact zero"
              Expect.isTrue (flagged (fun a -> a.Add(top, top))) "a sum beyond the largest double"
              Expect.isTrue (flagged (fun a -> a.Sub(-top, top))) "a difference beyond it"

              // The flag is never cleared.
              let flag = [| false |]
              let a = GuardedDoubles flag :> IArith<float>
              a.Mul(top, 2.0) |> ignore
              a.Mul(1.0, 1.0) |> ignore
              Expect.isTrue a.Lost "once lost, lost"

          testCase "the balancing is exact, stops at its caps and never raises the largest entry"
          <| fun () ->
              let _, s22 = stepsOf (vectorMatrix "eigenvalues-chain-22")
              let _, s24 = stepsOf (vectorMatrix "eigenvalues-chain-24-balancing-stops")
              Expect.equal s22.Sweeps 236 "order 22 ends of itself, within the cap"
              Expect.equal s24.Sweeps Balancing.sweepCap "order 24 stops at the cap"

              // The steps of the exponents alone, over exponents no double has: a step that would put a
              // shift beyond the cap is not taken, and one at the cap is.
              let none = Balancing.none
              let at = 2 * Balancing.shiftCap
              Expect.equal (Balancing.shifts [| none; 0; at; none |] 2 |> fst) [| Balancing.shiftCap; 0 |] "at the cap"

              Expect.equal
                  (Balancing.shifts [| none; 0; at + 2; none |] 2 |> fst)
                  [| 0; 0 |]
                  "beyond the cap: not taken"

              // The largest exponent of the balanced matrix is never above the given one's.
              for id in
                  [ "eigenvalues-badly-scaled"
                    "eigenvalues-companion-degree-20"
                    "eigenvalues-chain-22"
                    "eigenvalues-spanning-pair" ] do
                  let m = vectorMatrix id
                  let e = Balancing.exponents (Matrix.toColumnMajor m) 0 m.Rows
                  let d, _ = Balancing.shifts e m.Rows

                  Expect.isLessThanOrEqual
                      (Balancing.top e m.Rows d)
                      (Balancing.top e m.Rows (Array.zeroCreate m.Rows))
                      (id + ": the largest entry is not raised")

          testCase "the reduction's reflection is the batch QR's"
          <| fun () ->
              // The first step reflects the first column below its diagonal, as QR.householder reflects that
              // column alone: the subdiagonal entry it leaves is that R's one entry, less its sign.
              let m = vectorMatrix "eigenvalues-general-4x4"
              let _, steps = stepsOf m
              Expect.equal steps.Shifts [| 0; 0; 0; 0 |] "already balanced"

              let below =
                  Matrix.init 3 1 (fun i _ -> m[i + 1, 0])
                  |> QR.householder
                  |> Result.defaultWith (failtestf "%A")
                  |> UpperTriangular.toMatrix

              Expect.equal
                  (BitConverter.DoubleToInt64Bits(abs steps.Hessenberg[1]))
                  (BitConverter.DoubleToInt64Bits below[0, 0])
                  "one kernel, one bit pattern"

              Expect.equal
                  (steps.Hessenberg[2], steps.Hessenberg[3], steps.Hessenberg[7])
                  (0.0, 0.0, 0.0)
                  "exact zeros below"

          testCase "the components are the pattern's own, in the order of their lowest rows"
          <| fun () ->
              let find (m: Matrix) =
                  Components.find (Matrix.toColumnMajor m) 0 m.Rows

              Expect.equal (find (Matrix.init 0 0 (fun _ _ -> 0.0))) [||] "no rows, no components"

              Expect.equal
                  (find (vectorMatrix "eigenvalues-components-interleaved"))
                  [| [| 0; 2 |]; [| 1; 3 |] |]
                  "rows 0 and 2 reach each other, and rows 1 and 3; the links between the pairs join nothing"

              // A negative zero is no entry; a subnormal is one.
              let signed =
                  Matrix.init 2 2 (fun i j ->
                      if i = j then 1.0
                      elif i = 0 then -0.0
                      else Double.Epsilon)

              Expect.equal (find signed) [| [| 0 |]; [| 1 |] |] "a negative zero joins nothing"

              // The search is not the host's call stack: a path and a cycle of order 600.
              let order = 600
              let path = Matrix.init order order (fun i j -> if i = j + 1 then 1.0 else 0.0)

              let cycle =
                  Matrix.init order order (fun i j -> if i = (j + 1) % order then 1.0 else 0.0)

              Expect.equal (find path) (Array.init order (fun k -> [| k |])) "a path: every row alone, in order"
              Expect.equal (find cycle) [| Array.init order id |] "a cycle: one component"

              // Against the definition, on drawn patterns: two rows are together where each reaches the other.
              let random = Random 6

              for _ in 1..400 do
                  let n = random.Next(1, 8)
                  let entry = Array.init (n * n) (fun _ -> if random.Next 4 = 0 then 1.0 else 0.0)
                  let m = Matrix.init n n (fun i j -> entry[j * n + i])
                  let reach = Array2D.init n n (fun i j -> i = j || m[i, j] <> 0.0)

                  for k in 0 .. n - 1 do
                      for i in 0 .. n - 1 do
                          for j in 0 .. n - 1 do
                              if reach[i, k] && reach[k, j] then
                                  reach[i, j] <- true

                  let expected =
                      [| for i in 0 .. n - 1 do
                             if not (Seq.exists (fun j -> reach[i, j] && reach[j, i]) (seq { 0 .. i - 1 })) then
                                 [| for j in 0 .. n - 1 do
                                        if reach[i, j] && reach[j, i] then
                                            j |] |]

                  Expect.equal (find m) expected (sprintf "a drawn pattern of order %d" n)

          testCase "the answers are the reference's"
          <| fun () ->
              // mpmath at 120 digits (LinearAlgebraReference/eigen_reference.py --values eigenvalues-general-4x4).
              near
                  1e-14
                  [ -2.1975169774394248, 0.0
                    1.084364463773217, 0.0
                    2.268531406431242, 0.0
                    6.8446211072349658, 0.0 ]
                  (Eigenvalues.ofMatrix (vectorMatrix "eigenvalues-general-4x4") |> eigen)
                  "the general 4x4"

              // The same matrix scaled out of all proportion answers the same.
              near
                  1e-14
                  [ -2.1975169774394248, 0.0
                    1.084364463773217, 0.0
                    2.268531406431242, 0.0
                    6.8446211072349658, 0.0 ]
                  (Eigenvalues.ofMatrix (vectorMatrix "eigenvalues-badly-scaled") |> eigen)
                  "the badly scaled 4x4"

              // The chains, whose entries are 2^500 and 2^-500: 2 cos(k pi / (n + 1)), in closed form.
              for id, n in [ "eigenvalues-chain-22", 22; "eigenvalues-chain-24-balancing-stops", 24 ] do
                  near
                      1e-13
                      [ for k in 1..n -> 2.0 * Math.Cos(float k * Math.PI / float (n + 1)), 0.0 ]
                      (Eigenvalues.ofMatrix (vectorMatrix id) |> eigen)
                      id

              // The cyclic shift of order 24: the 24th roots of one.
              near
                  1e-13
                  [ for k in 0..23 -> Math.Cos(float k * Math.PI / 12.0), Math.Sin(float k * Math.PI / 12.0) ]
                  (Eigenvalues.ofMatrix (vectorMatrix "eigenvalues-cyclic-24") |> eigen)
                  "the cyclic shift of order 24"

              // The defective matrix: one eigenvalue, 1, four times, found to about the fourth root of 2^-53.
              let jordan = Eigenvalues.ofMatrix (vectorMatrix "eigenvalues-defective") |> eigen

              for re, im in sorted jordan do
                  let distance = sqrt ((re - 1.0) * (re - 1.0) + im * im)
                  Expect.isLessThan distance 1e-3 "within the fourth root of the rounding unit"
                  Expect.isGreaterThan distance 1e-6 "and no nearer: the matrix is defective" ]
