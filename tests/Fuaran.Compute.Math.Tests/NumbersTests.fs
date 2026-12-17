module Fuaran.Compute.Tests.NumbersTests

// ============================================================================
//  compute#7 — the suite over Fuaran.Compute.Numbers (D1000007.1):
//
//   * the laws hold on .NET (the node leg, LinearAlgebraTests, runs the same
//     laws and renders the same document under JavaScript);
//   * the committed law vectors are the package's answers, every operation
//     has one and every refusal appears by name;
//   * the complex answers are within a stated bound of the fifty-digit
//     reference `NumbersReference/numbers_reference.py` computes, at both
//     ends of the range;
//   * the source reaches no host mathematics call but the square root, and
//     the product is the one convolution kernel, written nowhere here;
//   * the operation table is the public surface.
// ============================================================================

open System
open System.IO
open System.Reflection
open System.Text.Json
open Expecto
open Fuaran.Compute.Numbers

let private committedPath () =
    Snapshots.repoFile (Path.Combine("conformance", "laws", NumbersVectors.fileName))

let private sourceDir () =
    Snapshots.repoFile (Path.Combine("src", "Fuaran.Compute.Numbers"))

let private assembly = typeof<NumbersError>.Assembly

let private modules = set [ "Complex"; "Dual"; "Polynomial"; "RationalFunction" ]

let private sourceName (t: Type) : string =
    let n = t.Name.Split('`').[0]

    if n.EndsWith "Module" then
        n.Substring(0, n.Length - "Module".Length)
    else
        n

/// The public functions of the operation modules, spelled `<Module>.<function>`: the census
/// `NumbersOperations.exactness` is held to.
let private publishedOperations () : Set<string> =
    assembly.GetExportedTypes()
    |> Array.filter (fun t -> t.IsAbstract && t.IsSealed && not t.IsNested)
    |> Array.collect (fun t ->
        let name = sourceName t

        if modules.Contains name then
            Array.append
                (t.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
                 |> Array.filter (fun m -> not m.IsSpecialName)
                 |> Array.map (fun m -> name + "." + m.Name))
                (t.GetProperties(BindingFlags.Public ||| BindingFlags.Static)
                 |> Array.map (fun p -> name + "." + p.Name))
        else
            [||])
    |> Set.ofArray

/// The bit pattern of a committed cell.
let private ofHex (h: string) : float =
    if h = "nan" then
        nan
    else
        BitConverter.Int64BitsToDouble(Convert.ToInt64(h, 16))

/// The answers of the committed document by id: each a flat list of the numbers the answer holds.
let private committedAnswers () : Map<string, string * float list> =
    use doc = JsonDocument.Parse(File.ReadAllText(committedPath ()))

    let rec numbers (e: JsonElement) : float list =
        match e.ValueKind with
        | JsonValueKind.String -> [ ofHex (e.GetString()) ]
        | JsonValueKind.Array -> e.EnumerateArray() |> Seq.collect numbers |> List.ofSeq
        | JsonValueKind.Object -> e.EnumerateObject() |> Seq.collect (fun p -> numbers p.Value) |> List.ofSeq
        | _ -> []

    doc.RootElement.GetProperty("vectors").EnumerateArray()
    |> Seq.map (fun v ->
        let expected = v.GetProperty "expected"
        let verdict = expected.GetProperty("verdict").GetString()

        let answer =
            if verdict = "ok" then
                numbers (expected.GetProperty "answer")
            else
                []

        v.GetProperty("id").GetString(), (verdict, answer))
    |> Map.ofSeq

// ---- the fifty-digit references -----------------------------------------------------------------------

/// Answers of the committed complex vectors with finite answers, each part rounded to the nearest double
/// from fifty digits by `NumbersReference/numbers_reference.py` over the vector's own input. The script prints
/// this table; a change to a vector's input is a change here.
let private references: (string * float list) list =
    [ "complex-multiply", [ -5.0; 10.0 ]
      "complex-multiply-products-beyond-the-range", [ 8.98846567431158e+307; infinity ]
      "complex-multiply-cancelling", [ -4.930380657631324e-32; 2.0 ]
      "complex-divide", [ 0.44; 0.08 ]
      "complex-divide-both-largest", [ 1.0; 0.0 ]
      "complex-divide-both-least-subnormal", [ 0.5; -0.5 ]
      "complex-divide-small-part-kept", [ 1.1102230246251565e-16; 4.49423283715579e+307 ]
      "complex-divide-into-the-subnormals", [ 2.698e-320; 0.0 ]
      "complex-divide-below-half-the-least-subnormal", [ 0.0; 0.0 ]
      "complex-divide-at-the-top", [ 1.7555597020139804e+305; 0.0 ]
      "complex-modulus", [ 5.0 ]
      "complex-modulus-near-the-largest", [ 1.7796254086151045e+308 ]
      "complex-modulus-beyond-the-largest", [ infinity ]
      "complex-modulus-least-subnormal", [ 5e-324 ]
      "complex-modulus-subnormal-pair", [ 2.5e-323 ]
      "complex-argument", [ 0.7853981633974483 ]
      "complex-argument-cut-above", [ 3.141592653589793 ]
      "complex-argument-cut-below", [ -3.141592653589793 ]
      "complex-argument-negative-zero", [ 3.141592653589793 ]
      "complex-exp-zero", [ 1.0; 0.0 ]
      "complex-exp", [ 1.664467570201392e-16; 2.718281828459045 ]
      "complex-exp-beyond-the-largest", [ infinity; 0.0 ]
      "complex-exp-overflowing-factor", [ 1.3679272698459396e+292; infinity ]
      "complex-exp-into-the-subnormals", [ 2.27e-322; 3.5e-322 ]
      "complex-exp-below-the-subnormals", [ 0.0; 0.0 ]
      "complex-exp-far-beyond", [ infinity; 0.0 ]
      "complex-exp-far-below", [ 0.0; -0.0 ]
      "complex-exp-tiny-sine", [ infinity; 1.2276244056597365e+292 ]
      "complex-exp-below-the-overflow-reach", [ infinity; 1.7975406704068414e+308 ]
      "complex-exp-above-the-overflow-reach", [ infinity; infinity ]
      "complex-exp-at-the-reach", [ infinity; infinity ]
      "complex-exp-beyond-the-reach", [ infinity; infinity ]
      "complex-exp-at-the-negative-reach", [ 0.0; 0.0 ]
      "complex-exp-beyond-the-negative-reach", [ 0.0; 0.0 ]
      "complex-exp-above-the-underflow-reach", [ 0.0; 0.0 ]
      "complex-exp-below-the-underflow-reach", [ 0.0; 0.0 ]
      "complex-exp-least-subnormal", [ 5e-324; 0.0 ]
      "complex-exp-below-the-least-subnormal", [ 0.0; 0.0 ]
      "complex-log", [ 0.34657359027997264; 0.7853981633974483 ]
      "complex-log-zero", [ -infinity; 0.0 ]
      "complex-log-cut-above", [ 0.0; 3.141592653589793 ]
      "complex-log-cut-below", [ 0.0; -3.141592653589793 ]
      "complex-log-modulus-rounding-to-one", [ 4.336808689942018e-19; 9.313225746154785e-10 ]
      "complex-log-just-below-one", [ -1.1102230246251565e-16; 0.0 ]
      "complex-log-near-one-cancelling", [ 2.0794155529696365e-25; -0.00046539364528727656 ]
      "complex-log-near-one-cancelling-small-angle", [ 9.753725083804135e-26; 0.000664521467276858 ]
      "complex-log-near-one-cancelling-wide-angle", [ 6.067500336229222e-19; 0.5121468078119388 ]
      "complex-log-largest", [ 710.1292864836639; 0.7853981633974483 ]
      "complex-log-least-subnormal", [ -744.4400719213812; 0.0 ]
      "complex-sqrt", [ 2.0; 1.0 ]
      "complex-sqrt-cut-above", [ 0.0; 2.0 ]
      "complex-sqrt-cut-below", [ 0.0; -2.0 ]
      "complex-sqrt-zero", [ 0.0; 0.0 ]
      "complex-sqrt-largest", [ 1.4730945569055652e+154; 6.1017574412827024e+153 ]
      "complex-sqrt-least-subnormal", [ 1.0115549693666347e-162; 2.4421097261308304e-162 ]
      "dual-divide", [ 0.25; 0.1875 ]
      "dual-divide-derivative-at-2^1000", [ 3.273390607896142e+150; -1.0715086071862673e+301 ]
      "dual-exp", [ 1.0; 1.0 ]
      "dual-exp-beyond-the-largest", [ infinity; infinity ]
      "dual-exp-subnormal-value", [ 5e-324; 3.0241731001991295e-23 ]
      "dual-exp-zero-value", [ 0.0; 3.930159187026143e-47 ]
      "dual-exp-least-subnormal-derivative", [ infinity; 1.2276244056597365e+292 ]
      "dual-exp-least-subnormal-derivative-1440", [ infinity; 1.1962958538972262e+302 ]
      "dual-exp-large-derivative", [ 0.0; 4.0245668264938997e-308 ]
      "dual-exp-large-derivative-1440", [ 0.0; 4.129964e-318 ]
      "dual-exp-large-negative-derivative", [ 0.0; -4.0245668e-316 ]
      "dual-exp-below-the-overflow-reach", [ infinity; 1.7975406704068414e+308 ]
      "dual-exp-above-the-overflow-reach", [ infinity; infinity ]
      "dual-exp-above-the-underflow-reach", [ 0.0; 5e-324 ]
      "dual-exp-below-the-underflow-reach", [ 0.0; 0.0 ]
      "dual-exp-at-the-reach", [ infinity; infinity ]
      "dual-exp-beyond-the-reach", [ infinity; infinity ]
      "dual-exp-at-the-negative-reach", [ 0.0; 0.0 ]
      "dual-exp-beyond-the-negative-reach", [ 0.0; -0.0 ]
      "dual-exp-beyond-the-reach-zero-derivative", [ infinity; 0.0 ]
      "dual-ln", [ 0.0; 1.0 ]
      "dual-ln-2^-1000", [ -693.1471805599454; 1.0715086071862673e+301 ]
      "dual-sqrt", [ 2.0; 0.25 ]
      "dual-sqrt-least-subnormal", [ 2.2227587494850775e-162; 2.2494568972715982e+161 ]
      "dual-sqrt-largest", [ 1.3407807929942596e+154; 6.703903964971298e+153 ]
      "dual-sin", [ 0.8414709848078965; 0.5403023058681398 ]
      "dual-sin-zero", [ 0.0; 1.0 ]
      "dual-cos", [ 0.5403023058681398; -0.8414709848078965 ]
      "dual-cos-zero", [ 1.0; 0.0 ]
      "dual-atan", [ 0.7853981633974483; 0.5 ]
      "dual-atan-square-beyond-the-largest", [ 1.5707963267948966; 9.094947017729282e-13 ]
      "polynomial-evaluate", [ 2.75 ]
      "polynomial-evaluate-near-a-triple-root", [ 8.673617379884035e-19 ]
      "polynomial-evaluate-at-a-triple-root", [ 0.0 ]
      "polynomial-evaluate-beyond-the-largest", [ infinity ]
      "polynomial-evaluate-near-the-largest", [ 4.49423283715579e+307 ]
      "polynomial-evaluate-below-the-subnormals", [ 0.0 ]
      "polynomial-evaluate-into-the-subnormals", [ 2.42843e-319 ]
      "polynomial-evaluate-tiny-point", [ 2.778448436856347e-163 ]
      "polynomial-evaluate-zero-polynomial", [ 0.0 ]
      "polynomial-evaluate-complex", [ 1.0; 2.0 ]
      "polynomial-evaluate-complex-at-a-root", [ 0.0; 0.0 ]
      "polynomial-evaluate-complex-near-a-root", [ 1.8626451440267866e-09; -5.587935451162318e-09 ]
      "polynomial-evaluate-complex-on-the-real-axis", [ 2.75; 0.0 ]
      "rational-evaluate", [ 0.6 ]
      "rational-evaluate-beside-a-pole", [ 4503599627370496.0 ]
      "rational-evaluate-reciprocal-at-2^-1023", [ 8.98846567431158e+307 ]
      "rational-evaluate-near-a-triple-pole", [ 1.152921504606847e+18 ]
      "rational-evaluate-complex", [ 0.5; -0.5 ]
      "rational-evaluate-complex-beside-a-pole", [ -2251799813685247.8; 0.0 ] ]

/// The bound each operation's answer is held to, in units of `u = 2⁻⁵³` of each part's own magnitude (of the
/// larger part's for a complex evaluation), or of the least subnormal double where that is larger: the worst the
/// reference script measured over the vectors and over a drawn sample of about 190,000 operands spread over the
/// whole range (D1000007.1 item 9), rounded up.
let private bounds: (string * float) list =
    [ "Complex.multiply", 1.0
      "Complex.divide", 3.0
      "Complex.modulus", 2.0
      "Complex.argument", 1.5
      "Complex.exp", 4.0
      "Complex.log", 4.0
      "Complex.sqrt", 2.5
      "Dual.divide", 3.0
      "Dual.exp", 3.5
      "Dual.ln", 2.0
      "Dual.sqrt", 2.0
      "Dual.sin", 2.0
      "Dual.cos", 2.0
      "Dual.atan", 2.0
      "Polynomial.evaluate", 1.0
      "Polynomial.evaluateComplex", 1.0
      "RationalFunction.evaluate", 1.0
      "RationalFunction.evaluateComplex", 1.5 ]

// ---- the roots' references (compute#8, D1000008.1) ----------------------------------------------------

/// The true roots of each answered roots vector's own coefficients, from 800 digits by
/// `NumbersReference/roots_reference.py`, each part rounded once to the nearest double, in the order of the
/// package's answer (each matched to the computed root nearest it). The script prints this table.
let private rootReferences: (string * (float * float) list) list =
    [ "roots-linear", [ 3.0, 0.0 ]
      "roots-quadratic-real", [ 2.0, 0.0; 1.0, 0.0 ]
      "roots-quadratic-pair", [ 0.0, 1.0; 0.0, -1.0 ]
      "roots-cubic", [ 3.0, 0.0; 2.0, 0.0; 1.0, 0.0 ]
      "roots-cubic-with-a-pair", [ -0.0, 1.4142135623730951; 0.0, -1.4142135623730951; 1.0, 0.0 ]
      "roots-zero-roots", [ 0.0, 0.0; 0.0, 0.0; 1.0, 0.0 ]
      "roots-only-zero-roots", [ 0.0, 0.0; 0.0, 0.0; 0.0, 0.0 ]
      "roots-zero-root-and-a-pair", [ 0.0, 0.0; 0.0, 1.0; 0.0, -1.0 ]
      "roots-least-subnormal-constant-is-no-zero-root", [ -1.0, 0.0; -5e-324, 0.0 ]
      "roots-zero-constant-is-a-zero-root", [ 0.0, 0.0; -1.0, 0.0 ]
      "roots-leading-the-least-subnormal", [ 4.4989137945431964e+161, 0.0; -4.4989137945431964e+161, 0.0 ]
      "roots-leading-the-largest", [ 0.0, 7.458340731200207e-155; 0.0, -7.458340731200207e-155 ]
      "roots-quotients-beyond-the-largest",
      [ 8.299031137761986e+180, 1.1736602389579619e+181
        8.299031137761986e+180, -1.1736602389579619e+181 ]
      "roots-quotients-below-the-subnormals", [ 9.164384551899623e-181, 0.0; 4.752949085119138e-182, 0.0 ]
      "roots-coefficients-span-the-range", [ -0.0, 9.480751908109177e+153; -0.0, -9.480751908109177e+153 ]
      "roots-double-root-scaled-to-the-top", [ 1.0, 0.0; 1.0, 0.0 ]
      "roots-double-root-scaled-to-the-least-subnormal", [ 1.0, 0.0; 1.0, 0.0 ]
      "roots-at-the-largest", [ 1.7976931348623157e+308, 0.0 ]
      "roots-pair-near-the-largest", [ 0.0, 1.0715086071862673e+301; 0.0, -1.0715086071862673e+301 ]
      "roots-at-the-least-normal", [ 2.2250738585072014e-308, 0.0 ]
      "roots-exact-subnormal", [ 1.1125369292536007e-308, 0.0 ]
      "roots-least-subnormal", [ 5e-324, 0.0 ]
      "roots-rounded-into-the-subnormals", [ 7.41691286169067e-309, 0.0 ]
      "roots-below-half-the-least-subnormal", [ 0.0, 0.0 ]
      "roots-pair-near-the-least-normal", [ 0.0, 9.332636185032189e-302; 0.0, -9.332636185032189e-302 ]
      "roots-pair-in-the-subnormals", [ 0.0, 2.3444963e-316; 0.0, -2.3444963e-316 ]
      "roots-double", [ 1.0, 0.0; 1.0, 0.0 ]
      "roots-multiplicity-five",
      [ 1.0, -2.4090905111614834e-158
        1.0, 2.577204271421896e-159
        1.0, -4.212419393528214e-161
        1.0, 0.0
        1.0, 8.49429050397658e-161 ]
      "roots-repeated-pair", [ -0.0, 1.0; -0.0, -1.0; 0.0, 1.0; 0.0, -1.0 ]
      "roots-clustered", [ 1.0000009536743164, 0.0; 1.0, 0.0 ]
      "roots-wilkinson-20",
      [ 20.000000222199535, 0.0
        18.999997018587795, 0.0
        18.000018600605905, 0.0
        16.999928416017084, 0.0
        16.00018994547041, -0.0
        14.999631539779626, 0.0
        14.000539217936149, -0.0
        12.999392850542677, 0.0
        12.000530548412934, 0.0
        10.99963981232861, 0.0
        10.000189186679828, 0.0
        8.999924185682216, -0.0
        8.00002269510197, -0.0
        6.999995103817056, -0.0
        6.000000718858967, -0.0
        4.9999999351265725, -0.0
        4.000000002871255, 0.0
        2.9999999999829963, 0.0
        1.9999999999984006, 0.0
        1.0000000000000098, 0.0 ]
      "roots-spread-over-the-range",
      [ 4.149515568880993e+180, 0.0
        1.6069380442589903e+60, 0.0
        1.0, 0.0
        6.223015277861142e-61, 0.0
        2.409919865102884e-181, 0.0 ]
      "roots-small-beside-large-kept", [ -1.2676506002282294e+30, 0.0; -6.26302612502804e-294, 0.0 ]
      "roots-small-beside-large-lost", [ -1.2676506002282294e+30, 0.0; -3.914391328142525e-295, 0.0 ]
      "roots-not-accurate-small-reals-answered-a-pair",
      [ 887831468220.8408, 0.0
        -7.498292577654265e-12, 0.0
        -1.1197987494292689e-14, 0.0
        -1.532101277798464e-13, 0.0 ]
      "roots-not-accurate-small-pair-answered-real",
      [ 5.289395568338824e+250, 0.0
        1.7080657518481777e-103, 5.41653246055093e-10
        1.7080657518481777e-103, -5.41653246055093e-10 ]
      "roots-within-no-iteration-degree-two", [ 2.0, 0.0; 1.0, 0.0 ]
      "roots-within-just-enough", [ -1.0, 0.0; 0.0, 1.0; 0.0, -1.0; 1.0, 0.0 ] ]

/// Each roots vector's distance from the reference, as a fraction of each root's own size (of the least normal
/// double where that is larger): the worst `roots_reference.py` measured, rounded up (`D1000008.1` item 7).
/// Every vector not named here is within `32u`.
let private rootBounds: (string * float) list =
    [ "roots-multiplicity-five", 2e-3
      "roots-repeated-pair", 4e-9
      "roots-wilkinson-20", 4e-3 ]

/// The vectors whose small roots are lost beside the larger ones: the limit the card states (`D1000008.1`
/// item 7). Each root is held instead within `16 n u` of the largest true root's magnitude.
let private absoluteOnly = set [ "roots-small-beside-large-lost" ]

/// The vectors pinned as NOT accurate (`D1000008.1` item 7): a root much smaller than the largest is answered far
/// from every true root, with the wrong sign or as complex where the true roots are real, or the reverse. The suite
/// holds that each IS wrong by at least half a root's size, so that no one reads its answer as a promise, and that
/// the check the card names, `p(r) / p′(r)` by `evaluateComplex`, flags each such root.
let private notAccurate =
    set
        [ "roots-not-accurate-small-reals-answered-a-pair"
          "roots-not-accurate-small-pair-answered-real" ]

let private u = 1.0 / 9007199254740992.0
let private leastSubnormal = 4.9406564584124654e-324

[<Tests>]
let tests =
    testList
        "compute#7 Numbers (D1000007.1)"
        [ testCase "the laws hold on .NET at the node leg's seed and count, and at a second seed"
          <| fun () ->
              for name, verdict in NumbersLaws.laws 590 200 @ NumbersLaws.laws 9 2000 do
                  match verdict with
                  | Ok() -> ()
                  | Error why -> failtestf "%s: %s" name why

          testCase "the committed law vectors are the package's answers"
          <| fun () ->
              Expect.equal
                  (File.ReadAllText(committedPath ()))
                  (NumbersVectors.render ())
                  "conformance/laws/numbers-laws.json is the rendering; on an intended change run `dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws`"

          testCase "every operation has a vector, and every refusal appears by name"
          <| fun () ->
              let ops = NumbersVectors.cases |> List.map _.Op |> Set.ofList
              let published = NumbersOperations.exactness |> List.map fst |> Set.ofList
              Expect.equal ops published "one vector at least for every published operation"
              let text = File.ReadAllText(committedPath ())

              for case in Reflection.FSharpType.GetUnionCases(typeof<NumbersError>) do
                  Expect.stringContains text (sprintf "\"error\": \"%s\"" case.Name) (sprintf "%s is reached" case.Name)

          testCase "each complex answer is within its stated bound of the fifty-digit reference"
          <| fun () ->
              let answers = committedAnswers ()
              let ops = NumbersVectors.cases |> List.map (fun c -> c.Id, c.Op) |> Map.ofList
              let boundOf = Map.ofList bounds
              Expect.isNonEmpty references "the reference table is filled"

              for id, reference in references do
                  let verdict, answer = answers[id]
                  Expect.equal verdict "ok" (sprintf "%s is answered" id)
                  Expect.equal answer.Length reference.Length (sprintf "%s has the reference's shape" id)
                  // Each part against its own magnitude, but a complex evaluation's against the larger part:
                  // its bound is on the value as a whole (NORMWISE in the reference script).
                  let normwise =
                      ops[id] = "Polynomial.evaluateComplex"
                      || ops[id] = "RationalFunction.evaluateComplex"

                  let largestPart = reference |> List.map abs |> List.max

                  let distance =
                      List.map2
                          (fun (a: float) (r: float) ->
                              if a = r then
                                  0.0
                              else
                                  let scale = if normwise then largestPart else abs r
                                  abs (a - r) / max (scale * u) leastSubnormal)
                          answer
                          reference
                      |> List.max

                  let bound = boundOf[ops[id]]

                  Expect.isTrue
                      (distance <= bound)
                      (sprintf "%s is %.2f u from the reference; %s is held to %.1f" id distance ops[id] bound)

          testCase "the package's source reaches no host mathematics call but the square root"
          <| fun () ->
              // A definition of the package's own `exp`, `log`, `sin`, `cos`, `atan` or `abs` is not a call.
              let hostCall =
                  Text.RegularExpressions.Regex(
                      @"Math\.\w+|(?<![\w.]|let |let inline )(exp|log|log10|log2|pown|floor|ceil|round|truncate|abs|sin|cos|tan|sinh|cosh|tanh|atan|atan2|asin|acos)\s+[\w(]|\*\*"
                  )

              for file in Directory.GetFiles(sourceDir (), "*.fs") do
                  let code =
                      File.ReadAllText(file).Split('\n')
                      |> Array.filter (fun l -> not (l.TrimStart().StartsWith "//"))
                      |> String.concat "\n"
                      // A law's name is text, not a call.
                      |> fun text -> Text.RegularExpressions.Regex.Replace(text, "\"[^\"\n]*\"", "\"\"")

                  let hits =
                      hostCall.Matches code
                      |> Seq.map (fun m -> m.Value)
                      |> Seq.distinct
                      |> List.ofSeq

                  Expect.isEmpty hits (sprintf "no host mathematics call in %s" (Path.GetFileName file))

          testCase "the product is the one convolution kernel, and no convolution is written here"
          <| fun () ->
              let polynomial = File.ReadAllText(Path.Combine(sourceDir (), "Polynomial.fs"))
              Expect.stringContains polynomial "SignalKernels.full" "the product reads Signal.convolve's kernel"

              let written =
                  Text.RegularExpressions.Regex(@"let\s+(private\s+|internal\s+)?(convolve|convolution|entry)\s*\(")

              for file in Directory.GetFiles(sourceDir (), "*.fs") do
                  Expect.isFalse
                      (written.IsMatch(File.ReadAllText file))
                      (sprintf "%s writes no convolution of its own" (Path.GetFileName file))

              let x = [| 0.5; -1.25; 3.0 |]
              let y = [| 2.0; 0.75 |]

              match Polynomial.ofCoefficients x, Polynomial.ofCoefficients y with
              | Ok px, Ok py ->
                  match Polynomial.multiply px py with
                  | Ok p ->
                      let direct =
                          Fuaran.Compute.LinearAlgebra.SignalKernels.full x 0 x.Length y 0 y.Length

                      Expect.equal (Polynomial.coefficients p) direct "the product is the convolution's bits"
                  | Error e -> failtestf "refused: %A" e
              | _ -> failtest "the operands were refused"

          testCase "the coefficient order is stated once, on the type: lowest power first"
          <| fun () ->
              let types = File.ReadAllText(Path.Combine(sourceDir (), "Types.fs"))
              Expect.stringContains types "LOWEST POWER FIRST" "the order is stated on the type"

              match Polynomial.ofCoefficients [| 1.0; 2.0; 0.0; -0.0 |] with
              | Ok p ->
                  Expect.equal (Polynomial.coefficients p) [| 1.0; 2.0 |] "trailing zeros are dropped"
                  Expect.equal (Polynomial.degree p) 1 "the degree is the highest non-zero power"
                  Expect.equal (Polynomial.evaluate p 10.0) 21.0 "1 + 2x at 10"
              | Error e -> failtestf "refused: %A" e

              match Polynomial.ofCoefficients [| -0.0; 0.0 |], Polynomial.ofCoefficients [||] with
              | Ok zero, Ok empty ->
                  Expect.equal zero empty "the zero polynomial has one representation"
                  Expect.equal (Polynomial.degree zero) -1 "of degree minus one"
              | _ -> failtest "the zero polynomial was refused"

          testCase "NumbersOperations.exactness classifies exactly the published operations, every one Pinned"
          <| fun () ->
              let declared = NumbersOperations.exactness |> List.map fst
              Expect.equal (List.distinct declared) declared "no operation is classified twice"
              let published = publishedOperations ()
              Expect.equal published.Count 41 "the census found the forty-one operations"
              Expect.equal (Set.ofList declared) published "the table is the published operation set"

              Expect.isTrue
                  (NumbersOperations.exactness
                   |> List.forall (fun (_, e) -> e = NumbersOperations.Exactness.Pinned))
                  "every operation here is Pinned (D1000007.1)"

              Expect.equal
                  (NumbersOperations.exactnessOf "Complex.divide")
                  (Some NumbersOperations.Exactness.Pinned)
                  "a lookup"

              Expect.equal (NumbersOperations.exactnessOf "Polynomial.gcd") None "no common factor is cancelled"

          testCase "the complex and dual numbers are struct records, each the size of its two parts"
          <| fun () ->
              for t in [ typeof<Complex>; typeof<Dual> ] do
                  Expect.isTrue t.IsValueType (sprintf "%s is a struct" t.Name)

                  Expect.equal (Runtime.InteropServices.Marshal.SizeOf t) 16 (sprintf "%s is two doubles" t.Name)

          // ---- compute#8: the roots ---------------------------------------------------------------------------

          testCase "each roots vector is within its recorded distance of the 800-digit reference"
          <| fun () ->
              let answers = committedAnswers ()
              let boundOf = Map.ofList rootBounds

              for id, reference in rootReferences do
                  let verdict, flat = answers[id]
                  Expect.equal verdict "ok" (sprintf "%s is answered" id)
                  let computed = flat |> List.chunkBySize 2 |> List.map (fun xs -> xs[0], xs[1])
                  Expect.equal computed.Length reference.Length (sprintf "%s answers every root" id)
                  let n = float reference.Length
                  let largest = reference |> List.map (fun (a, b) -> sqrt (a * a + b * b)) |> List.max

                  if notAccurate.Contains id then
                      let worst =
                          List.zip computed reference
                          |> List.map (fun ((cr, ci), (tr, ti)) ->
                              sqrt ((cr - tr) * (cr - tr) + (ci - ti) * (ci - ti)) / sqrt (tr * tr + ti * ti))
                          |> List.max

                      Expect.isTrue
                          (worst >= 0.5)
                          (sprintf "%s is NOT accurate, as pinned: its worst root is %g of its size" id worst)
                  else
                      for (cr, ci), (tr, ti) in List.zip computed reference do
                          let gap = sqrt ((cr - tr) * (cr - tr) + (ci - ti) * (ci - ti))

                          let bound =
                              if absoluteOnly.Contains id then
                                  16.0 * n * u * largest
                              else
                                  let own = max (sqrt (tr * tr + ti * ti)) 2.2250738585072014e-308
                                  (boundOf.TryFind id |> Option.defaultValue (32.0 * u)) * own

                          Expect.isTrue
                              (gap <= bound)
                              (sprintf "%s: (%g, %g) is %g from (%g, %g), above %g" id cr ci gap tr ti bound)

          testCase "the check the card names flags each root pinned as NOT accurate, and passes the found ones"
          <| fun () ->
              let answers = committedAnswers ()
              let vectors = NumbersVectors.cases |> List.map (fun c -> c.Id, c) |> Map.ofList

              for id, reference in rootReferences |> List.filter (fun (id, _) -> notAccurate.Contains id) do
                  let coefficients =
                      use doc = JsonDocument.Parse(File.ReadAllText(committedPath ()))

                      doc.RootElement.GetProperty("vectors").EnumerateArray()
                      |> Seq.find (fun v -> v.GetProperty("id").GetString() = id)
                      |> fun v ->
                          v.GetProperty("input").GetProperty("p").EnumerateArray()
                          |> Seq.map (fun e -> ofHex (e.GetString()))
                          |> Array.ofSeq

                  Expect.isTrue (vectors.ContainsKey id) (sprintf "%s is a vector" id)

                  match Polynomial.ofCoefficients coefficients with
                  | Error e -> failtestf "%s refused: %A" id e
                  | Ok p ->
                      let d =
                          match Polynomial.derivative p with
                          | Ok d -> d
                          | Error e -> failtestf "%A" e

                      let _, flat = answers[id]

                      for (cr, ci), (tr, ti) in
                          List.zip (flat |> List.chunkBySize 2 |> List.map (fun xs -> xs[0], xs[1])) reference do
                          let r = { Re = cr; Im = ci }
                          // `|p(r) / p′(r)|`, about a simple root's error; a quotient refused is a step beyond any root.
                          let step =
                              match
                                  Complex.divide (Polynomial.evaluateComplex p r) (Polynomial.evaluateComplex d r)
                              with
                              | Ok q -> Complex.modulus q
                              | Error _ -> infinity

                          let size = Complex.modulus r

                          let wrong =
                              sqrt ((cr - tr) * (cr - tr) + (ci - ti) * (ci - ti)) / sqrt (tr * tr + ti * ti)

                          if wrong >= 0.5 then
                              Expect.isTrue
                                  (step >= 0.25 * size && step < infinity)
                                  (sprintf "%s: the check flags (%g, %g): p/p' is %g" id cr ci step)
                          // Where `p(r)` is beyond the largest double the check reads infinity and says nothing.
                          elif wrong <= 1e-12 && step < infinity then
                              Expect.isTrue
                                  (step <= 1e-12 * size)
                                  (sprintf "%s: the check passes (%g, %g): p/p' is %g" id cr ci step)

          testCase "the roots are the companion matrix's eigenvalues bit for bit, by the one eigenvalue method"
          <| fun () ->
              let companion (c: float[]) =
                  let n = c.Length - 1
                  let lead = c[n]

                  // The first column holds the quotients, the highest power's at the top; ones above the diagonal.
                  Fuaran.Compute.LinearAlgebra.Matrix.init n n (fun i j ->
                      if j = 0 then -(c[n - 1 - i] / lead)
                      elif j = i + 1 then 1.0
                      else 0.0)

              let bitsOf (x: float) = BitConverter.DoubleToInt64Bits x
              let g = Random 8

              let draws =
                  [ for k in 0..199 ->
                        let n = 1 + k % 12
                        // A leading coefficient that is a power of two, so the matrix's quotients are the doubles'.
                        Array.init (n + 1) (fun i ->
                            if i = n then
                                Math.ScaleB(1.0, g.Next(-40, 41))
                            else
                                (g.NextDouble() - 0.5) * Math.ScaleB(1.0, g.Next(-30, 31))) ]

              let wilkinson =
                  let mutable c = [| 1.0 |]

                  for r in 1..20 do
                      let next = Array.append [| 0.0 |] c

                      for i in 0 .. next.Length - 2 do
                          next[i] <- next[i] - float r * next[i + 1]

                      c <- next

                  c

              for c in wilkinson :: draws do
                  match Polynomial.ofCoefficients c with
                  | Error e -> failtestf "refused: %A" e
                  | Ok p ->
                      match Polynomial.roots p, Fuaran.Compute.LinearAlgebra.Eigenvalues.ofMatrix (companion c) with
                      | Ok roots, Ok e ->
                          let re = Fuaran.Core.Vector.toArray e.Real
                          let im = Fuaran.Core.Vector.toArray e.Imaginary

                          Expect.isTrue
                              (roots.Length = re.Length
                               && Array.forall2 (fun (z: Complex) (a: float) -> bitsOf z.Re = bitsOf a) roots re
                               && Array.forall2 (fun (z: Complex) (b: float) -> bitsOf z.Im = bitsOf b) roots im)
                              (sprintf "the roots of %A are the eigenvalues' bits" c)
                      | r -> failtestf "%A" r

          testCase "no second eigenvalue or root iteration is written for polynomials"
          <| fun () ->
              let polynomial = File.ReadAllText(Path.Combine(sourceDir (), "Polynomial.fs"))
              Expect.stringContains polynomial "Eigenvalues.ofScaled" "the roots read the one eigenvalue method"

              let iteration =
                  Text.RegularExpressions.Regex(
                      @"QRIteration|Hessenberg\.|Durand|Kerner|Aberth|Laguerre|Jenkins|Weierstrass|Bairstow|Newton"
                  )

              for file in Directory.GetFiles(sourceDir (), "*.fs") do
                  let code =
                      File.ReadAllText(file).Split('\n')
                      |> Array.filter (fun l -> not (l.TrimStart().StartsWith "//"))
                      |> String.concat "\n"

                  Expect.isFalse
                      (iteration.IsMatch code)
                      (sprintf "%s writes no iteration of its own" (Path.GetFileName file)) ]
