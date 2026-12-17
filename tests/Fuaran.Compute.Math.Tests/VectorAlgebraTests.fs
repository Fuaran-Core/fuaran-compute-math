module Fuaran.Compute.Tests.VectorAlgebraTests

// ============================================================================
//  compute#9 — the suite over Fuaran.Compute.VectorAlgebra (D1000009.1):
//
//   * the laws hold on .NET (the node leg, LinearAlgebraTests, runs the same
//     laws and renders the same document under JavaScript);
//   * the committed law vectors are the package's answers, every operation
//     has one and every refusal appears by name;
//   * the answers are within a stated bound of the fifty-digit reference
//     `VectorAlgebraReference/vector_reference.py` computes;
//   * the source reaches no host mathematics call but the square root;
//   * the operation table is the public surface, and the surface holds no
//     geometric object: no line, plane, sphere, intersection or motor.
// ============================================================================

open System
open System.IO
open System.Reflection
open System.Text.Json
open Expecto
open Fuaran.Compute.VectorAlgebra

let private committedPath () =
    Snapshots.repoFile (Path.Combine("conformance", "laws", VectorAlgebraVectors.fileName))

let private assembly = typeof<VectorError>.Assembly

let private modules =
    set
        [ "Vec2"
          "Vec3"
          "Vec4"
          "Mat2"
          "Mat3"
          "Mat4"
          "Quaternion"
          "Transform2"
          "Transform3" ]

let private sourceName (t: Type) : string =
    let n = t.Name.Split('`').[0]

    if n.EndsWith "Module" then
        n.Substring(0, n.Length - "Module".Length)
    else
        n

/// The public functions and values of the operation modules, spelled `<Module>.<function>`: the census
/// `VectorAlgebraOperations.exactness` is held to.
let private publishedOperations () : Set<string> =
    assembly.GetExportedTypes()
    |> Array.filter (fun t -> t.IsAbstract && t.IsSealed && not t.IsNested)
    |> Array.collect (fun t ->
        let name = sourceName t

        if modules.Contains name then
            Array.append
                // A Debug build lowers an inline function called inside another to a `<name>__debug@line`
                // method; it is the compiler's, not an operation, and the surface renderer skips it too.
                (t.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
                 |> Array.filter (fun m -> not m.IsSpecialName && not (m.Name.Contains '@'))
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

/// The answers of the committed document by id: each a flat list of the numbers the answer holds, in the
/// order the vector writes them.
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

/// Answers of the committed vectors, each component rounded to the nearest double from fifty digits by
/// `VectorAlgebraReference/vector_reference.py` over the vector's own input. The script prints this table;
/// a change to a vector's input is a change here.
let private references: (string * float list) list =
    [ "vec2-dot", [ 0.11000000000000001 ]
      "vec2-norm-3-4", [ 5.0 ]
      "vec2-normalise", [ 0.6; -0.8 ]
      "vec3-dot", [ 0.32 ]
      "vec3-dot-in-range-over-huge-products", [ 1.0 ]
      "vec3-cross-right-handed", [ 0.0; 0.0; 1.0 ]
      "vec3-cross", [ -0.029999999999999992; -0.18; 0.13 ]
      "vec3-cross-in-range-over-huge-products", [ 8.98846567431158e+307; 0.0; 0.0 ]
      "vec3-norm", [ 3.0 ]
      "vec3-norm-near-the-largest", [ 1.4142135623730951e+308 ]
      "vec3-norm-subnormal", [ 1.414e-320 ]
      "vec3-normalise", [ 0.2672612419124244; 0.5345224838248488; 0.8017837257372732 ]
      "vec3-normalise-near-the-largest", [ 0.5773502691896257; 0.5773502691896257; -0.5773502691896257 ]
      "vec3-normalise-least-subnormal", [ 0.0; 1.0; 0.0 ]
      "vec3-normalise-subnormals", [ 0.6015767391116985; -0.7988150142302881; 0.0 ]
      "vec4-dot", [ 0.7000000000000001 ]
      "vec4-dot-subnormal-products", [ 2e-320 ]
      "vec4-norm", [ 2.0 ]
      "vec4-normalise", [ 0.5; -0.5; 0.5; -0.5 ]
      "mat2-multiply", [ -5.0; -5.0; 15.0; 12.5 ]
      "mat2-multiply-in-range-over-huge-products",
      [ 8.98846567431158e+307
        2.1661481985318866e+127
        -1.2448546706642979e+181
        1.0 ]
      "mat2-apply", [ -3.0; -4.0 ]
      "mat2-determinant", [ 10.0 ]
      "mat2-inverse", [ 0.6; -0.2; -0.7; 0.4 ]
      "mat3-multiply", [ 5.0625; 1.25; 0.0; 1.25; 11.0; -2.5; 0.0; -2.5; 20.25 ]
      "mat3-apply", [ 0.47500000000000003; 0.8; 0.85 ]
      "mat3-determinant", [ 32.625 ]
      "mat3-inverse",
      [ 0.42911877394636017
        0.13793103448275862
        0.01532567049808429
        -0.13793103448275862
        0.2413793103448276
        0.13793103448275862
        0.007662835249042145
        -0.06896551724137931
        0.21455938697318008 ]
      "mat4-multiply",
      [ 4.881300591233205
        1.2203251478083013
        -2.4406502956166025
        0.6101625739041506
        1.830487721712452
        9.15243860856226
        0.457621930428113
        -1.830487721712452
        -0.49949949949949957
        -1.0020020020020017
        -6.756006006006006
        -4.501501501501501
        0.050050050050050046
        -0.20020020020020018
        -0.6006006006006006
        -0.15015015015015015 ]
      "mat4-apply", [ 5.5; 16.0; 17.25; 6.0 ]
      "mat4-determinant", [ 208.5 ]
      "mat4-determinant-in-range-over-huge-products", [ 208.5 ]
      "mat4-determinant-columns-at-both-ends", [ 208.5 ]
      "mat4-inverse",
      [ 0.3597122302158273
        -0.17086330935251798
        0.1510791366906475
        -0.19244604316546762
        -0.11510791366906475
        0.27967625899280574
        -0.0683453237410072
        0.14658273381294964
        0.11510791366906475
        -0.15467625899280577
        0.23501199040767387
        -0.1882494004796163
        -0.18705035971223022
        0.18884892086330934
        -0.13189448441247004
        0.4934052757793765 ]
      "mat4-inverse-columns-at-both-ends",
      [ 4.255583403477607e-272
        -1.4442584304428258e+270
        3.640886127133854e-182
        -7.985578522846515e+179
        -1.3617866891128343e-272
        2.364023009830099e+270
        -1.64706753370341e-182
        6.082473360859729e+179
        1.3617866891128343e-272
        -1.3074339475587687e+270
        5.663600642208217e-182
        -7.811438181226809e+179
        -2.2129033698083556e-272
        1.5962856336473338e+270
        -3.1785513808311424e-182
        2.0473928736145426e+180 ]
      "mat4-inverse-at-the-top-of-the-range",
      [ 1.0
        0.0
        0.0
        0.0
        0.0
        1.0
        0.0
        0.0
        0.0
        0.0
        1.1235582092889474e+307
        0.0
        0.0
        0.0
        0.0
        1.0 ]
      "mat4-inverse-of-a-perspective",
      [ 0.8194537347656858
        0.0
        0.0
        0.0
        0.0
        0.5463024898437905
        0.0
        0.0
        0.0
        0.0
        0.0
        -9.99
        0.0
        0.0
        -1.0
        10.0 ]
      "quaternion-multiply", [ 0.7; 0.10000000000000003; -0.10000000000000003; 0.7 ]
      "quaternion-multiply-i-j", [ 0.0; 0.0; 0.0; 1.0 ]
      "quaternion-norm", [ 5.0 ]
      "quaternion-normalise", [ 0.2; 0.4; 0.4; 0.8 ]
      "quaternion-rotate", [ 0.6636533051294794; 0.6063046134692858; -0.43813126603402547 ]
      "quaternion-rotate-quarter-turn", [ 1.570092458683775e-16; 1.0; 0.0 ]
      "quaternion-to-matrix",
      [ 0.6636533051294794
        0.6063046134692858
        -0.43813126603402547
        -0.43813126603402547
        0.7897833157059246
        0.42928231731108807
        0.6063046134692858
        -0.09293562244056754
        0.7897833157059246 ]
      "quaternion-to-matrix-not-a-unit", [ 4.0; 0.0; 0.0; 0.0; 4.0; 0.0; 0.0; 0.0; 4.0 ]
      "quaternion-of-matrix",
      [ 0.9004471023526769
        0.1449885113704101
        0.28997702274082016
        0.28997702274082016 ]
      "quaternion-of-matrix-half-turn", [ 0.0; 0.0; -0.6; 0.8 ]
      "quaternion-of-axis-angle",
      [ 0.9004471023526769
        0.14498851137041008
        0.28997702274082016
        0.28997702274082016 ]
      "quaternion-of-axis-angle-huge-axis",
      [ 0.5403023058681398
        -0.48582349959409854
        -0.48582349959409854
        -0.48582349959409854 ]
      "quaternion-to-axis-angle", [ 0.3333333333333333; 0.6666666666666666; 0.6666666666666666; 0.9 ]
      "quaternion-to-axis-angle-the-long-way",
      [ 0.5773502691896257
        0.5773502691896257
        0.5773502691896257
        4.188790204786391 ]
      "quaternion-slerp-midway",
      [ 0.8764598212022148
        0.337099931231621
        0.06741998624632418
        0.337099931231621 ]
      "quaternion-slerp-at-zero", [ 0.5; 0.5; -0.5; 0.5 ]
      "quaternion-slerp-at-one", [ 0.8; 0.0; 0.6; 0.0 ]
      "quaternion-slerp-the-shorter-arc",
      [ 0.25881904510252074
        0.5576775358252053
        -0.5576775358252053
        0.5576775358252053 ]
      "quaternion-slerp-one-rotation",
      [ 0.9004471023526769
        0.14498851137041008
        0.28997702274082016
        0.28997702274082016 ]
      "quaternion-slerp-not-units", [ 0.3826834323650898; 0.0; 0.0; 0.9238795325112867 ]
      "transform2-rotation",
      [ 0.7648421872844885
        0.644217687237691
        0.0
        -0.644217687237691
        0.7648421872844885
        0.0
        0.0
        0.0
        1.0 ]
      "transform2-orthographic", [ 0.25; 0.0; 0.0; 0.0; 0.5; 0.0; -0.5; -0.5; 1.0 ]
      "transform2-orthographic-widest",
      [ 1.0000000000000001e-307
        0.0
        0.0
        0.0
        1.0000000000000001e-307
        0.0
        0.0
        0.0
        1.0 ]
      "transform2-point-moves", [ 3.1206245000467976; 0.4090598745221795 ]
      "transform2-direction-stays", [ 0.12062450004679748; 1.4090598745221796 ]
      "transform3-of-quaternion",
      [ 0.6636533051294794
        0.6063046134692858
        -0.43813126603402547
        0.0
        -0.43813126603402547
        0.7897833157059246
        0.42928231731108807
        0.0
        0.6063046134692858
        -0.09293562244056754
        0.7897833157059246
        0.0
        0.0
        0.0
        0.0
        1.0 ]
      "transform3-rotation",
      [ 0.7648421872844885
        0.644217687237691
        0.0
        0.0
        -0.644217687237691
        0.7648421872844885
        0.0
        0.0
        0.0
        0.0
        1.0
        0.0
        0.0
        0.0
        0.0
        1.0 ]
      "transform3-look-at",
      [ 0.9805806756909201
        -0.07161148740394328
        0.18257418583505536
        0.0
        0.0
        0.9309493362512627
        0.3651483716701107
        0.0
        -0.19611613513818404
        -0.35805743701971643
        0.9128709291752769
        0.0
        0.0
        2.6727647100921956e-51
        -5.477225575051661
        1.0 ]
      "transform3-look-at-far-apart",
      [ 0.0
        0.0
        -1.0
        0.0
        -1.0
        0.0
        0.0
        0.0
        0.0
        1.0
        0.0
        0.0
        0.0
        0.0
        -1.7976931348623157e+308
        1.0 ]
      "transform3-perspective",
      [ 1.2203251478083013
        0.0
        0.0
        0.0
        0.0
        1.830487721712452
        0.0
        0.0
        0.0
        0.0
        -1.001001001001001
        -1.0
        0.0
        0.0
        -0.1001001001001001
        0.0 ]
      "transform3-perspective-least-normal-near",
      [ 1.830487721712452
        0.0
        0.0
        0.0
        0.0
        1.830487721712452
        0.0
        0.0
        0.0
        0.0
        -1.0
        -1.0
        0.0
        0.0
        -4.450147717014403e-308
        0.0 ]
      "transform3-orthographic",
      [ 0.25
        0.0
        0.0
        0.0
        0.0
        0.3333333333333333
        0.0
        0.0
        0.0
        0.0
        -0.020202020202020204
        0.0
        0.0
        0.0
        -0.010101010101010102
        1.0 ]
      "transform3-point-moves", [ 2.0; 3.0; 4.0 ]
      "transform3-point-projected", [ 0.13493935867432186; 0.16365637499124294; 0.9848753884029567 ]
      "transform3-direction-stays", [ 1.0; 1.0; 1.0 ]
      "transform3-direction-of-a-view", [ -2.7755575615628914e-17; -6.938893903907228e-17; -5.477225575051661 ]
      "mat2-determinant-row-apart", [ 1.0 ]
      "mat2-inverse-row-apart", [ 1e-200; 0.0; -1e+200; 1e+200 ]
      "mat3-determinant-row-apart", [ 1.0 ]
      "mat3-inverse-row-apart", [ 1e-200; 0.0; 0.0; -1e+200; 1e+200; 0.0; 0.0; 0.0; 1.0 ]
      "mat4-determinant-row-apart", [ 1.0 ]
      "mat4-inverse-row-apart",
      [ 1e-200
        0.0
        0.0
        0.0
        -1e+200
        1e+200
        0.0
        0.0
        0.0
        0.0
        1.0
        0.0
        0.0
        0.0
        0.0
        1.0 ]
      "mat2-inverse-row-apart-1e160", [ 1e-160; 0.0; -1e+160; 1e+160 ]
      "mat2-determinant-entries-far-apart", [ 1.8996041268854456 ]
      "transform3-point-coordinates-beyond-the-largest", [ 10.0; 0.0; 0.0 ]
      "transform3-point-weight-beyond-the-largest", [ 1e-208; 0.0; 0.0 ]
      "transform3-point-coordinates-below-the-least", [ 1.0; 0.0; 0.0 ]
      "transform2-point-coordinates-beyond-the-largest", [ 10.0; 0.0 ]
      "transform2-point-weight-beyond-the-largest", [ 1e-208; 0.0 ]
      "transform2-point-coordinates-below-the-least", [ 1.0; 0.0 ]
      "transform3-look-at-subnormal-up",
      [ -0.11704114719613057
        0.784326047791642
        -0.6092076990801715
        0.0
        -0.7022468831767834
        0.36839556790213485
        0.6092076990801715
        0.0
        0.7022468831767834
        0.4991165758674085
        0.5076730825668095
        0.0
        -0.5852057359806528
        -3.018466911198137
        -2.1322269467806
        1.0 ]
      "vec3-dot-small-term-after-cancelling-overflow", [ 9.332636185032189e-302 ]
      "quaternion-rotate-intermediate-below-the-least-normal",
      [ 1.3685006833838e-303; 3.099481861773344e-305; 1.471544296099295e-307 ]
      "quaternion-slerp-arc-among-the-subnormals", [ 1.0; 5e-321; 0.0; 0.0 ]
      "transform2-orthographic-bound-just-above-the-least-normal",
      [ 8.988465674311578e+307; 0.0; 0.0; 0.0; 1.0; 0.0; -1.0; 0.0; 1.0 ] ]

/// The largest distance of each answer from its reference, in units of `u = 2⁻⁵³` of the answer's largest
/// magnitude (or of the least subnormal double, where that is larger), that each operation is held to
/// (D1000009.1 item 10). The script prints each vector's distance; the bound is the measured worst and the
/// unit the reference's own rounding may add (half an ulp of a component is at most `u` of the largest),
/// rounded up to a half.
let private bounds: (string * float) list =
    [ "Mat2.apply", 1.0
      "Mat2.determinant", 1.5
      "Mat2.inverse", 2.0
      "Mat2.multiply", 1.0
      "Mat3.apply", 2.0
      "Mat3.determinant", 1.5
      "Mat3.inverse", 1.5
      "Mat3.multiply", 1.0
      "Mat4.apply", 1.0
      "Mat4.determinant", 1.5
      "Mat4.inverse", 2.0
      "Mat4.multiply", 1.5
      "Quaternion.multiply", 2.0
      "Quaternion.norm", 1.0
      "Quaternion.normalise", 1.5
      "Quaternion.ofAxisAngle", 2.0
      "Quaternion.ofMatrix", 1.5
      "Quaternion.rotate", 2.5
      "Quaternion.slerp", 3.0
      "Quaternion.toAxisAngle", 2.0
      "Quaternion.toMatrix", 2.0
      "Transform2.direction", 2.0
      "Transform2.orthographic", 1.5
      "Transform2.point", 2.5
      "Transform2.rotation", 1.5
      "Transform3.direction", 1.5
      "Transform3.lookAt", 1.5
      "Transform3.ofQuaternion", 2.0
      "Transform3.orthographic", 1.5
      "Transform3.perspective", 2.0
      "Transform3.point", 2.5
      "Transform3.rotation", 2.0
      "Vec2.dot", 1.5
      "Vec2.norm", 1.0
      "Vec2.normalise", 1.5
      "Vec3.cross", 1.5
      "Vec3.dot", 1.5
      "Vec3.norm", 1.5
      "Vec3.normalise", 2.5
      "Vec4.dot", 2.0
      "Vec4.norm", 1.0
      "Vec4.normalise", 1.0 ]

let private u = 1.0 / 9007199254740992.0
let private leastSubnormal = 4.9406564584124654e-324

[<Tests>]
let tests =
    testList
        "compute#9 VectorAlgebra (D1000009.1)"
        [ testCase "the laws hold on .NET at the node leg's seed and count, and at a second seed"
          <| fun () ->
              for name, verdict in VectorAlgebraLaws.laws 590 200 @ VectorAlgebraLaws.laws 9 2000 do
                  match verdict with
                  | Ok() -> ()
                  | Error why -> failtestf "%s: %s" name why

          testCase "the committed law vectors are the package's answers"
          <| fun () ->
              Expect.equal
                  (File.ReadAllText(committedPath ()))
                  (VectorAlgebraVectors.render ())
                  "conformance/laws/vector-algebra-laws.json is the rendering; on an intended change run `dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws`"

          testCase "every operation has a vector, and every refusal appears by name"
          <| fun () ->
              let ops = VectorAlgebraVectors.cases |> List.map _.Op |> Set.ofList
              let published = VectorAlgebraOperations.exactness |> List.map fst |> Set.ofList
              Expect.equal ops published "one vector at least for every published operation"
              let text = File.ReadAllText(committedPath ())

              for case in Reflection.FSharpType.GetUnionCases(typeof<VectorError>) do
                  Expect.stringContains text (sprintf "\"error\": \"%s\"" case.Name) (sprintf "%s is reached" case.Name)

          testCase "each answer is within its stated bound of the fifty-digit reference"
          <| fun () ->
              let answers = committedAnswers ()
              let ops = VectorAlgebraVectors.cases |> List.map (fun c -> c.Id, c.Op) |> Map.ofList
              let boundOf = Map.ofList bounds

              for id, reference in references do
                  let verdict, answer = answers[id]
                  Expect.equal verdict "ok" (sprintf "%s is answered" id)
                  Expect.equal answer.Length reference.Length (sprintf "%s has the reference's shape" id)
                  let scale = reference |> List.map abs |> List.max

                  let distance =
                      List.map2
                          (fun (a: float) (r: float) -> abs (a - r) / max (scale * u) leastSubnormal)
                          answer
                          reference
                      |> List.max

                  let bound = boundOf[ops[id]]

                  Expect.isTrue
                      (distance <= bound)
                      (sprintf
                          "%s is %.2f u of its largest magnitude from the reference; %s is held to %.1f"
                          id
                          distance
                          ops[id]
                          bound)

          testCase "the package's source reaches no host mathematics call but the square root"
          <| fun () ->
              let hostCall =
                  Text.RegularExpressions.Regex(
                      @"Math\.\w+|(?<![\w.])(exp|log|log10|log2|pown|floor|ceil|round|truncate|abs|sin|cos|tan|sinh|cosh|tanh|atan|atan2|asin|acos)\s+[\w(]|\*\*"
                  )

              for file in
                  Directory.GetFiles(Snapshots.repoFile (Path.Combine("src", "Fuaran.Compute.VectorAlgebra")), "*.fs") do
                  let code =
                      File.ReadAllText(file).Split('\n')
                      |> Array.filter (fun l -> not (l.TrimStart().StartsWith "//"))
                      |> String.concat "\n"

                  let hits =
                      hostCall.Matches code
                      |> Seq.map (fun m -> m.Value)
                      |> Seq.distinct
                      |> List.ofSeq

                  Expect.isEmpty hits (sprintf "no host mathematics call in %s" (Path.GetFileName file))

          testCase "VectorAlgebraOperations.exactness classifies exactly the published operations, every one Pinned"
          <| fun () ->
              let declared = VectorAlgebraOperations.exactness |> List.map fst
              Expect.equal (List.distinct declared) declared "no operation is classified twice"
              let published = publishedOperations ()
              Expect.equal published.Count 83 "the census found the eighty-three operations"
              Expect.equal (Set.ofList declared) published "the table is the published operation set"

              Expect.isTrue
                  (VectorAlgebraOperations.exactness
                   |> List.forall (fun (_, e) -> e = VectorAlgebraOperations.Exactness.Pinned))
                  "every operation here is Pinned (D1000009.1)"

              Expect.equal
                  (VectorAlgebraOperations.exactnessOf "Quaternion.slerp")
                  (Some VectorAlgebraOperations.Exactness.Pinned)
                  "a lookup"

              Expect.equal (VectorAlgebraOperations.exactnessOf "Motor.apply") None "no motor is published"

          testCase "the package holds no geometric object: no line, plane, sphere, intersection or motor"
          <| fun () ->
              let geometric =
                  Text.RegularExpressions.Regex(
                      "line|plane|sphere|intersect|motor|circle|point pair",
                      Text.RegularExpressions.RegexOptions.IgnoreCase
                  )

              let names =
                  [ for t in assembly.GetExportedTypes() do
                        yield t.Name

                        for m in
                            t.GetMembers(
                                BindingFlags.Public
                                ||| BindingFlags.Static
                                ||| BindingFlags.Instance
                                ||| BindingFlags.DeclaredOnly
                            ) do
                            yield m.Name ]

              Expect.isEmpty (names |> List.filter geometric.IsMatch |> List.distinct) "no geometric object is named"

          testCase "the types are struct records, each the size of its components"
          <| fun () ->
              for t, n in
                  [ typeof<Vec2>, 2
                    typeof<Vec3>, 3
                    typeof<Vec4>, 4
                    typeof<Mat2>, 4
                    typeof<Mat3>, 9
                    typeof<Mat4>, 16
                    typeof<Quaternion>, 4 ] do
                  Expect.isTrue t.IsValueType (sprintf "%s is a struct" t.Name)

                  Expect.equal
                      (Reflection.FSharpType.GetRecordFields t).Length
                      n
                      (sprintf "%s has %d components" t.Name n) ]
