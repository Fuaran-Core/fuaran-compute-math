namespace Fuaran.Compute.Tests

// ============================================================================
//  compute#9 — the vector-algebra law vectors: every operation of
//  Fuaran.Compute.VectorAlgebra over authored inputs, its answer computed by
//  calling the package, rendered through the substrate's one corpus writer
//  (`CorpusFile`) into `conformance/laws/vector-algebra-laws.json`
//  (docs/decisions/D1000009.1.md).
//
//  Every refusal appears by name, and every range boundary with a vector on
//  each side: a unit vector of a vector near the largest double and of the
//  least subnormal, a product that overflows on finite operands and one whose
//  true value overflows, determinants and inverses of matrices scaled to
//  either end of the range, an inverse at the top of the range and one beyond
//  it, and projection entries at the least normal double and below it.
//  Every float is its IEEE-754 binary64 bit pattern.
//
//  Fable-clean: the node leg (LinearAlgebraNode/) compiles this file and
//  renders the same document under JavaScript, and the suite holds the two
//  renderings and the committed file equal. `cost` is the measurement the
//  struct-record choice rests on (D1000009.1 item 9), on both hosts.
// ============================================================================

open System
open Fuaran.Core
open Fuaran.Compute.Elementary
open Fuaran.Compute.VectorAlgebra

module VectorAlgebraVectors =

    /// The file this family is written to under `laws/`.
    let fileName = "vector-algebra-laws.json"

    /// One authored case: an operation, its input, and the run that answers it.
    type Case =
        { Id: string
          Op: string
          Input: (string * CorpusCell) list
          Run: unit -> CorpusCell }

    let private hex (x: float) : CorpusCell =
        CorpusFile.str (ElementaryVectors.hex x)

    let private floats (xs: float[]) : CorpusCell =
        CorpusCell.List(xs |> Array.toList |> List.map hex)

    let private v2c (v: Vec2) = floats [| v.X; v.Y |]
    let private v3c (v: Vec3) = floats [| v.X; v.Y; v.Z |]
    let private v4c (v: Vec4) = floats [| v.X; v.Y; v.Z; v.W |]
    let private qc (q: Quaternion) = floats [| q.W; q.X; q.Y; q.Z |]
    let private m2c (m: Mat2) = floats (Mat2.toArray m)
    let private m3c (m: Mat3) = floats (Mat3.toArray m)
    let private m4c (m: Mat4) = floats (Mat4.toArray m)

    let private ok (fields: (string * CorpusCell) list) : CorpusCell =
        CorpusCell.Row(("verdict", CorpusFile.str "ok") :: fields)

    let private refusal (e: VectorError) : CorpusCell =
        let named (n: string) = "error", CorpusFile.str n

        let fields =
            match e with
            | VectorError.NotFinite i -> [ named "NotFinite"; "index", CorpusFile.num i ]
            | VectorError.ZeroVector -> [ named "ZeroVector" ]
            | VectorError.ZeroQuaternion -> [ named "ZeroQuaternion" ]
            | VectorError.Singular -> [ named "Singular" ]
            | VectorError.InverseOverflow(r, c) ->
                [ named "InverseOverflow"; "row", CorpusFile.num r; "column", CorpusFile.num c ]
            | VectorError.WrongLength(expected, actual) ->
                [ named "WrongLength"
                  "expected", CorpusFile.num expected
                  "actual", CorpusFile.num actual ]
            | VectorError.NotFiniteParameter p -> [ named "NotFiniteParameter"; "parameter", CorpusFile.str p ]
            | VectorError.InvalidParameter p -> [ named "InvalidParameter"; "parameter", CorpusFile.str p ]
            | VectorError.NotARotation(measure, value) ->
                [ named "NotARotation"; "measure", CorpusFile.str measure; "value", hex value ]
            | VectorError.NoAxis -> [ named "NoAxis" ]
            | VectorError.DegenerateView -> [ named "DegenerateView" ]
            | VectorError.DegenerateVolume -> [ named "DegenerateVolume" ]
            | VectorError.EntryOutOfRange(r, c) ->
                [ named "EntryOutOfRange"; "row", CorpusFile.num r; "column", CorpusFile.num c ]
            | VectorError.PointAtInfinity -> [ named "PointAtInfinity" ]
            | VectorError.PointOutOfRange i -> [ named "PointOutOfRange"; "index", CorpusFile.num i ]

        CorpusCell.Row(("verdict", CorpusFile.str "refused") :: fields)

    let private answer (cell: 'a -> CorpusCell) (r: Result<'a, VectorError>) : CorpusCell =
        match r with
        | Ok v -> ok [ "answer", cell v ]
        | Error e -> refusal e

    let private value (x: float) : CorpusCell = ok [ "answer", hex x ]

    // ---- inputs ---------------------------------------------------------------------------------------

    let private v2 x y : Vec2 = { X = x; Y = y }
    let private v3 x y z : Vec3 = { X = x; Y = y; Z = z }
    let private v4 x y z w : Vec4 = { X = x; Y = y; Z = z; W = w }
    let private q w x y z : Quaternion = { W = w; X = x; Y = y; Z = z }

    let private sure (r: Result<'a, VectorError>) : 'a =
        match r with
        | Ok v -> v
        | Error e -> failwithf "a vector's own input was refused: %A" e

    let private m2 (a: float[]) = Mat2.ofArray a |> sure
    let private m3 (a: float[]) = Mat3.ofArray a |> sure
    let private m4 (a: float[]) = Mat4.ofArray a |> sure

    let private nan = Double.NaN
    let private inf = Double.PositiveInfinity
    let private largest = Double.MaxValue
    let private leastNormal = 2.2250738585072014e-308
    let private leastSubnormal = 4.9406564584124654e-324

    /// `2ᵏ`, exactly, for `k` from −1074 to 1023.
    let private pow2 (k: int) : float =
        if k >= -1022 then
            Math.Pow(2.0, float k)
        else
            Math.Pow(2.0, float (k + 60)) * Math.Pow(2.0, -60.0)

    let private general3 = m3 [| 2.0; -1.0; 0.5; 1.0; 3.0; -2.0; 0.25; 1.0; 4.0 |]

    let private general4 =
        m4
            [| 4.0
               1.0
               -2.0
               0.5
               1.0
               5.0
               0.25
               -1.0
               -0.5
               2.0
               6.0
               1.5
               1.0
               -1.0
               0.75
               3.0 |]

    let private scaledColumns (k: int list) (m: Mat4) : Mat4 =
        let a = Mat4.toArray m
        m4 (a |> Array.mapi (fun i x -> x * pow2 k[i / 4]))

    let private qa = q 0.5 0.5 -0.5 0.5
    let private qb = q 0.8 0.0 0.6 0.0
    let private qr = sure (Quaternion.ofAxisAngle (v3 1.0 2.0 2.0) 0.9)
    let private perspective = sure (Transform3.perspective 1.0 1.5 0.1 100.0)

    // ---- the cases ------------------------------------------------------------------------------------

    let private case (id: string) (op: string) (input: (string * CorpusCell) list) (run: unit -> CorpusCell) : Case =
        { Id = id
          Op = op
          Input = input
          Run = run }

    // Two products beyond the largest double, `2¹⁰²⁵` and `3 · 2¹⁰²³`, each exact; their difference, `2¹⁰²³`, is
    // in range and answered.
    let private crossA = v3 0.0 (pow2 600) (3.0 * pow2 600)
    let private crossB = v3 0.0 (pow2 423) (pow2 425)
    let private productA = m2 [| pow2 600; 0.0; -3.0 * pow2 600; 1.0 |]
    let private productB = m2 [| pow2 425; pow2 423; 0.0; 1.0 |]
    let private quaternionA = q (pow2 600) (3.0 * pow2 600) 0.0 0.0
    let private quaternionB = q (pow2 425) (pow2 423) 0.0 0.0

    let private vectorCases: Case list =
        [ case "vec2-add" "Vec2.add" [ "a", v2c (v2 1.5 -2.0); "b", v2c (v2 0.25 4.0) ] (fun () ->
              ok [ "answer", v2c (Vec2.add (v2 1.5 -2.0) (v2 0.25 4.0)) ])
          case "vec2-sub" "Vec2.sub" [ "a", v2c (v2 1.5 -2.0); "b", v2c (v2 0.25 4.0) ] (fun () ->
              ok [ "answer", v2c (Vec2.sub (v2 1.5 -2.0) (v2 0.25 4.0)) ])
          case "vec2-scale" "Vec2.scale" [ "s", hex 3.0; "v", v2c (v2 0.1 -0.2) ] (fun () ->
              ok [ "answer", v2c (Vec2.scale 3.0 (v2 0.1 -0.2)) ])
          case "vec2-negate-zero" "Vec2.negate" [ "v", v2c (v2 0.0 -1.0) ] (fun () ->
              ok [ "answer", v2c (Vec2.negate (v2 0.0 -1.0)) ])
          case "vec2-dot" "Vec2.dot" [ "a", v2c (v2 0.1 0.2); "b", v2c (v2 0.3 0.4) ] (fun () ->
              value (Vec2.dot (v2 0.1 0.2) (v2 0.3 0.4)))
          case "vec2-norm-3-4" "Vec2.norm" [ "v", v2c (v2 3.0 4.0) ] (fun () -> value (Vec2.norm (v2 3.0 4.0)))
          case "vec2-normalise" "Vec2.normalise" [ "v", v2c (v2 3.0 -4.0) ] (fun () ->
              answer v2c (Vec2.normalise (v2 3.0 -4.0)))
          case "vec3-add" "Vec3.add" [ "a", v3c (v3 0.1 0.2 0.3); "b", v3c (v3 0.7 0.8 0.9) ] (fun () ->
              ok [ "answer", v3c (Vec3.add (v3 0.1 0.2 0.3) (v3 0.7 0.8 0.9)) ])
          case
              "vec3-add-overflows"
              "Vec3.add"
              [ "a", v3c (v3 largest 0.0 0.0); "b", v3c (v3 largest 0.0 0.0) ]
              (fun () -> ok [ "answer", v3c (Vec3.add (v3 largest 0.0 0.0) (v3 largest 0.0 0.0)) ])
          case "vec3-sub" "Vec3.sub" [ "a", v3c (v3 0.1 0.2 0.3); "b", v3c (v3 0.7 0.8 0.9) ] (fun () ->
              ok [ "answer", v3c (Vec3.sub (v3 0.1 0.2 0.3) (v3 0.7 0.8 0.9)) ])
          case "vec3-scale" "Vec3.scale" [ "s", hex -0.5; "v", v3c (v3 1.0 2.0 3.0) ] (fun () ->
              ok [ "answer", v3c (Vec3.scale -0.5 (v3 1.0 2.0 3.0)) ])
          case "vec3-negate" "Vec3.negate" [ "v", v3c (v3 1.0 0.0 -2.0) ] (fun () ->
              ok [ "answer", v3c (Vec3.negate (v3 1.0 0.0 -2.0)) ])
          case "vec3-dot" "Vec3.dot" [ "a", v3c (v3 0.1 0.2 0.3); "b", v3c (v3 0.4 0.5 0.6) ] (fun () ->
              value (Vec3.dot (v3 0.1 0.2 0.3) (v3 0.4 0.5 0.6)))
          case
              "vec3-dot-product-overflows"
              "Vec3.dot"
              [ "a", v3c (v3 1e200 1e200 0.0); "b", v3c (v3 1e150 -1e150 0.0) ]
              (fun () -> value (Vec3.dot (v3 1e200 1e200 0.0) (v3 1e150 -1e150 0.0)))
          case
              "vec3-dot-in-range-over-huge-products"
              "Vec3.dot"
              [ "a", v3c (v3 1e200 1e200 1.0); "b", v3c (v3 1e120 -1e120 1.0) ]
              (fun () -> value (Vec3.dot (v3 1e200 1e200 1.0) (v3 1e120 -1e120 1.0)))
          case
              "vec3-dot-true-sum-overflows"
              "Vec3.dot"
              [ "a", v3c (v3 1e200 1e200 0.0); "b", v3c (v3 1e150 1e150 0.0) ]
              (fun () -> value (Vec3.dot (v3 1e200 1e200 0.0) (v3 1e150 1e150 0.0)))
          case
              "vec3-cross-right-handed"
              "Vec3.cross"
              [ "a", v3c (v3 1.0 0.0 0.0); "b", v3c (v3 0.0 1.0 0.0) ]
              (fun () -> ok [ "answer", v3c (Vec3.cross (v3 1.0 0.0 0.0) (v3 0.0 1.0 0.0)) ])
          case "vec3-cross" "Vec3.cross" [ "a", v3c (v3 0.1 0.2 0.3); "b", v3c (v3 -0.4 0.5 0.6) ] (fun () ->
              ok [ "answer", v3c (Vec3.cross (v3 0.1 0.2 0.3) (v3 -0.4 0.5 0.6)) ])
          case
              "vec3-cross-products-overflow"
              "Vec3.cross"
              [ "a", v3c (v3 1e200 2e200 3e200); "b", v3c (v3 1e120 -1e120 2e120) ]
              (fun () -> ok [ "answer", v3c (Vec3.cross (v3 1e200 2e200 3e200) (v3 1e120 -1e120 2e120)) ])
          case "vec3-cross-in-range-over-huge-products" "Vec3.cross" [ "a", v3c crossA; "b", v3c crossB ] (fun () ->
              ok [ "answer", v3c (Vec3.cross crossA crossB) ])
          case "vec3-norm" "Vec3.norm" [ "v", v3c (v3 1.0 2.0 2.0) ] (fun () -> value (Vec3.norm (v3 1.0 2.0 2.0)))
          case "vec3-norm-near-the-largest" "Vec3.norm" [ "v", v3c (v3 1e308 1e308 0.0) ] (fun () ->
              value (Vec3.norm (v3 1e308 1e308 0.0)))
          case "vec3-norm-beyond-the-largest" "Vec3.norm" [ "v", v3c (v3 largest largest largest) ] (fun () ->
              value (Vec3.norm (v3 largest largest largest)))
          case "vec3-norm-subnormal" "Vec3.norm" [ "v", v3c (v3 1e-320 -1e-320 0.0) ] (fun () ->
              value (Vec3.norm (v3 1e-320 -1e-320 0.0)))
          case "vec3-norm-zero" "Vec3.norm" [ "v", v3c (v3 0.0 -0.0 0.0) ] (fun () ->
              value (Vec3.norm (v3 0.0 -0.0 0.0)))
          case "vec3-norm-infinite" "Vec3.norm" [ "v", v3c (v3 1.0 -inf 2.0) ] (fun () ->
              value (Vec3.norm (v3 1.0 -inf 2.0)))
          case "vec3-norm-nan" "Vec3.norm" [ "v", v3c (v3 1.0 inf nan) ] (fun () -> value (Vec3.norm (v3 1.0 inf nan)))
          case "vec3-normalise" "Vec3.normalise" [ "v", v3c (v3 1.0 2.0 3.0) ] (fun () ->
              answer v3c (Vec3.normalise (v3 1.0 2.0 3.0)))
          case "vec3-normalise-near-the-largest" "Vec3.normalise" [ "v", v3c (v3 largest largest -largest) ] (fun () ->
              answer v3c (Vec3.normalise (v3 largest largest -largest)))
          case "vec3-normalise-least-subnormal" "Vec3.normalise" [ "v", v3c (v3 0.0 leastSubnormal 0.0) ] (fun () ->
              answer v3c (Vec3.normalise (v3 0.0 leastSubnormal 0.0)))
          case "vec3-normalise-subnormals" "Vec3.normalise" [ "v", v3c (v3 3e-322 -4e-322 0.0) ] (fun () ->
              answer v3c (Vec3.normalise (v3 3e-322 -4e-322 0.0)))
          case "vec3-normalise-refuses-zero" "Vec3.normalise" [ "v", v3c (v3 0.0 -0.0 0.0) ] (fun () ->
              answer v3c (Vec3.normalise (v3 0.0 -0.0 0.0)))
          case "vec3-normalise-refuses-nan" "Vec3.normalise" [ "v", v3c (v3 1.0 nan 0.0) ] (fun () ->
              answer v3c (Vec3.normalise (v3 1.0 nan 0.0)))
          case "vec3-normalise-refuses-infinity" "Vec3.normalise" [ "v", v3c (v3 1.0 0.0 inf) ] (fun () ->
              answer v3c (Vec3.normalise (v3 1.0 0.0 inf)))
          case "vec4-add" "Vec4.add" [ "a", v4c (v4 1.0 2.0 3.0 4.0); "b", v4c (v4 0.5 0.25 0.125 0.0625) ] (fun () ->
              ok [ "answer", v4c (Vec4.add (v4 1.0 2.0 3.0 4.0) (v4 0.5 0.25 0.125 0.0625)) ])
          case "vec4-sub" "Vec4.sub" [ "a", v4c (v4 1.0 2.0 3.0 4.0); "b", v4c (v4 0.5 0.25 0.125 0.0625) ] (fun () ->
              ok [ "answer", v4c (Vec4.sub (v4 1.0 2.0 3.0 4.0) (v4 0.5 0.25 0.125 0.0625)) ])
          case "vec4-scale" "Vec4.scale" [ "s", hex 1e-300; "v", v4c (v4 1e-10 1.0 -1.0 1e10) ] (fun () ->
              ok [ "answer", v4c (Vec4.scale 1e-300 (v4 1e-10 1.0 -1.0 1e10)) ])
          case "vec4-negate" "Vec4.negate" [ "v", v4c (v4 1.0 -0.0 inf nan) ] (fun () ->
              ok [ "answer", v4c (Vec4.negate (v4 1.0 -0.0 inf nan)) ])
          case "vec4-dot" "Vec4.dot" [ "a", v4c (v4 0.1 0.2 0.3 0.4); "b", v4c (v4 0.5 0.6 0.7 0.8) ] (fun () ->
              value (Vec4.dot (v4 0.1 0.2 0.3 0.4) (v4 0.5 0.6 0.7 0.8)))
          case
              "vec4-dot-subnormal-products"
              "Vec4.dot"
              [ "a", v4c (v4 1e-160 1e-160 0.0 0.0); "b", v4c (v4 1e-160 1e-160 0.0 0.0) ]
              (fun () -> value (Vec4.dot (v4 1e-160 1e-160 0.0 0.0) (v4 1e-160 1e-160 0.0 0.0)))
          case "vec4-norm" "Vec4.norm" [ "v", v4c (v4 1.0 1.0 1.0 1.0) ] (fun () ->
              value (Vec4.norm (v4 1.0 1.0 1.0 1.0)))
          case "vec4-normalise" "Vec4.normalise" [ "v", v4c (v4 1.0 -1.0 1.0 -1.0) ] (fun () ->
              answer v4c (Vec4.normalise (v4 1.0 -1.0 1.0 -1.0))) ]

    let private matrixCases: Case list =
        let a2 = m2 [| 4.0; 2.0; 7.0; 6.0 |]
        let b2 = m2 [| 0.5; -1.0; 0.25; 2.0 |]
        let huge = scaledColumns [ 1000; 1000; 1000; 1000 ] general4
        let tiny = scaledColumns [ -1000; -1000; -1000; -1000 ] general4
        let mixed = scaledColumns [ 900; -900; 600; -600 ] general4

        [ case "mat2-identity" "Mat2.identity" [] (fun () -> ok [ "answer", m2c Mat2.identity ])
          case "mat2-of-array" "Mat2.ofArray" [ "entries", floats [| 1.0; 2.0; 3.0; 4.0 |] ] (fun () ->
              answer m2c (Mat2.ofArray [| 1.0; 2.0; 3.0; 4.0 |]))
          case
              "mat2-of-array-refuses-a-wrong-length"
              "Mat2.ofArray"
              [ "entries", floats [| 1.0; 2.0; 3.0 |] ]
              (fun () -> answer m2c (Mat2.ofArray [| 1.0; 2.0; 3.0 |]))
          case "mat2-to-array" "Mat2.toArray" [ "m", m2c a2 ] (fun () -> ok [ "answer", floats (Mat2.toArray a2) ])
          case "mat2-add" "Mat2.add" [ "a", m2c a2; "b", m2c b2 ] (fun () -> ok [ "answer", m2c (Mat2.add a2 b2) ])
          case "mat2-sub" "Mat2.sub" [ "a", m2c a2; "b", m2c b2 ] (fun () -> ok [ "answer", m2c (Mat2.sub a2 b2) ])
          case "mat2-scale" "Mat2.scale" [ "s", hex 0.1; "m", m2c a2 ] (fun () ->
              ok [ "answer", m2c (Mat2.scale 0.1 a2) ])
          case "mat2-transpose" "Mat2.transpose" [ "m", m2c a2 ] (fun () -> ok [ "answer", m2c (Mat2.transpose a2) ])
          case "mat2-multiply" "Mat2.multiply" [ "a", m2c a2; "b", m2c b2 ] (fun () ->
              ok [ "answer", m2c (Mat2.multiply a2 b2) ])
          case
              "mat2-multiply-in-range-over-huge-products"
              "Mat2.multiply"
              [ "a", m2c productA; "b", m2c productB ]
              (fun () -> ok [ "answer", m2c (Mat2.multiply productA productB) ])
          case "mat2-apply" "Mat2.apply" [ "m", m2c a2; "v", v2c (v2 1.0 -1.0) ] (fun () ->
              ok [ "answer", v2c (Mat2.apply a2 (v2 1.0 -1.0)) ])
          case "mat2-determinant" "Mat2.determinant" [ "m", m2c a2 ] (fun () -> value (Mat2.determinant a2))
          case "mat2-inverse" "Mat2.inverse" [ "m", m2c a2 ] (fun () -> answer m2c (Mat2.inverse a2))
          case "mat2-inverse-refuses-singular" "Mat2.inverse" [ "m", m2c (m2 [| 1.0; 2.0; 2.0; 4.0 |]) ] (fun () ->
              answer m2c (Mat2.inverse (m2 [| 1.0; 2.0; 2.0; 4.0 |])))
          case "mat2-inverse-refuses-nan" "Mat2.inverse" [ "m", m2c (m2 [| 1.0; 0.0; nan; 1.0 |]) ] (fun () ->
              answer m2c (Mat2.inverse (m2 [| 1.0; 0.0; nan; 1.0 |])))
          case "mat3-identity" "Mat3.identity" [] (fun () -> ok [ "answer", m3c Mat3.identity ])
          case "mat3-of-array" "Mat3.ofArray" [ "entries", m3c general3 ] (fun () ->
              answer m3c (Mat3.ofArray (Mat3.toArray general3)))
          case "mat3-of-array-refuses-a-wrong-length" "Mat3.ofArray" [ "entries", floats [||] ] (fun () ->
              answer m3c (Mat3.ofArray [||]))
          case "mat3-to-array" "Mat3.toArray" [ "m", m3c general3 ] (fun () ->
              ok [ "answer", floats (Mat3.toArray general3) ])
          case "mat3-add" "Mat3.add" [ "a", m3c general3; "b", m3c Mat3.identity ] (fun () ->
              ok [ "answer", m3c (Mat3.add general3 Mat3.identity) ])
          case "mat3-sub" "Mat3.sub" [ "a", m3c general3; "b", m3c Mat3.identity ] (fun () ->
              ok [ "answer", m3c (Mat3.sub general3 Mat3.identity) ])
          case "mat3-scale" "Mat3.scale" [ "s", hex -3.0; "m", m3c general3 ] (fun () ->
              ok [ "answer", m3c (Mat3.scale -3.0 general3) ])
          case "mat3-transpose" "Mat3.transpose" [ "m", m3c general3 ] (fun () ->
              ok [ "answer", m3c (Mat3.transpose general3) ])
          case "mat3-multiply" "Mat3.multiply" [ "a", m3c general3; "b", m3c (Mat3.transpose general3) ] (fun () ->
              ok [ "answer", m3c (Mat3.multiply general3 (Mat3.transpose general3)) ])
          case "mat3-apply" "Mat3.apply" [ "m", m3c general3; "v", v3c (v3 0.1 0.2 0.3) ] (fun () ->
              ok [ "answer", v3c (Mat3.apply general3 (v3 0.1 0.2 0.3)) ])
          case
              "mat3-apply-products-overflow"
              "Mat3.apply"
              [ "m", m3c (Mat3.scale 1e200 general3); "v", v3c (v3 1e120 -1e120 0.5) ]
              (fun () -> ok [ "answer", v3c (Mat3.apply (Mat3.scale 1e200 general3) (v3 1e120 -1e120 0.5)) ])
          case "mat3-determinant" "Mat3.determinant" [ "m", m3c general3 ] (fun () -> value (Mat3.determinant general3))
          case "mat3-inverse" "Mat3.inverse" [ "m", m3c general3 ] (fun () -> answer m3c (Mat3.inverse general3))
          case
              "mat3-inverse-refuses-singular"
              "Mat3.inverse"
              [ "m", m3c (m3 [| 1.0; 2.0; 3.0; 4.0; 5.0; 6.0; 7.0; 8.0; 9.0 |]) ]
              (fun () -> answer m3c (Mat3.inverse (m3 [| 1.0; 2.0; 3.0; 4.0; 5.0; 6.0; 7.0; 8.0; 9.0 |])))
          case "mat4-identity" "Mat4.identity" [] (fun () -> ok [ "answer", m4c Mat4.identity ])
          case "mat4-of-array" "Mat4.ofArray" [ "entries", m4c general4 ] (fun () ->
              answer m4c (Mat4.ofArray (Mat4.toArray general4)))
          case "mat4-of-array-refuses-a-wrong-length" "Mat4.ofArray" [ "entries", m3c general3 ] (fun () ->
              answer m4c (Mat4.ofArray (Mat3.toArray general3)))
          case "mat4-to-array" "Mat4.toArray" [ "m", m4c general4 ] (fun () ->
              ok [ "answer", floats (Mat4.toArray general4) ])
          case "mat4-add" "Mat4.add" [ "a", m4c general4; "b", m4c Mat4.identity ] (fun () ->
              ok [ "answer", m4c (Mat4.add general4 Mat4.identity) ])
          case "mat4-sub" "Mat4.sub" [ "a", m4c general4; "b", m4c Mat4.identity ] (fun () ->
              ok [ "answer", m4c (Mat4.sub general4 Mat4.identity) ])
          case "mat4-scale" "Mat4.scale" [ "s", hex 0.3; "m", m4c general4 ] (fun () ->
              ok [ "answer", m4c (Mat4.scale 0.3 general4) ])
          case "mat4-transpose" "Mat4.transpose" [ "m", m4c general4 ] (fun () ->
              ok [ "answer", m4c (Mat4.transpose general4) ])
          case "mat4-multiply" "Mat4.multiply" [ "a", m4c general4; "b", m4c perspective ] (fun () ->
              ok [ "answer", m4c (Mat4.multiply general4 perspective) ])
          case
              "mat4-multiply-products-overflow"
              "Mat4.multiply"
              [ "a", m4c (Mat4.scale 1e200 general4)
                "b", m4c (Mat4.scale 1e120 Mat4.identity) ]
              (fun () ->
                  ok [ "answer", m4c (Mat4.multiply (Mat4.scale 1e200 general4) (Mat4.scale 1e120 Mat4.identity)) ])
          case "mat4-apply" "Mat4.apply" [ "m", m4c general4; "v", v4c (v4 1.0 2.0 3.0 1.0) ] (fun () ->
              ok [ "answer", v4c (Mat4.apply general4 (v4 1.0 2.0 3.0 1.0)) ])
          case "mat4-determinant" "Mat4.determinant" [ "m", m4c general4 ] (fun () -> value (Mat4.determinant general4))
          case "mat4-determinant-columns-near-the-largest" "Mat4.determinant" [ "m", m4c huge ] (fun () ->
              value (Mat4.determinant huge))
          case "mat4-determinant-columns-near-the-least" "Mat4.determinant" [ "m", m4c tiny ] (fun () ->
              value (Mat4.determinant tiny))
          case
              "mat4-determinant-in-range-over-huge-products"
              "Mat4.determinant"
              [ "m", m4c (scaledColumns [ 700; 700; -700; -700 ] general4) ]
              (fun () -> value (Mat4.determinant (scaledColumns [ 700; 700; -700; -700 ] general4)))
          case "mat4-determinant-columns-at-both-ends" "Mat4.determinant" [ "m", m4c mixed ] (fun () ->
              value (Mat4.determinant mixed))
          case "mat4-determinant-nan" "Mat4.determinant" [ "m", m4c (Mat4.scale nan general4) ] (fun () ->
              value (Mat4.determinant (Mat4.scale nan general4)))
          case "mat4-inverse" "Mat4.inverse" [ "m", m4c general4 ] (fun () -> answer m4c (Mat4.inverse general4))
          case "mat4-inverse-columns-at-both-ends" "Mat4.inverse" [ "m", m4c mixed ] (fun () ->
              answer m4c (Mat4.inverse mixed))
          case
              "mat4-inverse-at-the-top-of-the-range"
              "Mat4.inverse"
              [ "m", m4c (scaledColumns [ 0; 0; -1020; 0 ] Mat4.identity) ]
              (fun () -> answer m4c (Mat4.inverse (scaledColumns [ 0; 0; -1020; 0 ] Mat4.identity)))
          case
              "mat4-inverse-refuses-beyond-the-range"
              "Mat4.inverse"
              [ "m", m4c (scaledColumns [ 0; 0; -1060; 0 ] Mat4.identity) ]
              (fun () -> answer m4c (Mat4.inverse (scaledColumns [ 0; 0; -1060; 0 ] Mat4.identity)))
          case "mat4-inverse-of-a-perspective" "Mat4.inverse" [ "m", m4c perspective ] (fun () ->
              answer m4c (Mat4.inverse perspective))
          case "mat4-inverse-refuses-singular" "Mat4.inverse" [ "m", m4c (Mat4.scale 0.0 general4) ] (fun () ->
              answer m4c (Mat4.inverse (Mat4.scale 0.0 general4)))
          case "mat4-inverse-refuses-infinity" "Mat4.inverse" [ "m", m4c { Mat4.identity with M32 = inf } ] (fun () ->
              answer m4c (Mat4.inverse { Mat4.identity with M32 = inf })) ]

    let private quaternionCases: Case list =
        let rotation = Quaternion.toMatrix qr
        let halfTurn = Quaternion.toMatrix (q 0.0 0.0 -0.6 0.8)

        [ case "quaternion-identity" "Quaternion.identity" [] (fun () -> ok [ "answer", qc Quaternion.identity ])
          case "quaternion-multiply" "Quaternion.multiply" [ "a", qc qa; "b", qc qb ] (fun () ->
              ok [ "answer", qc (Quaternion.multiply qa qb) ])
          case
              "quaternion-multiply-i-j"
              "Quaternion.multiply"
              [ "a", qc (q 0.0 1.0 0.0 0.0); "b", qc (q 0.0 0.0 1.0 0.0) ]
              (fun () -> ok [ "answer", qc (Quaternion.multiply (q 0.0 1.0 0.0 0.0) (q 0.0 0.0 1.0 0.0)) ])
          case
              "quaternion-multiply-zero-signs"
              "Quaternion.multiply"
              [ "a", qc (q -0.0 0.0 -0.0 0.0); "b", qc (q 0.0 -0.0 0.0 -0.0) ]
              (fun () -> ok [ "answer", qc (Quaternion.multiply (q -0.0 0.0 -0.0 0.0) (q 0.0 -0.0 0.0 -0.0)) ])
          case
              "quaternion-multiply-products-overflow"
              "Quaternion.multiply"
              [ "a", qc (q 1e200 -1e200 3e199 0.0); "b", qc (q 1e120 1e120 -2e120 0.0) ]
              (fun () ->
                  ok [ "answer", qc (Quaternion.multiply (q 1e200 -1e200 3e199 0.0) (q 1e120 1e120 -2e120 0.0)) ])
          case
              "quaternion-multiply-in-range-over-huge-products"
              "Quaternion.multiply"
              [ "a", qc quaternionA; "b", qc quaternionB ]
              (fun () -> ok [ "answer", qc (Quaternion.multiply quaternionA quaternionB) ])
          case "quaternion-conjugate" "Quaternion.conjugate" [ "q", qc qa ] (fun () ->
              ok [ "answer", qc (Quaternion.conjugate qa) ])
          case "quaternion-norm" "Quaternion.norm" [ "q", qc (q 1.0 2.0 2.0 4.0) ] (fun () ->
              value (Quaternion.norm (q 1.0 2.0 2.0 4.0)))
          case "quaternion-normalise" "Quaternion.normalise" [ "q", qc (q 1.0 2.0 2.0 4.0) ] (fun () ->
              answer qc (Quaternion.normalise (q 1.0 2.0 2.0 4.0)))
          case "quaternion-normalise-refuses-zero" "Quaternion.normalise" [ "q", qc (q 0.0 0.0 0.0 0.0) ] (fun () ->
              answer qc (Quaternion.normalise (q 0.0 0.0 0.0 0.0)))
          case "quaternion-normalise-refuses-nan" "Quaternion.normalise" [ "q", qc (q 0.0 0.0 0.0 nan) ] (fun () ->
              answer qc (Quaternion.normalise (q 0.0 0.0 0.0 nan)))
          case "quaternion-rotate" "Quaternion.rotate" [ "q", qc qr; "v", v3c (v3 1.0 0.0 0.0) ] (fun () ->
              ok [ "answer", v3c (Quaternion.rotate qr (v3 1.0 0.0 0.0)) ])
          case
              "quaternion-rotate-quarter-turn"
              "Quaternion.rotate"
              [ "q", qc (sure (Quaternion.ofAxisAngle (v3 0.0 0.0 1.0) (Math.PI / 2.0)))
                "v", v3c (v3 1.0 0.0 0.0) ]
              (fun () ->
                  ok
                      [ "answer",
                        v3c (
                            Quaternion.rotate
                                (sure (Quaternion.ofAxisAngle (v3 0.0 0.0 1.0) (Math.PI / 2.0)))
                                (v3 1.0 0.0 0.0)
                        ) ])
          case "quaternion-to-matrix" "Quaternion.toMatrix" [ "q", qc qr ] (fun () ->
              ok [ "answer", m3c (Quaternion.toMatrix qr) ])
          case "quaternion-to-matrix-not-a-unit" "Quaternion.toMatrix" [ "q", qc (q 2.0 0.0 0.0 0.0) ] (fun () ->
              ok [ "answer", m3c (Quaternion.toMatrix (q 2.0 0.0 0.0 0.0)) ])
          case "quaternion-of-matrix" "Quaternion.ofMatrix" [ "tolerance", hex 1e-12; "m", m3c rotation ] (fun () ->
              answer qc (Quaternion.ofMatrix 1e-12 rotation))
          case
              "quaternion-of-matrix-half-turn"
              "Quaternion.ofMatrix"
              [ "tolerance", hex 1e-12; "m", m3c halfTurn ]
              (fun () -> answer qc (Quaternion.ofMatrix 1e-12 halfTurn))
          case
              "quaternion-of-matrix-refuses-a-reflection"
              "Quaternion.ofMatrix"
              [ "tolerance", hex 1e-12; "m", m3c (Mat3.scale -1.0 Mat3.identity) ]
              (fun () -> answer qc (Quaternion.ofMatrix 1e-12 (Mat3.scale -1.0 Mat3.identity)))
          case
              "quaternion-of-matrix-refuses-a-scale"
              "Quaternion.ofMatrix"
              [ "tolerance", hex 1e-12; "m", m3c general3 ]
              (fun () -> answer qc (Quaternion.ofMatrix 1e-12 general3))
          case
              "quaternion-of-matrix-refuses-a-negative-tolerance"
              "Quaternion.ofMatrix"
              [ "tolerance", hex -1e-12; "m", m3c rotation ]
              (fun () -> answer qc (Quaternion.ofMatrix -1e-12 rotation))
          case
              "quaternion-of-matrix-refuses-an-infinite-tolerance"
              "Quaternion.ofMatrix"
              [ "tolerance", hex inf; "m", m3c rotation ]
              (fun () -> answer qc (Quaternion.ofMatrix inf rotation))
          case
              "quaternion-of-matrix-refuses-nan"
              "Quaternion.ofMatrix"
              [ "tolerance", hex 1e-12; "m", m3c { rotation with M12 = nan } ]
              (fun () -> answer qc (Quaternion.ofMatrix 1e-12 { rotation with M12 = nan }))
          case
              "quaternion-of-axis-angle"
              "Quaternion.ofAxisAngle"
              [ "axis", v3c (v3 1.0 2.0 2.0); "angle", hex 0.9 ]
              (fun () -> answer qc (Quaternion.ofAxisAngle (v3 1.0 2.0 2.0) 0.9))
          case
              "quaternion-of-axis-angle-huge-axis"
              "Quaternion.ofAxisAngle"
              [ "axis", v3c (v3 largest largest largest); "angle", hex -2.0 ]
              (fun () -> answer qc (Quaternion.ofAxisAngle (v3 largest largest largest) -2.0))
          case
              "quaternion-of-axis-angle-refuses-a-zero-axis"
              "Quaternion.ofAxisAngle"
              [ "axis", v3c (v3 0.0 0.0 0.0); "angle", hex 1.0 ]
              (fun () -> answer qc (Quaternion.ofAxisAngle (v3 0.0 0.0 0.0) 1.0))
          case
              "quaternion-of-axis-angle-refuses-a-nan-angle"
              "Quaternion.ofAxisAngle"
              [ "axis", v3c (v3 0.0 0.0 1.0); "angle", hex nan ]
              (fun () -> answer qc (Quaternion.ofAxisAngle (v3 0.0 0.0 1.0) nan))
          case "quaternion-to-axis-angle" "Quaternion.toAxisAngle" [ "q", qc qr ] (fun () ->
              answer (fun (a, t) -> CorpusCell.Row [ "axis", v3c a; "angle", hex t ]) (Quaternion.toAxisAngle qr))
          case
              "quaternion-to-axis-angle-the-long-way"
              "Quaternion.toAxisAngle"
              [ "q", qc (q -0.5 0.5 0.5 0.5) ]
              (fun () ->
                  answer
                      (fun (a, t) -> CorpusCell.Row [ "axis", v3c a; "angle", hex t ])
                      (Quaternion.toAxisAngle (q -0.5 0.5 0.5 0.5)))
          case
              "quaternion-to-axis-angle-refuses-the-identity"
              "Quaternion.toAxisAngle"
              [ "q", qc Quaternion.identity ]
              (fun () ->
                  answer
                      (fun (a, t) -> CorpusCell.Row [ "axis", v3c a; "angle", hex t ])
                      (Quaternion.toAxisAngle Quaternion.identity))
          case
              "quaternion-to-axis-angle-refuses-nan"
              "Quaternion.toAxisAngle"
              [ "q", qc (q nan 0.0 0.0 1.0) ]
              (fun () ->
                  answer
                      (fun (a, t) -> CorpusCell.Row [ "axis", v3c a; "angle", hex t ])
                      (Quaternion.toAxisAngle (q nan 0.0 0.0 1.0)))
          case "quaternion-slerp-midway" "Quaternion.slerp" [ "t", hex 0.5; "a", qc qa; "b", qc qb ] (fun () ->
              answer qc (Quaternion.slerp 0.5 qa qb))
          case "quaternion-slerp-at-zero" "Quaternion.slerp" [ "t", hex 0.0; "a", qc qa; "b", qc qb ] (fun () ->
              answer qc (Quaternion.slerp 0.0 qa qb))
          case "quaternion-slerp-at-one" "Quaternion.slerp" [ "t", hex 1.0; "a", qc qa; "b", qc qb ] (fun () ->
              answer qc (Quaternion.slerp 1.0 qa qb))
          case
              "quaternion-slerp-the-shorter-arc"
              "Quaternion.slerp"
              [ "t", hex 0.25; "a", qc qa; "b", qc (Quaternion.conjugate qa) ]
              (fun () -> answer qc (Quaternion.slerp 0.25 qa (Quaternion.conjugate qa)))
          case "quaternion-slerp-one-rotation" "Quaternion.slerp" [ "t", hex 0.3; "a", qc qr; "b", qc qr ] (fun () ->
              answer qc (Quaternion.slerp 0.3 qr qr))
          case
              "quaternion-slerp-not-units"
              "Quaternion.slerp"
              [ "t", hex 0.75; "a", qc (q 2.0 0.0 0.0 0.0); "b", qc (q 0.0 0.0 0.0 1e-300) ]
              (fun () -> answer qc (Quaternion.slerp 0.75 (q 2.0 0.0 0.0 0.0) (q 0.0 0.0 0.0 1e-300)))
          case
              "quaternion-slerp-refuses-t-beyond-one"
              "Quaternion.slerp"
              [ "t", hex 1.0000000000000002; "a", qc qa; "b", qc qb ]
              (fun () -> answer qc (Quaternion.slerp 1.0000000000000002 qa qb))
          case "quaternion-slerp-refuses-a-nan-t" "Quaternion.slerp" [ "t", hex nan; "a", qc qa; "b", qc qb ] (fun () ->
              answer qc (Quaternion.slerp nan qa qb))
          case
              "quaternion-slerp-refuses-a-zero"
              "Quaternion.slerp"
              [ "t", hex 0.5; "a", qc qa; "b", qc (q 0.0 0.0 0.0 0.0) ]
              (fun () -> answer qc (Quaternion.slerp 0.5 qa (q 0.0 0.0 0.0 0.0))) ]

    let private transformCases: Case list =
        let shift2 = Transform2.translation (v2 3.0 -1.0)
        let turn2 = sure (Transform2.rotation 0.7)
        let shift3 = Transform3.translation (v3 1.0 2.0 3.0)

        let view =
            sure (Transform3.lookAt (v3 1.0 2.0 5.0) (v3 0.0 0.0 0.0) (v3 0.0 1.0 0.0))

        [ case "transform2-translation" "Transform2.translation" [ "offset", v2c (v2 3.0 -1.0) ] (fun () ->
              ok [ "answer", m3c shift2 ])
          case "transform2-rotation" "Transform2.rotation" [ "angle", hex 0.7 ] (fun () ->
              answer m3c (Transform2.rotation 0.7))
          case "transform2-rotation-refuses-infinity" "Transform2.rotation" [ "angle", hex inf ] (fun () ->
              answer m3c (Transform2.rotation inf))
          case "transform2-scale" "Transform2.scale" [ "factors", v2c (v2 2.0 -0.5) ] (fun () ->
              ok [ "answer", m3c (Transform2.scale (v2 2.0 -0.5)) ])
          case "transform2-shear" "Transform2.shear" [ "kx", hex 0.5; "ky", hex -0.25 ] (fun () ->
              ok [ "answer", m3c (Transform2.shear 0.5 -0.25) ])
          case
              "transform2-orthographic"
              "Transform2.orthographic"
              [ "left", hex -2.0; "right", hex 6.0; "bottom", hex -1.0; "top", hex 3.0 ]
              (fun () -> answer m3c (Transform2.orthographic -2.0 6.0 -1.0 3.0))
          case
              "transform2-orthographic-widest"
              "Transform2.orthographic"
              [ "left", hex -1e307
                "right", hex 1e307
                "bottom", hex -1e307
                "top", hex 1e307 ]
              (fun () -> answer m3c (Transform2.orthographic -1e307 1e307 -1e307 1e307))
          case
              "transform2-orthographic-refuses-a-subnormal-scale"
              "Transform2.orthographic"
              [ "left", hex -1e308; "right", hex 1e308; "bottom", hex -1.0; "top", hex 1.0 ]
              (fun () -> answer m3c (Transform2.orthographic -1e308 1e308 -1.0 1.0))
          case
              "transform2-orthographic-refuses-an-empty-rectangle"
              "Transform2.orthographic"
              [ "left", hex 1.0; "right", hex 1.0; "bottom", hex -1.0; "top", hex 1.0 ]
              (fun () -> answer m3c (Transform2.orthographic 1.0 1.0 -1.0 1.0))
          case
              "transform2-orthographic-refuses-nan"
              "Transform2.orthographic"
              [ "left", hex 0.0; "right", hex 1.0; "bottom", hex nan; "top", hex 1.0 ]
              (fun () -> answer m3c (Transform2.orthographic 0.0 1.0 nan 1.0))
          case
              "transform2-point-moves"
              "Transform2.point"
              [ "m", m3c (Mat3.multiply shift2 turn2); "p", v2c (v2 1.0 1.0) ]
              (fun () -> answer v2c (Transform2.point (Mat3.multiply shift2 turn2) (v2 1.0 1.0)))
          case
              "transform2-point-refuses-infinity"
              "Transform2.point"
              [ "m", m3c { Mat3.identity with M22 = 0.0 }; "p", v2c (v2 1.0 1.0) ]
              (fun () -> answer v2c (Transform2.point { Mat3.identity with M22 = 0.0 } (v2 1.0 1.0)))
          case
              "transform2-point-refuses-beyond-the-range"
              "Transform2.point"
              [ "m", m3c { Mat3.identity with M22 = 1e-300 }; "p", v2c (v2 0.0 1e10) ]
              (fun () -> answer v2c (Transform2.point { Mat3.identity with M22 = 1e-300 } (v2 0.0 1e10)))
          case "transform2-point-refuses-nan" "Transform2.point" [ "m", m3c shift2; "p", v2c (v2 nan 1.0) ] (fun () ->
              answer v2c (Transform2.point shift2 (v2 nan 1.0)))
          case
              "transform2-direction-stays"
              "Transform2.direction"
              [ "m", m3c (Mat3.multiply shift2 turn2); "d", v2c (v2 1.0 1.0) ]
              (fun () -> ok [ "answer", v2c (Transform2.direction (Mat3.multiply shift2 turn2) (v2 1.0 1.0)) ])
          case "transform3-translation" "Transform3.translation" [ "offset", v3c (v3 1.0 2.0 3.0) ] (fun () ->
              ok [ "answer", m4c shift3 ])
          case "transform3-of-quaternion" "Transform3.ofQuaternion" [ "q", qc qr ] (fun () ->
              ok [ "answer", m4c (Transform3.ofQuaternion qr) ])
          case "transform3-rotation" "Transform3.rotation" [ "axis", v3c (v3 0.0 0.0 2.0); "angle", hex 0.7 ] (fun () ->
              answer m4c (Transform3.rotation (v3 0.0 0.0 2.0) 0.7))
          case
              "transform3-rotation-refuses-a-zero-axis"
              "Transform3.rotation"
              [ "axis", v3c (v3 0.0 0.0 0.0); "angle", hex 0.7 ]
              (fun () -> answer m4c (Transform3.rotation (v3 0.0 0.0 0.0) 0.7))
          case "transform3-scale" "Transform3.scale" [ "factors", v3c (v3 2.0 3.0 -1.0) ] (fun () ->
              ok [ "answer", m4c (Transform3.scale (v3 2.0 3.0 -1.0)) ])
          case
              "transform3-shear"
              "Transform3.shear"
              [ "xy", hex 0.1
                "xz", hex 0.2
                "yx", hex 0.3
                "yz", hex 0.4
                "zx", hex 0.5
                "zy", hex 0.6 ]
              (fun () -> ok [ "answer", m4c (Transform3.shear 0.1 0.2 0.3 0.4 0.5 0.6) ])
          case
              "transform3-look-at"
              "Transform3.lookAt"
              [ "eye", v3c (v3 1.0 2.0 5.0)
                "target", v3c (v3 0.0 0.0 0.0)
                "up", v3c (v3 0.0 1.0 0.0) ]
              (fun () -> ok [ "answer", m4c view ])
          case
              "transform3-look-at-far-apart"
              "Transform3.lookAt"
              [ "eye", v3c (v3 -largest 0.0 0.0)
                "target", v3c (v3 largest 0.0 0.0)
                "up", v3c (v3 0.0 0.0 1.0) ]
              (fun () -> answer m4c (Transform3.lookAt (v3 -largest 0.0 0.0) (v3 largest 0.0 0.0) (v3 0.0 0.0 1.0)))
          case
              "transform3-look-at-refuses-an-eye-at-its-target"
              "Transform3.lookAt"
              [ "eye", v3c (v3 1.0 1.0 1.0)
                "target", v3c (v3 1.0 1.0 1.0)
                "up", v3c (v3 0.0 1.0 0.0) ]
              (fun () -> answer m4c (Transform3.lookAt (v3 1.0 1.0 1.0) (v3 1.0 1.0 1.0) (v3 0.0 1.0 0.0)))
          case
              "transform3-look-at-refuses-up-along-the-view"
              "Transform3.lookAt"
              [ "eye", v3c (v3 0.0 0.0 0.0)
                "target", v3c (v3 0.0 5.0 0.0)
                "up", v3c (v3 0.0 1.0 0.0) ]
              (fun () -> answer m4c (Transform3.lookAt (v3 0.0 0.0 0.0) (v3 0.0 5.0 0.0) (v3 0.0 1.0 0.0)))
          case
              "transform3-look-at-refuses-nan"
              "Transform3.lookAt"
              [ "eye", v3c (v3 0.0 0.0 0.0)
                "target", v3c (v3 0.0 0.0 -1.0)
                "up", v3c (v3 nan 1.0 0.0) ]
              (fun () -> answer m4c (Transform3.lookAt (v3 0.0 0.0 0.0) (v3 0.0 0.0 -1.0) (v3 nan 1.0 0.0)))
          case
              "transform3-perspective"
              "Transform3.perspective"
              [ "fovY", hex 1.0; "aspect", hex 1.5; "near", hex 0.1; "far", hex 100.0 ]
              (fun () -> ok [ "answer", m4c perspective ])
          case
              "transform3-perspective-least-normal-near"
              "Transform3.perspective"
              [ "fovY", hex 1.0
                "aspect", hex 1.0
                "near", hex (2.0 * leastNormal)
                "far", hex 1.0 ]
              (fun () -> answer m4c (Transform3.perspective 1.0 1.0 (2.0 * leastNormal) 1.0))
          case
              "transform3-perspective-refuses-a-subnormal-entry"
              "Transform3.perspective"
              [ "fovY", hex 1.0; "aspect", hex 1.0; "near", hex 1e-310; "far", hex 1.0 ]
              (fun () -> answer m4c (Transform3.perspective 1.0 1.0 1e-310 1.0))
          case
              "transform3-perspective-refuses-an-overflowing-entry"
              "Transform3.perspective"
              [ "fovY", hex 1e-310; "aspect", hex 1.0; "near", hex 1.0; "far", hex 2.0 ]
              (fun () -> answer m4c (Transform3.perspective 1e-310 1.0 1.0 2.0))
          case
              "transform3-perspective-refuses-a-field-of-pi"
              "Transform3.perspective"
              [ "fovY", hex Math.PI; "aspect", hex 1.0; "near", hex 1.0; "far", hex 2.0 ]
              (fun () -> answer m4c (Transform3.perspective Math.PI 1.0 1.0 2.0))
          case
              "transform3-perspective-refuses-far-at-near"
              "Transform3.perspective"
              [ "fovY", hex 1.0; "aspect", hex 1.0; "near", hex 1.0; "far", hex 1.0 ]
              (fun () -> answer m4c (Transform3.perspective 1.0 1.0 1.0 1.0))
          case
              "transform3-perspective-refuses-an-infinite-far"
              "Transform3.perspective"
              [ "fovY", hex 1.0; "aspect", hex 1.0; "near", hex 1.0; "far", hex inf ]
              (fun () -> answer m4c (Transform3.perspective 1.0 1.0 1.0 inf))
          case
              "transform3-orthographic"
              "Transform3.orthographic"
              [ "left", hex -4.0
                "right", hex 4.0
                "bottom", hex -3.0
                "top", hex 3.0
                "near", hex 0.5
                "far", hex 50.0 ]
              (fun () -> answer m4c (Transform3.orthographic -4.0 4.0 -3.0 3.0 0.5 50.0))
          case
              "transform3-orthographic-refuses-an-empty-box"
              "Transform3.orthographic"
              [ "left", hex -4.0
                "right", hex 4.0
                "bottom", hex -3.0
                "top", hex 3.0
                "near", hex 2.0
                "far", hex 2.0 ]
              (fun () -> answer m4c (Transform3.orthographic -4.0 4.0 -3.0 3.0 2.0 2.0))
          case
              "transform3-orthographic-refuses-an-overflowing-entry"
              "Transform3.orthographic"
              [ "left", hex 0.0
                "right", hex 1e-310
                "bottom", hex -3.0
                "top", hex 3.0
                "near", hex 1.0
                "far", hex 2.0 ]
              (fun () -> answer m4c (Transform3.orthographic 0.0 1e-310 -3.0 3.0 1.0 2.0))
          case "transform3-point-moves" "Transform3.point" [ "m", m4c shift3; "p", v3c (v3 1.0 1.0 1.0) ] (fun () ->
              answer v3c (Transform3.point shift3 (v3 1.0 1.0 1.0)))
          case
              "transform3-point-projected"
              "Transform3.point"
              [ "m", m4c (Mat4.multiply perspective view); "p", v3c (v3 0.5 0.25 -1.0) ]
              (fun () -> answer v3c (Transform3.point (Mat4.multiply perspective view) (v3 0.5 0.25 -1.0)))
          case
              "transform3-point-refuses-the-eye-plane"
              "Transform3.point"
              [ "m", m4c perspective; "p", v3c (v3 1.0 1.0 0.0) ]
              (fun () -> answer v3c (Transform3.point perspective (v3 1.0 1.0 0.0)))
          case
              "transform3-point-refuses-beyond-the-range"
              "Transform3.point"
              [ "m", m4c perspective; "p", v3c (v3 1e300 0.0 -1e-10) ]
              (fun () -> answer v3c (Transform3.point perspective (v3 1e300 0.0 -1e-10)))
          case
              "transform3-point-refuses-nan"
              "Transform3.point"
              [ "m", m4c { shift3 with M13 = nan }; "p", v3c (v3 1.0 1.0 1.0) ]
              (fun () -> answer v3c (Transform3.point { shift3 with M13 = nan } (v3 1.0 1.0 1.0)))
          case
              "transform3-direction-stays"
              "Transform3.direction"
              [ "m", m4c shift3; "d", v3c (v3 1.0 1.0 1.0) ]
              (fun () -> ok [ "answer", v3c (Transform3.direction shift3 (v3 1.0 1.0 1.0)) ])
          case
              "transform3-direction-of-a-view"
              "Transform3.direction"
              [ "m", m4c view; "d", v3c (v3 -1.0 -2.0 -5.0) ]
              (fun () -> ok [ "answer", v3c (Transform3.direction view (v3 -1.0 -2.0 -5.0)) ]) ]

    // ---- the edges of the range (compute#9 review) ----------------------------------------------------
    // Entries, products and homogeneous coordinates that leave the range of the doubles while the answer lies
    // in it. Matrices are written row by row in the comments and column by column in the arrays.

    // [[1e200, 1e200], [0, 1e-200]]: determinant 1, inverse [[1e-200, -1], [0, 1e200]].
    let private block2 = m2 [| 1e200; 0.0; 1e200; 1e-200 |]
    let private block3 = m3 [| 1e200; 0.0; 0.0; 1e200; 1e-200; 0.0; 0.0; 0.0; 1.0 |]

    let private block4 =
        m4
            [| 1e200
               0.0
               0.0
               0.0
               1e200
               1e-200
               0.0
               0.0
               0.0
               0.0
               1.0
               0.0
               0.0
               0.0
               0.0
               1.0 |]

    // [[1e160, 1e160], [0, 1e-160]]: the inverse's first entry is 1e-160.
    let private block160 = m2 [| 1e160; 0.0; 1e160; 1e-160 |]

    // [[3.543935176904797e156, -1.4608514218585984e271], [1.3003404031798354e-271, 0]]: determinant 1.8996.
    let private wideApart =
        m2
            [| 3.543935176904797e156
               1.3003404031798354e-271
               -1.4608514218585984e271
               0.0 |]

    // x' = s x with the weight w x, no constant weight: the point (x, 0, 0) lands at s / w.
    let private ray3 (s: float) (w: float) : Mat4 =
        { Mat4.identity with
            M00 = s
            M11 = 0.0
            M22 = 0.0
            M30 = w
            M33 = 0.0 }

    let private ray2 (s: float) (w: float) : Mat3 =
        { Mat3.identity with
            M00 = s
            M11 = 0.0
            M20 = w
            M22 = 0.0 }

    // A rotation whose products `q v` and `(q v) q̄` have terms below the least normal while its answer is
    // normal: the answer is the same formula's at any scale (law 3), not one whose last digit depends on which
    // terms fell below the range.
    let private rotateQ =
        q -1.0475129085787261e-125 -4.7955320513172139e-128 -1.2333902025153455e-128 9.2525269317881108e-124

    let private rotateV =
        v3 -1.5987479592676218e-57 -4.9511301608726396e-63 5.6829905524025269e-63

    let private rangeCases: Case list =
        [ case "mat2-determinant-row-apart" "Mat2.determinant" [ "m", m2c block2 ] (fun () ->
              value (Mat2.determinant block2))
          case "mat2-inverse-row-apart" "Mat2.inverse" [ "m", m2c block2 ] (fun () -> answer m2c (Mat2.inverse block2))
          case "mat3-determinant-row-apart" "Mat3.determinant" [ "m", m3c block3 ] (fun () ->
              value (Mat3.determinant block3))
          case "mat3-inverse-row-apart" "Mat3.inverse" [ "m", m3c block3 ] (fun () -> answer m3c (Mat3.inverse block3))
          case "mat4-determinant-row-apart" "Mat4.determinant" [ "m", m4c block4 ] (fun () ->
              value (Mat4.determinant block4))
          case "mat4-inverse-row-apart" "Mat4.inverse" [ "m", m4c block4 ] (fun () -> answer m4c (Mat4.inverse block4))
          case "mat2-inverse-row-apart-1e160" "Mat2.inverse" [ "m", m2c block160 ] (fun () ->
              answer m2c (Mat2.inverse block160))
          case "mat2-determinant-entries-far-apart" "Mat2.determinant" [ "m", m2c wideApart ] (fun () ->
              value (Mat2.determinant wideApart))
          case
              "transform3-point-coordinates-beyond-the-largest"
              "Transform3.point"
              [ "m", m4c (Mat4.scale 1e308 Mat4.identity); "p", v3c (v3 10.0 0.0 0.0) ]
              (fun () -> answer v3c (Transform3.point (Mat4.scale 1e308 Mat4.identity) (v3 10.0 0.0 0.0)))
          case
              "transform3-point-weight-beyond-the-largest"
              "Transform3.point"
              [ "m", m4c (ray3 1e100 1e308); "p", v3c (v3 10.0 0.0 0.0) ]
              (fun () -> answer v3c (Transform3.point (ray3 1e100 1e308) (v3 10.0 0.0 0.0)))
          case
              "transform3-point-coordinates-below-the-least"
              "Transform3.point"
              [ "m", m4c (ray3 1e-200 1e-200); "p", v3c (v3 1e-200 0.0 0.0) ]
              (fun () -> answer v3c (Transform3.point (ray3 1e-200 1e-200) (v3 1e-200 0.0 0.0)))
          case
              "transform2-point-coordinates-beyond-the-largest"
              "Transform2.point"
              [ "m", m3c (Mat3.scale 1e308 Mat3.identity); "p", v2c (v2 10.0 0.0) ]
              (fun () -> answer v2c (Transform2.point (Mat3.scale 1e308 Mat3.identity) (v2 10.0 0.0)))
          case
              "transform2-point-weight-beyond-the-largest"
              "Transform2.point"
              [ "m", m3c (ray2 1e100 1e308); "p", v2c (v2 10.0 0.0) ]
              (fun () -> answer v2c (Transform2.point (ray2 1e100 1e308) (v2 10.0 0.0)))
          case
              "transform2-point-coordinates-below-the-least"
              "Transform2.point"
              [ "m", m3c (ray2 1e-200 1e-200); "p", v2c (v2 1e-200 0.0) ]
              (fun () -> answer v2c (Transform2.point (ray2 1e-200 1e-200) (v2 1e-200 0.0)))
          case
              "transform3-look-at-subnormal-up"
              "Transform3.lookAt"
              [ "eye", v3c (v3 1.0 2.0 3.0)
                "target", v3c (v3 4.0 -1.0 0.5)
                "up", v3c (v3 0.0 5e-324 5e-324) ]
              (fun () -> answer m4c (Transform3.lookAt (v3 1.0 2.0 3.0) (v3 4.0 -1.0 0.5) (v3 0.0 5e-324 5e-324)))
          case
              "transform3-look-at-up-nearly-along-the-view"
              "Transform3.lookAt"
              [ "eye", v3c (v3 0.0 0.0 0.0)
                "target", v3c (v3 0.3 0.5 0.7)
                "up", v3c (v3 0.3 (0.5 + 1e-15) 0.7) ]
              (fun () -> answer m4c (Transform3.lookAt (v3 0.0 0.0 0.0) (v3 0.3 0.5 0.7) (v3 0.3 (0.5 + 1e-15) 0.7)))
          // The sweep's cases: a small term after a cancellation beyond the largest double, an intermediate
          // below the least normal, an arc among the subnormals, a bound just above the least normal, and a
          // projection entry refused at the entry that is out of range.
          case
              "vec3-dot-small-term-after-cancelling-overflow"
              "Vec3.dot"
              [ "a", v3c (v3 (pow2 600) (-(pow2 600)) (pow2 -600))
                "b", v3c (v3 (pow2 500) (pow2 500) (pow2 -400)) ]
              (fun () ->
                  value (Vec3.dot (v3 (pow2 600) (-(pow2 600)) (pow2 -600)) (v3 (pow2 500) (pow2 500) (pow2 -400))))
          case
              "quaternion-rotate-intermediate-below-the-least-normal"
              "Quaternion.rotate"
              [ "q", qc rotateQ; "v", v3c rotateV ]
              (fun () -> ok [ "answer", v3c (Quaternion.rotate rotateQ rotateV) ])
          case
              "quaternion-slerp-arc-among-the-subnormals"
              "Quaternion.slerp"
              [ "t", hex 0.5; "a", qc (q 1.0 1e-320 0.0 0.0); "b", qc (q 1.0 0.0 0.0 0.0) ]
              (fun () -> answer qc (Quaternion.slerp 0.5 (q 1.0 1e-320 0.0 0.0) (q 1.0 0.0 0.0 0.0)))
          case
              "transform2-orthographic-bound-just-above-the-least-normal"
              "Transform2.orthographic"
              [ "left", hex 0.0
                "right", hex (pow2 -1022 + pow2 -1074)
                "bottom", hex -1.0
                "top", hex 1.0 ]
              (fun () -> answer m3c (Transform2.orthographic 0.0 (pow2 -1022 + pow2 -1074) -1.0 1.0))
          case
              "transform3-perspective-refuses-the-entry-out-of-range"
              "Transform3.perspective"
              [ "fovY", hex 1e-310; "aspect", hex 1e20; "near", hex 1.0; "far", hex 2.0 ]
              (fun () -> answer m4c (Transform3.perspective 1e-310 1e20 1.0 2.0)) ]

    /// Every authored case, in surface order.
    let cases: Case list =
        vectorCases @ matrixCases @ quaternionCases @ transformCases @ rangeCases

    let private caseCell (c: Case) : CorpusCell =
        CorpusCell.Row
            [ "id", CorpusFile.str c.Id
              "op", CorpusFile.str c.Op
              "input", CorpusCell.Row c.Input
              "expected", c.Run() ]

    let private description =
        "The reference answers for Fuaran.Compute.VectorAlgebra over AUTHORED inputs (compute#9, D1000009.1): "
        + "every operation of Vec2, Vec3, Vec4, Mat2, Mat3, Mat4, Quaternion, Transform2 and Transform3. A float "
        + "is its IEEE-754 binary64 bit pattern as sixteen lowercase hex digits, or `nan`. A vector is its "
        + "components in the order X, Y, Z, W; a matrix its entries column by column, the entry at row r and "
        + "column c at index n c + r; a quaternion W, X, Y, Z. Each vector answers `{ verdict: ok, answer }` or "
        + "`{ verdict: refused, error }` with the refusal's name and its fields. Every refusal appears by name, "
        + "and every range boundary with a vector on each side: unit vectors of a vector near the largest double "
        + "and of the least subnormal; products that overflow on finite operands and are answered in range, and "
        + "one whose true value overflows; determinants and inverses of matrices whose columns are scaled to "
        + "either end of the range; an inverse at the top of the range and one beyond it; projection entries at "
        + "the least normal double and below it, and above the largest. Every cell is compared byte for byte on "
        + ".NET and under node."

    /// The family's document as the one corpus writer renders it.
    let render () : string =
        CorpusFile.render
            { Head =
                [ "family", CorpusFile.str "vector-algebra"
                  "description", CorpusFile.str description ]
              Items = "vectors"
              Rows = cases |> List.map caseCell }

    // ---- the drawn sample the accuracy is measured over (D1000009.1 item 10) ----------------------------

    /// `count` drawn inputs for each operation whose accuracy D1000009.1 records, answered by the package
    /// and rendered as the vectors are: `vector_reference.py --summary` reads the document and measures each
    /// answer against fifty digits. Vectors and matrices are scaled by a drawn power of two, across the
    /// whole range for a unit vector and by up to `2³⁰⁰` either way for an inverse and a determinant.
    let measureDocument (count: int) : string =
        let g = Rng.ofSeed 1000009L 4
        let uniform () = Rng.uniform53 g
        let signed () = 2.0 * uniform () - 1.0

        let between lo hi =
            lo + int (uniform () * float (hi - lo + 1))

        let vec3 () = v3 (signed ()) (signed ()) (signed ())

        let unitQ () =
            sure (Quaternion.normalise (q (signed ()) (signed ()) (signed ()) (signed ())))

        let drawn (make: int -> Case) : Case list = List.init count make

        let cases =
            drawn (fun i ->
                let v = Vec3.scale (pow2 (between -1000 1000)) (vec3 ())

                case (sprintf "vec3-normalise-%d" i) "Vec3.normalise" [ "v", v3c v ] (fun () ->
                    answer v3c (Vec3.normalise v)))
            @ drawn (fun i ->
                let v =
                    Vec4.scale (pow2 (between -1000 1000)) (v4 (signed ()) (signed ()) (signed ()) (signed ()))

                case (sprintf "vec4-normalise-%d" i) "Vec4.normalise" [ "v", v4c v ] (fun () ->
                    answer v4c (Vec4.normalise v)))
            @ drawn (fun i ->
                let m =
                    Mat3.scale (pow2 (between -300 300)) (m3 (Array.init 9 (fun _ -> signed ())))

                case (sprintf "mat3-inverse-%d" i) "Mat3.inverse" [ "m", m3c m ] (fun () ->
                    answer m3c (Mat3.inverse m)))
            @ drawn (fun i ->
                let m =
                    Mat4.scale (pow2 (between -300 300)) (m4 (Array.init 16 (fun _ -> signed ())))

                case (sprintf "mat4-inverse-%d" i) "Mat4.inverse" [ "m", m4c m ] (fun () ->
                    answer m4c (Mat4.inverse m)))
            @ drawn (fun i ->
                let m =
                    Mat4.scale (pow2 (between -300 300)) (m4 (Array.init 16 (fun _ -> signed ())))

                case (sprintf "mat4-determinant-%d" i) "Mat4.determinant" [ "m", m4c m ] (fun () ->
                    value (Mat4.determinant m)))
            @ drawn (fun i ->
                let r = unitQ ()

                case (sprintf "quaternion-to-matrix-%d" i) "Quaternion.toMatrix" [ "q", qc r ] (fun () ->
                    ok [ "answer", m3c (Quaternion.toMatrix r) ]))
            @ drawn (fun i ->
                let m = Quaternion.toMatrix (unitQ ())

                case
                    (sprintf "quaternion-of-matrix-%d" i)
                    "Quaternion.ofMatrix"
                    [ "tolerance", hex 1e-14; "m", m3c m ]
                    (fun () -> answer qc (Quaternion.ofMatrix 1e-14 m)))
            @ drawn (fun i ->
                let axis, angle = vec3 (), 20.0 * signed ()

                case
                    (sprintf "quaternion-of-axis-angle-%d" i)
                    "Quaternion.ofAxisAngle"
                    [ "axis", v3c axis; "angle", hex angle ]
                    (fun () -> answer qc (Quaternion.ofAxisAngle axis angle)))
            @ drawn (fun i ->
                let r = unitQ ()

                case (sprintf "quaternion-to-axis-angle-%d" i) "Quaternion.toAxisAngle" [ "q", qc r ] (fun () ->
                    answer (fun (a, t) -> CorpusCell.Row [ "axis", v3c a; "angle", hex t ]) (Quaternion.toAxisAngle r)))
            @ drawn (fun i ->
                let r, v = unitQ (), vec3 ()

                case (sprintf "quaternion-rotate-%d" i) "Quaternion.rotate" [ "q", qc r; "v", v3c v ] (fun () ->
                    ok [ "answer", v3c (Quaternion.rotate r v) ]))
            @ drawn (fun i ->
                let t, a, b = uniform (), unitQ (), unitQ ()

                case
                    (sprintf "quaternion-slerp-%d" i)
                    "Quaternion.slerp"
                    [ "t", hex t; "a", qc a; "b", qc b ]
                    (fun () -> answer qc (Quaternion.slerp t a b)))
            @ drawn (fun i ->
                let eye, target, up = Vec3.scale 10.0 (vec3 ()), vec3 (), vec3 ()

                case
                    (sprintf "transform3-look-at-%d" i)
                    "Transform3.lookAt"
                    [ "eye", v3c eye; "target", v3c target; "up", v3c up ]
                    (fun () -> answer m4c (Transform3.lookAt eye target up)))
            @ drawn (fun i ->
                let fov, aspect, near =
                    0.1 + 2.9 * uniform (), 0.5 + 1.5 * uniform (), 0.01 + uniform ()

                let far = near + 1.0 + 1000.0 * uniform ()

                case
                    (sprintf "transform3-perspective-%d" i)
                    "Transform3.perspective"
                    [ "fovY", hex fov; "aspect", hex aspect; "near", hex near; "far", hex far ]
                    (fun () -> answer m4c (Transform3.perspective fov aspect near far)))

        CorpusFile.render
            { Head =
                [ "family", CorpusFile.str "vector-algebra-sample"
                  "description", CorpusFile.str "A drawn sample of inputs and the package's answers, for measurement." ]
              Items = "vectors"
              Rows = cases |> List.map caseCell }

    // ---- the cost the struct-record choice rests on (D1000009.1 item 9) -------------------------------

    /// The same arithmetic and the same guard as the package's plain path (every answer checked finite, the
    /// shrunk form never needed here), on a reference record: the twin the struct is measured against.
    type RecordVec3 = { X: float; Y: float; Z: float }

    let private finite (x: float) =
        not (Double.IsNaN x || Double.IsInfinity x)

    /// `x − x` summed: zero exactly where every component is finite, as the package's guard reads it.
    let private noOverflow (xs: float[]) =
        let mutable s = 0.0

        for x in xs do
            s <- s + (x - x)

        finite s

    let private recordDot (a: RecordVec3) (b: RecordVec3) =
        let r = ((0.0 + a.X * b.X) + a.Y * b.Y) + a.Z * b.Z
        if finite r then r else nan

    let private recordCross (a: RecordVec3) (b: RecordVec3) : RecordVec3 =
        let r =
            { X = a.Y * b.Z - a.Z * b.Y
              Y = a.Z * b.X - a.X * b.Z
              Z = a.X * b.Y - a.Y * b.X }

        if finite ((r.X - r.X) + (r.Y - r.Y) + (r.Z - r.Z)) then
            r
        else
            a

    let private arrayDot (a: float[]) (b: float[]) =
        let r = ((0.0 + a[0] * b[0]) + a[1] * b[1]) + a[2] * b[2]
        if finite r then r else nan

    let private arrayCross (a: float[]) (b: float[]) : float[] =
        let r =
            [| a[1] * b[2] - a[2] * b[1]
               a[2] * b[0] - a[0] * b[2]
               a[0] * b[1] - a[1] * b[0] |]

        if noOverflow r then r else a

    let private arrayMultiply (a: float[]) (b: float[]) : float[] =
        let p = Array.zeroCreate 16

        for c in 0..3 do
            for r in 0..3 do
                let mutable s = 0.0

                for k in 0..3 do
                    s <- s + a[4 * k + r] * b[4 * c + k]

                p[4 * c + r] <- s

        if noOverflow p then p else a

    /// Nanoseconds an operation, the fastest of `repeats` passes over `count` drawn operands, timed by
    /// `now` (milliseconds): the package's struct records, the same arithmetic on reference records (the
    /// vector) and on plain arrays (the vector and the 4×4 product). Every answer is folded into a sink the result carries, so no pass is optimised away.
    let cost (now: unit -> float) (count: int) (repeats: int) : (string * float) list * float =
        let draw (i: int) (k: int) =
            float ((i * 37 + k * 11) % 101) / 101.0 - 0.5

        let structs = Array.init count (fun i -> v3 (draw i 0) (draw i 1) (draw i 2))

        let records =
            structs |> Array.map (fun v -> { RecordVec3.X = v.X; Y = v.Y; Z = v.Z })

        let arrays = structs |> Array.map (fun v -> [| v.X; v.Y; v.Z |])
        let mats = Array.init count (fun i -> m4 (Array.init 16 (fun k -> draw i k)))
        let arrayMats = mats |> Array.map Mat4.toArray

        let quats =
            Array.init count (fun i -> q (draw i 0) (draw i 1) (draw i 2) (draw i 3))

        let mutable sink = 0.0

        let time (name: string) (pass: unit -> unit) =
            let mutable best = Double.MaxValue

            for _ in 1..repeats do
                let t0 = now ()
                pass ()
                let t = now () - t0

                if t < best then
                    best <- t

            name, best * 1e6 / float count

        let n = count - 1

        let rows =
            [ time "Vec3.dot struct" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + Vec3.dot structs[i] structs[i + 1])
              time "Vec3.dot record" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + recordDot records[i] records[i + 1])
              time "Vec3.dot array" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + arrayDot arrays[i] arrays[i + 1])
              time "Vec3.cross struct" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + (Vec3.cross structs[i] structs[i + 1]).Z)
              time "Vec3.cross record" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + (recordCross records[i] records[i + 1]).Z)
              time "Vec3.cross array" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + (arrayCross arrays[i] arrays[i + 1])[2])
              time "Mat4.multiply struct" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + (Mat4.multiply mats[i] mats[i + 1]).M33)
              time "Mat4.multiply array" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + (arrayMultiply arrayMats[i] arrayMats[i + 1])[15])
              time "Mat4.inverse struct" (fun () ->
                  for i in 0..n do
                      match Mat4.inverse mats[i] with
                      | Ok m -> sink <- sink + m.M00
                      | Error _ -> ())
              time "Quaternion.multiply struct" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + (Quaternion.multiply quats[i] quats[i + 1]).W)
              time "Quaternion.rotate struct" (fun () ->
                  for i in 0 .. n - 1 do
                      sink <- sink + (Quaternion.rotate quats[i] structs[i]).X)
              time "Vec3.normalise struct" (fun () ->
                  for i in 0..n do
                      match Vec3.normalise structs[i] with
                      | Ok v -> sink <- sink + v.X
                      | Error _ -> ()) ]

        rows, sink
