namespace Fuaran.Compute.VectorAlgebra

open Fuaran.Compute.Elementary

/// The laws the vectors, matrices, quaternions and transforms are held to, on whichever host runs them
/// (compute#9, `D1000009.1` item 10). Every input is drawn from the pinned generator (`Rng.ofSeed seed 4`),
/// so a seed draws the same inputs on every host. A law answers `Ok ()` when it held at every iteration,
/// else the first failure with its iteration. Each bound is stated on its law in units of `u = 2⁻⁵³`.
[<RequireQualifiedAccess>]
module VectorAlgebraLaws =

    /// The unit roundoff of binary64, `2⁻⁵³`.
    let private u: float = 1.0 / 9007199254740992.0

    let private bits (x: float) : int64 = System.BitConverter.DoubleToInt64Bits x

    let private uniform (g: Rng.Stream) : float = Rng.uniform53 g

    /// An integer in `lo .. hi`.
    let private between (g: Rng.Stream) (lo: int) (hi: int) : int =
        lo + int (uniform g * float (hi - lo + 1))

    /// A number in `[−1, 1)`.
    let private signed (g: Rng.Stream) : float = 2.0 * uniform g - 1.0

    /// A magnitude in `[2⁻²⁰, 1]` of either sign: never a zero, so no quotient by the largest is subnormal.
    let private moderate (g: Rng.Stream) : float =
        let m = Exact.pow2 (-(between g 0 20)) * (0.5 + 0.5 * uniform g)
        if uniform g < 0.5 then -m else m

    let private vec3 (g: Rng.Stream) : Vec3 =
        { X = signed g
          Y = signed g
          Z = signed g }

    let private quaternion (g: Rng.Stream) : Quaternion =
        { W = signed g
          X = signed g
          Y = signed g
          Z = signed g }

    /// A unit quaternion: a drawn one normalised (a zero draw is the identity).
    let private unitQuaternion (g: Rng.Stream) : Quaternion =
        match Quaternion.normalise (quaternion g) with
        | Ok q -> q
        | Error _ -> Quaternion.identity

    let private sameBits (a: float[]) (b: float[]) : bool = Array.map bits a = Array.map bits b

    /// The largest magnitude of a list.
    let private largest (xs: float[]) : float =
        xs
        |> Array.fold (fun m x -> if Exact.magnitude x > m then Exact.magnitude x else m) 0.0

    let private q4 (q: Quaternion) : float[] = [| q.W; q.X; q.Y; q.Z |]
    let private v3 (v: Vec3) : float[] = [| v.X; v.Y; v.Z |]

    /// Run `body` at `count` iterations over one stream from `seed`; the first failure is the verdict.
    let private law (seed: int) (count: int) (body: Rng.Stream -> string option) : Result<unit, string> =
        let g = Rng.ofSeed (int64 seed) 4

        let rec go i =
            if i >= count then
                Ok()
            else
                match body g with
                | None -> go (i + 1)
                | Some why -> Error(sprintf "iteration %d (seed %d): %s" i seed why)

        go 0

    /// The first of `checks` that is false, named.
    let private firstFailure (checks: (string * bool) list) : string option =
        checks
        |> List.tryFind (fun (_, held) -> not held)
        |> Option.map (fun (name, _) -> name + " failed")

    let private refusedAs (expected: VectorError) (r: Result<'a, VectorError>) : bool =
        match r with
        | Error e -> e = expected
        | Ok _ -> false

    let private answered (r: Result<'a, VectorError>) : bool =
        match r with
        | Ok _ -> true
        | Error _ -> false

    let private diagonal4 (d: float[]) : Mat4 =
        { Mat4.identity with
            M00 = d[0]
            M11 = d[1]
            M22 = d[2]
            M33 = d[3] }

    // ---- 1. every refusal, by name, on both sides of each boundary ------------------------------------

    let private refusalsByName (_: Rng.Stream) : string option =
        let zero3: Vec3 = { X = 0.0; Y = 0.0; Z = 0.0 }
        let ez: Vec3 = { X = 0.0; Y = 0.0; Z = 1.0 }
        let ex: Vec3 = { X = 1.0; Y = 0.0; Z = 0.0 }
        let origin: Vec3 = zero3
        let tiny = Exact.pow2 -1060
        let nan = System.Double.NaN

        firstFailure
            [ "a zero vector", Vec3.normalise zero3 |> refusedAs VectorError.ZeroVector
              "a least subnormal vector is answered",
              Vec3.normalise { zero3 with Y = Exact.pow2 -1074 } = Ok { zero3 with Y = 1.0 }
              "a non-finite component", Vec3.normalise { zero3 with Z = nan } |> refusedAs (VectorError.NotFinite 2)
              "a zero quaternion",
              Quaternion.normalise { W = 0.0; X = 0.0; Y = 0.0; Z = 0.0 }
              |> refusedAs VectorError.ZeroQuaternion
              "a singular matrix", Mat3.inverse { Mat3.identity with M11 = 0.0 } |> refusedAs VectorError.Singular
              "an inverse beyond the largest double",
              Mat4.inverse (diagonal4 [| 1.0; 1.0; tiny; 1.0 |])
              |> refusedAs (VectorError.InverseOverflow(2, 2))
              "an inverse at the top of the range is answered",
              Mat4.inverse (diagonal4 [| 1.0; 1.0; Exact.pow2 -1023; 1.0 |]) |> answered
              "a non-finite entry",
              Mat2.inverse { Mat2.identity with M01 = nan }
              |> refusedAs (VectorError.NotFinite 2)
              "a wrong length", Mat4.ofArray [| 1.0 |] |> refusedAs (VectorError.WrongLength(16, 1))
              "a negative tolerance",
              Quaternion.ofMatrix -1.0 Mat3.identity
              |> refusedAs (VectorError.InvalidParameter "tolerance")
              "a NaN tolerance",
              Quaternion.ofMatrix nan Mat3.identity
              |> refusedAs (VectorError.NotFiniteParameter "tolerance")
              "a reflection is not a rotation",
              Quaternion.ofMatrix 1e-12 { Mat3.identity with M00 = -1.0 }
              |> refusedAs (VectorError.NotARotation("determinant", -1.0))
              "a scaled matrix is not a rotation",
              (match Quaternion.ofMatrix 1e-12 (Mat3.scale 2.0 Mat3.identity) with
               | Error(VectorError.NotARotation("orthonormality", 3.0)) -> true
               | _ -> false)
              "a NaN angle",
              Quaternion.ofAxisAngle ez nan
              |> refusedAs (VectorError.NotFiniteParameter "angle")
              "a zero axis", Quaternion.ofAxisAngle zero3 1.0 |> refusedAs VectorError.ZeroVector
              "no axis", Quaternion.toAxisAngle Quaternion.identity |> refusedAs VectorError.NoAxis
              "t outside [0, 1]",
              Quaternion.slerp 1.5 Quaternion.identity Quaternion.identity
              |> refusedAs (VectorError.InvalidParameter "t")
              "t at the end is answered", Quaternion.slerp 1.0 Quaternion.identity Quaternion.identity |> answered
              "a NaN t",
              Quaternion.slerp nan Quaternion.identity Quaternion.identity
              |> refusedAs (VectorError.NotFiniteParameter "t")
              "a NaN in the second quaternion",
              Quaternion.slerp 0.5 Quaternion.identity { Quaternion.identity with Y = nan }
              |> refusedAs (VectorError.NotFinite 6)
              "a NaN rotation angle", Transform2.rotation nan |> refusedAs (VectorError.NotFiniteParameter "angle")
              "an empty rectangle",
              Transform2.orthographic 1.0 1.0 0.0 1.0
              |> refusedAs VectorError.DegenerateVolume
              "an empty box",
              Transform3.orthographic -1.0 1.0 -1.0 1.0 2.0 2.0
              |> refusedAs VectorError.DegenerateVolume
              "a field of view of pi",
              Transform3.perspective 3.141592653589793 1.0 0.1 10.0
              |> refusedAs (VectorError.InvalidParameter "fovY")
              "a far plane at the near",
              Transform3.perspective 1.0 1.0 1.0 1.0
              |> refusedAs (VectorError.InvalidParameter "far")
              "a zero aspect",
              Transform3.perspective 1.0 0.0 1.0 2.0
              |> refusedAs (VectorError.InvalidParameter "aspect")
              "a near plane at zero",
              Transform3.perspective 1.0 1.0 0.0 2.0
              |> refusedAs (VectorError.InvalidParameter "near")
              "a subnormal near plane",
              Transform3.perspective 1.0 1.0 1e-310 1.0
              |> refusedAs (VectorError.EntryOutOfRange(2, 3))
              "the least normal near plane is answered",
              Transform3.perspective 1.0 1.0 (2.0 * Exact.leastNormal) 1.0 |> answered
              "a field of view whose cotangent overflows",
              Transform3.perspective 1e-310 1.0 1.0 2.0
              |> refusedAs (VectorError.EntryOutOfRange(0, 0))
              "a rectangle whose scale is subnormal",
              Transform2.orthographic -1e308 1e308 -1.0 1.0
              |> refusedAs (VectorError.EntryOutOfRange(0, 0))
              "a rectangle of the widest normal scale is answered",
              Transform2.orthographic -1e307 1e307 -1.0 1.0 |> answered
              "an eye at its target", Transform3.lookAt ex ex ez |> refusedAs VectorError.DegenerateView
              "an up along the view", Transform3.lookAt origin ex ex |> refusedAs VectorError.DegenerateView
              "a NaN eye",
              Transform3.lookAt { ex with Y = nan } origin ez
              |> refusedAs (VectorError.NotFinite 1)
              "a point at infinity",
              Transform3.point { Mat4.identity with M33 = 0.0 } origin
              |> refusedAs VectorError.PointAtInfinity
              "a point beyond the range",
              Transform3.point
                  { Mat4.identity with
                      M33 = Exact.pow2 -1074 }
                  ex
              |> refusedAs (VectorError.PointOutOfRange 0)
              "a point in range is answered", Transform3.point { Mat4.identity with M33 = 0.5 } ex |> answered ]

    // ---- 2. the componentwise operations are one IEEE operation each -----------------------------------

    let private componentwiseExact (g: Rng.Stream) : string option =
        let a, b, s = vec3 g, vec3 g, signed g

        let m =
            Mat4.ofArray (Array.init 16 (fun _ -> signed g * 1000.0))
            |> Result.defaultValue Mat4.identity

        firstFailure
            [ "add", sameBits (v3 (Vec3.add a b)) [| a.X + b.X; a.Y + b.Y; a.Z + b.Z |]
              "sub", sameBits (v3 (Vec3.sub a b)) [| a.X - b.X; a.Y - b.Y; a.Z - b.Z |]
              "scale", sameBits (v3 (Vec3.scale s a)) [| s * a.X; s * a.Y; s * a.Z |]
              "negate", sameBits (v3 (Vec3.negate a)) [| -a.X; -a.Y; -a.Z |]
              "transpose twice", sameBits (Mat4.toArray (Mat4.transpose (Mat4.transpose m))) (Mat4.toArray m)
              "the identity", sameBits (Mat4.toArray (Mat4.multiply m Mat4.identity)) (Mat4.toArray m)
              "the identity on the left", sameBits (Mat4.toArray (Mat4.multiply Mat4.identity m)) (Mat4.toArray m)
              "the array and back",
              (match Mat4.ofArray (Mat4.toArray m) with
               | Ok back -> sameBits (Mat4.toArray back) (Mat4.toArray m)
               | Error _ -> false) ]

    // ---- 3. an overflowing product answers the true sum's image -----------------------------------------

    /// Operands in `[−8, 8]` lifted by `2⁵²⁰` and `2⁵⁰⁰`: their products overflow, and each answer must be the
    /// unlifted answer times `2¹⁰²⁰` (an infinity exactly where that is), never a NaN.
    let private overflowAnswersTheImage (g: Rng.Stream) : string option =
        let small () = 8.0 * signed g
        let lift k (x: float) = x * Exact.pow2 k
        let image (x: float) = Exact.ldexp x 1020
        let a, b = vec3 g |> Vec3.scale 8.0, vec3 g |> Vec3.scale 8.0
        let la, lb = Vec3.scale (Exact.pow2 520) a, Vec3.scale (Exact.pow2 500) b

        let p: Quaternion =
            { W = small ()
              X = small ()
              Y = small ()
              Z = small () }

        let q: Quaternion =
            { W = small ()
              X = small ()
              Y = small ()
              Z = small () }

        let lq (k: int) (x: Quaternion) : Quaternion =
            { W = lift k x.W
              X = lift k x.X
              Y = lift k x.Y
              Z = lift k x.Z }

        let ma =
            Mat4.ofArray (Array.init 16 (fun _ -> small ()))
            |> Result.defaultValue Mat4.identity

        let mb =
            Mat4.ofArray (Array.init 16 (fun _ -> small ()))
            |> Result.defaultValue Mat4.identity

        firstFailure
            [ "dot", bits (Vec3.dot la lb) = bits (image (Vec3.dot a b))
              "cross", sameBits (v3 (Vec3.cross la lb)) (v3 (Vec3.cross a b) |> Array.map image)
              "quaternion product",
              sameBits
                  (q4 (Quaternion.multiply (lq 520 p) (lq 500 q)))
                  (q4 (Quaternion.multiply p q) |> Array.map image)
              "matrix product",
              sameBits
                  (Mat4.toArray (Mat4.multiply (Mat4.scale (Exact.pow2 520) ma) (Mat4.scale (Exact.pow2 500) mb)))
                  (Mat4.toArray (Mat4.multiply ma mb) |> Array.map image) ]

    // ---- 4. the norm and the unit vector across the whole range ----------------------------------------

    /// `|2ᵏ v| = 2ᵏ |v|` and `unit (2ᵏ v) = unit v`, bit for bit, for `k` from −1000 to 1000 and components
    /// within `2²⁰` of the largest; and the unit vector's norm within `8u` of one.
    let private normsScaleExactly (g: Rng.Stream) : string option =
        let v: Vec4 =
            { X = moderate g
              Y = moderate g
              Z = moderate g
              W = moderate g }

        let k = between g -1000 1000
        let lifted = Vec4.scale (Exact.pow2 k) v

        match Vec4.normalise v, Vec4.normalise lifted with
        | Ok a, Ok b ->
            firstFailure
                [ "the norm's image", bits (Vec4.norm lifted) = bits (Exact.ldexp (Vec4.norm v) k)
                  "the same unit vector", sameBits [| a.X; a.Y; a.Z; a.W |] [| b.X; b.Y; b.Z; b.W |]
                  "a unit norm", Exact.magnitude (Vec4.norm a - 1.0) <= 8.0 * u ]
        | _ -> Some "a moderate vector was refused"

    // ---- 5. the determinant and the inverse on exact column scales ------------------------------------

    /// For `A` drawn and `D` a diagonal of powers `2^eⱼ`, `eⱼ` from −250 to 250: `det(A D) = det(A) · 2^Σeⱼ`
    /// and `(A D)⁻¹ = D⁻¹ A⁻¹`, bit for bit, though the plain products of `A D` may leave the range; and a
    /// permuted diagonal of `±m · 2^e`, `m` odd below eight, has its determinant exactly.
    let private scalesAreExact (g: Rng.Stream) : string option =
        let a =
            Mat4.ofArray (Array.init 16 (fun _ -> signed g))
            |> Result.defaultValue Mat4.identity

        let e = Array.init 4 (fun _ -> between g -250 250)

        let ad =
            Mat4.ofArray (Mat4.toArray a |> Array.mapi (fun i x -> x * Exact.pow2 e[i / 4]))
            |> Result.defaultValue a

        let det = Mat4.determinant a

        let normal (x: float) =
            x = 0.0 || Exact.magnitude x >= Exact.leastNormal

        let inverseHolds =
            match Mat4.inverse a, Mat4.inverse ad with
            | Ok ia, Ok iad ->
                Array.forall2
                    (fun (x: float) (index: int, y: float) ->
                        let expected = Exact.ldexp x (-e[index % 4])
                        not (normal expected && normal x) || bits expected = bits y)
                    (Mat4.toArray ia)
                    (Mat4.toArray iad |> Array.indexed)
            | Error VectorError.Singular, Error VectorError.Singular -> true
            | _ -> false

        let perm = [| 0; 1; 2; 3 |]

        for i in 3..-1..1 do
            let j = between g 0 i
            let t = perm[i]
            perm[i] <- perm[j]
            perm[j] <- t

        let odd = [| 1.0; 3.0; 5.0; 7.0 |]

        let entries =
            Array.init 4 (fun _ -> odd[between g 0 3] * (if uniform g < 0.5 then -1.0 else 1.0))

        let powers = Array.init 4 (fun _ -> between g -300 300)
        let diag = Array.create 16 0.0

        for c in 0..3 do
            diag[4 * c + perm[c]] <- Exact.ldexp entries[c] powers[c]

        let parity =
            let mutable swaps = 0

            for i in 0..3 do
                for j in i + 1 .. 3 do
                    if perm[i] > perm[j] then
                        swaps <- swaps + 1

            if swaps % 2 = 0 then 1.0 else -1.0

        let exact =
            Exact.ldexp (parity * entries[0] * entries[1] * entries[2] * entries[3]) (Array.fold (+) 0 powers)

        firstFailure
            [ "the determinant's image",
              not (normal det && normal (Exact.ldexp det (Array.fold (+) 0 e)))
              || bits (Mat4.determinant ad) = bits (Exact.ldexp det (Array.fold (+) 0 e))
              "the inverse's image", inverseHolds
              "a permuted diagonal",
              bits (Mat4.determinant (Mat4.ofArray diag |> Result.defaultValue Mat4.identity)) = bits exact ]

    // ---- 6. a matrix times its inverse ----------------------------------------------------------------

    /// `A A⁻¹` is the identity within `64u` at every entry, for `A` of order 2, 3 and 4 whose diagonal
    /// dominates (each diagonal entry from `n + 1` to `n + 2`, each other entry in `[−1, 1)`), scaled by a
    /// drawn power of two from `2⁻⁹⁰⁰` to `2⁹⁰⁰`.
    let private inverseIsInverse (g: Rng.Stream) : string option =
        let k = Exact.pow2 (between g -900 900)

        let entry n index =
            (if index % (n + 1) = 0 then
                 float n + 1.0 + uniform g
             else
                 signed g)
            * k

        let check (product: float[]) (n: int) =
            product
            |> Array.mapi (fun index x -> Exact.magnitude (x - (if index % (n + 1) = 0 then 1.0 else 0.0)))
            |> Array.forall (fun d -> d <= 64.0 * u)

        let m2 = Mat2.ofEntries (Array.init 4 (entry 2))
        let m3 = Mat3.ofEntries (Array.init 9 (entry 3))
        let m4 = Mat4.ofEntries (Array.init 16 (entry 4))

        match Mat2.inverse m2, Mat3.inverse m3, Mat4.inverse m4 with
        | Ok i2, Ok i3, Ok i4 ->
            firstFailure
                [ "order 2", check (Mat2.toArray (Mat2.multiply m2 i2)) 2
                  "order 3", check (Mat3.toArray (Mat3.multiply m3 i3)) 3
                  "order 4", check (Mat4.toArray (Mat4.multiply m4 i4)) 4 ]
        | _ -> Some "a dominant matrix was refused"

    // ---- 7. rotations: the quaternion, its matrix, its axis and angle ---------------------------------

    /// For a unit `q`: `q v q̄` and `toMatrix q · v` agree within `16u |v|`; `ofMatrix (toMatrix q)` is `±q`
    /// within `16u`; `|q v q̄|` is `|v|` within `16u |v|`; and an axis and an angle in `(0, 2π)` come back from
    /// their quaternion within `64u` in the axis and `64u` in the angle.
    let private rotationsAgree (g: Rng.Stream) : string option =
        let q = unitQuaternion g
        let v = vec3 g
        let size = Vec3.norm v
        let byQuaternion = Quaternion.rotate q v
        let byMatrix = Mat3.apply (Quaternion.toMatrix q) v
        let gap = largest (v3 (Vec3.sub byQuaternion byMatrix))

        let back =
            match Quaternion.ofMatrix (64.0 * u) (Quaternion.toMatrix q) with
            | Ok r ->
                let same = largest (Array.map2 (fun x y -> x - y) (q4 r) (q4 q))
                let opposite = largest (Array.map2 (fun x y -> x + y) (q4 r) (q4 q))
                (if same < opposite then same else opposite) <= 16.0 * u
            | Error _ -> false

        let axis =
            match Vec3.normalise (vec3 g) with
            | Ok a -> a
            | Error _ -> { X = 0.0; Y = 0.0; Z = 1.0 }

        let angle = 0.01 + 6.27 * uniform g

        let roundTrip =
            match Quaternion.ofAxisAngle axis angle |> Result.bind Quaternion.toAxisAngle with
            | Ok(a, t) ->
                largest (v3 (Vec3.sub a axis)) <= 64.0 * u
                && Exact.magnitude (t - angle) <= 64.0 * u
            | Error _ -> false

        firstFailure
            [ "the quaternion and its matrix", gap <= 16.0 * u * size
              "the matrix's quaternion", back
              "the length kept", Exact.magnitude (Vec3.norm byQuaternion - size) <= 16.0 * u * size
              "the axis and the angle", roundTrip ]

    // ---- 8. the quaternion product --------------------------------------------------------------------

    /// `(p q) r = p (q r)` within `16u` and `|p q| = |p| |q|` within `8u` for unit operands, and `q q̄` is
    /// `|q|²` within `8u |q|²`, its vector part within `8u |q|²` of zero.
    let private productLaws (g: Rng.Stream) : string option =
        let p, q, r = unitQuaternion g, unitQuaternion g, unitQuaternion g
        let left = Quaternion.multiply (Quaternion.multiply p q) r
        let right = Quaternion.multiply p (Quaternion.multiply q r)
        let s = quaternion g
        let ss = Quaternion.multiply s (Quaternion.conjugate s)
        let n = Quaternion.norm s

        firstFailure
            [ "associative", largest (Array.map2 (fun x y -> x - y) (q4 left) (q4 right)) <= 16.0 * u
              "a norm multiplies", Exact.magnitude (Quaternion.norm (Quaternion.multiply p q) - 1.0) <= 8.0 * u
              "a quaternion times its conjugate",
              Exact.magnitude (ss.W - n * n) <= 8.0 * u * n * n
              && largest [| ss.X; ss.Y; ss.Z |] <= 8.0 * u * n * n ]

    // ---- 9. interpolation along the shorter arc -------------------------------------------------------

    /// `slerp 0 a b` is `a` and `slerp 1 a b` is `±b` (the sign making `a · b` not negative), each within `8u`
    /// of the normalised quaternion; every answer is a unit within `8u`, on the shorter arc, at the fraction
    /// `t` of the arc within `64u`.
    let private slerpLaws (g: Rng.Stream) : string option =
        let a, b, t = unitQuaternion g, unitQuaternion g, uniform g

        let dot (x: Quaternion) (y: Quaternion) =
            (((0.0 + x.W * y.W) + x.X * y.X) + x.Y * y.Y) + x.Z * y.Z

        let bb: Quaternion =
            if dot a b < 0.0 then
                { W = -b.W
                  X = -b.X
                  Y = -b.Y
                  Z = -b.Z }
            else
                b

        let arc (x: Quaternion) (y: Quaternion) =
            let d = Array.map2 (fun p q -> p - q) (q4 x) (q4 y) |> Exact.norm
            let s = Array.map2 (fun p q -> p + q) (q4 x) (q4 y) |> Exact.norm
            2.0 * Elementary.atan2 d s

        match Quaternion.slerp 0.0 a b, Quaternion.slerp 1.0 a b, Quaternion.slerp t a b with
        | Ok s0, Ok s1, Ok st ->
            firstFailure
                [ "at zero", largest (Array.map2 (fun x y -> x - y) (q4 s0) (q4 a)) <= 8.0 * u
                  "at one", largest (Array.map2 (fun x y -> x - y) (q4 s1) (q4 bb)) <= 8.0 * u
                  "a unit", Exact.magnitude (Quaternion.norm st - 1.0) <= 8.0 * u
                  "the shorter arc", dot st a >= 0.0 || dot st bb >= 0.0
                  "the fraction", Exact.magnitude (arc a st - t * arc a bb) <= 64.0 * u ]
        | _ -> Some "a unit quaternion was refused"

    // ---- 10. transforms ------------------------------------------------------------------------------

    /// A translation moves a point and not a direction; a scale, a shear and a rotation reach a point and a
    /// direction alike; the plane's rotation is space's about `Z`; a view takes its eye to the origin and its
    /// target onto `−Z`; a perspective projection takes the near plane to depth 0 and the far plane to depth 1,
    /// and an orthographic one the box's corners to `±1` and depths 0 and 1, each within `16u`.
    let private transformLaws (g: Rng.Stream) : string option =
        let p, t = vec3 g, vec3 g
        let near = 0.01 + uniform g
        let far = near + 0.5 + 100.0 * uniform g
        let angle = 6.0 * signed g

        let close (x: float) (y: float) =
            Exact.magnitude (x - y) <= 16.0 * u * (1.0 + Exact.magnitude y)

        let translate = Transform3.translation t

        let pointMoves =
            match Transform3.point translate p with
            | Ok q -> sameBits (v3 q) (v3 (Vec3.add p t))
            | Error _ -> false

        let directionStays = sameBits (v3 (Transform3.direction translate p)) (v3 p)

        let rotationsAgree =
            match Transform2.rotation angle, Transform3.rotation { X = 0.0; Y = 0.0; Z = 1.0 } angle with
            | Ok r2, Ok r3 ->
                let a: Vec2 = { X = p.X; Y = p.Y }
                let b = Transform2.direction r2 a
                let c = Transform3.direction r3 p
                close b.X c.X && close b.Y c.Y && close c.Z p.Z
            | _ -> false

        let view =
            let eye = vec3 g |> Vec3.scale 10.0
            let target = Vec3.add eye (vec3 g)

            match Transform3.lookAt eye target { X = 0.0; Y = 1.0; Z = 0.0 } with
            | Ok m ->
                match Transform3.point m eye, Transform3.point m target with
                | Ok o, Ok f ->
                    let distance = Vec3.norm (Vec3.sub target eye)

                    largest (v3 o) <= 64.0 * u * 10.0
                    && Exact.magnitude f.X <= 64.0 * u * 20.0
                    && Exact.magnitude f.Y <= 64.0 * u * 20.0
                    && Exact.magnitude (f.Z + distance) <= 64.0 * u * 20.0
                | _ -> false
            | Error VectorError.DegenerateView -> true
            | Error _ -> false

        let depths =
            match Transform3.perspective (0.5 + 2.0 * uniform g) (0.5 + uniform g) near far with
            | Ok m ->
                match
                    Transform3.point m { X = 0.0; Y = 0.0; Z = -near },
                    Transform3.point m { X = 0.0; Y = 0.0; Z = -far }
                with
                | Ok n, Ok f -> close n.Z 0.0 && close f.Z 1.0
                | _ -> false
            | Error _ -> false

        let box =
            let l, r = signed g, 1.5 + uniform g
            let b, tp = signed g, 1.5 + uniform g

            match Transform3.orthographic l r b tp near far with
            | Ok m ->
                match
                    Transform3.point m { X = l; Y = b; Z = -near }, Transform3.point m { X = r; Y = tp; Z = -far }
                with
                | Ok lo, Ok hi ->
                    close lo.X -1.0
                    && close lo.Y -1.0
                    && close lo.Z 0.0
                    && close hi.X 1.0
                    && close hi.Y 1.0
                    && close hi.Z 1.0
                | _ -> false
            | Error _ -> false

        firstFailure
            [ "a translated point moves", pointMoves
              "a translated direction stays", directionStays
              "the plane's rotation is space's about Z", rotationsAgree
              "the view", view
              "the perspective depths", depths
              "the orthographic box", box ]

    /// The family, run at `count` iterations from `seed`.
    let laws (seed: int) (count: int) : (string * Result<unit, string>) list =
        [ "every refusal is reached by name, on both sides of each boundary", refusalsByName
          "the componentwise operations are one IEEE operation each, the transpose and the identity exact",
          componentwiseExact
          "a product overflowing on finite operands answers the true sum's power-of-two image", overflowAnswersTheImage
          "the norm and the unit vector scale exactly across the whole range", normsScaleExactly
          "the determinant and the inverse are formed on exact column scales", scalesAreExact
          "a matrix times its inverse is the identity within its bound", inverseIsInverse
          "a rotation by a quaternion, by its matrix and by its axis and angle agree", rotationsAgree
          "the quaternion product is associative and multiplies norms", productLaws
          "interpolation stays on the shorter arc at the fraction asked", slerpLaws
          "points and directions transform apart, and the projections map their volumes", transformLaws ]
        |> List.map (fun (name, body) -> name, law seed count body)
