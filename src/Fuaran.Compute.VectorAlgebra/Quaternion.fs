namespace Fuaran.Compute.VectorAlgebra

open Fuaran.Compute.Elementary

// ============================================================================
//  compute#9 — the quaternion (D1000009.1 items 2 and 7). Its product is the
//  geometric algebra's rotor product (D89) written out: the same four terms
//  for each output, in the same order, each a rounded product and then a
//  rounded sum or difference from `+0`, on the rotor's coefficients
//  `(W, −Z, Y, −X)`, so the two answer the same bits wherever the rotor's
//  answer is finite. The sine, cosine and arc tangent are
//  `Fuaran.Compute.Elementary`'s pinned ones; the one host call is the
//  correctly rounded square root.
// ============================================================================

/// Operations on `Quaternion`, `W + X i + Y j + Z k` (Hamilton), components in the order `W X Y Z`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Quaternion =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (q: Quaternion) : bool =
        Exact.finite ((q.W - q.W) + (q.X - q.X) + (q.Y - q.Y) + (q.Z - q.Z))

    /// Whether every component is zero or at least `2⁻⁵¹¹` in magnitude (`Exact.moderate`).
    let inline internal isModerate (q: Quaternion) : bool =
        Exact.moderate q.W
        && Exact.moderate q.X
        && Exact.moderate q.Y
        && Exact.moderate q.Z

    /// The identity rotation, `1`.
    let identity: Quaternion = { W = 1.0; X = 0.0; Y = 0.0; Z = 0.0 }

    let private toArray (q: Quaternion) : float[] = [| q.W; q.X; q.Y; q.Z |]

    let private ofArray (v: float[]) : Quaternion =
        { W = v[0]
          X = v[1]
          Y = v[2]
          Z = v[3] }

    let private times (s: float) (q: Quaternion) : Quaternion =
        { W = s * q.W
          X = s * q.X
          Y = s * q.Y
          Z = s * q.Z }

    /// The rotor product on the rotor's coefficients `a₀ = W`, `a₁₂ = −Z`, `a₁₃ = Y`, `a₂₃ = −X`: each output
    /// folded from `+0` over its four terms in the order of the geometric algebra's table (left blade, then
    /// right blade, ascending), and read back through the same map.
    let private productOf (a: Quaternion) (b: Quaternion) : Quaternion =
        let a0, a12, a13, a23 = a.W, -a.Z, a.Y, -a.X
        let b0, b12, b13, b23 = b.W, -b.Z, b.Y, -b.X
        let s = (((0.0 + a0 * b0) - a12 * b12) - a13 * b13) - a23 * b23
        let e12 = (((0.0 + a0 * b12) + a12 * b0) - a13 * b23) + a23 * b13
        let e13 = (((0.0 + a0 * b13) + a12 * b23) + a13 * b0) - a23 * b12
        let e23 = (((0.0 + a0 * b23) - a12 * b13) + a13 * b12) + a23 * b0

        { W = s; X = -e23; Y = e13; Z = -e12 }

    /// `productOf` in `Exact.Wide`, on the components `W X Y Z`, not yet placed: the same terms in the same
    /// order.
    let private wideProduct (a: Exact.Wide[]) (b: Exact.Wide[]) : Exact.Wide[] =
        let add, sub, mul, neg = Exact.wAdd, Exact.wSub, Exact.wMul, Exact.wNeg
        let zero = Exact.wideZero
        let a0, a12, a13, a23 = a[0], neg a[3], a[2], neg a[1]
        let b0, b12, b13, b23 = b[0], neg b[3], b[2], neg b[1]

        let s =
            sub (sub (sub (add zero (mul a0 b0)) (mul a12 b12)) (mul a13 b13)) (mul a23 b23)

        let e12 =
            add (sub (add (add zero (mul a0 b12)) (mul a12 b0)) (mul a13 b23)) (mul a23 b13)

        let e13 =
            sub (add (add (add zero (mul a0 b13)) (mul a12 b23)) (mul a13 b0)) (mul a23 b12)

        let e23 =
            add (add (sub (add zero (mul a0 b23)) (mul a12 b13)) (mul a13 b12)) (mul a23 b0)

        [| s; neg e23; e13; neg e12 |]

    let private wideOf (q: Quaternion) : Exact.Wide[] = Array.map Exact.wide (toArray q)

    /// `a b`, Hamilton's product, which applies `b` first as a rotation: the geometric algebra's rotor product
    /// term for term (module note), so `multiply` and `Rotor.compose` agree in every bit, zero signs included,
    /// wherever the rotor product's coefficients are finite. Where a product or a sum leaves the normal range on
    /// finite operands, the same terms are formed in `Exact.Wide` and placed once (D1000009.1 item 5).
    let multiply (a: Quaternion) (b: Quaternion) : Quaternion =
        let r = productOf a b

        if (isFinite r && isModerate a && isModerate b) || not (isFinite a && isFinite b) then
            r
        else
            ofArray (Array.map Exact.toFloat (wideProduct (wideOf a) (wideOf b)))

    /// `q̄ = W − X i − Y j − Z k`, exact: the rotor's reverse.
    let conjugate (q: Quaternion) : Quaternion =
        { W = q.W
          X = -q.X
          Y = -q.Y
          Z = -q.Z }

    /// `|q|`, scaled by the largest magnitude: `m √Σ(qᵢ/m)²`, folded in the order `W, X, Y, Z`.
    let norm (q: Quaternion) : float = Exact.norm (toArray q)

    /// `q / |q|`, as `(qᵢ/m) / √Σ(qⱼ/m)²` with `m` the largest magnitude. Refused for a component not finite
    /// and for the zero quaternion.
    let normalise (q: Quaternion) : Result<Quaternion, VectorError> =
        match Exact.unit (toArray q) with
        | Ok v -> Ok(ofArray v)
        | Error VectorError.ZeroVector -> Error VectorError.ZeroQuaternion
        | Error e -> Error e

    /// `q v q̄`, formed as `(q v) q̄` with `v` the pure quaternion `(0, v)`: the vector part of the answer. For
    /// a unit `q` this is the rotation `q` names; nothing is normalised, so another `q` also scales by `|q|²`.
    /// Both products are formed in the doubles where `q`, `v` and the intermediate `q v` are moderate and the
    /// answer finite; otherwise both are formed in `Exact.Wide`, the intermediate kept there, and the answer
    /// placed once, so an intermediate beyond the doubles' range loses nothing.
    let rotate (q: Quaternion) (v: Vec3) : Vec3 =
        let lifted: Quaternion = { W = 0.0; X = v.X; Y = v.Y; Z = v.Z }
        let p = productOf q lifted
        let r = productOf p (conjugate q)

        if
            (isFinite r && isFinite p && isModerate q && isModerate lifted && isModerate p)
            || not (isFinite q && isFinite lifted)
        then
            { X = r.X; Y = r.Y; Z = r.Z }
        else
            let w = wideProduct (wideProduct (wideOf q) (wideOf lifted)) (wideOf (conjugate q))

            { X = Exact.toFloat w[1]
              Y = Exact.toFloat w[2]
              Z = Exact.toFloat w[3] }

    let private matrixOf (q: Quaternion) : Mat3 =
        let w, x, y, z = q.W, q.X, q.Y, q.Z

        { M00 = ((w * w + x * x) - y * y) - z * z
          M10 = 2.0 * (x * y + w * z)
          M20 = 2.0 * (x * z - w * y)
          M01 = 2.0 * (x * y - w * z)
          M11 = ((w * w - x * x) + y * y) - z * z
          M21 = 2.0 * (y * z + w * x)
          M02 = 2.0 * (x * z + w * y)
          M12 = 2.0 * (y * z - w * x)
          M22 = ((w * w - x * x) - y * y) + z * z }

    /// `matrixOf` in `Exact.Wide`, each entry placed once: the same terms in the same order.
    let private wideMatrix (q: Quaternion) : Mat3 =
        let add, sub, mul = Exact.wAdd, Exact.wSub, Exact.wMul
        let w, x, y, z = Exact.wide q.W, Exact.wide q.X, Exact.wide q.Y, Exact.wide q.Z
        let two = Exact.wide 2.0
        let f = Exact.toFloat

        { M00 = f (sub (sub (add (mul w w) (mul x x)) (mul y y)) (mul z z))
          M10 = f (mul two (add (mul x y) (mul w z)))
          M20 = f (mul two (sub (mul x z) (mul w y)))
          M01 = f (mul two (sub (mul x y) (mul w z)))
          M11 = f (sub (add (sub (mul w w) (mul x x)) (mul y y)) (mul z z))
          M21 = f (mul two (add (mul y z) (mul w x)))
          M02 = f (mul two (add (mul x z) (mul w y)))
          M12 = f (mul two (sub (mul y z) (mul w x)))
          M22 = f (add (sub (sub (mul w w) (mul x x)) (mul y y)) (mul z z)) }

    /// The 3×3 matrix of `v ↦ q v q̄`: `|q|²` times the rotation `q` names, so a unit `q` gives the rotation
    /// matrix. Each diagonal entry is the four squares summed in the stated signs (`w² + x² − y² − z²` and its
    /// two permutations, left to right), each other entry twice a sum or difference of two products. Where a
    /// product or a sum leaves the normal range on a finite `q`, the same terms are formed in `Exact.Wide` and
    /// each entry placed once.
    let toMatrix (q: Quaternion) : Mat3 =
        let r = matrixOf q

        if (Mat3.isFinite r && isModerate q) || not (isFinite q) then
            r
        else
            wideMatrix q

    /// The quaternion of the rotation `m`, by Shepperd's choice of the largest of the trace and the three
    /// diagonal entries (the first in a tie, in that order), its root and three quotients. The sign is the
    /// geometric algebra's (D85 item 4): `W` not negative, and at a half turn the axis component of largest
    /// magnitude positive, the first in a tie. Refused for an entry not finite, a tolerance not finite or
    /// negative, and a matrix that is not a rotation within the tolerance: the largest magnitude of
    /// `mᵀm − I` above it, a determinant not positive, or a radicand not positive.
    let ofMatrix (tolerance: float) (m: Mat3) : Result<Quaternion, VectorError> =
        let a = Mat3.toArray m

        if not (Exact.finite tolerance) then
            Error(VectorError.NotFiniteParameter "tolerance")
        elif tolerance < 0.0 then
            Error(VectorError.InvalidParameter "tolerance")
        else
            match a |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
            | Some i -> Error(VectorError.NotFinite i)
            | None ->
                let gram =
                    Mat3.toArray (Mat3.sub (Mat3.multiply (Mat3.transpose m) m) Mat3.identity)

                let mutable worst = 0.0

                for i in 0 .. gram.Length - 1 do
                    let e = Exact.magnitude gram[i]

                    if e > worst then
                        worst <- e

                let det = Mat3.determinant m

                if not (worst <= tolerance) then
                    Error(VectorError.NotARotation("orthonormality", worst))
                elif not (det > 0.0) then
                    Error(VectorError.NotARotation("determinant", det))
                else
                    let trace = (m.M00 + m.M11) + m.M22

                    let choice =
                        [| trace; m.M00; m.M11; m.M22 |]
                        |> Array.mapi (fun i v -> i, v)
                        |> Array.fold (fun (bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, trace)
                        |> fst

                    let radicand =
                        match choice with
                        | 0 -> 1.0 + trace
                        | 1 -> ((1.0 + m.M00) - m.M11) - m.M22
                        | 2 -> ((1.0 - m.M00) + m.M11) - m.M22
                        | _ -> ((1.0 - m.M00) - m.M11) + m.M22

                    if not (radicand > 0.0) then
                        Error(VectorError.NotARotation("radicand", radicand))
                    else
                        let r = sqrt radicand
                        let big = 0.5 * r
                        let f = 0.5 / r

                        let q: Quaternion =
                            match choice with
                            | 0 ->
                                { W = big
                                  X = (m.M21 - m.M12) * f
                                  Y = (m.M02 - m.M20) * f
                                  Z = (m.M10 - m.M01) * f }
                            | 1 ->
                                { W = (m.M21 - m.M12) * f
                                  X = big
                                  Y = (m.M01 + m.M10) * f
                                  Z = (m.M02 + m.M20) * f }
                            | 2 ->
                                { W = (m.M02 - m.M20) * f
                                  X = (m.M01 + m.M10) * f
                                  Y = big
                                  Z = (m.M12 + m.M21) * f }
                            | _ ->
                                { W = (m.M10 - m.M01) * f
                                  X = (m.M02 + m.M20) * f
                                  Y = (m.M12 + m.M21) * f
                                  Z = big }

                        let negative =
                            if q.W <> 0.0 then
                                q.W < 0.0
                            else
                                // A half turn: the axis component of largest magnitude, the first in a tie.
                                let axis = [| q.X; q.Y; q.Z |]
                                let mutable best = 0

                                for i in 1..2 do
                                    if Exact.magnitude axis[i] > Exact.magnitude axis[best] then
                                        best <- i

                                axis[best] < 0.0

                        Ok(if negative then times -1.0 q else q)

    /// The unit quaternion of a rotation by `angle` radians counter-clockwise about `axis`, seen from its tip:
    /// `(cos ½θ, sin ½θ â)`, the axis normalised as `Vec3.normalise` does and the pinned sine and cosine of
    /// `0.5 × angle` asked once. Refused for an angle not finite and for an axis not finite or zero.
    let ofAxisAngle (axis: Vec3) (angle: float) : Result<Quaternion, VectorError> =
        if not (Exact.finite angle) then
            Error(VectorError.NotFiniteParameter "angle")
        else
            Vec3.normalise axis
            |> Result.map (fun a ->
                let struct (s, c) = Elementary.sinCos (0.5 * angle)

                { W = c
                  X = s * a.X
                  Y = s * a.Y
                  Z = s * a.Z })

    /// The axis and the angle of the rotation `q` names: the axis its vector part normalised, the angle
    /// `2 atan2(|v|, W)` in `[0, 2π]`, the pinned arc tangent; never replaced by the shorter way round.
    /// Refused for a component not finite and for a zero vector part, whose rotation has no axis.
    let toAxisAngle (q: Quaternion) : Result<Vec3 * float, VectorError> =
        match toArray q |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
        | Some i -> Error(VectorError.NotFinite i)
        | None ->
            let v: Vec3 = { X = q.X; Y = q.Y; Z = q.Z }

            match Vec3.normalise v with
            | Error _ -> Error VectorError.NoAxis
            | Ok axis -> Ok(axis, 2.0 * Elementary.atan2 (Vec3.norm v) q.W)

    /// The rotation a fraction `t` of the way from `a` to `b` along the shorter arc: both normalised first,
    /// since only a quaternion's direction names a rotation; `b` negated where `a · b < 0`; the arc
    /// `φ = 2 atan2(|a − b|, |a + b|)`; and the answer `(sin((1 − t)φ) a + sin(tφ) b) / sin φ`, each
    /// coefficient one quotient and each component two rounded products and their sum. `a` where `φ = 0`.
    /// Refused for `t` not finite or outside `[0, 1]` and for a quaternion not finite or zero.
    let slerp (t: float) (a: Quaternion) (b: Quaternion) : Result<Quaternion, VectorError> =
        if not (Exact.finite t) then
            Error(VectorError.NotFiniteParameter "t")
        elif t < 0.0 || t > 1.0 then
            Error(VectorError.InvalidParameter "t")
        else
            match toArray a |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
            | Some i -> Error(VectorError.NotFinite i)
            | None ->
                match toArray b |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
                | Some i -> Error(VectorError.NotFinite(4 + i))
                | None ->
                    match normalise a, normalise b with
                    | Error e, _
                    | _, Error e -> Error e
                    | Ok p, Ok q0 ->
                        let d = (((0.0 + p.W * q0.W) + p.X * q0.X) + p.Y * q0.Y) + p.Z * q0.Z
                        let q = if d < 0.0 then times -1.0 q0 else q0
                        let pa, qa = toArray p, toArray q
                        let apart = Exact.norm (Array.map2 (fun x y -> x - y) pa qa)
                        let together = Exact.norm (Array.map2 (fun x y -> x + y) pa qa)
                        let phi = 2.0 * Elementary.atan2 apart together

                        if phi = 0.0 then
                            Ok p
                        else
                            let s = Elementary.sin phi
                            let ka = Elementary.sin ((1.0 - t) * phi) / s
                            let kb = Elementary.sin (t * phi) / s
                            Ok(ofArray (Array.map2 (fun x y -> ka * x + kb * y) pa qa))
