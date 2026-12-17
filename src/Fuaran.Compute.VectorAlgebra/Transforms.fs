namespace Fuaran.Compute.VectorAlgebra

open Fuaran.Compute.Elementary

// ============================================================================
//  compute#9 — affine and projective transforms (D1000009.1 item 8), as
//  homogeneous matrices acting on column vectors on the left: a `Mat3` in two
//  dimensions, a `Mat4` in three, the translation in the last column. A POINT
//  and a DIRECTION transform differently and are kept apart: `point` gives the
//  point the weight one, transforms it and divides by the weight it lands
//  with; `direction` reads only the linear part, so no translation and no
//  projection reaches it. A camera looks down `−Z` with `Y` up; a projection
//  maps the near plane to depth 0 and the far plane to depth 1. Every entry a
//  projection forms from its parameters is a ratio, so each is refused by name
//  where it is not finite or falls below the least normal double, never
//  answered as an infinity or a subnormal that kept no relative accuracy.
// ============================================================================

/// The checks a transform's entries are held to.
module internal Entries =

    /// The first entry of a column-major `n`×`n` array that is not finite, or, where `strict`, non-zero below
    /// the least normal double, as its row and column.
    let firstOutOfRange (strict: bool) (n: int) (entries: float[]) : (int * int) option =
        entries
        |> Array.tryFindIndex (fun x ->
            not (Exact.finite x)
            || (strict && x <> 0.0 && Exact.magnitude x < Exact.leastNormal))
        |> Option.map (fun index -> index % n, index / n)

    /// The first of named parameters that is not finite.
    let firstNotFinite (parameters: (string * float) list) : string option =
        parameters
        |> List.tryFind (fun (_, x) -> not (Exact.finite x))
        |> Option.map fst

/// Transforms of the plane, as 3×3 homogeneous matrices (`Mat3`): the translation in the last column.
[<RequireQualifiedAccess>]
module Transform2 =

    let private ranged (strict: bool) (m: Mat3) : Result<Mat3, VectorError> =
        match Entries.firstOutOfRange strict 3 (Mat3.toArray m) with
        | Some(r, c) -> Error(VectorError.EntryOutOfRange(r, c))
        | None -> Ok m

    /// The translation by `offset`: the identity with `offset` in the last column.
    let translation (offset: Vec2) : Mat3 =
        { Mat3.identity with
            M02 = offset.X
            M12 = offset.Y }

    /// The rotation by `angle` radians counter-clockwise, from `x` towards `y`, about the origin: the pinned
    /// sine and cosine of `angle`, asked once. Refused for an angle not finite.
    let rotation (angle: float) : Result<Mat3, VectorError> =
        if not (Exact.finite angle) then
            Error(VectorError.NotFiniteParameter "angle")
        else
            let struct (s, c) = Elementary.sinCos angle

            Ok
                { Mat3.identity with
                    M00 = c
                    M10 = s
                    M01 = -s
                    M11 = c }

    /// The scale by `factors`, one for each axis, about the origin: a diagonal matrix. A factor may be any
    /// number, negative (a reflection) or zero (a projection onto an axis) included.
    let scale (factors: Vec2) : Mat3 =
        { Mat3.identity with
            M00 = factors.X
            M11 = factors.Y }

    /// The shear `x' = x + kx y`, `y' = ky x + y`: the identity with `kx` at row 0, column 1 and `ky` at row 1,
    /// column 0.
    let shear (kx: float) (ky: float) : Mat3 =
        { Mat3.identity with
            M01 = kx
            M10 = ky }

    /// The orthographic projection of the rectangle `[left, right] × [bottom, top]` onto `[−1, 1]²`. Each
    /// extent is formed from halves (`right/2 − left/2`), which no finite bounds overflow, and each entry is
    /// one quotient. Refused for a bound not finite, equal bounds, and an entry not finite or below the
    /// least normal double.
    let orthographic (left: float) (right: float) (bottom: float) (top: float) : Result<Mat3, VectorError> =
        match Entries.firstNotFinite [ "left", left; "right", right; "bottom", bottom; "top", top ] with
        | Some name -> Error(VectorError.NotFiniteParameter name)
        | None ->
            if left = right || bottom = top then
                Error VectorError.DegenerateVolume
            else
                let hw = 0.5 * right - 0.5 * left
                let hh = 0.5 * top - 0.5 * bottom

                ranged
                    true
                    { Mat3.identity with
                        M00 = 1.0 / hw
                        M11 = 1.0 / hh
                        M02 = -(0.5 * right + 0.5 * left) / hw
                        M12 = -(0.5 * top + 0.5 * bottom) / hh }

    /// The point `p` transformed: `m (p, 1)` as `Mat3.apply` forms it, divided by the weight it lands with.
    /// Refused for an entry or a coordinate not finite (indexed over `m`'s entries, then `p`'s), a weight of
    /// zero (the point lies at infinity), and a coordinate beyond the largest double.
    let point (m: Mat3) (p: Vec2) : Result<Vec2, VectorError> =
        match
            Array.append (Mat3.toArray m) [| p.X; p.Y |]
            |> Array.tryFindIndex (fun x -> not (Exact.finite x))
        with
        | Some i -> Error(VectorError.NotFinite i)
        | None ->
            let h = Mat3.apply m { X = p.X; Y = p.Y; Z = 1.0 }

            if h.Z = 0.0 then
                Error VectorError.PointAtInfinity
            else
                let x, y = h.X / h.Z, h.Y / h.Z

                if not (Exact.finite x) then
                    Error(VectorError.PointOutOfRange 0)
                elif not (Exact.finite y) then
                    Error(VectorError.PointOutOfRange 1)
                else
                    Ok { X = x; Y = y }

    /// The direction `d` transformed: the upper-left 2×2 of `m` applied as `Mat2.apply` forms it. No
    /// translation and no projection reaches a direction.
    let direction (m: Mat3) (d: Vec2) : Vec2 =
        Mat2.apply
            { M00 = m.M00
              M10 = m.M10
              M01 = m.M01
              M11 = m.M11 }
            d

/// Transforms of space, as 4×4 homogeneous matrices (`Mat4`): the translation in the last column, the last
/// row `0 0 0 1` for an affine one.
[<RequireQualifiedAccess>]
module Transform3 =

    let private ranged (strict: bool) (m: Mat4) : Result<Mat4, VectorError> =
        match Entries.firstOutOfRange strict 4 (Mat4.toArray m) with
        | Some(r, c) -> Error(VectorError.EntryOutOfRange(r, c))
        | None -> Ok m

    /// The translation by `offset`: the identity with `offset` in the last column.
    let translation (offset: Vec3) : Mat4 =
        { Mat4.identity with
            M03 = offset.X
            M13 = offset.Y
            M23 = offset.Z }

    /// The rotation matrix of `q`, `Quaternion.toMatrix`, as a 4×4 with no translation: `|q|²` times the
    /// rotation for a `q` that is not a unit.
    let ofQuaternion (q: Quaternion) : Mat4 =
        let r = Quaternion.toMatrix q

        { Mat4.identity with
            M00 = r.M00
            M10 = r.M10
            M20 = r.M20
            M01 = r.M01
            M11 = r.M11
            M21 = r.M21
            M02 = r.M02
            M12 = r.M12
            M22 = r.M22 }

    /// The rotation by `angle` radians counter-clockwise about `axis` through the origin, seen from its tip:
    /// `ofQuaternion` of `Quaternion.ofAxisAngle`. Refused for an angle not finite and an axis not finite or
    /// zero.
    let rotation (axis: Vec3) (angle: float) : Result<Mat4, VectorError> =
        Quaternion.ofAxisAngle axis angle |> Result.map ofQuaternion

    /// The scale by `factors`, one for each axis, about the origin: a diagonal matrix. A factor may be any
    /// number, negative (a reflection) or zero included.
    let scale (factors: Vec3) : Mat4 =
        { Mat4.identity with
            M00 = factors.X
            M11 = factors.Y
            M22 = factors.Z }

    /// The shear `x' = x + xy y + xz z`, `y' = yx x + y + yz z`, `z' = zx x + zy y + z`: the identity with each
    /// factor at its row and column.
    let shear (xy: float) (xz: float) (yx: float) (yz: float) (zx: float) (zy: float) : Mat4 =
        { Mat4.identity with
            M01 = xy
            M02 = xz
            M10 = yx
            M12 = yz
            M20 = zx
            M21 = zy }

    /// The view from `eye` towards `target` with `up` above: right-handed, the camera looking down `−Z` with
    /// `Y` up. Its rows are `s`, `u` and `−f`, with `f` the unit vector from the eye to the target (formed from
    /// halves where the difference overflows), `s = f × up` normalised and `u = s × f`; its last column takes
    /// the eye to the origin, `(−s·eye, −u·eye, f·eye)`. Refused for a coordinate not finite (indexed over
    /// `eye`, `target`, `up`), an eye at its target or an `up` parallel to the view or zero, and an entry beyond
    /// the largest double.
    let lookAt (eye: Vec3) (target: Vec3) (up: Vec3) : Result<Mat4, VectorError> =
        let all = [| eye.X; eye.Y; eye.Z; target.X; target.Y; target.Z; up.X; up.Y; up.Z |]

        match all |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
        | Some i -> Error(VectorError.NotFinite i)
        | None ->
            let d = Vec3.sub target eye

            let d =
                if Exact.finite d.X && Exact.finite d.Y && Exact.finite d.Z then
                    d
                else
                    Vec3.sub (Vec3.scale 0.5 target) (Vec3.scale 0.5 eye)

            match Vec3.normalise d with
            | Error _ -> Error VectorError.DegenerateView
            | Ok f ->
                match Vec3.normalise (Vec3.cross f up) with
                | Error _ -> Error VectorError.DegenerateView
                | Ok s ->
                    let u = Vec3.cross s f

                    ranged
                        false
                        { M00 = s.X
                          M10 = u.X
                          M20 = -f.X
                          M30 = 0.0
                          M01 = s.Y
                          M11 = u.Y
                          M21 = -f.Y
                          M31 = 0.0
                          M02 = s.Z
                          M12 = u.Z
                          M22 = -f.Z
                          M32 = 0.0
                          M03 = -(Vec3.dot s eye)
                          M13 = -(Vec3.dot u eye)
                          M23 = Vec3.dot f eye
                          M33 = 1.0 }

    /// The perspective projection with vertical field of view `fovY` radians, width over height `aspect`, and
    /// the planes `z = −near` and `z = −far` mapped to depths 0 and 1: `f = cos ½fovY / sin ½fovY` (the pinned
    /// sine and cosine), `f / aspect` and `f` on the diagonal, `far / (near − far)` and `near` times that in
    /// the third row, `−1` at row 3, column 2. Refused for a parameter not finite, `fovY` outside `(0, π)`,
    /// `aspect` or `near` not positive, `far` not above `near`, and an entry not finite or below the least
    /// normal double.
    let perspective (fovY: float) (aspect: float) (near: float) (far: float) : Result<Mat4, VectorError> =
        match Entries.firstNotFinite [ "fovY", fovY; "aspect", aspect; "near", near; "far", far ] with
        | Some name -> Error(VectorError.NotFiniteParameter name)
        | None ->
            if not (fovY > 0.0 && fovY < 3.141592653589793) then
                Error(VectorError.InvalidParameter "fovY")
            elif not (aspect > 0.0) then
                Error(VectorError.InvalidParameter "aspect")
            elif not (near > 0.0) then
                Error(VectorError.InvalidParameter "near")
            elif not (far > near) then
                Error(VectorError.InvalidParameter "far")
            else
                let struct (s, c) = Elementary.sinCos (0.5 * fovY)
                let f = c / s
                let depth = far / (near - far)

                ranged
                    true
                    { M00 = f / aspect
                      M10 = 0.0
                      M20 = 0.0
                      M30 = 0.0
                      M01 = 0.0
                      M11 = f
                      M21 = 0.0
                      M31 = 0.0
                      M02 = 0.0
                      M12 = 0.0
                      M22 = depth
                      M32 = -1.0
                      M03 = 0.0
                      M13 = 0.0
                      M23 = near * depth
                      M33 = 0.0 }

    /// The orthographic projection of the box `[left, right] × [bottom, top]` onto `[−1, 1]²`, the planes
    /// `z = −near` and `z = −far` mapped to depths 0 and 1. Each extent is formed from halves
    /// (`right/2 − left/2`), which no finite bounds overflow, and each entry is one quotient. Refused for a
    /// bound not finite, equal bounds, and an entry not finite or below the least normal double.
    let orthographic
        (left: float)
        (right: float)
        (bottom: float)
        (top: float)
        (near: float)
        (far: float)
        : Result<Mat4, VectorError> =
        match
            Entries.firstNotFinite
                [ "left", left
                  "right", right
                  "bottom", bottom
                  "top", top
                  "near", near
                  "far", far ]
        with
        | Some name -> Error(VectorError.NotFiniteParameter name)
        | None ->
            if left = right || bottom = top || near = far then
                Error VectorError.DegenerateVolume
            else
                let hw = 0.5 * right - 0.5 * left
                let hh = 0.5 * top - 0.5 * bottom
                let hd = 0.5 * near - 0.5 * far

                ranged
                    true
                    { Mat4.identity with
                        M00 = 1.0 / hw
                        M11 = 1.0 / hh
                        M22 = 0.5 / hd
                        M03 = -(0.5 * right + 0.5 * left) / hw
                        M13 = -(0.5 * top + 0.5 * bottom) / hh
                        M23 = (0.5 * near) / hd }

    /// The point `p` transformed: `m (p, 1)` as `Mat4.apply` forms it, divided by the weight it lands with.
    /// Refused for an entry or a coordinate not finite (indexed over `m`'s entries, then `p`'s), a weight of
    /// zero (the point lies at infinity), and a coordinate beyond the largest double.
    let point (m: Mat4) (p: Vec3) : Result<Vec3, VectorError> =
        match
            Array.append (Mat4.toArray m) [| p.X; p.Y; p.Z |]
            |> Array.tryFindIndex (fun x -> not (Exact.finite x))
        with
        | Some i -> Error(VectorError.NotFinite i)
        | None ->
            let h = Mat4.apply m { X = p.X; Y = p.Y; Z = p.Z; W = 1.0 }

            if h.W = 0.0 then
                Error VectorError.PointAtInfinity
            else
                let c = [| h.X / h.W; h.Y / h.W; h.Z / h.W |]

                match c |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
                | Some i -> Error(VectorError.PointOutOfRange i)
                | None -> Ok { X = c[0]; Y = c[1]; Z = c[2] }

    /// The direction `d` transformed: the upper-left 3×3 of `m` applied as `Mat3.apply` forms it. No
    /// translation and no projection reaches a direction.
    let direction (m: Mat4) (d: Vec3) : Vec3 =
        Mat3.apply
            { M00 = m.M00
              M10 = m.M10
              M20 = m.M20
              M01 = m.M01
              M11 = m.M11
              M21 = m.M21
              M02 = m.M02
              M12 = m.M12
              M22 = m.M22 }
            d
