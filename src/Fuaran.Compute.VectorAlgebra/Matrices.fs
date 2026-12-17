namespace Fuaran.Compute.VectorAlgebra

// ============================================================================
//  compute#9 — the matrices (D1000009.1 items 3 to 6). GENERATED in its
//  regular parts (the entries of each size written out, column by column) and
//  reviewed as written. A matrix acts on column vectors on the left; `toArray`
//  and `ofArray` list its entries column by column. The sum, the difference, a
//  multiple and the transpose are one IEEE operation an entry, or a copy. A
//  product is a sum of rounded products folded from `+0`, `k` ascending; where
//  one overflows on finite operands it is formed again under `2⁻⁵¹⁴` on both
//  operands and brought back. The determinant and the inverse are formed on the
//  matrix with each column scaled exactly by the power of two that puts its
//  largest magnitude in `[1, 2)`, so no intermediate leaves the range of the
//  doubles, and the scales are restored once at the end.
// ============================================================================

/// Operations on `Mat2`, a 2×2 matrix acting on column vectors on the left, its entries listed column by
/// column.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Mat2 =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (m: Mat2) : bool =
        Exact.finite ((m.M00 - m.M00) + (m.M10 - m.M10) + (m.M01 - m.M01) + (m.M11 - m.M11))

    /// The 2×2 identity.
    let identity: Mat2 =
        { M00 = 1.0
          M10 = 0.0
          M01 = 0.0
          M11 = 1.0 }

    let internal ofEntries (a: float[]) : Mat2 =
        { M00 = a[0]
          M10 = a[1]
          M01 = a[2]
          M11 = a[3] }

    /// The 4 entries, column by column: the entry of row `r` and column `c` at `2 * c + r`.
    let toArray (m: Mat2) : float[] = [| m.M00; m.M10; m.M01; m.M11 |]

    /// The matrix of 4 entries listed column by column. Refused for another number of entries.
    let ofArray (entries: float[]) : Result<Mat2, VectorError> =
        if entries.Length = 4 then
            Ok(ofEntries entries)
        else
            Error(VectorError.WrongLength(4, entries.Length))

    /// `a + b`, one rounded sum an entry.
    let add (a: Mat2) (b: Mat2) : Mat2 =
        { M00 = a.M00 + b.M00
          M10 = a.M10 + b.M10
          M01 = a.M01 + b.M01
          M11 = a.M11 + b.M11 }

    /// `a − b`, one rounded difference an entry.
    let sub (a: Mat2) (b: Mat2) : Mat2 =
        { M00 = a.M00 - b.M00
          M10 = a.M10 - b.M10
          M01 = a.M01 - b.M01
          M11 = a.M11 - b.M11 }

    /// `s m`, one rounded product an entry.
    let scale (s: float) (m: Mat2) : Mat2 =
        { M00 = s * m.M00
          M10 = s * m.M10
          M01 = s * m.M01
          M11 = s * m.M11 }

    /// `mᵀ`, a copy.
    let transpose (m: Mat2) : Mat2 =
        { M00 = m.M00
          M10 = m.M01
          M01 = m.M10
          M11 = m.M11 }

    let private productOf (a: Mat2) (b: Mat2) : Mat2 =
        { M00 = (0.0 + a.M00 * b.M00) + a.M01 * b.M10
          M10 = (0.0 + a.M10 * b.M00) + a.M11 * b.M10
          M01 = (0.0 + a.M00 * b.M01) + a.M01 * b.M11
          M11 = (0.0 + a.M10 * b.M01) + a.M11 * b.M11 }

    /// `a b`, which applies `b` first: each entry `(r, c)` folded from `+0` over `k` ascending, the product
    /// `a[r,k] · b[k,c]` rounded and then the sum. An entry whose product overflows on finite operands is
    /// answered by the shrunk form (module note).
    let multiply (a: Mat2) (b: Mat2) : Mat2 =
        let r = productOf a b

        if isFinite r || not (isFinite a && isFinite b) then
            r
        else
            ofEntries (Exact.pick (toArray r) (toArray (productOf (scale Exact.shrink a) (scale Exact.shrink b))))

    let private applyOf (m: Mat2) (v: Vec2) : Vec2 =
        { X = (0.0 + m.M00 * v.X) + m.M01 * v.Y
          Y = (0.0 + m.M10 * v.X) + m.M11 * v.Y }

    let private vector (v: Vec2) : float[] = [| v.X; v.Y |]

    /// `m v`: each component `r` folded from `+0` over `k` ascending, the product `m[r,k] · v[k]` rounded and
    /// then the sum. A component whose product overflows on finite operands is answered by the shrunk form.
    let apply (m: Mat2) (v: Vec2) : Vec2 =
        let r = applyOf m v

        if Vec2.isFinite r || not (isFinite m && Vec2.isFinite v) then
            r
        else
            let s =
                Exact.pick (vector r) (vector (applyOf (scale Exact.shrink m) (Vec2.scale Exact.shrink v)))

            { X = s[0]; Y = s[1] }

    /// The determinant of a column-major 2×2: `m00 m11 − m01 m10`, two rounded products and their difference.
    let private detOf (a: float[]) : float = a[0] * a[3] - a[2] * a[1]

    /// The adjugate of a column-major 2×2, column-major: exact negations and copies.
    let private adjugateOf (a: float[]) : float[] = [| a[3]; -a[1]; -a[2]; a[0] |]

    /// The determinant, formed on the matrix with each column scaled exactly by the power of two that puts
    /// its largest magnitude in `[1, 2)`, and the scales restored once (`Exact.ldexp`): no intermediate
    /// leaves the range of the doubles, an answer among the subnormals is rounded once there, and an answer
    /// beyond the largest double is an infinity. A matrix with an entry not finite answers the same formula
    /// on its entries as given.
    let determinant (m: Mat2) : float =
        let a = toArray m

        if isFinite m then
            let scales, s = Exact.scaleColumns 2 a
            Exact.ldexp (detOf s) (-(Array.fold (+) 0 scales))
        else
            detOf a

    /// `m⁻¹`, the adjugate over the determinant, both formed on the column-scaled matrix as `determinant`
    /// forms them; each entry the one rounded quotient of the two brought to `[1, 2)`, the row's scale then
    /// restored once. Refused for an entry not finite, a determinant that is exactly zero, and an entry of
    /// the inverse beyond the largest double.
    let inverse (m: Mat2) : Result<Mat2, VectorError> =
        let a = toArray m

        match a |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
        | Some i -> Error(VectorError.NotFinite i)
        | None ->
            let scales, s = Exact.scaleColumns 2 a
            let det = detOf s

            if det = 0.0 then
                Error VectorError.Singular
            else
                let adjugate = adjugateOf s

                let entries =
                    Array.init 4 (fun index -> Exact.quotient adjugate[index] det scales[index % 2])

                match entries |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
                | Some index -> Error(VectorError.InverseOverflow(index % 2, index / 2))
                | None -> Ok(ofEntries entries)

/// Operations on `Mat3`, a 3×3 matrix acting on column vectors on the left, its entries listed column by
/// column.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Mat3 =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (m: Mat3) : bool =
        Exact.finite (
            (m.M00 - m.M00)
            + (m.M10 - m.M10)
            + (m.M20 - m.M20)
            + (m.M01 - m.M01)
            + (m.M11 - m.M11)
            + (m.M21 - m.M21)
            + (m.M02 - m.M02)
            + (m.M12 - m.M12)
            + (m.M22 - m.M22)
        )

    /// The 3×3 identity.
    let identity: Mat3 =
        { M00 = 1.0
          M10 = 0.0
          M20 = 0.0
          M01 = 0.0
          M11 = 1.0
          M21 = 0.0
          M02 = 0.0
          M12 = 0.0
          M22 = 1.0 }

    let internal ofEntries (a: float[]) : Mat3 =
        { M00 = a[0]
          M10 = a[1]
          M20 = a[2]
          M01 = a[3]
          M11 = a[4]
          M21 = a[5]
          M02 = a[6]
          M12 = a[7]
          M22 = a[8] }

    /// The 9 entries, column by column: the entry of row `r` and column `c` at `3 * c + r`.
    let toArray (m: Mat3) : float[] =
        [| m.M00; m.M10; m.M20; m.M01; m.M11; m.M21; m.M02; m.M12; m.M22 |]

    /// The matrix of 9 entries listed column by column. Refused for another number of entries.
    let ofArray (entries: float[]) : Result<Mat3, VectorError> =
        if entries.Length = 9 then
            Ok(ofEntries entries)
        else
            Error(VectorError.WrongLength(9, entries.Length))

    /// `a + b`, one rounded sum an entry.
    let add (a: Mat3) (b: Mat3) : Mat3 =
        { M00 = a.M00 + b.M00
          M10 = a.M10 + b.M10
          M20 = a.M20 + b.M20
          M01 = a.M01 + b.M01
          M11 = a.M11 + b.M11
          M21 = a.M21 + b.M21
          M02 = a.M02 + b.M02
          M12 = a.M12 + b.M12
          M22 = a.M22 + b.M22 }

    /// `a − b`, one rounded difference an entry.
    let sub (a: Mat3) (b: Mat3) : Mat3 =
        { M00 = a.M00 - b.M00
          M10 = a.M10 - b.M10
          M20 = a.M20 - b.M20
          M01 = a.M01 - b.M01
          M11 = a.M11 - b.M11
          M21 = a.M21 - b.M21
          M02 = a.M02 - b.M02
          M12 = a.M12 - b.M12
          M22 = a.M22 - b.M22 }

    /// `s m`, one rounded product an entry.
    let scale (s: float) (m: Mat3) : Mat3 =
        { M00 = s * m.M00
          M10 = s * m.M10
          M20 = s * m.M20
          M01 = s * m.M01
          M11 = s * m.M11
          M21 = s * m.M21
          M02 = s * m.M02
          M12 = s * m.M12
          M22 = s * m.M22 }

    /// `mᵀ`, a copy.
    let transpose (m: Mat3) : Mat3 =
        { M00 = m.M00
          M10 = m.M01
          M20 = m.M02
          M01 = m.M10
          M11 = m.M11
          M21 = m.M12
          M02 = m.M20
          M12 = m.M21
          M22 = m.M22 }

    let private productOf (a: Mat3) (b: Mat3) : Mat3 =
        { M00 = ((0.0 + a.M00 * b.M00) + a.M01 * b.M10) + a.M02 * b.M20
          M10 = ((0.0 + a.M10 * b.M00) + a.M11 * b.M10) + a.M12 * b.M20
          M20 = ((0.0 + a.M20 * b.M00) + a.M21 * b.M10) + a.M22 * b.M20
          M01 = ((0.0 + a.M00 * b.M01) + a.M01 * b.M11) + a.M02 * b.M21
          M11 = ((0.0 + a.M10 * b.M01) + a.M11 * b.M11) + a.M12 * b.M21
          M21 = ((0.0 + a.M20 * b.M01) + a.M21 * b.M11) + a.M22 * b.M21
          M02 = ((0.0 + a.M00 * b.M02) + a.M01 * b.M12) + a.M02 * b.M22
          M12 = ((0.0 + a.M10 * b.M02) + a.M11 * b.M12) + a.M12 * b.M22
          M22 = ((0.0 + a.M20 * b.M02) + a.M21 * b.M12) + a.M22 * b.M22 }

    /// `a b`, which applies `b` first: each entry `(r, c)` folded from `+0` over `k` ascending, the product
    /// `a[r,k] · b[k,c]` rounded and then the sum. An entry whose product overflows on finite operands is
    /// answered by the shrunk form (module note).
    let multiply (a: Mat3) (b: Mat3) : Mat3 =
        let r = productOf a b

        if isFinite r || not (isFinite a && isFinite b) then
            r
        else
            ofEntries (Exact.pick (toArray r) (toArray (productOf (scale Exact.shrink a) (scale Exact.shrink b))))

    let private applyOf (m: Mat3) (v: Vec3) : Vec3 =
        { X = ((0.0 + m.M00 * v.X) + m.M01 * v.Y) + m.M02 * v.Z
          Y = ((0.0 + m.M10 * v.X) + m.M11 * v.Y) + m.M12 * v.Z
          Z = ((0.0 + m.M20 * v.X) + m.M21 * v.Y) + m.M22 * v.Z }

    let private vector (v: Vec3) : float[] = [| v.X; v.Y; v.Z |]

    /// `m v`: each component `r` folded from `+0` over `k` ascending, the product `m[r,k] · v[k]` rounded and
    /// then the sum. A component whose product overflows on finite operands is answered by the shrunk form.
    let apply (m: Mat3) (v: Vec3) : Vec3 =
        let r = applyOf m v

        if Vec3.isFinite r || not (isFinite m && Vec3.isFinite v) then
            r
        else
            let s =
                Exact.pick (vector r) (vector (applyOf (scale Exact.shrink m) (Vec3.scale Exact.shrink v)))

            { X = s[0]; Y = s[1]; Z = s[2] }

    /// `x × y` of two columns of a column-major 3×3, at offsets `i` and `j`, as `Vec3.cross` forms it.
    let private crossAt (a: float[]) (i: int) (j: int) : float[] =
        [| a[i + 1] * a[j + 2] - a[i + 2] * a[j + 1]
           a[i + 2] * a[j] - a[i] * a[j + 2]
           a[i] * a[j + 1] - a[i + 1] * a[j] |]

    /// The determinant of a column-major 3×3: the triple product `c₀ · (c₁ × c₂)`, the cross product as
    /// `Vec3.cross` forms it and the dot product folded from `+0` in the order `x, y, z`.
    let private detOf (a: float[]) : float =
        let c = crossAt a 3 6
        ((0.0 + a[0] * c[0]) + a[1] * c[1]) + a[2] * c[2]

    /// The adjugate of a column-major 3×3, column-major: its rows are `c₁ × c₂`, `c₂ × c₀` and `c₀ × c₁`.
    let private adjugateOf (a: float[]) : float[] =
        let rows = [| crossAt a 3 6; crossAt a 6 0; crossAt a 0 3 |]
        Array.init 9 (fun index -> rows[index % 3][index / 3])

    /// The determinant, formed on the matrix with each column scaled exactly by the power of two that puts
    /// its largest magnitude in `[1, 2)`, and the scales restored once (`Exact.ldexp`): no intermediate
    /// leaves the range of the doubles, an answer among the subnormals is rounded once there, and an answer
    /// beyond the largest double is an infinity. A matrix with an entry not finite answers the same formula
    /// on its entries as given.
    let determinant (m: Mat3) : float =
        let a = toArray m

        if isFinite m then
            let scales, s = Exact.scaleColumns 3 a
            Exact.ldexp (detOf s) (-(Array.fold (+) 0 scales))
        else
            detOf a

    /// `m⁻¹`, the adjugate over the determinant, both formed on the column-scaled matrix as `determinant`
    /// forms them; each entry the one rounded quotient of the two brought to `[1, 2)`, the row's scale then
    /// restored once. Refused for an entry not finite, a determinant that is exactly zero, and an entry of
    /// the inverse beyond the largest double.
    let inverse (m: Mat3) : Result<Mat3, VectorError> =
        let a = toArray m

        match a |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
        | Some i -> Error(VectorError.NotFinite i)
        | None ->
            let scales, s = Exact.scaleColumns 3 a
            let det = detOf s

            if det = 0.0 then
                Error VectorError.Singular
            else
                let adjugate = adjugateOf s

                let entries =
                    Array.init 9 (fun index -> Exact.quotient adjugate[index] det scales[index % 3])

                match entries |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
                | Some index -> Error(VectorError.InverseOverflow(index % 3, index / 3))
                | None -> Ok(ofEntries entries)

/// Operations on `Mat4`, a 4×4 matrix acting on column vectors on the left, its entries listed column by
/// column.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Mat4 =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (m: Mat4) : bool =
        Exact.finite (
            (m.M00 - m.M00)
            + (m.M10 - m.M10)
            + (m.M20 - m.M20)
            + (m.M30 - m.M30)
            + (m.M01 - m.M01)
            + (m.M11 - m.M11)
            + (m.M21 - m.M21)
            + (m.M31 - m.M31)
            + (m.M02 - m.M02)
            + (m.M12 - m.M12)
            + (m.M22 - m.M22)
            + (m.M32 - m.M32)
            + (m.M03 - m.M03)
            + (m.M13 - m.M13)
            + (m.M23 - m.M23)
            + (m.M33 - m.M33)
        )

    /// The 4×4 identity.
    let identity: Mat4 =
        { M00 = 1.0
          M10 = 0.0
          M20 = 0.0
          M30 = 0.0
          M01 = 0.0
          M11 = 1.0
          M21 = 0.0
          M31 = 0.0
          M02 = 0.0
          M12 = 0.0
          M22 = 1.0
          M32 = 0.0
          M03 = 0.0
          M13 = 0.0
          M23 = 0.0
          M33 = 1.0 }

    let internal ofEntries (a: float[]) : Mat4 =
        { M00 = a[0]
          M10 = a[1]
          M20 = a[2]
          M30 = a[3]
          M01 = a[4]
          M11 = a[5]
          M21 = a[6]
          M31 = a[7]
          M02 = a[8]
          M12 = a[9]
          M22 = a[10]
          M32 = a[11]
          M03 = a[12]
          M13 = a[13]
          M23 = a[14]
          M33 = a[15] }

    /// The 16 entries, column by column: the entry of row `r` and column `c` at `4 * c + r`.
    let toArray (m: Mat4) : float[] =
        [| m.M00
           m.M10
           m.M20
           m.M30
           m.M01
           m.M11
           m.M21
           m.M31
           m.M02
           m.M12
           m.M22
           m.M32
           m.M03
           m.M13
           m.M23
           m.M33 |]

    /// The matrix of 16 entries listed column by column. Refused for another number of entries.
    let ofArray (entries: float[]) : Result<Mat4, VectorError> =
        if entries.Length = 16 then
            Ok(ofEntries entries)
        else
            Error(VectorError.WrongLength(16, entries.Length))

    /// `a + b`, one rounded sum an entry.
    let add (a: Mat4) (b: Mat4) : Mat4 =
        { M00 = a.M00 + b.M00
          M10 = a.M10 + b.M10
          M20 = a.M20 + b.M20
          M30 = a.M30 + b.M30
          M01 = a.M01 + b.M01
          M11 = a.M11 + b.M11
          M21 = a.M21 + b.M21
          M31 = a.M31 + b.M31
          M02 = a.M02 + b.M02
          M12 = a.M12 + b.M12
          M22 = a.M22 + b.M22
          M32 = a.M32 + b.M32
          M03 = a.M03 + b.M03
          M13 = a.M13 + b.M13
          M23 = a.M23 + b.M23
          M33 = a.M33 + b.M33 }

    /// `a − b`, one rounded difference an entry.
    let sub (a: Mat4) (b: Mat4) : Mat4 =
        { M00 = a.M00 - b.M00
          M10 = a.M10 - b.M10
          M20 = a.M20 - b.M20
          M30 = a.M30 - b.M30
          M01 = a.M01 - b.M01
          M11 = a.M11 - b.M11
          M21 = a.M21 - b.M21
          M31 = a.M31 - b.M31
          M02 = a.M02 - b.M02
          M12 = a.M12 - b.M12
          M22 = a.M22 - b.M22
          M32 = a.M32 - b.M32
          M03 = a.M03 - b.M03
          M13 = a.M13 - b.M13
          M23 = a.M23 - b.M23
          M33 = a.M33 - b.M33 }

    /// `s m`, one rounded product an entry.
    let scale (s: float) (m: Mat4) : Mat4 =
        { M00 = s * m.M00
          M10 = s * m.M10
          M20 = s * m.M20
          M30 = s * m.M30
          M01 = s * m.M01
          M11 = s * m.M11
          M21 = s * m.M21
          M31 = s * m.M31
          M02 = s * m.M02
          M12 = s * m.M12
          M22 = s * m.M22
          M32 = s * m.M32
          M03 = s * m.M03
          M13 = s * m.M13
          M23 = s * m.M23
          M33 = s * m.M33 }

    /// `mᵀ`, a copy.
    let transpose (m: Mat4) : Mat4 =
        { M00 = m.M00
          M10 = m.M01
          M20 = m.M02
          M30 = m.M03
          M01 = m.M10
          M11 = m.M11
          M21 = m.M12
          M31 = m.M13
          M02 = m.M20
          M12 = m.M21
          M22 = m.M22
          M32 = m.M23
          M03 = m.M30
          M13 = m.M31
          M23 = m.M32
          M33 = m.M33 }

    let private productOf (a: Mat4) (b: Mat4) : Mat4 =
        { M00 = (((0.0 + a.M00 * b.M00) + a.M01 * b.M10) + a.M02 * b.M20) + a.M03 * b.M30
          M10 = (((0.0 + a.M10 * b.M00) + a.M11 * b.M10) + a.M12 * b.M20) + a.M13 * b.M30
          M20 = (((0.0 + a.M20 * b.M00) + a.M21 * b.M10) + a.M22 * b.M20) + a.M23 * b.M30
          M30 = (((0.0 + a.M30 * b.M00) + a.M31 * b.M10) + a.M32 * b.M20) + a.M33 * b.M30
          M01 = (((0.0 + a.M00 * b.M01) + a.M01 * b.M11) + a.M02 * b.M21) + a.M03 * b.M31
          M11 = (((0.0 + a.M10 * b.M01) + a.M11 * b.M11) + a.M12 * b.M21) + a.M13 * b.M31
          M21 = (((0.0 + a.M20 * b.M01) + a.M21 * b.M11) + a.M22 * b.M21) + a.M23 * b.M31
          M31 = (((0.0 + a.M30 * b.M01) + a.M31 * b.M11) + a.M32 * b.M21) + a.M33 * b.M31
          M02 = (((0.0 + a.M00 * b.M02) + a.M01 * b.M12) + a.M02 * b.M22) + a.M03 * b.M32
          M12 = (((0.0 + a.M10 * b.M02) + a.M11 * b.M12) + a.M12 * b.M22) + a.M13 * b.M32
          M22 = (((0.0 + a.M20 * b.M02) + a.M21 * b.M12) + a.M22 * b.M22) + a.M23 * b.M32
          M32 = (((0.0 + a.M30 * b.M02) + a.M31 * b.M12) + a.M32 * b.M22) + a.M33 * b.M32
          M03 = (((0.0 + a.M00 * b.M03) + a.M01 * b.M13) + a.M02 * b.M23) + a.M03 * b.M33
          M13 = (((0.0 + a.M10 * b.M03) + a.M11 * b.M13) + a.M12 * b.M23) + a.M13 * b.M33
          M23 = (((0.0 + a.M20 * b.M03) + a.M21 * b.M13) + a.M22 * b.M23) + a.M23 * b.M33
          M33 = (((0.0 + a.M30 * b.M03) + a.M31 * b.M13) + a.M32 * b.M23) + a.M33 * b.M33 }

    /// `a b`, which applies `b` first: each entry `(r, c)` folded from `+0` over `k` ascending, the product
    /// `a[r,k] · b[k,c]` rounded and then the sum. An entry whose product overflows on finite operands is
    /// answered by the shrunk form (module note).
    let multiply (a: Mat4) (b: Mat4) : Mat4 =
        let r = productOf a b

        if isFinite r || not (isFinite a && isFinite b) then
            r
        else
            ofEntries (Exact.pick (toArray r) (toArray (productOf (scale Exact.shrink a) (scale Exact.shrink b))))

    let private applyOf (m: Mat4) (v: Vec4) : Vec4 =
        { X = (((0.0 + m.M00 * v.X) + m.M01 * v.Y) + m.M02 * v.Z) + m.M03 * v.W
          Y = (((0.0 + m.M10 * v.X) + m.M11 * v.Y) + m.M12 * v.Z) + m.M13 * v.W
          Z = (((0.0 + m.M20 * v.X) + m.M21 * v.Y) + m.M22 * v.Z) + m.M23 * v.W
          W = (((0.0 + m.M30 * v.X) + m.M31 * v.Y) + m.M32 * v.Z) + m.M33 * v.W }

    let private vector (v: Vec4) : float[] = [| v.X; v.Y; v.Z; v.W |]

    /// `m v`: each component `r` folded from `+0` over `k` ascending, the product `m[r,k] · v[k]` rounded and
    /// then the sum. A component whose product overflows on finite operands is answered by the shrunk form.
    let apply (m: Mat4) (v: Vec4) : Vec4 =
        let r = applyOf m v

        if Vec4.isFinite r || not (isFinite m && Vec4.isFinite v) then
            r
        else
            let s =
                Exact.pick (vector r) (vector (applyOf (scale Exact.shrink m) (Vec4.scale Exact.shrink v)))

            { X = s[0]
              Y = s[1]
              Z = s[2]
              W = s[3] }

    /// The six 2×2 minors of rows 0 and 1 (`s`) and of rows 2 and 3 (`c`) of a column-major 4×4, each two
    /// rounded products and their difference (Laplace's expansion by complementary minors).
    let private minorsOf (a: float[]) : float[] * float[] =
        let e (r: int) (c: int) = a[4 * c + r]

        [| e 0 0 * e 1 1 - e 1 0 * e 0 1
           e 0 0 * e 1 2 - e 1 0 * e 0 2
           e 0 0 * e 1 3 - e 1 0 * e 0 3
           e 0 1 * e 1 2 - e 1 1 * e 0 2
           e 0 1 * e 1 3 - e 1 1 * e 0 3
           e 0 2 * e 1 3 - e 1 2 * e 0 3 |],
        [| e 2 0 * e 3 1 - e 3 0 * e 2 1
           e 2 0 * e 3 2 - e 3 0 * e 2 2
           e 2 0 * e 3 3 - e 3 0 * e 2 3
           e 2 1 * e 3 2 - e 3 1 * e 2 2
           e 2 1 * e 3 3 - e 3 1 * e 2 3
           e 2 2 * e 3 3 - e 3 2 * e 2 3 |]

    /// The determinant of a column-major 4×4: `s₀c₅ − s₁c₄ + s₂c₃ + s₃c₂ − s₄c₁ + s₅c₀`, each product
    /// rounded and the sum formed left to right.
    let private detOf (a: float[]) : float =
        let s, c = minorsOf a

        s[0] * c[5] - s[1] * c[4] + s[2] * c[3] + s[3] * c[2] - s[4] * c[1]
        + s[5] * c[0]

    /// The adjugate of a column-major 4×4, column-major: each entry three rounded products of an entry and a
    /// complementary minor, summed left to right.
    let private adjugateOf (a: float[]) : float[] =
        let e (r: int) (c: int) = a[4 * c + r]
        let s, c = minorsOf a

        // Row by row, as written; stored column by column.
        let rows =
            [| [| e 1 1 * c[5] - e 1 2 * c[4] + e 1 3 * c[3]
                  -(e 0 1) * c[5] + e 0 2 * c[4] - e 0 3 * c[3]
                  e 3 1 * s[5] - e 3 2 * s[4] + e 3 3 * s[3]
                  -(e 2 1) * s[5] + e 2 2 * s[4] - e 2 3 * s[3] |]
               [| -(e 1 0) * c[5] + e 1 2 * c[2] - e 1 3 * c[1]
                  e 0 0 * c[5] - e 0 2 * c[2] + e 0 3 * c[1]
                  -(e 3 0) * s[5] + e 3 2 * s[2] - e 3 3 * s[1]
                  e 2 0 * s[5] - e 2 2 * s[2] + e 2 3 * s[1] |]
               [| e 1 0 * c[4] - e 1 1 * c[2] + e 1 3 * c[0]
                  -(e 0 0) * c[4] + e 0 1 * c[2] - e 0 3 * c[0]
                  e 3 0 * s[4] - e 3 1 * s[2] + e 3 3 * s[0]
                  -(e 2 0) * s[4] + e 2 1 * s[2] - e 2 3 * s[0] |]
               [| -(e 1 0) * c[3] + e 1 1 * c[1] - e 1 2 * c[0]
                  e 0 0 * c[3] - e 0 1 * c[1] + e 0 2 * c[0]
                  -(e 3 0) * s[3] + e 3 1 * s[1] - e 3 2 * s[0]
                  e 2 0 * s[3] - e 2 1 * s[1] + e 2 2 * s[0] |] |]

        Array.init 16 (fun index -> rows[index % 4][index / 4])

    /// The determinant, formed on the matrix with each column scaled exactly by the power of two that puts
    /// its largest magnitude in `[1, 2)`, and the scales restored once (`Exact.ldexp`): no intermediate
    /// leaves the range of the doubles, an answer among the subnormals is rounded once there, and an answer
    /// beyond the largest double is an infinity. A matrix with an entry not finite answers the same formula
    /// on its entries as given.
    let determinant (m: Mat4) : float =
        let a = toArray m

        if isFinite m then
            let scales, s = Exact.scaleColumns 4 a
            Exact.ldexp (detOf s) (-(Array.fold (+) 0 scales))
        else
            detOf a

    /// `m⁻¹`, the adjugate over the determinant, both formed on the column-scaled matrix as `determinant`
    /// forms them; each entry the one rounded quotient of the two brought to `[1, 2)`, the row's scale then
    /// restored once. Refused for an entry not finite, a determinant that is exactly zero, and an entry of
    /// the inverse beyond the largest double.
    let inverse (m: Mat4) : Result<Mat4, VectorError> =
        let a = toArray m

        match a |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
        | Some i -> Error(VectorError.NotFinite i)
        | None ->
            let scales, s = Exact.scaleColumns 4 a
            let det = detOf s

            if det = 0.0 then
                Error VectorError.Singular
            else
                let adjugate = adjugateOf s

                let entries =
                    Array.init 16 (fun index -> Exact.quotient adjugate[index] det scales[index % 4])

                match entries |> Array.tryFindIndex (fun x -> not (Exact.finite x)) with
                | Some index -> Error(VectorError.InverseOverflow(index % 4, index / 4))
                | None -> Ok(ofEntries entries)
