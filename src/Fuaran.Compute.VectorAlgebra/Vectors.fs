namespace Fuaran.Compute.VectorAlgebra

// ============================================================================
//  compute#9 — the vectors (D1000009.1 items 3 to 5). The sum, the difference,
//  a multiple and the negation are one IEEE operation a component, an answer
//  beyond the largest double being the infinity IEEE rounds it to. A dot or
//  cross product is a sum of rounded products in a stated order. It is formed
//  in the doubles where the answer is finite and no product can have left the
//  normal range: every product's square is positive (the product is then
//  above `2⁻⁵³⁸`), or both operands' components are zero or at least `2⁻⁵¹¹`;
//  otherwise, on finite operands, the same sum is formed in `Exact.Wide`,
//  whose exponent is unbounded, and placed in the doubles once. Either way the
//  answer is the formula's in arithmetic with an unbounded exponent, rounded
//  once into the doubles: an infinity only where that lies beyond the largest
//  double, never a NaN on finite operands, and no small term lost to an
//  intermediate that under- or overflowed. The norm and the unit vector are
//  scaled by the largest magnitude, so a vector of subnormals or of the
//  largest doubles is answered like any other.
// ============================================================================

/// Operations on `Vec2`, a column vector `(X, Y)`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Vec2 =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (v: Vec2) : bool =
        Exact.finite ((v.X - v.X) + (v.Y - v.Y))

    /// Whether every component is zero or at least `2⁻⁵¹¹` in magnitude (`Exact.moderate`): no product of
    /// two such vectors' components leaves the normal range except by overflowing.
    let inline internal isModerate (v: Vec2) : bool =
        Exact.moderate v.X && Exact.moderate v.Y

    let private ofArray (v: float[]) : Vec2 = { X = v[0]; Y = v[1] }

    let private toArray (v: Vec2) : float[] = [| v.X; v.Y |]

    /// `a + b`, one rounded sum a component.
    let add (a: Vec2) (b: Vec2) : Vec2 = { X = a.X + b.X; Y = a.Y + b.Y }

    /// `a − b`, one rounded difference a component.
    let sub (a: Vec2) (b: Vec2) : Vec2 = { X = a.X - b.X; Y = a.Y - b.Y }

    /// `s v`, one rounded product a component.
    let scale (s: float) (v: Vec2) : Vec2 = { X = s * v.X; Y = s * v.Y }

    /// `−v`, exact.
    let negate (v: Vec2) : Vec2 = { X = -v.X; Y = -v.Y }

    /// The dot product's sum as `Exact.Wide` arithmetic, placed once.
    let private wideDot (a: Vec2) (b: Vec2) : float =
        let w = Exact.wide
        Exact.toFloat (Exact.wAdd (Exact.wAdd Exact.wideZero (Exact.wMul (w a.X) (w b.X))) (Exact.wMul (w a.Y) (w b.Y)))

    /// `a · b`: `(0 + aₓbₓ) + a_y b_y`, each product rounded and then each sum. Answered in the doubles where
    /// every product's square is positive and the answer finite, or else where both operands' components are
    /// zero or at least `2⁻⁵¹¹`; otherwise, on finite operands, the same sum is formed in `Exact.Wide` and
    /// placed once (module note).
    let dot (a: Vec2) (b: Vec2) : float =
        let px = a.X * b.X
        let py = a.Y * b.Y
        let r = (0.0 + px) + py

        if Exact.finite r && px * px > 0.0 && py * py > 0.0 then
            r
        elif
            (Exact.finite r && isModerate a && isModerate b)
            || not (isFinite a && isFinite b)
        then
            r
        else
            wideDot a b

    /// `|v|`, scaled by the largest magnitude: `m √((x/m)² + (y/m)²)`. NaN for a NaN, `+∞` for an infinity.
    let norm (v: Vec2) : float = Exact.norm (toArray v)

    /// `v / |v|`, as `(vᵢ/m) / √Σ(vⱼ/m)²` with `m` the largest magnitude. Refused for a component not finite
    /// and for the zero vector.
    let normalise (v: Vec2) : Result<Vec2, VectorError> =
        Exact.unit (toArray v) |> Result.map ofArray

/// Operations on `Vec3`, a column vector `(X, Y, Z)` in right-handed space.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Vec3 =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (v: Vec3) : bool =
        Exact.finite ((v.X - v.X) + (v.Y - v.Y) + (v.Z - v.Z))

    /// Whether every component is zero or at least `2⁻⁵¹¹` in magnitude (`Exact.moderate`): no product of
    /// two such vectors' components leaves the normal range except by overflowing.
    let inline internal isModerate (v: Vec3) : bool =
        Exact.moderate v.X && Exact.moderate v.Y && Exact.moderate v.Z

    let private ofArray (v: float[]) : Vec3 = { X = v[0]; Y = v[1]; Z = v[2] }

    let private toArray (v: Vec3) : float[] = [| v.X; v.Y; v.Z |]

    /// `a + b`, one rounded sum a component.
    let add (a: Vec3) (b: Vec3) : Vec3 =
        { X = a.X + b.X
          Y = a.Y + b.Y
          Z = a.Z + b.Z }

    /// `a − b`, one rounded difference a component.
    let sub (a: Vec3) (b: Vec3) : Vec3 =
        { X = a.X - b.X
          Y = a.Y - b.Y
          Z = a.Z - b.Z }

    /// `s v`, one rounded product a component.
    let scale (s: float) (v: Vec3) : Vec3 =
        { X = s * v.X
          Y = s * v.Y
          Z = s * v.Z }

    /// `−v`, exact.
    let negate (v: Vec3) : Vec3 = { X = -v.X; Y = -v.Y; Z = -v.Z }

    /// The dot product's sum as `Exact.Wide` arithmetic, placed once.
    let private wideDot (a: Vec3) (b: Vec3) : float =
        let w = Exact.wide

        Exact.toFloat (
            Exact.wAdd
                (Exact.wAdd (Exact.wAdd Exact.wideZero (Exact.wMul (w a.X) (w b.X))) (Exact.wMul (w a.Y) (w b.Y)))
                (Exact.wMul (w a.Z) (w b.Z))
        )

    /// `a · b`: folded in the order `x, y, z` from `+0`, each product rounded and then each sum. Answered
    /// in the doubles where every product's square is positive (each product then above `2⁻⁵³⁸`, so it was
    /// rounded as with an unbounded exponent) and the answer finite, or else where both operands' components
    /// are zero or at least `2⁻⁵¹¹`; otherwise, on finite operands, the same sum is formed in `Exact.Wide`
    /// and placed once (module note).
    let dot (a: Vec3) (b: Vec3) : float =
        let px = a.X * b.X
        let py = a.Y * b.Y
        let pz = a.Z * b.Z
        let r = ((0.0 + px) + py) + pz

        if Exact.finite r && px * px > 0.0 && py * py > 0.0 && pz * pz > 0.0 then
            r
        elif
            (Exact.finite r && isModerate a && isModerate b)
            || not (isFinite a && isFinite b)
        then
            r
        else
            wideDot a b

    /// `a × b`, right-handed (`x × y = z`): each component two rounded products and their rounded
    /// difference, `a_y b_z − a_z b_y`, `a_z bₓ − aₓ b_z`, `aₓ b_y − a_y bₓ`. Answered in the doubles where
    /// every product's square is positive and every component finite, or else where both operands' components
    /// are zero or at least `2⁻⁵¹¹`; otherwise, on finite operands, the same components are formed in
    /// `Exact.Wide` and placed once (module note).
    let cross (a: Vec3) (b: Vec3) : Vec3 =
        let yz, zy = a.Y * b.Z, a.Z * b.Y
        let zx, xz = a.Z * b.X, a.X * b.Z
        let xy, yx = a.X * b.Y, a.Y * b.X

        let r: Vec3 =
            { X = yz - zy
              Y = zx - xz
              Z = xy - yx }

        if
            isFinite r
            && yz * yz > 0.0
            && zy * zy > 0.0
            && zx * zx > 0.0
            && xz * xz > 0.0
            && xy * xy > 0.0
            && yx * yx > 0.0
        then
            r
        elif (isFinite r && isModerate a && isModerate b) || not (isFinite a && isFinite b) then
            r
        else
            let w = Exact.wide

            { X = Exact.toFloat (Exact.wSub (Exact.wMul (w a.Y) (w b.Z)) (Exact.wMul (w a.Z) (w b.Y)))
              Y = Exact.toFloat (Exact.wSub (Exact.wMul (w a.Z) (w b.X)) (Exact.wMul (w a.X) (w b.Z)))
              Z = Exact.toFloat (Exact.wSub (Exact.wMul (w a.X) (w b.Y)) (Exact.wMul (w a.Y) (w b.X))) }

    /// `|v|`, scaled by the largest magnitude: `m √Σ(vᵢ/m)²`, folded in the order `x, y, z`. NaN for a NaN,
    /// `+∞` for an infinity.
    let norm (v: Vec3) : float = Exact.norm (toArray v)

    /// `v / |v|`, as `(vᵢ/m) / √Σ(vⱼ/m)²` with `m` the largest magnitude. Refused for a component not finite
    /// and for the zero vector.
    let normalise (v: Vec3) : Result<Vec3, VectorError> =
        Exact.unit (toArray v) |> Result.map ofArray

/// Operations on `Vec4`, a column vector `(X, Y, Z, W)`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Vec4 =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (v: Vec4) : bool =
        Exact.finite ((v.X - v.X) + (v.Y - v.Y) + (v.Z - v.Z) + (v.W - v.W))

    /// Whether every component is zero or at least `2⁻⁵¹¹` in magnitude (`Exact.moderate`): no product of
    /// two such vectors' components leaves the normal range except by overflowing.
    let inline internal isModerate (v: Vec4) : bool =
        Exact.moderate v.X
        && Exact.moderate v.Y
        && Exact.moderate v.Z
        && Exact.moderate v.W

    let private ofArray (v: float[]) : Vec4 =
        { X = v[0]
          Y = v[1]
          Z = v[2]
          W = v[3] }

    let private toArray (v: Vec4) : float[] = [| v.X; v.Y; v.Z; v.W |]

    /// `a + b`, one rounded sum a component.
    let add (a: Vec4) (b: Vec4) : Vec4 =
        { X = a.X + b.X
          Y = a.Y + b.Y
          Z = a.Z + b.Z
          W = a.W + b.W }

    /// `a − b`, one rounded difference a component.
    let sub (a: Vec4) (b: Vec4) : Vec4 =
        { X = a.X - b.X
          Y = a.Y - b.Y
          Z = a.Z - b.Z
          W = a.W - b.W }

    /// `s v`, one rounded product a component.
    let scale (s: float) (v: Vec4) : Vec4 =
        { X = s * v.X
          Y = s * v.Y
          Z = s * v.Z
          W = s * v.W }

    /// `−v`, exact.
    let negate (v: Vec4) : Vec4 =
        { X = -v.X
          Y = -v.Y
          Z = -v.Z
          W = -v.W }

    /// The dot product's sum as `Exact.Wide` arithmetic, placed once.
    let private wideDot (a: Vec4) (b: Vec4) : float =
        let w = Exact.wide

        Exact.toFloat (
            Exact.wAdd
                (Exact.wAdd
                    (Exact.wAdd (Exact.wAdd Exact.wideZero (Exact.wMul (w a.X) (w b.X))) (Exact.wMul (w a.Y) (w b.Y)))
                    (Exact.wMul (w a.Z) (w b.Z)))
                (Exact.wMul (w a.W) (w b.W))
        )

    /// `a · b`: folded in the order `x, y, z, w` from `+0`, each product rounded and then each sum. Answered
    /// in the doubles where every product's square is positive and the answer finite, or else where both
    /// operands' components are zero or at least `2⁻⁵¹¹`; otherwise, on finite operands, the same sum is formed
    /// in `Exact.Wide` and placed once (module note).
    let dot (a: Vec4) (b: Vec4) : float =
        let px = a.X * b.X
        let py = a.Y * b.Y
        let pz = a.Z * b.Z
        let pw = a.W * b.W
        let r = (((0.0 + px) + py) + pz) + pw

        if
            Exact.finite r
            && px * px > 0.0
            && py * py > 0.0
            && pz * pz > 0.0
            && pw * pw > 0.0
        then
            r
        elif
            (Exact.finite r && isModerate a && isModerate b)
            || not (isFinite a && isFinite b)
        then
            r
        else
            wideDot a b

    /// `|v|`, scaled by the largest magnitude: `m √Σ(vᵢ/m)²`, folded in the order `x, y, z, w`. NaN for a
    /// NaN, `+∞` for an infinity.
    let norm (v: Vec4) : float = Exact.norm (toArray v)

    /// `v / |v|`, as `(vᵢ/m) / √Σ(vⱼ/m)²` with `m` the largest magnitude. Refused for a component not finite
    /// and for the zero vector.
    let normalise (v: Vec4) : Result<Vec4, VectorError> =
        Exact.unit (toArray v) |> Result.map ofArray
