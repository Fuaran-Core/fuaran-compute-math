namespace Fuaran.Compute.VectorAlgebra

// ============================================================================
//  compute#9 — the vectors (D1000009.1 items 3 to 5). The sum, the difference,
//  a multiple and the negation are one IEEE operation a component, an answer
//  beyond the largest double being the infinity IEEE rounds it to. A dot or
//  cross product is a sum of rounded products in a stated order; where one
//  overflows on finite operands it is formed again with both operands under
//  `2⁻⁵¹⁴` and brought back, so an infinity is answered only where the true
//  value lies beyond the largest double, and a NaN never on finite operands.
//  The norm and the unit vector are scaled by the largest magnitude, so a
//  vector of subnormals or of the largest doubles is answered like any other.
// ============================================================================

/// Operations on `Vec2`, a column vector `(X, Y)`.
[<RequireQualifiedAccess>]
[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module Vec2 =

    /// Whether every component is finite, with no allocation: `x − x` is `+0` for a finite `x` and NaN for
    /// an infinity or a NaN, and a sum of zeros is zero.
    let internal isFinite (v: Vec2) : bool =
        Exact.finite ((v.X - v.X) + (v.Y - v.Y))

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

    let private dotOf (a: Vec2) (b: Vec2) : float = (0.0 + a.X * b.X) + a.Y * b.Y

    /// `a · b`: `(0 + aₓbₓ) + a_y b_y`, each product rounded and then each sum. An overflowing product on finite
    /// operands is answered by the shrunk form (module note).
    let dot (a: Vec2) (b: Vec2) : float =
        let r = dotOf a b

        if Exact.finite r || not (isFinite a && isFinite b) then
            r
        else
            Exact.unshrink (dotOf (scale Exact.shrink a) (scale Exact.shrink b))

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

    let private dotOf (a: Vec3) (b: Vec3) : float =
        ((0.0 + a.X * b.X) + a.Y * b.Y) + a.Z * b.Z

    /// `a · b`: folded in the order `x, y, z` from `+0`, each product rounded and then each sum. An
    /// overflowing product on finite operands is answered by the shrunk form (module note).
    let dot (a: Vec3) (b: Vec3) : float =
        let r = dotOf a b

        if Exact.finite r || not (isFinite a && isFinite b) then
            r
        else
            Exact.unshrink (dotOf (scale Exact.shrink a) (scale Exact.shrink b))

    let private crossOf (a: Vec3) (b: Vec3) : Vec3 =
        { X = a.Y * b.Z - a.Z * b.Y
          Y = a.Z * b.X - a.X * b.Z
          Z = a.X * b.Y - a.Y * b.X }

    /// `a × b`, right-handed (`x × y = z`): each component two rounded products and their rounded
    /// difference, `a_y b_z − a_z b_y`, `a_z bₓ − aₓ b_z`, `aₓ b_y − a_y bₓ`. A component whose product
    /// overflows on finite operands is answered by the shrunk form (module note).
    let cross (a: Vec3) (b: Vec3) : Vec3 =
        let r = crossOf a b

        if isFinite r || not (isFinite a && isFinite b) then
            r
        else
            let s = crossOf (scale Exact.shrink a) (scale Exact.shrink b)
            ofArray (Exact.pick (toArray r) (toArray s))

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

    let private dotOf (a: Vec4) (b: Vec4) : float =
        (((0.0 + a.X * b.X) + a.Y * b.Y) + a.Z * b.Z) + a.W * b.W

    /// `a · b`: folded in the order `x, y, z, w` from `+0`, each product rounded and then each sum. An
    /// overflowing product on finite operands is answered by the shrunk form (module note).
    let dot (a: Vec4) (b: Vec4) : float =
        let r = dotOf a b

        if Exact.finite r || not (isFinite a && isFinite b) then
            r
        else
            Exact.unshrink (dotOf (scale Exact.shrink a) (scale Exact.shrink b))

    /// `|v|`, scaled by the largest magnitude: `m √Σ(vᵢ/m)²`, folded in the order `x, y, z, w`. NaN for a
    /// NaN, `+∞` for an infinity.
    let norm (v: Vec4) : float = Exact.norm (toArray v)

    /// `v / |v|`, as `(vᵢ/m) / √Σ(vⱼ/m)²` with `m` the largest magnitude. Refused for a component not finite
    /// and for the zero vector.
    let normalise (v: Vec4) : Result<Vec4, VectorError> =
        Exact.unit (toArray v) |> Result.map ofArray
