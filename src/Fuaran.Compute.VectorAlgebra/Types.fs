namespace Fuaran.Compute.VectorAlgebra

// ============================================================================
//  compute#9 — the small fixed-size vectors, matrices and the quaternion of
//  graphics and mechanics, and the conventions they are read in
//  (docs/decisions/D1000009.1.md). The conventions are ruled once, here, and
//  each type states the ones it carries:
//
//   * vectors are COLUMN vectors and a matrix acts on the LEFT: `M v`, and
//     `A B` applies `B` first;
//   * a matrix's sixteen (nine, four) numbers, read or written as an array,
//     are in COLUMN-MAJOR order, the entry of row `r` and column `c` at
//     `n * c + r`; a field `Mrc` is that entry, rows and columns from zero;
//   * space is RIGHT-HANDED, `x × y = z`, and a positive angle turns
//     counter-clockwise seen from the tip of the axis it turns about (in two
//     dimensions, from `x` towards `y`);
//   * a quaternion is `W + X i + Y j + Z k` with Hamilton's `i² = j² = k² =
//     ijk = −1`, its components in the order `W X Y Z`, and it rotates a
//     vector by `q v q̄`;
//   * a camera looks down `−Z` with `Y` up, and a projection maps depth to
//     `[0, 1]`, the near plane to 0 and the far plane to 1.
//
//  These are the geometric algebra's conventions for the same objects
//  (column vectors, column-major, counter-clockwise about the axis's tip), so
//  a matrix passes between the two packages without a transpose.
//
//  FSharp.Core and Fuaran.Compute.Elementary only; Fable-clean.
// ============================================================================

/// A vector of two components, `(X, Y)`: a column vector. Equality is the floats' own.
[<Struct>]
type Vec2 = { X: float; Y: float }

/// A vector of three components, `(X, Y, Z)`, in right-handed space: a column vector. Equality is the
/// floats' own.
[<Struct>]
type Vec3 = { X: float; Y: float; Z: float }

/// A vector of four components, `(X, Y, Z, W)`; as a homogeneous point, `W` is its weight. A column vector.
/// Equality is the floats' own.
[<Struct>]
type Vec4 =
    { X: float
      Y: float
      Z: float
      W: float }

/// A 2×2 matrix acting on column vectors on the left. `Mrc` is the entry of row `r` and column `c`; the fields
/// are declared, and `Mat2.toArray` lists them, column by column.
[<Struct>]
type Mat2 =
    { M00: float
      M10: float
      M01: float
      M11: float }

/// A 3×3 matrix acting on column vectors on the left; in two dimensions, a homogeneous transform whose last
/// column is the translation. `Mrc` is the entry of row `r` and column `c`; the fields are declared, and
/// `Mat3.toArray` lists them, column by column.
[<Struct>]
type Mat3 =
    { M00: float
      M10: float
      M20: float
      M01: float
      M11: float
      M21: float
      M02: float
      M12: float
      M22: float }

/// A 4×4 matrix acting on column vectors on the left; in three dimensions, a homogeneous transform whose last
/// column is the translation and whose last row is `0 0 0 1` for an affine one. `Mrc` is the entry of row
/// `r` and column `c`; the fields are declared, and `Mat4.toArray` lists them, column by column: the layout
/// of the geometric algebra's sixteen doubles.
[<Struct>]
type Mat4 =
    { M00: float
      M10: float
      M20: float
      M30: float
      M01: float
      M11: float
      M21: float
      M31: float
      M02: float
      M12: float
      M22: float
      M32: float
      M03: float
      M13: float
      M23: float
      M33: float }

/// The quaternion `W + X i + Y j + Z k`, Hamilton's (`i² = j² = k² = ijk = −1`), its components in the order
/// `W X Y Z`. A unit quaternion rotates a vector `v` to `q v q̄`, by `θ` counter-clockwise about the unit
/// axis `â` seen from its tip when `q = (cos ½θ, sin ½θ â)`. It is the geometric algebra's rotor with
/// `W` its scalar, `X = −e₂₃`, `Y = e₁₃` and `Z = −e₁₂`, and their products agree bit for bit
/// (`Quaternion.multiply`). Nothing normalises it unasked. Equality is the floats' own.
[<Struct>]
type Quaternion =
    { W: float
      X: float
      Y: float
      Z: float }

/// Every refusal of the package, by name. Nothing throws on bad data.
[<RequireQualifiedAccess>]
type VectorError =
    /// A component or entry that must be finite is not: its index, in the order `toArray` lists them.
    | NotFinite of index: int
    /// The vector to normalise, or an axis, is zero: it has no direction.
    | ZeroVector
    /// The quaternion is zero, so it names no rotation.
    | ZeroQuaternion
    /// The matrix's determinant is exactly zero: it has no inverse.
    | Singular
    /// An entry of the inverse, by row and column, lies beyond the largest double.
    | InverseOverflow of row: int * column: int
    /// An array whose length is not the type's number of entries: the length expected and the one given.
    | WrongLength of expected: int * actual: int
    /// An angle, a parameter of interpolation or a tolerance that must be finite is not.
    | NotFiniteParameter of name: string
    /// A parameter outside the range the operation admits, by name.
    | InvalidParameter of name: string
    /// A matrix read as a rotation is not one within the tolerance: the measure that failed (the largest
    /// entry of `MᵀM − I`, or the determinant where it is not positive) and its value.
    | NotARotation of measure: string * value: float
    /// The quaternion's vector part is zero, so its rotation has no axis.
    | NoAxis
    /// A view whose eye is its target, or whose up direction is parallel to the view or zero.
    | DegenerateView
    /// A projection whose bounds enclose nothing: left and right, bottom and top, or near and far equal.
    | DegenerateVolume
    /// An entry of a transform, by row and column, that is not finite or is non-zero below the least normal
    /// double, where its rounding would keep no relative accuracy.
    | EntryOutOfRange of row: int * column: int
    /// A point whose homogeneous weight after the transform is zero: it lies at infinity.
    | PointAtInfinity
    /// A transformed point's coordinate, by index, lies beyond the largest double.
    | PointOutOfRange of index: int
