namespace Fuaran.Compute.VectorAlgebra

/// Every public operation of this package with its exactness class (D43's vocabulary; compute#9,
/// `D1000009.1`), as data a schema walk reads through. Every operation is `Pinned`: each is `+ − × ÷`,
/// comparisons, the correctly rounded square root and `Fuaran.Compute.Elementary`'s pinned sine, cosine and
/// arc tangent, in one stated order, with no fused multiply-add, so it answers the same bits on every
/// conformant host. The suite holds the table to the package's public surface both ways.
[<RequireQualifiedAccess>]
module VectorAlgebraOperations =

    /// How exact an operation's bytes are across hosts — D43's vocabulary. Declared inside this module, so
    /// `open Fuaran.Compute.VectorAlgebra` brings no type named `Exactness` into a caller's scope.
    [<RequireQualifiedAccess>]
    type Exactness =
        | Pinned
        | HostRounded

    /// `(operation, class)`, the operation spelled `<Module>.<function>`, in surface order.
    let exactness: (string * Exactness) list =
        [ "Vec2.add", Exactness.Pinned
          "Vec2.sub", Exactness.Pinned
          "Vec2.scale", Exactness.Pinned
          "Vec2.negate", Exactness.Pinned
          "Vec2.dot", Exactness.Pinned
          "Vec2.norm", Exactness.Pinned
          "Vec2.normalise", Exactness.Pinned
          "Vec3.add", Exactness.Pinned
          "Vec3.sub", Exactness.Pinned
          "Vec3.scale", Exactness.Pinned
          "Vec3.negate", Exactness.Pinned
          "Vec3.dot", Exactness.Pinned
          "Vec3.cross", Exactness.Pinned
          "Vec3.norm", Exactness.Pinned
          "Vec3.normalise", Exactness.Pinned
          "Vec4.add", Exactness.Pinned
          "Vec4.sub", Exactness.Pinned
          "Vec4.scale", Exactness.Pinned
          "Vec4.negate", Exactness.Pinned
          "Vec4.dot", Exactness.Pinned
          "Vec4.norm", Exactness.Pinned
          "Vec4.normalise", Exactness.Pinned
          "Mat2.identity", Exactness.Pinned
          "Mat2.ofArray", Exactness.Pinned
          "Mat2.toArray", Exactness.Pinned
          "Mat2.add", Exactness.Pinned
          "Mat2.sub", Exactness.Pinned
          "Mat2.scale", Exactness.Pinned
          "Mat2.transpose", Exactness.Pinned
          "Mat2.multiply", Exactness.Pinned
          "Mat2.apply", Exactness.Pinned
          "Mat2.determinant", Exactness.Pinned
          "Mat2.inverse", Exactness.Pinned
          "Mat3.identity", Exactness.Pinned
          "Mat3.ofArray", Exactness.Pinned
          "Mat3.toArray", Exactness.Pinned
          "Mat3.add", Exactness.Pinned
          "Mat3.sub", Exactness.Pinned
          "Mat3.scale", Exactness.Pinned
          "Mat3.transpose", Exactness.Pinned
          "Mat3.multiply", Exactness.Pinned
          "Mat3.apply", Exactness.Pinned
          "Mat3.determinant", Exactness.Pinned
          "Mat3.inverse", Exactness.Pinned
          "Mat4.identity", Exactness.Pinned
          "Mat4.ofArray", Exactness.Pinned
          "Mat4.toArray", Exactness.Pinned
          "Mat4.add", Exactness.Pinned
          "Mat4.sub", Exactness.Pinned
          "Mat4.scale", Exactness.Pinned
          "Mat4.transpose", Exactness.Pinned
          "Mat4.multiply", Exactness.Pinned
          "Mat4.apply", Exactness.Pinned
          "Mat4.determinant", Exactness.Pinned
          "Mat4.inverse", Exactness.Pinned
          "Quaternion.identity", Exactness.Pinned
          "Quaternion.multiply", Exactness.Pinned
          "Quaternion.conjugate", Exactness.Pinned
          "Quaternion.norm", Exactness.Pinned
          "Quaternion.normalise", Exactness.Pinned
          "Quaternion.rotate", Exactness.Pinned
          "Quaternion.toMatrix", Exactness.Pinned
          "Quaternion.ofMatrix", Exactness.Pinned
          "Quaternion.ofAxisAngle", Exactness.Pinned
          "Quaternion.toAxisAngle", Exactness.Pinned
          "Quaternion.slerp", Exactness.Pinned
          "Transform2.translation", Exactness.Pinned
          "Transform2.rotation", Exactness.Pinned
          "Transform2.scale", Exactness.Pinned
          "Transform2.shear", Exactness.Pinned
          "Transform2.orthographic", Exactness.Pinned
          "Transform2.point", Exactness.Pinned
          "Transform2.direction", Exactness.Pinned
          "Transform3.translation", Exactness.Pinned
          "Transform3.ofQuaternion", Exactness.Pinned
          "Transform3.rotation", Exactness.Pinned
          "Transform3.scale", Exactness.Pinned
          "Transform3.shear", Exactness.Pinned
          "Transform3.lookAt", Exactness.Pinned
          "Transform3.perspective", Exactness.Pinned
          "Transform3.orthographic", Exactness.Pinned
          "Transform3.point", Exactness.Pinned
          "Transform3.direction", Exactness.Pinned ]

    /// The class of one operation, or `None` for a name this package does not publish.
    let exactnessOf (operation: string) : Exactness option =
        exactness |> List.tryFind (fun (o, _) -> o = operation) |> Option.map snd
