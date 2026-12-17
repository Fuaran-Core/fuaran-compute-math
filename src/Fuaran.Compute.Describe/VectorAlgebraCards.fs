namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.VectorAlgebra` (compute#9, `D1000009.1`), one per row of
/// `VectorAlgebraOperations.exactness`. Every operation is pinned: each is `+ − × ÷`, the correctly rounded
/// square root and the pinned sine, cosine and arc tangent, in one stated order, so a result is the same bits
/// on every host. A vector, a matrix and a quaternion are values of the host program, which a call cannot
/// carry (`D1000001.1` item 4), so the host supplies each; a scale, an angle, a bound and a tolerance are call
/// arguments. Every card states the package's conventions once: column vectors, entries column by column,
/// right-handed space, angles counter-clockwise about an axis seen from its tip, quaternions `W X Y Z`. The
/// answers are vectors and matrices, so the cards carry no worked example: the law vectors hold the answers.
module internal VectorAlgebraCards =

    open Author

    let private pinned =
        "a result as differing between hosts: every operation is formed in a stated order, the same bits on every host"

    let private conventions =
        [ "vectors are columns, and a matrix acts on the vector to its right"
          "a matrix's entries are listed column by column"
          "space is right-handed, and an angle turns counter-clockwise about its axis seen from the tip"
          "a quaternion's components are W, X, Y, Z, Hamilton's" ]

    let private notFinite =
        refusal
            "NotFinite"
            "every component and entry is finite"
            "remove or repair the component the refusal names, by its index in the order stated on the type"

    let private zeroVector =
        refusal
            "ZeroVector"
            "the vector is not zero"
            "a zero vector has no direction; supply a vector with a non-zero component"

    let private zeroQuaternion =
        refusal
            "ZeroQuaternion"
            "the quaternion is not zero"
            "a zero quaternion names no rotation; supply one with a non-zero component"

    let private singular =
        refusal
            "Singular"
            "the determinant is not zero"
            "the matrix has no inverse; solve the system another way or repair the matrix"

    let private inverseOverflow =
        refusal
            "InverseOverflow"
            "every entry of the inverse lies within the range of the doubles"
            "the matrix is too close to singular for its inverse to be held; the refusal names the first entry, by row and column"

    let private wrongLength =
        refusal
            "WrongLength"
            "the array holds one number for each entry"
            "supply the entries column by column, one for each; the refusal names both lengths"

    let private notFiniteParameter =
        refusal "NotFiniteParameter" "every number the call carries is finite" "repair the parameter the refusal names"

    let private invalidParameter =
        refusal "InvalidParameter" "every parameter lies in its stated range" "repair the parameter the refusal names"

    let private notARotation =
        refusal
            "NotARotation"
            "the matrix is a rotation within the tolerance"
            "the matrix is not orthonormal, reflects, or names no rotation; the refusal names the measure and its value"

    let private noAxis =
        refusal "NoAxis" "the rotation is not the identity" "the identity rotation has no axis; its angle is zero"

    let private degenerateView =
        refusal
            "DegenerateView"
            "the eye is not at the target and up is not along the view"
            "move the target off the eye, or choose an up that is not parallel to the view"

    let private degenerateVolume =
        refusal
            "DegenerateVolume"
            "each pair of bounds differs"
            "give each pair of opposite bounds two different values"

    let private entryOutOfRange =
        refusal
            "EntryOutOfRange"
            "every entry of the matrix is finite and either zero or at least the least normal double"
            "the parameters ask for an entry beyond the range of the doubles; the refusal names it, by row and column"

    let private pointAtInfinity =
        refusal
            "PointAtInfinity"
            "the point does not land with a weight of zero"
            "the point lies on the plane the projection sends to infinity; transform it as a direction or move it"

    let private pointOutOfRange =
        refusal
            "PointOutOfRange"
            "every coordinate of the transformed point lies within the range of the doubles"
            "the point lands beyond the largest double; the refusal names the coordinate"

    let private op operation summary answers arguments refusals outputs rules say neverSay : Authored =
        let c = card operation summary answers

        { c with
            Meaning = { c.Meaning with Assumes = conventions }
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say (pinned :: neverSay)
            Presentation = shown [ "the answer" ] }

    let authored: Authored list =
        [ op
              "Vec2.add"
              "The sum of two two-component vectors, component by component: one rounded sum each."
              "What is the sum of these two vectors?"
              [ host "a" "the first two-component vector"
                host "b" "the second two-component vector" ]
              []
              (result "The sum." [ "vector", "The components X, Y." ])
              []
              [ "The sum is {result}." ]
              []

          op
              "Vec2.sub"
              "The difference of two two-component vectors, component by component: one rounded difference each."
              "What is this vector minus that one?"
              [ host "a" "the first two-component vector"
                host "b" "the second two-component vector" ]
              []
              (result "The difference." [ "vector", "The components X, Y." ])
              []
              [ "The difference is {result}." ]
              []

          op
              "Vec2.scale"
              "A two-component vector scaled by a number, component by component: one rounded product each."
              "What is this vector scaled by this number?"
              [ call "s" "The scale."; host "v" "the two-component vector" ]
              []
              (result "The scaled vector." [ "vector", "The components X, Y." ])
              []
              [ "The vector scaled by {s} is {result}." ]
              []

          op
              "Vec2.negate"
              "A two-component vector with every component negated, exactly."
              "What is the opposite of this vector?"
              [ host "v" "the two-component vector" ]
              []
              (result "The opposite vector." [ "vector", "The components X, Y." ])
              []
              [ "The opposite vector is {result}." ]
              []

          op
              "Vec2.dot"
              "The dot product of two two-component vectors, summed in component order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "What is the dot product of these two vectors?"
              [ host "a" "the first two-component vector"
                host "b" "the second two-component vector" ]
              []
              (result "The dot product." [ "value", "The dot product." ])
              [ "Where the true dot product lies beyond the largest double the answer is an infinity of its sign." ]
              [ "The dot product is {result}." ]
              []

          op
              "Vec2.norm"
              "The length of a two-component vector, scaled by its largest magnitude so no square leaves the range of the doubles."
              "How long is this vector?"
              [ host "v" "the two-component vector" ]
              []
              (result "The length." [ "value", "The Euclidean length." ])
              [ "A vector holding a NaN has a NaN length; one holding an infinity and no NaN an infinite length." ]
              [ "The length is {result}." ]
              []

          op
              "Vec2.normalise"
              "The unit vector in the direction of a two-component vector: each component over the largest magnitude, then over the length of what that leaves, so a vector of any finite size, subnormal or near the largest double, is answered."
              "Which unit vector points the same way as this one?"
              [ host "v" "the two-component vector" ]
              [ notFinite; zeroVector ]
              (result "The unit vector." [ "vector", "The components X, Y." ])
              []
              [ "The unit vector is {result}." ]
              [ "that the unit vector has a length of exactly one: it is one within a few units in the last place" ]

          op
              "Vec3.add"
              "The sum of two three-component vectors, component by component: one rounded sum each."
              "What is the sum of these two vectors?"
              [ host "a" "the first three-component vector"
                host "b" "the second three-component vector" ]
              []
              (result "The sum." [ "vector", "The components X, Y, Z." ])
              []
              [ "The sum is {result}." ]
              []

          op
              "Vec3.sub"
              "The difference of two three-component vectors, component by component: one rounded difference each."
              "What is this vector minus that one?"
              [ host "a" "the first three-component vector"
                host "b" "the second three-component vector" ]
              []
              (result "The difference." [ "vector", "The components X, Y, Z." ])
              []
              [ "The difference is {result}." ]
              []

          op
              "Vec3.scale"
              "A three-component vector scaled by a number, component by component: one rounded product each."
              "What is this vector scaled by this number?"
              [ call "s" "The scale."; host "v" "the three-component vector" ]
              []
              (result "The scaled vector." [ "vector", "The components X, Y, Z." ])
              []
              [ "The vector scaled by {s} is {result}." ]
              []

          op
              "Vec3.negate"
              "A three-component vector with every component negated, exactly."
              "What is the opposite of this vector?"
              [ host "v" "the three-component vector" ]
              []
              (result "The opposite vector." [ "vector", "The components X, Y, Z." ])
              []
              [ "The opposite vector is {result}." ]
              []

          op
              "Vec3.dot"
              "The dot product of two three-component vectors, summed in component order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "What is the dot product of these two vectors?"
              [ host "a" "the first three-component vector"
                host "b" "the second three-component vector" ]
              []
              (result "The dot product." [ "value", "The dot product." ])
              [ "Where the true dot product lies beyond the largest double the answer is an infinity of its sign." ]
              [ "The dot product is {result}." ]
              []

          op
              "Vec3.cross"
              "The cross product of two three-component vectors, right-handed: each component a difference of two rounded products; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "What is the cross product of these two vectors?"
              [ host "a" "the first three-component vector"
                host "b" "the second three-component vector" ]
              []
              (result "The cross product." [ "vector", "The components X, Y, Z." ])
              [ "The cross product of x and y is z: right-handed." ]
              [ "The cross product is {result}." ]
              []

          op
              "Vec3.norm"
              "The length of a three-component vector, scaled by its largest magnitude so no square leaves the range of the doubles."
              "How long is this vector?"
              [ host "v" "the three-component vector" ]
              []
              (result "The length." [ "value", "The Euclidean length." ])
              [ "A vector holding a NaN has a NaN length; one holding an infinity and no NaN an infinite length." ]
              [ "The length is {result}." ]
              []

          op
              "Vec3.normalise"
              "The unit vector in the direction of a three-component vector: each component over the largest magnitude, then over the length of what that leaves, so a vector of any finite size, subnormal or near the largest double, is answered."
              "Which unit vector points the same way as this one?"
              [ host "v" "the three-component vector" ]
              [ notFinite; zeroVector ]
              (result "The unit vector." [ "vector", "The components X, Y, Z." ])
              []
              [ "The unit vector is {result}." ]
              [ "that the unit vector has a length of exactly one: it is one within a few units in the last place" ]

          op
              "Vec4.add"
              "The sum of two four-component vectors, component by component: one rounded sum each."
              "What is the sum of these two vectors?"
              [ host "a" "the first four-component vector"
                host "b" "the second four-component vector" ]
              []
              (result "The sum." [ "vector", "The components X, Y, Z, W." ])
              []
              [ "The sum is {result}." ]
              []

          op
              "Vec4.sub"
              "The difference of two four-component vectors, component by component: one rounded difference each."
              "What is this vector minus that one?"
              [ host "a" "the first four-component vector"
                host "b" "the second four-component vector" ]
              []
              (result "The difference." [ "vector", "The components X, Y, Z, W." ])
              []
              [ "The difference is {result}." ]
              []

          op
              "Vec4.scale"
              "A four-component vector scaled by a number, component by component: one rounded product each."
              "What is this vector scaled by this number?"
              [ call "s" "The scale."; host "v" "the four-component vector" ]
              []
              (result "The scaled vector." [ "vector", "The components X, Y, Z, W." ])
              []
              [ "The vector scaled by {s} is {result}." ]
              []

          op
              "Vec4.negate"
              "A four-component vector with every component negated, exactly."
              "What is the opposite of this vector?"
              [ host "v" "the four-component vector" ]
              []
              (result "The opposite vector." [ "vector", "The components X, Y, Z, W." ])
              []
              [ "The opposite vector is {result}." ]
              []

          op
              "Vec4.dot"
              "The dot product of two four-component vectors, summed in component order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "What is the dot product of these two vectors?"
              [ host "a" "the first four-component vector"
                host "b" "the second four-component vector" ]
              []
              (result "The dot product." [ "value", "The dot product." ])
              [ "Where the true dot product lies beyond the largest double the answer is an infinity of its sign." ]
              [ "The dot product is {result}." ]
              []

          op
              "Vec4.norm"
              "The length of a four-component vector, scaled by its largest magnitude so no square leaves the range of the doubles."
              "How long is this vector?"
              [ host "v" "the four-component vector" ]
              []
              (result "The length." [ "value", "The Euclidean length." ])
              [ "A vector holding a NaN has a NaN length; one holding an infinity and no NaN an infinite length." ]
              [ "The length is {result}." ]
              []

          op
              "Vec4.normalise"
              "The unit vector in the direction of a four-component vector: each component over the largest magnitude, then over the length of what that leaves, so a vector of any finite size, subnormal or near the largest double, is answered."
              "Which unit vector points the same way as this one?"
              [ host "v" "the four-component vector" ]
              [ notFinite; zeroVector ]
              (result "The unit vector." [ "vector", "The components X, Y, Z, W." ])
              []
              [ "The unit vector is {result}." ]
              [ "that the unit vector has a length of exactly one: it is one within a few units in the last place" ]

          op
              "Mat2.identity"
              "The 2×2 identity matrix."
              "What is the identity matrix of this order?"
              []
              []
              (result "The identity." [ "matrix", "The entries, column by column." ])
              []
              [ "The identity is {result}." ]
              []

          op
              "Mat2.ofArray"
              "A 2×2 matrix from its entries, listed column by column: the entry at row r and column c is at index c times the order plus r."
              "Which matrix do these entries, column by column, make?"
              [ host "entries" "the entries, column by column" ]
              [ wrongLength ]
              (result "The matrix." [ "matrix", "The entries, column by column." ])
              []
              [ "The matrix is {result}." ]
              []

          op
              "Mat2.toArray"
              "The entries of a 2×2 matrix, listed column by column, as a fresh array."
              "What are this matrix's entries, column by column?"
              [ host "m" "the 2×2 matrix" ]
              []
              (result "The entries." [ "entries", "The entries, column by column." ])
              []
              [ "The entries, column by column, are {result}." ]
              []

          op
              "Mat2.add"
              "The sum of two 2×2 matrices, entry by entry: one rounded sum each."
              "What is the sum of these two matrices?"
              [ host "a" "the first 2×2 matrix"; host "b" "the second 2×2 matrix" ]
              []
              (result "The sum." [ "matrix", "The entries, column by column." ])
              []
              [ "The sum is {result}." ]
              []

          op
              "Mat2.sub"
              "The difference of two 2×2 matrices, entry by entry: one rounded difference each."
              "What is this matrix minus that one?"
              [ host "a" "the first 2×2 matrix"; host "b" "the second 2×2 matrix" ]
              []
              (result "The difference." [ "matrix", "The entries, column by column." ])
              []
              [ "The difference is {result}." ]
              []

          op
              "Mat2.scale"
              "A 2×2 matrix scaled by a number, entry by entry: one rounded product each."
              "What is this matrix scaled by this number?"
              [ call "s" "The scale."; host "m" "the 2×2 matrix" ]
              []
              (result "The scaled matrix." [ "matrix", "The entries, column by column." ])
              []
              [ "The matrix scaled by {s} is {result}." ]
              []

          op
              "Mat2.transpose"
              "The transpose of a 2×2 matrix: every entry moved and none computed."
              "What is this matrix's transpose?"
              [ host "m" "the 2×2 matrix" ]
              []
              (result "The transpose." [ "matrix", "The entries, column by column." ])
              []
              [ "The transpose is {result}." ]
              []

          op
              "Mat2.multiply"
              "The product of two 2×2 matrices, the second applied first: each entry summed over the shared index in order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "What is the product of these two matrices?"
              [ host "a" "the first 2×2 matrix"; host "b" "the second 2×2 matrix" ]
              []
              (result "The product." [ "matrix", "The entries, column by column." ])
              [ "The product applies the second matrix first, as a column vector on the right sees it." ]
              [ "The product is {result}." ]
              [ "that the product commutes: matrices taken in the other order give another product" ]

          op
              "Mat2.apply"
              "A 2×2 matrix applied to a two-component column vector on its right: each component summed over the columns in order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range."
              "Where does this matrix take this vector?"
              [ host "m" "the 2×2 matrix"; host "v" "the two-component vector" ]
              []
              (result "The image." [ "vector", "The image, component by component." ])
              []
              [ "The matrix takes the vector to {result}." ]
              []

          op
              "Mat2.determinant"
              "The determinant of a 2×2 matrix by its cofactor expansion in a stated order; where an entry lies outside 2^±200 the same expansion is formed with an unbounded exponent and placed in the doubles once, so no entry or product is rounded away and the determinant is zero only where the expansion is."
              "What is this matrix's determinant?"
              [ host "m" "the 2×2 matrix" ]
              []
              (result "The determinant." [ "value", "The determinant." ])
              [ "A determinant beyond the largest double is an infinity of its sign; a matrix holding an entry not finite is answered by the same expansion on its entries as given." ]
              [ "The determinant is {result}." ]
              [ "that a determinant near zero proves the matrix singular: scale alone moves a determinant" ]

          op
              "Mat2.inverse"
              "The inverse of a 2×2 matrix: its adjugate over its determinant, each entry one quotient; where an entry lies outside 2^±200 both are formed with an unbounded exponent, so entries however far apart keep their digits."
              "What is this matrix's inverse?"
              [ host "m" "the 2×2 matrix" ]
              [ notFinite; singular; inverseOverflow ]
              (result "The inverse." [ "matrix", "The entries, column by column." ])
              [ "The inverse of a matrix whose determinant is not exactly zero is answered, however close to singular, unless an entry leaves the range of the doubles; an entry among the subnormals is rounded to 53 bits and then to its place." ]
              [ "The inverse is {result}." ]
              [ "that an inverse answered is accurate: an ill-conditioned matrix has an inaccurate one" ]

          op
              "Mat3.identity"
              "The 3×3 identity matrix."
              "What is the identity matrix of this order?"
              []
              []
              (result "The identity." [ "matrix", "The entries, column by column." ])
              []
              [ "The identity is {result}." ]
              []

          op
              "Mat3.ofArray"
              "A 3×3 matrix from its entries, listed column by column: the entry at row r and column c is at index c times the order plus r."
              "Which matrix do these entries, column by column, make?"
              [ host "entries" "the entries, column by column" ]
              [ wrongLength ]
              (result "The matrix." [ "matrix", "The entries, column by column." ])
              []
              [ "The matrix is {result}." ]
              []

          op
              "Mat3.toArray"
              "The entries of a 3×3 matrix, listed column by column, as a fresh array."
              "What are this matrix's entries, column by column?"
              [ host "m" "the 3×3 matrix" ]
              []
              (result "The entries." [ "entries", "The entries, column by column." ])
              []
              [ "The entries, column by column, are {result}." ]
              []

          op
              "Mat3.add"
              "The sum of two 3×3 matrices, entry by entry: one rounded sum each."
              "What is the sum of these two matrices?"
              [ host "a" "the first 3×3 matrix"; host "b" "the second 3×3 matrix" ]
              []
              (result "The sum." [ "matrix", "The entries, column by column." ])
              []
              [ "The sum is {result}." ]
              []

          op
              "Mat3.sub"
              "The difference of two 3×3 matrices, entry by entry: one rounded difference each."
              "What is this matrix minus that one?"
              [ host "a" "the first 3×3 matrix"; host "b" "the second 3×3 matrix" ]
              []
              (result "The difference." [ "matrix", "The entries, column by column." ])
              []
              [ "The difference is {result}." ]
              []

          op
              "Mat3.scale"
              "A 3×3 matrix scaled by a number, entry by entry: one rounded product each."
              "What is this matrix scaled by this number?"
              [ call "s" "The scale."; host "m" "the 3×3 matrix" ]
              []
              (result "The scaled matrix." [ "matrix", "The entries, column by column." ])
              []
              [ "The matrix scaled by {s} is {result}." ]
              []

          op
              "Mat3.transpose"
              "The transpose of a 3×3 matrix: every entry moved and none computed."
              "What is this matrix's transpose?"
              [ host "m" "the 3×3 matrix" ]
              []
              (result "The transpose." [ "matrix", "The entries, column by column." ])
              []
              [ "The transpose is {result}." ]
              []

          op
              "Mat3.multiply"
              "The product of two 3×3 matrices, the second applied first: each entry summed over the shared index in order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "What is the product of these two matrices?"
              [ host "a" "the first 3×3 matrix"; host "b" "the second 3×3 matrix" ]
              []
              (result "The product." [ "matrix", "The entries, column by column." ])
              [ "The product applies the second matrix first, as a column vector on the right sees it." ]
              [ "The product is {result}." ]
              [ "that the product commutes: matrices taken in the other order give another product" ]

          op
              "Mat3.apply"
              "A 3×3 matrix applied to a three-component column vector on its right: each component summed over the columns in order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range."
              "Where does this matrix take this vector?"
              [ host "m" "the 3×3 matrix"; host "v" "the three-component vector" ]
              []
              (result "The image." [ "vector", "The image, component by component." ])
              []
              [ "The matrix takes the vector to {result}." ]
              []

          op
              "Mat3.determinant"
              "The determinant of a 3×3 matrix by its cofactor expansion in a stated order; where an entry lies outside 2^±200 the same expansion is formed with an unbounded exponent and placed in the doubles once, so no entry or product is rounded away and the determinant is zero only where the expansion is."
              "What is this matrix's determinant?"
              [ host "m" "the 3×3 matrix" ]
              []
              (result "The determinant." [ "value", "The determinant." ])
              [ "A determinant beyond the largest double is an infinity of its sign; a matrix holding an entry not finite is answered by the same expansion on its entries as given." ]
              [ "The determinant is {result}." ]
              [ "that a determinant near zero proves the matrix singular: scale alone moves a determinant" ]

          op
              "Mat3.inverse"
              "The inverse of a 3×3 matrix: its adjugate over its determinant, each entry one quotient; where an entry lies outside 2^±200 both are formed with an unbounded exponent, so entries however far apart keep their digits."
              "What is this matrix's inverse?"
              [ host "m" "the 3×3 matrix" ]
              [ notFinite; singular; inverseOverflow ]
              (result "The inverse." [ "matrix", "The entries, column by column." ])
              [ "The inverse of a matrix whose determinant is not exactly zero is answered, however close to singular, unless an entry leaves the range of the doubles; an entry among the subnormals is rounded to 53 bits and then to its place." ]
              [ "The inverse is {result}." ]
              [ "that an inverse answered is accurate: an ill-conditioned matrix has an inaccurate one" ]

          op
              "Mat4.identity"
              "The 4×4 identity matrix."
              "What is the identity matrix of this order?"
              []
              []
              (result "The identity." [ "matrix", "The entries, column by column." ])
              []
              [ "The identity is {result}." ]
              []

          op
              "Mat4.ofArray"
              "A 4×4 matrix from its entries, listed column by column: the entry at row r and column c is at index c times the order plus r."
              "Which matrix do these entries, column by column, make?"
              [ host "entries" "the entries, column by column" ]
              [ wrongLength ]
              (result "The matrix." [ "matrix", "The entries, column by column." ])
              []
              [ "The matrix is {result}." ]
              []

          op
              "Mat4.toArray"
              "The entries of a 4×4 matrix, listed column by column, as a fresh array."
              "What are this matrix's entries, column by column?"
              [ host "m" "the 4×4 matrix" ]
              []
              (result "The entries." [ "entries", "The entries, column by column." ])
              []
              [ "The entries, column by column, are {result}." ]
              []

          op
              "Mat4.add"
              "The sum of two 4×4 matrices, entry by entry: one rounded sum each."
              "What is the sum of these two matrices?"
              [ host "a" "the first 4×4 matrix"; host "b" "the second 4×4 matrix" ]
              []
              (result "The sum." [ "matrix", "The entries, column by column." ])
              []
              [ "The sum is {result}." ]
              []

          op
              "Mat4.sub"
              "The difference of two 4×4 matrices, entry by entry: one rounded difference each."
              "What is this matrix minus that one?"
              [ host "a" "the first 4×4 matrix"; host "b" "the second 4×4 matrix" ]
              []
              (result "The difference." [ "matrix", "The entries, column by column." ])
              []
              [ "The difference is {result}." ]
              []

          op
              "Mat4.scale"
              "A 4×4 matrix scaled by a number, entry by entry: one rounded product each."
              "What is this matrix scaled by this number?"
              [ call "s" "The scale."; host "m" "the 4×4 matrix" ]
              []
              (result "The scaled matrix." [ "matrix", "The entries, column by column." ])
              []
              [ "The matrix scaled by {s} is {result}." ]
              []

          op
              "Mat4.transpose"
              "The transpose of a 4×4 matrix: every entry moved and none computed."
              "What is this matrix's transpose?"
              [ host "m" "the 4×4 matrix" ]
              []
              (result "The transpose." [ "matrix", "The entries, column by column." ])
              []
              [ "The transpose is {result}." ]
              []

          op
              "Mat4.multiply"
              "The product of two 4×4 matrices, the second applied first: each entry summed over the shared index in order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "What is the product of these two matrices?"
              [ host "a" "the first 4×4 matrix"; host "b" "the second 4×4 matrix" ]
              []
              (result "The product." [ "matrix", "The entries, column by column." ])
              [ "The product applies the second matrix first, as a column vector on the right sees it." ]
              [ "The product is {result}." ]
              [ "that the product commutes: matrices taken in the other order give another product" ]

          op
              "Mat4.apply"
              "A 4×4 matrix applied to a four-component column vector on its right: each component summed over the columns in order from positive zero, each product rounded before it is added; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range."
              "Where does this matrix take this vector?"
              [ host "m" "the 4×4 matrix"; host "v" "the four-component vector" ]
              []
              (result "The image." [ "vector", "The image, component by component." ])
              []
              [ "The matrix takes the vector to {result}." ]
              []

          op
              "Mat4.determinant"
              "The determinant of a 4×4 matrix by its cofactor expansion in a stated order; where an entry lies outside 2^±200 the same expansion is formed with an unbounded exponent and placed in the doubles once, so no entry or product is rounded away and the determinant is zero only where the expansion is."
              "What is this matrix's determinant?"
              [ host "m" "the 4×4 matrix" ]
              []
              (result "The determinant." [ "value", "The determinant." ])
              [ "A determinant beyond the largest double is an infinity of its sign; a matrix holding an entry not finite is answered by the same expansion on its entries as given." ]
              [ "The determinant is {result}." ]
              [ "that a determinant near zero proves the matrix singular: scale alone moves a determinant" ]

          op
              "Mat4.inverse"
              "The inverse of a 4×4 matrix: its adjugate over its determinant, each entry one quotient; where an entry lies outside 2^±200 both are formed with an unbounded exponent, so entries however far apart keep their digits."
              "What is this matrix's inverse?"
              [ host "m" "the 4×4 matrix" ]
              [ notFinite; singular; inverseOverflow ]
              (result "The inverse." [ "matrix", "The entries, column by column." ])
              [ "The inverse of a matrix whose determinant is not exactly zero is answered, however close to singular, unless an entry leaves the range of the doubles; an entry among the subnormals is rounded to 53 bits and then to its place." ]
              [ "The inverse is {result}." ]
              [ "that an inverse answered is accurate: an ill-conditioned matrix has an inaccurate one" ]

          op
              "Quaternion.identity"
              "The quaternion of the identity rotation, one."
              "Which quaternion leaves every vector where it is?"
              []
              []
              (result "The identity." [ "quaternion", "The components W, X, Y, Z." ])
              []
              [ "The identity quaternion is {result}." ]
              []

          op
              "Quaternion.multiply"
              "Hamilton's product of two quaternions, the second applied first as a rotation: the geometric algebra's rotor product term for term, so the two agree in every bit wherever the rotor's answer is finite; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range, so no small term is lost and no answer in range overflows."
              "Which rotation is this one after that one?"
              [ host "a" "the rotation applied second"
                host "b" "the rotation applied first" ]
              []
              (result "The product." [ "quaternion", "The components W, X, Y, Z." ])
              [ "The product applies the second quaternion first." ]
              [ "The product is {result}." ]
              [ "that the product commutes" ]

          op
              "Quaternion.conjugate"
              "The conjugate of a quaternion, its vector part negated exactly: the inverse rotation of a unit quaternion."
              "What is this quaternion's conjugate?"
              [ host "q" "the quaternion" ]
              []
              (result "The conjugate." [ "quaternion", "The components W, X, Y, Z." ])
              []
              [ "The conjugate is {result}." ]
              []

          op
              "Quaternion.norm"
              "The length of a quaternion, scaled by its largest magnitude so no square leaves the range of the doubles."
              "How long is this quaternion?"
              [ host "q" "the quaternion" ]
              []
              (result "The length." [ "value", "The length." ])
              []
              [ "The length is {result}." ]
              []

          op
              "Quaternion.normalise"
              "The unit quaternion in the direction of a quaternion, formed as a unit vector is."
              "Which unit quaternion names the same rotation as this one?"
              [ host "q" "the quaternion" ]
              [ notFinite; zeroQuaternion ]
              (result "The unit quaternion." [ "quaternion", "The components W, X, Y, Z." ])
              []
              [ "The unit quaternion is {result}." ]
              []

          op
              "Quaternion.rotate"
              "A vector rotated by a quaternion, as q v q-bar: for a unit quaternion the rotation it names; another also scales by its squared length. Both products are formed with an unbounded exponent and placed in the doubles once where one could leave the normal range."
              "Where does this rotation take this vector?"
              [ host "q" "the quaternion"; host "v" "the vector" ]
              []
              (result "The rotated vector." [ "vector", "The components X, Y, Z." ])
              [ "Nothing is normalised: rotate by a unit quaternion for a rotation alone." ]
              [ "The rotation takes the vector to {result}." ]
              []

          op
              "Quaternion.toMatrix"
              "The 3×3 matrix of the rotation a quaternion names, times its squared length: the rotation matrix of a unit quaternion; formed with an unbounded exponent and placed in the doubles once where a product could leave the normal range."
              "Which matrix rotates as this quaternion does?"
              [ host "q" "the quaternion" ]
              []
              (result "The matrix." [ "matrix", "The entries, column by column." ])
              []
              [ "The matrix is {result}." ]
              []

          op
              "Quaternion.ofMatrix"
              "The unit quaternion of a rotation matrix, by the largest of the trace and the diagonal; W not negative, and at a half turn the largest axis component positive, as the geometric algebra chooses."
              "Which quaternion names the rotation this matrix makes?"
              [ call
                    "tolerance"
                    "The largest departure from orthonormality admitted: the largest magnitude of the transpose times the matrix less the identity."
                host "m" "the rotation matrix" ]
              [ notFiniteParameter; invalidParameter; notFinite; notARotation ]
              (result "The quaternion." [ "quaternion", "The components W, X, Y, Z." ])
              []
              [ "The quaternion is {result}." ]
              []

          op
              "Quaternion.ofAxisAngle"
              "The unit quaternion of a rotation by an angle in radians counter-clockwise about an axis, seen from its tip: the cosine and sine of half the angle, the axis normalised."
              "Which quaternion rotates by this angle about this axis?"
              [ host "axis" "the axis of rotation"
                call "angle" "The angle in radians, counter-clockwise seen from the tip of the axis." ]
              [ notFiniteParameter; notFinite; zeroVector ]
              (result "The quaternion." [ "quaternion", "The components W, X, Y, Z." ])
              []
              [ "The rotation by {angle} radians is {result}." ]
              []

          op
              "Quaternion.toAxisAngle"
              "The axis and the angle of the rotation a quaternion names: the vector part normalised, and twice the arc tangent of its length over W, from zero to two pi."
              "About which axis, and by how much, does this quaternion rotate?"
              [ host "q" "the quaternion" ]
              [ notFinite; noAxis ]
              (result
                  "The axis and the angle."
                  [ "axis", "The unit axis."
                    "angle", "The angle in radians, from zero to two pi." ])
              [ "An angle above pi is the shorter turn the other way about the reversed axis." ]
              [ "The rotation is {result}." ]
              []

          op
              "Quaternion.slerp"
              "The rotation a fraction of the way from one rotation to another along the shorter arc, at a constant rate: both normalised, the second negated where they point apart."
              "Which rotation lies this fraction of the way from this one to that one?"
              [ call "t" "The fraction of the way, from zero to one."
                host "a" "the rotation at zero"
                host "b" "the rotation at one" ]
              [ notFiniteParameter; invalidParameter; notFinite; zeroQuaternion ]
              (result "The interpolated quaternion." [ "quaternion", "The components W, X, Y, Z." ])
              [ "At one the answer is the second rotation, negated where the two pointed apart: the same rotation." ]
              [ "The rotation {t} of the way along is {result}." ]
              []

          op
              "Transform2.translation"
              "The 3×3 homogeneous matrix of a translation of the plane: the offset in the last column."
              "Which matrix moves the plane by this offset?"
              [ host "offset" "the offset" ]
              []
              (result
                  "The transform."
                  [ "matrix", "The entries of the homogeneous matrix of the plane, column by column." ])
              [ "A translation moves a point and leaves a direction alone." ]
              [ "The translation is {result}." ]
              []

          op
              "Transform2.rotation"
              "The 3×3 homogeneous matrix of a rotation of the plane about the origin by an angle in radians, counter-clockwise from x towards y."
              "Which matrix turns the plane by this angle?"
              [ call "angle" "The angle in radians, counter-clockwise." ]
              [ notFiniteParameter ]
              (result
                  "The transform."
                  [ "matrix", "The entries of the homogeneous matrix of the plane, column by column." ])
              []
              [ "The rotation by {angle} radians is {result}." ]
              []

          op
              "Transform2.scale"
              "The 3×3 homogeneous matrix of a scale of the plane about the origin, one factor for each axis."
              "Which matrix scales the plane by these factors?"
              [ host "factors" "the factor for each axis" ]
              []
              (result
                  "The transform."
                  [ "matrix", "The entries of the homogeneous matrix of the plane, column by column." ])
              [ "A negative factor reflects; a zero factor flattens onto the other axis." ]
              [ "The scale is {result}." ]
              []

          op
              "Transform2.shear"
              "The 3×3 homogeneous matrix of a shear of the plane: x gains kx times y, and y gains ky times x."
              "Which matrix shears the plane by these factors?"
              [ call "kx" "The share of y added to x."
                call "ky" "The share of x added to y." ]
              []
              (result
                  "The transform."
                  [ "matrix", "The entries of the homogeneous matrix of the plane, column by column." ])
              []
              [ "The shear is {result}." ]
              []

          op
              "Transform2.orthographic"
              "The 3×3 homogeneous matrix taking a rectangle onto the square from minus one to one: its extents formed from the bounds' difference, or from their halves where that overflows, so no finite bounds overflow and bounds near the least double keep their digits."
              "Which matrix maps this rectangle onto the square about the origin?"
              [ call "left" "The left bound."
                call "right" "The right bound."
                call "bottom" "The bottom bound."
                call "top" "The top bound." ]
              [ notFiniteParameter; degenerateVolume; entryOutOfRange ]
              (result
                  "The transform."
                  [ "matrix", "The entries of the homogeneous matrix of the plane, column by column." ])
              []
              [ "The projection is {result}." ]
              []

          op
              "Transform2.point"
              "A point of the plane transformed: given a weight of one, transformed, and divided by the weight it lands with. The weight and the coordinates are formed with an unbounded exponent, so a point is answered wherever its quotient lies in range, though they over- or underflow."
              "Where does this transform take this point?"
              [ host "m" "the homogeneous transform of the plane"; host "p" "the point" ]
              [ notFinite; pointAtInfinity; pointOutOfRange ]
              (result "The transformed point." [ "point", "The coordinates X, Y." ])
              [ "A point is moved by a translation; a direction is not." ]
              [ "The transform takes the point to {result}." ]
              []

          op
              "Transform2.direction"
              "A direction of the plane transformed: the transform's linear part alone, so no translation reaches it."
              "Where does this transform take this direction?"
              [ host "m" "the homogeneous transform of the plane"; host "d" "the direction" ]
              []
              (result "The transformed direction." [ "direction", "The components X, Y." ])
              [ "A direction is not moved by a translation." ]
              [ "The transform takes the direction to {result}." ]
              []

          op
              "Transform3.translation"
              "The 4×4 homogeneous matrix of a translation of space: the offset in the last column."
              "Which matrix moves space by this offset?"
              [ host "offset" "the offset" ]
              []
              (result "The transform." [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              [ "A translation moves a point and leaves a direction alone." ]
              [ "The translation is {result}." ]
              []

          op
              "Transform3.ofQuaternion"
              "The 4×4 homogeneous matrix of the rotation a quaternion names, times its squared length."
              "Which matrix rotates space as this quaternion does?"
              [ host "q" "the quaternion" ]
              []
              (result "The transform." [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              []
              [ "The rotation is {result}." ]
              []

          op
              "Transform3.rotation"
              "The 4×4 homogeneous matrix of a rotation of space by an angle in radians counter-clockwise about an axis through the origin, seen from its tip."
              "Which matrix turns space by this angle about this axis?"
              [ host "axis" "the axis of rotation"
                call "angle" "The angle in radians, counter-clockwise seen from the tip of the axis." ]
              [ notFiniteParameter; notFinite; zeroVector ]
              (result "The transform." [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              []
              [ "The rotation by {angle} radians is {result}." ]
              []

          op
              "Transform3.scale"
              "The 4×4 homogeneous matrix of a scale of space about the origin, one factor for each axis."
              "Which matrix scales space by these factors?"
              [ host "factors" "the factor for each axis" ]
              []
              (result "The transform." [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              [ "A negative factor reflects; a zero factor flattens." ]
              [ "The scale is {result}." ]
              []

          op
              "Transform3.shear"
              "The 4×4 homogeneous matrix of a shear of space: each coordinate gains the stated share of each of the other two."
              "Which matrix shears space by these factors?"
              [ call "xy" "The share of y added to x."
                call "xz" "The share of z added to x."
                call "yx" "The share of x added to y."
                call "yz" "The share of z added to y."
                call "zx" "The share of x added to z."
                call "zy" "The share of y added to z." ]
              []
              (result "The transform." [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              []
              [ "The shear is {result}." ]
              []

          op
              "Transform3.lookAt"
              "The 4×4 view matrix of a camera at an eye looking at a target with up above: right-handed, the camera looking down minus z with y up, the eye taken to the origin. Up is read for its direction alone, at any size, subnormal included; where it lies nearly along the view the side axis is made perpendicular to the view again."
              "Which matrix puts space in the view from this eye towards this target?"
              [ host "eye" "the eye"
                host "target" "the point looked at"
                host "up" "the direction that is up" ]
              [ notFinite; degenerateView; entryOutOfRange ]
              (result "The view." [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              []
              [ "The view is {result}." ]
              [ "that an up nearly along the view fixes the side axis well: the axis is perpendicular to the view, but its direction rests on the last digits of up" ]

          op
              "Transform3.perspective"
              "The 4×4 perspective projection with a vertical field of view in radians and a width over height, the near plane mapped to depth zero and the far plane to depth one, the camera looking down minus z."
              "Which matrix projects this view frustum?"
              [ call "fovY" "The vertical field of view in radians, between zero and pi."
                call "aspect" "The width over the height."
                call "near" "The distance to the near plane."
                call "far" "The distance to the far plane." ]
              [ notFiniteParameter; invalidParameter; entryOutOfRange ]
              (result
                  "The projection."
                  [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              [ "Depth runs from zero at the near plane to one at the far plane." ]
              [ "The projection is {result}." ]
              [ "that depth is linear in distance: it is not under a perspective projection" ]

          op
              "Transform3.orthographic"
              "The 4×4 orthographic projection of a box onto the square from minus one to one, the near plane mapped to depth zero and the far plane to depth one: its extents formed from the bounds' difference, or from their halves where that overflows, so no finite bounds overflow and bounds near the least double keep their digits."
              "Which matrix projects this box?"
              [ call "left" "The left bound."
                call "right" "The right bound."
                call "bottom" "The bottom bound."
                call "top" "The top bound."
                call "near" "The distance to the near plane."
                call "far" "The distance to the far plane." ]
              [ notFiniteParameter; degenerateVolume; entryOutOfRange ]
              (result
                  "The projection."
                  [ "matrix", "The entries of the homogeneous matrix of space, column by column." ])
              [ "Depth runs from zero at the near plane to one at the far plane." ]
              [ "The projection is {result}." ]
              []

          op
              "Transform3.point"
              "A point of space transformed: given a weight of one, transformed, and divided by the weight it lands with, so a projection reaches it. The weight and the coordinates are formed with an unbounded exponent, so a point is answered wherever its quotient lies in range, though they over- or underflow."
              "Where does this transform take this point?"
              [ host "m" "the homogeneous transform of space"; host "p" "the point" ]
              [ notFinite; pointAtInfinity; pointOutOfRange ]
              (result "The transformed point." [ "point", "The coordinates X, Y, Z." ])
              [ "A point is moved by a translation and divided by its weight; a direction is neither." ]
              [ "The transform takes the point to {result}." ]
              []

          op
              "Transform3.direction"
              "A direction of space transformed: the transform's linear part alone, so no translation and no projection reaches it."
              "Where does this transform take this direction?"
              [ host "m" "the homogeneous transform of space"; host "d" "the direction" ]
              []
              (result "The transformed direction." [ "direction", "The components X, Y, Z." ])
              [ "A direction is not moved by a translation." ]
              [ "The transform takes the direction to {result}." ]
              [] ]
