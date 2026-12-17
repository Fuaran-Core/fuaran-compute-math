namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.LinearAlgebra`, one per row of `Operations.exactness` (with compute#3's
/// `Signal.convolve`, `D1000003.1`). Read against the
/// decision that governs the package (D49 of the repository it was cut from): every sum is formed in a
/// stated order from positive zero, each product rounded before it is added, so a result is the same bits
/// on every host; a shape that does not fit is a typed refusal. Matrices and vectors are values of the host
/// program: a call cannot carry them, so each is a host-supplied input.
module internal LinearAlgebraCards =

    open Author

    let private pinned =
        "a result as differing between hosts: every sum is formed in a stated order, the same bits on every host"

    let private op operation summary answers arguments refusals outputs rules say : Authored =
        { card operation summary answers with
            Arguments = arguments
            Refusals = refusals
            Outputs = outputs
            Interpretation = reading rules say [ pinned ]
            Presentation = shown [ "the answer" ] }

    let private m = host "m" "the matrix"
    let private x = host "x" "the first vector"
    let private y = host "y" "the second vector"
    let private r = host "r" "the upper-triangular factor"

    let private shapeMismatch (what: string) =
        refusal
            "ShapeMismatch"
            (sprintf "the shapes fit: %s" what)
            "supply operands whose shapes fit; the refusal names both shapes"

    let private notFinite =
        refusal "NotFinite" "every entry is finite" "remove or repair the entry the refusal names, by row and column"

    let private singular =
        refusal
            "Singular"
            "every diagonal entry of the factor is non-zero"
            "the system has no unique solution; the refusal names the lowest zero diagonal"

    let private decodeError =
        refusal
            "DecodeError"
            "the wire value holds a matrix"
            "repair the wire value; the refusal names the member at fault"

    let private one (name: string) (meaning: string) = result meaning [ name, meaning ]
    let private vector = one "vector" "The resulting vector."
    let private matrix = one "matrix" "The resulting matrix."

    let authored: Authored list =
        [ op
              "Matrix.rows"
              "The number of rows of a matrix."
              "How many rows has this matrix?"
              [ m ]
              []
              (one "rows" "The number of rows.")
              []
              [ "The matrix has {result} rows." ]
          op
              "Matrix.cols"
              "The number of columns of a matrix."
              "How many columns has this matrix?"
              [ m ]
              []
              (one "cols" "The number of columns.")
              []
              [ "The matrix has {result} columns." ]
          op
              "Matrix.dims"
              "The shape of a matrix: its rows and its columns."
              "What shape is this matrix?"
              [ m ]
              []
              (result "The shape." [ "rows", "The number of rows."; "cols", "The number of columns." ])
              []
              [ "The matrix's shape is in {result}." ]
          op
              "Matrix.item"
              "The element at a row and a column of a matrix, both counted from zero."
              "What is this matrix's element at this row and column?"
              [ bounded "i" "The row, from zero." (Some 0.0) None
                bounded "j" "The column, from zero." (Some 0.0) None
                m ]
              []
              (one "value" "The element.")
              [ "A row or column outside the shape is raised as an error, not answered." ]
              [ "The element at row {i} and column {j} is {result}." ]
          op
              "Matrix.init"
              "Builds a matrix of a given shape whose element at each row and column is a function of the two, called column by column."
              "What matrix does this function of row and column describe?"
              [ bounded "rows" "The number of rows." (Some 0.0) None
                bounded "cols" "The number of columns." (Some 0.0) None
                host "f" "the function of row and column giving each element" ]
              []
              matrix
              [ "A negative dimension, or a shape of more elements than one array holds, is raised as an error: a shape is an argument, not data." ]
              [ "The matrix of {rows} rows and {cols} columns is in {result}." ]
          op
              "Matrix.identity"
              "The identity matrix of a given order."
              "What is the identity matrix of this order?"
              [ bounded "n" "The order." (Some 0.0) None ]
              []
              matrix
              [ "A negative order is raised as an error." ]
              [ "The identity of order {n} is in {result}." ]
          op
              "Matrix.ofColumns"
              "Builds a matrix from its columns, in order, copied once into contiguous column-major storage."
              "What matrix has these columns?"
              [ host "columns" "the columns, in order" ]
              [ shapeMismatch "every column has the length of the first" ]
              matrix
              [ "Columns holding more elements than one array holds are raised as an error." ]
              [ "The matrix of these columns is in {result}." ]
          op
              "Matrix.column"
              "One column of a matrix, as a view of its storage."
              "What is this column of the matrix?"
              [ bounded "j" "The column, from zero." (Some 0.0) None; m ]
              []
              vector
              [ "The column is a view, not a copy; a column outside the shape is raised as an error." ]
              [ "Column {j} is in {result}." ]
          op
              "Matrix.columns"
              "Every column of a matrix, in order, each a view of its storage."
              "What are this matrix's columns?"
              [ m ]
              []
              (one "columns" "The columns, in order.")
              [ "Each column is a view, not a copy." ]
              [ "The columns are in {result}." ]
          op
              "Matrix.transpose"
              "The transpose of a matrix: every element moved and none computed."
              "What is this matrix's transpose?"
              [ m ]
              []
              matrix
              []
              [ "The transpose is in {result}." ]
          op
              "Matrix.toColumnMajor"
              "The elements of a matrix in column-major order, as a fresh array."
              "What are this matrix's elements, column by column?"
              [ m ]
              []
              (one "elements" "The elements, column by column.")
              []
              [ "The elements, column by column, are in {result}." ]
          op
              "Blas.dot"
              "The dot product of two vectors, summed in index order from positive zero, each product rounded before it is added."
              "What is the dot product of these two vectors?"
              [ x; y ]
              [ shapeMismatch "the two vectors have one length" ]
              (one "value" "The dot product.")
              []
              [ "The dot product is {result}." ]
          op
              "Blas.axpy"
              "A scaled vector plus a vector, element by element: one rounded product, then one rounded sum."
              "What is this multiple of one vector plus another?"
              [ call "a" "The scale."; x; y ]
              [ shapeMismatch "the two vectors have one length" ]
              vector
              []
              [ "The vector scaled by {a} plus the other is in {result}." ]
          op
              "Blas.scale"
              "A vector scaled by a number, element by element."
              "What is this vector scaled by this number?"
              [ call "a" "The scale."; x ]
              []
              vector
              []
              [ "The vector scaled by {a} is in {result}." ]
          op
              "Blas.add"
              "The sum of two vectors, element by element."
              "What is the sum of these vectors?"
              [ x; y ]
              [ shapeMismatch "the two vectors have one length" ]
              vector
              []
              [ "The sum is in {result}." ]
          op
              "Blas.sub"
              "The difference of two vectors, element by element."
              "What is the difference of these vectors?"
              [ x; y ]
              [ shapeMismatch "the two vectors have one length" ]
              vector
              []
              [ "The difference is in {result}." ]
          op
              "Blas.norm2"
              "The Euclidean norm of a vector, scaled by its largest magnitude so that no square overflows, folded in index order."
              "How long is this vector?"
              [ x ]
              []
              (one "value" "The norm.")
              [ "Zero for an empty or all-zero vector, NaN when any element is NaN, infinite when any is infinite." ]
              [ "The vector's length is {result}." ]
          op
              "Blas.gemv"
              "A matrix times a vector, column by column, so each element is the dot product of a row with the vector in column order."
              "What is this matrix times this vector?"
              [ host "a" "the matrix"
                host "x" "the vector, as long as the matrix has columns" ]
              [ shapeMismatch "the vector has as many elements as the matrix has columns" ]
              vector
              []
              [ "The product is in {result}." ]
          op
              "Blas.gemm"
              "The product of two matrices, each element the dot product of a row of the first with a column of the second in order from positive zero."
              "What is the product of these matrices?"
              [ host "a" "the left matrix"; host "b" "the right matrix" ]
              [ shapeMismatch "the left matrix has as many columns as the right has rows" ]
              matrix
              [ "A product of more elements than one array holds is raised as an error." ]
              [ "The product is in {result}." ]
          op
              "Blas.gram"
              "The Gram matrix of a matrix, its transpose times itself, exactly symmetric."
              "What is this matrix's Gram matrix?"
              [ host "a" "the matrix" ]
              []
              matrix
              [ "For diagnostics only: a fit solves through a factorization of the matrix, never through its Gram matrix, whose condition number is the square of the matrix's." ]
              [ "The Gram matrix is in {result}." ]
          op
              "UpperTriangular.ofMatrix"
              "Admits a matrix as an upper-triangular factor, after checking that it is square, that every entry is finite and that every entry below the diagonal is exactly zero."
              "Is this matrix an upper-triangular factor?"
              [ m ]
              [ shapeMismatch "the matrix is square"
                notFinite
                refusal
                    "NotTriangular"
                    "every entry below the diagonal is exactly zero"
                    "the refusal names the first entry below the diagonal that is not zero" ]
              (one "factor" "The factor.")
              [ "The checks run in that order, each naming the first offender in column-major order." ]
              [ "The factor is in {result}." ]
          op
              "UpperTriangular.toMatrix"
              "An upper-triangular factor as a plain matrix."
              "What matrix is this factor?"
              [ r ]
              []
              matrix
              []
              [ "The factor's matrix is in {result}." ]
          op
              "UpperTriangular.order"
              "The order of an upper-triangular factor: its rows, equal to its columns."
              "What order is this factor?"
              [ r ]
              []
              (one "order" "The order.")
              []
              [ "The factor's order is {result}." ]
          op
              "UpperTriangular.solveUpper"
              "Solves an upper-triangular system by back substitution, in a stated column order."
              "What vector does this upper-triangular factor take to this right-hand side?"
              [ r; host "b" "the right-hand side" ]
              [ singular
                shapeMismatch "the right-hand side has as many elements as the factor's order" ]
              vector
              [ "A zero diagonal is refused before any arithmetic." ]
              [ "The solution is in {result}." ]
          op
              "UpperTriangular.solveUpperT"
              "Solves the transposed upper-triangular system by forward substitution, in a stated order."
              "What vector does this factor's transpose take to this right-hand side?"
              [ r; host "b" "the right-hand side" ]
              [ singular
                shapeMismatch "the right-hand side has as many elements as the factor's order" ]
              vector
              [ "A zero diagonal is refused before any arithmetic." ]
              [ "The solution is in {result}." ]
          op
              "Givens.make"
              "The Givens rotation taking a pair to its scaled norm and zero."
              "Which rotation zeroes the second of these two numbers?"
              [ call "a" "The first of the pair."
                call "b" "The second, which the rotation zeroes." ]
              []
              (result "The rotation." [ "c", "The cosine."; "s", "The sine."; "r", "The radius, the pair's norm." ])
              [ "A zero second number gives the identity rotation; a NaN second number makes all three NaN." ]
              [ "The rotation taking the pair {a} and {b} to its norm is in {result}." ]
          op
              "Givens.apply"
              "Applies a Givens rotation to a pair, in a stated operand order."
              "What does this rotation make of this pair?"
              [ host "g" "the rotation"
                call "x" "The first of the pair."
                call "y" "The second of the pair." ]
              []
              (result "The rotated pair." [ "x", "The first, rotated."; "y", "The second, rotated." ])
              [ "The identity rotation returns the pair unchanged, bit for bit." ]
              [ "The pair {x} and {y}, rotated, is in {result}." ]
          op
              "QR.householder"
              "The upper-triangular factor of a matrix by Householder reflections, with a non-negative diagonal: the batch factorization."
              "What is this matrix's triangular factor?"
              [ host "a" "the matrix" ]
              [ notFinite ]
              (one "factor" "The factor.")
              [ "Not the same bits as the streaming factor a regression accumulates over the same rows; the two agree within a stated tolerance, and a fit is always the streaming one." ]
              [ "The triangular factor is in {result}." ]
          op
              "QR.pivoted"
              "The Householder factorization with column pivoting, which reports the matrix's numerical rank and the columns aliased."
              "What is this matrix's numerical rank, and which columns are aliased?"
              [ host "a" "the matrix" ]
              [ notFinite ]
              (result
                  "The pivoted factorization."
                  [ "factor", "The factor."
                    "rank", "The numerical rank."
                    "aliased", "The original indices of the aliased columns." ])
              [ "A position is negligible when its diagonal entry is at most a stated multiple of the unit roundoff times its column's norm; the rank counts the positions that are not." ]
              [ "The rank and the aliased columns are in {result}." ]
          op
              "LinAlgWire.matrixToJson"
              "A matrix as a wire value."
              "What wire value carries this matrix?"
              [ m ]
              []
              (one "value" "The wire value.")
              []
              [ "The wire value is in {result}." ]
          op
              "LinAlgWire.matrixOfJson"
              "The matrix a wire value holds, or a typed refusal."
              "What matrix does this wire value hold?"
              [ host "value" "the wire value" ]
              [ decodeError ]
              matrix
              [ "A member outside the closed set, a wrong type tag, a negative or oversized shape, or a bits member of the wrong length is refused." ]
              [ "The matrix is in {result}." ]
          op
              "LinAlgWire.encodeMatrix"
              "The canonical text of a matrix: the same bytes on every host."
              "What is this matrix's canonical text?"
              [ m ]
              []
              (one "text" "The canonical text.")
              []
              [ "The canonical text is in {result}." ]
          op
              "LinAlgWire.decodeMatrix"
              "The matrix canonical text holds, or a typed refusal."
              "What matrix does this text hold?"
              [ call "text" "The canonical text." ]
              [ decodeError ]
              matrix
              []
              [ "The matrix is in {result}." ]
          // compute#3 (D1000003.1): the one convolution of the repository.
          op
              "Signal.convolve"
              "The full discrete convolution of two vectors: entry k is the sum of x[i] times y[k − i] over every i with both in range, summed in index order from positive zero, each product rounded before it is added. A direct sum, never a transform."
              "What is the convolution of these two vectors: the coefficients of the product of two polynomials, or the distribution of a sum of two independent counts?"
              [ x; y ]
              []
              (one
                  "vector"
                  "The convolution: one entry fewer than the two lengths together, or none when either vector is empty.")
              [ "The order is stated, so convolving x with y and y with x give the same values and may differ in the last place; each is the same bits on every host."
                "Over whole numbers small enough to be exact, the convolution is the exact polynomial product." ]
              [ "The convolution of the two vectors is in {result}." ] ]
