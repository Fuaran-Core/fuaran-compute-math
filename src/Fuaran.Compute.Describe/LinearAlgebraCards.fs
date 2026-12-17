namespace Fuaran.Compute.Describe

/// The cards of `Fuaran.Compute.LinearAlgebra`, one per row of `Operations.exactness` (with compute#3's
/// `Signal.convolve`, `D1000003.1`, compute#5's factorizations, `D1000005.1`, and compute#6's
/// eigenvalues, `D1000006.1`). Read against the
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

    // compute#5: the factorizations' arguments and the cases of `FactorError` they answer.
    let private a = host "a" "the square matrix"
    let private f = host "f" "the factor"
    let private b = host "b" "the right-hand side"

    let private notSquare =
        refusal "NotSquare" "the matrix is square" "supply a square matrix; the refusal names its shape"

    let private factorNotFinite =
        refusal "NotFinite" "every entry is finite" "remove or repair the entry the refusal names, by row and column"

    let private rightSideLength =
        refusal
            "RightSideLength"
            "the right-hand side has one entry for each row of the matrix"
            "supply a right-hand side of the factor's order; the refusal names both"

    let private rightSideNotFinite =
        refusal
            "RightSideNotFinite"
            "every entry of the right-hand side is finite"
            "remove or repair the entry the refusal names"

    let private factorSingular =
        refusal
            "Singular"
            "every pivot of the factor is non-zero"
            "the matrix is singular, or so near it that the elimination's own rounding cancelled a pivot to zero (never an entry rounded away, which LU.factor refuses): the system has no unique solution; the refusal names the lowest column with a zero pivot"

    let private pivotUnderflow =
        refusal
            "PivotUnderflow"
            "no pivot of the elimination lost its digits to gradual underflow"
            "the matrix's entries span so far below the double range that a pivot cannot be held to working precision; rescale the matrix; the refusal names the column"

    let private solutionOverflow =
        refusal
            "SolutionOverflow"
            "every entry of the solution is within the double range"
            "the solution is too large to hold; rescale the right-hand side; the refusal names the first entry"

    let private factorDecodeError =
        refusal
            "DecodeError"
            "the wire value holds a factor"
            "repair the wire value; the refusal names the member at fault"

    // compute#6: the cases of `EigenError`, and what every eigenvalue answer is read by.
    let private eigenNotFinite =
        refusal
            "NotFinite"
            "every entry is finite"
            "remove or repair the entry the refusal names, by row and column, the first in column-major order"

    let private eigenOverflow =
        refusal
            "Overflow"
            "every eigenvalue is within the double range"
            "an eigenvalue is too large for a double to hold; divide the matrix by a power of two and multiply the eigenvalues back yourself; the refusal names the lowest position"

    let private eigenvalues =
        result
            "The eigenvalues: one row for each, in the method's own order, which is pinned."
            [ "real", "The real part."
              "imaginary", "The imaginary part: zero for a real eigenvalue."
              "iterations", "The QR iterations run, on all the eigenvalues together." ]

    let private eigenRules =
        [ "The order is the method's own, not a sorted one. The rows fall into the strongly connected components of the matrix's non-zero pattern (rows that reach each other through non-zero entries); the components come in the order of their lowest rows, and each fills as many adjacent positions as it has rows with its own eigenvalues, in the order the iteration reaches them on its rows and columns taken ascending. A matrix with no zero entry is one component. A triangular matrix, in its own order or with its rows and columns reordered together, answers its diagonal entries exactly and in order."
          "A finite entry that joins two components touches no eigenvalue and is never read after the check that every entry is finite, whatever its size: it cannot cost an eigenvalue its accuracy, and it cannot cause a refusal. A NaN or an infinity there is refused NotFinite, as anywhere in the matrix."
          "A complex eigenvalue is one of a conjugate pair at adjacent positions: the one with the positive imaginary part first, then its conjugate, with the same real part and the negated imaginary part bit for bit."
          "Each eigenvalue is an exact eigenvalue of a matrix near its component's balanced one, within a small multiple of the unit roundoff times that component's size. That bounds the sum (the trace) and the product (the determinant), not each eigenvalue: an ill-conditioned eigenvalue is found less well, and one of a defective matrix of order n only to about the n-th root of the unit roundoff. Repeated eigenvalues need not come out as equal bits."
          "The method runs in 53-digit arithmetic with an unbounded exponent, so no step overflows, underflows or rounds an entry away at any scale; the answer is the same bits on every host. Each part is rounded to a double once, at the end: a part smaller than half the least subnormal is answered as zero, and no zero is negative."
          "Within a component the balancing reads binary exponents only and stops after 256 sweeps, so it brings a badly scaled component to scale without rounding it but cannot repair every scaling, and for some matrices balancing makes an eigenvalue less well conditioned." ]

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
              [ "The convolution of the two vectors is in {result}." ]
          // compute#5 (D1000005.1): the Cholesky and LU factorizations, their solves, the determinant and
          // the factors' wire forms.
          op
              "Cholesky.factor"
              "The Cholesky factor of a symmetric positive definite matrix: the upper-triangular R with a positive diagonal and R-transpose times R equal to the matrix, formed at the unit scale (row and column j multiplied by the power of two that puts the diagonal entry in [1, 4), or, where that would round an entry, by one that only lifts the diagonals below one), so the scaling rounds no entry and a positive definite matrix's factor cannot overflow."
              "Is this symmetric matrix positive definite, and if so what is its Cholesky factor, ready to solve systems with it many times?"
              [ a ]
              [ notSquare
                factorNotFinite
                refusal
                    "NotSymmetric"
                    "the matrix equals its transpose exactly, a negative zero equal to a positive one"
                    "symmetrize the matrix before factoring it; the refusal names the first entry, below the diagonal, that differs from its mirror"
                refusal
                    "NotPositiveDefinite"
                    "every pivot of the elimination is positive"
                    "the matrix is not positive definite (or is too near it to tell); factor it with LU instead, or shift its diagonal; the refusal names the column"
                pivotUnderflow ]
              (one "factor" "The factor, a value to solve with or to write on the wire.")
              [ "A refusal of NotPositiveDefinite is the test for positive definiteness: no other test is run."
                "An entry of R off the diagonal that falls below the double range is rounded to the subnormal grid, an absolute error of at most two to the minus 1075 at the factor's scale; a pivot that may have lost its digits so is refused."
                "The factor is a value of the host program; its wire form is its whole state." ]
              [ "The matrix is positive definite; its Cholesky factor is in {result}." ]
          op
              "Cholesky.solve"
              "The solution x of A x = b from A's Cholesky factor: R-transpose y = b by forward substitution, then R x = y by back substitution, at the unit scale, each entry of the answer rounded once to the matrix's own scale; where that solve would round an entry of b, leave the double range or lose digits to gradual underflow, the same steps over values with exponents of their own."
              "What vector x solves A x = b, for this symmetric positive definite A, already factored?"
              [ f; b ]
              [ rightSideLength; rightSideNotFinite; solutionOverflow ]
              vector
              [ "The residual b − A x is bounded by a small multiple of the unit roundoff times the size of A and x (a backward-stable solve), plus an absolute term of a few units of two to the minus 1074 times the size of R and x at the factor's scale; the error in x is that times the matrix's condition number."
                "When the matrix's entries span most of the double range, an entry of the solution very much smaller than the largest can be lost entirely, though the others are right: an entry of the factor that gradual underflow rounded carries an absolute error the solve cannot see." ]
              [ "The solution of the system is in {result}." ]
          op
              "LU.factor"
              "The LU factor of a square matrix with partial pivoting: at each step the row of largest magnitude in the column (the lowest such row on a tie) is interchanged into place, then eliminated below the pivot. Formed at the unit scale (each column multiplied by the power of two that puts its largest magnitude in [1, 2), or, where that would round an entry, by the one that keeps its smallest at or above two to the minus 1022), so the scaling rounds no entry. A singular matrix is factored; its solves refuse it."
              "What is the LU factor of this square matrix, ready to solve systems with it, or its transpose, many times, or to give its determinant?"
              [ a ]
              [ notSquare
                factorNotFinite
                refusal
                    "GrowthOverflow"
                    "every entry of the elimination stays within the double range"
                    "element growth under partial pivoting is at most two to the order less one, so this happens only at order 1024 or above, or for a column whose entries span more than the double range; the refusal names the column"
                pivotUnderflow ]
              (one "factor" "The factor, a value to solve with, take the determinant of, or write on the wire.")
              [ "A singular matrix is factored, with a zero pivot; LU.solve refuses it and LU.determinant answers sign zero."
                "A multiplier or an entry of U above the diagonal that gradual underflow rounds keeps an absolute error of at most two to the minus 1075 at the factor's scale, and can be rounded to zero entirely when the matrix's entries span most of the double range; a solve through the factor can then lose a solution entry very much smaller than the largest."
                "The factor is a value of the host program; its wire form is its whole state." ]
              [ "The LU factor of the matrix is in {result}." ]
          op
              "LU.solve"
              "The solution x of A x = b from A's LU factor: b's rows interchanged as A's were, L y = P b by forward substitution and U x = y by back substitution, at the unit scale, each entry of the answer rounded once to the matrix's own scale; where that solve would round an entry of b, leave the double range or lose digits to gradual underflow, the same steps over values with exponents of their own."
              "What vector x solves A x = b, for this square A, already factored?"
              [ f; b ]
              [ rightSideLength; rightSideNotFinite; factorSingular; solutionOverflow ]
              vector
              [ "The residual b − A x is bounded by a small multiple of the unit roundoff times the size of L, U and x, plus an absolute term of a few units of two to the minus 1074 times the size of U and x, both at the factor's scale; partial pivoting keeps L's entries at most one."
                "When the matrix's entries span most of the double range, an entry of the solution very much smaller than the largest can be lost entirely, though the others are right: a multiplier that gradual underflow rounded to zero drops its row's coupling, which the solve cannot see." ]
              [ "The solution of the system is in {result}." ]
          op
              "LU.solveTransposed"
              "The solution x of A-transpose x = b from A's LU factor, without forming the transpose: U-transpose w = b, then L-transpose v = w, then the interchanges undone in reverse order, at the unit scale, each entry of the answer rounded once to the matrix's own scale; where that solve would round an entry of b, leave the double range or lose digits to gradual underflow, the same steps over values with exponents of their own."
              "What vector x solves A-transpose x = b, for this square A, already factored?"
              [ f; b ]
              [ rightSideLength; rightSideNotFinite; factorSingular; solutionOverflow ]
              vector
              [ "The residual is bounded as LU.solve's is, with the transposed factors, the absolute term included."
                "When the matrix's entries span most of the double range, an entry of the solution very much smaller than the largest can be lost entirely, though the others are right: an entry of the factor that gradual underflow rounded carries an absolute error the solve cannot see." ]
              [ "The solution of the transposed system is in {result}." ]
          op
              "LU.determinant"
              "The determinant of the matrix factored, as a sign, a significand in [1, 2) and a binary exponent: the pivots' product with no logarithm, each step rescaled by an exact power of two, so it neither overflows nor underflows however large or small the determinant is. A singular matrix answers sign zero; the empty matrix's determinant is one."
              "What is the determinant of this matrix, or its logarithm, or its sign?"
              [ f ]
              []
              (result
                  "The determinant, sign times significand times two to the exponent."
                  [ "sign", "Minus one, zero or one."
                    "significand", "In [1, 2), or zero with sign zero."
                    "exponent", "The power of two." ])
              [ "The natural logarithm of a non-zero determinant's magnitude is ln(significand) + exponent · ln 2, formed by the caller."
                "Each pivot carries the factorization's rounding, so the determinant's relative error grows with the matrix's condition; a sign of zero means a pivot was exactly zero: the matrix is singular, or the elimination's own rounding cancelled the pivot, never an entry rounded away." ]
              [ "The determinant of the matrix is in {result}." ]
          op
              "LinAlgWire.choleskyToJson"
              "A Cholesky factor as a wire value: the factor at its scales, column-major, its order and its scales."
              "What wire value carries this Cholesky factor?"
              [ f ]
              []
              (one "value" "The wire value.")
              []
              [ "The factor's wire value is in {result}." ]
          op
              "LinAlgWire.choleskyOfJson"
              "The Cholesky factor a wire value holds, checked as a factor, or a typed refusal."
              "What Cholesky factor does this wire value hold?"
              [ host "value" "the wire value" ]
              [ factorDecodeError ]
              (one "factor" "The factor.")
              [ "A member outside the closed set, a wrong type tag, an oversized order, a scale outside -1074 to 1074, an entry not finite, a non-zero entry below the diagonal or a diagonal entry not positive is refused." ]
              [ "The factor is in {result}." ]
          op
              "LinAlgWire.encodeCholesky"
              "The canonical text of a Cholesky factor: the same bytes on every host."
              "What is this Cholesky factor's canonical text?"
              [ f ]
              []
              (one "text" "The canonical text.")
              []
              [ "The canonical text is in {result}." ]
          op
              "LinAlgWire.decodeCholesky"
              "The Cholesky factor canonical text holds, or a typed refusal."
              "What Cholesky factor does this text hold?"
              [ call "text" "The canonical text." ]
              [ factorDecodeError ]
              (one "factor" "The factor.")
              []
              [ "The factor is in {result}." ]
          op
              "LinAlgWire.luToJson"
              "An LU factor as a wire value: the multipliers and U at its scales, column-major, its order, its interchanges and its scales."
              "What wire value carries this LU factor?"
              [ f ]
              []
              (one "value" "The wire value.")
              []
              [ "The factor's wire value is in {result}." ]
          op
              "LinAlgWire.luOfJson"
              "The LU factor a wire value holds, checked as a factor, or a typed refusal."
              "What LU factor does this wire value hold?"
              [ host "value" "the wire value" ]
              [ factorDecodeError ]
              (one "factor" "The factor.")
              [ "A member outside the closed set, a wrong type tag, an oversized order, a scale outside -1074 to 1074, an interchange that is not a row at or below its step, an entry not finite or a multiplier larger than one in magnitude is refused." ]
              [ "The factor is in {result}." ]
          op
              "LinAlgWire.encodeLU"
              "The canonical text of an LU factor: the same bytes on every host."
              "What is this LU factor's canonical text?"
              [ f ]
              []
              (one "text" "The canonical text.")
              []
              [ "The canonical text is in {result}." ]
          op
              "LinAlgWire.decodeLU"
              "The LU factor canonical text holds, or a typed refusal."
              "What LU factor does this text hold?"
              [ call "text" "The canonical text." ]
              [ factorDecodeError ]
              (one "factor" "The factor.")
              []
              [ "The factor is in {result}." ]
          // compute#6 (D1000006.1): the eigenvalues of a general real matrix.
          op
              "Eigenvalues.ofMatrix"
              "The eigenvalues of a real square matrix, real and complex: the matrix is separated into the strongly connected components of its non-zero pattern, and each is balanced by exact powers of two, reduced to upper Hessenberg form by Householder reflections, and iterated by the implicit double-shift QR method in real arithmetic, with an exceptional shift every tenth iteration that splits nothing, for at most 30 times the component's order (300 at least) iterations between one eigenvalue splitting off and the next. A component is answered, or refused, exactly as its own block is alone."
              "What are the eigenvalues of this matrix: its characteristic roots, its natural frequencies and decay rates, whether a linear system it drives is stable?"
              [ m ]
              [ notSquare
                eigenNotFinite
                refusal
                    "NotConverged"
                    "an eigenvalue splits off within the cap of iterations"
                    "the iteration did not converge on this matrix: call Eigenvalues.ofMatrixWithin with a larger cap; the refusal names every iteration run. It is the method's own failure, never a value that left the double range"
                eigenOverflow ]
              eigenvalues
              eigenRules
              [ "The eigenvalues of the matrix are in {result}." ]
          op
              "Eigenvalues.ofMatrixWithin"
              "The eigenvalues of a real square matrix by the method of Eigenvalues.ofMatrix, with the caller's cap on the QR iterations run on a component between one eigenvalue splitting off and the next, in place of 30 times the component's order."
              "What are the eigenvalues of this matrix, if the iteration is allowed this many steps for each?"
              [ call "cap" "The most iterations between one split and the next; zero or less runs none."
                m ]
              [ notSquare
                eigenNotFinite
                refusal
                    "NotConverged"
                    "an eigenvalue splits off within the cap of iterations"
                    "raise the cap; the refusal names every iteration run, on the components answered before and on the one that stalled, which is zero when the cap allowed none"
                eigenOverflow ]
              eigenvalues
              ("A matrix that needs no iteration (a triangle, in any simultaneous order of its rows and columns; any matrix whose components have order two or less) is answered at any cap."
               :: eigenRules)
              [ "The eigenvalues of the matrix are in {result}." ] ]
