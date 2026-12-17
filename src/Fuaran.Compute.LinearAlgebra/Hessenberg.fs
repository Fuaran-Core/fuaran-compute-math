namespace Fuaran.Compute.LinearAlgebra

// ============================================================================
//  compute#6 — the reduction of a square matrix to upper Hessenberg form by
//  the Householder reflections the batch QR pins (docs/decisions/D1000006.1.md
//  item 4). A similarity, so the eigenvalues are the matrix's own; the first
//  half of `Eigenvalues.ofMatrix`, and written over an arithmetic as the
//  reflection is, so one text is the reduction in the doubles and in values
//  with exponents of their own. Those two arithmetics are defined here, beside
//  the loops they run.
// ============================================================================

/// A reflection's two loops as functions of an arithmetic (compute#6, `D1000006.1` item 2). The reduction
/// and the iteration are each one text inlined where an arithmetic is chosen, which is a long function;
/// every loop of theirs whose length grows with the matrix is one of these two, so each is a short
/// function of its own in each arithmetic, whatever the host compiles the long one to.
type internal ILoops<'T> =
    /// `Reflection.make`.
    abstract Reflect: w: 'T[] * o: int * len: int * v: 'T[] * out: 'T[] -> bool
    /// `Reflection.applyAcross`.
    abstract Across: v: 'T[] * vtv: 'T * c: 'T[] * co: int * step: int * len: int * count: int * jump: int -> unit

/// `ILoops`' operations as functions, the arithmetic first.
module internal Loops =

    let inline reflect<'A, 'T when 'A :> ILoops<'T>>
        (ar: 'A)
        (w: 'T[])
        (o: int)
        (len: int)
        (v: 'T[])
        (out: 'T[])
        : bool =
        ar.Reflect(w, o, len, v, out)

    let inline across<'A, 'T when 'A :> ILoops<'T>>
        (ar: 'A)
        (v: 'T[])
        (vtv: 'T)
        (c: 'T[])
        (co: int)
        (step: int)
        (len: int)
        (count: int)
        (jump: int)
        : unit =
        ar.Across(v, vtv, c, co, step, len, count, jump)

/// The doubles, noting whether they are still 53-digit arithmetic with an unbounded exponent (compute#6,
/// `D1000006.1` item 2). Every sum, difference, product and quotient is looked at as it is formed. One
/// that is finite and at or above `2⁻¹⁰²²` in magnitude is the 53-digit rounding of the true result. A
/// sum or difference below that is exact, so it is too. A product or quotient below that has fewer than
/// 53 digits or none, unless it is the zero of a zero operand, and one beyond the largest double has
/// overflowed: either sets the flag, and so does a sum or difference that is not finite. A square root
/// of a double is never out of range. So a run that ends with the flag down computed, at every step,
/// the value the unbounded arithmetic computes. The flag is a cell the caller owns; it is never cleared.
[<Struct>]
type internal GuardedDoubles(flag: bool[]) =
    interface IArith<float> with
        member _.Lift(x: float) : float = x

        member _.Add(x: float, y: float) : float =
            let r = x + y

            if not (abs r <= System.Double.MaxValue) then
                flag[0] <- true

            r

        member _.Sub(x: float, y: float) : float =
            let r = x - y

            if not (abs r <= System.Double.MaxValue) then
                flag[0] <- true

            r

        member _.Mul(x: float, y: float) : float =
            let p = x * y
            let a = abs p

            if not (a >= 2.2250738585072014e-308 && a <= System.Double.MaxValue) then
                if p <> 0.0 || (x <> 0.0 && y <> 0.0) then
                    flag[0] <- true

            p

        member _.Div(x: float, y: float) : float =
            let q = x / y
            let a = abs q

            if not (a >= 2.2250738585072014e-308 && a <= System.Double.MaxValue) then
                if q <> 0.0 || x <> 0.0 then
                    flag[0] <- true

            q

        member _.Root(x: float) : float = sqrt x
        member _.Neg(x: float) : float = -x
        member _.Magnitude(x: float) : float = abs x
        member _.Less(x: float, y: float) : bool = x < y
        member _.IsZero(x: float) : bool = x = 0.0
        // The arithmetic this stands for has no range, so no value of it is outside one.
        member _.Normal(_: float) : bool = true
        member _.Lost: bool = flag[0]

    interface ILoops<float> with
        member this.Reflect(w: float[], o: int, len: int, v: float[], out: float[]) : bool =
            Reflection.make this w o len v out

        member this.Across
            (v: float[], vtv: float, c: float[], co: int, step: int, len: int, count: int, jump: int)
            : unit =
            Reflection.applyAcross this v vtv c co step len count jump

/// 53 digits with an exponent of their own (`Factoring.Wide`): nothing overflows and nothing underflows.
[<Struct>]
type internal WideFloats =
    interface IArith<struct (float * int)> with
        member _.Lift(x: float) : struct (float * int) = Factoring.Wide.make x 0
        member _.Add(x: struct (float * int), y: struct (float * int)) : struct (float * int) = Factoring.Wide.add x y
        member _.Sub(x: struct (float * int), y: struct (float * int)) : struct (float * int) = Factoring.Wide.sub x y
        member _.Mul(x: struct (float * int), y: struct (float * int)) : struct (float * int) = Factoring.Wide.mul x y
        member _.Div(x: struct (float * int), y: struct (float * int)) : struct (float * int) = Factoring.Wide.div x y
        member _.Root(x: struct (float * int)) : struct (float * int) = Factoring.Wide.root x
        member _.Neg(x: struct (float * int)) : struct (float * int) = Factoring.Wide.neg x
        member _.Magnitude(x: struct (float * int)) : struct (float * int) = Factoring.Wide.magnitude x
        member _.Less(x: struct (float * int), y: struct (float * int)) : bool = Factoring.Wide.less x y
        member _.IsZero(x: struct (float * int)) : bool = Factoring.Wide.isZero x
        member _.Normal(_: struct (float * int)) : bool = true
        member _.Lost: bool = false

    interface ILoops<struct (float * int)> with
        member this.Reflect
            (w: struct (float * int)[], o: int, len: int, v: struct (float * int)[], out: struct (float * int)[])
            : bool =
            Reflection.make this w o len v out

        member this.Across
            (
                v: struct (float * int)[],
                vtv: struct (float * int),
                c: struct (float * int)[],
                co: int,
                step: int,
                len: int,
                count: int,
                jump: int
            ) : unit =
            Reflection.applyAcross this v vtv c co step len count jump

/// The reduction to upper Hessenberg form: every entry below the first subdiagonal made an exact zero.
module internal Hessenberg =

    /// Reduce the `n` by `n` matrix at `h`, column-major, in place. For `k = 0 .. n − 3` in turn: where
    /// every entry of column `k` below row `k + 1` is already zero, nothing is done, so a matrix that is
    /// upper Hessenberg already (an upper triangle among them) is left bit for bit. Otherwise
    /// `Reflection.make` is taken of `h[k+1 .. n−1, k]`; `h[k+1, k]` becomes `−σα` and the entries below it
    /// `+0`; the reflection is applied on the left to each column `j = k + 1 .. n − 1`, rows
    /// `k + 1 .. n − 1`, `j` ascending; then on the right to each row `i = 0 .. n − 1`, columns
    /// `k + 1 .. n − 1`, `i` ascending. `v` is scratch of length `n` and `out` of length two. A run whose
    /// arithmetic is lost stops at the next column.
    let inline reduce<'A, 'T when 'A :> IArith<'T> and 'A :> ILoops<'T>>
        (ar: 'A)
        (h: 'T[])
        (n: int)
        (v: 'T[])
        (out: 'T[])
        : unit =
        let zero = Arith.lift ar 0.0
        let mutable k = 0

        while k < n - 2 && not (Arith.lost ar) do
            let mutable below = false

            for i in k + 2 .. n - 1 do
                if not (Arith.isZero ar (Kernels.get (k * n + i) h)) then
                    below <- true

            let len = n - k - 1

            if below && Loops.reflect ar h (k * n + k + 1) len v out then
                Kernels.set h (k * n + k + 1) (Kernels.get 1 out)

                for i in k + 2 .. n - 1 do
                    Kernels.set h (k * n + i) zero

                let vtv = Kernels.get 0 out

                Loops.across ar v vtv h ((k + 1) * n + k + 1) 1 len len n
                Loops.across ar v vtv h ((k + 1) * n) n len n 1

            k <- k + 1
