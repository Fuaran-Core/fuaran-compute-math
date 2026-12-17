namespace Fuaran.Compute.LinearAlgebra

open Fuaran.Core

/// The convolution kernel (compute#3, `docs/decisions/D1000003.1.md`): raw arrays in, a fresh array out, every
/// entry a direct sum in one stated order. The one convolution of this repository: `Signal.convolve` reads it
/// over the substrate's vectors, and `Fuaran.Compute.Probability` reads it over its own arrays under the grant
/// in this package's project file, so every reader gets the same bits.
module internal SignalKernels =

    /// Entry `k` of the full convolution of `x[xo .. xo + m - 1]` and `y[yo .. yo + n - 1]`:
    /// `Σ x[xo + i] · y[yo + k − i]` over every `i` with both indices in range, `i` ascending from `+0.0`,
    /// each product rounded before it is added. `+0.0` when no term is in range.
    let entry (x: float[]) (xo: int) (m: int) (y: float[]) (yo: int) (n: int) (k: int) : float =
        let lo = if k - (n - 1) > 0 then k - (n - 1) else 0
        let hi = if k < m - 1 then k else m - 1
        let mutable acc = 0.0

        for i in lo..hi do
            let p = x[xo + i] * y[yo + k - i]
            acc <- acc + p

        acc

    /// The first `count` entries of the full convolution of the two runs, each by `entry`.
    let prefix (x: float[]) (xo: int) (m: int) (y: float[]) (yo: int) (n: int) (count: int) : float[] =
        let out = Array.zeroCreate<float> count

        for k in 0 .. count - 1 do
            out[k] <- entry x xo m y yo n k

        out

    /// The full convolution of the two runs: `m + n − 1` entries, or none when either run is empty.
    let full (x: float[]) (xo: int) (m: int) (y: float[]) (yo: int) (n: int) : float[] =
        if m = 0 || n = 0 then
            [||]
        else
            prefix x xo m y yo n (m + n - 1)

/// Discrete signals over the substrate's `Vector<float>` (compute#3, `D1000003.1`). The convolution is the
/// direct sum in index order, never a transform: a transform-based convolution reassociates the sums and
/// changes the bits.
[<RequireQualifiedAccess>]
module Signal =

    /// The full discrete convolution of `x` (length `m`) and `y` (length `n`): `m + n − 1` entries, entry `k`
    /// the sum of `x[i] · y[k − i]` over every `i` with both indices in range, `i` ascending from `+0.0`, each
    /// product rounded before it is added. Empty when either vector is empty. The order is stated, so
    /// `convolve x y` and `convolve y x` are the same values and may differ in the last place; each is the
    /// same bits on every host. Any NaN leaves as `Double.NaN`'s bits.
    let convolve (x: Vector<float>) (y: Vector<float>) : Vector<float> =
        let xa, xo = Kernels.lend x
        let ya, yo = Kernels.lend y
        Kernels.adopt (SignalKernels.full xa xo x.Length ya yo y.Length)
