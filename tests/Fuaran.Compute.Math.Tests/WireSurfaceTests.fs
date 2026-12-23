module Fuaran.Compute.Tests.WireSurfaceTests

// ---------------------------------------------------------------------------
// Phase 214 — a committed baseline for the WIRE surface, and the class of a canonical-encode
// change decided by a gate rather than argued in prose.
//
// `api/<package>.txt` (Phase 183) pins the MANAGED surface: what a .NET consumer links against.
// It names its own boundary — "not semantics" — and the canonical BYTES a package emits are on
// the far side of it. Phase 213 moved them (a `project` step's `cols` became `columns`; a sort
// key's `col` became `column`), which breaks every consumer that pins canonical bytes, and the
// managed gate correctly reported "0 moved". The class was argued in that phase's deviations and
// carried into STABILITY.md by hand. It was argued correctly; nothing here would have noticed if
// it had not been.
//
// So: `api/wire/<package>.txt`, one committed file per wire-bearing package, holding the
// canonical bytes of a DOCUMENT SET that reaches every member name and every discriminator the
// package emits. The gate re-encodes the set and diffs it; a changed byte fails until the
// baseline is regenerated, and the regeneration states the CLASS in the file's own header.
//
// ---- the document set ----------------------------------------------------------------------
//
// The two wire-bearing packages here encode OPAQUE values — a `Matrix` and a `QRAccumulator`, each
// carried as the IEEE-754 bit patterns of its floats — so their documents cannot be built by
// reflection from a root type, and are SPECIMENS written by hand: every member each codec emits,
// and the float spellings a bit-pattern codec must keep (a negative zero, a subnormal, the
// infinities, a NaN). The reflective builder the repository these packages were cut from uses for
// its union-shaped roots has no root to build here, and was not carried (D804.1).
//
// ---- what the baseline pins, and what it deliberately does not --------------------------
//
//   * CANONICAL ENCODE ONLY. A consumer pins what a package EMITS; what it will ACCEPT is a
//     superset by design. A decode ALIAS (Phase 213 kept `cols` as one) is therefore not in the
//     baseline, and adding one moves nothing — a test below holds that.
//   * EXACT BYTES, and structure beside them. Each document line carries the sha256 of the
//     bytes the package emitted — which is what a byte-pinning consumer compares — and the
//     document re-rendered canonically, which is what the classifier reads. Two of the emitters
//     (the IDL artifact's indented form, and the hand-assembled stream envelopes) are not
//     `Canonical.write Rendering.CrossHost`, so the hash is the only thing that sees their layout.
//   * NOT a domain's vocabulary. `Idl.Encode` renders a DOMAIN's values under the domain's own
//     vocabulary, and an op stream embeds the domain's own op encoding verbatim: those member
//     names are the domain's, and so is pinning them. What is pinned here is what THIS
//     repository names.
//   * NOT a published card's sentences (D1000024.1). The card in the set is pinned by its SHAPE: each
//     value of a free-text member (`freeText`) is read as one placeholder, and everything else as it is.
//     The specimen beside it is pinned by its bytes, so the encoder's layout and escaping stay held.
//
// ---- the classes -----------------------------------------------------------------------
//
// On the pattern the managed baseline uses, and as the phase states them: a new member or a new
// case is ADDITIVE; a renamed or removed member, a changed discriminator, or the same structure
// rendered to different bytes is BREAKING. A reordered member cannot occur in canonical output
// (`Canonical.write Rendering.CrossHost` sorts keys), so it is not a class of its own — in the two non-canonical
// emitters it surfaces as a byte move, which is breaking.
//
// ---- regenerating ----------------------------------------------------------------------
//
//   CORE_APPROVE_WIRE=1 dotnet run --project tests/Fuaran.Compute.Math.Tests
//
// It rewrites every drifted wire baseline and writes, into each one's header, the class of its
// move since the newest `vX.Y.Z` tag. A separate test holds that stated class to a
// recomputation against the tag it names, so a baseline cannot move without a class, and the
// class it states cannot be wrong.
// ---------------------------------------------------------------------------

open System
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Text
open Expecto
open Fuaran.Core

/// Where a package's document set comes from: specimens written by hand, for a value reflection
/// cannot construct.
type internal WireRoot =
    { Package: string
      Label: string
      Docs: unit -> (string * string) list }

/// The document that is a published card, pinned by its shape (D1000024.1).
[<Literal>]
let internal publishedCard = "describe / compute.regression.glm.fit"

let private glmCard () =
    Fuaran.Compute.Describe.MathCards.card "compute.regression.glm.fit"
    |> Option.defaultWith (fun () -> failwith "the GLM card is missing")

/// Every root of the wire surface, per package. Adding a wire-bearing package means adding its
/// roots here; the roster test below refuses a packable package that is neither here nor in
/// `notWire`, so the choice cannot be skipped.
let internal roots: WireRoot list =
    [ // Phase 591 — the dense-matrix library's codec. `Matrix` is opaque, so its documents are written by
      // hand: every member, and the float spellings a bit-pattern codec must keep (a negative zero, a
      // subnormal, the infinities, a NaN).
      { Package = "Fuaran.Compute.LinearAlgebra"
        Label = "linearAlgebra"
        Docs =
          fun () ->
              let matrix =
                  Fuaran.Compute.LinearAlgebra.Matrix.init 2 3 (fun i j ->
                      match i, j with
                      | 0, 0 -> 1.5
                      | 1, 0 -> -0.0
                      | 0, 1 -> Double.Epsilon
                      | 1, 1 -> Double.PositiveInfinity
                      | 0, 2 -> Double.NegativeInfinity
                      | _ -> nan)

              [ "linearAlgebra / matrix", Fuaran.Compute.LinearAlgebra.LinAlgWire.encodeMatrix matrix
                "linearAlgebra / matrix (empty)",
                Fuaran.Compute.LinearAlgebra.LinAlgWire.encodeMatrix (
                    Fuaran.Compute.LinearAlgebra.Matrix.init 0 0 (fun _ _ -> 0.0)
                )
                // compute#5 — the factors' codecs: every member, an interchange and two scales.
                "linearAlgebra / cholesky",
                (match
                    Fuaran.Compute.LinearAlgebra.Cholesky.factor (
                        Fuaran.Compute.LinearAlgebra.Matrix.init 2 2 (fun i j -> if i = j then 4.0 else 2.0)
                    )
                 with
                 | Ok f -> Fuaran.Compute.LinearAlgebra.LinAlgWire.encodeCholesky f
                 | Error e -> failwithf "%A" e)
                "linearAlgebra / lu",
                (match
                    Fuaran.Compute.LinearAlgebra.LU.factor (
                        Fuaran.Compute.LinearAlgebra.Matrix.init 2 2 (fun i j -> float (2 * i + j + 1))
                    )
                 with
                 | Ok f -> Fuaran.Compute.LinearAlgebra.LinAlgWire.encodeLU f
                 | Error e -> failwithf "%A" e) ] }
      // Phase 591 — the least-squares accumulator's codec, Fuaran.Compute.Regression's since Phase 632
      // (the same specimens, the same bytes). `QRAccumulator` is opaque, so its documents are written by
      // hand.
      { Package = "Fuaran.Compute.Regression"
        Label = "regression"
        Docs =
          fun () ->
              let rows =
                  Fuaran.Compute.LinearAlgebra.Matrix.init 3 2 (fun i j ->
                      float (i + 1) * (if j = 0 then 1.0 else -0.5))

              let acc =
                  Fuaran.Compute.Regression.QRAccumulator.empty 2
                  |> Fuaran.Compute.Regression.QRAccumulator.addRows
                      rows
                      (Vector.ofList [ 1.0; 0.0; 2.0 ])
                      (Vector.ofList [ 1.0; 0.0; 4.0 ])
                  |> Result.defaultWith (failwithf "the accumulator specimen was refused: %A")

              [ "regression / qrAccumulator", Fuaran.Compute.Regression.RegressionWire.encodeAccumulator acc
                "regression / qrAccumulator (empty)",
                Fuaran.Compute.Regression.RegressionWire.encodeAccumulator (
                    Fuaran.Compute.Regression.QRAccumulator.empty 0
                )
                // Phase 19 — the limited fit's codec: every member and each of the five states.
                "regression / limitedFit",
                (match
                    RegressionVectors.cases
                    |> List.find (fun c -> c.Id = "limited-fit-wire")
                    |> RegressionVectors.limited
                 with
                 | Ok fit -> Fuaran.Compute.Regression.RegressionWire.encodeLimitedFit fit
                 | Error e -> failwithf "%A" e) ] }
      // compute#1 — the method card encoder. A card is a closed record, so its documents are a
      // specimen reaching every member but `exactness` (`DescribeTests.specimen`) and one card of the
      // published set, which reaches that and the spellings the specimen does not write; the card is
      // pinned by its shape (`pinned`), and the whole set byte for byte by its own emission test.
      { Package = "Fuaran.Compute.Describe"
        Label = "describe"
        Docs =
          fun () ->
              [ "describe / specimen", Fuaran.Compute.Describe.MethodCard.toWire DescribeTests.specimen
                publishedCard, Fuaran.Compute.Describe.MethodCard.toWire (glmCard ()) ] } ]

/// Packable packages that emit no wire document of their own, each with the reason. A package
/// here that stops being packable, or that gains a root above, fails the roster test.
let internal notWire: (string * string) list =
    [ // Phase 630: scalar functions over floats; nothing it publishes is encoded.
      "Fuaran.Compute.Elementary",
      "scalar functions of a float; no type it publishes travels on a wire, and its law vectors are pinned by their own emission test (`--emit-laws`)"
      // Phase 633: solvers over the caller's functions; nothing it publishes is encoded.
      "Fuaran.Compute.Solvers",
      "solvers over a caller's functions; a stopping rule and an answer are values of one process, no type it publishes travels on a wire, and its law vectors are pinned by their own emission test (`--emit-laws`)"
      // Phase 618: distribution functions over floats; nothing it publishes is encoded.
      "Fuaran.Compute.Distributions",
      "scalar functions of floats; no type it publishes travels on a wire, and its law vectors are pinned by their own emission test (`--emit-laws`)"
      // compute#2: Markov chains as values of one process; nothing it publishes is encoded.
      "Fuaran.Compute.Probability",
      "a chain is an opaque value of one process, built from the host's table or counts; no type it publishes travels on a wire, and its law vectors are pinned by their own emission test (`--emit-laws`)"
      // compute#4: queues and networks as values of one process; nothing it publishes is encoded.
      "Fuaran.Compute.Queueing",
      "a network's answer is a value of one process, built from the host's chain, rates and stays; no type it publishes travels on a wire, and its law vectors are pinned by their own emission test (`--emit-laws`)"
      // compute#9: vectors, matrices, quaternions and transforms as values of one process; nothing it publishes is encoded.
      "Fuaran.Compute.VectorAlgebra",
      "vectors, matrices and quaternions are struct values of one process, read and written by a host as their numbers in a stated order; no type it publishes travels on a wire, and its law vectors are pinned by their own emission test (`--emit-laws`)"
      // compute#7: complex and dual numbers, polynomials and rational functions as values of one process; nothing it publishes is encoded.
      "Fuaran.Compute.Numbers",
      "complex and dual numbers are struct values and polynomials and rational functions opaque values of one process, read and written by a host as their numbers in a stated order; no type it publishes travels on a wire, and its law vectors are pinned by their own emission test (`--emit-laws`)" ]

// ---- the baseline ---------------------------------------------------------

/// One document of a baseline: its name, the sha256 of the bytes the package emitted, and the
/// document re-rendered canonically (or `!unparsed` where the emission is not JSON at all).
type internal WireDoc =
    { Name: string
      Hash: string
      Canonical: string }

let private sha256 (s: string) =
    use h = SHA256.Create()

    "sha256:"
    + (h.ComputeHash(Encoding.UTF8.GetBytes s)
       |> Array.map (fun b -> b.ToString "x2")
       |> String.concat "")

/// A card's free-text members: sentences for a reader, which no host matches on. This list is the only
/// thing that takes a value out of the baseline, so a member that is not on it, a new one included,
/// keeps its value pinned until someone places it here.
let internal freeText: Set<string> =
    set
        [ "$.meaning.summary"
          "$.meaning.answers"
          "$.meaning.assumes[]"
          "$.applicability.preconditions[].statement"
          "$.applicability.preconditions[].remedy"
          "$.applicability.doesNotApply[]"
          "$.applicability.alternatives[].preferWhen"
          "$.applicability.choice.statement"
          "$.applicability.choice.remedy"
          "$.signature.parameters[].meaning"
          "$.signature.roles[].meaning"
          "$.signature.refusals[].statement"
          "$.signature.refusals[].remedy"
          "$.outputs.tables[].meaning"
          "$.outputs.tables[].columns[].meaning"
          "$.outputs.diagnostics[].meaning"
          "$.outputs.diagnostics[].healthy"
          "$.outputs.diagnostics[].bands[].reads"
          "$.outputs.warnings[]"
          "$.interpretation.rules[]"
          "$.interpretation.say[]"
          "$.interpretation.neverSay[]"
          "$.presentation.blocks[]"
          "$.examples[].title"
          "$.examples[].explanation" ]

[<Literal>]
let private placeholder = "<text>"

/// A card with each free-text value replaced by the placeholder. A list of free text is one placeholder
/// however many sentences it holds, none included: how many there are is prose too.
let internal shapeOf (card: JVal) : JVal =
    let rec walk (path: string) (v: JVal) =
        match v with
        | JStr _ when freeText.Contains path -> JStr placeholder
        | JArr items when freeText.Contains(path + "[]") && items |> List.forall _.IsJStr -> JArr [ JStr placeholder ]
        | JArr items -> JArr(items |> List.map (walk (path + "[]")))
        | JObj members -> JObj(members |> List.map (fun (k, child) -> k, walk (path + "." + k) child))
        | scalar -> scalar

    walk "$" card

/// A document as the baseline holds it: the published card by its shape, every other one as it is. It
/// reads a baseline written before the card was held so into the same form, and leaves its own answer alone.
let internal pinned (doc: WireDoc) : WireDoc =
    match doc.Name, Json.parse doc.Canonical with
    | name, Ok card when name = publishedCard ->
        let shape = Canonical.write Rendering.CrossHost (shapeOf card)

        { doc with
            Hash = sha256 shape
            Canonical = shape }
    | _ -> doc

let internal toDoc (name: string, emitted: string) : WireDoc =
    pinned
        { Name = name
          Hash = sha256 emitted
          Canonical =
            match Json.parse emitted with
            | Ok v -> Canonical.write Rendering.CrossHost v
            | Error _ -> "!unparsed" }

/// Render one package's documents, in the ordinal order of their names.
let internal renderPackage (package: string) : WireDoc list =
    roots
    |> List.filter (fun r -> r.Package = package)
    |> List.collect (fun r -> r.Docs())
    |> List.map toDoc
    |> List.sortWith (fun a b -> String.CompareOrdinal(a.Name, b.Name))

let internal wirePackages () : string list =
    roots |> List.map _.Package |> List.distinct |> List.sort

let private approving () =
    match Environment.GetEnvironmentVariable "CORE_APPROVE_WIRE" with
    | null -> false
    | v -> v.Trim() <> "" && v.Trim() <> "0"

let internal wireDir () : string =
    Snapshots.repoFile (Path.Combine("api", "wire"))

let internal wirePath (package: string) : string =
    Path.Combine(wireDir (), package + ".txt")

[<Literal>]
let private statedPrefix = "# class since "

let internal renderBaseline (package: string) (stated: string) (docs: WireDoc list) : string =
    let header =
        [ sprintf "# Wire-surface baseline for %s (Phase 214) — GENERATED, do not edit." package
          "# The canonical bytes of a document set reaching every member and discriminator this package emits:"
          "# one line per document — name, sha256 of the emitted bytes, the document rendered canonically."
          "# Regenerate with:"
          "#   CORE_APPROVE_WIRE=1 dotnet run --project tests/Fuaran.Compute.Math.Tests"
          if docs |> List.exists (fun d -> d.Name = publishedCard) then
              sprintf
                  "# `%s` is pinned by its shape: its free text reads `%s`, and the sha256 is of that form."
                  publishedCard
                  placeholder
          statedPrefix + stated ]

    let lines =
        docs |> List.map (fun d -> sprintf "doc\t%s\t%s\t%s" d.Name d.Hash d.Canonical)

    String.concat "\n" (header @ lines) + "\n"

let internal parseDocs (text: string) : WireDoc list =
    text.Replace("\r\n", "\n").Split('\n')
    |> Array.toList
    |> List.choose (fun l ->
        match l.Split('\t') with
        | [| "doc"; name; hash; canonical |] ->
            Some
                { Name = name
                  Hash = hash
                  Canonical = canonical }
        | _ -> None)

/// The `(tag, class)` a baseline's header states, or `None` where it states none.
let internal parseStated (text: string) : (string * string) option =
    text.Replace("\r\n", "\n").Split('\n')
    |> Array.tryFind (fun l -> l.StartsWith(statedPrefix, StringComparison.Ordinal))
    |> Option.bind (fun l ->
        let rest = l.Substring statedPrefix.Length
        let colon = rest.IndexOf ": "

        if colon <= 0 then
            None
        else
            Some(rest.Substring(0, colon), rest.Substring(colon + 2)))

// ---- the classifier -------------------------------------------------------

type internal WireClass =
    | Additive
    | Breaking

let internal wireClassName (c: WireClass) =
    match c with
    | Additive -> "additive"
    | Breaking -> "breaking"

type internal WireMove =
    { Class: WireClass
      Doc: string
      What: string }

/// One token of a canonical document. A path is its steps from the root, `.name`, `[]` and `{tag}`, kept
/// apart so that whether one path lies beneath another is never read from a name.
type internal WireToken =
    | Tag of path: string list * tag: string
    | Member of path: string list
    | Value of path: string list * rendering: string
    | Unparsed

/// The tokens of a canonical document. A member is named by its PATH, and a path
/// passes through every `$type` it meets, so `{project}.columns` and `{project}.cols` are
/// different members and a rename reads as one removed and one added. Scalars carry their
/// rendering, so the same structure rendered to different bytes is visible too.
let internal tokensOf (canonical: string) : Set<WireToken> =
    let rec walk (path: string list) (v: JVal) : WireToken list =
        match v with
        | JObj members ->
            let tag =
                members
                |> List.tryPick (fun (k, v) ->
                    match v with
                    | JStr tag when k = "$type" -> Some tag
                    | _ -> None)

            let here =
                match tag with
                | Some tag -> path @ [ "{" + tag + "}" ]
                | None -> path

            [ match tag with
              | Some tag -> yield Tag(path, tag)
              | None -> ()
              for k, child in members do
                  if k <> "$type" then
                      let at = here @ [ "." + k ]
                      yield Member at
                      yield! walk at child ]
        | JArr items -> items |> List.collect (walk (path @ [ "[]" ]))
        | scalar -> [ Value(path, Canonical.write Rendering.CrossHost scalar) ]

    match Json.parse canonical with
    | Ok v -> walk [ "$" ] v |> Set.ofList
    | Error _ -> Set.singleton Unparsed

/// Classify one document that exists on both sides. The answer is empty only where nothing differs.
let internal classifyDoc (before: WireDoc) (after: WireDoc) : WireMove list =
    if before.Hash = after.Hash && before.Canonical = after.Canonical then
        []
    else
        let b = tokensOf before.Canonical
        let a = tokensOf after.Canonical
        let removed = Set.difference b a |> Set.toList
        let added = Set.difference a b |> Set.toList

        let move cls what =
            { Class = cls
              Doc = after.Name
              What = what }

        let text = String.concat ""

        let structure cls discriminator name tokens =
            tokens
            |> List.choose (function
                | Tag(path, tag) -> Some(move cls (sprintf "discriminator %s: %s %s" discriminator (text path) tag))
                | Member path -> Some(move cls (sprintf "member %s: %s" name (text path)))
                | Value _
                | Unparsed -> None)

        // The values the structure of the same side does not explain: a member that merely appeared brings its own
        // value token, which is not a second move. A new discriminator needs no reading of its own, because every value
        // beneath it is beneath a member that is new with it.
        let unexplained sign tokens =
            let members =
                tokens
                |> List.choose (function
                    | Member path -> Some path
                    | _ -> None)

            tokens
            |> List.choose (function
                | Value(path, _) when members |> List.exists (fun m -> List.truncate m.Length path = m) -> None
                | Value(path, rendering) -> Some(sprintf "%s %s %s" sign (text path) rendering)
                | Unparsed -> Some(sign + " a document that is not JSON")
                | Tag _
                | Member _ -> None)

        // A value that is only added is breaking too. The tokens are a set, so where a value that changed still
        // stands elsewhere in the document only the new one shows, and that cannot be told from an addition.
        let moves =
            [ yield! structure Breaking "changed" "removed or renamed" removed
              yield! structure Additive "added" "added" added
              match unexplained "-" removed @ unexplained "+" added with
              | [] -> ()
              | values -> yield move Breaking ("a value renders differently: " + String.concat "; " values) ]

        if List.isEmpty moves then
            [ move Breaking "the same structure is emitted as different bytes" ]
        else
            moves

/// Classify a package's drift from `before` to `after`.
///
/// A document present on one side only is a case added or removed — unless a document with the
/// SAME bytes sits on the other side under another name, which is an F# case renamed with its
/// wire spelling untouched: the managed gate's business, and not a wire move at all.
let internal classifyPackage (before: WireDoc list) (after: WireDoc list) : WireMove list =
    let byName (ds: WireDoc list) =
        ds |> List.map (fun d -> d.Name, d) |> Map.ofList

    let b = byName before
    let a = byName after

    let bytesOf (ds: WireDoc list) =
        ds |> List.map (fun d -> d.Hash) |> Set.ofList

    let onlyBefore = before |> List.filter (fun d -> not (a.ContainsKey d.Name))
    let onlyAfter = after |> List.filter (fun d -> not (b.ContainsKey d.Name))
    let afterBytes = bytesOf onlyAfter
    let beforeBytes = bytesOf onlyBefore

    [ for d in before do
          match a.TryFind d.Name with
          | Some d' -> yield! classifyDoc d d'
          | None -> ()
      for d in onlyBefore do
          if not (afterBytes.Contains d.Hash) then
              yield
                  { Class = Breaking
                    Doc = d.Name
                    What = "document removed — a case the package no longer emits" }
      for d in onlyAfter do
          if not (beforeBytes.Contains d.Hash) then
              yield
                  { Class = Additive
                    Doc = d.Name
                    What = "document added — a case the package now emits" } ]

let internal headline (moves: WireMove list) : WireClass option =
    if moves |> List.exists (fun m -> m.Class = Breaking) then
        Some Breaking
    elif List.isEmpty moves then
        None
    else
        Some Additive

let internal describe (m: WireMove) =
    sprintf "%-9s %s — %s" (wireClassName m.Class) m.Doc m.What

// ---- git, for the class a baseline states ----------------------------------

let private repoRoot () : string = Snapshots.repoFile ""

let private git (arguments: string) : Result<string, string> =
    try
        let psi = ChildProcess.redirected "git" arguments
        psi.WorkingDirectory <- repoRoot ()
        use p = Process.Start psi
        let out = p.StandardOutput.ReadToEnd()
        let err = p.StandardError.ReadToEnd()
        p.WaitForExit()

        if p.ExitCode <> 0 then
            Error(sprintf "`git %s` exited %d: %s" arguments p.ExitCode (err.Trim()))
        else
            Ok out
    with e ->
        Error("`git` could not be run: " + e.Message)

let private newestTag () : Result<string, string> =
    git "tag --list"
    |> Result.bind (fun out ->
        match PublicSurfaceTests.newestVersionTag (out.Split('\n') |> Array.toList) with
        | Some t -> Ok t
        | None -> Error "this clone holds no `vX.Y.Z` tag")

/// What a baseline states in place of a tag while this repository has released nothing (Phase 804): its
/// record is all DRAFT and the clone holds no release tag, so there is no tag to state a class since, and
/// every baseline is a first snapshot. Once the first release is tagged a baseline that has not moved
/// keeps this statement, true of the tag it names; one that moves states its class since that release.
[<Literal>]
let internal untagged = "untagged"

/// The class of `docs` against the package's baseline AS OF `tag`, in the words a header states.
let internal statedClassAt (tag: string) (package: string) (docs: WireDoc list) : string =
    if tag = untagged then
        "first snapshot"
    else

        match PublicSurfaceTests.baselineAtTag (fun at -> git ("show " + at)) tag "api/wire" package with
        | Error _ -> "first snapshot"
        | Ok text ->
            match headline (classifyPackage (parseDocs text |> List.map pinned) docs) with
            | None -> "unchanged"
            | Some c -> wireClassName c

/// The text approval writes for `package`. A baseline whose documents did not move keeps the class
/// its header states: it is true against the tag it names, and the stated-class test holds it there,
/// so approving one package never restates another's. Only a moved (or new) baseline states its class
/// afresh, since `newest`, through `classAt`.
let internal approvedBaseline
    (package: string)
    (newest: string)
    (classAt: string -> string)
    (existing: string option)
    (docs: WireDoc list)
    : string =
    let unmoved =
        existing
        |> Option.filter (fun text -> parseDocs text = docs)
        |> Option.bind parseStated

    match unmoved with
    | Some(tag, stated) -> renderBaseline package (tag + ": " + stated) docs
    | None -> renderBaseline package (newest + ": " + classAt newest) docs

// ---- the suite ------------------------------------------------------------

/// Every value `change` makes of `v` by one change in one place, with the path of the place.
let rec private changedOnce (change: JVal -> JVal list) (path: string) (v: JVal) : (string * JVal) list =
    [ for changed in change v do
          yield path, changed

      match v with
      | JObj members ->
          for i, (k, child) in List.indexed members do
              for at, changed in changedOnce change (path + "." + k) child do
                  yield at, JObj(List.updateAt i (k, changed) members)
      | JArr items ->
          for i, item in List.indexed items do
              for at, changed in changedOnce change (path + "[]") item do
                  yield at, JArr(List.updateAt i changed items)
      | _ -> () ]

let rec private memberPaths (path: string) (v: JVal) : Set<string> =
    match v with
    | JObj members ->
        members
        |> List.map (fun (k, child) -> let at = path + "." + k in Set.add at (memberPaths at child))
        |> Set.unionMany
    | JArr items -> items |> List.map (memberPaths (path + "[]")) |> Set.unionMany
    | _ -> Set.empty

/// `v` with the member at `at` changed wherever that path stands, as a changed encoder would write it.
let rec private changedMember (change: string * JVal -> (string * JVal) list) (at: string) (path: string) (v: JVal) =
    match v with
    | JObj members ->
        JObj(
            members
            |> List.collect (fun (k, child) ->
                let here = path + "." + k

                if here = at then
                    change (k, child)
                else
                    [ k, changedMember change at here child ])
        )
    | JArr items -> JArr(items |> List.map (changedMember change at (path + "[]")))
    | scalar -> scalar

/// Another value of a scalar's kind.
let private anotherValue (v: JVal) : JVal list =
    match v with
    | JStr s -> [ JStr(s + " x") ]
    | JInt n -> [ JInt(n + 1) ]
    | JFloat x -> [ JFloat(x + 0.125) ]
    | JBool b -> [ JBool(not b) ]
    | _ -> []

/// What the gate says of `card` emitted in the published card's place, against the committed baseline.
let private gateOn (card: JVal) : WireClass option =
    let package = "Fuaran.Compute.Describe"

    let docs =
        renderPackage package
        |> List.map (fun d ->
            if d.Name = publishedCard then
                toDoc (publishedCard, Fuaran.Compute.Describe.MethodCard.canonical card)
            else
                d)

    headline (classifyPackage (parseDocs (File.ReadAllText(wirePath package))) docs)

[<Tests>]
let tests =
    testList
        "Wire surface"
        [ test "every packable package is a wire root or says why it is not" {
              let packable =
                  PackageRosterTests.packableProjects (repoRoot ()) |> List.map _.PackageId

              Expect.isNonEmpty packable "at least one packable project was found under src/"
              let wire = wirePackages ()
              let declared = notWire |> List.map fst

              let unaccounted =
                  packable
                  |> List.filter (fun p -> not (List.contains p wire) && not (List.contains p declared))

              let both = wire |> List.filter (fun p -> List.contains p declared)

              let stale =
                  (wire @ declared) |> List.filter (fun p -> not (List.contains p packable))

              Expect.isEmpty
                  unaccounted
                  "these packable packages neither declare wire roots nor say why they emit no document — add roots to WireSurfaceTests.roots, or a reason to notWire"

              Expect.isEmpty both "a package cannot be a wire root and declare that it emits nothing"
              Expect.isEmpty stale "these entries name no packable package"
          }

          test "every wire baseline is what the encoders emit today" {
              let packages = wirePackages ()

              if approving () then
                  Directory.CreateDirectory(wireDir ()) |> ignore

                  let tag =
                      match newestTag () with
                      | Ok t -> t
                      | Error _ when PackageRosterTests.releasedNothingYet (PackageRosterTests.readSlots (repoRoot ())) ->
                          untagged
                      | Error why ->
                          failtestf
                              "CORE_APPROVE_WIRE: a baseline states its class since the newest `vX.Y.Z` tag, and none could be read (%s) — fetch tags and re-run"
                              why

                  printfn ""
                  printfn "==== wire surface: regenerating, class stated since %s" tag

                  for p in packages do
                      let docs = renderPackage p
                      let path = wirePath p

                      let old =
                          if File.Exists path then
                              Some(File.ReadAllText path)
                          else
                              None

                      let text = approvedBaseline p tag (fun t -> statedClassAt t p docs) old docs

                      let stated =
                          match parseStated text with
                          | Some(since, c) -> since + ": " + c
                          | None -> ""

                      if old <> Some text then
                          File.WriteAllText(path, text)
                          printfn "  %-28s %-26s (%d documents)  rewritten" p stated docs.Length
                      else
                          printfn "  %-28s %-26s (%d documents)" p stated docs.Length

                  printfn "==== stage the wire baselines you meant to move BY NAME, and state the class in the commit"
              else
                  let failures =
                      [ for p in packages do
                            let path = wirePath p

                            if not (File.Exists path) then
                                yield sprintf "  %s: no baseline at api/wire/%s.txt" p p
                            else
                                let moves = classifyPackage (parseDocs (File.ReadAllText path)) (renderPackage p)

                                match headline moves with
                                | None -> ()
                                | Some c ->
                                    yield sprintf "  %-28s %s, %d move(s)" p (wireClassName c) moves.Length

                                    for m in moves |> List.truncate 12 do
                                        yield "      " + describe m

                                    if moves.Length > 12 then
                                        yield sprintf "      ... and %d more" (moves.Length - 12) ]

                  if not (List.isEmpty failures) then
                      failtestf
                          "the canonical bytes moved and their wire baseline did not:\n%s\n       Remedy: if the move is intended, regenerate with `CORE_APPROVE_WIRE=1 dotnet run --project tests/Fuaran.Compute.Math.Tests`, which writes the class into the baseline's header; stage the baselines BY NAME and state that class in the commit (STABILITY.md, \"Public-surface baselines\")."
                          (String.concat "\n" failures)

                  let orphans =
                      if Directory.Exists(wireDir ()) then
                          Directory.GetFiles(wireDir (), "*.txt")
                          |> Array.map Path.GetFileNameWithoutExtension
                          |> Array.filter (fun f -> not (List.contains f packages))
                          |> Array.toList
                      else
                          []

                  Expect.isEmpty orphans "these wire baselines name no package with wire roots"
          }

          test "every wire baseline states its class, and the class it states is true" {
              // "A baseline cannot move without a stated class", made checkable: the header names
              // a tag and a class, and the class is recomputed against that tag's own copy. The
              // statement is anchored to the tag it NAMES rather than to the newest one, so cutting
              // a release stales nothing — but a baseline that has moved SINCE the newest tag must
              // state its class since that tag, or a move could hide under an older statement.
              match newestTag () with
              | Error why ->
                  printfn "WireSurface stated-class check SKIPPED: %s" why
                  skiptestf "stated-class check skipped — %s" why
              | Ok newest ->
                  let problems =
                      [ for p in wirePackages () do
                            let path = wirePath p

                            if File.Exists path then
                                let text = File.ReadAllText path
                                let docs = parseDocs text

                                match parseStated text with
                                | None -> yield sprintf "%s states no class" p
                                | Some(tag, stated) ->
                                    let actual = statedClassAt tag p docs

                                    if actual <> stated then
                                        yield
                                            sprintf
                                                "%s states `%s` since %s, and the move since %s is `%s`"
                                                p
                                                stated
                                                tag
                                                tag
                                                actual

                                    if tag <> newest && statedClassAt newest p docs <> "unchanged" then
                                        yield
                                            sprintf
                                                "%s has moved since %s but states its class only since %s"
                                                p
                                                newest
                                                tag ]

                  if not (List.isEmpty problems) then
                      failtestf
                          "a wire baseline's stated class is missing, stale or wrong:\n  %s\n       Remedy: regenerate with CORE_APPROVE_WIRE=1, which states the class it computes."
                          (String.concat "\n  " problems)
          }

          test "approving keeps the stated class of every baseline whose documents did not move" {
              // Approving one package once re-stated every other package's class since the newest
              // tag, as `unchanged`, erasing the class each had stated since an older one. Every
              // committed baseline matches what the encoders emit (the test above), so approving now
              // must write each back byte for byte, and must not ask for a class at all.
              for p in wirePackages () do
                  let committed = (File.ReadAllText(wirePath p)).Replace("\r\n", "\n")

                  let approved =
                      approvedBaseline
                          p
                          "v999.0.0"
                          (fun t -> failtestf "%s did not move, and its class since %s was asked for" p t)
                          (Some committed)
                          (renderPackage p)

                  Expect.equal approved committed (sprintf "approving rewrites %s, whose documents did not move" p)
          }

          test "go-red: approving re-states the class of a moved or new baseline, and only of that one" {
              let doc name canonical =
                  { Name = name
                    Hash = "sha256:" + name
                    Canonical = canonical }

              let docs = [ doc "a" "{}" ]
              let old = renderBaseline "P" "v0.44.0: additive" docs
              let classAt (tag: string) = "breaking@" + tag

              Expect.equal
                  (approvedBaseline "P" "v0.46.0" classAt (Some old) docs)
                  old
                  "an unmoved baseline keeps the class it states since the older tag"

              let moved = docs @ [ doc "b" "{}" ]

              Expect.equal
                  (approvedBaseline "P" "v0.46.0" classAt (Some old) moved)
                  (renderBaseline "P" "v0.46.0: breaking@v0.46.0" moved)
                  "a moved baseline states its class since the newest tag"

              Expect.equal
                  (approvedBaseline "P" "v0.46.0" classAt None docs)
                  (renderBaseline "P" "v0.46.0: breaking@v0.46.0" docs)
                  "a new baseline states its class since the newest tag"

              let unstated = old.Replace("# class since v0.44.0: additive\n", "")

              Expect.equal
                  (approvedBaseline "P" "v0.46.0" classAt (Some unstated) docs)
                  (renderBaseline "P" "v0.46.0: breaking@v0.46.0" docs)
                  "a baseline that states no class is given one"

              Expect.equal
                  (statedClassAt untagged "P" docs)
                  "first snapshot"
                  "before the first release every baseline is a first snapshot, read without asking git"
          }

          // ---- the classifier, pinned on the shapes the phase names ----

          test "go-red: Phase 213's rename, replayed against the pre-213 bytes, is BREAKING and named" {
              // The two moves 213 made, spelled as they were before it and as they are after.
              let pre =
                  [ { Name = "pipeline / Transform.Project"
                      Hash = "sha256:pre"
                      Canonical = """[{"$type":"project","cols":[{"as":"s","column":"s"}]}]""" }
                    { Name = "pipeline / Transform.Sort"
                      Hash = "sha256:pre-sort"
                      Canonical = """[{"$type":"sort","by":[{"col":"s","dir":"asc"}]}]""" } ]

              let post =
                  [ { Name = "pipeline / Transform.Project"
                      Hash = "sha256:post"
                      Canonical = """[{"$type":"project","columns":[{"as":"s","column":"s"}]}]""" }
                    { Name = "pipeline / Transform.Sort"
                      Hash = "sha256:post-sort"
                      Canonical = """[{"$type":"sort","by":[{"column":"s","dir":"asc"}]}]""" } ]

              let moves = classifyPackage pre post
              Expect.equal (headline moves) (Some Breaking) "a renamed member is breaking"

              let said = moves |> List.map describe |> String.concat "\n"
              Expect.stringContains said "$[]{project}.cols" "and the report names the project member that was renamed"
              Expect.stringContains said "$[]{sort}.by[].col" "and the sort key's"
          }

          test "an added optional member reads ADDITIVE" {
              let before =
                  [ { Name = "d"
                      Hash = "sha256:a"
                      Canonical = """{"$type":"limit","n":1}""" } ]

              let after =
                  [ { Name = "d"
                      Hash = "sha256:b"
                      Canonical = """{"$type":"limit","n":1,"offset":1}""" } ]

              let moves = classifyPackage before after
              Expect.equal (headline moves) (Some Additive) "a new member is additive"
              Expect.equal moves.Length 1 "one move — the new member's value is not a second one"
          }

          test "a new case reads ADDITIVE, a changed discriminator BREAKING, a re-rendered value BREAKING" {
              let d name canonical =
                  { Name = name
                    Hash = "sha256:" + canonical
                    Canonical = canonical }

              Expect.equal
                  (headline (
                      classifyPackage
                          [ d "a" """{"$type":"x"}""" ]
                          [ d "a" """{"$type":"x"}"""; d "b" """{"$type":"y"}""" ]
                  ))
                  (Some Additive)
                  "a document added is a case added"

              Expect.equal
                  (headline (classifyPackage [ d "a" """{"$type":"x"}""" ] [ d "a" """{"$type":"z"}""" ]))
                  (Some Breaking)
                  "a discriminator that changed is breaking"

              Expect.equal
                  (headline (classifyPackage [ d "a" """{"n":1.5}""" ] [ d "a" """{"n":1.50}""" ]))
                  (Some Breaking)
                  "the same member rendered to different bytes is breaking"

              Expect.equal
                  (classifyPackage [ d "old name" """{"$type":"x"}""" ] [ d "new name" """{"$type":"x"}""" ])
                  []
                  "an F# case renamed with its wire bytes untouched is not a wire move"

              Expect.equal
                  (headline (
                      classifyPackage
                          [ { Name = "a"
                              Hash = "sha256:1"
                              Canonical = "{}" } ]
                          [ { Name = "a"
                              Hash = "sha256:2"
                              Canonical = "{}" } ]
                  ))
                  (Some Breaking)
                  "identical structure emitted as different bytes is breaking — the hash sees what canonical form hides"
          }

          test "a value that is only added is a BREAKING move: an addition cannot be told from a change" {
              let d canonical =
                  { Name = "d"
                    Hash = "sha256:" + canonical
                    Canonical = canonical }

              let moves before after = classifyDoc (d before) (d after)

              let missed =
                  [ for before, after, says in
                        [ "[1]", "[1,2]", "$[] 2"
                          // The tokens are a set, so the value still there once hides the one that changed.
                          """[{"a":1},{"a":1}]""", """[{"a":1},{"a":2}]""", "$[].a 2"
                          // Structure added elsewhere does not explain it, nor a member whose name begins its own.
                          """[{"a":1},{"a":1}]""", """[{"a":1},{"a":2,"b":3}]""", "$[].a 2"
                          """[{"a b":1},{"a b":1}]""", """[{"a b":1},{"a b":2,"a":3}]""", "$[].a b 2"
                          """[{"a.b":1},{"a.b":1}]""", """[{"a.b":1},{"a.b":2,"a":3}]""", "$[].a.b 2" ] do
                        let breaking =
                            moves before after
                            |> List.filter (fun m -> m.Class = Breaking)
                            |> List.map _.What

                        if not (breaking |> List.exists (fun what -> what.Contains says)) then
                            yield sprintf "%s to %s: %A" before after breaking ]

              Expect.equal missed [] "each added value is reported, and named"

              for before, after in
                  [ """{"a":1}""", """{"a":1,"b":2}"""
                    """{"a":1}""", """{"a":1,"b":{"c":[2,3]}}"""
                    """[{"$type":"x"}]""", """[{"$type":"x"},{"$type":"y","n":1}]""" ] do
                  let found = moves before after

                  Expect.isTrue
                      (not (List.isEmpty found) && found |> List.forall (fun m -> m.Class = Additive))
                      (sprintf "%s to %s: values that arrive with a new member are explained by it" before after)
          }

          test "two documents that differ always have a move" {
              let documents =
                  [ "!unparsed"
                    "[]"
                    "[1]"
                    "[1,2]"
                    "[2,1]"
                    "[1,1]"
                    "{}"
                    """{"a":1}"""
                    """{"a":2}"""
                    """{"a":1,"b":1}"""
                    """{"a":{"b":1}}"""
                    """{"$type":"x","a":1}"""
                    """[{"a":1}]"""
                    """[{"a":1},{"a":1}]"""
                    """[{"a":1},{"a":2}]"""
                    """[{"a":2,"b":1},{"a":1}]"""
                    """[{"$type":"x","a":1},{"$type":"y","a":1}]""" ]

              for before in documents do
                  for after in documents do
                      for sameHash in [ true; false ] do
                          if before <> after || not sameHash then
                              let moves =
                                  classifyDoc
                                      { Name = "d"
                                        Hash = "before"
                                        Canonical = before }
                                      { Name = "d"
                                        Hash = (if sameHash then "before" else "after")
                                        Canonical = after }

                              Expect.isNonEmpty moves (sprintf "%s to %s" before after)
          }

          // ---- the published card, pinned by its shape (D1000024.1) ----

          test "go-red: a member of the published card renamed, removed or added fails the gate" {
              let card = Fuaran.Compute.Describe.MethodCard.encode (glmCard ())
              let members = memberPaths "$" card
              Expect.contains members "$.signature.refusals[].remedy" "the card's members were read"

              for what, change, expected in
                  [ "renamed", (fun (name, v) -> [ name + "2", v ]), Breaking
                    "removed", (fun _ -> []), Breaking
                    "added", (fun m -> [ m; "added", JStr "x" ]), Additive ] do
                  let wrong =
                      members
                      |> Set.filter (fun at -> gateOn (changedMember change at "$" card) <> Some expected)

                  Expect.isEmpty wrong (sprintf "a member %s here is not refused as it should be" what)
          }

          test "a changed value of the published card fails the gate, unless its member is on the free-text list" {
              let changes =
                  changedOnce anotherValue "$" (Fuaran.Compute.Describe.MethodCard.encode (glmCard ()))

              let prose, kept = changes |> List.partition (fun (at, _) -> freeText.Contains at)

              let reached = kept |> List.map fst

              for at in
                  [ "$.applicability.choice.kind"
                    "$.identity.binding"
                    "$.identity.exactness"
                    "$.signature.parameters[].type"
                    "$.signature.refusals[].name" ] do
                  Expect.contains reached at "the card reaches this discriminator, spelling or name"

              Expect.isNonEmpty prose "the card has free text"

              Expect.isEmpty
                  (prose |> List.filter (fun (_, card) -> gateOn card <> None) |> List.map fst)
                  "these sentences are pinned"

              Expect.isEmpty
                  (kept
                   |> List.filter (fun (_, card) -> gateOn card <> Some Breaking)
                   |> List.map fst)
                  "these values are not pinned"
          }

          test "a sentence added to or taken from the published card does not fail the gate; a refusal does" {
              let resized (at: string) (item: JVal) =
                  Fuaran.Compute.Describe.MethodCard.encode (glmCard ())
                  |> changedOnce
                      (function
                      | JArr items -> [ JArr(items @ [ item ]); JArr [] ]
                      | _ -> [])
                      "$"
                  |> List.filter (fun (path, _) -> path = at)
                  |> List.map (snd >> gateOn)

              for at in [ "$.meaning.assumes"; "$.applicability.doesNotApply"; "$.interpretation.say" ] do
                  Expect.equal (resized at (JStr "x")) [ None; None ] at

              let refusal = JObj [ "name", JStr "New"; "statement", JStr "x"; "remedy", JStr "x" ]

              Expect.equal
                  (resized "$.signature.refusals" refusal)
                  [ Some Breaking; Some Breaking ]
                  "the refusals a card names"
          }

          test "a string member that is not on the free-text list keeps its value" {
              let shape text =
                  toDoc (publishedCard, sprintf """{"meaning":{"note":"%s","summary":"%s"}}""" text text)

              let moves = classifyDoc (shape "a") (shape "b")

              Expect.equal
                  (moves |> List.map _.What)
                  [ "a value renders differently: - $.meaning.note \"a\"; + $.meaning.note \"b\"" ]
                  "the unplaced member is named, and the free text beside it is not"
          }

          test "every free-text member is a string the specimen writes" {
              let strings =
                  Fuaran.Compute.Describe.MethodCard.encode DescribeTests.specimen
                  |> changedOnce
                      (function
                      | JStr s -> [ JStr s ]
                      | _ -> [])
                      "$"
                  |> List.map fst
                  |> Set.ofList

              Expect.isEmpty (Set.difference freeText strings) "these name no string member of a card"
          }

          test "only the published card is pinned by its shape, and its full text in an older baseline reads as it" {
              let text = Fuaran.Compute.Describe.MethodCard.toWire (glmCard ())

              let card =
                  { Name = publishedCard
                    Hash = sha256 text
                    Canonical = text }

              Expect.notEqual (pinned card) card "the card's text is not held"
              Expect.equal (pinned card) (toDoc (publishedCard, text)) "the full text reads as the shape"
              Expect.equal (pinned (pinned card)) (pinned card) "and the shape as itself"

              for package in wirePackages () do
                  for name, emitted in roots |> List.filter (fun r -> r.Package = package) |> List.collect _.Docs() do
                      if name <> publishedCard then
                          Expect.equal (toDoc (name, emitted)).Hash (sha256 emitted) (name + " is held by its bytes")
          } ]
