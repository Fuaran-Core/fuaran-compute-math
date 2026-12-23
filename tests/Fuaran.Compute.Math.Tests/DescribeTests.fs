namespace Fuaran.Compute.Tests

// ---------------------------------------------------------------------------
// compute#1 — a method card for every published mathematics method (D1000001.1).
//
// What this file holds, and why each property is there:
//
//   1. The cards meet the published format as DATA. `conformance/cards/method-card-v1/` is a copy of
//      the format's schemas, each file held to the digest `pin.json` records; every card validates
//      against the copy, and a malformed card is refused. No project here references the format's
//      library (`ComputeBoundaryTests`), so the copy is the only reading of the format there is.
//   2. The format's rules a schema cannot state (§12.1): unique condition, table and diagnostic names,
//      no reserved condition name, say templates whose slots name an argument, a diagnostic or a table
//      and that carry no figure outside a slot, a seeded card bound to a required integer seed, and
//      an alternative that names a card that exists.
//   3. The roster law, both ways: every published operation has a card, and every card names a
//      published operation — each direction with a failing case over a synthetic kernel.
//   4. Identity, exactness and signature are DERIVED: a kernel whose table states another class, or
//      whose operation takes another parameter, moves the card; a card that claims an argument, a
//      type or a refusal its kernel does not have is refused.
//   5. The exported file is byte-equal to `MathCards.document`, and a definition hash that moves
//      raises the card's version before the file may be rewritten.
//   6. Every worked example is a law vector this repository pins: the call is the vector's inputs and
//      the result the vector's answer, bit for bit.
//   7. A method DECLARED as data (compute#12, D1000012.1) derives a valid card with the declaration's
//      identity, signature and hash, and a line for every carried member that its author did not write;
//      a text or a declaration that does not match is refused with its reason; every part of the
//      definition moves the hash; a compiled function and its declaration derive one card; and the
//      roster law holds over declared methods beside compiled ones. Whatever a declaration derives
//      validates against the pinned schemas and keeps the rules, over seeded random declarations.
// ---------------------------------------------------------------------------

open System
open System.IO
open System.Text.Json
open System.Text.RegularExpressions

/// A JSON Schema validator for exactly the keywords the method card schemas use, so the suite validates
/// cards against the published schemas without a dependency on the format's library. The keyword check
/// below holds that no pinned schema uses a keyword outside `supported`: one this validator did not
/// implement would otherwise be ignored and read as a pass. Carried from the format's own suite
/// (`tests/Fuaran.MethodCards.Tests/JsonSchema.fs` at the pinned tag, Apache-2.0).
module internal CardSchema =

    let supported =
        set
            [ "$schema"
              "$id"
              "$ref"
              "$defs"
              "title"
              "description"
              "type"
              "properties"
              "required"
              "additionalProperties"
              "items"
              "enum"
              "const"
              "minimum"
              "maximum"
              "minLength"
              "minItems"
              "pattern"
              "oneOf" ]

    /// Every keyword a schema document uses, at any depth (the keys under `properties` and `$defs` are
    /// names, not keywords).
    let rec keywords (e: JsonElement) : Set<string> =
        match e.ValueKind with
        | JsonValueKind.Object ->
            e.EnumerateObject()
            |> Seq.fold
                (fun acc p ->
                    let inner =
                        match p.Name with
                        | "properties"
                        | "$defs" ->
                            p.Value.EnumerateObject()
                            |> Seq.fold (fun a q -> Set.union a (keywords q.Value)) Set.empty
                        | "enum"
                        | "const"
                        | "required" -> Set.empty
                        | _ -> keywords p.Value

                    Set.add p.Name (Set.union acc inner))
                Set.empty
        | JsonValueKind.Array -> e.EnumerateArray() |> Seq.fold (fun a x -> Set.union a (keywords x)) Set.empty
        | _ -> Set.empty

    /// The pinned schemas, keyed by file name.
    type Family = { Docs: Map<string, JsonElement> }

    let load (dir: string) : Family =
        { Docs =
            Directory.GetFiles(dir, "*.schema.json")
            |> Array.map (fun f -> Path.GetFileName f, JsonDocument.Parse(File.ReadAllText f).RootElement)
            |> Map.ofArray }

    let private resolve (family: Family) (currentFile: string) (reference: string) : string * JsonElement =
        let file, pointer =
            match reference.IndexOf '#' with
            | -1 -> reference, ""
            | 0 -> currentFile, reference.Substring 1
            | i -> reference.Substring(0, i), reference.Substring(i + 1)

        let doc =
            match Map.tryFind file family.Docs with
            | Some d -> d
            | None -> failwithf "unresolved $ref %s from %s" reference currentFile

        let target =
            pointer.Split('/', StringSplitOptions.RemoveEmptyEntries)
            |> Array.fold (fun (e: JsonElement) seg -> e.GetProperty seg) doc

        file, target

    let private isInteger (e: JsonElement) =
        e.ValueKind = JsonValueKind.Number
        && (let d = e.GetDouble() in Math.Floor d = d && not (Double.IsInfinity d))

    let private typeMatches (e: JsonElement) (t: string) =
        match t, e.ValueKind with
        | "object", JsonValueKind.Object
        | "array", JsonValueKind.Array
        | "string", JsonValueKind.String
        | "number", JsonValueKind.Number
        | "boolean", (JsonValueKind.True | JsonValueKind.False)
        | "null", JsonValueKind.Null -> true
        | "integer", _ -> isInteger e
        | _ -> false

    let rec private jsonEqual (a: JsonElement) (b: JsonElement) =
        match a.ValueKind, b.ValueKind with
        | JsonValueKind.Number, JsonValueKind.Number -> a.GetDouble() = b.GetDouble()
        | JsonValueKind.String, JsonValueKind.String -> a.GetString() = b.GetString()
        | JsonValueKind.True, JsonValueKind.True
        | JsonValueKind.False, JsonValueKind.False
        | JsonValueKind.Null, JsonValueKind.Null -> true
        | JsonValueKind.Array, JsonValueKind.Array ->
            let xs = Seq.toList (a.EnumerateArray())
            let ys = Seq.toList (b.EnumerateArray())
            xs.Length = ys.Length && List.forall2 jsonEqual xs ys
        | JsonValueKind.Object, JsonValueKind.Object ->
            let xs = a.EnumerateObject() |> Seq.map (fun p -> p.Name, p.Value) |> Map.ofSeq
            let ys = b.EnumerateObject() |> Seq.map (fun p -> p.Name, p.Value) |> Map.ofSeq

            Set.ofSeq xs.Keys = Set.ofSeq ys.Keys
            && xs |> Map.forall (fun k v -> jsonEqual v ys.[k])
        | _ -> false

    /// Every violation of `value` against `schema` (found in `file`), each with its path.
    let rec errors
        (family: Family)
        (file: string)
        (schema: JsonElement)
        (path: string)
        (value: JsonElement)
        : string list =
        let has (k: string) =
            let mutable v = Unchecked.defaultof<JsonElement>
            if schema.TryGetProperty(k, &v) then Some v else None

        [ match has "$ref" with
          | Some r ->
              let f, target = resolve family file (r.GetString())
              yield! errors family f target path value
          | None -> ()
          match has "type" with
          | Some t ->
              let types =
                  if t.ValueKind = JsonValueKind.Array then
                      [ for x in t.EnumerateArray() -> x.GetString() ]
                  else
                      [ t.GetString() ]

              if not (types |> List.exists (typeMatches value)) then
                  yield sprintf "%s: expected %s, found %A" path (String.Join("|", types)) value.ValueKind
          | None -> ()
          match has "const" with
          | Some c when not (jsonEqual c value) -> yield sprintf "%s: expected the constant %s" path (c.GetRawText())
          | _ -> ()
          match has "enum" with
          | Some e when not (e.EnumerateArray() |> Seq.exists (jsonEqual value)) ->
              yield sprintf "%s: %s is not in the enumeration" path (value.GetRawText())
          | _ -> ()
          if value.ValueKind = JsonValueKind.Number then
              match has "minimum" with
              | Some m when value.GetDouble() < m.GetDouble() -> yield sprintf "%s: below the minimum" path
              | _ -> ()

              match has "maximum" with
              | Some m when value.GetDouble() > m.GetDouble() -> yield sprintf "%s: above the maximum" path
              | _ -> ()
          if value.ValueKind = JsonValueKind.String then
              let s = value.GetString()

              match has "minLength" with
              | Some m when s.Length < m.GetInt32() -> yield sprintf "%s: shorter than %d" path (m.GetInt32())
              | _ -> ()

              // A schema's pattern is ECMA-262, where `$` ends the input; .NET's `$` also matches before a
              // final newline, so a closing `$` is read as `\z` (compute#12 review).
              let ecma (p: string) =
                  if p.EndsWith "$" && not (p.EndsWith "\\$") then
                      p.Substring(0, p.Length - 1) + "\\z"
                  else
                      p

              match has "pattern" with
              | Some p when not (Regex.IsMatch(s, ecma (p.GetString()))) ->
                  yield sprintf "%s: '%s' does not match %s" path s (p.GetString())
              | _ -> ()
          if value.ValueKind = JsonValueKind.Array then
              let items = Seq.toList (value.EnumerateArray())

              match has "minItems" with
              | Some m when items.Length < m.GetInt32() -> yield sprintf "%s: fewer than %d items" path (m.GetInt32())
              | _ -> ()

              match has "items" with
              | Some s ->
                  yield!
                      items
                      |> List.mapi (fun i x -> errors family file s (sprintf "%s[%d]" path i) x)
                      |> List.concat
              | None -> ()
          if value.ValueKind = JsonValueKind.Object then
              let members =
                  value.EnumerateObject() |> Seq.map (fun p -> p.Name, p.Value) |> Seq.toList

              let props = has "properties"

              match has "required" with
              | Some r ->
                  for name in r.EnumerateArray() do
                      if not (members |> List.exists (fun (k, _) -> k = name.GetString())) then
                          yield sprintf "%s: '%s' is required" path (name.GetString())
              | None -> ()

              for k, v in members do
                  let declared =
                      match props with
                      | Some p ->
                          let mutable s = Unchecked.defaultof<JsonElement>
                          if p.TryGetProperty(k, &s) then Some s else None
                      | None -> None

                  match declared, has "additionalProperties" with
                  | Some s, _ -> yield! errors family file s (path + "." + k) v
                  | None, Some a when a.ValueKind = JsonValueKind.False ->
                      yield sprintf "%s: '%s' is not allowed" path k
                  | None, Some a when a.ValueKind = JsonValueKind.Object ->
                      yield! errors family file a (path + "." + k) v
                  | None, _ -> ()
          match has "oneOf" with
          | Some branches ->
              let passing =
                  branches.EnumerateArray()
                  |> Seq.filter (fun b -> List.isEmpty (errors family file b path value))
                  |> Seq.length

              if passing <> 1 then
                  yield sprintf "%s: matches %d of the oneOf branches, not exactly one" path passing
          | None -> () ]

    /// Validate a JSON text against a schema file of the family.
    let validate (family: Family) (schemaFile: string) (text: string) : string list =
        let value = JsonDocument.Parse(text).RootElement
        errors family schemaFile family.Docs.[schemaFile] "$" value

/// A test-local package for the derivation's go-red cases: a kernel over THIS assembly, whose operations
/// the tests resolve, rename and re-class.
module DescribeProbe =

    /// A refusal union for `checkedScale`.
    type ProbeError =
        | TooLarge of limit: float
        | Negative

    let scale (x: float) (k: int) : float = x * float k
    let scaleRenamed (y: float) (k: int) : float = y * float k
    let scaleWider (x: float) (k: int) (offset: float) : float = x * float k + offset

    let checkedScale (x: float) : Result<float, ProbeError> =
        if x < 0.0 then Error Negative else Ok x

    let ofSeed (seed: int64) (n: int) : float = float seed + float n

    let shaped (m: Fuaran.Compute.LinearAlgebra.Matrix) : int =
        Fuaran.Compute.LinearAlgebra.Matrix.rows m

module DescribeTests =

    open Expecto
    open Fuaran.Core
    open Fuaran.Compute.Describe

    /// The directory under `conformance/` the cards are exported to, and the exported file's name.
    [<Literal>]
    let cardsDirName = "cards"

    [<Literal>]
    let cardsFileName = "compute-math-cards.json"

    let private cardsDir () =
        Path.Combine(OwnedConformance.root (), cardsDirName)

    let private schemaDir () =
        Path.Combine(cardsDir (), "method-card-v1")

    let private family = lazy (CardSchema.load (schemaDir ()))

    let private sha256 (bytes: byte[]) =
        Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).ToLowerInvariant()

    // ── the format's rules a schema cannot state (§12.1) ──────────────────────────────────────────────

    let private reserved =
        set
            [ "Malformed"
              "CardInvalid"
              "UnknownArgument"
              "MissingArgument"
              "ArgumentMistyped"
              "ArgumentOutOfRange"
              "ArgumentNotAdmitted"
              "UnknownRole"
              "MissingRole"
              "RoleArity"
              "UnknownColumn"
              "RoleLevelNotAdmitted"
              "FragmentOverBudget"
              "EnvelopeInvalid" ]

    let private slot = Regex(@"\{([^{}]*)\}", RegexOptions.Compiled)

    let private duplicates (names: string list) =
        names |> List.countBy id |> List.filter (fun (_, n) -> n > 1) |> List.map fst

    /// Every breach of §12.1's rules in one card, each a line naming the card.
    let rules (card: MethodCard) : string list =
        let id = card.Identity.Id

        let conditions =
            card.Applicability.Preconditions
            @ card.Signature.Refusals
            @ (match card.Applicability.Choice with
               | Choice.Judgement(_, _, c) -> [ c ]
               | Choice.Mechanical -> [])

        let arguments = card.Signature.Parameters |> List.map _.Name
        let tables = card.Outputs.Tables |> List.map _.Name
        let diagnostics = card.Outputs.Diagnostics |> List.map _.Name
        let slots = Set.ofList (arguments @ tables @ diagnostics)

        [ for n in duplicates (conditions |> List.map _.Name) do
              yield sprintf "%s: the condition name %s is not unique" id n
          for c in conditions do
              if reserved.Contains c.Name then
                  yield sprintf "%s: the condition name %s is reserved" id c.Name
          for n in duplicates (tables @ diagnostics) do
              yield sprintf "%s: the output name %s is not unique" id n
          for n in duplicates arguments do
              yield sprintf "%s: the argument %s is not unique" id n
          for t in card.Interpretation.Say do
              for m in slot.Matches t do
                  if not (slots.Contains m.Groups.[1].Value) then
                      yield sprintf "%s: the say slot {%s} names no argument, diagnostic or table" id m.Groups.[1].Value

              if slot.Replace(t, "") |> Seq.exists Char.IsDigit then
                  yield sprintf "%s: the say template '%s' carries a figure outside a slot" id t
          match card.Identity.Determinism, card.Signature.Seed with
          | Determinism.SeededReplayable, None -> yield sprintf "%s: a seeded card names no seed" id
          | Determinism.SeededReplayable, Some seed ->
              match card.Signature.Parameters |> List.tryFind (fun p -> p.Name = seed) with
              | Some { Type = ParameterType.Integer _
                       Required = true } -> ()
              | _ -> yield sprintf "%s: the seed %s is not a required integer argument" id seed
          | _, Some _ -> yield sprintf "%s: a card that is not seeded names a seed" id
          | _ -> ()
          match card.Identity.Determinism, card.Identity.Exactness with
          | Determinism.Pinned, Some Exactness.HostRounded
          | Determinism.SeededReplayable, Some Exactness.HostRounded ->
              yield sprintf "%s: the determinism claims more than the kernel's exactness" id
          | _ -> () ]

    /// Every alternative that names no card of the set.
    let unresolvedAlternatives (cards: MethodCard list) : string list =
        let ids = cards |> List.map _.Identity.Id |> Set.ofList

        [ for c in cards do
              for a in c.Applicability.Alternatives do
                  if not (ids.Contains a.Method) then
                      yield sprintf "%s: the alternative %s is no card" c.Identity.Id a.Method ]

    // ── the version rule ─────────────────────────────────────────────────────────────────────────────

    /// `(id, version, definitionHash)` of each card in a cards document.
    let identities (document: string) : (string * string * string) list =
        use doc = JsonDocument.Parse document

        [ for c in doc.RootElement.GetProperty("cards").EnumerateArray() ->
              let i = c.GetProperty "identity"

              i.GetProperty("id").GetString(),
              i.GetProperty("version").GetString(),
              i.GetProperty("definitionHash").GetString() ]

    /// The cards whose definition moved while their version did not, between a committed document and
    /// the cards now derived. A definition is a contract: a new one is a new version (D1000001.1).
    let unversioned (committed: string) (cards: MethodCard list) : string list =
        let before =
            identities committed |> List.map (fun (id, v, h) -> id, (v, h)) |> Map.ofList

        [ for c in cards do
              match Map.tryFind c.Identity.Id before with
              | Some(v, h) when h <> c.Identity.DefinitionHash && v = c.Identity.Version ->
                  yield sprintf "%s: its definition moved and its version %s did not" c.Identity.Id v
              | _ -> () ]

    // ── law vectors ──────────────────────────────────────────────────────────────────────────────────

    /// A float written as the sixteen hex digits of its bits; any other string is no float.
    let private bits (hex: string) =
        if Regex.IsMatch(hex, "^[0-9a-f]{16}$") then
            Some(BitConverter.Int64BitsToDouble(Convert.ToInt64(hex, 16)))
        else
            None

    /// Every law vector of the scalar families: `id -> (op, inputs, answer)`.
    let private vectors =
        lazy
            (Map.ofList
                [ for file in [ "elementary-laws.json"; "distributions-laws.json" ] do
                      use doc =
                          JsonDocument.Parse(File.ReadAllText(Path.Combine(OwnedConformance.root (), "laws", file)))

                      for v in doc.RootElement.GetProperty("vectors").EnumerateArray() do
                          let expected = v.GetProperty "expected"

                          let answer =
                              let mutable value = Unchecked.defaultof<JsonElement>

                              if
                                  expected.TryGetProperty("value", &value)
                                  && value.ValueKind = JsonValueKind.String
                              then
                                  bits (value.GetString())
                              else
                                  None

                          let inputs =
                              [ for p in v.GetProperty("input").EnumerateObject() do
                                    if p.Value.ValueKind = JsonValueKind.String then
                                        match bits (p.Value.GetString()) with
                                        | Some f -> yield p.Name, f
                                        | None -> () ]

                          yield v.GetProperty("id").GetString(), (v.GetProperty("op").GetString(), inputs, answer) ])

    // ── a synthetic kernel over this assembly ────────────────────────────────────────────────────────

    let private probeKernel (rows: (string * Exactness) list) : Kernel =
        { Package = "Fuaran.Compute.Tests"
          Namespace = "Fuaran.Compute.Tests"
          Assembly = typeof<DescribeProbe.ProbeError>.Assembly
          Operations = rows }

    let private scaleCard (operation: string) (arguments: Argument list) : Authored =
        { Author.card operation "Scales a number by an integer." "What is this number scaled by this integer?" with
            Arguments = arguments
            Outputs = Author.result "The product." [ "value", "The product." ]
            Interpretation = Author.reading [] [ "The product is {result}." ] [] }

    let private xk = [ Author.call "x" "The number."; Author.call "k" "The integer." ]

    let private derived (kernel: Kernel) (authored: Authored) =
        match Derive.card kernel authored with
        | Ok c -> c
        | Error e -> failtestf "the probe card did not derive: %s" (String.concat "; " e)

    let private faults (kernel: Kernel) (authored: Authored) =
        match Derive.card kernel authored with
        | Ok _ -> []
        | Error e -> e

    // ── a method declared as data (compute#12) ───────────────────────────────────────────────────────

    let private declaredMember name wire kind required dflt : Member =
        { Name = name
          Wire = wire
          Kind = kind
          Required = required
          Default = dflt }

    /// A synthetic step of a pipeline-like wire, reaching every kind of member: carried members required
    /// and optional, parameters of each numeric type with bounds, a closed set with a default, a role of
    /// many columns and an optional one of one, and a seed.
    let private sampleRows: Declaration =
        { Package = "Fuaran.Compute.Tests"
          Path = "Fuaran.Compute"
          Operation = "Step.sampleRows"
          Exactness = Exactness.Pinned
          Members =
            [ declaredMember "keys" "names" MemberKind.Carried true None
              declaredMember "k" "slot<int32>" (MemberKind.Parameter(ParameterType.Integer(Some 1, None))) true None
              declaredMember
                  "method"
                  "string"
                  (MemberKind.Parameter(ParameterType.String [ "first"; "spread" ]))
                  false
                  (Some(DefaultValue.String "first"))
              declaredMember "level" "real" (MemberKind.Parameter(ParameterType.Number(Some 0.0, Some 1.0))) false None
              declaredMember
                  "predictors"
                  "array of named expr"
                  (MemberKind.Role(Role.Features, true, [ Level.Numeric ]))
                  true
                  None
              declaredMember "weights" "string" (MemberKind.Role(Role.Weight, false, [])) false None
              declaredMember "seed" "slot<int64>" (MemberKind.Parameter(ParameterType.Integer(None, None))) true None
              declaredMember "offset" "expr" MemberKind.Carried false None ]
          Refusals = [ "EmptyGroup"; "TooFew" ]
          Seed = Some "seed"
          Document = "the pipeline document"
          Shape =
            JObj
                [ "$type", JStr "sampleRows"
                  "members",
                  JArr(
                      [ "keys"; "k"; "method"; "level"; "predictors"; "weights"; "seed"; "offset" ]
                      |> List.map JStr
                  ) ] }

    let private meanings =
        Map
            [ "keys", "the columns each sample is drawn within"
              "k", "The rows drawn from each group."
              "method", "How the rows are chosen."
              "level", "The share of each group to keep."
              "predictors", "The columns the rows are scored on."
              "weights", "The column of row weights."
              "seed", "The seed of the draw."
              "offset", "an expression added to each score" ]

    /// The author's text for a declaration: every member by `Author.declared`, in the declared order, and
    /// the declared seed.
    let private sampleCard (d: Declaration) : Authored =
        { Author.card d.Operation "Draws rows from each group." "Which rows stand for each group?" with
            Arguments =
                d.Members
                |> List.map (fun m ->
                    Author.declared m.Name (Map.tryFind m.Name meanings |> Option.defaultValue "A member."))
            Seed = d.Seed
            Refusals = [ Author.refusal "EmptyGroup" "A group has no rows." "Drop the empty groups first." ]
            Outputs = Author.result "The rows drawn." [ "row", "A row drawn." ]
            Interpretation = Author.reading [] [ "Each group gives {k} rows." ] [] }

    let private declaredCard (d: Declaration) (authored: Authored) =
        match Derive.declared d authored with
        | Ok c -> c
        | Error e -> failtestf "the declared card did not derive: %s" (String.concat "; " e)

    let private declaredFaults (d: Declaration) (authored: Authored) =
        match Derive.declared d authored with
        | Ok _ -> []
        | Error e -> e

    // ── the specimen every member of the format is written from ──────────────────────────────────────

    /// A card that reaches every member the encoder writes but `exactness`: both bindings' worth of identity, every
    /// check kind, a judgement choice, a default of every type, an admissible set, bounds of both
    /// numeric types, roles with levels, a seed, bands, a base card and an example.
    let internal specimen: MethodCard =
        let condition name check =
            { Name = name
              Statement = "the condition holds"
              Remedy = "repair the data"
              Check = check }

        { Identity =
            { Id = "compute.specimen.routine"
              Version = "1.2.3"
              DefinitionHash = "sha256:" + String('0', 64)
              Binding = Binding.Routine
              Package = "Fuaran.Compute.Specimen"
              Determinism = Determinism.SeededReplayable
              Exactness = None }
          Meaning =
            { Summary = "A specimen."
              Answers = "What does every member look like?"
              Assumes = [ "nothing" ] }
          Applicability =
            { Preconditions =
                [ condition "EnoughRows" (Some(Check.MinRows 10))
                  condition "EnoughPerCluster" (Some(Check.MinRowsPer("clusters", 5)))
                  condition "EnoughFeatures" (Some(Check.MinColumns(Role.Features, 2)))
                  condition "FewMissing" (Some(Check.MaxMissingPercent(Role.Weight, 20)))
                  condition "Stated" None ]
              DoesNotApply = [ "a specimen is read" ]
              Alternatives =
                [ { Method = "compute.elementary.exp"
                    PreferWhen = "a real answer is wanted" } ]
              Choice = Choice.Judgement("clusters", "elbowPlot", condition "ClustersChosen" None) }
          Signature =
            { ToolName = "compute_specimen_routine"
              Parameters =
                [ { Name = "clusters"
                    Meaning = "How many."
                    Type = ParameterType.Integer(Some 1, Some 50)
                    Required = false
                    Default = Some(DefaultValue.Integer 3) }
                  { Name = "tolerance"
                    Meaning = "How close."
                    Type = ParameterType.Number(Some 0.0, Some 0.5)
                    Required = false
                    Default = Some(DefaultValue.Number 0.25) }
                  { Name = "scaled"
                    Meaning = "Whether scaled."
                    Type = ParameterType.Boolean
                    Required = false
                    Default = Some(DefaultValue.Boolean true) }
                  { Name = "method"
                    Meaning = "Which method."
                    Type = ParameterType.String [ "fast"; "exact" ]
                    Required = false
                    Default = Some(DefaultValue.String "exact") }
                  { Name = "label"
                    Meaning = "A label."
                    Type = ParameterType.String []
                    Required = false
                    Default = None }
                  { Name = "seed"
                    Meaning = "The seed."
                    Type = ParameterType.Integer(None, None)
                    Required = true
                    Default = None } ]
              Roles =
                [ { Role = Role.Features
                    Meaning = "The columns read."
                    Required = true
                    Many = true
                    Levels = [ Level.Numeric; Level.Ordinal; Level.Nominal; Level.Binary ] }
                  { Role = Role.Weight
                    Meaning = "A weight."
                    Required = false
                    Many = false
                    Levels = [] }
                  { Role = Role.Group
                    Meaning = "A group."
                    Required = false
                    Many = false
                    Levels = [] }
                  { Role = Role.Id
                    Meaning = "An id."
                    Required = false
                    Many = false
                    Levels = [] }
                  { Role = Role.Wave
                    Meaning = "A wave."
                    Required = false
                    Many = false
                    Levels = [] } ]
              Seed = Some "seed"
              Refusals = [ condition "Refused" None ] }
          Outputs =
            { Tables =
                [ { Name = "result"
                    Meaning = "The result."
                    Columns =
                      [ { Name = "value"
                          Meaning = "The value." } ] } ]
              Diagnostics =
                [ { Name = "fit"
                    Meaning = "How well."
                    Healthy = "high"
                    Bands =
                      [ { AtLeast = 0.5
                          Reads = "good"
                          Healthy = true }
                        { AtLeast = 0.0
                          Reads = "poor"
                          Healthy = false } ] } ]
              Warnings = [ "a warning" ] }
          Interpretation =
            { Rules = [ "a rule" ]
              Say = [ "The value is in {result}, with fit {fit}." ]
              NeverSay = [ "anything else" ] }
          Presentation =
            { Blocks = [ "a block" ]
              BaseCard = Some "compute.elementary.exp" }
          Examples =
            [ { Title = "One"
                Call = JObj [ "seed", JInt 7; "label", JStr "a" ]
                Result = "1"
                Explanation = "An explanation." } ] }

    [<Tests>]
    let tests =
        testList
            "Method cards"
            [

              // ── 1. the format, met as data ──────────────────────────────────────────────────────────

              testCase
                  "the pinned schemas are the published files, byte for byte, and use only keywords the validator implements"
              <| fun _ ->
                  use pin =
                      JsonDocument.Parse(File.ReadAllText(Path.Combine(schemaDir (), "pin.json")))

                  let recorded =
                      [ for f in pin.RootElement.GetProperty("files").EnumerateArray() ->
                            f.GetProperty("file").GetString(), f.GetProperty("sha256").GetString() ]

                  let present =
                      Directory.GetFiles(schemaDir (), "*.schema.json")
                      |> Array.map Path.GetFileName
                      |> Set.ofArray

                  Expect.equal
                      (recorded |> List.map fst |> Set.ofList)
                      present
                      "pin.json names exactly the schema files present"

                  Expect.contains present "card.schema.json" "the card schema is pinned"

                  for file, digest in recorded do
                      Expect.equal
                          (sha256 (File.ReadAllBytes(Path.Combine(schemaDir (), file))))
                          digest
                          (sprintf
                              "%s is not the file pin.json records: re-pin from the format's tag, never edit the copy"
                              file)

                  for KeyValue(file, doc) in family.Value.Docs do
                      let outside = Set.difference (CardSchema.keywords doc) CardSchema.supported

                      Expect.isEmpty
                          outside
                          (sprintf "%s uses keywords the validator does not implement: %A" file outside)

              testCase "every card validates against the pinned card schema"
              <| fun _ ->
                  let failures =
                      [ for c in MathCards.cards do
                            match CardSchema.validate family.Value "card.schema.json" (MethodCard.toWire c) with
                            | [] -> ()
                            | es -> yield sprintf "%s: %s" c.Identity.Id (String.concat "; " es) ]

                  Expect.isEmpty failures "every card is a well-formed method-card/v1 card"
                  // Not vacuous: the validator reads every card.
                  Expect.equal MathCards.cards.Length 332 "one card per published operation of the nine packages"

              testCase "the specimen reaches every member and validates"
              <| fun _ ->
                  Expect.equal
                      (CardSchema.validate family.Value "card.schema.json" (MethodCard.toWire specimen))
                      []
                      "the specimen is well formed"

                  Expect.equal (rules specimen) [] "the specimen keeps §12.1's rules"

              testCase "a malformed card is refused"
              <| fun _ ->
                  let fixture = File.ReadAllText(Path.Combine(cardsDir (), "malformed-card.json"))

                  let es = CardSchema.validate family.Value "card.schema.json" fixture
                  Expect.isNonEmpty es "the malformed fixture is refused"

                  for expected in
                      [ "$.identity.id"
                        "$.identity.exactness"
                        "'outputs' is required"
                        "'notes' is not allowed" ] do
                      Expect.isTrue
                          (es |> List.exists (fun e -> e.Contains expected))
                          (sprintf "the refusal names %s; it said: %s" expected (String.concat "; " es))

                  // And a card the encoder writes, broken one member at a time.
                  let wire = MethodCard.toWire (MathCards.cards |> List.head)

                  for broken, why in
                      [ wire.Replace("\"binding\":\"kernel\"", "\"binding\":\"plugin\""), "an unknown binding"
                        wire.Replace("\"family\":\"method-card/v1\"", "\"family\":\"method-card/v2\""), "another family"
                        wire.Replace("\"required\":true", "\"required\":\"yes\""), "a mistyped flag" ] do
                      Expect.notEqual broken wire (sprintf "the mutation (%s) changed the card" why)

                      Expect.isNonEmpty
                          (CardSchema.validate family.Value "card.schema.json" broken)
                          (sprintf "%s is refused" why)

              // ── 2. §12.1 ────────────────────────────────────────────────────────────────────────────

              testCase "every card keeps the format's rules a schema cannot state"
              <| fun _ ->
                  Expect.equal (MathCards.cards |> List.collect rules) [] "§12.1 holds on every card"
                  Expect.equal (unresolvedAlternatives MathCards.cards) [] "every alternative names a card"

                  Expect.equal
                      (MathCards.cards |> List.map _.Identity.Id |> List.distinct |> List.length)
                      MathCards.cards.Length
                      "ids are unique"

                  Expect.equal
                      (MathCards.cards |> List.map _.Signature.ToolName |> List.distinct |> List.length)
                      MathCards.cards.Length
                      "tool names are unique"

              testCase "the rules go red on each breach"
              <| fun _ ->
                  let c = MathCards.card "compute.elementary.exp" |> Option.get

                  let say (t: string) =
                      { c with
                          Interpretation = { c.Interpretation with Say = [ t ] } }

                  Expect.isNonEmpty (rules (say "The value is {nothing}.")) "a slot naming nothing"
                  Expect.isNonEmpty (rules (say "The value at {x} is above 2.")) "a figure outside a slot"
                  Expect.isEmpty (rules (say "The value at {x} is {result}.")) "slots naming an argument and a table"

                  let refusal name =
                      Author.refusal name "it holds" "repair it"

                  let withRefusals rs =
                      { c with
                          Signature = { c.Signature with Refusals = rs } }

                  Expect.isNonEmpty
                      (rules (withRefusals [ refusal "Twice"; refusal "Twice" ]))
                      "a repeated condition name"

                  Expect.isNonEmpty (rules (withRefusals [ refusal "Malformed" ])) "a reserved condition name"

                  let seeded =
                      { c with
                          Identity =
                              { c.Identity with
                                  Determinism = Determinism.SeededReplayable } }

                  Expect.isNonEmpty (rules seeded) "a seeded card with no seed"

                  Expect.isNonEmpty
                      (rules
                          { seeded with
                              Signature =
                                  { seeded.Signature with
                                      Seed = Some "x" } })
                      "a seed that is not an integer argument"

                  Expect.isNonEmpty
                      (rules
                          { c with
                              Identity =
                                  { c.Identity with
                                      Exactness = Some Exactness.HostRounded } })
                      "a pinned card over a host-rounded kernel"

                  let tables =
                      { c with
                          Outputs =
                              { c.Outputs with
                                  Tables = c.Outputs.Tables @ c.Outputs.Tables } }

                  Expect.isNonEmpty (rules tables) "a repeated table name"

                  Expect.isNonEmpty
                      (unresolvedAlternatives
                          [ { c with
                                Applicability =
                                    { c.Applicability with
                                        Alternatives = [ Author.instead "compute.nowhere" "never" ] } } ])
                      "an alternative naming no card"

              // ── 3. the roster law ───────────────────────────────────────────────────────────────────

              testCase "every published operation has one card and every card names a published operation"
              <| fun _ ->
                  Expect.isEmpty
                      (Roster.findings MathAuthored.sets |> List.map Roster.describe)
                      "the roster law holds over the six packages"

                  let published =
                      MathKernels.all
                      |> List.collect (fun k -> k.Operations |> List.map (fun (op, _) -> Derive.id k.Package op))

                  Expect.equal
                      (MathCards.cards |> List.map _.Identity.Id)
                      published
                      "one card per exactness row, in the order of the package graph and each table"

                  for k in MathKernels.all do
                      Expect.isNonEmpty k.Operations (sprintf "%s's table is read" k.Package)

              testCase "the roster law goes red on a published operation with no card"
              <| fun _ ->
                  let kernel =
                      probeKernel
                          [ "DescribeProbe.scale", Exactness.Pinned
                            "DescribeProbe.checkedScale", Exactness.Pinned ]

                  Expect.equal
                      (Roster.findings [ kernel, [ scaleCard "DescribeProbe.scale" xk ] ])
                      [ RosterFinding.Uncarded("Fuaran.Compute.Tests", "DescribeProbe.checkedScale") ]
                      "the uncarded operation is named"

                  Expect.isError
                      (Roster.derive [ kernel, [ scaleCard "DescribeProbe.scale" xk ] ])
                      "no card set derives"

              testCase "the roster law goes red on a card naming no published operation, and on a repeated card"
              <| fun _ ->
                  let kernel = probeKernel [ "DescribeProbe.scale", Exactness.Pinned ]

                  Expect.equal
                      (Roster.findings
                          [ kernel,
                            [ scaleCard "DescribeProbe.scale" xk
                              scaleCard "DescribeProbe.scaleRenamed" xk ] ])
                      [ RosterFinding.Unpublished("Fuaran.Compute.Tests", "DescribeProbe.scaleRenamed") ]
                      "the orphan card is named"

                  Expect.equal
                      (Roster.findings
                          [ kernel, [ scaleCard "DescribeProbe.scale" xk; scaleCard "DescribeProbe.scale" xk ] ])
                      [ RosterFinding.Repeated("Fuaran.Compute.Tests", "DescribeProbe.scale") ]
                      "the repeated card is named"

                  Expect.equal
                      (Roster.findings [ kernel, [ scaleCard "DescribeProbe.scale" xk ] ])
                      []
                      "the clean set breaks nothing"

              // ── 4. derivation ───────────────────────────────────────────────────────────────────────

              testCase "a kernel that changes moves its card"
              <| fun _ ->
                  let exp = MathCards.card "compute.elementary.exp" |> Option.get

                  let reclassed =
                      { MathKernels.elementary with
                          Operations =
                              MathKernels.elementary.Operations
                              |> List.map (fun (op, e) ->
                                  op, (if op = "Elementary.exp" then Exactness.HostRounded else e)) }

                  let authored =
                      MathAuthored.sets
                      |> List.collect snd
                      |> List.find (fun a -> a.Operation = "Elementary.exp")

                  let moved = derived reclassed authored
                  Expect.equal moved.Identity.Exactness (Some Exactness.HostRounded) "the exactness follows the table"

                  Expect.equal
                      moved.Identity.Determinism
                      Determinism.HostRounded
                      "the determinism follows the exactness"

                  Expect.notEqual moved.Identity.DefinitionHash exp.Identity.DefinitionHash "the definition hash moves"
                  Expect.notEqual (MethodCard.hash moved) (MethodCard.hash exp) "the card's hash moves"

                  Expect.equal
                      (derived MathKernels.elementary authored)
                      exp
                      "the unchanged kernel derives the same card"

                  let kernel =
                      probeKernel
                          [ "DescribeProbe.scale", Exactness.Pinned
                            "DescribeProbe.scaleRenamed", Exactness.Pinned
                            "DescribeProbe.scaleWider", Exactness.Pinned ]

                  let scale = derived kernel (scaleCard "DescribeProbe.scale" xk)

                  let renamed =
                      derived
                          kernel
                          (scaleCard
                              "DescribeProbe.scaleRenamed"
                              [ Author.call "y" "The number."; Author.call "k" "The integer." ])

                  let renamedAsScale =
                      derived
                          { kernel with
                              Operations = [ "DescribeProbe.scale", Exactness.Pinned ] }
                          (scaleCard "DescribeProbe.scale" xk)

                  Expect.equal
                      renamedAsScale.Identity.DefinitionHash
                      scale.Identity.DefinitionHash
                      "the same definition, the same hash"

                  Expect.notEqual
                      renamed.Identity.DefinitionHash
                      scale.Identity.DefinitionHash
                      "a renamed parameter moves the hash"

                  Expect.equal
                      (scale.Signature.Parameters |> List.map _.Name)
                      [ "x"; "k" ]
                      "the parameters are the kernel's"

                  Expect.equal
                      (scale.Signature.Parameters |> List.map _.Type)
                      [ ParameterType.Number(None, None); ParameterType.Integer(None, None) ]
                      "the types are the kernel's"

                  Expect.equal scale.Identity.Id "compute.tests.describe-probe.scale" "the id is derived"
                  Expect.equal scale.Signature.ToolName "compute_tests_describe_probe_scale" "the tool name is derived"

                  Expect.isNonEmpty
                      (faults kernel (scaleCard "DescribeProbe.scaleWider" xk))
                      "a kernel that gained a parameter refuses the card that does not name it"

              testCase "a card that claims what its kernel does not have is refused"
              <| fun _ ->
                  let kernel =
                      probeKernel
                          [ "DescribeProbe.scale", Exactness.Pinned
                            "DescribeProbe.checkedScale", Exactness.Pinned
                            "DescribeProbe.ofSeed", Exactness.Pinned
                            "DescribeProbe.shaped", Exactness.HostRounded ]

                  let x = [ Author.call "x" "The number." ]

                  Expect.isNonEmpty
                      (faults
                          kernel
                          (scaleCard
                              "DescribeProbe.scale"
                              [ Author.call "k" "The integer."; Author.call "x" "The number." ]))
                      "arguments out of the kernel's order"

                  Expect.isNonEmpty
                      (faults kernel (scaleCard "DescribeProbe.scale" (xk @ [ Author.call "z" "Another." ])))
                      "an argument the kernel does not take"

                  Expect.isNonEmpty
                      (faults
                          kernel
                          (scaleCard
                              "DescribeProbe.scale"
                              [ Author.call "x" "The number."
                                Author.bounded "k" "The integer." (Some 0.5) None ]))
                      "an integer bounded by a fraction"

                  Expect.isNonEmpty
                      (faults kernel (scaleCard "DescribeProbe.shaped" [ Author.call "m" "The matrix." ]))
                      "a matrix the call is said to carry"

                  let shaped =
                      derived kernel (scaleCard "DescribeProbe.shaped" [ Author.host "m" "the matrix" ])

                  Expect.isEmpty shaped.Signature.Parameters "a host-supplied input is no argument"

                  Expect.equal
                      shaped.Identity.Determinism
                      Determinism.HostRounded
                      "a host-rounded kernel's card is host-rounded"

                  Expect.contains
                      shaped.Meaning.Assumes
                      "the host program supplies `m`: the matrix"
                      "a host-supplied input is an assumption"

                  let refusing names =
                      { scaleCard "DescribeProbe.checkedScale" x with
                          Refusals = names |> List.map (fun n -> Author.refusal n "it holds" "repair it") }

                  Expect.isEmpty (faults kernel (refusing [ "Negative"; "TooLarge" ])) "the kernel's own cases"
                  Expect.isNonEmpty (faults kernel (refusing [ "Overflow" ])) "a case the kernel's error has not"

                  Expect.isNonEmpty
                      (faults
                          kernel
                          { scaleCard "DescribeProbe.scale" xk with
                              Refusals = [ Author.refusal "Negative" "it holds" "repair it" ] })
                      "a refusal from a kernel that answers no Result"

                  let seeded seed args =
                      { scaleCard "DescribeProbe.ofSeed" args with
                          Seed = Some seed }

                  let seedArgs = [ Author.call "seed" "The seed."; Author.call "n" "The count." ]

                  Expect.equal
                      (derived kernel (seeded "seed" seedArgs)).Identity.Determinism
                      Determinism.SeededReplayable
                      "a seeded card is seeded-replayable"

                  Expect.isNonEmpty (faults kernel (seeded "count" seedArgs)) "a seed that is no argument"

                  Expect.isNonEmpty
                      (faults
                          { kernel with
                              Operations = [ "DescribeProbe.ofSeed", Exactness.HostRounded ] }
                          (seeded "seed" seedArgs))
                      "a seeded card over a host-rounded kernel"

              testCase "an id and a tool name are derived from the package and the operation"
              <| fun _ ->
                  for package, op, id in
                      [ "Fuaran.Compute.Elementary", "Elementary.exp", "compute.elementary.exp"
                        "Fuaran.Compute.Elementary", "Elementary.atan2Table", "compute.elementary.atan2-table"
                        "Fuaran.Compute.Elementary", "Special.gammaLn", "compute.elementary.special.gamma-ln"
                        "Fuaran.Compute.Distributions", "StudentT.cdf", "compute.distributions.student-t.cdf"
                        "Fuaran.Compute.Regression", "QRAccumulator.addRow", "compute.regression.qr-accumulator.add-row"
                        "Fuaran.Compute.LinearAlgebra",
                        "LinAlgWire.matrixOfJson",
                        "compute.linear-algebra.lin-alg-wire.matrix-of-json" ] do
                      Expect.equal (Derive.id package op) id (sprintf "%s %s" package op)

                  for c in MathCards.cards do
                      Expect.isLessThanOrEqual
                          c.Signature.ToolName.Length
                          64
                          (sprintf "%s's tool name fits" c.Identity.Id)

              // ── 5. the exported file, and the version rule ──────────────────────────────────────────

              testCase "the exported cards are the bytes the cards write"
              <| fun _ ->
                  let path = Path.Combine(cardsDir (), cardsFileName)

                  Expect.isTrue
                      (File.Exists path)
                      (sprintf
                          "%s is missing: run `dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws`"
                          path)

                  Expect.equal
                      (File.ReadAllText path)
                      MathCards.document
                      "the committed cards are not what the cards write: run `dotnet run --project tests/Fuaran.Compute.Math.Tests -- --emit-laws`"

                  Expect.equal
                      (MathCards.cards |> List.map MethodCard.hash)
                      (MathCards.cards
                       |> List.map (fun c -> "sha256:" + sha256 (Text.Encoding.UTF8.GetBytes(MethodCard.toWire c))))
                      "a card's hash is SHA-256 over its canonical text"

                  Expect.isEmpty
                      (unversioned (File.ReadAllText path) MathCards.cards)
                      "no definition moved without a version"

              testCase "the version rule goes red on a definition that moved under the same version"
              <| fun _ ->
                  let exp = MathCards.card "compute.elementary.exp" |> Option.get
                  let committed = MethodCard.document [ exp ]

                  let moved =
                      { exp with
                          Identity =
                              { exp.Identity with
                                  DefinitionHash = "sha256:" + String('1', 64) } }

                  Expect.isNonEmpty (unversioned committed [ moved ]) "a moved definition under the same version"

                  Expect.isEmpty
                      (unversioned
                          committed
                          [ { moved with
                                Identity =
                                    { moved.Identity with
                                        Version = "2.0.0" } } ])
                      "a moved definition under a new version"

                  Expect.isEmpty (unversioned committed [ exp ]) "an unmoved definition"

              // ── 6. worked examples ──────────────────────────────────────────────────────────────────

              testCase "every worked example is a law vector, bit for bit"
              <| fun _ ->
                  let worked =
                      MathAuthored.sets
                      |> List.collect snd
                      |> List.collect (fun a -> a.Examples |> List.map (fun w -> a, w))

                  Expect.isGreaterThanOrEqual worked.Length 29 "the scalar functions with law vectors carry an example"

                  for a, w in worked do
                      match Map.tryFind w.Vector vectors.Value with
                      | None -> failtestf "%s: no law vector %s" a.Operation w.Vector
                      | Some(op, inputs, answer) ->
                          let fn = a.Operation.Substring(a.Operation.IndexOf '.' + 1)

                          Expect.isTrue
                              (op = a.Operation || op = fn)
                              (sprintf "%s: the vector %s is of %s" a.Operation w.Vector op)

                          let call =
                              match w.Example.Call with
                              | JObj members ->
                                  members
                                  |> List.map (fun (k, v) ->
                                      match v with
                                      | JFloat f -> k, f
                                      | JInt i -> k, float i
                                      | other -> failtestf "%s: the call's %s is %A" a.Operation k other)
                              | other -> failtestf "%s: the call is %A" a.Operation other

                          Expect.equal
                              (call
                               |> List.map (fun (k, v) -> k, BitConverter.DoubleToInt64Bits v)
                               |> Set.ofList)
                              (inputs
                               |> List.map (fun (k, v) -> k, BitConverter.DoubleToInt64Bits v)
                               |> Set.ofList)
                              (sprintf "%s: the call is the vector %s's input" a.Operation w.Vector)

                          match answer with
                          | None -> failtestf "%s: the vector %s pins no value" a.Operation w.Vector
                          | Some v ->
                              Expect.equal
                                  (BitConverter.DoubleToInt64Bits(
                                      Double.Parse(w.Example.Result, Globalization.CultureInfo.InvariantCulture)
                                  ))
                                  (BitConverter.DoubleToInt64Bits v)
                                  (sprintf "%s: the result is the vector %s's answer" a.Operation w.Vector)

              // ── 6. methods declared as data (compute#12, D1000012.1) ────────────────────────────────

              testCase "a method declared as data derives a valid card with the declaration's identity and signature"
              <| fun _ ->
                  let card = declaredCard sampleRows (sampleCard sampleRows)

                  Expect.equal
                      (CardSchema.validate family.Value "card.schema.json" (MethodCard.toWire card))
                      []
                      "the declared card is a well-formed method-card/v1 card"

                  Expect.equal (rules card) [] "the declared card keeps §12.1's rules"
                  Expect.equal card.Identity.Id "compute.step.sample-rows" "the id is the declared path and operation"
                  Expect.equal card.Signature.ToolName "compute_step_sample_rows" "the tool name is derived"
                  Expect.equal card.Identity.Package "Fuaran.Compute.Tests" "the package is the declared package"
                  Expect.equal card.Identity.Binding Binding.Kernel "the binding is kernel"
                  Expect.equal card.Identity.Determinism Determinism.SeededReplayable "the declared seed seeds the card"
                  Expect.equal card.Signature.Seed (Some "seed") "the seed is the declared one"

                  Expect.equal
                      card.Signature.Parameters
                      [ { Name = "k"
                          Meaning = "The rows drawn from each group."
                          Type = ParameterType.Integer(Some 1, None)
                          Required = true
                          Default = None }
                        { Name = "method"
                          Meaning = "How the rows are chosen."
                          Type = ParameterType.String [ "first"; "spread" ]
                          Required = false
                          Default = Some(DefaultValue.String "first") }
                        { Name = "level"
                          Meaning = "The share of each group to keep."
                          Type = ParameterType.Number(Some 0.0, Some 1.0)
                          Required = false
                          Default = None }
                        { Name = "seed"
                          Meaning = "The seed of the draw."
                          Type = ParameterType.Integer(None, None)
                          Required = true
                          Default = None } ]
                      "the parameters are the declared parameters, in order, with their range, flag and default"

                  Expect.equal
                      card.Signature.Roles
                      [ { Role = Role.Features
                          Meaning = "The columns the rows are scored on."
                          Required = true
                          Many = true
                          Levels = [ Level.Numeric ] }
                        { Role = Role.Weight
                          Meaning = "The column of row weights."
                          Required = false
                          Many = false
                          Levels = [] } ]
                      "the roles are the declared roles"

                  Expect.equal
                      card.Meaning.Assumes
                      [ "the pipeline document carries `keys` (names): the columns each sample is drawn within"
                        "the pipeline document carries `offset` (expr, optional): an expression added to each score" ]
                      "every carried member is named, in a line the author did not write"

                  Expect.equal
                      card.Identity.DefinitionHash
                      (Derive.definitionHash (Derive.definition sampleRows))
                      "the hash is the declaration's definition"

              testCase "the definition hash moves with every part of the declaration it is built from"
              <| fun _ ->
                  let hash (d: Declaration) =
                      Derive.definitionHash (Derive.definition d)

                  let at = hash sampleRows

                  let rename (from: string) (into: string) (d: Declaration) =
                      { d with
                          Members =
                              d.Members
                              |> List.map (fun m -> if m.Name = from then { m with Name = into } else m) }

                  let retype (name: string) (wire: string) (d: Declaration) =
                      { d with
                          Members =
                              d.Members
                              |> List.map (fun m -> if m.Name = name then { m with Wire = wire } else m) }

                  for part, moved in
                      [ "the package",
                        { sampleRows with
                            Package = "Fuaran.Compute.Other" }
                        "the operation",
                        { sampleRows with
                            Operation = "Step.sampleRow" }
                        "the exactness",
                        { sampleRows with
                            Exactness = Exactness.HostRounded }
                        "a member's name", rename "level" "share" sampleRows
                        "a member's type", retype "k" "slot<int64>" sampleRows
                        "a member added",
                        { sampleRows with
                            Members =
                                sampleRows.Members
                                @ [ declaredMember "limit" "integer" MemberKind.Carried false None ] }
                        "a member removed",
                        { sampleRows with
                            Members = sampleRows.Members |> List.filter (fun m -> m.Name <> "offset") }
                        "the members' order",
                        { sampleRows with
                            Members = List.rev sampleRows.Members }
                        "the wire shape",
                        { sampleRows with
                            Shape = JObj [ "$type", JStr "sampleRows" ] } ] do
                      Expect.notEqual (hash moved) at (sprintf "%s moves the hash" part)

                  for part, kept in
                      [ "the path",
                        { sampleRows with
                            Path = "Fuaran.Compute.Steps" }
                        "the document",
                        { sampleRows with
                            Document = "the document" }
                        "the refusal names",
                        { sampleRows with
                            Refusals = [ "EmptyGroup" ] }
                        "the seed", { sampleRows with Seed = None }
                        "a member's kind and range",
                        { sampleRows with
                            Members =
                                sampleRows.Members
                                |> List.map (fun m ->
                                    if m.Name = "k" then
                                        { m with
                                            Kind = MemberKind.Parameter(ParameterType.Integer(Some 2, Some 9)) }
                                    else
                                        m) } ] do
                      Expect.equal (hash kept) at (sprintf "%s is the card's, not the definition's" part)

              testCase "a compiled function and its declaration derive one card"
              <| fun _ ->
                  let kernel =
                      probeKernel
                          [ "DescribeProbe.checkedScale", Exactness.Pinned
                            "DescribeProbe.shaped", Exactness.HostRounded ]

                  let checkedScale =
                      { Package = "Fuaran.Compute.Tests"
                        Path = "Fuaran.Compute.Tests"
                        Operation = "DescribeProbe.checkedScale"
                        Exactness = Exactness.Pinned
                        Members =
                          [ declaredMember
                                "x"
                                "System.Double"
                                (MemberKind.Parameter(ParameterType.Number(Some 0.0, None)))
                                true
                                None ]
                        Refusals = [ "TooLarge"; "Negative" ]
                        Seed = None
                        Document = ""
                        Shape = JStr(Derive.typeName typeof<Result<float, DescribeProbe.ProbeError>>) }

                  let authored =
                      { scaleCard "DescribeProbe.checkedScale" [ Author.bounded "x" "The number." (Some 0.0) None ] with
                          Refusals = [ Author.refusal "Negative" "The number is negative." "Pass a number at least 0." ] }

                  Expect.equal
                      (declaredCard checkedScale authored)
                      (derived kernel authored)
                      "the compiled operation is its declaration: its parameters typed by CLR name, its result type its shape"

                  let shaped =
                      { checkedScale with
                          Operation = "DescribeProbe.shaped"
                          Exactness = Exactness.HostRounded
                          Members =
                              [ declaredMember
                                    "m"
                                    (Derive.typeName typeof<Fuaran.Compute.LinearAlgebra.Matrix>)
                                    MemberKind.Host
                                    true
                                    None ]
                          Refusals = []
                          Shape = JStr "System.Int32" }

                  let hosted = scaleCard "DescribeProbe.shaped" [ Author.host "m" "the matrix" ]

                  Expect.equal
                      (declaredCard shaped hosted)
                      (derived kernel hosted)
                      "a host-supplied parameter is a host member of the declaration"

              testCase "a card that does not match its declaration is refused, with its reason"
              <| fun _ ->
                  let card = sampleCard sampleRows

                  let withArguments (arguments: Argument list) = { card with Arguments = arguments }

                  let isRefused (why: string) (d: Declaration) (a: Authored) =
                      Expect.isNonEmpty (declaredFaults d a) why

                  Expect.isEmpty (declaredFaults sampleRows card) "the matching text derives"

                  isRefused
                      "a member the declaration does not have"
                      sampleRows
                      (withArguments (card.Arguments @ [ Author.declared "extra" "More." ]))

                  isRefused
                      "a member left out"
                      sampleRows
                      (withArguments (card.Arguments |> List.filter (fun a -> a.Name <> "offset")))

                  isRefused
                      "a carried member left out"
                      sampleRows
                      (withArguments (card.Arguments |> List.filter (fun a -> a.Name <> "keys")))

                  isRefused "the members out of order" sampleRows (withArguments (List.rev card.Arguments))

                  let replace (name: string) (a: Argument) =
                      withArguments (card.Arguments |> List.map (fun b -> if b.Name = name then a else b))

                  isRefused
                      "bounds the declaration does not state"
                      sampleRows
                      (replace "k" (Author.bounded "k" "Rows." (Some 2.0) None))

                  isRefused
                      "bounds on a carried member"
                      sampleRows
                      (replace "keys" (Author.bounded "keys" "Keys." (Some 0.0) None))

                  isRefused
                      "bounds on a closed set"
                      sampleRows
                      (replace "method" (Author.bounded "method" "How." (Some 0.0) None))

                  isRefused "a parameter said to come from the host" sampleRows (replace "k" (Author.host "k" "rows"))

                  isRefused
                      "a carried member said to come from the host"
                      sampleRows
                      (replace "keys" (Author.host "keys" "keys"))

                  Expect.isEmpty
                      (declaredFaults sampleRows (replace "k" (Author.bounded "k" "Rows." (Some 1.0) None)))
                      "the declared bounds repeated are no mismatch"

                  isRefused
                      "a refusal the declaration does not have"
                      sampleRows
                      { card with
                          Refusals = [ Author.refusal "Overflow" "It overflows." "Use fewer rows." ] }

                  isRefused
                      "a refusal that carries a check"
                      sampleRows
                      { card with
                          Refusals =
                              [ { Author.refusal "TooFew" "Too few rows." "Draw fewer." with
                                    Check = Some(Check.MinRows 2) } ] }

                  isRefused "a seed the declaration does not name" sampleRows { card with Seed = None }
                  isRefused "another seed" sampleRows { card with Seed = Some "k" }

                  isRefused
                      "another operation"
                      sampleRows
                      { card with
                          Operation = "Step.sampleRow" }

                  let hostMember =
                      { sampleRows with
                          Members =
                              sampleRows.Members
                              @ [ declaredMember "state" "generator" MemberKind.Host true None ] }

                  isRefused
                      "a host member the text says the call carries"
                      hostMember
                      (withArguments (card.Arguments @ [ Author.declared "state" "The generator." ]))

                  let hosted =
                      declaredCard hostMember (withArguments (card.Arguments @ [ Author.host "state" "the generator" ]))

                  Expect.contains
                      hosted.Meaning.Assumes
                      "the host program supplies `state`: the generator"
                      "a host member is an assumption"

              testCase "a declaration no card can be written from is refused, with its reason"
              <| fun _ ->
                  let card = sampleCard sampleRows

                  let replaceMember (name: string) (f: Member -> Member) =
                      { sampleRows with
                          Members = sampleRows.Members |> List.map (fun m -> if m.Name = name then f m else m) }

                  let isRefused (why: string) (d: Declaration) =
                      Expect.isNonEmpty (declaredFaults d (sampleCard d)) why

                  isRefused
                      "a required argument with a default"
                      (replaceMember "k" (fun m ->
                          { m with
                              Default = Some(DefaultValue.Integer 3) }))

                  isRefused
                      "a default outside the range"
                      (replaceMember "level" (fun m ->
                          { m with
                              Default = Some(DefaultValue.Number 2.0) }))

                  isRefused
                      "a default of another type"
                      (replaceMember "level" (fun m ->
                          { m with
                              Default = Some(DefaultValue.Integer 1) }))

                  isRefused
                      "a default that is not admitted"
                      (replaceMember "method" (fun m ->
                          { m with
                              Default = Some(DefaultValue.String "last") }))

                  isRefused
                      "a default on a carried member"
                      (replaceMember "offset" (fun m ->
                          { m with
                              Default = Some(DefaultValue.String "0") }))

                  isRefused
                      "a default on a role"
                      (replaceMember "weights" (fun m ->
                          { m with
                              Default = Some(DefaultValue.String "w") }))

                  isRefused
                      "bounds out of order"
                      (replaceMember "level" (fun m ->
                          { m with
                              Kind = MemberKind.Parameter(ParameterType.Number(Some 1.0, Some 0.0)) }))

                  isRefused
                      "an integer's bounds out of order"
                      (replaceMember "k" (fun m ->
                          { m with
                              Kind = MemberKind.Parameter(ParameterType.Integer(Some 5, Some 1)) }))

                  isRefused
                      "a bound that is not finite"
                      (replaceMember "level" (fun m ->
                          { m with
                              Kind = MemberKind.Parameter(ParameterType.Number(Some nan, None)) }))

                  isRefused
                      "a name admitted twice"
                      (replaceMember "method" (fun m ->
                          { m with
                              Kind = MemberKind.Parameter(ParameterType.String [ "first"; "first" ])
                              Default = None }))

                  isRefused
                      "a parameter misspelled as an argument"
                      (replaceMember "level" (fun m -> { m with Name = "Level" }))

                  isRefused "a parameter named roles" (replaceMember "level" (fun m -> { m with Name = "roles" }))
                  isRefused "a member with no wire type" (replaceMember "keys" (fun m -> { m with Wire = "" }))

                  isRefused
                      "a member declared twice"
                      { sampleRows with
                          Members =
                              sampleRows.Members
                              @ [ declaredMember "keys" "names" MemberKind.Carried true None ] }

                  isRefused
                      "a role declared twice"
                      { sampleRows with
                          Members =
                              sampleRows.Members
                              @ [ declaredMember "more" "names" (MemberKind.Role(Role.Features, true, [])) false None ] }

                  isRefused "carried members with no document" { sampleRows with Document = " " }

                  isRefused
                      "a refusal declared twice"
                      { sampleRows with
                          Refusals = [ "EmptyGroup"; "EmptyGroup" ] }

                  isRefused "no package" { sampleRows with Package = "" }
                  isRefused "a path with no segment" { sampleRows with Path = "Fuaran" }

                  isRefused
                      "an operation that spells no id"
                      { sampleRows with
                          Operation = "Step.$sample" }

                  isRefused "no operation" { sampleRows with Operation = "" }
                  isRefused "no wire shape" { sampleRows with Shape = JObj [] }

                  isRefused
                      "a wire shape that cannot be written"
                      { sampleRows with
                          Shape = JFloat infinity }

                  isRefused
                      "a tool name past 64 characters"
                      { sampleRows with
                          Operation = "Step." + String.replicate 60 "a" }

                  isRefused "a seed that is no integer argument" { sampleRows with Seed = Some "level" }
                  isRefused "a seed that is optional" (replaceMember "seed" (fun m -> { m with Required = false }))

                  isRefused
                      "a seeded method over a host-rounded kernel"
                      { sampleRows with
                          Exactness = Exactness.HostRounded }

                  Expect.isEmpty
                      (declaredFaults
                          { sampleRows with
                              Seed = None
                              Exactness = Exactness.HostRounded }
                          { card with Seed = None })
                      "an unseeded host-rounded method derives"

              testCase
                  "a misspelled refusal, a name that ends in a newline, a blank meaning and an operation with no group or member are refused"
              <| fun _ ->
                  let card = sampleCard sampleRows

                  let refusedWith (reason: string) (d: Declaration) (authored: Authored) =
                      Expect.contains (declaredFaults d authored) reason reason

                  // 1. a refusal is spelled as the format spells one, and is none of the specification's own
                  for name in [ "fitError"; "Fit-Error"; ""; "Fit\nError" ] do
                      refusedWith
                          (sprintf
                              "the declaration declares a refusal no card can name: the refusal `%s` is not spelled as a refusal is: an upper-case letter, then letters and digits"
                              name)
                          { sampleRows with
                              Refusals = [ "EmptyGroup"; name ] }
                          card

                  refusedWith
                      "the declaration declares a refusal no card can name: the refusal `CardInvalid` is one of the specification's own refusal names, which no card declares"
                      { sampleRows with
                          Refusals = [ "EmptyGroup"; "CardInvalid" ] }
                      card

                  Expect.equal
                      (declaredFaults
                          { sampleRows with
                              Refusals = [ "EmptyGroup"; "CardInvalid" ] }
                          { card with
                              Refusals = card.Refusals @ [ Author.refusal "CardInvalid" "Never." "Never." ] }
                       |> List.filter (fun f -> f.Contains "CardInvalid"))
                      [ "the declaration declares a refusal no card can name: the refusal `CardInvalid` is one of the specification's own refusal names, which no card declares" ]
                      "a reserved refusal the text also describes is reported once"

                  // 2. a final newline is no part of a name or an id
                  let withK (name: string) =
                      { sampleRows with
                          Members =
                              sampleRows.Members
                              |> List.map (fun m -> if m.Name = "k" then { m with Name = name } else m) }

                  refusedWith
                      "`k\n` is not spelled as an argument is: a lower-case letter, then letters and digits, and not `roles`"
                      (withK "k\n")
                      (sampleCard (withK "k\n"))

                  let newline =
                      { sampleRows with
                          Operation = "Step.sampleRows\n" }

                  refusedWith
                      "the id `compute.step.sample-rows\n` is not spelled as an id is: a lower-case letter, then lower-case letters, digits, `.`, `-` and `_`"
                      newline
                      { card with
                          Operation = newline.Operation }

                  // 3. a blank meaning, on a carried member, a parameter, a role and a host member
                  let blank (name: string) (meaning: string) (a: Authored) =
                      { a with
                          Arguments =
                              a.Arguments
                              |> List.map (fun x -> if x.Name = name then { x with Meaning = meaning } else x) }

                  for name, meaning in [ "keys", ""; "offset", "  "; "k", ""; "predictors", "\t" ] do
                      refusedWith
                          (sprintf "the meaning of `%s` is blank; the card writes every member's meaning" name)
                          sampleRows
                          (blank name meaning card)

                  let hosted =
                      { sampleRows with
                          Members =
                              sampleRows.Members
                              |> List.map (fun m ->
                                  if m.Name = "keys" then
                                      { m with Kind = MemberKind.Host }
                                  else
                                      m) }

                  let hostText =
                      { card with
                          Arguments =
                              card.Arguments
                              |> List.map (fun a -> if a.Name = "keys" then Author.host "keys" " " else a) }

                  refusedWith "the meaning of `keys` is blank; the card writes every member's meaning" hosted hostText

                  // 4. an operation is `<Group>.<member>`, neither part empty
                  for operation in [ "Step."; ".sampleRows"; "sampleRows"; "Step..sampleRows"; "Step.sampleRows." ] do
                      refusedWith
                          (sprintf
                              "the operation `%s` is not `<Group>.<member>`: it names no group, or no member, or leaves a segment empty"
                              operation)
                          { sampleRows with
                              Operation = operation }
                          { card with Operation = operation }

                  // and a role admits each level once
                  let twice =
                      { sampleRows with
                          Members =
                              sampleRows.Members
                              |> List.map (fun m ->
                                  if m.Name = "predictors" then
                                      { m with
                                          Kind = MemberKind.Role(Role.Features, true, [ Level.Numeric; Level.Numeric ]) }
                                  else
                                      m) }

                  refusedWith "`predictors` admits the level `numeric` more than once" twice card

                  Expect.isEmpty (declaredFaults sampleRows card) "the well-formed declaration still derives"

              testCase "whatever a declaration derives validates against the pinned schemas and keeps the rules"
              <| fun _ ->
                  // Seeded random declarations (the seed is fixed, so the run is the same every time). Each
                  // starts well formed; about half take one perturbation drawn from the faults a card cannot
                  // carry. Whatever derives must validate, keep §12.1 and show every member's meaning.
                  let rnd = Random 20261217
                  let pick (xs: 'a list) = xs.[rnd.Next xs.Length]
                  let chance p = rnd.NextDouble() < p

                  let kind () =
                      match rnd.Next 7 with
                      | 0 ->
                          MemberKind.Parameter(
                              ParameterType.Integer(
                                  pick [ None; Some 0; Some 1 ],
                                  pick [ None; Some 9; Some Int32.MaxValue ]
                              )
                          )
                      | 1 ->
                          MemberKind.Parameter(
                              ParameterType.Number(
                                  pick [ None; Some 0.0; Some -1.0; Some 5e-324 ],
                                  pick [ None; Some 1.0; Some 1e308 ]
                              )
                          )
                      | 2 -> MemberKind.Parameter ParameterType.Boolean
                      | 3 -> MemberKind.Parameter(ParameterType.String(pick [ []; [ "a"; "b" ]; [ "a" ] ]))
                      | 4 ->
                          MemberKind.Role(
                              pick [ Role.Features; Role.Weight; Role.Group; Role.Id; Role.Wave ],
                              chance 0.5,
                              pick [ []; [ Level.Numeric ]; [ Level.Binary; Level.Nominal ] ]
                          )
                      | 5 -> MemberKind.Carried
                      | _ -> MemberKind.Host

                  let fallback (k: MemberKind) =
                      match k with
                      | MemberKind.Parameter(ParameterType.Integer _) -> Some(DefaultValue.Integer 1)
                      | MemberKind.Parameter(ParameterType.Number _) -> Some(DefaultValue.Number 0.0)
                      | MemberKind.Parameter ParameterType.Boolean -> Some(DefaultValue.Boolean true)
                      | MemberKind.Parameter(ParameterType.String _) -> Some(DefaultValue.String "a")
                      | _ -> None

                  let generate () : Declaration * Authored =
                      let names =
                          [ "keys"; "k"; "groupBy"; "aggs"; "tol"; "link"; "x1" ]
                          |> List.sortBy (fun _ -> rnd.Next())
                          |> List.take (rnd.Next 6)

                      let seeded = chance 0.3

                      let members =
                          [ for n in names do
                                let k = kind ()
                                let required = chance 0.6

                                yield
                                    declaredMember
                                        n
                                        (pick [ "names"; "expr"; "slot<real>" ])
                                        k
                                        required
                                        (if required || not (chance 0.5) then None else fallback k)
                            if seeded then
                                yield
                                    declaredMember
                                        "seed"
                                        "slot<int64>"
                                        (MemberKind.Parameter(ParameterType.Integer(Some 0, None)))
                                        true
                                        None ]

                      let d =
                          { sampleRows with
                              Operation = pick [ "Transform.groupBy"; "AggFn.weightedMean"; "FitLink.log" ]
                              Exactness =
                                  (if seeded then
                                       Exactness.Pinned
                                   else
                                       pick [ Exactness.Pinned; Exactness.HostRounded ])
                              Members = members
                              Refusals = pick [ []; [ "FitError" ]; [ "FitError"; "KMeansError" ] ]
                              Seed = (if seeded then Some "seed" else None)
                              Shape = pick [ JStr "x"; JObj [ "a", JInt 1 ]; JArr [ JStr "a" ] ] }

                      let meaning = Map [ for m in members -> m.Name, "The member's meaning." ]

                      let d, meaning =
                          if chance 0.5 then
                              d, meaning
                          else
                              match rnd.Next 7, members with
                              | 0, _ ->
                                  { d with
                                      Refusals =
                                          d.Refusals
                                          @ [ pick
                                                  [ "fitError"
                                                    "Fit-Error"
                                                    ""
                                                    "CardInvalid"
                                                    "Malformed"
                                                    "Fit Error"
                                                    "FitError\n" ] ] },
                                  meaning
                              | 1, m :: rest ->
                                  let name = pick [ "k\n"; "K"; "roles"; "a_b"; "1a"; "\u00e9"; ""; "x1 " ]

                                  { d with
                                      Members = { m with Name = name } :: rest },
                                  meaning |> Map.remove m.Name |> Map.add name "The member's meaning."
                              | 2, _ ->
                                  { d with
                                      Operation =
                                          pick
                                              [ "Transform."
                                                ".groupBy"
                                                "groupBy"
                                                "Transform.groupBy\n"
                                                "T..x"
                                                "Transform.group by"
                                                "T.\u00e9"
                                                "a.b." ] },
                                  meaning
                              | 3, m :: _ -> d, meaning |> Map.add m.Name (pick [ ""; " "; "\t"; "\n" ])
                              | 4, m :: rest ->
                                  { d with
                                      Members =
                                          { m with
                                              Kind = MemberKind.Role(Role.Group, false, [ Level.Binary; Level.Binary ]) }
                                          :: rest },
                                  meaning
                              | 5, _ ->
                                  { d with
                                      Path = pick [ "Fuaran"; ""; "A..B"; "Fuaran.Compute\n" ] },
                                  meaning
                              | _, m :: rest ->
                                  { d with
                                      Members = { m with Wire = pick [ ""; " " ] } :: rest },
                                  meaning
                              | _, [] -> { d with Document = " " }, meaning

                      let authored =
                          { Author.card d.Operation "A step of the pipeline." "What does it compute?" with
                              Arguments =
                                  d.Members
                                  |> List.map (fun m ->
                                      let text = Map.tryFind m.Name meaning |> Option.defaultValue "The member."

                                      if m.Kind = MemberKind.Host then
                                          Author.host m.Name text
                                      else
                                          Author.declared m.Name text)
                              Seed = d.Seed
                              Refusals = d.Refusals |> List.map (fun r -> Author.refusal r "It refuses." "Repair it.")
                              Outputs = Author.result "The table." [ "value", "A value." ] }

                      d, authored

                  let mutable accepted, refused = 0, 0

                  for _ in 1..4000 do
                      let d, authored = generate ()

                      match Derive.declared d authored with
                      | Error reasons ->
                          refused <- refused + 1
                          Expect.isNonEmpty reasons "a refusal says why"
                      | Ok c ->
                          accepted <- accepted + 1
                          let shown = sprintf "%A" d

                          Expect.equal
                              (CardSchema.validate family.Value "card.schema.json" (MethodCard.toWire c))
                              []
                              ("an accepted declaration's card validates: " + shown)

                          Expect.equal (rules c) [] ("an accepted declaration's card keeps §12.1: " + shown)

                          for meaning in
                              (c.Signature.Parameters |> List.map _.Meaning)
                              @ (c.Signature.Roles |> List.map _.Meaning) do
                              Expect.isFalse (String.IsNullOrWhiteSpace meaning) ("every meaning is readable: " + shown)

                          for line in c.Meaning.Assumes do
                              Expect.isFalse
                                  (line.TrimEnd().EndsWith ":")
                                  ("every derived line ends in a meaning: " + shown)

                          let group, fn =
                              match d.Operation.Split '.' with
                              | [| g; f |] -> g, f
                              | _ -> "", ""

                          Expect.isTrue
                              (group <> "" && fn <> "" && c.Identity.Id.Split '.' |> Array.forall ((<>) ""))
                              ("the operation is `<Group>.<member>` and the id has no empty segment: " + shown)

                  Expect.isGreaterThan accepted 1000 (sprintf "enough declarations derive (%d)" accepted)
                  Expect.isGreaterThan refused 1000 (sprintf "enough declarations are refused (%d)" refused)

              testCase "the roster law holds over declared methods beside compiled ones"
              <| fun _ ->
                  let kernel = probeKernel [ "DescribeProbe.scale", Exactness.Pinned ]

                  let thinRows =
                      { sampleRows with
                          Operation = "Step.thinRows"
                          Seed = None
                          Members = sampleRows.Members |> List.filter (fun m -> m.Name <> "seed") }

                  let compiled = Published.Compiled kernel, [ scaleCard "DescribeProbe.scale" xk ]
                  let package = "Fuaran.Compute.Tests"

                  let declared cards =
                      Published.Declared(package, [ sampleRows; thinRows ]), cards

                  let clean = [ compiled; declared [ sampleCard sampleRows; sampleCard thinRows ] ]

                  Expect.equal (Roster.findingsOf clean) [] "the clean set breaks nothing"

                  match Roster.deriveOf clean with
                  | Ok cards ->
                      Expect.equal
                          (cards |> List.map _.Identity.Id)
                          [ "compute.tests.describe-probe.scale"
                            "compute.step.sample-rows"
                            "compute.step.thin-rows" ]
                          "one card per method, compiled and declared, in order"
                  | Error findings -> failtestf "the clean set did not derive: %A" findings

                  Expect.equal
                      (Roster.findingsOf [ compiled; declared [ sampleCard sampleRows ] ])
                      [ RosterFinding.Uncarded(package, "Step.thinRows") ]
                      "a declared method with no card"

                  let orphan =
                      { sampleCard sampleRows with
                          Operation = "Step.dropRows" }

                  Expect.equal
                      (Roster.findingsOf [ compiled; declared [ sampleCard sampleRows; sampleCard thinRows; orphan ] ])
                      [ RosterFinding.Unpublished(package, "Step.dropRows") ]
                      "a card naming no declared method"

                  Expect.equal
                      (Roster.findingsOf
                          [ compiled
                            declared [ sampleCard sampleRows; sampleCard sampleRows; sampleCard thinRows ] ])
                      [ RosterFinding.Repeated(package, "Step.sampleRows") ]
                      "a declared method with two cards"

                  let asScale =
                      { thinRows with
                          Path = "Fuaran.Compute.Tests"
                          Operation = "DescribeProbe.scale" }

                  Expect.equal
                      (Roster.findingsOf
                          [ compiled
                            Published.Declared(package, [ sampleRows; asScale ]),
                            [ sampleCard sampleRows; sampleCard asScale ] ])
                      [ RosterFinding.SharedId "compute.tests.describe-probe.scale" ]
                      "a declared method and a compiled one that derive one id"

                  match
                      Roster.findingsOf
                          [ compiled
                            declared
                                [ { sampleCard sampleRows with
                                      Seed = None }
                                  sampleCard thinRows ] ]
                  with
                  | [ RosterFinding.Underived(p, "Step.sampleRows", reasons) ] when p = package ->
                      Expect.isNonEmpty reasons "the reason is carried"
                  | other -> failtestf "the underivable card is named: %A" other

                  match
                      Roster.findingsOf
                          [ Published.Declared("Fuaran.Compute.Other", [ sampleRows ]), [ sampleCard sampleRows ] ]
                  with
                  | [ RosterFinding.Underived(_, "Step.sampleRows", _) ] -> ()
                  | other -> failtestf "a method declared under another package is refused: %A" other

                  Expect.equal
                      (Roster.findings [ kernel, [ scaleCard "DescribeProbe.scale" xk ] ])
                      (Roster.findingsOf [ compiled ])
                      "the compiled law is the law over compiled methods" ]
