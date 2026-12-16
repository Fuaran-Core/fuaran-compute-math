namespace Fuaran.Compute.Describe

open Fuaran.Core

/// A card's wire form and its hash (§2). Members are written in the order the format declares them; an
/// absent optional member, and an empty `levels`, `admissible` or `bands` list, are left out; every list
/// the format requires is written even when empty, because the published schemas require it. The text
/// is written under the public wire package's `V2` encoding profile, so a reader that writes a card back
/// canonically writes these bytes.
[<RequireQualifiedAccess; CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module MethodCard =

    /// The family every card names first (§2.1).
    [<Literal>]
    let Family = "method-card/v1"

    let private str (s: string) = JStr s
    let private strs (xs: string list) = JArr(xs |> List.map JStr)

    let private obj (members: (string * JVal option) list) =
        JObj(members |> List.choose (fun (k, v) -> v |> Option.map (fun v -> k, v)))

    let private nonEmpty (xs: 'a list) (f: 'a list -> JVal) =
        if List.isEmpty xs then None else Some(f xs)

    let private roleName (r: Role) =
        match r with
        | Role.Features -> "features"
        | Role.Weight -> "weight"
        | Role.Group -> "group"
        | Role.Id -> "id"
        | Role.Wave -> "wave"

    let private levelName (l: Level) =
        match l with
        | Level.Numeric -> "numeric"
        | Level.Ordinal -> "ordinal"
        | Level.Nominal -> "nominal"
        | Level.Binary -> "binary"

    let private check (c: Check) =
        match c with
        | Check.MinRows rows -> obj [ "kind", Some(str "minRows"); "rows", Some(JInt rows) ]
        | Check.MinRowsPer(parameter, factor) ->
            obj
                [ "kind", Some(str "minRowsPer")
                  "parameter", Some(str parameter)
                  "factor", Some(JInt factor) ]
        | Check.MinColumns(role, columns) ->
            obj
                [ "kind", Some(str "minColumns")
                  "role", Some(str (roleName role))
                  "columns", Some(JInt columns) ]
        | Check.MaxMissingPercent(role, percent) ->
            obj
                [ "kind", Some(str "maxMissingPercent")
                  "role", Some(str (roleName role))
                  "percent", Some(JInt percent) ]

    let private condition (c: Condition) =
        obj
            [ "name", Some(str c.Name)
              "statement", Some(str c.Statement)
              "remedy", Some(str c.Remedy)
              "check", c.Check |> Option.map check ]

    let private identity (i: Identity) =
        let determinism =
            match i.Determinism with
            | Determinism.Pinned -> "Pinned"
            | Determinism.SeededReplayable -> "SeededReplayable"
            | Determinism.HostRounded -> "HostRounded"

        let exactness (e: Exactness) =
            match e with
            | Exactness.Pinned -> str "Pinned"
            | Exactness.HostRounded -> str "HostRounded"

        obj
            [ "id", Some(str i.Id)
              "version", Some(str i.Version)
              "definitionHash", Some(str i.DefinitionHash)
              "binding",
              Some(
                  str (
                      match i.Binding with
                      | Binding.Kernel -> "kernel"
                      | Binding.Routine -> "routine"
                  )
              )
              "package", Some(str i.Package)
              "determinism", Some(str determinism)
              "exactness", i.Exactness |> Option.map exactness ]

    let private meaning (m: Meaning) =
        obj
            [ "summary", Some(str m.Summary)
              "answers", Some(str m.Answers)
              "assumes", Some(strs m.Assumes) ]

    let private applicability (a: Applicability) =
        let choice =
            match a.Choice with
            | Choice.Mechanical -> obj [ "kind", Some(str "Mechanical") ]
            | Choice.Judgement(parameter, evidence, c) ->
                obj
                    [ "kind", Some(str "Judgement")
                      "parameter", Some(str parameter)
                      "evidence", Some(str evidence)
                      "name", Some(str c.Name)
                      "statement", Some(str c.Statement)
                      "remedy", Some(str c.Remedy) ]

        obj
            [ "preconditions", Some(JArr(a.Preconditions |> List.map condition))
              "doesNotApply", Some(strs a.DoesNotApply)
              "alternatives",
              Some(
                  JArr(
                      a.Alternatives
                      |> List.map (fun x -> obj [ "method", Some(str x.Method); "preferWhen", Some(str x.PreferWhen) ])
                  )
              )
              "choice", Some choice ]

    let private parameter (p: Parameter) =
        let typeName, minimum, maximum, admissible =
            match p.Type with
            | ParameterType.Integer(lo, hi) -> "integer", lo |> Option.map JInt, hi |> Option.map JInt, None
            | ParameterType.Number(lo, hi) -> "number", lo |> Option.map JFloat, hi |> Option.map JFloat, None
            | ParameterType.Boolean -> "boolean", None, None, None
            | ParameterType.String xs -> "string", None, None, nonEmpty xs strs

        let defaultValue (d: DefaultValue) =
            match d with
            | DefaultValue.Integer i -> JInt i
            | DefaultValue.Number f -> JFloat f
            | DefaultValue.Boolean b -> JBool b
            | DefaultValue.String s -> JStr s

        obj
            [ "name", Some(str p.Name)
              "meaning", Some(str p.Meaning)
              "type", Some(str typeName)
              "minimum", minimum
              "maximum", maximum
              "admissible", admissible
              "required", Some(JBool p.Required)
              "default", p.Default |> Option.map defaultValue ]

    let private roleSpec (r: RoleSpec) =
        obj
            [ "role", Some(str (roleName r.Role))
              "meaning", Some(str r.Meaning)
              "required", Some(JBool r.Required)
              "many", Some(JBool r.Many)
              "levels", nonEmpty r.Levels (List.map (levelName >> str) >> JArr) ]

    let private signature (s: Signature) =
        obj
            [ "toolName", Some(str s.ToolName)
              "parameters", Some(JArr(s.Parameters |> List.map parameter))
              "roles", Some(JArr(s.Roles |> List.map roleSpec))
              "seed", s.Seed |> Option.map str
              "refusals", Some(JArr(s.Refusals |> List.map condition)) ]

    let private outputs (o: Outputs) =
        let column (c: OutputColumn) =
            obj [ "name", Some(str c.Name); "meaning", Some(str c.Meaning) ]

        let table (t: ResultTable) =
            obj
                [ "name", Some(str t.Name)
                  "meaning", Some(str t.Meaning)
                  "columns", Some(JArr(t.Columns |> List.map column)) ]

        let band (b: Band) =
            obj
                [ "atLeast", Some(JFloat b.AtLeast)
                  "reads", Some(str b.Reads)
                  "healthy", Some(JBool b.Healthy) ]

        let diagnostic (d: Diagnostic) =
            obj
                [ "name", Some(str d.Name)
                  "meaning", Some(str d.Meaning)
                  "healthy", Some(str d.Healthy)
                  "bands", nonEmpty d.Bands (List.map band >> JArr) ]

        obj
            [ "tables", Some(JArr(o.Tables |> List.map table))
              "diagnostics", Some(JArr(o.Diagnostics |> List.map diagnostic))
              "warnings", Some(strs o.Warnings) ]

    let private interpretation (i: Interpretation) =
        obj
            [ "rules", Some(strs i.Rules)
              "say", Some(strs i.Say)
              "neverSay", Some(strs i.NeverSay) ]

    let private presentation (p: Presentation) =
        obj [ "blocks", Some(strs p.Blocks); "baseCard", p.BaseCard |> Option.map str ]

    let private example (e: Example) =
        obj
            [ "title", Some(str e.Title)
              "call", Some e.Call
              "result", Some(str e.Result)
              "explanation", Some(str e.Explanation) ]

    /// The card's wire value: the family, then the eight parts in the format's order (§2.1).
    let encode (card: MethodCard) : JVal =
        obj
            [ "family", Some(str Family)
              "identity", Some(identity card.Identity)
              "meaning", Some(meaning card.Meaning)
              "applicability", Some(applicability card.Applicability)
              "signature", Some(signature card.Signature)
              "outputs", Some(outputs card.Outputs)
              "interpretation", Some(interpretation card.Interpretation)
              "presentation", Some(presentation card.Presentation)
              "examples", Some(JArr(card.Examples |> List.map example)) ]

    /// The canonical text of a value under the `V2` profile, with no trailing newline. Raises
    /// `System.ArgumentException` on a value the profile cannot write (a number that is not finite).
    let internal canonical (value: JVal) : string =
        match Canonical.tryWrite (Rendering.ofProfile EncodingProfile.V2) value with
        | Ok text -> text
        | Error reason -> invalidArg "value" reason

    /// The card's canonical wire text (§2.2), with no trailing newline. Raises `System.ArgumentException`
    /// on a card carrying a number that is not finite, which no well-formed card does.
    let toWire (card: MethodCard) : string = canonical (encode card)

    /// The card's hash (§2.3): `sha256:` and the 64 lower-case hex digits of SHA-256 over the UTF-8 bytes
    /// of its canonical text — the digest the format's content address computes over the same bytes.
    let hash (card: MethodCard) : string =
        "sha256:" + Hash.sha256Hex (toWire card)

    /// A set of cards as one canonical file: `{"family":"method-card/v1","cards":[…]}`, each card in its
    /// canonical form, then one newline. A consumer that does not reference this package reads the cards
    /// from such a file.
    let document (cards: MethodCard list) : string =
        canonical (JObj [ "family", JStr Family; "cards", JArr(cards |> List.map encode) ])
        + "\n"
