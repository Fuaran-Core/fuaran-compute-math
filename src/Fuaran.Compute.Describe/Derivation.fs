namespace Fuaran.Compute.Describe

open System
open System.Reflection
open Microsoft.FSharp.Reflection
open Fuaran.Core

/// A package's registry of the operations it publishes: its exactness table read as data, with the
/// assembly and namespace its modules are compiled into. Every row is a published method, and each has
/// exactly one card (the roster law, `Roster`).
type Kernel =
    {
        /// The package id, which every card of the package names as its `package`.
        Package: string
        /// The namespace the package's modules are declared in.
        Namespace: string
        /// The compiled package, read for each operation's signature.
        Assembly: Assembly
        /// `(operation, class)`, the operation spelled `<Module>.<function>` as the package's table spells it.
        Operations: (string * Exactness) list
    }

/// Where a kernel argument's value comes from.
[<RequireQualifiedAccess>]
type Supply =
    /// The call carries it; its type is derived from the kernel's parameter.
    | Call
    /// The call carries it, a number or an integer within these inclusive bounds.
    | Bounded of minimum: float option * maximum: float option
    /// The host program supplies it (a function, a matrix, a generator state): a tool call cannot
    /// carry it, so it is no argument of the card, and the card's assumptions say the host supplies it.
    | Host

/// What a card's author writes about one of the kernel's parameters, named as the kernel names it.
type Argument =
    { Name: string
      Meaning: string
      Supply: Supply }

/// A worked example bound to the law vector it is drawn from, by the vector's id.
type Worked = { Vector: string; Example: Example }

/// The hand-written part of a card: everything but identity, exactness and the signature's types,
/// which are derived from the kernel. `Meaning.Assumes` is extended by one line per host-supplied
/// argument; `Refusals` are named for cases of the kernel's error type.
type Authored =
    { Operation: string
      Version: string
      Meaning: Meaning
      Applicability: Applicability
      Arguments: Argument list
      Seed: string option
      Refusals: Condition list
      Outputs: Outputs
      Interpretation: Interpretation
      Presentation: Presentation
      Examples: Worked list }

/// What a member of a method declared as data is on its card (D1000012.1).
[<RequireQualifiedAccess>]
type MemberKind =
    /// An argument the call carries: a number, an integer, a boolean, a string or a closed set of names,
    /// within the range the type states.
    | Parameter of ParameterType
    /// A role the call binds columns of the data to (§6.3): one column, or with `many` a non-empty list,
    /// of the admitted levels (none listed: every level).
    | Role of role: Role * many: bool * levels: Level list
    /// A member only the method's document can hold (a key list, an aggregate, an expression, a nested
    /// record): no argument of the card, and the card says the document carries it.
    | Carried
    /// A member the host program supplies (a function, a matrix, a generator state): no argument of the
    /// card, and the card says the host supplies it.
    | Host

/// One member of a method declared as data, named as the method's wire names it.
type Member =
    {
        /// The member's name on the wire, which is the argument's name when the member is a parameter.
        Name: string
        /// The member's type as the caller's wire states it (`slot<int32>`, `names`, `array of agg`): part
        /// of the definition the card's hash names.
        Wire: string
        /// What the member is on the card.
        Kind: MemberKind
        /// Whether a call must carry it.
        Required: bool
        /// An optional parameter's default, of its type and inside its range; none for any other member.
        Default: DefaultValue option
    }

/// A method declared as data rather than compiled as a public function: a case of a closed union bound by
/// its wire spelling, whose arguments are members of a wire record (D1000012.1). Everything a card's
/// identity, exactness, signature and definition hash are derived from is stated here; the card's author
/// writes the rest (`Authored`), and `Derive.declared` checks the one against the other.
type Declaration =
    {
        /// The package id that implements the method and ships the card.
        Package: string
        /// The dotted path the card's id is derived under in place of the package (`Fuaran.Compute`), by
        /// the rule `Derive.id` states, so that an id need not repeat the package's name.
        Path: string
        /// The operation as the wire spells it, `<Group>.<member>` (`Transform.groupBy`).
        Operation: string
        /// The exactness class of the kernel the method runs on.
        Exactness: Exactness
        /// The members, in the order the card presents them.
        Members: Member list
        /// The refusal names the method's evaluator answers.
        Refusals: string list
        /// The parameter that carries the seed, for a seeded method.
        Seed: string option
        /// What carries a `Carried` member, as a noun phrase (`the pipeline document`).
        Document: string
        /// The caller's wire shape: what the method is written as on its wire (a schema of its record, or
        /// the record as the wire's specification gives it), as a value. It is part of the definition hash.
        Shape: JVal
    }

/// The derivation of a card's identity, exactness and signature from its kernel (D1000001.1) or from its
/// declaration (D1000012.1). A card cannot claim an exactness its kernel's table does not state, an
/// argument its kernel does not take, or a refusal its kernel's error type cannot answer: each is refused
/// with a reason.
[<RequireQualifiedAccess>]
module Derive =

    /// `camelCase` and `PascalCase` written lower-case with a hyphen at each word: `normalCdf` is
    /// `normal-cdf`, `QRAccumulator` is `qr-accumulator`, `atan2Table` is `atan2-table`.
    let internal kebab (name: string) : string =
        let b = Text.StringBuilder()

        for i in 0 .. name.Length - 1 do
            let c = name.[i]

            if i > 0 && Char.IsUpper c then
                let before = name.[i - 1]
                let afterIsLower = i + 1 < name.Length && Char.IsLower name.[i + 1]

                if
                    Char.IsLower before
                    || Char.IsDigit before
                    || (Char.IsUpper before && afterIsLower)
                then
                    b.Append '-' |> ignore

            b.Append(Char.ToLowerInvariant c) |> ignore

        b.ToString()

    /// The card id of an operation: the package id without its leading `Fuaran.`, then the module and the
    /// function, each kebab-cased and joined by `.`; a module named as the package's last segment is
    /// written once (`Fuaran.Compute.Elementary`'s `Elementary.exp` is `compute.elementary.exp`).
    let id (package: string) (operation: string) : string =
        let segments =
            package.Split '.'
            |> Array.toList
            |> (function
            | "Fuaran" :: rest -> rest
            | all -> all)
            |> List.map kebab

        let modul, fn =
            match operation.IndexOf '.' with
            | -1 -> "", operation
            | i -> operation.Substring(0, i), operation.Substring(i + 1)

        let last = List.last segments

        let path =
            if modul = "" || kebab modul = last then
                segments @ [ kebab fn ]
            else
                segments @ [ kebab modul; kebab fn ]

        String.concat "." path

    /// The tool a card becomes: its id with every `.` and `-` written `_`.
    let toolName (id: string) : string = id.Replace('.', '_').Replace('-', '_')

    /// A type as the definition hash spells it: the full name, generic arguments in angle brackets, a
    /// method's type parameter `!!n` and a type's `!n`.
    let rec internal typeName (t: Type) : string =
        if t.IsGenericParameter then
            (if isNull t.DeclaringMethod then "!" else "!!")
            + string t.GenericParameterPosition
        elif t.IsArray then
            typeName (t.GetElementType()) + "[]"
        elif t.IsGenericType then
            let def = t.GetGenericTypeDefinition()

            def.FullName
            + "<"
            + (t.GetGenericArguments() |> Array.map typeName |> String.concat ", ")
            + ">"
        else
            t.FullName

    /// The public static member an operation names: a method or a value of the module `<Module>` (or its
    /// compiled name `<Module>Module`) in the kernel's namespace.
    let internal resolve (kernel: Kernel) (operation: string) : Result<MemberInfo, string> =
        match operation.IndexOf '.' with
        | -1 -> Error(sprintf "`%s` is not spelled `<Module>.<function>`" operation)
        | i ->
            let modul, fn = operation.Substring(0, i), operation.Substring(i + 1)

            let found =
                [ modul; modul + "Module" ]
                |> List.choose (fun m ->
                    match kernel.Assembly.GetType(kernel.Namespace + "." + m) with
                    | null -> None
                    | t -> Some t)
                |> List.collect (fun t ->
                    t.GetMember(fn, BindingFlags.Public ||| BindingFlags.Static)
                    |> Array.filter (fun m -> m :? MethodInfo || m :? PropertyInfo)
                    |> Array.toList)

            match found with
            | [ m ] -> Ok m
            | [] -> Error(sprintf "%s publishes no `%s`" kernel.Package operation)
            | _ -> Error(sprintf "%s publishes more than one `%s`" kernel.Package operation)

    /// A member's parameters and its result type.
    let internal shape (m: MemberInfo) : (string * Type) list * Type =
        match m with
        | :? MethodInfo as mi ->
            (mi.GetParameters()
             |> Array.map (fun p -> p.Name, p.ParameterType)
             |> Array.toList),
            mi.ReturnType
        | :? PropertyInfo as pi -> [], pi.PropertyType
        | _ -> [], typeof<unit>

    let private exactnessName (e: Exactness) =
        match e with
        | Exactness.Pinned -> "Pinned"
        | Exactness.HostRounded -> "HostRounded"

    /// The definition a card's hash names: the package, the operation, its exactness class, its members by
    /// name and type, and what it is written as, as a canonical document. A compiled operation's members
    /// are its parameters, each typed by its full CLR name, and what it is written as is its result type's
    /// name; a declared method's are its wire members and its wire shape. Anything in it that moves moves
    /// the hash. The caller states every part, and none is optional (D1000012.1).
    let internal definition (declaration: Declaration) : JVal =
        JObj
            [ "package", JStr declaration.Package
              "operation", JStr declaration.Operation
              "exactness", JStr(exactnessName declaration.Exactness)
              "parameters",
              JArr(
                  declaration.Members
                  |> List.map (fun m -> JObj [ "name", JStr m.Name; "type", JStr m.Wire ])
              )
              "returns", declaration.Shape ]

    /// `sha256:` and the hex digest of the definition's canonical text.
    let internal definitionHash (definition: JVal) : string =
        "sha256:" + Hash.sha256Hex (MethodCard.canonical definition)

    let private nullaryCases (t: Type) : string list option =
        if FSharpType.IsUnion t then
            let cases = FSharpType.GetUnionCases t

            if cases |> Array.forall (fun c -> c.GetFields().Length = 0) then
                Some(cases |> Array.map _.Name |> Array.toList)
            else
                None
        else
            None

    let private integral (f: float) =
        Math.Floor f = f && f >= float Int32.MinValue && f <= float Int32.MaxValue

    /// The card type of a call argument from the kernel parameter's type, within its authored bounds.
    let internal parameterType
        (name: string)
        (t: Type)
        (bounds: (float option * float option) option)
        : Result<ParameterType, string> =
        let noBounds (pt: ParameterType) =
            match bounds with
            | None -> Ok pt
            | Some _ -> Error(sprintf "`%s` is a %s and takes no bounds" name t.Name)

        if t = typeof<float> then
            let lo, hi = defaultArg bounds (None, None)
            Ok(ParameterType.Number(lo, hi))
        elif t = typeof<int> || t = typeof<int64> then
            let lo, hi = defaultArg bounds (None, None)

            if [ lo; hi ] |> List.choose Operators.id |> List.forall integral then
                Ok(ParameterType.Integer(lo |> Option.map int, hi |> Option.map int))
            else
                Error(sprintf "`%s` is an integer and its bounds are not integers" name)
        elif t = typeof<bool> then
            noBounds ParameterType.Boolean
        elif t = typeof<string> then
            noBounds (ParameterType.String [])
        else
            match nullaryCases t with
            | Some cases -> noBounds (ParameterType.String cases)
            | None ->
                Error(
                    sprintf
                        "`%s` is a %s, which a call cannot carry: a number, an integer, a boolean, a string or a closed set of names; the host supplies it"
                        name
                        (typeName t)
                )

    /// The refusal names a kernel's result type admits: the cases of its error union when it answers a
    /// `Result`, the error type's own name when that is not a union, and none when it answers no `Result`.
    let internal refusalNames (returns: Type) : string list =
        if
            returns.IsGenericType
            && returns.GetGenericTypeDefinition() = typedefof<Result<_, _>>
        then
            let error = returns.GetGenericArguments().[1]

            let definition =
                if error.IsGenericType then
                    error.GetGenericTypeDefinition()
                else
                    error

            if FSharpType.IsUnion definition then
                FSharpType.GetUnionCases definition |> Array.map _.Name |> Array.toList
            else
                [ definition.Name.Split('`').[0] ]
        else
            []

    let private bound (b: float option) =
        match b with
        | Some v -> v.ToString("R", Globalization.CultureInfo.InvariantCulture)
        | None -> "none"

    let private range (lo: float option) (hi: float option) =
        sprintf "[%s, %s]" (bound lo) (bound hi)

    let private finite (v: float) =
        not (Double.IsNaN v || Double.IsInfinity v)

    let private roleName (r: Role) =
        match r with
        | Role.Features -> "features"
        | Role.Weight -> "weight"
        | Role.Group -> "group"
        | Role.Id -> "id"
        | Role.Wave -> "wave"

    let private kindName (k: MemberKind) =
        match k with
        | MemberKind.Parameter(ParameterType.Integer _) -> "an integer"
        | MemberKind.Parameter(ParameterType.Number _) -> "a number"
        | MemberKind.Parameter ParameterType.Boolean -> "a boolean"
        | MemberKind.Parameter(ParameterType.String []) -> "a string"
        | MemberKind.Parameter(ParameterType.String _) -> "a closed set of names"
        | MemberKind.Role(r, _, _) -> sprintf "the role `%s`" (roleName r)
        | MemberKind.Carried -> "a member the document carries"
        | MemberKind.Host -> "a member the host program supplies"

    // The format's spellings, tested a character at a time as its own library does (a pattern ending in
    // `$` would also admit a final newline).
    let private isLower (c: char) = c >= 'a' && c <= 'z'
    let private isUpper (c: char) = c >= 'A' && c <= 'Z'
    let private isDigit (c: char) = c >= '0' && c <= '9'

    /// An argument name: a lower-case letter, then letters and digits.
    let private isArgumentName (s: string) =
        s.Length > 0
        && isLower s.[0]
        && s |> Seq.forall (fun c -> isLower c || isUpper c || isDigit c)

    /// A refusal (condition) name: an upper-case letter, then letters and digits.
    let private isRefusalName (s: string) =
        s.Length > 0
        && isUpper s.[0]
        && s |> Seq.forall (fun c -> isLower c || isUpper c || isDigit c)

    /// An id: a lower-case letter, then lower-case letters, digits, `.`, `-` and `_`.
    let private isId (s: string) =
        s.Length > 0
        && isLower s.[0]
        && s
           |> Seq.forall (fun c -> isLower c || isDigit c || c = '.' || c = '-' || c = '_')

    /// The specification's own refusal names (METHOD_CARD.md §12.2), which no card declares.
    let private reservedRefusals =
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

    /// Why a refusal name cannot be written on a card, if it cannot.
    let private refusalNameFault (name: string) : string option =
        if not (isRefusalName name) then
            Some(
                sprintf
                    "the refusal `%s` is not spelled as a refusal is: an upper-case letter, then letters and digits"
                    name
            )
        elif reservedRefusals.Contains name then
            Some(
                sprintf "the refusal `%s` is one of the specification's own refusal names, which no card declares" name
            )
        else
            None

    let private repeated (names: string list) =
        names
        |> List.countBy Operators.id
        |> List.filter (fun (_, n) -> n > 1)
        |> List.map fst

    /// The segments an id is derived under: the path without a leading `Fuaran.`; none when a segment is empty.
    let private pathSegments (path: string) =
        let segments =
            match path.Split '.' |> Array.toList with
            | "Fuaran" :: rest -> rest
            | all -> all

        if segments.IsEmpty || segments |> List.exists String.IsNullOrWhiteSpace then
            None
        else
            Some segments

    /// What a declaration states that no card can be written from: a part left empty, an operation that is
    /// not `<Group>.<member>`, a member declared twice, a default a required argument has or of the wrong
    /// type or range, bounds not finite or not ordered, a role declared twice or admitting a level twice, a
    /// carried member with nothing named to carry it.
    let private declarationFaults (d: Declaration) : string list =
        [ if String.IsNullOrWhiteSpace d.Package then
              yield "the declaration names no package"

          if (pathSegments d.Path).IsNone then
              yield sprintf "the path `%s` names no segment to derive an id under" d.Path

          if String.IsNullOrWhiteSpace d.Operation then
              yield "the declaration names no operation"
          elif
              not (d.Operation.Contains '.')
              || d.Operation.Split '.' |> Array.exists String.IsNullOrWhiteSpace
          then
              yield
                  sprintf
                      "the operation `%s` is not `<Group>.<member>`: it names no group, or no member, or leaves a segment empty"
                      d.Operation

          match d.Shape with
          | JObj []
          | JArr []
          | JStr "" -> yield "the declaration states no wire shape"
          | shape ->
              match Canonical.tryWrite (Rendering.ofProfile EncodingProfile.V2) shape with
              | Ok _ -> ()
              | Error reason -> yield sprintf "the wire shape cannot be written canonically: %s" reason

          for name in repeated (d.Members |> List.map _.Name) do
              yield sprintf "the member `%s` is declared more than once" name

          for m in d.Members do
              if String.IsNullOrWhiteSpace m.Wire then
                  yield sprintf "the member `%s` states no wire type" m.Name

              match m.Kind with
              | MemberKind.Parameter pt ->
                  if not (isArgumentName m.Name) || m.Name = "roles" then
                      yield
                          sprintf
                              "`%s` is not spelled as an argument is: a lower-case letter, then letters and digits, and not `roles`"
                              m.Name

                  match pt with
                  | ParameterType.Number(lo, hi) ->
                      if [ lo; hi ] |> List.choose Operators.id |> List.exists (finite >> not) then
                          yield sprintf "`%s`'s bounds %s are not finite" m.Name (range lo hi)
                      elif lo.IsSome && hi.IsSome && lo.Value > hi.Value then
                          yield sprintf "`%s`'s bounds %s are not ordered" m.Name (range lo hi)
                  | ParameterType.Integer(Some lo, Some hi) when lo > hi ->
                      yield sprintf "`%s`'s bounds %s are not ordered" m.Name (range (Some(float lo)) (Some(float hi)))
                  | ParameterType.String admissible ->
                      if admissible |> List.exists String.IsNullOrEmpty then
                          yield sprintf "`%s` admits an empty name" m.Name

                      for name in repeated admissible do
                          yield sprintf "`%s` admits `%s` more than once" m.Name name
                  | _ -> ()

                  match m.Default with
                  | None -> ()
                  | Some _ when m.Required ->
                      yield sprintf "`%s` is required and has a default; a required argument has none" m.Name
                  | Some value ->
                      let fits =
                          match pt, value with
                          | ParameterType.Number(lo, hi), DefaultValue.Number v ->
                              finite v
                              && lo |> Option.forall (fun b -> v >= b)
                              && hi |> Option.forall (fun b -> v <= b)
                          | ParameterType.Integer(lo, hi), DefaultValue.Integer v ->
                              lo |> Option.forall (fun b -> v >= b) && hi |> Option.forall (fun b -> v <= b)
                          | ParameterType.Boolean, DefaultValue.Boolean _ -> true
                          | ParameterType.String admissible, DefaultValue.String s ->
                              s <> "" && (admissible.IsEmpty || List.contains s admissible)
                          | _ -> false

                      if not fits then
                          yield sprintf "the default of `%s` is not %s inside its range" m.Name (kindName m.Kind)
              | kind ->
                  if m.Default.IsSome then
                      yield sprintf "`%s` is %s and takes no default" m.Name (kindName kind)

                  match kind with
                  | MemberKind.Role(_, _, levels) ->
                      for level in repeated (levels |> List.map (fun l -> (string l).ToLowerInvariant())) do
                          yield sprintf "`%s` admits the level `%s` more than once" m.Name level
                  | _ -> ()

          for role in
              repeated (
                  d.Members
                  |> List.choose (fun m ->
                      match m.Kind with
                      | MemberKind.Role(r, _, _) -> Some(roleName r)
                      | _ -> None)
              ) do
              yield sprintf "the role `%s` is declared more than once" role

          if
              String.IsNullOrWhiteSpace d.Document
              && d.Members |> List.exists (fun m -> m.Kind = MemberKind.Carried)
          then
              yield "the declaration has carried members and names no document that carries them"

          for name in repeated d.Refusals do
              yield sprintf "the refusal `%s` is declared more than once" name ]

    /// What the card claims that its declaration does not state: an argument named out of the declared
    /// members' order, or not declared, or left out; a member said to come from elsewhere than the
    /// declaration says; bounds other than the declared ones.
    let private textFaults (d: Declaration) (authored: Authored) : string list =
        [ if authored.Operation <> d.Operation then
              yield sprintf "the card describes `%s` where the declaration declares `%s`" authored.Operation d.Operation

          let declared = d.Members |> List.map _.Name
          let named = authored.Arguments |> List.map _.Name

          if named <> declared then
              yield
                  sprintf
                      "the card names the members [%s] where the declaration declares [%s]"
                      (String.concat "; " named)
                      (String.concat "; " declared)
          else
              for m, a in List.zip d.Members authored.Arguments do
                  match m.Kind, a.Supply with
                  | MemberKind.Host, Supply.Host -> ()
                  | MemberKind.Host, _ ->
                      yield
                          sprintf
                              "the declaration says the host program supplies `%s`, and the card says the call carries it"
                              m.Name
                  | kind, Supply.Host ->
                      yield
                          sprintf
                              "the card says the host program supplies `%s`, which the declaration declares %s"
                              m.Name
                              (kindName kind)
                  | _, Supply.Call -> ()
                  | MemberKind.Parameter(ParameterType.Number(lo, hi)), Supply.Bounded(blo, bhi) when
                      blo = lo && bhi = hi
                      ->
                      ()
                  | MemberKind.Parameter(ParameterType.Integer(lo, hi)), Supply.Bounded(blo, bhi) when
                      blo = Option.map float lo && bhi = Option.map float hi
                      ->
                      ()
                  | MemberKind.Parameter(ParameterType.Number(lo, hi)), Supply.Bounded(blo, bhi) ->
                      yield
                          sprintf
                              "the card bounds `%s` to %s where the declaration bounds it to %s"
                              m.Name
                              (range blo bhi)
                              (range lo hi)
                  | MemberKind.Parameter(ParameterType.Integer(lo, hi)), Supply.Bounded(blo, bhi) ->
                      yield
                          sprintf
                              "the card bounds `%s` to %s where the declaration bounds it to %s"
                              m.Name
                              (range blo bhi)
                              (range (Option.map float lo) (Option.map float hi))
                  | kind, Supply.Bounded _ -> yield sprintf "`%s` is %s and takes no bounds" m.Name (kindName kind) ]

    /// Every reason the card cannot be derived from the declaration, `prior` (the faults of reading the
    /// card's arguments against the method, and the spelling of its refusals) after the declaration's own:
    /// refusals the method does not answer; a member whose meaning is blank; a seed that is not a required
    /// integer argument of a Pinned method; an id that is not spelled as one; a tool name too long.
    let private faults (d: Declaration) (authored: Authored) (prior: string list) : string list =
        let refusalFaults =
            [ for r in authored.Refusals do
                  if not (List.contains r.Name d.Refusals) then
                      yield
                          sprintf
                              "the refusal `%s` is not one the kernel answers (%s)"
                              r.Name
                              (if d.Refusals.IsEmpty then
                                   "it answers no refusal"
                               else
                                   String.concat ", " d.Refusals)

                  if r.Check.IsSome then
                      yield sprintf "the refusal `%s` carries a check, which an evaluator's refusal never does" r.Name ]

        let meaningFaults =
            [ for m in d.Members do
                  match authored.Arguments |> List.tryFind (fun a -> a.Name = m.Name) with
                  | Some a when String.IsNullOrWhiteSpace a.Meaning ->
                      yield sprintf "the meaning of `%s` is blank; the card writes every member's meaning" m.Name
                  | _ -> () ]

        let seedFaults =
            [ if authored.Seed <> d.Seed then
                  yield
                      sprintf
                          "the card names the seed %s where the declaration names %s"
                          (defaultArg authored.Seed "none")
                          (defaultArg d.Seed "none")

              match d.Seed with
              | None -> ()
              | Some seed ->
                  match
                      d.Members
                      |> List.tryFind (fun m ->
                          m.Name = seed
                          && (match m.Kind with
                              | MemberKind.Parameter(ParameterType.Integer _) -> true
                              | _ -> false))
                  with
                  | None -> yield sprintf "the seed `%s` is not an integer argument of the call" seed
                  | Some m when not m.Required ->
                      yield sprintf "the seed `%s` is optional; a seed is a required argument" seed
                  | Some _ -> ()

                  if d.Exactness <> Exactness.Pinned then
                      yield "a seeded card is bound to a Pinned kernel" ]

        let nameFaults =
            match pathSegments d.Path with
            | None -> []
            | Some _ ->
                let id = id d.Path d.Operation
                let tool = toolName id

                [ if not (isId id) then
                      yield
                          sprintf
                              "the id `%s` is not spelled as an id is: a lower-case letter, then lower-case letters, digits, `.`, `-` and `_`"
                              id

                  if tool.Length > 64 then
                      yield sprintf "the tool name `%s` is longer than 64 characters" tool ]

        declarationFaults d
        @ prior
        @ refusalFaults
        @ meaningFaults
        @ seedFaults
        @ nameFaults

    /// The card of a declaration every fault of which has been ruled out: identity, exactness and signature
    /// from the declaration, the rest from the author's text, and one line of the card's assumptions for
    /// each member the host program supplies or the document carries, which the author does not write.
    let private assemble (d: Declaration) (authored: Authored) : MethodCard =
        let meaning (m: Member) =
            (authored.Arguments |> List.find (fun a -> a.Name = m.Name)).Meaning

        let id = id d.Path d.Operation

        let lines =
            d.Members
            |> List.choose (fun m ->
                match m.Kind with
                | MemberKind.Host -> Some(sprintf "the host program supplies `%s`: %s" m.Name (meaning m))
                | MemberKind.Carried ->
                    Some(
                        sprintf
                            "%s carries `%s` (%s%s): %s"
                            d.Document
                            m.Name
                            m.Wire
                            (if m.Required then "" else ", optional")
                            (meaning m)
                    )
                | MemberKind.Parameter _
                | MemberKind.Role _ -> None)

        { Identity =
            { Id = id
              Version = authored.Version
              DefinitionHash = definitionHash (definition d)
              Binding = Binding.Kernel
              Package = d.Package
              Determinism =
                match d.Seed, d.Exactness with
                | Some _, _ -> Determinism.SeededReplayable
                | None, Exactness.Pinned -> Determinism.Pinned
                | None, Exactness.HostRounded -> Determinism.HostRounded
              Exactness = Some d.Exactness }
          Meaning =
            { authored.Meaning with
                Assumes = authored.Meaning.Assumes @ lines }
          Applicability = authored.Applicability
          Signature =
            { ToolName = toolName id
              Parameters =
                d.Members
                |> List.choose (fun m ->
                    match m.Kind with
                    | MemberKind.Parameter pt ->
                        Some
                            { Name = m.Name
                              Meaning = meaning m
                              Type = pt
                              Required = m.Required
                              Default = m.Default }
                    | _ -> None)
              Roles =
                d.Members
                |> List.choose (fun m ->
                    match m.Kind with
                    | MemberKind.Role(role, many, levels) ->
                        Some
                            { Role = role
                              Meaning = meaning m
                              Required = m.Required
                              Many = many
                              Levels = levels }
                    | _ -> None)
              Seed = d.Seed
              Refusals = authored.Refusals }
          Outputs = authored.Outputs
          Interpretation = authored.Interpretation
          Presentation = authored.Presentation
          Examples = authored.Examples |> List.map _.Example }

    /// The card an author's text describes, its identity, exactness and signature derived from the
    /// kernel; or every reason it cannot be. The compiled operation is read into a declaration (its
    /// parameters its members, its result type its shape) and the card is derived from that, as a declared
    /// method's is. A refusal the text describes that no card can name (misspelled, or the specification's
    /// own) is refused.
    let card (kernel: Kernel) (authored: Authored) : Result<MethodCard, string list> =
        match kernel.Operations |> List.tryFind (fun (o, _) -> o = authored.Operation) with
        | None -> Error [ sprintf "%s publishes no operation `%s`" kernel.Package authored.Operation ]
        | Some(_, exactness) ->
            match resolve kernel authored.Operation with
            | Error e -> Error [ e ]
            | Ok m ->
                let parameters, returns = shape m
                let kernelNames = parameters |> List.map fst
                let authoredNames = authored.Arguments |> List.map _.Name

                let argumentFaults =
                    if kernelNames <> authoredNames then
                        [ sprintf
                              "the card names the arguments [%s] where the kernel takes [%s]"
                              (String.concat "; " authoredNames)
                              (String.concat "; " kernelNames) ]
                    else
                        []

                let read =
                    if not argumentFaults.IsEmpty then
                        []
                    else
                        List.zip parameters authored.Arguments
                        |> List.map (fun ((name, t), a) ->
                            (match a.Supply with
                             | Supply.Host -> Ok MemberKind.Host
                             | Supply.Call -> parameterType name t None |> Result.map MemberKind.Parameter
                             | Supply.Bounded(lo, hi) ->
                                 parameterType name t (Some(lo, hi)) |> Result.map MemberKind.Parameter)
                            |> Result.map (fun kind ->
                                { Name = name
                                  Wire = typeName t
                                  Kind = kind
                                  Required = true
                                  Default = None }))

                let typeFaults =
                    read
                    |> List.choose (function
                        | Error e -> Some e
                        | Ok _ -> None)

                let declaration =
                    { Package = kernel.Package
                      Path = kernel.Package
                      Operation = authored.Operation
                      Exactness = exactness
                      Members =
                        read
                        |> List.choose (function
                            | Ok m -> Some m
                            | Error _ -> None)
                      Refusals = refusalNames returns
                      Seed = authored.Seed
                      Document = ""
                      Shape = JStr(typeName returns) }

                let spelling =
                    authored.Refusals
                    |> List.map _.Name
                    |> List.distinct
                    |> List.choose refusalNameFault

                match faults declaration authored (argumentFaults @ typeFaults @ spelling) with
                | [] -> Ok(assemble declaration authored)
                | all -> Error all

    /// The card an author's text describes for a method declared as data, its identity, exactness,
    /// signature and definition hash derived from the declaration; or every reason it cannot be. The text
    /// names every declared member, in the declared order, each `Author.declared` (or `Author.host` for a
    /// member the host program supplies); it may describe any of the declared refusals and no other, and
    /// names the declared seed. A declared refusal no card could name (misspelled, or the specification's
    /// own) is refused whether or not the text describes it.
    let declared (declaration: Declaration) (authored: Authored) : Result<MethodCard, string list> =
        let spelling =
            declaration.Refusals
            |> List.distinct
            |> List.choose refusalNameFault
            |> List.map (fun fault -> "the declaration declares a refusal no card can name: " + fault)

        match faults declaration authored (spelling @ textFaults declaration authored) with
        | [] -> Ok(assemble declaration authored)
        | all -> Error all
