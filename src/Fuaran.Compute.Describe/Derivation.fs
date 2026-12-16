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

/// The derivation of a card's identity, exactness and signature from its kernel (D1000001.1). A card
/// cannot claim an exactness its kernel's table does not state, an argument its kernel does not take,
/// or a refusal its kernel's error type cannot answer: each is refused with a reason.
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

    /// The definition a kernel card's hash names: the package, the operation, its exactness class, its
    /// parameters by name and type, and its result type, as a canonical document. Anything in it that
    /// moves moves the hash.
    let internal definition (package: string) (operation: string) (exactness: Exactness) (m: MemberInfo) : JVal =
        let parameters, returns = shape m

        JObj
            [ "package", JStr package
              "operation", JStr operation
              "exactness", JStr(exactnessName exactness)
              "parameters",
              JArr(
                  parameters
                  |> List.map (fun (n, t) -> JObj [ "name", JStr n; "type", JStr(typeName t) ])
              )
              "returns", JStr(typeName returns) ]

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

    /// The card an author's text describes, its identity, exactness and signature derived from the
    /// kernel; or every reason it cannot be.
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

                let typed =
                    if not argumentFaults.IsEmpty then
                        []
                    else
                        List.zip parameters authored.Arguments
                        |> List.choose (fun ((name, t), a) ->
                            match a.Supply with
                            | Supply.Host -> None
                            | Supply.Call -> Some(a, parameterType name t None)
                            | Supply.Bounded(lo, hi) -> Some(a, parameterType name t (Some(lo, hi))))

                let typeFaults =
                    typed
                    |> List.choose (fun (_, r) ->
                        match r with
                        | Error e -> Some e
                        | Ok _ -> None)

                let callParameters =
                    typed
                    |> List.choose (fun (a, r) ->
                        match r with
                        | Ok pt ->
                            Some
                                { Name = a.Name
                                  Meaning = a.Meaning
                                  Type = pt
                                  Required = true
                                  Default = None }
                        | Error _ -> None)

                let admitted = refusalNames returns

                let refusalFaults =
                    [ for r in authored.Refusals do
                          if not (List.contains r.Name admitted) then
                              yield
                                  sprintf
                                      "the refusal `%s` is not one the kernel answers (%s)"
                                      r.Name
                                      (if admitted.IsEmpty then
                                           "it answers no refusal"
                                       else
                                           String.concat ", " admitted)

                          if r.Check.IsSome then
                              yield
                                  sprintf
                                      "the refusal `%s` carries a check, which an evaluator's refusal never does"
                                      r.Name ]

                let seedFaults, determinism =
                    match authored.Seed with
                    | None ->
                        [],
                        (match exactness with
                         | Exactness.Pinned -> Determinism.Pinned
                         | Exactness.HostRounded -> Determinism.HostRounded)
                    | Some seed ->
                        let isInteger =
                            callParameters
                            |> List.exists (fun p ->
                                p.Name = seed
                                && (match p.Type with
                                    | ParameterType.Integer _ -> true
                                    | _ -> false))

                        [ if not isInteger then
                              yield sprintf "the seed `%s` is not an integer argument of the call" seed
                          if exactness <> Exactness.Pinned then
                              yield "a seeded card is bound to a Pinned kernel" ],
                        Determinism.SeededReplayable

                let id = id kernel.Package authored.Operation
                let tool = toolName id

                let nameFaults =
                    if tool.Length > 64 then
                        [ sprintf "the tool name `%s` is longer than 64 characters" tool ]
                    else
                        []

                match argumentFaults @ typeFaults @ refusalFaults @ seedFaults @ nameFaults with
                | [] ->
                    let hosted =
                        authored.Arguments
                        |> List.filter (fun a -> a.Supply = Supply.Host)
                        |> List.map (fun a -> sprintf "the host program supplies `%s`: %s" a.Name a.Meaning)

                    Ok
                        { Identity =
                            { Id = id
                              Version = authored.Version
                              DefinitionHash = definitionHash (definition kernel.Package authored.Operation exactness m)
                              Binding = Binding.Kernel
                              Package = kernel.Package
                              Determinism = determinism
                              Exactness = Some exactness }
                          Meaning =
                            { authored.Meaning with
                                Assumes = authored.Meaning.Assumes @ hosted }
                          Applicability = authored.Applicability
                          Signature =
                            { ToolName = tool
                              Parameters = callParameters
                              Roles = []
                              Seed = authored.Seed
                              Refusals = authored.Refusals }
                          Outputs = authored.Outputs
                          Interpretation = authored.Interpretation
                          Presentation = authored.Presentation
                          Examples = authored.Examples |> List.map _.Example }
                | faults -> Error faults
