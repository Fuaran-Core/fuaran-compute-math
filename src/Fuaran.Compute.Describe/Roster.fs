namespace Fuaran.Compute.Describe

/// A breach of the roster law: every published operation has exactly one card, and every card names a
/// published operation.
[<RequireQualifiedAccess>]
type RosterFinding =
    /// A published operation with no card.
    | Uncarded of package: string * operation: string
    /// A card naming an operation its package does not publish.
    | Unpublished of package: string * operation: string
    /// An operation with more than one card.
    | Repeated of package: string * operation: string
    /// A card whose identity, exactness or signature cannot be derived from its kernel, with the reasons.
    | Underived of package: string * operation: string * reasons: string list
    /// Two cards that derive one id.
    | SharedId of id: string

/// The methods a package publishes, each described by exactly one card (D1000012.1).
[<RequireQualifiedAccess>]
type Published =
    /// A compiled package's methods: its kernel, the exactness table and the assembly it is read from.
    | Compiled of Kernel
    /// Methods declared as data, published by the package named; each declaration names that package.
    | Declared of package: string * methods: Declaration list

/// The roster law over a set of packages, each its methods and the cards written for them (D1000001.1,
/// D1000012.1).
[<RequireQualifiedAccess>]
module Roster =

    let private package (methods: Published) =
        match methods with
        | Published.Compiled kernel -> kernel.Package
        | Published.Declared(package, _) -> package

    let private operations (methods: Published) =
        match methods with
        | Published.Compiled kernel -> kernel.Operations |> List.map fst
        | Published.Declared(_, declarations) -> declarations |> List.map _.Operation

    /// The card of a published operation: derived from its kernel, or from its one declaration.
    let private card (methods: Published) (authored: Authored) =
        match methods with
        | Published.Compiled kernel -> Derive.card kernel authored
        | Published.Declared(package, declarations) ->
            match declarations |> List.filter (fun d -> d.Operation = authored.Operation) with
            | [ d ] when d.Package = package -> Derive.declared d authored
            | [ d ] -> Error [ sprintf "`%s` is declared under the package `%s`" d.Operation d.Package ]
            | all -> Error [ sprintf "`%s` is declared %d times" authored.Operation all.Length ]

    let private derived (sets: (Published * Authored list) list) =
        [ for set, (methods, authored) in List.indexed sets do
              let package = package methods
              let published = operations methods
              let carded = authored |> List.map _.Operation

              for op in List.distinct published do
                  match carded |> List.filter ((=) op) |> List.length with
                  | 0 -> yield Error(RosterFinding.Uncarded(package, op))
                  | 1 -> ()
                  | _ -> yield Error(RosterFinding.Repeated(package, op))

              for a in authored do
                  if not (List.contains a.Operation published) then
                      yield Error(RosterFinding.Unpublished(package, a.Operation))
                  else
                      match card methods a with
                      | Ok card -> yield Ok((set, a.Operation), card)
                      | Error reasons -> yield Error(RosterFinding.Underived(package, a.Operation, reasons)) ]

    let private compiled (sets: (Kernel * Authored list) list) =
        sets |> List.map (fun (kernel, authored) -> Published.Compiled kernel, authored)

    /// Every breach of the law over compiled and declared methods alike, in package order: uncarded and
    /// repeated operations in table (or declaration) order, then unpublished and underivable cards in card
    /// order, then ids two operations derive alike, across every set (a repeated card is reported once,
    /// as repeated; two sets of one package are two sets).
    let findingsOf (sets: (Published * Authored list) list) : RosterFinding list =
        let results = derived sets

        let cards =
            results
            |> List.choose (function
                | Ok c -> Some c
                | Error _ -> None)

        let shared =
            cards
            |> List.distinctBy fst
            |> List.countBy (snd >> _.Identity.Id)
            |> List.filter (fun (_, n) -> n > 1)
            |> List.map (fst >> RosterFinding.SharedId)

        (results
         |> List.choose (function
             | Error f -> Some f
             | Ok _ -> None))
        @ shared

    /// The cards of the set, one per published operation in the order each package's table (or
    /// declaration list) gives them; or every breach of the law.
    let deriveOf (sets: (Published * Authored list) list) : Result<MethodCard list, RosterFinding list> =
        match findingsOf sets with
        | [] ->
            Ok
                [ for methods, authored in sets do
                      for op in List.distinct (operations methods) do
                          let a = authored |> List.find (fun a -> a.Operation = op)

                          match card methods a with
                          | Ok card -> yield card
                          | Error _ -> () ]
        | breaches -> Error breaches

    /// Every breach of the law over compiled packages (`findingsOf`, each set its kernel).
    let findings (sets: (Kernel * Authored list) list) : RosterFinding list = findingsOf (compiled sets)

    /// The cards of a set of compiled packages, or every breach of the law (`deriveOf`, each set its kernel).
    let derive (sets: (Kernel * Authored list) list) : Result<MethodCard list, RosterFinding list> =
        deriveOf (compiled sets)

    /// One line per finding, for a message.
    let describe (finding: RosterFinding) : string =
        match finding with
        | RosterFinding.Uncarded(p, op) -> sprintf "%s publishes `%s` and no card describes it" p op
        | RosterFinding.Unpublished(p, op) -> sprintf "a card names `%s`, which %s does not publish" op p
        | RosterFinding.Repeated(p, op) -> sprintf "%s's `%s` has more than one card" p op
        | RosterFinding.Underived(p, op, reasons) ->
            sprintf "%s's `%s` card cannot be derived: %s" p op (String.concat "; " reasons)
        | RosterFinding.SharedId id -> sprintf "two cards derive the id `%s`" id
