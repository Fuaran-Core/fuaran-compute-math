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

/// The roster law over a set of packages, each its kernel and the cards written for it (D1000001.1).
[<RequireQualifiedAccess>]
module Roster =

    let private derived (sets: (Kernel * Authored list) list) =
        [ for kernel, authored in sets do
              let published = kernel.Operations |> List.map fst |> Set.ofList
              let carded = authored |> List.map _.Operation

              for op in kernel.Operations |> List.map fst do
                  match carded |> List.filter ((=) op) |> List.length with
                  | 0 -> yield Error(RosterFinding.Uncarded(kernel.Package, op))
                  | 1 -> ()
                  | _ -> yield Error(RosterFinding.Repeated(kernel.Package, op))

              for a in authored do
                  if not (published.Contains a.Operation) then
                      yield Error(RosterFinding.Unpublished(kernel.Package, a.Operation))
                  else
                      match Derive.card kernel a with
                      | Ok card -> yield Ok((kernel.Package, a.Operation), card)
                      | Error reasons -> yield Error(RosterFinding.Underived(kernel.Package, a.Operation, reasons)) ]

    /// Every breach of the law, in package order: uncarded and repeated operations in table order, then
    /// unpublished and underivable cards in card order, then ids two operations derive alike (a repeated
    /// card is reported once, as repeated).
    let findings (sets: (Kernel * Authored list) list) : RosterFinding list =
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

    /// The cards of the set, one per published operation in the order each package's table lists them; or
    /// every breach of the law.
    let derive (sets: (Kernel * Authored list) list) : Result<MethodCard list, RosterFinding list> =
        match findings sets with
        | [] ->
            Ok
                [ for kernel, authored in sets do
                      for op, _ in kernel.Operations do
                          let a = authored |> List.find (fun a -> a.Operation = op)

                          match Derive.card kernel a with
                          | Ok card -> yield card
                          | Error _ -> () ]
        | breaches -> Error breaches

    /// One line per finding, for a message.
    let describe (finding: RosterFinding) : string =
        match finding with
        | RosterFinding.Uncarded(p, op) -> sprintf "%s publishes `%s` and no card describes it" p op
        | RosterFinding.Unpublished(p, op) -> sprintf "a card names `%s`, which %s does not publish" op p
        | RosterFinding.Repeated(p, op) -> sprintf "%s's `%s` has more than one card" p op
        | RosterFinding.Underived(p, op, reasons) ->
            sprintf "%s's `%s` card cannot be derived: %s" p op (String.concat "; " reasons)
        | RosterFinding.SharedId id -> sprintf "two cards derive the id `%s`" id
