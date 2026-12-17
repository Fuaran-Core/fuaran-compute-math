namespace Fuaran.Compute.Describe

open Fuaran.Core

/// Helpers for writing a card's hand-written part (`Authored`). A card starts from `card` and is completed
/// with a record update; every part the helpers leave empty is a part the author chose not to write.
module Author =

    /// A card for `operation` (`<Module>.<function>`, as its package's table spells it) at version
    /// `1.0.0`, with its summary and its question, a mechanical choice and every other part empty.
    let card (operation: string) (summary: string) (answers: string) : Authored =
        { Operation = operation
          Version = "1.0.0"
          Meaning =
            { Summary = summary
              Answers = answers
              Assumes = [] }
          Applicability =
            { Preconditions = []
              DoesNotApply = []
              Alternatives = []
              Choice = Choice.Mechanical }
          Arguments = []
          Seed = None
          Refusals = []
          Outputs =
            { Tables = []
              Diagnostics = []
              Warnings = [] }
          Interpretation = { Rules = []; Say = []; NeverSay = [] }
          Presentation = { Blocks = []; BaseCard = None }
          Examples = [] }

    /// An argument the call carries, its type derived from the kernel.
    let call (name: string) (meaning: string) : Argument =
        { Name = name
          Meaning = meaning
          Supply = Supply.Call }

    /// An argument the call carries within inclusive bounds.
    let bounded (name: string) (meaning: string) (minimum: float option) (maximum: float option) : Argument =
        { Name = name
          Meaning = meaning
          Supply = Supply.Bounded(minimum, maximum) }

    /// A member of a method declared as data (`Derive.declared`): whether it is a parameter, a role, a
    /// carried member or the host's, and its type, range and default, are the declaration's; the text gives
    /// what it means.
    let declared (name: string) (meaning: string) : Argument =
        { Name = name
          Meaning = meaning
          Supply = Supply.Call }

    /// An argument the host program supplies, described as a noun phrase.
    let host (name: string) (meaning: string) : Argument =
        { Name = name
          Meaning = meaning
          Supply = Supply.Host }

    /// A refusal the evaluator answers, named for a case of the kernel's error type.
    let refusal (name: string) (statement: string) (remedy: string) : Condition =
        { Name = name
          Statement = statement
          Remedy = remedy
          Check = None }

    /// Another method, and when to prefer it.
    let instead (method: string) (preferWhen: string) : Alternative =
        { Method = method
          PreferWhen = preferWhen }

    /// One result table named `result`, with its columns.
    let result (meaning: string) (columns: (string * string) list) : Outputs =
        { Tables =
            [ { Name = "result"
                Meaning = meaning
                Columns = columns |> List.map (fun (n, m) -> { Name = n; Meaning = m }) } ]
          Diagnostics = []
          Warnings = [] }

    /// The interpretation: reading rules, what may be said and what must not be claimed.
    let reading (rules: string list) (say: string list) (neverSay: string list) : Interpretation =
        { Rules = rules
          Say = say
          NeverSay = neverSay }

    /// The default presentation blocks.
    let shown (blocks: string list) : Presentation = { Blocks = blocks; BaseCard = None }

    /// A worked example drawn from the law vector `vector`: the call's arguments as numbers, and the
    /// answer as the shortest decimal that reads back to its double.
    let worked
        (vector: string)
        (title: string)
        (call: (string * float) list)
        (result: float)
        (explanation: string)
        : Worked =
        { Vector = vector
          Example =
            { Title = title
              Call = JObj(call |> List.map (fun (k, v) -> k, JFloat v))
              Result = result.ToString("R", System.Globalization.CultureInfo.InvariantCulture)
              Explanation = explanation } }
