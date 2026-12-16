namespace Fuaran.Compute.Describe

open Fuaran.Core

// The method card record: the published format's eight parts (the method card specification,
// `METHOD_CARD.md`, family `method-card/v1`), as F# values. This repository takes no package reference on
// the format's own library: the record is written here and met as data, by the suite validating every
// card against a pinned copy of the published schemas (D1000001.1). A repository that ships cards of its
// own reads this record rather than writing a second one.

/// What a card's definition hash names (§3.2).
[<RequireQualifiedAccess>]
type Binding =
    /// A pinned kernel: the definition hash is the kernel's definition, as its registry states it.
    | Kernel
    /// A registered routine: id, version and definition hash are the registration's own.
    | Routine

/// How reproducible a call's result is (§3.3). Never more than the bound kernel's exactness.
[<RequireQualifiedAccess>]
type Determinism =
    | Pinned
    | SeededReplayable
    | HostRounded

/// A kernel's exactness class, as its registry states it (§3.3).
[<RequireQualifiedAccess>]
type Exactness =
    | Pinned
    | HostRounded

/// A data role a call binds columns to (§6.3): a closed set.
[<RequireQualifiedAccess>]
type Role =
    | Features
    | Weight
    | Group
    | Id
    | Wave

/// A measurement level a role admits (§6.3).
[<RequireQualifiedAccess>]
type Level =
    | Numeric
    | Ordinal
    | Nominal
    | Binary

/// A precondition's check against the data profile (§5.2): a closed set.
[<RequireQualifiedAccess>]
type Check =
    | MinRows of rows: int
    | MinRowsPer of parameter: string * factor: int
    | MinColumns of role: Role * columns: int
    | MaxMissingPercent of role: Role * percent: int

/// A named condition (§5.1): what a refusal carries, the condition in one line, and what to repair.
type Condition =
    { Name: string
      Statement: string
      Remedy: string
      Check: Check option }

/// Another method, and when to prefer it (§5.3).
type Alternative = { Method: string; PreferWhen: string }

/// Whether the data decide that the method applies, or a person decides on the evidence of an
/// exploration (§5.4): the argument the person chooses, the exploration named as an identifier, and the
/// condition a call without that choice is refused under.
[<RequireQualifiedAccess>]
type Choice =
    | Mechanical
    | Judgement of parameter: string * evidence: string * condition: Condition

/// An argument's type and range (§6.2): a closed set.
[<RequireQualifiedAccess>]
type ParameterType =
    | Integer of minimum: int option * maximum: int option
    | Number of minimum: float option * maximum: float option
    | Boolean
    | String of admissible: string list

/// An argument's default, of its type (§6.2).
[<RequireQualifiedAccess>]
type DefaultValue =
    | Integer of int
    | Number of float
    | Boolean of bool
    | String of string

/// One argument of the call (§6.2).
type Parameter =
    { Name: string
      Meaning: string
      Type: ParameterType
      Required: bool
      Default: DefaultValue option }

/// How a call binds columns of the data to a role (§6.3).
type RoleSpec =
    { Role: Role
      Meaning: string
      Required: bool
      Many: bool
      Levels: Level list }

/// Part 1 (§3).
type Identity =
    { Id: string
      Version: string
      DefinitionHash: string
      Binding: Binding
      Package: string
      Determinism: Determinism
      Exactness: Exactness option }

/// Part 2 (§4).
type Meaning =
    { Summary: string
      Answers: string
      Assumes: string list }

/// Part 3 (§5).
type Applicability =
    { Preconditions: Condition list
      DoesNotApply: string list
      Alternatives: Alternative list
      Choice: Choice }

/// Part 4 (§6).
type Signature =
    { ToolName: string
      Parameters: Parameter list
      Roles: RoleSpec list
      Seed: string option
      Refusals: Condition list }

/// A result table's column (§7.1).
type OutputColumn = { Name: string; Meaning: string }

/// A result table (§7.1).
type ResultTable =
    { Name: string
      Meaning: string
      Columns: OutputColumn list }

/// A diagnostic's reading band (§7.2): a value at or above `AtLeast` (and below the band before) reads so.
type Band =
    { AtLeast: float
      Reads: string
      Healthy: bool }

/// A diagnostic and its healthy range (§7.2).
type Diagnostic =
    { Name: string
      Meaning: string
      Healthy: string
      Bands: Band list }

/// Part 5 (§7).
type Outputs =
    { Tables: ResultTable list
      Diagnostics: Diagnostic list
      Warnings: string list }

/// Part 6 (§8).
type Interpretation =
    { Rules: string list
      Say: string list
      NeverSay: string list }

/// Part 7 (§9).
type Presentation =
    { Blocks: string list
      BaseCard: string option }

/// A worked call and how its result is read (§10). `Call` is the call as the tool receives it.
type Example =
    { Title: string
      Call: JVal
      Result: string
      Explanation: string }

/// A method card: the eight parts of the published format, in its order (§1).
type MethodCard =
    { Identity: Identity
      Meaning: Meaning
      Applicability: Applicability
      Signature: Signature
      Outputs: Outputs
      Interpretation: Interpretation
      Presentation: Presentation
      Examples: Example list }
