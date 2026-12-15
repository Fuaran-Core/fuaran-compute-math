module Fuaran.Compute.Tests.GateReadsCensusTests

// WHAT THIS REPOSITORY'S GATE READS — `gate-reads.json`, checked rather than trusted.
//
// Phase 892: retires the placeholder `**` wildcard in `gate-reads.json`. A tool that lands changes
// may stand on an earlier green run of `verify.ps1` across later commits only when none of them
// touched a file the test suite or gate scripts open. `reads` names the non-default files the gate
// opens beyond the .NET code-shaped default (sources, tests, proofs, build and project files, the
// gate entry scripts), and `notRead` waives, with a reason, any candidate path a static census
// over-reports that a human has confirmed is not opened.
//
// Static census (following Fuaran.Core.Tests/GateReadsCensusTests.fs):
//   * A test file reaches the repository only through a root locator (`repoRoot`, `projectDir`,
//     `Snapshots.repoFile`, `OwnedConformance.root`, the walk to `Fuaran.Core.Compute.slnx`, or a
//     directory walk over `d.FullName` / `dir.FullName`). In every file naming one, every quoted
//     string matching a candidate file name or repo-relative path, and every `Path.Combine` prefix
//     anchored at a locator, counts as a read.
//   * `verify.ps1` and `run.ps1` are scanned for invoked helper scripts (`gates/check-publication-boundary.ps1`).
//   * `proofs.json`'s `document` fields are checked against `reads` + `implied` because the ladder
//     opens them through data rather than a test literal.
//   * `gates/check-publication-boundary.ps1` sweeps `git ls-files` over all tracked files in `verify.ps1`
//     and CI (`ci.yml`); excluding un-read benchmark records (`benchmarks/results/**`) and non-roster
//     prose from `reads` makes them gate-inert for the test suite without omitting any file that tests/
//     opens (`PackageRosterTests` opens `README.md`, `DECISIONS.md`, `STABILITY.md`, `docs/decisions/**`,
//     `docs/releases/**`, and `fable-exclusions.json`).

open System
open System.IO
open System.Text.Json
open System.Text.RegularExpressions
open Expecto

let private solutionName = "Fuaran.Core.Compute.slnx"
let private recordName = "gate-reads.json"

/// This file's own name: excluded from its own census, because its go-red fixtures quote paths on
/// purpose.
let private selfName = "GateReadsCensusTests.fs"

let private repoRoot =
    lazy
        (let rec walk (d: DirectoryInfo) =
            if isNull (box d) then
                failtestf "could not locate the repository root (no %s above the test assembly)" solutionName
            elif File.Exists(Path.Combine(d.FullName, solutionName)) then
                d.FullName
            else
                walk d.Parent

         walk (DirectoryInfo(AppContext.BaseDirectory)))

// ── the path grammar the record is read with ─────────────────────────────────────────────────────────

/// Does `path` fall under `spec`? A spec with no `*` names a file or a directory and matches the path
/// itself or anything beneath it; a spec with wildcards is a glob in which `**` crosses `/` and `*`
/// does not. Ordinal, never case-folded: folding can only widen a match.
let matches (spec: string) (path: string) : bool =
    let s = spec.Trim().Replace('\\', '/').Trim('/')
    let p = path.Trim().Replace('\\', '/').TrimStart('/')

    if s = "" || p = "" then
        false
    elif not (s.Contains "*") then
        p = s || p.StartsWith(s + "/", StringComparison.Ordinal)
    else
        let pattern =
            Regex.Escape(s).Replace(@"\*\*", "\u0000").Replace(@"\*", "[^/]*").Replace("\u0000", ".*")

        Regex.IsMatch(p, "^" + pattern + "$")

let matchesAny (specs: string list) (path: string) =
    specs |> List.exists (fun s -> matches s path)

let private everything = "**"

/// Code-shaped paths every reader of the record treats as gate inputs already, so they are never
/// census candidates: the default's directories, the solution's own project directories, and the
/// build and gate files. Kept deliberately narrower than any reader's default.
let private implied =
    [ "src/**"
      "tests/**"
      "proofs/**"
      "tools/**"
      ".config/**"
      "benchmarks/Fuaran.Core.Compute.Benchmarks/**"
      solutionName
      "Directory.Build.props"
      "Directory.Packages.props"
      "global.json"
      ".editorconfig"
      ".fantomasignore"
      ".gitattributes"
      "verify.ps1"
      "run.ps1"
      recordName ]

// ── the record ───────────────────────────────────────────────────────────────────────────────────────

type private Record =
    { Kind: string
      Reads: string list
      NotRead: (string * string) list
      HandMerged: (string * string) list }

let private parseRecord (text: string) : Record =
    use doc = JsonDocument.Parse text
    let root = doc.RootElement

    let str (e: JsonElement) (name: string) =
        match e.TryGetProperty name with
        | true, v when v.ValueKind = JsonValueKind.String -> v.GetString().Trim()
        | _ -> ""

    let arr (name: string) =
        match root.TryGetProperty name with
        | true, a when a.ValueKind = JsonValueKind.Array -> [ for e in a.EnumerateArray() -> e ]
        | _ -> []

    let pairs name =
        arr name
        |> List.filter (fun e -> e.ValueKind = JsonValueKind.Object)
        |> List.map (fun e -> str e "path", str e "reason")

    { Kind = str root "kind"
      Reads =
        arr "reads"
        |> List.filter (fun e -> e.ValueKind = JsonValueKind.String)
        |> List.map (fun e -> e.GetString().Trim())
      NotRead = pairs "notRead"
      HandMerged = pairs "handMerged" }

let private record =
    lazy
        (let p = Path.Combine(repoRoot.Value, recordName)

         if not (File.Exists p) then
             failtestf "this repository records what its gate reads: %s is missing" p

         parseRecord (File.ReadAllText p))

// ── the census (PURE over sources and candidates — the go-reds run THIS) ─────────────────────────────

let private locator =
    Regex(
        @"repoRoot|projectDir|Snapshots\.repoFile|OwnedConformance\.root|Fuaran\.Core\.Compute\.slnx|\b(d|dir)\.FullName",
        RegexOptions.Compiled
    )

let private literal = Regex(@"""((?:[^""\\]|\\.)*)""", RegexOptions.Compiled)

let private combine =
    Regex(@"Path\.Combine\(([^()]*(?:\([^()]*\)[^()]*)*)\)", RegexOptions.Compiled)

let private scriptRef =
    Regex(@"(?:^|[\s'""])\./([A-Za-z0-9_./-]+\.ps1)\b", RegexOptions.Compiled)

let private norm (s: string) =
    s.Replace(@"\\", "/").Replace('\\', '/').Trim('/')

/// Which of `candidates` (repo-relative, `/`-separated) the `sources` may read, each with the source
/// files that name it. Only a source mentioning a root locator is read at all.
let census (sources: (string * string) list) (candidates: string list) : (string * string list) list =
    let perSource =
        sources
        |> List.filter (fun (_, text) -> locator.IsMatch text)
        |> List.map (fun (rel, text) ->
            let lits =
                [ for m in literal.Matches text -> norm m.Groups.[1].Value ]
                |> List.filter (fun s -> s <> "")
                |> Set.ofList

            let prefixes =
                [ for m in combine.Matches text do
                      let args = m.Groups.[1].Value

                      if locator.IsMatch(args.Split(',').[0]) then
                          match
                              [ for p in literal.Matches args -> norm p.Groups.[1].Value ]
                              |> List.filter (fun p -> p <> "")
                          with
                          | [] -> ()
                          | ps -> yield String.Join("/", ps) ]

            rel, lits, prefixes)

    candidates
    |> List.choose (fun c ->
        let name = c.Substring(c.LastIndexOf('/') + 1)

        let by =
            perSource
            |> List.filter (fun (_, lits, prefixes) ->
                lits.Contains name
                || lits.Contains c
                || prefixes
                   |> List.exists (fun p -> c = p || c.StartsWith(p + "/", StringComparison.Ordinal)))
            |> List.map (fun (rel, _, _) -> rel)

        if List.isEmpty by then None else Some(c, by))

/// Which of `candidates` the gate entry scripts (`verify.ps1`, `run.ps1`) invoke directly as `./<path>.ps1`.
let scriptCensus (scripts: (string * string) list) (candidates: string list) : (string * string list) list =
    let perScript =
        scripts
        |> List.map (fun (rel, text) ->
            let refs =
                [ for line in text.Replace("\r\n", "\n").Split('\n') do
                      if not (line.TrimStart().StartsWith("#", StringComparison.Ordinal)) then
                          for m in scriptRef.Matches line -> norm m.Groups.[1].Value ]
                |> Set.ofList

            rel, refs)

    candidates
    |> List.choose (fun c ->
        let by = perScript |> List.filter (fun (_, refs) -> refs.Contains c) |> List.map fst

        if List.isEmpty by then None else Some(c, by))

// ── the real repository ──────────────────────────────────────────────────────────────────────────────

// `wire-format-fixtures` and `Fuaran-Pipeline-Specification` are separate repositories checked out
// under this root in CI: gitignored here, so nothing a commit to this repository can change.
let private skippedDirs =
    set
        [ ".git"
          "bin"
          "obj"
          ".vs"
          "node_modules"
          "fable_modules"
          ".fable"
          ".fstar"
          "TestResults"
          "wire-format-fixtures"
          "Fuaran-Pipeline-Specification" ]

let private files =
    lazy
        (let root = repoRoot.Value

         let rec walk (d: string) : string list =
             [ for f in Directory.GetFiles d do
                   if Path.GetFileName f <> ".git" then
                       yield Path.GetRelativePath(root, f).Replace('\\', '/')
               for sub in Directory.GetDirectories d do
                   if not (skippedDirs.Contains(Path.GetFileName sub)) then
                       yield! walk sub ]

         walk root)

let private testSources () : (string * string) list =
    files.Value
    |> List.filter (fun f -> f.StartsWith "tests/" && (f.EndsWith ".fs" || f.EndsWith ".fsx"))
    |> List.filter (fun f -> Path.GetFileName f <> selfName)
    |> List.map (fun f -> f, File.ReadAllText(Path.Combine(repoRoot.Value, f)))

let private gateScripts () : (string * string) list =
    [ "verify.ps1"; "run.ps1" ]
    |> List.filter (fun f -> File.Exists(Path.Combine(repoRoot.Value, f)))
    |> List.map (fun f -> f, File.ReadAllText(Path.Combine(repoRoot.Value, f)))

let private candidates () =
    files.Value |> List.filter (fun f -> not (matchesAny implied f))

let private allCensusHits () =
    census (testSources ()) (candidates ())
    @ scriptCensus (gateScripts ()) (candidates ())
    |> List.groupBy fst
    |> List.map (fun (p, xs) -> p, xs |> List.collect snd |> List.distinct)

/// Every document `proofs.json` names — read by the suite through the ladder, so invisible to the
/// literal census.
let private ladderDocuments () : string list =
    let p = Path.Combine(repoRoot.Value, "proofs.json")

    if not (File.Exists p) then
        []
    else
        use doc = JsonDocument.Parse(File.ReadAllText p)

        let rec walk (e: JsonElement) : string list =
            match e.ValueKind with
            | JsonValueKind.Object ->
                [ for prop in e.EnumerateObject() do
                      if prop.Name = "document" && prop.Value.ValueKind = JsonValueKind.String then
                          yield prop.Value.GetString()
                      else
                          yield! walk prop.Value ]
            | JsonValueKind.Array ->
                [ for x in e.EnumerateArray() do
                      yield! walk x ]
            | _ -> []

        walk doc.RootElement |> List.distinct

[<Tests>]
let tests =
    testList
        "gate-reads — the record of what this repository's gate reads"
        [ test "the record is a gateReads document with no blanket wildcard, and every waiver carries a reason" {
              let r = record.Value
              Expect.equal r.Kind "gateReads" "the record names its kind"

              Expect.isFalse
                  (r.Reads |> List.contains everything)
                  "gate-reads.json retires the blanket `**` wildcard in favour of the audited read list"

              for (p, why) in r.NotRead do
                  Expect.isTrue (p <> "" && why <> "") (sprintf "a waiver needs a path and a reason: %A" (p, why))

              for (p, why) in r.HandMerged do
                  Expect.isTrue
                      (p <> "" && why <> "")
                      (sprintf "a handMerged entry needs a path and a reason: %A" (p, why))

                  Expect.isTrue (matchesAny r.Reads p) (sprintf "handMerged `%s` must be covered by `reads`" p)
                  Expect.isFalse (matchesAny implied p) (sprintf "handMerged `%s` must not name a default input" p)
          }

          test "GO-RED — a locator-bearing source that combines the root with a path reads it" {
              let src =
                  "let root = repoRoot ()\nlet d = Path.Combine(repoRoot (), \"docs\", \"census.md\")\n"

              let hits = census [ "tests/X.fs", src ] [ "docs/census.md"; "docs/notes.md" ]
              Expect.equal (hits |> List.map fst) [ "docs/census.md" ] "the named file, and only it"
          }

          test "GO-RED — a repository file named through the snapshot locator is read" {
              let src = "let w = Snapshots.repoFile \"docs/units.md\"\n"
              let hits = census [ "tests/Y.fs", src ] [ "docs/units.md"; "docs/notes.md" ]
              Expect.equal (hits |> List.map fst) [ "docs/units.md" ] "the named file, and only it"
          }

          test "GO-RED — a gate script invocation in verify.ps1 flags the helper script outside default inputs" {
              let ps1 = "pwsh -NoProfile -File ./gates/check-publication-boundary.ps1\n"

              let hits =
                  scriptCensus [ "verify.ps1", ps1 ] [ "gates/check-publication-boundary.ps1"; "gates/other.ps1" ]

              Expect.equal
                  (hits |> List.map fst)
                  [ "gates/check-publication-boundary.ps1" ]
                  "the invoked helper script, and only it"
          }

          test "a source with NO root locator reads nothing, whatever it quotes" {
              let src = "let d = Path.Combine(tmp, \"docs\", \"census.md\")\n"
              Expect.isEmpty (census [ "tests/Z.fs", src ] [ "docs/census.md" ]) "a temp fixture"
          }

          test "THE SUITE — every file the suite or gate scripts may open is recorded as read, or waived with a reason" {
              let r = record.Value
              let reads = r.Reads
              let waived = r.NotRead |> List.map fst

              let unaccounted =
                  allCensusHits ()
                  |> List.filter (fun (p, _) -> not (matchesAny reads p) && not (matchesAny waived p))
                  |> List.map (fun (p, by) -> sprintf "%s (named by %s)" p (String.concat ", " by))

              Expect.isEmpty
                  unaccounted
                  (sprintf
                      "these files are named by a test or gate script, and %s neither lists them under `reads` nor waives them under `notRead` with a reason:\n  %s"
                      recordName
                      (String.concat "\n  " unaccounted))
          }

          test "THE SUITE — every document the proof ladder names is recorded as read" {
              let reads = record.Value.Reads

              let missing =
                  ladderDocuments ()
                  |> List.filter (fun d -> not (matchesAny implied d) && not (matchesAny reads d))

              Expect.isEmpty missing (sprintf "proofs.json names documents the record does not read: %A" missing)
          }

          test "THE SUITE — every recorded read names a file, so a rename cannot leave it stale" {
              let stale =
                  record.Value.Reads
                  |> List.filter (fun spec -> not (files.Value |> List.exists (matches spec)))

              Expect.isEmpty stale (sprintf "reads naming no file: %A" stale)
          }

          test "THE SUITE — every waiver still covers a census hit, so a waiver cannot outlive its reason" {
              let r = record.Value
              let reads = r.Reads
              let hits = allCensusHits () |> List.map fst

              let idle =
                  r.NotRead
                  |> List.map fst
                  |> List.filter (fun spec ->
                      not (hits |> List.exists (fun h -> matches spec h && not (matchesAny reads h))))

              Expect.isEmpty idle (sprintf "notRead entries no census hit needs any more — delete them: %A" idle)
          }

          test "THE RECORD — archived benchmark results and non-roster prose remain gate-inert (outside reads)" {
              let reads = record.Value.Reads

              for inertPath in
                  [ "benchmarks/results/2026-11-28-snapdragon-x1e80100-phase-655.md"
                    "docs/incremental-evaluation.md"
                    "docs/performance.md"
                    "docs/units.md" ] do
                  Expect.isFalse
                      (matchesAny reads inertPath)
                      (sprintf "%s must stay outside `reads` so non-test edits remain gate-inert" inertPath)
          } ]
