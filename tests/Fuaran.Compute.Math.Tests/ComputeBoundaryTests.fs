/// The boundary of this repository's packages, held from this side (Phase 804, carried from the
/// Fuaran.Core.Compute repository's own test of the same name, Phases 259, 618 and 633).
///
/// The five packages here stand on exactly two substrate packages — `Fuaran.Core.Column` (the
/// `Vector<float>` every vector is) and `Fuaran.Core.Wire` (the canonical JSON a matrix and an
/// accumulator travel through) — and they take each by PACKAGE, never by project. A third substrate
/// reference, or a reference to anything that is not a public package, is a design question for a
/// seam, not a line to add to a project file. Nothing here references the dataframe layer or the
/// geometric algebra: those stand on these packages, never the other way round.
///
/// Two readings, because each misses what the other sees:
///
///   * the PROJECT FILES — every project under `src/`: its `PackageReference`s must name only
///     FSharp.Core and the two, and its `ProjectReference`s only the other projects here;
///   * the BUILT ASSEMBLIES — each dll's assembly-reference table, read from its metadata (without
///     loading it). The compiler writes a reference there for every assembly a compiled construct
///     actually uses, so an `open` that resolved against an assembly arriving TRANSITIVELY shows up
///     here even though no project file names it.
module Fuaran.Compute.Tests.ComputeBoundaryTests

open System
open System.IO
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Xml.Linq
open Expecto

/// The assemblies this repository produces, in the order of the package graph.
let compute: Set<string> =
    set
        [ // Phase 633: the pinned solvers, below everything; they take FSharp.Core alone.
          "Fuaran.Compute.Solvers"
          // Phase 630: the scalar pinned mathematics; it takes FSharp.Core and the solvers alone.
          "Fuaran.Compute.Elementary"
          // Phase 618: the pinned distributions, above Elementary and the solvers; they take FSharp.Core
          // and those two alone.
          "Fuaran.Compute.Distributions"
          // Phase 590: the dense-matrix library; it takes Column, and (Phase 591, its codec) Wire.
          "Fuaran.Compute.LinearAlgebra"
          // Phase 632: regression modelling, above LinearAlgebra, Elementary and the solvers; it takes
          // Column and (its accumulator codec) Wire.
          "Fuaran.Compute.Regression"
          // compute#2: the Markov chains, above Elementary (the generator a path draws from) and
          // LinearAlgebra (the matrix a chain is read as); they take FSharp.Core and those two alone.
          "Fuaran.Compute.Probability"
          // compute#4: the queue and the networks, above Probability (the chain and its elimination) and
          // Distributions (the Poisson and the binomial); they take FSharp.Core and those two alone by project.
          "Fuaran.Compute.Queueing"
          // compute#9: the vectors, matrices, quaternions and transforms, above Elementary (the pinned sine,
          // cosine and arc tangent, and the generator the law family draws from); they take FSharp.Core and
          // Elementary alone.
          "Fuaran.Compute.VectorAlgebra"
          // compute#7: the complex, dual, polynomial and rational arithmetic, above Elementary (the pinned
          // exponential, logarithm, sine, cosine and arc tangent, and the generator the law family draws from)
          // and LinearAlgebra (the one convolution kernel a polynomial product is, and its exact power-of-two
          // scaling); they take FSharp.Core and those two alone.
          "Fuaran.Compute.Numbers"
          // compute#1: the method cards, above all the others; it takes Wire (the canonical writer a card is
          // written through) and meets the card format as data, never by reference (D1000001.1).
          "Fuaran.Compute.Describe" ]

/// The packages at the bottom of the graph (DECISIONS.md D77 item 10): each takes FSharp.Core and
/// nothing else — no substrate package, and no package of this repository, so anything here can call
/// it from below.
let bottom: Set<string> = set [ "Fuaran.Compute.Solvers" ]

/// The packages held to a stated set of this repository's own below them, and to nothing of the
/// substrate. Elementary takes the solvers alone (its special functions' series stop on a
/// `StoppingRule`, and its inverse incomplete beta is `Root.bracketedNewton`; DECISIONS.md D77, D78);
/// the distributions take Elementary and the solvers (DECISIONS.md D79 item 1), so that regression and
/// every consumer above can read a distribution without a cycle; the Markov chains take Elementary and
/// LinearAlgebra (compute#2, D1000002.1), and nothing of the substrate by package or by assembly.
let below: Map<string, Set<string>> =
    Map.ofList
        [ "Fuaran.Compute.Elementary", set [ "Fuaran.Compute.Solvers" ]
          "Fuaran.Compute.Distributions", set [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.Solvers" ]
          "Fuaran.Compute.Probability", set [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.LinearAlgebra" ]
          // compute#4: Probability and Distributions by project; Elementary by assembly only, read by the law
          // family alone (its generator), which the test below holds exactly.
          "Fuaran.Compute.Queueing",
          set
              [ "Fuaran.Compute.Probability"
                "Fuaran.Compute.Distributions"
                "Fuaran.Compute.Elementary" ]
          // compute#9: Elementary alone, by project and by assembly.
          "Fuaran.Compute.VectorAlgebra", set [ "Fuaran.Compute.Elementary" ]
          // compute#7: Elementary and LinearAlgebra, by project and by assembly.
          "Fuaran.Compute.Numbers", set [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.LinearAlgebra" ] ]

/// The substrate packages these packages stand on — and nothing above them. `Fuaran.Core.Unit` is
/// BELOW them, not above: a schema field carries a unit of measure, so `Fuaran.Core.Column` stands on it
/// and an assembly that reads a `Field` references it transitively. `Fuaran.Core.Text` is below them
/// too: it is the kernel `Wire` stands on (hashing, digests, the string escape), so an assembly that
/// uses the wire references it. No project names either; the assembly rule admits them for that reason.
let allowedSubstrate: Set<string> =
    set
        [ "Fuaran.Core.Column"
          "Fuaran.Core.Wire"
          "Fuaran.Core.Unit"
          "Fuaran.Core.Text" ]

/// The only non-substrate package a shipped project may take.
let allowedOther: Set<string> = set [ "FSharp.Core" ]

// ---------------------------------------------------------------------------
//  the pure rules, so each has a go-red
// ---------------------------------------------------------------------------

/// A project's references that break the line: a package outside the allowed set, or a project
/// outside this repository's own. `(project, offending reference)` pairs.
let violations (projects: Map<string, string list * string list>) : (string * string) list =
    [ for KeyValue(name, (packages, projectRefs)) in projects do
          for p in packages do
              if not (Set.contains p allowedSubstrate || Set.contains p allowedOther) then
                  yield name, "package " + p

          for r in projectRefs do
              if not (Set.contains r compute) then
                  yield name, "project " + r ]

/// What a bottom package takes beyond FSharp.Core: any other package, any project of this repository.
/// `(project, offending reference)` pairs, for the packages of `bottom` only.
let bottomViolations (projects: Map<string, string list * string list>) : (string * string) list =
    [ for KeyValue(name, (packages, projectRefs)) in projects do
          if Set.contains name bottom then
              for p in packages do
                  if p <> "FSharp.Core" then
                      yield name, "package " + p

              for r in projectRefs do
                  yield name, "project " + r ]

/// A built bottom assembly's references into the Fuaran family: every one is a violation.
let bottomAssemblyViolations (refs: Map<string, string list>) : (string * string) list =
    [ for KeyValue(name, rs) in refs do
          if Set.contains name bottom then
              for r in rs do
                  if r.StartsWith("Fuaran.", StringComparison.Ordinal) then
                      yield name, r ]

/// What a package of `below` takes beyond FSharp.Core and its stated set: any other package, any
/// other project. `(project, offending reference)` pairs.
let belowViolations (projects: Map<string, string list * string list>) : (string * string) list =
    [ for KeyValue(name, (packages, projectRefs)) in projects do
          match Map.tryFind name below with
          | None -> ()
          | Some allowed ->
              for p in packages do
                  if p <> "FSharp.Core" then
                      yield name, "package " + p

              for r in projectRefs do
                  if not (Set.contains r allowed) then
                      yield name, "project " + r ]

/// A built assembly of `below`: its references into the Fuaran family outside its stated set.
let belowAssemblyViolations (refs: Map<string, string list>) : (string * string) list =
    [ for KeyValue(name, rs) in refs do
          match Map.tryFind name below with
          | None -> ()
          | Some allowed ->
              for r in rs do
                  if
                      r.StartsWith("Fuaran.", StringComparison.Ordinal)
                      && not (Set.contains r allowed)
                  then
                      yield name, r ]

/// A built assembly's references into the Fuaran family that break the line: any `Fuaran.*`
/// assembly that is neither one of this repository's nor one the assembly is allowed.
let assemblyViolations (refs: Map<string, string list>) : (string * string) list =
    [ for KeyValue(name, rs) in refs do
          for r in rs do
              if
                  r.StartsWith("Fuaran.", StringComparison.Ordinal)
                  && not (Set.contains r compute || Set.contains r allowedSubstrate)
              then
                  yield name, r ]

// ---------------------------------------------------------------------------
//  reading the tree
// ---------------------------------------------------------------------------

let private srcDir () = Snapshots.repoFile "src"

/// The project file for an assembly name under `src/` — `.fsproj`, or `.csproj` should a C# project
/// return (the src/ roster check below then names it).
let private projectFileOf (name: string) : string option =
    [ ".fsproj"; ".csproj" ]
    |> List.map (fun ext -> Path.Combine(srcDir (), name, name + ext))
    |> List.tryFind File.Exists

/// The `PackageReference` ids and the `ProjectReference` targets (as assembly names) a project file
/// names — read as XML, so a name in a COMMENT is not read as a reference.
let private referencesOf (projectFile: string) : string list * string list =
    let elements = XDocument.Load(projectFile).Descendants() |> Seq.toList

    let includes (local: string) =
        elements
        |> List.filter (fun e -> e.Name.LocalName = local)
        |> List.choose (fun e ->
            match e.Attribute(XName.Get "Include") with
            | null -> None
            | a -> Some a.Value)

    includes "PackageReference",
    includes "ProjectReference"
    |> List.map (fun p -> Path.GetFileNameWithoutExtension(p.Replace('\\', '/')))

/// Every project under `src/`, with its references.
let private projectReferences () : Map<string, string list * string list> =
    Directory.GetDirectories(srcDir ())
    |> Array.choose (fun d ->
        let name = Path.GetFileName d
        projectFileOf name |> Option.map (fun p -> name, referencesOf p))
    |> Map.ofArray

/// The assembly-reference table of a built dll, read from the metadata so nothing is loaded.
let internal referencedAssemblies (dllPath: string) : string list =
    use stream = File.OpenRead dllPath
    use pe = new PEReader(stream)
    let md = pe.GetMetadataReader()

    [ for h in md.AssemblyReferences -> md.GetString((md.GetAssemblyReference h).Name) ]

/// The built dll for a package of this repository: the copy beside this suite (the suite references all five),
/// otherwise the project's own build output (`PublicSurfaceTests.assemblyFor`, the surface gate's own
/// locator).
let private builtAssembly (name: string) : Result<string, string> =
    let local = Path.Combine(AppContext.BaseDirectory, name + ".dll")

    if File.Exists local then
        Ok local
    else
        match projectFileOf name with
        | None -> Error(sprintf "%s: no project under src/" name)
        | Some p ->
            PublicSurfaceTests.assemblyFor (Snapshots.repoFile "") (Path.GetRelativePath(Snapshots.repoFile "", p)) name

let private render (pairs: (string * string) list) : string =
    pairs |> List.map (fun (s, c) -> s + " -> " + c) |> String.concat "; "

[<Tests>]
let tests =
    testList
        "Compute boundary"
        [

          testCase "the project rule goes red on a third substrate package, a private package and a project reference"
          <| fun _ ->
              let clean =
                  Map.ofList
                      [ "Fuaran.Compute.LinearAlgebra",
                        ([ "FSharp.Core"; "Fuaran.Core.Column"; "Fuaran.Core.Wire" ], [])
                        "Fuaran.Compute.Regression", ([ "Fuaran.Core.Column" ], [ "Fuaran.Compute.LinearAlgebra" ]) ]

              Expect.isEmpty (violations clean) "a clean graph breaks nothing"

              let above =
                  clean
                  |> Map.add "Fuaran.Compute.LinearAlgebra" ([ "Fuaran.Core.Column"; "Fuaran.Core.OpStream" ], [])

              Expect.equal
                  (violations above)
                  [ "Fuaran.Compute.LinearAlgebra", "package Fuaran.Core.OpStream" ]
                  "a substrate package above the two is a violation"

              let privatePackage =
                  clean
                  |> Map.add "Fuaran.Compute.LinearAlgebra" ([ "Fuaran.Core.Column"; "Acme.Internal" ], [])

              Expect.equal
                  (violations privatePackage)
                  [ "Fuaran.Compute.LinearAlgebra", "package Acme.Internal" ]
                  "a package outside the allowed set is a violation, whatever it is"

              let byProject =
                  clean |> Map.add "Fuaran.Compute.LinearAlgebra" ([], [ "Fuaran.Core.Column" ])

              Expect.equal
                  (violations byProject)
                  [ "Fuaran.Compute.LinearAlgebra", "project Fuaran.Core.Column" ]
                  "the substrate taken by PROJECT is a violation — it is taken by package"

              let upward =
                  clean
                  |> Map.add "Fuaran.Compute.Regression" ([], [ "Fuaran.Compute.DataFrame" ])

              Expect.equal
                  (violations upward)
                  [ "Fuaran.Compute.Regression", "project Fuaran.Compute.DataFrame" ]
                  "a project that is not one of this repository's is a violation"

          testCase "the assembly rule goes red on a transitive substrate assembly and stays quiet on the rest"
          <| fun _ ->
              let refs =
                  Map.ofList
                      [ "Fuaran.Compute.Regression",
                        [ "System.Runtime"
                          "FSharp.Core"
                          "Fuaran.Core.Column"
                          "Fuaran.Compute.LinearAlgebra"
                          "Fuaran.Core.Conformance" ] ]

              Expect.equal
                  (assemblyViolations refs)
                  [ "Fuaran.Compute.Regression", "Fuaran.Core.Conformance" ]
                  "an assembly that arrives transitively is a violation once compiled code uses it"

          testCase "every project under src/ takes the substrate by package, and only the two"
          <| fun _ ->
              let projects = projectReferences ()

              Expect.equal
                  (projects |> Map.keys |> Set.ofSeq)
                  compute
                  "src/ holds exactly this repository's own projects"

              let found = violations projects

              Expect.isEmpty
                  found
                  (sprintf
                      "project(s) under src/ reference outside the line: %s. These packages stand on Column and Wire, taken by package; anything more is a seam to design, not a reference to add."
                      (render found))

              // Not vacuous: the reader does find the packages a project names.
              let linearAlgebraPackages = projects["Fuaran.Compute.LinearAlgebra"] |> fst

              Expect.contains
                  linearAlgebraPackages
                  "Fuaran.Core.Column"
                  "LinearAlgebra's package references name Column"

          testCase "no built assembly references a substrate assembly above the two"
          <| fun _ ->
              let refs =
                  [ for name in compute ->
                        match builtAssembly name with
                        | Ok dll -> name, referencedAssemblies dll
                        | Error e -> failtestf "%s" e ]
                  |> Map.ofList

              let found = assemblyViolations refs

              Expect.isEmpty
                  found
                  (sprintf
                      "built assembly(ies) reference a substrate assembly outside the two: %s. The compiler writes a reference for every assembly a compiled construct uses, so a type that arrived transitively lands here even though no project file names it."
                      (render found))

              // Not vacuous: each reads the substrate it is built over.
              for name, below in
                  [ "Fuaran.Compute.LinearAlgebra", "Fuaran.Core.Column"
                    "Fuaran.Compute.LinearAlgebra", "Fuaran.Core.Wire"
                    "Fuaran.Compute.Regression", "Fuaran.Core.Wire" ] do
                  Expect.contains refs[name] below (sprintf "%s references %s" name below)

          // compute#1 (D1000001.1): the cards meet the method card format as DATA — validated against a
          // pinned copy of its published schemas — and never take its library, by package or by assembly.
          testCase "the method card library is refused by package and by assembly, and nothing takes it"
          <| fun _ ->
              Expect.equal
                  (violations (
                      Map.ofList [ "Fuaran.Compute.Describe", ([ "Fuaran.Core.Wire"; "Fuaran.MethodCards" ], []) ]
                  ))
                  [ "Fuaran.Compute.Describe", "package Fuaran.MethodCards" ]
                  "the card library taken by package is a violation"

              Expect.equal
                  (violations (Map.ofList [ "Fuaran.Compute.Describe", ([], [ "Fuaran.MethodCards" ]) ]))
                  [ "Fuaran.Compute.Describe", "project Fuaran.MethodCards" ]
                  "the card library taken by project is a violation"

              Expect.equal
                  (assemblyViolations (
                      Map.ofList [ "Fuaran.Compute.Describe", [ "Fuaran.Core.Wire"; "Fuaran.MethodCards" ] ]
                  ))
                  [ "Fuaran.Compute.Describe", "Fuaran.MethodCards" ]
                  "the card library's assembly is a violation"

              let projects = projectReferences ()

              for KeyValue(name, (packages, projectRefs)) in projects do
                  Expect.isFalse
                      (List.exists (fun r -> r = "Fuaran.MethodCards") (packages @ projectRefs))
                      (sprintf "%s references the method card library" name)

              let describe =
                  match builtAssembly "Fuaran.Compute.Describe" with
                  | Ok dll -> referencedAssemblies dll
                  | Error e -> failtestf "%s" e

              Expect.isFalse
                  (List.contains "Fuaran.MethodCards" describe)
                  "the built cards do not reference the card library"
              // Not vacuous: the reader finds what the cards are built over.
              Expect.contains describe "Fuaran.Core.Wire" "the cards reference Wire"
              Expect.contains describe "Fuaran.Compute.Regression" "the cards reference the packages they describe"

          // Phase 633 (DECISIONS.md D77 item 10): the solvers sit below every package here, so that
          // the special functions' inverses and the distributions' quantiles can call them. A reference
          // from them into Compute would close a cycle the first time one of those is written.
          testCase "the bottom rule goes red on a project here, a substrate package and a Fuaran assembly"
          <| fun _ ->
              let clean =
                  Map.ofList
                      [ "Fuaran.Compute.Solvers", ([ "FSharp.Core" ], [])
                        "Fuaran.Compute.Elementary", ([ "FSharp.Core" ], [ "Fuaran.Compute.Solvers" ]) ]

              Expect.isEmpty (bottomViolations clean) "a bottom package on FSharp.Core alone breaks nothing"

              Expect.equal
                  (bottomViolations (
                      clean
                      |> Map.add "Fuaran.Compute.Solvers" ([ "FSharp.Core" ], [ "Fuaran.Compute.Elementary" ])
                  ))
                  [ "Fuaran.Compute.Solvers", "project Fuaran.Compute.Elementary" ]
                  "a project of this repository under the solvers is a violation"

              Expect.equal
                  (bottomViolations (
                      clean
                      |> Map.add "Fuaran.Compute.Solvers" ([ "FSharp.Core"; "Fuaran.Core.Column" ], [])
                  ))
                  [ "Fuaran.Compute.Solvers", "package Fuaran.Core.Column" ]
                  "a substrate package under the solvers is a violation"

              Expect.equal
                  (bottomAssemblyViolations (
                      Map.ofList
                          [ "Fuaran.Compute.Solvers", [ "FSharp.Core"; "Fuaran.Compute.Elementary" ]
                            "Fuaran.Compute.Elementary", [ "FSharp.Core"; "Fuaran.Compute.Solvers" ] ]
                  ))
                  [ "Fuaran.Compute.Solvers", "Fuaran.Compute.Elementary" ]
                  "a Fuaran assembly referenced by the solvers is a violation; a reference TO them is not"

          testCase "the solvers reference nothing here and nothing of the substrate, by project and by assembly"
          <| fun _ ->
              let projects = projectReferences ()

              Expect.isTrue
                  (Set.isSubset bottom (projects |> Map.keys |> Set.ofSeq))
                  "every bottom package is under src/"

              let found = bottomViolations projects

              Expect.isEmpty
                  found
                  (sprintf
                      "bottom package(s) reference beyond FSharp.Core: %s. Fuaran.Compute.Solvers is generic over its caller's functions so that every package can call it; a method that needs another package's type takes it as a function argument instead."
                      (render found))

              let refs =
                  [ for name in bottom ->
                        match builtAssembly name with
                        | Ok dll -> name, referencedAssemblies dll
                        | Error e -> failtestf "%s" e ]
                  |> Map.ofList

              Expect.isEmpty (bottomAssemblyViolations refs) "no built bottom assembly references a Fuaran assembly"

              // Not vacuous: the readers do read the solvers, and do find a reference where there is one.
              Expect.contains
                  (fst projects["Fuaran.Compute.Solvers"])
                  "FSharp.Core"
                  "the solvers' project names FSharp.Core"

              Expect.contains
                  refs["Fuaran.Compute.Solvers"]
                  "FSharp.Core"
                  "the solvers' assembly references FSharp.Core"

              Expect.contains
                  (snd projects["Fuaran.Compute.Elementary"])
                  "Fuaran.Compute.Solvers"
                  "Elementary's project references the solvers"

          // Phase 618 (DECISIONS.md D79 item 1): the distributions sit on Elementary and the solvers
          // alone, so that a consumer's p-values and intervals can read them from above.
          testCase
              "the below rule goes red on a project outside the stated set, a substrate package and a Fuaran assembly"
          <| fun _ ->
              let clean =
                  Map.ofList
                      [ "Fuaran.Compute.Distributions",
                        ([ "FSharp.Core" ], [ "Fuaran.Compute.Solvers"; "Fuaran.Compute.Elementary" ])
                        "Fuaran.Compute.Regression", ([ "FSharp.Core" ], [ "Fuaran.Compute.Distributions" ]) ]

              Expect.isEmpty (belowViolations clean) "the distributions on Elementary and the solvers break nothing"

              Expect.equal
                  (belowViolations (
                      clean
                      |> Map.add
                          "Fuaran.Compute.Distributions"
                          ([ "FSharp.Core" ], [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.Regression" ])
                  ))
                  [ "Fuaran.Compute.Distributions", "project Fuaran.Compute.Regression" ]
                  "a project above the distributions is a violation"

              Expect.equal
                  (belowViolations (
                      clean
                      |> Map.add
                          "Fuaran.Compute.Distributions"
                          ([ "FSharp.Core"; "Fuaran.Core.Column" ], [ "Fuaran.Compute.Elementary" ])
                  ))
                  [ "Fuaran.Compute.Distributions", "package Fuaran.Core.Column" ]
                  "a substrate package under the distributions is a violation"

              Expect.equal
                  (belowAssemblyViolations (
                      Map.ofList
                          [ "Fuaran.Compute.Distributions",
                            [ "FSharp.Core"; "Fuaran.Compute.Elementary"; "Fuaran.Compute.LinearAlgebra" ] ]
                  ))
                  [ "Fuaran.Compute.Distributions", "Fuaran.Compute.LinearAlgebra" ]
                  "a Fuaran assembly outside the stated set is a violation"

          testCase "every package of the below rule references its stated set alone, by project and by assembly"
          <| fun _ ->
              let projects = projectReferences ()

              Expect.isTrue
                  (below |> Map.forall (fun name _ -> Map.containsKey name projects))
                  "every package of the below rule is under src/"

              let found = belowViolations projects

              let stated =
                  [ for KeyValue(name, allowed) in below -> sprintf "%s on %s" name (String.Join(" and ", allowed)) ]
                  |> String.concat "; "

              Expect.isEmpty
                  found
                  (sprintf
                      "package(s) reference beyond their stated set: %s. The below rule holds each of its packages to its stated set of this repository's own packages and to nothing of the substrate: %s (DECISIONS.md D77, D78, D79 item 1)."
                      (render found)
                      stated)

              let refs =
                  [ for KeyValue(name, _) in below ->
                        match builtAssembly name with
                        | Ok dll -> name, referencedAssemblies dll
                        | Error e -> failtestf "%s" e ]
                  |> Map.ofList

              Expect.isEmpty (belowAssemblyViolations refs) "no built assembly references outside its stated set"

              // Not vacuous: the readers do read the package, and it does take what it is allowed.
              Expect.equal
                  (snd projects["Fuaran.Compute.Distributions"] |> Set.ofList)
                  (set [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.Solvers" ])
                  "the distributions' project references are Elementary and the solvers"

              Expect.contains
                  refs["Fuaran.Compute.Distributions"]
                  "Fuaran.Compute.Elementary"
                  "the distributions' assembly references Elementary"

              Expect.equal
                  (snd projects["Fuaran.Compute.Elementary"])
                  [ "Fuaran.Compute.Solvers" ]
                  "Elementary's project references the solvers alone"

              // compute#2: the Markov chains reference Elementary and LinearAlgebra, by project and by assembly.
              Expect.equal
                  (snd projects["Fuaran.Compute.Probability"] |> Set.ofList)
                  (set [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.LinearAlgebra" ])
                  "the chains' project references are Elementary and LinearAlgebra"

              for r in [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.LinearAlgebra" ] do
                  Expect.contains refs["Fuaran.Compute.Probability"] r (sprintf "the chains' assembly references %s" r)

              // compute#4: the queue and the networks reference Probability and Distributions by project, and
              // by assembly those two and Elementary's generator, which the law family draws from; never
              // LinearAlgebra, whose matrix no answer of theirs is.
              Expect.equal
                  (snd projects["Fuaran.Compute.Queueing"] |> Set.ofList)
                  (set [ "Fuaran.Compute.Probability"; "Fuaran.Compute.Distributions" ])
                  "the networks' project references are Probability and Distributions"

              Expect.equal
                  (refs["Fuaran.Compute.Queueing"]
                   |> List.filter (fun r -> r.StartsWith("Fuaran.", StringComparison.Ordinal))
                   |> Set.ofList)
                  (set
                      [ "Fuaran.Compute.Probability"
                        "Fuaran.Compute.Distributions"
                        "Fuaran.Compute.Elementary" ])
                  "the networks' assembly references are Probability, Distributions and Elementary"

              // compute#9: the vector algebra references Elementary alone, by project and by assembly.
              Expect.equal
                  (snd projects["Fuaran.Compute.VectorAlgebra"])
                  [ "Fuaran.Compute.Elementary" ]
                  "the vector algebra's project references Elementary alone"

              Expect.equal
                  (refs["Fuaran.Compute.VectorAlgebra"]
                   |> List.filter (fun r -> r.StartsWith("Fuaran.", StringComparison.Ordinal)))
                  [ "Fuaran.Compute.Elementary" ]
                  "the vector algebra's assembly references Elementary alone"

              // compute#7: the numbers reference Elementary and LinearAlgebra, by project and by assembly.
              Expect.equal
                  (snd projects["Fuaran.Compute.Numbers"] |> Set.ofList)
                  (set [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.LinearAlgebra" ])
                  "the numbers' project references are Elementary and LinearAlgebra"

              Expect.equal
                  (refs["Fuaran.Compute.Numbers"]
                   |> List.filter (fun r -> r.StartsWith("Fuaran.", StringComparison.Ordinal))
                   |> Set.ofList)
                  (set [ "Fuaran.Compute.Elementary"; "Fuaran.Compute.LinearAlgebra" ])
                  "the numbers' assembly references are Elementary and LinearAlgebra" ]
