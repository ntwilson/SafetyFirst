/// Type-checks a snippet of F# and runs the SafetyFirst rules over it.
module SafetyFirst.Analyzers.Specs.Check

open FSharp.Analyzers.SDK
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.Text
open SafetyFirst.Analyzers

let private checker = FSharpChecker.Create(keepAssemblyContents = true)

/// The (rule code, line) of everything the given rule finds in <c>source</c>.
/// Line 1 is the first line of <c>source</c>.
let findings (rule: Rules.Call -> Message option) (source: string) =
  async {
    let file = "/Sample.fsx"
    let text = SourceText.ofString source
    let! options, _ = checker.GetProjectOptionsFromScript(file, text, assumeDotNetFramework = false, useSdkRefs = true)
    let! _, answer = checker.ParseAndCheckFileInProject(file, 0, text, options)

    return
      match answer with
      | FSharpCheckFileAnswer.Succeeded results ->
        let errors = results.Diagnostics |> Array.filter (fun d -> d.Severity = FSharpDiagnosticSeverity.Error)
        if errors.Length > 0 then failwithf "The sample doesn't compile: %A" errors

        Analyzers.findings rule results.ImplementationFile
        |> List.map (fun m -> m.Code, m.Range.StartLine)
        |> List.sort
      | FSharpCheckFileAnswer.Aborted -> failwith "Type checking the sample was aborted"
  }
  |> Async.RunSynchronously
