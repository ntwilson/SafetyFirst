/// The entry points that FSharp.Analyzers.SDK discovers: one analyzer per rule, for the CLI
/// (dotnet fsharp-analyzers, and the MSBuild integration) and for editors (Ionide, Rider via FSAC).
/// Splitting them per rule lets people turn a rule off with --exclude-analyzers.
module SafetyFirst.Analyzers.Analyzers

open FSharp.Analyzers.SDK
open FSharp.Analyzers.SDK.TASTCollecting
open FSharp.Compiler.Symbols
open SafetyFirst.Analyzers.Rules

[<Literal>]
let private helpUri = "https://github.com/ntwilson/SafetyFirst#analyzers"

type private CallCollector(onCall: Call -> unit) =
  inherit TypedTreeCollectorBase()

  override _.WalkCall _objExprOpt memberOrFunc _objExprTypeArgs _memberOrFuncTypeArgs argExprs range =
    onCall { Range = range; Member = memberOrFunc; Args = argExprs }

/// Every call in the file's typed tree.
let collectCalls (typedTree: FSharpImplementationFileContents option) =
  let calls = ResizeArray()
  typedTree |> Option.iter (walkTast (CallCollector calls.Add))
  List.ofSeq calls

/// What one check finds in a file's typed tree.
let findings (check: Call -> Message option) typedTree =
  collectCalls typedTree
  |> List.choose check
  |> List.distinctBy _.Range

let private analyze check typedTree =
  async { return findings check typedTree }

[<CliAnalyzer("SafetyFirst.PartialFunction", "Warns on partial functions in FSharp.Core that SafetyFirst has total versions of", helpUri)>]
let partialFunctionCli: Analyzer<CliContext> = fun ctx -> analyze checkPartialFunction ctx.TypedTree

[<EditorAnalyzer("SafetyFirst.PartialFunction", "Warns on partial functions in FSharp.Core that SafetyFirst has total versions of", helpUri)>]
let partialFunctionEditor: Analyzer<EditorContext> = fun ctx -> analyze checkPartialFunction ctx.TypedTree

[<CliAnalyzer("SafetyFirst.OptionValue", "Warns on .Value and Option.get", helpUri)>]
let optionValueCli: Analyzer<CliContext> = fun ctx -> analyze checkOptionValue ctx.TypedTree

[<EditorAnalyzer("SafetyFirst.OptionValue", "Warns on .Value and Option.get", helpUri)>]
let optionValueEditor: Analyzer<EditorContext> = fun ctx -> analyze checkOptionValue ctx.TypedTree

[<CliAnalyzer("SafetyFirst.CollectionIndexing", "Warns on indexing into collections", helpUri)>]
let collectionIndexingCli: Analyzer<CliContext> = fun ctx -> analyze checkIndexing ctx.TypedTree

[<EditorAnalyzer("SafetyFirst.CollectionIndexing", "Warns on indexing into collections", helpUri)>]
let collectionIndexingEditor: Analyzer<EditorContext> = fun ctx -> analyze checkIndexing ctx.TypedTree

[<CliAnalyzer("SafetyFirst.NarrowingConversion", "Warns on numeric conversions that can overflow or truncate", helpUri)>]
let narrowingConversionCli: Analyzer<CliContext> = fun ctx -> analyze checkNarrowingConversion ctx.TypedTree

[<EditorAnalyzer("SafetyFirst.NarrowingConversion", "Warns on numeric conversions that can overflow or truncate", helpUri)>]
let narrowingConversionEditor: Analyzer<EditorContext> = fun ctx -> analyze checkNarrowingConversion ctx.TypedTree

[<CliAnalyzer("SafetyFirst.ParsingConversion", "Warns on conversion functions that parse a string", helpUri)>]
let parsingConversionCli: Analyzer<CliContext> = fun ctx -> analyze checkParsingConversion ctx.TypedTree

[<EditorAnalyzer("SafetyFirst.ParsingConversion", "Warns on conversion functions that parse a string", helpUri)>]
let parsingConversionEditor: Analyzer<EditorContext> = fun ctx -> analyze checkParsingConversion ctx.TypedTree
