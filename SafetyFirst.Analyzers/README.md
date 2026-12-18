# SafetyFirst.Analyzers (preview)

[F# analyzers](https://github.com/ionide/FSharp.Analyzers.SDK) that replace SafetyFirst.Strict. Instead of shadowing FSharp.Core functions, they read your code's typed tree and warn where it can throw.

| Code | Rule | Warns on |
|---|---|---|
| SF0001 | PartialFunction | The FSharp.Core functions SafetyFirst.Strict shadowed (`List.head`, `Array.zip`, `Map.find`, `Int32.Parse`, ...), suggesting the SafetyFirst alternative |
| SF0002 | OptionValue | `.Value` on an option or voption, `Option.get`, `ValueOption.get` |
| SF0003 | CollectionIndexing | `xs[i]`, `xs.[i]`, `arr[i] <- x`, `map[key]`, `dict[key]`, `str[i]` |
| SF0004 | NarrowingConversion | `int`, `byte`, `float32`, ... when they narrow (`int 2.5`, `int someInt64`) or parse a string (`int "3"`). Widening conversions (`float someInt`, `int64 someInt`) are fine. |

Unlike SafetyFirst.Strict, the analyzers:

- don't flow to projects that reference a library that uses them,
- can be turned off per rule (`--exclude-analyzers`), or per line, region or file with the SDK's ignore comments (`// fsharpanalyzer: ignore-line SF0003`),
- don't need a fully qualified name to get around a warning.

## Running them

```
dotnet tool install fsharp-analyzers
dotnet fsharp-analyzers --project ./MyProject.fsproj --analyzers-path ./path/to/SafetyFirst.Analyzers
```

Ionide and other editors that use FsAutoComplete show the warnings as you type once analyzers are enabled.
