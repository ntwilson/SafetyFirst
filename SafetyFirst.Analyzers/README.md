# SafetyFirst.Analyzers (preview)

[F# analyzers](https://github.com/ionide/FSharp.Analyzers.SDK) that warn of select partial functions (non I/O functions that can throw exceptions for bad inputs) being used and suggest safer alternatives.

## Rules

| Code | Analyzer name | Severity | Warns on |
|---|---|---|---|
| SF0001 | `SafetyFirst.PartialFunction` | Warning | The FSharp.Core functions SafetyFirst.Strict shadowed (`List.head`, `Array.zip`, `Map.find`, `Int32.Parse`, ...), suggesting the SafetyFirst alternative |
| SF0002 | `SafetyFirst.OptionValue` | Warning | `.Value` on an option or voption, `Option.get`, `ValueOption.get` |
| SF0003 | `SafetyFirst.CollectionIndexing` | Warning | `xs[i]`, `xs.[i]`, `arr[i] <- x`, `map[key]`, `dict[key]`, `str[i]` |
| SF0004 | `SafetyFirst.NarrowingConversion` | Info | `int`, `byte`, `float32`, ... when they narrow a number (`int 2.5`, `int someInt64`). Widening conversions (`float someInt`, `int64 someInt`) are fine. |
| SF0005 | `SafetyFirst.ParsingConversion` | Warning | `int`, `float`, `decimal`, ... applied to a string (`int "3"`), suggesting `TryParse` |

The analyzers can be turned off per rule, or per line, region or file with the SDK's ignore comments (`// fsharpanalyzer: ignore-line SF0003`),

Turning a rule off via CLI args or IDE settings takes its **analyzer name** (`SafetyFirst.CollectionIndexing`); ignore comments take its **code** (`SF0003`).

## Getting the analyzer

Every host below needs a folder containing `SafetyFirst.Analyzers.dll`. It searches that folder recursively.

- **From NuGet:** reference the package so it's restored, then point the host at its `analyzers/dotnet/fs` folder:

  ```xml
  <PackageReference Include="SafetyFirst.Analyzers" Version="..." PrivateAssets="all" />
  ```

  The folder is `~/.nuget/packages/safetyfirst.analyzers/<version>/analyzers/dotnet/fs`.

## Version compatibility

The analyzer runs inside its host (the `fsharp-analyzers` tool, or FsAutoComplete in an editor) and uses the host's copy of FSharp.Analyzers.SDK. **A host skips an analyzer built against a different SDK minor version than its own, or a newer patch of the same one.** What happens next depends on the host:

- **The `fsharp-analyzers` tool fails the run** with a non-zero exit code, even when other analyzers loaded fine, and logs why. So a CI step running it catches a mismatch.
- **An editor carries on silently.** FsAutoComplete writes the reason only to its own log, so it looks like analyzers that are enabled but never warn.

This version is built against SDK **0.43.0**, so it needs a host on SDK 0.43.x:

- the `fsharp-analyzers` tool 0.43.x,
- FsAutoComplete 0.88.3 bundles SDK 0.43.0. For another FsAutoComplete version, check which `FSharp.Analyzers.SDK.dll` sits next to `fsautocomplete.dll`.

## Command line

```
dotnet tool install fsharp-analyzers --version 0.43.*
dotnet fsharp-analyzers --project ./MyProject.fsproj --analyzers-path <folder with SafetyFirst.Analyzers.dll>
```

- `--exclude-analyzers SafetyFirst.NarrowingConversion` turns a rule off.
- `--include-analyzers` runs only the analyzers you name. It's an allow-list for the whole run, analyzers from other packages included.
- `--treat-as-error`, `--treat-as-warning`, `--treat-as-info` and `--treat-as-hint` change a rule's severity by code, e.g. `--treat-as-error SF0001`.

A project that multi-targets needs one target picked, e.g. `-p TargetFramework=netstandard2.0`.

## VS Code (Ionide)

In `settings.json`, for your user or for a workspace:

```jsonc
{
  "FSharp.enableAnalyzers": true,
  "FSharp.analyzersPath": ["<folder with SafetyFirst.Analyzers.dll>"],
  // Optional: turn rules off by analyzer name.
  "FSharp.excludeAnalyzers": ["SafetyFirst.NarrowingConversion"]
}
```

`FSharp.enableAnalyzers` and `FSharp.analyzersPath` take effect after restarting VS Code. Ionide has no setting for severity: the rules show at the severity in the table above.

## Zed

Zed's [F# extension](https://github.com/nathanjcollins/zed-fsharp) runs FsAutoComplete. Put the options in `lsp.fsautocomplete.initialization_options`, in your user settings or a project's `.zed/settings.json`:

```jsonc
{
  "lsp": {
    "fsautocomplete": {
      "initialization_options": {
        "EnableAnalyzers": true,
        "AnalyzersPath": ["<folder with SafetyFirst.Analyzers.dll>"],
        // Optional: turn rules off by analyzer name.
        "ExcludeAnalyzers": ["SafetyFirst.NarrowingConversion"]
      }
    }
  }
}
```

Three things that stop it working without any error:

- **The keys are flat and PascalCase.** The extension merges `initialization_options` into its own defaults and sends the result as FsAutoComplete's startup options. Don't wrap them in `"FSharp": { ... }` the way VS Code's settings are named.
- **`settings` doesn't reach FsAutoComplete.** The extension only reads its own `fsac_custom_args` and `fsac_custom_path` from it, so options put there are ignored.
- **There must be only one `"fsautocomplete"` entry.** If your settings already have one (for `binary` or `fsac_custom_args`, say), add `initialization_options` to it. With two, Zed keeps only the last.

If no warnings appear, add `"--verbose"` to `settings.fsac_custom_args` and look in FsAutoComplete's server log (**dev: open language server logs**). It reports which folders it searched and how many analyzers it registered, or why it skipped a DLL.
