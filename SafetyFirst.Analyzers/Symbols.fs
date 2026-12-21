/// Helpers for recognizing FSharp.Core and BCL symbols in the typed tree.
module SafetyFirst.Analyzers.Symbols

open FSharp.Compiler.Symbols

/// True when <c>entity</c> is the F# module <c>ns.name</c>.
/// FSharp.Core compiles some modules with a "Module" suffix (List is ListModule),
/// so both spellings are accepted.
let isModule (ns: string) (name: string) (entity: FSharpEntity) =
  entity.IsFSharpModule
  && entity.AccessPath = ns
  && (entity.LogicalName = name || entity.LogicalName = name + "Module" || entity.CompiledName = name + "Module")

/// The full name of the entity that declares <c>mfv</c>, with nested-type '+' turned into '.'.
let declaringFullName (mfv: FSharpMemberOrFunctionOrValue) =
  mfv.DeclaringEntity
  |> Option.bind (fun e -> e.TryFullName)
  |> Option.map (fun n -> n.Replace('+', '.'))

/// True when <c>mfv</c> is the module function <c>ns.moduleName.functionName</c>.
let isModuleFunction ns moduleName functionName (mfv: FSharpMemberOrFunctionOrValue) =
  mfv.LogicalName = functionName
  && (mfv.DeclaringEntity |> Option.exists (isModule ns moduleName))

/// True when <c>mfv</c> is the getter of the property <c>propertyName</c>.
let isPropertyGetter propertyName (mfv: FSharpMemberOrFunctionOrValue) =
  mfv.IsPropertyGetterMethod
  && (mfv.LogicalName = "get_" + propertyName || mfv.DisplayName = propertyName)

let rec private stripAbbreviations (t: FSharpType) =
  if t.IsAbbreviation then stripAbbreviations t.AbbreviatedType else t

// FSHARP.CORE GIVES THE NUMERIC TYPES WITH UNITS OF MEASURE THEIR OWN TYPE DEFINITIONS
// (float<m> IS Microsoft.FSharp.Core.float`1). MAP THEM BACK TO THE BCL TYPE.
let private measureTypes =
  Map.ofList [
    "Microsoft.FSharp.Core.sbyte`1", "System.SByte"
    "Microsoft.FSharp.Core.byte`1", "System.Byte"
    "Microsoft.FSharp.Core.int16`1", "System.Int16"
    "Microsoft.FSharp.Core.uint16`1", "System.UInt16"
    "Microsoft.FSharp.Core.int`1", "System.Int32"
    "Microsoft.FSharp.Core.uint`1", "System.UInt32"
    "Microsoft.FSharp.Core.int64`1", "System.Int64"
    "Microsoft.FSharp.Core.uint64`1", "System.UInt64"
    "Microsoft.FSharp.Core.float32`1", "System.Single"
    "Microsoft.FSharp.Core.float`1", "System.Double"
    "Microsoft.FSharp.Core.decimal`1", "System.Decimal"
  ]

/// The BCL full name of a type (e.g. "System.Int32" for <c>int</c>), if it has one.
let typeFullName (t: FSharpType) =
  let t = stripAbbreviations t
  if t.HasTypeDefinition then
    t.TypeDefinition.TryFullName
    |> Option.map (fun n -> measureTypes |> Map.tryFind n |> Option.defaultValue n)
  else None
