/// The SafetyFirst rules. Each rule looks at one call in the typed tree and returns a finding
/// when the call can throw (or silently lose information). The rules don't depend on
/// FSharp.Analyzers.SDK, so they can be tested and reused apart from it.
module SafetyFirst.Analyzers.Rules

open FSharp.Compiler.Symbols
open FSharp.Compiler.Text
open SafetyFirst.Analyzers.Symbols

/// One call found in the typed tree.
type Call =
  { Range: range
    Member: FSharpMemberOrFunctionOrValue
    Args: FSharpExpr list }

type Rule =
  { Code: string
    Name: string
    Description: string }

type Finding =
  { Rule: Rule
    Message: string
    Range: range }

let partialFunctionRule =
  { Code = "SF0001"
    Name = "PartialFunction"
    Description = "A FSharp.Core or BCL function that throws for some of its inputs, where SafetyFirst has a total alternative." }

let optionValueRule =
  { Code = "SF0002"
    Name = "OptionValue"
    Description = "Getting the value out of an option or voption with .Value or Option.get, which throws on None." }

let indexingRule =
  { Code = "SF0003"
    Name = "CollectionIndexing"
    Description = "Indexing into a collection (xs[i], xs.[i], dict[key]), which throws when the index or key isn't there." }

let narrowingConversionRule =
  { Code = "SF0004"
    Name = "NarrowingConversion"
    Description = "A numeric conversion (int, float, byte, ...) that can overflow, truncate or throw. Widening conversions are allowed." }

let allRules = [ partialFunctionRule; optionValueRule; indexingRule; narrowingConversionRule ]

let private finding rule range message = Some { Rule = rule; Message = message; Range = range }

// ---------------------------------------------------------------------------
// SF0001: PARTIAL FUNCTIONS
// THE SAME FUNCTIONS (AND SUGGESTIONS) THAT SafetyFirst.Strict SHADOWED.
// ---------------------------------------------------------------------------

let private collectionsNamespace = "Microsoft.FSharp.Collections"

let private safeAndPrime m f = sprintf "%s.%sSafe or %s.%s'" m f m f

let private partialCollectionFunctions =
  let common m =
    [ "average", safeAndPrime m "average"
      "averageBy", safeAndPrime m "averageBy"
      "chunkBySize", sprintf "%s.chunkBySize' or %s.chunksOf" m m
      "exactlyOne", safeAndPrime m "exactlyOne"
      "find", safeAndPrime m "find"
      "findBack", safeAndPrime m "findBack"
      "findIndex", safeAndPrime m "findIndex"
      "findIndexBack", safeAndPrime m "findIndexBack"
      "head", safeAndPrime m "head"
      "item", safeAndPrime m "item"
      "last", safeAndPrime m "last"
      "max", safeAndPrime m "max"
      "maxBy", safeAndPrime m "maxBy"
      "min", safeAndPrime m "min"
      "minBy", safeAndPrime m "minBy"
      "pick", safeAndPrime m "pick"
      "reduce", sprintf "%s.reduce' or %s.fold" m m
      "reduceBack", sprintf "%s.reduceBack' or %s.foldBack" m m
      "skip", sprintf "%s.skip' or %s.skipLenient" m m
      "splitInto", sprintf "%s.splitInto' or %s.splitIntoN" m m
      "tail", safeAndPrime m "tail"
      "take", sprintf "%s.take' or %s.truncate" m m
      "windowed", sprintf "%s.windowed' or %s.window" m m ]

  // FUNCTIONS OVER TWO OR THREE COLLECTIONS THAT MUST HAVE THE SAME LENGTH.
  // Seq DOESN'T HAVE THESE PROBLEMS: ITS VERSIONS TRUNCATE TO THE SHORTEST.
  let sameLength m =
    [ for f in [ "fold2"; "foldBack2"; "forall2"; "iter2"; "iteri2"; "map2"; "mapi2"; "map3"; "splitAt"; "zip"; "zip3" ] ->
        f, safeAndPrime m f ]

  let others =
    [ ("Array", "sub"), safeAndPrime "Array" "sub"
      ("Map", "find"), "Map.tryFind or Map.find'"
      ("Map", "findKey"), "Map.tryFindKey"
      ("Map", "pick"), "Map.tryPick"
      ("Set", "maxElement"), "Set.maxElement' or Set.tryMaxElement"
      ("Set", "minElement"), "Set.minElement' or Set.tryMinElement" ]

  [ for m in [ "List"; "Array"; "Seq" ] do
      let fs = if m = "Seq" then common m else common m @ sameLength m
      for f, suggestion in fs -> (m, f), suggestion ]
  @ others
  |> Map.ofList

let private parseableTypes =
  set [ "System.Byte"; "System.Int16"; "System.Int32"; "System.Int64"; "System.Single"; "System.Double"; "System.DateTime" ]

let checkPartialFunction (call: Call) =
  let mfv = call.Member
  let moduleName =
    mfv.DeclaringEntity
    |> Option.filter (fun e -> e.IsFSharpModule && e.AccessPath = collectionsNamespace)
    |> Option.map (fun e -> e.LogicalName.Replace("Module", ""))

  match moduleName with
  | Some m ->
    match partialCollectionFunctions |> Map.tryFind (m, mfv.LogicalName) with
    | Some suggestion ->
      finding partialFunctionRule call.Range (sprintf "%s.%s is a partial function. Use %s instead." m mfv.LogicalName suggestion)
    | None -> None
  | None ->
    match declaringFullName mfv with
    | Some t when mfv.LogicalName = "Parse" && parseableTypes.Contains t ->
      let shortName = t.Replace("System.", "")
      finding partialFunctionRule call.Range (sprintf "%s.Parse throws on bad input. Use %s.TryParse instead." shortName shortName)
    | _ -> None

// ---------------------------------------------------------------------------
// SF0002: .Value ON AN OPTION
// ---------------------------------------------------------------------------

let private optionTypes =
  set [ "Microsoft.FSharp.Core.FSharpOption`1"; "Microsoft.FSharp.Core.FSharpValueOption`1" ]

let private optionAdvice =
  "Pattern match on it, use Option.defaultValue or Option.defaultWith, or use Option.unless \"why it can't be None\" to fail with context."

let checkOptionValue (call: Call) =
  let mfv = call.Member
  if isPropertyGetter "Value" mfv && (declaringFullName mfv |> Option.exists optionTypes.Contains) then
    finding optionValueRule call.Range ("Getting .Value from an option throws on None. " + optionAdvice)
  elif isModuleFunction "Microsoft.FSharp.Core" "Option" "get" mfv then
    finding optionValueRule call.Range ("Option.get throws on None. " + optionAdvice)
  elif isModuleFunction "Microsoft.FSharp.Core" "ValueOption" "get" mfv then
    finding optionValueRule call.Range ("ValueOption.get throws on ValueNone. " + optionAdvice)
  else None

// ---------------------------------------------------------------------------
// SF0003: COLLECTION INDEXING
// ---------------------------------------------------------------------------

// ARRAY AND STRING INDEXING IS TYPE-CHECKED INTO CALLS TO THESE INTRINSICS.
let private intrinsicIndexers =
  set [ "GetArray"; "GetArray2D"; "GetArray3D"; "GetArray4D"
        "SetArray"; "SetArray2D"; "SetArray3D"; "SetArray4D"
        "GetString" ]

// TYPES WHOSE Item INDEXER THROWS WHEN THE INDEX OR KEY ISN'T THERE.
let private indexedTypes =
  set [ "Microsoft.FSharp.Collections.FSharpList`1"
        "Microsoft.FSharp.Collections.FSharpMap`2"
        "System.Collections.Generic.List`1"
        "System.Collections.Generic.Dictionary`2"
        "System.Collections.Generic.SortedDictionary`2"
        "System.Collections.Generic.IList`1"
        "System.Collections.Generic.IReadOnlyList`1"
        "System.Collections.Generic.IDictionary`2"
        "System.Collections.Generic.IReadOnlyDictionary`2" ]

let private indexingAdvice =
  "Use a total lookup instead, e.g. Array.tryItem, List.tryItem, Map.tryFind, Dictionary.tryFind, or a NonEmpty collection's head."

let checkIndexing (call: Call) =
  let mfv = call.Member
  // THE TYPE CHECKER ALSO LOWERS SAFE CODE INTO GetArray CALLS: `for x in arr do` (WHOSE CALL STARTS AT `in`,
  // NOT AT THE ARRAY) AND ARRAY PATTERNS LIKE `[| a; b |]` (WHOSE CALL HAS THE SAME RANGE AS THE ARRAY).
  // A CALL WRITTEN AS AN INDEXER STARTS WHERE ITS COLLECTION STARTS AND RUNS PAST IT, TO THE INDEX.
  let writtenByUser =
    match call.Args with
    | collection :: _ ->
      collection.Range.Start = call.Range.Start
      && Position.posLt collection.Range.End call.Range.End
    | [] -> false
  let isIntrinsic =
    intrinsicIndexers.Contains mfv.LogicalName
    && writtenByUser
    && (mfv.DeclaringEntity |> Option.exists (isModule "Microsoft.FSharp.Core.LanguagePrimitives" "IntrinsicFunctions"))
  let isItemGetter =
    isPropertyGetter "Item" mfv && (declaringFullName mfv |> Option.exists indexedTypes.Contains)
  let isStringChars =
    isPropertyGetter "Chars" mfv && declaringFullName mfv = Some "System.String"

  if isIntrinsic || isItemGetter || isStringChars then
    finding indexingRule call.Range ("Indexing throws when the index or key isn't in the collection. " + indexingAdvice)
  else None

// ---------------------------------------------------------------------------
// SF0004: NARROWING CONVERSIONS
// ---------------------------------------------------------------------------

// FOR EACH TARGET TYPE, THE SOURCE TYPES THAT CONVERT TO IT WITHOUT LOSING INFORMATION.
// int64 -> float IS LEFT OUT ON PURPOSE: IT CAN'T OVERFLOW, BUT IT LOSES PRECISION ABOVE 2^53.
let private losslessSources =
  let byte, sbyte, int16, uint16, int32, uint32, int64, uint64, single, double, decimal, char =
    "System.Byte", "System.SByte", "System.Int16", "System.UInt16", "System.Int32", "System.UInt32",
    "System.Int64", "System.UInt64", "System.Single", "System.Double", "System.Decimal", "System.Char"
  Map.ofList [
    byte, set [ byte ]
    sbyte, set [ sbyte ]
    int16, set [ sbyte; byte; int16 ]
    uint16, set [ byte; uint16; char ]
    int32, set [ sbyte; byte; int16; uint16; int32; char ]
    uint32, set [ byte; uint16; uint32; char ]
    int64, set [ sbyte; byte; int16; uint16; int32; uint32; int64; char ]
    uint64, set [ byte; uint16; uint32; uint64; char ]
    single, set [ sbyte; byte; int16; uint16; single; char ]
    double, set [ sbyte; byte; int16; uint16; int32; uint32; single; double; char ]
    decimal, set [ sbyte; byte; int16; uint16; int32; uint32; int64; uint64; decimal; char ]
    char, set [ byte; uint16; char ]
  ]

let private conversionTargets =
  Map.ofList [
    "byte", "System.Byte"; "sbyte", "System.SByte"; "int8", "System.SByte"; "uint8", "System.Byte"
    "int16", "System.Int16"; "uint16", "System.UInt16"
    "int", "System.Int32"; "int32", "System.Int32"; "uint", "System.UInt32"; "uint32", "System.UInt32"
    "int64", "System.Int64"; "uint64", "System.UInt64"
    "float32", "System.Single"; "single", "System.Single"; "float", "System.Double"; "double", "System.Double"
    "decimal", "System.Decimal"; "char", "System.Char"
  ]

// THE CONVERSIONS SafetyFirst ALREADY HAS A tryOf/uncheckedOf PAIR FOR (e.g. Int32.tryOfInt64).
let private safetyFirstConversions =
  Map.ofList [
    "System.Int16", "Int16"; "System.Int32", "Int32"; "System.Int64", "Int64"; "System.Double", "Float"
  ]

// HOW THE MESSAGES NAME EACH TYPE.
let private fsharpNames =
  Map.ofList [
    "System.Byte", "byte"; "System.SByte", "sbyte"; "System.Int16", "int16"; "System.UInt16", "uint16"
    "System.Int32", "int"; "System.UInt32", "uint32"; "System.Int64", "int64"; "System.UInt64", "uint64"
    "System.Single", "float32"; "System.Double", "float"; "System.Decimal", "decimal"; "System.Char", "char"
  ]

let private fsharpName t = fsharpNames |> Map.tryFind t |> Option.defaultValue t

let private hasSafetyFirstConversion target source =
  List.contains target [ "System.Byte"; "System.Int16"; "System.Int32"; "System.Int64" ]
  && safetyFirstConversions.ContainsKey source

let private isConversionFunction (mfv: FSharpMemberOrFunctionOrValue) =
  mfv.DeclaringEntity
  |> Option.exists (fun e ->
    isModule "Microsoft.FSharp.Core" "Operators" e
    || isModule "Microsoft.FSharp.Core.Operators" "Checked" e)

let checkNarrowingConversion (call: Call) =
  let mfv = call.Member
  match conversionTargets |> Map.tryFind mfv.LogicalName, call.Args with
  | Some target, [ arg ] when isConversionFunction mfv ->
    let argType = arg.Type
    let isEnum = argType.HasTypeDefinition && argType.TypeDefinition.IsEnum
    match typeFullName argType with
    | _ when isEnum -> None
    | Some "System.String" ->
      let shortName = target.Replace("System.", "")
      finding narrowingConversionRule call.Range
        (sprintf "%s parses a string and throws on bad input. Use %s.TryParse instead." mfv.LogicalName shortName)
    | Some source when losslessSources |> Map.tryFind target |> Option.exists (fun ok -> ok.Contains source) -> None
    | Some source when losslessSources.ContainsKey source ->
      let shortTarget = target.Replace("System.", "")
      let advice =
        if hasSafetyFirstConversion target source then
          sprintf " Use %s.tryOf%s, or %s.uncheckedOf%s if wrapping around is what you want." shortTarget safetyFirstConversions.[source] shortTarget safetyFirstConversions.[source]
        else ""
      finding narrowingConversionRule call.Range
        (sprintf "Converting from %s to %s can overflow, lose precision or throw.%s" (fsharpName source) (fsharpName target) advice)
    // A GENERIC TYPE PARAMETER (e.g. INSIDE AN INLINE FUNCTION) OR A TYPE WITH ITS OWN op_Explicit:
    // WE CAN'T TELL WHETHER IT NARROWS, SO DON'T WARN.
    | _ -> None
  | _ -> None

let allChecks = [ checkPartialFunction; checkOptionValue; checkIndexing; checkNarrowingConversion ]

/// Runs every rule on one call.
let check (call: Call) = allChecks |> List.choose (fun f -> f call)
