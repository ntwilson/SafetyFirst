module SafetyFirst.Analyzers.Specs.OptionValueSpec

open NUnit.Framework
open Swensen.Unquote
open SafetyFirst.Analyzers

let private findings = Check.findings Rules.checkOptionValue

[<Test>]
let ``warns on .Value and get for options and voptions`` () =
  let source = """
let o = Some 3
let a = o.Value
let b = Option.get o
let c = (ValueSome 3).Value
let d = ValueOption.get (ValueSome 3)
"""
  test <@ findings source = [ "SF0002", 3; "SF0002", 4; "SF0002", 5; "SF0002", 6 ] @>

[<Test>]
let ``doesn't warn on total ways to get the value out`` () =
  let source = """
let o = Some 3
let a = Option.defaultValue 0 o
let b = match o with Some x -> x | None -> 0
let c = o.IsSome
"""
  test <@ findings source = [] @>
