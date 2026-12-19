module SafetyFirst.Analyzers.Specs.ParsingConversionSpec

open NUnit.Framework
open Swensen.Unquote
open SafetyFirst.Analyzers

let private findings = Check.findings Rules.checkParsingConversion

[<Test>]
let ``warns on converting from a string`` () =
  let source = """
let s = "3"
let a = int "3"
let b = float "3.5"
let c = decimal s
let d = Checked.int s
"""
  test <@ findings source = [ for line in 3 .. 6 -> "SF0005", line ] @>

[<Test>]
let ``doesn't warn on converting from a number`` () =
  let source = """
let a = int 2.5
let b = byte 300
let c = float 3
"""
  test <@ findings source = [] @>
