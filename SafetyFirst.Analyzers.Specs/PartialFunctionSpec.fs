module SafetyFirst.Analyzers.Specs.PartialFunctionSpec

open NUnit.Framework
open Swensen.Unquote
open SafetyFirst.Analyzers

let private findings = Check.findings Rules.checkPartialFunction

[<Test>]
let ``warns on the partial functions that SafetyFirst.Strict shadowed`` () =
  let source = """
let a = List.head [1]
let b = [1; 2] |> List.reduce (+)
let c = Array.zip [| 1 |] [| 2 |]
let d = Seq.item 3 (seq { 1; 2 })
let e = Map.find 1 (Map.ofList [ 1, "a" ])
let f = Set.maxElement (set [ 1 ])
let g = System.Int32.Parse "3"
let h = System.DateTime.Parse "2020-01-01"
"""
  test <@ findings source = [ for line in 2 .. 9 -> "SF0001", line ] @>

[<Test>]
let ``warns on partial functions passed as values`` () =
  let source = """
let a = [ [ 1 ] ] |> List.map List.head
let f xs = xs |> Array.max
"""
  test <@ findings source = [ "SF0001", 2; "SF0001", 3 ] @>

[<Test>]
let ``doesn't warn on total functions`` () =
  let source = """
let a = List.tryHead [ 1 ]
let b = List.map id [ 1 ]
let c = Seq.zip [ 1 ] [ 2 ]
let d = Map.tryFind 1 (Map.ofList [ 1, "a" ])
"""
  test <@ findings source = [] @>
