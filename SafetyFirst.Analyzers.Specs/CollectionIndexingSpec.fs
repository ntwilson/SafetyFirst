module SafetyFirst.Analyzers.Specs.CollectionIndexingSpec

open NUnit.Framework
open Swensen.Unquote
open SafetyFirst.Analyzers

let private findings = Check.findings Rules.checkIndexing

[<Test>]
let ``warns on indexing into arrays, lists, strings, maps and dictionaries`` () =
  let source = """
let arr = [| 1; 2; 3 |]
let xs = [ 1; 2; 3 ]
let s = "abc"
let m = Map.ofList [ 1, "a" ]
let d = System.Collections.Generic.Dictionary<int, string>()
let r = ResizeArray [ 1 ]
let a1 = arr.[0]
let a2 = arr[1]
let l1 = xs[0]
let s1 = s[0]
let m1 = m[1]
let d1 = d[1]
let r1 = r[0]
arr[0] <- 5
let grid = Array2D.zeroCreate<int> 2 2
let g1 = grid[0, 1]
"""
  test <@ findings source = [ for line in 8 .. 15 -> "SF0003", line ] @ [ "SF0003", 17 ] @>

[<Test>]
let ``doesn't warn on the indexing that the compiler generates for loops and patterns`` () =
  let source = """
let arr = [| 1; 2; 3 |]
let total =
  let mutable t = 0
  for x in arr do t <- t + x
  for x in [ 1; 2 ] do t <- t + x
  for c in "abc" do t <- t + int c
  t
let doubled = [| for x in arr -> x * 2 |]
let sum3 = match arr with [| a; b; c |] -> a + b + c | _ -> 0
"""
  test <@ findings source = [] @>
