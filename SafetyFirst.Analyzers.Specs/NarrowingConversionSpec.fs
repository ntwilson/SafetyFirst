module SafetyFirst.Analyzers.Specs.NarrowingConversionSpec

open NUnit.Framework
open Swensen.Unquote
open SafetyFirst.Analyzers

let private findings = Check.findings Rules.checkNarrowingConversion

[<Test>]
let ``doesn't warn on widening conversions`` () =
  let source = """
let i16 = 1s
let i32 = 1
let i64 = 1L
let f32 = 1.5f
let a = float i32
let b = int64 i32
let c = int i16
let d = float f32
let e = decimal i64
let f = int 'a'
let g = float32 i16
let h = int i32
"""
  test <@ findings source = [] @>

[<Test>]
let ``warns on narrowing conversions`` () =
  let source = """
let i32 = 1
let i64 = 1L
let f = 1.5
let dec = 1.5M
let a = int f
let b = int i64
let c = byte i32
let d = float32 f
let e = int dec
let g = char i32
let h = Checked.int i64
let i = uint32 i32
"""
  test <@ findings source = [ for line in 6 .. 13 -> "SF0004", line ] @>

[<Test>]
let ``warns on converting from a string`` () =
  let source = """
let a = int "3"
let b = float "3.5"
"""
  test <@ findings source = [ "SF0004", 2; "SF0004", 3 ] @>

[<Test>]
let ``warns on narrowing a value with units of measure`` () =
  let source = """
[<Measure>] type m
let distance = 1.5<m>
let a = int distance
"""
  test <@ findings source = [ "SF0004", 4 ] @>

[<Test>]
let ``doesn't warn on widening or stripping units of measure`` () =
  let source = """
[<Measure>] type m
let a = float 1.5<m>
let b = float 1.5f<m>
let c = float 3<m>
let d = int64 3<m>
let e = decimal 3<m>
let f = int 3<m>
"""
  test <@ findings source = [] @>

[<Test>]
let ``doesn't warn when it can't tell the source type`` () =
  let source = """
type E = A = 1 | B = 2
let a = int E.A
let inline toInt (x: ^a) = int x
"""
  test <@ findings source = [] @>
