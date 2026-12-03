module SafetyFirst.Specs.FiniteFloatSpec

open NUnit.Framework
open Swensen.Unquote

open SafetyFirst
open SafetyFirst.Numbers

let private classify = function
  | Finite (FiniteFloat f) -> sprintf "finite %g" f
  | PositiveInfinity -> "+inf"
  | NegativeInfinity -> "-inf"
  | NaN -> "nan"

[<Test>]
let ``classifies every kind of float`` () =
  test <@ classify 1.5 = "finite 1.5" @>
  test <@ classify -0.0 = "finite -0" @>
  test <@ classify System.Double.MaxValue = "finite 1.79769e+308" @>
  test <@ classify infinity = "+inf" @>
  test <@ classify -infinity = "-inf" @>
  test <@ classify nan = "nan" @>

[<Test>]
let ``verify accepts only finite values`` () =
  test <@ FiniteFloat.verify 2.0 |> Option.map (fun (FiniteFloat f) -> f) = Some 2.0 @>
  test <@ [ nan; infinity; -infinity ] |> List.map FiniteFloat.verify = [ None; None; None ] @>

[<Test>]
let ``assume throws on non-finite values`` () =
  test <@ (let (FiniteFloat f) = FiniteFloat.assume 3.0 in f) = 3.0 @>
  raises<System.ArgumentException> <@ FiniteFloat.assume nan @>
  raises<System.ArgumentException> <@ FiniteFloat.assume infinity @>

[<Test>]
let ``tryParse rejects strings that parse to non-finite floats`` () =
  test <@ FiniteFloat.tryParse "1.25" = Some (FiniteFloat.assume 1.25) @>
  test <@ FiniteFloat.tryParse "1e-3" = Some (FiniteFloat.assume 0.001) @>
  test <@ FiniteFloat.tryParse "abc" = None @>
  test <@ FiniteFloat.tryParse "NaN" = None @>
  test <@ FiniteFloat.tryParse "Infinity" = None @>
  test <@ FiniteFloat.tryParse "-Infinity" = None @>
  // OVERFLOW IS INFINITY ON .NET CORE 3+ AND A PARSE FAILURE ON .NET FRAMEWORK; NONE EITHER WAY
  test <@ FiniteFloat.tryParse "1e400" = None @>

[<Test>]
let ``equality and ordering are total`` () =
  let one = FiniteFloat.assume 1.0
  let two = FiniteFloat.assume 2.0
  test <@ [ one ] = [ one ] @>
  test <@ List.max [ one; two ] = two && List.max [ two; one ] = two @>
  test <@ Set.ofList [ one; one; two ] |> Set.count = 2 @>
  test <@ List.sort [ two; one ] = [ one; two ] @>

let private ff = FiniteFloat.assume
let private value (FiniteFloat f) = f

[<Test>]
let ``checked operators follow float arithmetic and precedence`` () =
  test <@ ff 1.0 +! ff 2.0 *! ff 3.0 = ff 7.0 @>
  test <@ ff 10.0 -! ff 4.0 /! ff 2.0 = ff 8.0 @>

[<Test>]
let ``checked operators accept a float on either side`` () =
  test <@ ff 1.5 *! 2.0 = ff 3.0 @>
  test <@ 2.0 *! ff 1.5 = ff 3.0 @>
  test <@ 1.0 -! ff 3.0 = ff -2.0 @>
  test <@ ff 1.0 /! 4.0 = ff 0.25 @>

[<Test>]
let ``checked operators throw when the result is not finite`` () =
  raises<System.OverflowException> <@ ff 1e308 +! ff 1e308 @>
  raises<System.OverflowException> <@ ff -1e308 -! 1e308 @>
  raises<System.OverflowException> <@ ff 1e200 *! ff 1e200 @>
  raises<System.OverflowException> <@ ff 1e308 /! 1e-10 @>
  raises<System.DivideByZeroException> <@ ff 1.0 /! ff 0.0 @>
  raises<System.DivideByZeroException> <@ ff 0.0 /! 0.0 @>
  raises<System.ArgumentException> <@ ff 1.0 +! nan @>
  raises<System.ArgumentException> <@ infinity *! ff 1.0 @>

[<Test>]
let ``sum is checked`` () =
  test <@ FiniteFloat.trySum [ ff 1.0; ff 2.5 ] = Some (ff 3.5) @>
  test <@ FiniteFloat.trySum [] = Some (ff 0.0) @>
  test <@ FiniteFloat.trySum [ ff 1e308; ff 1e308 ] = None @>
  test <@ FiniteFloat.unsafeSum [ ff 1.0; ff 2.5 ] = ff 3.5 @>
  raises<System.OverflowException> <@ FiniteFloat.unsafeSum [ ff 1e308; ff 1e308 ] @>

[<Test>]
let ``average of a NonEmpty is total`` () =
  test <@ FiniteFloat.average (List.NonEmpty.create (ff 1.0) [ ff 2.0; ff 6.0 ]) = ff 3.0 @>
  // (1e308 + 1e308 + 1e308) / 3 = 1e308, though the sum overflows
  test <@ FiniteFloat.average (List.NonEmpty.create (ff 1e308) [ ff 1e308; ff 1e308 ]) |> value |> fun m -> abs (m - 1e308) < 1e293 @>
  test <@ FiniteFloat.average (List.NonEmpty.create (ff System.Double.MaxValue) [ ff System.Double.MaxValue ]) = ff System.Double.MaxValue @>
  test <@ FiniteFloat.average (List.NonEmpty.create (ff -1e308) [ ff -1e308 ]) = ff -1e308 @>

[<Test>]
let ``average of a seq fails only when empty`` () =
  test <@ FiniteFloat.tryAverage [ ff 2.0; ff 4.0 ] = Some (ff 3.0) @>
  test <@ FiniteFloat.tryAverage [ ff 1e308; ff 1e308 ] = Some (ff 1e308) @>
  test <@ FiniteFloat.tryAverage [] = None @>
  test <@ match FiniteFloat.average' [] with Error (SafetyFirst.SeqIsEmpty _) -> true | _ -> false @>

[<Test>]
let ``ffloat and FFloat are aliases for FiniteFloat`` () =
  let x : ffloat = ff 1.5
  let y = FFloat.assume 1.5
  test <@ x = y && (let (FFloat f) = x in f) = 1.5 @>
  test <@ FFloat.verify nan = None && FFloat.tryParse "2" = Some (ff 2.0) @>
  test <@ FFloat.tryAverage [ ff 1.0; ff 3.0 ] = Some (ff 2.0) @>
  test <@ FFloat.average (List.NonEmpty.create (ff 1.0) [ ff 3.0 ]) = ff 2.0 @>
  test <@ FFloat.trySum [ ff 1e308; ff 1e308 ] = None @>
  raises<System.ArgumentException> <@ ff infinity @>

[<Test>]
let ``standard operators return a float and chain`` () =
  let x = ff 1.5
  test <@ x + x = 3.0 && x - 0.5 = 1.0 && 2.0 * x = 3.0 && x / x = 1.0 && x % ff 1.0 = 0.5 @>
  test <@ x + x + x = 4.5 @>
  test <@ ff 1e308 + ff 1e308 = infinity @>
  test <@ ff 1.0 / ff 0.0 = infinity @>
  test <@ System.Double.IsNaN (ff 1.0 % ff 0.0) @>

[<Test>]
let ``negation stays finite`` () =
  test <@ -(ff 2.0) = ff -2.0 @>
  test <@ -(ff System.Double.MaxValue) = ff -System.Double.MaxValue @>

[<Test>]
let ``converts implicitly to the identical float at method arguments`` () =
  let bits (f: float) = System.BitConverter.DoubleToInt64Bits f
  let edgeCases = [ 1.5; 0.0; -0.0; System.Double.Epsilon; System.Double.MaxValue; System.Double.MinValue ]
  // DOUBLETOINT64BITS ONLY TAKES A FLOAT, SO PASSING ff f COMPILES ONLY VIA op_Implicit
  test <@ edgeCases |> List.forall (fun f -> System.BitConverter.DoubleToInt64Bits (ff f) = bits f) @>

[<Test>]
let ``R literals create a FiniteFloat`` () =
  test <@ 0R = ff 0.0 && 1R = ff 1.0 && 5R = ff 5.0 && -5R = ff -5.0 @>
  test <@ 5000000000R = ff 5e9 && 100000000000000000000R = ff 1e20 @>
  raises<System.Exception> <@ 1111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111111R @>

[<Test>]
let ``checked exponentiation binds and associates like **`` () =
  test <@ 2R **! 3R = 8R && 2R **! 0.5 = ff (sqrt 2.0) && 2.0 **! -1R = ff 0.5 @>
  test <@ 2R *! 3R **! 2R = 18R @>
  // 2 ** (3 ** 2) = 512, (2 ** 3) ** 2 = 64
  test <@ 2R **! 3R **! 2R = 512R @>

[<Test>]
let ``checked exponentiation throws when the result is not finite`` () =
  raises<System.ArithmeticException> <@ -8R **! (1.0 / 3.0) @>
  raises<System.DivideByZeroException> <@ 0R **! -1R @>
  raises<System.OverflowException> <@ 10R **! 400R @>
  raises<System.ArgumentException> <@ 2R **! nan @>

[<Test>]
let ``formats like the underlying float`` () =
  let inv = System.Globalization.CultureInfo.InvariantCulture
  test <@ (ff 1.5).ToString () = (1.5).ToString () @>
  test <@ (ff 3.14159 :> System.IFormattable).ToString ("F2", inv) = "3.14" @>
  test <@ System.String.Format (inv, "{0:G3}", ff 1234.5) = "1.23E+03" @>
  test <@ $"{(ff 3.14159):F2}" = "3.14" @>
  test <@ $"{ff 1234.5:G3}" = "1.23E+03" @>
  test <@ sprintf "%O" (ff -0.5) = (-0.5).ToString () @>

[<Test>]
let ``Value exposes the float for typed format specifiers`` () =
  test <@ $"%.2f{(ff 3.14159).Value}" = "3.14" @>
  test <@ $"%g{(ff -0.5).Value}" = "-0.5" @>
