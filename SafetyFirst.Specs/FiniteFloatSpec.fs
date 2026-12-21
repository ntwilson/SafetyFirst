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

// THE CHECKED OPERATORS CAN'T BE QUOTED (NO WITNESS METHODS ON FSHARP.CORE 4.5), SO THESE SPECS EVALUATE THEM OUTSIDE <@ @>
let private raisesFrom<'e when 'e :> exn> (f: unit -> FiniteFloat) =
  let raised = try f () |> ignore; false with :? 'e -> true
  test <@ raised @>

[<Test>]
let ``checked operators follow float arithmetic and precedence`` () =
  let actual = [ ff 1.0 +! ff 2.0 *! ff 3.0; ff 10.0 -! ff 4.0 /! ff 2.0 ]
  test <@ actual = [ ff 7.0; ff 8.0 ] @>

[<Test>]
let ``checked operators accept a float on either side`` () =
  let actual = [ ff 1.5 *! 2.0; 2.0 *! ff 1.5; 1.0 -! ff 3.0; ff 1.0 /! 4.0 ]
  test <@ actual = [ ff 3.0; ff 3.0; ff -2.0; ff 0.25 ] @>

[<Test>]
let ``checked operators throw when the result is not finite`` () =
  raisesFrom<System.OverflowException> (fun () -> ff 1e308 +! ff 1e308)
  raisesFrom<System.OverflowException> (fun () -> ff -1e308 -! 1e308)
  raisesFrom<System.OverflowException> (fun () -> ff 1e200 *! ff 1e200)
  raisesFrom<System.OverflowException> (fun () -> ff 1e308 /! 1e-10)
  raisesFrom<System.DivideByZeroException> (fun () -> ff 1.0 /! ff 0.0)
  raisesFrom<System.DivideByZeroException> (fun () -> ff 0.0 /! 0.0)
  raisesFrom<System.ArgumentException> (fun () -> ff 1.0 +! nan)
  raisesFrom<System.ArgumentException> (fun () -> infinity *! ff 1.0)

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
  let actual = [ 2R **! 3R; 2R **! 0.5; 2.0 **! -1R; 2R *! 3R **! 2R ]
  test <@ actual = [ 8R; ff (sqrt 2.0); ff 0.5; 18R ] @>
  // 2 ** (3 ** 2) = 512, (2 ** 3) ** 2 = 64
  let chained = 2R **! 3R **! 2R
  test <@ chained = 512R @>

[<Test>]
let ``checked exponentiation throws when the result is not finite`` () =
  raisesFrom<System.ArithmeticException> (fun () -> -8R **! (1.0 / 3.0))
  raisesFrom<System.DivideByZeroException> (fun () -> 0R **! -1R)
  raisesFrom<System.OverflowException> (fun () -> 10R **! 400R)
  raisesFrom<System.ArgumentException> (fun () -> 2R **! nan)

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

[<Test>]
let ``checked operators accept two plain floats`` () =
  let actual = [ 1.5 +! 2.0; 1.0 -! 3.0; 1.5 *! 2.0; 1.0 /! 4.0; 2.0 **! 3.0 ]
  test <@ actual = [ ff 3.5; ff -2.0; ff 3.0; ff 0.25; 8R ] @>
  // 1 + 2 * 3 = 7, and the FiniteFloat * float intermediate keeps chaining
  let chained = 1.0 +! 2.0 *! 3.0
  test <@ chained = 7R @>
  raisesFrom<System.OverflowException> (fun () -> 1e308 +! 1e308)
  raisesFrom<System.DivideByZeroException> (fun () -> 1.0 /! 0.0)
  raisesFrom<System.ArithmeticException> (fun () -> -8.0 **! (1.0 / 3.0))
  raisesFrom<System.ArgumentException> (fun () -> nan -! 1.0)
  raisesFrom<System.ArgumentException> (fun () -> 1.0 *! infinity)

[<Test>]
let ``checked operators infer their operand types from context`` () =
  // AN UNANNOTATED OPERAND DEFAULTS TO float, SO addOne ACCEPTS ONLY FLOATS
  let addOne x = x +! 1.0
  let addOneTo (x: ffloat) = x +! 1.0
  let total = [ 1R; 2R; 3R ] |> List.reduce (+!)
  test <@ addOne 2.0 = 3R && addOneTo 2R = 3R && total = 6R @>

// ? OPERATORS DISABLED UNTIL WE COMMIT TO SHIPPING THEM
// [<Test>]
// let ``option operators chain with float precedence`` () =
  // // 6 + 4 / 6 - 1 = 17 / 3, and 2 ** (3 ** 2) = 512
  // let actual = [ 6.0 +? 4.0 /? 6.0 -? 1.0; 1.0 +? 2.0 *? 3.0; 2.0 **? 3.0 **? 2.0 ]
  // test <@ actual = [ Some (ff (6.0 + 4.0 / 6.0 - 1.0)); Some 7R; Some 512R ] @>

// [<Test>]
// let ``option operators accept every combination of operand types`` () =
  // let floatOpt : float option = Some 2.0
  // let ffloatOpt : ffloat option = Some 2R
  // let actual =
    // [ 3.0 *? 2.0; 3.0 *? 2R; 3.0 *? floatOpt; 3.0 *? ffloatOpt
      // 3R *? 2.0; 3R *? 2R; 3R *? floatOpt; 3R *? ffloatOpt
      // Some 3.0 *? 2.0; Some 3.0 *? 2R; Some 3.0 *? floatOpt; Some 3.0 *? ffloatOpt
      // Some 3R *? 2.0; Some 3R *? 2R; Some 3R *? floatOpt; Some 3R *? ffloatOpt ]
  // test <@ actual = List.replicate 16 (Some 6R) @>

// [<Test>]
// let ``option operators accept value options`` () =
  // let floatVOpt : float voption = ValueSome 2.0
  // let ffloatVOpt : ffloat voption = ValueSome 2R
  // let actual = [ 3.0 *? floatVOpt; ffloatVOpt *? 3R; floatVOpt *? Some 3.0; Some 3R *? ffloatVOpt; floatVOpt *? ffloatVOpt +? 2.0 ]
  // test <@ actual = List.replicate 5 (Some 6R) @>

// [<Test>]
// let ``option operators return None instead of throwing`` () =
  // let actual =
    // [ 1e308 +? 1e308 /? 1.0 -? 3.0
      // 1.0 /? 0.0 +? 5.0
      // 0.0 /? 0.0
      // -8.0 **? (1.0 / 3.0)
      // 0.0 **? -1.0
      // nan +? 1.0
      // 1R -? infinity
      // (None: ffloat option) +? 1.0
      // Some nan *? 2R
      // (ValueNone: float voption) +? 1.0
      // 2R *? (ValueNone: ffloat voption)
      // ValueSome infinity -? Some 1R ]
  // test <@ actual = List.replicate 12 None @>

// module ValueOptionOperators =
  // open SafetyFirst.Numbers.ValueOptionOperators

  // [<Test>]
  // let ``value option operators shadow the option operators`` () =
    // // 6 + 4 / 6 - 1 = 17 / 3
    // let actual = [ 6.0 +? 4.0 /? 6.0 -? 1.0; Some 3.0 *? ValueSome 2R; 2R **? 3.0 ]
    // test <@ actual = [ ValueSome (ff (6.0 + 4.0 / 6.0 - 1.0)); ValueSome 6R; ValueSome 8R ] @>

  // [<Test>]
  // let ``value option operators return ValueNone instead of throwing`` () =
    // let actual = [ 1e308 +? 1e308 -? 3.0; 1.0 /? 0.0; nan *? 2R; (None: ffloat option) -? 1.0; (ValueNone: float voption) **? 2.0 ]
    // test <@ actual = List.replicate 5 ValueNone @>
