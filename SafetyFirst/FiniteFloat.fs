namespace SafetyFirst.Numbers

open System
open SafetyFirst
open SafetyFirst.ErrorTypes

/// <summary>
/// A float that is neither NaN nor infinite.  Unlike <c>float</c>, equality and ordering are total, so it
/// can be used as a <c>Set</c> element or <c>Map</c> key, and <c>max</c>/<c>min</c>/sorting are well-defined.
/// Finite inputs can still produce non-finite results (e.g., <c>1e308 + 1e308</c>), so <c>+</c>, <c>-</c>, <c>*</c>,
/// <c>/</c> and <c>%</c> return a <c>float</c>.  The checked operators <c>+!</c>, <c>-!</c>, <c>*!</c>, <c>/!</c> and
/// <c>**!</c> return a <c>FiniteFloat</c> and THROW instead, even when both operands are plain floats.  None of these
/// operators can be used inside quotations, such as Unquote's <c>&lt;@ @&gt;</c>.  Write literals of whole numbers as <c>5R</c>.
/// </summary>
// WHEN RE-ENABLING THE ? OPERATORS, ADD TO THE SUMMARY: <c>+?</c>, <c>-?</c>, <c>*?</c>, <c>/?</c> and <c>**?</c> return a
// <c>FiniteFloat option</c> instead, and also accept (value) options, so whole expressions like <c>a +? b /? c</c> chain.
[<Struct>]
type FiniteFloat = private FiniteFloat of float with

  static member private Checked (op: string) (a: float) (b: float) (result: float) =
    if Double.IsNaN result || Double.IsInfinity result
    then raise (OverflowException (sprintf "%g %s %g is not finite" a op b))
    else FiniteFloat result

  static member private Operand (f: float) =
    if Double.IsNaN f || Double.IsInfinity f
    then invalidArg "f" (sprintf "Expecting a finite operand, but got %g" f)
    else f

  /// <summary>Addition that THROWS an OverflowException if the result is not finite.</summary>
  static member (+!) (FiniteFloat a, FiniteFloat b) = FiniteFloat.Checked "+" a b (a + b)
  /// <summary>Addition that THROWS an OverflowException if the result is not finite, or an ArgumentException if <c>b</c> isn't finite.</summary>
  static member (+!) (FiniteFloat a, b: float) = FiniteFloat.Checked "+" a b (a + FiniteFloat.Operand b)
  /// <summary>Addition that THROWS an OverflowException if the result is not finite, or an ArgumentException if <c>a</c> isn't finite.</summary>
  static member (+!) (a: float, FiniteFloat b) = FiniteFloat.Checked "+" a b (FiniteFloat.Operand a + b)
  /// <summary>Addition that THROWS an OverflowException if the result is not finite, or an ArgumentException if either operand isn't finite.</summary>
  static member (+!) (a: float, b: float) = FiniteFloat.Checked "+" a b (FiniteFloat.Operand a + FiniteFloat.Operand b)

  /// <summary>Subtraction that THROWS an OverflowException if the result is not finite.</summary>
  static member (-!) (FiniteFloat a, FiniteFloat b) = FiniteFloat.Checked "-" a b (a - b)
  /// <summary>Subtraction that THROWS an OverflowException if the result is not finite, or an ArgumentException if <c>b</c> isn't finite.</summary>
  static member (-!) (FiniteFloat a, b: float) = FiniteFloat.Checked "-" a b (a - FiniteFloat.Operand b)
  /// <summary>Subtraction that THROWS an OverflowException if the result is not finite, or an ArgumentException if <c>a</c> isn't finite.</summary>
  static member (-!) (a: float, FiniteFloat b) = FiniteFloat.Checked "-" a b (FiniteFloat.Operand a - b)
  /// <summary>Subtraction that THROWS an OverflowException if the result is not finite, or an ArgumentException if either operand isn't finite.</summary>
  static member (-!) (a: float, b: float) = FiniteFloat.Checked "-" a b (FiniteFloat.Operand a - FiniteFloat.Operand b)

  /// <summary>Multiplication that THROWS an OverflowException if the result is not finite.</summary>
  static member ( *! ) (FiniteFloat a, FiniteFloat b) = FiniteFloat.Checked "*" a b (a * b)
  /// <summary>Multiplication that THROWS an OverflowException if the result is not finite, or an ArgumentException if <c>b</c> isn't finite.</summary>
  static member ( *! ) (FiniteFloat a, b: float) = FiniteFloat.Checked "*" a b (a * FiniteFloat.Operand b)
  /// <summary>Multiplication that THROWS an OverflowException if the result is not finite, or an ArgumentException if <c>a</c> isn't finite.</summary>
  static member ( *! ) (a: float, FiniteFloat b) = FiniteFloat.Checked "*" a b (FiniteFloat.Operand a * b)
  /// <summary>Multiplication that THROWS an OverflowException if the result is not finite, or an ArgumentException if either operand isn't finite.</summary>
  static member ( *! ) (a: float, b: float) = FiniteFloat.Checked "*" a b (FiniteFloat.Operand a * FiniteFloat.Operand b)

  // WITH FINITE OPERANDS, ZERO DIVISORS ARE THE ONLY SOURCE OF NAN, SO THEY GET THEIR OWN EXCEPTION
  static member private Divide (a: float) (b: float) =
    if b = 0.0
    then raise (DivideByZeroException (sprintf "Attempted to divide %g by zero" a))
    else FiniteFloat.Checked "/" a b (a / b)

  /// <summary>Division that THROWS a DivideByZeroException if <c>b</c> is zero, or an OverflowException if the result is not finite.</summary>
  static member (/!) (FiniteFloat a, FiniteFloat b) = FiniteFloat.Divide a b
  /// <summary>Division that THROWS a DivideByZeroException if <c>b</c> is zero, an OverflowException if the result is not finite, or an ArgumentException if <c>b</c> isn't finite.</summary>
  static member (/!) (FiniteFloat a, b: float) = FiniteFloat.Divide a (FiniteFloat.Operand b)
  /// <summary>Division that THROWS a DivideByZeroException if <c>b</c> is zero, an OverflowException if the result is not finite, or an ArgumentException if <c>a</c> isn't finite.</summary>
  static member (/!) (a: float, FiniteFloat b) = FiniteFloat.Divide (FiniteFloat.Operand a) b
  /// <summary>Division that THROWS a DivideByZeroException if <c>b</c> is zero, an OverflowException if the result is not finite, or an ArgumentException if either operand isn't finite.</summary>
  static member (/!) (a: float, b: float) = FiniteFloat.Divide (FiniteFloat.Operand a) (FiniteFloat.Operand b)

  // NO UNCHECKED **: FSHARP.CORE'S ** MUST RETURN THE LEFT OPERAND'S TYPE, SO IT CAN'T RETURN A FLOAT LIKE + DOES
  static member private Power (a: float) (b: float) =
    let result = a ** b
    if Double.IsNaN result
    then raise (ArithmeticException (sprintf "%g ** %g is not a real number" a b))
    elif Double.IsInfinity result && a = 0.0
    then raise (DivideByZeroException (sprintf "Attempted to raise zero to the negative power %g" b))
    else FiniteFloat.Checked "**" a b result

  /// <summary>
  /// Exponentiation that THROWS an ArithmeticException for a negative base with a fractional exponent,
  /// a DivideByZeroException for zero to a negative power, or an OverflowException if the result is not finite.
  /// </summary>
  static member ( **! ) (FiniteFloat a, FiniteFloat b) = FiniteFloat.Power a b
  /// <summary>
  /// Exponentiation that THROWS an ArithmeticException for a negative base with a fractional exponent,
  /// a DivideByZeroException for zero to a negative power, an OverflowException if the result is not finite,
  /// or an ArgumentException if <c>b</c> isn't finite.
  /// </summary>
  static member ( **! ) (FiniteFloat a, b: float) = FiniteFloat.Power a (FiniteFloat.Operand b)
  /// <summary>
  /// Exponentiation that THROWS an ArithmeticException for a negative base with a fractional exponent,
  /// a DivideByZeroException for zero to a negative power, an OverflowException if the result is not finite,
  /// or an ArgumentException if <c>a</c> isn't finite.
  /// </summary>
  static member ( **! ) (a: float, FiniteFloat b) = FiniteFloat.Power (FiniteFloat.Operand a) b
  /// <summary>
  /// Exponentiation that THROWS an ArithmeticException for a negative base with a fractional exponent,
  /// a DivideByZeroException for zero to a negative power, an OverflowException if the result is not finite,
  /// or an ArgumentException if either operand isn't finite.
  /// </summary>
  static member ( **! ) (a: float, b: float) = FiniteFloat.Power (FiniteFloat.Operand a) (FiniteFloat.Operand b)

  // THE FLOAT OVERLOADS LET UNCHECKED EXPRESSIONS CHAIN, SINCE (x + y) + z HAS A FLOAT ON THE LEFT
  static member (+) (FiniteFloat a, FiniteFloat b) = a + b
  static member (+) (FiniteFloat a, b: float) = a + b
  static member (+) (a: float, FiniteFloat b) = a + b
  static member (-) (FiniteFloat a, FiniteFloat b) = a - b
  static member (-) (FiniteFloat a, b: float) = a - b
  static member (-) (a: float, FiniteFloat b) = a - b
  static member (*) (FiniteFloat a, FiniteFloat b) = a * b
  static member (*) (FiniteFloat a, b: float) = a * b
  static member (*) (a: float, FiniteFloat b) = a * b
  static member (/) (FiniteFloat a, FiniteFloat b) = a / b
  static member (/) (FiniteFloat a, b: float) = a / b
  static member (/) (a: float, FiniteFloat b) = a / b
  static member (%) (FiniteFloat a, FiniteFloat b) = a % b
  static member (%) (FiniteFloat a, b: float) = a % b
  static member (%) (a: float, FiniteFloat b) = a % b

  /// <summary>Negation can't leave the finite range, so unlike the binary operators it returns a <c>FiniteFloat</c>.</summary>
  static member (~-) (FiniteFloat a) = FiniteFloat -a

  static member op_Implicit (FiniteFloat f) : float = f

  /// <summary>The underlying float, e.g. for typed format specifiers like <c>$"%.2f{x.Value}"</c>.</summary>
  member this.Value = let (FiniteFloat f) = this in f

  override this.ToString () = let (FiniteFloat f) = this in f.ToString ()

  // Enables .NET format strings like <c>$"{x:F2}"</c>.  Typed specifiers like <c>%g</c> still require a <c>float</c>.
  interface IFormattable with
    member this.ToString (format, provider) = let (FiniteFloat f) = this in f.ToString (format, provider)

[<AutoOpen>]
module FiniteFloatMatchers =
  let (|FiniteFloat|) (FiniteFloat f) = f

  // DOUBLE.ISFINITE ISN'T AVAILABLE ON NET45 OR NETSTANDARD2.0
  let (|Finite|PositiveInfinity|NegativeInfinity|NaN|) (f: float) =
    if Double.IsNaN f then NaN
    elif Double.IsPositiveInfinity f then PositiveInfinity
    elif Double.IsNegativeInfinity f then NegativeInfinity
    else Finite (FiniteFloat f)

// F# ONLY LOOKS FOR OPERATOR MEMBERS ON THE OPERAND TYPES, SO float +! float NEEDS THESE TO POINT IT AT FiniteFloat.
// // THE ? OPERATORS CONVERT EACH OPERAND TO AN OPTION FIRST, SO 6 OVERLOADS COVER ALL 36 COMBINATIONS OF OPERAND TYPES.
// QUOTING THEM FAILS AT RUNTIME UNTIL WE BUILD AGAINST FSHARP.CORE 5+, WHICH EMITS THE WITNESS METHODS QUOTATIONS NEED
[<AutoOpen>]
module NumberOperators =
  // PUBLIC ONLY BECAUSE INLINE OPERATORS CAN'T CALL PRIVATE CODE FROM OTHER ASSEMBLIES
  /// <summary>Implementation detail of the checked operators.</summary>
  [<ComponentModel.EditorBrowsable(ComponentModel.EditorBrowsableState.Never)>]
  module Dispatch =
    let inline add (_: ^W) (a: ^a) (b: ^b) = ((^W or ^a or ^b) : (static member (+!) : ^a * ^b -> FiniteFloat) (a, b))
    let inline subtract (_: ^W) (a: ^a) (b: ^b) = ((^W or ^a or ^b) : (static member (-!) : ^a * ^b -> FiniteFloat) (a, b))
    let inline multiply (_: ^W) (a: ^a) (b: ^b) = ((^W or ^a or ^b) : (static member ( *! ) : ^a * ^b -> FiniteFloat) (a, b))
    let inline divide (_: ^W) (a: ^a) (b: ^b) = ((^W or ^a or ^b) : (static member (/!) : ^a * ^b -> FiniteFloat) (a, b))
    let inline power (_: ^W) (a: ^a) (b: ^b) = ((^W or ^a or ^b) : (static member ( **! ) : ^a * ^b -> FiniteFloat) (a, b))

    // ? OPERATORS DISABLED UNTIL WE COMMIT TO SHIPPING THEM
    // // VALUE OPTIONS SO THE OPERANDS NEVER ALLOCATE
    // type OptionOperand = OptionOperand with
      // static member ToValueOption (f: float) = match f with Finite x -> ValueSome x | _ -> ValueNone
      // static member ToValueOption (x: FiniteFloat) = ValueSome x
      // static member ToValueOption (o: float option) = match o with Some (Finite x) -> ValueSome x | _ -> ValueNone
      // static member ToValueOption (o: FiniteFloat option) = match o with Some x -> ValueSome x | None -> ValueNone
      // static member ToValueOption (o: float voption) = match o with ValueSome (Finite x) -> ValueSome x | _ -> ValueNone
      // static member ToValueOption (o: FiniteFloat voption) = o

    // let inline toValueOption (_: ^W) (a: ^a) =
      // ((^W or ^a) : (static member ToValueOption : ^a -> FiniteFloat voption) a)

    // let inline combineValue (op: float -> float -> float) a b =
      // match toValueOption OptionOperand a, toValueOption OptionOperand b with
      // | ValueSome (FiniteFloat x), ValueSome (FiniteFloat y) -> (match op x y with Finite result -> ValueSome result | _ -> ValueNone)
      // | _ -> ValueNone

    // let inline combine (op: float -> float -> float) a b =
      // match combineValue op a b with
      // | ValueSome result -> Some result
      // | ValueNone -> None

  /// <summary>Addition that THROWS an OverflowException if the result is not finite, or an ArgumentException if a float operand isn't finite.</summary>
  let inline (+!) a b = Dispatch.add Unchecked.defaultof<FiniteFloat> a b
  /// <summary>Subtraction that THROWS an OverflowException if the result is not finite, or an ArgumentException if a float operand isn't finite.</summary>
  let inline (-!) a b = Dispatch.subtract Unchecked.defaultof<FiniteFloat> a b
  /// <summary>Multiplication that THROWS an OverflowException if the result is not finite, or an ArgumentException if a float operand isn't finite.</summary>
  let inline ( *! ) a b = Dispatch.multiply Unchecked.defaultof<FiniteFloat> a b
  /// <summary>
  /// Division that THROWS a DivideByZeroException if <c>b</c> is zero, an OverflowException if the result is not finite,
  /// or an ArgumentException if a float operand isn't finite.
  /// </summary>
  let inline (/!) a b = Dispatch.divide Unchecked.defaultof<FiniteFloat> a b
  /// <summary>
  /// Exponentiation that THROWS an ArithmeticException for a negative base with a fractional exponent,
  /// a DivideByZeroException for zero to a negative power, an OverflowException if the result is not finite,
  /// or an ArgumentException if a float operand isn't finite.
  /// </summary>
  let inline ( **! ) a b = Dispatch.power Unchecked.defaultof<FiniteFloat> a b

  // ? OPERATORS DISABLED UNTIL WE COMMIT TO SHIPPING THEM
  // /// <summary>Addition that returns None if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline (+?) a b = Dispatch.combine (+) a b
  // /// <summary>Subtraction that returns None if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline (-?) a b = Dispatch.combine (-) a b
  // /// <summary>Multiplication that returns None if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline ( *? ) a b = Dispatch.combine (*) a b
  // /// <summary>Division that returns None if <c>b</c> is zero, or if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline (/?) a b = Dispatch.combine (/) a b
  // /// <summary>
  // /// Exponentiation that returns None for a negative base with a fractional exponent, zero to a negative power,
  // /// or if the result or either operand isn't finite.  Operands may be options or value options.
  // /// </summary>
  // let inline ( **? ) a b = Dispatch.combine ( ** ) a b

// ? OPERATORS DISABLED UNTIL WE COMMIT TO SHIPPING THEM
// WHEN RE-ENABLING, RESTORE THIS BULLET IN llms.txt AFTER THE CHECKED-OPERATORS BULLET:
//   - `+? -? *? /? **?` are like the checked operators but return a `FiniteFloat option`, with `None` for any non-finite result or operand instead of throwing. Each side may also be a `float option`, `FiniteFloat option`, `float voption` or `FiniteFloat voption` (`ValueNone` gives `None`), so a whole expression chains: `a +? b /? a -? c`. A bare `None` or `ValueNone` operand needs a type annotation. To get a `FiniteFloat voption` instead, `open SafetyFirst.Numbers.ValueOptionOperators` (after `SafetyFirst.Numbers`), which shadows all five. Like the checked operators, they can't be quoted.

// /// <summary>
// /// Open this after <c>SafetyFirst.Numbers</c> to make <c>+?</c>, <c>-?</c>, <c>*?</c>, <c>/?</c> and <c>**?</c>
// /// return a <c>FiniteFloat voption</c> instead of an option.
// /// </summary>
// module ValueOptionOperators =
  // /// <summary>Addition that returns ValueNone if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline (+?) a b = Dispatch.combineValue (+) a b
  // /// <summary>Subtraction that returns ValueNone if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline (-?) a b = Dispatch.combineValue (-) a b
  // /// <summary>Multiplication that returns ValueNone if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline ( *? ) a b = Dispatch.combineValue (*) a b
  // /// <summary>Division that returns ValueNone if <c>b</c> is zero, or if the result or either operand isn't finite.  Operands may be options or value options.</summary>
  // let inline (/?) a b = Dispatch.combineValue (/) a b
  // /// <summary>
  // /// Exponentiation that returns ValueNone for a negative base with a fractional exponent, zero to a negative power,
  // /// or if the result or either operand isn't finite.  Operands may be options or value options.
  // /// </summary>
  // let inline ( **? ) a b = Dispatch.combineValue ( ** ) a b

type ffloat = FiniteFloat

module FiniteFloat =
  let verify = function
    | Finite f -> Some f
    | _ -> None

  /// <summary>
  /// Asserts that the float passed in is finite.  Will THROW if given NaN or an infinity.
  /// Intended for literals where the proof is obvious, such as <c>FiniteFloat.assume 0.5</c>.
  /// It is NOT recommended for use with calculated values; use <c>FiniteFloat.verify</c> or the
  /// <c>(|Finite|PositiveInfinity|NegativeInfinity|NaN|)</c> pattern instead.
  /// </summary>
  let assume = function
    | Finite f -> f
    | f -> invalidArg "f" (sprintf "Assertion failed trying to create a FiniteFloat: %f is not finite" f)

  /// <summary>
  /// Parses a string using the invariant culture.  Returns None for strings that don't parse, and for
  /// strings like "NaN" or "Infinity" that <c>Double.TryParse</c> would accept.
  /// </summary>
  let tryParse (s: string) =
    match Double.TryParse (s, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with
    | true, f -> verify f
    | false, _ -> None

  /// <summary>
  /// Returns the sum of the elements, or None if the sum is not finite.  An empty sequence sums to 0.
  /// </summary>
  let trySum (xs: FiniteFloat seq) = xs |> Seq.sumBy (fun (FiniteFloat f) -> f) |> verify

  /// <summary>
  /// Returns the sum of the elements.  Will THROW an OverflowException if the sum is not finite.
  /// An empty sequence sums to 0.
  /// </summary>
  let unsafeSum (xs: FiniteFloat seq) =
    match trySum xs with
    | Some sum -> sum
    | None -> raise (OverflowException "The sum of the sequence is not finite")

  /// <summary>
  /// Returns the average of the elements.  This never fails: the mean of finite values is always finite,
  /// even when their sum is not.
  /// </summary>
  let average (xs: NonEmpty<'c, FiniteFloat>) =
    let floats = xs |> Seq.map (fun (FiniteFloat f) -> f) |> Array.ofSeq
    let n = float floats.Length
    match Array.sum floats with
    | Finite mean -> mean /! n
    | _ ->
      // DIVIDING BY A POWER OF 2 >= 2N IS EXACT (BARRING NEGLIGIBLE SUBNORMALS) AND KEEPS EVERY PARTIAL SUM <= MaxValue / 2
      let scale = 2.0 ** ceil (Math.Log (2.0 * n, 2.0))
      let mean = Array.sumBy (fun f -> f / scale) floats / n * scale
      // THE TRUE MEAN LIES IN [min, max], SO CLAMPING ONLY ABSORBS ROUNDING PAST MaxValue
      FiniteFloat (mean |> max (Array.min floats) |> min (Array.max floats))

  /// <summary>
  /// Returns the average of the elements.
  /// Returns a SeqIsEmpty error if <c>xs</c> has no elements.
  /// </summary>
  let averageSafe (xs: FiniteFloat seq) =
    match xs with
    | Empty -> Error (avgErr ())
    | NotEmpty nonEmpty -> Ok (average nonEmpty)

  /// <summary>
  /// Returns the average of the elements.
  /// Returns a SeqIsEmpty error if <c>xs</c> has no elements.
  /// </summary>
  [<CompiledName("averageSafe_F#")>]
  let average' xs = averageSafe xs

  /// <summary>
  /// Returns the average of the elements.
  /// Returns None if <c>xs</c> has no elements.
  /// </summary>
  let tryAverage xs =
    match averageSafe xs with
    | Ok mean -> Some mean
    | Error _ -> None

// FSHARPPLUS CLAIMS G (AND I), MATHNET CLAIMS N, AND FSHARP.CORE'S BIGINT CLAIMS I
/// <summary>
/// Literals like <c>5R</c> create a <c>FiniteFloat</c>.  F# only allows suffixes on whole-number literals,
/// so write <c>FFloat.assume 0.5</c> for fractions.
/// </summary>
module NumericLiteralR =
  let FromZero () = FiniteFloat.assume 0.0
  let FromOne () = FiniteFloat.assume 1.0
  let FromInt32 (i: int) = FiniteFloat.assume (float i)
  let FromInt64 (i: int64) = FiniteFloat.assume (float i)
  /// <summary>Used for literals too large for an int64.  Will THROW if the literal is too large for a float.</summary>
  let FromString (s: string) = FiniteFloat.assume (Double.Parse (s, Globalization.CultureInfo.InvariantCulture))

[<AutoOpen>]
module FFloatBuilder =
  let (|FFloat|) (FiniteFloat f) = f

module FFloat =
  /// <summary>
  /// Returns Some FiniteFloat if the float passed in is finite, or None for NaN or an infinity.
  /// </summary>
  let verify f = FiniteFloat.verify f

  /// <summary>
  /// Asserts that the float passed in is finite.  Will THROW if given NaN or an infinity.
  /// Intended for literals where the proof is obvious, such as <c>FFloat.assume 0.5</c>.
  /// It is NOT recommended for use with calculated values; use <c>FFloat.verify</c> or the
  /// <c>(|Finite|PositiveInfinity|NegativeInfinity|NaN|)</c> pattern instead.
  /// </summary>
  let assume f = FiniteFloat.assume f

  /// <summary>
  /// Parses a string using the invariant culture.  Returns None for strings that don't parse, and for
  /// strings like "NaN" or "Infinity" that <c>Double.TryParse</c> would accept.
  /// </summary>
  let tryParse s = FiniteFloat.tryParse s

  /// <summary>
  /// Returns the sum of the elements, or None if the sum is not finite.  An empty sequence sums to 0.
  /// </summary>
  let trySum xs = FiniteFloat.trySum xs

  /// <summary>
  /// Returns the sum of the elements.  Will THROW an OverflowException if the sum is not finite.
  /// An empty sequence sums to 0.
  /// </summary>
  let unsafeSum xs = FiniteFloat.unsafeSum xs

  /// <summary>
  /// Returns the average of the elements.  This never fails: the mean of finite values is always finite,
  /// even when their sum is not.
  /// </summary>
  let average xs = FiniteFloat.average xs

  /// <summary>
  /// Returns the average of the elements.
  /// Returns a SeqIsEmpty error if <c>xs</c> has no elements.
  /// </summary>
  let averageSafe xs = FiniteFloat.averageSafe xs

  /// <summary>
  /// Returns the average of the elements.
  /// Returns a SeqIsEmpty error if <c>xs</c> has no elements.
  /// </summary>
  [<CompiledName("averageSafe_F#")>]
  let average' xs = FiniteFloat.average' xs

  /// <summary>
  /// Returns the average of the elements.
  /// Returns None if <c>xs</c> has no elements.
  /// </summary>
  let tryAverage xs = FiniteFloat.tryAverage xs
