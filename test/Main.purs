module Test.Main (main) where

import Prelude hiding (clamp, min, max)
import Data.Decimal (Decimal, abs, clamp, fromInt, fromNumber, pow, fromString,
                     toNumber, toString, toFixed, csc, sec, cot, acsc, asec, acot, csch,
                     sech, coth, acsch, asech, acoth, acos, acosh, asin, asinh, atan, atanh,
                     atan2, ceil, cos, cosh, exp, floor, ln, log10, max,
                     min, modulo, round, truncated, sin, sinh, sqrt, tan, tanh, e, pi, gamma,
                     toSignificantDigits, toDecimalPlaces, isInteger, isFinite, factorial)
import Data.Decimal.Precision as D
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as N
import Data.Number.Approximate ((≅))
import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assert, assertThrows)
import Test.QuickCheck (quickCheck)
import Test.QuickCheck.Arbitrary (class Arbitrary, arbitrary)
import Data.Foldable (for_)
import Data.Tuple.Nested ((/\))

-- | Arbitrary instance for Decimal
newtype TestDecimal = TestDecimal Decimal

instance Arbitrary TestDecimal where
  arbitrary = (TestDecimal <<< fromNumber) <$> arbitrary

-- | Test if a simple function holds before and after converting to Decimal.
testFn ∷ (Decimal → Decimal) → (Number → Number) → Effect Unit
testFn f g = quickCheck \(TestDecimal x) → toNumber (f x) ≅ g (toNumber x)

-- | Test if a binary relation holds before and after converting to Decimal.
testBinary ∷ (Decimal → Decimal → Decimal)
           → (Number → Number → Number)
           → Effect Unit
testBinary f g = quickCheck \x y → toNumber ((fromNumber x) `f` (fromNumber y)) ≅ (x `g` y)

assertAlmostEqual ∷ Decimal → Decimal → Effect Unit
assertAlmostEqual x y = assert $ toNumber x ≅ toNumber y

main ∷ Effect Unit
main = do
  log "Independent working precisions"
  let third ∷ ∀ p. D.Precision p ⇒ D.Decimal p
      third = one / D.fromInt 3
      short = third ∷ D.Decimal 5
      long = third ∷ D.Decimal 40
  assert $ D.toString short == "0.33333"
  assert $ D.toString long == "0.3333333333333333333333333333333333333333"
  assert $ toString (one / fromInt 3) == "0.333333333333333333333333333333"
  assert $ D.toString (short + short) == "0.66666"
  assert $ D.convert long == short
  assert $ D.toString (D.convert short + long) == "0.6666633333333333333333333333333333333333"
  assert $ D.toString (D.convert (D.fromInt 123456 ∷ D.Decimal 12) ∷ D.Decimal 5) == "123460"
  let numerator = D.fromInt 12499 ∷ D.Decimal 3
      denominator = D.fromInt 10000 ∷ D.Decimal 3
      quotient = D.divideToPrecision numerator denominator ∷ D.Decimal 2
  assert $ D.toString quotient == "1.2"
  assert $ D.toString (D.convert (numerator / denominator) ∷ D.Decimal 2) == "1.3"
  assert $ D.toString (D.divideToPrecision numerator denominator ∷ D.Decimal 6) == "1.2499"
  assert $ D.toString (quotient / D.fromInt 7) == "0.17"
  assert $ D.fromString "0.33333" == Just short
  assert $ D.fromString "invalid" == (Nothing ∷ Maybe (D.Decimal 5))
  assert $ D.toFixedString (D.fromNumber 1.0e-10 ∷ D.Decimal 5) == "0.0000000001"
  assert $ D.modulo (-one) (D.fromInt 3) == (D.fromInt 2 ∷ D.Decimal 5)

  log "Constants and static operations use the selected precision"
  assert $ D.toString (D.pi ∷ D.Decimal 5) == "3.1416"
  assert $ D.toString (D.e ∷ D.Decimal 5) == "2.7183"
  assert $ D.toString (D.pi ∷ D.Decimal 90) ==
    "3.14159265358979323846264338327950288419716939937510582097494459230781640628620899862803483"
  assert $ D.toString (D.atan2 one one ∷ D.Decimal 5) == "0.7854"
  assert $ D.toString (D.log2 (D.fromInt 3) ∷ D.Decimal 5) == "1.585"
  assert $ D.toString (D.log10 (D.fromInt 2) ∷ D.Decimal 5) == "0.30103"
  assert $ D.toString (D.max one short / D.fromInt 3) == "0.33333"
  assert $ D.min one short == short
  assert $ D.toString (D.sqrt D.pi ∷ D.Decimal 5) == "1.7725"

  assert $ D.gamma (D.fromInt 6) == (D.fromInt 120 ∷ D.Decimal 3)
  assert $ D.factorial (D.fromInt 10) == (D.fromInt 3628800 ∷ D.Decimal 5)

  log "The legacy API agrees with Decimal 30"
  assert $ pi == (D.pi ∷ D.Decimal 30)
  assert $ acot (fromInt (-5)) == D.acot (fromInt (-5))
  assert $ acot zero == pi / fromInt 2

  log "Failed operations preserve precision and rounding"
  let a3 = D.fromInt 111 ∷ D.Decimal 3
      b3 = D.fromInt 222 ∷ D.Decimal 3
  case D.fromString "1e1100" ∷ Maybe (D.Decimal 3) of
    Just huge → assertThrows \_ → D.sin huge
    Nothing → assert false
  assert $ a3 * b3 == D.fromInt 24600
  assert $ D.toString (D.fromInt 2 / D.fromInt 3 ∷ D.Decimal 3) == "0.667"
  let half = D.fromNumber 0.5 ∷ D.Decimal 1050
  assertThrows \_ → D.pow (D.fromInt 10) half
  assert $ D.toSignificantDigits 1 (half + one) == D.fromInt 2
  assertThrows \_ → D.atan (one / zero ∷ D.Decimal 1050)
  assert $ a3 * b3 == D.fromInt 24600
  case D.fromString "1e9000000000000000" ∷ Maybe (D.Decimal 1050) of
    Just huge → for_ [ 0.1, -0.1 ] \divisor → do
      assertThrows \_ → D.atan2 huge (D.fromNumber divisor)
      assert $ a3 * b3 == D.fromInt 24600
    Nothing → assert false

  log "Inverse tangents at the exponent limits"
  case fromString "1e9000000000000000", fromString "1e-9000000000000000" of
    Just huge, Just small → do
      let halfPi = atan2 one zero
      assert $ atan huge == halfPi
      assert $ atan2 huge small == halfPi
      assert $ atan2 (-huge) (-small) == -halfPi
      assert $ atan small == small
      assert $ atan2 small one == small
      assert $ atan2 (-small) (-huge) == -pi
      assert $ atan2 zero (-small) == pi
      assert $ atan2 huge huge == atan2 one one
    _, _ → assert false

  log "Tiny inverse tangents round midpoint magnitudes towards zero"
  let parseTiny s = D.fromString (s <> "e-4500000000000000") ∷ Maybe (D.Decimal 3)
  case parseTiny "1.005", parseTiny "1", parseTiny "1.005000001", parseTiny "1.01" of
    Just midpoint, Just lower, Just above, Just upper → do
      for_ [ one, -one ] \sign → do
        let x = D.mulExact sign midpoint
        assert $ D.atan x == sign * lower
        assert $ D.atan2 x one == sign * lower
        assert $ D.atan2 (D.mulExact x (D.fromInt 2)) (D.fromInt 2) == sign * lower
        -- Subsequent operations still round half up.
        assert $ D.atan2 x one * D.fromInt 1005 == D.mulExact (sign * lower) (D.fromInt 1010)
      assert $ D.atan above == upper
      assert $ D.atan2 above one == upper
      let scale = D.fromNumber 9.99
      assert $ D.atan2 (D.mulExact above scale) scale == upper
    _, _, _, _ → assert false

  log "Exact arithmetic retains digits without changing the working precision"
  let product = D.mulExact a3 b3
  assert $ product == D.fromInt 24642
  assert $ product + zero == D.fromInt 24600
  assert $ D.sumExact [] == (zero ∷ D.Decimal 3)
  assert $ D.sumExact [ product, product ] == D.fromInt 49284
  let tiny = D.fromNumber 1.0e-20 ∷ D.Decimal 3
      total = D.sumExact [ product, tiny ]
  assert $ D.toFixedString total == "24642.00000000000000000001"
  assert $ total + zero == D.fromInt 24600
  assert $ D.sumExact [ product, tiny, D.fromInt (-24642) ] == tiny
  assert $ D.sumExact [ D.fromInt (-24642), product, tiny ] == tiny
  assert $ D.sumExact [ D.fromInt 999, D.fromInt 999 ] == (D.fromInt 1998 ∷ D.Decimal 3)

  log "Simple arithmetic operations and conversions from Int"
  let two = one + one
  let three = two + one
  let four = three + one
  assert $ fromInt 3 == three
  assert $ two * two == four
  assert $ two * three * (three + four) == fromInt 42
  assert $ two - three == fromInt (-1)

  log "Parsing strings"
  assert $ fromString "2" == Just two
  assert $ fromString "a" == Nothing
  assert $ fromString "2.1" == Just (fromNumber 2.1)
  assert $ fromString "123456789" == Just (fromInt 123456789)
  assert $ fromString "1e7" == Just (fromInt 10000000)
  assert $ fromString "+1." == Just one
  assert $ fromString "-.5E+2" == Just (fromInt (-50))
  assert $ fromString "1_000e-3" == Just one
  assert $ (toString <$> fromString "-Infinity") == Just "-Infinity"
  assert $ (toString <$> fromString "NaN") == Just "NaN"
  for_ [ "0x1p100", "-0Xff", "+0b1.1P4", "0O7" ] \input → do
    assert $ fromString input == Nothing
    assert $ D.fromString input == (Nothing ∷ Maybe (D.Decimal 40))
  quickCheck \(TestDecimal a) → (fromString <<< toString) a == Just a

  log "toFixed"
  let a = fromNumber 123.456789
  assert $ toFixed 0 a == "123"
  assert $ toFixed 3 a == "123.457"
  assert $ toFixed 8 a == "123.45678900"

  log "Conversions between String, Int and Decimal should not lose precision"
  quickCheck \n → fromString (show n) == Just (fromInt n)
  quickCheck \n → Int.toNumber n == toNumber (fromInt n)

  log "Binary relations between integers should hold before and after converting to Decimal"
  testBinary (+) (+)
  testBinary (-) (-)
  testBinary (*) (*)
  testBinary (/) (/)
  testBinary mod mod
  testBinary div div

  log "It should perform multiplications which would lead to imprecise results using Int"
  assert $ Just (fromInt 333190782 * fromInt 1103515245) == fromString "367681107430471590"

  log "compare, (==)"
  assert $ one + one == two
  assert $ two /= one
  assert $ two > one
  assert $ not (two < one)
  assert $ not (two < two)
  assert $ two >= two
  assert $ two <= two

  log "toSignificantDigits"
  assert $ toSignificantDigits 2 a == fromNumber 120.0
  assert $ toSignificantDigits 4 a == fromNumber 123.5
  assert $ toSignificantDigits 20 a == a

  log "toDecimalPlaces"
  let b = fromNumber 12.34567
  assert $ toDecimalPlaces 0 b == fromInt 12
  assert $ toDecimalPlaces 1 b == fromNumber 12.3
  assert $ toDecimalPlaces 2 b == fromNumber 12.35
  assert $ toDecimalPlaces 3 b == fromNumber 12.346
  assert $ toDecimalPlaces 4 b == fromNumber 12.3457
  assert $ toDecimalPlaces 5 b == b

  log "isInteger"
  assert $ isInteger (fromNumber 118327913791272.0)
  assert $ not $ isInteger (fromNumber 118327913791272.1)

  log "isFinite"
  assert $ isFinite (fromNumber 118327913791272.0)
  assert $ not $ isFinite (fromNumber 1.0 / fromNumber 0.0)
  assert $ not $ isFinite (sqrt $ fromNumber (-1.0))

  log "pow should perform exponentiation"
  assert $ three `pow` four == fromInt 81
  assert $ four `pow` (fromNumber 0.5) == two
  assert $ four `pow` (fromNumber (-0.5)) == one / two
  assert $ three `pow` zero == one
  assert $ zero `pow` zero == one

  log "modulo"
  assert $ zero `modulo` three == zero
  assert $ one `modulo` three == one
  assert $ two `modulo` three == two
  assert $ three `modulo` three == zero
  assert $ four `modulo` three == one
  assert $ (-one) `modulo` three == two
  assert $ (-three) `modulo` three == zero
  assert $ one `modulo` (-three) == one

  log "Absolute value"
  quickCheck \(TestDecimal x) → abs x == if x > zero then x else -x

  log "clamp"
  assert $ clamp three four one == three
  assert $ clamp zero two zero == zero

  log "Other functions"
  testFn acos N.acos
  testFn asin N.asin
  testFn atan N.atan
  testFn cos N.cos
  testFn sin N.sin
  testFn tan N.tan
  testFn exp N.exp
  testFn ln N.log
  testFn ceil N.ceil
  testFn floor N.floor
  testFn round N.round
  testFn truncated \x → if x >= zero then N.floor x else N.ceil x
  testFn sqrt N.sqrt
  testFn cosh \x → 0.5 * (N.exp x + N.exp (-x))
  testFn sinh \x → 0.5 * (N.exp x - N.exp (-x))
  testFn tanh \x → (N.exp x - N.exp (-x)) / (N.exp x + N.exp (-x))

  for_ [sin /\ csc, cos /\ sec, tan /\ cot, sinh /\ csch, cosh /\ sech, tanh /\ coth] \(f /\ f') →
    quickCheck \(TestDecimal x) → toNumber (f x * f' x) ≅ 1.0

  for_ [sin /\ asin, cos /\ acos, tan /\ atan, sinh /\ asinh, tanh /\ atanh, sech /\ asech, csch /\ acsch] \(f /\ f') → do
    testFn (f <<< f') identity
    testFn (f' <<< f) identity

  -- We need custom tests for these functions since the inverse function in
  -- each pair may fail the above test, because it may be given a value outside
  -- of its domain.
  assertAlmostEqual (fromNumber 2.823) (sec (asec (fromNumber 2.823)))
  assertAlmostEqual (fromNumber 3.1) (asec (sec (fromNumber 3.1)))

  assertAlmostEqual (fromNumber 1.5) (csc (acsc (fromNumber 1.5)))
  assertAlmostEqual (fromNumber 0.4) (acsc (csc (fromNumber 0.4)))

  assertAlmostEqual (fromNumber 2.8) (cot (acot (fromNumber 2.8)))
  assertAlmostEqual (fromNumber 1.33) (acot (cot (fromNumber 1.33)))

  assertAlmostEqual (fromNumber 5.0) (cosh (acosh (fromNumber 5.0)))
  assertAlmostEqual (fromNumber 3.4) (acosh (cosh (fromNumber 3.4)))

  assertAlmostEqual (fromNumber 2.0) (coth (acoth (fromNumber 2.0)))
  assertAlmostEqual (fromNumber 1.414) (acoth (coth (fromNumber 1.414)))

  testBinary atan2 N.atan2
  testBinary max N.max
  testBinary min N.min
  assert $ log10 (fromInt 1000) == fromInt 3

  log "e and pi"
  assert $ cos pi == -one
  assert $ ln (e `pow` two) == two

  log "gamma"
  let eps = fromNumber 1.0e-10
      approxEq yStr x =
        case fromString yStr of
          Just y → assert $ abs (x / y - one) < eps
          Nothing → do
            log "Could not parse string"
            assert false

  approxEq "1.24216934450430540491" (gamma (fromNumber 2.4))
  approxEq "9.51350769866873183629" (gamma (fromNumber 0.1))
  approxEq "2.65927187288003053999" (gamma (fromNumber (-1.4)))
  approxEq "9.33262154439441526817e+155" (gamma (fromNumber (100.0)))

  log "factorial"
  assert $ factorial zero == one
  assert $ factorial one == one
  assert $ factorial (fromInt 5) == fromInt (2 * 3 * 4 * 5)
  assert $ factorial (fromInt 10) == fromInt 3628800
  assert $ factorial (fromInt 10) == fromInt 3628800
  assert $ factorial (fromInt 15) == fromNumber 1307674368000.0
  approxEq "2432902008176640000" (factorial (fromInt 20))
  approxEq "10888869450418352160768000000" (factorial (fromInt 27))
  approxEq "263130836933693530167218012160000000" (factorial (fromInt 32))
  approxEq "30414093201713378043612608166064768844377641568960512000000000000" (factorial (fromInt 50))

  log "done"
