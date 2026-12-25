-- | This module defines a `Decimal` data type for arbitrary precision numbers.
module Data.Decimal
  ( Decimal
  , fromString
  , fromInt
  , fromNumber
  , toNumber
  , toString
  , toPrecision
  , toFixed
  , isFinite
  , isInteger
  , toSignificantDigits
  , toDecimalPlaces
  , abs
  , acos
  , acosh
  , acot
  , acoth
  , acsc
  , acsch
  , asec
  , asech
  , asin
  , asinh
  , atan
  , atan2
  , atanh
  , ceil
  , clamp
  , cos
  , cosh
  , cot
  , coth
  , csc
  , csch
  , exp
  , floor
  , ln
  , log2
  , log10
  , max
  , min
  , modulo
  , pow
  , round
  , sec
  , sech
  , sin
  , sinh
  , sqrt
  , tan
  , tanh
  , truncated
  , e
  , pi
  , gamma
  , factorial
  ) where

import Prelude

import Data.Decimal.Precision as P
import Data.Maybe (Maybe, fromMaybe)

-- | The original 30-significant-digit API. Use `Data.Decimal.Precision`
-- | to select a different working precision.
type Decimal = P.Decimal 30

-- | Convert an integer to a Decimal.
fromInt ∷ Int → Decimal
fromInt = P.fromInt

-- | Convert a number to a Decimal.
fromNumber ∷ Number → Decimal
fromNumber = P.fromNumber

-- | Converts a Decimal to a Number, possibly resulting in loss of precision.
toNumber ∷ Decimal → Number
toNumber = P.toNumber

-- | Parse a string into a `Decimal`, assuming a decimal representation. Returns
-- | `Nothing` if the parse fails.
-- |
-- | Examples:
-- | ```purescript
-- | fromString "42.001"
-- | fromString "857981209301293808359384092830482"
-- | fromString "1e100"
-- | fromString "0.12301928309128183579487598149533"
-- | ```
fromString ∷ String → Maybe Decimal
fromString = P.fromString

-- | A representation of the `Decimal` as a `String`.
toString ∷ Decimal → String
toString = P.toString

-- | A representation of the `Decimal` as a `String`, rounded to the given
-- | number of significant digits
toPrecision ∷ Int → Decimal → String
toPrecision = P.toPrecision

-- | A representation of the `Decimal` as a `String` in fixed-point notation
-- | rounded to the given number of decimal places. Never returns exponential
-- | notation. Uses the default rounding mode.
toFixed ∷ Int → Decimal → String
toFixed = P.toFixed

-- | Returns true if the value of this `Decimal` is a finite number (not
-- | infinite, not `NaN`).
isFinite ∷ Decimal → Boolean
isFinite = P.isFinite

-- | Returns true if the value of this `Decimal` is a whole number.
isInteger ∷ Decimal → Boolean
isInteger = P.isInteger

-- | Round to the given number of significant digits.
toSignificantDigits ∷ Int → Decimal → Decimal
toSignificantDigits = P.toSignificantDigits

-- | Round to the given number of decimals places.
toDecimalPlaces :: Int -> Decimal -> Decimal
toDecimalPlaces = P.toDecimalPlaces

-- | The absolute value.
abs ∷ Decimal → Decimal
abs = P.abs

-- | Inverse cosine.
acos ∷ Decimal → Decimal
acos = P.acos

-- | Inverse hyperbolic cosine.
acosh ∷ Decimal → Decimal
acosh = P.acosh

-- | Hyperbolic sine.
asin ∷ Decimal → Decimal
asin = P.asin

-- | Inverse hyperbolic sine.
asinh ∷ Decimal → Decimal
asinh = P.asinh

-- | Inverse tangent.
atan ∷ Decimal → Decimal
atan = P.atan

-- | Inverse hyperbolic tangent.
atan2 ∷ Decimal → Decimal → Decimal
atan2 = P.atan2

-- | Inverse hyperbolic tangent.
atanh ∷ Decimal → Decimal
atanh = P.atanh

-- | Rounded to next whole number in the direction of `+inf`.
ceil ∷ Decimal → Decimal
ceil = P.ceil

-- | Clamp a number to the range delineated by the first two parameters.
clamp ∷ Decimal → Decimal → Decimal → Decimal
clamp = P.clamp

-- | Cosine.
cos ∷ Decimal → Decimal
cos = P.cos

-- | Hyperbolic cosine.
cosh ∷ Decimal → Decimal
cosh = P.cosh

-- | Exponential function.
exp ∷ Decimal → Decimal
exp = P.exp

-- | Rounded to next whole number in the direction of `-inf`.
floor ∷ Decimal → Decimal
floor = P.floor

-- | Natural logarithm.
ln ∷ Decimal → Decimal
ln = P.ln

-- | Logarithm with base `2`.
log2 ∷ Decimal → Decimal
log2 = P.log2

-- | Logarithm with base `10`.
log10 ∷ Decimal → Decimal
log10 = P.log10

-- | The larger of two numbers.
max ∷ Decimal → Decimal → Decimal
max = P.max

-- | The smaller of two numbers.
min ∷ Decimal → Decimal → Decimal
min = P.min

-- | Modulo operation.
modulo ∷ Decimal → Decimal → Decimal
modulo = P.modulo

-- | Exponentiation for `Decimal`.
pow ∷ Decimal → Decimal → Decimal
pow = P.pow

-- | Round to the nearest whole number.
round ∷ Decimal → Decimal
round = P.round

-- | Sine.
sin ∷ Decimal → Decimal
sin = P.sin

-- | Hyperbolic sine.
sinh ∷ Decimal → Decimal
sinh = P.sinh

-- | Square root.
sqrt ∷ Decimal → Decimal
sqrt = P.sqrt

-- | Tangent.
tan ∷ Decimal → Decimal
tan = P.tan

-- | Hyperbolic tangent.
tanh ∷ Decimal → Decimal
tanh = P.tanh

-- | Truncate to an integer by removing the mantissa.
truncated ∷ Decimal → Decimal
truncated = P.truncated

-- | Euler's number.
e ∷ Decimal
e = P.e

-- | Pi, the ratio of a circle's circumference to its diameter.
pi ∷ Decimal
pi = fromMaybe P.pi (fromString "3.14159265358979323846264338327950288419716939937510582097494459230781640628620899")

-- | The gamma function.
gamma ∷ Decimal → Decimal
gamma = P.gamma

-- | The factorial function.
factorial ∷ Decimal → Decimal
factorial = P.factorial

-- | Inverse secant.
asec ∷ Decimal → Decimal
asec = P.asec

-- | Inverse cosecant.
acsc ∷ Decimal → Decimal
acsc = P.acsc

-- | Inverse cotangent.
-- |
-- | Note that this is a multivalued function. The definition here
-- | refers to the principal value of 'acot' without a discontinuity at x=0, and a domain
-- | of (0, π).
-- | See https://mathworld.wolfram.com/InverseCotangent.html for more information.
acot ∷ Decimal → Decimal
acot x =
  if x > zero
    then atan (one / x)
    else atan (one / x) + pi

-- | Secant.
sec ∷ Decimal → Decimal
sec = P.sec

-- | Cosecant.
csc ∷ Decimal → Decimal
csc = P.csc

-- | Cotangent.
cot ∷ Decimal → Decimal
cot = P.cot

-- | Hyperbolic cosecant.
csch ∷ Decimal → Decimal
csch = P.csch

-- | Hyperbolic secant.
sech ∷ Decimal → Decimal
sech = P.sech

-- | Hyperbolic cotangent.
coth ∷ Decimal → Decimal
coth = P.coth

-- | Inverse hyperbolic cosecant.
acsch ∷ Decimal → Decimal
acsch = P.acsch

-- | Inverse hyperbolic secant.
asech ∷ Decimal → Decimal
asech = P.asech

-- | Inverse hyperbolic cotangent.
acoth ∷ Decimal → Decimal
acoth = P.acoth
