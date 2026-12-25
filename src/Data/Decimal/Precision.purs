-- | This module defines a `Decimal` data type for arbitrary precision numbers.
module Data.Decimal.Precision
  ( Decimal
  , class Precision
  , convert
  , divideToPrecision
  , mulExact
  , sumExact
  , toFixedString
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

import Data.Maybe (Maybe(..))
import Data.Reflectable (class Reflectable, reflectType)
import Prim.Int (class Compare)
import Prim.Ordering (GT, LT)
import Type.Proxy (Proxy(..))

-- | A decimal with a working precision of `p` significant digits.
-- | The nominal role prevents changing precision with `coerce`.
foreign import data Decimal ∷ Int → Type
type role Decimal nominal

-- | The range of precisions supported by decimal.js.
class (Reflectable p Int, Compare p 0 GT, Compare p 1000000001 LT) <= Precision (p ∷ Int)
instance (Reflectable p Int, Compare p 0 GT, Compare p 1000000001 LT) => Precision p

foreign import data Constructor ∷ Int → Type
foreign import constructorFor ∷ ∀ p. Int → Constructor p

constructor ∷ ∀ p. Precision p ⇒ Constructor p
constructor = constructorFor (reflectType (Proxy ∷ Proxy p))

foreign import convertImpl ∷ ∀ p q. Constructor q → Decimal p → Decimal q

-- | Round to the target precision and use it for subsequent operations.
convert ∷ ∀ p q. Precision q ⇒ Decimal p → Decimal q
convert = convertImpl constructor

foreign import divideImpl ∷ ∀ p q. Constructor q → Decimal p → Decimal p → Decimal q

-- | Divide the original operands and round once to the result precision.
-- | Converting the operands or an intermediate quotient can change the result.
divideToPrecision ∷ ∀ p q. Precision q ⇒ Decimal p → Decimal p → Decimal q
divideToPrecision = divideImpl constructor

foreign import fromIntImpl ∷ ∀ p. Constructor p → Int → Decimal p

-- | Convert an integer to a Decimal.
fromInt ∷ ∀ p. Precision p ⇒ Int → Decimal p
fromInt = fromIntImpl constructor

foreign import fromNumberImpl ∷ ∀ p. Constructor p → Number → Decimal p

-- | Convert a number to a Decimal.
fromNumber ∷ ∀ p. Precision p ⇒ Number → Decimal p
fromNumber = fromNumberImpl constructor

-- | Return the full value in fixed-point notation without rounding.
foreign import toFixedString ∷ ∀ p. Decimal p → String

-- | Converts a Decimal to a Number, possibly resulting in loss of precision.
foreign import toNumber ∷ ∀ p. Decimal p → Number

foreign import fromStringImpl ∷ ∀ p. Maybe (Decimal p) → (Decimal p → Maybe (Decimal p)) → Constructor p → String → Maybe (Decimal p)

-- | Parse decimal notation, `Infinity` or `NaN`. Returns `Nothing` for
-- | invalid input and for binary, octal or hexadecimal literals.
-- |
-- | Examples:
-- | ```purescript
-- | fromString "42.001"
-- | fromString "857981209301293808359384092830482"
-- | fromString "1e100"
-- | fromString "0.12301928309128183579487598149533"
-- | ```
fromString ∷ ∀ p. Precision p ⇒ String → Maybe (Decimal p)
fromString = fromStringImpl Nothing Just constructor

foreign import dEquals ∷ ∀ p. Decimal p → Decimal p → Boolean

instance Eq (Decimal p) where
  eq = dEquals

foreign import dCompare ∷ ∀ p. Decimal p → Decimal p → Int

instance Ord (Decimal p) where
  compare x y =
    case dCompare x y of
      1 → GT
      0 → EQ
      _ → LT

-- | A representation of the `Decimal` as a `String`.
foreign import toString ∷ ∀ p. Decimal p → String

-- | A representation of the `Decimal` as a `String`, rounded to the given
-- | number of significant digits
foreign import toPrecision ∷ ∀ p. Int → Decimal p → String

-- | A representation of the `Decimal` as a `String` in fixed-point notation
-- | rounded to the given number of decimal places. Never returns exponential
-- | notation. Uses the default rounding mode.
foreign import toFixed ∷ ∀ p. Int → Decimal p → String

-- | Returns true if the value of this `Decimal` is a finite number (not
-- | infinite, not `NaN`).
foreign import isFinite ∷ ∀ p. Decimal p → Boolean

-- | Returns true if the value of this `Decimal` is a whole number.
foreign import isInteger ∷ ∀ p. Decimal p → Boolean

instance Show (Decimal p) where
  show x = "(fromString \"" <> toString x <> "\")"

-- | Multiply without rounding to the working precision. Subsequent
-- | arithmetic on the result still uses the original precision.
foreign import mulExact ∷ ∀ p. Decimal p → Decimal p → Decimal p

foreign import sumExactImpl ∷ ∀ p. Constructor p → Array (Decimal p) → Decimal p

-- | Sum without rounding intermediate values or the result to the working
-- | precision. The empty sum is zero. The decimal.js size limits still apply.
sumExact ∷ ∀ p. Precision p ⇒ Array (Decimal p) → Decimal p
sumExact = sumExactImpl constructor

foreign import dAdd ∷ ∀ p. Decimal p → Decimal p → Decimal p
foreign import dMul ∷ ∀ p. Decimal p → Decimal p → Decimal p

instance Precision p ⇒ Semiring (Decimal p) where
  add  = dAdd
  zero = fromInt 0
  mul  = dMul
  one  = fromInt 1

foreign import dSub ∷ ∀ p. Decimal p → Decimal p → Decimal p

instance Precision p ⇒ Ring (Decimal p) where
  sub = dSub

foreign import dDiv ∷ ∀ p. Decimal p → Decimal p → Decimal p

instance Precision p ⇒ CommutativeRing (Decimal p)

instance Precision p ⇒ EuclideanRing (Decimal p) where
  div = dDiv
  mod _ _ = zero
  degree _ = one

instance Precision p ⇒ DivisionRing (Decimal p) where
  recip = dDiv one

-- | Round to the given number of significant digits.
foreign import toSignificantDigits ∷ ∀ p. Int → Decimal p → Decimal p

-- | Round to the given number of decimals places.
foreign import toDecimalPlaces ∷ ∀ p. Int → Decimal p → Decimal p

-- | The absolute value.
foreign import abs ∷ ∀ p. Decimal p → Decimal p

-- | Inverse cosine.
foreign import acos ∷ ∀ p. Decimal p → Decimal p

-- | Inverse hyperbolic cosine.
foreign import acosh ∷ ∀ p. Decimal p → Decimal p

-- | Hyperbolic sine.
foreign import asin ∷ ∀ p. Decimal p → Decimal p

-- | Inverse hyperbolic sine.
foreign import asinh ∷ ∀ p. Decimal p → Decimal p

-- | Inverse tangent.
foreign import atan ∷ ∀ p. Decimal p → Decimal p

-- | The angle in radians of the point (x, y), given y first and x second.
foreign import atan2 ∷ ∀ p. Decimal p → Decimal p → Decimal p

-- | Inverse hyperbolic tangent.
foreign import atanh ∷ ∀ p. Decimal p → Decimal p

-- | Rounded to next whole number in the direction of `+inf`.
foreign import ceil ∷ ∀ p. Decimal p → Decimal p

-- | Clamp a number to the range delineated by the first two parameters.
foreign import clamp ∷ ∀ p. Decimal p → Decimal p → Decimal p → Decimal p

-- | Cosine.
foreign import cos ∷ ∀ p. Decimal p → Decimal p

-- | Hyperbolic cosine.
foreign import cosh ∷ ∀ p. Decimal p → Decimal p

-- | Exponential function.
foreign import exp ∷ ∀ p. Decimal p → Decimal p

-- | Rounded to next whole number in the direction of `-inf`.
foreign import floor ∷ ∀ p. Decimal p → Decimal p

-- | Natural logarithm.
foreign import ln ∷ ∀ p. Decimal p → Decimal p

-- | Logarithm with base `2`.
foreign import log2 ∷ ∀ p. Decimal p → Decimal p

-- | Logarithm with base `10`.
foreign import log10 ∷ ∀ p. Decimal p → Decimal p

-- | The larger of two numbers.
foreign import max ∷ ∀ p. Decimal p → Decimal p → Decimal p

-- | The smaller of two numbers.
foreign import min ∷ ∀ p. Decimal p → Decimal p → Decimal p

-- | Modulo operation.
foreign import modulo ∷ ∀ p. Decimal p → Decimal p → Decimal p

-- | Exponentiation for `Decimal`.
foreign import pow ∷ ∀ p. Decimal p → Decimal p → Decimal p

-- | Round to the nearest whole number.
foreign import round ∷ ∀ p. Decimal p → Decimal p

-- | Sine.
foreign import sin ∷ ∀ p. Decimal p → Decimal p

-- | Hyperbolic sine.
foreign import sinh ∷ ∀ p. Decimal p → Decimal p

-- | Square root.
foreign import sqrt ∷ ∀ p. Decimal p → Decimal p

-- | Tangent.
foreign import tan ∷ ∀ p. Decimal p → Decimal p

-- | Hyperbolic tangent.
foreign import tanh ∷ ∀ p. Decimal p → Decimal p

-- | Truncate to an integer by removing the mantissa.
foreign import truncated ∷ ∀ p. Decimal p → Decimal p

-- | Euler's number.
e ∷ ∀ p. Precision p ⇒ Decimal p
e = exp one

-- | Pi, the ratio of a circle's circumference to its diameter.
pi ∷ ∀ p. Precision p ⇒ Decimal p
pi = acos (fromInt (-1))

foreign import gammaImpl ∷ ∀ p. Decimal p → Decimal p

-- The Lanczos sum suffers from cancellation at low precisions. Keep at
-- least the original working precision until the approximation is complete.
withGuardDigits ∷ ∀ p. Precision p ⇒ (∀ q. Precision q ⇒ Decimal q → Decimal q) → Decimal p → Decimal p
withGuardDigits f x
  | reflectType (Proxy ∷ Proxy p) < 30 = convert (f (convert x ∷ Decimal 30))
  | otherwise = f x

-- | The gamma function, approximated with fixed Lanczos coefficients.
gamma ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
gamma = withGuardDigits gammaImpl

-- | The factorial function.
factorial ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
factorial = withGuardDigits \n →
  if n < zero then one / zero else gammaImpl $ ceil (n + one)

-- | Inverse secant.
asec ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
asec x = acos (one / x)

-- | Inverse cosecant.
acsc ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
acsc x = asin (one / x)

-- | Inverse cotangent.
-- |
-- | Note that this is a multivalued function. The definition here
-- | refers to the principal value of 'acot' without a discontinuity at x=0, and a domain
-- | of (0, π).
-- | See https://mathworld.wolfram.com/InverseCotangent.html for more information.
acot ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
acot x = atan2 one x

-- | Secant.
sec ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
sec x = one / cos x

-- | Cosecant.
csc ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
csc x = one / sin x

-- | Cotangent.
cot ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
cot x = one / tan x

-- | Hyperbolic cosecant.
csch ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
csch x = one / sinh x

-- | Hyperbolic secant.
sech ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
sech x = one / cosh x

-- | Hyperbolic cotangent.
coth ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
coth x = one / tanh x

-- | Inverse hyperbolic cosecant.
acsch ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
acsch x = asinh (one / x)

-- | Inverse hyperbolic secant.
asech ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
asech x = acosh (one / x)

-- | Inverse hyperbolic cotangent.
acoth ∷ ∀ p. Precision p ⇒ Decimal p → Decimal p
acoth x = atanh (one / x)
