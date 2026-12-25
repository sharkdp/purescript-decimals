# purescript-decimals

A library for calculations with arbitrary precision numbers. This is a simple
wrapper around [decimal.js](http://mikemcl.github.io/decimal.js).


## Module documentation

- [Published on Pursuit](http://pursuit.purescript.org/packages/purescript-decimals/)

## Example

```purescript
> let x = fromMaybe zero (fromString "12345.67898765432123456789")
> let y = fromInt 100000
> x + y
(fromString "112345.67898765432123456789")

> toString (x `pow` y)
"3.14793151976619377530024490159e+409151"

> let two = fromNumber 2.0
> sin (pi / two)
(fromString "1")
```

## Choosing a precision

`Data.Decimal` keeps the original API and 30 significant digits for arithmetic.
Its `pi` now uses the same 30 significant digits as `Decimal 30`, replacing
the longer literal. Use a higher precision if you need more digits of π.
To choose the precision in the type, import `Data.Decimal.Precision` instead:

```purescript
import Prelude
import Data.Decimal.Precision as D

third ∷ ∀ p. D.Precision p ⇒ D.Decimal p
third = one / D.fromInt 3

short ∷ D.Decimal 5
short = third  -- 0.33333

long ∷ D.Decimal 40
long = third  -- 0.3333333333333333333333333333333333333333

rounded ∷ D.Decimal 5
rounded = D.convert long
```

Each precision uses an independent decimal.js constructor. There is no global
setting to change, even during module initialization. The compiler rejects
`short + long`. Use `convert` to round to the destination precision before
combining values. Increasing the precision cannot recover discarded digits.

When the quotient needs a different precision, `divideToPrecision` divides
the original operands and rounds once to the result type. For example,
12499 / 10000 at two significant digits gives 1.2. Rounding first to three
digits gives 1.25, which would round again to 1.3.

Precision counts significant digits across the whole number. Parsing preserves
the input digits. For example, `fromString "123456"` at precision 5 stores
123456, and adding zero rounds it to 123460. Use `toFixedString` for the full
value without exponential notation or `toFixed` for a given number of places.

Both modules accept decimal notation (including exponents), `Infinity` and
`NaN`. Binary, octal and hexadecimal literals now return `Nothing` because
their conversion can depend on the global decimal.js settings.

For finite values, `mulExact` and `sumExact` widen a single operation to
retain all digits, including small terms that would disappear in a large
sum. The result retains its original type. Ordinary arithmetic on that
result rounds at the original working precision again. The required width
and exponents must fit within decimal.js limits.

The type parameter must be an integer from 1 to 1,000,000,000. Practical limits
depend on the operation. See [decimal.js](https://mikemcl.github.io/decimal.js/)
for the limits on functions using π or ln(10). The existing gamma approximation
and factorial still depend on fixed-precision coefficients.

## Installation and usage

```sh
spago install decimals
npm install decimal.js
```

For the browser, remember to bundle `decimal.js` with your code.

## Development

Use PureScript 0.15.17 and Node.js 22.5 or newer for Spago 1.0.6.

```sh
npm ci
npx spago test
```
