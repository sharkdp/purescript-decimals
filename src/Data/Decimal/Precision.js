import Decimal from "decimal.js";

// Each precision has its own constructor. Never change the configuration
// of decimal.js itself or of a constructor already in use.
var constructors = new Map();

export function constructorFor(precision) {
  if (!constructors.has(precision)) {
    constructors.set(precision, Decimal.clone({
      defaults: true,
      precision: precision,
      modulo: Decimal.EUCLID
    }));
  }
  return constructors.get(precision);
}

// decimal.js temporarily raises precision and changes rounding in several
// algorithms. A precision-limit exception can bypass its normal cleanup.
// Restore the same constructor so existing values are protected too.
function guarded(x, operation, y) {
  var C = x.constructor;
  var precision = C.precision;
  var rounding = C.rounding;
  try {
    return operation.call(C, x, y);
  }
  finally {
    C.precision = precision;
    C.rounding = rounding;
  }
}

export function fromNumberImpl(Decimal) {
  return function(x) {
    return new Decimal(x);
  };
}

export { fromNumberImpl as fromIntImpl };

export function convertImpl(Decimal) {
  return function(x) {
    return new Decimal(x).toSignificantDigits();
  };
}

export function divideImpl(Decimal) {
  return function(x) {
    return function(y) {
      return Decimal.div(x, y);
    };
  };
}

export function fromStringImpl(nothing) {
  return function(just) {
    return function(Decimal) {
      return function(str) {
        // Non-decimal literals can use the global constructor for binary powers.
        if (/^[+-]?0[box]/i.test(str)) return nothing;
        try {
          return just(new Decimal(str));
        }
        catch (e) {
          return nothing;
        }
      };
    };
  };
}

export function toNumber(x) {
  return x.toNumber();
}

export function toString(x) {
  return x.toString();
}

export function toFixedString(x) {
  return x.toFixed();
}

export function toPrecision(d) {
  return function (x) {
    return x.toPrecision(d);
  };
}

export function toFixed(d) {
    return function(x) {
        return x.toFixed(d);
    }
}

export function isInteger(x) {
  return x.isInteger();
}

export function isFinite(x) {
  return x.isFinite();
}

export function toSignificantDigits(d) {
  return function (x) {
    return x.toSignificantDigits(d);
  };
}

export function toDecimalPlaces(d) {
  return function (x) {
    return x.toDecimalPlaces(d);
  }
}

export function dAdd(x) {
  return function(y) {
    return x.add(y);
  };
}

export function modulo(x) {
  return function(y) {
    return x.mod(y);
  };
}

export function dMul(x) {
  return function(y) {
    return x.mul(y);
  };
}

// Widen only this calculation. The result keeps the original constructor,
// just as a parsed value can contain more digits than its working precision.
export function mulExact(x) {
  return function(y) {
    var C = x.constructor;
    var digits = x.sd() + y.sd();
    if (!(digits > C.precision)) return x.mul(y);
    var Wide = C.clone({ precision: digits });
    return new C(Wide.mul(x, y));
  };
}

export function sumExactImpl(C) {
  return function(values) {
    // Cover every occupied decimal place, plus room for carries.
    var high = -Infinity, low = Infinity;
    for (var x of values) {
      if (x.isFinite() && !x.isZero()) {
        high = Math.max(high, x.e);
        low = Math.min(low, x.e - x.sd() + 1);
      }
    }
    var digits = high - low + 1 + String(values.length).length;
    var Wide = digits > C.precision ? C.clone({ precision: digits }) : C;
    var sum = new Wide(0);
    for (var value of values) {
      sum = sum.add(value);
    }
    return new C(sum);
  };
}

export function dSub(x) {
  return function(y) {
    return x.minus(y);
  };
}

export function dDiv(x) {
  return function(y) {
    return x.div(y);
  };
}

export function dEquals(x) {
  return function(y) {
    return x.equals(y);
  };
}

export function dCompare(x) {
  return function(y) {
    return x.cmp(y);
  };
}

export function clamp(min) {
  return function(max) {
    return function(x) {
      return x.clamp(min, max);
    };
  }
};

export function abs(x) {
  return x.abs();
}

export function pow(x) {
  return function(y) {
    return guarded(x, x.constructor.pow, y);
  };
}

export function exp(x) {
  return guarded(x, x.constructor.exp);
}

export function acos(x) {
  return guarded(x, x.constructor.acos);
}

export function acosh(x) {
  return guarded(x, x.constructor.acosh);
}

export function asin(x) {
  return guarded(x, x.constructor.asin);
}

export function asinh(x) {
  return guarded(x, x.constructor.asinh);
}

export function atan(x) {
  var C = x.constructor;
  if (!x.isFinite() || x.e >= C.maxE / 2) return guarded(x, C.atan2, 0);
  // |atan(x)| is just below |x|. At an exact midpoint the smaller
  // magnitude wins, even when x cubed is too small to represent.
  if (x.e <= C.minE / 2) return x.toSignificantDigits(C.precision, C.ROUND_HALF_DOWN);
  return guarded(x, C.atan);
}

export function atanh(x) {
  return guarded(x, x.constructor.atanh);
}

export function atan2(x) {
  return function(y) {
    var C = x.constructor;
    // decimal.js reduces atan2 to atan(x / y), which squares its argument.
    // Overflow can leave rounding disabled across all constructors. At these
    // exponents the correction is smaller than any supported precision.
    if (x.isFinite() && y.isFinite() && !x.isZero() && !y.isZero()) {
      var exponent = x.e - y.e;
      if (exponent >= C.maxE / 2) return guarded(x, C.atan2, 0);
      // The quotient exponent can be one less than the difference.
      if (exponent <= C.minE / 2 + 1) {
        if (y.isNegative()) return guarded(x.times(0), C.atan2, y);
        // Resolve the midpoint during division, before the quotient rounds.
        var HalfDown = C.clone({ rounding: C.ROUND_HALF_DOWN });
        return new C(HalfDown.div(x, y));
      }
    }
    return guarded(x, C.atan2, y);
  };
}

export function ceil(x) {
  return x.ceil();
}

export function cos(x) {
  return guarded(x, x.constructor.cos);
}

export function cosh(x) {
  return guarded(x, x.constructor.cosh);
}

export function floor(x) {
  return x.floor();
}

export function ln(x) {
  return guarded(x, x.constructor.ln);
}

export function log2(x) {
  return guarded(x, x.constructor.log2);
}

export function log10(x) {
  return guarded(x, x.constructor.log10);
}

export function max(x) {
  return function(y) {
    return x.constructor.max(x, y);
  };
}

export function min(x) {
  return function(y) {
    return x.constructor.min(x, y);
  };
}

export function round(x) {
  return x.round();
}

export function truncated(x) {
  return x.truncated();
}

export function sin(x) {
  return guarded(x, x.constructor.sin);
}

export function sinh(x) {
  return guarded(x, x.constructor.sinh);
}

export function sqrt(x) {
  return x.sqrt();
}

export function tan(x) {
  return guarded(x, x.constructor.tan);
}

export function tanh(x) {
  return guarded(x, x.constructor.tanh);
}

var p = [
  676.5203681218851,
  -1259.1392167224028,
  771.32342877765313,
  -176.61502916214059,
  12.507343278686905,
  -0.13857109526572012,
  9.9843695780195716e-6,
  1.5056327351493116e-7,
];

export function gammaImpl(z) {
  return guarded(z, gamma);
}

function gamma(z) {
  var Decimal = z.constructor;
  var pi = Decimal.acos(-1);
  var pval, i, x, y, t, zr;
  var one = new Decimal(1.0);
  if (z < 0.5) {
    // Reflection formula
    y = Decimal.div(
          pi,
          Decimal.mul(Decimal.sin(pi.mul(z)), gamma(one.sub(z))));
  }
  else {
    zr = z.sub(one);
    x = new Decimal(0.99999999999980993);
    i = 0;
    for (i = 0; i < p.length; i++) {
      pval = p[i];
      x = x.add(Decimal.div(pval, zr.add(i).add(one)));
    }
    t = zr.add(p.length).sub(0.5);
    y = Decimal.sqrt(pi.mul(2.0))
          .mul(Decimal.pow(t, zr.add(0.5)))
          .mul(Decimal.exp(t.neg()))
          .mul(x);
  }
  if (z.isInteger()) {
    return y.round();
  }
  return y;
}
