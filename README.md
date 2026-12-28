# CL IEEE-754

## How to Use

To load this package, do:
```lisp
(asdf:load-asd "<path>/ieee754.asd")
(asdf:load-system "ieee754")
```
After loading the package, you can run the tests using:
```lisp
(ql:quickload "ieee754/tests")
(asdf:test-system "ieee754")
```
The tests use fiveam so using quicklisp is the easiest way to make
fiveam available.

### Supported implementations

| implementation | status | notes |
|---|---|---|
| CMUCL | supported | `float-round-ties-away` fails for negative values that round to zero, because `ftruncate` loses the sign of -0 (fixed by CMUCL issue #761) |
| CCL | supported | same `ftruncate` failure |
| ECL | supported | same `ftruncate` failure; `float-round-exact` can't signal inexact on ECL 24.5, because compiled floating-point operations clear the accrued exception flags |
| SBCL | supported | all tests pass |
| CLISP | not supported | no signed zeros, infinities or NaNs |
| GCL | not supported | `eql`, `float-sign` and the reader ignore the sign of -0; no ASDF 3 |

The library requires signed zeros, infinities and NaNs be supported by Lisp.

## Functions

IEEE 754 operations on `single-float` and `double-float`. Functions
marked *quiet* never signal, even for a signaling NaN. Elsewhere, a
signaling NaN signals invalid and a quiet NaN is returned.

These are all functions in the "CL-IEEE-754" package.

### Classification (quiet)

| function | IEEE 754 | returns true for |
|---|---|---|
| `float-nan-p` | isNaN | any NaN |
| `float-signaling-nan-p` | isSignaling | a signaling NaN |
| `float-infinity-p` | isInfinite | ±infinity |
| `float-finite-p` | isFinite | zero, subnormal or normal |
| `float-normal-p` | isNormal | a normal number |
| `float-subnormal-p` | isSubnormal | a subnormal number |
| `float-class` | class | returns one of ten keywords, `:signaling-nan` … `:positive-infinity` |

### Ordering (quiet)

| function | IEEE 754 |
|---|---|
| `float-total-order` | totalOrder |
| `float-total-order-mag` | totalOrderMag |

### Comparisons

Quiet for quiet NaNs. A NaN makes `float-quiet-/=` and `float-quiet-unordered` true, and the others false.

| function | IEEE 754 | C |
|---|---|---|
| `float-quiet-<` | compareQuietLess | `isless` |
| `float-quiet-<=` | compareQuietLessEqual | `islessequal` |
| `float-quiet->` | compareQuietGreater | `isgreater` |
| `float-quiet->=` | compareQuietGreaterEqual | `isgreaterequal` |
| `float-quiet-=` | compareQuietEqual | `==` |
| `float-quiet-/=` | compareQuietNotEqual | `!=` |
| `float-quiet-unordered` | compareQuietUnordered | `isunordered` |

### Minimum and maximum

-0 is less than +0. `-num` versions treat a NaN as missing data. `-mag` versions compare absolute values, with ties going to the plain version.

| function | IEEE 754 | C |
|---|---|---|
| `float-fminimum`, `float-fmaximum` | minimum, maximum | `fminimum`, `fmaximum` |
| `float-fminimum-num`, `float-fmaximum-num` | minimumNumber, maximumNumber | `fminimum_num`, `fmaximum_num` |
| `float-fminimum-mag`, `float-fmaximum-mag` | minimumMagnitude, maximumMagnitude | `fminimum_mag`, `fmaximum_mag` |
| `float-fminimum-mag-num`, `float-fmaximum-mag-num` | minimumMagnitudeNumber, maximumMagnitudeNumber | `fminimum_mag_num`, `fmaximum_mag_num` |

### Sign operations (quiet)

| function | IEEE 754 | C |
|---|---|---|
| `float-negate` | negate | |
| `float-abs` | abs | `fabs` |
| `float-copy-sign` | copySign | `copysign` |

### Neighbours

| function | IEEE 754 | C |
|---|---|---|
| `float-next-up` | nextUp | `nextup` |
| `float-next-down` | nextDown | `nextdown` |
| `float-next-after` | nextafter (1985) | `nextafter`; signals overflow and underflow like C |

### Exponents

| function | IEEE 754 | C |
|---|---|---|
| `float-logb` | logB | `logb`; returns a float |
| `float-scalb` | scaleB | `scalbn` |

### Rounding and remainder

| function | IEEE 754 | C |
|---|---|---|
| `float-round-ties-away` | roundToIntegralTiesToAway | `round` |
| `float-round-exact` | roundToIntegralExact | `rint` |
| `float-remainder` | remainder | `remainder`; exact for all inputs |

## Payloads (quiet)

A payload is the NaN's trailing significand without the quiet bit: 22 bits for single, 51 for double. Payloads are passed as integer-valued floats.

| function | IEEE 754 | C |
|---|---|---|
| `float-get-payload` | getPayload | `getpayload`; -1 if not a NaN |
| `float-set-payload` | setPayload | `setpayload`; a quiet NaN, or +0 if the payload is invalid |
| `float-set-payload-signaling` | setPayloadSignaling | `setpayloadsig`; a signaling NaN, or +0 if the payload is invalid (including 0) |

## Porting

To port this to other lisps, the lispp needs to provide several
functions:

### Functions to provide

The library reaches the implementation through four functions.

| function | does |
|---|---|
| `single-float-bits` | single-float → its 32-bit pattern, as a signed integer |
| `double-float-bits` | double-float → its 64-bit pattern, as a signed integer |
| `make-single-float` | signed 32-bit pattern → single-float |
| `make-double-float` | signed 64-bit pattern → double-float |

They must be exact bit copies for every value, NaN payloads and
signaling NaNs included. In particular, converting a signaling NaN
must not quiet it or signal.

### What the implementation must support

- **IEEE binary32 and binary64** as `single-float` and `double-float`.
- **Infinities and NaNs as values,** including arithmetic that produces them when the relevant trap is masked. An implementation without them (for example CLISP) can't support this library.
- **Floating-point traps reported as the standard CL conditions:** `floating-point-invalid-operation`, `floating-point-overflow`, `floating-point-underflow`, `division-by-zero` and `floating-point-inexact`. The library raises exceptions with real operations, such as `(+ x x)` on a signaling NaN, and relies on the hardware to signal them.
- **Float arithmetic done by the hardware in the current rounding mode.** `float-round-exact` and `float-scalb` depend on this.
- **`scale-float`** that is exact and signals nothing when both its argument and its result are normal.
- **`notinline` functions not being optimized away.** `%signal-invalid` and `%signal-underflow` are called only for their exceptions.

### Tests

The tests also use CMUCL extensions, which would need equivalents:

| CMUCL | used for |
|---|---|
| `ext:single-float-positive-infinity` and the other three infinity constants | test values |
| `ext:with-float-traps-masked` | checking results with traps masked |
| `ext:get-floating-point-modes`, `ext:set-floating-point-modes` | reading accrued exception flags, setting the rounding mode |


