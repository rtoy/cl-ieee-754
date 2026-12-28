# CL IEEE-754

IEEE 754 operations on `single-float` and `double-float` for Common
Lisp.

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

### Supported Implementations

| implementation | status | notes |
|---|---|---|
| CMUCL | supported | `float-round-ties-away` fails for negative values that round to zero, because `ftruncate` loses the sign of -0 (fixed by CMUCL issue #761) |
| CCL | supported | same `ftruncate` failure |
| ECL | supported | same `ftruncate` failure; `float-round-exact` can't signal inexact on ECL 24.5, because compiled floating-point operations clear the accrued exception flags |
| SBCL | supported | all tests pass |
| CLISP | not supported | no signed zeros, infinities or NaNs |
| GCL | not supported | `eql`, `float-sign` and the reader ignore the sign of -0; no ASDF 3 |

The library requires signed zeros, infinities and NaNs be supported by
Lisp.

## Functions

All functions are in the `CL-IEEE-754` package and take
`single-float` or `double-float` arguments.  Unless a description says
otherwise, a signaling NaN argument signals invalid, and a NaN result
is a quiet NaN.

### Classification

These examine only the bit pattern of *x*, so they never signal, even
for a signaling NaN.

---

#### `float-nan-p` *x*

Return true if *x* is a quiet or signaling NaN (IEEE 754 isNaN).

---

#### `float-signaling-nan-p` *x*

Return true if *x* is a signaling NaN (IEEE 754 isSignaling).

---

#### `float-infinity-p` *x*

Return true if *x* is positive or negative infinity (IEEE 754
isInfinite).

---

#### `float-finite-p` *x*

Return true if *x* is zero, subnormal or normal, that is, neither a
NaN nor an infinity (IEEE 754 isFinite).

---

#### `float-normal-p` *x*

Return true if *x* is a normal number, that is, not zero, subnormal,
infinite or a NaN (IEEE 754 isNormal).

---

#### `float-subnormal-p` *x*

Return true if *x* is a subnormal (denormal) number (IEEE 754
isSubnormal).

---

#### `float-class` *x*

Return the IEEE 754 class of *x* as a keyword (IEEE 754 class).  The
value is one of

| keyword | class |
|---|---|
| `:signaling-nan` | a signaling NaN |
| `:quiet-nan` | a quiet NaN |
| `:negative-infinity` | negative infinity |
| `:negative-normal` | a negative normal number |
| `:negative-subnormal` | a negative subnormal number |
| `:negative-zero` | negative zero |
| `:positive-zero` | positive zero |
| `:positive-subnormal` | a positive subnormal number |
| `:positive-normal` | a positive normal number |
| `:positive-infinity` | positive infinity |

The sign of a NaN does not affect its class.

---

### Ordering

#### `float-total-order` *x* *y*

Return true if *x* precedes or equals *y* in the IEEE 754 total order
(totalOrder).  *x* and *y* must be floats of the same format.  The
order is

    -NaN < -infinity < negative numbers < -0 < +0
         < positive numbers < +infinity < +NaN

Among NaNs of the same sign, signaling NaNs are nearer to zero than
quiet NaNs, and otherwise NaNs are ordered by payload.  The comparison
uses only the bit patterns, so no floating-point exception is
signaled, even for a signaling NaN.

---

#### `float-total-order-mag` *x* *y*

Return true if the absolute value of *x* precedes or equals the
absolute value of *y* in the IEEE 754 total order (totalOrderMag).
This is `(float-total-order (float-abs x) (float-abs y))`, so the
order is

    0 < subnormals < normals < infinity < signaling NaNs < quiet NaNs

and *x* and its negation compare equal.  *x* and *y* must be floats of
the same format.  No floating-point exception is signaled, even for a
signaling NaN.

---

### Comparisons

#### `float-quiet-<` *x* *y*
#### `float-quiet-<=` *x* *y*
#### `float-quiet->` *x* *y*
#### `float-quiet->=` *x* *y*
#### `float-quiet-=` *x* *y*
#### `float-quiet-/=` *x* *y*
#### `float-quiet-unordered` *x* *y*

Compare *x* and *y* without signaling for a quiet NaN (IEEE 754
compareQuietLess, compareQuietLessEqual, compareQuietGreater,
compareQuietGreaterEqual, compareQuietEqual, compareQuietNotEqual and
compareQuietUnordered).  If neither argument is a NaN, the result is
that of `<`, `<=`, `>`, `>=`, `=` or `/=`, and `float-quiet-unordered`
returns false.  If either argument is a NaN, `float-quiet-/=` and
`float-quiet-unordered` return true and the others return false.  A
signaling NaN signals invalid.  -0 and +0 compare equal.

These correspond to C's `isless`, `islessequal`, `isgreater`,
`isgreaterequal`, `==`, `!=` and `isunordered`.  CL's `<`, `<=`, `>`
and `>=` are IEEE's signaling comparisons, which signal invalid for
any NaN.

---

### Minimum and Maximum

#### `float-fminimum` *x* *y*

Return the lesser of *x* and *y* (IEEE 754 minimum, C `fminimum`).
-0 is treated as less than +0.  If either argument is a NaN, return a
quiet NaN, signaling invalid if either is a signaling NaN.

---

#### `float-fmaximum` *x* *y*

Return the greater of *x* and *y* (IEEE 754 maximum, C `fmaximum`).
-0 is treated as less than +0.  If either argument is a NaN, return a
quiet NaN, signaling invalid if either is a signaling NaN.

---

#### `float-fminimum-num` *x* *y*

Return the lesser of *x* and *y*, treating a NaN as missing data (IEEE
754 minimumNumber, C `fminimum_num`).  -0 is treated as less than +0.
If exactly one argument is a NaN, return the other.  If both are NaNs,
return a quiet NaN.  Signal invalid if either argument is a signaling
NaN, even when the other argument is returned.

---

#### `float-fmaximum-num` *x* *y*

Return the greater of *x* and *y*, treating a NaN as missing data
(IEEE 754 maximumNumber, C `fmaximum_num`).  -0 is treated as less
than +0.  If exactly one argument is a NaN, return the other.  If both
are NaNs, return a quiet NaN.  Signal invalid if either argument is a
signaling NaN, even when the other argument is returned.

---

#### `float-fminimum-mag` *x* *y*

Return whichever of *x* and *y* has the lesser absolute value (IEEE
754 minimumMagnitude, C `fminimum_mag`).  If the absolute values are
equal, return `(float-fminimum x y)`, so that the negative value is
chosen.  If either argument is a NaN, return a quiet NaN, signaling
invalid if either is a signaling NaN.

---

#### `float-fmaximum-mag` *x* *y*

Return whichever of *x* and *y* has the greater absolute value (IEEE
754 maximumMagnitude, C `fmaximum_mag`).  If the absolute values are
equal, return `(float-fmaximum x y)`, so that the positive value is
chosen.  If either argument is a NaN, return a quiet NaN, signaling
invalid if either is a signaling NaN.

---

#### `float-fminimum-mag-num` *x* *y*

Return whichever of *x* and *y* has the lesser absolute value,
treating a NaN as missing data (IEEE 754 minimumMagnitudeNumber, C
`fminimum_mag_num`).  If the absolute values are equal, return
`(float-fminimum x y)`, so that the negative value is chosen.  If
exactly one argument is a NaN, return the other.  If both are NaNs,
return a quiet NaN.  Signal invalid if either argument is a signaling
NaN, even when the other argument is returned.

---

#### `float-fmaximum-mag-num` *x* *y*

Return whichever of *x* and *y* has the greater absolute value,
treating a NaN as missing data (IEEE 754 maximumMagnitudeNumber, C
`fmaximum_mag_num`).  If the absolute values are equal, return
`(float-fmaximum x y)`, so that the positive value is chosen.  If
exactly one argument is a NaN, return the other.  If both are NaNs,
return a quiet NaN.  Signal invalid if either argument is a signaling
NaN, even when the other argument is returned.

---

### Sign Operations

These change only the sign bit, even for a NaN, so a NaN's payload is
preserved and no floating-point exception is signaled, even for a
signaling NaN.

---

#### `float-negate` *x*

Return *x* with its sign bit inverted (IEEE 754 negate).  Unlike
`(- x)`, this works for a signaling NaN.  `(float-negate 0d0)` is
`-0d0`.

---

#### `float-abs` *x*

Return *x* with its sign bit cleared (IEEE 754 abs, C `fabs`).  Unlike
`(abs x)`, this works for a signaling NaN.  `(float-abs -0d0)` is
`0d0`.

---

#### `float-copy-sign` *x* *y*

Return *x* with the sign bit of *y* (IEEE 754 copySign, C `copysign`).
The result has the format of *x*.  The sign of *y* is taken from its
sign bit, so it can be a zero or a NaN: `(float-copy-sign 1d0 -0d0)`
is `-1d0`.

---

### Neighbours

#### `float-next-up` *x*

Return the least float of the format of *x* that is greater than *x*
(IEEE 754 nextUp, C `nextup`).  `(float-next-up -0d0)` and
`(float-next-up 0d0)` are both `least-positive-double-float`.  The
next float after the largest finite value is +infinity, +infinity is
returned unchanged, and the next float after -infinity is the most
negative finite value.  No exception is signaled, except that a
signaling NaN signals invalid.

---

#### `float-next-down` *x*

Return the greatest float of the format of *x* that is less than *x*
(IEEE 754 nextDown, C `nextdown`).  This is
`(float-negate (float-next-up (float-negate x)))`.
`(float-next-down 0d0)` and `(float-next-down -0d0)` are both
`least-negative-double-float`.  The next float below the most negative
finite value is -infinity, -infinity is returned unchanged, and the
next float below +infinity is the largest finite value.  No exception
is signaled, except that a signaling NaN signals invalid.

---

#### `float-next-after` *x* *y*

Return the next float after *x* in the direction of *y*, as C99
`nextafter` does.  If *x* and *y* are equal, return *y*, so that
`(float-next-after 0d0 -0d0)` is `-0d0`.  If either argument is a NaN,
return a quiet NaN, signaling invalid if either is a signaling NaN.
Unlike `float-next-up` and `float-next-down`, this signals overflow
and inexact when *x* is finite and the result is infinite, and
underflow and inexact when the result is subnormal or zero.

---

### Exponents

#### `float-logb` *x*

Return the exponent of *x* as a float of the same format (IEEE 754
logB, C `logb`).  This is the unbiased exponent of *x*, as if its
significand were normalized to [1, 2) and its exponent range were
unbounded, so it is the floor of log2 |*x*|.  `(float-logb 1d0)` is
`0d0`, `(float-logb 5d0)` is `2d0`, and
`(float-logb least-positive-double-float)` is `-1074d0`.  The logb of
infinity is +infinity, and the logb of zero is -infinity, signaling
division-by-zero.

---

#### `float-ilogb` *x*

Return the exponent of *x* as an integer (IEEE 754 logB with an
integer result, C `ilogb`).  This is the same value as `float-logb`
for a finite, nonzero *x*, so `(float-ilogb 5d0)` is `2`.  The result
for a finite, nonzero *x* is in these ranges:

| format | normal | subnormal |
|---|---|---|
| single-float | −126 to 127 | −149 to −127 |
| double-float | −1022 to 1023 | −1074 to −1023 |

For a zero, an infinity or a NaN, signal invalid and return
`+fp-ilogb0+` for a zero, `(1- (expt 2 31))` for an infinity, and
`+fp-ilogbnan+` for a NaN, as C does.  These are all outside the
ranges above.  Both constants are `(- (expt 2 31))`, the values of
C's `FP_ILOGB0` and `FP_ILOGBNAN` on x86-64 with glibc.

---

#### `float-scalb` *x* *n*

Return *x* * 2^*n* for the float *x* and the integer *n*, rounded once
to the format of *x* in the current rounding mode (IEEE 754 scaleB, C
`scalbn`).  *n* can be any integer.  Overflow, underflow and inexact
are signaled as for a single multiplication, so the result is exact
unless it overflows or is subnormal.  Infinities and zeros are
returned unchanged.

---

### Rounding and Remainder

#### `float-round-ties-away` *x*

Round *x* to the nearest integer, rounding ties away from zero (IEEE
754 roundToIntegralTiesToAway, C `round`).  Return a float of the same
format with the sign of *x*, so `(float-round-ties-away 2.5d0)` is
`3d0` and `(float-round-ties-away -0.4d0)` is `-0d0`.  Infinities are
returned unchanged.  Unlike IEEE roundToIntegralTiesToAway, this may
signal inexact when *x* is not an integer.

---

#### `float-round-exact` *x*

Round *x* to an integer in the current rounding mode, signaling
inexact if the result differs from *x* (IEEE 754 roundToIntegralExact,
C `rint`).  Return a float of the same format with the sign of *x*.
In the default round-to-nearest mode, ties are rounded to even, so
`(float-round-exact 2.5d0)` is `2d0` and `(float-round-exact -0.3d0)`
is `-0d0`.  Infinities are returned unchanged.

---

#### `float-remainder` *x* *y*

Return the IEEE 754 remainder of *x* and *y* (C `remainder`).  This is
*x* - *n* * *y*, where *n* is the integer nearest *x*/*y*, with ties
rounded to even, so `(float-remainder 5d0 3d0)` is `-1d0` and
`(float-remainder 5d0 2d0)` is `1d0`.  The result is always exact, and
its absolute value is at most |*y*|/2.  A zero result has the sign of
*x*.  If *y* is infinite and *x* is finite, return *x*.  If *x* is
infinite or *y* is zero, return a quiet NaN, signaling invalid.

---

### NaN Payloads

A payload is a NaN's trailing significand without the quiet bit: 22
bits for single-float, 51 for double-float.  Payloads are passed as
integer-valued floats.  These functions never signal.

---

#### `float-nan-get-payload` *x*

Return the payload of the NaN *x* as a float of the same format, or -1
if *x* is not a NaN (IEEE 754 getPayload, C `getpayload`).

---

#### `float-nan-set-payload` *p*

Return a positive quiet NaN whose payload is the integer value of the
float *p*, in the format of *p*, or +0 if *p* is not a valid payload
(IEEE 754 setPayload, C `setpayload`).

---

#### `float-nan-set-payload-signaling` *p*

Return a positive signaling NaN whose payload is the integer value of
the float *p*, in the format of *p*, or +0 if *p* is not a valid
payload (IEEE 754 setPayloadSignaling, C `setpayloadsig`).  A payload
of 0 is not valid, since that would be an infinity.

---

## Porting

All implementation-specific code is in `src/port.lisp`.  To port this
to another Lisp, it needs to provide several functions there.

### Functions to Provide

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

### What the Implementation Must Support

- **IEEE binary32 and binary64** as `single-float` and `double-float`.
- **Infinities and NaNs as values,** including arithmetic that produces them when the relevant trap is masked. An implementation without them (for example CLISP) can't support this library.
- **Floating-point traps reported as the standard CL conditions:** `floating-point-invalid-operation`, `floating-point-overflow`, `floating-point-underflow`, `division-by-zero` and `floating-point-inexact`. The library raises exceptions with real operations, such as `(+ x x)` on a signaling NaN, and relies on the hardware to signal them.
- **Float arithmetic done by the hardware in the current rounding mode.** `float-round-exact` and `float-scalb` depend on this.
- **`scale-float`** that is exact and signals nothing when both its argument and its result are normal.
- **`notinline` functions not being optimized away.** `%signal-invalid` and `%signal-underflow` are called only for their exceptions.

### Tests

The portability section at the start of `tests/ieee754-tests.lisp`
defines what the tests need from the implementation, with a branch
for each supported Lisp.  A new port needs a branch in each of:

| definition | used for |
|---|---|
| `with-traps-masked` | checking results with traps masked |
| `accrued-exceptions` | reading the accrued exception flags |
| `with-rounding-mode` | setting the rounding mode |
