# Where forward mode AD diverges from Spire

Forward mode computes with Spire's dual numbers, `Jet[Double]`. We treat Spire as the reference, so every place where we don't use its result needs a reason. This lists all of them, for `ForwardDiff.makeMathTrig` and Spire 0.18.0.

A `Jet` holds a **value** and its **partials**, the derivatives with respect to each variable. Below, `4.0 [-4.0, NaN]` means a value of 4, a partial of -4 in `x` and an undefined partial in `y`. The results were produced by running both.

| # | Operation | Differs in | When |
|---|---|---|---|
| [1](#1-the-value-of-a-division) | `a / b` | value, by rounding | often |
| [2](#2-the-value-of-a-power) | `a ^ b` | value, by rounding | often |
| [3](#3-dividing-by-zero) | `a / 0`, `a mod 0`, zeroth root | error instead of infinity or `NaN` | divisor is 0 |
| [4](#4-powers-of-zero-and-of-negative-numbers) | `a ^ b` | value and partials | `a` ≤ 0 |
| [5](#5-zero-to-the-power-zero) | `0 ^ 0` | value and partials | depends on Spire's overload |
| [6](#6-absolute-value-at-zero) | `abs`, `norm` | partials | argument is 0 |
| [7](#7-a-partial-of-zero-stays-zero) | powers and one-argument functions | partials | slope is infinite or `NaN` |
| [8](#8-mod) | `mod` | partials | Spire's are wrong |
| [9](#9-min-and-max) | `min`, `max` | not in Spire for `Jet` | always |
| [10](#10-gamma-and-factorial) | `Gamma`, `n!` | not in Spire for `Jet` | always |
| [11](#11-floor-ceil-and-sgn) | `floor`, `ceil`, `sgn` | error instead of partials | argument has a variable |

## Rounding

### 1. The value of a division

- **Spire:** `a * (1 / b)`, which rounds twice.
- **Ours:** `a / b`. The partials are Spire's.

| | Spire | Ours |
|---|---|---|
| `x / y` at 49, 49 | `0.9999999999999999` | `1.0` |

In a million random divisions the values differed in about 26%, always by one unit in the last place.

**Why:** so that AD returns the same value as evaluating the expression without derivatives. A difference in the last digit becomes a large one at a jump: with Spire's value, `-3 mod (y/y)` can be `0.9999999999999996` instead of `0`.

### 2. The value of a power

- **Spire:** `exp(b * log(a))` for a positive base.
- **Ours:** `math.pow(a, b)`. For a positive base the partials are Spire's.

| | Spire | Ours |
|---|---|---|
| `x^3` at 2 | `7.999999999999998` | `8.0` |

In a million random powers the values differed in about 32%, by at most 4 parts in 10¹⁵.

**Why:** as for division. `x^3` at 2 should also display as 8.

## Special points

### 3. Dividing by zero

- **Spire:** infinity or `NaN`.
- **Ours:** the error `Division by zero`. `Evaluator` raises it, using our `isZero`, which looks only at the value of the `Jet`.

| | Spire | Ours |
|---|---|---|
| `x / y` at 1, 0 | `Infinity [NaN, -Infinity]` | error |
| `x / y` at 0, 0 | `NaN [NaN, NaN]` | error |
| `x mod y` at 1, 0 | `NaN [NaN, NaN]` | error |

**Why:** evaluating without derivatives already gave this error, and so did AD when the divisor was a constant. Now it doesn't depend on whether the divisor contains a variable, and reverse mode does the same.

**Not consistent yet:** `x^y` at 0, -1 is also a division by zero, but gives `Infinity [-Infinity, -Infinity]`. Spire throws an exception.

### 4. Powers of zero and of negative numbers

- **Spire:** the general `pow` takes `log(a)`, so for `a` ≤ 0 it gives `NaN` for every partial, and for `a` < 0 for the value too. It throws at `a` = 0 if `b` < 1 and is not a constant 0. Its separate `pow(Int)` handles negative bases correctly.
- **Ours:** if the exponent is a constant whole number (other than 0, or a negative one with a base of 0), Spire's `pow(Int)`. Otherwise our own rule:
  - slope in the base: `b * a^(b-1)`, or 0 if `b` = 0
  - slope in the exponent: `a^b * ln(a)`, or 0 if `a` = 0 and `b` ≥ 0

| | Spire's general `pow` | Ours |
|---|---|---|
| `x^2` at -2 | `NaN [NaN, NaN]` | `4.0 [-4.0, 0.0]` |
| `x^y` at -2, 2 | `NaN [NaN, NaN]` | `4.0 [-4.0, NaN]` |
| `x^y` at 0, 2 | `0.0 [NaN, NaN]` | `0.0 [0.0, 0.0]` |
| `x^y` at 0, 0.5 | throws | `0.0 [Infinity, 0.0]` |

**Why:** `x^2` at -2 is ordinary and has to work. In `x^y` at -2, 2 the slope in `x` is well defined; only the slope in `y` is not, because `(-2)^y` is not real for `y` near 2.

**Unaffected:** `x^2.5` at -2 is `NaN` in both. So is `root(3)(x)` at -8, although the real cube root is -2, because it is computed as `x^(1/3)`.

### 5. Zero to the power zero

Spire's answer depends on which overload is called:

| `x^0` at 0 | Result |
|---|---|
| Spire, exponent a constant `Jet` | `1.0 [0.0, 0.0]` |
| Spire, exponent a `Jet` that varies | throws |
| Spire, exponent a `Double` | throws |
| Spire, exponent an `Int` | `1.0 [NaN, NaN]` |
| Ours, always | `1.0 [0.0, 0.0]` |

**Why:** `x^0` is 1 everywhere, so its slope is 0. For a varying exponent this is a convention: `0^y` jumps from 0 to 1 at `y` = 0, so it has no derivative there.

### 6. Absolute value at zero

| | Spire | Ours |
|---|---|---|
| `abs(x)` at 0 | `0.0 [1.0, 0.0]` | `0.0 [0.0, 0.0]` |

Everywhere else we use Spire's.

**Why:** `|x|` has a corner at 0 and no derivative. Any number from -1 to 1 is a valid subgradient. We chose 0 because it favours neither side, and reverse mode uses it too. Spire treats 0 as positive.

### 7. A partial of zero stays zero

- **Spire:** multiplies every partial by the slope of the function. If the slope is infinite or `NaN`, a partial of 0 becomes `NaN`.
- **Ours:** a partial that is 0 going in is 0 coming out. This applies to powers and to functions of one argument. All other partials are Spire's.

| | Spire | Ours |
|---|---|---|
| `sqrt(x) + 3y` at 0, 1 | `3.0 [Infinity, NaN]` | `3.0 [Infinity, 3.0]` |
| `sqrt(x^2)` at 0 | `0.0 [NaN, NaN]` | `0.0 [0.0, 0.0]` |

**Why:** in the first example `sqrt(x)` does not depend on `y` at all, so the slope in `y` is exactly 3.

**Worth questioning:** the second example is different. There the 0 is the slope of `x^2` at that point, not the absence of a variable. `sqrt(x^2)` is `|x|`, so 0 agrees with [6](#6-absolute-value-at-zero), but in general zero times infinity is undefined and `NaN` would be defensible.

**Not covered:** multiplication is Spire's, so `sqrt(x) * y` at 0, 0 still gives `NaN` in `x`.

## Operations where we don't use Spire's

### 8. mod

- **Spire:** `%` is `a - floor(a / b) * b`, but it also applies `floor` to the partials of `a / b`, where it should set them to 0.
- **Ours:** we compute the whole number `n = floor(a / b)`, and Spire differentiates `a - b * n` with `n` as a plain number.

| | Spire | Ours |
|---|---|---|
| `x mod y` at 7.5, 2 | `1.5 [1.0, 1.0]` | `1.5 [1.0, -3.0]` |

**Why:** Spire's partials are wrong. Near this point `7.5 mod y` is `7.5 - 3y`, so the slope in `y` is -3.

In full: writing `dq` for a partial of `a / b`, Spire's result is `da - n * db - b * floor(dq)`. The last term should not be there. It vanishes only if 0 ≤ `dq` < 1, so Spire is sometimes right by coincidence. A check that needs no calculus: partials must scale with their input, but for `7.5 mod 2` with `da` = 1, 2, 3 Spire gives 1, 0, 1. Its difference quotients, using only its own values, agree with ours.

**Convention:** where `a / b` is a whole number, `mod` jumps and has no derivative. We give the slope of the piece that starts there: `x mod y` at 6, 3 is `0.0 [1.0, -2.0]`.

### 9. min and max

- **Spire:** none for `Jet`, which has no ordering.
- **Ours:** the argument with the smaller or larger value, unchanged. If they are equal, their average. If either is `NaN`, `NaN`.

| | Ours |
|---|---|
| `max(x, y)` at 3, 2 | `3.0 [1.0, 0.0]` |
| `max(x, y)` at 2, 2 | `2.0 [0.5, 0.5]` |

**Why:** a tie is a corner, like `|x|` at 0. Averaging favours neither argument, and makes `max(x, -x)` agree with `|x|`.

### 10. Gamma and factorial

- **Spire:** no gamma function for `Jet`.
- **Ours:** `n!` is `Gamma(n + 1)`. The slope is `Gamma(a) * digamma(a)`. Both functions are our own, in `SpecialFunctions`.

| | Ours |
|---|---|
| `x!` at 3 | `6.0 [7.536706010590682, 0.0]` |

**Why:** there is nothing in Spire to use. This makes it the least independently checked item here: forward and reverse mode share `SpecialFunctions`, so the checks that count are the reference values in `EvaluatorSuite` and the numerical derivative in `AdPropertySuite`.

### 11. floor, ceil and sgn

- **Spire:** `floor` and `ceil` apply themselves to the partials, the same mistake as in `mod`. `signum` returns an `Int`, without partials.
- **Ours:** an error if the argument contains a variable. If it is constant, its value.

| | Spire | Ours |
|---|---|---|
| `floor(x)` at 2.5 | `2.0 [1.0, 0.0]` | error |

**Why:** the slope is 0 wherever it exists, so Spire's 1 is wrong. We return an error rather than 0 because a gradient of 0 is useless, and more likely a mistake than intended. See `StepFunction`.

## What we take from Spire unchanged

- `+`, `-`, `*` and negation, entirely.
- `sin`, `cos`, `tan`, `exp`, `log`, `sqrt`, `sinh`, `cosh`, `tanh`, `arcsin`, `arccos` and `arctan`, apart from [7](#7-a-partial-of-zero-stays-zero).

`sec`, `csc`, `cot` and their hyperbolic versions, `log_b` and nth roots are built from these, division and powers.

Constants are simplified before Spire is involved: in `x * (2/3)`, it never sees `2/3`.

## How this is checked

`AdPropertySuite` compares forward mode with reverse mode, `Core` and a numerical derivative on random expressions. It checks gradients only away from the special points above, where a numerical derivative means nothing. Items 3 to 7 therefore rest on the reasoning here and on the examples in `ForwardDiffSuite` and `ReverseDiffSuite`.
