# Mathlify – Integration Design Document

## 1. What Is Mathlify?

Mathlify is a **cross-platform Scala 3 library** (JVM, Scala.js, Scala Native) that parses plain-text mathematical expressions into a typed AST, evaluates them numerically, and can serialise to MathML for display on JS.

The library is published under the `io.github.quafadas` organisation as `mathlify`. It has a minimal dependency footprint: only `fastparse` on the core, plus Laminar/scalajs-dom for the js variant.

---

## 2. High-Level Capabilities

### 2.1 Parsing

| Capability | Entry Point | Details |
|---|---|---|
| **AsciiMath → AST** | `AsciiMath.translate(input): Either[String, MathExpr[Double]]` | Full AsciiMath grammar: Greek letters, operators, brackets, subscripts, superscripts, fractions (`/`), roots, sums, integrals, text nodes, colour/style annotations, vectors, and matrices. |
| **Simple math string → AST** | `MathParser.parse(input): Either[String, MathExpr[Double]]` | Lighter-weight parser using fastparse. Supports numbers, symbols, `+`, `-`, `*`, `/`, `^`, parentheses, function calls (`sin`, `cos`, `exp`, `log`, `sqrt`), `\|x\|`, `abs`, `norm`, `floor`, `ceil`, subscripts, sums, integrals. |

**Difference from standard AsciiMath:** every letter after `_` is a subscript, so `X_ij` is X with the subscripts i and j, the same as `X_(ij)`. Standard AsciiMath reads it as `X_i j`.

- Anything that isn't a letter ends the subscript: `x_i y_i` is a product, and `x_2y` is still `x_2` times `y`.
- Only Greek names and infinity are recognised among the letters. `X_mu` is X with μ, while `X_in` has the subscripts i and n, not ∈. For the subscripts m and u, write `X_(m u)`.
- For a word, write `x_text(max)`. `x_max` has the subscripts m, a and x.
- `log`, `lim`, `sum` and other operators keep the standard reading, as does `^`. The only exception is `sum_(in)`, which is over i and n.
- **Numbered names:** a letter and the digits directly after it are one name, so `W1_kj` is an element of W1, shown as W⁽¹⁾ with the subscripts k and j. In standard AsciiMath, `x1` is x times 1: write `x * 1` or `x 1` for that. `x1` and `x_1` are different names, and `2x` is still a product. `x1.5` and `x_i2` are errors.
- In `x_i^y_i`, the second subscript is y's, as x already has one. In `x^y_i` it is x's, as in standard AsciiMath.

Unlike standard AsciiMath, `translate` never leaves out or fills in anything: unbalanced brackets, `x^2^3`, or nothing after `^` are errors that say where the problem is.

Both parsers produce the same `MathExpr[A]` AST.

### 2.2 Expression AST (`MathExpr[A]`)

The AST is a **sealed trait parameterised on the numeric type `A`**. This is the central data structure—everything flows through it.

**Node categories:**

| Category | Nodes |
|---|---|
| Atoms | `Number[A]`, `Symbol`, `Constant` |
| Arithmetic | `Add`, `Sub`, `Mul`, `Div`, `Pow`, `Neg` |
| Structures | `FunctionCall`, `Fraction`, `Root`, `Sum`, `Integral`, `Group` |
| Collections | `MathVector`, `Matrix` |
| Annotations | `Subscript`, `Superscript`, `SubSup`, `Over`, `Under` |
| AsciiMath-specific | `Operator`, `ExprSeq`, `BracketGroup`, `Style`, `TextNode`, `Enclose`, `Color` |

**Key design decisions:**

- **Generic in `A`**: Operations are parameterised so the same AST works with `Double` or any type with the right type class instance — it is an intentional extension point.
- **Covariant (`+A`)**: Leaf nodes like `Symbol` and `Constant` extend `MathExpr[Nothing]` and work in any context.

### 2.3 Evaluation

| Capability | Entry Point | Details |
|---|---|---|
| **Full eval (Double)** | `Evaluator.eval(expr, env)` | Folds constants, substitutes known constants (π, e), evaluates with provided variable bindings. Returns `EvalResult[Double]`. |
| **Generic eval** | `Evaluator.eval[A](expr, env)(using MathTrig[A])` | Same logic, works for any type `A` with a `MathTrig[A]` instance. |
| **Partial eval** | `Evaluator.partialEval(expr, env)` | Evaluates what it can, returns `PartiallyReduced(expr)` if unbound variables remain. |
| **Constant folding** | `Evaluator.foldConstants(expr)` | Simplifies sub-expressions where both sides are numeric (Double only). |
| **Free variable analysis** | `Evaluator.freeVars(expr)` | Returns `Set[String]` of all unbound variable names. |
| **Evaluability check** | `Evaluator.isEvaluable(expr, env)` | Boolean: can the expression be fully evaluated with the given environment? |
| **Parse-and-eval shortcut** | `Evaluator.parseConstant(input)` | AsciiMath → `Option[Double]` in one call. |

**Result type:**

```
sealed trait EvalResult[+A]
  case class Numeric[A](value: A)
  case class PartiallyReduced[A](expr: MathExpr[A])
  case class EvalError(message: String)
```

### 2.3.1 Core AST

`MathExpr` mixes arithmetic with presentation. `Core` is the small computational subset, intended as the starting point for other backends.

| Capability | Entry Point | Details |
|---|---|---|
| **Elaborate** | `Core.elaborate(expr): Either[String, Core]` | Drops grouping and styling, resolves AsciiMath infix sequences, and rejects anything without a computational meaning. |
| **Lower** | `Core.lower[A](expr, env)(using MathTrig[A], MathIndex[A])` | Interprets a `Core` in any algebra. `MathIndex` is only needed for lookups such as `slope_sex`. Does not support indices. |
| **Free variables** | `Core.freeVars(expr): List[String]` | In order of first appearance. |
| **Free indices** | `Core.freeAxes(expr): List[Axis]` | The indices that are not summed over, in order of first appearance. They are the axes of the result. |
| **Evaluate with indices** | `TensorEvaluator.eval[A](expr, env, sizes, order)(using MathTrig[A])` | Computes an expression with indices for tensors with any type of element. A slow but simple reference. |
| **Evaluate on a backend** | `TensorBackend.eval(expr, env, sizes, order)(using TensorBackend[In, T])` | The same with whole arrays. A backend implements the few operations in `TensorBackend`; `ReferenceBackend` is the simplest one. |
| **Gradient with indices** | `TensorReverseDiff.gradient(expr, env, sizes, wrt)(using TensorBackend[In, T])` | In `mathlify-ad`. Reverse mode on any backend, for expressions whose result is a number. Gamma and factorials are not supported yet. |
| **Several lines** | `Line.parse(text): Either[String, List[Line]]` | Named steps, such as `h_k = tanh(sum_j W_kj x_j)`, that later lines can use. Compute them with `TensorBackend.evalLines`, and differentiate the last one with `TensorReverseDiff.gradientLines`. |
| **Layers** | `layer(text, input)`, `>>`, `&&&`, `***`, `shared` | In `mathlify-layers`, for the JVM and JS. Network layers whose formulas, inputs and parameters are checked by the compiler. See below. |
| **vecxt** | `import VecxtBackend.given` | In `mathlify-vecxt`, for the JVM and JS. Evaluates and differentiates with vecxt's `NDArray[Double]`. Simple rather than fast. On the JVM, vecxt needs `--add-modules jdk.incubator.vector`. |

For example, one step of training a neural network with one hidden layer, in the browser or on the JVM:

```scala
import mathlify.*
import mathlify.VecxtBackend.given
import vecxt.all.*

// x and y are the data, and the rest are parameters
val network = Line.parse("""
  h_ik = tanh(sum_j W_kj x_ij + b_k)
  p_i = sum_k v_k h_ik + c
  L = sum_i (p_i - y_i)^2
""")

def step(parameters: Map[String, NDArray[Double]], data: Map[String, NDArray[Double]]) =
  for
    lines <- network
    g <- TensorReverseDiff.gradientLines(lines, parameters ++ data, wrt = Some(parameters.keySet))
  yield parameters.map((name, p) => name -> (p - g.partials(name) * 0.05))
```

#### Layers

If the formula is written in the code, `layer` lets the compiler check it. Every name that isn't the input, or defined by a line, is a parameter, and `>>` makes the output of one layer the input of the next:

```scala
import mathlify.*
import mathlify.Ranked.{mat, vec}

val hidden = layer("h_ik = tanh(sum_j W_kj x_ij + b_k)", input = "x")
val output = layer("p_i = sum_k v_k x_ik + c", input = "x")
val loss = layer("L = sum_i (p_i - y_i)^2", input = "p")
val net = hidden >> hidden >> output

val x = mat(Seq(0.0, 0.0), Seq(0.0, 1.0), Seq(1.0, 0.0), Seq(1.0, 1.0))
val y = vec(0.0, 1.0, 1.0, 0.0)

val trained = (1 to 1000).foldLeft(net.random(x)((k = 4), (k = 3))) { (params, _) =>
  for
    p <- params
    g <- net.gradient(loss)(x, p, (y = y))
    next <- g.descend(p, 0.05)
  yield next
}
val answers = trained.flatMap(net(x)(_))
```

- **Each layer has its own parameters,** as a named tuple: `((W = ..., b = ...), (W = ..., b = ...), (v = ..., c = ...))`. If only one layer has any, it is just that tuple. The gradient, `g.partials`, is arranged in the same way.
- **The compiler checks** the formula, that every parameter is there, and that numbers of indices match, both for parameters and between layers.
- **Sizes are checked before anything is computed,** all at once: `Layer 2: W has 2 columns, but layer 1 makes 3 numbers`.
- **`random` only asks for sizes that nothing else decides,** here the k of each hidden layer.
- **Any backend works.** `num`, `vec` and `mat` make `Tensor`s; for other arrays, `Ranked[2](array)` checks the number of axes.
- **The type says what goes in and out.** `hidden` is a `Layer[(x : 2), (h : 2), Tuple1[(W : 2, b : 1)], Tuple1[(k : Int)]]`: a matrix x, a matrix h, the parameters with their numbers of indices, and the free size. Names don't matter for chaining, only the numbers do. To accept any layer that makes a matrix, write `def f[I, Z, P <: Tuple, S <: Tuple](net: Layer[I, Layer.Output[Z, 2], P, S])`.
- **A layer can have several inputs:** `layer("C_ik = sum_j A_ij B_jk", inputs = ("A", "B"))` is called with a named tuple, `product((A = a, B = b))(EmptyTuple)`. Later in a chain, a layer can have several if the one before it makes as many outputs, with `&&&`. There is no gradient by an input.
- **The output can go without a name** if there is only one line. It is then called `out`, and its indices are in the order in which the formula first mentions them. So `sum_j A_ij B_jk` has rows i and columns k, but `sum_j B_jk A_ij` is its transpose. Write `C_ik =` where that matters.
- `net.lines` is the whole network with numbered names, such as `W1` and `W2`.

`&&&` gives two layers the same input and keeps both outputs. A layer with several inputs can then join them, for example to add a skip connection around `hidden`:

```scala
val same = layer("y_ik = x_ik", input = "x")
val add = layer("z_ik = a_ik + b_ik", inputs = ("a", "b"))
val residual = (hidden &&& same) >> add

val deeper = hidden >> residual >> output
val params = deeper.random(x)((k = 4), (k = 4))
```

- **The brackets are needed:** `>>` comes before `&&&`, so `hidden &&& same >> add` would mean `hidden &&& (same >> add)`.
- **Sizes have to match where the branches join.** Here, both k are 4 because `add` needs h and x to have the same shape.
- **Without a layer to join them, the outputs are a named tuple:** `(hidden &&& same)(x)(params)` gives `(h = ..., y = ...)`. If both have the same name, use their order: `val (a, b) = ...`.
- **A loss can take several outputs too,** as a layer with that many inputs.

`***` puts two layers side by side, each with its own input:

```scala
val x2 = mat(Seq(1.0), Seq(2.0), Seq(3.0), Seq(4.0)) // as many rows as x

val joined = (hidden *** hidden) >> add
val z = joined.random((x, x2))((k = 4), (k = 4)).flatMap(joined((x, x2))(_))
```

Inputs with different names can also be given as a named tuple. `***` comes before `>>`, so unlike `&&&`, it doesn't need the brackets.

These cover the rest of the wiring:

| | |
|---|---|
| `Layer.id[(x : 2)]` | Gives its input as it is, here a matrix. The skip connection above could be `(hidden &&& Layer.id[(x : 2)]) >> add` |
| `net.pick[(1, 0)]` | Chooses outputs by position, counting from 0: `(1, 0)` swaps two, `(0, 0)` copies the first and `1` keeps only the second |
| `f.shared(g => ...)` | Uses a layer in several places with the same parameters |
| `f.loop(3)` | `f >> f >> f` with the same parameters each time |
| `f.stack[3]` | `f >> f >> f` with different parameters each time |
| `layer("p_i = ...", "z", name = "softmax")` | What to call a layer in diagrams, messages and `trace`, instead of `Layer 2` |
| `net.trace(x)(params)` | The value of every line of every layer, to see what happens inside |

For example, a recurrent network that reads two inputs with the same cell:

```scala
val cell = layer("n_ik = tanh(sum_j h_ij W_jk + sum_j x_ij U_jk)", inputs = ("h", "x"))
val rnn = cell.shared(c => (c *** Layer.id[(x : 2)]) >> c)

val h0 = mat(Seq(0.0, 0.0))
val (x1, x2) = (mat(Seq(1.0)), mat(Seq(2.0)))
val weights = (W = mat(Seq(0.1, 0.2), Seq(0.3, 0.4)), U = mat(Seq(0.5, 0.6)))
val state = rnn((h0, x1, x2))(weights) // the parameters of cell, once
```

- **Shared parameters are given once,** and their gradient is that of all the places together. They come before those of the other layers.
- **The function given to `shared` has to use the layer,** and can't keep it for later. Both are errors when the program runs, not when it is compiled.
- **The number of times is part of the program for `stack`,** as it decides how many parameters there are. For `loop`, it can be any number.
- **In a diagram,** a layer whose parameters were used before says so: `Layer 2 (parameters of layer 1)`.
- **Layers with the same name are numbered:** `dense 1`, `dense 2`. That happens if a layer is used several times, as in `dense.stack[2]`.

A layer can look elements up by their position, for example to embed letters and to pick the probability of the right answer:

```scala
val embed = layer("e_ij = C_[x_i, j]", input = "x")
val scores = layer("z_ik = sum_j e_ij W_jk", input = "e")
val softmax = layer("p_ij = e^(z_ij) / (sum_k e^(z_ik))", input = "z")
val crossEntropy = layer("L = -(sum_i log(p_[i, t_i])) / count_i", input = "p")

val net = embed >> scores >> softmax
val letters = Positions(2, 0, 1)
val params = net.random(letters)((x = 27, j = 10), (k = 27)) // 27 letters, with 10 numbers for each
val step = params.flatMap(net.gradient(crossEntropy)(letters, _, (t = Positions(0, 1, 2))))
```

- **The number of things to choose from is called after the positions,** here `x`. Everything that a formula looks up by `x` has that size.
- **Positions are whole numbers, and the compiler checks that.** `embed` is a `Layer[(x : Positions[1]), (e : 2), ...]`. Give it `Positions(2, 0, 1)` or `Positions(targets)` for an `Array[Int]`, with any backend. A layer that calculates numbers can't come before it, so `hidden >> embed` doesn't compile. Whether they are in range is only known when the program runs, as are positions that a formula calculates itself.
- **Positions can't be trained.** So t belongs in the loss, or has to be an input. With t as a parameter of the network, `gradient` and `random` don't compile. A function that takes any network finds out when it runs.
- **Positions go through `Layer.id` unchanged,** which brings them to a later layer: `(softmax *** Layer.id[(t : Positions[1])]) >> pick`.

See `MakemoreSuite` for a larger example: a network with embeddings, batch normalisation and cross-entropy that learns to continue names.

#### What is computed differently from how it is written

`TensorBackend` recognises three patterns in a formula, and computes and differentiates each in one go. `TensorEvaluator` always does exactly what is written, so the tests can compare the two.

- **Sums of products.** `sum_j A_ij B_jk` needs an array of every i×j×k product if it is done step by step. A backend can provide `sumOfProducts` to avoid that, and vecxt's does. It covers sums over several indices, such as `sum_(td) W_ktd E_itd`, and the gradients, which are sums of products too. It is not used if an element is infinite or NaN, or if both sides have an index that is not summed over.
- **The order of products.** `sum_(jk) A_ij B_jk C_kl` gives the same as `(AB)C` or `A(BC)`, but one can take far less work than the other: if C is a single column, `A(BC)` never multiplies two matrices. The sizes are known before anything is computed, so three or more factors are multiplied in the cheapest order, however the sums are grouped in the formula. That is exact for up to 6 factors, and otherwise a good guess (`ProductOrder`). Results can differ in the last digits from the order written, which is still used if a factor or the result isn't finite, or if a backend doesn't implement `isFinite`. Only one formula is reordered at a time: not across lines, or through a function such as tanh.
- **Softmax.** `e^z` is out of range for a z of 710, so `log(sum_k e^(z_k))` takes the largest z out of the sum first. `e^(z_c) / (sum_k e^(z_k))`, and its logarithm, use the same calculation. The pattern has to be within one line: in `p_c = e^(z_c) / (sum_k e^(z_k))` followed by `L = -sum_c y_c log(p_c)`, a p that is rounded to 0 still gives an infinite logarithm. Write cross-entropy as `log(sum_k e^(z_k)) - sum_c y_c z_c` instead.

#### Indices and sums

The number of subscripts says what a variable is: `x` is a scalar, `x_i` a vector and `X_ij` a matrix.

| Written in AsciiMath | Meaning |
|---|---|
| `sum_j A_ij x_j + b_i` | matrix times vector, plus a vector |
| `sum_j A_ij B_jk` | matrix product |
| `A_ij B_ij` | elementwise product |
| `x_i y_j` | outer product |
| `A_ji` | transpose |
| `sum_i (y_i - a x_i)^2` | sum of squares |

- **Only a written `sum` adds anything up.** Unlike Einstein's convention, a repeated index alone does not: `A_ij x_j` is a matrix.
- **A sum covers the product that follows it,** up to the next `+` or `-`. `sum_(ij)` sums over both i and j. Sums have no limits: they run over the whole index.
- **Axes line up by name, never by size.** `A_ij + b_i` adds `b_i` to every element of row i, and nothing is stretched because its size is 1.
- **Each sum has its own index.** A letter can be used by several separate sums, but not both in a sum and outside it: `sum_i x_i + y_i` is an error.
- **Sizes are checked** once there are values. An index that no tensor has, like the j of `sum_(ij) x_i^2`, needs its size to be given.
- **A line can have a name.** `C_ik = sum_j A_ij B_jk` defines C for the lines below it. Every index on the right must be summed over or be on the left, and the order on the left is the order of the axes. Indices belong to their line, so another can use `C_mn`. Each line is computed and differentiated once, however often it is used.
- **`count_n` is how many n there are,** so `(sum_n x_nf) / count_n` is the mean of each column. `count_ij` is the number of pairs, and `count_(ij)` means the same. It takes the size from whatever has that index on the same line. If nothing does, or if the sizes differ, that is an error. It is a constant, so it has no gradient.
- **A position can come from another tensor.** `p_[i, t_i]` is the element of row i at position `t_i`, and `C_[x_i, j]` is row `x_i` of C. Positions count from 0, and anything else is an error. Square and round brackets mean the same after a `_`, but the underscore is needed: `C[x_i]` is a product. Gradients go to p and C. Positions have none, because moving one a little has no meaning. To look up a position itself, give it a name on its own line first.
- **Lookups by a word are declared.** `Core.elaborate(expr, Set("sex"))` makes `slope_sex` the elements of `slope` at the positions in `sex`. Otherwise its subscripts are the indices s, e and x. Only `Core.lower` supports these.

### 2.4 Type Class Algebra

The evaluator is generic over a **type class hierarchy**:

```
MathRing[A]   — zero, one, fromLong, fromDouble, plus, minus, times, negate
  └─ MathField[A]   — + div
       └─ MathPow[A]     — + pow
            └─ MathTrig[A]     — + sin, cos, tan, exp, log, sqrt, and sinh, cosh, tanh by default
                 ├─ MathPiecewise[A]    — + abs, norm, floor, ceil, sgn, min, max, mod (optional)
                 ├─ MathInverseTrig[A]  — + arcsin, arccos, arctan (optional)
                 └─ MathGamma[A]        — + the gamma function, for n! (optional)
```

A `given MathTrig[Double]` is provided out of the box. To evaluate over a custom numeric type, provide a `MathTrig[YourType]` instance. To support `|x|`, `norm`, `floor`, `ceil`, `sgn`, `min`, `max` and `mod` as well, make it a `MathPiecewise[YourType]`, and for inverse trigonometric functions a `MathInverseTrig[YourType]`; otherwise they are reported as unsupported. Both AD modes differentiate `|x|` and scalar `norm` (slope `sign(x)`, and 0 at `x = 0`), but reject `floor`, `ceil` and `sgn` of anything containing a variable, because their gradient is 0 except where they jump. `log` is the natural logarithm, also written `ln`; `log_2(x)` gives other bases. `min` and `max` take two or more arguments, and `x mod y` (or `mod(x, y)`) takes the sign of `y` and binds like multiplication. `n!` is computed as `Gamma(n + 1)`, so it accepts any number and has a gradient; it needs a `MathGamma[YourType]`.

`MathShow[A]` controls display formatting (e.g. `3.0` renders as `"3"` for `Double`).

### 2.5 MathML Serialisation

| Capability | Entry Point | Platform |
|---|---|---|
| **String MathML** | `MathMLSerializer.compile(expr): String` | All (JVM, JS, Native) |
| **DOM MathML** | `MathMLCompiler.compile(expr): dom.Element` | JS only |
| **Laminar rendering** | `LaminarRenderer.render(expr): HtmlElement` | JS only |
| **Reactive rendering** | `LaminarRenderer.render(signal): HtmlElement` | JS only (takes `Signal[MathExpr[Double]]`) |
| **Inline rendering** | `LaminarRenderer.renderInline(expr): HtmlElement` | JS only (produces `<span>`) |

All serialised MathML nodes carry `data-mathlify-id` path attributes for DOM identification and testing.

---

## 3. Platform Matrix

| Feature | JVM | Scala.js | Scala Native |
|---|:---:|:---:|:---:|
| AST (`MathExpr`) | ✓ | ✓ | ✓ |
| `MathParser` | ✓ | ✓ | ✓ |
| `AsciiMath` | ✓ | ✓ | ✓ |
| `Evaluator` | ✓ | ✓ | ✓ |
| `MathMLSerializer` (String) | ✓ | ✓ | ✓ |
| `MathMLCompiler` (DOM) | — | ✓ | — |
| `LaminarRenderer` | — | ✓ | — |

---

## 4. Dependencies

| Dependency | Version | Used By | Platform |
|---|---|---|---|
| `com.lihaoyi::fastparse` | 3.1.1 | `MathParser`, `AsciiMath` | All |
| `com.raquo::laminar` | 18.0.0-M5 | `LaminarRenderer` | JS only |
| `org.scala-js::scalajs-dom` | 2.2.0 | `MathMLCompiler`, `LaminarRenderer` | JS only |

The core AST, AsciiMath parser, evaluator, and string MathML serialiser depend only on `fastparse`. The Laminar/DOM layer is additive. It is a separate JS-only artifact, `mathlify-laminar`, which depends on the core.

---

## 5. Integration Boundaries

### 5.1 Consuming the Library

An upstream library should depend on one of:

| Use Case | Depend On | You Get |
|---|---|---|
| JVM server-side math processing | `mathlify.jvm` | Parse, eval, fold, MathML strings |
| JS app without Laminar | `mathlify.js` | Parse, eval, fold, MathML strings |
| JS app with Laminar UI | `mathlify` (top-level), published as `mathlify-laminar` | Everything in `mathlify.js`, plus DOM compilation + reactive rendering |
| Native CLI / embedded | `mathlify.native` | Parse, eval, fold, MathML strings |

### 5.2 Extension Points

| Extension | Mechanism |
|---|---|
| **Custom numeric types** | Provide a `given MathTrig[T]` to evaluate `MathExpr` over your type (e.g. interval arithmetic, symbolic types, dual numbers). |
| **Custom display** | Provide a `given MathShow[T]` for your type to control how numbers render in MathML. |
| **Custom rendering** | Use `MathMLSerializer.compile` to get a MathML string, then pipe it into your own rendering pipeline (React, htmx, server-side templating, etc.). |
| **AST manipulation** | The AST is a plain sealed trait hierarchy—pattern match and transform it freely (constant folding, symbolic differentiation, optimisation passes, etc.). |

### 5.3 What Mathlify Does NOT Do

- **Symbolic algebra**: No simplification rules, equation solving, or CAS features beyond constant folding.
- **Matrices as first-class evaluables**: `Matrix` and `MathVector` are AST nodes for display; `Evaluator.eval` on them returns an error. `TensorEvaluator` computes with matrices that are variables, written with indices.
- **LaTeX parsing/output**: Input is AsciiMath or the simpler math syntax. Output is MathML, not LaTeX.
- **Implicit summation, or broadcasting by size**: By design. Sums are written, and axes line up by name.
- **Multi-statement / assignment**: The expression language is single-expression. No variable assignment, sequencing, or imperative constructs.
- **Error recovery in parsing**: Both parsers fail-fast. No partial parse results.

---

## 6. Typical Integration Workflow

```
1. Parse:    AsciiMath.translate("x^2 + sin(y)")           →  Right(MathExpr[Double])
2. Analyse:  Evaluator.freeVars(expr)                       →  Set("x", "y")
3. Evaluate: Evaluator.eval(expr, Map("x" → 3.0, "y" → 1.0)) →  Numeric(9.841...)
4. Render:   MathMLSerializer.compile(expr)                 →  "<math xmlns=...>...</math>"
   (or)      LaminarRenderer.render(expr)                   →  HtmlElement (browser)
```

Each step is independent. You can parse and render without evaluating, or evaluate without rendering.

---

## 7. Versioning & Publishing

- Version derived from VCS tags (`VcsVersion`).
- Published to Maven Central under `io.github.quafadas::mathlify`.
- Scala 3.8.x, Scala.js 1.20.x, Scala Native 0.5.x.