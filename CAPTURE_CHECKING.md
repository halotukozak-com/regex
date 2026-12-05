# Capture checking

Capture checking and separation checking are switched on per file, with

```scala
import language.experimental.captureChecking
import language.experimental.separationChecking
```

right after the `package` clause, in sources and tests alike (Scala 3.9.0 needs both imports for separation checking).
There is no global `-language:experimental.*` flag: a file that cannot be checked yet stays out, with a comment at its
top saying why, and is listed below. scalafmt runs with the `scala3Future` dialect, which parses the capture checking
syntax.

Checked with Scala 3.9.0 on the JVM. Every file has capture checking on. Every file not listed here also has
separation checking on.

## Files with capture checking but without separation checking

| File | Reason |
|------|--------|
| `src/Capture.scala` | [`Array` does not conform to a plain `Array`](#array-does-not-conform-to-a-plain-array) |
| `src/Regex.scala` | [`Array` does not conform to a plain `Array`](#array-does-not-conform-to-a-plain-array) |
| `src/TokenMatcher.scala` | [`Array` does not conform to a plain `Array`](#array-does-not-conform-to-a-plain-array) |
| `test/src/TokenMatcherMacroTest.scala` | [`Array` does not conform to a plain `Array`](#array-does-not-conform-to-a-plain-array) |
| `src/RegexParser.scala` | [Mutable variables in a class that is not `Stateful`](#mutable-variables-in-a-class-that-is-not-stateful) |

## Reasons

### `Array` does not conform to a plain `Array`

With separation checking an `Array[T]` value has the type `Array[T]^{any.rd}`. It no longer conforms to `Array[T]`, to
`(Array[T] | Null)^'s` or to a pure class where the code, a library signature (`String.split`) or a generated class
(`TokenMatcher`, which holds its tables as `Array[Int]` vals) expects one:

```
Found:    Array[String]^{any.rd}
Required: Array[String]
Note that capability `any.rd` cannot flow into capture set {}.
```

### Mutable variables in a class that is not `Stateful`

`RegexParser` keeps its cursor in `var pos` and `var caseInsensitive`: `Mutable variable pos is defined in a class that
does not extend Stateful or Mutable. The variable needs to be annotated with untrackedCaptures to allow this.`
