package halotukozak.regex

import language.experimental.captureChecking

// separation checking is off here: `Array` values have the type `Array[T]^{any.rd}` and do not conform where a plain
// `Array[T]` or a pure type is expected (see CAPTURE_CHECKING.md)

import halotukozak.commons.deepRecursive

import scala.annotation.{publicInBinary, tailrec, threadUnsafe, unused}
import scala.collection.immutable.SortedSet
import scala.collection.mutable
import scala.quoted.{Expr, Quotes, ToExpr, Varargs}
import scala.util.hashing.MurmurHash3

/**
 * The `args` parameter only exists so this satisfies the shape Scala's `StringContext`
 * interpolation desugaring requires (`sc"..."` lowers to `sc.regex(interpolatedExprs*)`); the
 * pattern itself is built purely from the string-literal parts, so splices are not supported.
 *
 * `sc` must be `inline` too: without it, the compiler binds the extension receiver to a
 * synthetic proxy val before splicing, so `'sc` inside the macro body no longer refers to the
 * literal `StringContext(...)` call and `scExpr.value` always sees `None` — silently
 * degrading every `regex"..."` call to the runtime-parsing fallback instead of validating at
 * compile time.
 */
extension (inline sc: StringContext) inline def regex(@unused args: Any*): Regex = ${ regexInterpolatorImpl('sc) }

@publicInBinary private[regex] def regexInterpolatorImpl(scExpr: Expr[StringContext])(using quotes: Quotes)
  : Expr[Regex] =
  import quotes.reflect.*
  scExpr.value match
    case Some(sc) =>
      val pattern = sc.parts.mkString
      RegexParser.parse(pattern) match
        case Left(error) =>
          report.errorAndAbort(s"Regex parse error: ${error.toString}")
        case Right(regex) =>
          Expr(regex)
    case None =>
      '{
        RegexParser.parse(${ scExpr }.parts.mkString) match
          case Left(error) => throw IllegalArgumentException(s"Regex parse error: ${error.toString}")
          case Right(regex) => regex
      }

/**
 * A symbolic regex algebra with exact language containment ("is this pattern a subset of
 * that one?") in addition to the usual construction combinators — not just string matching.
 * Pure Scala, no `java.util.regex` (or any other JVM-only API) anywhere in the implementation,
 * so it compiles and runs identically on the JVM, Scala.js, and Scala Native.
 *
 * Construct via smart factories on the companion ([[Regex.lit]], [[Regex.literal]],
 * [[Regex.range]], [[Regex.apply]], [[Regex.alt]], [[Regex.inter]], [[Regex.all]]) and
 * member combinators (`a concat b`, `a | b`, `a & b`, `!a`, `r.star`, `r.repeat(n, m)`).
 * Raw case class constructors are inaccessible — only pattern matching via the
 * generated `unapply` methods is allowed.
 *
 * Supports literals, escapes (\d \D \s \S \w \W \t \n \r \f \a \e \v \cX \0[n[n]] \xhh
 * \x{h...h} \uhhhh \Q...\E \R and meta-escapes), Unicode property escapes `\p{...}` `\P{...}`
 * (general categories and ASCII-only POSIX classes; see [[UnicodeCategories]]), character
 * classes (including ranges, negation, nested subclasses, and `&&` intersection), `.`,
 * alternation `|`, capturing groups `(...)`, named groups `(?<name>...)`, non-capturing groups
 * `(?:...)`, lookahead `(?=...)` `(?!...)`, the `i` inline flag `(?i)` `(?-i)` `(?i:...)`
 * `(?-i:...)`, anchors `^` `$` `\A` `\Z` `\z`, quantifiers `*` `+` `?` `{n}` `{n,}` `{n,m}`
 * (bounds capped at [[Regex.maxRepeatBound]]).
 *
 * Capturing groups are recognized structurally (numbered/named correctly, and fully
 * transparent to every containment/matching operation - see [[Regex.Group]] and [[Subset]]'s
 * doc comment) but their captured spans aren't extractable yet - that's tracked separately.
 *
 * Unsupported (parser returns [[RegexParseError.UnsupportedFeature]]):
 * word-boundary anchors `\b` `\B`, `\G`, lookbehind `(?<=` `(?<!`,
 * backreferences `\1`..`\9` `\k<name>` `\g{...}`, Unicode script/block properties
 * (`\p{IsGreek}`, `\p{InGreek}`), grapheme clusters `\X`.
 *
 * For subset/emptiness/nullability queries and Brzozowski derivatives, see [[Subset]].
 */
enum Regex:

  /** Matches the empty string ε. */
  case Eps

  /** Matches no string. */
  case Empty

  /** Matches any single code point in `set`. */
  case Chars private[Regex] (set: CharSet)

  /** Concatenation `a · b`. */
  case Concat private[Regex] (a: Regex, b: Regex)

  /**
   * Alternation. Always size ≥ 2. `parts` is an [[AltBranches]], not a plain [[Set]] like
   * [[Inter]]: it still needs Set-like equality/hashing for ACI normalization (two `Alt`s built
   * from the same branches must be `==` and hash identically regardless of order, or
   * `Subset.isEmpty`'s visited-state dedup - and the finite-derivative-state-space guarantee it
   * relies on - would silently stop collapsing equivalent states) - see [[AltBranches]]'s own
   * `equals`/`hashCode`. But *iteration* order matters too, unlike `Inter`: it's a pattern's only
   * record of alternation branch priority (`a|b` prefers `a`), which every no-backtracking
   * submatch algorithm needs for leftmost-first disambiguation (see `Capture.scala`) and which
   * nothing before that ever needed to preserve. `Regex.alt`/`|` build it in exactly the order
   * they're given (deduplicated, first occurrence kept) rather than normalizing it away.
   *
   * (A Scala 3 enum case can't carry its own `equals`/`hashCode` override directly - only plain
   * classes can - hence `AltBranches` being a separate wrapper type instead of `Alt`'s stored
   * field simply being an order-preserving `Vector[Regex]` with the override inline.)
   */
  case Alt private[Regex] (parts: AltBranches)

  /** Intersection. Stored as a [[Set]] for ACI normalization. Always size ≥ 2. */
  case Inter private[Regex] (parts: Set[Regex])

  /** Kleene star `r*`. */
  case Star private[Regex] (r: Regex)

  /**
   * Bounded repetition `r{lo,hi}` (`hi` may be `Int.MaxValue` for the unbounded `{lo,}` form).
   * Kept as a single node carrying `lo`/`hi` symbolically, instead of unfolding into that many
   * copies of `r` - see [[Regex.repeat]] for why, and [[Subset.rawDerive]] for how a Brzozowski
   * derivative is taken through it without ever materializing the unfolded form.
   */
  case Repeat private[Regex] (r: Regex, lo: Int, hi: Int)

  /** Complement `¬r`. */
  case Compl private[Regex] (r: Regex)

  /**
   * Zero-width lookahead assertion. `positive = true` is `(?=r)`: holds at a position iff some
   * prefix of the string remaining there is in `L(r)`, without consuming any of it.
   * `positive = false` is `(?!r)`: holds iff no such prefix exists.
   */
  case Look private[Regex] (r: Regex, positive: Boolean)

  /**
   * `^`/`\A` (start-of-input anchor). Unlike [[Look]], this can't be resolved by re-deriving a
   * sub-pattern alongside whatever follows it - it's satisfied only in the state before any
   * character has been consumed *by anything*, anywhere in the whole match, not just locally at
   * this node. See [[Subset.derive]]'s unconditional post-pass, which is what actually enforces
   * that. `$`/`\Z`/`\z` don't need an equivalent node - under this library's whole-string
   * `matches()` semantics they're all exactly `(?!.)` (negative lookahead of any code point),
   * expressed directly with [[Look]] at parse time.
   */
  case StartAnchor

  /**
   * Capturing group `(...)` / named group `(?<name>...)`. Purely a marker for *where* a
   * capture begins and ends - `L(Group(_, _, inner)) = L(inner)` exactly, and every operation
   * in this file (`nullable`, `alphabetBoundaries`, `hasStartAnchor`, and every smart
   * constructor) treats it as fully transparent, recursing straight through to `inner`.
   * [[Subset]] goes one step further and erases every `Group` node outright before ever
   * deriving through it (see that file's doc comment for why) - so this node only matters to
   * code that walks a `Regex` tree directly looking for where groups are, not to anything
   * answering a containment/matching question through [[Subset]].
   *
   * `index` is the group's 1-based number, assigned left-to-right by opening paren (0 is
   * reserved for "the whole match", which isn't its own node); `name` is `Some` for
   * `(?<name>...)`, `None` for a bare `(...)`. `(?:...)` (explicitly non-capturing) produces no
   * `Group` node at all, same as today.
   */
  case Group private[Regex] (index: Int, name: Option[String], inner: Regex)

  /**
   * Cached: this tree is immutable and gets hashed repeatedly by the `Set`-based ACI
   * normalization in `Regex.alt`/`Regex.inter` and by the visited-state set driving
   * Brzozowski derivative exploration in [[Subset]] — recomputing structurally every time
   * would walk the whole subtree on each lookup.
   */
  override lazy val hashCode: Int = MurmurHash3.caseClassHash(this)

  /**
   * Cached: nullability is invariant per node but gets re-queried by `Subset.deriveImpl`'s
   * `Concat` case on every derivative step (once per representative char, for every `Concat`
   * node on the path) — recomputing structurally every time would re-walk the same subtree
   * over and over during Brzozowski derivative exploration.
   */
  @threadUnsafe lazy val nullable: Boolean = this match
    case Eps => true
    case Empty | Chars(_) => false
    case Concat(a, b) => a.nullable && b.nullable
    case Alt(parts) => parts.exists(_.nullable)
    case Inter(parts) => parts.forall(_.nullable)
    case Star(_) => true
    case Repeat(r, lo, _) => lo == 0 || r.nullable
    case Compl(inner) => !inner.nullable
    case Look(r, positive) => if positive then r.nullable else !r.nullable
    case StartAnchor => true
    case Group(_, _, inner) => inner.nullable

  /**
   * Cached: sorted boundary points (range starts, and one-past-the-end of range ends) of
   * every [[Chars]] leaf reachable from this node — the raw material `Subset.partitionReps`
   * combines with the sentinels `0`/`CharSet.maxCodePoint + 1` to pick one representative
   * code point per equivalence class of the alphabet partition. This is queried once per
   * BFS state during `Subset.isEmptyImpl`/`subset`; recomputing it by re-walking the whole
   * subtree on every state (most of which share large unchanged substructures across
   * consecutive derivative steps) would repeatedly re-derive the same per-node result.
   */
  @threadUnsafe lazy val alphabetBoundaries: SortedSet[Int] = this match
    case Eps | Empty => SortedSet.empty
    case Chars(set) => SortedSet.from(set.iterator.flatMap(r => Iterator(r.lo, r.hi + 1)))
    case Concat(a, b) => a.alphabetBoundaries ++ b.alphabetBoundaries
    case Alt(parts) => parts.iterator.map(_.alphabetBoundaries).reduce(_ ++ _)
    case Inter(parts) => parts.iterator.map(_.alphabetBoundaries).reduce(_ ++ _)
    case Star(inner) => inner.alphabetBoundaries
    case Repeat(inner, _, _) => inner.alphabetBoundaries
    case Compl(inner) => inner.alphabetBoundaries
    case Look(r, _) => r.alphabetBoundaries
    case StartAnchor => SortedSet.empty
    case Group(_, _, inner) => inner.alphabetBoundaries

  /**
   * Cached: `true` iff `^`/`\A` occurs anywhere in this tree, including inside [[Look]] bodies
   * (a start-anchor there refers to the same global position as the `Look` node itself) and
   * [[Star]] bodies (loop iterations past the first can never be at position 0 again). Guards
   * `Subset.derive`'s post-derivation strip pass so it's a single cheap check - not a tree
   * walk - for the overwhelming majority of patterns that never use `^`/`\A` at all.
   *
   * Deliberately plain structural recursion through each child's own `.hasStartAnchor` (not a
   * worklist loop): `Subset.stripStartAnchor` re-checks this at every level of its own descent,
   * relying on it being O(1) once the top-level check has run - which only holds if reaching a
   * child here forces (and permanently caches, via that child's own `lazy val`) that child's
   * result too. A worklist loop computing the boolean inline, without ever touching each
   * child's own `hasStartAnchor`, would lose exactly that cross-node memoization and turn
   * `stripStartAnchor`'s per-level "cheap check" into a fresh sub-tree walk at every level -
   * same trade `nullable`/`alphabetBoundaries` above already decline for the same reason, and
   * (like them) can't use `deepRecursive` either: a `lazy val`'s self-references are bare
   * `Select`s, not `Apply` nodes, so the macro has nothing to trampoline. Shares their same
   * pre-existing, accepted stack-depth ceiling as a result.
   */
  @threadUnsafe lazy val hasStartAnchor: Boolean = this match
    case StartAnchor => true
    case Eps | Empty | Chars(_) => false
    case Concat(a, b) => a.hasStartAnchor || b.hasStartAnchor
    case Alt(parts) => parts.exists(_.hasStartAnchor)
    case Inter(parts) => parts.exists(_.hasStartAnchor)
    case Star(inner) => inner.hasStartAnchor
    case Repeat(inner, _, _) => inner.hasStartAnchor
    case Compl(inner) => inner.hasStartAnchor
    case Look(r, _) => r.hasStartAnchor
    case Group(_, _, inner) => inner.hasStartAnchor

  /**
   * Cached: `true` iff `$`/`\Z`/`\z` occurs anywhere in this tree. They parse to the end-of-input
   * lookahead `(?!.)` over every code point, so a pattern with one matches only where the input
   * ends - e.g. a [[TokenMatcher]] pattern that matches only as the input's last token. The same
   * plain structural recursion as [[hasStartAnchor]].
   */
  @threadUnsafe lazy val hasEndAnchor: Boolean = this match
    case Look(_, _) if this == RegexParser.endOfInput => true
    case StartAnchor | Eps | Empty | Chars(_) => false
    case Concat(a, b) => a.hasEndAnchor || b.hasEndAnchor
    case Alt(parts) => parts.exists(_.hasEndAnchor)
    case Inter(parts) => parts.exists(_.hasEndAnchor)
    case Star(inner) => inner.hasEndAnchor
    case Repeat(inner, _, _) => inner.hasEndAnchor
    case Compl(inner) => inner.hasEndAnchor
    case Look(r, _) => r.hasEndAnchor
    case Group(_, _, inner) => inner.hasEndAnchor

  /**
   * Cached: like [[nullable]], but at a position followed by more input instead of at the end of
   * it - where [[TokenMatcher]] checks every token end but the last. The two differ only on the
   * end-of-input lookahead `(?!.)` that `$`/`\Z`/`\z` parse to, which fails here. Any other
   * [[Look]] would depend on what that input is; [[TokenMatcher]] rejects those before asking.
   */
  @threadUnsafe private[regex] lazy val nullableBeforeMoreInput: Boolean = this match
    case Look(_, _) if this == RegexParser.endOfInput => false
    case Look(_, _) => throw MatchError(s"unreachable: TokenMatcher rejects every other lookahead: $toString")
    case Concat(a, b) => a.nullableBeforeMoreInput && b.nullableBeforeMoreInput
    case Alt(parts) => parts.exists(_.nullableBeforeMoreInput)
    case Inter(parts) => parts.forall(_.nullableBeforeMoreInput)
    case Repeat(r, lo, _) => lo == 0 || r.nullableBeforeMoreInput
    case Compl(inner) => !inner.nullableBeforeMoreInput
    case Group(_, _, inner) => inner.nullableBeforeMoreInput
    case Eps | Empty | Chars(_) | Star(_) | StartAnchor => nullable

  /** Alternation: `this | other`, preferring `this` - see [[Regex.Alt]]'s doc comment. */
  infix def |(other: Regex): Regex = Regex.alt(Vector(this, other))

  /** Intersection: `this ∩ other`. */
  infix def &(other: Regex): Regex = Regex.inter(Set(this, other))

  /** Complement: `¬this`. */
  def unary_! : Regex = this match
    case Regex.Compl(inner) => inner
    case _ => Regex.Compl(this)

  /** Kleene star: `this*`. */
  def star: Regex = this match
    case Regex.Eps | Regex.Empty => Regex.Eps
    case s: Regex.Star => s
    case _ => Regex.Star(this)

  def * : Regex = star

  /**
   * Quantifier `this{lo,hi}` where `hi` can be `Int.MaxValue` for unbounded. Produces a single
   * [[Repeat]] node carrying `lo`/`hi` symbolically - not `lo`/`hi` copies of `this` - the way
   * `regex-syntax` (Rust's regex crate) keeps counted repetitions unexpanded in its `Hir` so AST
   * size stays proportional to the pattern's *text*, not the language it denotes; a `{1,1000}`
   * quantifier used to mean ~1000 [[Concat]]/[[Alt]] nodes here too, which was both wasted
   * allocation on every call and, when spliced by `regex"..."`'s `ToExpr[Regex]`, deep enough to
   * overflow the compiler's own stack expanding the macro.
   */
  def repeat(lo: Int, hi: Int): Regex =
    require(lo >= 0 && hi >= lo, s"invalid bounds {$lo,$hi}")
    require(
      lo <= Regex.maxRepeatBound && (hi == Int.MaxValue || hi <= Regex.maxRepeatBound),
      s"quantifier bound exceeds maximum supported value of ${Regex.maxRepeatBound} (got {$lo,$hi})",
    )
    this match
      case _ if hi == 0 => Regex.Eps
      case Regex.Eps => Regex.Eps
      case Regex.Empty => if lo == 0 then Regex.Eps else Regex.Empty
      case _ if lo == 0 && hi == Int.MaxValue => star
      case _ if lo == 1 && hi == 1 => this
      case _ => Regex.Repeat(this, lo, hi)

/**
 * [[Regex.Alt]]'s branch container - see its doc comment for why this exists instead of `Alt`
 * simply storing a `Vector[Regex]`/`Set[Regex]` directly. Stores two genuinely immutable views
 * built together, once, from the same order-preserving dedup pass: `toVector` (insertion-order,
 * deduplicated - what `iterator` and every inherited `Iterable` operation like `exists`/`map`/
 * `toList` use) and `asSet` (the same elements, for `equals`/`hashCode` - Set semantics are
 * order-independent, so ACI normalization and `Subset.isEmpty`'s visited-state dedup are
 * unaffected by which order two equivalent `Alt`s happen to store their branches in). The
 * `mutable.LinkedHashSet` doing the actual dedup work in [[AltBranches.apply]] below is a
 * construction-time-only local builder, discarded once `toVector`/`asSet` are snapshotted from
 * it - `AltBranches` itself holds no mutable state, matching every other node in this immutable
 * tree (see `Regex`'s own cached `hashCode` above, which relies on that immutability).
 */
final class AltBranches private[regex] (override val toVector: Vector[Regex], private val asSet: Set[Regex])
  extends Iterable[Regex]:
  def iterator: Iterator[Regex] = toVector.iterator

  override def equals(that: Any): Boolean = that match
    case that: AltBranches => asSet == that.asSet
    case _ => false
  override lazy val hashCode: Int = asSet.hashCode

private[regex] object AltBranches:
  def apply(xs: IterableOnce[Regex]): AltBranches =
    val deduped = mutable.LinkedHashSet.from(xs)
    new AltBranches(deduped.toVector, deduped.toSet)

object Regex:

  extension (a: Regex)
    infix def concat(b: Regex): Regex = deepRecursive((a, b) match
      case (Empty, _) | (_, Empty) => Empty
      case (Eps, x) => x
      case (x, Eps) => x
      case (Concat(x, y), z) => Concat(x, y.concat(z))
      case _ => Concat(a, b))

  /**
   * Upper bound on quantifier bounds accepted by [[repeat]]. `Repeat` itself stays O(1)
   * regardless of `lo`/`hi` (see [[repeat]]), but each Brzozowski derivative step through it
   * (`Subset.rawDerive`) peels one repetition off, so exploring `L(r{0,hi})` up to a fixed point
   * (`Subset.isEmpty`/`subset`) still visits on the order of `hi` distinct states - an unbounded
   * value would let a single malformed pattern blow up that exploration. Real-world token
   * patterns never need bounds anywhere near this size.
   */
  val maxRepeatBound: Int = 1000

  def apply(set: CharSet): Regex = if set.isEmpty then Empty else Chars(set)

  /**
   * Alternation of a collection, preferring earlier elements - see [[Regex.Alt]]'s doc comment.
   * Builds `flat` straight into an [[AltBranches]] (order-preserving dedup, one pass) instead of
   * `.toVector.distinct` followed by a separate `.toSet` later for `equals`/`hashCode`: the
   * latter would build two different set-like views of the same elements where one suffices.
   */
  def alt(parts: Iterable[Regex]): Regex =
    val flat = AltBranches(parts.iterator.flatMap {
      case Alt(p) => p
      case Empty => Iterator.empty
      case r => Iterator.single(r)
    })
    if flat.isEmpty then Empty
    else if flat.sizeIs == 1 then flat.head
    else
      val (chars, rest) = flat.toVector.partitionIsInstance[Chars]
      // Where the merged Chars node lands among `rest` doesn't affect priority: two bare Chars
      // alternatives (no Group inside - a Group would make this a Group node, not a Chars leaf)
      // can never differ in captures, and a single input position can only ever satisfy one of
      // them anyway, so which "wins" is unobservable either way.
      if chars.sizeIs <= 1 then Alt(flat)
      else
        val union = chars.iterator.map(_.set).foldLeft(CharSet.empty)(_ union _)
        val merged = if union.isEmpty then rest else rest :+ Chars(union)
        if merged.sizeIs == 1 then merged.head else Alt(AltBranches(merged))

  /** Intersection of a collection. */
  def inter(parts: Iterable[Regex]): Regex =
    val seq = parts.iterator
      .flatMap:
        case Inter(p) => p
        case r => Iterator.single(r)
      .toSet
    if seq.isEmpty || seq.contains(Empty) then Empty
    else
      val (chars, rest) = seq.partitionIsInstance[Chars]
      val merged =
        if chars.sizeIs <= 1 then seq
        else
          val isect = chars.iterator.map(_.set).reduce(_ intersect _)
          if isect.isEmpty then null else rest + Chars(isect)
      merged match
        case null => Empty
        case m if m.sizeIs == 1 => m.head
        case m => Inter(m)

  /**
   * Zero-width lookahead assertion: `Regex.lookahead(r, true)` is `(?=r)`, `Regex.lookahead(r,
   * false)` is `(?!r)`. Degenerates to [[Eps]]/[[Empty]] directly when `r` itself is
   * [[Eps]]/[[Empty]], since the assertion is then a constant regardless of context.
   */
  def lookahead(r: Regex, positive: Boolean): Regex = r match
    case Empty => if positive then Empty else Eps
    case Eps => if positive then Eps else Empty
    case _ => Look(r, positive)

  /**
   * Smart constructor for a capturing group node - see [[Regex.Group]]. Unlike [[lookahead]]/
   * `star`/etc., this never collapses even when `inner` is [[Eps]]/[[Empty]]: the group's
   * identity (its index/name existing at all) matters regardless of what it can match, e.g.
   * `(a?)` is still a real, numbered group even though it can capture the empty string.
   */
  def group(index: Int, name: Option[String], inner: Regex): Regex = Group(index, name, inner)

  /** All-strings regex `Σ*`. */
  val all: Regex = Regex(CharSet.all).star

  /** Convenience: literal char. */
  def lit(c: Char): Regex = Regex(CharSet.single(c))

  /** Convenience: char range. */
  def range(lo: Char, hi: Char): Regex = Regex(CharSet.range(lo, hi))

  /** Convenience: literal string, one character per code point (a surrogate pair is one character). */
  def literal(s: String): Regex =
    if s.isEmpty then Eps
    else codePoints(s).foldRight(Eps: Regex)((c, acc) => Regex(CharSet.single(c)).concat(acc))

  /** `s` split into code points, decoding surrogate pairs the same way the matchers decode input. */
  private[regex] def codePoints(s: String): Vector[Int] =
    @tailrec def loop(pos: Int, acc: Vector[Int]): Vector[Int] =
      if pos >= s.length then acc
      else
        val c = Character.codePointAt(s, pos)
        loop(pos + Character.charCount(c), acc :+ c)
    loop(0, Vector.empty)

  // $COVERAGE-OFF$
  /**
   * Per-node tag in the compact encoding [[RegexEncoder]]/[[RegexDecoder]] round-trip through -
   * plain (no `extends java.lang.Enum`) so it stays pure Scala, matching this file's own
   * cross-platform (JVM/Scala.js/Scala Native) goal; `.ordinal`/`fromOrdinal` are all the round
   * trip needs, and nothing outside this file ever sees a `RegexTag` value, so there's no reason
   * to take on a JVM-only Java-interop type.
   */
  private enum RegexTag:
    case Eps, Empty, Chars, Concat, Alt, Inter, Star, Compl, Look, StartAnchor, Repeat, Group

  /**
   * Encodes a `Regex` into the flat, compact form [[RegexDecoder]] reconstructs from - a pure
   * function with no `Quotes`/macro dependency at all, unlike [[ToExpr]] below, which only needs
   * one to splice the already-computed [[Encoded]] fields as literals. Keeping the traversal pure
   * means it's exercisable (and unit-testable) exactly like any other function, with no
   * `regex"..."` call or macro-expansion context required.
   *
   * Splicing raw constructor calls one-per-node instead (an earlier version of this did) isn't
   * enough on its own: `regex"..."` on a pattern producing a sufficiently deep tree - not just
   * from a `{lo,hi}` quantifier (see [[Repeat]], which now keeps those O(1)), but e.g. from a
   * long literal string, since [[literal]] still builds one [[Concat]] node per character - can
   * `StackOverflowError` the *compiler itself* while it walks that many levels of nested calls in
   * a later phase (macro splicing, inlining), regardless of how carefully the splicing macro
   * itself was written. [[Encoded]] is flat data, embedded as a single call with no nesting, so
   * no compiler pass has a deep tree to walk no matter how deep the source `Regex` is.
   */
  private[regex] object RegexEncoder:

    /**
     * `nodesPart`: `,`-joined `tag,arg1,arg2,arg3` quadruple per node (nodes laid out so every
     * child index is smaller than its parent's). `partsFlatPart`: `,`-joined flat list of
     * [[Alt]]/[[Inter]] children indices. `charSets`: one entry per distinct [[Chars]] leaf, in
     * encounter order.
     *
     * `arg1`/`arg2`/`arg3` are reused across tags rather than given one field per case, since at
     * most three ints are ever needed per node:
     *  - [[Concat]]: `arg1`/`arg2` = index of `a`/`b`.
     *  - [[Star]]/[[Compl]]: `arg1` = index of the inner `r`.
     *  - [[Look]]: `arg1` = index of `r`; `arg2` = `positive` as `0`/`1`.
     *  - [[Repeat]]: `arg1` = index of `r`; `arg2`/`arg3` = `lo`/`hi`.
     *  - [[Chars]]: `arg1` = index into `charSets`.
     *  - [[Alt]]/[[Inter]]: `arg1`/`arg2` = offset/count of this node's children within `partsFlat`.
     *  - [[Group]]: `arg1` = index of `inner`; `arg2` = the group's own numeric index; `arg3` =
     *    index into `groupNames` if named, `-1` if not (mirrors [[Chars]]'s `charSets` side-table
     *    - a group name is a `String`, which doesn't fit the three-`Int` scheme any other way).
     *
     * Two strings, not one joined by a delimiter: there's already an unambiguous split between
     * them (a field each), so there's no delimiter to pick or reparse. And strings at all, not
     * the five parallel `Array[Int]` literals an earlier version of this used, because each
     * element of an embedded array literal costs its own `dup`/`ldc`/`iastore` bytecode
     * instructions - enough of them (e.g. from a long literal string) hits the JVM's
     * 64KB-per-method bytecode ceiling at the `regex"..."` call site. A string constant is one
     * `ldc` regardless of length, so that call site's bytecode size no longer scales with the
     * source pattern's size at all; the only remaining limit is the classfile format's
     * 65535-byte cap on a single constant.
     */
    final case class Encoded(
      nodesPart: String,
      partsFlatPart: String,
      charSets: IndexedSeq[CharSet],
      groupNames: IndexedSeq[String],
    )

    /**
     * A pending step in the iterative post-order walk: index `node`'s children first (`Enter`),
     * then, once they're all indexed, `node` itself (`Exit`). Explicit, rather than plain
     * recursion or [[halotukozak.commons.deepRecursive]] (which trampolines `concat`/`derive`),
     * because [[Alt]]/[[Inter]] recurse into a `Set` of unbounded size, which that machinery
     * can't unroll - and ordinary recursion here would risk overflowing the *compiler's* stack
     * while expanding `regex"..."` on a deep pattern.
     */
    private enum Step:
      case Enter(node: Regex)
      case Exit(node: Regex)

    /**
     * `index` doubles as a dedup cache: a subtree reachable from multiple places in the tree
     * (e.g. a repeated alternative) is encoded only once.
     */
    def encode(r: Regex): Encoded = {
      import Step.*
      val index = mutable.Map.empty[Regex, Int]
      val tags = mutable.ArrayBuffer.empty[RegexTag]
      val arg1 = mutable.ArrayBuffer.empty[Int]
      val arg2 = mutable.ArrayBuffer.empty[Int]
      val arg3 = mutable.ArrayBuffer.empty[Int]
      val partsFlat = mutable.ArrayBuffer.empty[Int]
      val charSets = mutable.ArrayBuffer.empty[CharSet]
      val groupNames = mutable.ArrayBuffer.empty[String]
      val steps = mutable.ArrayDeque(Enter(r))

      def push(tag: RegexTag, a: Int, b: Int, c: Int): Int =
        val idx = tags.length
        tags += tag
        arg1 += a
        arg2 += b
        arg3 += c
        idx

      def enter(node: Regex): Unit = if !index.contains(node) then steps += Enter(node)

      while steps.nonEmpty do
        steps.removeLast() match
          case Enter(node) if index.contains(node) => ()
          case Enter(node) =>
            node match
              case Eps => index(node) = push(RegexTag.Eps, 0, 0, 0)
              case Empty => index(node) = push(RegexTag.Empty, 0, 0, 0)
              case StartAnchor => index(node) = push(RegexTag.StartAnchor, 0, 0, 0)
              case Chars(set) =>
                val csIdx = charSets.length
                charSets += set
                index(node) = push(RegexTag.Chars, csIdx, 0, 0)
              case Concat(a, b) =>
                steps += Exit(node)
                enter(b)
                enter(a)
              case Star(inner) =>
                steps += Exit(node)
                enter(inner)
              case Repeat(inner, _, _) =>
                steps += Exit(node)
                enter(inner)
              case Compl(inner) =>
                steps += Exit(node)
                enter(inner)
              case Look(inner, _) =>
                steps += Exit(node)
                enter(inner)
              case Group(_, _, inner) =>
                steps += Exit(node)
                enter(inner)
              case Alt(parts) =>
                steps += Exit(node)
                parts.foreach(enter)
              case Inter(parts) =>
                steps += Exit(node)
                parts.foreach(enter)
          case Exit(node) =>
            index(node) = node match
              case Concat(a, b) => push(RegexTag.Concat, index(a), index(b), 0)
              case Star(inner) => push(RegexTag.Star, index(inner), 0, 0)
              case Repeat(inner, lo, hi) => push(RegexTag.Repeat, index(inner), lo, hi)
              case Compl(inner) => push(RegexTag.Compl, index(inner), 0, 0)
              case Look(inner, positive) => push(RegexTag.Look, index(inner), if positive then 1 else 0, 0)
              case Group(groupIndex, name, inner) =>
                val nameIdx = name match
                  case Some(n) =>
                    val i = groupNames.length
                    groupNames += n
                    i
                  case None => -1
                push(RegexTag.Group, index(inner), groupIndex, nameIdx)
              case Alt(parts) =>
                val off = partsFlat.length
                parts.foreach(p => partsFlat += index(p))
                push(RegexTag.Alt, off, parts.size, 0)
              case Inter(parts) =>
                val off = partsFlat.length
                parts.foreach(p => partsFlat += index(p))
                push(RegexTag.Inter, off, parts.size, 0)
              case leaf => throw MatchError(s"unreachable: leaf node ${leaf.toString} pushed as Exit")

      val nodesPart = Iterator
        .range(0, tags.length)
        .flatMap(i => Iterator(tags(i).ordinal, arg1(i), arg2(i), arg3(i)))
        .mkString(",")
      Encoded(nodesPart, partsFlat.mkString(","), charSets.toIndexedSeq, groupNames.toIndexedSeq)
    }

  /**
   * Reconstructs a `Regex` from an [[RegexEncoder.Encoded]] value: a single forward pass builds
   * each node from its already-built children, with no recursion at all - the counterpart to
   * [[RegexEncoder]]'s iterative encode, and, like it, a pure function with no macro dependency.
   */
  @publicInBinary private[regex] object RegexDecoder:
    def decode(
      nodesPart: String,
      partsFlatPart: String,
      charSets: IndexedSeq[CharSet],
      groupNames: IndexedSeq[String],
    ): Regex = {
      val nodeInts = nodesPart.split(',').map(_.toInt)
      val partsFlat = if partsFlatPart.isEmpty then Array.empty[Int] else partsFlatPart.split(',').map(_.toInt)

      val n = nodeInts.length / 4
      val nodes = new Array[Regex](n)
      (0 until n).foreach { i =>
        val arg1 = nodeInts(i * 4 + 1)
        val arg2 = nodeInts(i * 4 + 2)
        val arg3 = nodeInts(i * 4 + 3)
        nodes(i) = RegexTag.fromOrdinal(nodeInts(i * 4)) match
          case RegexTag.Eps => Eps
          case RegexTag.Empty => Empty
          case RegexTag.StartAnchor => StartAnchor
          case RegexTag.Chars => Chars(charSets(arg1))
          case RegexTag.Concat => Concat(nodes(arg1), nodes(arg2))
          case RegexTag.Star => Star(nodes(arg1))
          case RegexTag.Compl => Compl(nodes(arg1))
          case RegexTag.Look => Look(nodes(arg1), arg2 != 0)
          case RegexTag.Repeat => Repeat(nodes(arg1), arg2, arg3)
          case RegexTag.Group => Group(arg2, if arg3 < 0 then None else Some(groupNames(arg3)), nodes(arg1))
          case RegexTag.Alt =>
            // Not `.toSet`: `encode` above lays `partsFlat` out in `Alt.parts`'s own order
            // (`parts.foreach` over the now order-preserving `AltBranches`), so reading it back
            // as an `IndexedSeq` naturally round-trips that order - see [[Regex.Alt]]'s doc.
            Alt(AltBranches((arg1 until arg1 + arg2).map(idx => nodes(partsFlat(idx))).toVector))
          case RegexTag.Inter =>
            Inter((arg1 until arg1 + arg2).map(idx => nodes(partsFlat(idx))).toSet)
      }
      nodes(n - 1)
    }

  /**
   * Embeds the value's already-computed [[RegexEncoder.Encoded]] shape, reconstructed by
   * [[RegexDecoder]], instead of regenerating it through the public smart constructors (`concat`,
   * `alt`, `inter`, `star`, `unary_!`, `lookahead`) at every call site - the same spirit as
   * [[TokenMatcher]]'s `ToExpr` embedding its DFA tables as plain data. The smart constructors
   * exist to (re-)establish ACI normalization and merge `Chars` sets when building a tree from
   * scratch; a `Regex` value reaching this `given` is already normalized, so re-running them at
   * every macro call site - and again at every class load, since the generated code re-executes
   * them - would just redo that work for a result that's already known. See [[RegexEncoder]] for
   * why the encoding is flat data rather than nested constructor calls.
   */
  given ToExpr[Regex]:
    def apply(r: Regex)(using Quotes): Expr[Regex] =
      val encoded = RegexEncoder.encode(r)
      val charSetsExpr = Varargs(encoded.charSets.toSeq.map(Expr(_)))
      val groupNamesExpr = Varargs(encoded.groupNames.toSeq.map(Expr(_)))
      '{
        Regex.RegexDecoder.decode(
          ${ Expr(encoded.nodesPart) },
          ${ Expr(encoded.partsFlatPart) },
          IndexedSeq($charSetsExpr*),
          IndexedSeq($groupNamesExpr*),
        )
      }
  // $COVERAGE-ON$

extension [A, CC[X] <: Iterable[X]](xs: scala.collection.IterableOps[A, CC, CC[A]])
  inline private def partitionIsInstance[T <: A]: (CC[T], CC[A]) =
    val (matches, rest) = xs.partition(_.isInstanceOf[T])
    (matches.asInstanceOf[CC[T]], rest)
