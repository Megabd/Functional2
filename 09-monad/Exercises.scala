// Advanced Programming, A. Wąsowski, IT University of Copenhagen
// Based on Functional Programming in Scala, 2nd Edition

package adpro.monad

import org.scalacheck.{Arbitrary, Prop}
import org.scalacheck.Prop.*
import org.scalacheck.Prop.given
import org.scalactic.Equality
import org.scalactic.TripleEquals.*

/***** Part I. Monoid */

trait Monoid[A]:

  def combine(a1: A, a2: A): A
  def empty: A

  // Some Laws for monoids (We place them here like in Parsers)

  object laws:

    /* The instance of Eqaulity type class will be used for equality
     * comparisons.  Normally the default equality is fine, but we need to
     * parameterize to handle endoMonoid (comparisons of functions).  See more
     * comments about that in the test of Ex03.01. */

    def associative(using Arbitrary[A], Equality[A]): Prop =
      forAll { (a1: A, a2: A, a3: A) =>
        combine(combine(a1, a2), a3) === combine(a1, combine(a2, a3))
      } :| "monoid-associative"

    /* The triple equality below (===) uses the eqA instance (by default the
     * same as == but we can override it, which is exploited in the test of
     * Exercise 3) */

    def unit(using Arbitrary[A], Equality[A]): Prop =
      forAll { (a: A) =>
        (combine(a, empty) === a) :| "right-empty" &&
        (combine(empty, a) === a) :| "left-empty"
      } :| "monoid-unit"

    def monoid (using Arbitrary[A], Equality[A]): Prop =
      (associative && unit) :| "monoid-laws"

end Monoid

// AW: A helper function to find a monoid instance easily
def monoid[A: Monoid]: Monoid[A] = summon[Monoid[A]]

val stringMonoid = new Monoid[String]:
  def combine(a1: String, a2: String) = a1 + a2
  val empty = ""

def listMonoid[A] = new Monoid[List[A]]:
  def combine(a1: List[A], a2: List[A]) = a1 ++ a2
  val empty = Nil


// Exercise 1
// A monoid describes how to combine values of one type.
// empty is the identity for that operation, not necessarily zero.
// Associativity allows regrouping, but not necessarily reordering.

lazy val intAddition: Monoid[Int] = new Monoid[Int]:
  def combine(a1: Int, a2: Int) = a1 + a2
  val empty = 0

lazy val intMultiplication: Monoid[Int] = new Monoid[Int]:
  def combine(a1: Int, a2: Int) = a1 * a2
  val empty = 1

lazy val booleanOr: Monoid[Boolean] = new Monoid[Boolean]:
  def combine(a1: Boolean, a2: Boolean) = a1 || a2
  val empty = false

lazy val booleanAnd: Monoid[Boolean] = new Monoid[Boolean]:
  def combine(a1: Boolean, a2: Boolean) = a1 && a2
  val empty = true


// Exercise 2

// a)
// Pattern matching fits when the result depends on the constructor (Some/None).
// Some(_) matches a present value without extracting its contents.
// Option[A] is a complete type; Option on its own is a type constructor.

def optionMonoid[A]: Monoid[Option[A]] = new Monoid[Option[A]]:
  def combine(a1: Option[A], a2: Option[A]) = a1 match
    case Some(_) => a1
    case None => a2
  def empty = None 


// b)
// [A: Monoid] requires a Monoid[A] instance, available via summon.
// Some(x) extracts x: A, so the monoid combines x and y, not the options.
// for-yield would return None as soon as either input is None, which is not
// what we want here: a single present value must be preserved.

def optionMonoidLift[A: Monoid]: Monoid[Option[A]] = new Monoid[Option[A]]:
  def combine(a1: Option[A], a2: Option[A]) = (a1, a2) match
    case (Some(x), Some(y)) =>
      val m = summon[Monoid[A]]
      Some(m.combine(x, y))
    case (Some(_), None) => a1
    case (None, Some(_)) => a2
    case (None, None) => None
  def empty = None


// Exercise 3
// The monoid values are functions, not the results of calling functions.
// A => A means the return value is itself a function. x => ... creates
// an anonymous function (lambda) that can be called with an input later.
// x => x is the identity function: it returns its input unchanged.

def endoMonoid[A]: Monoid[A => A] = new Monoid[A => A]:
  def combine(f: A => A, g: A => A): A => A = (x: A) => f(g(x))
  def empty: A => A = (x: A) => x

// Exercise 4 (tests exercises 1-2, written by student)
// The laws already contain forAll and generate the inputs via Arbitrary.
// property registers the test; .laws.monoid reuses both monoid laws.
// Choose a concrete type for generic monoids so ScalaCheck can generate values.
// using intAddition explicitly supplies the Monoid[Int] required by the lift.

object MonoidEx4Spec
  extends org.scalacheck.Properties("exerc4"):

  property("Ex04.01: intAddition is a monoid") = intAddition.laws.monoid

  property("Ex04.02: intMultiplication is a monoid") = intMultiplication.laws.monoid

  property("Ex04.03: booleanOr is a monoid") = booleanOr.laws.monoid

  property("Ex04.04: booleanAnd is a monoid") = booleanAnd.laws.monoid

  property("Ex04.05: optionMonoid is a monoid") = optionMonoid[Int].laws.monoid

  property("Ex04.06: optionMonoidLift is a monoid") = optionMonoidLift[Int](using intAddition).laws.monoid

end MonoidEx4Spec


// Exercise 5

// We implement this as an extension, so that the exercises do not jump back
// and forth in the file. (This naturally belongs to the Monoid trait).
// foldMap transforms each x: A to f(x): B, then combines the Bs into one B.
// acc is B, x is A. The monoid supplies the initial acc and the operation.
// Keep acc first in combine: monoids need not be commutative (e.g. strings).

extension [B](mb: Monoid[B])
  def foldMap[A](as: List[A])(f: A => B): B = as.foldLeft(mb.empty)((acc, x) => mb.combine(acc, f(x)))


// Exercise 6

/* We implement this as an extension, so that the exercises do not jump back
 * and forth in the file. (This naturally belongs to the Monoid trait).
 *
 * The triple equality (===) uses the Equality instance to check equality
 * (by default the same as == but we can override it). */

// Homomorphism: converting before or after combining gives the same answer;
// converting the identity must also produce the destination's identity.
// A and B may be different types; f converts A into B.
extension [A: {Arbitrary, Equality}](ma: Monoid[A])

  def homomorphism[B](f: A => B)(mb: Monoid[B]): Prop =
    forAll{ (a1: A, a2: A) =>
      f(ma.combine(a1, a2)) == mb.combine(f(a1), f(a2)) &&
      f(ma.empty) == mb.empty
    } :| "monoid-homomorphism"

  // Isomorphism: a homomorphism with a reversible conversion (no information lost).
  // Test the homomorphism once rather than nesting its forAll inside another.
  // The round trips show f and g are inverses; with the first law this also
  // implies that g preserves the monoid operations.
  def isomorphism[B: Arbitrary](f: A => B, g: B => A)(mb: Monoid[B]): Prop =
    (
      homomorphism(f)(mb) &&
      forAll { (a1: A, b1: B) =>
        g(f(a1)) === a1 &&
        f(g(b1)) == b1
      }
    ) :| "monoid-isomorphism"


// Exercise 7 (tests for Exercise 6, written by the student)

object MonoidEx7Spec
  extends org.scalacheck.Properties("exerc7"):

  // Follow the types: f takes a List[Char], g takes a String.
  // Pass functions (x => x.method) rather than calling a method without an input.
  property("Ex07.01: stringMonoid is isomorphic to listMonoid[Char]") =
    listMonoid[Char].isomorphism(xs => xs.mkString, s => s.toList)(stringMonoid)

// "Exercise 8 (tests for Exercise 1, written the by student)

object MonoidEx8Spec
  extends org.scalacheck.Properties("exerc8"):

  // Start with the identities: OR's false must become AND's true.
  // For a reversible conversion true must therefore become false.
  // Negation preserves the operations: !(a || b) == (!a && !b).
  property("Ex08.01: booleanOr is isomorphic to booleanAnd") =
    booleanOr.isomorphism(x => !x, x => !x)(booleanAnd)


// Exercise 9
// Monoid takes ONE type parameter, which here is the tuple (A, B).
// combine takes two tuples and combines matching positions independently.
// _1 is the first component and _2 is the second.

def productMonoid[A, B](ma: Monoid[A])(mb: Monoid[B]) = new Monoid[(A, B)]:
  def combine(a: (A, B), b: (A, B)) = (ma.combine(a._1, b._1), mb.combine(a._2, b._2))
  val empty = (ma.empty, mb.empty)



// Exercise 10 (tests for Exercise 9, written by the student)

object MonoidEx10Spec
  extends org.scalacheck.Properties("exer10"):

  // Use concrete element types so ScalaCheck can generate the tuples.
  // No new laws needed: reuse the same generic monoid test.
  property("Ex10.01: productMonoid(optionMonoid[Int])(listMonoid[String]) gives a monoid") =
    productMonoid(optionMonoid[Int])(listMonoid[String]).laws.monoid


/* This will be used in the Foldable below: We can get the dual of any monoid
 * just by flipping the `combine`. */

def dual[A](m: Monoid[A]): Monoid[A] = new:
  def combine(x: A, y: A): A = m.combine(y, x)
  val empty = m.empty

/***** Part II. Foldable */

/* The functions foldRight and foldLeft below are little gems for self-study :).
 * They resemble the foldLeft via foldRight exercise from the begining of
 * the course. */

// A trait is a contract, like an interface with optional implementations.
// F[_] is a type constructor, e.g. List or Option. F[A] is a concrete
// shape with an element type, e.g. List[A]. Only foldMap is abstract here;
// the other methods are derived from it.
trait Foldable[F[_]]:

  extension [A](as: F[A])

    def foldMap[B](f: A => B)(using mb: Monoid[B]): B

    // f.curried converts (A, B) => B into A => (B => B).
    // foldMap then combines B => B functions by composition; applying
    // the composed function to z finally produces the folded result.
    def foldRight[B](z: B)(f: (A, B) => B): B =
      as.foldMap[B => B](f.curried)(using endoMonoid[B])(z)

    // dual reverses composition so that left-to-right accumulation is preserved.
    def foldLeft[B](z: B)(f: (B, A) => B): B =
      as.foldMap[B => B](a => b => f(b, a))(using dual(endoMonoid[B]))(z)

    def combineAll(using m: Monoid[A]): A =
      as.foldLeft(m.empty)(m.combine)

end Foldable

// Exercise 11
// given makes a Foldable[List] instance available automatically.
// The extension introduces as: List[A], the list we are folding.
// Same algorithm as Ex5, but the receiver is now the list rather than the monoid.
// The standard List.foldLeft performs the actual traversal here.
// mb.empty is B (the accumulator), not necessarily a list.

given foldableList: [A] => Foldable[List] = new Foldable[List]:
  extension [A](as: List[A])
    def foldMap[B](f: A => B)(using mb: Monoid[B]): B = as.foldLeft(mb.empty)((acc, x) => mb.combine(acc, f(x)))


// Exercise 12

// Note since Foldable[F] is a given, its extensions for as are visible
// (https://docs.scala-lang.org/scala3/reference/contextual/extension-methods.html)

extension [F[_]: Foldable, A] (as: F[A])
  def toList: List[A] = as.toListF
  // F[_]: Foldable requires an available Foldable[F], so we can fold as.
  // Here B is List[A]. :: prepends, so foldRight preserves the original order.
  // State the accumulator type explicitly: Nil alone has the narrow type Nil.type.
  def toListF: List[A] = as.foldRight[List[A]](Nil)((x, acc) => x :: acc)



/***** Part III. Functor */

// Functor describes a capability of a type constructor, not a particular list.
// F = Option, List, Tree, etc. A and B are the element types.
// map changes the element type while retaining the surrounding F.
trait Functor[F[_]]:

  extension [A](fa: F[A])
    def map[B](f: A => B): F[B]

  extension [A, B](fab: F[(A, B)])
    def distribute: (F[A], F[B])=
      (fab.map(_._1), fab.map(_._2))

  extension [A, B](e: Either[F[A], F[B]])
    def codistribute: F[Either[A, B]] = e match
      case Left(fa) => fa.map { Left(_) }
      case Right(fb) => fb.map { Right(_) }

  object functorLaws:

    /* The triple equality below (===) uses the Equality instance to check
     * equality (by default the same as == but we can override it). */

    def map[A](using Arbitrary[F[A]], Equality[F[A]]): Prop =
      forAll { (fa: F[A]) => fa.map[A](identity[A]) === fa }

  end functorLaws

end Functor


// Exercise 13
// Implement the abstract method by replacing F with Option throughout.
// new Functor[Option]: creates an anonymous implementation of the trait;
// new: is shorthand when the expected trait type is already known.
// extension [A](as: Option[A]) declares the receiver of the method.
// as.map(f) calls the existing Option member (not our extension recursively).
// We are adapting Option's existing map to a common generic interface.

lazy val optionFunctor: Functor[Option] = new Functor[Option]:
  extension [A](as: Option[A])
    def map[B](f: A => B): Option[B] = as.map(f)


// this instance is provided
val listFunctor: Functor[List] = new:
  extension [A] (as: List[A])
    def map[B](f: A => B): List[B] = as.map(f)

object FunctorEx14Spec
  extends org.scalacheck.Properties("exer14"):

  property("Ex14.01: listFunctor satisfies the map law") =
    listFunctor.functorLaws.map[Int]

  // Exercise 14
  // Reuse the provided generic property. Int tells ScalaCheck which
  // Option[A] values to generate. Mapping identity must change nothing.

  property("Ex14.02: optionFunctor satisfies map law (tests Exercise 13)") =
    optionFunctor.functorLaws.map[Int]

end FunctorEx14Spec


/***** Part IV. Monad */

// Monad extends Functor: implement unit and flatMap, derive map and map2.
// unit wraps an ordinary A, unlike Monoid.empty, which is an identity value.
// a: => A is by-name: the expression is evaluated when used (each use).
// It is NOT a: () => A, which would require a() to call a function.
trait Monad[F[_]]
  extends Functor[F]:

  def unit[A](a: => A): F[A]

  extension [A](fa: F[A])
    // map takes A => B; flatMap takes A => F[B]. Both return F[B].
    // Neither removes the outer F; flatMap avoids adding another layer.
    def flatMap[B] (f: A => F[B]): F[B]

    def map[B](f: A => B): F[B] =
      fa.flatMap[B] { a => unit(f(a)) }

    // map2 combines two wrapped values, fa and fb, using their contents.
    // The extension receiver fa is also an argument. With a specific instance
    // m, call m.map2(fa)(fb)(f) (or fa.map2(fb)(f) if the extension is in scope).
    // For List, flatMap/map try every pair of elements, not just matching indices.
    // For Option, None in either input short-circuits the computation.
    def map2[B, C](fb: F[B])(f: (A, B) => C): F[C] =
      fa.flatMap { a => fb.map { b => f(a,b) } }

  object monadLaws:

    /* The triple equality below (===) uses the Equality instance to check
     * equality (by default the same as == but we can override it). */

    def associative[A, B, C](using Arbitrary[F[A]], Arbitrary[A => F[B]],
      Arbitrary[B => F[C]], Equality[F[C]]): Prop =
      forAll { (x: F[A], f: A => F[B], g: B => F[C]) =>
        val left = x.flatMap[B](f).flatMap[C](g)
        val right = x.flatMap[C] { a => f(a).flatMap[C](g) }
        (left === right) :| s"left:$left right:$right"
      }

    def identityRight[A](using Arbitrary[F[A]], Arbitrary[A => F[A]], Equality[F[A]]) =
      forAll { (x: F[A], f: A => F[A]) =>
        val result = x.flatMap[A](unit[A])
        (result === x) :| s"got:$result expected:$x" }

    def identityLeft[A: Arbitrary](using Arbitrary[A => F[A]], Equality[F[A]]) =
      forAll { (y: A, f: A => F[A]) =>
        val left = unit[A](y).flatMap[A](f)
        val right = f(y)
        (left === right) :| s"left:$left right:$right"
      }

    def identity[A: Arbitrary](using Arbitrary[F[A]], Arbitrary[A => F[A]],
      Equality[F[A]]): Prop =
      { "identity left: " |: identityLeft[A]  } &&
      { "identity right:" |: identityRight[A] }

    def monad[A: Arbitrary, B, C] (using Arbitrary[F[A]], Arbitrary[A => F[A]],
      Arbitrary[A => F[B]], Arbitrary[B => F[C]]): Prop =
      { "associative:" |: this.associative[A,B,C] } &&
      { "identity:   " |: this.identity[A] }

  end monadLaws

end Monad


// Exercise 15
// Substitute F = Option or List in both required signatures.
// unit(5) gives Some(5) or List(5); a :: Nil is equivalent to List(a).
// Delegate flatMap to the standard-library method. Other methods are inherited.

lazy val optionMonad: Monad[Option] = new Monad[Option]:
  def unit[A](a: => A): Option[A] = Some(a)
  extension [A](fa: Option[A])
    def flatMap[B](f: A => Option[B]): Option[B] = fa.flatMap(f)

lazy val listMonad: Monad[List] = new Monad[List]:
  def unit[A](a: => A): List[A] = a::Nil
  extension [A](as: List[A])
    def flatMap[B](f: A => List[B]): List[B] = as.flatMap(f)


// Exercise 16 (tests for Exercise 15, written by the student)
// Reuse the monad laws rather than implement new tests. The three types
// are for A, B and C in the associativity law; Int works for all three.

object FunctorEx16Spec
  extends org.scalacheck.Properties("exer16"):

  property("Ex16.01: optionMonad is a monad") =
    optionMonad.monadLaws.monad[Int, Int, Int]

  property("Ex16.02: listMonad is a monad") =
    listMonad.monadLaws.monad[Int, Int, Int]

end FunctorEx16Spec


// Exercise 17
//
// We do this as an extension to maintain the linear sequence of exercises in
// the file (we would normally place it in the Monad trait).

// Follow the types: fas is a normal list, so foldRight traverses it.
// Its elements are F[A]; the accumulator/result is F[List[A]].
// unit(List.empty[A]) wraps the empty list; it is NOT an empty F.
// Use map2 to access an A and a List[A], prepend, then retain F.
// x first preserves the order of effects; foldRight + :: preserves list order.
// Sequence(List(Some(1), Some(2))) -> Some(List(1, 2)) for the Option monad.
// Empty input -> unit(Nil), e.g. Some(Nil) or List(Nil).
extension [F[_]](m: Monad[F])
  def sequence[A](fas: List[F[A]]): F[List[A]] =
    fas.foldRight(m.unit(List.empty[A]))(
      (x, acc) => m.map2(x)(acc)((y, ys) => y :: ys)
    )


// Exercise 18
// List.fill(n)(ma) has type List[F[A]]: exactly the input to sequence.
// Example: listMonad.replicateM(2, List(1, 2)) first creates
// List(List(1, 2), List(1, 2)), then sequence combines both lists via map2.
// List(1, 2).flatMap(x => List(1, 2).map(y => List(x, y)))
// gives List(List(1, 1), List(1, 2), List(2, 1), List(2, 2)).
// This is ordinary deterministic nested map/flatMap, not random selection.
// For n = 0, sequence returns unit(Nil), even for an input of None.

extension [F[_]](m: Monad[F])
  def replicateM[A](n: Int, ma: F[A]): F[List[A]] = m.sequence(List.fill(n)(ma))

// Write in the answer below ...
//
// replicateM creates n copies of a monadic value and
// uses sequence to combine them into a monadic list.
// For Option, this produces Some of a list unless
// one of the repeated values is None.
// For List, it produces all combinations of elements.


// Exercise 19
// Return type A => F[C] tells us to return a lambda x => ... (Ex3).
// f(x): F[B], g: B => F[C], so flatMap is the correct operation.
// g(f(x)) would be a type error: g expects B, not F[B].
// m.flatMap(f(x))(g) is the explicit extension-call syntax.

extension [F[_]](m: Monad[F])
  def compose[A, B, C](f: A => F[B], g: B => F[C]): A => F[C] = x => m.flatMap(f(x))(g)
