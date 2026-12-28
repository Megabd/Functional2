/* Advanced Programming, A. Wąsowski, IT University of Copenhagen */

package adpro.lens

import monocle.*
import monocle.syntax.all.*
import monocle.function.all.*
import monocle.PLens.lensChoice

import org.scalacheck.{Arbitrary, Prop}
import org.scalacheck.Prop.*

import org.scalactic.Equality
import org.scalactic.TripleEquals.*

// Kept from the course template; some traversal instances use Order.
import cats.Order
import cats.implicits.catsKernelStdOrderForString

/*
 * QUICK EXAM LOOKUP: LENSES
 *
 * Lens[S, A] = focus on an A inside a complete structure S.
 * (The exercises also call the source C.)
 *
 * Constructor:
 *   Lens[S, A](get)(replace)
 *   get:     S => A
 *   replace: A => S => S  // NEW VALUE FIRST, OLD STRUCTURE SECOND!
 *
 * Operations:
 *   l.get(s): A
 *   l.replace(a)(s): S
 *   l.modify(f)(s): S   where f: A => A
 *
 * replace(a) alone is a FUNCTION S => S, NOT an updated S yet.
 * Explicit type parameters can help Scala resolve ambiguous givens.
 *
 * Lens: one focus always exists. Optional: zero or one focus.
 * Traversal: zero or more focuses. Composition navigates deeper;
 * replace / modify actually performs the immutable update.
 *
 * Read the problem's required types and laws before writing the body.
 * A Lens value can typecheck even if its implementation breaks a law.
 */


/* Exercise 1: three deliberately imperfect lenses (Foster, pp. 6-7). */

// get = and replace = are named arguments, not extra operations.
// _._1 means pair => pair._1 (read first element of a tuple).
// The standalone _ in s1 => _ => ... is an ignored original tuple.
// L1 always overwrites the integer with 0: Get-Put fails.
val L1 = Lens[(String, Int), String](get = _._1)(
  replace = s1 => _ => (s1, 0)
)

// Now the source is String and the focus is (String, Int).
// get creates a pair, but replace can only store its first element;
// after writing ("hello", 42), reading returns ("hello", 0).
// Put-Get fails, Get-Put and Put-Put pass.
lazy val L2: Lens[String, (String, Int)] =
  Lens[String, (String, Int)](s => (s, 0))(pair => _ => pair._1)

// The exercise asks for Foster's version-number example, not the
// fully lawful tuple lens. Increase the version only if text changes.
// Putting the current text back does nothing (Get-Put).
// The text is always stored correctly (Put-Get).
// Two different edits can increment the version twice (not Put-Put).
lazy val L3: Lens[(String, Int), String] =
  Lens[(String, Int), String](_._1)(
    s1 => pair =>
      if s1 == pair._1 then pair
      else (s1, pair._2 + 1)
  )

// A fully lawful tuple lens for exam reference, NOT the required L3:
// val first = Lens[(String, Int), String](_._1)(
//   s1 => pair => (s1, pair._2)
// )


/* Exercise 2: implement the laws with ScalaCheck. */

object Laws:

  // Put-Get: write a focus, read it back; should equal the new value.
  // Generate C and A, compare A, so Equality[A] is needed.
  def putGet[C: Arbitrary, A: {Arbitrary, Equality}]
      (l: Lens[C, A]): Prop =
    forAll { (structure: C, value: A) =>
      val result = l.replace(value)(structure) // result: C
      l.get(result) === value                 // compare A with A
    }

  // Get-Put: read the current focus, write it back. No change.
  // Only generate C: the A comes from the getter.
  // Compare entire structures; need Equality[C], not Equality[A].
  def getPut[C: {Arbitrary, Equality}, A](l: Lens[C, A]): Prop =
    forAll { (structure: C) =>
      val read = l.get(structure)             // read: A
      val result = l.replace(read)(structure) // result: C
      structure === result
    }

  // Put-Put: two writes should equal only the final write.
  // Both branches start with the SAME original structure.
  def putPut[C: {Arbitrary, Equality}, A: Arbitrary]
      (l: Lens[C, A]): Prop =
    forAll { (structure: C, v1: A, v2: A) =>
      val result1 = l.replace(v1)(structure)
      val result2 = l.replace(v2)(result1)
      result2 === l.replace(v2)(structure)
    }

  // === uses the available Scalactic Equality instance.
  // Well behaved = Get-Put and Put-Get; very well behaved adds Put-Put.
  // The label operator :| supplies context when a property fails.
  def wellBehavedTotalLense[A: Arbitrary, C: Arbitrary]
      (l: Lens[C, A]): Prop =
    (putGet(l) :| "PutGet law: ") && (getPut(l) :| "GetPut law: ")

  def veryWellBehavedTotalLense[A: Arbitrary, C: Arbitrary]
      (l: Lens[C, A]) =
    (wellBehavedTotalLense(l) :| "Well-behaved total lense") &&
      (putPut(l) :| "PutPut law")

end Laws


/* Exercise 3: identify which law each lens violates. */

object Ex03Spec
  extends org.scalacheck.Properties("ex03.."):

  // Keep the universally valid laws as generated properties.
  // For the law that FAILS, use a specific counterexample.
  // Negating a random law pointwise is not a proof of failure:
  // e.g. L1 does satisfy Get-Put for pairs whose integer is already 0.

  property("Ex03.00: putGet && putPut for L1") =
    Laws.putGet(L1) && Laws.putPut(L1) &&
      Prop {
        val s = ("Peter", 42)
        L1.replace(L1.get(s))(s) != s // Get-Put counterexample
      }

  property("Ex03.01: getPut && putPut laws") =
    Laws.getPut(L2) && Laws.putPut(L2) &&
      Prop {
        val a = ("Paula", 42)
        L2.get(L2.replace(a)("Peter")) != a // Put-Get counterexample
      }

  property("Ex03.02: L3 is well behaved") =
    Laws.wellBehavedTotalLense(L3) &&
      Prop {
        val s = ("Peter", 0)
        val twice = L3.replace("Alex")(L3.replace("Paula")(s))
        val once = L3.replace("Alex")(s)
        twice != once // ("Alex", 2) != ("Alex", 1)
      }

end Ex03Spec


/* Exercise 4: a lawful lens on Either. */

// Either[L, R] is an ADT containing EITHER Left(l) OR Right(r).
// Here both branches hold A, so the getter always returns A.
// Construct the individual cases with Left(value) or Right(value),
// NOT Either(...). The old branch must be preserved in the setter.
// Left(42) -> Left(10); Right(42) -> Right(10).
def codiag[A]: Lens[Either[A, A], A] =
  Lens[Either[A, A], A](
    get = either => either match
      case Left(a) => a
      case Right(a) => a
  )(
    replace = value => either => either match
      case Left(_) => Left(value)
      case Right(_) => Right(value)
  )

// The getter cannot distinguish Left from Right once it returns A.
// The setter CAN preserve that distinction because it receives the
// original Either as its second argument. All three laws hold.


/* Exercise 5: codiag via the choice combinator. */

// Identity Iso[A, A] loses no information and can be used as a Lens.
// lensChoice.choice takes two lenses with the SAME focus type:
// Lens[L, A] and Lens[R, A] -> Lens[Either[L, R], A].
// Each branch uses an identity lens; choice keeps the original branch.
def codiag1[A]: Lens[Either[A, A], A] =
  lensChoice.choice(Iso.id[A].asLens, Iso.id[A].asLens)


/* Exercise 6: immutable nested data before using lenses. */

type ZipCode = String
type Name = String
type Students = Map[Name, Address]

case class Address(
  val zipcode: ZipCode,
  val country: String
)

case class University(
  val students: Students,
  val address: Address
)

val itu = University(
  students = Map[Name, Address](
    "Stefan"    -> Address("2300",   "Denmark"),
    "Axel"      -> Address("91000",  "France"),
    "Alex"      -> Address("2800",   "Denmark"),
    "Christian" -> Address("D-4242", "Germany"),
    "Andrzej"   -> Address("00-950", "Poland"),
    "Thorsten"  -> Address("6767",   "Sweden")
  ),
  address = Address("2300", "Amager")
)

// itu.students: Map[Name, Address]
// itu.students("Alex"): Address (throws if the key is missing)
// itu.students.get("Alex"): Option[Address] (safe lookup)
// .copy changes only named fields; .updated returns a NEW map.
// Each layer is reconstructed; the original itu is unchanged.
lazy val itu1: University =
  val alex = itu.students("Alex")
  val updatedAlex = alex.copy(zipcode = "9100")
  val updatedStudents = itu.students.updated("Alex", updatedAlex)
  itu.copy(students = updatedStudents)


/* Exercise 7: explicit lenses. */

// Construct reusable lenses, not operations tied to the value itu.
// Case classes have NAMED fields (.zipcode, .students), unlike tuples
// which use ._1 and ._2. Named copy arguments preserve other fields.
lazy val _zipcode: Lens[Address, ZipCode] =
  Lens[Address, ZipCode](
    address => address.zipcode
  )(
    zipcode => address => address.copy(zipcode = zipcode)
  )

lazy val _students: Lens[University, Students] =
  Lens[University, Students](
    uni => uni.students
  )(
    students => uni => uni.copy(students = students)
  )

// First describe the path (without supplying itu):
// _students:                 Lens[University, Students]
// index[Students, Name, Address]("Alex"):
//                            Optional[Students, Address]
// _zipcode:                  Lens[Address, ZipCode]
// Composed:                  Optional[University, ZipCode]
//
// index is partial: a map need not contain the given key.
// A missing key means no focus, so an update safely does nothing.
// The explicit [Students, Name, Address] avoids Scala's ambiguous
// Index instance (Map vs ListMap) error. andThen composes optics;
// it does not change data by itself. Only replace supplies the
// value to write and the original source itu.
lazy val itu2: University =
  _students
    .andThen(index[Students, Name, Address]("Alex"))
    .andThen(_zipcode)
    .replace("9100")(itu)


/* Exercise 8: Focus macros and applied syntax. */

// Focus builds the obvious getter and copy-based setter for a field.
val _zipcode1: Lens[Address, ZipCode] =
  Focus[Address](_.zipcode)

lazy val _students1: Lens[University, Students] =
  Focus[University](_.students)

lazy val itu3: University =
  _students1
    .andThen(index[Students, Name, Address]("Alex"))
    .andThen(_zipcode1)
    .replace("9100")(itu)

// Applied syntax starts from the actual source, so no final (itu).
// .at focuses on Option[Address]: Some(address) if present, None if
// absent; .some then focuses on the contained address, if any.
// The original exercise gives this exact alternative.
val itu4: University =
  itu
    .focus(_.students)
    .at("Alex")
    .some
    .andThen(_zipcode)
    .replace("9100")


/* Exercise 9: modify ALL student countries. */

// Again a case-class field lens; Focus is a concise alternative:
// Focus[Address](_.country).
lazy val _country: Lens[Address, String] =
  Lens[Address, String](_.country)(
    country => address => address.copy(country = country)
  )

// each[Students, Address] selects every VALUE in the map,
// not the keys. It is a Traversal (zero or more focuses).
// Composing with _country gives Traversal[University, String].
// modify takes String => String, unlike replace which takes a String.
// The original countries and all other fields in itu stay unchanged.
lazy val itu5: University =
  _students
    .andThen(each[Students, Address])
    .andThen(_country)
    .modify(_.toUpperCase)(itu)


/* Exercise 10: modify SELECTED student countries only. */

// filterIndex filters by the MAP KEY (student name), not the value.
// It picks the values corresponding to matching keys, preserving all
// other entries. Explicit types disambiguate the collection instance.
lazy val itu6: University =
  _students
    .andThen(filterIndex[Students, Name, Address](_.startsWith("A")))
    .andThen(_country)
    .modify(_.toUpperCase)(itu)


/* Exercise 11: list positions with Optional and Lens. */

// Scala uses ZERO-BASED indices: index 2 = third element.
// List.lift(i): Option[A], unlike list(i): A which may throw.
// This exercise uses java.lang.Integer; convert it once to Int.
// Optional constructor:
//   getOption: List[A] => Option[A]
//   replace: A => List[A] => List[A]
// If the requested element is absent, leave the original list alone.
def ith[A](n: Integer): Optional[List[A], A] =
  val i = n.intValue()
  Optional[List[A], A](
    list => list.lift(i)
  )(
    value => list =>
      if i >= 0 && i < list.length then list.updated(i, value)
      else list
  )

// The requested total-access variant assumes a nonnegative index.
// An absent value reads as default; writing extends the list, filling
// the gap with default (padTo(i, default) creates at least i items).
// This is total over List[A] for a fixed nonnegative i, but NOT a fully
// lawful lens: reading an absent focus and putting the default back
// expands the list, thereby violating Get-Put. This is intentional
// under the exercise's specified behaviour (see Ex11.04).
def ith1[A](default: A)(n: Integer): Lens[List[A], A] =
  val i = n.intValue()
  require(i >= 0, "list index must be nonnegative")
  Lens[List[A], A](
    list => list.lift(i).getOrElse(default)
  )(
    value => list =>
      if i < list.length then list.updated(i, value)
      else list.padTo(i, default) :+ value
  )


/* Exercise 12: increment the third element. */

val list0: List[Int] = List(1, 2, 3, 4, 5, 6)

// modify reads the focused value, adds 1 and puts it back.
// Index 2 is the third element. Result = List(1, 2, 4, 4, 5, 6).
lazy val list1: List[Int] =
  ith[Int](2).modify(_ + 1)(list0)


/*
 * MANUAL CHECKS FOR REVISION (e.g. in a REPL with course imports):
 *
 * assert(codiag[Int].get(Left(5)) == 5)
 * assert(codiag[Int].replace(10)(Right(5)) == Right(10))
 * assert(itu1 == itu2 && itu2 == itu3 && itu3 == itu4)
 * assert(itu2.students("Alex").zipcode == "9100")
 * assert(itu.students("Alex").zipcode == "2800")
 * assert(itu5.students.values.forall(a => a.country == a.country.toUpperCase))
 * assert(itu6.students("Stefan") == itu.students("Stefan"))
 * assert(ith[Int](2).getOption(List(1, 2, 3)) == Some(3))
 * assert(ith[Int](9).replace(42)(List(1, 2)) == List(1, 2))
 * assert(ith1[Int](0)(3).replace(9)(List(1)) == List(1, 0, 0, 9))
 * assert(list1 == List(1, 2, 4, 4, 5, 6))
 *
 * Exam trick: for an unfamiliar wrapper W[A], explicitly write
 * get: W[A] => A and replace: A => W[A] => W[A]. Then preserve
 * everything outside the focus and reason about all three laws.
 * W[A] might store more than the focus, so ignoring the old
 * structure in a setter is not automatically correct.
 */

// vim:cc=72:tw=72
