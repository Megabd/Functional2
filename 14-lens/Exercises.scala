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

// Used by 'each' in monocle
import cats.Order
import cats.implicits.catsKernelStdOrderForString



/* Exercise 1 */

val L1 = Lens[(String,Int), String](get = _._1)(replace = s1 => _ => (s1, 0))

lazy val L2: Lens[String, (String, Int)] =
  ???

lazy val L3: Lens[(String,Int), String] =
  ???



/* Exercise 2
 */

object Laws:

  def putGet[C: Arbitrary, A: {Arbitrary, Equality}](l: Lens[C, A]): Prop =
    ???

  def getPut[C: {Arbitrary, Equality}, A](l: Lens[C, A]): Prop =
    ???

  def putPut[C: {Arbitrary, Equality}, A: Arbitrary](l: Lens[C, A]): Prop =
    ???

  def wellBehavedTotalLense[A: Arbitrary, C: Arbitrary](l: Lens[C, A]): Prop =
    (putGet(l) :| "PutGet law: ") && (getPut(l) :| "GetPut law: ")

  def veryWellBehavedTotalLense[A: Arbitrary, C: Arbitrary] (l: Lens[C,A]) =
    (wellBehavedTotalLense(l) :| "Well-behaved total lense")
      && (putPut(l) :| "PutPut law")



/* Exercise 3 */

object Ex03Spec
  extends org.scalacheck.Properties("ex03.."):

  property("Ex03.00: putGet && putPut for L1") =
    ???

  property("Ex03.01: getPut && putPut laws") =
    ???

  property("Ex03.02: L3 is well behaved") =
    ???

end Ex03Spec



/* Exercise 4 */

def codiag[A]: Lens[Either[A, A], A] =
  ???


/* Exercise 5 */

def codiag1[A]: Lens[Either[A, A], A] =
  ???


/* Exercise 6 */

type ZipCode = String
type Name = String
type Students = Map[Name, Address]

case class Address (
  val zipcode: ZipCode,
  val country: String
)

case class University (
  val students: Students,
  val address: Address
)

val itu = University(
  students = Map[Name, Address] (
    "Stefan"    -> Address ("2300",   "Denmark"),
    "Axel"      -> Address ("91000",  "France"),
    "Alex"      -> Address ("2800",   "Denmark"),
    "Christian" -> Address ("D-4242", "Germany"),
    "Andrzej"   -> Address ("00-950", "Poland"),
    "Thorsten"  -> Address ("6767",   "Sweden")
  ),
  address = Address("2300", "Amager")
)

lazy val itu1: University = ???

/* Exercise 7 */

lazy val _zipcode: Lens[Address, ZipCode] =
  ???

lazy val _students: Lens[University, Students] =
  ???

lazy val itu2: University =
  ???




/* Exercise 8 */

val _zipcode1 : Lens[Address, ZipCode] =
  Focus[Address](_.zipcode)

lazy val _students1: Lens[University, Students] =
  ???

lazy val itu3: University =
  ???

val itu4: University =
  itu
    .focus(_.students)
    .at("Alex")
    .some
    .andThen(_zipcode) // focus syntax is not implemented for Optionals in monocle
    .replace("9100")

/* Exercise 9 */

lazy val _country: Lens[Address,String] = ???

lazy val itu5: University =
  ???



/* Exercise 10 */

lazy val itu6: University =
  ???


/* Exercise 11 */

def ith[A](n: Integer): Optional[List[A], A] =
  ???

def ith1[A](default: A)(n: Integer): Lens[List[A], A] =
  ???


/* Exercise 12 */

val list0: List[Int] = List(1, 2, 3, 4, 5, 6)

lazy val list1: List[Int] = ???
