package adpro.lens

import monocle.*
import monocle.syntax.all.*
import monocle.function.all.*
import monocle.PLens.lensChoice

import org.scalacheck.{Arbitrary, Prop}
import org.scalacheck.Prop.*

import org.scalactic.Equality
import org.scalactic.TripleEquals.*

object Laws:
  def putGet[C: Arbitrary, A: {Arbitrary, Equality}](l: Lens[C, A]): Prop =
    forAll { (c: C, a: A) => l.get(l.replace(a)(c)) === a }

  /* Write the GetPut law: */

  def getPut[C: {Arbitrary, Equality}, A](l: Lens[C, A]): Prop =
    forAll { (c: C) => l.replace(l.get(c))(c) === c }

  /* Write the PutPut law: */

  def putPut[C: {Arbitrary, Equality}, A: Arbitrary](l: Lens[C, A]): Prop =
    forAll { (a:A, a1: A, c: C) =>
      l.replace(a1)(l.replace(a)(c)) === l.replace(a1)(c) }
