// Advanced Programming, A. Wąsowski, IT University of Copenhagen
// Based on Monads for functional programming by Phil Wadler (Sections 1-2)
// Week 11: complete exercises and revision notes.
package adpro.eval

import org.scalacheck.{Arbitrary, Prop}
import org.scalacheck.Prop.*
import org.scalactic.TypeCheckedTripleEquals.*
import org.scalactic.Equivalence

// EXAM REMINDER:
// Implementing flatMap: define how ANY TWO computations are chained.
// Using flatMap: define the actual task (here, evaluate a term).
// Do not look for Cons/Div when implementing a generic flatMap.
// Read M's definition FIRST: enum? case class? function inside a class?
// Do not assume that all types named M have the same structure.

trait Functor[F[_]]:
  // F[_] is a type constructor, e.g. Option, List or M (not M[Int]).
  // An extension adds callable syntax fa.map(f) for values of type F[A].
  extension [A](fa: F[A])
    def map[B](f: A => B): F[B]

  extension [A, B](fab: F[(A, B)])
    def distribute: (F[A], F[B]) =
      (fab.map(_(0)), fab.map(_(1)))

  extension [A, B](e: Either[F[A], F[B]])
    def codistribute: F[Either[A, B]] = e match
      case Left(fa) => fa.map(Left(_))
      case Right(fb) => fb.map(Right(_))
end Functor

trait Monad[F[_]] extends Functor[F]:
  // a: => A is by-name: the expression is evaluated when needed.
  // unit/pure wraps a value without introducing an additional effect.
  def unit[A](a: => A): F[A]

  extension [A](fa: F[A])
    // flatMap accepts a function producing an ALREADY WRAPPED value.
    // The default definition uses map + join.
    // Since it has a body, a replacement must use override.
    def flatMap[B](f: A => F[B]): F[B] =
      fa.map(f).join

    // map accepts a function returning an ORDINARY B.
    // Use unit to turn f(a) into F[B]; then flatMap can sequence it.
    // In this trait map, flatMap and join are mutually derived.
    // Implement at least one underlying operation to break that cycle.
    def map[B](f: A => B): F[B] =
      fa.flatMap(a => unit(f(a)))

    // Combine two computations, then use an ordinary (A,B) => C.
    def map2[B, C](fb: F[B])(f: (A, B) => C): F[C] =
      fa.flatMap(a => fb.map(b => f(a, b)))

  // sequence: List[F[A]] => F[List[A]]
  // traverse: apply an effectful function and combine the results.
  def sequence[A](fas: List[F[A]]): F[List[A]] =
    fas.foldRight(unit(List[A]()))((fa, acc) => fa.map2(acc)(_ :: _))

  def traverse[A, B](as: List[A])(f: A => F[B]): F[List[B]] =
    as.foldRight(unit(List[B]()))((a, acc) => f(a).map2(acc)(_ :: _))

  // join removes one level of nesting: F[F[A]] => F[A].
  extension [A](ffa: F[F[A]]) def join: F[A] =
    ffa.flatMap(identity)

  object laws:
    // These are generic ScalaCheck properties, not special to evaluators.
    // Associativity: regrouping a chain does not change its result.
    // Right identity: x.flatMap(unit) == x.
    // Left identity: unit(a).flatMap(f) == f(a).
    // Equivalence provides the equality relation used by ===.

    def associative[A, B, C](using Arbitrary[F[A]], Arbitrary[A => F[B]],
      Arbitrary[B => F[C]], Equivalence[F[C]]): Prop =
      forAll { (x: F[A], f: A => F[B], g: B => F[C]) =>
        val left = x.flatMap[B](f).flatMap[C](g)
        val right = x.flatMap[C] { a => f(a).flatMap[C](g) }
        (left === right) :| s"left:$left right:$right"
      }

    def identityRight[A](using Arbitrary[F[A]], Arbitrary[A => F[A]],
      Equivalence[F[A]]) =
      forAll { (x: F[A], f: A => F[A]) =>
        val result = x.flatMap[A](unit[A])
        (result === x) :| s"got:$result expected:$x"
      }

    def identityLeft[A: Arbitrary](using Arbitrary[A => F[A]],
      Equivalence[F[A]]) =
      forAll { (y: A, f: A => F[A]) =>
        val left = unit[A](y).flatMap[A](f)
        val right = f(y)
        (left === right) :| s"left:$left right:$right"
      }

    def identity[A: Arbitrary](using Arbitrary[F[A]], Arbitrary[A => F[A]],
      Equivalence[F[A]]): Prop =
      { "identity left: " |: identityLeft[A] } &&
      { "identity right:" |: identityRight[A] }

    def monad[A: Arbitrary, B, C](using Arbitrary[F[A]],
      Arbitrary[A => F[A]], Arbitrary[A => F[B]],
      Arbitrary[B => F[C]]): Prop =
      { "associative:" |: this.associative[A,B,C] } &&
      { "identity:   " |: this.identity[A] }
  end laws
end Monad

// Section 2.1: Abstract syntax. A Term is a tree describing a calculation,
// not the result; Div(Cons(1), Cons(0)) is still a valid Term.
enum Term:
  case Cons(value: Int)
  case Div(left: Term, right: Term)

import Term.*

object BasicEvaluator:
  // Recursion belongs here: the task is traversing the expression tree.
  def eval(term: Term): Int = term match
    case Cons(a) => a
    case Div(t,u) => eval(t) / eval(u)

// Section 2.2: Exceptions.
object ExceptionEvaluator:
  type Exception = String

  // +A is covariance; M[Nothing] can be returned wherever M[A] is needed.
  // Unlike Term, the RESULT of evaluation can be a failure.
  enum M[+A]:
    case Raise(e: Exception) extends M[Nothing]
    case Return(a: A)
  import M.*

  // Exercise 1: manual exception evaluator.
  // Match Term to decide what to calculate.
  // Match M[Int] to discover whether a recursive calculation succeeded.
  def eval(term: Term): M[Int] = term match
    case Cons(a) => Return(a)
    case Div(left, right) => eval(left) match
      case Raise(e) => Raise(e)
      case Return(a1) => eval(right) match
        case Raise(e) => Raise(e)
        case Return(a2) =>
          // Detect a NEW failure only after both values are available.
          // An if is necessary: the syntax tree itself cannot be Raise.
          if a2 == 0 then Raise("Division by zero")
          else Return(a1 / a2)
  // Matching (eval(left), eval(right)) evaluates both sides eagerly.
  // Nested matches instead propagate the first error and stop early.

  // Exercise 2: implement the generic chaining logic.
  // given supplies an implicit/contextual Monad[M] instance.
  // A normal val can be used explicitly; given can be found automatically
  // with summon[Monad[M]] or a using parameter.
  given mIsMonad: Monad[M] = new Monad[M]:
    def unit[A](a: => A): M[A] = Return(a)

    extension [A](mm: M[A])
      // override: Monad.flatMap already has a default implementation.
      // mm.flatMap(f) here would call this very method recursively,
      // because M has no independent built-in flatMap (unlike Option).
      override def flatMap[B](f: A => M[B]): M[B] = mm match
        case Raise(e) => Raise(e) // no result exists; don't call f
        case Return(a) => f(a)    // A => M[B], already wrapped

  // Exercise 3: USE the generic monad. Only match the Term now.
  // flatMap's callback runs only on Return, so no need for nested
  // Raise/Return cases. A new division-by-zero error still needs an if.
  def evalMonad(term: Term): M[Int] = term match
    case Cons(a) => mIsMonad.unit(a)
    case Div(left, right) =>
      evalMonad(left).flatMap { eleft =>
        evalMonad(right).flatMap { eright =>
          // Both branches return M[Int], so flatMap (not map).
          if eright == 0 then Raise("Division by zero")
          else mIsMonad.unit(eleft / eright)
        }
      }

  // Exercise 4: same chaining with for-yield.
  // <- binds the ordinary result of a monadic computation.
  // The if expression itself returns M[Int], hence a third <-.
  // yield returns an ordinary Int, which map wraps for us.
  def evalForYield(term: Term): M[Int] = term match
    case Cons(a) => mIsMonad.unit(a)
    case Div(left, right) =>
      for
        eleft <- evalForYield(left)
        eright <- evalForYield(right)
        result <- if eright == 0 then Raise("Division by zero")
                  else mIsMonad.unit(eleft / eright)
      yield result
  // Don't yield Raise(...) or Return(...) here: it would nest M[M[Int]].
  // Don't use a for-guard (if after a generator); M has no withFilter.
  // Manual checks:
  // evalForYield(Div(Cons(10), Cons(2))) == Return(5)
  // evalForYield(Div(Cons(10), Cons(0))) == Raise("Division by zero")
end ExceptionEvaluator

// Section 2.3: State (unrelated M type, despite the identical name).
object StateEvaluator:
  type State = Int
  case class M[+A](step: State => (A, State))

  // M[A] contains a FUNCTION, not a result or a mutable state.
  // ma.step    : State => (A, State) (access the field)
  // ma.step(s) : (A, State)          (execute it with an input state)
  // eval(term) : M[Int]             (build the computation)
  // eval(term).step(0) : (Int, Int) (run it, starting at count 0)
  // Calling eval does not require the initial state; step does.

  // A weak equivalence check for functions: compare outputs on many
  // sample inputs, since function values cannot be compared directly.
  given equiv: [A] => Equivalence[M[A]] = new:
    def areEquivalent(a1: M[A], a2: M[A]): Boolean =
      (-500 to 500).forall { n => a1.step(n) == a2.step(n) }

  // Exercise 5: manually pass state. Only division increments the count.
  def eval(term: Term): M[Int] = term match
    // x is a parameter of the stored function, not an eval parameter.
    // The constant alone does not affect the count.
    case Cons(value) => M(x => (value, x))
    case Div(left, right) => M(x =>
      val (leftValue, leftState) = eval(left).step(x)
      // Use leftState, NOT x: thread the updated state.
      val (rightValue, rightState) = eval(right).step(leftState)
      // rightState already includes the counts from both subterms.
      (leftValue / rightValue, rightState + 1))

  // Exercise 6: abstract away state passing for ANY computations.
  given mIsMonad: Monad[M] = new Monad[M]:
    // Wrap an A in a computation that has no additional state effect.
    def unit[A](a: => A): M[A] = M(x => (a, x))
    extension [A](ma: M[A])
      override def flatMap[B](f: A => M[B]): M[B] = M(x =>
        // We are creating a function, so x is the future input state.
        val (result, state) = ma.step(x) // result: A, state: State
        // f(result): M[B] — a SECOND computation, not a raw B.
        // Run it with the updated state. Its tuple is the final result.
        f(result).step(state)
      )
      // Never increment the count in flatMap: it doesn't know whether a
      // division happened. It must only connect computations.
      // Returning (f(result), state) would wrongly contain an M[B].

  // Exercise 7: tick is already an M[Unit], not a State => Int.
  // () is Unit's only value. The purpose is changing the state.
  // tick.step(5) == ((), 6). Calling tick alone just builds an M.
  def tick: M[Unit] = M { (x: State) => ((), x + 1) }

  def evalMonad(term: Term): M[Int] = term match
    case Cons(a) => mIsMonad.unit(a)
    case Div(left, right) =>
      evalMonad(left).flatMap { eleft =>
        evalMonad(right).flatMap { eright =>
          // tick : M[Unit]. map's lambda : Unit => Int.
          // _ ignores the Unit value, not the state increment.
          // tick.map(_ => result) changes M[Unit] to M[Int].
          // Same as tick.flatMap(_ => mIsMonad.unit(result)).
          // No explicit .step: State's flatMap handles it for us.
          tick.map(_ => eleft / eright)
        }
      }

  // Exercise 8: <- tick executes it as part of the composed computation.
  // At run time, state changes are preserved even when _ discards Unit.
  def evalForYield(term: Term): M[Int] = term match
    case Cons(a) => mIsMonad.unit(a)
    case Div(left, right) =>
      for
        eleft <- evalForYield(left)
        eright <- evalForYield(right)
        _ <- tick
      yield eleft / eright
  // Manual check:
  // val t = Div(Div(Cons(42), Cons(21)), Cons(2))
  // evalForYield(t).step(0) == (1, 2)
  // evalForYield(t).step(10) == (1, 12)
  // If a task asks to count divisions, NOT errors, don't add exceptions.
end StateEvaluator

// Section 2.4: Output (Writer). Again, this M is a different type.
object OutputEvaluator:
  type Output = String
  case class M[+A](o: Output, a: A)

  // Here the case class stores actual VALUES, not a delayed function.
  // ma.o retrieves the log; ma.a retrieves the result.
  // No pattern matching or .step is necessary. Destructuring is also
  // possible: val M(log, value) = ma.
  def line(a: Term)(v: Int): Output =
    "eval(" + a.toString + ") <= " + v.toString + "\n"

  // Exercise 9: no accumulator parameter needed. Each recursive call
  // returns its own subtotal/log, like combining two recursive sums.
  def eval(term: Term): M[Int] = term match
    case Cons(a) => M(line(term)(a), a)
    case Div(left, right) =>
      val l = eval(left) // M[Int], with fields .o and .a
      val r = eval(right)
      val result = l.a / r.a
      // Post-order trace: left log, right log, then the current term.
      M(l.o + r.o + line(term)(result), result)

  // Exercise 10: generic sequencing, NOT calculating arithmetic.
  // unit makes no extra log; empty String is the identity for +.
  given mIsMonad: Monad[M] = new Monad[M]:
    def unit[A](a: => A): M[A] = M("", a)
    extension [A](ma: M[A])
      override def flatMap[B](f: A => M[B]): M[B] =
        val mb = f(ma.a)           // ma.a: A, mb: M[B]
        M(ma.o + mb.o, mb.a)       // preserve both logs, new value: B

  // Exercise 11: output a log without a meaningful returned value.
  // out("Hello") == M("Hello", ()).
  def out(o: Output): M[Unit] = M(o, ())

  def evalMonad(term: Term): M[Int] = term match
    case Cons(a) =>
      // out logs the constant; map replaces Unit with the integer a.
      out(line(term)(a)).map(_ => a)
    case Div(left, right) =>
      evalMonad(left).flatMap { eleft =>
        evalMonad(right).flatMap { eright =>
          val result = eleft / eright
          // The children's logs are ALREADY preserved by flatMap.
          // Add the current term's log, not the left/right logs again.
          out(line(term)(result)).map(_ => result)
        }
      }

  // Exercise 12: for-yield. These are all monadic computations.
  // <- binds/combines a wrapped computation; = defines a normal value.
  // yield expects the ordinary result, not a further M wrapper.
  def evalForYield(term: Term): M[Int] = term match
    case Cons(a) =>
      for
        _ <- out(line(term)(a))
      yield a
    case Div(left, right) =>
      for
        eleft <- evalForYield(left)
        eright <- evalForYield(right)
        result = eleft / eright  // no 'val' inside a for generator list
        _ <- out(line(term)(result))
      yield result
  // _ discards the Unit value, NEVER the log. Because out participates
  // in flatMap/map, its log contributes to the final M[Int].
  // E.g. (for _ <- out("Hi "); _ <- out("all") yield 42)
  // produces M("Hi all", 42). Do not yield out(...).map(...):
  // that would wrap an M[Int] in another M.

  // Exercise 13: revision/refactoring notes.
  // The evaluator's traversal is common: match Cons/Div and recursively
  // evaluate both children before combining their computed values.
  // A monad defines how the additional effect is passed between calls.
  // Exception flatMap propagates Raise; State flatMap passes state;
  // Output flatMap concatenates logs. They do not know about Term.
  // Effect-specific operations (checkedDivide, tick, out) can be factored
  // into helpers to keep the recursive structure even more alike.
  // This separates what is computed from how the context is combined.
  // A small evaluator may look verbose, but the infrastructure is reused
  // across every computation rather than duplicating the plumbing.
  // Referential transparency is maintained when the computations are pure.
  // A logged computation does not need println or a global accumulator.
end OutputEvaluator

// RECALL CHECKLIST
// 1. Read the expected type of the whole expression.
// 2. Identify the actual contents of the wrapper, using its definition.
// 3. Implementing flatMap: use the result of ma to create f(a): M[B].
//    Handle the accompanying effect, and return M[B].
// 4. Using flatMap: recurse over the actual data structure if needed.
// 5. map(f) for A => B; flatMap(f) for A => M[B].
// 6. for-yield: <- computation, = ordinary expression, yield plain result.
// 7. _ <- tick or out(...) still sequences the effect; only Unit is ignored.

// vim:cc=72:tw=72
