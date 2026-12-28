// Advanced Programming, Andrzej Wasowski
// Probabilistic Programming (AKA Probability is also a monad)
package adpro.prob

import probula.*

// Used by samplers: supplies randomness implicitly when sampling.
given rng: spire.random.rng.SecureJava =
  spire.random.rng.SecureJava.apply

val M = 42

enum Player:
  case Peter, Paula

import Player.*

// Returns the other player. Pattern matching on an ordinary Player.
def next(player: Player): Player = player match
  case Peter => Paula
  case Paula => Peter

val BallsNo: Int = 8

// The number of simulations used to estimate probabilities.
// sampleSize converts an Int to the sample-size type used by Probula.
// More samples generally give a more accurate estimate.
val N = 10000.sampleSize

// Exercise 1.

enum Ball:
  case Red, Black

import Ball.*

// n is the number of BLACK balls. There is also exactly one red ball.
// Therefore there are n + 1 balls in total.
// Use 1.0 instead of 1 to avoid integer division.
// .pr converts a Double to Prob.
// bernoulli produces Red with the given probability, otherwise Black.
def pick(n: Int): Dist[Ball] =
  Probula.bernoulli[Ball]((1.0 / (n + 1)).pr, Red, Black)


// Exercise 2.

// A Dist[Player] models who eventually wins, not just who picks next.
// The first <- gives us a Ball from the distribution returned by pick.
// Red: the current player wins with certainty (Dirac is like unit/Some).
// Black: remove one black ball and recursively let the other player play.
// The second <- is needed because both branches return Dist[Player].
// When n == 0, the red ball is picked with probability 1, ending the game.
def move(player: Player, n: Int): Dist[Player] =
  for
    ball <- pick(n)
    winner <- if ball == Red then Dirac(player)
              else move(next(player), n - 1)
  yield winner

// Alternative implementation using flatMap and pattern matching:
// We cannot match Red or Black directly on pick(n): it is a Dist[Ball].
// flatMap gives access to the Ball and combines the returned distributions.
// map would instead produce Dist[Dist[Player]].
//
// def move(player: Player, n: Int): Dist[Player] =
//   pick(n).flatMap {
//     case Red   => Dirac(player)
//     case Black => move(next(player), n - 1)
//   }


// Exercise 3.

// BallsNo includes the red ball, so move must receive BallsNo - 1.
// sample(N) simulates N possible games.
// pr(Paula) estimates the proportion of games Paula wins.
def probPaulaStarts: Prob =
  move(Paula, BallsNo - 1).sample(N).pr(Paula)

// Same model, but Peter makes the first move.
// pr(Paula) still asks about Paula winning, not about Peter winning.
def probPeterStarts: Prob =
  move(Peter, BallsNo - 1).sample(N).pr(Paula)

// Expected results (sampling gives approximate values):
// 8 total balls: Paula wins with probability 4/8 = 0.5 either way.
// 9 total balls: Paula wins with probability 5/9 if she starts,
// or 4/9 if Peter starts. Starting is then better.
// This is because the red ball is equally likely to occur at each
// position in the sequence of draws, and the first player gets odd
// positions while the second player gets even positions.


// Exercise 4.

// move(p, 10) starts with 10 black balls and one red ball.
// There are at most 11 successive ball draws (one per possible turn).
// The 11th draw is deterministic if all 10 black balls were drawn first.
// Thus there are 11 potential draw variables, 10 of which can be
// genuinely random; the winner is determined by the draws.
// Some games end earlier if the red ball is picked before the last draw.


// Exercise 5.

// Joint distribution: (starting player, winning player).
// Uniform gives each player a 50% chance of starting.
// The winner is a dependent random variable: move depends on starter.
// Yield a tuple to preserve both variables instead of discarding starter.
def gameResult: Dist[(Player, Player)] =
  for
    starter <- Uniform(Paula, Peter)
    winner <- move(starter, BallsNo - 1)
  yield (starter, winner)

// Alternative: flatMap + map.
// The first lambda returns Dist[(Player, Player)], so use flatMap.
// The second lambda returns an ordinary tuple, so use map.
//
// def gameResult: Dist[(Player, Player)] =
//   Uniform(Paula, Peter).flatMap { starter =>
//     move(starter, BallsNo - 1).map { winner =>
//       (starter, winner)
//     }
//   }

// Alternative: fluent API.
// probDep works like flatMap, but additionally preserves its original
// value in a tuple with the new dependent random variable.
//
// def gameResult: Dist[(Player, Player)] =
//   Uniform(Paula, Peter).probDep { (starter: Player) =>
//     move(starter, BallsNo - 1)
//   }

// Condition the model on the known observation: Paula won.
// Only tuples whose second element is Paula remain possible.
// We retain the starting player so we can ask about it afterwards.
lazy val gameWonByPaula: Dist[(Player, Player)] =
  gameResult.condition { case (_, winner) => winner == Paula }

// Unconditional probability of Paula winning.
// IMPORTANT: sample gameResult, not gameWonByPaula, since in the
// conditioned model Paula is already guaranteed to be the winner.
// pr can accept a predicate as well as a single value.
lazy val paulaWinning: Prob =
  gameResult.sample(N).pr { case (_, winner) => winner == Paula }

// Conditional probability: P(Paula started | Paula won).
// First condition on the known winner, then ask about the starter.
lazy val probPaulaStarted: Prob =
  gameWonByPaula.sample(N).pr { case (starter, _) => starter == Paula }

// For 8 total balls, each player has an equal chance to win regardless
// of who starts. Both probabilities above should be approximately 0.5.


// Exercise 6.

val UpperBound = 6

// The unknown TOTAL number of balls is uniformly distributed from 1 to 6.
// For a total of totalBalls, the black-ball count is totalBalls - 1.
// The exercise text is inconsistent about the range of black balls;
// this follows its stated uniform prior over 1..6 TOTAL balls.
//
// We create a joint model: (total number of balls, winner).
// Paula always starts in this experiment.
// Condition on Paula winning, then map to only the number of balls.
lazy val paulaWon: Dist[Int] =
  val model: Dist[(Int, Player)] =
    for
      totalBalls <- Uniform((1 to UpperBound)*)
      winner <- move(Paula, totalBalls - 1)
    yield (totalBalls, winner)

  model
    .condition { case (_, winner) => winner == Paula }
    .map { case (totalBalls, _) => totalBalls }

// Equivalent implementation using flatMap and map:
//
// lazy val paulaWon: Dist[Int] =
//   Uniform((1 to UpperBound)*)
//     .flatMap { totalBalls =>
//       move(Paula, totalBalls - 1).map { winner =>
//         (totalBalls, winner)
//       }
//     }
//     .condition { case (_, winner) => winner == Paula }
//     .map { case (totalBalls, _) => totalBalls }

// Estimate P(odd number of balls | Paula started and won).
// Modulo 2 tests whether the number of TOTAL balls is odd.
lazy val posteriorOdd: Prob =
  paulaWon.sample(N).pr(n => n % 2 != 0)

// The posterior is greater than 0.5 (the exact value is 68/113,
// about 0.602, for total ball counts 1..6).
// Paula has an advantage when she starts with an odd number of balls.
// Observing that she won therefore makes odd totals more likely.
//
// Exam reminder: map transforms values, flatMap chains computations
// that return another wrapped value, and condition restricts the model.
// A for-yield with two <- generators typically translates into
// a flatMap followed by a map.
