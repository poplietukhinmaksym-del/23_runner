package runner.bots

import runner.*

  /**
 * Стратегічний бот із глибоким плануванням траєкторії (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на пошук оптимуму графом станів у Лекції 4.
 */


class StrategicBot(seed: Long = 303L) extends CyberBot:
  override def name: String = "StrategicBot"

  private type Value = (Int, Int)

  private def depthFor(budgetNanos: Long): Int =
    if budgetNanos >= 5_000_000L then 8
    else if budgetNanos >= 500_000L then 6
    else if budgetNanos >= 20_000L then 4
    else 3

  private def laneValues(slices: List[TunnelSlice]): Map[Lane, Value] =
    slices match
      case Nil => Physics.allLanes.map(_ -> (0, 0)).toMap
      case head :: tail =>
        val next = laneValues(tail)
        Physics.allLanes.map { lane =>
          val options = Physics.safeActions(head, lane).map { a =>
            val (surv, coins) = next(Physics.nextLane(a, lane))
            (1 + surv, coins + Physics.coinGain(a, head, lane))
          }
          lane -> (if options.isEmpty then (0, 0) else options.max)
        }.toMap

  override def decide(observation: Observation): Action =
    val budget = observation.timeBudgetNanos
    if budget < 2_000L then new ReflexBot().decide(observation)
    else
      observation.upcoming.take(depthFor(budget)) match
        case Nil => Action.KeepRunning
        case head :: tail =>
          val lane = observation.hero.lane
          val next = laneValues(tail)
          val safe = Physics.safeActions(head, lane)
          if safe.isEmpty then Action.KeepRunning
          else safe.maxBy { a =>
            val (surv, coins) = next(Physics.nextLane(a, lane))
            (surv, coins + Physics.coinGain(a, head, lane))
          }