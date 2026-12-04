package runner.bots

import runner.*
/**
 * Жадібний бот-збирач монет (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на пошук найближчої монети в Лекції 3.
 */
class GreedyBot(seed: Long = 101L) extends CyberBot:
  override def name: String = "GreedyBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None        => Action.KeepRunning
      case Some(slice) =>
        val lane = observation.hero.lane
        val safe = Physics.safeActions(slice, lane)
        if safe.isEmpty then Action.KeepRunning
        else safe.maxBy(a => Physics.coinGain(a, slice, lane))