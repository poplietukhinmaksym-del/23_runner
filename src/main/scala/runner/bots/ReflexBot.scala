package runner.bots

import runner.*

/**
 * Рефлексивний бот (поки що на випадковій моделі моторики).
 * Студенти замінюють цю реалізацію на чисті патерн-матчинги в Лекції 2.
 */

class ReflexBot(seed: Long = 202L) extends CyberBot:
  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None        => Action.KeepRunning
      case Some(slice) =>
        Physics.safeActions(slice, observation.hero.lane)
          .headOption.getOrElse(Action.KeepRunning)