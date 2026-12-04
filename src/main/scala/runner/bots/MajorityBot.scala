package runner.bots

import runner.*

/**
 * Ансамблевий автопілот, який ухвалює рішення за мажоритарним правилом (Majority Voting).
 *
 * Опитує трьох ботів (GreedyBot, ReflexBot, StrategicBot).
 * Якщо хоча б 2 боти проголосували за одну й ту саму дію — обирається вона.
 * Якщо голоси розділилися порівну (1:1:1) — обирається пріоритетна дія першого бота.
 */

class MajorityBot(val bots: List[CyberBot]) extends CyberBot:

  def this(seed: Long = 2026L) = this(List(
    new ReflexBot(seed + 202L),
    new StrategicBot(seed + 303L),
    new GreedyBot(seed + 101L)
  ))

  override def name: String = "MajorityEnsembleBot"

  override def decide(observation: Observation): Action =
    observation.upcoming.headOption match
      case None        => Action.KeepRunning
      case Some(slice) =>
        val lane = observation.hero.lane
        val safeVotes = bots.map(_.decide(observation)).filter(Physics.isSafe(_, slice, lane))
        if safeVotes.isEmpty then
          Physics.safeActions(slice, lane).headOption.getOrElse(Action.KeepRunning)
        else
          val counts = safeVotes.groupBy(identity).view.mapValues(_.size).toMap
          val best   = counts.values.max
          safeVotes.find(counts(_) == best).getOrElse(Action.KeepRunning)