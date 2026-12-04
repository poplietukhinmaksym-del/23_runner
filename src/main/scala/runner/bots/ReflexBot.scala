package runner.bots

import runner.*

/**
 * Рефлексивний бот: детермінований аналіз найближчого зрізу
 * з коротким пошуком уперед, щоб не потрапити в глухий кут.
 */
class ReflexBot(seed: Long = 202L) extends CyberBot:

  private val SearchDepth = 5

  override def name: String = "ReflexBot"

  override def decide(observation: Observation): Action =
    val lane   = observation.hero.lane
    val slices = observation.upcoming.take(SearchDepth)

    slices match
      case Nil => Action.KeepRunning
      case head :: tail =>
        val candidates = safeActions(head, lane)
        if candidates.isEmpty then Action.KeepRunning // зіткнення неминуче
        else
          // maxBy бере перший максимум, тож порядок переваги зберігається
          candidates.maxBy { case (_, newLane) => survivalDepth(tail, newLane) }._1

  /** Скільки зрізів поспіль можна пережити, стартуючи зі смуги `lane`. */
  private def survivalDepth(slices: List[TunnelSlice], lane: Lane): Int =
    slices match
      case Nil => 0
      case head :: tail =>
        val options = safeActions(head, lane)
        if options.isEmpty then 0
        else 1 + options.map { case (_, l) => survivalDepth(tail, l) }.max

  /** Безпечні дії на зрізі разом зі смугою, у якій герой опиниться. */
  private def safeActions(slice: TunnelSlice, lane: Lane): List[(Action, Lane)] =
    def has(l: Lane, h: Height) = slice.hasObstacleAt(l, h)

    val h0 = has(lane, Height.Low)
    val h1 = has(lane, Height.Mid)
    val h2 = has(lane, Height.High)

    // Порядок переваги: біг, присідання, стрибок (High ➔ біг, Mid ➔ присідання, Low ➔ стрибок)
    val stay = List(
      Option.when(!h0 && !h1)(Action.KeepRunning),
      Option.when(!h0)(Action.Duck),
      Option.when(!h2)(Action.Jump)
    ).flatten.map(a => (a, lane))

    // Після руху герой біжить, тому в новій смузі мають бути вільні Low і Mid.
    // lane.left / lane.right дають None на краю, тож вихід за тунель неможливий.
    def moveTo(opt: Option[Lane], a: Action): Option[(Action, Lane)] =
      opt.filter(l => !has(l, Height.Low) && !has(l, Height.Mid)).map(l => (a, l))

    val moves = List(
      moveTo(lane.left, Action.MoveLeft),
      moveTo(lane.right, Action.MoveRight)
    ).flatten

    stay ++ moves