package runner.bots

import runner.*

object Physics:

  val allActions: List[Action] =
    List(Action.KeepRunning, Action.Duck, Action.Jump, Action.MoveLeft, Action.MoveRight)

  val allLanes: List[Lane] = List(Lane.Left, Lane.Center, Lane.Right)

  private def has(s: TunnelSlice, l: Lane, h: Height): Boolean = s.hasObstacleAt(l, h)

  def nextLane(a: Action, lane: Lane): Lane = a match
    case Action.MoveLeft  => lane.left.getOrElse(lane)
    case Action.MoveRight => lane.right.getOrElse(lane)
    case _                => lane

  def isSafe(a: Action, s: TunnelSlice, lane: Lane): Boolean = a match
    case Action.KeepRunning => !has(s, lane, Height.Low) && !has(s, lane, Height.Mid)
    case Action.Duck        => !has(s, lane, Height.Low)
    case Action.Jump        => !has(s, lane, Height.High)
    case Action.MoveLeft    => lane.left.exists(l => !has(s, l, Height.Low) && !has(s, l, Height.Mid))
    case Action.MoveRight   => lane.right.exists(l => !has(s, l, Height.Low) && !has(s, l, Height.Mid))

  def safeActions(s: TunnelSlice, lane: Lane): List[Action] =
    allActions.filter(isSafe(_, s, lane))

  def coinGain(a: Action, s: TunnelSlice, lane: Lane): Int =
    val l = nextLane(a, lane)
    a match
      case Action.Jump => s.coinAt(l, Height.High).getOrElse(0)
      case Action.Duck => s.coinAt(l, Height.Low).getOrElse(0)
      case _           => s.coinAt(l, Height.Low).getOrElse(0) + s.coinAt(l, Height.Mid).getOrElse(0)