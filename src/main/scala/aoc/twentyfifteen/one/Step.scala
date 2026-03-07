package aoc.twentyfifteen.one

enum Step:
  case Up, Down

extension (s: Step)
  def toInt: Int = s match
    case Step.Up   => 1
    case Step.Down => -1
