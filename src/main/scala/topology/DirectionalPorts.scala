package constellation.topology

/** Compass directions use increasing X for east and increasing Y for north. */
sealed abstract class PortDirection(val axis: Int, val sign: Int) {
  def opposite: PortDirection
}

object PortDirection {
  case object West extends PortDirection(0, -1) { def opposite: PortDirection = East }
  case object East extends PortDirection(0, 1) { def opposite: PortDirection = West }
  case object South extends PortDirection(1, -1) { def opposite: PortDirection = North }
  case object North extends PortDirection(1, 1) { def opposite: PortDirection = South }

  val all: IndexedSeq[PortDirection] = IndexedSeq(West, East, South, North)
}

/** A fixed port's geometry, independent of router position or traffic pruning.
  *
  * Level zero is a local mesh port; levels one and above are Ruche ports. A
  * disabled Ruche axis retains its slots with span zero. An incoming port's
  * direction describes the source neighbor's position relative to the router,
  * so its direction is opposite to that channel's direction of travel.
  */
case class DirectionalPort(direction: PortDirection, span: Int, level: Int = 0) {
  require(span >= 0, s"port span $span must be nonnegative")
  require(level >= 0, s"port level $level must be nonnegative")

  def axis: Int = direction.axis
  def sign: Int = direction.sign
  def isRuche: Boolean = level > 0
  def enabled: Boolean = span > 0
  def dx: Int = if (axis == 0) sign * span else 0
  def dy: Int = if (axis == 1) sign * span else 0
  def opposite: DirectionalPort = copy(direction = direction.opposite)
}

/** Stable compass slots for non-wrapping meshes.
  *
  * Slots 0--3 are local west/east/south/north. Each Ruche level reserves another
  * four slots in that order, including disabled axes and boundary holes. The
  * same slot has the same geometry on every router. Parallel channels are
  * ordered local first and then by Ruche level, matching channel multiplicity.
  */
case class GridDirectionalPortLayout(nX: Int, nY: Int, rucheFactors: Seq[(Int, Int)] = Nil) {
  require(nX > 0 && nY > 0)
  require(rucheFactors.forall { case (x, y) =>
    (x == 0 || (x > 0 && x < nX)) && (y == 0 || (y > 0 && y < nY))
  }, "Ruche factors must be zero or positive and smaller than their dimension")

  val nNodes: Int = nX * nY
  val ports: IndexedSeq[DirectionalPort] =
    ((Seq(1 -> 1) ++ rucheFactors).zipWithIndex.flatMap { case ((xSpan, ySpan), level) =>
      PortDirection.all.map { direction =>
        DirectionalPort(direction, if (direction.axis == 0) xSpan else ySpan, level)
      }
    }).toIndexedSeq
  val nPorts: Int = ports.size

  private def requireNode(node: Int): Unit =
    require(node >= 0 && node < nNodes, s"node $node is outside [0, $nNodes)")

  /** The neighbor at a compass slot, or None at a boundary/disabled axis. */
  def neighbor(node: Int, slot: Int): Option[Int] = {
    requireNode(node)
    require(slot >= 0 && slot < nPorts, s"port slot $slot is outside [0, $nPorts)")
    val port = ports(slot)
    val x = node % nX + port.dx
    val y = node / nX + port.dy
    if (port.enabled && x >= 0 && x < nX && y >= 0 && y < nY) Some(y * nX + x)
    else None
  }

  /** Slot indices for physical channels to this neighbor, in parallel order. */
  def slotsBetween(node: Int, other: Int): Seq[Int] = {
    requireNode(node)
    requireNode(other)
    ports.indices.filter(slot => neighbor(node, slot).contains(other))
  }

  def outputSlot(src: Int, dst: Int, parallelIndex: Int = 0): Int = {
    val slots = slotsBetween(src, dst)
    require(parallelIndex >= 0 && parallelIndex < slots.size,
      s"channel $src -> $dst has ${slots.size} physical slots, not parallel index $parallelIndex")
    slots(parallelIndex)
  }

  def inputSlot(src: Int, dst: Int, parallelIndex: Int = 0): Int =
    outputSlot(dst, src, parallelIndex)
}

object DirectionalPortLayout {
  /** Arbitrary graphs and wrapping topologies retain their existing port layout. */
  def apply(topo: PhysicalTopology): Option[GridDirectionalPortLayout] = topo match {
    case mesh: Mesh2D => Some(GridDirectionalPortLayout(mesh.nX, mesh.nY))
    case ruche: RucheMesh2D =>
      Some(GridDirectionalPortLayout(ruche.nX, ruche.nY, Seq(ruche.xRucheFactor -> ruche.yRucheFactor)))
    case ruche: MultiRucheMesh2D =>
      Some(GridDirectionalPortLayout(ruche.nX, ruche.nY, ruche.xRucheFactors.zip(ruche.yRucheFactors)))
    case _ => None
  }
}
