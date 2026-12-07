package constellation

import constellation.topology._
import org.scalatest.flatspec.AnyFlatSpec

class DirectionalPortLayoutTest extends AnyFlatSpec {
  behavior of "DirectionalPortLayout"

  it should "keep the same local and Ruche compass slots at interior and boundary routers" in {
    val layout = DirectionalPortLayout(RucheMesh2D(6, 5, 2, 2)).get
    assert(layout.nPorts == 8)
    assert(layout.ports.map(_.direction) == PortDirection.all ++ PortDirection.all)
    assert(layout.ports.map(_.level) == Seq(0, 0, 0, 0, 1, 1, 1, 1))
    assert(layout.ports.map(_.span) == Seq(1, 1, 1, 1, 2, 2, 2, 2))

    assert(layout.ports.indices.map(layout.neighbor(14, _)) ==
      Seq(Some(13), Some(15), Some(8), Some(20), Some(12), Some(16), Some(2), Some(26)))
    assert(layout.ports.indices.map(layout.neighbor(0, _)) ==
      Seq(None, Some(1), None, Some(6), None, Some(2), None, Some(12)))
    assert(layout.ports.indices.map(layout.neighbor(29, _)) ==
      Seq(Some(28), None, Some(23), None, Some(27), None, Some(17), None))
    assert(layout.outputSlot(0, 1) == 1)
    assert(layout.inputSlot(0, 1) == 0)
    assert(layout.outputSlot(0, 12) == 7)
    assert(layout.inputSlot(0, 12) == 6)
  }

  it should "reserve disabled Ruche axes and distinguish parallel local and Ruche links" in {
    val layout = DirectionalPortLayout(MultiRucheMesh2D(6, 5, 3, 1, 2, 1, 2, 2, 0)).get
    assert(layout.nPorts == 16)
    assert(layout.slotsBetween(0, 1) == Seq(1, 5, 9))
    assert(layout.slotsBetween(0, 12) == Seq(7, 11))
    assert(layout.slotsBetween(0, 2) == Seq(13))
    assert(layout.ports(14).span == 0 && layout.ports(15).span == 0)
    assert(layout.ports(14).isRuche && !layout.ports(14).enabled)
    assert(layout.neighbor(14, 14).isEmpty && layout.neighbor(14, 15).isEmpty)
    for ((output, input, parallel) <- Seq((1, 0, 0), (5, 4, 1), (9, 8, 2))) {
      assert(layout.outputSlot(0, 1, parallel) == output)
      assert(layout.inputSlot(0, 1, parallel) == input)
    }
    val disabled = DirectionalPortLayout(RucheMesh2D(1, 4, 0, 0)).get
    assert(disabled.nPorts == 8)
    assert(disabled.ports.drop(4).forall(!_.enabled))
    assert(disabled.ports.indices.flatMap(disabled.neighbor(0, _)) == Seq(1))
  }

  it should "represent each physical mesh channel exactly once without compacting boundary holes" in {
    val topologies = for {
      nX <- 1 to 5
      nY <- 1 to 5
      rx <- 0 until nX
      ry <- 0 until nY
      topo <- Seq[PhysicalTopology](
        Mesh2D(nX, nY),
        RucheMesh2D(nX, nY, rx, ry),
        MultiRucheMesh2D(nX, nY, 2, rx, ry, rx, ry))
    } yield topo

    for (topo <- topologies) {
      val layout = DirectionalPortLayout(topo).get
      for (src <- 0 until topo.nNodes; dst <- 0 until topo.nNodes) {
        val slots = layout.slotsBetween(src, dst)
        assert(slots.size == topo.channelMultiplicity(src, dst), s"$topo: $src -> $dst")
        for ((slot, parallel) <- slots.zipWithIndex) {
          val input = layout.inputSlot(src, dst, parallel)
          assert(layout.neighbor(src, slot).contains(dst))
          assert(layout.neighbor(dst, input).contains(src))
          assert(layout.ports(input) == layout.ports(slot).opposite)
        }
      }
    }
  }

  it should "leave unrelated topologies on the existing layout" in {
    assert(DirectionalPortLayout(BidirectionalLine(5)).isEmpty)
    assert(DirectionalPortLayout(BidirectionalTorus2D(5, 5)).isEmpty)
    assert(DirectionalPortLayout(TerminalRouter(Mesh2D(3, 3))).isEmpty)
  }

  it should "reject invalid nodes, slots, and parallel channel indices" in {
    val layout = DirectionalPortLayout(RucheMesh2D(4, 4, 1, 0)).get
    intercept[IllegalArgumentException] { layout.neighbor(-1, 0) }
    intercept[IllegalArgumentException] { layout.neighbor(16, 0) }
    intercept[IllegalArgumentException] { layout.neighbor(0, -1) }
    intercept[IllegalArgumentException] { layout.neighbor(0, 8) }
    intercept[IllegalArgumentException] { layout.slotsBetween(0, 16) }
    intercept[IllegalArgumentException] { layout.outputSlot(0, 1, -1) }
    intercept[IllegalArgumentException] { layout.outputSlot(0, 1, 2) }
    intercept[IllegalArgumentException] { layout.outputSlot(0, 3) }
  }
}
